use crate::source_map::Origin;
use crate::store::read_number;
use crate::text::*;

pub struct Mention<'s> {
    pub path: &'s str,
    at: Span,
    place: Span,
    pub line: i64,
    pub column: Option<i64>,
}

struct Numbers {
    line: i64,
    column: Option<i64>,
    end: usize,
}

pub fn mentions(bs: &str) -> Vec<Mention<'_>> {
    if let Some(m) = trailing_path(bs) {
        return vec![m];
    }
    let (mut found, mut pos, end) = (Vec::new(), 0, bs.len());
    loop {
        let start = skip_while(bs, pos, end, ends_path);
        let stop = skip_while(bs, start, end, |b| !ends_path(b));
        if end <= start {
            return found;
        }
        pos = stop;
        if let Some(n) = numbers_after(bs, stop, end) {
            let place = span(skip_while(bs, stop, end, |b| !b.is_ascii_digit()), n.end);
            let at = span(start, stop);
            found.push(Mention { path: slice(bs, at), at, place, line: n.line, column: n.column });
            pos = n.end;
        }
    }
}

fn ends_path(b: u8) -> bool {
    b <= 32 || b":\"'`()[]{}<>,;|".contains(&b)
}

fn numbers_after(bs: &str, pos: usize, end: usize) -> Option<Numbers> {
    if byte_at(bs, pos) != b':' {
        None
    } else if byte_at(bs, pos + 1) == b' ' {
        numbers(bs, pos + 2, end).filter(|n| n.column.is_some())
    } else {
        numbers(bs, pos + 1, end)
    }
}

fn numbers(bs: &str, pos: usize, end: usize) -> Option<Numbers> {
    let is_digit = |b: u8| b.is_ascii_digit();
    let stop = skip_while(bs, pos, end, is_digit);
    let line = read_number(slice(bs, span(pos, stop)))?;
    let after = skip_while(bs, stop + 1, end, is_digit);
    let column = if byte_at(bs, stop) == b':' { read_number(slice(bs, span(stop + 1, after))) } else { None };
    Some(Numbers { line, column, end: if column.is_some() { after } else { stop } })
}

fn trailing_path(bs: &str) -> Option<Mention<'_>> {
    let end = bs.len();
    let open = bs.rfind('(')?;
    let colon = bs.find(':')?;
    if !bs[open..].starts_with("(in ") || !bs.ends_with(')') || byte_at(bs, colon + 1) != b' ' {
        return None;
    }
    let n = numbers(bs, colon + 2, end).filter(|n| n.column.is_some())?;
    let at = span(open + 4, end - 1);
    Some(Mention { path: slice(bs, at), at, place: span(colon + 2, n.end), line: n.line, column: n.column })
}

pub fn translated(bs: &[u8], found: &[(Mention, Option<Origin>)], out: &mut Vec<u8>) {
    let mut pos = 0;
    for (m, origin) in found {
        let Some(origin) = origin else { continue };
        let numbers = match origin.column {
            Some(c) => format!("{}:{c}", origin.line),
            None => origin.line.to_string(),
        };
        let mut edits = [(m.at, &origin.document), (m.place, &numbers)];
        edits.sort_by_key(|(at, _)| at.start);
        for (at, text) in edits {
            out.extend_from_slice(&bs[pos..at.start]);
            out.extend_from_slice(text.as_bytes());
            pos = at.end;
        }
    }
    out.extend_from_slice(&bs[pos..]);
}
