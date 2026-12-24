use crate::diagnostic::{Diagnostic, problem};
use crate::text::*;

#[derive(Clone, Copy, Debug)]
pub struct Word {
    pub whole: Span,
    pub key: Option<Span>,
    pub value: Span,
    pub quoted: bool,
}

#[derive(Clone, Debug)]
pub struct Line {
    pub name: Span,
    pub words: Vec<Word>,
    pub problem: Option<Diagnostic>,
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Body {
    Verbatim,
    Cells,
    NoBody,
}

pub struct Spec {
    pub argument: bool,
    pub settings: &'static [&'static str],
    pub body: Body,
}

pub fn is_directive(bs: &str, pos: usize) -> bool {
    byte_at(bs, pos) == b'.' && byte_at(bs, pos + 1).is_ascii_lowercase()
}

pub fn directive_line(bs: &str, pos: usize, end: usize) -> Line {
    let name_end = skip_while(bs, pos + 1, end, is_name_byte);
    let stop = trimmed_end(bs, name_end, end);
    let mut words = Vec::new();
    let problem = read_words(bs, name_end, stop, &mut words).err();
    Line { name: span(pos + 1, name_end), words, problem }
}

fn malformed(start: usize, end: usize, message: &str) -> Diagnostic {
    problem("malformed-directive", start, end, message)
}

fn read_words(bs: &str, start: usize, end: usize, words: &mut Vec<Word>) -> Result<(), Diagnostic> {
    let mut pos = start;
    while pos < end {
        if byte_at(bs, pos) != b' ' {
            return Err(malformed(pos, end, "expected a space here"));
        }
        if is_blank_byte(byte_at(bs, pos + 1)) {
            return Err(malformed(pos, end, "words are separated by a single space"));
        }
        let start = pos + 1;
        let bare_end = skip_while(bs, start, end, is_bare);
        let word = if start < bare_end && bare_end < end && byte_at(bs, bare_end) == b'=' {
            let key = span(start, bare_end);
            if skip_while(bs, start, bare_end, is_name_byte) != bare_end || !byte_at(bs, start).is_ascii_lowercase() {
                return Err(malformed(start, end,
                    r#"a setting's name holds only lowercase letters and dashes (quote the value if it holds a "=")"#));
            }
            read_value(bs, start, Some(key), bare_end + 1, end)?
        } else {
            read_value(bs, start, None, start, end)?
        };
        pos = word.whole.end;
        words.push(word);
    }
    Ok(())
}

fn is_bare(b: u8) -> bool {
    !matches!(b, b' ' | b'"' | b'=')
}

fn read_value(bs: &str, start: usize, key: Option<Span>, pos: usize, end: usize) -> Result<Word, Diagnostic> {
    if byte_at(bs, pos) == b'"' {
        let close = quoted_end(bs, pos + 1, end).ok_or_else(|| malformed(pos, end,
            r#"this quoted value is not closed, or holds a backslash that isn't "\\" or "\"""#))?;
        return Ok(Word { whole: span(start, close + 1), key, value: span(pos + 1, close), quoted: true });
    }
    let stop = skip_while(bs, pos, end, is_bare);
    if stop == pos {
        return Err(malformed(pos, end, "expected a value here"));
    }
    Ok(Word { whole: span(start, stop), key, value: span(pos, stop), quoted: false })
}

fn quoted_end(bs: &str, start: usize, end: usize) -> Option<usize> {
    let mut pos = start;
    while pos < end {
        match byte_at(bs, pos) {
            b'"' => return Some(pos),
            b'\\' if matches!(byte_at(bs, pos + 1), b'"' | b'\\') => pos += 2,
            b'\\' => return None,
            _ => pos += 1,
        }
    }
    None
}

pub fn setting<'w>(bs: &str, name: &str, words: &'w [Word]) -> Option<&'w Word> {
    words.iter().find(|w| w.key.is_some_and(|k| slice(bs, k) == name))
}

pub fn is_switch(name: &str) -> bool {
    matches!(name, "collapsed" | "hidden" | "site")
}

pub fn closer_name(bs: &str, line: &Line) -> Span {
    setting(bs, "end", &line.words).map_or(line.name, |w| w.value)
}

pub fn closes(bs: &str, pos: usize, end: usize, name: Span) -> bool {
    let after = pos + 5 + name.length();
    byte_at(bs, pos) == b'.'
        && starts_with(bs, pos, end, ".end ")
        && starts_with(bs, pos + 5, end, slice(bs, name))
        && is_blank(bs, after, end)
}

const fn environment(settings: &'static [&'static str]) -> Spec {
    Spec { argument: false, settings, body: Body::Cells }
}

pub fn spec_of(name: &str) -> Option<Spec> {
    Some(match name {
        "code" => Spec {
            argument: true,
            settings: &["name", "file", "mode", "collapsed", "hidden", "refs", "pad", "end"],
            body: Body::Verbatim,
        },
        "math" => Spec { argument: false, settings: &["name", "end"], body: Body::Verbatim },
        "quote" | "aside" | "note" | "tip" | "important" | "warning" | "caution" | "tabs" | "caption" | "contents" => {
            environment(&[])
        }
        "table" => environment(&["name"]),
        "tab" => environment(&["label"]),
        "fragment" => environment(&["name", "params"]),
        "footnote" => Spec { argument: true, ..environment(&[]) },
        "figure" => Spec { argument: true, settings: &["name", "width", "height"], body: Body::NoBody },
        "use" => Spec { argument: true, settings: &[], body: Body::NoBody },
        "print" => Spec { argument: true, settings: &["site"], body: Body::NoBody },
        _ => return None,
    })
}
