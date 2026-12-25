use crate::model::{Kind, Section};
use crate::text::*;

pub fn page_path(home: &str) -> String {
    format!("{}.html", home.get(..home.len().saturating_sub(5)).unwrap_or(home))
}

pub fn relative(from: &str, to: &str) -> String {
    if from == to {
        return String::new();
    }
    let same = from.bytes().zip(to.bytes()).take_while(|(a, b)| a == b && *a != 0).count();
    let shared = from[..from.floor_char_boundary(same)].rfind('/').map_or(0, |at| at + 1);
    let mut out = "../".repeat(from[shared..].matches('/').count());
    encode(&mut out, '%', b"-./_~", &to[shared..]);
    out
}

fn encode(out: &mut String, sign: char, stays: &[u8], s: &str) {
    const DIGITS: &[u8; 16] = b"0123456789ABCDEF";
    let mut start = 0;
    for (i, &b) in s.as_bytes().iter().enumerate() {
        if !b.is_ascii_alphanumeric() && !stays.contains(&b) {
            out.push_str(slice(s, span(start, i)));
            out.extend([sign, DIGITS[b as usize >> 4] as char, DIGITS[b as usize & 15] as char]);
            start = i + 1;
        }
    }
    out.push_str(slice(s, span(start, s.len())));
}

fn named(prefix: &str, name: &str) -> String {
    let mut out = String::from(prefix);
    encode(&mut out, '_', b"-.:", name);
    out
}

pub fn section_anchor(s: &Section) -> String {
    if s.level <= 1 { String::new() } else { format!("h-{}", s.id.unwrap_or("")) }
}

pub fn name_anchor(kind: Kind, number: usize, name: &str) -> String {
    let counted = |prefix: &str| {
        if name.is_empty() { format!("{prefix}{number}") } else { named(&format!("{prefix}{number}-"), name) }
    };
    match kind {
        Kind::Chunk => named("b-", name),
        Kind::Figure => counted("fig-"),
        Kind::Table => counted("tbl-"),
        Kind::Equation => counted("eq-"),
        Kind::Term => named("glossary-", name),
        Kind::Footnote => named("footnote-", name),
        Kind::Fragment => String::new(),
        Kind::LineLabel => named("ll--", name) + "-",
    }
}

pub fn use_anchor(chunk: &str, used: &str, times: usize) -> String {
    if times <= 1 { format!("lb-{chunk}~{used}") } else { format!("lb-{chunk}~{used}~{times}") }
}

pub fn link_anchor(number: usize) -> String {
    format!("linkNumber-{number}")
}
