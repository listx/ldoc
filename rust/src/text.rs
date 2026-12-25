use memchr::{memchr, memchr3, memmem, memrchr};

#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub struct Span {
    pub start: usize,
    pub end: usize,
}

pub const fn span(start: usize, end: usize) -> Span {
    Span { start, end }
}

impl Span {
    pub fn length(self) -> usize {
        self.end.saturating_sub(self.start)
    }
}

pub fn byte_at(bs: &str, at: usize) -> u8 {
    bs.as_bytes().get(at).copied().unwrap_or(0)
}

pub fn slice(bs: &str, at: Span) -> &str {
    bs.get(at.start..at.end).unwrap_or("")
}

fn part(bs: &str, pos: usize, end: usize) -> &[u8] {
    bs.as_bytes().get(pos..end.min(bs.len())).unwrap_or(&[])
}

pub fn starts_with(bs: &str, pos: usize, end: usize, prefix: &str) -> bool {
    part(bs, pos, end).starts_with(prefix.as_bytes())
}

pub fn find_byte(bs: &str, pos: usize, end: usize, b: u8) -> Option<usize> {
    memchr(b, part(bs, pos, end)).map(|at| pos + at)
}

pub fn find_any(bs: &str, pos: usize, end: usize, a: u8, b: u8, c: u8) -> usize {
    memchr3(a, b, c, part(bs, pos, end)).map_or(end, |at| pos + at)
}

pub fn find_text(bs: &str, pos: usize, end: usize, needle: &str) -> Option<usize> {
    memmem::find(part(bs, pos, end), needle.as_bytes()).map(|at| pos + at)
}

pub fn skip_while(bs: &str, pos: usize, end: usize, keep: impl Fn(u8) -> bool) -> usize {
    pos + part(bs, pos, end).iter().take_while(|&&b| keep(b)).count()
}

pub fn skip_byte(bs: &str, pos: usize, end: usize, b: u8) -> usize {
    skip_while(bs, pos, end, |x| x == b)
}

pub fn line_end(bs: &str, pos: usize, end: usize) -> usize {
    find_byte(bs, pos, end, b'\n').unwrap_or(end)
}

pub fn line_start(bs: &str, pos: usize) -> usize {
    memrchr(b'\n', part(bs, 0, pos)).map_or(0, |at| at + 1)
}

pub fn trimmed_end(bs: &str, pos: usize, end: usize) -> usize {
    let blanks = part(bs, pos, end).iter().rev().take_while(|&&b| is_blank_byte(b));
    end - blanks.count()
}

pub fn count_lines(bs: &str, pos: usize, end: usize) -> usize {
    memchr::memchr_iter(b'\n', part(bs, pos, end)).count()
}

pub fn line_of(bs: &str, at: usize) -> usize {
    1 + count_lines(bs, 0, at)
}

pub fn characters(bs: &str, pos: usize, end: usize) -> usize {
    part(bs, pos, end).iter().filter(|&&b| b & 0xc0 != 0x80).count()
}

pub fn is_blank(bs: &str, pos: usize, end: usize) -> bool {
    part(bs, pos, end).iter().all(|&b| is_blank_byte(b))
}

pub fn is_blank_byte(b: u8) -> bool {
    b == b' ' || b == b'\t'
}

pub fn is_name_byte(b: u8) -> bool {
    b.is_ascii_lowercase() || b == b'-'
}
