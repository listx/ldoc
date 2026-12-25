use crate::event::{Event, Log, Node};
use crate::text::*;

pub fn inline(bs: &str, pos: usize, end: usize, log: &mut Log) {
    walk(bs, "", pos, end, log);
}

fn emit_text(from: usize, to: usize, log: &mut Log) {
    if from < to {
        log.emit(Event::Text(span(from, to)));
    }
}

fn walk(bs: &str, outer: &str, start: usize, end: usize, log: &mut Log) {
    let (mut from, mut at) = (start, start);
    loop {
        let pos = find_any(bs, at, end, b'<', b'\\', b'`');
        if end <= pos {
            return emit_text(from, end, log);
        }
        match byte_at(bs, pos) {
            b'\\' if pos + 1 < end && byte_at(bs, pos + 1).is_ascii_punctuation() => {
                emit_text(from, pos, log);
                log.emit(Event::Escaped(pos + 1));
                (from, at) = (pos + 2, pos + 2);
            }
            b'\\' => {
                log.report("backslash", pos, pos + 1,
                    r#"a backslash must stand in front of a punctuation character (write "\\" for a backslash)"#);
                at = pos + 1;
            }
            b'`' => {
                let Some(close) = find_byte(bs, pos + 1, end, b'`') else {
                    log.report("unclosed-code-span", pos, end, "this code span is not closed on its line");
                    return emit_text(from, end, log);
                };
                emit_text(from, pos, log);
                log.emit(Event::Code(span(pos + 1, close)));
                (from, at) = (close + 1, close + 1);
            }
            _ if starts_element(bs, pos, end) => match element(bs, outer, from, pos, end, log) {
                Some(after) => (from, at) = (after, after),
                None => return,
            },
            _ => at = pos + 1,
        }
    }
}

fn starts_element(bs: &str, pos: usize, end: usize) -> bool {
    starts_with(bs, pos, end, "<#")
}

struct Frame {
    tag: Span,
    content: Span,
    after: usize,
}

enum Shape {
    Whole(Frame),
    Hollow(usize),
    Unclosed,
}

fn shape(bs: &str, pos: usize, end: usize) -> Shape {
    let signs_end = skip_byte(bs, pos + 1, end, b'#');
    let tag_end = skip_while(bs, signs_end, end, |b| b.is_ascii_lowercase());
    let signs = signs_end - (pos + 1);
    if end <= tag_end || byte_at(bs, tag_end) != b' ' {
        return Shape::Unclosed;
    }
    match find_closer(bs, tag_end, end, signs) {
        None => Shape::Unclosed,
        Some(at) if at <= tag_end => Shape::Hollow(at + signs + 2),
        Some(at) => Shape::Whole(Frame {
            tag: span(signs_end, tag_end),
            content: span(tag_end + 1, at),
            after: at + signs + 2,
        }),
    }
}

fn find_closer(bs: &str, low: usize, end: usize, signs: usize) -> Option<usize> {
    let mut pos = low;
    while let Some(at) = find_byte(bs, pos, end, b'>') {
        if low + signs < at {
            let from = at - signs - 1;
            if byte_at(bs, from) == b' ' && skip_byte(bs, from + 1, at, b'#') == at {
                return Some(from);
            }
        }
        pos = at + 1;
    }
    None
}

fn element(bs: &str, outer: &str, from: usize, pos: usize, end: usize, log: &mut Log) -> Option<usize> {
    match shape(bs, pos, end) {
        Shape::Unclosed => {
            log.report("unclosed-element", pos, end, unclosed(bs, outer, pos, end));
            emit_text(from, end, log);
            None
        }
        Shape::Hollow(after) => {
            emit_text(from, pos, log);
            log.report("empty-element", pos, after, "this element has no content");
            Some(after)
        }
        Shape::Whole(f) => {
            emit_text(from, pos, log);
            if !tagged(bs, &f, log) {
                log.report("unknown-tag", pos, f.after, format!("unknown tag \"{}\"", slice(bs, f.tag)));
                log.emit(Event::Text(span(pos, f.after)));
            }
            Some(f.after)
        }
    }
}

fn tagged(bs: &str, f: &Frame, log: &mut Log) -> bool {
    let s = f.content;
    match slice(bs, f.tag) {
        "" => link(bs, s, log),
        "b" => styled(bs, Node::Bold, "the bold text", s, log),
        "i" => styled(bs, Node::Italic, "the italic text", s, log),
        "code" => log.emit(Event::Code(s)),
        "m" => log.emit(Event::Math(s)),
        "eq" => log.emit(Event::Equation(s)),
        "fn" => log.emit(Event::FootnoteRef(s)),
        "param" => log.emit(Event::Parameter(s)),
        "cite" => {
            log.report("citation", s.start, s.end, "citations are not supported yet");
            log.emit(Event::Text(s));
        }
        _ => return false,
    }
    true
}

fn styled(bs: &str, node: Node, outer: &str, s: Span, log: &mut Log) {
    log.emit(Event::Open(node));
    walk(bs, outer, s.start, s.end, log);
    log.emit(Event::Close);
}

fn link(bs: &str, s: Span, log: &mut Log) {
    let (target, after) = if byte_at(bs, s.start) == b'{' {
        match find_byte(bs, s.start, s.end, b'}') {
            Some(close) if s.start + 1 < close && (close + 1 == s.end || byte_at(bs, close + 1) == b' ') => {
                (span(s.start + 1, close), close + 1)
            }
            _ => return bad_target(s, "a target in braces ends with a brace, followed by a space or the end of the link", log),
        }
    } else {
        let end = skip_while(bs, s.start, s.end, |b| b != b' ');
        if end == s.start {
            return bad_target(s, "a link's target must follow its opening signs after one space", log);
        }
        (span(s.start, end), end)
    };
    log.emit(Event::Open(Node::Link(target)));
    walk(bs, "the link", after + 1, s.end, log);
    log.emit(Event::Close);
}

fn bad_target(s: Span, message: &str, log: &mut Log) {
    log.report("bad-target", s.start, s.end, message);
    log.emit(Event::Text(s));
}

pub fn find_outside(bs: &str, start: usize, end: usize, needle: &str) -> Option<usize> {
    let mut pos = start;
    while pos < end {
        pos = match byte_at(bs, pos) {
            b'\\' => pos + 2,
            b'`' => find_byte(bs, pos + 1, end, b'`')? + 1,
            _ if starts_element(bs, pos, end) => match shape(bs, pos, end) {
                Shape::Unclosed => return None,
                Shape::Hollow(after) => after,
                Shape::Whole(f) => f.after,
            },
            _ if starts_with(bs, pos, end, needle) => return Some(pos),
            _ => pos + 1,
        }
    }
    None
}

fn unclosed(bs: &str, outer: &str, pos: usize, end: usize) -> String {
    let signs_end = skip_byte(bs, pos + 1, end, b'#');
    let tag = span(signs_end, skip_while(bs, signs_end, end, |b| b.is_ascii_lowercase()));
    let name = match slice(bs, tag) {
        "" => "link",
        "b" => "bold text",
        "i" => "italic text",
        _ => "element",
    };
    if outer.is_empty() {
        "this element is not closed on its line".into()
    } else {
        format!("this {name} is not closed inside {outer} (give the outer element more \"#\" signs)")
    }
}
