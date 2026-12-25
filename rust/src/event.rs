use crate::diagnostic::{Diagnostic, problem};
use crate::text::Span;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Node {
    Paragraph,
    Comment,
    Heading(usize, usize),
    UnorderedList,
    OrderedList,
    Glossary,
    Item,
    TermName,
    Environment(Span),
    Row,
    Cell,
    Bold,
    Italic,
    Link(Span),
    Argument(Span),
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Event {
    Open(Node),
    Close,
    Text(Span),
    Escaped(usize),
    Break,
    Code(Span),
    Math(Span),
    Equation(Span),
    FootnoteRef(Span),
    Parameter(Span),
    Id(Span),
    Meta(Span, Span),
    Setting(Span),
    Raw(Span),
    Ref(Span),
    Label(Span),
    Separator,
    Entry(Span),
}

#[derive(Clone, Debug, Default)]
pub struct Log {
    pub events: Vec<Event>,
    pub problems: Vec<Diagnostic>,
}

impl Log {
    pub fn emit(&mut self, e: Event) {
        self.events.push(e);
    }

    pub fn report(&mut self, code: &'static str, start: usize, end: usize, message: impl Into<String>) {
        self.problems.push(problem(code, start, end, message));
    }
}

pub fn enclosed(es: &[Event]) -> (&[Event], &[Event]) {
    let mut depth = 0;
    for (i, e) in es.iter().enumerate() {
        match e {
            Event::Open(_) => depth += 1,
            Event::Close if depth == 0 => return (&es[..i], &es[i + 1..]),
            Event::Close => depth -= 1,
            _ => {}
        }
    }
    (es, &[])
}
