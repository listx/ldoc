use std::borrow::Cow;

use rustc_hash::FxHashMap;

use crate::diagnostic::{Diagnostic, problem};
use crate::event::{Event, Log, Node};
use crate::parser::parse_document;
use crate::text::*;

pub type Str<'s> = Cow<'s, str>;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Kind {
    Chunk,
    Figure,
    Table,
    Equation,
    Term,
    Footnote,
    Fragment,
    LineLabel,
}

impl Kind {
    pub fn name(self) -> &'static str {
        match self {
            Kind::Chunk => "chunk",
            Kind::Figure => "figure",
            Kind::Table => "table",
            Kind::Equation => "equation",
            Kind::Term => "term",
            Kind::Footnote => "footnote",
            Kind::Fragment => "fragment",
            Kind::LineLabel => "line label",
        }
    }
}

#[derive(Clone, Debug)]
pub struct Named<'s> {
    pub name: Str<'s>,
    pub kind: Kind,
    pub at: Span,
    /// The place of the chunk in `chunks`, if this is the name of one.
    pub chunk: Option<usize>,
}

#[derive(Clone, Debug)]
pub struct Section<'s> {
    pub level: usize,
    pub at: Span,
    pub id: Option<&'s str>,
    pub title: String,
}

#[derive(Clone, Debug)]
pub struct Given<'s> {
    pub name: &'s str,
    pub at: Span,
    pub marks: Vec<Mark<'s>>,
}

#[derive(Clone, Debug)]
pub enum Mark<'s> {
    Titled(Section<'s>),
    Counted(Kind, Option<Str<'s>>, Span),
    NoteRef(&'s str, Span),
    LinkTo(&'s str, Span),
    Used(Str<'s>, Span, Vec<Given<'s>>),
    Hole(&'s str, Span),
}

#[derive(Clone, Copy, Debug)]
pub enum Part<'s> {
    Written(Span),
    Referred(&'s str, Span),
    Labeled(Span),
}

#[derive(Clone, Debug)]
pub struct Chunk<'s> {
    pub name: Option<Str<'s>>,
    pub at: Span,
    pub language: Str<'s>,
    pub file: Option<(Str<'s>, Span)>,
    pub mode: Option<Str<'s>>,
    pub pad: bool,
    pub is_hidden: bool,
    pub parts: Vec<Part<'s>>,
}

impl<'s> Chunk<'s> {
    pub fn refs(&self) -> impl Iterator<Item = (&'s str, Span)> {
        self.parts.iter().filter_map(|p| match *p {
            Part::Referred(name, at) => Some((name, at)),
            _ => None,
        })
    }
}

#[derive(Clone, Debug)]
pub struct Fragment<'s> {
    pub at: Span,
    pub parameters: Vec<String>,
    pub marks: Vec<Mark<'s>>,
}

#[derive(Clone, Copy, Debug)]
pub struct Alias<'s> {
    pub name: &'s str,
    pub id: &'s str,
    pub at: Span,
}

#[derive(Debug)]
pub struct Input {
    pub path: String,
    pub home: String,
    pub original: String,
    pub repaired: Option<String>,
    pub problems: Vec<Diagnostic>,
    pub chosen: bool,
}

#[derive(Debug, Default)]
pub struct Document<'s> {
    pub path: &'s str,
    pub home: &'s str,
    pub original: &'s str,
    pub source: &'s str,
    /// The place of the document in the index.
    pub number: usize,
    pub usable: bool,
    pub broken: bool,
    pub events: Vec<Event>,
    pub names: Vec<Named<'s>>,
    pub table: FxHashMap<Str<'s>, usize>,
    pub chunks: Vec<Chunk<'s>>,
    pub fragments: Vec<Fragment<'s>>,
    pub aliases: Vec<Alias<'s>>,
    pub heading_depth: Option<usize>,
    pub list_depth: Option<usize>,
    pub pad: bool,
    pub is_draft: bool,
    pub lists: Vec<(usize, Span)>,
    pub images: Vec<(Str<'s>, Span)>,
    pub prints: Vec<(Str<'s>, Span)>,
    pub contents: Vec<Span>,
    pub entries: Vec<(&'s str, Span)>,
    pub marks: Vec<Mark<'s>>,
    pub problems: Vec<Diagnostic>,
}

impl<'s> Document<'s> {
    pub fn sections(&self) -> impl Iterator<Item = &Section<'s>> {
        self.marks.iter().filter_map(|m| match m {
            Mark::Titled(s) => Some(s),
            _ => None,
        })
    }

    pub fn find_name(&self, name: &str) -> Option<&Named<'s>> {
        self.table.get(name).map(|&i| &self.names[i])
    }

    pub fn fragment_named(&self, n: &Named) -> Option<&Fragment<'s>> {
        self.fragments.iter().find(|f| f.at.start == n.at.start)
    }

    pub fn all_marks(&self) -> Vec<&Mark<'s>> {
        let mut all = Vec::new();
        add_marks(&self.marks, &mut all);
        for f in &self.fragments {
            add_marks(&f.marks, &mut all);
        }
        all
    }

    pub fn place_text(&self, at: usize) -> String {
        format!("{}:{}", self.path, line_of(self.source, at))
    }
}

fn add_marks<'a, 's>(marks: &'a [Mark<'s>], all: &mut Vec<&'a Mark<'s>>) {
    for m in marks {
        all.push(m);
        if let Mark::Used(_, _, given) = m {
            for g in given {
                add_marks(&g.marks, all);
            }
        }
    }
}

enum Frame<'s> {
    Plain,
    InList,
    InTitle(usize, Span),
    InTerm(usize),
    InChunk(Chunk<'s>),
    InFragment(Span, Vec<String>),
    InUse(Str<'s>, Span),
    InArgument(&'s str, Span),
}

struct Draft<'s> {
    document: Document<'s>,
    frames: Vec<Frame<'s>>,
    outer: Vec<Vec<Mark<'s>>>,
    words: Option<String>,
    given: Vec<Given<'s>>,
    parts: Vec<Part<'s>>,
}

pub fn read_document(input: &Input) -> Document<'_> {
    let source = input.repaired.as_deref().unwrap_or(&input.original);
    let Log { events, problems: mut found } = parse_document(source);
    let usable = input.problems.is_empty();
    let document = Document {
        path: &input.path,
        home: &input.home,
        original: &input.original,
        source,
        usable,
        broken: !usable || found.iter().any(|d| d.code != "missing-id"),
        pad: true,
        ..Document::default()
    };
    let mut draft = Draft {
        document, frames: Vec::new(), outer: Vec::new(), words: None, given: Vec::new(), parts: Vec::new(),
    };
    draft.fill(&events);
    let mut d = draft.document;
    d.events = events;
    let repeats = name_table(&mut d);
    if usable {
        // The newest problems come first, as in the version that is written in Cinch.
        found.reverse();
        found.extend(d.problems.drain(..).rev());
        found.extend(d.names.iter().filter_map(bad_name));
        found.extend(repeats.into_iter().rev());
        d.problems = found;
    } else {
        d.problems = input.problems.clone();
    }
    d
}

fn name_table(d: &mut Document) -> Vec<Diagnostic> {
    let mut repeats = Vec::new();
    for (i, n) in d.names.iter().enumerate() {
        match d.table.get(&n.name) {
            None => {
                d.table.insert(n.name.clone(), i);
            }
            Some(&first) => {
                let first = &d.names[first];
                repeats.push(problem("duplicate-name", n.at.start, n.at.end, format!(
                    "\"{}\" is already the name of a {} in line {}",
                    n.name, first.kind.name(), line_of(d.source, first.at.start))));
            }
        }
    }
    repeats
}

fn bad_name(n: &Named) -> Option<Diagnostic> {
    let name = &*n.name;
    let why = if name.is_empty() {
        "a name holds at least one character".into()
    } else if name.starts_with(' ') || name.ends_with(' ') {
        "a name can't start or end with a space".into()
    } else {
        let sign = ["::", "<<", ">>", "{", "}"].into_iter().find(|s| name.contains(s))?;
        format!("a name can't hold \"{sign}\"")
    };
    Some(problem("bad-name", n.at.start, n.at.end, why))
}

impl<'s> Draft<'s> {
    fn cut(&self, at: Span) -> &'s str {
        slice(self.document.source, at)
    }

    fn add_name(&mut self, kind: Kind, name: Str<'s>, at: Span) {
        if self.frames.iter().any(|f| matches!(f, Frame::InFragment(..))) {
            self.document.problems.push(problem("bad-fragment", at.start, at.end,
                format!("a fragment can't hold a {}, because it has a name", kind.name())));
        }
        let chunk = (kind == Kind::Chunk).then_some(self.document.chunks.len());
        self.document.names.push(Named { name, kind, at, chunk });
    }

    fn add_mark(&mut self, m: Mark<'s>) {
        self.document.marks.push(m);
    }

    fn fill(&mut self, events: &[Event]) {
        let mut es = events;
        while let [e, rest @ ..] = es {
            es = rest;
            match *e {
                Event::Open(node) => es = self.open_node(node, rest),
                Event::Close => self.close_frame(),
                Event::Id(s) => {
                    let id = self.cut(s);
                    if let Some(Mark::Titled(section)) = self.document.marks.last_mut() {
                        section.id = Some(id);
                    }
                }
                Event::Raw(s) => self.parts.push(Part::Written(s)),
                Event::Ref(s) => self.parts.push(Part::Referred(self.cut(s), s)),
                Event::Label(s) => {
                    self.parts.push(Part::Labeled(s));
                    self.add_name(Kind::LineLabel, self.cut(s).into(), s);
                }
                Event::FootnoteRef(s) => self.add_mark(Mark::NoteRef(self.cut(s), s)),
                Event::Parameter(s) => self.add_mark(Mark::Hole(self.cut(s), s)),
                Event::Entry(s) => self.document.entries.push((self.cut(s), s)),
                Event::Meta(key, value) => self.metadata(key, value),
                _ => {
                    let source = self.document.source;
                    if let Some(words) = &mut self.words {
                        words.push_str(word_of(source, e));
                    }
                }
            }
        }
    }

    fn metadata(&mut self, key: Span, value: Span) {
        let d = &mut self.document;
        let text = slice(d.source, value);
        match slice(d.source, key) {
            "alias" => {
                let mut words = text.split_ascii_whitespace();
                let name = words.next().unwrap_or("");
                let at = span(value.start, value.start + name.len());
                d.aliases.push(Alias { name, id: words.next().unwrap_or(""), at });
            }
            "heading-depth" => d.heading_depth = Some(depth_in(text)),
            "list-depth" => d.list_depth = Some(depth_in(text)),
            "pad" => d.pad = false,
            "draft" => d.is_draft = true,
            _ => {}
        }
    }

    fn open_node<'e>(&mut self, node: Node, rest: &'e [Event]) -> &'e [Event] {
        match node {
            Node::Heading(level, pos) => {
                let source = self.document.source;
                self.words = Some(String::new());
                self.frames.push(Frame::InTitle(level, span(pos, line_end(source, pos, source.len()))));
            }
            Node::TermName => {
                self.words = Some(String::new());
                self.frames.push(Frame::InTerm(first_place(rest)));
            }
            Node::Link(target) => {
                self.add_mark(Mark::LinkTo(self.cut(target), target));
                self.frames.push(Frame::Plain);
            }
            Node::Argument(name) => {
                self.outer.push(std::mem::take(&mut self.document.marks));
                self.frames.push(Frame::InArgument(self.cut(name), name));
            }
            Node::UnorderedList | Node::OrderedList | Node::Glossary => {
                let depth = 1 + self.frames.iter().filter(|f| matches!(f, Frame::InList)).count();
                let at = first_place(rest);
                self.document.lists.push((depth, span(at, at + 1)));
                self.frames.push(Frame::InList);
            }
            Node::Environment(name) => {
                let (given, after) = settings(self.document.source, rest);
                self.open_environment(self.cut(name), name, &given);
                return after;
            }
            _ => self.frames.push(Frame::Plain),
        }
        rest
    }

    fn open_environment(&mut self, kind: &str, at: Span, given: &[Setting<'s>]) {
        let argument = argument_in(given);
        let name = setting_of("name", given);
        let frame = match kind {
            "code" => {
                self.parts = Vec::new();
                if let Some(g) = name {
                    self.add_name(Kind::Chunk, g.value.clone(), g.at);
                }
                Frame::InChunk(Chunk {
                    name: name.map(|g| g.value.clone()),
                    at,
                    language: argument.map(|g| g.value.clone()).unwrap_or_default(),
                    file: setting_of("file", given).map(|g| (g.value.clone(), g.at)),
                    mode: setting_of("mode", given).map(|g| g.value.clone()),
                    pad: self.document.pad && setting_of("pad", given).is_none(),
                    is_hidden: switched("hidden", given),
                    parts: Vec::new(),
                })
            }
            "figure" => {
                self.document.images.extend(argument.map(|g| (g.value.clone(), g.at)));
                self.counted(Kind::Figure, name, at)
            }
            "table" => self.counted(Kind::Table, name, at),
            "math" if name.is_some() => self.counted(Kind::Equation, name, at),
            "footnote" => {
                if let Some(g) = argument {
                    self.add_name(Kind::Footnote, g.value.clone(), g.at);
                }
                Frame::Plain
            }
            "fragment" => {
                let words = setting_of("params", given).map_or("", |g| &g.value);
                let parameters = words.split(' ').filter(|w| !w.is_empty()).map(String::from).collect();
                if let Some(g) = name {
                    self.add_name(Kind::Fragment, g.value.clone(), g.at);
                }
                self.outer.push(std::mem::take(&mut self.document.marks));
                Frame::InFragment(name.map_or(at, |g| g.at), parameters)
            }
            "use" => {
                self.given = Vec::new();
                argument.map_or(Frame::Plain, |g| Frame::InUse(g.value.clone(), g.at))
            }
            "contents" => {
                self.document.contents.push(at);
                Frame::Plain
            }
            "print" => {
                self.document.prints.extend(argument.map(|g| (g.value.clone(), g.at)));
                Frame::Plain
            }
            _ => Frame::Plain,
        };
        self.frames.push(frame);
    }

    fn counted(&mut self, kind: Kind, name: Option<&Setting<'s>>, at: Span) -> Frame<'s> {
        if let Some(g) = name {
            self.add_name(kind, g.value.clone(), g.at);
        }
        self.add_mark(Mark::Counted(kind, name.map(|g| g.value.clone()), at));
        Frame::Plain
    }

    fn leave(&mut self) -> Vec<Mark<'s>> {
        let outer = self.outer.pop().unwrap_or_default();
        std::mem::replace(&mut self.document.marks, outer)
    }

    fn close_frame(&mut self) {
        match self.frames.pop() {
            None | Some(Frame::Plain | Frame::InList) => {}
            Some(Frame::InTitle(level, at)) => {
                let title = self.words.take().unwrap_or_default();
                self.add_mark(Mark::Titled(Section { level, at, id: None, title }));
            }
            Some(Frame::InTerm(start)) => {
                let name = self.words.take().unwrap_or_default();
                self.add_name(Kind::Term, name.into(), span(start, start + 1));
            }
            Some(Frame::InChunk(chunk)) => {
                let parts = std::mem::take(&mut self.parts);
                self.document.chunks.push(Chunk { parts, ..chunk });
            }
            Some(Frame::InFragment(at, parameters)) => {
                let marks = self.leave();
                self.document.fragments.push(Fragment { at, parameters, marks });
            }
            Some(Frame::InUse(name, at)) => {
                let given = std::mem::take(&mut self.given);
                self.add_mark(Mark::Used(name, at, given));
            }
            Some(Frame::InArgument(name, at)) => {
                let marks = self.leave();
                self.given.push(Given { name, at, marks });
            }
        }
    }
}

fn depth_in(text: &str) -> usize {
    text.parse().unwrap_or(usize::MAX)
}

pub fn word_of<'s>(bs: &'s str, e: &Event) -> &'s str {
    match *e {
        Event::Text(s) | Event::Code(s) | Event::Math(s) | Event::Equation(s) => slice(bs, s),
        Event::Escaped(at) => slice(bs, span(at, at + 1)),
        Event::Break => " ",
        _ => "",
    }
}

pub fn first_place(es: &[Event]) -> usize {
    let place = |e: &Event| match *e {
        Event::Text(s) | Event::Code(s) | Event::Math(s) | Event::Equation(s) | Event::FootnoteRef(s)
        | Event::Parameter(s) | Event::Open(Node::Link(s)) => Some(s.start),
        Event::Escaped(at) => Some(at),
        _ => None,
    };
    es.iter().find_map(place).unwrap_or(0)
}

#[derive(Clone, Debug)]
pub struct Setting<'s> {
    pub key: &'s str,
    pub value: Str<'s>,
    pub at: Span,
}

pub fn settings<'s, 'e>(bs: &'s str, es: &'e [Event]) -> (Vec<Setting<'s>>, &'e [Event]) {
    let (mut given, mut rest) = (Vec::new(), es);
    while let [Event::Setting(s), after @ ..] = rest {
        given.push(setting_in(bs, *s));
        rest = after;
    }
    (given, rest)
}

fn setting_in(bs: &str, s: Span) -> Setting<'_> {
    let key_end = skip_while(bs, s.start, s.end, is_name_byte);
    let has_key = s.start < key_end && key_end < s.end && byte_at(bs, key_end) == b'=';
    let (key, start) = if has_key { (slice(bs, span(s.start, key_end)), key_end + 1) } else { ("", s.start) };
    if byte_at(bs, start) != b'"' {
        return Setting { key, value: slice(bs, span(start, s.end)).into(), at: span(start, s.end) };
    }
    let at = span(start + 1, s.end - 1);
    Setting { key, value: unescaped(slice(bs, at)), at }
}

fn unescaped(s: &str) -> Str<'_> {
    if !s.contains('\\') {
        return s.into();
    }
    let mut out = String::with_capacity(s.len());
    let mut chars = s.chars();
    while let Some(c) = chars.next() {
        out.extend(if c == '\\' { chars.next() } else { Some(c) });
    }
    out.into()
}

pub fn setting_of<'g, 's>(key: &str, given: &'g [Setting<'s>]) -> Option<&'g Setting<'s>> {
    given.iter().find(|g| g.key == key)
}

pub fn switched(name: &str, given: &[Setting]) -> bool {
    given.iter().any(|g| g.key.is_empty() && g.value == name)
}

pub fn argument_in<'g, 's>(given: &'g [Setting<'s>]) -> Option<&'g Setting<'s>> {
    given.first().filter(|g| g.key.is_empty())
}
