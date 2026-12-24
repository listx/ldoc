use rustc_hash::{FxHashMap, FxHashSet};

use crate::index::Index;
use crate::model::{Document, Given, Kind, Mark, Section};
use crate::target::Target;
use crate::text::Span;

pub struct Numbered<'a> {
    pub kind: Kind,
    pub number: usize,
    pub name: Option<&'a str>,
    pub from: &'a Document<'a>,
    pub at: Span,
}

pub struct Note<'a> {
    pub number: usize,
    pub name: &'a str,
    pub from: &'a Document<'a>,
}

pub struct NumberedLink<'a> {
    pub number: usize,
    pub written: &'a str,
    pub from: &'a Document<'a>,
    pub at: Span,
}

#[derive(Default)]
pub struct Numbers<'a> {
    levels: Vec<usize>,
    pub sections: Vec<(&'a Section<'a>, String)>,
    pub things: Vec<Numbered<'a>>,
    pub notes: Vec<Note<'a>>,
    pub links: Vec<NumberedLink<'a>>,
}

#[derive(Clone, Copy)]
struct Context<'a> {
    document: &'a Document<'a>,
    reader: &'a Document<'a>,
    given: &'a [Given<'a>],
}

impl<'a> Numbers<'a> {
    pub fn of(index: &Index<'a>, d: &'a Document<'a>) -> Numbers<'a> {
        let mut n = Numbers::default();
        n.count(index, Context { document: d, reader: d, given: &[] }, &d.marks);
        n
    }

    fn count(&mut self, index: &Index<'a>, c: Context<'a>, marks: &'a [Mark<'a>]) {
        for mark in marks {
            match mark {
                Mark::Titled(s) => self.count_section(s),
                Mark::Counted(kind, name, at) => {
                    let last = self.things.iter().rev().find(|t| t.kind == *kind);
                    let number = last.map_or(1, |t| t.number + 1);
                    let name = name.as_deref();
                    self.things.push(Numbered { kind: *kind, number, name, from: c.document, at: *at });
                }
                Mark::NoteRef(name, _) => self.count_note(c.document, name),
                Mark::LinkTo(written, at) => {
                    let number = self.links.len() + 1;
                    self.links.push(NumberedLink { number, written, from: c.document, at: *at });
                }
                Mark::Used(written, _, given) => {
                    if let Target::ToName(d, f) = index.resolve_name(c.document, written)
                        && let Some(fragment) = d.fragment_named(f)
                    {
                        self.count(index, Context { document: d, reader: c.document, given }, &fragment.marks);
                    }
                }
                Mark::Hole(name, _) => {
                    if let Some(g) = c.given.iter().find(|g| g.name == *name) {
                        self.count(index, Context { document: c.reader, reader: c.reader, given: &[] }, &g.marks);
                    }
                }
            }
        }
    }

    fn count_section(&mut self, s: &'a Section<'a>) {
        if s.level <= 1 {
            return self.sections.push((s, String::new()));
        }
        let depth = s.level - 1;
        if self.levels.len() < depth {
            self.levels.resize(depth, 1);
        } else {
            self.levels.truncate(depth);
            self.levels[depth - 1] += 1;
        }
        let number = self.levels.iter().map(usize::to_string).collect::<Vec<_>>().join(".");
        self.sections.push((s, number));
    }

    fn count_note(&mut self, from: &'a Document<'a>, name: &'a str) {
        if !self.notes.iter().any(|t| t.name == name && t.from.number == from.number) {
            self.notes.push(Note { number: self.notes.len() + 1, name, from });
        }
    }
}

pub struct Backlink<'a> {
    pub from: &'a Document<'a>,
    pub number: usize,
    pub section: String,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub enum Key<'a> {
    Section(usize, usize),
    Name(usize, &'a str),
}

pub fn section_key<'a>(d: &Document, s: &Section) -> Key<'a> {
    Key::Section(d.number, s.at.start)
}

pub fn target_key<'a>(target: &Target<'a>) -> Option<Key<'a>> {
    match target {
        Target::ToSection(d, s) => Some(section_key(d, s)),
        Target::ToName(d, n) => Some(Key::Name(d.number, &n.name)),
        _ => None,
    }
}

pub type Backlinks<'a> = FxHashMap<Key<'a>, Vec<Backlink<'a>>>;

pub fn backlinks<'a, 'n>(index: &Index<'a>,
    all: impl Iterator<Item = (&'a Document<'a>, &'n Numbers<'a>)>) -> Backlinks<'a>
where
    'a: 'n,
{
    let mut found = Backlinks::default();
    for (d, n) in all {
        let mut seen = FxHashSet::default();
        let mut sections = n.sections.iter().peekable();
        let mut here = String::new();
        for l in &n.links {
            if !seen.insert((l.from.number, l.at.start)) {
                continue;
            }
            let inside = l.from.number == d.number;
            while inside && let Some((s, number)) = sections.next_if(|(s, _)| s.at.start <= l.at.start) {
                here = if number.is_empty() { String::new() } else { format!("{number} {}", s.title) };
            }
            if let Some(key) = target_key(&index.resolve(l.from, l.written)) {
                let section = if inside { here.clone() } else { String::new() };
                found.entry(key).or_default().push(Backlink { from: d, number: l.number, section });
            }
        }
    }
    found
}
