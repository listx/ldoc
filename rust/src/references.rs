use rustc_hash::FxHashSet;

use crate::diagnostic::{Diagnostic, problem};
use crate::index::Index;
use crate::model::{Document, Fragment, Given, Kind, Mark};
use crate::path::beside;
use crate::target::Target;
use crate::text::Span;

pub fn reference_problems<'a>(index: &Index<'a>, d: &'a Document<'a>) -> Vec<Diagnostic> {
    let mut report = Report(Vec::new());
    let marks = d.all_marks();
    report.footnotes(d, &marks);
    for mark in &marks {
        if let Mark::Used(written, at, given) = mark {
            report.fragment_use(index, d, written, *at, given);
        }
    }
    report.parameters(d);
    report.contents(index, d);
    report.depths(d);
    for (what, at) in &d.prints {
        match &**what {
            "glossary" => {}
            "bibliography" => report.add("citation", *at, "citations are not supported yet"),
            _ => report.add("bad-print", *at, format!("ldoc can't print \"{what}\", only a glossary")),
        }
    }
    report.0
}

struct Report(Vec<Diagnostic>);

impl Report {
    fn add(&mut self, code: &'static str, at: Span, message: impl Into<String>) {
        self.0.push(problem(code, at.start, at.end, message));
    }

    fn footnotes(&mut self, d: &Document, marks: &[&Mark]) {
        if d.broken {
            return;
        }
        let mut used = FxHashSet::default();
        for mark in marks {
            let Mark::NoteRef(name, at) = mark else { continue };
            used.insert(*name);
            if d.find_name(name).is_none_or(|n| n.kind != Kind::Footnote) {
                self.add("unknown-footnote", *at, format!("there is no footnote \"{name}\" in this document"));
            }
        }
        for n in d.names.iter().filter(|n| n.kind == Kind::Footnote && !used.contains(&*n.name)) {
            self.add("unused-footnote", n.at, format!("nothing refers to the footnote \"{}\"", n.name));
        }
    }

    fn fragment_use<'a>(&mut self, index: &Index<'a>, d: &'a Document<'a>, written: &str, at: Span, given: &[Given]) {
        match index.resolve_name(d, written) {
            Target::Broken(code, message) => self.add(code, at, message),
            Target::ToName(e, n) => match e.fragment_named(n) {
                None => self.add("wrong-kind", at,
                    format!("\"{}\" is a {}, not a fragment", n.name, n.kind.name())),
                Some(f) => self.arguments(f, at, given),
            },
            _ => {}
        }
    }

    fn arguments(&mut self, f: &Fragment, at: Span, given: &[Given]) {
        for g in given.iter().filter(|g| !f.parameters.iter().any(|p| p == g.name)) {
            self.add("unknown-parameter", g.at, format!("this fragment has no parameter \"{}\"", g.name));
        }
        for p in f.parameters.iter().filter(|p| !given.iter().any(|g| g.name == **p)) {
            self.add("missing-parameter", at, format!("the parameter \"{p}\" has no value"));
        }
    }

    fn parameters(&mut self, d: &Document) {
        for mark in &d.marks {
            let marks = match mark {
                Mark::Used(_, _, given) => given.iter().flat_map(|g| &g.marks).collect(),
                _ => vec![mark],
            };
            for mark in marks {
                if let Mark::Hole(_, at) = mark {
                    self.add("stray-parameter", *at, "a parameter can only stand inside a fragment");
                }
            }
        }
        for f in &d.fragments {
            for mark in &f.marks {
                if let Mark::Hole(name, at) = mark && !f.parameters.iter().any(|p| p == name) {
                    self.add("unknown-parameter", *at,
                        format!("\"{name}\" is not in the \"params\" of this fragment"));
                }
            }
        }
    }

    fn contents(&mut self, index: &Index, d: &Document) {
        let [at, more @ ..] = &d.contents[..] else { return };
        if d.home.rsplit('/').next() != Some("index.ldoc") {
            return self.add("stray-contents", *at, "only a file named \"index.ldoc\" can hold \"contents\"");
        }
        for at in more {
            self.add("stray-contents", *at, "a document can hold only one \"contents\"");
        }
        for (written, at) in d.entries.iter().filter(|_| index.whole) {
            let file = entry_file(written);
            if beside(d.home, &file).is_none_or(|path| !index.homes.contains_key(&*path)) {
                self.add("unknown-document", *at, format!("there is no document \"{file}\" in this project"));
            }
        }
    }

    fn depths(&mut self, d: &Document) {
        let mut too_deep = |what, most: usize, at| {
            self.add("too-deep", at, format!("this document allows {what} only down to level {most}"));
        };
        if let Some(most) = d.heading_depth {
            d.sections().filter(|s| most < s.level).for_each(|s| too_deep("headings", most, s.at));
        }
        if let Some(most) = d.list_depth {
            d.lists.iter().filter(|l| most < l.0).for_each(|l| too_deep("lists", most, l.1));
        }
    }
}

pub fn entry_file(written: &str) -> String {
    if written.ends_with('/') { format!("{written}index.ldoc") } else { written.into() }
}
