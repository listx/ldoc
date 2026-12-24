use rustc_hash::{FxHashMap, FxHashSet};

use crate::diagnostic::{Diagnostic, problem};
use crate::model::{Chunk, Document, Section};
use crate::path::{directories, normal_path};
use crate::text::*;

#[derive(Clone, Copy)]
pub struct Place<'a> {
    pub document: &'a Document<'a>,
    pub section: &'a Section<'a>,
}

pub struct Output<'a> {
    pub document: &'a Document<'a>,
    pub path: String,
    pub at: Span,
}

pub struct Index<'a> {
    pub documents: &'a [Document<'a>],
    pub whole: bool,
    pub broken: bool,
    pub ids: FxHashMap<&'a str, Place<'a>>,
    pub repeated: FxHashSet<&'a str>,
    pub lost: FxHashSet<&'a str>,
    pub homes: FxHashMap<&'a str, &'a Document<'a>>,
    /// The files that we tangle, by their paths in lowercase.
    pub outputs: FxHashMap<String, Output<'a>>,
    pub folders: FxHashSet<String>,
}

pub fn number_documents(documents: &mut [Document]) {
    let mut homes = FxHashMap::default();
    for (i, d) in documents.iter_mut().enumerate() {
        d.number = *homes.entry(d.home).or_insert(i);
    }
}

impl<'a> Index<'a> {
    pub fn new(whole: bool, documents: &'a [Document<'a>]) -> Index<'a> {
        let mut index = Index {
            documents,
            whole,
            broken: documents.iter().any(|d| d.broken),
            ids: FxHashMap::default(),
            repeated: FxHashSet::default(),
            lost: FxHashSet::default(),
            homes: documents.iter().map(|d| (d.home, d)).collect(),
            outputs: FxHashMap::default(),
            folders: FxHashSet::default(),
        };
        for document in documents {
            for section in document.sections() {
                if let Some(id) = section.id {
                    index.ids.entry(id).or_insert(Place { document, section });
                }
            }
            if document.broken {
                index.lost.extend(lost_ids(document.source));
            }
            for output in outputs_of(document) {
                index.folders.extend(directories(&output.path).map(String::from));
                index.outputs.entry(folded(&output.path)).or_insert(output);
            }
        }
        let repeated = documents.iter().flat_map(|d| index.repeats(d)).filter_map(|(s, _)| s.id).collect();
        index.repeated = repeated;
        index
    }

    fn repeats(&self, d: &'a Document<'a>) -> Vec<(&'a Section<'a>, Place<'a>)> {
        let repeat = |s: &'a Section<'a>| {
            let first = *self.ids.get(s.id?)?;
            (!is_same(d, s.at, first.document, first.section.at)).then_some((s, first))
        };
        d.sections().filter_map(repeat).collect()
    }

    pub fn repeated_ids(&self, d: &'a Document<'a>) -> Vec<Diagnostic> {
        let repeats = self.repeats(d).into_iter();
        repeats.map(|(s, first)| problem("duplicate-id", s.at.start, s.at.end, format!(
            "this heading has the same ID as the one at {}",
            first.document.place_text(first.section.at.start)))).collect()
    }

    pub fn repeated_outputs(&self, d: &'a Document<'a>) -> Vec<Diagnostic> {
        let mut found: Vec<_> = d.chunks.iter().filter_map(|c| self.bad_output(c)).collect();
        for o in outputs_of(d) {
            let Some(first) = self.outputs.get(&folded(&o.path)) else { continue };
            if is_same(d, o.at, first.document, first.at) {
                continue;
            }
            let there = first.document.place_text(first.at.start);
            found.push(problem("duplicate-file", o.at.start, o.at.end, if o.path == first.path {
                format!("the chunk at {there} is tangled to this file too")
            } else {
                format!("the chunk at {there} is tangled to \"{}\", which is the same file on some systems", first.path)
            }));
        }
        found
    }

    fn bad_output(&self, c: &Chunk) -> Option<Diagnostic> {
        let (written, at) = c.file.as_ref()?;
        let bad = |why: String| Some(problem("bad-path", at.start, at.end, why));
        let Some(path) = output_path(written) else {
            return bad("a chunk is tangled to a file inside of the project".into());
        };
        if directories(&path).any(|p| [".git", ".jj", ".ldoc"].contains(&&*folded(p))) {
            return bad("no chunk can be tangled into this directory".into());
        }
        if self.homes.contains_key(&*path) {
            return bad("this file is one of the project's documents".into());
        }
        let o = directories(&path).find_map(|p| self.outputs.get(&folded(p)))?;
        bad(format!("\"{}\" can't be a directory, because the chunk at {} is tangled to it",
            o.path, o.document.place_text(o.at.start)))
    }

    pub fn is_output(&self, path: &str) -> bool {
        self.outputs.get(&folded(path)).is_some_and(|o| o.path == path)
    }

    pub fn is_tangled(&self, path: &str) -> bool {
        self.is_output(path) || self.folders.contains(path)
    }
}

fn is_same(d: &Document, a: Span, e: &Document, b: Span) -> bool {
    a.start == b.start && d.number == e.number
}

fn lost_ids(source: &str) -> impl Iterator<Item = &str> {
    source.split('\n').filter_map(|line| line.strip_prefix(".id ")).map(|id| id.trim_end_matches([' ', '\t']))
}

fn outputs_of<'a>(document: &'a Document<'a>) -> impl Iterator<Item = Output<'a>> {
    document.chunks.iter().filter_map(move |c| {
        let (written, at) = c.file.as_ref()?;
        Some(Output { document, path: output_path(written)?, at: *at })
    })
}

pub fn output_path(written: &str) -> Option<String> {
    normal_path(written).filter(|path| path != "." && !written.is_empty() && !written.ends_with('/'))
}

pub fn folded(s: &str) -> String {
    s.chars().filter_map(|c| c.to_lowercase().next()).collect()
}
