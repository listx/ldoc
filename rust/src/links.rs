use crate::diagnostic::{Diagnostic, problem};
use crate::index::Index;
use crate::model::{Alias, Document, Kind, Mark};
use crate::path::beside;
use crate::target::{Target, file_target, is_reserved};
use crate::text::Span;

pub fn link_problems<'a>(index: &Index<'a>, d: &'a Document<'a>) -> Vec<Diagnostic> {
    let mut found = Vec::new();
    for (i, a) in d.aliases.iter().enumerate() {
        if let Some((code, message)) = bad_alias(index, a, &d.aliases[..i]) {
            found.push(problem(code, a.at.start, a.at.end, message));
        }
    }
    for mark in d.all_marks() {
        let Mark::LinkTo(written, at) = mark else { continue };
        match index.resolve(d, written) {
            Target::Broken(code, message) => found.push(problem(code, at.start, at.end, message)),
            Target::ToName(_, n) if n.kind == Kind::Fragment => found.push(problem("wrong-kind", at.start, at.end,
                format!("\"{}\" is a fragment, and nothing is shown where it stands", n.name))),
            _ => {}
        }
    }
    found
}

fn bad_alias(index: &Index, a: &Alias, before: &[Alias]) -> Option<(&'static str, String)> {
    if before.iter().any(|b| b.name == a.name) {
        return Some(("repeated-alias", format!("the alias \"{}\" is given twice", a.name)));
    }
    if is_reserved(a.name) {
        return Some(("bad-alias", "an alias can't look like another kind of target".into()));
    }
    match index.find_id(a.id) {
        Target::Broken(code, message) => Some((code, message)),
        Target::ToSection(_, s) if s.level != 1 => {
            Some(("bad-alias", "an alias stands for a document, and this is the ID of a heading".into()))
        }
        _ => None,
    }
}

pub struct FileUse {
    pub path: Option<String>,
    pub is_image: bool,
    pub at: Span,
}

pub fn files_of(d: &Document) -> Vec<FileUse> {
    let images = d.images.iter().map(|(written, at)| (&**written, true, at));
    let links = d.all_marks().into_iter().filter_map(|m| match m {
        Mark::LinkTo(written, at) => Some((file_target(written)?, false, at)),
        _ => None,
    });
    images.chain(links).map(|(written, is_image, at)| {
        FileUse { path: beside(d.home, written), is_image, at: *at }
    }).collect()
}
