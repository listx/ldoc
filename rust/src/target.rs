use crate::index::Index;
use crate::model::{Document, Named, Section};

pub enum Target<'a> {
    Outside,
    ToSection(&'a Document<'a>, &'a Section<'a>),
    ToName(&'a Document<'a>, &'a Named<'a>),
    Broken(&'static str, String),
    Unsure,
}

use Target::*;

impl<'a> Index<'a> {
    pub fn resolve(&self, d: &'a Document<'a>, target: &str) -> Target<'a> {
        if file_target(target).is_some() || is_outside(target) {
            Outside
        } else if target.contains("::") {
            self.resolve_name(d, target)
        } else {
            self.find_section(d, target)
        }
    }

    pub fn resolve_name(&self, d: &'a Document<'a>, written: &str) -> Target<'a> {
        match written.split_once("::") {
            None => named_in(d, d, written),
            Some(("", name)) => named_in(d, d, name),
            Some((before, name)) => match self.find_section(d, before) {
                ToSection(e, s) if s.level == 1 => named_in(d, e, name),
                ToSection(..) => Broken("heading-with-name",
                    "names belong to documents, and this is the ID of a heading".into()),
                other => other,
            },
        }
    }

    fn find_section(&self, d: &'a Document<'a>, written: &str) -> Target<'a> {
        if is_id_text(written) {
            return self.find_id(written);
        }
        match d.aliases.iter().find(|a| a.name == written) {
            Some(a) => match self.find_id(a.id) {
                ToSection(e, s) if s.level == 1 => ToSection(e, s),
                _ => Unsure,
            },
            None if d.broken => Unsure,
            None => Broken("unknown-alias", format!("this document has no alias \"{written}\"")),
        }
    }

    pub fn find_id(&self, id: &str) -> Target<'a> {
        match self.ids.get(id) {
            Some(_) if self.repeated.contains(id) => Unsure,
            Some(p) => ToSection(p.document, p.section),
            None if !self.whole || self.lost.contains(id) => Unsure,
            None => Broken("unknown-id", format!("there is no document or heading with the ID {id}")),
        }
    }
}

fn named_in<'a>(from: &Document, d: &'a Document<'a>, name: &str) -> Target<'a> {
    match d.find_name(name) {
        Some(n) => ToName(d, n),
        None if d.broken => Unsure,
        None => {
            let place = if from.number == d.number { "this document" } else { d.path };
            Broken("unknown-name", format!("there is nothing with the name \"{name}\" in {place}"))
        }
    }
}

pub fn file_target(target: &str) -> Option<&str> {
    has_scheme(target, "file:").then(|| &target[5..])
}

pub fn is_outside(target: &str) -> bool {
    ["http:", "https:", "mailto:", "commit:"].iter().any(|s| has_scheme(target, s))
}

fn has_scheme(target: &str, scheme: &str) -> bool {
    target.strip_prefix(scheme).is_some_and(|rest| !rest.starts_with(':'))
}

pub fn is_reserved(name: &str) -> bool {
    is_id_text(name) || name.contains("::") || file_target(name).is_some() || is_outside(name)
}

fn is_id_text(s: &str) -> bool {
    s.len() == 22 && s.bytes().all(|b| b.is_ascii_alphanumeric())
}
