use serde_json::{Value, json};

use crate::index::Index;
use crate::model::{Chunk, Document};
use crate::numbers::{Backlinks, Key, Numbers, backlinks, section_key};
use crate::target::Target;
use crate::text::Span;

pub fn dump<'a>(index: &Index<'a>, chosen: &[&Document]) -> String {
    let numbers: Vec<_> = index.documents.iter().map(|d| Numbers::of(index, d)).collect();
    let back = backlinks(index, index.documents.iter().zip(&numbers));
    let shown = index.documents.iter().zip(&numbers).filter(|(d, _)| chosen.iter().any(|c| c.home == d.home));
    shown.map(|(d, n)| format!("{}\n", show_document(index, &back, d, n))).collect()
}

fn placed(mut value: Value, at: Span) -> Value {
    value["start"] = at.start.into();
    value["end"] = at.end.into();
    value
}

fn array<T>(xs: impl IntoIterator<Item = T>, show: impl FnMut(T) -> Value) -> Value {
    xs.into_iter().map(show).collect()
}

fn show_document<'a>(index: &Index<'a>, back: &Backlinks<'a>, d: &'a Document<'a>, n: &Numbers<'a>) -> Value {
    let linked = |key: Key<'a>| {
        array(back.get(&key).into_iter().flatten(), |b| json!({"path": b.from.path, "link": b.number}))
    };
    json!({
        "path": d.path,
        "sections": array(&n.sections, |(s, number)| placed(json!({
            "level": s.level, "number": number, "id": s.id, "title": s.title,
            "backlinks": linked(section_key(d, s)),
        }), s.at)),
        "names": array(&d.names, |t| placed(json!({
            "name": t.name, "kind": t.kind.name(), "backlinks": linked(Key::Name(d.number, &t.name)),
        }), t.at)),
        "chunks": array(&d.chunks, |c| show_chunk(index, d, c)),
        "numbered": array(&n.things, |t| placed(json!({
            "kind": t.kind.name(), "number": t.number, "name": t.name, "path": t.from.path,
        }), t.at)),
        "footnotes": array(&n.notes, |t| json!({"number": t.number, "path": t.from.path, "name": t.name})),
        "links": array(&n.links, |l| placed(json!({
            "number": l.number, "written": l.written,
            "target": show_target(index.resolve(l.from, l.written)), "path": l.from.path,
        }), l.at)),
    })
}

fn show_target(target: Target) -> Value {
    match target {
        Target::Outside => json!({"outside": true}),
        Target::ToSection(d, s) => json!({"path": d.path, "id": s.id}),
        Target::ToName(d, n) => json!({"path": d.path, "name": n.name}),
        Target::Broken(..) | Target::Unsure => Value::Null,
    }
}

fn show_chunk<'a>(index: &Index<'a>, d: &'a Document<'a>, c: &Chunk) -> Value {
    placed(json!({
        "name": c.name, "language": c.language, "file": c.file.as_ref().map(|(path, _)| path),
        "references": array(c.refs(), |(written, at)| placed(json!({
            "written": written, "target": show_target(index.resolve_name(d, written)),
        }), at)),
    }), c.at)
}
