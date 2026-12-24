use crate::event::{Event, Log, Node};
use crate::text::*;

#[derive(Default)]
struct Tree {
    label: String,
    plain: String,
    kids: Vec<Tree>,
}

fn quoted(s: &str) -> String {
    format!("\"{}\"", s.replace('\\', "\\\\").replace('"', "\\\""))
}

fn simple(label: impl Into<String>, kids: Vec<Tree>) -> Tree {
    Tree { label: label.into(), plain: String::new(), kids }
}

fn leaf(kind: &str, text: &str) -> Tree {
    Tree { label: format!("{kind} {}", quoted(text)), plain: text.into(), kids: Vec::new() }
}

pub fn outline(bs: &str, log: &Log) -> String {
    let mut out = String::new();
    for tree in trees(bs, &mut &log.events[..]) {
        render(0, &tree, &mut out);
    }
    let mut errors: Vec<_> = log.problems.iter().rev().collect();
    errors.sort_by_key(|d| d.span.start);
    out.extend(errors.iter().map(|d| format!("error {}: {}\n", line_of(bs, d.span.start), d.message)));
    out
}

fn render(depth: usize, tree: &Tree, out: &mut String) {
    out.push_str(&"  ".repeat(depth));
    out.push_str(&tree.label);
    out.push('\n');
    tree.kids.iter().for_each(|k| render(depth + 1, k, out));
}

fn flush(text: &mut Option<String>, found: &mut Vec<Tree>) {
    found.extend(text.take().map(|t| leaf("text", &t)));
}

fn trees(bs: &str, es: &mut &[Event]) -> Vec<Tree> {
    let mut found = Vec::new();
    let mut text: Option<String> = None;
    let mut caption = None;
    while let [e, rest @ ..] = *es {
        let raw = matches!(e, Event::Raw(_) | Event::Ref(_) | Event::Label(_));
        if !raw {
            *es = rest;
        }
        let words = match *e {
            Event::Text(s) => Some(slice(bs, s)),
            Event::Escaped(at) => Some(slice(bs, span(at, at + 1))),
            Event::Break => Some(" "),
            _ => None,
        };
        if let Some(words) = words {
            text.get_or_insert_default().push_str(words);
            continue;
        }
        if matches!(e, Event::Id(_) | Event::Meta(..)) {
            text = None;
        }
        flush(&mut text, &mut found);
        match *e {
            Event::Close => return found,
            Event::Code(s) => found.push(leaf("code", slice(bs, s))),
            Event::Math(s) => found.push(leaf("math", slice(bs, s))),
            Event::Equation(s) => found.push(leaf("equation", slice(bs, s))),
            Event::FootnoteRef(s) => found.push(leaf("footnote-reference", slice(bs, s))),
            Event::Parameter(s) => found.push(leaf("param", slice(bs, s))),
            Event::Entry(s) => found.push(leaf("path", slice(bs, s))),
            Event::Separator => found.push(simple("separator", Vec::new())),
            Event::Setting(s) => {
                found.push(Tree { label: "setting".into(), plain: slice(bs, s).into(), kids: Vec::new() });
            }
            Event::Id(s) => {
                if let Some(h) = found.last_mut() {
                    h.label += &format!(" id={}", slice(bs, s));
                }
            }
            Event::Meta(key, value) => {
                if let Some(h) = found.last_mut() {
                    h.kids.push(meta_tree(slice(bs, key), slice(bs, value)));
                }
            }
            Event::Open(node) => {
                let kids = trees(bs, es);
                let name = if let Node::Environment(s) = node { slice(bs, s) } else { "" };
                if name == "caption" {
                    caption = Some(simple("caption", kids.into_iter().flat_map(|k| k.kids).collect()));
                    continue;
                }
                let mut tree = node_tree(bs, node, kids);
                if let Some(c) = caption.take().filter(|_| matches!(name, "code" | "figure" | "table")) {
                    tree.kids.insert(0, c);
                }
                found.push(tree);
            }
            _ => raw_body(bs, es, &mut found),
        }
    }
    flush(&mut text, &mut found);
    found
}

fn meta_tree(key: &str, value: &str) -> Tree {
    let shown = match value.split_once(' ') {
        _ if value.is_empty() => String::new(),
        Some((name, id)) if key == "alias" => format!(" {} {id}", quoted(name)),
        None if key == "alias" => format!(" {value}"),
        _ => format!(" {}", quoted(value)),
    };
    simple(format!("meta {key}{shown}"), Vec::new())
}

fn raw_body(bs: &str, es: &mut &[Event], found: &mut Vec<Tree>) {
    let mut parts = Vec::new();
    let mut end = |parts: &mut Vec<String>| {
        let shown = if parts.is_empty() { "\"\"".into() } else { parts.join(" ") };
        parts.clear();
        found.push(simple(format!("raw {shown}"), Vec::new()));
    };
    while let [e, rest @ ..] = *es {
        match *e {
            Event::Raw(s) => {
                let mut lines = slice(bs, s).split('\n').peekable();
                while let Some(line) = lines.next() {
                    if !line.is_empty() {
                        parts.push(quoted(line));
                    }
                    if lines.peek().is_some() {
                        end(&mut parts);
                    }
                }
            }
            Event::Ref(s) => parts.push(format!("ref {}", quoted(slice(bs, s)))),
            Event::Label(s) => parts.push(format!("label {}", quoted(slice(bs, s)))),
            _ => break,
        }
        *es = rest;
    }
    if !parts.is_empty() {
        end(&mut parts);
    }
}

fn only_text(kids: &[Tree]) -> bool {
    match kids {
        [] => true,
        [t] => t.label.starts_with("text "),
        _ => false,
    }
}

fn plain_text(kids: &[Tree]) -> String {
    kids.iter().map(|t| format!("{}{}", t.plain, plain_text(&t.kids))).collect()
}

fn node_tree(bs: &str, node: Node, mut kids: Vec<Tree>) -> Tree {
    let label = match node {
        Node::Comment => return leaf("comment", &plain_text(&kids)),
        Node::Heading(level, _) if only_text(&kids) => {
            return simple(format!("heading {level} {}", quoted(&plain_text(&kids))), Vec::new());
        }
        Node::Item if kids.first().is_some_and(|t| t.label == "term-name") => {
            let term = kids.remove(0);
            let label = format!("term {}", quoted(&plain_text(&term.kids)));
            if !only_text(&term.kids) {
                kids.insert(0, simple("markup", term.kids));
            }
            label
        }
        Node::Environment(s) => {
            let name = slice(bs, s);
            let (settings, inside): (Vec<_>, Vec<_>) = kids.into_iter().partition(|t| t.label == "setting");
            kids = inside;
            let shown = settings.into_iter().map(|t| t.plain).filter(|p| name != "use" || !p.contains('='));
            std::iter::once(name.into()).chain(shown).collect::<Vec<_>>().join(" ")
        }
        Node::Heading(level, _) => format!("heading {level}"),
        Node::Link(s) => format!("link {}", quoted(slice(bs, s))),
        Node::Argument(s) => format!("argument {}", slice(bs, s)),
        Node::Paragraph => "paragraph".into(),
        Node::UnorderedList => "list unordered".into(),
        Node::OrderedList => "list ordered".into(),
        Node::Glossary => "glossary".into(),
        Node::Item => "item".into(),
        Node::TermName => "term-name".into(),
        Node::Row => "row".into(),
        Node::Cell => "cell".into(),
        Node::Bold => "bold".into(),
        Node::Italic => "italic".into(),
    };
    simple(label, kids)
}
