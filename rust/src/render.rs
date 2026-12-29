use std::slice::Iter;

use rustc_hash::FxHashMap;

use crate::address::*;
use crate::event::{Event, Node, enclosed};
use crate::html::*;
use crate::model::{Document, Kind, Setting, argument_in, first_place, setting_of, settings, switched, word_of};
use crate::page::{Address, NoteView, Page, Passage};
use crate::path::beside;
use crate::text::*;

const BACK: &str = "&#8617;";

#[derive(Clone, Copy)]
struct Context<'c, 'a> {
    document: &'a Document<'a>,
    /// Whether the document isn't the one of the page.
    foreign: bool,
    /// Whether links get anchors. What we show a second time has none.
    counting: bool,
    given: &'c [(&'a str, &'c [Event])],
    reader: Option<&'a Document<'a>>,
}

#[derive(Clone, Default)]
struct State {
    links: usize,
    figures: usize,
    tables: usize,
    equations: usize,
    labels: usize,
    sections: usize,
    caption: Option<(String, String)>,
    notes: Vec<(String, String)>,
    note_refs: FxHashMap<String, usize>,
}

struct Renderer<'p, 's, 'a> {
    page: &'p Page<'s, 'a>,
    out: String,
    st: State,
}

pub fn render(page: &Page, out: &mut String) {
    let mut r = Renderer { page, out: std::mem::take(out), st: State::default() };
    let c = Context { document: page.document, foreign: false, counting: true, given: &[], reader: None };
    r.nodes(c, page.events);
    r.notes_list();
    *out = r.out;
}

type Given<'g, 'a> = &'g [Setting<'a>];

fn value_of<'g>(key: &str, given: Given<'g, '_>) -> &'g str {
    setting_of(key, given).map_or("", |g| &g.value)
}

fn argument<'g>(given: Given<'g, '_>) -> &'g str {
    argument_in(given).map_or("", |g| &g.value)
}

fn plain_text(bs: &str, es: &[Event]) -> String {
    es.iter().map(|e| word_of(bs, e)).collect()
}

fn link_text(out: &mut String, to: &Address) {
    if to.is_code { wrapped(out, "code", &[], &to.shown) } else { words(out, &to.shown) }
}

fn link_open(out: &mut String, to: &Address, anchor: &str) -> &'static str {
    if to.href.is_empty() {
        open(out, "span", &[("id", anchor)]);
        return "span";
    }
    let class = if to.outside { "outside" } else { "" };
    open(out, "a", &[("id", anchor), ("class", class), ("href", &to.href)]);
    "a"
}

impl<'a> Renderer<'_, '_, 'a> {
    fn captured(&mut self, inside: impl FnOnce(&mut Self)) -> String {
        let outer = std::mem::take(&mut self.out);
        inside(self);
        std::mem::replace(&mut self.out, outer)
    }

    fn within(&mut self, tag: &str, given: &[(&str, &str)], inside: impl FnOnce(&mut Self)) {
        open(&mut self.out, tag, given);
        inside(self);
        close(&mut self.out, tag);
    }

    fn nodes<'e>(&mut self, c: Context<'_, 'a>, mut es: &'e [Event]) -> &'e [Event] {
        while let [e, rest @ ..] = es {
            if *e == Event::Close {
                return rest;
            }
            es = self.event(c, e, rest);
        }
        es
    }

    fn event<'e>(&mut self, c: Context<'_, 'a>, e: &Event, rest: &'e [Event]) -> &'e [Event] {
        let bs = c.document.source;
        match *e {
            Event::Open(node) => return self.node(c, node, rest),
            Event::Text(s) => words(&mut self.out, slice(bs, s)),
            Event::Escaped(at) => words(&mut self.out, slice(bs, span(at, at + 1))),
            Event::Break => self.out.push('\n'),
            Event::Code(s) => wrapped(&mut self.out, "code", &[], slice(bs, s)),
            Event::Math(s) | Event::Equation(s) => {
                wrapped(&mut self.out, "code", &[("class", "math")], slice(bs, s));
            }
            Event::FootnoteRef(s) => self.note_ref(c, slice(bs, s)),
            Event::Parameter(s) => {
                let name = slice(bs, s);
                if let Some((_, es)) = c.given.iter().rfind(|(given, _)| *given == name) {
                    let home = c.reader.unwrap_or(c.document);
                    let foreign = home.number != self.page.document.number;
                    self.nodes(Context { document: home, foreign, given: &[], reader: None, ..c }, es);
                }
            }
            _ => {}
        }
        rest
    }

    fn node<'e>(&mut self, c: Context<'_, 'a>, node: Node, rest: &'e [Event]) -> &'e [Event] {
        let tag = match node {
            Node::Paragraph => "p",
            Node::UnorderedList => "ul",
            Node::OrderedList => "ol",
            Node::Glossary => "dl",
            Node::Bold => "strong",
            Node::Italic => "em",
            Node::Item => {
                if rest.first() == Some(&Event::Open(Node::TermName)) {
                    let (inside, after) = enclosed(rest);
                    self.definition(c, None, inside);
                    return after;
                }
                "li"
            }
            Node::Heading(level, _) => return self.heading(c, level, rest),
            Node::Link(s) => return self.link(c, slice(c.document.source, s), rest),
            Node::Environment(s) => return self.environment(c, s, rest),
            _ => return enclosed(rest).1,
        };
        self.around(c, tag, &[], rest)
    }

    fn around<'e>(&mut self, c: Context<'_, 'a>, tag: &str, given: &[(&str, &str)], rest: &'e [Event]) -> &'e [Event] {
        open(&mut self.out, tag, given);
        let after = self.nodes(c, rest);
        close(&mut self.out, tag);
        after
    }

    fn heading<'e>(&mut self, c: Context<'_, 'a>, level: usize, rest: &'e [Event]) -> &'e [Event] {
        let Some((s, number)) = self.page.numbers.sections.get(self.st.sections) else { return enclosed(rest).1 };
        self.st.sections += 1;
        let tag = ["h1", "h2", "h3", "h4", "h5", "h6"][level.clamp(1, 6) - 1];
        let anchor = section_anchor(s);
        open(&mut self.out, tag, &[("id", if anchor.is_empty() { "top" } else { &anchor })]);
        if !anchor.is_empty() {
            wrapped(&mut self.out, "a", &[("class", "number"), ("href", &to_anchor(&anchor))], number);
        }
        let after = self.nodes(c, rest);
        close(&mut self.out, tag);
        after
    }

    fn definition(&mut self, c: Context<'_, 'a>, back: Option<&str>, es: &[Event]) {
        let at = first_place(&es[1..]);
        let term = c.document.names.iter().find(|n| n.kind == Kind::Term && n.at.start == at);
        let anchor = term.filter(|_| c.counting && !c.foreign).map(|n| name_anchor(Kind::Term, 0, &n.name));
        let anchor = anchor.unwrap_or_default();
        let (term, body) = enclosed(&es[1..]);
        self.within("div", &[("class", "term")], |r| {
            r.within("dt", &[("id", &anchor)], |r| {
                r.nodes(c, term);
                if let Some(back) = back {
                    open(&mut r.out, "a", &[("class", "back"), ("href", back)]);
                    r.out.push_str(BACK);
                    close(&mut r.out, "a");
                } else if !anchor.is_empty() {
                    let given = [("class", "self"), ("href", &*to_anchor(&anchor)), ("aria-label", "Link to this term")];
                    wrapped(&mut r.out, "a", &given, "#");
                }
            });
            r.within("dd", &[], |r| {
                r.nodes(c, body);
            });
        });
    }

    fn link<'e>(&mut self, c: Context<'_, 'a>, written: &'a str, rest: &'e [Event]) -> &'e [Event] {
        let unknown;
        let to = match self.page.target_in(c.document, written) {
            Some(to) => to,
            None => {
                unknown = Address { shown: written.into(), is_code: true, href: String::new(), outside: false };
                &unknown
            }
        };
        let mut anchor = String::new();
        if c.counting {
            self.st.links += 1;
            anchor = link_anchor(self.st.links);
        }
        let tag = link_open(&mut self.out, to, &anchor);
        let after = if let [Event::Close, after @ ..] = rest {
            link_text(&mut self.out, to);
            after
        } else {
            self.nodes(c, rest)
        };
        close(&mut self.out, tag);
        after
    }

    fn note_ref(&mut self, c: Context<'_, 'a>, name: &str) {
        let is_this = |n: &&NoteView| n.name == name && n.passage.document.number == c.document.number;
        let Some(n) = self.page.notes.iter().find(is_this) else { return };
        let mut anchor = String::new();
        if c.counting {
            let times = self.st.note_refs.entry(n.anchor.clone()).or_default();
            *times += 1;
            anchor = ref_anchor(n, *times);
        }
        self.within("sup", &[], |r| {
            let given = [("id", &*anchor), ("href", &*to_anchor(&n.anchor))];
            wrapped(&mut r.out, "a", &given, &n.number.to_string());
        });
    }

    fn notes_list(&mut self) {
        let page = self.page;
        let written = std::mem::take(&mut self.st.notes);
        let is_unused = |name: &str| !page.notes.iter().any(|n| n.ours && n.name == name);
        if page.notes.is_empty() && !written.iter().any(|(name, _)| is_unused(name)) {
            return;
        }
        self.within("ol", &[("class", "footnotes")], |r| {
            for n in &page.notes {
                let foreign = if n.ours { String::new() } else { r.foreign_note(n) };
                let ours = written.iter().rfind(|(name, _)| n.ours && *name == n.name);
                open(&mut r.out, "li", &[("id", &n.anchor)]);
                r.out.push_str(ours.map_or(&foreign, |(_, text)| text));
                for k in 1..=r.st.note_refs.get(&n.anchor).copied().unwrap_or(0) {
                    open(&mut r.out, "a", &[("class", "back"), ("href", &to_anchor(&ref_anchor(n, k)))]);
                    r.out.push_str(BACK);
                    close(&mut r.out, "a");
                }
                close(&mut r.out, "li");
            }
            for (name, text) in written.iter().filter(|(name, _)| is_unused(name)) {
                open(&mut r.out, "li", &[("id", &name_anchor(Kind::Footnote, 0, name))]);
                r.out.push_str(text);
                close(&mut r.out, "li");
            }
        });
    }

    fn foreign_note(&mut self, n: &NoteView<'a>) -> String {
        let before = self.st.clone();
        let inner = shown_again(&n.passage);
        let text = self.captured(|r| {
            r.nodes(inner, n.passage.events);
        });
        self.st = before;
        text
    }

    fn environment<'e>(&mut self, c: Context<'_, 'a>, name: Span, rest: &'e [Event]) -> &'e [Event] {
        let (given, inside) = settings(c.document.source, rest);
        let kind = slice(c.document.source, name);
        match kind {
            "quote" => self.around(c, "blockquote", &[], inside),
            "aside" => self.around(c, "aside", &[], inside),
            "note" => self.admonition(c, "Note", "admonition note", inside),
            "tip" => self.admonition(c, "Tip", "admonition tip", inside),
            "important" => self.admonition(c, "Important", "admonition important", inside),
            "warning" => self.admonition(c, "Warning", "admonition warning", inside),
            "caution" => self.admonition(c, "Caution", "admonition caution", inside),
            "tab" => self.labeled(c, "section", "tab", value_of("label", &given), inside),
            _ => {
                let (body, after) = enclosed(inside);
                self.whole_environment(c, kind, name, &given, body);
                after
            }
        }
    }

    fn admonition<'e>(&mut self, c: Context<'_, 'a>, title: &str, class: &str, inside: &'e [Event]) -> &'e [Event] {
        self.labeled(c, "div", class, title, inside)
    }

    fn labeled<'e>(&mut self, c: Context<'_, 'a>, tag: &str, class: &str, label: &str, inside: &'e [Event])
        -> &'e [Event] {
        open(&mut self.out, tag, &[("class", class)]);
        wrapped(&mut self.out, "p", &[("class", "label")], label);
        let after = self.nodes(c, inside);
        close(&mut self.out, tag);
        after
    }

    fn whole_environment(&mut self, c: Context<'_, 'a>, kind: &str, at: Span, given: Given<'_, 'a>, inside: &[Event]) {
        match kind {
            "tabs" => self.within("div", &[("class", "tabs")], |r| r.tab_list(c, inside)),
            "caption" => {
                let text = self.captured(|r| {
                    r.nodes(c, inside);
                });
                self.st.caption = Some((text, plain_text(c.document.source, inside)));
            }
            "code" => self.chunk(c, at, given, inside),
            "figure" => self.figure(c, given),
            "table" => self.table(c, given, inside),
            "math" => self.math(c, given, inside),
            "footnote" => {
                if let Some(g) = argument_in(given) {
                    let text = self.captured(|r| {
                        r.nodes(c, inside);
                    });
                    self.st.notes.push((g.value.to_string(), text));
                }
            }
            "use" => self.fragment(c, given, inside),
            "print" => {
                let page = self.page;
                let terms = if switched("site", given) { &page.glossary_all } else { &page.glossary };
                self.within("dl", &[("class", "printed")], |r| {
                    for p in terms {
                        let there = relative(&page.path, &page_path(p.document.home));
                        let back = format!("{there}#{}", name_anchor(Kind::Term, 0, p.title));
                        r.definition(shown_again(p), Some(&back), p.events);
                    }
                });
            }
            _ => {}
        }
    }

    fn tab_list(&mut self, c: Context<'_, 'a>, mut es: &[Event]) {
        let bs = c.document.source;
        while let [e, rest @ ..] = es {
            es = match e {
                Event::Open(Node::Environment(s)) if slice(bs, *s) == "code" => {
                    let (given, _) = settings(bs, rest);
                    let after = enclosed(rest).1;
                    self.labeled(c, "section", "tab", argument(&given), &es[..es.len() - after.len()]);
                    after
                }
                _ => self.event(c, e, rest),
            };
        }
    }

    fn with_caption(&mut self, tag: &str, label: &str, anchor: &str) {
        let caption = self.st.caption.take();
        if caption.is_none() && label.is_empty() {
            return;
        }
        self.within(tag, &[("class", "caption")], |r| {
            if !label.is_empty() && anchor.is_empty() {
                wrapped(&mut r.out, "span", &[("class", "label")], label);
            } else if !label.is_empty() {
                wrapped(&mut r.out, "a", &[("class", "label"), ("href", &to_anchor(anchor))], label);
            }
            r.out.push_str(caption.as_ref().map_or("", |(text, _)| text));
        });
    }

    fn figure(&mut self, c: Context<'_, 'a>, given: Given<'_, 'a>) {
        self.st.figures += 1;
        let n = self.st.figures;
        let anchor = if c.foreign { String::new() } else { name_anchor(Kind::Figure, n, value_of("name", given)) };
        let alt = self.st.caption.as_ref().map_or(String::new(), |(_, plain)| plain.clone());
        let written = argument(given);
        let there = beside(c.document.home, written).unwrap_or(written.into());
        let picture = [
            ("src", &*relative(&self.page.path, &there)),
            ("alt", if alt.is_empty() { written } else { &alt }),
            ("width", value_of("width", given)),
            ("height", value_of("height", given)),
        ];
        self.within("figure", &[("id", &anchor)], |r| {
            open(&mut r.out, "img", &picture);
            r.with_caption("figcaption", &format!("Figure {n}."), &anchor);
        });
    }

    fn math(&mut self, c: Context<'_, 'a>, given: Given<'_, 'a>, inside: &[Event]) {
        let name = value_of("name", given);
        let mut anchor = String::new();
        if !name.is_empty() {
            self.st.equations += 1;
            if !c.foreign {
                anchor = name_anchor(Kind::Equation, self.st.equations, name);
            }
        }
        self.within("div", &[("class", "equation"), ("id", &anchor)], |r| {
            r.within("pre", &[("class", "math")], |r| {
                for e in inside {
                    if let Event::Raw(s) = e {
                        words(&mut r.out, slice(c.document.source, *s));
                    }
                }
            });
            if !name.is_empty() {
                wrapped(&mut r.out, "span", &[("class", "label")], &format!("({})", r.st.equations));
            }
        });
    }

    fn chunk(&mut self, c: Context<'_, 'a>, at: Span, given: Given<'_, 'a>, inside: &[Event]) {
        if switched("hidden", given) {
            self.st.caption = None;
            return;
        }
        let view = self.page.chunk_at(c.document, at.start);
        let ours = view.filter(|_| !c.foreign);
        let anchor = ours.map_or("", |v| &v.anchor);
        self.within("div", &[("class", "chunk"), ("id", anchor)], |r| {
            r.with_caption("div", "", "");
            let calls = view.map_or(&[][..], |v| &v.calls);
            let callers = ours.map_or(&[][..], |v| &v.callers);
            if switched("collapsed", given) {
                r.within("details", &[], |r| {
                    r.within("summary", &[], |r| r.chunk_head(anchor, given, callers));
                    r.code_lines(c, inside, calls);
                });
            } else {
                r.within("div", &[("class", "head")], |r| r.chunk_head(anchor, given, callers));
                r.code_lines(c, inside, calls);
            }
        });
    }

    fn chunk_head(&mut self, anchor: &str, given: Given<'_, 'a>, callers: &[Address]) {
        let name = value_of("name", given);
        if !name.is_empty() {
            let href = if anchor.is_empty() { String::new() } else { to_anchor(anchor) };
            wrapped(&mut self.out, "a", &[("class", "name"), ("href", &href)], name);
        } else if !anchor.is_empty() {
            let given = [("class", "self"), ("href", &*to_anchor(anchor)), ("aria-label", "Link to this chunk")];
            wrapped(&mut self.out, "a", &given, "#");
        }
        let mut part = |class: &str, text: &str| {
            if !text.is_empty() {
                wrapped(&mut self.out, "span", &[("class", class)], text);
            }
        };
        part("file", value_of("file", given));
        for key in ["mode", "refs", "pad"] {
            let value = value_of(key, given);
            if !value.is_empty() {
                part("setting", &format!("{key}={value}"));
            }
        }
        if !callers.is_empty() {
            self.within("span", &[("class", "used-by")], |r| {
                r.out.push_str("used in");
                for to in callers {
                    r.out.push(' ');
                    let tag = link_open(&mut r.out, to, "");
                    link_text(&mut r.out, to);
                    close(&mut r.out, tag);
                }
            });
        }
        if !argument(given).is_empty() {
            wrapped(&mut self.out, "span", &[("class", "language")], argument(given));
        }
    }

    fn code_lines(&mut self, c: Context<'_, 'a>, mut es: &[Event], calls: &[(String, Address)]) {
        let mut calls = calls.iter();
        self.out.push_str("<pre><code>");
        while !es.is_empty() {
            let count = references_in_a_row(c.document.source, es);
            let (part, after) = es.split_at(if 4 <= count { 2 * count - 1 } else { 1 });
            if 4 <= count {
                self.within("span", &[("class", "columns")], |r| r.code_events(c, part, &mut calls));
            } else {
                self.code_events(c, part, &mut calls);
            }
            es = after;
        }
        self.out.push_str("</code></pre>");
    }

    fn code_events(&mut self, c: Context<'_, 'a>, es: &[Event], calls: &mut Iter<'_, (String, Address)>) {
        let bs = c.document.source;
        for e in es {
            match *e {
                Event::Raw(s) => words(&mut self.out, slice(bs, s)),
                Event::Ref(s) => match calls.next() {
                    Some((anchor, to)) => {
                        let anchor = if c.foreign { "" } else { anchor };
                        let given = [("class", "call"), ("id", anchor), ("href", &to.href)];
                        wrapped(&mut self.out, "a", &given, &format!("<<{}>>", to.shown));
                    }
                    None => words(&mut self.out, &format!("<<{}>>", slice(bs, s))),
                },
                Event::Label(s) => self.line_label(c, slice(bs, s)),
                _ => {}
            }
        }
    }

    fn line_label(&mut self, c: Context<'_, 'a>, name: &str) {
        let number = (self.st.labels + 1).to_string();
        if c.foreign {
            return wrapped(&mut self.out, "span", &[("class", "line-label")], &number);
        }
        self.st.labels += 1;
        let anchor = name_anchor(Kind::LineLabel, 0, name);
        let given = [("class", "line-label"), ("id", &*anchor), ("href", &*to_anchor(&anchor))];
        wrapped(&mut self.out, "a", &given, &number);
    }

    fn fragment(&mut self, c: Context<'_, 'a>, given: Given<'_, 'a>, inside: &[Event]) {
        let bs = c.document.source;
        let page = self.page;
        let Some(p) = argument_in(given).and_then(|g| page.fragment_in(c.document, &g.value)) else { return };
        let mut arguments = Vec::new();
        let mut es = inside;
        while let [e, rest @ ..] = es {
            es = rest;
            if let Event::Open(Node::Argument(s)) = e {
                let (value, after) = enclosed(rest);
                arguments.push((slice(bs, *s), value));
                es = after;
            }
        }
        let inner = Context {
            document: p.document, foreign: true, reader: Some(c.document), given: &arguments, ..c
        };
        self.nodes(inner, p.events);
    }

    fn table(&mut self, c: Context<'_, 'a>, given: Given<'_, 'a>, inside: &[Event]) {
        self.st.tables += 1;
        let n = self.st.tables;
        let anchor = if c.foreign { String::new() } else { name_anchor(Kind::Table, n, value_of("name", given)) };
        let table = Table::read(c.document.source, inside);
        self.within("div", &[("class", "table")], |r| r.within("table", &[("id", &anchor)], |r| {
            r.with_caption("caption", &format!("Table {n}."), &anchor);
            let mut parts = table.rows.split(Option::is_none).filter(|rows| !rows.is_empty()).peekable();
            let Some(first) = parts.next() else { return };
            let has_head = parts.peek().is_some();
            r.table_part(c, &table.columns, if has_head { ("thead", "th") } else { ("tbody", "td") }, first);
            for rows in parts {
                r.table_part(c, &table.columns, ("tbody", "td"), rows);
            }
        }));
    }

    fn table_part(&mut self, c: Context<'_, 'a>, columns: &[Column], (tag, cell): (&str, &str), rows: &[Row]) {
        self.within(tag, &[], |r| for row in rows.iter().flatten() {
            r.within("tr", &[], |r| for (column, es) in columns.iter().zip(row) {
                r.within(cell, &[("class", column.class())], |r| {
                    r.nodes(c, es);
                });
            });
        });
    }
}

fn references_in_a_row(bs: &str, es: &[Event]) -> usize {
    let is_whole_line = |s: Span| {
        let line = s.start.checked_sub(3).and_then(|from| bs.as_bytes().get(from..s.end + 3));
        line.is_some_and(|line| line.starts_with(b"\n") && line.ends_with(b"\n"))
    };
    let mut count = 0;
    for pair in es.chunks(2) {
        match *pair {
            [Event::Ref(s), Event::Raw(between)] if is_whole_line(s) => {
                count += 1;
                if between.end - between.start != 1 {
                    break;
                }
            }
            _ => break,
        }
    }
    count
}

fn ref_anchor(n: &NoteView, times: usize) -> String {
    format!("footnote-ref-{}-{times}", n.number)
}

fn shown_again<'c, 'a>(p: &Passage<'a>) -> Context<'c, 'a> {
    Context { document: p.document, foreign: true, counting: false, given: &[], reader: None }
}

type Row<'e> = Option<Vec<&'e [Event]>>;

struct Column {
    align: &'static str,
    starts: bool,
}

impl Column {
    fn class(&self) -> &'static str {
        match (self.align, self.starts) {
            (align, false) => align,
            ("center", _) => "center group",
            ("right", _) => "right group",
            _ => "group",
        }
    }
}

struct Table<'e> {
    columns: Vec<Column>,
    rows: Vec<Row<'e>>,
}

impl<'e> Table<'e> {
    fn read(bs: &str, inside: &'e [Event]) -> Table<'e> {
        let all = rows_of(inside);
        let text = |es: &[Event]| plain_text(bs, es);
        let is_marking = |row: &Row| row.as_ref().and_then(|r| r.first()).is_some_and(|cell| text(cell) == "/");
        // A first column with nothing but marks isn't shown.
        let special = all.iter().any(is_marking)
            && all.iter().flatten().filter_map(|r| r.first()).all(|cell| matches!(&*text(cell), "" | "/"));
        let trimmed = |row: &Row<'e>| -> Row<'e> {
            row.as_ref().map(|r| if special { r.get(1..).unwrap_or(&[]).to_vec() } else { r.clone() })
        };
        let is_alignment = |row: &Row| row.as_ref().is_some_and(|cells| {
            let texts: Vec<_> = cells.iter().map(|cell| text(cell)).collect();
            texts.iter().all(|t| matches!(&**t, "" | "<l>" | "<c>" | "<r>")) && texts.iter().any(|t| !t.is_empty())
        });
        let marks = all.iter().find(|r| is_marking(r)).and_then(trimmed).unwrap_or_default();
        let alignment = all.iter().map(trimmed).find(is_alignment).flatten().unwrap_or_default();
        let shown = all.iter().filter(|r| !is_marking(r) && !is_alignment(r));
        let rows: Vec<_> = shown.map(trimmed).collect();
        let width = rows.iter().flatten().next().map_or(0, Vec::len);
        let body = after_first_line(&rows);
        let columns = (0..width).map(|i| {
            let cells = body.iter().flatten().filter_map(|r| r.get(i)).map(|cell| text(cell));
            let align = match &*alignment.get(i).map_or(String::new(), |cell| text(cell)) {
                "<l>" => "",
                "<c>" => "center",
                "<r>" => "right",
                _ if is_numeric(cells) => "right",
                _ => "",
            };
            Column { align, starts: marks.get(i).is_some_and(|cell| text(cell).starts_with('<')) }
        }).collect();
        Table { columns, rows }
    }
}

fn rows_of(mut es: &[Event]) -> Vec<Row<'_>> {
    let mut rows = Vec::new();
    while let [e, rest @ ..] = es {
        es = rest;
        match e {
            Event::Separator => rows.push(None),
            Event::Open(Node::Row) => {
                let (mut inside, after) = enclosed(rest);
                let mut cells = Vec::new();
                while let [e, rest @ ..] = inside {
                    inside = rest;
                    if *e == Event::Open(Node::Cell) {
                        let (cell, after) = enclosed(rest);
                        cells.push(cell);
                        inside = after;
                    }
                }
                rows.push(Some(cells));
                es = after;
            }
            _ => {}
        }
    }
    rows
}

fn after_first_line<'r, 'e>(rows: &'r [Row<'e>]) -> &'r [Row<'e>] {
    let start = rows.iter().position(Option::is_some).unwrap_or(rows.len());
    let rows = &rows[start..];
    let end = rows.iter().position(Option::is_none).unwrap_or(rows.len());
    if rows[end..].iter().any(Option::is_some) { &rows[end..] } else { &rows[..end] }
}

fn is_numeric(cells: impl Iterator<Item = String>) -> bool {
    let (mut count, mut numbers) = (0, 0);
    for text in cells.filter(|t| !t.is_empty()) {
        count += 1;
        numbers += text.trim_start_matches(['+', '-', '<', '>', '~']).starts_with(|c: char| c.is_ascii_digit()) as usize;
    }
    count < 2 * numbers
}
