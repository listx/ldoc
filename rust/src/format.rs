use crate::event::{Event, Node, enclosed};
use crate::text::*;

pub fn missing_ids(es: &[Event]) -> usize {
    es.iter().fold(0, |n: usize, e| match e {
        Event::Open(Node::Heading(..)) => n + 1,
        Event::Id(_) => n.saturating_sub(1),
        _ => n,
    })
}

pub fn format(bs: &str, es: &[Event], ids: Vec<String>) -> String {
    let mut f = Formatter { bs, out: String::with_capacity(bs.len()), ids: ids.into_iter(), gap: false };
    f.cells("", es);
    f.out
}

struct Formatter<'s> {
    bs: &'s str,
    out: String,
    ids: std::vec::IntoIter<String>,
    gap: bool,
}

impl<'s> Formatter<'s> {
    fn cut(&self, s: Span) -> &'s str {
        slice(self.bs, s)
    }

    fn put(&mut self, s: &str) {
        self.out.push_str(s);
    }

    fn begin(&mut self) {
        if self.gap {
            self.put("\n");
        }
    }

    fn cells<'e>(&mut self, indent: &str, mut es: &'e [Event]) -> &'e [Event] {
        while let [e, rest @ ..] = es {
            es = rest;
            match e {
                Event::Close => return rest,
                Event::Open(node) => es = self.cell(indent, *node, rest),
                Event::Entry(s) => {
                    self.put(self.cut(*s));
                    self.put("\n");
                }
                Event::Separator => self.put("|-\n"),
                _ => {}
            }
        }
        es
    }

    fn cell<'e>(&mut self, indent: &str, node: Node, es: &'e [Event]) -> &'e [Event] {
        match node {
            Node::Row => {
                self.put("|");
                return self.row(es);
            }
            Node::Paragraph | Node::Comment | Node::Heading(..) | Node::Environment(_) => self.begin(),
            _ => {}
        }
        match node {
            Node::Paragraph => {
                self.put(indent);
                self.paragraph(indent, es)
            }
            Node::Comment => {
                self.put("; ");
                self.paragraph(indent, es)
            }
            Node::Heading(level, _) => self.heading(level, es),
            Node::UnorderedList | Node::Glossary => self.list(indent, "  - ", es),
            Node::OrderedList => self.list(indent, "  + ", es),
            Node::Environment(name) => self.environment(self.cut(name), es),
            _ => self.cells(indent, es),
        }
    }

    fn paragraph<'e>(&mut self, indent: &str, es: &'e [Event]) -> &'e [Event] {
        let (rest, text) = self.inline(&format!("\n{indent}"), es);
        self.put(&text);
        self.put("\n");
        self.gap = true;
        rest
    }

    fn heading<'e>(&mut self, level: usize, es: &'e [Event]) -> &'e [Event] {
        let (mut rest, title) = self.inline(" ", es);
        self.put(&format!("{} {title}\n", "=".repeat(level)));
        self.gap = true;
        if let [Event::Id(s), after @ ..] = rest {
            self.put(&format!(".id {}\n", self.cut(*s)));
            rest = after;
            while let [Event::Meta(key, value), after @ ..] = rest {
                let space = if value.length() == 0 { "" } else { " " };
                self.put(&format!(".{}{space}{}\n", self.cut(*key), self.cut(*value)));
                rest = after;
            }
        } else if let Some(id) = self.ids.next() {
            self.put(&format!(".id {id}\n"));
        }
        rest
    }

    fn list<'e>(&mut self, indent: &str, marker: &str, mut es: &'e [Event]) -> &'e [Event] {
        let inner = format!("{indent}    ");
        while let [Event::Open(Node::Item), rest @ ..] = es {
            self.begin();
            self.put(indent);
            self.put(marker);
            es = rest;
            if let [Event::Open(Node::TermName), rest @ ..] = es {
                let (rest, term) = self.inline(" ", rest);
                self.put(&term);
                self.put(" :: ");
                es = rest;
            }
            if let [Event::Open(Node::Paragraph), rest @ ..] = es {
                es = self.paragraph(&inner, rest);
            }
            es = self.cells(&inner, es);
        }
        es.get(1..).unwrap_or(&[])
    }

    fn environment<'e>(&mut self, name: &str, mut es: &'e [Event]) -> &'e [Event] {
        self.put(".");
        self.put(name);
        let mut closer = name;
        while let [Event::Setting(s), rest @ ..] = es {
            let text = self.cut(*s);
            self.put(" ");
            self.put(text);
            if let Some(end) = text.strip_prefix("end=") {
                closer = end.strip_prefix('"').and_then(|e| e.strip_suffix('"')).unwrap_or(end);
            }
            es = without_arguments(rest);
        }
        self.put("\n");
        match name {
            "figure" | "use" | "print" => {
                self.gap = true;
                return es.strip_prefix(&[Event::Close]).unwrap_or(es);
            }
            "code" | "math" => {
                es = self.verbatim(es);
                self.gap = true;
            }
            _ => {
                self.gap = false;
                es = self.cells("", es);
                self.gap = name != "caption";
            }
        }
        self.put(&format!(".end {closer}\n"));
        es
    }

    fn verbatim<'e>(&mut self, mut es: &'e [Event]) -> &'e [Event] {
        while let [e, rest @ ..] = es {
            es = rest;
            match *e {
                Event::Close => return rest,
                Event::Raw(s) => self.put(self.cut(s)),
                Event::Ref(s) => self.put(&format!("<<{}>>", self.cut(s))),
                Event::Label(s) => self.put(&format!("(ref:{})", self.cut(s))),
                _ => {}
            }
        }
        es
    }

    fn row<'e>(&mut self, mut es: &'e [Event]) -> &'e [Event] {
        while let [Event::Open(Node::Cell), rest @ ..] = es {
            let (rest, text) = self.inline(" ", rest);
            self.put(&if text.is_empty() { "  |".into() } else { format!(" {text} |") });
            es = rest;
        }
        self.put("\n");
        es.get(1..).unwrap_or(&[])
    }

    fn inline<'e>(&self, line_break: &str, mut es: &'e [Event]) -> (&'e [Event], String) {
        let mut out = String::new();
        while let [e, rest @ ..] = es {
            es = rest;
            match *e {
                Event::Close => break,
                Event::Text(s) => out += self.cut(s),
                Event::Escaped(at) => out += self.cut(span(at - 1, at + 1)),
                Event::Break => out += line_break,
                Event::Code(s) if byte_at(self.bs, s.start - 1) == b'`' => {
                    out += self.cut(span(s.start - 1, s.end + 1));
                }
                Event::Code(s) => out += &element("code", self.cut(s)),
                Event::Math(s) => out += &element("m", self.cut(s)),
                Event::Equation(s) => out += &element("eq", self.cut(s)),
                Event::FootnoteRef(s) => out += &element("fn", self.cut(s)),
                Event::Parameter(s) => out += &element("param", self.cut(s)),
                Event::Open(node) => {
                    let (after, content) = self.inline(line_break, rest);
                    out += &self.wrapped(node, content);
                    es = after;
                }
                _ => {}
            }
        }
        (es, out)
    }

    fn wrapped(&self, node: Node, content: String) -> String {
        match node {
            Node::Bold => element("b", &content),
            Node::Italic => element("i", &content),
            Node::Link(s) => {
                let braces = byte_at(self.bs, s.start - 1) == b'{';
                let target = self.cut(if braces { span(s.start - 1, s.end + 1) } else { s });
                let space = if content.is_empty() { "" } else { " " };
                element("", &format!("{target}{space}{content}"))
            }
            _ => content,
        }
    }
}

fn without_arguments(mut es: &[Event]) -> &[Event] {
    while let [Event::Open(Node::Argument(_)), rest @ ..] = es {
        es = enclosed(rest).1;
    }
    es
}

fn element(tag: &str, content: &str) -> String {
    let inside = format!(" {content}");
    let mut signs = String::from("#");
    while inside.contains(&format!(" {signs}>")) {
        signs.push('#');
    }
    format!("<{signs}{tag}{inside} {signs}>")
}
