use crate::directive::*;
use crate::event::{Event, Log, Node};
use crate::inline::{find_outside, inline};
use crate::text::*;

pub fn parse(bs: &str) -> Log {
    let starts = sections(bs);
    let mut log = Log::default();
    for (i, &start) in starts.iter().enumerate() {
        let end = starts.get(i + 1).copied().unwrap_or(bs.len());
        let mut p = Parser { bs, log, envs: Vec::new(), levels: Vec::new(), after: After::Anything, caption: None };
        p.cells(start, end);
        p.finish();
        log = p.log;
    }
    check_levels(bs, &mut log);
    log
}

pub fn parse_document(bs: &str) -> Log {
    let mut log = parse(bs);
    check_title(bs, &mut log);
    log
}

pub fn sections(bs: &str) -> Vec<usize> {
    let end = bs.len();
    let (mut starts, mut pos, mut in_cell) = (vec![0], 0, false);
    while pos < end {
        let eol = line_end(bs, pos, end);
        if is_directive(bs, pos) {
            in_cell = false;
            pos = after_directive(bs, pos, eol, end);
            continue;
        }
        if !in_cell && is_heading(bs, pos, eol) {
            if pos != 0 {
                starts.push(pos);
            }
            in_cell = true;
        } else {
            in_cell = !is_blank(bs, pos, eol);
        }
        pos = eol + 1;
    }
    starts
}

fn is_heading(bs: &str, pos: usize, eol: usize) -> bool {
    let signs_end = skip_byte(bs, pos, eol, b'=');
    pos < signs_end && signs_end < eol && byte_at(bs, signs_end) == b' '
}

fn after_directive(bs: &str, pos: usize, eol: usize, end: usize) -> usize {
    if starts_with(bs, pos, eol, ".code") || starts_with(bs, pos, eol, ".math") {
        let line = directive_line(bs, pos, eol);
        if matches!(slice(bs, line.name), "code" | "math") {
            return match find_close(bs, eol + 1, end, closer_name(bs, &line)) {
                None => end,
                Some(at) => line_end(bs, at, end) + 1,
            };
        }
    }
    eol + 1
}

fn find_close(bs: &str, start: usize, end: usize, name: Span) -> Option<usize> {
    let mut pos = start;
    while pos < end {
        let eol = line_end(bs, pos, end);
        if closes(bs, pos, eol, name) {
            return Some(pos);
        }
        pos = eol + 1;
    }
    None
}

fn headings(log: &Log) -> Vec<(usize, usize)> {
    let heading = |e: &Event| match e {
        Event::Open(Node::Heading(level, pos)) => Some((*level, *pos)),
        _ => None,
    };
    log.events.iter().filter_map(heading).collect()
}

fn check_levels(bs: &str, log: &mut Log) {
    let mut above = 0;
    for (level, pos) in headings(log) {
        if 0 < above && above + 1 < level {
            log.report("skipped-level", pos, line_end(bs, pos, bs.len()),
                format!("level {level} can't follow level {above}"));
        }
        above = level;
    }
}

fn check_title(bs: &str, log: &mut Log) {
    let end = bs.len();
    let at = first_cell(bs, end);
    let eol = line_end(bs, at, end);
    if skip_byte(bs, at, eol, b'=') != at + 1 || !is_heading(bs, at, eol) {
        log.report("missing-title", at, eol,
            "a document starts with its title, a level-1 heading (only comments may stand in front of it)");
    }
    for (_, pos) in headings(log).into_iter().filter(|h| h.0 == 1).skip(1) {
        log.report("second-title", pos, line_end(bs, pos, end), "a document has only one level-1 heading, its title");
    }
}

fn first_cell(bs: &str, end: usize) -> usize {
    let mut pos = 0;
    while pos < end {
        let eol = line_end(bs, pos, end);
        if is_blank(bs, pos, eol) {
            pos = eol + 1;
        } else if byte_at(bs, pos) == b';' {
            pos = cell_end(bs, eol + 1, end);
        } else {
            return pos;
        }
    }
    end
}

fn cell_end(bs: &str, start: usize, end: usize) -> usize {
    let mut pos = start;
    while pos < end {
        let eol = line_end(bs, pos, end);
        if is_blank(bs, pos, eol) || is_directive(bs, pos) {
            return pos;
        }
        pos = eol + 1;
    }
    end
}

struct Env<'s> {
    name: &'s str,
    at: usize,
    eol: usize,
    children: usize,
    columns: usize,
}

struct Level {
    column: usize,
    marker: u8,
    glossary: bool,
}

enum After<'s> {
    Anything,
    UnderHeading { start: usize, end: usize, level: usize, single: bool },
    UnderTitle(Vec<&'s str>),
}

struct Parser<'s> {
    bs: &'s str,
    log: Log,
    envs: Vec<Env<'s>>,
    levels: Vec<Level>,
    after: After<'s>,
    caption: Option<(usize, usize)>,
}

impl<'s> Parser<'s> {
    fn emit(&mut self, e: Event) {
        self.log.emit(e);
    }

    fn complain(&mut self, code: &'static str, start: usize, end: usize, message: impl Into<String>) {
        self.log.report(code, start, end, message);
    }

    fn leave_level(&mut self) {
        self.levels.pop();
        self.emit(Event::Close);
        self.emit(Event::Close);
    }

    fn leave_lists(&mut self) {
        while !self.levels.is_empty() {
            self.leave_level();
        }
    }

    fn settle_heading(&mut self) {
        if let After::UnderHeading { start, end, single: true, .. } = self.after {
            self.complain("missing-id", start, end, "this heading has no ID (run \"ldoc fmt\" to add one)");
        }
        self.after = After::Anything;
    }

    fn settle_caption(&mut self) {
        if let Some((start, end)) = self.caption.take() {
            self.complain("stray-caption", start, end,
                "a caption must stand in front of a code, figure or table directive");
        }
    }

    fn unclosed(&mut self, e: Env) {
        self.complain("unclosed-environment", e.at, e.eol, format!("\"{}\" is not closed", e.name));
        self.emit(Event::Close);
    }

    fn finish(&mut self) {
        self.settle_heading();
        self.leave_lists();
        while let Some(e) = self.envs.pop() {
            self.unclosed(e);
        }
        self.settle_caption();
    }

    fn inside(&self, name: &str) -> bool {
        self.envs.iter().any(|e| e.name == name)
    }

    fn directly_in(&self, name: &str) -> bool {
        self.envs.last().is_some_and(|e| e.name == name)
    }

    fn child(&mut self, kind: &str, start: usize, end: usize) {
        let Some(e) = self.envs.last_mut() else { return };
        let before = e.children;
        e.children += 1;
        match e.name {
            "caption" if kind != "paragraph" || 0 < before => {
                self.complain("bad-caption", start, end, "a caption holds a single paragraph");
            }
            "tabs" if !matches!(kind, "code" | "tab") => {
                self.complain("bad-tabs", start, end, "\"tabs\" holds only \"tab\" and \"code\" environments");
            }
            _ => {}
        }
    }

    fn cells(&mut self, start: usize, end: usize) {
        let bs = self.bs;
        let mut pos = start;
        while pos < end {
            let eol = line_end(bs, pos, end);
            if is_blank(bs, pos, eol) {
                self.settle_heading();
            } else if is_directive(bs, pos) {
                pos = self.directive(pos, eol, end);
                continue;
            } else if self.directly_in("table") {
                self.settle_caption();
                self.row(pos, trimmed_end(bs, pos, eol));
            } else if self.directly_in("contents") {
                self.settle_caption();
                self.emit(Event::Entry(span(pos, trimmed_end(bs, pos, eol))));
            } else {
                let stop = cell_end(bs, eol + 1, end);
                self.settle_heading();
                self.settle_caption();
                self.cell(pos, eol, stop);
                pos = stop;
                continue;
            }
            pos = eol + 1;
        }
    }

    fn cell(&mut self, pos: usize, eol: usize, stop: usize) {
        match byte_at(self.bs, pos) {
            b'=' if is_heading(self.bs, pos, eol) => {
                self.leave_lists();
                self.heading(pos, eol, stop);
            }
            b';' => {
                self.leave_lists();
                self.emit(Event::Open(Node::Comment));
                self.raw_lines(pos + 1, eol, stop);
                self.emit(Event::Close);
            }
            b' ' => self.indented(pos, eol, stop),
            _ => {
                self.leave_lists();
                self.child("paragraph", pos, eol);
                self.paragraph(pos, eol, stop, 0);
            }
        }
    }

    fn raw_lines(&mut self, pos: usize, eol: usize, stop: usize) {
        let (mut pos, mut eol) = (pos, eol);
        loop {
            let start = skip_while(self.bs, pos, eol, is_blank_byte);
            self.emit(Event::Text(span(start, trimmed_end(self.bs, start, eol))));
            if stop <= eol + 1 {
                return;
            }
            self.emit(Event::Break);
            pos = eol + 1;
            eol = line_end(self.bs, pos, stop);
        }
    }

    fn heading(&mut self, pos: usize, eol: usize, stop: usize) {
        let bs = self.bs;
        let signs_end = skip_byte(bs, pos, eol, b'=');
        let (level, start) = (signs_end - pos, signs_end + 1);
        let end = trimmed_end(bs, start, eol);
        self.emit(Event::Open(Node::Heading(level, pos)));
        inline(bs, start, end, &mut self.log);
        self.emit(Event::Close);
        if end <= start {
            self.complain("empty-heading", pos, eol, "this heading has no title");
        }
        let single = stop <= eol + 1;
        if !single {
            self.complain("long-heading", eol + 1, line_end(bs, eol + 1, stop), "a heading takes one line");
        }
        self.after = After::UnderHeading { start: pos, end: eol, level, single };
    }

    fn paragraph(&mut self, pos: usize, eol: usize, stop: usize, column: usize) {
        let bs = self.bs;
        self.emit(Event::Open(Node::Paragraph));
        inline(bs, pos, trimmed_end(bs, pos, eol), &mut self.log);
        let mut eol = eol;
        while eol + 1 < stop {
            let pos = eol + 1;
            eol = line_end(bs, pos, stop);
            let start = skip_byte(bs, pos, eol, b' ');
            if start - pos != column {
                self.complain("misaligned", pos, eol, format!("this line must start in column {}", column + 1));
            }
            self.emit(Event::Break);
            inline(bs, start, trimmed_end(bs, start, eol), &mut self.log);
        }
        self.emit(Event::Close);
    }

    fn indented(&mut self, pos: usize, eol: usize, stop: usize) {
        let bs = self.bs;
        let start = skip_byte(bs, pos, eol, b' ');
        let column = start - pos;
        let marker = byte_at(bs, start);
        let marked = matches!(marker, b'-' | b'+') && (start + 1 == eol || byte_at(bs, start + 1) == b' ');
        let starts_list = column == self.levels.last().map_or(2, |l| l.column + 4);
        if marked && starts_list {
            self.item(start, eol, stop, column, marker);
        } else if marked && self.levels.iter().any(|l| l.column == column) {
            self.back_to(column);
            self.emit(Event::Close);
            self.item(start, eol, stop, column, marker);
        } else if !marked && self.levels.iter().any(|l| l.column + 2 == column) {
            self.back_to(column - 2);
            self.paragraph(start, eol, stop, column);
        } else {
            self.leave_lists();
            self.complain("bad-indentation", pos, eol, "this indentation fits no open list item");
            self.child("paragraph", pos, eol);
            self.paragraph(start, eol, stop, column);
        }
    }

    fn back_to(&mut self, column: usize) {
        while self.levels.last().is_some_and(|l| l.column != column) {
            self.leave_level();
        }
    }

    fn item(&mut self, start: usize, eol: usize, stop: usize, column: usize, marker: u8) {
        let bs = self.bs;
        let end = trimmed_end(bs, start, eol);
        let text = skip_while(bs, start + 2, end, is_blank_byte);
        let split = if marker == b'-' && find_byte(bs, text, end, b':').is_some() {
            find_outside(bs, text, end, " :: ")
        } else {
            None
        };
        self.enter_item(start, end, column, marker, split.is_some());
        if end <= text {
            self.complain("empty-item", start, eol, "this list item is empty");
            if eol + 1 < stop {
                let pos = eol + 1;
                let next = line_end(bs, pos, stop);
                self.paragraph(skip_byte(bs, pos, next, b' '), next, stop, column + 2);
            }
        } else if let Some(at) = split {
            self.emit(Event::Open(Node::TermName));
            inline(bs, text, trimmed_end(bs, text, at), &mut self.log);
            self.emit(Event::Close);
            if bare_link(&self.log.events) {
                self.complain("bare-link-in-term", text, at, "a link in a glossary term needs text");
            }
            self.paragraph(skip_while(bs, at + 4, end, is_blank_byte), eol, stop, column + 2);
        } else {
            self.paragraph(text, eol, stop, column + 2);
        }
    }

    fn enter_item(&mut self, start: usize, end: usize, column: usize, marker: u8, glossary: bool) {
        match self.levels.last() {
            Some(l) if l.column == column => {
                let (same_marker, in_glossary) = (l.marker == marker, l.glossary);
                self.check_item(start, end, same_marker, in_glossary, glossary);
            }
            _ => {
                let nested = glossary && self.levels.iter().any(|l| l.glossary);
                if self.levels.is_empty() {
                    self.child("list", start, end);
                }
                self.emit(Event::Open(match (glossary, marker) {
                    (true, _) => Node::Glossary,
                    (_, b'-') => Node::UnorderedList,
                    _ => Node::OrderedList,
                }));
                self.levels.push(Level { column, marker, glossary });
                if nested {
                    self.complain("nested-term", start, end, "a term can't be nested under another term");
                }
            }
        }
        self.emit(Event::Open(Node::Item));
    }

    fn check_item(&mut self, start: usize, end: usize, same_marker: bool, in_glossary: bool, glossary: bool) {
        if !same_marker {
            self.complain("mixed-markers", start, end, "all the items of a list have the same marker");
        } else if in_glossary && !glossary {
            self.complain("missing-term", start, end, "this item needs a term, because the list is a glossary");
        } else if glossary && !in_glossary {
            self.complain("stray-term", start, end,
                r#"this item can't have a term, because the list isn't a glossary (write "\::" for plain text)"#);
        }
    }

    fn row(&mut self, pos: usize, end: usize) {
        let bs = self.bs;
        if byte_at(bs, pos) != b'|' {
            return self.complain("bad-row", pos, end, "a table row starts with a vertical bar");
        }
        if byte_at(bs, pos + 1) == b'-' {
            return self.emit(Event::Separator);
        }
        self.emit(Event::Open(Node::Row));
        let (mut at, mut n) = (pos + 1, 0);
        while at < end {
            n += 1;
            let Some(bar) = find_outside(bs, at, end, "|") else {
                self.table_cell(at, end);
                self.complain("open-row", at, end, "a table row ends with a vertical bar");
                break;
            };
            self.table_cell(at, bar);
            at = bar + 1;
        }
        self.emit(Event::Close);
        self.count_cells(pos, end, n);
    }

    fn table_cell(&mut self, pos: usize, end: usize) {
        let start = skip_while(self.bs, pos, end, is_blank_byte);
        self.emit(Event::Open(Node::Cell));
        inline(self.bs, start, trimmed_end(self.bs, start, end), &mut self.log);
        self.emit(Event::Close);
    }

    fn count_cells(&mut self, pos: usize, end: usize, n: usize) {
        let Some(e) = self.envs.last_mut() else { return };
        let columns = e.columns;
        if columns == 0 {
            e.columns = n;
        } else if columns != n {
            self.complain("uneven-row", pos, end,
                format!("this row has {n} cells, but the first row has {columns}"));
        }
    }

    fn directive(&mut self, pos: usize, eol: usize, end: usize) -> usize {
        let line = directive_line(self.bs, pos, eol);
        let name = slice(self.bs, line.name);
        if let (After::UnderHeading { level, .. }, "id") = (&self.after, name) {
            let level = *level;
            self.heading_id(&line, pos, eol, level);
            return eol + 1;
        }
        if matches!(self.after, After::UnderTitle(_)) && !matches!(name, "end" | "id") && spec_of(name).is_none() {
            self.metadata(&line, name, pos, eol);
            return eol + 1;
        }
        self.settle_heading();
        self.leave_lists();
        self.other_directive(&line, name, pos, eol, end)
    }

    fn heading_id(&mut self, line: &Line, pos: usize, eol: usize, level: usize) {
        self.after = if level == 1 { After::UnderTitle(Vec::new()) } else { After::Anything };
        match line.words[..] {
            [w] if w.key.is_none() && !w.quoted && line.problem.is_none() && is_id(slice(self.bs, w.value)) => {
                self.emit(Event::Id(w.value));
            }
            _ => self.complain("bad-id", pos, eol,
                "an ID is 22 characters from 0-9, A-Z and a-z, and at most 7n42DGM5Tflk9n8mt7Fhc7"),
        }
    }

    fn metadata(&mut self, line: &Line, name: &'s str, pos: usize, eol: usize) {
        let bs = self.bs;
        let After::UnderTitle(seen) = &mut self.after else { return };
        if !METADATA_KEYS.contains(&name) {
            return self.complain("unknown-metadata", pos, eol, format!("unknown metadata key \"{name}\""));
        }
        if name != "alias" && seen.contains(&name) {
            return self.complain("repeated-metadata", pos, eol, format!("\"{name}\" is given twice"));
        }
        seen.push(name);
        let end = trimmed_end(bs, line.name.end, eol);
        let value = span(if line.name.end < end { line.name.end + 1 } else { end }, end);
        match metadata_problem(bs, name, line, slice(bs, value)) {
            Some(message) => self.complain("bad-metadata", pos, eol, message),
            None => self.emit(Event::Meta(line.name, value)),
        }
    }

    fn other_directive(&mut self, line: &Line, name: &'s str, pos: usize, eol: usize, end: usize) -> usize {
        let next = eol + 1;
        if name == "end" {
            self.settle_caption();
            self.close_env(line, pos, eol);
            return next;
        }
        let Some(rules) = spec_of(name) else {
            self.settle_caption();
            let message = if name == "id" {
                "\".id\" stands directly under a heading".into()
            } else if METADATA_KEYS.contains(&name) {
                "metadata stands directly under the title's ID".into()
            } else {
                format!("unknown directive \"{name}\"")
            };
            self.complain("unknown-directive", pos, eol, message);
            return next;
        };
        if matches!(name, "code" | "figure" | "table") {
            self.caption = None;
        } else {
            self.settle_caption();
        }
        self.child(name, pos, eol);
        self.check_placement(name, pos, eol);
        self.open_line(line, name, &rules, pos, eol);
        match rules.body {
            Body::NoBody => self.emit(Event::Close),
            Body::Verbatim => return self.verbatim(line, name, pos, eol, end),
            Body::Cells => self.envs.push(Env { name, at: pos, eol, children: 0, columns: 0 }),
        }
        next
    }

    fn check_placement(&mut self, name: &str, pos: usize, eol: usize) {
        if name == "tabs" && self.inside("tab") {
            self.complain("bad-tabs", pos, eol, "a \"tab\" can't hold another \"tabs\"");
        } else if name == "tab" && !self.directly_in("tabs") {
            self.complain("bad-tabs", pos, eol, "\"tab\" stands directly inside \"tabs\"");
        } else if matches!(name, "use" | "fragment") && self.inside("fragment") {
            self.complain("bad-fragment", pos, eol, format!("a fragment can't hold \"{name}\""));
        }
    }

    fn open_line(&mut self, line: &Line, name: &str, rules: &Spec, pos: usize, eol: usize) {
        self.emit(Event::Open(Node::Environment(line.name)));
        self.log.problems.extend(line.problem.clone());
        let mut words = &line.words[..];
        if rules.argument {
            match words {
                [w, rest @ ..] if w.key.is_none() => {
                    self.emit(Event::Setting(w.whole));
                    words = rest;
                }
                _ if line.problem.is_none() => {
                    let what = match name {
                        "code" => "a language (write \"txt\" for plain text)",
                        "footnote" => "a name",
                        "figure" => "the path of an image",
                        "use" => "the name of a fragment",
                        _ => "an argument",
                    };
                    self.complain("missing-argument", pos, eol, format!("\"{name}\" needs {what}"));
                }
                _ => {}
            }
        }
        let mut seen = Vec::new();
        for w in words {
            let key = slice(self.bs, w.key.unwrap_or(w.value));
            if let Some((code, message)) = self.setting_problem(name, rules, w, key, &seen) {
                self.complain(code, w.whole.start, w.whole.end, message);
                continue;
            }
            self.emit(Event::Setting(w.whole));
            if name == "use" {
                self.emit(Event::Open(Node::Argument(w.key.unwrap_or(w.whole))));
                inline(self.bs, w.value.start, w.value.end, &mut self.log);
                self.emit(Event::Close);
            }
            seen.push(key);
        }
    }

    fn setting_problem(&self, name: &str, rules: &Spec, w: &Word, key: &str, seen: &[&str])
        -> Option<(&'static str, String)> {
        let value = slice(self.bs, w.value);
        let bad = |message: String| Some(("bad-setting", message));
        if name != "use" && !rules.settings.contains(&key) {
            Some(("unknown-setting", format!("\"{name}\" has no setting \"{key}\"")))
        } else if seen.contains(&key) {
            Some(("repeated-setting", format!("\"{key}\" is given twice")))
        } else if is_switch(key) && w.key.is_some() {
            bad(format!("\"{key}\" takes no value"))
        } else if !is_switch(key) && w.key.is_none() {
            bad(format!("\"{key}\" needs a value"))
        } else if matches!(key, "refs" | "pad") && value != "off" {
            bad(format!("\"{key}\" can only be \"off\""))
        } else if key == "mode" && !(value.len() == 3 && value.bytes().all(|b| matches!(b, b'0'..=b'7'))) {
            bad("\"mode\" is three digits from 0 to 7, such as 755".into())
        } else if key == "name" && !matches!(name, "use" | "fragment") && self.inside("fragment") {
            Some(("bad-fragment", "nothing inside a fragment can have a name".into()))
        } else {
            None
        }
    }

    fn close_env(&mut self, line: &Line, pos: usize, eol: usize) {
        let name = match line.words[..] {
            [w] if w.key.is_none() && line.problem.is_none() => slice(self.bs, w.value),
            _ => return self.complain("nothing-to-close", pos, eol,
                "\".end\" needs the name of the environment that it closes"),
        };
        if !self.inside(name) {
            return self.complain("nothing-to-close", pos, eol, format!("there is no open \"{name}\""));
        }
        while let Some(e) = self.envs.pop() {
            if e.name == name {
                self.emit(Event::Close);
                return self.closed(e);
            }
            self.unclosed(e);
        }
    }

    fn closed(&mut self, e: Env) {
        if e.name == "caption" {
            self.caption = Some((e.at, e.eol));
            if e.children == 0 {
                self.complain("bad-caption", e.at, e.eol, "a caption holds a single paragraph");
            }
        } else if e.name == "tabs" && e.children < 2 {
            self.complain("bad-tabs", e.at, e.eol, "\"tabs\" holds at least two environments");
        }
    }

    fn verbatim(&mut self, line: &Line, name: &str, pos: usize, eol: usize, end: usize) -> usize {
        let bs = self.bs;
        let stop = find_close(bs, eol + 1, end, closer_name(bs, line));
        let body_end = stop.unwrap_or(end);
        if name == "code" && setting(bs, "refs", &line.words).is_none() {
            self.code(eol + 1, body_end);
        } else {
            self.raw(eol + 1, body_end);
        }
        self.emit(Event::Close);
        if stop.is_none() {
            self.complain("unclosed-environment", pos, eol, format!("\"{name}\" is not closed"));
            return end;
        }
        line_end(bs, body_end, end) + 1
    }

    fn raw(&mut self, from: usize, to: usize) {
        if from < to {
            self.emit(Event::Raw(span(from, to)));
        }
    }

    fn code(&mut self, start: usize, end: usize) {
        let bs = self.bs;
        let (mut from, mut at) = (start, start);
        loop {
            let pos = find_any(bs, at, end, b'<', b'(', b'(');
            if end <= pos {
                return self.raw(from, end);
            }
            at = pos + 1;
            if starts_with(bs, pos, bs.len(), "<<") {
                if let Some(close) = reference(bs, pos + 2, end) {
                    self.raw(from, pos);
                    self.emit(Event::Ref(span(pos + 2, close)));
                    (from, at) = (close + 2, close + 2);
                }
            } else if starts_with(bs, pos, end, "(ref:") {
                if let Some(close) = label(bs, pos + 5, line_end(bs, pos, end)) {
                    self.raw(from, pos);
                    self.emit(Event::Label(span(pos + 5, close)));
                    (from, at) = (close + 1, line_end(bs, close, end));
                }
            }
        }
    }
}

fn bare_link(events: &[Event]) -> bool {
    let term = events.iter().rposition(|e| *e == Event::Open(Node::TermName)).map_or(0, |i| i + 1);
    let mut pairs = events[term..].windows(2);
    pairs.any(|p| matches!(p, [Event::Open(Node::Link(_)), Event::Close]))
}

pub fn is_id(text: &str) -> bool {
    text.len() == 22 && text.bytes().all(|b| b.is_ascii_alphanumeric()) && text <= "7n42DGM5Tflk9n8mt7Fhc7"
}

const METADATA_KEYS: [&str; 7] = ["date", "tags", "alias", "draft", "heading-depth", "list-depth", "pad"];

fn metadata_problem(bs: &str, name: &str, line: &Line, value: &str) -> Option<String> {
    let (good, message) = match name {
        "draft" => (value.is_empty(), "\"draft\" takes no value"),
        "date" => (is_date(value), "a date looks like 2026-12-23"),
        "pad" => (value == "off", "\"pad\" can only be \"off\""),
        "alias" => (is_alias(bs, line), "an alias is a name and the ID of a document"),
        "tags" => (!value.is_empty(), "\"tags\" needs a value"),
        _ if !value.is_empty() && value.bytes().all(|b| b.is_ascii_digit()) => return None,
        _ => return Some(format!("\"{name}\" is a number")),
    };
    (!good).then(|| message.into())
}

fn is_alias(bs: &str, line: &Line) -> bool {
    matches!(line.words[..], [a, b] if a.key.is_none() && b.key.is_none()
        && line.problem.is_none() && is_id(slice(bs, b.value)))
}

fn is_date(value: &str) -> bool {
    value.len() == 10 && value.bytes().enumerate().all(|(i, b)| match i {
        4 | 7 => b == b'-',
        _ => b.is_ascii_digit(),
    })
}

fn reference(bs: &str, start: usize, end: usize) -> Option<usize> {
    let close = find_text(bs, start, line_end(bs, start, end), ">>")?;
    let name = slice(bs, span(start, close));
    let good = !name.is_empty() && !name.starts_with(' ') && !name.ends_with(' ') && !name.contains("<<");
    good.then_some(close)
}

fn label(bs: &str, start: usize, eol: usize) -> Option<usize> {
    let close = find_byte(bs, start, eol, b')')?;
    let name = slice(bs, span(start, close));
    let rest = slice(bs, span(close + 1, eol));
    let good = !name.is_empty() && !name.contains(['(', '"'])
        && rest.bytes().all(|b| is_blank_byte(b) || b.is_ascii_punctuation());
    good.then_some(close)
}
