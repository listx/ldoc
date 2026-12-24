use std::ops::Range;

use crate::chunks::{ChunkId, Graph};
use crate::diagnostic::{Diagnostic, problem};
use crate::index::{Index, output_path};
use crate::model::{Chunk, Document, Part};
use crate::target::Target;
use crate::text::*;

enum Token {
    Words(Span),
    Call { to: Option<ChunkId>, at: Span, before: Vec<Span>, is_first: bool },
    /// Where we removed a label or a comment.
    Gap,
}

struct Line {
    tokens: Vec<Token>,
    padded: bool,
}

pub struct Plan<'a> {
    pub document: &'a Document<'a>,
    pub chunk: &'a Chunk<'a>,
    /// The line of the document that the chunk starts on.
    pub row: usize,
    lines: Vec<Line>,
}

#[derive(Clone, Copy, Default)]
struct Size {
    bytes: i64,
    breaks: i64,
}

pub struct Plans<'a> {
    pub plans: Vec<Plan<'a>>,
    sizes: Vec<Size>,
    problems: Vec<Vec<Diagnostic>>,
}

#[derive(Clone, Copy)]
pub struct Use {
    pub chunk: ChunkId,
    pub from: Option<(usize, Span)>,
}

#[derive(Clone, Copy)]
pub struct Piece {
    pub user: usize,
    pub at: Span,
    pub number: usize,
    pub copied: bool,
}

pub struct FileLine {
    pub user: usize,
    pub number: usize,
    pub pieces: Range<usize>,
}

pub struct Tangled<'a> {
    pub path: String,
    pub mode: Option<&'a str>,
    pub uses: Vec<Use>,
    pub pieces: Vec<Piece>,
    pub rows: Vec<FileLine>,
}

struct Frame<'p> {
    user: usize,
    prefix: Vec<Piece>,
    lines: &'p [Line],
    line: usize,
    token: usize,
}

const SIZE_LIMIT: i64 = 268435456;

fn capped(n: i64) -> i64 {
    n.min(SIZE_LIMIT + 1)
}

impl<'a> Plans<'a> {
    pub fn new(index: &Index<'a>, graph: &Graph<'a>) -> Plans<'a> {
        let mut plans = Vec::with_capacity(graph.steps.len());
        let (mut pos, mut row) = (0, 1);
        for step in &graph.steps {
            let d = step.document;
            let at = step.chunk.at.start;
            if at < pos || plans.last().is_none_or(|p: &Plan| p.document.number != d.number) {
                (pos, row) = (0, 1);
            }
            row += count_lines(d.source, pos, at);
            pos = at;
            let lines = Cutting::lines_of(index, graph, d, step.chunk);
            plans.push(Plan { document: d, chunk: step.chunk, row, lines });
        }
        let sizes = vec![Size::default(); plans.len()];
        let mut plans = Plans { plans, sizes, problems: vec![Vec::new(); index.documents.len()] };
        for &id in &graph.order {
            plans.measure(id);
        }
        plans
    }

    fn size_of(&self, to: Option<ChunkId>) -> Size {
        to.map_or(Size::default(), |id| self.sizes[id])
    }

    fn measure(&mut self, id: ChunkId) {
        let lines = &self.plans[id].lines;
        let mut size = Size { bytes: 0, breaks: if lines.is_empty() { 0 } else { -1 } };
        let mut found = Vec::new();
        for line in lines {
            let ends = if line.padded { 2 } else { 1 };
            size = Size { bytes: capped(size.bytes + ends), breaks: capped(size.breaks + ends) };
            for token in &line.tokens {
                match token {
                    Token::Words(s) => size.bytes = capped(size.bytes + s.length() as i64),
                    Token::Gap => {}
                    Token::Call { to, at, before, is_first } => {
                        let inner = self.size_of(*to);
                        let width = before.iter().map(|s| s.length() as i64).sum();
                        size.bytes = capped(size.bytes + inner.bytes + capped(width) * inner.breaks + 1);
                        size.breaks = capped(size.breaks + inner.breaks);
                        if !is_first && 0 < inner.breaks {
                            found.push(problem("bad-reference", at.start, at.end,
                                "this chunk has more than one line, so it can only be the first reference on a line"));
                        }
                    }
                }
            }
        }
        self.sizes[id] = size;
        let plan = &self.plans[id];
        if let Some((_, at)) = plan.chunk.file.as_ref().filter(|_| SIZE_LIMIT < size.bytes) {
            found.push(problem("too-large", at.start, at.end, format!(
                "this file would be larger than 256 MB, and most of it comes from the chunks {}",
                self.largest(id).join(" -> "))));
        }
        self.problems[plan.document.number].extend(found);
    }

    fn largest(&self, id: ChunkId) -> Vec<&str> {
        let mut names = Vec::new();
        let mut id = id;
        loop {
            let plan = &self.plans[id];
            names.push(plan.chunk.name.as_deref().unwrap_or("(no name)"));
            let mut most: Option<(Option<ChunkId>, i64)> = None;
            for token in plan.lines.iter().flat_map(|l| &l.tokens) {
                if let Token::Call { to, .. } = token {
                    let bytes = self.size_of(*to).bytes;
                    if most.is_none_or(|(_, best)| best < bytes) {
                        most = Some((*to, bytes));
                    }
                }
            }
            match most {
                None => return names,
                Some((Some(next), _)) if names.len() <= 5 => id = next,
                Some(_) => {
                    names.push("...");
                    return names;
                }
            }
        }
    }

    pub fn problems(&self, d: &Document) -> &[Diagnostic] {
        &self.problems[d.number]
    }

    pub fn roots(&self) -> Vec<ChunkId> {
        (0..self.plans.len()).filter(|&id| self.plans[id].chunk.file.is_some()).collect()
    }

    pub fn expand(&self, id: ChunkId) -> Option<Tangled<'a>> {
        let chunk = self.plans[id].chunk;
        let path = output_path(&chunk.file.as_ref()?.0)?;
        let mut t = Tangled {
            path, mode: chunk.mode.as_deref(), uses: Vec::new(), pieces: Vec::new(), rows: Vec::new(),
        };
        let mut frames = Vec::new();
        let (mut start, mut bare) = (0, false);
        self.enter(&mut t, &mut frames, Use { chunk: id, from: None }, Vec::new());
        while let Some(f) = frames.last_mut() {
            let line = &f.lines[f.line];
            if let Some(token) = line.tokens.get(f.token) {
                f.token += 1;
                match token {
                    Token::Words(at) => {
                        t.pieces.push(Piece { user: f.user, at: *at, number: f.line + 1, copied: false });
                        bare = false;
                    }
                    Token::Gap => bare = true,
                    Token::Call { to, at, before, .. } => {
                        bare = true;
                        let Some(to) = *to else { continue };
                        let copy = |s: &Span| Piece { user: f.user, at: *s, number: f.line + 1, copied: true };
                        let prefix = f.prefix.iter().copied().chain(before.iter().map(copy)).collect();
                        let from = Some((f.user, *at));
                        self.enter(&mut t, &mut frames, Use { chunk: to, from }, prefix);
                    }
                }
            } else if f.line + 1 < f.lines.len() {
                self.end_row(&mut t, f, &mut start, bare);
                t.pieces.extend_from_slice(&f.prefix);
                if line.padded {
                    self.end_row(&mut t, f, &mut start, true);
                    t.pieces.extend_from_slice(&f.prefix);
                }
                bare = true;
                f.line += 1;
                f.token = 0;
            } else {
                if frames.len() == 1 {
                    self.end_row(&mut t, &frames[0], &mut start, bare);
                }
                frames.pop();
            }
        }
        Some(t)
    }

    fn enter<'p>(&'p self, t: &mut Tangled, frames: &mut Vec<Frame<'p>>, new: Use, prefix: Vec<Piece>) {
        let lines = &self.plans[new.chunk].lines;
        if !lines.is_empty() {
            frames.push(Frame { user: t.uses.len(), prefix, lines, line: 0, token: 0 });
            t.uses.push(new);
        }
    }

    fn end_row(&self, t: &mut Tangled, f: &Frame, start: &mut usize, bare: bool) {
        while bare && *start < t.pieces.len() {
            let last = t.pieces.len() - 1;
            let at = t.pieces[last].at;
            let end = trimmed_end(self.source_of(t, t.pieces[last].user), at.start, at.end);
            if at.start < end {
                t.pieces[last].at.end = end;
                break;
            }
            t.pieces.pop();
        }
        t.rows.push(FileLine { user: f.user, number: f.line + 1, pieces: *start..t.pieces.len() });
        *start = t.pieces.len();
    }

    pub fn plan_of(&self, t: &Tangled, user: usize) -> &Plan<'a> {
        &self.plans[t.uses[user].chunk]
    }

    pub fn source_of(&self, t: &Tangled, user: usize) -> &'a str {
        self.plan_of(t, user).document.source
    }

    pub fn file_text(&self, t: &Tangled) -> String {
        let mut out = String::with_capacity(t.pieces.iter().map(|p| p.at.length()).sum::<usize>() + t.rows.len());
        for row in &t.rows {
            for p in &t.pieces[row.pieces.clone()] {
                out.push_str(slice(self.source_of(t, p.user), p.at));
            }
            out.push('\n');
        }
        out
    }
}

#[derive(Default)]
struct Cutting {
    lines: Vec<Line>,
    tokens: Vec<Token>,
    called: bool,
}

impl Cutting {
    fn lines_of<'a>(index: &Index<'a>, graph: &Graph<'a>, d: &'a Document<'a>, chunk: &Chunk) -> Vec<Line> {
        let mut c = Cutting::default();
        for part in &chunk.parts {
            match *part {
                Part::Written(s) => c.cut_text(d.source, s),
                Part::Labeled(_) => c.tokens.push(Token::Gap),
                Part::Referred(written, at) => {
                    let target = index.resolve_name(d, written);
                    if matches!(target, Target::ToName(..)) {
                        let words = |t: &Token| if let Token::Words(s) = t { Some(*s) } else { None };
                        let before = c.tokens.iter().filter_map(words).collect();
                        let to = graph.chunk_of(&target);
                        c.tokens.push(Token::Call { to, at, before, is_first: !c.called });
                        c.called = true;
                    }
                }
            }
        }
        if !c.tokens.is_empty() {
            c.end_line(d.source);
        }
        let mut next = false;
        for line in c.lines.iter_mut().rev() {
            let call = ends_with_call(line);
            line.padded = chunk.pad && next && call;
            next = call;
        }
        c.lines
    }

    fn cut_text(&mut self, bs: &str, s: Span) {
        let mut start = s.start;
        while let Some(eol) = find_byte(bs, start, s.end, b'\n') {
            self.add_words(span(start, eol));
            self.end_line(bs);
            start = eol + 1;
        }
        self.add_words(span(start, s.end));
    }

    fn add_words(&mut self, s: Span) {
        if s.start < s.end {
            self.tokens.push(Token::Words(s));
        }
    }

    fn end_line(&mut self, bs: &str) {
        without_comment(bs, &mut self.tokens);
        self.lines.push(Line { tokens: std::mem::take(&mut self.tokens), padded: false });
        self.called = false;
    }
}

fn without_comment(bs: &str, tokens: &mut Vec<Token>) {
    let (place, after) = match tokens[..] {
        [.., Token::Words(_), Token::Gap] => (tokens.len() - 2, span(0, 0)),
        [.., Token::Words(_), Token::Gap, Token::Words(after)] => (tokens.len() - 3, after),
        _ => return,
    };
    let Token::Words(s) = tokens[place] else { return };
    let Some((at, closer)) = comment_in(bs, s) else { return };
    if slice(bs, after).trim_matches([' ', '\t']) != closer {
        return;
    }
    tokens.truncate(place);
    let end = trimmed_end(bs, s.start, at);
    if s.start < end {
        tokens.push(Token::Words(span(s.start, end)));
    }
    tokens.extend([Token::Gap, Token::Gap]);
}

const COMMENTS: [(&str, &str); 10] = [
    ("//", ""), ("#", ""), ("--", ""), (";", ""), (";;", ""), ("%", ""),
    ("/*", "*/"), ("<!--", "-->"), ("{-", "-}"), ("(*", "*)"),
];

fn comment_in(bs: &str, s: Span) -> Option<(usize, &'static str)> {
    let text = slice(bs, s).trim_end_matches([' ', '\t']);
    COMMENTS.iter().find_map(|(opener, closer)| {
        let before = text.strip_suffix(opener)?;
        (before.is_empty() || before.ends_with([' ', '\t'])).then_some((s.start + before.len(), *closer))
    })
}

fn ends_with_call(line: &Line) -> bool {
    matches!(line.tokens[..], [.., Token::Call { .. }] | [.., Token::Call { .. }, Token::Gap])
}
