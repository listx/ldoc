use crate::diagnostic::{Diagnostic, problem, warning};
use crate::index::Index;
use crate::model::{Chunk, Document, Kind, Mark};
use crate::target::Target;
use crate::text::Span;

pub type ChunkId = usize;

pub struct Step<'a> {
    pub document: &'a Document<'a>,
    pub chunk: &'a Chunk<'a>,
    edges: Vec<(ChunkId, Span)>,
}

pub struct Graph<'a> {
    pub steps: Vec<Step<'a>>,
    /// The first chunk of each document.
    firsts: Vec<ChunkId>,
    /// Whether a file or a link leads to each chunk.
    reached: Vec<bool>,
    cycles: Vec<Vec<Diagnostic>>,
    /// Each chunk after the ones that it uses.
    pub order: Vec<ChunkId>,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum State {
    Unseen,
    Open,
    Done,
}

impl<'a> Graph<'a> {
    pub fn new(index: &Index<'a>) -> Graph<'a> {
        let mut graph = Graph {
            steps: Vec::new(),
            firsts: Vec::new(),
            reached: Vec::new(),
            cycles: vec![Vec::new(); index.documents.len()],
            order: Vec::new(),
        };
        let mut count = 0;
        for (i, d) in index.documents.iter().enumerate() {
            graph.firsts.push(count);
            if d.number == i {
                count += d.chunks.len();
            }
        }
        let mut is_root = vec![false; count];
        for (i, d) in index.documents.iter().enumerate().filter(|(i, d)| d.number == *i) {
            for (j, chunk) in d.chunks.iter().enumerate() {
                is_root[graph.firsts[i] + j] |= chunk.file.is_some();
                let edges = chunk.refs().filter_map(|(written, at)| {
                    Some((graph.chunk_of(&index.resolve_name(d, written))?, at))
                }).collect();
                graph.steps.push(Step { document: d, chunk, edges });
            }
            for mark in d.all_marks() {
                if let Mark::LinkTo(written, _) = mark
                    && let Some(id) = graph.chunk_of(&index.resolve(d, written))
                {
                    is_root[id] = true;
                }
            }
        }
        let mut states = vec![State::Unseen; count];
        for id in (0..count).filter(|&id| is_root[id]) {
            graph.walk(id, &mut states);
        }
        graph.reached = states.iter().map(|s| *s != State::Unseen).collect();
        for id in 0..count {
            graph.walk(id, &mut states);
        }
        graph
    }

    pub fn id(&self, d: &Document, chunk: usize) -> ChunkId {
        self.firsts[d.number] + chunk
    }

    pub fn chunk_of(&self, target: &Target) -> Option<ChunkId> {
        match target {
            Target::ToName(d, n) => Some(self.id(d, n.chunk?)),
            _ => None,
        }
    }

    fn walk(&mut self, start: ChunkId, states: &mut [State]) {
        if states[start] != State::Unseen {
            return;
        }
        states[start] = State::Open;
        let mut stack = vec![(start, 0)];
        while let Some((id, next)) = stack.last_mut() {
            let id = *id;
            let Some(&(to, at)) = self.steps[id].edges.get(*next) else {
                states[id] = State::Done;
                self.order.push(id);
                stack.pop();
                continue;
            };
            *next += 1;
            match states[to] {
                State::Done => {}
                State::Unseen => {
                    states[to] = State::Open;
                    stack.push((to, 0));
                }
                State::Open => {
                    let from = stack.iter().position(|s| s.0 == to).unwrap_or(0);
                    let circle = stack[from..].iter().map(|s| s.0).chain([to]);
                    self.add_cycle(id, circle.collect(), at);
                }
            }
        }
    }

    fn add_cycle(&mut self, id: ChunkId, circle: Vec<ChunkId>, at: Span) {
        let d = self.steps[id].document;
        let names: Vec<_> = circle.into_iter().map(|c| self.step_name(d, c)).collect();
        self.cycles[d.number].push(problem("chunk-cycle", at.start, at.end,
            format!("these chunks use each other in a circle: {}", names.join(" -> "))));
    }

    fn step_name(&self, d: &Document, id: ChunkId) -> String {
        let step = &self.steps[id];
        let name = step.chunk.name.as_deref().unwrap_or("");
        if step.document.number == d.number { name.into() } else { format!("{name} ({})", step.document.path) }
    }

    pub fn problems(&self, index: &Index<'a>, d: &'a Document<'a>) -> Vec<Diagnostic> {
        let refs = d.chunks.iter().flat_map(|c| c.refs());
        let mut found: Vec<_> = refs.filter_map(|(written, at)| bad_reference(index, d, written, at)).collect();
        found.extend(self.cycles[d.number].iter().cloned());
        if index.whole && !index.broken {
            let unused = |(i, c): (usize, &Chunk)| {
                let name = c.name.as_ref().filter(|_| c.language != "txt" && !self.reached[self.id(d, i)])?;
                Some(warning("unused-chunk", c.at.start, c.at.end,
                    format!("no tangled file uses the chunk \"{name}\", and no link leads to it")))
            };
            found.extend(d.chunks.iter().enumerate().filter_map(unused));
        }
        found
    }
}

fn bad_reference<'a>(index: &Index<'a>, d: &'a Document<'a>, written: &str, at: Span) -> Option<Diagnostic> {
    match index.resolve_name(d, written) {
        Target::Broken(code, message) => Some(problem(code, at.start, at.end, message)),
        Target::ToName(_, n) if n.kind != Kind::Chunk => Some(problem("wrong-kind", at.start, at.end,
            format!("\"{}\" is a {}, not a chunk", n.name, n.kind.name()))),
        _ => None,
    }
}
