use rustc_hash::FxHashMap;

use crate::expand::{FileLine, Plan, Plans, Tangled};
use crate::model::Chunk;
use crate::store::read_number;
use crate::text::*;

#[derive(Clone, Copy)]
pub struct Spot<'p, 'a> {
    pub plan: &'p Plan<'a>,
    pub user: usize,
    pub number: usize,
    pub column: usize,
    pub shift: i64,
}

impl Spot<'_, '_> {
    pub fn line(&self) -> usize {
        self.plan.row + self.number
    }

    fn is_same(&self, other: &Spot) -> bool {
        same_plan(self.plan, other.plan) && self.number == other.number && self.shift == other.shift
    }
}

fn same_plan(a: &Plan, b: &Plan) -> bool {
    a.document.number == b.document.number && a.row == b.row
}

pub fn spots<'p, 'a>(plans: &'p Plans<'a>, t: &Tangled<'a>, row: &FileLine) -> Vec<Spot<'p, 'a>> {
    let (mut column, mut main, mut others) = (1, None, Vec::new());
    for p in &t.pieces[row.pieces.clone()] {
        let bs = plans.source_of(t, p.user);
        let before = characters(bs, line_start(bs, p.at.start), p.at.start) + 1;
        let shift = column as i64 - before as i64;
        let spot = Spot { plan: plans.plan_of(t, p.user), user: p.user, number: p.number, column, shift };
        column += characters(bs, p.at.start, p.at.end);
        if is_blank(bs, p.at.start, p.at.end) {
            continue;
        }
        if main.is_none() && !p.copied {
            main = Some(spot);
        }
        others.push(spot);
    }
    let first = main.unwrap_or(Spot {
        plan: plans.plan_of(t, row.user), user: row.user, number: row.number, column: 1, shift: 0,
    });
    if others.iter().all(|s| s.is_same(&first)) {
        return vec![first];
    }
    let before = others.iter().any(|s| s.column < first.column);
    if !before && others.iter().any(|s| s.is_same(&first)) {
        others.retain(|s| first.column < s.column);
    }
    others.insert(0, first);
    others
}

pub fn spot_at<'s, 'p, 'a>(column: Option<usize>, all: &'s [Spot<'p, 'a>]) -> Option<&'s Spot<'p, 'a>> {
    let (first, rest) = all.split_first()?;
    let Some(column) = column else { return Some(first) };
    Some(rest.iter().rfind(|s| s.column <= column).unwrap_or(first))
}

pub fn chunk_title<'c>(c: &'c Chunk) -> &'c str {
    c.name.as_ref().or(c.file.as_ref().map(|f| &f.0)).map_or("", |s| s)
}

const HEADER: &str = "ldoc-map 1\n";

pub fn map_file(parts: impl Iterator<Item = String>) -> String {
    std::iter::once(HEADER.into()).chain(parts).collect()
}

struct Run<'p, 'a> {
    first: usize,
    count: usize,
    spot: Spot<'p, 'a>,
    empty: bool,
}

impl Run<'_, '_> {
    fn continues(&self, s: &Spot, empty: bool) -> bool {
        same_plan(self.spot.plan, s.plan) && self.spot.number + self.count == s.number
            && (empty || self.empty || self.spot.shift == s.shift)
    }

    fn show(&self) -> String {
        fields('R', self.first, self.count, &self.spot)
    }
}

pub fn map_part<'a>(plans: &Plans<'a>, t: &Tangled<'a>, digest: &str) -> String {
    let mut out = format!("F\t{}\t{digest}\n", t.path);
    let mut run: Option<Run> = None;
    for (i, row) in t.rows.iter().enumerate() {
        let line = i + 1;
        let here = spots(plans, t, row);
        let empty = row.pieces.is_empty();
        let s = here[0];
        match &mut run {
            Some(r) if r.continues(&s, empty) => {
                r.count += 1;
                if r.empty {
                    r.spot.shift = s.shift;
                }
                r.empty &= empty;
            }
            _ => {
                out.extend(run.replace(Run { first: line, count: 1, spot: s, empty }).map(|r| r.show()));
            }
        }
        out.extend(here[1..].iter().map(|s| fields('C', line, s.column, s)));
    }
    out.extend(run.map(|r| r.show()));
    out
}

fn fields(kind: char, first: usize, extent: usize, s: &Spot) -> String {
    let plain = |name: &str| name.replace(['\t', '\n'], " ");
    let (home, title) = (plain(s.plan.document.home), plain(chunk_title(s.plan.chunk)));
    format!("{kind}\t{first}\t{extent}\t{home}\t{}\t{}\t{title}\t{}\n", s.line(), s.shift, s.number)
}

pub struct Origin {
    pub document: String,
    pub line: i64,
    pub column: Option<i64>,
}

struct Record {
    is_cell: bool,
    first: i64,
    extent: i64,
    document: String,
    line: i64,
    shift: i64,
}

pub struct Mapped {
    pub path: String,
    pub digest: String,
    records: Vec<Record>,
}

pub fn read_map(text: &str) -> FxHashMap<String, Mapped> {
    let mut files: Vec<Mapped> = Vec::new();
    for line in text.strip_prefix(HEADER).unwrap_or("").lines() {
        let parts: Vec<_> = line.split('\t').collect();
        if let ["F", path, digest, ..] = parts[..] {
            files.push(Mapped { path: path.into(), digest: digest.into(), records: Vec::new() });
        } else if let Some(f) = files.last_mut() {
            f.records.extend(read_record(&parts));
        }
    }
    let mut table = FxHashMap::default();
    for f in files {
        table.entry(f.path.clone()).or_insert(f);
    }
    table
}

fn read_record(parts: &[&str]) -> Option<Record> {
    let [kind, first, extent, document, line, shift, ..] = parts else { return None };
    let shift = match shift.strip_prefix('-') {
        Some(rest) => -read_number(rest)?,
        None => read_number(shift)?,
    };
    Some(Record {
        is_cell: *kind == "C",
        first: read_number(first)?,
        extent: read_number(extent)?,
        document: document.to_string(),
        line: read_number(line)?,
        shift,
    })
}

impl Mapped {
    pub fn find_origin(&self, line: i64, column: Option<i64>) -> Option<Origin> {
        let is_there = |r: &&Record| r.is_cell && r.first == line && column.is_some_and(|c| r.extent <= c);
        let holds = |r: &&Record| !r.is_cell && r.first <= line && line < r.first + r.extent;
        let r = self.records.iter().rfind(is_there).or_else(|| self.records.iter().rfind(holds))?;
        Some(Origin {
            document: r.document.clone(),
            line: if r.is_cell { r.line } else { r.line + (line - r.first) },
            column: column.map(|c| (c - r.shift).max(1)),
        })
    }
}
