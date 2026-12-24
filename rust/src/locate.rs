use std::fmt;

use crate::expand::{Plans, Tangled};
use crate::model::Document;
use crate::source_map::{chunk_title, spot_at, spots};
use crate::store::read_number;
use crate::text::*;

#[derive(Clone)]
pub struct Position {
    pub path: String,
    pub line: usize,
    pub column: Option<usize>,
}

impl fmt::Display for Position {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}:{}", self.path, self.line)?;
        self.column.map_or(Ok(()), |c| write!(f, ":{c}"))
    }
}

pub fn read_position(text: &str) -> Option<Position> {
    let text = text.strip_suffix(':').unwrap_or(text);
    let number = |s| read_number(s).map(|n| n as usize);
    let (before, last) = text.rsplit_once(':')?;
    let last = number(last)?;
    let (path, line, column) = match before.rsplit_once(':').map(|(path, line)| (path, number(line))) {
        Some((path, Some(line))) => (path, line, Some(last)),
        _ => (before, last, None),
    };
    (!path.is_empty() && 0 < line).then(|| Position { path: path.into(), line, column })
}

pub fn origins_of(p: &Position, plans: &Plans, t: &Tangled) -> Vec<(Position, String, usize)> {
    let Some(row) = t.rows.get(p.line - 1) else { return Vec::new() };
    let all = spots(plans, t, row);
    let Some(s) = spot_at(p.column, &all) else { return Vec::new() };
    let column = p.column.map(|c| (c as i64 - s.shift).max(1) as usize);
    let here = Position { path: s.plan.document.home.into(), line: s.line(), column };
    let mut found = vec![(here, chunk_title(s.plan.chunk).into(), s.number)];
    let mut user = s.user;
    while let Some((outer, at)) = t.uses[user].from {
        let plan = plans.plan_of(t, outer);
        let bs = plan.document.source;
        let line = line_of(bs, at.start);
        let column = Some(characters(bs, line_start(bs, at.start), at.start) + 1);
        let here = Position { path: plan.document.home.into(), line, column };
        found.push((here, chunk_title(plan.chunk).into(), line - plan.row));
        user = outer;
    }
    found
}

pub fn tangled_from(p: &Position, d: &Document, plans: &Plans, files: &[Tangled]) -> Vec<Position> {
    let bs = d.source;
    let mut start = 0;
    for _ in 1..p.line {
        if bs.len() <= start {
            break;
        }
        start = line_end(bs, start, bs.len()) + 1;
    }
    let whole = span(start, line_end(bs, start, bs.len()));
    let mut found = Vec::new();
    for t in files {
        let mut was_inside = false;
        for (i, row) in t.rows.iter().enumerate() {
            let mut at = |column| found.push(Position { path: t.path.clone(), line: i + 1, column });
            let mut direct = spots(plans, t, row);
            direct.retain(|s| s.plan.document.number == d.number && s.line() == p.line);
            let is_inside = is_used_from(d, whole, plans, t, row.user);
            if let Some((first, rest)) = direct.split_first() {
                at(p.column.map(|c| {
                    let c = c as i64;
                    let best = rest.iter().rfind(|s| s.column as i64 - s.shift <= c).unwrap_or(first);
                    (c + best.shift).max(best.column as i64) as usize
                }));
            } else if is_inside && !was_inside {
                at(None);
            }
            was_inside = is_inside;
        }
    }
    found
}

fn is_used_from(d: &Document, whole: Span, plans: &Plans, t: &Tangled, user: usize) -> bool {
    let mut user = user;
    while let Some((outer, at)) = t.uses[user].from {
        if plans.plan_of(t, outer).document.number == d.number && whole.start <= at.start && at.start < whole.end {
            return true;
        }
        user = outer;
    }
    false
}
