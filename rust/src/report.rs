use serde_json::json;

use crate::diagnostic::Diagnostic;
use crate::text::*;

#[derive(Clone, Copy)]
struct Place {
    line: usize,
    start: usize,
}

impl Place {
    fn moved(self, bs: &str, at: usize) -> Place {
        let skipped = count_lines(bs, self.start, at);
        Place { line: self.line + skipped, start: if skipped == 0 { self.start } else { line_start(bs, at) } }
    }
}

fn each_place(bs: &str, ds: &[Diagnostic], show: impl Fn(&Diagnostic, Place) -> String) -> String {
    let mut ds: Vec<_> = ds.iter().collect();
    ds.sort_by_key(|d| (d.span.start, d.span.end, d.code));
    let mut place = Place { line: 1, start: 0 };
    ds.into_iter().map(|d| {
        place = place.moved(bs, d.span.start);
        show(d, place)
    }).collect()
}

pub fn terminal_report(path: &str, bs: &str, ds: &[Diagnostic]) -> String {
    each_place(bs, ds, |d, place| show_terminal(path, bs, d, place))
}

pub fn error_report(path: &str, bs: &str, ds: &[Diagnostic]) -> String {
    let errors: Vec<_> = ds.iter().filter(|d| d.is_error()).cloned().collect();
    terminal_report(path, bs, &errors)
}

fn show_terminal(path: &str, bs: &str, d: &Diagnostic, place: Place) -> String {
    let at = d.span.start;
    let shown = excerpt(bs, place.start, at);
    let column = characters(bs, place.start, at) + 1;
    let width = characters(bs, at, d.span.end.min(shown.end)).max(1);
    let line = place.line;
    let margin = " ".repeat(line.to_string().len());
    let source = slice(bs, shown);
    let before = slice(bs, span(shown.start, at)).replace(|c| c != '\t', " ");
    let (severity, code, message, marks) = (d.severity_name(), d.code, &d.message, "^".repeat(width));
    format!("{path}:{line}:{column}: {severity}[{code}]: {message}\n\
        {margin} |\n{line} | {source}\n{margin} | {before}{marks}\n\n")
}

fn excerpt(bs: &str, line: usize, at: usize) -> Span {
    let eol = line_end(bs, line, bs.len());
    let start = if line + 100 < at { bs.ceil_char_boundary(at - 60) } else { line };
    span(start, bs.ceil_char_boundary(start + 160).min(eol))
}

pub fn json_report(path: &str, bs: &str, ds: &[Diagnostic]) -> String {
    each_place(bs, ds, |d, place| {
        let last = place.moved(bs, d.span.end);
        let column = |p: Place, at| characters(bs, p.start, at) + 1;
        let report = json!({
            "path": path, "severity": d.severity_name(), "code": d.code, "message": d.message,
            "line": place.line, "column": column(place, d.span.start),
            "end_line": last.line, "end_column": column(last, d.span.end),
            "start": d.span.start, "end": d.span.end,
        });
        format!("{report}\n")
    })
}
