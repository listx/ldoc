use crate::text::{Span, span};

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Severity {
    Error,
    Warning,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Diagnostic {
    pub severity: Severity,
    pub code: &'static str,
    pub span: Span,
    pub message: String,
}

pub fn problem(code: &'static str, start: usize, end: usize, message: impl Into<String>) -> Diagnostic {
    Diagnostic { severity: Severity::Error, code, span: span(start, end), message: message.into() }
}

pub fn warning(code: &'static str, start: usize, end: usize, message: impl Into<String>) -> Diagnostic {
    Diagnostic { severity: Severity::Warning, ..problem(code, start, end, message) }
}

impl Diagnostic {
    pub fn is_error(&self) -> bool {
        self.severity == Severity::Error
    }

    pub fn severity_name(&self) -> &'static str {
        if self.is_error() { "error" } else { "warning" }
    }
}
