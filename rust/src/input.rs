use std::borrow::Cow;

use crate::diagnostic::{Diagnostic, problem};

const LARGEST: usize = 134_217_727;

pub fn read_text(bs: Vec<u8>) -> (String, Vec<Diagnostic>) {
    if LARGEST < bs.len() {
        let message = "the file has more than 128 MB, which is too much for one document";
        return (String::new(), vec![problem("too-long", 0, 0, message)]);
    }
    match String::from_utf8(bs) {
        Ok(text) => {
            let problems = input_problems(&text);
            (text, problems)
        }
        Err(e) => {
            let at = e.utf8_error().valid_up_to();
            let wrong = problem("invalid-utf-8", at, at + 1, "the file is not valid UTF-8");
            (text_of(e.as_bytes()).into_owned(), vec![wrong])
        }
    }
}

pub fn text_of(bs: &[u8]) -> Cow<'_, str> {
    if let Ok(text) = str::from_utf8(bs) {
        return text.into();
    }
    let mut out = String::with_capacity(bs.len());
    for part in bs.utf8_chunks() {
        out.push_str(part.valid());
        out.extend(part.invalid().iter().map(|_| '?'));
    }
    out.into()
}

pub fn input_problems(text: &str) -> Vec<Diagnostic> {
    if text.starts_with('\u{feff}') {
        return vec![problem("byte-order-mark", 0, 3,
            "the file starts with a byte-order mark, which must be removed")];
    }
    let forbidden = |b: char, code, message: &str| text.find(b).map(|at| problem(code, at, at + 1, message));
    let nul = forbidden('\0', "nul-byte", "the file holds a NUL byte");
    let windows = forbidden('\r', "carriage-return",
        "the file has Windows line endings (run \"ldoc fmt\" to convert them)");
    nul.into_iter().chain(windows).collect()
}

pub fn repaired(text: &str) -> String {
    let unix = text.replace("\r\n", "\n");
    unix.strip_prefix('\u{feff}').map(String::from).unwrap_or(unix)
}
