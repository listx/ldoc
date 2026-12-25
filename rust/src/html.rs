pub fn words(out: &mut String, s: &str) {
    let mut start = 0;
    for (i, b) in s.bytes().enumerate() {
        let entity = match b {
            b'&' => "&amp;",
            b'<' => "&lt;",
            b'>' => "&gt;",
            b'"' => "&#34;",
            b'\'' => "&#39;",
            _ => continue,
        };
        out.push_str(&s[start..i]);
        out.push_str(entity);
        start = i + 1;
    }
    out.push_str(&s[start..]);
}

pub fn open(out: &mut String, tag: &str, given: &[(&str, &str)]) {
    out.push('<');
    out.push_str(tag);
    for (name, value) in given.iter().filter(|(_, value)| !value.is_empty()) {
        out.push(' ');
        out.push_str(name);
        out.push_str("=\"");
        words(out, value);
        out.push('"');
    }
    out.push('>');
}

pub fn close(out: &mut String, tag: &str) {
    out.push_str("</");
    out.push_str(tag);
    out.push('>');
}

pub fn wrapped(out: &mut String, tag: &str, given: &[(&str, &str)], text: &str) {
    open(out, tag, given);
    words(out, text);
    close(out, tag);
}

pub fn to_anchor(anchor: &str) -> String {
    format!("#{anchor}")
}
