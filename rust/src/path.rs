use path_clean::clean;

pub fn normal_path(s: &str) -> Option<String> {
    if s.split('/').all(|part| !matches!(part, "" | "." | "..")) {
        return Some(s.into());
    }
    let path = clean(s).to_string_lossy().into_owned();
    (!s.starts_with('/') && path != ".." && !path.starts_with("../")).then_some(path)
}

pub fn directory(path: &str) -> &str {
    &path[..path.rfind('/').map_or(0, |at| at + 1)]
}

pub fn directories(path: &str) -> impl Iterator<Item = &str> {
    path.match_indices('/').map(|(at, _)| &path[..at])
}

pub fn join(dir: &str, name: &str) -> String {
    match (dir, name) {
        (".", _) => name.into(),
        (_, ".") => dir.into(),
        _ => format!("{dir}/{name}"),
    }
}

pub fn beside(home: &str, written: &str) -> Option<String> {
    if written.is_empty() || written.starts_with('/') {
        return None;
    }
    normal_path(&format!("{}{written}", directory(home)))
}
