use std::fs;
use std::io::{self, ErrorKind};
use std::path::Path;

use toml::{Table, Value};
use walkdir::{DirEntry, WalkDir};

use crate::path::{join, normal_path};

pub struct Project {
    pub root: String,
    pub settings: Settings,
}

pub struct Settings {
    pub sources: Vec<String>,
    pub name: String,
    pub site: String,
    pub commits: String,
    pub repository: String,
    pub version: String,
}

const SETTINGS_FILE: &str = "ldoc.toml";

pub fn read_settings(text: &str) -> Result<Settings, String> {
    let entries: Table = text.parse().map_err(|e: toml::de::Error| {
        let at = e.span().map_or(0, |s| s.start);
        format!("line {}: {}", crate::text::line_of(text, at), e.message())
    })?;
    let mut settings = Settings {
        sources: vec![".".into()],
        name: String::new(),
        site: "site".into(),
        commits: String::new(),
        repository: String::new(),
        version: String::new(),
    };
    for (key, value) in entries {
        match (&*key, value) {
            ("sources", Value::Array(values)) => {
                settings.sources = values.iter().map(source_path).collect::<Result<_, _>>()?;
            }
            ("sources", _) => return Err("\"sources\" must be a list of directories".into()),
            ("name", Value::String(s)) => settings.name = s,
            ("site", Value::String(s)) => {
                settings.site = normal_path(&s).ok_or_else(|| format!("the site \"{s}\" is outside of the project"))?;
            }
            ("commits", Value::String(s)) if is_web_address(&s) => settings.commits = s,
            ("repository", Value::String(s)) if is_web_address(&s) => settings.repository = s,
            ("commits" | "repository", Value::String(_)) => {
                return Err(format!("\"{key}\" must start with http:// or https://"));
            }
            ("version", Value::String(s)) => settings.version = s,
            ("name" | "site" | "commits" | "repository" | "version", _) => {
                return Err(format!("\"{key}\" must be a string"));
            }
            _ => return Err(format!("unknown setting \"{key}\"")),
        }
    }
    Ok(settings)
}

fn is_web_address(s: &str) -> bool {
    s.starts_with("http://") || s.starts_with("https://")
}

fn source_path(value: &Value) -> Result<String, String> {
    let s = value.as_str().ok_or("\"sources\" must hold only strings")?;
    normal_path(s).ok_or_else(|| format!("the source \"{s}\" is outside of the project"))
}

pub fn find_project() -> Result<Option<Project>, String> {
    let mut root = String::from(".");
    loop {
        let file = join(&root, SETTINGS_FILE);
        match fs::read(&file) {
            Ok(bs) => {
                let text = String::from_utf8(bs).map_err(|_| format!("{file} is not valid UTF-8"))?;
                let settings = read_settings(&text).map_err(|e| format!("{file}: {e}"))?;
                return Ok(Some(Project { root, settings }));
            }
            Err(e) if e.kind() == ErrorKind::NotFound => {}
            Err(_) => return Err(format!("can't read {file}")),
        }
        let here = fs::canonicalize(&root).map_err(|_| format!("can't read the directory {root}"))?;
        if here == Path::new("/") {
            return Ok(None);
        }
        root = if root == "." { "..".into() } else { format!("../{root}") };
    }
}

impl Project {
    pub fn find_documents(&self) -> Result<Vec<String>, String> {
        let site = format!("{}/", join(&self.root, &self.settings.site));
        let mut found = Vec::new();
        for source in &self.settings.sources {
            let path = join(&self.root, source);
            add_documents(&path, &mut found).map_err(|_| format!("can't read {path}"))?;
        }
        found.retain(|f| !f.starts_with(&site));
        found.sort_unstable();
        found.dedup();
        Ok(found)
    }
}

fn add_documents(source: &str, found: &mut Vec<String>) -> io::Result<()> {
    if fs::symlink_metadata(source)?.is_symlink() {
        return Err(ErrorKind::NotFound.into());
    }
    let is_shown = |e: &DirEntry| e.depth() == 0 || !e.file_name().as_encoded_bytes().starts_with(b".");
    for entry in WalkDir::new(source).into_iter().filter_entry(is_shown) {
        let entry = entry?;
        let path = entry.path().to_string_lossy();
        if entry.file_type().is_file() && path.ends_with(".ldoc") {
            let short = if source == "." { path.strip_prefix("./") } else { None };
            found.push(short.unwrap_or(&path).into());
        }
    }
    Ok(())
}
