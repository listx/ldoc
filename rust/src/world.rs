use std::fs;
use std::time::Instant;

use rayon::prelude::*;

use crate::chunks::Graph;
use crate::diagnostic::{Diagnostic, problem};
use crate::expand::Plans;
use crate::index::Index;
use crate::input::{read_text, repaired};
use crate::links::{FileUse, files_of, link_problems};
use crate::model::{Document, Input, read_document};
use crate::path::{join, normal_path};
use crate::project::{Project, find_project};
use crate::references::reference_problems;

pub struct Passes {
    timings: bool,
    alone: Vec<String>,
}

impl Passes {
    pub fn read() -> Passes {
        let names = std::env::var("LDOC_ONE_THREAD").unwrap_or_default();
        Passes {
            timings: std::env::var_os("LDOC_TIMINGS").is_some_and(|v| !v.is_empty()),
            alone: names.split(' ').map(String::from).collect(),
        }
    }

    pub fn timed<T>(&self, name: &str, work: impl FnOnce() -> T) -> T {
        let before = Instant::now();
        let result = work();
        if self.timings {
            eprintln!("{name} {} us", before.elapsed().as_micros());
        }
        result
    }

    pub fn map<'t, T: Sync, R: Send>(&self, name: &str, xs: &'t [T], f: impl Fn(&'t T) -> R + Sync + Send) -> Vec<R> {
        if self.alone.iter().any(|a| a == name || a == "all") {
            xs.iter().map(f).collect()
        } else {
            xs.par_iter().map(f).collect()
        }
    }
}

pub const NO_PROJECT: &str = "there is no ldoc.toml in this directory or in one above it";

struct Choice {
    path: String,
    home: String,
    chosen: bool,
}

pub struct Sources {
    pub passes: Passes,
    pub project: Option<Project>,
    pub inputs: Vec<Input>,
    /// Whether we could read all of the files.
    whole: bool,
    /// Whether we could read all of the files that were asked for.
    pub complete: bool,
}

fn find_choices(files: &[String]) -> Result<(Option<Project>, Vec<Choice>), String> {
    let Some(project) = find_project()? else {
        if files.is_empty() {
            return Err(NO_PROJECT.into());
        }
        let choice = |f: &String| Choice { path: f.clone(), home: f.clone(), chosen: true };
        return Ok((None, files.iter().map(choice).collect()));
    };
    let found = project.find_documents()?;
    let given: Vec<_> = files.iter().map(|f| (f, real_home(&project.root, f))).collect();
    let mut choices = Vec::new();
    for path in found {
        let home = home_in(&project.root, &path).to_string();
        choices.push(match given.iter().find(|g| g.1 == home) {
            Some((f, _)) => Choice { path: f.to_string(), home, chosen: true },
            None => Choice { path, home, chosen: files.is_empty() },
        });
    }
    let known = choices.len();
    for (path, home) in given {
        if !choices[..known].iter().any(|c| c.home == home) {
            choices.push(Choice { path: path.clone(), home, chosen: true });
        }
    }
    Ok((Some(project), choices))
}

pub fn home_in<'p>(root: &str, path: &'p str) -> &'p str {
    if root == "." { path } else { &path[root.len() + 1..] }
}

fn canonical(path: &str) -> Option<String> {
    Some(fs::canonicalize(path).ok()?.to_string_lossy().into_owned())
}

pub fn real_home(root: &str, path: &str) -> String {
    let inside = || Some(canonical(path)?.strip_prefix(&format!("{}/", canonical(root)?))?.to_string());
    inside().unwrap_or(path.into())
}

pub fn can_not_read(path: &str) {
    eprintln!("ldoc: can't read {path}");
}

impl Sources {
    pub fn open(files: &[String]) -> Result<Sources, String> {
        let passes = Passes::read();
        let (project, choices) = passes.timed("find", || find_choices(files))?;
        let (mut whole, mut complete) = (project.is_some(), true);
        let mut inputs = Vec::with_capacity(choices.len());
        passes.timed("read", || {
            let texts = passes.map("read", &choices, |c| {
                let (original, problems) = read_text(fs::read(&c.path).ok()?);
                let repaired = (!problems.is_empty()).then(|| repaired(&original));
                Some((original, problems, repaired))
            });
            for (c, text) in choices.into_iter().zip(texts) {
                let Some((original, problems, repaired)) = text else {
                    can_not_read(&c.path);
                    whole = false;
                    complete &= !c.chosen;
                    continue;
                };
                inputs.push(Input { path: c.path, home: c.home, original, repaired, problems, chosen: c.chosen });
            }
        });
        Ok(Sources { passes, project, inputs, whole, complete })
    }

    pub fn root(&self) -> &str {
        self.project.as_ref().map_or(".", |p| &p.root)
    }

    pub fn documents(&self) -> Vec<Document<'_>> {
        self.passes.timed("parse", || {
            let mut documents = self.passes.map("parse", &self.inputs, read_document);
            crate::index::number_documents(&mut documents);
            documents
        })
    }

    pub fn index<'a>(&self, documents: &'a [Document<'a>]) -> Index<'a> {
        self.passes.timed("index", || Index::new(self.whole, documents))
    }

    pub fn plan<'a>(&self, index: &Index<'a>) -> (Graph<'a>, Plans<'a>) {
        let graph = self.passes.timed("graph", || Graph::new(index));
        let plans = self.passes.timed("plans", || Plans::new(index, &graph));
        (graph, plans)
    }

    pub fn problems<'a>(&self, root: Option<&str>, index: &Index<'a>, graph: &Graph<'a>, plans: &Plans<'a>,
        documents: &[&'a Document<'a>]) -> Vec<Vec<Diagnostic>> {
        let mut found: Vec<_> = self.passes.timed("check", || {
            self.passes.map("check", documents, |d| problems_in(index, graph, plans, d))
        });
        self.passes.timed("files", || {
            let Some(root) = root else { return };
            let top = canonical(root);
            for (d, found) in documents.iter().zip(&mut found).filter(|(d, _)| d.usable) {
                let uses = files_of(d);
                let missing = uses.iter().filter_map(|u| missing_file(root, top.as_deref(), index, u));
                found.splice(0..0, missing.collect::<Vec<_>>());
            }
        });
        found
    }
}

fn problems_in<'a>(index: &Index<'a>, graph: &Graph<'a>, plans: &Plans<'a>, d: &'a Document<'a>) -> Vec<Diagnostic> {
    let mut found = d.problems.clone();
    if d.usable {
        found.extend(index.repeated_ids(d));
        found.extend(index.repeated_outputs(d));
        found.extend(graph.problems(index, d));
        found.extend_from_slice(plans.problems(d));
        found.extend(link_problems(index, d));
        found.extend(reference_problems(index, d));
    }
    found
}

fn missing_file(root: &str, top: Option<&str>, index: &Index, u: &FileUse) -> Option<Diagnostic> {
    let bad = |code, message: &str| Some(problem(code, u.at.start, u.at.end, message));
    let outside = "this path doesn't lead to a file of the project";
    let Some(path) = &u.path else { return bad("bad-path", outside) };
    let (Some(top), Some(file)) = (top, canonical(&join(root, path))) else {
        if index.is_tangled(path) {
            return None;
        }
        return bad("unknown-file", &format!("there is no file \"{path}\" in the project"));
    };
    if file != top && !file.strip_prefix(top).is_some_and(|rest| rest.starts_with('/')) {
        bad("bad-path", outside)
    } else if u.is_image && fs::metadata(&file).is_ok_and(|m| m.is_dir()) {
        bad("unknown-file", "this is a directory, not an image")
    } else {
        None
    }
}

pub struct Base {
    top: String,
    here: String,
}

impl Base {
    pub fn new(root: &str) -> Base {
        Base { top: canonical(root).unwrap_or(root.into()), here: real_home(root, ".") }
    }

    pub fn home_of(&self, path: &str) -> Option<String> {
        match path.strip_prefix(&self.top).and_then(|rest| rest.strip_prefix('/')) {
            Some(rest) => normal_path(rest),
            None if path.starts_with('/') => None,
            None => normal_path(&join(&self.here, path)),
        }
    }
}
