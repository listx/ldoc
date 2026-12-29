use std::collections::BTreeSet;
use std::fs;

use crate::address::page_path;
use crate::index::{Index, folded};
use crate::layout::{Assets, SCRIPT, STYLESHEET, layout, page_lists};
use crate::links::files_of;
use crate::page::{Page, Site, shown_documents};
use crate::path::join;
use crate::project::Project;
use crate::report::error_report;
use crate::store::{Wanted, fingerprint};
use crate::world::Sources;

pub fn linked_files(published: bool, index: &Index) -> BTreeSet<String> {
    shown_documents(published, index).into_iter().flat_map(files_of).filter_map(|u| u.path).collect()
}

pub fn make_files(published: bool, project: &Project, s: &Sources, index: &Index) -> Result<Vec<Wanted>, String> {
    let (graph, plans) = s.plan(index);
    let documents: Vec<_> = index.documents.iter().collect();
    let found = s.problems(Some(&project.root), index, &graph, &plans, &documents);
    let errors: String = documents.iter().zip(&found).map(|(d, f)| error_report(d.path, d.original, f)).collect();
    if !errors.is_empty() {
        return Err(errors);
    }
    if !index.whole {
        return Err("ldoc: without these files, there is no site\n".into());
    }
    let linked = s.passes.timed("linked files", || {
        let mut read = Vec::new();
        for path in linked_files(published, index) {
            let full = join(&project.root, &path);
            if !fs::metadata(&full).is_ok_and(|m| m.is_dir()) {
                let bs = fs::read(&full).map_err(|_| format!("ldoc: can't read {full}\n"))?;
                read.push((path, bs));
            }
        }
        Ok::<_, String>(read)
    })?;
    let present = linked.iter().map(|(path, _)| &**path).collect();
    let site = s.passes.timed("site", || Site::new(published, &project.settings, index, present));
    let files = s.passes.timed("pages", || {
        let file = |path: &str, bs| Wanted::new(join(&project.settings.site, path), None, bs);
        let hash = |text: &str| fingerprint(text.as_bytes())[..12].to_string();
        let style = format!("style-{}.css", hash(STYLESHEET));
        let assets = Assets { style, script: format!("script-{}.js", hash(SCRIPT)) };
        let lists = page_lists(&site);
        let mut files = vec![file(&assets.style, STYLESHEET.into()), file(&assets.script, SCRIPT.into())];
        files.extend(s.passes.map("pages", &shown_documents(published, index), |d| {
            file(&page_path(d.home), layout(&assets, &lists, &Page::new(&site, d)).into_bytes())
        }));
        files.extend(linked.iter().map(|(path, bs)| file(path, bs.clone())));
        files
    });
    match clash_in(&files) {
        Some((a, b)) => Err(format!("ldoc: the site can't have both {a} and {b}\n")),
        None => Ok(files),
    }
}

fn clash_in(files: &[Wanted]) -> Option<(&str, &str)> {
    let mut paths: Vec<_> = files.iter().map(|w| (folded(&w.path), &*w.path)).collect();
    paths.sort_by(|a, b| a.0.cmp(&b.0));
    paths.windows(2).find(|w| w[0].0 == w[1].0).map(|w| (w[0].1, w[1].1))
}
