use rustc_hash::FxHashMap;

use crate::address::{relative, section_anchor};
use crate::html::*;
use crate::model::{Document, Section};
use crate::page::{Address, Page, PageLink, Site};
use crate::path::directory;
use crate::render::render;

pub const STYLESHEET: &str = include_str!("style.css");
pub const SCRIPT: &str = include_str!("page.js");

pub struct Assets {
    pub style: String,
    pub script: String,
}

const BRANCH_ICON: &str = include_str!("branch.svg");

type Part = (&'static str, &'static str);

const METRICS: Part = ("metrics", "Page metrics");
const LINKS_HERE: Part = ("links-here", "Links to this page");
const FILES: Part = ("files", "Files from this page");
const CHUNKS: Part = ("chunks", "Chunks on this page");

pub struct PageList {
    before: String,
    entries: Vec<(usize, String)>,
    after: String,
}

pub type PageLists = FxHashMap<usize, PageList>;

pub fn layout(assets: &Assets, lists: &PageLists, page: &Page) -> String {
    let mut out = String::from("<!DOCTYPE html>\n");
    open(&mut out, "html", &[("lang", "en")]);
    head(&mut out, assets, page);
    open(&mut out, "body", &[]);
    crumbs(&mut out, page);
    open(&mut out, "nav", &[("class", "side"), ("id", "lists")]);
    site_list(&mut out, lists, page);
    contents(&mut out, page);
    close(&mut out, "nav");
    open(&mut out, "main", &[]);
    if page.document.is_draft {
        wrapped(&mut out, "p", &[("class", "label")], "Draft");
    }
    render(page, &mut out);
    bottom(&mut out, page);
    for tag in ["main", "body", "html"] {
        close(&mut out, tag);
    }
    out
}

fn head(out: &mut String, assets: &Assets, page: &Page) {
    let site = &*page.site.settings.name;
    open(out, "head", &[]);
    open(out, "meta", &[("charset", "utf-8")]);
    open(out, "meta", &[("name", "viewport"), ("content", "width=device-width, initial-scale=1")]);
    if page.title == site || site.is_empty() {
        wrapped(out, "title", &[], page.title);
    } else {
        wrapped(out, "title", &[], &format!("{} - {site}", page.title));
    }
    open(out, "link", &[("rel", "stylesheet"), ("href", &relative(&page.path, &assets.style))]);
    open(out, "script", &[("src", &relative(&page.path, &assets.script)), ("defer", "defer")]);
    close(out, "script");
    close(out, "head");
}

fn crumbs(out: &mut String, page: &Page) {
    open(out, "header", &[]);
    wrapped(out, "a", &[("class", "menu"), ("href", "#lists")], "Contents");
    let repository = &page.site.settings.repository;
    for (i, e) in page.chain.iter().enumerate() {
        wrapped(out, "a", &[("href", &e.href), ("aria-current", if e.here { "page" } else { "" })], e.title);
        if i == 0 && !repository.is_empty() {
            let name = "Source repository";
            open(out, "a", &[("class", "repository"), ("href", repository), ("title", name), ("aria-label", name)]);
            out.push_str(BRANCH_ICON);
            close(out, "a");
        }
    }
    close(out, "header");
}

fn site_list(out: &mut String, lists: &PageLists, page: &Page) {
    if let Some(top) = &page.tree {
        if !top.inside.is_empty() {
            whole_list(out, top);
        }
    } else if let Some(l) = page.shared.and_then(|up| lists.get(&up)) {
        out.push_str(&l.before);
        for (number, html) in &l.entries {
            if *number == page.document.number {
                site_item(out, &PageLink { title: page.title, href: "#top".into(), here: true, inside: Vec::new() });
            } else {
                out.push_str(html);
            }
        }
        out.push_str(&l.after);
    }
}

fn whole_list(out: &mut String, top: &PageLink) {
    wrapped(out, "h2", &[], "Site contents");
    open(out, "ul", &[("class", "pages")]);
    site_item(out, top);
    close(out, "ul");
}

fn site_item(out: &mut String, e: &PageLink) {
    open(out, "li", &[]);
    wrapped(out, "a", &[("href", &e.href), ("aria-current", if e.here { "page" } else { "" })], e.title);
    if !e.inside.is_empty() {
        open(out, "ul", &[]);
        e.inside.iter().for_each(|i| site_item(out, i));
        close(out, "ul");
    }
    close(out, "li");
}

pub fn page_lists<'a>(site: &Site<'a>) -> PageLists {
    let shares = |d: &&Document<'a>| site.below(d).iter().any(|c| site.shares_list(c).is_some());
    site.index.documents.iter().filter(shares).map(|d| (d.number, page_list(site, d))).collect()
}

fn page_list<'a>(site: &Site<'a>, up: &'a Document<'a>) -> PageList {
    let path = format!("{}\0", directory(up.home));
    let gap = || PageLink { title: "\0", href: String::new(), here: false, inside: Vec::new() };
    let item = |e: &PageLink| {
        let mut out = String::new();
        site_item(&mut out, e);
        out
    };
    let mut whole = String::new();
    if let Some(top) = site.tree_of(&path, &site.ancestors(up), vec![gap()]) {
        whole_list(&mut whole, &top);
    }
    let (before, after) = whole.split_once(&item(&gap())).unwrap_or_default();
    let entry = |c: &&'a Document<'a>| (c.number, item(&site.entry_of(&path, c, Vec::new())));
    PageList {
        before: before.into(), after: after.into(), entries: site.below(up).iter().map(entry).collect(),
    }
}

fn contents(out: &mut String, page: &Page) {
    let sections: Vec<_> = page.numbers.sections.iter().filter(|(_, number)| !number.is_empty()).collect();
    let parts = [(LINKS_HERE, !page.below.is_empty()), (FILES, !files_on(page).is_empty()),
        (CHUNKS, !names_on(page).is_empty())];
    if !sections.is_empty() || parts.iter().any(|(_, there)| *there) {
        wrapped(out, "h2", &[], "Page contents");
        open(out, "ul", &[("class", "toc")]);
        contents_items(out, &sections);
        contents_metrics(out, parts.into_iter().filter(|(_, there)| *there).map(|(part, _)| part).collect());
        close(out, "ul");
    }
}

fn contents_metrics(out: &mut String, parts: Vec<Part>) {
    if parts.is_empty() {
        return;
    }
    let link = |out: &mut String, (anchor, title): Part| {
        wrapped(out, "a", &[("href", &to_anchor(anchor))], title);
    };
    open(out, "li", &[]);
    link(out, METRICS);
    open(out, "ul", &[]);
    for part in parts {
        open(out, "li", &[]);
        link(out, part);
        close(out, "li");
    }
    close(out, "ul");
    close(out, "li");
}

fn contents_items(out: &mut String, mut sections: &[&(&Section, String)]) {
    while let [(s, number), rest @ ..] = sections {
        let deeper = rest.iter().take_while(|(inner, _)| s.level < inner.level).count();
        let (inside, after) = rest.split_at(deeper);
        open(out, "li", &[]);
        open(out, "a", &[("href", &to_anchor(&section_anchor(s)))]);
        wrapped(out, "span", &[("class", "number")], number);
        out.push(' ');
        words(out, &s.title);
        close(out, "a");
        if !inside.is_empty() {
            open(out, "ul", &[]);
            contents_items(out, inside);
            close(out, "ul");
        }
        close(out, "li");
        sections = after;
    }
}

fn files_on<'p>(page: &'p Page) -> Vec<(&'p str, &'p str)> {
    let shown = page.own_views().iter().filter(|v| !v.chunk.is_hidden);
    shown.filter_map(|v| Some((&*v.chunk.file.as_ref()?.0, &*v.anchor))).collect()
}

fn names_on<'p>(page: &'p Page) -> Vec<(&'p str, &'p str)> {
    let shown = page.own_views().iter().filter(|v| !v.chunk.is_hidden);
    shown.filter_map(|v| Some((v.chunk.name.as_deref()?, &*v.anchor))).collect()
}

fn bottom(out: &mut String, page: &Page) {
    if !page.below.is_empty() || !files_on(page).is_empty() || !names_on(page).is_empty() {
        wrapped(out, "h2", &[("class", "metrics"), ("id", METRICS.0)], METRICS.1);
    }
    if !page.below.is_empty() {
        open(out, "section", &[("class", "bottom"), ("id", LINKS_HERE.0)]);
        wrapped(out, "h3", &[], LINKS_HERE.1);
        for below in &page.below {
            open(out, "details", &[]);
            open(out, "summary", &[]);
            wrapped(out, "a", &[("href", &below.from.href)], below.from.title);
            close(out, "summary");
            open(out, "ul", &[]);
            for (to, place) in &below.places {
                open(out, "li", &[]);
                address_link(out, to);
                out.push_str(" from ");
                address_link(out, place);
                close(out, "li");
            }
            close(out, "ul");
            close(out, "details");
        }
        close(out, "section");
    }
    names(out, FILES, files_on(page));
    names(out, CHUNKS, names_on(page));
    let version = &page.site.settings.version;
    if !version.is_empty() && page.path == "index.html" {
        wrapped(out, "p", &[("class", "bottom")], &format!("Version {version}"));
    }
    wrapped(out, "footer", &[], "Generated by ldoc");
}

fn address_link(out: &mut String, to: &Address) {
    open(out, "a", &[("href", &to.href)]);
    if to.is_code {
        wrapped(out, "code", &[], &to.shown);
    } else {
        words(out, &to.shown);
    }
    close(out, "a");
}

fn names(out: &mut String, (id, title): Part, names: Vec<(&str, &str)>) {
    if names.is_empty() {
        return;
    }
    open(out, "section", &[("class", "bottom names"), ("id", id)]);
    wrapped(out, "h3", &[], title);
    open(out, "ul", &[]);
    for (name, anchor) in names {
        open(out, "li", &[]);
        open(out, "a", &[("href", &to_anchor(anchor))]);
        wrapped(out, "code", &[], name);
        close(out, "a");
        close(out, "li");
    }
    close(out, "ul");
    close(out, "section");
}
