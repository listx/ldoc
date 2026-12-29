use rustc_hash::{FxHashMap, FxHashSet};

use crate::address::*;
use crate::event::{Event, Node, enclosed};
use crate::index::{Index, folded};
use crate::model::*;
use crate::numbers::{Backlink, Backlinks, Key, Note, Numbers, backlinks, section_key};
use crate::path::{beside, directory};
use crate::project::Settings;
use crate::references::entry_file;
use crate::target::{Target, file_target};
use crate::text::*;

pub struct Site<'a> {
    pub settings: &'a Settings,
    pub published: bool,
    pub index: &'a Index<'a>,
    files: FxHashSet<&'a str>,
    pub numbers: Vec<Numbers<'a>>,
    things: FxHashMap<Key<'a>, usize>,
    hidden: FxHashSet<Key<'a>>,
    labels: FxHashMap<Key<'a>, (&'a str, usize)>,
    links: Backlinks<'a>,
    callers: FxHashMap<Key<'a>, Vec<Caller<'a>>>,
    children: Vec<Vec<&'a Document<'a>>>,
    parents: Vec<Option<&'a Document<'a>>>,
    glossary: Vec<Passage<'a>>,
}

struct Caller<'a> {
    document: &'a Document<'a>,
    chunk: &'a Chunk<'a>,
    anchor: String,
}

pub struct Passage<'a> {
    pub document: &'a Document<'a>,
    pub title: &'a str,
    pub events: &'a [Event],
}

#[derive(Clone)]
pub struct Address<'a> {
    pub shown: Str<'a>,
    pub is_code: bool,
    pub href: String,
    pub outside: bool,
}

pub struct ChunkView<'a> {
    pub chunk: &'a Chunk<'a>,
    pub anchor: String,
    pub callers: Vec<Address<'a>>,
    pub calls: Vec<(String, Address<'a>)>,
}

pub struct NoteView<'a> {
    pub number: usize,
    pub name: &'a str,
    pub anchor: String,
    pub ours: bool,
    pub passage: Passage<'a>,
}

pub struct PageLink<'a> {
    pub title: &'a str,
    pub href: String,
    pub here: bool,
    pub inside: Vec<PageLink<'a>>,
}

pub struct Below<'a> {
    pub from: PageLink<'a>,
    pub places: Vec<(Address<'a>, Address<'a>)>,
}

pub struct Page<'s, 'a> {
    pub site: &'s Site<'a>,
    pub document: &'a Document<'a>,
    pub path: String,
    pub title: &'a str,
    pub numbers: &'s Numbers<'a>,
    pub events: &'a [Event],
    targets: FxHashMap<(usize, &'a str), Address<'a>>,
    /// The chunks of the document, and then those of other documents that are shown on the page.
    views: Vec<ChunkView<'a>>,
    places: FxHashMap<(usize, usize), usize>,
    fragments: FxHashMap<(usize, &'a str), Passage<'a>>,
    pub notes: Vec<NoteView<'a>>,
    pub glossary: Vec<&'s Passage<'a>>,
    pub glossary_all: Vec<&'s Passage<'a>>,
    pub chain: Vec<PageLink<'a>>,
    pub tree: Option<PageLink<'a>>,
    pub shared: Option<usize>,
    pub below: Vec<Below<'a>>,
}

pub fn shown_documents<'a>(published: bool, index: &Index<'a>) -> Vec<&'a Document<'a>> {
    index.documents.iter().filter(|d| !(published && d.is_draft)).collect()
}

fn title_of<'a>(d: &'a Document<'a>) -> &'a str {
    d.sections().next().map_or(d.home, |s| &s.title)
}

impl<'a> Site<'a> {
    pub fn new(published: bool, settings: &'a Settings, index: &'a Index<'a>, files: FxHashSet<&'a str>) -> Site<'a> {
        let documents = index.documents;
        let numbers: Vec<_> = documents.iter().map(|d| Numbers::of(index, d)).collect();
        let shown = shown_documents(published, index);
        let links = backlinks(index, shown.iter().map(|d| (*d, &numbers[d.number])));
        let mut site = Site {
            settings,
            published,
            index,
            files,
            things: FxHashMap::default(),
            hidden: FxHashSet::default(),
            labels: FxHashMap::default(),
            links,
            callers: FxHashMap::default(),
            children: documents.iter().map(|_| Vec::new()).collect(),
            parents: vec![None; documents.len()],
            glossary: Vec::new(),
            numbers,
        };
        for (d, n) in documents.iter().zip(&site.numbers) {
            for t in n.things.iter().filter(|t| t.from.number == d.number) {
                if let Some(name) = t.name {
                    site.things.insert(Key::Name(d.number, name), t.number);
                }
            }
            let mut count = 0;
            for c in &d.chunks {
                if c.is_hidden {
                    site.hidden.extend(c.name.as_deref().map(|name| Key::Name(d.number, name)));
                    continue;
                }
                for part in &c.parts {
                    if let Part::Labeled(s) = part {
                        count += 1;
                        let chunk = c.name.as_deref().unwrap_or("");
                        site.labels.insert(Key::Name(d.number, slice(d.source, *s)), (chunk, count));
                    }
                }
            }
        }
        for d in &shown {
            site.add_callers(d);
            for (written, _) in &d.entries {
                let home = beside(d.home, &entry_file(written));
                let child = home.and_then(|home| index.homes.get(&*home).copied());
                if let Some(child) = child.filter(|c| !(published && c.is_draft)) {
                    site.children[d.number].push(child);
                    site.parents[child.number].get_or_insert(d);
                }
            }
        }
        if documents.iter().any(|d| !d.prints.is_empty()) {
            site.glossary = shown.iter().flat_map(|d| terms_in(d)).collect();
        }
        site
    }

    fn add_callers(&mut self, d: &'a Document<'a>) {
        for (chunk, anchor) in chunk_anchors(d) {
            for (e, n, anchor) in calls_in(self.index, d, chunk, &anchor) {
                let caller = Caller { document: d, chunk, anchor };
                self.callers.entry(Key::Name(e.number, &n.name)).or_default().push(caller);
            }
        }
    }

    fn address_of(&self, path: &str, d: &'a Document<'a>, written: &'a str) -> Address<'a> {
        match self.index.resolve(d, written) {
            Target::Outside => self.outside_address(path, d, written),
            Target::ToSection(e, s) => self.section_address(path, e, s),
            Target::ToName(e, n) => self.name_address(path, d, e, n),
            _ => Address { shown: written.into(), is_code: true, href: String::new(), outside: false },
        }
    }

    fn outside_address(&self, path: &str, d: &Document, written: &'a str) -> Address<'a> {
        if let Some(file) = file_target(written) {
            let there = beside(d.home, file).filter(|there| self.files.contains(&**there));
            let href = there.map_or(String::new(), |there| relative(path, &there));
            Address { shown: file.into(), is_code: true, href, outside: false }
        } else if let Some(hash) = written.strip_prefix("commit:") {
            let start = &self.settings.commits;
            let href = if start.is_empty() { String::new() } else { format!("{start}{hash}") };
            Address { shown: hash.into(), is_code: true, href, outside: !start.is_empty() }
        } else {
            let shown = written.strip_prefix("mailto:").unwrap_or(written);
            Address { shown: shown.into(), is_code: false, href: written.into(), outside: true }
        }
    }

    fn section_address(&self, path: &str, d: &Document, s: &'a Section<'a>) -> Address<'a> {
        let href = self.place_on(path, d, &section_anchor(s));
        Address { shown: (&*s.title).into(), is_code: false, href, outside: false }
    }

    fn place_on(&self, path: &str, d: &Document, anchor: &str) -> String {
        if self.published && d.is_draft {
            return String::new();
        }
        with_anchor(relative(path, &page_path(d.home)), anchor)
    }

    fn name_address(&self, path: &str, from: &Document, d: &Document, n: &'a Named<'a>) -> Address<'a> {
        let key = Key::Name(d.number, &n.name);
        let number = self.things.get(&key).copied().unwrap_or(0);
        let (shown, is_code): (Str, _) = match n.kind {
            Kind::Chunk => ((&*n.name).into(), true),
            Kind::Figure => (format!("Figure {number}").into(), false),
            Kind::Table => (format!("Table {number}").into(), false),
            Kind::Equation => (format!("Equation {number}").into(), false),
            Kind::LineLabel => (match self.labels.get(&key) {
                Some((chunk, i)) if from.number == d.number || chunk.is_empty() => i.to_string().into(),
                Some((chunk, i)) => format!("{chunk} {i}").into(),
                None => (&*n.name).into(),
            }, true),
            _ => ((&*n.name).into(), false),
        };
        let is_on_page = match n.kind {
            Kind::Chunk => !self.hidden.contains(&key),
            Kind::LineLabel => self.labels.contains_key(&key),
            _ => true,
        };
        let anchor = name_anchor(n.kind, number, &n.name);
        let href = if is_on_page { self.place_on(path, d, &anchor) } else { String::new() };
        Address { shown, is_code, href, outside: false }
    }

    fn view_chunk(&self, path: &str, d: &'a Document<'a>, chunk: &'a Chunk<'a>, anchor: String) -> ChunkView<'a> {
        let callers = chunk.name.as_deref().and_then(|name| self.callers.get(&Key::Name(d.number, name)));
        let caller_address = |c: &Caller<'a>| {
            let file = c.chunk.file.as_ref().map_or("", |(written, _)| written);
            let there = relative(path, &page_path(c.document.home));
            Address {
                shown: c.chunk.name.as_deref().unwrap_or(file).into(),
                is_code: true,
                href: if c.chunk.is_hidden { String::new() } else { with_anchor(there, &c.anchor) },
                outside: false,
            }
        };
        let calls = calls_in(self.index, d, chunk, &anchor).into_iter();
        ChunkView {
            chunk,
            callers: callers.into_iter().flatten().map(caller_address).collect(),
            calls: calls.map(|(e, n, place)| (place, self.name_address(path, d, e, n))).collect(),
            anchor,
        }
    }

    pub fn ancestors(&self, d: &'a Document<'a>) -> Vec<&'a Document<'a>> {
        let mut chain = vec![d];
        while let Some(up) = self.parents[chain[chain.len() - 1].number] {
            if chain.iter().any(|x| x.number == up.number) {
                break;
            }
            chain.push(up);
        }
        chain.reverse();
        chain
    }

    pub fn tree_of(&self, path: &str, chain: &[&'a Document<'a>], lowest: Vec<PageLink<'a>>) -> Option<PageLink<'a>> {
        let (d, rest) = chain.split_first()?;
        let Some(next) = rest.first() else { return Some(self.entry_of(path, d, lowest)) };
        let mut below = self.tree_of(path, rest, lowest);
        let inside = self.children[d.number].iter().map(|c| {
            let deeper = if c.number == next.number { below.take() } else { None };
            deeper.unwrap_or_else(|| self.entry_of(path, c, Vec::new()))
        }).collect();
        Some(self.entry_of(path, d, inside))
    }

    pub fn below(&self, d: &Document) -> &[&'a Document<'a>] {
        &self.children[d.number]
    }

    pub fn shares_list(&self, d: &Document) -> Option<&'a Document<'a>> {
        self.parents[d.number].filter(|up| self.below(d).is_empty() && directory(d.home) == directory(up.home))
    }

    pub fn entry_of(&self, path: &str, d: &'a Document<'a>, inside: Vec<PageLink<'a>>) -> PageLink<'a> {
        let there = page_path(d.home);
        let href = with_anchor(relative(path, &there), "");
        PageLink { title: title_of(d), href, here: there == path, inside }
    }

    fn backlinks_to(&self, path: &str, d: &'a Document<'a>) -> Vec<Below<'a>> {
        let mut all: Vec<(Address<'a>, &Backlink<'a>)> = Vec::new();
        let links = |key| self.links.get(&key).into_iter().flatten().filter(|b| b.from.number != d.number);
        for s in d.sections() {
            all.extend(links(section_key(d, s)).map(|b| (self.section_address(path, d, s), b)));
        }
        for n in &d.names {
            all.extend(links(Key::Name(d.number, &n.name)).map(|b| (self.name_address(path, d, d, n), b)));
        }
        all.sort_by_key(|(_, b)| b.from.number);
        all.chunk_by(|a, b| a.1.from.number == b.1.from.number).map(|group| Below {
            from: self.entry_of(path, group[0].1.from, Vec::new()),
            places: group.iter().map(|(to, b)| (to.clone(), place_in(path, b))).collect(),
        }).collect()
    }
}

fn place_in<'a>(path: &str, b: &Backlink<'a>) -> Address<'a> {
    let href = with_anchor(relative(path, &page_path(b.from.home)), &link_anchor(b.number));
    let shown = if b.section.is_empty() { "at the top".into() } else { b.section.clone().into() };
    Address { shown, is_code: false, href, outside: false }
}

fn with_anchor(page: String, anchor: &str) -> String {
    match (&*page, anchor) {
        ("", "") => "#top".into(),
        (_, "") => page,
        _ => page + "#" + anchor,
    }
}

fn chunk_anchors<'a>(d: &'a Document<'a>) -> Vec<(&'a Chunk<'a>, String)> {
    let mut count = 0;
    d.chunks.iter().map(|c| (c, match &c.name {
        Some(name) => name_anchor(Kind::Chunk, 0, name),
        None => {
            count += 1;
            format!("ba-{count}")
        }
    })).collect()
}

fn calls_in<'a>(index: &Index<'a>, d: &'a Document<'a>, chunk: &Chunk, anchor: &str)
    -> Vec<(&'a Document<'a>, &'a Named<'a>, String)> {
    let mut seen: FxHashMap<String, usize> = FxHashMap::default();
    chunk.refs().filter_map(|(written, _)| {
        let Target::ToName(e, n) = index.resolve_name(d, written) else { return None };
        let used = name_anchor(Kind::Chunk, 0, &n.name);
        let times = seen.get(&used).copied().unwrap_or(0) + 1;
        let place = use_anchor(anchor, &used, times);
        seen.insert(used, times);
        Some((e, n, place))
    }).collect()
}

fn environment_at<'a>(d: &'a Document<'a>, kind: &str, at: usize) -> &'a [Event] {
    let es = &d.events;
    for (i, e) in es.iter().enumerate() {
        if let Event::Open(Node::Environment(s)) = e
            && slice(d.source, *s) == kind
        {
            let (given, inside) = settings(d.source, &es[i + 1..]);
            if given.iter().any(|g| g.at.start == at) {
                return enclosed(inside).0;
            }
        }
    }
    &[]
}

fn add_fragments<'a>(index: &Index<'a>, d: &'a Document<'a>, marks: &'a [Mark<'a>],
    found: &mut Vec<(&'a str, Passage<'a>)>) {
    for m in marks {
        let Mark::Used(written, _, given) = m else { continue };
        if let Target::ToName(e, n) = index.resolve_name(d, written) {
            let events = environment_at(e, "fragment", n.at.start);
            found.push((written, Passage { document: e, title: &n.name, events }));
        }
        for g in given {
            add_fragments(index, d, &g.marks, found);
        }
    }
}

fn view_note<'a>(d: &Document, n: &Note<'a>) -> NoteView<'a> {
    let ours = n.from.number == d.number;
    let mut anchor = name_anchor(Kind::Footnote, 0, n.name);
    let mut events = &[][..];
    if !ours {
        anchor += &format!("~{}", n.number);
        if let Some(named) = n.from.find_name(n.name) {
            events = environment_at(n.from, "footnote", named.at.start);
        }
    }
    NoteView { number: n.number, name: n.name, anchor, ours, passage: Passage { document: n.from, title: n.name, events } }
}

fn terms_in<'a>(d: &'a Document<'a>) -> Vec<Passage<'a>> {
    let mut found = Vec::new();
    if !d.names.iter().any(|n| n.kind == Kind::Term) {
        return found;
    }
    let mut es = &d.events[..];
    while let [e, rest @ ..] = es {
        es = rest;
        if let (Event::Open(Node::Item), [Event::Open(Node::TermName), name @ ..]) = (e, rest) {
            let at = first_place(name);
            let (item, after) = enclosed(rest);
            es = after;
            if let Some(n) = d.names.iter().find(|n| n.kind == Kind::Term && n.at.start == at) {
                found.push(Passage { document: d, title: &n.name, events: item });
            }
        }
    }
    found
}

fn sorted<'s, 'a>(terms: impl Iterator<Item = &'s Passage<'a>>) -> Vec<&'s Passage<'a>> {
    let mut terms: Vec<_> = terms.collect();
    terms.sort_by_cached_key(|p| (folded(p.title), p.title));
    terms
}

fn crumb<'a>(site: &Site<'a>, path: &str, d: &'a Document<'a>) -> PageLink<'a> {
    let e = site.entry_of(path, d, Vec::new());
    let name = &*site.settings.name;
    if d.home == "index.ldoc" && !name.is_empty() { PageLink { title: name, ..e } } else { e }
}

impl<'s, 'a> Page<'s, 'a> {
    pub fn new(site: &'s Site<'a>, d: &'a Document<'a>) -> Page<'s, 'a> {
        let path = page_path(d.home);
        let mut fragments = Vec::new();
        add_fragments(site.index, d, &d.marks, &mut fragments);
        let numbers = &site.numbers[d.number];
        let prints = !d.prints.is_empty();
        let all_terms = || site.glossary.iter().filter(|_| prints);
        let chain = site.ancestors(d);
        let shared = site.shares_list(d).map(|up| up.number);
        let below = || site.below(d).iter().map(|c| site.entry_of(&path, c, Vec::new())).collect();
        let mut page = Page {
            site,
            document: d,
            title: title_of(d),
            numbers,
            events: &d.events,
            targets: FxHashMap::default(),
            views: Vec::new(),
            places: FxHashMap::default(),
            fragments: FxHashMap::default(),
            notes: numbers.notes.iter().map(|n| view_note(d, n)).collect(),
            glossary: sorted(all_terms().filter(|p| p.document.number == d.number)),
            glossary_all: sorted(all_terms()),
            chain: chain.iter().map(|a| crumb(site, &path, a)).collect(),
            tree: if shared.is_some() { None } else { site.tree_of(&path, &chain, below()) },
            shared,
            below: site.backlinks_to(&path, d),
            path,
        };
        page.add_views(d);
        page.add_targets(d, &d.events);
        for (_, p) in &fragments {
            page.add_passage(p);
        }
        let notes = std::mem::take(&mut page.notes);
        notes.iter().for_each(|n| page.add_passage(&n.passage));
        page.notes = notes;
        for p in page.glossary_all.clone() {
            page.add_passage(p);
        }
        page.fragments = fragments.into_iter().map(|(written, p)| ((d.number, written), p)).collect();
        page
    }

    fn add_passage(&mut self, p: &Passage<'a>) {
        self.add_targets(p.document, p.events);
        let is_code = |e: &Event| {
            matches!(e, Event::Open(Node::Environment(s)) if slice(p.document.source, *s) == "code")
        };
        if p.document.number != self.document.number && p.events.iter().any(is_code) {
            self.add_views(p.document);
        }
    }

    fn add_targets(&mut self, d: &'a Document<'a>, events: &[Event]) {
        for e in events {
            if let Event::Open(Node::Link(s)) = e {
                let written = slice(d.source, *s);
                let address = || self.site.address_of(&self.path, d, written);
                self.targets.entry((d.number, written)).or_insert_with(address);
            }
        }
    }

    fn add_views(&mut self, d: &'a Document<'a>) {
        for (chunk, anchor) in chunk_anchors(d) {
            self.places.insert((d.number, chunk.at.start), self.views.len());
            self.views.push(self.site.view_chunk(&self.path, d, chunk, anchor));
        }
    }

    pub fn own_views(&self) -> &[ChunkView<'a>] {
        &self.views[..self.document.chunks.len()]
    }

    pub fn target_in(&self, d: &Document, written: &'a str) -> Option<&Address<'a>> {
        self.targets.get(&(d.number, written))
    }

    pub fn chunk_at(&self, d: &Document, at: usize) -> Option<&ChunkView<'a>> {
        self.places.get(&(d.number, at)).map(|&i| &self.views[i])
    }

    pub fn fragment_in<'b>(&'b self, d: &Document, written: &'b str) -> Option<&'b Passage<'a>> {
        self.fragments.get(&(d.number, written))
    }
}
