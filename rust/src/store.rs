use std::fs::{self, Metadata, Permissions};
use std::io::{self, ErrorKind};
use std::os::unix::fs::{MetadataExt, PermissionsExt};
use std::path::Path;

use rustc_hash::{FxHashMap, FxHashSet};
use ring::digest::{SHA256, digest};

use crate::world::Passes;
use crate::path::{join, normal_path};

#[derive(Clone)]
pub struct Entry {
    pub path: String,
    pub digest: String,
    pub size: i64,
    pub changed: i64,
}

pub fn fingerprint(bs: &[u8]) -> String {
    digest(&SHA256, bs).as_ref().iter().map(|b| format!("{b:02x}")).collect()
}

const HEADER: &str = "ldoc-manifest 1\n";

fn show_manifest(entries: &[Entry]) -> String {
    let lines = entries.iter().map(|e| format!("{}\t{}\t{}\t{}\n", e.digest, e.size, e.changed, e.path));
    std::iter::once(HEADER.into()).chain(lines).collect()
}

fn read_manifest(text: &str) -> Vec<Entry> {
    text.strip_prefix(HEADER).unwrap_or("").lines().filter_map(read_entry).collect()
}

fn read_entry(line: &str) -> Option<Entry> {
    let mut fields = line.splitn(4, '\t');
    let (digest, size, changed, path) = (fields.next()?, fields.next()?, fields.next()?, fields.next()?);
    let (size, changed) = (read_number(size)?, read_number(changed)?);
    (normal_path(path).as_deref() == Some(path))
        .then(|| Entry { path: path.into(), digest: digest.into(), size, changed })
}

pub fn read_number(text: &str) -> Option<i64> {
    (text.len() < 20 && text.bytes().all(|b| b.is_ascii_digit())).then(|| text.parse().ok())?
}

pub struct Wanted {
    pub path: String,
    pub mode: Option<u32>,
    pub content: Vec<u8>,
    pub digest: String,
}

impl Wanted {
    pub fn new(path: String, mode: Option<&str>, content: Vec<u8>) -> Wanted {
        let digest = fingerprint(&content);
        Wanted { path, mode: mode.and_then(|m| u32::from_str_radix(m, 8).ok()), content, digest }
    }
}

enum Action<'w> {
    Keep(Entry),
    Allow(&'w Wanted, Entry, u32),
    Save(&'w Wanted, Option<u32>),
    Forget,
    Delete(String),
    Refuse(String, &'static str),
}

#[derive(Default)]
pub struct Stored {
    pub written: Vec<String>,
    pub deleted: Vec<String>,
    pub refused: Vec<(String, &'static str)>,
    /// The files that we couldn't write, in the order that we tried them.
    pub failed: Vec<String>,
}

impl Stored {
    pub fn problems(&self, command: &str, root: &str) -> String {
        let mut out: String = self.failed.iter().rev().map(|p| format!("ldoc: can't write {p}\n")).collect();
        if !self.refused.is_empty() {
            out += "ldoc: nothing was written, because these are in the way:\n";
            out.extend(self.refused.iter().map(|(path, why)| format!("  {}: {why}\n", join(root, path))));
            out += &format!("If you don't need what is in them, \"ldoc {command} --force\" replaces them.\n");
        }
        out
    }
}

pub fn own_file(root: &str, name: &str) -> String {
    join(root, &format!(".ldoc/{name}"))
}

struct Store<'s> {
    root: &'s str,
    force: bool,
    old: FxHashMap<String, Entry>,
}

pub fn store_files(passes: &Passes, root: &str, name: &str, force: bool, files: &[Wanted]) -> Stored {
    let old = old_manifest(root, name);
    let names: FxHashSet<_> = files.iter().map(|w| &*w.path).collect();
    let gone: Vec<_> = old.iter().filter(|e| !names.contains(&*e.path)).cloned().collect();
    let store = Store { root, force, old: old.into_iter().map(|e| (e.path.clone(), e)).collect() };
    let stale: Vec<_> = gone.iter().map(|e| store.look_at_stale(e)).collect();
    let fresh: Vec<_> = passes.map("write", files, |w| store.look_at(w));
    let mut done = Stored::default();
    for action in fresh.iter().chain(&stale) {
        if let Action::Refuse(path, why) = action {
            done.refused.push((path.clone(), why));
        }
    }
    if !done.refused.is_empty() {
        return done;
    }
    let mut entries = Vec::new();
    for action in &stale {
        store.note(action, store.act(action), &mut entries, &mut done);
    }
    let results = passes.map("write", &fresh, |action| store.act(action));
    for (action, result) in fresh.iter().zip(results) {
        store.note(action, result, &mut entries, &mut done);
    }
    if !save_own(root, name, show_manifest(&entries).as_bytes()) {
        done.failed.push(own_file(root, name));
    }
    done
}

pub fn old_manifest(root: &str, name: &str) -> Vec<Entry> {
    fs::read_to_string(own_file(root, name)).map(|text| read_manifest(&text)).unwrap_or_default()
}

fn permissions(m: &Metadata) -> u32 {
    m.mode() & 0o777
}

fn entry_of(w: &Wanted, m: &Metadata) -> Entry {
    let changed = m.mtime() * 1_000_000_000 + m.mtime_nsec();
    Entry { path: w.path.clone(), digest: w.digest.clone(), size: m.len() as i64, changed }
}

impl Store<'_> {
    fn full(&self, path: &str) -> String {
        join(self.root, path)
    }

    fn look_at<'w>(&self, w: &'w Wanted) -> Action<'w> {
        let refuse = |why| Action::Refuse(w.path.clone(), why);
        let m = match fs::symlink_metadata(self.full(&w.path)) {
            Ok(m) => m,
            Err(e) if matches!(e.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory) => return self.saving(w, None),
            Err(_) => return refuse("it can't be read"),
        };
        if m.is_dir() {
            return refuse("it is a directory");
        }
        if !m.is_file() {
            return if self.force { self.saving(w, None) } else { refuse("it is a link or a special file") };
        }
        match self.look_inside(w, &m) {
            Action::Allow(..) if !self.stays_inside(&w.path) => refuse("a link leads out of the project"),
            action => action,
        }
    }

    fn look_inside<'w>(&self, w: &'w Wanted, m: &Metadata) -> Action<'w> {
        let refuse = |why| Action::Refuse(w.path.clone(), why);
        let mode = w.mode.unwrap_or(permissions(m));
        let entry = entry_of(w, m);
        let recorded = self.old.get(&w.path);
        let known = recorded.is_some_and(|e| {
            e.digest == entry.digest && e.size == entry.size && e.changed == entry.changed
        });
        if !known {
            let Ok(bs) = fs::read(self.full(&w.path)) else { return refuse("it can't be read") };
            let digest = fingerprint(&bs);
            if digest != w.digest {
                return match recorded {
                    _ if self.force => self.saving(w, Some(mode)),
                    Some(e) if e.digest == digest => self.saving(w, Some(mode)),
                    Some(_) => refuse("it was changed after ldoc wrote it"),
                    None => refuse("it isn't a file that ldoc wrote"),
                };
            }
        }
        if mode == permissions(m) { Action::Keep(entry) } else { Action::Allow(w, entry, mode) }
    }

    fn saving<'w>(&self, w: &'w Wanted, mode: Option<u32>) -> Action<'w> {
        if self.stays_inside(&w.path) {
            Action::Save(w, w.mode.or(mode))
        } else {
            Action::Refuse(w.path.clone(), "a link leads out of the project")
        }
    }

    fn stays_inside(&self, path: &str) -> bool {
        let Ok(top) = fs::canonicalize(self.root) else { return false };
        let above = Path::new(path).ancestors().skip(1);
        let real = above.map(|dir| Path::new(self.root).join(dir)).find_map(|dir| fs::canonicalize(dir).ok());
        real.is_some_and(|real| real.starts_with(&top))
    }

    fn look_at_stale(&self, e: &Entry) -> Action<'static> {
        let full = self.full(&e.path);
        if !fs::symlink_metadata(&full).is_ok_and(|m| m.is_file()) || !self.stays_inside(&e.path) {
            return Action::Forget;
        }
        match fs::read(&full) {
            Err(_) => Action::Refuse(e.path.clone(), "it can't be read"),
            Ok(bs) if self.force || fingerprint(&bs) == e.digest => Action::Delete(e.path.clone()),
            Ok(_) => Action::Refuse(e.path.clone(),
                "ldoc doesn't need it any more, but it was changed after ldoc wrote it"),
        }
    }

    fn act(&self, action: &Action) -> io::Result<Option<Entry>> {
        match action {
            Action::Keep(e) => Ok(Some(e.clone())),
            Action::Forget | Action::Refuse(..) => Ok(None),
            Action::Allow(w, e, mode) => {
                fs::set_permissions(self.full(&w.path), Permissions::from_mode(*mode))?;
                Ok(Some(e.clone()))
            }
            Action::Save(w, mode) => self.save(w, *mode).map(Some),
            Action::Delete(path) => fs::remove_file(self.full(path)).map(|_| None),
        }
    }

    fn note(&self, action: &Action, result: io::Result<Option<Entry>>, entries: &mut Vec<Entry>, done: &mut Stored) {
        let (path, list) = match action {
            Action::Allow(w, ..) | Action::Save(w, _) => (&w.path, &mut done.written),
            Action::Delete(path) => (path, &mut done.deleted),
            _ => return entries.extend(result.ok().flatten()),
        };
        match result {
            Ok(entry) => {
                list.push(path.clone());
                entries.extend(entry);
            }
            Err(_) => {
                entries.extend(self.old.get(path).cloned());
                done.failed.push(self.full(path));
            }
        }
    }

    fn save(&self, w: &Wanted, mode: Option<u32>) -> io::Result<Entry> {
        let target = self.full(&w.path);
        if let Some(dir) = Path::new(&target).parent() {
            fs::create_dir_all(dir)?;
        }
        replace_file(&target, &w.content, mode)?;
        Ok(entry_of(w, &fs::symlink_metadata(&target)?))
    }
}

pub fn replace_file(target: &str, bs: &[u8], mode: Option<u32>) -> io::Result<()> {
    let temporary = format!("{target}.ldoc-tmp");
    fs::write(&temporary, bs)?;
    if let Some(mode) = mode {
        fs::set_permissions(&temporary, Permissions::from_mode(mode))?;
    }
    fs::rename(temporary, target)
}

pub fn save_own(root: &str, name: &str, bs: &[u8]) -> bool {
    let target = own_file(root, name);
    if fs::read(&target).is_ok_and(|old| old == bs) {
        return true;
    }
    fs::create_dir_all(join(root, ".ldoc")).and_then(|_| replace_file(&target, bs, None)).is_ok()
}
