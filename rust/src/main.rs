use std::env;
use std::fs;
use std::io::{self, BufRead, Read, Write};
use std::os::unix::fs::PermissionsExt;
use std::process::ExitCode;

use rustc_hash::FxHashMap;

use ldoc::diagnostic::Diagnostic;
use ldoc::dump::dump;
use ldoc::event::{Event, Log};
use ldoc::expand::Plans;
use ldoc::format::{format, missing_ids};
use ldoc::id::new_id;
use ldoc::index::Index;
use ldoc::input::{input_problems, read_text, text_of};
use ldoc::locate::{Position, origins_of, read_position, tangled_from};
use ldoc::model::Document;
use ldoc::outline::outline;
use ldoc::parser::{parse, parse_document};
use ldoc::path::join;
use ldoc::project::find_project;
use ldoc::report::{error_report, json_report, terminal_report};
use ldoc::serve::serve;
use ldoc::source_map::{Mapped, Origin, map_file, map_part, read_map};
use ldoc::store::{Stored, Wanted, fingerprint, own_file, replace_file, save_own, store_files};
use ldoc::translate::{Mention, mentions, translated};
use ldoc::weave::make_files;
use ldoc::world::{Base, NO_PROJECT, Sources, can_not_read};

#[global_allocator]
static ALLOCATOR: mimalloc::MiMalloc = mimalloc::MiMalloc;

const USAGE: &str = "usage: ldoc check [--json] [FILE...]
       ldoc dump [FILE...]
       ldoc fmt [--check] [FILE...]
       ldoc lint
       ldoc map
       ldoc outline FILE...
       ldoc serve [--port PORT]
       ldoc tangle [--force]
       ldoc weave [--force] [--publish]
       ldoc where FILE:LINE[:COLUMN]
       ldoc --version

Without files, the first three work on every document of the project.
\"ldoc fmt -\" formats its standard input.
\"ldoc lint\" reads a list of files, as in \"git ls-files | ldoc lint\", and prints those that no chunk is tangled to.
\"ldoc map\" copies its standard input, with positions translated from tangled files to documents.
";

type Outcome = Result<bool, String>;

fn main() -> ExitCode {
    if let Some(n) = env::var("CINCH_THREADS").ok().and_then(|n| n.parse().ok()) {
        let _ = rayon::ThreadPoolBuilder::new().num_threads(n).build_global();
    }
    let args: Vec<String> = env::args_os().skip(1).map(|a| a.to_string_lossy().into_owned()).collect();
    let words: Vec<&str> = args.iter().map(|a| &**a).collect();
    let outcome = match &words[..] {
        ["check", ..] => with_flag("--json", &args[1..], check),
        ["dump", ..] => dump_all(&args[1..]),
        ["fmt", ..] => with_flag("--check", &args[1..], format_all),
        ["lint"] => lint(),
        ["map"] => map_input(),
        ["outline", files @ ..] => outlines(files),
        ["tangle", ..] => with_flag("--force", &args[1..], tangle),
        ["weave", rest @ ..] => {
            let others: Vec<_> = rest.iter().filter(|a| **a != "--publish").map(|a| a.to_string()).collect();
            with_flag("--force", &others, |force, files| weave(others.len() < rest.len(), force, files))
        }
        ["serve"] => serve(8080),
        ["serve", "--port", text] => match text.parse() {
            Ok(port) if text.bytes().all(|b| b.is_ascii_digit()) => serve(port),
            _ => Err(failure(format!("\"{text}\" isn't a port"))),
        },
        ["where", place] => match read_position(place) {
            Some(p) => where_is(p),
            None => Err(USAGE.into()),
        },
        ["--version"] => {
            say(&format!("ldoc {}\n", env!("CARGO_PKG_VERSION")));
            Ok(true)
        }
        ["--help"] => {
            say(USAGE);
            Ok(true)
        }
        _ => Err(USAGE.into()),
    };
    match outcome {
        Ok(true) => ExitCode::SUCCESS,
        Ok(false) => ExitCode::from(1),
        Err(message) => {
            warn(&message);
            ExitCode::from(2)
        }
    }
}

fn say(text: &str) {
    let _ = io::stdout().write_all(text.as_bytes());
}

fn warn(text: &str) {
    let _ = io::stderr().write_all(text.as_bytes());
}

fn failure(message: impl std::fmt::Display) -> String {
    format!("ldoc: {message}\n")
}

fn with_flag(flag: &str, args: &[String], run: impl FnOnce(bool, &[String]) -> Outcome) -> Outcome {
    let files: Vec<_> = args.iter().filter(|a| *a != flag).cloned().collect();
    if let Some(a) = files.iter().find(|a| a.starts_with('-') && *a != "-") {
        return Err(format!("ldoc: unknown option {a}\n{USAGE}"));
    }
    run(files.len() < args.len(), &files)
}

fn open(files: &[String]) -> Result<Sources, String> {
    Sources::open(files).map_err(failure)
}

fn chosen<'a>(s: &Sources, documents: &'a [Document<'a>]) -> Vec<&'a Document<'a>> {
    documents.iter().zip(&s.inputs).filter(|(_, i)| i.chosen).map(|(d, _)| d).collect()
}

fn has_errors(problems: &[Diagnostic]) -> bool {
    problems.iter().any(Diagnostic::is_error)
}

fn check(json: bool, files: &[String]) -> Outcome {
    let s = open(files)?;
    let documents = s.documents();
    let index = s.index(&documents);
    let (graph, plans) = s.plan(&index);
    let chosen = chosen(&s, &documents);
    let root = s.project.as_ref().map(|p| &*p.root);
    let found = s.problems(root, &index, &graph, &plans, &chosen);
    let report = if json { json_report } else { terminal_report };
    let mut out = String::new();
    for (d, problems) in chosen.iter().zip(&found) {
        out += &report(d.path, d.original, problems);
    }
    say(&out);
    Ok(s.complete && !found.iter().any(|f| has_errors(f)))
}

fn dump_all(files: &[String]) -> Outcome {
    let s = open(files)?;
    let documents = s.documents();
    let index = s.index(&documents);
    say(&dump(&index, &chosen(&s, &documents)));
    Ok(s.complete)
}

fn checked_plans<'a>(s: &Sources, index: &Index<'a>) -> Option<Plans<'a>> {
    let (graph, plans) = s.plan(index);
    let documents: Vec<_> = index.documents.iter().collect();
    let found = s.problems(None, index, &graph, &plans, &documents);
    let errors: String = documents.iter().zip(found).map(|(d, f)| error_report(d.path, d.original, &f)).collect();
    warn(&errors);
    (index.whole && errors.is_empty()).then_some(plans)
}

fn tangle(force: bool, files: &[String]) -> Outcome {
    if !files.is_empty() {
        return Err(failure("tangling always works on the whole project"));
    }
    let s = open(&[])?;
    let documents = s.documents();
    let index = s.index(&documents);
    let Some(plans) = checked_plans(&s, &index) else { return Ok(false) };
    let made = s.passes.timed("tangle", || s.passes.map("tangle", &plans.roots(), |&id| {
        let t = plans.expand(id)?;
        let wanted = Wanted::new(t.path.clone(), t.mode, plans.file_text(&t).into_bytes());
        let map = map_part(&plans, &t, &wanted.digest);
        Some((wanted, map))
    }));
    let (files, maps): (Vec<_>, Vec<_>) = made.into_iter().flatten().unzip();
    let root = s.root();
    let mut stored = s.passes.timed("write", || store_files(&s.passes, root, "manifest", force, &files));
    if stored.refused.is_empty() && !save_own(root, "tangle.map", map_file(maps.into_iter()).as_bytes()) {
        stored.failed.push(own_file(root, "tangle.map"));
    }
    Ok(report_stored("tangle", root, &stored) && s.complete)
}

fn weave(published: bool, force: bool, files: &[String]) -> Outcome {
    if !files.is_empty() {
        return Err(failure("weaving always works on the whole project"));
    }
    let s = open(&[])?;
    let documents = s.documents();
    let index = s.index(&documents);
    let Some(project) = &s.project else { return Ok(false) };
    match make_files(published, project, &s, &index) {
        Err(message) => {
            warn(&message);
            Ok(false)
        }
        Ok(files) => {
            let stored = s.passes.timed("write", || store_files(&s.passes, &project.root, "site-manifest", force, &files));
            Ok(report_stored("weave", &project.root, &stored) && s.complete)
        }
    }
}

fn report_stored(command: &str, root: &str, s: &Stored) -> bool {
    let written = s.written.iter().map(|p| format!("wrote {p}\n"));
    say(&written.chain(s.deleted.iter().map(|p| format!("deleted {p}\n"))).collect::<String>());
    let problems = s.problems(command, root);
    warn(&problems);
    problems.is_empty()
}

fn read_input() -> Vec<u8> {
    let mut bs = Vec::new();
    let _ = io::stdin().read_to_end(&mut bs);
    bs
}

fn lint() -> Outcome {
    let s = open(&[])?;
    let documents = s.documents();
    let index = s.index(&documents);
    let base = Base::new(s.root());
    let input = String::from_utf8(read_input()).unwrap_or_default();
    let separator = if input.contains('\0') { '\0' } else { '\n' };
    let is_known = |path: &str| base.home_of(path).is_some_and(|home| {
        home == "ldoc.toml" || index.homes.contains_key(&*home) || index.is_output(&home)
    });
    let listed = input.split(separator).filter(|f| !f.is_empty());
    let unknown: String = listed.filter(|f| !is_known(f)).map(|f| format!("{f}\n")).collect();
    say(&unknown);
    Ok(index.whole && unknown.is_empty())
}

fn where_is(p: Position) -> Outcome {
    let s = open(&[])?;
    let documents = s.documents();
    let index = s.index(&documents);
    let Some(plans) = checked_plans(&s, &index) else { return Ok(false) };
    let root = s.root();
    let mut files: Vec<_> = plans.roots().into_iter().filter_map(|id| plans.expand(id)).collect();
    let home = Base::new(root).home_of(&p.path).unwrap_or(p.path.clone());
    let here = Position { path: home, ..p.clone() };
    let at_root = |q: &Position| Position { path: join(root, &q.path), ..q.clone() };
    if let Some(d) = documents.iter().find(|d| d.home == here.path) {
        let found = tangled_from(&here, d, &plans, &files);
        if found.is_empty() {
            warn(&failure(format!("nothing is tangled from {p}")));
        }
        say(&found.iter().map(|q| format!("{}\n", at_root(q))).collect::<String>());
        return Ok(!found.is_empty());
    }
    let Some(i) = files.iter().position(|t| t.path == here.path) else {
        warn(&failure(format!("no chunk is tangled to {}", p.path)));
        return Ok(false);
    };
    let t = files.swap_remove(i);
    if !fs::read(join(root, &t.path)).is_ok_and(|bs| bs == plans.file_text(&t).as_bytes()) {
        warn(&failure(format!(
            "{} isn't up to date, so its lines may have moved. Run \"ldoc tangle\" first.", p.path)));
    }
    let origins = origins_of(&here, &plans, &t);
    if origins.is_empty() {
        warn(&failure(format!("there is no line {} in {}", p.line, p.path)));
    }
    for (i, (at, chunk, line)) in origins.iter().enumerate() {
        let before = if i == 0 { "" } else { "  used in " };
        say(&format!("{before}{}: line {line} of \"{chunk}\"\n", at_root(at)));
    }
    Ok(!origins.is_empty())
}

struct Atlas {
    root: String,
    base: Base,
    files: FxHashMap<String, Mapped>,
    known: FxHashMap<String, bool>,
}

impl Atlas {
    fn open() -> Result<Atlas, String> {
        let project = find_project()?.ok_or(NO_PROJECT)?;
        let file = own_file(&project.root, "tangle.map");
        let bs = fs::read(&file).map_err(|_| format!("can't read {file}. Run \"ldoc tangle\" first."))?;
        let files = read_map(&String::from_utf8(bs).unwrap_or_default());
        Ok(Atlas { base: Base::new(&project.root), root: project.root, files, known: FxHashMap::default() })
    }

    fn look_up(&mut self, m: &Mention) -> Option<Origin> {
        let home = self.base.home_of(m.path)?;
        let f = self.files.get(&home)?;
        let is_good = *self.known.entry(home).or_insert_with(|| {
            let path = join(&self.root, &f.path);
            let good = fs::read(&path).is_ok_and(|bs| fingerprint(&bs) == f.digest);
            if !good {
                warn(&failure(format!(
                    "{path} was changed after ldoc wrote it, so its positions are left alone")));
            }
            good
        });
        let origin = f.find_origin(m.line, m.column).filter(|_| is_good)?;
        Some(Origin { document: join(&self.root, &origin.document), ..origin })
    }
}

fn map_input() -> Outcome {
    let mut atlas = Atlas::open().map_err(|e| warn(&failure(e))).ok();
    let mut input = io::stdin().lock();
    let mut out = io::stdout().lock();
    let (mut line, mut done) = (Vec::new(), Vec::new());
    while input.read_until(b'\n', &mut line).is_ok_and(|n| 0 < n) {
        let end = line.len() - line.ends_with(b"\n") as usize;
        let text = text_of(&line[..end]);
        let mut found = Vec::new();
        for m in mentions(&text) {
            let origin = atlas.as_mut().and_then(|a| a.look_up(&m));
            found.push((m, origin));
        }
        done.clear();
        translated(&line, &found, &mut done);
        if out.write_all(&done).is_err() {
            break;
        }
        line.clear();
    }
    Ok(true)
}

fn format_all(check: bool, files: &[String]) -> Outcome {
    let found = if files.is_empty() {
        find_project().and_then(|p| p.ok_or(NO_PROJECT)?.find_documents()).map_err(failure)?
    } else {
        files.to_vec()
    };
    let failed = found.iter().filter(|path| !format_one(check, path)).count();
    Ok(failed == 0)
}

fn format_one(check: bool, path: &str) -> bool {
    let bs = if path == "-" { Ok(read_input()) } else { fs::read(path) };
    let Ok(bs) = bs else {
        can_not_read(path);
        return false;
    };
    let (raw, wrong) = read_text(bs);
    let text = raw.replace("\r\n", "\n");
    let mut problems = if wrong.iter().any(|d| ["invalid-utf-8", "too-long"].contains(&d.code)) {
        wrong
    } else {
        input_problems(&text)
    };
    let mut events = Vec::new();
    if problems.is_empty() {
        let log = parse_document(&text);
        events = log.events;
        problems = log.problems.into_iter().filter(|d| d.code != "missing-id").collect();
    }
    if !problems.is_empty() {
        warn(&terminal_report(path, &text, &problems));
        return !has_errors(&problems);
    }
    let Ok(ids) = (0..missing_ids(&events)).map(|_| new_id()).collect() else { return false };
    let new = format(&text, &events, ids);
    if new != raw && check {
        say(&format!("{path} is not formatted\n"));
        return false;
    }
    if new != raw && outline_without_ids(&text) != outline_without_ids(&new) {
        warn(&failure(format!(
            "this is a bug in ldoc: formatting {path} would change its meaning, so it is left alone")));
        return false;
    }
    if path == "-" && !check {
        say(&new);
    } else if new != raw {
        return write_file(path, &new);
    }
    true
}

fn outline_without_ids(bs: &str) -> String {
    let Log { mut events, mut problems } = parse(bs);
    events.retain(|e| !matches!(e, Event::Id(_)));
    problems.retain(|d| d.code != "missing-id");
    outline(bs, &Log { events, problems })
}

fn write_file(path: &str, text: &str) -> bool {
    let write = || {
        let target = fs::canonicalize(path)?;
        let mode = fs::metadata(&target)?.permissions().mode();
        replace_file(&target.to_string_lossy(), text.as_bytes(), Some(mode))
    };
    let written: io::Result<()> = write();
    match written {
        Ok(_) => say(&format!("formatted {path}\n")),
        Err(_) => warn(&failure(format!("can't write {path}"))),
    }
    written.is_ok()
}

fn outlines(files: &[&str]) -> Outcome {
    for path in files {
        let Ok(bs) = fs::read(path) else {
            can_not_read(path);
            return Ok(false);
        };
        let text = text_of(&bs);
        say(&format!("=== {path}\n{}", outline(&text, &parse(&text))));
    }
    Ok(true)
}
