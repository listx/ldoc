use std::collections::{BTreeSet, HashMap};
use std::fs;
use std::io::{self, Read, Write};
use std::net::{TcpListener, TcpStream};
use std::path::PathBuf;
use std::sync::mpsc::{Receiver, channel};
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use notify::{RecommendedWatcher, RecursiveMode, Watcher};
use percent_encoding::percent_decode_str;
use serde_json::json;

use crate::path::join;
use crate::store::{old_manifest, read_number, store_files};
use crate::weave::{linked_files, make_files};
use crate::world::{NO_PROJECT, Sources, home_in};

const RELOAD: &str = include_str!("reload.js");

struct Status {
    number: i64,
    problem: String,
    files: HashMap<String, i64>,
}

impl Status {
    fn update(&mut self, files: Vec<String>, written: Vec<String>, problem: String) {
        let old = self.number;
        let kept = files.into_iter().map(|path| {
            let number = self.files.get(&path).copied().unwrap_or(old);
            (path, number)
        });
        self.files = kept.collect();
        if !written.is_empty() || problem != self.problem {
            self.number += 1;
            self.problem = problem;
            self.files.extend(written.into_iter().map(|path| (path, self.number)));
        }
    }

    fn find_file(&self, path: &str) -> Reply {
        let name = path.strip_prefix('/').unwrap_or("");
        let page = format!("{name}index.html");
        if (name.is_empty() || name.ends_with('/')) && self.files.contains_key(&page) {
            Reply::SendFile(page)
        } else if self.files.contains_key(name) {
            Reply::SendFile(name.into())
        } else if self.files.contains_key(&format!("{name}/index.html")) {
            Reply::Moved(format!("{path}/"))
        } else {
            Reply::Missing
        }
    }

    fn changes(&self, page: &str, after: i64) -> String {
        let number = match self.find_file(page) {
            Reply::SendFile(file) => self.files.get(&file).copied(),
            _ => None,
        };
        let reload = number.is_some_and(|n| after < n);
        json!({"number": self.number, "reload": reload, "problem": self.problem}).to_string()
    }

    fn reply_to(&self, r: &Request) -> Reply {
        let is_local = ["localhost", "127.0.0.1"].iter().any(|name| {
            r.host.strip_prefix(name).is_some_and(|rest| rest.is_empty() || rest.starts_with(':'))
        });
        if !is_local {
            Reply::Refused("403 Forbidden", "this server only answers to localhost")
        } else if !matches!(&*r.method, "GET" | "HEAD") {
            Reply::Refused("405 Method Not Allowed", "this server only knows GET and HEAD")
        } else if r.path == "/.ldoc/changes" {
            let value = |key: &str| r.query.get(key).map_or("", |v| v);
            Reply::Changes(self.changes(value("page"), read_number(value("after")).unwrap_or(0)))
        } else {
            self.find_file(&r.path)
        }
    }

    fn page(&self, status: &'static str, mut body: Vec<u8>) -> Response {
        let script = format!("<script>\nlet seen = {};\n{RELOAD}</script>\n", self.number);
        body.extend_from_slice(script.as_bytes());
        Response { status, kind: "text/html; charset=utf-8", location: None, body }
    }
}

enum Reply {
    Changes(String),
    SendFile(String),
    Moved(String),
    Missing,
    Refused(&'static str, &'static str),
}

struct Request {
    method: String,
    host: String,
    path: String,
    query: HashMap<String, String>,
}

fn read_request(socket: &mut TcpStream) -> io::Result<Request> {
    let mut bs = Vec::new();
    let mut part = [0; 16384];
    while bs.len() < 65536 {
        let n = socket.read(&mut part)?;
        if n == 0 {
            return Err(io::ErrorKind::UnexpectedEof.into());
        }
        bs.extend_from_slice(&part[..n]);
        let mut headers = [httparse::EMPTY_HEADER; 128];
        let mut r = httparse::Request::new(&mut headers);
        if r.parse(&bs).map_err(|_| io::ErrorKind::InvalidData)?.is_partial() {
            continue;
        }
        let host = r.headers.iter().find(|h| h.name.eq_ignore_ascii_case("host"));
        let (path, query) = r.path.unwrap_or("").split_once('?').unwrap_or((r.path.unwrap_or(""), ""));
        return Ok(Request {
            method: r.method.unwrap_or("").into(),
            host: host.map_or(String::new(), |h| String::from_utf8_lossy(h.value).into_owned()),
            path: percent_decode_str(path).decode_utf8_lossy().into_owned(),
            query: form_urlencoded::parse(query.as_bytes()).into_owned().collect(),
        });
    }
    Err(io::ErrorKind::InvalidData.into())
}

struct Response {
    status: &'static str,
    kind: &'static str,
    location: Option<String>,
    body: Vec<u8>,
}

impl Response {
    fn text(status: &'static str, message: &str) -> Response {
        Response { status, kind: "text/plain; charset=utf-8", location: None, body: format!("{message}\n").into() }
    }

    fn send(&self, socket: &mut TcpStream, has_body: bool) -> io::Result<()> {
        let mut out = format!("HTTP/1.1 {}\r\nContent-Type: {}\r\nContent-Length: {}\r\nCache-Control: no-store\r\n\
            X-Content-Type-Options: nosniff\r\nConnection: close\r\n", self.status, self.kind, self.body.len());
        if let Some(location) = &self.location {
            out += &format!("Location: {}\r\n", location.replace(['\r', '\n'], ""));
        }
        out += "\r\n";
        let mut out = out.into_bytes();
        if has_body {
            out.extend_from_slice(&self.body);
        }
        socket.write_all(&out)
    }
}

fn type_of(path: &str, bs: &[u8]) -> &'static str {
    match path.rsplit_once('.').map_or("", |(_, ending)| ending) {
        "css" => "text/css; charset=utf-8",
        "js" => "text/javascript; charset=utf-8",
        "svg" => "image/svg+xml",
        "png" => "image/png",
        "jpg" | "jpeg" => "image/jpeg",
        "gif" => "image/gif",
        "webp" => "image/webp",
        "avif" => "image/avif",
        "pdf" => "application/pdf",
        _ if str::from_utf8(bs).is_ok() => "text/plain; charset=utf-8",
        _ => "application/octet-stream",
    }
}

struct Server {
    root: String,
    top: PathBuf,
    site: String,
    changed: Receiver<notify::Result<notify::Event>>,
    linked: BTreeSet<String>,
    status: Status,
    _watcher: RecommendedWatcher,
}

pub fn serve(port: u16) -> Result<bool, String> {
    let fail = |message: String| Ok(eprintln!("ldoc: {message}")).map(|_| false);
    let failure = |e: String| format!("ldoc: {e}\n");
    let project = crate::project::find_project().and_then(|p| p.ok_or(NO_PROJECT.into())).map_err(failure)?;
    let Ok(listener) = TcpListener::bind(("127.0.0.1", port)) else {
        return fail(format!("can't listen on port {port}. If another program is using it, choose another one with --port."));
    };
    let (send, changed) = channel();
    let watch = || {
        let top = fs::canonicalize(&project.root)?;
        let mut watcher = notify::recommended_watcher(send)?;
        watcher.watch(&top, RecursiveMode::Recursive)?;
        Ok((top, watcher))
    };
    let (top, watcher) = match watch() {
        Ok(found) => found,
        Err(e) => {
            let e: notify::Error = e;
            return fail(format!("can't watch the project: {e}"));
        }
    };
    let now = SystemTime::now().duration_since(UNIX_EPOCH).map_or(0, |d| d.as_millis() as i64);
    let status = Status { number: now, problem: String::new(), files: HashMap::new() };
    let (root, site) = (project.root, project.settings.site);
    let mut server = Server { root, top, site, changed, linked: BTreeSet::new(), status, _watcher: watcher };
    server.rebuild();
    let address = listener.local_addr().map_or("127.0.0.1".into(), |a| a.to_string());
    println!("The site is at http://{address}/");
    for socket in listener.incoming() {
        let Ok(mut socket) = socket else { return fail("can't accept any more connections".into()) };
        if server.has_changed() {
            server.rebuild();
        }
        let _ = server.answer(&mut socket);
    }
    Ok(true)
}

impl Server {
    fn has_changed(&self) -> bool {
        let matters = |event: notify::Event| !event.kind.is_access() && event.paths.iter().any(|path| {
            let Ok(path) = path.strip_prefix(&self.top) else { return false };
            let ours = path.starts_with(&self.site) || path.starts_with(".ldoc");
            let name = path.to_string_lossy();
            !ours && (name.ends_with(".ldoc") || name == "ldoc.toml" || self.linked.contains(&*name))
        });
        // We need all of the events, even after we have found one that matters.
        self.changed.try_iter().filter_map(Result::ok).map(matters).fold(false, |a, b| a | b)
    }

    fn rebuild(&mut self) {
        let (written, problem) = match self.weave() {
            Ok(found) => found,
            Err(problem) => (Vec::new(), problem),
        };
        eprint!("{problem}");
        if !written.is_empty() {
            println!("files written: {}", written.len());
        }
        let inside = |path: &String| home_in(&self.site, path).to_string();
        let files = old_manifest(&self.root, "site-manifest").iter().map(|e| inside(&e.path)).collect();
        let written = written.iter().map(inside).collect();
        self.status.update(files, written, problem);
    }

    fn weave(&mut self) -> Result<(Vec<String>, String), String> {
        let s = Sources::open(&[]).map_err(|e| format!("ldoc: {e}\n"))?;
        let documents = s.documents();
        let index = s.index(&documents);
        self.linked = linked_files(false, &index);
        let project = s.project.as_ref().ok_or(NO_PROJECT)?;
        let files = make_files(false, project, &s, &index)?;
        let stored = store_files(&s.passes, &self.root, "site-manifest", false, &files);
        let problem = stored.problems("weave", &self.root);
        Ok((stored.written, problem))
    }

    fn answer(&self, socket: &mut TcpStream) -> io::Result<()> {
        socket.set_read_timeout(Some(Duration::from_millis(100)))?;
        socket.set_write_timeout(Some(Duration::from_secs(5)))?;
        match read_request(socket) {
            Ok(r) => self.respond(self.status.reply_to(&r)).send(socket, r.method != "HEAD"),
            Err(e) if e.kind() == io::ErrorKind::InvalidData => {
                Response::text("400 Bad Request", "this isn't a request").send(socket, true)
            }
            Err(e) => Err(e),
        }
    }

    fn respond(&self, reply: Reply) -> Response {
        match reply {
            Reply::Changes(text) => {
                Response { status: "200 OK", kind: "application/json", location: None, body: text.into() }
            }
            Reply::Moved(path) => Response { location: Some(path), ..Response::text("302 Found", "") },
            Reply::Refused(status, message) => Response::text(status, message),
            Reply::SendFile(path) => match fs::read(join(&self.root, &join(&self.site, &path))) {
                Ok(bs) if path.ends_with(".html") => self.status.page("200 OK", bs),
                Ok(body) => Response { status: "200 OK", kind: type_of(&path, &body), location: None, body },
                Err(_) => self.missing(),
            },
            Reply::Missing => self.missing(),
        }
    }

    fn missing(&self) -> Response {
        let body = "<!DOCTYPE html>\n<title>Not found</title>\n<p>The site has no such page.\n";
        self.status.page("404 Not Found", body.into())
    }
}
