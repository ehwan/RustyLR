//! RustyLR remains the editor's only language server for the grammar. A
//! private rust-analyzer sees one unsaved Rust module at a time. Only this
//! worker can access its stdin. Results are checked again on the event loop.
mod client;
mod mapping;
mod projection;

use super::{
    catch_lsp_panic,
    documents::{Document, Documents},
    position::Source,
};
use client::{Client, Process};
use crossbeam_channel::{Receiver, Sender, never, unbounded};
use lsp_server::{Message, Response};
use lsp_types::{Diagnostic, DiagnosticSeverity, Position, Uri};
use mapping::Mapping;
use projection::Projection;
use serde_json::{Value, json};
use std::{
    collections::HashMap,
    io,
    path::{Component, Path, PathBuf},
    sync::{Arc, Weak, atomic::Ordering},
    thread,
    time::{Duration, Instant},
};

struct Config {
    command: PathBuf,
    root: PathBuf,
    owners: HashMap<String, String>,
    parents: HashMap<String, String>,
}

// The same parent can host several grammars. A saved edit to that parent
// changes both the Rust text and every source-map offset in the child.
#[derive(PartialEq)]
struct Context {
    file: PathBuf,
    manifest: Option<PathBuf>,
    parent: Option<String>,
    automatic_owner: bool,
    hint: Option<&'static str>,
}

fn file_path(uri: &Uri) -> Option<PathBuf> {
    if uri.scheme()?.as_str() != "file"
        || uri.authority().is_some_and(|a| !a.as_str().is_empty())
        || uri.fragment().is_some()
        || uri.query().is_some()
    {
        return None;
    }
    let decoded = uri.path().as_estr().decode().into_string().ok()?;
    #[cfg(windows)]
    let decoded = decoded.strip_prefix('/')?;
    let path = PathBuf::from(decoded.as_ref() as &str);
    #[cfg(windows)]
    if !matches!(path.components().next(), Some(Component::Prefix(p)) if matches!(p.kind(), std::path::Prefix::Disk(_)))
    {
        return None;
    }
    (path.is_absolute() && !path.components().any(|c| c == Component::ParentDir)).then_some(path)
}

fn file_uri(path: &Path) -> io::Result<String> {
    use std::fmt::Write;
    let text = path
        .to_str()
        .ok_or_else(|| io::Error::other("Non-UTF8 path"))?;
    #[cfg(windows)]
    let text = format!("/{}", text.replace('\\', "/"));
    let mut uri = String::from("file://");
    for b in text.bytes() {
        if b.is_ascii_alphanumeric() || b"/-._~:".contains(&b) {
            uri.push(b as char)
        } else {
            write!(uri, "%{b:02X}").unwrap()
        }
    }
    Ok(uri)
}

// Resolve before changing the child's working directory. Accept only
// absolute executable paths or bare names in absolute PATH entries.
// Preserve the executable name for rustup proxies.
fn executable(command: &str) -> Option<PathBuf> {
    fn available(path: &Path) -> bool {
        let Ok(meta) = path.metadata() else {
            return false;
        };
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            if meta.permissions().mode() & 0o111 == 0 {
                return false;
            }
        }
        meta.is_file()
    }
    let path = Path::new(command);
    if path.is_absolute() {
        return available(path).then(|| path.to_owned());
    }
    if path.file_name()? != command {
        return None;
    }
    #[cfg(windows)]
    let path = &path.with_extension("exe");
    std::env::split_paths(&std::env::var_os("PATH")?)
        .filter(|dir| dir.is_absolute())
        .map(|dir| dir.join(path))
        .find(|file| available(file))
}

fn log_unavailable(reason: &str) {
    eprintln!(
        "RustyLR: rust-analyzer unavailable ({reason}). Grammar features remain active. Check the executable or rustup component and restart the language server."
    );
}

impl Config {
    fn parse(init: &Value) -> Option<Self> {
        let options = &init["initializationOptions"]["rustAnalyzer"];
        if options["enabled"] != true {
            return None;
        }
        let root = init["rootUri"]
            .as_str()
            .or_else(|| init.pointer("/workspaceFolders/0/uri")?.as_str())?;
        let root = file_path(&root.parse().ok()?)?;
        let name = options["command"]
            .as_str()
            .map(str::trim)
            .filter(|s| !s.is_empty())
            .unwrap_or("rust-analyzer");
        let Some(command) = executable(name) else {
            log_unavailable("executable missing or not executable");
            return None;
        };
        Some(Self {
            command,
            root,
            owners: serde_json::from_value(options["owners"].clone()).unwrap_or_default(),
            parents: serde_json::from_value(options["parents"].clone()).unwrap_or_default(),
        })
    }

    // The grammar may have been opened before its first save. Resolve the
    // parent only for a missing file, never for a dangling symlink.
    fn contains(&self, path: &Path) -> bool {
        if !path.starts_with(&self.root) || path.components().any(|c| c == Component::ParentDir) {
            return false;
        }
        let Ok(root) = self.root.canonicalize() else {
            return false;
        };
        let resolved = match path.symlink_metadata() {
            Err(e) if e.kind() == io::ErrorKind::NotFound => path.parent(),
            _ => Some(path),
        };
        resolved.is_some_and(|p| p.canonicalize().is_ok_and(|real| real.starts_with(root)))
    }

    fn manifest(&self, owner: &Path) -> Option<PathBuf> {
        owner
            .ancestors()
            .skip(1)
            .take_while(|dir| dir.starts_with(&self.root))
            .map(|dir| dir.join("Cargo.toml"))
            .find(|m| m.is_file())
            .filter(|m| self.contains(m))
    }

    fn configured_file(&self, path: &str) -> Option<PathBuf> {
        if Path::new(path)
            .components()
            .any(|c| !matches!(c, Component::Normal(_) | Component::CurDir))
        {
            return None;
        }
        let file = self.root.join(path);
        (file.extension()? == "rs" && self.contains(&file) && file.is_file()).then_some(file)
    }

    fn detached_file(&self) -> PathBuf {
        self.root
            .join(format!(".rustylr-editor-{}.rs", std::process::id()))
    }

    fn context(&self, grammar: &Path, prefer_parent: bool) -> Context {
        let detached = |hint| Context {
            file: self.detached_file(),
            manifest: None,
            parent: None,
            automatic_owner: false,
            hint,
        };
        let relative = grammar
            .strip_prefix(&self.root)
            .unwrap()
            .to_string_lossy()
            .replace('\\', "/");
        let owner_hint = Some(
            "Select a single existing Rust module with rustylr.rustAnalyzer.owners and restart the language server.",
        );
        let parent_hint = Some(
            "Select the parent module with rustylr.rustAnalyzer.parents (for example, map src/parser.rustylr to src/lib.rs) and restart the language server.",
        );
        let (file, inline) = if let Some(path) = self.owners.get(&relative) {
            let Some(file) = self.configured_file(path) else {
                return detached(owner_hint);
            };
            (file, false)
        } else if let Some(path) = self.parents.get(&relative) {
            let Some(file) = self.configured_file(path) else {
                return detached(parent_hint);
            };
            (file, true)
        } else {
            let Some(manifest) = self.manifest(grammar) else {
                return detached(None);
            };
            let src = manifest.parent().unwrap().join("src");
            let dir = grammar.parent().unwrap();
            let stem = grammar.file_stem().unwrap().to_string_lossy();
            let direct = grammar.with_extension("rs");
            let expanded = grammar.with_file_name(format!("{stem}_expanded.rs"));
            let mut roots = vec![src.join("lib.rs"), src.join("main.rs")];
            if dir != src && dir.starts_with(&src) {
                let nested = [dir.join("mod.rs"), dir.with_extension("rs")];
                if nested.iter().any(|p| p.is_file()) {
                    roots = nested.into();
                }
            }
            match (
                !prefer_parent && direct.is_file() && !roots.contains(&direct),
                !prefer_parent && expanded.is_file(),
            ) {
                (true, true) => return detached(owner_hint),
                (true, false) => (direct, false),
                (false, true) => (expanded, false),
                (false, false) => {
                    roots.retain(|p| p.is_file());
                    if roots.len() != 1 {
                        return detached(parent_hint);
                    }
                    (roots.pop().unwrap(), true)
                }
            }
        };
        let hint = if inline { parent_hint } else { owner_hint };
        if !self.contains(&file) {
            return detached(hint);
        }
        let Some(manifest) = self.manifest(&file) else {
            return detached(hint);
        };
        let parent = if inline {
            let Ok(text) = std::fs::read_to_string(&file) else {
                return detached(parent_hint);
            };
            Some(text)
        } else {
            None
        };
        Context {
            file,
            manifest: Some(manifest),
            parent,
            automatic_owner: !inline && !self.owners.contains_key(&relative),
            hint: None,
        }
    }
}

#[derive(Clone, Copy)]
pub(super) enum Query {
    Hover,
    Completion,
    Definition,
    References(bool),
    Signature,
}

impl Query {
    fn method(self) -> &'static str {
        match self {
            Self::Hover => "textDocument/hover",
            Self::Completion => "textDocument/completion",
            Self::Definition => "textDocument/definition",
            Self::References(_) => "textDocument/references",
            Self::Signature => "textDocument/signatureHelp",
        }
    }
}

enum Work {
    Request(Job),
    Close(Uri),
}

struct Job {
    uri: Uri,
    revision: u64,
    source: Weak<Source>,
    query: Option<(Query, Position, Response)>,
}

pub(super) struct Reply {
    uri: Uri,
    revision: u64,
    response: Option<Response>,
    diagnostics: Vec<Diagnostic>,
}

impl Reply {
    pub fn finish(self, documents: &mut Documents) -> Option<Message> {
        let current = documents
            .get(&self.uri)
            .is_some_and(|doc| doc.revision == self.revision);
        if let Some(r) = self.response {
            return Some(
                if current {
                    r
                } else {
                    Response::new_err(r.id, -32801, "Document changed".into())
                }
                .into(),
            );
        }
        if !current || self.diagnostics.is_empty() {
            return None;
        }
        documents
            .add_rust_diagnostics(self.uri, self.diagnostics)
            .map(Into::into)
    }
}

pub(super) struct Bridge {
    jobs: Option<Sender<Work>>,
    pub results: Receiver<Reply>,
    process: Arc<Process>,
    handle: Option<thread::JoinHandle<()>>,
}

impl Default for Bridge {
    fn default() -> Self {
        Self {
            jobs: None,
            results: never(),
            process: Arc::default(),
            handle: None,
        }
    }
}

impl Drop for Bridge {
    fn drop(&mut self) {
        self.process.shutdown();
        self.jobs.take();
        if let Some(thread) = self.handle.take() {
            let _ = thread.join();
        }
    }
}

impl Bridge {
    pub fn start(init: &Value) -> io::Result<Self> {
        let Some(config) = Config::parse(init) else {
            return Ok(Self::default());
        };
        let (jobs, input) = unbounded::<Work>();
        let (output, results) = unbounded();
        let process = Arc::new(Process::default());
        let child = process.clone();
        let handle = thread::Builder::new()
            .name("RustyLR embedded Rust".into())
            .stack_size(8 * 1024 * 1024)
            .spawn(move || {
                let mut session = Session {
                    config,
                    client: None,
                    view: None,
                    active: None,
                    unlinked: None,
                    process: child,
                };
                let mut retry_after = Instant::now();
                let mut reported = false;
                for work in input {
                    if session.process.stopped.load(Ordering::Acquire) {
                        break;
                    }
                    let job = match work {
                        Work::Request(job) => job,
                        Work::Close(uri) => {
                            if session.unlinked.as_ref() == Some(&uri) {
                                session.unlinked = None;
                            }
                            if session.active.as_ref() == Some(&uri) {
                                session.client = None;
                                session.active = None;
                                session.view = None;
                            }
                            continue;
                        }
                    };
                    let mut result = Reply {
                        uri: job.uri.clone(),
                        revision: job.revision,
                        response: job.query.as_ref().map(|(_, _, r)| r.clone()),
                        diagnostics: Vec::new(),
                    };
                    if Instant::now() >= retry_after
                        && let Some(source) = job.source.upgrade()
                    {
                        let outcome = catch_lsp_panic(|| session.run(&job, &source, &mut result));
                        if let Err(e) = outcome.and_then(|r| r.map_err(|e| e.to_string())) {
                            if !reported && !session.process.stopped.load(Ordering::Acquire) {
                                log_unavailable(&e);
                                reported = true;
                            }
                            session.client = None;
                            result.diagnostics.clear();
                            // A missing executable (including a rustup proxy
                            // without the component) must not spawn per key.
                            retry_after = Instant::now() + Duration::from_secs(30);
                        } else if session.client.is_some() {
                            reported = false;
                        }
                    }
                    if output.send(result).is_err() {
                        break;
                    }
                }
            })?;
        Ok(Self {
            jobs: Some(jobs),
            results,
            process,
            handle: Some(handle),
        })
    }

    fn submit(&self, doc: &Document, query: Option<(Query, Position, Response)>) -> bool {
        let Some(tx) = &self.jobs else { return false };
        let Some(uri) = &doc.source.uri else {
            return false;
        };
        if !uri.path().as_str().ends_with(".rustylr") {
            return false;
        }
        // Queries have an immediate grammar fallback. Never drop the latest
        // debounced diagnostic check behind a burst of completion requests.
        // Queued checks hold only a weak reference to their document.
        if query.is_some() && tx.len() >= 32 {
            return false;
        }
        tx.send(Work::Request(Job {
            uri: uri.clone(),
            revision: doc.revision,
            source: Arc::downgrade(&doc.source),
            query,
        }))
        .is_ok()
    }

    pub fn close(&self, uri: &Uri) {
        if let Some(tx) = &self.jobs {
            let _ = tx.send(Work::Close(uri.clone()));
        }
    }

    pub fn diagnose(&self, doc: &Document) {
        self.submit(doc, None);
    }

    pub fn query(
        &self,
        doc: Option<&Document>,
        method: Query,
        position: Position,
        response: &Response,
    ) -> bool {
        if self.jobs.is_none() {
            return false;
        }
        let Some(doc) = doc else { return false };
        // Grammar-only requests must not queue behind workspace loading.
        if let Some(end) = doc.source.grammar_start() {
            let i = doc.source.offset(position);
            if i >= end
                && catch_lsp_panic(|| {
                    doc.source.analysis().is_some_and(|a| {
                        super::completion::location_type_for_offset(a, i)
                            != super::completion::LocationType::ReduceAction
                    })
                })
                .unwrap_or(false)
            {
                return false;
            }
        }
        self.submit(doc, Some((method, position, response.clone())))
    }
}

struct Session {
    config: Config,
    client: Option<Client>,
    view: Option<(u64, Context, Projection)>,
    active: Option<Uri>,
    unlinked: Option<Uri>,
    process: Arc<Process>,
}

impl Session {
    fn run(&mut self, job: &Job, source: &Source, result: &mut Reply) -> io::Result<()> {
        let Some(path) = file_path(&job.uri).filter(|p| self.config.contains(p)) else {
            return Ok(());
        };
        let context = self
            .config
            .context(&path, self.unlinked.as_ref() == Some(&job.uri));
        let changed = self
            .view
            .as_ref()
            .is_none_or(|(rev, prev, _)| *rev != job.revision || *prev != context);
        if changed {
            // A query outside a copied span can return before didChange.
            if let Some(client) = &mut self.client {
                client.dirty = true;
            }
            self.view = Projection::new(source.text()).map(|mut view| {
                if let Some(parent) = &context.parent {
                    view.embed(parent);
                }
                (job.revision, context, view)
            });
        }
        let Some((_, context, view)) = &self.view else {
            return Ok(());
        };
        if job.query.is_none() && !view.has_rust() {
            return Ok(());
        }
        let position = if let Some((_, pos, _)) = job.query {
            let Some(position) = view.position(source, pos) else {
                return Ok(());
            };
            Some(position)
        } else {
            None
        };
        if job.query.is_none()
            && let Some(hint) = context.hint
        {
            result.diagnostics.push(Diagnostic {
                severity: Some(DiagnosticSeverity::HINT),
                source: Some("rusty_lr".into()),
                message: hint.into(),
                ..Default::default()
            });
        }
        if context.manifest.is_none() && context.file.symlink_metadata().is_ok() {
            return Ok(());
        }
        let starting = self
            .client
            .as_ref()
            .is_none_or(|c| c.manifest != context.manifest);
        if starting {
            self.client = None;
            self.client = Some(Client::start(
                &self.config,
                context.manifest.as_deref(),
                self.process.clone(),
            )?);
        }
        let client = self.client.as_mut().unwrap();
        let target = file_uri(&context.file)?;
        if client.active.as_ref().is_some_and(|uri| *uri != target) {
            let old = client.active.take().unwrap();
            client.notify("textDocument/didClose", json!({"textDocument":{"uri":old}}))?;
        }
        let opening = client.active.is_none();
        if opening {
            client.version = 1;
            client.notify(
                "textDocument/didOpen",
                json!({
                    "textDocument":{
                        "uri":target, "languageId":"rust",
                        "version":client.version, "text":view.rust.text()
                    }
                }),
            )?;
            client.active = Some(target.clone());
        } else if client.dirty {
            client.version += 1;
            client.notify(
                "textDocument/didChange",
                json!({
                    "textDocument":{"uri":target, "version":client.version},
                    "contentChanges":[{"text":view.rust.text()}]
                }),
            )?;
        }
        client.dirty = false;
        if starting {
            client.wait_ready()?;
        }
        self.active = Some(job.uri.clone());
        // A sibling may be left over from a previous build without a mod
        // declaration. Ask once on open, including when hover arrives before
        // the debounced diagnostics. Never override an explicit selection.
        let report = if client.pull && (job.query.is_none() || (opening && context.automatic_owner))
        {
            let report = client.request(
                "textDocument/diagnostic",
                json!({"textDocument":{"uri":target}}),
            )?;
            let unlinked = report["items"]
                .as_array()
                .is_some_and(|items| items.iter().any(|item| item["code"] == "unlinked-file"));
            if unlinked && context.automatic_owner {
                // The retry can only select a parent or detached file.
                self.unlinked = Some(job.uri.clone());
                return self.run(job, source, result);
            }
            if unlinked && context.manifest.is_some() && job.query.is_none() {
                result.diagnostics.push(Diagnostic {
                    severity: Some(DiagnosticSeverity::HINT),
                    source: Some("rusty_lr".into()),
                    message: "The selected Rust file is not linked to a crate. Add its mod declaration or choose a linked file with rustylr.rustAnalyzer.parents.".into(),
                    ..Default::default()
                });
            }
            Some(report)
        } else {
            None
        };
        let map = Mapping {
            projection: view,
            source,
            target: &target,
        };
        if let Some((method, original, local)) = &job.query {
            let mut params = json!({"textDocument":{"uri":target},"position":position});
            if let Query::References(include) = method {
                params["context"] = json!({"includeDeclaration":include});
            }
            let value = client.request(method.method(), params)?;
            if let Some(mapped) = map.response(
                *method,
                value,
                *original,
                local.result.as_ref().unwrap_or(&Value::Null),
            ) {
                result.response = Some(Response::new_ok(local.id.clone(), mapped));
            }
        } else if let Some(report) = report {
            result.diagnostics.extend(map.diagnostics(report));
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests;
