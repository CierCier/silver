//! The message loop and everything that changes with time: open documents,
//! requests in flight, and the reports of background checks.

use std::io::{BufReader, Stdout};
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};

use crossbeam_channel::{Receiver, Sender, select_biased, unbounded};
use lsp_types::{
    DidChangeTextDocumentParams, DidChangeWatchedFilesParams, DidChangeWorkspaceFoldersParams,
    DidCloseTextDocumentParams, DidOpenTextDocumentParams, DidSaveTextDocumentParams, Url,
    WorkspaceFolder,
};
use rustc_hash::{FxHashMap, FxHashSet};
use serde::de::DeserializeOwned;
use serde_json::{Value, json};

use crate::client::{Client, Refresh};
use crate::diagnostics::{Report, SOURCE};
use crate::packages::MANIFEST_FILE;
use crate::pool::Pool;
use crate::requests::{self, Answer, Failure};
use crate::sanitizer::Outcome;
use crate::text::Text;
use crate::tokens;
use crate::transport::{self, Id, Malformed, Message, Output};
use crate::workspace::{Cancel, Document, Snapshot, SourceFile, path_of};

const INDEX_TOKEN: &str = "silver/index";
const SERVER_NOT_INITIALIZED: i32 = -32002;
/// Checks hold a compiler's memory each.
const MAX_CHECKS: usize = 4;

/// What the reader thread delivers.
enum Incoming {
    Message(Message),
    Malformed(Malformed),
    End,
}

/// What background work delivers.
enum Event {
    Answered { ticket: u64, result: Result<Answer, Failure> },
    Checked { path: PathBuf, revision: u64, source: Arc<SourceFile>, report: Report },
    Indexed { done: usize, total: usize },
    ManifestErrors(Vec<String>),
    IndexFinished,
}

/// A request a worker is answering.
struct Running {
    ticket: u64,
    method: String,
    cancel: Cancel,
    progress: Option<Value>,
    tokens: Option<TokenRequest>,
}

/// Which document's tokens a request wants, and the result it already has.
struct TokenRequest {
    path: PathBuf,
    previous: Option<String>,
    wants_delta: bool,
}

/// A diagnostic request that waits for checks.
struct Pull {
    id: Id,
    progress: Option<Value>,
    wants: Wanted,
}

enum Wanted {
    Document { path: PathBuf, previous: Option<String> },
    Workspace { previous: FxHashMap<Url, String> },
}

/// What to do with the client's response to a server request.
enum Asked {
    Refresh(Refresh),
    Configuration,
    Folders,
    Reload,
    IndexProgress,
    /// Nothing depends on the answer.
    Watchers,
    /// Answer this request when the edit was applied.
    Applied(Id),
    Shown(Id),
}

#[derive(Default)]
struct RefreshState {
    is_due: bool,
    is_outstanding: bool,
    /// The client refused one.
    is_disabled: bool,
}

struct Checked {
    revision: u64,
    report: Report,
}

#[derive(PartialEq, Clone, Copy)]
enum Trace {
    Off,
    Messages,
    Verbose,
}

struct Server {
    output: Output<Stdout>,
    events: Sender<Event>,
    workers: Pool,
    checkers: Pool,
    check_limit: usize,
    client: Arc<Client>,
    snapshot: Snapshot,
    /// Counts changes of `snapshot`.
    revision: u64,
    is_shut_down: bool,
    trace: Trace,
    next_ticket: u64,
    running: FxHashMap<Id, Running>,
    asked: FxHashMap<String, Asked>,
    next_question: u64,
    refreshes: FxHashMap<Refresh, RefreshState>,
    indexing: Cancel,
    index_generation: Arc<AtomicU64>,
    index_progress: bool,
    is_index_progress_open: bool,
    checks: FxHashMap<PathBuf, Checked>,
    checking: FxHashSet<PathBuf>,
    /// The file edited last is checked first.
    recent: Option<PathBuf>,
    pulls: Vec<Pull>,
    /// The client asked for the whole workspace, so closed files matter.
    is_workspace_pulled: bool,
    /// The report the client has or was told to ask for.
    delivered: FxHashMap<PathBuf, String>,
    /// The version and report last published for an open file.
    published: FxHashMap<PathBuf, (i32, String)>,
    /// What the last sanitizer run found in files that did not change since.
    runtime: FxHashMap<PathBuf, Vec<Value>>,
    /// Token data by document, for deltas.
    tokens: FxHashMap<PathBuf, TokenData>,
    status: String,
}

struct TokenData {
    id: u64,
    data: Vec<u32>,
    /// The result before this one, which a client may still build on.
    previous: Option<(u64, Vec<u32>)>,
}

pub fn run() -> ExitCode {
    let (incoming_sender, incoming) = unbounded();
    let (event_sender, events) = unbounded();
    std::thread::spawn(move || read_messages(&incoming_sender));
    let threads = std::thread::available_parallelism().map_or(2, std::num::NonZero::get);
    let check_limit = std::env::var("AGLSP_JOBS")
        .ok()
        .and_then(|jobs| jobs.parse::<usize>().ok())
        .filter(|jobs| *jobs > 0)
        .unwrap_or_else(|| (threads / 2).clamp(1, MAX_CHECKS));
    let pools = (Pool::new("request", threads.clamp(2, 8)), Pool::new("check", check_limit));
    let (workers, checkers) = match pools {
        (Ok(workers), Ok(checkers)) => (workers, checkers),
        (Err(error), _) | (_, Err(error)) => {
            eprintln!("aglsp: cannot start a thread: {error}");
            return ExitCode::FAILURE;
        }
    };
    let mut output = Output::new(std::io::stdout());
    let Some((client, roots)) = initialize(&incoming, &mut output) else {
        return ExitCode::SUCCESS;
    };
    let mut server = Server {
        output,
        events: event_sender,
        workers,
        checkers,
        check_limit,
        client: Arc::new(client),
        snapshot: Snapshot::new(roots),
        revision: 0,
        is_shut_down: false,
        trace: Trace::Off,
        next_ticket: 0,
        running: FxHashMap::default(),
        asked: FxHashMap::default(),
        next_question: 0,
        refreshes: FxHashMap::default(),
        indexing: Cancel::default(),
        index_generation: Arc::default(),
        index_progress: false,
        is_index_progress_open: false,
        checks: FxHashMap::default(),
        checking: FxHashSet::default(),
        recent: None,
        pulls: Vec::new(),
        is_workspace_pulled: false,
        delivered: FxHashMap::default(),
        published: FxHashMap::default(),
        runtime: FxHashMap::default(),
        tokens: FxHashMap::default(),
        status: String::new(),
    };
    server.main_loop(&incoming, &events)
}

fn read_messages(incoming: &Sender<Incoming>) {
    let mut input = BufReader::new(std::io::stdin().lock());
    while let Some(body) = transport::read_frame(&mut input) {
        let message = match transport::parse(&body) {
            Ok(message) => Incoming::Message(message),
            Err(malformed) => Incoming::Malformed(malformed),
        };
        if incoming.send(message).is_err() {
            return;
        }
    }
    let _ = incoming.send(Incoming::End);
}

/// Answers `initialize`. `None` when the client leaves without it.
fn initialize(
    incoming: &Receiver<Incoming>,
    output: &mut Output<Stdout>,
) -> Option<(Client, Vec<PathBuf>)> {
    for message in incoming {
        match message {
            Incoming::Message(Message::Request { id, method, params })
                if method == "initialize" =>
            {
                let client = Client::from_params(&params);
                output.result(&id, client.server_capabilities());
                return Some((client, workspace_roots(&params)));
            }
            Incoming::Message(Message::Request { id, .. }) => {
                output.error(
                    Some(&id),
                    SERVER_NOT_INITIALIZED,
                    "expected `initialize` first",
                    None,
                );
            }
            Incoming::Malformed(malformed) => {
                output.error(None, malformed.code, malformed.message, None);
            }
            Incoming::Message(Message::Notification { method, .. }) if method == "exit" => {
                return None;
            }
            Incoming::Message(_) => {}
            Incoming::End => return None,
        }
    }
    None
}

fn workspace_roots(params: &Value) -> Vec<PathBuf> {
    let folders: Option<Vec<WorkspaceFolder>> =
        serde_json::from_value(params["workspaceFolders"].clone()).ok();
    let mut roots: Vec<PathBuf> =
        folders.into_iter().flatten().map(|folder| path_of(&folder.uri)).collect();
    if roots.is_empty()
        && let Ok(root) = serde_json::from_value::<Url>(params["rootUri"].clone())
    {
        roots.push(path_of(&root));
    }
    roots.dedup();
    roots
}

fn parse<T: DeserializeOwned>(params: Value) -> Option<T> {
    serde_json::from_value(params).ok()
}

impl Server {
    fn main_loop(&mut self, incoming: &Receiver<Incoming>, events: &Receiver<Event>) -> ExitCode {
        loop {
            // Edits and cancellations come before the results they outdate.
            select_biased! {
                recv(incoming) -> message => match message {
                    Ok(Incoming::Message(message)) => {
                        if let Some(code) = self.message(message) {
                            return code;
                        }
                    }
                    Ok(Incoming::Malformed(malformed)) => {
                        self.output.error(None, malformed.code, malformed.message, None);
                    }
                    Ok(Incoming::End) | Err(_) => {
                        return if self.is_shut_down { ExitCode::SUCCESS } else { ExitCode::FAILURE };
                    }
                },
                recv(events) -> event => if let Ok(event) = event {
                    self.event(event);
                },
            }
            if incoming.is_empty() {
                self.schedule_checks();
                self.answer_pulls();
                self.send_refreshes();
                self.report_status();
            }
        }
    }

    fn message(&mut self, message: Message) -> Option<ExitCode> {
        if self.trace != Trace::Off
            && let Message::Request { method, params, .. }
            | Message::Notification { method, params } = &message
        {
            let mut entry = json!({ "message": format!("Received {method}") });
            if self.trace == Trace::Verbose {
                entry["verbose"] = json!(params.to_string());
            }
            self.output.notify("$/logTrace", entry);
        }
        match message {
            Message::Request { id, method, params } => self.request(id, &method, params),
            Message::Notification { method, params } => {
                if method == "exit" {
                    return Some(if self.is_shut_down {
                        ExitCode::SUCCESS
                    } else {
                        ExitCode::FAILURE
                    });
                }
                if !self.is_shut_down {
                    self.notification(&method, params);
                }
            }
            Message::Response { id, result } => self.response(&id, result),
            Message::Unusable => {}
        }
        None
    }

    fn event(&mut self, event: Event) {
        match event {
            Event::Answered { ticket, result } => self.answered(ticket, result),
            Event::Checked { path, revision, source, report } => {
                self.checking.remove(&path);
                let is_current = self.snapshot.file(&path).is_some_and(|file| file == source);
                if is_current {
                    self.checked(&path, revision, report);
                }
            }
            Event::Indexed { done, total } => {
                if self.is_index_progress_open {
                    self.progress(
                        &json!(INDEX_TOKEN),
                        json!({ "kind": "report", "message": format!("{done}/{total}") }),
                    );
                }
            }
            Event::ManifestErrors(errors) => {
                for error in errors {
                    self.output.notify("window/logMessage", json!({ "type": 1, "message": error }));
                }
            }
            Event::IndexFinished => {
                if std::mem::take(&mut self.is_index_progress_open) {
                    self.progress(&json!(INDEX_TOKEN), json!({ "kind": "end" }));
                }
            }
        }
    }

    // Requests.

    fn request(&mut self, id: Id, method: &str, params: Value) {
        if self.is_shut_down || method == "initialize" {
            let message = "the server is not accepting this request now";
            self.output.error(Some(&id), transport::INVALID_REQUEST, message, None);
            return;
        }
        if method == "shutdown" {
            self.is_shut_down = true;
            for running in self.running.values() {
                running.cancel.cancel();
            }
            self.indexing.cancel();
            if self.client.telemetry {
                self.output.notify("telemetry/event", json!({ "event": "shutdown" }));
            }
            self.output.result(&id, Value::Null);
            return;
        }
        let is_pull = matches!(method, "textDocument/diagnostic" | "workspace/diagnostic")
            && self.client.pulls_diagnostics;
        if !is_pull && !requests::is_supported(&self.client, method) {
            let message = format!("unknown method `{method}`");
            self.output.error(Some(&id), transport::METHOD_NOT_FOUND, &message, None);
            return;
        }
        let token = params.get("workDoneToken").cloned();
        if token.as_ref().is_some_and(|token| !token.is_string() && !token.is_i64()) {
            self.invalid_params(&id);
            return;
        }
        let progress = token.filter(|_| requests::reports_progress(method));
        if is_pull {
            self.pull(id, method, params, progress);
            return;
        }
        if method == "textDocument/completion" {
            self.supersede_completions();
        }
        if let Some(token) = &progress {
            let begin = json!({ "kind": "begin", "title": title(method), "cancellable": true });
            self.progress(token, begin);
        }
        let cancel = Cancel::default();
        self.next_ticket += 1;
        let ticket = self.next_ticket;
        let tokens = method.strip_prefix("textDocument/semanticTokens/full").and_then(|kind| {
            Some(TokenRequest {
                path: path_of(&parse::<Url>(params["textDocument"]["uri"].clone())?),
                previous: params["previousResultId"].as_str().map(str::to_string),
                wants_delta: kind == "/delta",
            })
        });
        let running = Running {
            ticket,
            method: method.to_string(),
            cancel: cancel.clone(),
            progress,
            tokens,
        };
        self.running.insert(id, running);
        let (snapshot, client) = (self.snapshot.clone(), self.client.clone());
        let (method, events) = (method.to_string(), self.events.clone());
        self.workers.run(move || {
            let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                requests::answer(&snapshot, &client, &method, params, &cancel)
            }));
            let result = result.unwrap_or_else(|_| {
                Err(Failure::Failed(format!("`{method}` failed unexpectedly")))
            });
            let _ = events.send(Event::Answered { ticket, result });
        });
    }

    fn invalid_params(&mut self, id: &Id) {
        self.output.error(Some(id), transport::INVALID_PARAMS, "invalid parameters", None);
    }

    fn progress(&mut self, token: &Value, value: Value) {
        self.output.notify("$/progress", json!({ "token": token, "value": value }));
    }

    /// Only the newest completion list can still be shown.
    fn supersede_completions(&mut self) {
        let older: Vec<Id> = self
            .running
            .iter()
            .filter(|(_, running)| running.method == "textDocument/completion")
            .map(|(id, _)| id.clone())
            .collect();
        for id in older {
            if let Some(running) = self.running.remove(&id) {
                running.cancel.cancel();
                self.output.error(
                    Some(&id),
                    transport::SERVER_CANCELLED,
                    "a newer completion request replaced this one",
                    Some(json!({ "retriggerRequest": true })),
                );
            }
        }
    }

    fn answered(&mut self, ticket: u64, result: Result<Answer, Failure>) {
        // A cancelled request has its answer already.
        let Some(id) = self
            .running
            .iter()
            .find(|(_, running)| running.ticket == ticket)
            .map(|(id, _)| id.clone())
        else {
            return;
        };
        let Some(running) = self.running.remove(&id) else { return };
        if let Some(token) = &running.progress {
            self.progress(token, json!({ "kind": "end" }));
        }
        let (code, message) = match result {
            Ok(Answer::Value(value)) => {
                let value = match running.tokens {
                    Some(request) => self.token_result(request, value),
                    None => value,
                };
                self.output.result(&id, value);
                return;
            }
            Ok(Answer::Apply(params)) => {
                self.ask("workspace/applyEdit", Some(params), Asked::Applied(id));
                return;
            }
            Ok(Answer::Show(params)) => {
                self.ask("window/showDocument", Some(params), Asked::Shown(id));
                return;
            }
            Ok(Answer::Sanitized(outcome)) => {
                let summary = self.sanitized(&outcome);
                self.output.result(&id, summary);
                return;
            }
            Err(Failure::InvalidParams) => {
                (transport::INVALID_PARAMS, "invalid parameters".to_string())
            }
            Err(Failure::Refused(message)) => (transport::INVALID_PARAMS, message),
            Err(Failure::Modified) => {
                (transport::CONTENT_MODIFIED, "the source has changed".to_string())
            }
            Err(Failure::Cancelled) => (transport::REQUEST_CANCELLED, "cancelled".to_string()),
            Err(Failure::Internal(message)) => (transport::INTERNAL_ERROR, message),
            Err(Failure::Failed(message)) => (transport::REQUEST_FAILED, message),
        };
        self.output.error(Some(&id), code, &message, None);
    }

    fn cancel(&mut self, id: &Id) {
        let progress = if let Some(running) = self.running.remove(id) {
            running.cancel.cancel();
            running.progress
        } else if let Some(at) = self.pulls.iter().position(|pull| pull.id == *id) {
            self.pulls.remove(at).progress
        } else {
            return;
        };
        if let Some(token) = progress {
            self.progress(&token, json!({ "kind": "end", "message": "Cancelled" }));
        }
        self.output.error(Some(id), transport::REQUEST_CANCELLED, "cancelled", None);
    }

    fn cancel_progress(&mut self, token: &Value) {
        if token == INDEX_TOKEN {
            self.indexing.cancel();
            return;
        }
        let running = self.running.iter().map(|(id, running)| (id, &running.progress));
        let pulls = self.pulls.iter().map(|pull| (&pull.id, &pull.progress));
        let owner = running.chain(pulls).find(|(_, progress)| progress.as_ref() == Some(token));
        if let Some(id) = owner.map(|(id, _)| id.clone()) {
            self.cancel(&id);
        }
    }

    // Notifications.

    fn notification(&mut self, method: &str, params: Value) {
        match method {
            "initialized" => self.initialized(),
            "$/cancelRequest" => {
                if let Some(id) = parse::<Id>(params["id"].clone()) {
                    self.cancel(&id);
                }
            }
            "window/workDoneProgress/cancel" => self.cancel_progress(&params["token"]),
            "$/setTrace" => self.set_trace(&params["value"]),
            "textDocument/didOpen" => {
                if let Some(params) = parse_open(params) {
                    let document = params.text_document;
                    self.store(document.uri, document.version, Text::new(document.text));
                }
            }
            "textDocument/didChange" => {
                if let Some(params) = parse::<DidChangeTextDocumentParams>(params) {
                    self.change(params);
                }
            }
            "textDocument/didSave" => {
                if let Some(params) = parse::<DidSaveTextDocumentParams>(params) {
                    self.save(params);
                }
            }
            "textDocument/didClose" => {
                if let Some(params) = parse::<DidCloseTextDocumentParams>(params) {
                    self.close(&params.text_document.uri);
                }
            }
            "workspace/didChangeWatchedFiles" => {
                if let Some(params) = parse::<DidChangeWatchedFilesParams>(params) {
                    let changed: Vec<PathBuf> =
                        params.changes.iter().map(|change| path_of(&change.uri)).collect();
                    self.files_changed(&changed);
                    let manifest = changed.iter().find(|path| is_manifest(path));
                    if let Some(manifest) = manifest {
                        self.offer_reload(manifest);
                    }
                }
            }
            "workspace/didCreateFiles"
            | "workspace/didRenameFiles"
            | "workspace/didDeleteFiles" => {
                let files = params["files"].as_array().into_iter().flatten();
                let changed: Vec<PathBuf> = files
                    .flat_map(|file| ["uri", "oldUri", "newUri"].map(|key| file[key].clone()))
                    .filter_map(|url| parse::<Url>(url).map(|url| path_of(&url)))
                    .collect();
                self.files_changed(&changed);
            }
            "workspace/didChangeWorkspaceFolders" => {
                if let Some(params) = parse::<DidChangeWorkspaceFoldersParams>(params) {
                    let removed: Vec<PathBuf> =
                        params.event.removed.iter().map(|folder| path_of(&folder.uri)).collect();
                    let mut roots = self.snapshot.roots.to_vec();
                    roots.retain(|root| !removed.contains(root));
                    roots.extend(params.event.added.iter().map(|folder| path_of(&folder.uri)));
                    self.set_roots(roots);
                }
            }
            "workspace/didChangeConfiguration" if self.client.has_configuration => {
                let params = json!({ "items": [{ "section": SOURCE }] });
                self.ask("workspace/configuration", Some(params), Asked::Configuration);
            }
            _ => {}
        }
    }

    fn initialized(&mut self) {
        if self.client.telemetry {
            let version = env!("CARGO_PKG_VERSION");
            self.output
                .notify("telemetry/event", json!({ "event": "startup", "version": version }));
        }
        if self.snapshot.roots.is_empty() && self.client.has_folders {
            self.ask("workspace/workspaceFolders", None, Asked::Folders);
        }
        if self.client.registers_watchers {
            // Files that are not open change on disk too.
            let watchers = ["**/*.ag", "**/silver.toml"].map(|glob| json!({ "globPattern": glob }));
            let method = "workspace/didChangeWatchedFiles";
            let registration = json!({ "id": "silver/files", "method": method, "registerOptions": { "watchers": watchers } });
            let params = json!({ "registrations": [registration] });
            self.ask("client/registerCapability", Some(params), Asked::Watchers);
        }
        if self.client.creates_progress {
            let params = json!({ "token": INDEX_TOKEN });
            self.ask("window/workDoneProgress/create", Some(params), Asked::IndexProgress);
        }
        self.index();
    }

    fn set_trace(&mut self, value: &Value) {
        self.trace = match value.as_str() {
            Some("off") => Trace::Off,
            Some("messages") => Trace::Messages,
            Some("verbose") => Trace::Verbose,
            _ => self.trace,
        };
    }

    fn set_roots(&mut self, mut roots: Vec<PathBuf>) {
        let mut seen = FxHashSet::default();
        roots.retain(|root| seen.insert(root.clone()));
        self.snapshot.roots = Arc::new(roots);
        self.snapshot.layout += 1;
        self.changed();
        self.index();
    }

    /// Reads the workspace in the background.
    fn index(&mut self) {
        self.indexing.cancel();
        self.indexing = Cancel::default();
        self.snapshot.set_preloaded(false);
        if self.index_progress && !self.is_index_progress_open {
            self.open_index_progress();
        }
        let (snapshot, cancel, events) =
            (self.snapshot.clone(), self.indexing.clone(), self.events.clone());
        self.index_generation.fetch_add(1, Ordering::Relaxed);
        let generation = self.index_generation.load(Ordering::Relaxed);
        let newest = self.index_generation.clone();
        // Not on the pool: its threads may all wait for this.
        std::thread::spawn(move || {
            let errors = snapshot
                .manifests()
                .iter()
                .flat_map(|manifest| snapshot.packages(manifest).errors.clone())
                .collect();
            let _ = events.send(Event::ManifestErrors(errors));
            snapshot.preload(&cancel, |done, total| {
                // Enough steps for a progress bar.
                if done % (total / 20 + 1) == 0 || done == total {
                    let _ = events.send(Event::Indexed { done, total });
                }
            });
            // Queries wait for the newest scan. One the client stopped counts.
            if newest.load(Ordering::Relaxed) == generation {
                snapshot.set_preloaded(true);
                let _ = events.send(Event::IndexFinished);
            }
        });
    }

    fn open_index_progress(&mut self) {
        self.is_index_progress_open = true;
        let begin = json!({ "kind": "begin", "title": "Indexing Silver", "cancellable": true });
        self.progress(&json!(INDEX_TOKEN), begin);
    }

    /// Something an analysis reads has changed.
    fn changed(&mut self) {
        self.revision += 1;
        for refresh in Refresh::ALL {
            if refresh != Refresh::Diagnostic {
                self.refreshes.entry(refresh).or_default().is_due = true;
            }
        }
    }

    fn store(&mut self, url: Url, version: i32, text: Text) {
        let path = path_of(&url);
        let is_unchanged =
            self.snapshot.file(&path).is_some_and(|file| file.text.content == text.content);
        if !is_unchanged {
            self.runtime.remove(&path);
        }
        let file = SourceFile::new(path.clone(), text);
        let documents = Arc::make_mut(&mut self.snapshot.documents);
        documents.insert(path.clone(), Document { url, version, file });
        self.recent = Some(path);
        self.changed();
    }

    fn change(&mut self, params: DidChangeTextDocumentParams) {
        let version = params.text_document.version;
        let path = path_of(&params.text_document.uri);
        let Some(document) = self.snapshot.documents.get(&path) else { return };
        if version <= document.version {
            return;
        }
        // One bad edit would leave every later position wrong.
        let Some(text) = document.file.text.apply(params.content_changes) else { return };
        let url = document.url.clone();
        self.store(url, version, text);
    }

    fn save(&mut self, params: DidSaveTextDocumentParams) {
        let path = path_of(&params.text_document.uri);
        let Some(document) = self.snapshot.documents.get(&path) else { return };
        let (url, version) = (document.url.clone(), document.version);
        if let Some(text) = params.text
            && text != document.file.text.content
        {
            self.store(url, version, Text::new(text));
        }
        if self.client.pulls_diagnostics {
            self.refreshes.entry(Refresh::Diagnostic).or_default().is_due = true;
        } else {
            self.published.remove(&path);
            if self.is_current(&path) {
                self.publish(&path);
            }
        }
    }

    fn close(&mut self, url: &Url) {
        let path = path_of(url);
        if Arc::make_mut(&mut self.snapshot.documents).remove(&path).is_none() {
            return;
        }
        self.checks.remove(&path);
        self.tokens.remove(&path);
        self.published.remove(&path);
        self.runtime.remove(&path);
        self.changed();
        if !self.client.pulls_diagnostics {
            let params = json!({ "uri": url, "diagnostics": [] });
            self.output.notify("textDocument/publishDiagnostics", params);
        }
    }

    fn files_changed(&mut self, changed: &[PathBuf]) {
        for path in changed {
            self.snapshot.forget(path);
            self.runtime.remove(path);
        }
        self.changed();
        if changed.iter().any(|path| is_manifest(path)) {
            self.index();
        }
    }

    fn offer_reload(&mut self, manifest: &Path) {
        let message = format!("The package manifest {} changed.", manifest.display());
        self.output.notify("window/showMessage", json!({ "type": 2, "message": message }));
        let params = json!({
            "type": 3,
            "message": format!("{message} Reload the workspace manifest?"),
            "actions": [{ "title": "Reload workspace" }, { "title": "Ignore" }],
        });
        self.ask("window/showMessageRequest", Some(params), Asked::Reload);
    }

    // Requests to the client.

    fn ask(&mut self, method: &str, params: Option<Value>, asked: Asked) {
        self.next_question += 1;
        let id = format!("silver/{}", self.next_question);
        self.output.request(&id, method, params);
        self.asked.insert(id, asked);
    }

    fn response(&mut self, id: &Id, result: Result<Value, Value>) {
        let Id::Text(id) = id else { return };
        let Some(asked) = self.asked.remove(id) else { return };
        match asked {
            Asked::Refresh(refresh) => {
                let state = self.refreshes.entry(refresh).or_default();
                state.is_outstanding = false;
                state.is_disabled |= result.is_err();
            }
            Asked::Configuration => {
                if let Ok(settings) = result {
                    self.set_trace(&settings[0]["trace"]);
                }
            }
            Asked::Folders => {
                let folders = result.ok().and_then(parse::<Vec<WorkspaceFolder>>);
                if let Some(folders) = folders {
                    self.set_roots(folders.iter().map(|folder| path_of(&folder.uri)).collect());
                }
            }
            Asked::Reload => {
                if result.is_ok_and(|choice| choice["title"] == "Reload workspace") {
                    self.snapshot.forget(Path::new(MANIFEST_FILE));
                    self.changed();
                    self.index();
                }
            }
            Asked::IndexProgress => {
                self.index_progress = result.is_ok();
                if self.index_progress {
                    self.open_index_progress();
                    // The first scan may be over already.
                    if self.snapshot.is_preloaded() {
                        self.is_index_progress_open = false;
                        self.progress(
                            &json!(INDEX_TOKEN),
                            json!({ "kind": "report", "message": "Done" }),
                        );
                        self.progress(&json!(INDEX_TOKEN), json!({ "kind": "end" }));
                    }
                }
            }
            Asked::Watchers => {}
            Asked::Applied(request) => match result {
                Ok(outcome) if outcome["applied"] == true => {
                    self.output.result(&request, Value::Null);
                }
                _ => {
                    let message = "the client did not apply the edit";
                    self.output.error(Some(&request), transport::SERVER_CANCELLED, message, None);
                }
            },
            Asked::Shown(request) => match result {
                Ok(outcome) => self.output.result(&request, outcome),
                Err(_) => {
                    let message = "the client did not show the document";
                    self.output.error(Some(&request), transport::REQUEST_FAILED, message, None);
                }
            },
        }
    }

    fn send_refreshes(&mut self) {
        for refresh in Refresh::ALL {
            if !self.client.refreshes.contains(&refresh) {
                continue;
            }
            let state = self.refreshes.entry(refresh).or_default();
            if state.is_due && !state.is_outstanding && !state.is_disabled {
                state.is_due = false;
                state.is_outstanding = true;
                self.ask(refresh.method(), None, Asked::Refresh(refresh));
            }
        }
    }

    // Diagnostics.

    fn is_current(&self, path: &Path) -> bool {
        self.checks.get(path).is_some_and(|checked| checked.revision == self.revision)
    }

    /// Files whose reports someone waits for or already has.
    fn wanted_files(&self) -> Vec<PathBuf> {
        let mut wanted: Vec<PathBuf> = self.recent.iter().cloned().collect();
        wanted.retain(|path| self.snapshot.documents.contains_key(path));
        let mut open: Vec<&PathBuf> = self.snapshot.documents.keys().collect();
        open.sort();
        wanted.extend(open.into_iter().cloned());
        for pull in &self.pulls {
            if let Wanted::Document { path, .. } = &pull.wants {
                wanted.push(path.clone());
            }
        }
        if self.is_workspace_pulled {
            wanted.extend(self.reported_files());
        }
        let mut seen = FxHashSet::default();
        wanted.retain(|path| seen.insert(path.clone()));
        wanted
    }

    /// Open files, the packages' entry files, and what they import from the
    /// workspace, as far as checks have found it.
    fn reported_files(&self) -> Vec<PathBuf> {
        if !self.snapshot.is_preloaded() {
            return Vec::new();
        }
        let mut files: Vec<PathBuf> = self.snapshot.documents.keys().cloned().collect();
        files.extend(self.snapshot.project_entries());
        let mut seen = FxHashSet::default();
        files.retain(|file| seen.insert(file.clone()));
        let mut next = 0;
        while next < files.len() {
            if let Some(checked) = self.checks.get(&files[next]) {
                for file in &checked.report.files {
                    if self.snapshot.in_workspace(file) && seen.insert(file.clone()) {
                        files.push(file.clone());
                    }
                }
            }
            next += 1;
        }
        files.sort();
        files
    }

    fn schedule_checks(&mut self) {
        if self.is_shut_down || self.checking.len() >= self.check_limit {
            return;
        }
        for path in self.wanted_files() {
            if self.checking.len() >= self.check_limit {
                break;
            }
            if self.is_current(&path) || self.checking.contains(&path) {
                continue;
            }
            let Some(source) = self.snapshot.file(&path) else {
                // Deleted: nothing is wrong with it.
                self.checked(&path, self.revision, Report::from_items(Vec::new(), Vec::new()));
                continue;
            };
            self.checking.insert(path.clone());
            let (snapshot, events) = (self.snapshot.clone(), self.events.clone());
            let (revision, client) = (self.revision, self.client.clone());
            self.checkers.run(move || {
                let checked = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                    Report::new(&snapshot, &path, &snapshot.analysis(&path), &client)
                }));
                let report = checked.unwrap_or_default();
                let _ = events.send(Event::Checked { path, revision, source, report });
            });
        }
    }

    fn checked(&mut self, path: &Path, revision: u64, report: Report) {
        let id = report.id.clone();
        self.checks.insert(path.to_path_buf(), Checked { revision, report });
        if !self.client.pulls_diagnostics {
            self.publish(path);
            return;
        }
        let is_awaited = self.pulls.iter().any(|pull| match &pull.wants {
            Wanted::Document { path: wanted, .. } => wanted == path,
            Wanted::Workspace { .. } => true,
        });
        if !is_awaited && self.delivered.get(path) != Some(&id) {
            self.delivered.insert(path.to_path_buf(), id);
            self.refreshes.entry(Refresh::Diagnostic).or_default().is_due = true;
        }
    }

    /// Sends an open file's report unless the client has it.
    fn publish(&mut self, path: &Path) {
        let (Some(document), Some(checked)) =
            (self.snapshot.documents.get(path), self.checks.get(path))
        else {
            return;
        };
        let (id, items) = self.report(path, &checked.report);
        let state = (document.version, id);
        if self.published.get(path) == Some(&state) {
            return;
        }
        let mut params = json!({ "uri": document.url, "diagnostics": items });
        if self.client.diagnostic_versions {
            params["version"] = json!(document.version);
        }
        self.published.insert(path.to_path_buf(), state);
        self.output.notify("textDocument/publishDiagnostics", params);
    }

    fn pull(&mut self, id: Id, method: &str, params: Value, progress: Option<Value>) {
        let identifier = &params["identifier"];
        if !identifier.is_null() && identifier != SOURCE {
            self.invalid_params(&id);
            return;
        }
        let wants = if method == "workspace/diagnostic" {
            #[derive(serde::Deserialize)]
            struct Previous {
                uri: Url,
                value: String,
            }
            let previous = parse::<Vec<Previous>>(params["previousResultIds"].clone());
            previous.map(|previous| Wanted::Workspace {
                previous: previous.into_iter().map(|known| (known.uri, known.value)).collect(),
            })
        } else {
            let previous = params["previousResultId"].as_str().map(str::to_string);
            let url = parse::<Url>(params["textDocument"]["uri"].clone());
            url.map(|url| Wanted::Document { path: path_of(&url), previous })
        };
        let Some(wants) = wants else {
            self.invalid_params(&id);
            return;
        };
        self.is_workspace_pulled |= matches!(wants, Wanted::Workspace { .. });
        if let Some(token) = &progress {
            let begin = json!({ "kind": "begin", "title": title(method), "cancellable": true });
            self.progress(token, begin);
        }
        self.pulls.push(Pull { id, progress, wants });
    }

    /// Answers every pull whose reports are current.
    fn answer_pulls(&mut self) {
        let mut waiting = Vec::new();
        for pull in std::mem::take(&mut self.pulls) {
            let result = match &pull.wants {
                Wanted::Document { path, previous } => {
                    self.document_report(path, previous.as_deref())
                }
                Wanted::Workspace { previous } => self.workspace_report(previous),
            };
            let Some(result) = result else {
                waiting.push(pull);
                continue;
            };
            if let Some(token) = &pull.progress {
                self.progress(token, json!({ "kind": "end" }));
            }
            self.output.result(&pull.id, result);
        }
        self.pulls = waiting;
    }

    fn document_report(&mut self, path: &Path, previous: Option<&str>) -> Option<Value> {
        if !self.is_current(path) {
            return None;
        }
        let (id, items) = self.report(path, &self.checks.get(path)?.report);
        self.delivered.insert(path.to_path_buf(), id.clone());
        Some(if previous == Some(id.as_str()) {
            json!({ "kind": "unchanged", "resultId": id })
        } else {
            json!({ "kind": "full", "resultId": id, "items": items })
        })
    }

    /// What the checker and the last sanitizer run say about `path`.
    fn report(&self, path: &Path, checked: &Report) -> (String, Vec<Value>) {
        let Some(runtime) = self.runtime.get(path) else {
            return (checked.id.clone(), checked.items.clone());
        };
        let items = checked.items.iter().chain(runtime).cloned().collect();
        let report = Report::from_items(items, Vec::new());
        (report.id, report.items)
    }

    /// Replaces the last run's findings, and says how the run went.
    fn sanitized(&mut self, outcome: &Outcome) -> Value {
        let mut withheld = 0;
        // A report that was cut off does not show what is fixed.
        if !outcome.is_incomplete {
            let published = outcome.publish(&self.snapshot, self.client.related_information);
            withheld = published.withheld;
            let previous = std::mem::replace(&mut self.runtime, published.items);
            let mut paths: Vec<PathBuf> = previous.into_keys().collect();
            paths.extend(self.runtime.keys().cloned());
            paths.sort();
            paths.dedup();
            for path in &paths {
                self.publish_runtime(path);
            }
        }
        let is_ok =
            outcome.exit_code == Some(0) && outcome.findings.is_empty() && !outcome.is_incomplete;
        json!({
            "ok": is_ok,
            "exitCode": outcome.exit_code,
            "findings": outcome.findings.len(),
            "withheld": withheld,
            "incomplete": outcome.is_incomplete,
        })
    }

    fn publish_runtime(&mut self, path: &Path) {
        if self.client.pulls_diagnostics {
            self.refreshes.entry(Refresh::Diagnostic).or_default().is_due = true;
        } else if self.snapshot.documents.contains_key(path) {
            // Without a check yet, the check's report will carry them.
            self.publish(path);
        } else if let Some(uri) = self.snapshot.url(path) {
            let items = self.runtime.get(path).cloned().unwrap_or_default();
            let params = json!({ "uri": uri, "diagnostics": items });
            self.output.notify("textDocument/publishDiagnostics", params);
        }
    }

    fn workspace_report(&mut self, previous: &FxHashMap<Url, String>) -> Option<Value> {
        if !self.snapshot.is_preloaded() {
            return None;
        }
        let files = self.reported_files();
        if !files.iter().all(|path| self.is_current(path)) {
            return None;
        }
        let mut items = Vec::new();
        let mut reported = FxHashSet::default();
        for path in files {
            let Some(uri) = self.snapshot.url(&path) else { continue };
            let version = self.snapshot.documents.get(&path).map(|document| document.version);
            let known = previous.get(&uri).map(String::as_str);
            if let Some(mut report) = self.document_report(&path, known) {
                report["uri"] = json!(uri);
                report["version"] = json!(version);
                items.push(report);
            }
            reported.insert(uri);
        }
        // The client still shows reports of files that are no longer covered.
        for uri in previous.keys().filter(|uri| !reported.contains(*uri)) {
            items.push(json!({ "uri": uri, "version": null, "kind": "full", "items": [] }));
        }
        Some(json!({ "items": items }))
    }

    fn report_status(&mut self) {
        if !self.client.server_status {
            return;
        }
        let wanted = self.wanted_files();
        let current = wanted.iter().filter(|path| self.is_current(path)).count();
        let is_idle = current == wanted.len() && self.snapshot.is_preloaded();
        let failing = self.checks.values().filter(|checked| checked.report.has_errors()).count();
        let message = if !self.snapshot.is_preloaded() {
            "Indexing".to_string()
        } else if is_idle {
            format!("Ready: {current} files checked, {failing} with errors")
        } else {
            format!("Checking files: {current}/{}", wanted.len())
        };
        if message != self.status {
            self.output.notify(
                "experimental/serverStatus",
                json!({ "health": "ok", "quiescent": is_idle, "message": message }),
            );
            self.status = message;
        }
    }

    // Semantic tokens.

    /// Names the result, and shortens it to the edits since the previous one.
    fn token_result(&mut self, request: TokenRequest, value: Value) -> Value {
        let data: Vec<u32> = parse(value["data"].clone()).unwrap_or_default();
        let known = match self.tokens.remove(&request.path) {
            Some(known) if known.data == data => known,
            older => {
                self.next_ticket += 1;
                let previous = older.map(|older| (older.id, older.data));
                TokenData { id: self.next_ticket, data, previous }
            }
        };
        let generations = std::iter::once((known.id, &known.data))
            .chain(known.previous.as_ref().map(|(id, data)| (*id, data)));
        let base = generations
            .filter(|_| request.wants_delta)
            .find(|(id, _)| request.previous == Some(id.to_string()));
        let result_id = known.id.to_string();
        let result = match base {
            Some((_, base)) => {
                json!({ "resultId": result_id, "edits": tokens::delta(base, &known.data) })
            }
            None => json!({ "resultId": result_id, "data": known.data }),
        };
        self.tokens.insert(request.path, known);
        result
    }
}

fn is_manifest(path: &Path) -> bool {
    path.file_name().is_some_and(|name| name == MANIFEST_FILE)
}

/// Clients may leave out the language id.
fn parse_open(mut params: Value) -> Option<DidOpenTextDocumentParams> {
    let document = params.get_mut("textDocument")?.as_object_mut()?;
    document.entry("languageId").or_insert_with(|| json!(SOURCE));
    parse(params)
}

fn title(method: &str) -> &'static str {
    match method {
        "workspace/symbol" => "Searching symbols",
        "workspace/diagnostic" | "textDocument/diagnostic" => "Checking",
        "textDocument/references" | "callHierarchy/incomingCalls" => "Finding references",
        "textDocument/rename" => "Renaming",
        _ => "Working",
    }
}
