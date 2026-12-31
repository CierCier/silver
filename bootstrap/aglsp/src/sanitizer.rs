//! `silver.runSanitizer`: runs a file under AddressSanitizer and turns the
//! report into diagnostics.

use std::io::Read;
use std::os::unix::process::CommandExt;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::Arc;
use std::sync::mpsc;
use std::time::{Duration, Instant, SystemTime};

use agc::sanitizer_report::{self, Finding, RAW_REPORT_HEADER, RAW_REPORT_VARIABLE, Site};
use lsp_types::{Position, Range};
use rustc_hash::FxHashMap;
use serde_json::{Value, json};

use crate::requests::Failure;
use crate::workspace::{Cancel, Document, Snapshot};

pub const SOURCE: &str = "silver-asan";
const COMPILER_VARIABLE: &str = "SILVER_AGC";
const TIMEOUT_VARIABLE: &str = "SILVER_LSP_SANITIZER_TIMEOUT_MS";
const DEFAULT_TIMEOUT: Duration = Duration::from_secs(60);
const POLL_TIME: Duration = Duration::from_millis(20);
/// How long the program may take to stop, and its pipe to drain.
const GRACE_TIME: Duration = Duration::from_millis(100);
/// Output past this is dropped, and the result marked incomplete.
const MAX_OUTPUT_BYTES: usize = 4 << 20;

/// What a finished run found.
pub struct Outcome {
    pub path: PathBuf,
    pub exit_code: Option<i32>,
    pub findings: Vec<Finding>,
    pub is_incomplete: bool,
    started: SystemTime,
    /// Open documents when the run began.
    documents: Arc<FxHashMap<PathBuf, Document>>,
}

/// The compiler to run: the one the environment names, the one next to this
/// server, or the first on the path.
fn compiler() -> PathBuf {
    let named = std::env::var_os(COMPILER_VARIABLE).filter(|path| !path.is_empty());
    let sibling = || {
        let sibling = std::env::current_exe().ok()?.with_file_name("agc");
        sibling.is_file().then_some(sibling)
    };
    named.map(PathBuf::from).or_else(sibling).unwrap_or_else(|| PathBuf::from("agc"))
}

fn time_limit() -> Duration {
    let milliseconds = std::env::var(TIMEOUT_VARIABLE).ok().and_then(|text| text.parse().ok());
    milliseconds.filter(|limit| *limit > 0).map_or(DEFAULT_TIMEOUT, Duration::from_millis)
}

/// Stops the compiler and the program it runs.
fn stop(child: &mut Child) {
    let Ok(group) = i32::try_from(child.id()) else { return };
    // SAFETY: the child leads its own group and is not reaped yet, so the
    // group id cannot belong to another process.
    unsafe { libc::kill(-group, libc::SIGTERM) };
    std::thread::sleep(GRACE_TIME);
    // SAFETY: as above. `wait` below is what reaps the child.
    unsafe { libc::kill(-group, libc::SIGKILL) };
    let _ = child.wait();
}

/// Runs the saved file at `path`. The program's own output goes nowhere:
/// standard output carries the protocol.
pub fn run(snapshot: &Snapshot, path: &Path, cancel: &Cancel) -> Result<Outcome, Failure> {
    let internal =
        |what: &str, error: std::io::Error| Failure::Internal(format!("{what}: {error}"));
    let directory =
        Directory::new().map_err(|error| internal("cannot create a directory", error))?;
    let started = SystemTime::now();
    let mut child = Command::new(compiler())
        .args(["run", "-fsanitize=address", "-o"])
        .arg(directory.0.join("program"))
        .arg(path)
        .env(RAW_REPORT_VARIABLE, "1")
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .process_group(0)
        .spawn()
        .map_err(|error| internal("cannot run `agc`", error))?;
    let (sender, receiver) = mpsc::channel::<Vec<u8>>();
    if let Some(mut stderr) = child.stderr.take() {
        std::thread::spawn(move || {
            let mut buffer = [0; 8192];
            while let Ok(count @ 1..) = stderr.read(&mut buffer) {
                if sender.send(buffer[..count].to_vec()).is_err() {
                    return;
                }
            }
        });
    }
    let deadline = Instant::now() + time_limit();
    let mut output = Vec::new();
    let mut is_incomplete = false;
    let mut keep = |bytes: Vec<u8>| {
        is_incomplete |= output.len() + bytes.len() > MAX_OUTPUT_BYTES;
        if !is_incomplete {
            output.extend(bytes);
        }
    };
    let status = loop {
        if let Ok(bytes) = receiver.recv_timeout(POLL_TIME) {
            keep(bytes);
        }
        match child.try_wait() {
            Ok(Some(status)) => break status,
            Ok(None) => {}
            Err(error) => {
                stop(&mut child);
                return Err(internal("cannot wait for `agc`", error));
            }
        }
        if cancel.is_cancelled() {
            stop(&mut child);
            return Err(Failure::Cancelled);
        }
        if Instant::now() > deadline {
            stop(&mut child);
            return Err(Failure::Internal("the sanitizer run timed out".to_string()));
        }
    };
    while let Ok(bytes) = receiver.recv_timeout(GRACE_TIME) {
        keep(bytes);
    }
    let output = String::from_utf8_lossy(&output);
    // The formatted report before it repeats some of the raw one.
    let report = output.split_once(RAW_REPORT_HEADER).map_or(&*output, |(_, raw)| raw);
    Ok(Outcome {
        path: path.to_path_buf(),
        exit_code: status.code(),
        findings: sanitizer_report::findings(report),
        is_incomplete,
        started,
        documents: snapshot.documents.clone(),
    })
}

/// A directory of this run alone, removed with its content.
struct Directory(PathBuf);

impl Directory {
    fn new() -> std::io::Result<Self> {
        static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
        let number = NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let name = format!("aglsp-{}-{number}", std::process::id());
        let path = std::env::temp_dir().join(name);
        std::fs::create_dir(&path)?;
        Ok(Self(path))
    }
}

impl Drop for Directory {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn line(number: usize) -> Range {
    let line = u32::try_from(number).unwrap_or(1).saturating_sub(1);
    Range::new(Position::new(line, 0), Position::new(line, u32::MAX >> 1))
}

/// The diagnostics of a run by file, and how many it withheld.
pub struct Published {
    pub items: FxHashMap<PathBuf, Vec<Value>>,
    pub withheld: usize,
}

impl Outcome {
    /// Whether `path` still holds what the run compiled. An edit within the
    /// file system's timestamp resolution goes unnoticed.
    fn compiled(&self, now: &Snapshot, path: &Path) -> bool {
        let modified = std::fs::metadata(path).and_then(|metadata| metadata.modified());
        if modified.is_ok_and(|modified| modified > self.started) {
            return false;
        }
        match (self.documents.get(path), now.documents.get(path)) {
            (_, None) => path.is_file(),
            (before, Some(document)) => {
                before.is_none_or(|before| before.version == document.version)
                    && std::fs::read_to_string(path)
                        .is_ok_and(|saved| saved == document.file.text.content)
            }
        }
    }

    /// Findings as diagnostics. Lines of a file that changed since would mark
    /// the wrong code, so those are withheld.
    pub fn publish(&self, now: &Snapshot, related: bool) -> Published {
        let absolute = |site: &Site| crate::analysis::canonical(Path::new(&site.file));
        let mut published = Published { items: FxHashMap::default(), withheld: 0 };
        for finding in &self.findings {
            let site = finding.site.as_ref().or(finding.allocated.as_ref());
            let path = site.map_or_else(|| self.path.clone(), absolute);
            let number = site.map_or(1, |site| site.line);
            if !self.compiled(now, &path) {
                published.withheld += 1;
                continue;
            }
            let (review, fix) = finding.advice();
            let operation = match finding.operation.as_str() {
                "" => String::new(),
                operation => format!(" ({operation})"),
            };
            let mut item = json!({
                "range": line(number),
                "severity": 1,
                "source": SOURCE,
                "message": format!("{}{operation}: {review} Fix: {fix}", finding.kind),
            });
            let sites = [
                (&finding.freed, "memory freed here"),
                (&finding.allocated, "memory allocated here"),
            ];
            let notes: Vec<Value> = sites
                .into_iter()
                .filter_map(|(other, message)| Some((other.as_ref()?, message)))
                .filter(|(other, _)| Some(*other) != site && self.compiled(now, &absolute(other)))
                .filter_map(|(other, message)| {
                    let uri = now.url(&absolute(other))?;
                    let location = json!({ "uri": uri, "range": line(other.line) });
                    Some(json!({ "location": location, "message": message }))
                })
                .collect();
            if related && !notes.is_empty() {
                item["relatedInformation"] = json!(notes);
            }
            published.items.entry(path).or_default().push(item);
        }
        published
    }
}
