//! Records the filesystem facts and diagnostics of one build, so a later build
//! can prove that nothing it depends on changed and reuse its result whole
//! (see `build_manifest`). The [`RecordingFs`] is the build's [`Vfs`], so the
//! recording sees every read and probe that the `vfs` contract routes
//! through it.

use std::io;
use std::path::{Path, PathBuf};

use parking_lot::Mutex;
use rustc_hash::FxHashMap;

use crate::cache_store::Sha256;
use crate::vfs::Vfs;

pub type Digest = [u8; 32];

/// What a build observed at one path.
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub enum InputFact {
    Missing,
    Directory,
    /// A path that exists but is neither a file nor a directory.
    Other,
    /// A file whose existence mattered but whose bytes were not read.
    File,
    /// A file read with these contents.
    Content(Digest),
}

impl InputFact {
    fn observe_kind(path: &Path) -> Self {
        match std::fs::metadata(path) {
            Ok(meta) if meta.is_file() => InputFact::File,
            Ok(meta) if meta.is_dir() => InputFact::Directory,
            Ok(_) => InputFact::Other,
            Err(_) => InputFact::Missing,
        }
    }

    /// Whether `path` still matches this fact. Read files are read again.
    pub fn still_holds(&self, path: &Path) -> bool {
        match self {
            InputFact::Content(expected) => {
                std::fs::read(path).is_ok_and(|bytes| Sha256::digest(&bytes) == *expected)
            }
            fact => InputFact::observe_kind(path) == *fact,
        }
    }

    /// Combines two observations of one path. `None` means they contradict,
    /// so the path changed while the build ran.
    fn merge(self, other: Self) -> Option<Self> {
        match (self, other) {
            (InputFact::Content(_), InputFact::File) => Some(self),
            (InputFact::File, InputFact::Content(_)) => Some(other),
            (a, b) => (a == b).then_some(a),
        }
    }
}

/// Everything a finished build recorded.
pub struct Recording {
    pub inputs: Vec<(PathBuf, InputFact)>,
    pub diagnostics: Vec<String>,
}

#[derive(Default)]
struct Recorder {
    inputs: FxHashMap<PathBuf, InputFact>,
    diagnostics: Vec<String>,
    /// Set when the build did something a manifest cannot replay or verify.
    unreplayable: bool,
}

impl Recorder {
    fn record(&mut self, path: &Path, fact: InputFact) {
        let merged = match self.inputs.get(path) {
            Some(existing) => existing.merge(fact),
            None => Some(fact),
        };
        match merged {
            Some(fact) => {
                self.inputs.insert(path.to_path_buf(), fact);
            }
            None => self.unreplayable = true,
        }
    }
}

/// The disk, with what the build observed of it while recording.
pub struct RecordingFs {
    /// `None` once the recording finished.
    recorder: Mutex<Option<Recorder>>,
}

impl Default for RecordingFs {
    fn default() -> Self {
        Self::new()
    }
}

impl RecordingFs {
    /// Starts recording.
    pub fn new() -> Self {
        Self { recorder: Mutex::new(Some(Recorder::default())) }
    }

    /// Stops recording; later calls are plain filesystem calls. Returns
    /// `None` when the recording already finished or the build cannot be
    /// replayed (a contradicting observation or an unreplayable step).
    pub fn finish(&self) -> Option<Recording> {
        let recorder = self.recorder.lock().take()?;
        if recorder.unreplayable {
            return None;
        }
        let mut inputs: Vec<_> = recorder.inputs.into_iter().collect();
        inputs.sort_by(|a, b| a.0.cmp(&b.0));
        Some(Recording { inputs, diagnostics: recorder.diagnostics })
    }

    /// Prints a non-fatal diagnostic of a successful build. A reused build
    /// prints the same text again, so warnings never disappear on a
    /// manifest hit.
    pub fn emit_diagnostic(&self, text: String) {
        eprintln!("{text}");
        if let Some(recorder) = self.recorder.lock().as_mut() {
            recorder.diagnostics.push(text);
        }
    }

    fn record(&self, path: &Path, fact: InputFact) {
        if let Some(recorder) = self.recorder.lock().as_mut() {
            recorder.record(path, fact);
        }
    }

    fn recording(&self) -> bool {
        self.recorder.lock().is_some()
    }

    fn observe(&self, path: &Path) -> InputFact {
        let fact = InputFact::observe_kind(path);
        self.record(path, fact);
        fact
    }
}

impl Vfs for RecordingFs {
    fn is_file(&self, path: &Path) -> bool {
        if !self.recording() {
            return path.is_file();
        }
        self.observe(path) == InputFact::File
    }

    fn is_dir(&self, path: &Path) -> bool {
        if !self.recording() {
            return path.is_dir();
        }
        self.observe(path) == InputFact::Directory
    }

    fn exists(&self, path: &Path) -> bool {
        if !self.recording() {
            return path.exists();
        }
        self.observe(path) != InputFact::Missing
    }

    fn read(&self, path: &Path) -> io::Result<Vec<u8>> {
        let result = std::fs::read(path);
        if self.recording() {
            match &result {
                Ok(bytes) => self.record(path, InputFact::Content(Sha256::digest(bytes))),
                Err(_) => {
                    self.observe(path);
                }
            }
        }
        result
    }

    fn mark_unreplayable(&self) {
        if let Some(recorder) = self.recorder.lock().as_mut() {
            recorder.unreplayable = true;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_finished_recording_lists_what_the_build_saw() {
        let dir = std::env::temp_dir().join(format!("agc-recording-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let file = dir.join("main.ag");
        std::fs::write(&file, "text").unwrap();
        let fs = RecordingFs::new();
        assert_eq!(fs.read_to_string(&file).unwrap(), "text");
        assert!(!fs.exists(&dir.join("absent.ag")));
        assert!(!fs.is_file(&dir));
        fs.emit_diagnostic("warning".to_string());
        let recording = fs.finish().expect("nothing made the build unreplayable");
        let digest = Sha256::digest(b"text");
        assert_eq!(
            recording.inputs,
            [
                (dir.clone(), InputFact::Directory),
                (dir.join("absent.ag"), InputFact::Missing),
                (file.clone(), InputFact::Content(digest)),
            ]
        );
        assert_eq!(recording.diagnostics, ["warning"]);
        assert!(fs.finish().is_none(), "a recording finishes once");

        let fs = RecordingFs::new();
        fs.mark_unreplayable();
        assert!(fs.finish().is_none());
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn merge_detects_changed_content() {
        let a = InputFact::Content([1; 32]);
        assert_eq!(a.merge(InputFact::Content([2; 32])), None);
        assert_eq!(a.merge(InputFact::File), Some(a));
        assert_eq!(InputFact::File.merge(a), Some(a));
        assert_eq!(InputFact::Missing.merge(a), None);
        assert_eq!(InputFact::Missing.merge(InputFact::Missing), Some(InputFact::Missing));
    }
}
