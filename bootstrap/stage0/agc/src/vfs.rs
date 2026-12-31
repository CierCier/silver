//! The files the frontend reads.
//!
//! Contract: every frontend step that reads a source or module file, or makes
//! a decision from whether a path exists, goes through the unit's [`Vfs`]. A
//! raw `std::fs` call in import resolution, module loading or the build graph
//! is a dependency that a reused build cannot see (see `build_record`), and
//! text that an editor's overlay cannot replace.

use std::io;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use rustc_hash::FxHashMap;

pub trait Vfs: Send + Sync {
    fn is_file(&self, path: &Path) -> bool;

    fn is_dir(&self, path: &Path) -> bool;

    fn exists(&self, path: &Path) -> bool;

    fn read(&self, path: &Path) -> io::Result<Vec<u8>>;

    fn read_to_string(&self, path: &Path) -> io::Result<String> {
        let bytes = self.read(path)?;
        String::from_utf8(bytes).map_err(|error| io::Error::new(io::ErrorKind::InvalidData, error))
    }

    /// Marks the build as impossible to replay from a manifest, because it
    /// ran an external tool whose inputs no read records.
    fn mark_unreplayable(&self) {}
}

/// The files on disk.
#[derive(Debug, Default, Clone, Copy)]
pub struct DiskFs;

impl Vfs for DiskFs {
    fn is_file(&self, path: &Path) -> bool {
        path.is_file()
    }

    fn is_dir(&self, path: &Path) -> bool {
        path.is_dir()
    }

    fn exists(&self, path: &Path) -> bool {
        path.exists()
    }

    fn read(&self, path: &Path) -> io::Result<Vec<u8>> {
        std::fs::read(path)
    }
}

/// Text that replaces files of `base`, so an editor's unsaved text is what
/// gets compiled. A path that does not exist in `base` is a file too, and the
/// directories above it are directories.
pub struct OverlayFs {
    /// By canonical path.
    files: FxHashMap<PathBuf, String>,
    base: Arc<dyn Vfs>,
}

impl OverlayFs {
    /// `files` are keyed by canonical path.
    pub fn new(files: FxHashMap<PathBuf, String>, base: Arc<dyn Vfs>) -> Self {
        Self { files, base }
    }

    fn overlaid(&self, path: &Path) -> Option<&String> {
        if self.files.is_empty() {
            return None;
        }
        self.files.get(path).or_else(|| self.files.get(&std::fs::canonicalize(path).ok()?))
    }
}

impl Vfs for OverlayFs {
    fn is_file(&self, path: &Path) -> bool {
        self.overlaid(path).is_some() || self.base.is_file(path)
    }

    fn is_dir(&self, path: &Path) -> bool {
        let holds = |file: &PathBuf| file != path && file.starts_with(path);
        self.files.keys().any(holds) || self.base.is_dir(path)
    }

    fn exists(&self, path: &Path) -> bool {
        self.overlaid(path).is_some() || self.is_dir(path) || self.base.exists(path)
    }

    fn read(&self, path: &Path) -> io::Result<Vec<u8>> {
        match self.overlaid(path) {
            Some(text) => Ok(text.clone().into_bytes()),
            None => self.base.read(path),
        }
    }

    fn mark_unreplayable(&self) {
        self.base.mark_unreplayable();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_overlay_replaces_and_adds_files() {
        let dir = std::env::temp_dir().join(format!("agc-overlay-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let dir = std::fs::canonicalize(&dir).unwrap();
        let on_disk = dir.join("disk.ag");
        std::fs::write(&on_disk, "disk").unwrap();
        let unsaved = dir.join("unsaved.ag");
        let files = FxHashMap::from_iter([
            (on_disk.clone(), "edited".to_string()),
            (unsaved.clone(), "new".to_string()),
        ]);
        let overlay = OverlayFs::new(files, Arc::new(DiskFs));
        assert_eq!(overlay.read_to_string(&on_disk).unwrap(), "edited");
        assert!(overlay.is_file(&unsaved) && !DiskFs.is_file(&unsaved));
        assert_eq!(overlay.read_to_string(&unsaved).unwrap(), "new");
        assert!(!overlay.exists(&dir.join("absent.ag")));
        // The directory of an unsaved file is one, even when the disk has none.
        let unsaved_dir = dir.join("gone");
        let files = FxHashMap::from_iter([(unsaved_dir.join("helper.ag"), String::new())]);
        let overlay = OverlayFs::new(files, Arc::new(DiskFs));
        assert!(overlay.is_dir(&unsaved_dir) && overlay.exists(&unsaved_dir));
        assert!(!overlay.is_dir(&unsaved_dir.join("helper.ag")) && overlay.is_dir(&dir));
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
