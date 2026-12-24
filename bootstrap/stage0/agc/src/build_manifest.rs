//! Whole-build manifests: the result of one cached `exe`/`obj` build, stored
//! under a key of the compiler identity, the build options and the import
//! search configuration.
//!
//! A manifest lists every filesystem fact the frontend observed (file
//! contents, and the existence of every path import resolution probed), the
//! cache keys of the root objects, the link inputs and the warnings the build
//! printed. When every fact still holds, a later build with the same key
//! reaches the same frontend result, so it replays the warnings and links the
//! cached objects without parsing anything.

use std::path::PathBuf;

use serde::{Deserialize, Serialize};

use crate::build_record::InputFact;
use crate::cache_store::{CacheKey, CacheStore};

const MAGIC: &[u8] = b"agc-build-manifest-2\n";

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct BuildManifest {
    pub inputs: Vec<(PathBuf, InputFact)>,
    /// Object cache keys of the build inputs, in input order.
    pub root_objects: Vec<String>,
    pub dependency_artifacts: Vec<PathBuf>,
    pub native_libs: Vec<String>,
    pub lib_dirs: Vec<PathBuf>,
    /// Non-fatal diagnostics in print order.
    pub diagnostics: Vec<String>,
}

/// A manifest whose facts were verified against the filesystem.
pub struct ReusedBuild {
    pub manifest: BuildManifest,
    /// Cached root objects in link order: the objects of each input, in
    /// input order.
    pub root_objects: Vec<Vec<u8>>,
}

impl BuildManifest {
    /// Loads the manifest stored under `key` if the build it describes is
    /// still current: every input fact holds and `read_root` finds the
    /// objects of every root key. The caller supplies `read_root` because the
    /// emit kind decides how a root's objects are cached.
    pub fn load_current(
        store: &CacheStore,
        key: &CacheKey,
        read_root: impl Fn(&CacheKey) -> Option<Vec<Vec<u8>>>,
    ) -> Option<ReusedBuild> {
        let manifest = Self::decode(&store.get_manifest(key)?)?;
        if !manifest
            .inputs
            .iter()
            .all(|(path, fact)| fact.still_holds(path))
        {
            return None;
        }
        let mut root_objects = Vec::new();
        for hash in &manifest.root_objects {
            root_objects.extend(read_root(&CacheKey::new("root", hash.clone()))?);
        }
        Some(ReusedBuild {
            manifest,
            root_objects,
        })
    }

    /// `None` when a path is not UTF-8; such builds are not recorded.
    pub fn encode(&self) -> Option<Vec<u8>> {
        let mut out = MAGIC.to_vec();
        serde_json::to_writer(&mut out, self).ok()?;
        Some(out)
    }

    pub fn decode(bytes: &[u8]) -> Option<Self> {
        serde_json::from_slice(bytes.strip_prefix(MAGIC)?).ok()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::Path;

    fn sample(dir: &Path) -> BuildManifest {
        BuildManifest {
            inputs: vec![
                (dir.join("main.ag"), InputFact::File),
                (dir.join("absent.ag"), InputFact::Missing),
                (dir.to_path_buf(), InputFact::Directory),
            ],
            root_objects: vec!["ab".repeat(32)],
            dependency_artifacts: vec![dir.join("dep.o")],
            native_libs: vec!["m".to_string()],
            lib_dirs: vec![dir.join("lib")],
            diagnostics: vec!["warn: x".to_string()],
        }
    }

    #[test]
    fn manifest_round_trips_and_rejects_truncation() {
        let mut manifest = sample(Path::new("/src"));
        manifest.inputs[0].1 = InputFact::Content([7; 32]);
        let bytes = manifest.encode().unwrap();
        assert_eq!(BuildManifest::decode(&bytes), Some(manifest));
        assert_eq!(BuildManifest::decode(&bytes[..bytes.len() - 1]), None);
        let mut trailing = bytes.clone();
        trailing.push(0);
        assert_eq!(BuildManifest::decode(&trailing), None);
    }

    #[test]
    fn verification_tracks_content_and_existence() {
        let dir = std::env::temp_dir().join(format!("agc-manifest-test-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        let source = dir.join("main.ag");
        std::fs::write(&source, "i32 main() { return 0; }").unwrap();

        let content = InputFact::Content(crate::cache_store::Sha256::digest(
            b"i32 main() { return 0; }",
        ));
        assert!(content.still_holds(&source));
        std::fs::write(&source, "i32 main() { return 1; }").unwrap();
        assert!(!content.still_holds(&source));

        let shadow = dir.join("shadow.ag");
        assert!(InputFact::Missing.still_holds(&shadow));
        std::fs::write(&shadow, "").unwrap();
        assert!(!InputFact::Missing.still_holds(&shadow));
        assert!(InputFact::Directory.still_holds(&dir));

        std::fs::remove_dir_all(&dir).unwrap();
    }
}
