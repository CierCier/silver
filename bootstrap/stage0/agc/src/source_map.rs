//! The source files of one compilation unit and the ids that tell its spans
//! apart. Each unit owns its [`SourceMap`], so analyzing a unit twice gives
//! the same file ids, expansion ids and generated names, and a unit's spans
//! can be resolved on any thread that holds the map.

use std::sync::Arc;
use std::sync::atomic::{AtomicUsize, Ordering};

use parking_lot::RwLock;

use crate::lexer::Span;

/// A registered source file: path + full text, indexed by file id.
#[derive(Debug, Clone)]
pub struct SourceFile {
    pub path: String,
    pub text: String,
    /// The file that generated this synthetic source, if any.
    pub owner: Option<u32>,
}

/// The unit's source files by id. Id 0 is reserved for synthetic spans, so
/// file `n` is at index `n - 1`.
#[derive(Debug, Default)]
pub struct SourceMap {
    files: RwLock<Vec<Arc<SourceFile>>>,
    expansions: ExpansionTable,
}

impl SourceMap {
    pub fn new() -> Self {
        Self::default()
    }

    /// Registers a source file's path and text, returning its file id.
    /// Registering the same path again returns the existing id.
    pub fn register(&self, path: &str, text: &str) -> u32 {
        self.register_unless(path, text, None, |file| file.owner.is_none() && file.path == path)
    }

    /// Registers a source fragment (such as a macro or generic template
    /// parsed from a module artifact). Deduplicates by both `path` and `text`,
    /// so separate fragments from the same file keep their own spans and text.
    pub fn register_fragment(&self, path: &str, text: &str) -> u32 {
        self.register_unless(path, text, None, |file| {
            file.owner.is_none() && file.path == path && file.text == text
        })
    }

    /// Registers generated source owned by `owner` (such as a synthesized
    /// `impl` for a type declared in `owner`). It keeps its own text and spans
    /// while module export and ownership checks still see `owner`.
    pub fn register_derived(&self, owner: u32, path: &str, text: &str) -> u32 {
        let owner = Some(owner).filter(|&id| id != 0);
        self.register_unless(path, text, owner, |file| {
            file.owner == owner && file.path == path && file.text == text
        })
    }

    fn register_unless(
        &self,
        path: &str,
        text: &str,
        owner: Option<u32>,
        known: impl Fn(&SourceFile) -> bool,
    ) -> u32 {
        let mut files = self.files.write();
        if let Some(index) = files.iter().position(|file| known(file)) {
            return index as u32 + 1;
        }
        files.push(Arc::new(SourceFile { path: path.to_string(), text: text.to_string(), owner }));
        files.len() as u32
    }

    /// The registered file with id `file`; none for 0 or an unknown id.
    pub fn file(&self, file: u32) -> Option<Arc<SourceFile>> {
        let index = (file as usize).checked_sub(1)?;
        self.files.read().get(index).cloned()
    }

    /// The path of `file`, if it is registered.
    pub fn path(&self, file: u32) -> Option<String> {
        self.file(file).map(|source| source.path.clone())
    }

    /// Whether `file` is `owner` or generated source derived from `owner`.
    pub fn belongs_to(&self, file: u32, owner: u32) -> bool {
        file == owner || self.file(file).and_then(|source| source.owner) == Some(owner)
    }

    /// Unregistered spans have no source boundary. Generated code belongs to
    /// its source.
    pub fn outside_file(&self, declaration: u32, usage: u32) -> bool {
        declaration != 0 && usage != 0 && !self.belongs_to(usage, declaration)
    }

    /// The registered source text covered by `span`, if any.
    pub fn slice(&self, span: Span) -> Option<String> {
        self.file(span.file)?.text.get(span.start..span.end).map(str::to_string)
    }

    /// The unit's allocator of expansion ids and generated names.
    pub fn expansions(&self) -> &ExpansionTable {
        &self.expansions
    }
}

/// Hands out the ids that passes generate in a unit: the expansion id of
/// each macro copy, the offsets of synthetic spans, and the numbers of
/// generated bindings. Every id comes from the unit, so a unit analyzed
/// again gets the same ones.
#[derive(Debug)]
pub struct ExpansionTable {
    macro_expansions: AtomicUsize,
    synthetic_spans: AtomicUsize,
    bindings: AtomicUsize,
}

impl Default for ExpansionTable {
    fn default() -> Self {
        Self {
            macro_expansions: AtomicUsize::new(1),
            synthetic_spans: AtomicUsize::new(1),
            bindings: AtomicUsize::new(1),
        }
    }
}

impl ExpansionTable {
    /// The next macro expansion. Expansion 0 is the source as written.
    pub fn next_macro_expansion(&self) -> usize {
        self.macro_expansions.fetch_add(1, Ordering::Relaxed)
    }

    /// The start of a fresh synthetic span `start..start + 1`, which no other
    /// synthetic span of the unit overlaps.
    pub fn next_synthetic_offset(&self) -> usize {
        self.synthetic_spans.fetch_add(2, Ordering::Relaxed)
    }

    /// A number for a generated local binding, unique in the unit.
    pub fn next_binding(&self) -> usize {
        self.bindings.fetch_add(1, Ordering::Relaxed)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ids_follow_registration_and_derived_files_belong_to_their_owner() {
        let sources = SourceMap::new();
        let main = sources.register("main.ag", "i32 main() { return 0; }");
        assert_eq!(main, 1);
        assert_eq!(sources.register("main.ag", "other text"), main);
        let fragment = sources.register_fragment("main.ag", "fragment");
        assert_ne!(fragment, main);
        assert_eq!(sources.register_fragment("main.ag", "fragment"), fragment);
        let derived = sources.register_derived(main, "<generated>", "impl");
        assert!(sources.belongs_to(derived, main));
        assert!(!sources.outside_file(main, derived));
        assert!(sources.outside_file(main, fragment));
        assert!(!sources.outside_file(0, fragment));
        let span = Span { file: main, start: 4, end: 8, ..Span::default() };
        assert_eq!(sources.slice(span).as_deref(), Some("main"));
        assert!(sources.file(0).is_none() && sources.file(99).is_none());
    }

    #[test]
    fn each_map_counts_its_own_expansions() {
        let (first, second) = (SourceMap::new(), SourceMap::new());
        assert_eq!(first.expansions().next_macro_expansion(), 1);
        assert_eq!(first.expansions().next_macro_expansion(), 2);
        assert_eq!(second.expansions().next_macro_expansion(), 1);
        assert_eq!(first.expansions().next_synthetic_offset(), 1);
        assert_eq!(first.expansions().next_synthetic_offset(), 3);
    }
}
