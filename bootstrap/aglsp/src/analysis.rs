//! Runs the compiler's frontend on one file and keeps what the server needs.

use std::path::{Path, PathBuf};

use agc::diagnostics::Severity;
use agc::frontend::{self, FrontendOptions, Placement, Tooling, UnsafeScope};
use agc::module_loader::ModuleLoader;
use agc::semantic::linter::WarningConfig;
use agc::types::Type;
use rustc_hash::FxHashMap;

use crate::text::Bytes;

/// The checker recurses with the nesting of the source, so it gets a stack of
/// its own rather than a worker's.
const STACK_BYTES: usize = 256 << 20;

/// A byte range in a named file.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Location {
    pub path: PathBuf,
    pub span: Bytes,
}

#[derive(Debug, Clone)]
pub struct Problem {
    pub location: Location,
    pub message: String,
    pub is_warning: bool,
    pub note: Option<(Location, String)>,
}

#[derive(Debug, Default)]
pub struct Analysis {
    /// Every file the program was built from, the analyzed one included.
    pub files: Vec<PathBuf>,
    pub problems: Vec<Problem>,
    /// The type of each expression.
    pub types: FxHashMap<Bytes, Type>,
    /// The declaration name each call selects.
    pub callees: FxHashMap<Bytes, Location>,
    /// The analyzed file's blocks with inferred unsafe operations.
    pub unsafe_scopes: Vec<UnsafeScope>,
    /// Memory layout by the name of the struct or field.
    pub placements: FxHashMap<Location, Placement>,
}

/// Analyzes `path` with `overlay` in place of the files on disk. A compiler
/// panic leaves the server running and the file without facts.
pub fn run(
    path: &Path,
    text: &str,
    overlay: FxHashMap<PathBuf, String>,
    loader: impl FnOnce() -> ModuleLoader + Send,
    links: &FxHashMap<PathBuf, PathBuf>,
    tooling: Tooling,
) -> Analysis {
    std::thread::scope(|scope| {
        std::thread::Builder::new()
            .name("analysis".to_string())
            .stack_size(STACK_BYTES)
            .spawn_scoped(scope, || {
                agc::build_record::set_overlay(overlay);
                analyze(path, text, &loader(), links, tooling)
            })
            .ok()
            .and_then(|thread| thread.join().ok())
            .unwrap_or_default()
    })
}

fn analyze(
    path: &Path,
    text: &str,
    loader: &ModuleLoader,
    links: &FxHashMap<PathBuf, PathBuf>,
    tooling: Tooling,
) -> Analysis {
    let unit = frontend::analyze(
        path,
        text,
        loader,
        &FrontendOptions {
            entry_import: true,
            module: false,
            test_harness: false,
            warnings: WarningConfig::default(),
            tooling: Some(tooling),
        },
    );
    // The compiler follows links, so its paths are led back to them.
    let known = |path: &Path| {
        let path = canonical(path);
        links.get(&path).cloned().unwrap_or(path)
    };
    // Source ids belong to this thread, so they are resolved here.
    let mut paths: FxHashMap<u32, Option<PathBuf>> = FxHashMap::default();
    let mut location = |file: u32, span: Bytes| {
        let path = paths.entry(file).or_insert_with(|| {
            agc::lexer::source_file(file).map(|source| known(Path::new(&source.path)))
        });
        path.clone().map(|path| Location { path, span })
    };
    let own = canonical(path);
    let problems = unit
        .diagnostics
        .iter()
        .map(|diagnostic| Problem {
            location: diagnostic
                .span
                .and_then(|span| location(span.file, (span.start, span.end)))
                .unwrap_or_else(|| Location { path: own.clone(), span: (0, 0) }),
            message: agc::diagnostics::readable(&diagnostic.message).into_owned(),
            is_warning: diagnostic.severity == Severity::Warning,
            note: diagnostic.note.as_ref().and_then(|(span, note)| {
                Some((location(span.file, (span.start, span.end))?, note.clone()))
            }),
        })
        .collect();
    let callees = unit
        .facts
        .callees
        .iter()
        .filter_map(|(call, (file, start, end))| Some((*call, location(*file, (*start, *end))?)))
        .collect();
    let placements = unit
        .facts
        .placements
        .iter()
        .filter_map(|((file, start, end), placement)| {
            Some((location(*file, (*start, *end))?, *placement))
        })
        .collect();
    let mut files: Vec<PathBuf> = unit.source_files.iter().map(|file| known(file)).collect();
    if !files.contains(&own) {
        files.push(own);
    }
    Analysis {
        files,
        problems,
        types: unit.facts.expression_types,
        callees,
        unsafe_scopes: unit.facts.unsafe_scopes,
        placements,
    }
}

/// The path with its directory resolved. The file itself may not exist yet,
/// and a link to a file is a module of its own name.
pub fn canonical(path: &Path) -> PathBuf {
    let (Some(parent), Some(name)) = (path.parent(), path.file_name()) else {
        return path.to_path_buf();
    };
    std::fs::canonicalize(parent).map_or_else(|_| path.to_path_buf(), |parent| parent.join(name))
}
