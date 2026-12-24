use parking_lot::Mutex;
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::path::{Path, PathBuf};
use std::time::SystemTime;

use crate::diagnostics::{Diagnostic, messages as msg};
use crate::lexer;
use crate::module_artifact::ModuleArtifact;
use crate::module_loader::{
    ModuleLoader, ResolvedSourceImportKind, import_path_to_string, validate_import_conflicts,
};
use crate::parser::ast;
use crate::parser::visit::{Visit, walk_expression, walk_statement};

/// Cache keyed by file path: (mtime_nanos, fully-parsed program).
pub type FileItemCache = HashMap<PathBuf, (u128, ast::Program)>;

/// The std module to import when the source names an enum or one of its constructors.
const CONSTRUCTOR_MODULES: [(&str, &[&str], &[&str]); 3] = [
    ("Optional", &["Some", "None", "Optional"], &["std", "optional"]),
    ("Result", &["Ok", "Err", "Result"], &["std", "result"]),
    ("Error", &["Err"], &["std", "error"]),
];

/// The std module each builtin macro expands into.
const MACRO_MODULES: [(&[&str], &[&str]); 5] = [
    (&["print", "println", "eprint", "eprintln", "fprint", "sprint", "format", "dbg"], &["std", "io"]),
    (&["hash"], &["std", "hash"]),
    // `__silver_assert_failed`.
    (&["assert"], &["std", "mem", "memory"]),
    // Also wanted by `#[serialize]` / `#[serialise]`.
    (&["json", "from_json"], &["std", "json"]),
    (&["vec"], &["std", "mem", "vec"]),
];

#[derive(Debug, Default)]
pub struct ImportLoweringResult {
    pub module_artifacts: Vec<ModuleArtifact>,
    pub module_dependencies: Vec<String>,
    pub transitive_module_deps: Vec<String>,
    pub source_files: Vec<PathBuf>,
    /// Problems a recovering hook skipped over.
    pub diagnostics: Vec<Diagnostic>,
}

pub const RUNTIME_ENTRY_MODULE: &str = "std.sys.entry";
pub const RUNTIME_ENTRY_API_MODULE: &str = "std.sys.entry_api";

/// Resolve the import used by a compilation unit. Non-root units receive the
/// runtime ABI declarations rather than a second copy of the entry storage.
pub fn effective_import_path(
    path: &[ast::Identifier],
    include_entry_import: bool,
) -> (String, Vec<ast::Identifier>) {
    let requested = import_path_to_string(path);
    if !include_entry_import && requested == RUNTIME_ENTRY_MODULE {
        let api = synthesized_path(&["std", "sys", "entry_api"]);
        return (RUNTIME_ENTRY_API_MODULE.to_string(), api);
    }
    (requested, path.to_vec())
}

pub struct FileImportResolverHook<'a> {
    loader: &'a ModuleLoader,
    seen_modules: HashSet<String>,
    seen_files: HashSet<PathBuf>,
    module_imports: Vec<(String, ModuleArtifact)>,
    file_cache: Option<&'a Mutex<FileItemCache>>,
    /// Whether the default `std.sys.entry` import (the `_start` entry point)
    /// is injected. Libraries emitted as modules have no entry point of
    /// their own and must not define the runtime; disable for --emit=module.
    include_entry_import: bool,
    /// Selective imports awaiting alias materialization after the traversal
    /// (module path string + the selected names). Captured BEFORE module
    /// dedup: a module already inlined transitively still needs its selected
    /// aliases bound for this import statement.
    pending_selections: Vec<(String, Vec<ast::ImportedName>)>,
    /// Skip an import that cannot be resolved or parsed instead of failing.
    recover: bool,
    diagnostics: Vec<Diagnostic>,
}

impl<'a> FileImportResolverHook<'a> {
    pub fn new(loader: &'a ModuleLoader) -> Self {
        Self {
            loader,
            seen_modules: HashSet::default(),
            seen_files: HashSet::default(),
            module_imports: Vec::new(),
            file_cache: None,
            include_entry_import: true,
            pending_selections: Vec::new(),
            recover: false,
            diagnostics: Vec::new(),
        }
    }

    pub fn with_cache(loader: &'a ModuleLoader, file_cache: &'a Mutex<FileItemCache>) -> Self {
        Self {
            file_cache: Some(file_cache),
            ..Self::new(loader)
        }
    }

    /// For tools: an import that cannot be resolved is skipped, one with syntax
    /// errors keeps what parses, and the result lists both problems.
    pub fn with_recovery(mut self, recover: bool) -> Self {
        self.recover = recover;
        self
    }

    /// Disable the automatic `std.sys.entry` import (used when emitting a
    /// library module, which has no entry point).
    pub fn with_entry_import(mut self, include: bool) -> Self {
        self.include_entry_import = include;
        self
    }

    pub fn lower_program_imports(
        mut self,
        program: &mut ast::Program,
        base_dir: Option<&Path>,
        root_source: Option<&Path>,
    ) -> Result<ImportLoweringResult, Vec<Diagnostic>> {
        if let Some(root) = root_source {
            let _ = self.mark_file_seen(root);
        }

        // Default import: every program gets `std.sys.entry`, which supplies
        // the `_start` entry point. Silver never links libc/crt0, so without
        // it no executable would have an entry symbol. `seen_modules` dedupes
        // this against an explicit `import std.sys.entry;` or `import std.sys;`.
        if self.include_entry_import {
            program.items.insert(0, synthesized_import(&["std", "sys", "entry"]));
        }

        let mut auto_modules: Vec<&[&str]> = Vec::new();

        // Auto-import: bare enum constructors (`Some`/`None` for Optional,
        // `Ok`/`Err` for Result) resolve via typeck's expected-type inference
        // but need the enum types registered. Inject the matching std module
        // when the source uses those bare names without an explicit import.
        for (enum_name, constructors, module) in CONSTRUCTOR_MODULES {
            if !defines_type(&program.items, enum_name) && uses_type_or_constructor(&program.items, constructors) {
                auto_modules.push(module);
            }
        }

        // Auto-import for builtin macros.
        for (macros, module) in MACRO_MODULES {
            let serializes = module == ["std", "json"] && uses_json_or_serialize(&program.items);
            if serializes || uses_macro(&program.items, macros) {
                auto_modules.push(module);
            }
        }

        for module_path in auto_modules {
            let module_key = module_path.join(".");
            if !self.seen_modules.contains(&module_key) {
                program.items.insert(0, synthesized_import(module_path));
            }
        }

        self.lower_program_recursive(program, base_dir)?;

        let mut post_auto_modules: Vec<&[&str]> = Vec::new();
        for (enum_name, _, module) in &CONSTRUCTOR_MODULES[..2] {
            let imports_use_it = self.module_imports.iter().any(|(_, artifact)| {
                artifact.exports.iter().any(|export| {
                    export.signature.contains(enum_name)
                        || export.fields.iter().any(|f| f.type_key.contains(enum_name))
                })
            });
            if imports_use_it
                && !defines_type(&program.items, enum_name)
                && !self.seen_modules.contains(&module.join("."))
            {
                post_auto_modules.push(module);
            }
        }

        for module_path in post_auto_modules {
            let module_key = module_path.join(".");
            if !self.seen_modules.contains(&module_key) {
                let import = synthesized_import(module_path);
                let lowered = self.lower_synthesized_import(import, base_dir)?;
                program.items.splice(0..0, lowered.items);
            }
        }
        self.close_transitive_deps(program, base_dir)?;
        // Record the importer's active cfg flags on each artifact so imported
        // generic templates fold `@cfg` before expanding module macros, and
        // bring the module's macros into the importing program before expansion.
        let cfg_set = self.cfg_set();
        let mut imported_macros = Vec::new();
        for (_, artifact) in &mut self.module_imports {
            artifact.active_cfg = cfg_set.clone();
            imported_macros.extend(
                artifact
                    .macro_items()
                    .map_err(|error| vec![Diagnostic::unlocated(error)])?,
            );
        }
        program.items.splice(0..0, imported_macros);
        apply_all_pending_selections(
            std::mem::take(&mut self.pending_selections),
            self.module_imports.as_mut_slice(),
            program,
        );
        validate_import_conflicts(
            self.module_imports
                .iter()
                .map(|(module_path, module)| (module_path.as_str(), module)),
        )
        .map_err(|error| vec![Diagnostic::unlocated(error)])?;
        let direct_deps: HashSet<String> = self
            .module_imports
            .iter()
            .map(|(module_path, _)| module_path.clone())
            .collect();
        let transitive: Vec<String> = self
            .seen_modules
            .iter()
            .filter(|p| !direct_deps.contains(p.as_str()))
            .cloned()
            .collect();

        let mut source_files: Vec<PathBuf> = self.seen_files.into_iter().collect();
        source_files.sort();
        Ok(ImportLoweringResult {
            module_dependencies: direct_deps.into_iter().collect(),
            transitive_module_deps: transitive,
            module_artifacts: self.module_imports.into_iter().map(|(_, m)| m).collect(),
            source_files,
            diagnostics: self.diagnostics,
        })
    }
    /// Close the dependency cone: every transitive dependency named by a
    /// collected artifact must itself be present, either as source (inlined
    /// items) or as an artifact (signatures). Without this, a unit that
    /// names a transitive struct (e.g. a field type from a dependency's
    /// dependency) misses its layout at codegen ("missing field metadata").
    /// Missing deps are fed back through normal import lowering as
    /// synthesized items, so inline-vs-artifact rules and dedup apply
    /// unchanged. Unresolvable names are skipped, preserving old behavior.
    fn close_transitive_deps(
        &mut self,
        program: &mut ast::Program,
        base_dir: Option<&Path>,
    ) -> Result<(), Vec<Diagnostic>> {
        let mut attempted: HashSet<String> = HashSet::default();
        loop {
            let mut missing: Vec<(Option<PathBuf>, String)> = Vec::new();
            for (_, artifact) in &self.module_imports {
                let base = Path::new(&artifact.source_path)
                    .parent()
                    .map(|p| p.to_path_buf())
                    .or_else(|| base_dir.map(|p| p.to_path_buf()));
                for dep in artifact
                    .transitive_deps
                    .iter()
                    .chain(artifact.module_deps.iter())
                {
                    if self.seen_modules.contains(dep) || attempted.contains(dep) {
                        continue;
                    }
                    if self.module_imports.iter().any(|(p, _)| p == dep) {
                        continue;
                    }
                    attempted.insert(dep.clone());
                    missing.push((base.clone(), dep.clone()));
                }
            }
            if missing.is_empty() {
                break;
            }
            for (base, dep_path) in missing {
                let import = synthesized_import(&dep_path.split('.').collect::<Vec<_>>());
                let lowered = self.lower_synthesized_import(import, base.as_deref())?;
                program.items.extend(lowered.items);
                program.comments.extend(lowered.comments);
            }
        }
        Ok(())
    }

    /// Lowers an import that no source spells, giving what it pulls in.
    fn lower_synthesized_import(
        &mut self,
        import: ast::Item,
        base_dir: Option<&Path>,
    ) -> Result<ast::Program, Vec<Diagnostic>> {
        let mut program = ast::Program {
            items: vec![import],
            attributes: Vec::new(),
            comments: Vec::new(),
            span: lexer::Span::default(),
        };
        self.lower_program_recursive(&mut program, base_dir)?;
        Ok(program)
    }

    /// The loader's cfg flags and those derived from its build settings.
    fn cfg_set(&self) -> crate::cfg::CfgSet {
        let mut cfg_set = crate::cfg::CfgSet::parse(&self.loader.cfg_flags);
        crate::cfg::add_derived_cfgs(
            &mut cfg_set,
            self.loader.opt_level.as_deref(),
            self.loader.target.as_deref(),
        );
        cfg_set
    }

    fn lower_program_recursive(
        &mut self,
        program: &mut ast::Program,
        base_dir: Option<&Path>,
    ) -> Result<(), Vec<Diagnostic>> {
        // Conditional compilation at global scope runs BEFORE imports resolve:
        // `if (@cfg(os.windows)) { import ... }` dead branches (and their
        // imports) never reach the resolver, enabling per-platform files.
        let cfg_set = self.cfg_set();
        let cfg_block_errors = crate::cfg::expand_cfg_blocks(program, &cfg_set);
        if !cfg_block_errors.is_empty() {
            return Err(cfg_diagnostics(cfg_block_errors));
        }
        let mut original_items = Vec::new();
        let mut lowered_program_attributes = std::mem::take(&mut program.attributes);

        // Malformed #[cfg] on imports is reported here (imports vanish after
        // lowering, so the post-lowering gate would never see them).
        let mut cfg_attr_errors: Vec<crate::cfg::CfgError> = Vec::new();
        for item in std::mem::take(&mut program.items) {
            let ast::Item {
                kind,
                span,
                visibility,
                attributes,
            } = item;

            // Gate imports BEFORE resolving: a cfg-rejected import must not
            // inline its file. Non-import items stay for the post-lowering
            // `gate_items` pass (which also handles impl methods).
            if let ast::ItemKind::Import(_) = &kind
                && let Some(keep) =
                    crate::cfg::eval_cfg_attrs(&attributes, &cfg_set, &mut cfg_attr_errors)
                && !keep
            {
                continue;
            }

            let ast::ItemKind::Import(import_item) = kind else {
                original_items.push(ast::Item {
                    kind,
                    span,
                    visibility,
                    attributes,
                });
                continue;
            };

            // A cached dependency object must not inline the executable entry
            // implementation: it owns private argc/argv/envp storage that its
            // own _start never initializes. Library/module builds get the ABI
            // declarations instead; the root build owns the implementation.
            let (module_path, effective_import_path) =
                effective_import_path(&import_item.path, self.include_entry_import);
            // Selective imports are recorded before the dedup check: a
            // module already inlined transitively still needs its selected
            // names aliased for THIS import statement.
            if let Some(selection) = &import_item.selection {
                self.pending_selections
                    .push((module_path.clone(), selection.clone()));
            }
            // Every module path is resolved at most once. A re-import — even
            // while the module is still being lowered further up the stack —
            // is a no-op: the merged program is a single symbol space, so the
            // in-progress module's items will already be included when its
            // own lowering completes.
            if !self.seen_modules.insert(module_path.clone()) {
                if crate::profiler::verbose() {
                    crate::profiler::skip_phase(&format!(
                        "import {module_path} (already imported)"
                    ));
                }
                continue;
            }

            let Some(resolved) = self
                .loader
                .find_source_import(&effective_import_path, base_dir)
            else {
                self.skip_or_fail(vec![unresolved_import(&import_item.path, &module_path)])?;
                continue;
            };
            match resolved.kind {
                ResolvedSourceImportKind::File => {
                    // Check on-disk module cache (templates, concurrency intrinsics, and mutual-import tests are source-inlined)
                    let is_inlined_module = crate::build_graph::is_inlined_source_module(&resolved.source_path);
                    if !is_inlined_module {
                        if let Some(cached) = self.loader.get_cached_module(&resolved.source_path) {
                            if let Ok(artifact) = ModuleArtifact::from_path(&cached.agm_path) {
                                if crate::profiler::verbose() {
                                    crate::profiler::skip_phase(&format!(
                                        "import {module_path} (cache hit: {})",
                                        cached.key.hash_hex
                                    ));
                                }
                                self.module_imports.push((resolved.module_path.clone(), artifact));
                                continue;
                            }
                        }
                    }

                    if !self.mark_file_seen(&resolved.source_path) {
                        if crate::profiler::verbose() {
                            crate::profiler::skip_phase(&format!(
                                "import {} (already imported)",
                                import_label(&resolved.source_path)
                            ));
                        }
                        continue;
                    }

                    let import_phase = format!("import {}", import_label(&resolved.source_path));
                    if crate::profiler::verbose() {
                        crate::profiler::begin_phase(&import_phase);
                    }

                    // Check file cache for pre-parsed program (mtime-based).
                    let cache_hit = self.file_cache.and_then(|cache| {
                        let mtime = mtime_nanos(&resolved.source_path);
                        let guard = cache.lock();
                        guard.get(&resolved.source_path).and_then(|(cm, prog)| {
                            if *cm == mtime {
                                Some(prog.clone())
                            } else {
                                None
                            }
                        })
                    });

                    let mut imported_program = match cache_hit {
                        Some(prog) => prog,
                        None => {
                            let (prog, errors) = parse_program_from_file(&resolved.source_path)?;
                            self.skip_or_fail(errors)?;
                            // Populate cache.
                            if let Some(cache) = &self.file_cache {
                                let mtime = mtime_nanos(&resolved.source_path);
                                cache
                                    .lock()
                                    .insert(resolved.source_path.clone(), (mtime, prog.clone()));
                            }
                            prog
                        }
                    };
                    self.lower_program_recursive(
                        &mut imported_program,
                        resolved.source_path.parent(),
                    )?;
                    lowered_program_attributes.extend(imported_program.attributes);
                    program.comments.extend(imported_program.comments);
                    original_items.extend(imported_program.items);
                    if crate::profiler::verbose() {
                        crate::profiler::end_phase(&import_phase);
                    }
                }
                ResolvedSourceImportKind::Module => {
                    let artifact = ModuleArtifact::from_path(&resolved.source_path)
                        .map_err(|error| vec![Diagnostic::unlocated(error)])?;
                    self.module_imports
                        .push((resolved.module_path.clone(), artifact));
                }
            }
        }
        if !cfg_attr_errors.is_empty() {
            return Err(cfg_diagnostics(cfg_attr_errors));
        }
        program.items = original_items;
        program.attributes = lowered_program_attributes;
        Ok(())
    }

    fn skip_or_fail(&mut self, errors: Vec<Diagnostic>) -> Result<(), Vec<Diagnostic>> {
        if self.recover || errors.is_empty() {
            // An editor can work without a standard library, so an implicit
            // import that is missing is not the file's mistake.
            self.diagnostics.extend(errors.into_iter().filter(|error| error.span.is_some()));
            return Ok(());
        }
        Err(errors)
    }

    fn mark_file_seen(&mut self, path: &Path) -> bool {
        let stable = std::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf());
        self.seen_files.insert(stable)
    }
}

/// The segments of a module path that the source does not spell.
fn synthesized_path(path: &[&str]) -> Vec<ast::Identifier> {
    let segment = |name: &&str| ast::Identifier { name: name.to_string(), span: lexer::Span::default() };
    path.iter().map(segment).collect()
}

/// An import of `path` that the source does not spell.
fn synthesized_import(path: &[&str]) -> ast::Item {
    ast::Item {
        kind: ast::ItemKind::Import(ast::ImportItem { path: synthesized_path(path), selection: None }),
        span: lexer::Span::default(),
        visibility: ast::Visibility::Private,
        attributes: Vec::new(),
    }
}

/// The modification time of `path` that keys `FileItemCache`, or 0.
fn mtime_nanos(path: &Path) -> u128 {
    std::fs::metadata(path)
        .and_then(|m| m.modified())
        .ok()
        .and_then(|t| t.duration_since(SystemTime::UNIX_EPOCH).ok())
        .map(|d| d.as_nanos())
        .unwrap_or(0)
}

fn cfg_diagnostics(errors: Vec<crate::cfg::CfgError>) -> Vec<Diagnostic> {
    errors
        .into_iter()
        .map(|error| Diagnostic::error(error.span, error.message))
        .collect()
}

/// An implicit import has no source location.
fn unresolved_import(path: &[ast::Identifier], module_path: &str) -> Diagnostic {
    let message = msg::unresolved_import(module_path);
    match (path.first(), path.last()) {
        (Some(first), Some(last)) if !first.span.is_synthetic() => {
            Diagnostic::error(first.span.extend_to(&last.span), message)
        }
        _ => Diagnostic::unlocated(message),
    }
}

/// The program of `path` and its syntax errors. With errors, the program holds
/// what a recovering parse could read.
fn parse_program_from_file(
    path: &Path,
) -> Result<(ast::Program, Vec<Diagnostic>), Vec<Diagnostic>> {
    let label = import_label(path);
    let verbose = crate::profiler::verbose();
    if verbose {
        crate::profiler::begin_phase(&format!("read {label}"));
    }
    let src = crate::build_record::read_to_string(path)
        .map_err(|e| {
            vec![Diagnostic::unlocated(format!("failed to read {}: {e}", path.display()))]
        })?;
    if verbose {
        crate::profiler::end_phase(&format!("read {label}"));
    }
    // Register the imported file so its diagnostic spans resolve to this file.
    let file_id = crate::lexer::register_source(&path.display().to_string(), &src);
    if verbose {
        crate::profiler::begin_phase(&format!("parse {label}"));
    }
    let (mut program, errors) = match crate::parser::parse_source(&src, file_id) {
        Ok(program) => (program, Vec::new()),
        Err(errors) => (crate::parser::parse_recovering(&src, file_id), errors),
    };
    program.items.retain(|item| !crate::attributes::is_test_function(&item.attributes));
    if verbose {
        crate::profiler::end_phase(&format!("parse {label}"));
    }
    Ok((program, errors))
}

/// Apply a selective import's aliases to a module ARTIFACT: for each
/// `name as alias` selection, duplicate the matching export under the local
/// name with `link_name` pinned to the real symbol — a pure compile-time
/// rename (calls through the alias jump straight to the original symbol).
/// Selections never REMOVE exports (non-restrictive semantics); an alias
/// naming an unknown export warns and is skipped.
fn apply_selection_to_artifact(
    artifact: &mut ModuleArtifact,
    selection: &mut [ast::ImportedName],
) {
    for selected in selection.iter_mut() {
        if selected.local_name.name == selected.name.name {
            continue;
        }
        // Already materialized on a previous pass — don't duplicate.
        if artifact
            .exports
            .iter()
            .any(|e| e.name == selected.local_name.name)
        {
            continue;
        }
        match artifact.exports.iter().find(|e| e.name == selected.name.name) {
            Some(source_export) => {
                let mut clone = source_export.clone();
                clone.name = selected.local_name.name.clone();
                clone.link_name = Some(
                    source_export
                        .link_name
                        .clone()
                        .unwrap_or_else(|| source_export.name.clone()),
                );
                artifact.exports.push(clone);
                // Done via the artifact; no body clone needed.
                selected.local_name = selected.name.clone();
            }
            None => {
                crate::build_record::emit_diagnostic(format!(
                    "agc: warning: selective import alias '{}' names no export '{}'; ignored",
                    selected.local_name.name, selected.name.name
                ));
            }
        }
    }
}

/// Materialize `name as alias` selections for SOURCE-inlined modules: the
/// merged program is a single symbol space, so an aliased function or type
/// alias is cloned under its local name (a distinct symbol; unused clones
/// cost only dead code). Selections without an alias need no clone; non-restrictive
/// semantics keep everything else reachable.
fn build_item_aliases(
    selection: &[ast::ImportedName],
    program_items: &[ast::Item],
) -> Vec<ast::Item> {
    let mut aliases = Vec::new();
    for selected in selection {
        if selected.local_name.name == selected.name.name {
            continue;
        }
        for item in program_items {
            let mut kind = item.kind.clone();
            let name = match &mut kind {
                ast::ItemKind::Function(func) => &mut func.name,
                ast::ItemKind::TypeAlias(alias) => &mut alias.name,
                _ => continue,
            };
            if name.name == selected.name.name {
                *name = selected.local_name.clone();
                aliases.push(ast::Item { kind, ..item.clone() });
            }
        }
    }
    aliases
}

/// Run every captured selective import through both alias routes once the
/// full traversal has finished: artifacts get aliased export duplicates,
/// source-inlined modules get renamed function clones. Must run at the
/// OUTERMOST lowering level only, when all transitive inlines and artifact
/// pushes have landed.
fn apply_all_pending_selections(
    pending: Vec<(String, Vec<ast::ImportedName>)>,
    module_imports: &mut [(String, ModuleArtifact)],
    program: &mut ast::Program,
) {
    let mut pending = pending;
    for (module_path, selection) in pending.iter_mut() {
        if let Some((_, artifact)) = module_imports
            .iter_mut()
            .find(|(p, _)| p == module_path)
        {
            apply_selection_to_artifact(artifact, selection);
            // Selections materialized through the artifact are done; the
            // rest fall through to the source route.
            selection.retain(|sel| sel.local_name.name == sel.name.name);
        }
    }
    pending.retain(|(_module_path, selection)| !selection.is_empty());
    for (_module_path, selection) in pending {
        let aliases = build_item_aliases(&selection, &program.items);
        program.items.extend(aliases);
    }
}

/// Convert an imported file path to its Silver module form, e.g.
/// `/…/std/io/scanner.ag` -> `std.io.scanner`. Falls back to the last two
/// path components for non-std files.
fn import_label(path: &Path) -> String {
    let s = path.display().to_string();
    let comps: Vec<&str> = s.split('/').collect();
    let start = comps
        .iter()
        .position(|c| *c == "std")
        .unwrap_or_else(|| comps.len().saturating_sub(2));
    let mut parts: Vec<&str> = comps[start..].to_vec();
    if let Some(last) = parts.last_mut() {
        *last = last.strip_suffix(".ag").unwrap_or(last);
    }
    parts.join(".")
}

fn defines_type(items: &[ast::Item], name: &str) -> bool {
    items.iter().any(|item| match &item.kind {
        ast::ItemKind::Struct(s) => s.name.name == name,
        ast::ItemKind::Enum(e) => e.name.name == name,
        ast::ItemKind::TypeAlias(t) => t.name.name == name,
        _ => false,
    })
}

/// True when any item in `items` uses a bare identifier or type named in `names`
/// in an expression or type position. Used to decide whether to auto-inject
/// `std.optional` / `std.result` / `std.error`.
fn uses_type_or_constructor(items: &[ast::Item], names: &[&str]) -> bool {
    let mut scan = Scan::new(
        |names, expression| match expression {
            // Bare `None` / `Err`, and the callee of a bare `Some(...)` / `Ok(...)`.
            ast::ExpressionKind::Identifier(ident) => names.contains(&ident.name.as_str()),
            ast::ExpressionKind::MethodCall { method, .. } => {
                names.contains(&"Optional") && matches!(method.name.as_str(), "is_some" | "is_none")
            }
            _ => false,
        },
        names,
        true,
    );
    for item in items {
        match &item.kind {
            ast::ItemKind::Struct(s) => s.fields.iter().for_each(|field| scan.type_name(&field.field_type)),
            ast::ItemKind::GlobalVariable(global) => scan.type_name(&global.var_type),
            ast::ItemKind::Impl(implementation) => scan.type_name(&implementation.self_type),
            _ => {}
        }
        for (parameters, return_type, body) in functions(item) {
            parameters.iter().for_each(|p| scan.type_name(&p.param_type));
            return_type.into_iter().for_each(|ty| scan.type_name(ty));
            scan.block(body);
        }
        if let ast::ItemKind::Macro(definition) = &item.kind {
            scan.block(&definition.body);
        }
    }
    scan.found
}

/// The signatures and bodies of the free function or methods that `item` defines.
fn functions(item: &ast::Item) -> impl Iterator<Item = (&[ast::Parameter], Option<&ast::Type>, &ast::Block)> {
    let (free, members) = match &item.kind {
        ast::ItemKind::Function(f) => (Some((&f.parameters[..], f.return_type.as_ref(), &f.body)), &[][..]),
        ast::ItemKind::Impl(implementation) => (None, &implementation.items[..]),
        _ => (None, &[][..]),
    };
    free.into_iter().chain(members.iter().filter_map(|member| match member {
        ast::ImplItemKind::Function(f) => Some((&f.parameters[..], f.return_type.as_ref(), &f.body)),
        _ => None,
    }))
}

/// A search for an expression or type that pulls in a std module. It looks at
/// the positions listed here only: not types inside expressions, `for`
/// initializers and increments, match guards, `asm` or enum variant payloads.
struct Scan<'n> {
    names: &'n [&'n str],
    /// Whether a type annotation counts, not only what `hit` accepts.
    types: bool,
    hit: fn(&[&str], &ast::ExpressionKind) -> bool,
    found: bool,
}

impl<'n> Scan<'n> {
    fn new(hit: fn(&[&str], &ast::ExpressionKind) -> bool, names: &'n [&'n str], types: bool) -> Self {
        Self { names, types, hit, found: false }
    }

    fn type_name(&mut self, ty: &ast::Type) {
        match ty.kind.as_ref() {
            ast::TypeKind::Named(named) => {
                self.found |= named.path.iter().any(|id| self.names.contains(&id.name.as_str()));
                named.generics.iter().flatten().for_each(|ty| self.type_name(ty));
            }
            ast::TypeKind::Reference(reference) => self.type_name(&reference.inner),
            ast::TypeKind::Pointer(pointer) => self.type_name(&pointer.inner),
            ast::TypeKind::Slice(slice) => self.type_name(&slice.element_type),
            ast::TypeKind::Array(array) => self.type_name(&array.element_type),
            ast::TypeKind::Optional(inner) => self.type_name(inner),
            _ => {}
        }
    }
}

impl<'a> Visit<'a> for Scan<'_> {
    fn statement(&mut self, statement: &'a ast::Statement) {
        if let ast::StatementKind::Defer(inner) = &statement.kind
            && !matches!(inner.kind, ast::StatementKind::Expression(_) | ast::StatementKind::Block(_))
        {
            return;
        }
        if let ast::StatementKind::Let(binding) = &statement.kind
            && self.types
        {
            binding.type_annotation.iter().for_each(|ty| self.type_name(ty));
        }
        walk_statement(self, statement);
    }

    fn expression(&mut self, expression: &'a ast::Expression) {
        if self.found || (self.hit)(self.names, expression.kind.as_ref()) {
            self.found = true;
            return;
        }
        match expression.kind.as_ref() {
            ast::ExpressionKind::Cast { expression, .. } => self.expression(expression),
            ast::ExpressionKind::Lambda { body, .. } => self.block(body),
            ast::ExpressionKind::For { condition, body, .. } => {
                self.expression(condition);
                self.block(body);
            }
            ast::ExpressionKind::Match { expression, arms } => {
                self.expression(expression);
                arms.iter().for_each(|arm| self.expression(&arm.body));
            }
            ast::ExpressionKind::MacroCall { args, .. } => {
                for argument in args {
                    if let ast::MacroArg::Expression(value) = argument {
                        self.expression(value);
                    }
                }
            }
            ast::ExpressionKind::Asm { .. } | ast::ExpressionKind::EnumVariant { .. } => {}
            _ => walk_expression(self, expression),
        }
    }

    fn ty(&mut self, _: &'a ast::Type) {}
}

fn uses_json_or_serialize(items: &[ast::Item]) -> bool {
    items.iter().any(|item| {
        item.attributes
            .iter()
            .any(|attr| attr.name.name == "serialize" || attr.name.name == "serialise")
    })
}

fn uses_macro(items: &[ast::Item], macro_names: &[&str]) -> bool {
    let mut scan = Scan::new(
        |names, expression| {
            matches!(expression, ast::ExpressionKind::MacroCall { name, .. } if names.contains(&name.name.as_str()))
        },
        macro_names,
        false,
    );
    for item in items {
        for (_, _, body) in functions(item) {
            scan.block(body);
        }
        if let ast::ItemKind::Macro(definition) = &item.kind {
            scan.block(&definition.body);
        }
    }
    scan.found
}

#[cfg(test)]
mod tests {
    use super::*;

    fn items(source: &str) -> Vec<ast::Item> {
        crate::parser::parse_source(source, 1).expect("probe should parse").items
    }

    #[test]
    fn a_type_named_like_a_builtin_macro_is_not_a_use_of_it() {
        let local = items("struct vec { i64 n; }\ni64 f(vec v) { vec w = v; return @size(vec) + w.n; }");
        assert!(!uses_macro(&local, &["vec"]));
        assert!(uses_macro(&items("void f() { let v = @vec(1); }"), &["vec"]));
    }

    #[test]
    fn a_type_annotation_uses_its_type() {
        for source in [
            "void f() { Vec<Optional<i64>>* v; }",
            "struct S { &Optional<i64> field; }",
            "void f() { let v = None; }",
        ] {
            assert!(uses_type_or_constructor(&items(source), &["Optional", "None"]), "{source}");
        }
        assert!(!uses_type_or_constructor(&items("void f() { i64 n = 1; }"), &["Optional", "None"]));
    }
}
