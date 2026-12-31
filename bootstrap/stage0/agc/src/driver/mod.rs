//! The compiler driver: resolves the command line to a [`CompilePlan`] and runs
//! the pipeline (frontend, tree shaking, codegen, link) for each input. The
//! linker lives in `crate::link`. Nothing here ends the process: [`run`]
//! returns the exit status, and the `agc` binary exits with it.

mod cli;
mod plan;
mod target;
mod test_runner;

use std::env;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::{SystemTime, UNIX_EPOCH};

pub use cli::Cli;
use cli::EmitKind;
pub(crate) use plan::CompilePlan;

use crate::build_graph::{BuildCounts, DependencyGraph};
use crate::build_manifest::BuildManifest;
use crate::build_record::RecordingFs;
use crate::cache_store::{CacheKey, CacheStore};
use crate::codegen::llvm_ir::{CodegenOptions, LlvmIrGenerator};
use crate::diagnostics::Diagnostic;
use crate::frontend::Frontend;
use crate::link::{LinkRequest, link_exe, link_shared_module};
use crate::module_artifact::{ModuleArtifact, ModuleCodeArtifacts, module_name_from_path};
use crate::module_loader::{ImportRoots, ModuleLoader};
use crate::package;
use crate::source_map::SourceMap;
use crate::target::TargetSpec;
use crate::unit::{self, ModuleUnit};
use crate::vfs::{DiskFs, Vfs};
use crate::{codegen, diagnostics, frontend, lexer, parser, profiler};
use inkwell::targets::FileType;
use owo_colors::OwoColorize;

/// Why a driver run failed. The exit status of a failed run is 2.
#[derive(Debug)]
pub enum DriverError {
    /// The problems were printed as they were found, such as the
    /// diagnostics of a unit.
    Reported,
    /// A problem without a source location, not printed yet.
    Message(String),
}

impl DriverError {
    /// Prints what was not printed yet.
    pub fn report(&self) {
        if let Self::Message(message) = self {
            report(message);
        }
    }
}

impl std::fmt::Display for DriverError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Reported => f.write_str("the build failed"),
            Self::Message(message) => f.write_str(message),
        }
    }
}

impl From<String> for DriverError {
    fn from(message: String) -> Self {
        Self::Message(message)
    }
}

impl From<&str> for DriverError {
    fn from(message: &str) -> Self {
        Self::Message(message.to_string())
    }
}

type Result<T, E = DriverError> = std::result::Result<T, E>;

/// Read an input source file, hinting when the path looks like a mistyped command.
fn read_input_source(input: &Path, vfs: &dyn Vfs) -> Result<String> {
    vfs.read_to_string(input).map_err(|e| {
        report(format_args!("failed to read {}: {e}", input.display()));
        let looks_like_command =
            input.extension().is_none() && input.components().count() == 1 && !input.exists();
        if looks_like_command {
            eprintln!(
                "agc: hint: '{}' is not a known command and no such file exists; see `agc --help`",
                input.display()
            );
        }
        DriverError::Reported
    })
}

/// The build cache that the plan names.
fn open_cache(plan: &CompilePlan) -> std::io::Result<CacheStore> {
    match &plan.cli.cache_dir {
        Some(dir) => CacheStore::with_dir(dir.clone()),
        None => CacheStore::new(),
    }
}

fn build_module_loader(plan: &CompilePlan, vfs: Arc<dyn Vfs>) -> ModuleLoader {
    let mut loader = ModuleLoader::new();
    loader.vfs = vfs;
    loader.no_cache = plan.cli.no_cache;
    loader.build = plan.fingerprint();

    if !plan.cli.no_cache {
        match open_cache(plan) {
            Ok(store) => {
                loader.add_search_dir(store.agm_dir());
                loader.cache_store = Some(Arc::new(store));
            }
            Err(e) => {
                let dir = plan.cli.cache_dir.clone().unwrap_or_else(CacheStore::default_cache_dir);
                eprintln!(
                    "agc: warning: failed to initialize build cache at {} ({e}); continuing without cache",
                    dir.display()
                );
            }
        }
    }
    // Every package gets its own artifact directory so prebuilt dependency
    // modules remain consumable.
    loader.add_import_roots(&ImportRoots {
        dirs: std::slice::from_ref(&plan.package_root),
        package_roots: &plan.package_roots,
        include_dirs: &plan.cli.include_dirs,
        package_imports: &plan.package_imports,
        sysroot: plan.cli.sysroot.as_deref(),
    });
    loader
}

fn module_path_from_source_path(plan: &CompilePlan, input: &Path) -> String {
    let path = input.strip_prefix(&plan.package_root).unwrap_or(input);
    let without_ext = path.with_extension("");
    without_ext
        .components()
        .filter_map(|component| component.as_os_str().to_str())
        .collect::<Vec<_>>()
        .join(".")
}

fn module_binary_output_path(manifest_path: &Path, shared: bool, target: &TargetSpec) -> PathBuf {
    let ext = if shared { target.shared_library_extension() } else { target.object_extension() };
    manifest_path.with_extension(ext)
}

/// Extension of an executable's object files in the temp dir. The LLVM wasm
/// backend emits wasm object files; the .wasm extension lets wasm-ld classify
/// them. COFF links take `.o` names too.
fn exe_object_extension(target: &TargetSpec) -> &'static str {
    if target.is_wasm() { "o.wasm" } else { "o" }
}

/// Reports an error that has no source location.
fn report(error: impl std::fmt::Display) {
    eprintln!("agc: {}: {error}", "error".red().bold());
}

/// Reports an error at `span`.
fn report_at(sources: &SourceMap, span: lexer::Span, message: &str) {
    eprintln!("{}", diagnostics::render(sources, span, message, diagnostics::Severity::Error));
}

/// Reports a codegen error in a unit whose files `sources` holds.
fn codegen_failed(sources: &SourceMap, error: codegen::CodegenError) -> DriverError {
    let Some(span) = error.span else { return DriverError::Message(error.message) };
    report_at(sources, span, &error.message);
    DriverError::Reported
}

/// Writes `bytes` to `path`.
fn write_file(path: &Path, bytes: impl AsRef<[u8]>) -> Result<()> {
    std::fs::write(path, bytes)
        .map_err(|error| format!("failed to write {}: {error}", path.display()).into())
}

fn canonical(path: &Path) -> PathBuf {
    std::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf())
}

/// The cache key of root source `input`: its own content and every module
/// and source file it was compiled against.
fn root_cache_key(
    plan: &CompilePlan,
    loader: &ModuleLoader,
    graph: &DependencyGraph,
    unit: &Frontend,
    input: &Path,
) -> Option<CacheKey> {
    let roots: Vec<PathBuf> = plan.inputs.iter().map(|input| canonical(input)).collect();
    let in_graph: Vec<PathBuf> = graph.source_paths.values().map(|path| canonical(path)).collect();
    let mut dependencies: Vec<(String, String)> = Vec::new();
    for (name, path) in &graph.source_paths {
        if !roots.contains(&canonical(path)) {
            let key = loader
                .lookup_computed_cache_key(path)
                .or_else(|| loader.compute_cache_key(path, &[]));
            dependencies.extend(key.map(|key| (name.clone(), key.hash_hex)));
        }
    }
    for path in
        unit.source_files.iter().map(|path| canonical(path)).filter(|path| !in_graph.contains(path))
    {
        let name = format!("source:{}", path.display());
        let key = loader.compute_cache_key(&path, &[]);
        dependencies.extend(key.map(|key| (name, key.hash_hex)));
    }
    dependencies.extend(
        unit.imported_modules
            .iter()
            .map(|module| (module.module_path.clone(), module_artifact_content_hash(module))),
    );
    loader.compute_cache_key(input, &dependencies)
}

/// An executable's root unit may be split into several objects.
fn cached_root_objects(store: &CacheStore, key: &CacheKey, is_exe: bool) -> Option<Vec<Vec<u8>>> {
    if is_exe { store.get_objs(key) } else { Some(vec![std::fs::read(store.get_obj(key)?).ok()?]) }
}

fn cache_root_objects(
    store: &CacheStore,
    key: &CacheKey,
    objects: &[PathBuf],
    is_exe: bool,
) -> std::io::Result<()> {
    let objects = objects.iter().map(std::fs::read).collect::<Result<Vec<_>, _>>()?;
    match objects.as_slice() {
        [object] if !is_exe => store.put_obj(key, object).map(drop),
        objects => store.put_objs(key, objects).map(drop),
    }
}

fn write_root_objects(path: &Path, objects: &[Vec<u8>]) -> Option<Vec<PathBuf>> {
    objects
        .iter()
        .enumerate()
        .map(|(part, object)| {
            let path = codegen::llvm_ir::entry::part_object_path(path, part);
            std::fs::write(&path, object).ok().map(|()| path)
        })
        .collect()
}

fn module_artifact_content_hash(module: &ModuleArtifact) -> String {
    if let Some(path) = &module.artifact_path
        && let Ok(bytes) = std::fs::read(path)
    {
        return crate::cache_store::Sha256::digest_hex(&bytes);
    }
    if let Ok(bytes) = module.to_bytes() {
        return crate::cache_store::Sha256::digest_hex(&bytes);
    }
    format!("{:016x}", module.source_hash_fnv1a64)
}

fn collect_dependency_link_artifacts(
    loader: &ModuleLoader,
    roots: &[ModuleArtifact],
    shared: bool,
) -> Result<Vec<PathBuf>, String> {
    let closure = loader.resolve_module_closure(roots)?;
    let mut paths = Vec::new();
    for module in closure {
        if let Some(error) = frontend::artifact_compatibility_error(&module, loader) {
            return Err(error);
        }
        let vfs = loader.vfs.as_ref();
        let path =
            if shared { module.shared_library_path(vfs) } else { module.static_library_path(vfs) };
        let Some(path) = path else {
            continue;
        };
        if !paths.contains(&path) {
            paths.push(path);
        }
    }
    Ok(paths)
}

/// The stack of each thread that runs the compiler: its passes recurse with
/// the nesting of the source, which the parser limits.
pub const STACK_BYTES: usize = 256 << 20;

/// Runs what `cli` asks for. Returns the process exit status: 0, or the
/// status of the tests or of the program that `run` executed.
pub fn run(cli: Cli) -> Result<i32> {
    if cli.init {
        let package = run_init(&cli)?;
        println!("Created package `{}` in {}", package.name, package.root.display());
        return Ok(0);
    }
    if cli.test_mode {
        return test_runner::run(&cli);
    }
    if cli.init_name.is_some() {
        return Err("`--name` is only valid with `init`".into());
    }
    let plan = CompilePlan::new(cli)?;
    if plan.cli.verbose || env::var_os("AGC_VERBOSE").is_some() {
        eprintln!("{}", plan.describe());
        plan.inputs.iter().for_each(|input| eprintln!("  input: {}", input.display()));
        eprintln!("  --root {}", plan.package_root.display());
        plan.cli.include_dirs.iter().for_each(|dir| eprintln!("  -I {}", dir.display()));
        plan.cli.defines.iter().for_each(|define| eprintln!("  -D {define}"));
        plan.cli.lib_dirs.iter().for_each(|dir| eprintln!("  -L {}", dir.display()));
        plan.cli.libs.iter().for_each(|lib| eprintln!("  -l {lib}"));
    }
    if plan.cli.dry_run || env::var_os("AGC_DRY_RUN").is_some() {
        println!("{}", plan.describe());
        return Ok(0);
    }
    if plan.cli.clean || plan.cli.cache_info || plan.cli.cache_prune.is_some() {
        manage_cache(&plan);
        if plan.inputs.is_empty() {
            return Ok(0);
        }
    }
    if let Some(target) = plan.target.requested_triple()
        && matches!(plan.emit, EmitKind::Exe | EmitKind::Obj | EmitKind::Asm | EmitKind::LlvmIr)
    {
        target::validate(target)?;
    }
    match plan.emit {
        EmitKind::Tokens => dump(&plan, |source| {
            let tokens = lexer::lex(source).map_err(|errors| {
                for error in errors {
                    report_at(&SourceMap::new(), error.span, &format!("{:?}", error.kind));
                }
                DriverError::from("the input has lexer errors")
            })?;
            for token in tokens {
                println!(
                    "{:?} [{}..{}] {}",
                    token.kind, token.span.start, token.span.end, token.text
                );
            }
            Ok(())
        }),
        EmitKind::Ast => dump(&plan, |source| {
            let ast = match parser::parse_source(source, 0) {
                Ok(ast) => ast,
                Err(errors) => {
                    let sources = SourceMap::new();
                    errors.iter().for_each(|error| eprintln!("{}", error.render(&sources)));
                    let ast = parser::parse_recovering(source, 0);
                    if ast.items.is_empty() {
                        return Err(DriverError::Reported);
                    }
                    eprintln!("agc: continuing with partial parse...");
                    ast
                }
            };
            println!("{}", wrap_debug(&format!("{ast:?}")));
            Ok(())
        }),
        _ => compile(plan),
    }
}

/// Breaks a `{:?}` dump into indented lines, keeping a group that fits on one.
/// `{:#?}` gives every leaf its own line and re-indents it once per nesting
/// level, which made an AST dump ten times as long to write and to read.
fn wrap_debug(text: &str) -> String {
    const WIDTH: usize = 100;
    // Brackets and commas outside quoted text, and whether a bracket's group is
    // too wide for one line.
    let mut marks: Vec<(usize, u8, bool)> = Vec::new();
    let mut open = Vec::new();
    let mut quote = None;
    let mut bytes = text.bytes().enumerate();
    while let Some((at, byte)) = bytes.next() {
        match byte {
            b'\\' if quote.is_some() => {
                bytes.next();
            }
            _ if quote == Some(byte) => quote = None,
            _ if quote.is_some() => {}
            b'"' | b'\'' => quote = Some(byte),
            b',' => marks.push((at, byte, false)),
            b'{' | b'[' | b'(' => {
                open.push(marks.len());
                marks.push((at, byte, false));
            }
            b'}' | b']' | b')' => {
                let start: usize = open.pop().expect("Debug output balances its brackets");
                let wide = at - marks[start].0 > WIDTH;
                marks[start].2 = wide;
                marks.push((at, byte, wide));
            }
            _ => {}
        }
    }
    let mut out = String::with_capacity(text.len() * 2);
    let mut groups = vec![false];
    let (mut depth, mut from) = (0, 0);
    for (at, byte, wide) in marks {
        // A closing bracket starts the new line; the others end the old one.
        let (breaks, end) = match byte {
            b',' => (groups[groups.len() - 1], at + 1),
            b'}' | b']' | b')' => {
                groups.pop();
                depth -= usize::from(wide);
                (wide, at)
            }
            _ => {
                groups.push(wide);
                depth += usize::from(wide);
                (wide, at + 1)
            }
        };
        if breaks {
            out.push_str(text[from..end].trim());
            out.push('\n');
            out.extend(std::iter::repeat_n("  ", depth));
            from = end;
        }
    }
    out.push_str(text[from..].trim());
    out
}

/// Prints one representation of every input.
fn dump(plan: &CompilePlan, print: impl Fn(&str) -> Result<()>) -> Result<i32> {
    for input in &plan.inputs {
        if plan.inputs.len() > 1 {
            println!("== {} ==", input.display());
        }
        print(&read_input_source(input, &DiskFs)?)?;
    }
    Ok(0)
}

/// `--clean`, `--cache-info` and `--cache-prune`. A cache that cannot be
/// managed does not stop a build.
fn manage_cache(plan: &CompilePlan) {
    let store = match open_cache(plan) {
        Ok(store) => store,
        Err(error) => return eprintln!("agc: warning: failed to open the build cache ({error})"),
    };
    let root = store.root_dir().display();
    let mb = |bytes: u64| bytes as f64 / (1024.0 * 1024.0);
    if plan.cli.clean {
        match std::fs::remove_dir_all(store.root_dir()).and_then(|()| store.ensure_dirs()) {
            Ok(()) if plan.cli.verbose => eprintln!("agc: cleaned cache directory {root}"),
            Ok(()) => {}
            Err(error) => {
                eprintln!("agc: warning: failed to clean cache directory {root} ({error})")
            }
        }
    }
    if plan.cli.cache_info {
        match store.stats() {
            Ok(stats) => {
                println!("{}", "=== Silver Compiler Cache ===".bold().cyan());
                println!("  {:<18} {root}", "Location:".bold());
                let size = mb(stats.total_bytes);
                println!(
                    "  {:<18} {} files ({size:.2} MB)",
                    "Total Size:".bold(),
                    stats.total_files.bold()
                );
                let metadata = stats.agm_bytes as f64 / 1024.0;
                println!(
                    "    • {:<14} {} files ({metadata:.1} KB)",
                    "Metadata (.agm):", stats.agm_count
                );
                println!(
                    "    • {:<14} {} files ({:.2} MB)",
                    "Objects (.o):",
                    stats.obj_count,
                    mb(stats.obj_bytes)
                );
                if let Some(oldest) = stats.oldest_entry_age_secs {
                    println!("  {:<18} {} hours ago", "Oldest entry:".dimmed(), oldest / 3600);
                }
            }
            Err(error) => eprintln!("agc: error reading cache statistics: {error}"),
        }
    }
    if let Some(size) = &plan.cli.cache_prune {
        let limit = crate::cache_store::parse_size_to_bytes(size).unwrap_or(500 * 1024 * 1024);
        match store.prune_to_max_size(limit) {
            Ok((deleted, freed)) => {
                eprintln!("agc: pruned {deleted} files, freed {:.2} MB", mb(freed))
            }
            Err(error) => eprintln!("agc: error pruning cache: {error}"),
        }
    }
}

/// What linking needs besides the root objects.
#[derive(Default)]
struct LinkInputs {
    artifacts: Vec<PathBuf>,
    native_libs: Vec<String>,
    lib_dirs: Vec<PathBuf>,
}

impl LinkInputs {
    fn add(&mut self, unit: &Frontend, loader: &ModuleLoader, plan: &CompilePlan) -> Result<()> {
        let libs = unit::native_libs(unit).map_err(|error| {
            report_at(&unit.sources, error.span, &error.message);
            DriverError::Reported
        })?;
        crate::attributes::extend_unique_libs(&mut self.native_libs, &libs);
        for module in &unit.imported_modules {
            for path in module.native_lib_paths.iter().map(PathBuf::from) {
                if !self.lib_dirs.contains(&path) {
                    self.lib_dirs.push(path);
                }
            }
        }
        let artifacts =
            collect_dependency_link_artifacts(loader, &unit.imported_modules, plan.cli.shared)?;
        for path in artifacts {
            if !self.artifacts.contains(&path) {
                self.artifacts.push(path);
            }
        }
        Ok(())
    }

    /// The link of `output` with these inputs.
    fn request<'a>(&'a self, plan: &'a CompilePlan, output: &'a Path) -> LinkRequest<'a> {
        LinkRequest {
            target: &plan.target,
            output,
            sysroot: plan.cli.sysroot.as_deref(),
            lib_dirs: &self.lib_dirs,
            static_link: plan.cli.static_link,
            debug_info: plan.debug_info,
            sanitize: plan.sanitize,
            dependencies: &self.artifacts,
            native_libs: &self.native_libs,
        }
    }
}

/// Tells the temporary files of this process apart from any other's.
fn unique_suffix() -> String {
    let nonce = SystemTime::now().duration_since(UNIX_EPOCH).map_or(0, |time| time.as_nanos());
    format!("{}_{nonce}", std::process::id())
}

/// A directory for temporary files, removed with the value.
struct TempDir(PathBuf);

impl TempDir {
    fn new(purpose: &str) -> Result<Self> {
        let dir = env::temp_dir().join(format!("{purpose}-{}", unique_suffix()));
        std::fs::create_dir_all(&dir).map_err(|error| {
            DriverError::from(format!("failed to create temp dir {}: {error}", dir.display()))
        })?;
        Ok(Self(dir))
    }
}

impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn compile(plan: CompilePlan) -> Result<i32> {
    let builds_objects = matches!(plan.emit, EmitKind::Exe | EmitKind::Obj);
    // Verbose and graph output describe frontend work that a reused build
    // skips, so those builds always run in full.
    let may_reuse = !plan.cli.no_cache
        && builds_objects
        && !plan.cli.verbose
        && !plan.cli.show_graph
        && !crate::codegen::llvm_ir::audit::enabled();
    // Loader construction probes package import paths, so the recording
    // starts before it.
    let recording = may_reuse.then(|| Arc::new(RecordingFs::new()));
    let vfs: Arc<dyn Vfs> = match &recording {
        Some(recording) => recording.clone(),
        None => Arc::new(DiskFs),
    };
    let loader = build_module_loader(&plan, vfs);
    profiler::install(plan.cli.profile, plan.cli.profile && plan.cli.verbose);
    let manifest_key = may_reuse.then(|| plan.manifest_key(&loader)).flatten();
    let is_exe = plan.emit == EmitKind::Exe;
    let reused = manifest_key
        .as_ref()
        // The type audit reports while compiling, so it never reuses a build.
        .filter(|_| env::var_os("SILVER_TYPE_AUDIT").is_none())
        .zip(loader.cache_store.as_deref())
        .and_then(|(key, store)| {
            profiler::phase("build manifest", || {
                BuildManifest::load_current(store, key, |root| {
                    cached_root_objects(store, root, is_exe)
                })
            })
        });
    if let Some(recording) =
        recording.as_ref().filter(|_| reused.is_some() || manifest_key.is_none())
    {
        recording.finish();
    }

    // A reused build compiles nothing, so it needs no module graph.
    let graph = if reused.is_some() {
        DependencyGraph::default()
    } else {
        DependencyGraph::build(&loader, &plan.inputs)?
    };
    if plan.cli.show_graph || plan.cli.verbose {
        graph.display_graph();
    }
    let inputs: Vec<PathBuf> = plan.inputs.iter().map(|input| canonical(input)).collect();
    let dependencies =
        graph.nodes.values().filter(|node| !inputs.contains(&canonical(&node.source_path))).count();
    let own_steps = if builds_objects { plan.inputs.len() } else { 0 };
    // Only the parallel executor reports dependency progress; without it the
    // progress tree would show every dependency as waiting for the whole build.
    let executor_store = loader
        .cache_store
        .as_ref()
        .filter(|_| !plan.cli.no_cache && reused.is_none() && builds_objects);
    let progress = crate::build_graph::BuildProgress::new(
        &graph,
        &plan.inputs,
        dependencies + own_steps + usize::from(is_exe),
        plan.progress,
        plan.cli.verbose,
        executor_store.is_some(),
    );
    let mut counts = match executor_store {
        Some(store) => crate::build_graph::build_dependencies(
            &graph,
            &loader,
            store,
            plan.cli.jobs,
            &progress,
            &plan.inputs,
        )
        .map_err(|errors| {
            errors.iter().for_each(|error| eprintln!("agc: {error}"));
            DriverError::Reported
        })?,
        None => BuildCounts::default(),
    };

    let temp_dir = is_exe.then(|| TempDir::new("agc-exe")).transpose()?;
    let mut link = LinkInputs {
        native_libs: plan.cli.libs.clone(),
        lib_dirs: plan.cli.lib_dirs.clone(),
        ..LinkInputs::default()
    };
    let mut objects: Vec<PathBuf> = Vec::new();
    if let Some(reused) = reused {
        let manifest = reused.manifest;
        manifest.diagnostics.iter().for_each(|diagnostic| eprintln!("{diagnostic}"));
        for (index, object) in reused.root_objects.iter().enumerate() {
            let path = match &temp_dir {
                Some(dir) => {
                    dir.0.join(format!("root{index}.{}", exe_object_extension(&plan.target)))
                }
                // An obj build has a single root object.
                None => plan.output.clone(),
            };
            write_file(&path, object)?;
            objects.push(path);
        }
        counts.cached += manifest.root_objects.len();
        link = LinkInputs {
            artifacts: manifest.dependency_artifacts,
            native_libs: manifest.native_libs,
            lib_dirs: manifest.lib_dirs,
        };
    } else {
        let mut build = RootBuild {
            plan: &plan,
            loader: &loader,
            graph: &graph,
            progress: &progress,
            temp_dir: temp_dir.as_ref().map(|dir| dir.0.as_path()),
            recording: recording.as_deref(),
            link: &mut link,
            objects: &mut objects,
            root_keys: Vec::new(),
            counts: &mut counts,
        };
        for input in &plan.inputs {
            build.compile_input(input)?;
        }
        let root_keys = build.root_keys;
        if let (Some(key), Some(store)) = (&manifest_key, &loader.cache_store)
            && let Some(recording) = recording.as_ref().and_then(|recording| recording.finish())
            && root_keys.len() == plan.inputs.len()
        {
            let manifest = BuildManifest {
                inputs: recording.inputs,
                root_objects: root_keys,
                dependency_artifacts: link.artifacts.clone(),
                native_libs: link.native_libs.clone(),
                lib_dirs: link.lib_dirs.clone(),
                diagnostics: recording.diagnostics,
            };
            // A manifest that cannot be stored only costs the next build its
            // shortcut.
            if let Some(bytes) = manifest.encode() {
                let _ = store.put_manifest(key, &bytes);
            }
        }
        counts.compiled += plan.inputs.len();
    }

    let mut status = 0;
    if is_exe {
        if objects.is_empty() {
            return Err("no object files to link".into());
        }
        progress.on_link(&plan.output);
        let request = link.request(&plan, &plan.output);
        profiler::phase("link", || link_exe(&request, &objects))?;
        progress.on_complete(
            graph.nodes.len(),
            &graph.total_codegen_elements(),
            counts.cached,
            counts.compiled,
        );
        drop(temp_dir);
        if plan.cli.run_mode {
            status = run_output(&plan);
        }
    }
    profiler::print_report();
    Ok(status)
}

/// The inputs of a build that compiles its roots, and what they produce.
struct RootBuild<'a> {
    plan: &'a CompilePlan,
    loader: &'a ModuleLoader,
    graph: &'a DependencyGraph,
    progress: &'a crate::build_graph::BuildProgress,
    /// Where an executable's objects go.
    temp_dir: Option<&'a Path>,
    /// The record of a build that may store a manifest.
    recording: Option<&'a RecordingFs>,
    link: &'a mut LinkInputs,
    /// The objects an executable links.
    objects: &'a mut Vec<PathBuf>,
    /// The cache keys of the root objects.
    root_keys: Vec<String>,
    counts: &'a mut BuildCounts,
}

impl RootBuild<'_> {
    /// Compiles one input to what the plan emits, up to linking.
    fn compile_input(&mut self, input: &Path) -> Result<()> {
        let (plan, loader) = (self.plan, self.loader);
        let source =
            profiler::phase("read source", || read_input_source(input, loader.vfs.as_ref()))?;
        let is_module = plan.emit == EmitKind::Module;
        let options = frontend::FrontendOptions {
            entry_import: !matches!(plan.package_target, Some((package::TargetKind::Lib, _)))
                && !is_module,
            module: is_module,
            test_harness: plan.cli.test_harness,
            warnings: plan.warning_config,
            tooling: None,
        };
        let mut unit = frontend::analyze(input, &source, loader, &options);
        for diagnostic in &unit.diagnostics {
            self.print(&unit, diagnostic);
        }
        if unit.has_errors() {
            return Err(DriverError::Reported);
        }
        if plan.emit == EmitKind::Check {
            if plan.cli.verbose {
                eprintln!("agc: check passed for {}", input.display());
            }
            return Ok(());
        }
        self.link.add(&unit, loader, plan)?;
        let options = CodegenOptions {
            target: &plan.target,
            opt_level: plan.cli.opt_level.as_deref(),
            debug_info: plan.debug_info,
            leak_check: plan.cli.leak_check,
            sanitize: plan.sanitize,
            emit_bt_tables: true,
            inline_global_owner: None,
            split: false,
        };
        if is_module {
            return self.emit_module(&mut unit, (input, &source), options);
        }
        if plan.tree_shake {
            let (before, after) = unit::tree_shake(&mut unit, false);
            self.report_tree_shake(before, after);
        }
        let methods = unit::late_methods(&mut unit);
        let codegen = |options| unit::codegen_input(&unit, &methods, (input, &source), options);
        let failed = |error| codegen_failed(&unit.sources, error);

        profiler::begin_phase("codegen");
        match plan.emit {
            EmitKind::LlvmIr => {
                let ir = LlvmIrGenerator::generate_ir(&codegen(options)).map_err(failed)?;
                let ir = apply_llvm_target_metadata(ir, plan.target.requested_triple());
                if plan.output.as_os_str() == "-" {
                    std::io::Write::write_all(&mut std::io::stdout().lock(), ir.as_bytes())
                        .map_err(|error| format!("failed to write the IR: {error}"))?;
                } else {
                    write_file(&plan.output, ir)?;
                }
            }
            EmitKind::Asm => {
                LlvmIrGenerator::emit_file(&codegen(options), FileType::Assembly, &plan.output)
                    .map_err(failed)?;
            }
            _ => {
                let stem = input.file_stem().and_then(|stem| stem.to_str()).unwrap_or("main");
                let is_exe = plan.emit == EmitKind::Exe;
                let object = match self.temp_dir {
                    Some(dir) => dir.join(format!("{stem}.{}", exe_object_extension(&plan.target))),
                    None => plan.output.clone(),
                };
                let elements = crate::build_graph::CodegenElements::from_program(&unit.program);
                // A root object hit skips IR generation even without a manifest.
                let store = loader
                    .cache_store
                    .as_ref()
                    .filter(|_| !plan.cli.no_cache && !crate::codegen::llvm_ir::audit::enabled());
                let key =
                    store.and_then(|_| root_cache_key(plan, loader, self.graph, &unit, input));
                let cached = store.zip(key.as_ref()).and_then(|(store, key)| {
                    write_root_objects(&object, &cached_root_objects(store, key, is_exe)?)
                });
                let objects = if let Some(objects) = cached {
                    self.counts.cached += 1;
                    self.root_keys.extend(key.map(|key| key.hash_hex));
                    self.progress.on_finish(stem, &elements, true, std::time::Duration::ZERO);
                    objects
                } else {
                    self.progress.on_start(stem, &elements);
                    let started = std::time::Instant::now();
                    let input = codegen(CodegenOptions { split: is_exe, ..options });
                    let objects = LlvmIrGenerator::emit_file(&input, FileType::Object, &object)
                        .map_err(|error| {
                            self.progress.on_fail(stem);
                            failed(error)
                        })?;
                    self.progress.on_finish(stem, &elements, false, started.elapsed());
                    if let Some((store, key)) = store.zip(key)
                        && cache_root_objects(store, &key, &objects, is_exe).is_ok()
                    {
                        self.root_keys.push(key.hash_hex);
                    }
                    self.counts.compiled += 1;
                    objects
                };
                if is_exe {
                    self.objects.extend(objects);
                }
            }
        }
        profiler::end_phase("codegen");
        Ok(())
    }

    /// Writes the module interface to the plan's output, with its object, or
    /// its shared library for `--shared`.
    fn emit_module(
        &mut self,
        unit: &mut Frontend,
        source: (&Path, &str),
        options: CodegenOptions,
    ) -> Result<()> {
        let plan = self.plan;
        let input = source.0;
        let output = module_binary_output_path(&plan.output, plan.cli.shared, &plan.target);
        let object = if plan.cli.shared {
            plan.output.with_extension("module.tmp.o")
        } else {
            output.clone()
        };
        let module = ModuleUnit {
            names: (module_name_from_path(input), module_path_from_source_path(plan, input)),
            source,
            target: &plan.target,
            code: ModuleCodeArtifacts {
                has_static_library: !plan.cli.shared,
                has_shared_library: plan.cli.shared,
            },
            native_libs: self.link.native_libs.clone(),
            shares_globals: false,
            tree_shake: plan.tree_shake,
            // Only a shared library is linked here, so only it needs the
            // process-global backtrace tables.
            codegen: CodegenOptions { emit_bt_tables: plan.cli.shared, ..options },
        };
        let emitted = unit::emit_module(unit, module, &object)
            .map_err(|error| codegen_failed(&unit.sources, error))?;
        if let Some((before, after)) = emitted.shaken {
            self.report_tree_shake(before, after);
        }
        let bytes = emitted
            .artifact
            .to_bytes()
            .map_err(|error| format!("failed to encode module artifact: {error}"))?;
        write_file(&plan.output, bytes)?;
        if plan.cli.shared {
            link_shared_module(&self.link.request(plan, &output), &object)?;
            let _ = std::fs::remove_file(&object);
        }
        Ok(())
    }

    /// Prints `diagnostic`. A warning of a build that may be reused goes into
    /// its record, so the reused build prints it again.
    fn print(&self, unit: &Frontend, diagnostic: &Diagnostic) {
        let text = diagnostic.render(&unit.sources);
        match self.recording {
            Some(recording) if !diagnostic.is_error() => recording.emit_diagnostic(text),
            _ => eprintln!("{text}"),
        }
    }

    fn report_tree_shake(&self, before: usize, after: usize) {
        if self.plan.cli.verbose {
            let pruned = before - after;
            eprintln!("agc: tree-shaking eliminated {pruned} unused items ({before} -> {after})");
        }
    }
}

/// Runs the linked executable and returns its exit status.
fn run_output(plan: &CompilePlan) -> i32 {
    let status = run_linked(plan);
    if plan.cli.output.is_none() {
        let _ = std::fs::remove_file(&plan.output);
    }
    status
}

fn run_linked(plan: &CompilePlan) -> i32 {
    let mut command = match target::run_command(&plan.output, &plan.target) {
        Ok(command) => command,
        Err(error) => {
            report(error);
            return 1;
        }
    };
    command.args(&plan.cli.run_args);
    let sanitized = plan.sanitize.address || plan.sanitize.leak;
    let status = if sanitized {
        let detect = format!("detect_leaks={}:symbolize=1", u8::from(plan.sanitize.leak));
        let options = match env::var("ASAN_OPTIONS") {
            Ok(existing) if !existing.is_empty() => format!("{existing}:{detect}"),
            _ => detect,
        };
        command.env("ASAN_OPTIONS", options);
        crate::sanitizer_report::run(command, plan.cli.verbose)
    } else {
        command.status()
    };
    match status {
        Ok(status) => status.code().unwrap_or(1),
        Err(error) => {
            report(format_args!("failed to execute {}: {error}", plan.output.display()));
            1
        }
    }
}

fn run_init(cli: &Cli) -> Result<package::InitializedPackage, String> {
    let target_dir = match cli.inputs.as_slice() {
        [] => env::current_dir()
            .map_err(|error| format!("failed to determine current directory: {error}"))?,
        [target_dir] => target_dir.clone(),
        _ => return Err("`init` accepts at most one target directory".to_string()),
    };
    package::initialize_package(&target_dir, cli.init_name.as_deref())
}

fn apply_llvm_target_metadata(ir: String, target: Option<&str>) -> String {
    let Some(target) = target else {
        return ir;
    };
    if ir.contains("target triple =") {
        return ir;
    }
    let escaped_target = target.replace('\\', "\\\\").replace('"', "\\\"");
    if let Some(first_newline) = ir.find('\n') {
        let (first_line, rest) = ir.split_at(first_newline + 1);
        format!("{first_line}target triple = \"{escaped_target}\"\n{rest}")
    } else {
        format!("target triple = \"{escaped_target}\"\n{ir}")
    }
}
