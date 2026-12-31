//! Parallel Module Dependency Graph & Build Scheduler.
//!
//! Discovers the modules the inputs import, orders them into layers, and
//! compiles the cache misses of each layer on a Rayon pool with one LLVM
//! context per module.

use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
use std::sync::Mutex;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::time::{Duration, Instant};

use owo_colors::OwoColorize;
use rayon::prelude::*;
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use crate::cache_store::{CacheKey, CacheStore, CachedModule};
use crate::cfg::CfgSet;
use crate::codegen::llvm_ir::CodegenOptions;
use crate::diagnostics::{Diagnostic, messages as msg};
use crate::frontend::{self, FrontendOptions};
use crate::module_artifact::ModuleCodeArtifacts;
use crate::module_loader::{ModuleLoader, ResolvedSourceImportKind};
use crate::parser::ast;
use crate::semantic::linter::WarningConfig;
use crate::source_map::SourceMap;
use crate::unit::ModuleUnit;

/// The names of the leading counters of [`CodegenElements`]; type aliases,
/// the last one, only count towards the total.
const ELEMENT_LABELS: [&str; 6] = ["fns", "methods", "structs", "enums", "globals", "traits"];

/// Declarations per kind, shown in progress lines.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct CodegenElements([usize; 7]);

impl CodegenElements {
    pub fn from_program(program: &ast::Program) -> Self {
        let mut counts = [0; 7];
        for item in &program.items {
            let (kind, count) = match &item.kind {
                ast::ItemKind::Function(_) => (0, 1),
                ast::ItemKind::Impl(impl_item) => (1, impl_item.items.len()),
                ast::ItemKind::Struct(_) => (2, 1),
                ast::ItemKind::Enum(_) => (3, 1),
                ast::ItemKind::GlobalVariable(_) => (4, 1),
                ast::ItemKind::Trait(_) => (5, 1),
                ast::ItemKind::TypeAlias(_) => (6, 1),
                _ => continue,
            };
            counts[kind] += count;
        }
        Self(counts)
    }

    fn add(mut self, other: Self) -> Self {
        self.0.iter_mut().zip(other.0).for_each(|(total, count)| *total += count);
        self
    }

    fn brief_summary(&self) -> String {
        match self.0.iter().sum() {
            1 => "1 item".to_string(),
            total => format!("{total} items"),
        }
    }

    fn summary(&self) -> String {
        let total: usize = self.0.iter().sum();
        let parts: Vec<String> = ELEMENT_LABELS
            .iter()
            .zip(self.0)
            .filter(|(_, count)| *count > 0)
            .map(|(label, count)| format!("{count} {label}"))
            .collect();
        if parts.is_empty() {
            format!("{total} items")
        } else {
            format!("{total} items ({})", parts.join(", "))
        }
    }
}

pub fn is_inlined_source_module(source_path: &Path) -> bool {
    // Normalize separators: Windows paths use backslashes and would never
    // match the "std/" checks below, silently flipping every std import into
    // an .agm signature lookup (whose exports lack transitive symbols).
    let p_str = source_path.to_str().unwrap_or("").replace('\\', "/");
    // NOTE: this list must stay free of modules that carry `impl Trait`
    // blocks consumed by compile-time dispatch (notably `impl Display`,
    // used by the @print family's comptime expansion). Cached modules reach
    // importing units as .agm metadata only, and trait-impl membership does
    // not cross that boundary — an impl here would work under --no-cache
    // and silently fall back (or fail) in cached builds. Keep such modules
    // source-inlined (e.g. std/time.ag and std/atomic.ag were removed from
    // this list when they gained Display impls, and std/ops.ag when trait
    // default methods began choosing impls by its `Compare` and `Numeric`
    // impls for primitives).
    const CACHEABLE_STD: [&str; 6] = [
        "std/math.ag",
        "std/math_int.ag",
        "std/cpu.ag",
        "std/hash.ag",
        "std/bytes.ag",
        "std/cffi.ag",
    ];
    p_str.contains("std/") && !CACHEABLE_STD.iter().any(|module| p_str.ends_with(module))
}

#[derive(Debug, Clone)]
pub struct ModuleNode {
    pub module_path: String,
    pub source_path: PathBuf,
    pub dependencies: Vec<String>,
    pub codegen_elements: CodegenElements,
}

#[derive(Debug, Default, Clone)]
pub struct DependencyGraph {
    pub nodes: HashMap<String, ModuleNode>,
    /// Source paths for all discovered modules, including source-inlined and binary imports.
    pub source_paths: HashMap<String, PathBuf>,
    /// Direct import edges for every discovered module, including inlined and binary ones.
    source_dependencies: HashMap<String, BTreeSet<String>>,
}

/// `start` and everything reachable from it.
fn reachable<'a, I>(start: &'a str, edges: impl Fn(&'a str) -> I) -> BTreeSet<&'a str>
where
    I: IntoIterator<Item = &'a String>,
{
    let mut seen = BTreeSet::from([start]);
    let mut pending = vec![start];
    while let Some(current) = pending.pop() {
        for next in edges(current) {
            if seen.insert(next) {
                pending.push(next);
            }
        }
    }
    seen
}

fn canonical(path: &Path) -> PathBuf {
    std::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf())
}

/// Tarjan's algorithm: finds the import cycles, dependencies first, and gives
/// each cycle the layer after its dependencies' layers.
struct Layering<'a> {
    graph: &'a DependencyGraph,
    /// When each module was first visited.
    visited: HashMap<&'a str, usize>,
    /// Visited modules whose cycle is not complete yet.
    open: Vec<&'a ModuleNode>,
    layer_of: HashMap<&'a str, usize>,
}

impl<'a> Layering<'a> {
    /// Returns the earliest visit of an open module that `node` reaches.
    fn visit(&mut self, node: &'a ModuleNode) -> usize {
        let graph = self.graph;
        let (index, start) = (self.visited.len(), self.open.len());
        self.visited.insert(&node.module_path, index);
        self.open.push(node);
        let mut earliest = index;
        for dep in graph.compiled_dependencies(node) {
            let name = dep.module_path.as_str();
            if !self.layer_of.contains_key(name) {
                let reached = self.visited.get(name).copied().unwrap_or_else(|| self.visit(dep));
                earliest = earliest.min(reached);
            }
        }
        if earliest == index {
            let cycle = self.open.split_off(start);
            let dependencies = cycle.iter().flat_map(|node| graph.compiled_dependencies(node));
            let layers = dependencies.filter_map(|dep| self.layer_of.get(dep.module_path.as_str()));
            let layer = layers.max().map_or(0, |layer| layer + 1);
            self.layer_of.extend(cycle.iter().map(|node| (node.module_path.as_str(), layer)));
        }
        earliest
    }
}

impl DependencyGraph {
    pub fn total_codegen_elements(&self) -> CodegenElements {
        self.nodes
            .values()
            .fold(CodegenElements::default(), |total, node| total.add(node.codegen_elements))
    }

    pub fn display_graph(&self) {
        eprintln!(
            "{} ({} modules, {})",
            "Module Build Graph".bold().cyan(),
            self.nodes.len().to_string().bold(),
            self.total_codegen_elements().summary().dimmed(),
        );
        for (layer_idx, layer) in self.topological_layers().iter().enumerate() {
            eprintln!("  {}", format!("Layer {layer_idx}").bold().yellow());
            for (idx, node) in layer.iter().enumerate() {
                let prefix =
                    if idx + 1 == layer.len() { "    └── " } else { "    ├── " };
                let deps = if node.dependencies.is_empty() {
                    String::new()
                } else {
                    format!(" [deps: {}]", node.dependencies.join(", "))
                };
                eprintln!(
                    "{}{}{}{}",
                    prefix.dimmed(),
                    node.module_path.bold().green(),
                    format!(" ({})", node.codegen_elements.summary()).dimmed(),
                    deps.dimmed()
                );
            }
        }
        eprintln!();
    }

    /// Recursively discovers all transitive module dependencies starting from the root inputs.
    pub fn build(loader: &ModuleLoader, root_inputs: &[PathBuf]) -> Result<Self, String> {
        let mut graph = Self::default();
        let mut visited = HashSet::default();
        let cfg = CfgSet::of_build(&loader.build);
        for input in root_inputs {
            graph.discover_module(loader, &cfg, input, None, &mut visited, true)?;
        }
        Ok(graph)
    }

    fn discover_module(
        &mut self,
        loader: &ModuleLoader,
        cfg: &CfgSet,
        source_path: &Path,
        module_path: Option<String>,
        visited: &mut HashSet<PathBuf>,
        allow_entry_import: bool,
    ) -> Result<Option<String>, String> {
        if !visited.insert(canonical(source_path)) {
            if let Some(module_path) = &module_path {
                self.source_paths
                    .entry(module_path.clone())
                    .or_insert_with(|| source_path.to_path_buf());
            }
            return Ok(module_path);
        }
        let Ok(src) = loader.vfs.read_to_string(source_path) else {
            return Ok(None);
        };
        let sources = SourceMap::new();
        let file_id = sources.register(&source_path.display().to_string(), &src);
        let mut ast = crate::parser::parse_source(&src, file_id).map_err(|errors| {
            errors.iter().for_each(|error| eprintln!("{}", error.render(&sources)));
            format!("syntax error in {}", source_path.display())
        })?;
        // The imports are those the configured file keeps. A malformed cfg is
        // reported when the file is compiled.
        crate::cfg::configure_file(&mut ast, cfg, &sources);

        let module_path = module_path.unwrap_or_else(|| {
            source_path.file_stem().and_then(|s| s.to_str()).unwrap_or("main").to_string()
        });
        self.source_paths.insert(module_path.clone(), source_path.to_path_buf());

        let mut direct_deps = Vec::new();
        for item in &ast.items {
            let ast::ItemKind::Import(import_item) = &item.kind else {
                continue;
            };
            let (dep_path, dep_import_path) = crate::parser::import_hook::effective_import_path(
                &import_item.path,
                allow_entry_import,
            );
            let Some(resolved) = loader.find_source_import(&dep_import_path, source_path.parent())
            else {
                continue;
            };
            match resolved.kind {
                ResolvedSourceImportKind::File => {
                    if let Ok(Some(dep)) = self.discover_module(
                        loader,
                        cfg,
                        &resolved.source_path,
                        Some(dep_path),
                        visited,
                        false,
                    ) {
                        direct_deps.push(dep);
                    }
                }
                ResolvedSourceImportKind::Module => {
                    self.source_paths.entry(dep_path.clone()).or_insert(resolved.source_path);
                    direct_deps.push(dep_path);
                }
            }
        }
        self.source_dependencies
            .entry(module_path.clone())
            .or_default()
            .extend(direct_deps.iter().cloned());

        if !is_inlined_source_module(source_path) {
            let node = ModuleNode {
                module_path: module_path.clone(),
                source_path: source_path.to_path_buf(),
                dependencies: direct_deps,
                codegen_elements: CodegenElements::from_program(&ast),
            };
            self.nodes.insert(module_path.clone(), node);
        }
        Ok(Some(module_path))
    }

    /// The compiled modules that `node` imports.
    fn compiled_dependencies<'a>(
        &'a self,
        node: &'a ModuleNode,
    ) -> impl Iterator<Item = &'a ModuleNode> {
        node.dependencies.iter().filter_map(|dep| self.nodes.get(dep))
    }

    /// Groups the modules so that each one's dependencies are in earlier
    /// layers; the members of an import cycle share a layer.
    fn topological_layers(&self) -> Vec<Vec<&ModuleNode>> {
        let mut layering = Layering {
            graph: self,
            visited: HashMap::default(),
            open: Vec::new(),
            layer_of: HashMap::default(),
        };
        for node in self.nodes.values() {
            if !layering.visited.contains_key(node.module_path.as_str()) {
                layering.visit(node);
            }
        }
        let mut layers =
            vec![Vec::new(); layering.layer_of.values().map(|layer| layer + 1).max().unwrap_or(0)];
        for node in self.nodes.values() {
            layers[layering.layer_of[node.module_path.as_str()]].push(node);
        }
        for layer in &mut layers {
            layer.sort_by_key(|node| (&node.source_path, &node.module_path));
        }
        layers
    }

    fn cache_dependency_hashes(
        &self,
        loader: &ModuleLoader,
        node: &ModuleNode,
        module_keys: &HashMap<String, CacheKey>,
    ) -> Result<Vec<(String, String)>, String> {
        let mut names = reachable(&node.module_path, |name| {
            self.source_dependencies.get(name).into_iter().flatten()
        });
        names.remove(node.module_path.as_str());
        names.extend(node.dependencies.iter().map(String::as_str));
        names
            .into_iter()
            .map(|dependency| {
                let key = module_keys.get(dependency).cloned().or_else(|| {
                    let path = self.source_paths.get(dependency)?;
                    loader.compute_cache_key(path, &[])
                });
                let key = key.ok_or_else(|| {
                    msg::cache_dependency_key_failed(dependency, &node.module_path)
                })?;
                Ok((dependency.to_string(), key.hash_hex))
            })
            .collect()
    }
}

// ===========================================================================
// Build Progress Visualizer
// ===========================================================================

#[derive(Clone, Copy)]
enum ModuleStatus {
    Building,
    Done { cached: bool, duration: Duration },
    Failed,
}

/// Live build tree in the style of nix-output-monitor: each module's
/// dependencies are listed above it, and a footer totals the statuses.
/// Non-terminal and verbose output keep one line per module instead.
pub struct BuildProgress {
    total_steps: usize,
    completed: AtomicUsize,
    is_terminal: bool,
    enabled: bool,
    verbose: bool,
    start_time: Instant,
    state: Mutex<TreeState>,
}

struct TreeState {
    roots: Vec<String>,
    /// The drawn modules and the drawn modules each depends on.
    deps: HashMap<String, Vec<String>>,
    /// Modules without a status are waiting.
    status: HashMap<String, ModuleStatus>,
    linking: Option<String>,
    summary: Option<String>,
    drawn_lines: usize,
}

impl TreeState {
    fn closure<'a>(&'a self, name: &'a str) -> BTreeSet<&'a str> {
        reachable(name, |name| self.deps.get(name).into_iter().flatten())
    }

    /// True when the module and everything it depends on are done.
    fn finished(&self, name: &str) -> bool {
        let done = |name: &&str| matches!(self.status.get(*name), Some(ModuleStatus::Done { .. }));
        self.closure(name).iter().all(done)
    }
}

/// One drawn tree row. Failed rows are kept when the tree is clipped.
struct TreeLine {
    text: String,
    failed: bool,
}

impl BuildProgress {
    /// `root_inputs` name the build targets; they are the tree's top nodes.
    /// `with_dependencies` is false when the parallel executor will not run, so
    /// dependencies never report progress and are left out of the tree.
    pub fn new(
        graph: &DependencyGraph,
        root_inputs: &[PathBuf],
        total_steps: usize,
        enabled: bool,
        verbose: bool,
        with_dependencies: bool,
    ) -> Self {
        use std::io::IsTerminal;
        let inputs: Vec<PathBuf> = root_inputs.iter().map(|p| canonical(p)).collect();
        let mut roots: Vec<String> = graph
            .nodes
            .values()
            .filter(|node| inputs.contains(&canonical(&node.source_path)))
            .map(|node| node.module_path.clone())
            .collect();
        roots.sort();
        let drawn = |name: &String| {
            graph.nodes.contains_key(name) && (with_dependencies || roots.contains(name))
        };
        let deps = graph
            .nodes
            .values()
            .filter(|node| drawn(&node.module_path))
            .map(|node| {
                let dependencies =
                    node.dependencies.iter().filter(|dep| with_dependencies && drawn(dep));
                (node.module_path.clone(), dependencies.cloned().collect())
            })
            .collect();
        Self {
            total_steps,
            completed: AtomicUsize::new(0),
            is_terminal: std::io::stderr().is_terminal(),
            enabled,
            verbose,
            start_time: Instant::now(),
            state: Mutex::new(TreeState {
                roots,
                deps,
                status: HashMap::default(),
                linking: None,
                summary: None,
                drawn_lines: 0,
            }),
        }
    }

    /// The tree needs a terminal with room for a header, a footer, one tree row,
    /// and the cursor's row. A shorter terminal falls back to line output.
    fn tree_mode(&self) -> bool {
        const MIN_ROWS: usize = 6;
        self.is_terminal
            && !self.verbose
            && terminal_size().is_none_or(|(rows, _)| rows >= MIN_ROWS)
    }

    fn reporting(&self) -> bool {
        self.enabled || self.verbose
    }

    /// Records a module's status in every mode, and redraws when drawing the tree.
    /// Line output abandons the frame, so a terminal that grows back to a tree
    /// draws a new frame below the lines instead of erasing them, and still
    /// shows the right states.
    fn record(&self, module_name: &str, status: ModuleStatus) {
        let mut state = self.state.lock().unwrap();
        state.status.insert(module_name.to_string(), status);
        if self.tree_mode() {
            self.redraw(&mut state);
        } else {
            state.drawn_lines = 0;
        }
    }

    pub fn on_start(&self, module_name: &str, elements: &CodegenElements) {
        if !self.reporting() {
            return;
        }
        self.record(module_name, ModuleStatus::Building);
        if self.verbose {
            let current = (self.completed.load(Ordering::Relaxed) + 1).min(self.total_steps);
            eprintln!(
                "{} {} {} ({})",
                self.step_prefix(current).dimmed(),
                "compiling".bold().cyan(),
                module_name.bold(),
                elements.summary().dimmed()
            );
        }
    }

    pub fn on_finish(
        &self,
        module_name: &str,
        elements: &CodegenElements,
        cached: bool,
        duration: Duration,
    ) {
        let current = self.completed.fetch_add(1, Ordering::Relaxed) + 1;
        if !self.reporting() {
            return;
        }
        self.record(module_name, ModuleStatus::Done { cached, duration });
        if self.tree_mode() {
            return;
        }
        let label = if cached {
            "[cached]".bold().green().to_string()
        } else {
            format!("{} in {:.1?}", "compiled".bold().green(), duration)
        };
        let summary = if self.verbose { elements.summary() } else { elements.brief_summary() };
        eprintln!(
            "{} {} {} ({})",
            self.step_prefix(current).dimmed(),
            label,
            module_name.bold(),
            summary.dimmed()
        );
    }

    /// Marks a module whose compile failed, so the tree shows the failure.
    pub fn on_fail(&self, module_name: &str) {
        if self.enabled {
            self.record(module_name, ModuleStatus::Failed);
        }
    }

    /// Prints diagnostic text that a tree redraw must not erase. With a live tree,
    /// the frame is cleared, the text is written, and the next frame is drawn
    /// below it, all under the lock every redraw takes. Workers compiling in
    /// parallel can therefore not move the cursor into the middle of the text.
    pub fn print_diagnostic(&self, text: &str) {
        if !(self.enabled && self.tree_mode()) {
            eprintln!("{text}");
            return;
        }
        let mut state = self.state.lock().unwrap();
        if state.drawn_lines > 0 {
            eprint!("\x1b[{}F\x1b[J", state.drawn_lines);
        }
        eprintln!("{text}");
        state.drawn_lines = 0;
        self.redraw(&mut state);
    }

    pub fn on_link(&self, target_path: &Path) {
        let current = self.completed.fetch_add(1, Ordering::Relaxed) + 1;
        if !self.reporting() {
            return;
        }
        let target = target_path.display().to_string();
        if self.tree_mode() {
            let mut state = self.state.lock().unwrap();
            state.linking = Some(target);
            self.redraw(&mut state);
            return;
        }
        eprintln!(
            "{} {} {}",
            self.step_prefix(current).dimmed(),
            "linking".bold().magenta(),
            target.bold()
        );
    }

    pub fn on_complete(
        &self,
        modules: usize,
        elements: &CodegenElements,
        cached: usize,
        compiled: usize,
    ) {
        if !self.reporting() {
            return;
        }
        let summary = if self.verbose { elements.summary() } else { elements.brief_summary() };
        let elapsed = self.start_time.elapsed();
        let text = format!(
            "Finished in {elapsed:.2?} ({modules} modules, {summary}, {cached} cached, {compiled} compiled)"
        );
        if self.tree_mode() {
            let mut state = self.state.lock().unwrap();
            state.linking = None;
            state.summary = Some(text);
            self.redraw(&mut state);
            return;
        }
        eprintln!("{}", text.bold().green());
    }

    fn step_prefix(&self, current: usize) -> String {
        let total = self.total_steps;
        let percent = (current * 100).checked_div(total).unwrap_or(100);
        format!("[{:>2}/{:<2}] {:>3}%", current.min(total), total, percent.min(100))
    }

    /// Rewrites the tree in place. Called under the state lock so that events
    /// from parallel compile workers cannot interleave.
    fn redraw(&self, state: &mut TreeState) {
        // A frame taller than the terminal cannot be erased, and a line wider than
        // it wraps and miscounts rows; either leaves copies in scrollback. Leave
        // room for the header, the footer, and the cursor's row.
        let size = terminal_size();
        let max_tree_lines = size.map_or(20, |(rows, _)| rows.saturating_sub(3).max(3));
        let mut lines = self.render(state, max_tree_lines);
        if let Some((_, columns)) = size {
            lines = lines.iter().map(|line| clip_line(line, columns)).collect();
        }
        let mut out = String::new();
        if state.drawn_lines > 0 {
            out.push_str(&format!("\x1b[{}F\x1b[J", state.drawn_lines));
        }
        for line in &lines {
            out.push_str(line);
            out.push('\n');
        }
        state.drawn_lines = lines.len();
        eprint!("{out}");
        let _ = std::io::Write::flush(&mut std::io::stderr());
    }

    fn render(&self, state: &TreeState, max_tree_lines: usize) -> Vec<String> {
        let mut emitted = HashSet::default();
        let mut tree: Vec<TreeLine> = Vec::new();
        // Roots first so their dependencies sit above them. Units no root reaches
        // are listed after them, but only while unfinished; the footer counts the rest.
        let mut unreached: Vec<&String> =
            state.deps.keys().filter(|name| !state.roots.contains(name)).collect();
        unreached.sort();
        unreached.retain(|name| !state.finished(name));
        for name in state.roots.iter().chain(unreached) {
            self.push_subtree(state, name, "", "", "", &mut emitted, &mut tree);
        }

        let mut lines = vec![format!("{}", "┏━ Dependency Graph".bold())];
        if tree.len() > max_tree_lines {
            // Hide the oldest rows first, but never a failed one: the footer counts
            // failures, and the tree must still say which module failed.
            let failed = tree.iter().filter(|line| line.failed).count();
            let mut spare = max_tree_lines.saturating_sub(1).saturating_sub(failed);
            let total = tree.len();
            tree.reverse();
            tree.retain(|line| {
                let keep = line.failed || spare > 0;
                spare -= usize::from(!line.failed && keep);
                keep
            });
            tree.reverse();
            lines.push(format!("┃ … {} more", total - tree.len()));
        }
        lines.extend(tree.into_iter().map(|line| line.text));

        let (mut building, mut done, mut failed) = (0, 0, 0);
        for status in state.status.values() {
            match status {
                ModuleStatus::Building => building += 1,
                ModuleStatus::Done { .. } => done += 1,
                ModuleStatus::Failed => failed += 1,
            }
        }
        let waiting = state.deps.len().saturating_sub(building + done + failed);
        lines.push(if let Some(summary) = &state.summary {
            format!("┗━ {}", summary.bold().green())
        } else if let Some(target) = &state.linking {
            format!("┗━ {} {}", "linking".bold().magenta(), target.bold())
        } else {
            format!(
                "┗━ building {building}  done {done}  waiting {waiting}  failed {failed}  elapsed {:.1?}",
                self.start_time.elapsed()
            )
        });
        lines
    }

    /// Appends a module's dependencies, then the module itself. A module whose
    /// whole dependency closure is finished is drawn as one collapsed line.
    #[expect(clippy::too_many_arguments, reason = "the recursion's position in the tree")]
    fn push_subtree(
        &self,
        state: &TreeState,
        name: &str,
        prefix: &str,
        connector: &str,
        child_prefix: &str,
        emitted: &mut HashSet<String>,
        out: &mut Vec<TreeLine>,
    ) {
        if !emitted.insert(name.to_string()) {
            return;
        }
        let collapsed = !connector.is_empty() && state.finished(name);
        let deps = match state.deps.get(name) {
            Some(deps) if !collapsed => deps.as_slice(),
            _ => &[],
        };
        for (index, dep) in deps.iter().enumerate() {
            let (dep_connector, indent) =
                if index + 1 == deps.len() { ("└─ ", "   ") } else { ("├─ ", "│  ") };
            let next_prefix = format!("{child_prefix}{indent}");
            self.push_subtree(state, dep, child_prefix, dep_connector, &next_prefix, emitted, out);
        }
        let hidden = if collapsed { state.closure(name).len() - 1 } else { 0 };
        let status = state.status.get(name).copied();
        // The tree redraws on build events, so the spinner advances as
        // modules start and finish.
        let tick = (self.start_time.elapsed().as_millis() / 80) as usize;
        let mut text = format!(
            "┃ {prefix}{connector}{}",
            node_text(status, name, SPINNER_FRAMES[tick % SPINNER_FRAMES.len()])
        );
        if hidden > 0 {
            text.push_str(&format!(" (+{hidden} done)").dimmed().to_string());
        }
        out.push(TreeLine { text, failed: matches!(status, Some(ModuleStatus::Failed)) });
    }
}

/// Braille frames for a module that is compiling.
const SPINNER_FRAMES: [&str; 10] = ["⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"];

/// One tree line's module text: a status mark, the name, and the duration or cache state.
fn node_text(status: Option<ModuleStatus>, name: &str, spinner: &str) -> String {
    match status {
        None => format!("{} {}", "[ ]".dimmed(), name.dimmed()),
        Some(ModuleStatus::Building) => format!("{} {}", spinner.yellow().bold(), name.bold()),
        Some(ModuleStatus::Done { cached: true, .. }) => {
            format!("{} {name} {}", "[x]".green(), "cached".dimmed())
        }
        Some(ModuleStatus::Done { duration, .. }) => {
            format!("{} {name} {}", "[x]".green(), format!("{duration:.1?}").dimmed())
        }
        Some(ModuleStatus::Failed) => format!("{} {}", "[!]".red().bold(), name.bold()),
    }
}

/// Rows and columns of the terminal on stderr, when it can be queried.
#[cfg(unix)]
fn terminal_size() -> Option<(usize, usize)> {
    // SAFETY: TIOCGWINSZ only writes a `winsize` into the struct passed to it.
    let size = unsafe {
        let mut size: libc::winsize = std::mem::zeroed();
        if libc::ioctl(libc::STDERR_FILENO, libc::TIOCGWINSZ, &mut size) != 0 {
            return None;
        }
        size
    };
    (size.ws_row > 0 && size.ws_col > 0).then_some((size.ws_row as usize, size.ws_col as usize))
}

#[cfg(not(unix))]
fn terminal_size() -> Option<(usize, usize)> {
    None
}

/// Cuts `line` to `width` visible characters and marks the cut with `…`. Color
/// sequences are kept whole and do not count toward the width.
fn clip_line(line: &str, width: usize) -> String {
    let (mut out, mut visible, mut escape) = (String::new(), 0, false);
    for c in line.chars() {
        if escape || c == '\x1b' {
            escape = !c.is_ascii_alphabetic();
            out.push(c);
        } else {
            visible += 1;
            if visible < width {
                out.push(c);
            }
        }
    }
    if visible <= width {
        return line.to_string();
    }
    out + "…\x1b[0m"
}

// ===========================================================================
// Parallel Build Graph Executor
// ===========================================================================

/// Modules taken from the cache and compiled by [`build_dependencies`].
#[derive(Debug, Default)]
pub struct BuildCounts {
    pub cached: usize,
    pub compiled: usize,
}

/// Brings every module of the graph except the root inputs into the cache,
/// a layer at a time.
pub fn build_dependencies(
    graph: &DependencyGraph,
    loader: &ModuleLoader,
    store: &CacheStore,
    jobs: usize,
    progress: &BuildProgress,
    root_inputs: &[PathBuf],
) -> Result<BuildCounts, Vec<String>> {
    let jobs = match jobs {
        0 => std::thread::available_parallelism().map_or(4, |n| n.get()),
        jobs => jobs,
    };
    let pool = rayon::ThreadPoolBuilder::new()
        .num_threads(jobs)
        .stack_size(crate::driver::STACK_BYTES)
        .build()
        .map_err(|e| vec![format!("failed to initialize worker thread pool: {e}")])?;
    let roots: Vec<PathBuf> = root_inputs.iter().map(|root| canonical(root)).collect();
    let mut counts = BuildCounts::default();
    let mut errors = Vec::new();

    pool.install(|| {
        let mut module_keys: HashMap<String, CacheKey> = HashMap::default();
        for layer in graph.topological_layers() {
            if !errors.is_empty() {
                break;
            }
            // Compute dependency-aware cache keys and keep the misses.
            let mut misses = Vec::new();
            for node in layer {
                let key =
                    graph.cache_dependency_hashes(loader, node, &module_keys).and_then(|hashes| {
                        loader.compute_cache_key(&node.source_path, &hashes).ok_or_else(|| {
                            format!(
                                "failed to compute cache key for {}",
                                node.source_path.display()
                            )
                        })
                    });
                let key = match key {
                    Ok(key) => key,
                    Err(error) => {
                        errors.push(error);
                        continue;
                    }
                };
                loader.record_computed_cache_key(&node.source_path, key.clone());
                module_keys.insert(node.module_path.clone(), key.clone());
                if roots.contains(&canonical(&node.source_path)) {
                    continue;
                }
                if store.get(&key).is_some() {
                    counts.cached += 1;
                    progress.on_finish(
                        &node.module_path,
                        &node.codegen_elements,
                        true,
                        Duration::ZERO,
                    );
                } else {
                    misses.push((node, key));
                }
            }

            let failed = AtomicBool::new(!errors.is_empty());
            let results: Vec<Result<CachedModule, String>> = misses
                .par_iter()
                .filter_map(|(node, key)| {
                    if failed.load(Ordering::Relaxed) {
                        return None;
                    }
                    let started = Instant::now();
                    progress.on_start(&node.module_path, &node.codegen_elements);
                    let result = compile_module(loader, store, progress, node, key);
                    match result {
                        Ok(_) => {
                            let elapsed = started.elapsed();
                            progress.on_finish(
                                &node.module_path,
                                &node.codegen_elements,
                                false,
                                elapsed,
                            );
                        }
                        Err(_) => {
                            failed.store(true, Ordering::Relaxed);
                            progress.on_fail(&node.module_path);
                        }
                    }
                    Some(result)
                })
                .collect();
            for result in results {
                match result {
                    Ok(_) => counts.compiled += 1,
                    Err(error) => errors.push(error),
                }
            }
        }
    });

    if errors.is_empty() { Ok(counts) } else { Err(errors) }
}

fn compile_module(
    loader: &ModuleLoader,
    store: &CacheStore,
    progress: &BuildProgress,
    node: &ModuleNode,
    key: &CacheKey,
) -> Result<CachedModule, String> {
    let path = &node.source_path;
    let src = loader
        .vfs
        .read_to_string(path)
        .map_err(|e| format!("failed to read {}: {e}", path.display()))?;
    // Warnings belong to the build that has the module as its input.
    let warnings = WarningConfig {
        unused_variables: false,
        unused_parameters: false,
        unreachable_code: false,
        unsafe_operations: false,
        warnings_as_errors: false,
    };
    let options = FrontendOptions {
        entry_import: false,
        module: true,
        test_harness: false,
        warnings,
        tooling: None,
    };
    let mut unit = frontend::analyze(path, &src, loader, &options);
    let native_libs = match crate::unit::native_libs(&unit) {
        Ok(libs) if !unit.has_errors() => libs,
        result => {
            let error = result.err().map(|error| Diagnostic::error(error.span, error.message));
            let sources = &unit.sources;
            let found = unit.diagnostics.iter().chain(error.as_ref());
            found.for_each(|error| progress.print_diagnostic(&error.render(sources)));
            return Err(format!("errors in {}", path.display()));
        }
    };

    let temp_o =
        std::env::temp_dir().join(format!("par_mod_{}_{}.o", std::process::id(), key.hash_hex));
    let build = &loader.build;
    let module = ModuleUnit {
        names: (node.module_path.clone(), node.module_path.clone()),
        source: (path, &src),
        target: &build.target,
        code: ModuleCodeArtifacts { has_static_library: true, has_shared_library: false },
        native_libs,
        shares_globals: true,
        tree_shake: false,
        codegen: CodegenOptions {
            target: &build.target,
            opt_level: build.opt_level.as_deref(),
            debug_info: build.debug_info,
            leak_check: build.leak_check,
            sanitize: build.sanitize,
            // Backtrace tables are process-global: on ELF only the entry
            // object's copy survives, and COFF cannot merge them.
            emit_bt_tables: false,
            inline_global_owner: Some(path),
            split: false,
        },
    };
    let emitted = crate::unit::emit_module(&mut unit, module, &temp_o).map_err(|e| {
        progress.print_diagnostic(&match e.span {
            Some(span) => crate::diagnostics::render(
                &unit.sources,
                span,
                &e.message,
                crate::diagnostics::Severity::Error,
            ),
            None => format!("error: {}", e.message),
        });
        format!("LLVM codegen error in {}: {}", path.display(), e.message)
    })?;
    let agm_bytes =
        emitted.artifact.to_bytes().map_err(|e| format!("failed to encode .agm: {e}"))?;

    let obj_bytes =
        std::fs::read(&temp_o).map_err(|e| format!("failed to read temp object: {e}"))?;
    let _ = std::fs::remove_file(&temp_o);
    store.put(key, &agm_bytes, &obj_bytes).map_err(|e| format!("failed to write cache: {e}"))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn layers(edges: &[(&str, &[&str])]) -> Vec<Vec<String>> {
        let mut graph = DependencyGraph::default();
        for (name, dependencies) in edges {
            let node = ModuleNode {
                module_path: name.to_string(),
                source_path: PathBuf::from(format!("{name}.ag")),
                dependencies: dependencies.iter().map(|dep| dep.to_string()).collect(),
                codegen_elements: CodegenElements::default(),
            };
            graph.nodes.insert(name.to_string(), node);
        }
        let names =
            |layer: &Vec<&ModuleNode>| layer.iter().map(|node| node.module_path.clone()).collect();
        graph.topological_layers().iter().map(names).collect()
    }

    #[test]
    fn a_module_comes_after_all_it_imports_and_a_cycle_shares_a_layer() {
        let found = layers(&[
            ("app", &["x", "leaf", "not_compiled"]),
            ("x", &["y"]),
            ("y", &["z", "base"]),
            ("z", &["x", "z"]),
            ("base", &["leaf"]),
            ("leaf", &[]),
            ("other", &[]),
        ]);
        assert_eq!(found, [vec!["leaf", "other"], vec!["base"], vec!["x", "y", "z"], vec!["app"]]);
        assert!(layers(&[]).is_empty());
    }

    #[test]
    fn a_module_that_another_compiler_cached_meanwhile_is_not_imported_into_itself() {
        let dir = std::env::temp_dir().join(format!("agc-own-artifact-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let path = dir.join("own.ag");
        std::fs::write(
            &path,
            "import user;\ni64 one() { return 1; }\ni64 two() { return one() + both(); }\n",
        )
        .unwrap();
        std::fs::write(dir.join("user.ag"), "import own;\ni64 both() { return one(); }\n").unwrap();
        let store = std::sync::Arc::new(CacheStore::with_dir(dir.join("cache")).unwrap());
        let mut loader = ModuleLoader::new();
        loader.cache_store = Some(store.clone());
        let key = loader.compute_cache_key(&path, &[]).unwrap();
        let node = ModuleNode {
            module_path: "own".to_string(),
            source_path: path,
            dependencies: vec!["user".to_string()],
            codegen_elements: CodegenElements::default(),
        };
        let progress = BuildProgress::new(&DependencyGraph::default(), &[], 1, false, false, false);
        for state in ["not cached", "cached"] {
            let compiled = compile_module(&loader, &store, &progress, &node, &key);
            assert!(compiled.is_ok(), "{state}: {:?}", compiled.err());
        }
        std::fs::remove_dir_all(dir).ok();
    }
}
