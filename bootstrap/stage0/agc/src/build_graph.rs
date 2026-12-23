//! Parallel Module Dependency Graph & Build Scheduler.
//!
//! Constructs a directed acyclic graph (DAG) of module dependencies, resolves
//! cache hits vs misses, and executes independent module compilations concurrently
//! using a Rayon thread pool with thread-isolated LLVM contexts.

use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

use rayon::prelude::*;
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use crate::cache_store::{CacheKey, CacheStore, CachedModule};
use crate::diagnostics::messages as msg;
use crate::module_loader::{ModuleLoader, ResolvedSourceImportKind};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct CodegenElements {
    pub functions: usize,
    pub methods: usize,
    pub structs: usize,
    pub enums: usize,
    pub globals: usize,
    pub traits: usize,
    pub type_aliases: usize,
}

impl CodegenElements {
    pub fn from_program(program: &crate::parser::ast::Program) -> Self {
        let mut elements = Self::default();
        for item in &program.items {
            match &item.kind {
                crate::parser::ast::ItemKind::Function(_) => elements.functions += 1,
                crate::parser::ast::ItemKind::Struct(_) => elements.structs += 1,
                crate::parser::ast::ItemKind::Enum(_) => elements.enums += 1,
                crate::parser::ast::ItemKind::GlobalVariable(_) => elements.globals += 1,
                crate::parser::ast::ItemKind::Trait(_) => elements.traits += 1,
                crate::parser::ast::ItemKind::TypeAlias(_) => elements.type_aliases += 1,
                crate::parser::ast::ItemKind::Impl(impl_item) => {
                    elements.methods += impl_item.items.len();
                }
                _ => {}
            }
        }
        elements
    }

    pub fn total(&self) -> usize {
        self.functions
            + self.methods
            + self.structs
            + self.enums
            + self.globals
            + self.traits
            + self.type_aliases
    }

    pub fn add(&mut self, other: &Self) {
        self.functions += other.functions;
        self.methods += other.methods;
        self.structs += other.structs;
        self.enums += other.enums;
        self.globals += other.globals;
        self.traits += other.traits;
        self.type_aliases += other.type_aliases;
    }

    pub fn summary(&self) -> String {
        let total = self.total();
        let mut parts = Vec::new();
        if self.functions > 0 {
            parts.push(format!("{} fns", self.functions));
        }
        if self.methods > 0 {
            parts.push(format!("{} methods", self.methods));
        }
        if self.structs > 0 {
            parts.push(format!("{} structs", self.structs));
        }
        if self.enums > 0 {
            parts.push(format!("{} enums", self.enums));
        }
        if self.globals > 0 {
            parts.push(format!("{} globals", self.globals));
        }
        if self.traits > 0 {
            parts.push(format!("{} traits", self.traits));
        }
        if parts.is_empty() {
            format!("{total} items")
        } else {
            format!("{total} items ({})", parts.join(", "))
        }
    }

    pub fn brief_summary(&self) -> String {
        let total = self.total();
        if total == 1 {
            "1 item".to_string()
        } else {
            format!("{total} items")
        }
    }
}

pub fn is_inlined_source_module(source_path: &Path) -> bool {
    // Normalize separators: Windows paths use backslashes and would never
    // match the "std/" checks below, silently flipping every std import into
    // an .agm signature lookup (whose exports lack transitive symbols).
    let p_str = source_path.to_str().unwrap_or("").replace('\\', "/");
    if !p_str.contains("std/") {
        return false;
    }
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
    let is_cacheable_std = p_str.ends_with("std/math.ag")
        || p_str.ends_with("std/math_int.ag")
        || p_str.ends_with("std/cpu.ag")
        || p_str.ends_with("std/hash.ag")
        || p_str.ends_with("std/bytes.ag")
        || p_str.ends_with("std/cffi.ag");
    !is_cacheable_std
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
    source_dependencies: HashMap<String, Vec<String>>,
}

impl DependencyGraph {
    pub fn new() -> Self {
        Self {
            nodes: HashMap::default(),
            source_paths: HashMap::default(),
            source_dependencies: HashMap::default(),
        }
    }

    pub fn total_codegen_elements(&self) -> CodegenElements {
        let mut total = CodegenElements::default();
        for node in self.nodes.values() {
            total.add(&node.codegen_elements);
        }
        total
    }

    pub fn display_graph(&self) {
        use owo_colors::OwoColorize;

        let total_elem = self.total_codegen_elements();
        eprintln!(
            "{} ({} modules, {})",
            "Module Build Graph".bold().cyan(),
            self.nodes.len().to_string().bold(),
            total_elem.summary().dimmed(),
        );

        let layers = match self.topological_layers() {
            Ok(l) => l,
            Err(_) => {
                for (name, node) in &self.nodes {
                    eprintln!(
                        "  • {} ({})",
                        name.bold(),
                        node.codegen_elements.summary().dimmed()
                    );
                }
                return;
            }
        };

        for (layer_idx, layer) in layers.iter().enumerate() {
            let layer_title = format!("Layer {layer_idx}");
            eprintln!("  {}", layer_title.bold().yellow());
            for (idx, mod_name) in layer.iter().enumerate() {
                let is_last = idx + 1 == layer.len();
                let prefix = if is_last {
                    "    └── "
                } else {
                    "    ├── "
                };
                let node = self.nodes.get(mod_name);
                let elem_str = node
                    .map(|n| format!(" ({})", n.codegen_elements.summary()))
                    .unwrap_or_default();
                let deps_str = node
                    .filter(|n| !n.dependencies.is_empty())
                    .map(|n| format!(" [deps: {}]", n.dependencies.join(", ")))
                    .unwrap_or_default();

                eprintln!(
                    "{}{}{}{}",
                    prefix.dimmed(),
                    mod_name.bold().green(),
                    elem_str.dimmed(),
                    deps_str.dimmed()
                );
            }
        }
        eprintln!();
    }

    /// Recursively discovers all transitive module dependencies starting from the root inputs.
    pub fn build(loader: &ModuleLoader, root_inputs: &[PathBuf]) -> Result<Self, String> {
        let mut graph = Self::new();
        let mut visited = HashSet::default();

        for input in root_inputs {
            graph.discover_module(loader, input, None, &mut visited, true)?;
        }

        Ok(graph)
    }

    fn discover_module(
        &mut self,
        loader: &ModuleLoader,
        source_path: &Path,
        module_path: Option<String>,
        visited: &mut HashSet<PathBuf>,
        allow_entry_import: bool,
    ) -> Result<Option<String>, String> {
        let canonical =
            std::fs::canonicalize(source_path).unwrap_or_else(|_| source_path.to_path_buf());
        if !visited.insert(canonical.clone()) {
            if let Some(module_path) = &module_path {
                self.source_paths
                    .entry(module_path.clone())
                    .or_insert_with(|| source_path.to_path_buf());
            }
            return Ok(module_path);
        }

        let src = match crate::build_record::read_to_string(source_path) {
            Ok(s) => s,
            Err(_) => return Ok(None),
        };

        let file_id = crate::lexer::register_source(&source_path.display().to_string(), &src);
        let tokens = match crate::lexer::lex_with_source(&src, file_id) {
            Ok(t) => t,
            Err(errors) => {
                for error in &errors {
                    eprintln!(
                        "{}",
                        crate::diagnostics::render(
                            error.span,
                            &error.kind.to_string(),
                            crate::diagnostics::Severity::Error,
                        )
                    );
                }
                return Err(format!("lexer error in {}", source_path.display()));
            }
        };

        let mut parser =
            crate::parser::Parser::new_with_source(tokens, source_path.display().to_string());
        let (ast, errors) = parser.parse_program();
        if !errors.is_empty() {
            for error in &errors {
                eprintln!(
                    "{}",
                    crate::diagnostics::render(
                        *error.span(),
                        &error.to_string(),
                        crate::diagnostics::Severity::Error,
                    )
                );
            }
            return Err(format!("syntax error in {}", source_path.display()));
        }
        let codegen_elements = CodegenElements::from_program(&ast);

        let current_module_path = module_path.unwrap_or_else(|| {
            source_path
                .file_stem()
                .and_then(|s| s.to_str())
                .unwrap_or("main")
                .to_string()
        });
        self.source_paths
            .insert(current_module_path.clone(), source_path.to_path_buf());

        let mut direct_deps = Vec::new();
        for item in &ast.items {
            let crate::parser::ast::ItemKind::Import(import_item) = &item.kind else {
                continue;
            };
            let (dep_path_str, dep_import_path) = crate::parser::import_hook::effective_import_path(
                &import_item.path,
                allow_entry_import,
            );
            if let Some(resolved) =
                loader.find_source_import(&dep_import_path, source_path.parent())
            {
                match resolved.kind {
                    ResolvedSourceImportKind::File => {
                        if let Ok(Some(dep_mod)) = self.discover_module(
                            loader,
                            &resolved.source_path,
                            Some(dep_path_str.clone()),
                            visited,
                            false,
                        ) {
                            direct_deps.push(dep_mod);
                        }
                    }
                    ResolvedSourceImportKind::Module => {
                        self.source_paths
                            .entry(dep_path_str.clone())
                            .or_insert(resolved.source_path);
                        direct_deps.push(dep_path_str);
                    }
                }
            }
        }

        let recorded_deps = self
            .source_dependencies
            .entry(current_module_path.clone())
            .or_default();
        recorded_deps.extend(direct_deps.iter().cloned());
        recorded_deps.sort();
        recorded_deps.dedup();

        if is_inlined_source_module(source_path) {
            return Ok(Some(current_module_path));
        }

        self.nodes.insert(
            current_module_path.clone(),
            ModuleNode {
                module_path: current_module_path.clone(),
                source_path: source_path.to_path_buf(),
                dependencies: direct_deps,
                codegen_elements,
            },
        );

        Ok(Some(current_module_path))
    }

    /// Finds all strongly connected components (SCCs) using Tarjan's algorithm.
    /// Components and their members are normalized so scheduling is independent
    /// of hash-map iteration and dependency discovery order.
    pub fn strongly_connected_components(&self) -> Vec<Vec<String>> {
        let mut index = 0usize;
        let mut stack = Vec::new();
        let mut indices: HashMap<String, usize> = HashMap::default();
        let mut lowlink: HashMap<String, usize> = HashMap::default();
        let mut on_stack: HashSet<String> = HashSet::default();
        let mut sccs = Vec::new();

        for node_name in self.nodes.keys() {
            if !indices.contains_key(node_name) {
                self.strongconnect(
                    node_name,
                    &mut index,
                    &mut stack,
                    &mut indices,
                    &mut lowlink,
                    &mut on_stack,
                    &mut sccs,
                );
            }
        }

        for scc in &mut sccs {
            scc.sort();
        }
        sccs.sort_by(|left, right| left[0].cmp(&right[0]));
        sccs
    }

    fn strongconnect(
        &self,
        node_name: &str,
        index: &mut usize,
        stack: &mut Vec<String>,
        indices: &mut HashMap<String, usize>,
        lowlink: &mut HashMap<String, usize>,
        on_stack: &mut HashSet<String>,
        sccs: &mut Vec<Vec<String>>,
    ) {
        indices.insert(node_name.to_string(), *index);
        lowlink.insert(node_name.to_string(), *index);
        *index += 1;
        stack.push(node_name.to_string());
        on_stack.insert(node_name.to_string());

        if let Some(node) = self.nodes.get(node_name) {
            for dep in &node.dependencies {
                if self.nodes.contains_key(dep) {
                    if !indices.contains_key(dep) {
                        self.strongconnect(dep, index, stack, indices, lowlink, on_stack, sccs);
                        let dep_low = lowlink[dep];
                        let cur_low = lowlink.get_mut(node_name).unwrap();
                        *cur_low = (*cur_low).min(dep_low);
                    } else if on_stack.contains(dep) {
                        let dep_idx = indices[dep];
                        let cur_low = lowlink.get_mut(node_name).unwrap();
                        *cur_low = (*cur_low).min(dep_idx);
                    }
                }
            }
        }

        if lowlink[node_name] == indices[node_name] {
            let mut scc = Vec::new();
            while let Some(w) = stack.pop() {
                on_stack.remove(&w);
                scc.push(w.clone());
                if w == node_name {
                    break;
                }
            }
            sccs.push(scc);
        }
    }

    /// Computes topological concurrency layers for parallel execution using the condensation DAG.
    /// Each layer contains modules whose dependencies have been satisfied in prior layers.
    pub fn topological_layers(&self) -> Result<Vec<Vec<String>>, String> {
        let sccs = self.strongly_connected_components();
        let mut node_to_scc: HashMap<String, usize> = HashMap::default();
        for (scc_idx, scc) in sccs.iter().enumerate() {
            for node in scc {
                node_to_scc.insert(node.clone(), scc_idx);
            }
        }

        let mut scc_in_degree: HashMap<usize, usize> = HashMap::default();
        let mut scc_dependents: HashMap<usize, HashSet<usize>> = HashMap::default();

        for (scc_idx, scc) in sccs.iter().enumerate() {
            scc_in_degree.entry(scc_idx).or_insert(0);
            for node in scc {
                if let Some(node_item) = self.nodes.get(node) {
                    for dep in &node_item.dependencies {
                        if let Some(&dep_scc) = node_to_scc.get(dep) {
                            if dep_scc != scc_idx
                                && scc_dependents.entry(dep_scc).or_default().insert(scc_idx)
                            {
                                *scc_in_degree.entry(scc_idx).or_insert(0) += 1;
                            }
                        }
                    }
                }
            }
        }

        let mut layers = Vec::new();
        let mut current_sccs: Vec<usize> = scc_in_degree
            .iter()
            .filter(|&(_, deg)| *deg == 0)
            .map(|(&idx, _)| idx)
            .collect();

        while !current_sccs.is_empty() {
            let mut layer_modules = Vec::new();
            let mut next_sccs = Vec::new();

            for &scc_idx in &current_sccs {
                layer_modules.extend(sccs[scc_idx].clone());
                if let Some(deps) = scc_dependents.get(&scc_idx) {
                    for &dep_scc in deps {
                        if let Some(deg) = scc_in_degree.get_mut(&dep_scc) {
                            *deg -= 1;
                            if *deg == 0 {
                                next_sccs.push(dep_scc);
                            }
                        }
                    }
                }
            }
            layer_modules.sort_by(|left, right| {
                let left_path = self.nodes.get(left).map(|node| node.source_path.as_path());
                let right_path = self.nodes.get(right).map(|node| node.source_path.as_path());
                left_path.cmp(&right_path).then_with(|| left.cmp(right))
            });
            layers.push(layer_modules);
            current_sccs = next_sccs;
        }

        Ok(layers)
    }

    fn source_dependency_closure(&self, module_path: &str) -> Vec<String> {
        let mut pending = vec![module_path.to_string()];
        let mut visited = HashSet::default();
        let mut dependencies = Vec::new();

        while let Some(current) = pending.pop() {
            let Some(direct) = self.source_dependencies.get(&current) else {
                continue;
            };
            for dependency in direct {
                if dependency == module_path || !visited.insert(dependency.clone()) {
                    continue;
                }
                dependencies.push(dependency.clone());
                pending.push(dependency.clone());
            }
        }

        dependencies.sort();
        dependencies
    }

    fn cache_dependency_hashes(
        &self,
        loader: &ModuleLoader,
        node: &ModuleNode,
        module_keys: &HashMap<String, CacheKey>,
    ) -> Result<Vec<(String, String)>, String> {
        let mut dependency_names = node.dependencies.clone();
        dependency_names.extend(self.source_dependency_closure(&node.module_path));
        dependency_names.sort();
        dependency_names.dedup();

        dependency_names
            .into_iter()
            .map(|dependency| {
                let key = module_keys
                    .get(&dependency)
                    .cloned()
                    .or_else(|| {
                        self.source_paths
                            .get(&dependency)
                            .and_then(|path| loader.compute_cache_key(path, &dependency))
                    })
                    .ok_or_else(|| {
                        msg::cache_dependency_key_failed(&dependency, &node.module_path)
                    })?;
                Ok((dependency, key.hash_hex))
            })
            .collect()
    }
}

// ===========================================================================
// Build Progress Visualizer
// ===========================================================================

#[derive(Clone, Copy)]
enum ModuleStatus {
    Waiting,
    Building,
    Done {
        cached: bool,
        duration: std::time::Duration,
    },
    Failed,
}

/// Live build tree in the style of nix-output-monitor: each module's
/// dependencies are listed above it, and a footer totals the statuses.
/// Non-terminal and verbose output keep one line per module instead.
pub struct BuildProgress {
    total_steps: usize,
    completed: std::sync::atomic::AtomicUsize,
    is_terminal: bool,
    enabled: bool,
    verbose: bool,
    start_time: std::time::Instant,
    state: Mutex<TreeState>,
}

struct TreeState {
    roots: Vec<String>,
    /// The driver reports a root by its file stem. This maps that name to the
    /// graph key; the two differ when the stem is not valid UTF-8.
    root_alias: HashMap<String, String>,
    deps: HashMap<String, Vec<String>>,
    status: HashMap<String, ModuleStatus>,
    linking: Option<String>,
    summary: Option<String>,
    drawn_lines: usize,
}

impl TreeState {
    fn key(&self, name: &str) -> String {
        match self.root_alias.get(name) {
            Some(module) if !self.deps.contains_key(name) => module.clone(),
            _ => name.to_string(),
        }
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
        let canonical = |p: &Path| std::fs::canonicalize(p).unwrap_or_else(|_| p.to_path_buf());
        let inputs: Vec<PathBuf> = root_inputs.iter().map(|p| canonical(p)).collect();
        let mut roots: Vec<String> = graph
            .nodes
            .values()
            .filter(|node| inputs.contains(&canonical(&node.source_path)))
            .map(|node| node.module_path.clone())
            .collect();
        roots.sort();
        let mut root_alias = HashMap::default();
        for input in root_inputs {
            let stem = input
                .file_stem()
                .and_then(|s| s.to_str())
                .unwrap_or("input");
            let wanted = canonical(input);
            if let Some(node) = graph
                .nodes
                .values()
                .find(|node| canonical(&node.source_path) == wanted)
            {
                root_alias.insert(stem.to_string(), node.module_path.clone());
            }
        }
        let deps = graph
            .nodes
            .values()
            .filter(|node| with_dependencies || roots.contains(&node.module_path))
            .map(|node| {
                let dependencies = if with_dependencies {
                    node.dependencies.clone()
                } else {
                    Vec::new()
                };
                (node.module_path.clone(), dependencies)
            })
            .collect();
        Self {
            total_steps,
            completed: std::sync::atomic::AtomicUsize::new(0),
            is_terminal: std::io::stderr().is_terminal(),
            enabled,
            verbose,
            start_time: std::time::Instant::now(),
            state: Mutex::new(TreeState {
                roots,
                root_alias,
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

    /// True when progress is on and drawn as a tree.
    fn drawing(&self) -> bool {
        self.enabled && self.tree_mode()
    }

    /// Records a module's status in every mode, and redraws when drawing the tree.
    /// Line output abandons the frame, so a terminal that grows back to a tree
    /// draws a new frame below the lines instead of erasing them, and still
    /// shows the right states.
    fn record(&self, module_name: &str, status: ModuleStatus) {
        let mut state = self.state.lock().unwrap();
        let key = state.key(module_name);
        state.status.insert(key, status);
        if self.tree_mode() {
            self.redraw(&mut state);
        } else {
            state.drawn_lines = 0;
        }
    }

    pub fn on_start(&self, module_name: &str, elements: &CodegenElements) {
        if !self.enabled && !self.verbose {
            return;
        }
        self.record(module_name, ModuleStatus::Building);
        if self.verbose {
            use owo_colors::OwoColorize;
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
        is_cached: bool,
        duration: std::time::Duration,
    ) {
        let current = self.completed.fetch_add(1, Ordering::Relaxed) + 1;
        if !self.enabled && !self.verbose {
            return;
        }
        self.record(
            module_name,
            ModuleStatus::Done {
                cached: is_cached,
                duration,
            },
        );
        if self.tree_mode() {
            return;
        }
        use owo_colors::OwoColorize;
        let label = if is_cached {
            "[cached]".bold().green().to_string()
        } else {
            format!("{} in {:.1?}", "compiled".bold().green(), duration)
        };
        let summary = if self.verbose {
            elements.summary()
        } else {
            elements.brief_summary()
        };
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
        if !self.drawing() {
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
        if !self.enabled && !self.verbose {
            return;
        }
        if self.tree_mode() {
            let mut state = self.state.lock().unwrap();
            state.linking = Some(target_path.display().to_string());
            self.redraw(&mut state);
            return;
        }
        use owo_colors::OwoColorize;
        eprintln!(
            "{} {} {}",
            self.step_prefix(current).dimmed(),
            "linking".bold().magenta(),
            target_path.display().to_string().bold()
        );
    }

    pub fn on_complete(
        &self,
        total_modules: usize,
        total_elements: &CodegenElements,
        cached_count: usize,
        compiled_count: usize,
    ) {
        if !self.enabled && !self.verbose {
            return;
        }
        let elapsed = self.start_time.elapsed();
        let summary = if self.verbose {
            total_elements.summary()
        } else {
            total_elements.brief_summary()
        };
        let text = format!(
            "Finished in {elapsed:.2?} ({total_modules} modules, {summary}, {cached_count} cached, {compiled_count} compiled)"
        );
        if self.tree_mode() {
            let mut state = self.state.lock().unwrap();
            state.linking = None;
            state.summary = Some(text);
            self.redraw(&mut state);
            return;
        }
        use owo_colors::OwoColorize;
        eprintln!("{}", text.bold().green());
    }

    /// The spinner frame for the current time. The tree redraws on build events,
    /// so the frame advances as modules start and finish.
    fn spinner_frame(&self) -> &'static str {
        let tick = (self.start_time.elapsed().as_millis() / 80) as usize;
        SPINNER_FRAMES[tick % SPINNER_FRAMES.len()]
    }

    fn step_prefix(&self, current: usize) -> String {
        let total = self.total_steps;
        let percent = (current * 100).checked_div(total).unwrap_or(100);
        format!(
            "[{:>2}/{:<2}] {:>3}%",
            current.min(total),
            total,
            percent.min(100)
        )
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
        use owo_colors::OwoColorize;
        let mut lines = vec![format!("{}", "┏━ Dependency Graph".bold())];
        let mut emitted = HashSet::default();
        let mut tree: Vec<TreeLine> = Vec::new();
        // Roots first so their dependencies sit above them. Units no root reaches
        // are listed after them, but only while unfinished; the footer counts the rest.
        let mut unreached: Vec<&String> = state
            .deps
            .keys()
            .filter(|name| !state.roots.contains(name))
            .collect();
        unreached.sort();
        for name in state.roots.iter().chain(unreached) {
            if !state.roots.contains(name) && self.closure_finished(state, name) {
                continue;
            }
            self.push_subtree(state, name, "", "", "", &mut emitted, &mut tree);
        }

        if tree.len() > max_tree_lines {
            // Hide the oldest rows first, but never a failed one: the footer counts
            // failures, and the tree must still say which module failed.
            let room = max_tree_lines.saturating_sub(1);
            let failed = tree.iter().filter(|line| line.failed).count();
            let mut spare = room.saturating_sub(failed);
            let mut keep = vec![false; tree.len()];
            for (index, line) in tree.iter().enumerate().rev() {
                if line.failed {
                    keep[index] = true;
                } else if spare > 0 {
                    keep[index] = true;
                    spare -= 1;
                }
            }
            let hidden = keep.iter().filter(|kept| !**kept).count();
            lines.push(format!("┃ … {hidden} more"));
            lines.extend(
                tree.into_iter()
                    .zip(keep)
                    .filter(|(_, kept)| *kept)
                    .map(|(line, _)| line.text),
            );
        } else {
            lines.extend(tree.into_iter().map(|line| line.text));
        }

        let (mut building, mut done, mut failed) = (0, 0, 0);
        for status in state.status.values() {
            match status {
                ModuleStatus::Building => building += 1,
                ModuleStatus::Done { .. } => done += 1,
                ModuleStatus::Failed => failed += 1,
                ModuleStatus::Waiting => {}
            }
        }
        let waiting = state.deps.len().saturating_sub(building + done + failed);
        let footer = if let Some(summary) = &state.summary {
            format!("┗━ {}", summary.bold().green())
        } else if let Some(target) = &state.linking {
            format!("┗━ {} {}", "linking".bold().magenta(), target.bold())
        } else {
            format!(
                "┗━ building {building}  done {done}  waiting {waiting}  failed {failed}  elapsed {:.1?}",
                self.start_time.elapsed()
            )
        };
        lines.push(footer);
        lines
    }

    /// Appends a module's dependencies, then the module itself. A module whose
    /// whole dependency closure is finished is drawn as one collapsed line.
    #[allow(clippy::too_many_arguments)]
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
        let is_root = connector.is_empty();
        let collapsed = !is_root && self.closure_finished(state, name);
        // Only units are drawn; a direct import that is not a unit has no status.
        let deps: Vec<String> = if collapsed {
            Vec::new()
        } else {
            state
                .deps
                .get(name)
                .into_iter()
                .flatten()
                .filter(|dep| state.deps.contains_key(*dep))
                .cloned()
                .collect()
        };
        let last = deps.len().saturating_sub(1);
        for (index, dep) in deps.iter().enumerate() {
            let (dep_connector, dep_child_prefix) = if index == last {
                ("└─ ", "   ")
            } else {
                ("├─ ", "│  ")
            };
            let next_prefix = format!("{child_prefix}{dep_child_prefix}");
            self.push_subtree(
                state,
                dep,
                child_prefix,
                dep_connector,
                &next_prefix,
                emitted,
                out,
            );
        }
        let extra = if collapsed {
            let count = self.closure_size(state, name);
            (count > 0).then(|| format!(" (+{count} done)"))
        } else {
            None
        };
        let status = state.status.get(name).copied();
        out.push(TreeLine {
            text: format!(
                "┃ {prefix}{connector}{}",
                node_text(status, name, self.spinner_frame(), extra.as_deref())
            ),
            failed: matches!(status, Some(ModuleStatus::Failed)),
        });
    }

    /// True when the module and everything it depends on are done. The walk keeps
    /// a visited set, so a dependency cycle ends instead of overflowing the stack,
    /// and a cycle whose modules are all done counts as finished.
    fn closure_finished(&self, state: &TreeState, name: &str) -> bool {
        let mut seen: HashSet<&str> = HashSet::default();
        let mut stack = vec![name];
        while let Some(current) = stack.pop() {
            if !seen.insert(current) {
                continue;
            }
            if !matches!(state.status.get(current), Some(ModuleStatus::Done { .. })) {
                return false;
            }
            for dep in state.deps.get(current).into_iter().flatten() {
                if state.deps.contains_key(dep) {
                    stack.push(dep);
                }
            }
        }
        true
    }

    fn closure_size(&self, state: &TreeState, name: &str) -> usize {
        let mut seen = HashSet::default();
        let mut stack = vec![name.to_string()];
        while let Some(current) = stack.pop() {
            for dep in state.deps.get(&current).into_iter().flatten() {
                if state.deps.contains_key(dep) && seen.insert(dep.clone()) {
                    stack.push(dep.clone());
                }
            }
        }
        seen.len()
    }
}

/// Braille frames for a module that is compiling.
const SPINNER_FRAMES: [&str; 10] = ["⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"];

/// One tree line's module text: a status mark, the name, and the duration or cache state.
fn node_text(
    status: Option<ModuleStatus>,
    name: &str,
    spinner: &str,
    extra: Option<&str>,
) -> String {
    use owo_colors::OwoColorize;
    let extra = extra
        .map(|text| text.dimmed().to_string())
        .unwrap_or_default();
    match status.unwrap_or(ModuleStatus::Waiting) {
        ModuleStatus::Waiting => format!("{} {}{extra}", "[ ]".dimmed(), name.dimmed()),
        ModuleStatus::Building => format!("{} {}{extra}", spinner.yellow().bold(), name.bold()),
        ModuleStatus::Done { cached: true, .. } => {
            format!("{} {} {}{extra}", "[x]".green(), name, "cached".dimmed())
        }
        ModuleStatus::Done { duration, .. } => format!(
            "{} {} {}{extra}",
            "[x]".green(),
            name,
            format!("{duration:.1?}").dimmed()
        ),
        ModuleStatus::Failed => format!("{} {}{extra}", "[!]".red().bold(), name.bold()),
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
    let mut tokens: Vec<(bool, String)> = Vec::new();
    let mut chars = line.chars();
    while let Some(c) = chars.next() {
        if c == '\x1b' {
            let mut sequence = String::from(c);
            for next in chars.by_ref() {
                sequence.push(next);
                if next.is_ascii_alphabetic() {
                    break;
                }
            }
            tokens.push((true, sequence));
        } else {
            tokens.push((false, c.to_string()));
        }
    }
    let visible = tokens.iter().filter(|(escape, _)| !escape).count();
    if visible <= width {
        return line.to_string();
    }
    let keep = width.saturating_sub(1);
    let mut shown = 0;
    let mut out = String::new();
    for (escape, text) in tokens {
        if escape {
            out.push_str(&text);
        } else if shown < keep {
            out.push_str(&text);
            shown += 1;
        }
    }
    out.push('…');
    out.push_str("\x1b[0m");
    out
}

// ===========================================================================
// Parallel Build Graph Executor
// ===========================================================================

pub struct ParallelBuildReport {
    pub total_modules: usize,
    pub cache_hits: usize,
    pub compiled_modules: usize,
    pub object_artifacts: Vec<PathBuf>,
}

pub struct ParallelGraphExecutor<'a> {
    pub graph: &'a DependencyGraph,
    pub loader: &'a ModuleLoader,
    pub store: &'a CacheStore,
    pub jobs: usize,
    pub progress: Option<Arc<BuildProgress>>,
    pub root_inputs: &'a [PathBuf],
}

impl<'a> ParallelGraphExecutor<'a> {
    pub fn new(
        graph: &'a DependencyGraph,
        loader: &'a ModuleLoader,
        store: &'a CacheStore,
        jobs: usize,
        progress: Option<Arc<BuildProgress>>,
        root_inputs: &'a [PathBuf],
    ) -> Self {
        Self {
            graph,
            loader,
            store,
            jobs: if jobs == 0 { num_cpus() } else { jobs },
            progress,
            root_inputs,
        }
    }

    fn is_root_input(&self, source_path: &Path) -> bool {
        let canonical =
            std::fs::canonicalize(source_path).unwrap_or_else(|_| source_path.to_path_buf());
        self.root_inputs.iter().any(|root| {
            let root_canon = std::fs::canonicalize(root).unwrap_or_else(|_| root.clone());
            root_canon == canonical
        })
    }

    pub fn execute(&self) -> Result<ParallelBuildReport, Vec<String>> {
        let layers = self.graph.topological_layers().map_err(|e| vec![e])?;

        let pool = rayon::ThreadPoolBuilder::new()
            .num_threads(self.jobs)
            .build()
            .map_err(|e| vec![format!("failed to initialize worker thread pool: {e}")])?;

        let failed = AtomicBool::new(false);
        let errors = Arc::new(Mutex::new(Vec::new()));
        let mut total_hits = 0;
        let mut total_compiled = 0;
        let mut object_artifacts = Vec::new();

        pool.install(|| {
            let mut module_keys: HashMap<String, CacheKey> = HashMap::default();

            for layer in layers {
                if failed.load(Ordering::Relaxed) {
                    break;
                }

                // Compute dependency-aware cache key and partition layer into cache hits vs misses
                let mut layer_misses = Vec::new();
                for module_name in layer {
                    if let Some(node) = self.graph.nodes.get(&module_name) {
                        let dep_hashes = match self.graph.cache_dependency_hashes(
                            self.loader,
                            node,
                            &module_keys,
                        ) {
                            Ok(hashes) => hashes,
                            Err(error) => {
                                failed.store(true, Ordering::Relaxed);
                                errors.lock().unwrap().push(error);
                                continue;
                            }
                        };

                        let key = match self.loader.compute_cache_key_with_deps(
                            &node.source_path,
                            &node.module_path,
                            &dep_hashes,
                        ) {
                            Some(k) => k,
                            None => {
                                failed.store(true, Ordering::Relaxed);
                                errors.lock().unwrap().push(format!(
                                    "failed to compute cache key for {}",
                                    node.source_path.display()
                                ));
                                continue;
                            }
                        };

                        self.loader
                            .record_computed_cache_key(&node.source_path, key.clone());
                        module_keys.insert(module_name.clone(), key.clone());

                        if self.is_root_input(&node.source_path) {
                            continue;
                        }
                        if let Some(cached) = self.store.get(&key) {
                            total_hits += 1;
                            object_artifacts.push(cached.obj_path);
                            if let Some(p) = &self.progress {
                                p.on_finish(
                                    &node.module_path,
                                    &node.codegen_elements,
                                    true,
                                    std::time::Duration::ZERO,
                                );
                            }
                        } else {
                            layer_misses.push((node.clone(), key));
                        }
                    }
                }

                if layer_misses.is_empty() {
                    continue;
                }

                let errors_clone = errors.clone();
                let results: Vec<Result<CachedModule, String>> = layer_misses
                    .par_iter()
                    .map(|(node, key)| {
                        if failed.load(Ordering::Relaxed) {
                            return Err("build aborted due to previous error".to_string());
                        }
                        self.compile_single_module(node, key)
                    })
                    .collect();

                for res in results {
                    match res {
                        Ok(cached) => {
                            total_compiled += 1;
                            object_artifacts.push(cached.obj_path);
                        }
                        Err(err) => {
                            failed.store(true, Ordering::Relaxed);
                            errors_clone.lock().unwrap().push(err);
                        }
                    }
                }
            }
        });

        let recorded_errors = errors.lock().unwrap().clone();
        if !recorded_errors.is_empty() {
            return Err(recorded_errors);
        }

        let non_root_count = self
            .graph
            .nodes
            .values()
            .filter(|n| !self.is_root_input(&n.source_path))
            .count();

        Ok(ParallelBuildReport {
            total_modules: non_root_count,
            cache_hits: total_hits,
            compiled_modules: total_compiled,
            object_artifacts,
        })
    }

    fn compile_single_module(
        &self,
        node: &ModuleNode,
        key: &CacheKey,
    ) -> Result<CachedModule, String> {
        let start = std::time::Instant::now();
        if let Some(p) = &self.progress {
            p.on_start(&node.module_path, &node.codegen_elements);
        }
        let res = self.compile_single_module_inner(node, key);
        let elapsed = start.elapsed();
        if let Some(p) = &self.progress {
            match res {
                Ok(_) => p.on_finish(&node.module_path, &node.codegen_elements, false, elapsed),
                Err(_) => p.on_fail(&node.module_path),
            }
        }
        res
    }

    /// Prints a module's diagnostic so the progress tree cannot erase it.
    fn report(&self, text: &str) {
        match &self.progress {
            Some(progress) => progress.print_diagnostic(text),
            None => eprintln!("{text}"),
        }
    }

    fn compile_single_module_inner(
        &self,
        node: &ModuleNode,
        key: &CacheKey,
    ) -> Result<CachedModule, String> {
        if let Some(cached) = self.store.get(key) {
            return Ok(cached);
        }

        // Fresh thread-local compilation context
        let src = crate::build_record::read_to_string(&node.source_path)
            .map_err(|e| format!("failed to read {}: {e}", node.source_path.display()))?;

        let file_id = crate::lexer::register_source(&node.source_path.display().to_string(), &src);
        let tokens = crate::lexer::lex_with_source(&src, file_id)
            .map_err(|e| format!("lexer error in {}: {e:?}", node.source_path.display()))?;

        let mut parser =
            crate::parser::Parser::new_with_source(tokens, node.source_path.display().to_string());
        let (mut ast, errors) = parser.parse_program();
        if !errors.is_empty() {
            for error in &errors {
                self.report(&crate::diagnostics::render(
                    *error.span(),
                    &error.to_string(),
                    crate::diagnostics::Severity::Error,
                ));
            }
            return Err(format!("syntax error in {}", node.source_path.display()));
        }

        let import_resolver =
            crate::parser::FileImportResolverHook::new(self.loader).with_entry_import(false);
        let import_lowering = import_resolver.lower_program_imports(
            &mut ast,
            node.source_path.parent(),
            Some(&node.source_path),
        )
        .map_err(|errors| {
            errors
                .iter()
                .map(crate::diagnostics::Diagnostic::render)
                .collect::<Vec<_>>()
                .join("\n")
        })?;

        let mut cfg_set = crate::cfg::CfgSet::parse(&self.loader.cfg_flags);
        crate::cfg::add_derived_cfgs(
            &mut cfg_set,
            self.loader.opt_level.as_deref(),
            self.loader.target.as_deref(),
        );
        // Defensive: import lowering already expanded top-level cfg blocks.
        let _ = crate::cfg::expand_cfg_blocks(&mut ast, &cfg_set);
        crate::cfg::gate_items(&mut ast, &cfg_set);
        crate::semantic::cfg_hook::fold_and_prune(&mut ast, &cfg_set);
        crate::semantic::trait_defaults::materialize_trait_defaults(&mut ast);
        crate::semantic::serialize::synthesize_serialization_for_program(&mut ast);
        let macro_errors = crate::semantic::macro_expand::expand_macros_in_program(&mut ast);
        if !macro_errors.is_empty() {
            for error in &macro_errors {
                self.report(&crate::diagnostics::render(
                    error.span,
                    &error.message,
                    crate::diagnostics::Severity::Error,
                ));
            }
            return Err(format!(
                "macro expansion failed in {}",
                node.source_path.display()
            ));
        }

        crate::semantic::kernels::lower(&mut ast).map_err(|error| {
            self.report(&crate::diagnostics::render(
                error.span,
                &error.message,
                crate::diagnostics::Severity::Error,
            ));
            format!("kernel lowering failed in {}", node.source_path.display())
        })?;

        // The same frontend step as a root build, so a source dependency
        // publishes the same const templates as an explicitly emitted module.
        let pointer_size = if crate::codegen::abi::target_is_wasm(self.loader.target.as_deref()) {
            4
        } else {
            8
        };
        let const_generics = crate::semantic::const_generics::lower(
            &mut ast,
            &import_lowering.module_artifacts,
            pointer_size,
            file_id,
            &cfg_set,
        )
        .map_err(|error| {
            self.report(&crate::diagnostics::render(
                error.span,
                &error.message,
                crate::diagnostics::Severity::Error,
            ));
            format!("const generic lowering failed in {}", node.source_path.display())
        })?;
        // Importers specialize this module's public templates from its
        // artifact, which carries no private template they could need.
        if !const_generics.private_uses.is_empty() {
            for error in &const_generics.private_uses {
                self.report(&crate::diagnostics::render(
                    error.span,
                    &error.message,
                    crate::diagnostics::Severity::Error,
                ));
            }
            return Err(format!(
                "const generic lowering failed in {}",
                node.source_path.display()
            ));
        }

        let mut symbol_table = crate::symbol_table::CompilerSymbolTable::new();
        symbol_table.record_program_symbols(&ast, crate::symbol_table::CompilerPhase::Parse);
        crate::driver::run_semantic_hooks(
            &mut ast,
            &mut symbol_table,
            &import_lowering.module_artifacts,
        );

        crate::semantic::typeck::TypeChecker::resolve_type_aliases_in_program_with_imports(
            &mut ast,
            &import_lowering.module_artifacts,
        );
        let mut checker = crate::semantic::typeck::TypeChecker::new()
            .with_imported_modules(&import_lowering.module_artifacts);
        checker.const_obligations = const_generics.obligations;
        checker.const_conditions = const_generics.conditions;
        let (type_errors, monomorphs) = checker.check_program_with_table(&ast, &mut symbol_table);
        checker.drop_inapplicable_impls(&mut ast);
        checker.lower_lambdas(&mut ast);
        if !type_errors.is_empty() {
            for error in &type_errors {
                self.report(&crate::diagnostics::render(
                    error.span,
                    &error.message,
                    crate::diagnostics::Severity::Error,
                ));
            }
            return Err(format!("type errors in {}", node.source_path.display()));
        }

        let resolved_iter_types = checker.take_resolved_iter_types();
        if !resolved_iter_types.is_empty() {
            crate::semantic::typeck::populate_for_in_iterator_types(&mut ast, &resolved_iter_types);
        }

        let bare_constructors = checker.take_bare_constructors();
        if !bare_constructors.is_empty() {
            crate::semantic::typeck::rewrite_bare_constructors(&mut ast, &bare_constructors);
        }

        let inferred_lets = checker.take_inferred_lets();
        if !inferred_lets.is_empty() {
            crate::semantic::typeck::populate_inferred_let_types(&mut ast, &inferred_lets);
        }

        let source_items = ast.items.len();
        let unsafe_to_call = crate::semantic::unsafety::analyze(
            &ast.items,
            &import_lowering.module_artifacts,
            checker.resolved_callables(),
            file_id,
        )
        .unsafe_to_call;

        let mut monomorphs = monomorphs;
        crate::semantic::monomorph::refresh_monomorph_bodies(&mut monomorphs, &ast);
        crate::semantic::monomorph::append_monomorphs(
            &mut ast,
            &monomorphs,
            &import_lowering.module_artifacts,
        );
        let _ = checker.check_program_with_table(&ast, &mut symbol_table);
        let post_bare = checker.take_bare_constructors();
        if !post_bare.is_empty() {
            crate::semantic::typeck::rewrite_bare_constructors(&mut ast, &post_bare);
        }

        let borrow_errors = crate::semantic::borrow_check::check_program(
            &ast,
            source_items,
            &import_lowering.module_artifacts,
            checker.resolved_callables(),
            checker.consuming_method_calls(),
        );
        if !borrow_errors.is_empty() {
            for error in &borrow_errors {
                self.report(&crate::diagnostics::render(
                    error.span,
                    &error.message,
                    crate::diagnostics::Severity::Error,
                ));
            }
            return Err(format!("borrow errors in {}", node.source_path.display()));
        }

        // Mark library items public and inlined non-library items private
        let lib_file = file_id;
        for item in &mut ast.items {
            if item.span.file == lib_file {
                item.visibility = crate::parser::ast::Visibility::Public;
                if let crate::parser::ast::ItemKind::Impl(impl_item) = &mut item.kind {
                    for member in &mut impl_item.items {
                        if let crate::parser::ast::ImplItemKind::Function(func) = member {
                            func.visibility = crate::parser::ast::Visibility::Public;
                        }
                    }
                }
            } else if !matches!(item.kind, crate::parser::ast::ItemKind::GlobalVariable(_)) {
                item.visibility = crate::parser::ast::Visibility::Private;
                if let crate::parser::ast::ItemKind::Impl(impl_item) = &mut item.kind {
                    for member in &mut impl_item.items {
                        if let crate::parser::ast::ImplItemKind::Function(func) = member {
                            func.visibility = crate::parser::ast::Visibility::Private;
                        }
                    }
                }
            }
        }

        let target_triple = self.loader.target.clone().unwrap_or_else(|| {
            inkwell::targets::TargetMachine::get_default_triple()
                .as_str()
                .to_str()
                .unwrap_or("x86_64-unknown-linux-gnu")
                .to_string()
        });

        let mut module_native_libs =
            crate::attributes::collect_program_link_libraries(&ast).unwrap_or_default();
        for imp_art in &import_lowering.module_artifacts {
            for lib in &imp_art.native_libs {
                if !module_native_libs.contains(lib) {
                    module_native_libs.push(lib.clone());
                }
            }
        }

        let mut artifact = crate::module_artifact::ModuleArtifact::from_program(
            node.module_path.clone(),
            node.module_path.clone(),
            node.source_path.display().to_string(),
            &src,
            &ast,
            target_triple,
            crate::module_artifact::ModuleCodeArtifacts {
                has_static_library: true,
                has_shared_library: false,
            },
            import_lowering.module_dependencies,
            import_lowering.transitive_module_deps,
            module_native_libs,
        );

        artifact.const_templates = const_generics.published.sources(&artifact.exports);
        artifact.record_unsafe_to_call(&unsafe_to_call);
        let agm_bytes = artifact
            .to_bytes()
            .map_err(|e| format!("failed to encode .agm: {e}"))?;

        let pid = std::process::id();
        let ownership = crate::semantic::move_check::analyze_program_with_imports(
            &ast,
            &import_lowering.module_artifacts,
            checker.consuming_method_calls(),
            checker.indexed_elements(),
            checker.field_rvalue_types(),
            checker.scrutinee_types(),
            checker.resolved_callables(),
        );
        if let Some(error) = ownership.errors.first() {
            return Err(error.message.clone());
        }
        let temp_o = std::env::temp_dir().join(format!("par_mod_{pid}_{}.o", key.hash_hex));
        crate::codegen::llvm_ir::LlvmIrGenerator::emit_object_file_with_inline_global_owner(
            &ast,
            &import_lowering.module_artifacts,
            &temp_o,
            self.loader.target.as_deref(),
            self.loader.opt_level.as_deref(),
            &mut symbol_table,
            Some(&node.source_path),
            Some(&src),
            self.loader.debug_info,
            self.loader.leak_check,
            crate::codegen::llvm_ir::SanitizeConfig {
                address: self.loader.sanitize_address,
                leak: self.loader.sanitize_leak,
            },
            false,
            Some(&node.source_path),
            Some(&ownership.init_plan),
        )
        .map_err(|e| {
            if let Some(span) = e.span {
                self.report(&crate::diagnostics::render(
                    span,
                    &e.message,
                    crate::diagnostics::Severity::Error,
                ));
            } else {
                self.report(&format!("error: {}", e.message));
            }
            format!(
                "LLVM codegen error in {}: {}",
                node.source_path.display(),
                e.message
            )
        })?;

        let obj_bytes =
            std::fs::read(&temp_o).map_err(|e| format!("failed to read temp object: {e}"))?;
        let _ = std::fs::remove_file(&temp_o);

        let cached = self
            .store
            .put(&key, &agm_bytes, &obj_bytes)
            .map_err(|e| format!("failed to write cache: {e}"))?;
        Ok(cached)
    }
}

fn num_cpus() -> usize {
    std::thread::available_parallelism()
        .map(|n| n.get())
        .unwrap_or(4)
}
