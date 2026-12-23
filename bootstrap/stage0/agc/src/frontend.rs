//! The frontend pipeline: parse, import lowering, configuration, macros, type
//! checking, monomorphization and the safety checks.
//!
//! The driver and the language server both run [`analyze`], so an editor and
//! `agc check` report the same errors. It never prints a diagnostic or exits.

use std::path::{Path, PathBuf};

use crate::attributes::collect_program_link_libraries;
use crate::diagnostics::{Diagnostic, messages as msg};
use crate::module_artifact::{ModuleArtifact, hash_source_text};
use crate::module_loader::ModuleLoader;
use crate::parser::ast;
use crate::semantic::{
    self,
    const_generics::Published,
    init_plan::ProgramInitPlan,
    linter::WarningConfig,
    monomorph::MonomorphRequest,
    typeck::{self, TypeChecker},
};
use crate::symbol_table::{CompilerPhase, CompilerSymbolTable};
use crate::{cfg, lexer, parser, profiler};
use inkwell::targets::TargetMachine;

/// What the caller decides about one compilation unit. The loader carries the
/// target, optimization level and cfg flags.
pub struct FrontendOptions {
    /// Import `std.sys.entry`, which provides `_start`. Libraries do not.
    pub entry_import: bool,
    /// The unit is published as a module, so its public templates must not
    /// need a private one.
    pub module: bool,
    /// Replace `main` with one that runs the `#[test]` functions.
    pub test_harness: bool,
    pub warnings: WarningConfig,
}

/// One analyzed unit. After an error, the fields hold what the phases before
/// the failing one produced, and [`Frontend::has_errors`] is true.
pub struct Frontend {
    pub program: ast::Program,
    /// The source registry id of the unit's own file.
    pub file: u32,
    pub symbol_table: CompilerSymbolTable,
    pub imported_modules: Vec<ModuleArtifact>,
    pub module_dependencies: Vec<String>,
    pub transitive_module_deps: Vec<String>,
    /// Files inlined by import lowering, including implicit imports.
    pub source_files: Vec<PathBuf>,
    /// `#[link]` libraries the unit names before imports are inlined.
    pub link_libs: Vec<String>,
    pub monomorphs: Vec<MonomorphRequest>,
    pub published: Published,
    pub init_plan: ProgramInitPlan,
    pub diagnostics: Vec<Diagnostic>,
}

impl Frontend {
    pub fn has_errors(&self) -> bool {
        self.diagnostics.iter().any(Diagnostic::is_error)
    }
}

/// A phase that reports errors ends the analysis: later phases assume its
/// result is valid.
type Phase<T = ()> = Result<T, Vec<Diagnostic>>;

fn ensure_none(errors: Vec<Diagnostic>) -> Phase {
    if errors.is_empty() { Ok(()) } else { Err(errors) }
}

/// Analyzes `source`, the text of `input`.
pub fn analyze(
    input: &Path,
    source: &str,
    loader: &ModuleLoader,
    options: &FrontendOptions,
) -> Frontend {
    // Imported modules register their own files.
    let file = lexer::register_source(&input.display().to_string(), source);
    profiler::begin_phase("parse");
    let graph = crate::grammar::parse_ag(source);
    let program = crate::grammar::lower_source_graph(&graph, file as usize);
    profiler::end_phase("parse");

    let mut unit = Frontend {
        program,
        file,
        symbol_table: CompilerSymbolTable::new(),
        imported_modules: Vec::new(),
        module_dependencies: Vec::new(),
        transitive_module_deps: Vec::new(),
        source_files: Vec::new(),
        link_libs: Vec::new(),
        monomorphs: Vec::new(),
        published: Published::default(),
        init_plan: ProgramInitPlan::default(),
        diagnostics: Vec::new(),
    };
    // A truncated AST must never reach codegen: the missing functions surface
    // later as link errors far from the real cause.
    let syntax_errors = graph
        .errors()
        .iter()
        .map(|error| {
            let span = lexer::Span {
                start: error.start as usize,
                end: error.end as usize,
                file,
                ..Default::default()
            };
            Diagnostic::error(span, error.message.clone())
        })
        .collect();
    let result = ensure_none(syntax_errors).and_then(|()| unit.run(input, loader, options));
    if let Err(errors) = result {
        unit.diagnostics.extend(errors);
    }
    unit
}

impl Frontend {
    fn run(&mut self, input: &Path, loader: &ModuleLoader, options: &FrontendOptions) -> Phase {
        self.link_libs = collect_program_link_libraries(&self.program)
            .map_err(|error| vec![Diagnostic::error(error.span, error.message)])?;
        self.lower_imports(input, loader, options)?;
        let cfg_set = self.configure(loader)?;
        self.expand_macros()?;
        self.select_tests(options);
        semantic::kernels::lower(&mut self.program)
            .map_err(|error| vec![Diagnostic::error(error.span, error.message)])?;

        let pointer_size =
            if crate::codegen::abi::target_is_wasm(loader.target.as_deref()) { 4 } else { 8 };
        let const_generics = semantic::const_generics::lower(
            &mut self.program,
            &self.imported_modules,
            pointer_size,
            self.file,
            &cfg_set,
        )
        .map_err(|error| vec![Diagnostic::error(error.span, error.message)])?;
        // A module carries its public templates; one that needs a private
        // template would fail in every importer.
        if options.module {
            ensure_none(
                const_generics
                    .private_uses
                    .into_iter()
                    .map(|error| Diagnostic::error(error.span, error.message))
                    .collect(),
            )?;
        }
        self.published = const_generics.published;

        self.resolve_names()?;
        let mut checker = TypeChecker::new().with_imported_modules(&self.imported_modules);
        checker.const_obligations = const_generics.obligations;
        checker.const_conditions = const_generics.conditions;
        checker.target_triple = loader.target.clone().unwrap_or_default();
        self.check_types(&mut checker)?;
        self.audit_types()?;
        self.check_safety(&checker)?;

        let warnings = semantic::linter::lint_with_const_reads(
            &self.program,
            &options.warnings,
            &const_generics.reads,
        );
        self.diagnostics.extend(warnings.into_iter().map(|warning| {
            if options.warnings.warnings_as_errors {
                Diagnostic::error(warning.span, warning.message)
            } else {
                Diagnostic::warning(warning.span, warning.message)
            }
        }));
        profiler::end_phase("safety");
        Ok(())
    }

    fn lower_imports(
        &mut self,
        input: &Path,
        loader: &ModuleLoader,
        options: &FrontendOptions,
    ) -> Phase {
        if options.test_harness {
            let segment = |name: &str| ast::Identifier {
                name: name.to_string(),
                span: lexer::Span::default(),
            };
            self.program.items.insert(
                0,
                ast::Item {
                    kind: ast::ItemKind::Import(ast::ImportItem {
                        path: vec![segment("std"), segment("test")],
                        selection: None,
                    }),
                    span: lexer::Span::default(),
                    visibility: ast::Visibility::Private,
                    attributes: Vec::new(),
                },
            );
        }
        profiler::begin_phase("import lowering");
        let lowering = parser::FileImportResolverHook::new(loader)
            .with_entry_import(options.entry_import)
            .lower_program_imports(&mut self.program, input.parent(), Some(input))?;
        profiler::end_phase("import lowering");
        self.module_dependencies = lowering.module_dependencies;
        self.transitive_module_deps = lowering.transitive_module_deps;
        self.source_files = lowering.source_files;
        self.imported_modules = lowering.module_artifacts;
        match self
            .imported_modules
            .iter()
            .find_map(|module| artifact_compatibility_error(module, loader.target.as_deref()))
        {
            Some(error) => Err(vec![Diagnostic::unlocated(error)]),
            None => Ok(()),
        }
    }

    /// Expands top-level `if (@cfg(...))` blocks, drops items a `#[cfg(...)]`
    /// rejects, then folds `@cfg(...)` and prunes dead branches, before any
    /// symbol registration or checking sees them.
    fn configure(&mut self, loader: &ModuleLoader) -> Phase<cfg::CfgSet> {
        profiler::begin_phase("cfg");
        let mut cfg_set = cfg::CfgSet::parse(&loader.cfg_flags);
        cfg::add_derived_cfgs(&mut cfg_set, loader.opt_level.as_deref(), loader.target.as_deref());
        let mut errors = cfg::expand_cfg_blocks(&mut self.program, &cfg_set);
        errors.extend(cfg::gate_items(&mut self.program, &cfg_set));
        ensure_none(
            errors
                .into_iter()
                .map(|error| Diagnostic::error(error.span, error.message))
                .collect(),
        )?;
        semantic::cfg_hook::fold_and_prune(&mut self.program, &cfg_set);
        semantic::trait_defaults::materialize_trait_defaults(&mut self.program);
        profiler::end_phase("cfg");
        Ok(cfg_set)
    }

    fn expand_macros(&mut self) -> Phase {
        profiler::begin_phase("serialize");
        semantic::serialize::synthesize_serialization_for_program(&mut self.program);
        profiler::end_phase("serialize");
        profiler::begin_phase("macro expansion");
        let errors = semantic::macro_expand::expand_macros_in_program(&mut self.program);
        profiler::end_phase("macro expansion");
        ensure_none(
            errors
                .into_iter()
                .map(|error| Diagnostic::error(error.span, error.message))
                .collect(),
        )
    }

    /// Drops `#[test]` functions, or builds the `main` that runs them.
    fn select_tests(&mut self, options: &FrontendOptions) {
        if !options.test_harness {
            self.program
                .items
                .retain(|item| !crate::attributes::is_test_function(&item.attributes));
            return;
        }
        let mut harness = String::from("i32 main() {\n");
        for item in &self.program.items {
            if let ast::ItemKind::Function(function) = &item.kind
                && item.span.file == self.file
                && crate::attributes::is_test_function(&item.attributes)
            {
                let name = &function.name.name;
                harness.push_str(&format!("    test_start(\"{name}\");\n    {name}();\n"));
            }
        }
        harness.push_str("    return done();\n}\n");
        self.program.items.retain(|item| {
            !matches!(&item.kind, ast::ItemKind::Function(function) if function.name.name == "main")
        });
        let file = lexer::register_source("<test_harness>", &harness);
        let graph = crate::grammar::parse_ag(&harness);
        let program = crate::grammar::lower_source_graph(&graph, file as usize);
        self.program.items.extend(program.items);
    }

    fn resolve_names(&mut self) -> Phase {
        profiler::begin_phase("symbol_table");
        self.symbol_table.touch_phase(CompilerPhase::Parse, "parse complete");
        self.symbol_table
            .record_program_symbols(&self.program, CompilerPhase::Parse);
        profiler::end_phase("symbol_table");

        profiler::begin_phase("semantic");
        let errors = crate::driver::run_semantic_hooks(
            &mut self.program,
            &mut self.symbol_table,
            &self.imported_modules,
        );
        profiler::end_phase("semantic");
        ensure_none(
            errors
                .into_iter()
                .map(|error| Diagnostic::error(error.span, error.message))
                .collect(),
        )
    }

    /// Type-checks the program, applies the rewrites the checker decided on,
    /// and appends the generic instances.
    fn check_types(&mut self, checker: &mut TypeChecker) -> Phase {
        let program = &mut self.program;
        profiler::begin_phase("type check");
        TypeChecker::resolve_type_aliases_in_program_with_imports(program, &self.imported_modules);
        let (errors, mut monomorphs) =
            checker.check_program_with_table(program, &mut self.symbol_table);
        checker.drop_inapplicable_impls(program);
        checker.lower_lambdas(program);
        let iterator_types = checker.take_resolved_iter_types();
        if !iterator_types.is_empty() {
            typeck::populate_for_in_iterator_types(program, &iterator_types);
        }
        // Rewrite bare enum constructors (Some(x)/None/Ok(x)/Err(x)) into typed
        // Enum.Variant(...) constructions.
        let bare_constructors = checker.take_bare_constructors();
        if !bare_constructors.is_empty() {
            typeck::rewrite_bare_constructors(program, &bare_constructors);
        }
        // Downstream passes see inferred `let x = expr;` bindings as plain
        // declarations.
        let inferred_lets = checker.take_inferred_lets();
        if !inferred_lets.is_empty() {
            typeck::populate_inferred_let_types(program, &inferred_lets);
        }
        // Request bodies were cloned before these rewrites.
        semantic::monomorph::refresh_monomorph_bodies(&mut monomorphs, program);
        ensure_none(
            errors
                .into_iter()
                .map(|error| Diagnostic::error(error.span, error.message))
                .collect(),
        )?;
        profiler::end_phase("type check");

        profiler::begin_phase("monomorph");
        profiler::begin_phase("append_monomorphs fixpoint");
        semantic::monomorph::append_monomorphs(program, &monomorphs, &self.imported_modules);
        profiler::end_phase("append_monomorphs fixpoint");
        profiler::end_phase("monomorph");
        self.monomorphs = monomorphs;
        Ok(())
    }

    /// `SILVER_TYPE_AUDIT` lists expressions the checker left untyped. Its
    /// `error` mode is the checker/codegen invariant (#179): a concrete
    /// function body must not reach codegen with one.
    fn audit_types(&self) -> Phase {
        let Some(mode) = std::env::var_os("SILVER_TYPE_AUDIT") else {
            return Ok(());
        };
        let untyped = semantic::type_audit::untyped_expressions(&self.program);
        eprintln!("type audit: {} untyped expressions", untyped.len());
        for (kind, count) in semantic::type_audit::summary(&untyped) {
            eprintln!("  {kind}: {count}");
        }
        let errors: Vec<Diagnostic> = untyped
            .iter()
            .map(|entry| Diagnostic::error(entry.span, msg::untyped_expression(&entry.kind)))
            .collect();
        if mode == "error" {
            return ensure_none(errors);
        }
        if mode == "spans" {
            for error in &errors {
                eprintln!("{}", error.render());
            }
        }
        Ok(())
    }

    /// The ownership checks. Typeck's lambda, inferred-let, constructor and
    /// monomorph passes preserve source call spans. A rewrite that changes call
    /// dispatch must refresh the typecheck-owned resolution map.
    fn check_safety(&mut self, checker: &TypeChecker) -> Phase {
        profiler::begin_phase("safety");
        let program = &self.program;
        let resolved_callables = checker.resolved_callables();
        let escape = semantic::escape_check::analyze_program_with_callables(
            program,
            resolved_callables,
        );
        ensure_none(
            escape
                .errors
                .into_iter()
                .map(|error| Diagnostic::error(error.span, error.message))
                .collect(),
        )?;
        ensure_none(
            semantic::scoped_launch::check_program(program, resolved_callables)
                .into_iter()
                .map(|error| {
                    let note = error
                        .launched_at
                        .map(|_| msg::note_task_launched_here().to_string());
                    Diagnostic::error(error.span, error.message).with_note(error.launched_at, note)
                })
                .collect(),
        )?;
        let moves = semantic::move_check::analyze_program_with_imports(
            program,
            &self.imported_modules,
            checker.consuming_method_calls(),
            checker.indexed_elements(),
            checker.field_rvalue_types(),
            checker.scrutinee_types(),
            resolved_callables,
        );
        ensure_none(
            moves
                .errors
                .into_iter()
                .map(|error| {
                    Diagnostic::error(error.span, error.message)
                        .with_note(error.note_span, error.note_message)
                })
                .collect(),
        )?;
        self.init_plan = moves.init_plan;
        ensure_none(
            semantic::borrow_check::check_program_with_resolved_calls(
                program,
                &escape.return_origins,
                resolved_callables,
            )
            .into_iter()
            .map(|error| {
                Diagnostic::error(error.span, error.message)
                    .with_note(error.note_span, error.note_message)
            })
            .collect(),
        )
    }
}

/// Why a precompiled module cannot be used in this build.
pub(crate) fn artifact_compatibility_error(module: &ModuleArtifact, target: Option<&str>) -> Option<String> {
    let expected_target = target.map(str::to_string).unwrap_or_else(|| {
        TargetMachine::get_default_triple()
            .as_str()
            .to_str()
            .unwrap_or("<unknown>")
            .to_string()
    });

    if module.target_triple != "unknown" && module.target_triple != expected_target {
        return Some(format!(
            "module `{}` target `{}` is incompatible with current build `{expected_target}`",
            module.module_path, module.target_triple
        ));
    }

    let expected_version = crate::cache_store::compiler_cache_version();
    if module.compiler_version != "foreign" && module.compiler_version != expected_version {
        return Some(format!(
            "module `{}` was built by compiler version `{}` but current compiler is `{expected_version}`",
            module.module_path, module.compiler_version
        ));
    }

    // Foreign (agsm-built) artifacts hash their C-header inputs, not any
    // sibling .ag file. A handwritten Silver bindings file next to the .agm
    // is NOT the module's source, so the sibling staleness check must not
    // apply; rebuild detection for submodules is governed by agsm's own
    // config-timestamp check in ensure_submodule_built.
    if module.compiler_version != "foreign" {
        for candidate in module.source_candidate_paths() {
            if !crate::build_record::is_file(&candidate) {
                continue;
            }
            let Ok(source_text) = crate::build_record::read_to_string(&candidate) else {
                continue;
            };
            let current_hash = hash_source_text(&source_text);
            if current_hash != module.source_hash_fnv1a64 {
                return Some(format!(
                    "module `{}` is stale: source at `{}` has changed since `{}` was built",
                    module.module_path,
                    candidate.display(),
                    module
                        .artifact_path
                        .as_ref()
                        .map(|path| path.display().to_string())
                        .unwrap_or_else(|| "its manifest".to_string())
                ));
            }
            break;
        }
    }

    None
}
