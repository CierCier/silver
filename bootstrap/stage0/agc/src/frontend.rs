//! The frontend pipeline: parse, import lowering, configuration, macros, type
//! checking, monomorphization and the safety checks.
//!
//! The driver and the language server both run [`analyze`], so an editor and
//! `agc check` report the same errors. It never prints a diagnostic or exits.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use crate::attributes::collect_program_link_libraries;
use crate::diagnostics::{Diagnostic, DiagnosticCode, Severity, messages as msg};
use crate::module_artifact::{
    ModuleArtifact, ModuleCodeArtifacts, TraitDefaults, hash_source_text, published_templates,
};
use crate::module_loader::ModuleLoader;
use crate::parser::ast;
use crate::parser::visit::{Visit, walk_expression};
use crate::semantic::monomorph::ImportedTemplates;
use crate::semantic::{
    self,
    analyzer::Analyzer,
    const_generics::Published,
    init_plan::ProgramInitPlan,
    linter::WarningConfig,
    monomorph::MonomorphRequest,
    typeck::{self, TypeChecker},
    unsafety::{self, Unsafety},
};
use crate::source_map::SourceMap;
use crate::symbol_table::CompilerSymbolTable;
use crate::target::TargetSpec;
use crate::template_facts::{self, TemplateFacts};
use crate::types::{Type, TypeContext, field_offsets, parse_struct_attributes, struct_layout};
use crate::{cfg, lexer, parser, profiler};
use rustc_hash::FxHashMap;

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
    /// Analyze for an editor: get past syntax, import and name errors with
    /// whatever can still be read, keep `#[test]` functions, and collect
    /// [`Facts`].
    pub tooling: Option<Tooling>,
}

/// How much of the analysis an editor needs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Tooling {
    /// Types only.
    Facts,
    /// Everything `agc check` reports.
    Diagnostics,
}

/// What the type checker learned about the unit's own file, for tools.
#[derive(Default)]
pub struct Facts {
    /// The type of each expression, by byte range.
    pub expression_types: FxHashMap<(usize, usize), Type>,
    /// The name span `(file, start, end)` of the declaration each call selects,
    /// by the byte range of the call.
    pub callees: FxHashMap<(usize, usize), (u32, usize, usize)>,
    /// The blocks holding inferred unsafe operations.
    pub unsafe_scopes: Vec<UnsafeScope>,
    /// Where each struct and field of the program sits in memory, by the name
    /// span `(file, start, end)` of its declaration.
    pub placements: Vec<((u32, usize, usize), Placement)>,
}

/// One block with inferred unsafe operations; `offset` is its `{`.
#[derive(Debug)]
pub struct UnsafeScope {
    pub offset: usize,
    pub function: String,
    pub operations: usize,
}

#[derive(Debug, Clone, Copy)]
pub struct Placement {
    /// A field's offset in its struct.
    pub offset: Option<usize>,
    pub size: usize,
    pub align: usize,
}

/// The layouts `@size` sees. A generic struct has none of its own.
fn placements(
    program: &ast::Program,
    context: &TypeContext,
) -> Vec<((u32, usize, usize), Placement)> {
    let mut found = Vec::new();
    let key = |name: &ast::Identifier| (name.span.file, name.span.start, name.span.end);
    for item in &program.items {
        let ast::ItemKind::Struct(definition) = &item.kind else { continue };
        let Ok(attributes) = parse_struct_attributes(&item.attributes) else { continue };
        let fields: Vec<Type> =
            definition.fields.iter().map(|field| Type::from_ast(&field.field_type)).collect();
        let layout = struct_layout(context, &fields, &attributes);
        let (Some(size), Some(align)) = (layout.size, layout.align) else { continue };
        if definition.generics.is_some() {
            continue;
        }
        found.push((key(&definition.name), Placement { offset: None, size, align }));
        let offsets = field_offsets(context, &fields, &attributes);
        for ((field, ty), offset) in
            definition.fields.iter().zip(&fields).zip(offsets.into_iter().flatten())
        {
            let layout = context.layout_of(ty);
            if let (Some(size), Some(align)) = (layout.size, layout.align) {
                found.push((key(&field.name), Placement { offset: Some(offset), size, align }));
            }
        }
    }
    found
}

/// One analyzed unit. After an error, the fields hold what the phases before
/// the failing one produced, and [`Frontend::has_errors`] is true.
pub struct Frontend {
    pub program: ast::Program,
    /// The unit's source files, which its spans point into.
    pub sources: Arc<SourceMap>,
    /// The id of the unit's own file in `sources`.
    pub file: u32,
    pub imported_modules: Vec<ModuleArtifact>,
    pub imported_templates: ImportedTemplates,
    pub checker: TypeChecker,
    pub module_dependencies: Vec<String>,
    pub transitive_module_deps: Vec<String>,
    /// Files inlined by import lowering, including implicit imports.
    pub source_files: Vec<PathBuf>,
    /// `#[link]` libraries the unit names before imports are inlined.
    pub link_libs: Vec<String>,
    pub monomorphs: Vec<MonomorphRequest>,
    /// How many of the program's items come before the monomorphs.
    source_items: usize,
    published: Published,
    /// Where the declarations are that `template_facts` is about.
    template_spans: Vec<lexer::Span>,
    template_facts: TemplateFacts,
    trait_defaults: TraitDefaults,
    pub init_plan: ProgramInitPlan,
    unsafety: Unsafety,
    /// What the functions of a module store of their arguments.
    view_flows: Vec<(String, String, Vec<semantic::borrow_check::Flow>)>,
    pub diagnostics: Vec<Diagnostic>,
    pub facts: Facts,
}

impl Frontend {
    pub fn has_errors(&self) -> bool {
        self.diagnostics.iter().any(Diagnostic::is_error)
    }
}

impl Frontend {
    /// Makes the module's own items public, instances of its generics among
    /// them, since importers link against those. What it inlined turns
    /// private, so it does not collide with an importer's copy;
    /// `shares_globals` keeps inlined globals as they are.
    pub fn export_own_items(&mut self, shares_globals: bool) {
        for item in &mut self.program.items {
            let visibility = if self.sources.belongs_to(item.span.file, self.file) {
                ast::Visibility::Public
            } else if shares_globals && matches!(item.kind, ast::ItemKind::GlobalVariable(_)) {
                continue;
            } else {
                ast::Visibility::Private
            };
            if let ast::ItemKind::Impl(implementation) = &mut item.kind {
                for member in &mut implementation.items {
                    if let ast::ImplItemKind::Function(function) = member {
                        function.visibility = visibility.clone();
                    }
                }
            }
            item.visibility = visibility;
        }
    }

    /// The artifact importers read, for the module `(name, path)` whose file
    /// and text `source` is.
    pub fn publish(
        &mut self,
        (name, module_path): (String, String),
        (source_path, source): (&Path, &str),
        target: &TargetSpec,
        code: ModuleCodeArtifacts,
        native_libs: Vec<String>,
    ) -> ModuleArtifact {
        let mut artifact = ModuleArtifact::from_program(
            name,
            module_path,
            source_path.display().to_string(),
            source,
            &self.program,
            target.triple().to_string(),
            code,
            std::mem::take(&mut self.module_dependencies),
            std::mem::take(&mut self.transitive_module_deps),
            native_libs,
            &self.sources,
        );
        artifact.const_templates = std::mem::take(&mut self.published).sources(&artifact.exports);
        artifact.generic_templates = std::mem::take(&mut self.template_spans)
            .into_iter()
            .map(|span| {
                if span.file == self.file {
                    source[span.start..span.end].to_string()
                } else {
                    self.sources.slice(span).expect("published derived template is registered")
                }
            })
            .collect();
        artifact.template_facts = std::mem::take(&mut self.template_facts);
        artifact.trait_defaults = std::mem::take(&mut self.trait_defaults);
        artifact.record_unsafe_to_call(&self.unsafety.unsafe_to_call);
        artifact.record_view_flows(std::mem::take(&mut self.view_flows));
        artifact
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
    let sources = Arc::new(SourceMap::new());
    let file = sources.register(&input.display().to_string(), source);
    profiler::begin_phase("parse");
    let (program, syntax_errors) = match crate::parser::parse_source(source, file) {
        Ok(program) => (program, Vec::new()),
        Err(errors) => (crate::parser::parse_recovering(source, file), errors),
    };
    profiler::end_phase("parse");

    let mut unit = Frontend {
        program,
        file,
        sources: sources.clone(),
        imported_modules: Vec::new(),
        imported_templates: ImportedTemplates::default(),
        checker: TypeChecker::new().with_sources(sources),
        module_dependencies: Vec::new(),
        transitive_module_deps: Vec::new(),
        source_files: Vec::new(),
        link_libs: Vec::new(),
        monomorphs: Vec::new(),
        source_items: 0,
        published: Published::default(),
        template_spans: Vec::new(),
        template_facts: TemplateFacts::default(),
        trait_defaults: TraitDefaults::default(),
        init_plan: ProgramInitPlan::default(),
        unsafety: Unsafety::default(),
        view_flows: Vec::new(),
        diagnostics: Vec::new(),
        facts: Facts::default(),
    };
    if options.tooling.is_none() {
        let result = ensure_none(syntax_errors).and_then(|()| unit.run(input, loader, options));
        if let Err(errors) = result {
            unit.diagnostics.extend(errors);
        }
        return unit;
    }
    unit.diagnostics = syntax_errors;
    let recovered = unit.has_errors();
    let errors = unit.run(input, loader, options).err().unwrap_or_default();
    // Import lowering also records the problems it skipped. Errors found after
    // that in a program with missing parts are mostly about the missing parts.
    if !recovered && !unit.has_errors() {
        unit.diagnostics.extend(errors);
    }
    unit
}

/// Records the checked type of every expression written in one file.
struct ExpressionTypes {
    file: u32,
    types: FxHashMap<(usize, usize), Type>,
}

impl<'a> Visit<'a> for ExpressionTypes {
    fn expression(&mut self, expression: &'a ast::Expression) {
        if expression.span.file == self.file
            && let Some(ty) = expression.ty.get()
        {
            let key = (expression.span.start, expression.span.end);
            let ty = Type::from_ast(&ty);
            // A macro expansion checks a copy; the source node comes first.
            if expression.span.expansion == 0 {
                self.types.insert(key, ty);
            } else {
                self.types.entry(key).or_insert(ty);
            }
        }
        walk_expression(self, expression);
    }
}

impl Facts {
    fn collect(program: &ast::Program, checker: &TypeChecker, file: u32) -> Self {
        let mut visitor = ExpressionTypes { file, types: FxHashMap::default() };
        for item in program.items.iter().filter(|item| item.span.file == file) {
            // A macro's body is checked where it expands.
            if !matches!(item.kind, ast::ItemKind::Macro(_)) {
                visitor.item(item);
            }
        }
        let expression_types = visitor.types;
        let callees = checker
            .resolved_callables()
            .iter()
            .filter(|((call_file, ..), _)| *call_file == file)
            .map(|((_, start, end, _), callee)| {
                let declaration = &callee.identity;
                ((*start, *end), (declaration.file, declaration.start, declaration.end))
            })
            .collect();
        let placements = placements(program, checker.type_context());
        Self { expression_types, callees, unsafe_scopes: Vec::new(), placements }
    }
}

impl Frontend {
    fn run(&mut self, input: &Path, loader: &ModuleLoader, options: &FrontendOptions) -> Phase {
        let cfg_set = cfg::CfgSet::of_build(&loader.build);
        self.configure(&cfg_set)?;
        self.lower_imports(input, loader, &cfg_set, options)?;
        let mut declaration_errors =
            semantic::methods::hidden_params(&self.program, &self.imported_modules);
        if options.tooling.is_none() && !declaration_errors.is_empty() {
            return Err(declaration_errors);
        }
        semantic::trait_defaults::materialize_trait_defaults(
            &mut self.program,
            &self.imported_modules,
            &self.sources,
        );
        self.link_libs = collect_program_link_libraries(&self.program)
            .map_err(|error| vec![Diagnostic::error(error.span, error.message)])?;
        self.expand_macros()?;
        cfg::assert_configured(&self.program.items);
        self.select_tests(options);
        if options.entry_import {
            declaration_errors.extend(typeck::check_main(&self.program, &self.imported_modules));
            if options.tooling.is_none() && !declaration_errors.is_empty() {
                return Err(declaration_errors);
            }
        }
        semantic::kernels::lower(&mut self.program, &self.sources).map_err(|error| {
            vec![Diagnostic::error(error.span, error.message).with_code(error.code)]
        })?;

        let layout = loader.build.target.layout;
        let const_generics = semantic::const_generics::lower(
            &mut self.program,
            &self.imported_modules,
            layout,
            &self.sources,
            self.file,
        )
        .map_err(|error| {
            vec![Diagnostic::error(error.span, error.message).with_code(error.code)]
        })?;
        // A module carries its public templates; one that needs a private
        // template would fail in every importer.
        if options.module {
            ensure_none(
                const_generics
                    .private_uses
                    .into_iter()
                    .map(|error| Diagnostic::error(error.span, error.message).with_code(error.code))
                    .collect(),
            )?;
        }
        self.published = const_generics.published;

        let name_errors = match self.resolve_names() {
            Err(errors) if options.tooling.is_none() => return Err(errors),
            // An editor still wants the types of everything else.
            result => declaration_errors
                .into_iter()
                .chain(result.err().unwrap_or_default())
                .collect::<Vec<_>>(),
        };
        let mut checker = TypeChecker::new()
            .with_sources(self.sources.clone())
            .with_imported_modules(&self.imported_modules);
        checker.const_obligations = const_generics.obligations;
        checker.const_conditions = const_generics.conditions;
        checker.const_safe_type_args = const_generics.safe_type_args;
        checker.target = loader.build.target.clone();
        let checked = self.check_types(&mut checker, options);
        if !name_errors.is_empty() {
            let overlaps = |error: &Diagnostic| {
                name_errors.iter().any(|name| match (error.span, name.span) {
                    (Some(error), Some(name)) => {
                        error.file == name.file && error.start < name.end && name.start < error.end
                    }
                    _ => true,
                })
            };
            let mut type_errors = checked.err().unwrap_or_default();
            // These repeat that the name is unknown.
            type_errors.retain(|error| !overlaps(error));
            return Err(name_errors.into_iter().chain(type_errors).collect());
        }
        checked?;
        if options.tooling == Some(Tooling::Facts) {
            return Ok(());
        }
        let mut const_reads = const_generics.reads;
        ensure_none(semantic::const_generics::fold_comptime(
            &mut self.program,
            &self.imported_modules,
            layout,
            &self.sources,
            &mut const_reads,
        ))?;
        self.audit_types()?;
        ensure_none(semantic::constant_division::check_program(&self.program, &self.sources))?;
        self.check_sanitizers(&cfg_set, options);
        self.check_safety(&checker, options.module)?;

        let warnings = semantic::linter::lint_with_const_reads(
            &self.program,
            &self.sources,
            &options.warnings,
            &const_reads,
        );
        self.diagnostics.extend(warnings.into_iter().map(|warning| {
            let diagnostic = if options.warnings.warnings_as_errors {
                Diagnostic::error(warning.span, warning.message)
            } else {
                Diagnostic::warning(warning.span, warning.message)
            };
            diagnostic.with_code(warning.code)
        }));
        if options.warnings.unsafe_operations {
            self.report_unsafety(&options.warnings);
        }
        self.checker = checker;
        profiler::end_phase("safety");
        Ok(())
    }

    /// Turns the inferred unsafe operations into warnings. Only for a program
    /// with no errors.
    fn report_unsafety(&mut self, config: &WarningConfig) {
        for warning in std::mem::take(&mut self.unsafety.warnings) {
            let scopes = &mut self.facts.unsafe_scopes;
            match scopes.iter_mut().find(|scope| scope.offset == warning.scope.start) {
                Some(scope) => scope.operations += 1,
                None => scopes.push(UnsafeScope {
                    offset: warning.scope.start,
                    function: warning.function.clone(),
                    operations: 1,
                }),
            }
            let diagnostic = if config.warnings_as_errors {
                Diagnostic::error(warning.span, warning.message)
            } else {
                Diagnostic::warning(warning.span, warning.message)
            };
            let note = msg::note_unsafe_scope(&warning.function);
            self.diagnostics.push(
                diagnostic
                    .with_code(DiagnosticCode::UnsafeOperation)
                    .with_note(Some(warning.scope), Some(note)),
            );
        }
    }

    fn lower_imports(
        &mut self,
        input: &Path,
        loader: &ModuleLoader,
        cfg_set: &cfg::CfgSet,
        options: &FrontendOptions,
    ) -> Phase {
        let has_tests = options.tooling.is_some()
            && self
                .program
                .items
                .iter()
                .any(|item| crate::attributes::is_test_function(&item.attributes));
        if options.test_harness || has_tests {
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
        let lowering = parser::FileImportResolverHook::new(loader, &self.sources, cfg_set)
            .with_entry_import(options.entry_import)
            .with_recovery(options.tooling.is_some())
            .lower_program_imports(&mut self.program, input.parent(), Some(input))?;
        profiler::end_phase("import lowering");
        self.module_dependencies = lowering.module_dependencies;
        self.transitive_module_deps = lowering.transitive_module_deps;
        self.source_files = lowering.source_files;
        self.diagnostics.extend(lowering.diagnostics);
        self.imported_modules = lowering.module_artifacts;
        match self
            .imported_modules
            .iter()
            .find_map(|module| artifact_compatibility_error(module, loader))
        {
            Some(error) => Err(vec![Diagnostic::unlocated(error)]),
            None => Ok(()),
        }
    }

    /// Configures the unit's own file before its imports are found; import
    /// lowering configures each file it reads (see `cfg::configure_file`).
    fn configure(&mut self, cfg_set: &cfg::CfgSet) -> Phase {
        profiler::begin_phase("cfg");
        let errors = cfg::configure_file(&mut self.program, cfg_set, &self.sources);
        profiler::end_phase("cfg");
        ensure_none(
            errors.into_iter().map(|error| Diagnostic::error(error.span, error.message)).collect(),
        )
    }

    fn expand_macros(&mut self) -> Phase {
        profiler::begin_phase("serialize");
        semantic::serialize::synthesize_serialization_for_program(&mut self.program, &self.sources);
        let display_errors = semantic::enum_display::synthesize(&mut self.program, &self.sources);
        profiler::end_phase("serialize");
        profiler::begin_phase("macro expansion");
        let errors =
            semantic::macro_expand::expand_macros_in_program(&mut self.program, &self.sources);
        profiler::end_phase("macro expansion");
        ensure_none(
            errors
                .into_iter()
                .map(|error| Diagnostic::error(error.span, error.message).with_code(error.code))
                .chain(display_errors)
                .collect(),
        )
    }

    /// Drops `#[test]` functions, or builds the `main` that runs them.
    fn select_tests(&mut self, options: &FrontendOptions) {
        if options.tooling.is_some() {
            return;
        }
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
        let file = self.sources.register_derived(self.file, "<test_harness>", &harness);
        // The harness is written above, so it parses.
        if let Ok(program) = crate::parser::parse_source(&harness, file) {
            self.program.items.extend(program.items);
        }
    }

    fn resolve_names(&mut self) -> Phase {
        profiler::begin_phase("semantic");
        let mut analyzer = Analyzer::new(self.sources.clone());
        analyzer.inject_imported_modules(&self.imported_modules);
        let errors = analyzer.analyze_program(&self.program);
        profiler::end_phase("semantic");
        ensure_none(
            errors
                .into_iter()
                .map(|error| Diagnostic::error(error.span, error.message).with_code(error.code))
                .collect(),
        )
    }

    /// Type-checks the program, applies the rewrites the checker decided on,
    /// and appends the generic instances.
    fn check_types(&mut self, checker: &mut TypeChecker, options: &FrontendOptions) -> Phase {
        let program = &mut self.program;
        profiler::begin_phase("type check");
        TypeChecker::resolve_type_aliases_in_program_with_imports(program, &self.imported_modules);
        semantic::monomorph::spell_out_defaults(program, &self.imported_modules);
        let (errors, mut monomorphs) =
            checker.check_program_with_table(program, &mut CompilerSymbolTable::new());
        if options.tooling.is_some() {
            self.facts = Facts::collect(program, checker, self.file);
        }
        checker.drop_inapplicable_impls(program);
        let rewrites = checker.take_rewrites();
        if options.module {
            // Later phases append generic instances and lambdas, which the
            // source does not declare.
            let templates: Vec<&ast::Item> =
                published_templates(&self.sources, program, self.file).collect();
            self.template_spans = templates.iter().map(|item| item.span).collect();
            let (defaults, foreign) =
                TraitDefaults::collect(&self.sources, &templates, program, &self.imported_modules);
            self.trait_defaults = defaults;
            self.template_facts = template_facts::collect(&templates, &foreign, checker, &rewrites);
        }
        program.items.iter_mut().for_each(|item| {
            rewrites.write_type_arguments(item);
            rewrites.write_casts(item);
        });
        checker.lower_lambdas(program);
        program.items.iter_mut().for_each(|item| rewrites.write_loops_and_constructors(item));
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
                .map(|error| Diagnostic::error(error.span, error.message).with_code(error.code))
                .collect(),
        )?;
        profiler::end_phase("type check");

        self.source_items = program.items.len();
        // Before monomorphization renames generic calls.
        if options.tooling != Some(Tooling::Facts)
            && (options.warnings.unsafe_operations || options.module)
        {
            self.unsafety = unsafety::analyze(
                &program.items,
                &self.imported_modules,
                checker.resolved_callables(),
                &self.sources,
                self.file,
            );
        }
        profiler::begin_phase("monomorph");
        profiler::begin_phase("append_monomorphs fixpoint");
        self.imported_templates = semantic::monomorph::imported_templates(&self.imported_modules);
        let instances = semantic::monomorph::append_monomorphs(
            program,
            &monomorphs,
            &self.imported_modules,
            &self.imported_templates,
            checker,
        );
        ensure_none(instances.err().unwrap_or_default())?;
        typeck::remove_same_type_casts(program, &self.imported_modules);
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
                eprintln!("{}", error.render(&self.sources));
            }
        }
        Ok(())
    }

    /// The static sanitizer findings: with `-fsanitize`, and always for an
    /// editor.
    fn check_sanitizers(&mut self, cfg_set: &cfg::CfgSet, options: &FrontendOptions) {
        let forced = options.tooling.is_some();
        let leaks = forced || cfg_set.contains("sanitize.leak");
        if !leaks && !cfg_set.contains("sanitize.address") {
            return;
        }
        let mut findings = semantic::sanitizer_check::check_program(
            &self.program,
            self.file,
            self.source_items,
            leaks,
        );
        if options.warnings.warnings_as_errors {
            findings.iter_mut().for_each(|finding| finding.severity = Severity::Error);
        }
        self.diagnostics.extend(findings);
    }

    /// The ownership checks. Typeck's lambda, inferred-let, constructor and
    /// monomorph passes preserve source call spans. A rewrite that changes call
    /// dispatch must refresh the typecheck-owned resolution map.
    fn check_safety(&mut self, checker: &TypeChecker, is_module: bool) -> Phase {
        profiler::begin_phase("safety");
        let program = &self.program;
        let resolved_callables = checker.resolved_callables();
        let borrows = semantic::borrow_check::check_program(
            program,
            self.source_items,
            &self.imported_modules,
            resolved_callables,
            checker.consuming_method_calls(),
            is_module.then_some(self.file),
        );
        self.view_flows = borrows.flows;
        ensure_none(
            borrows
                .errors
                .into_iter()
                .map(|error| {
                    Diagnostic::error(error.span, error.message)
                        .with_note(error.note_span, error.note_message)
                })
                .collect(),
        )?;
        ensure_none(
            semantic::scoped_launch::check_program(program, resolved_callables)
                .into_iter()
                .map(|error| {
                    let note = error.launched_at.map(|_| msg::NOTE_TASK_LAUNCHED_HERE.to_string());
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
                        .with_code(error.code)
                        .with_note(error.note_span, error.note_message)
                })
                .collect(),
        )?;
        self.init_plan = moves.init_plan;
        Ok(())
    }
}

/// Why a precompiled module cannot be used in this build.
pub(crate) fn artifact_compatibility_error(
    module: &ModuleArtifact,
    loader: &ModuleLoader,
) -> Option<String> {
    let expected_target = loader.build.target.triple();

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
            if !loader.vfs.is_file(&candidate) {
                continue;
            }
            let Ok(source_text) = loader.vfs.read_to_string(&candidate) else {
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

#[cfg(test)]
mod tests {
    use super::*;

    /// A program that uses each pass that generates ids: macro expansion,
    /// `@dbg` bindings, tuple patterns and the std imports they pull in.
    const PROGRAM: &str = "macro twice(x) { return x + x; }\n\
         i64 total(Optional<[i64, i64]> value) {\n\
         return match value {\n\
         Some([a, b]) : a + b,\n\
         None : 0,\n\
         };\n\
         }\n\
         i64 run() {\n\
         i64 n = @twice(3);\n\
         i64 m = @twice(n);\n\
         i64 shown = @dbg(m);\n\
         [i64, i64] pair = [n, m];\n\
         return total(Some(pair)) + shown;\n\
         }\n";

    #[test]
    fn a_unit_analyzed_twice_in_one_process_is_the_same_program() {
        let first = parser::parse_source(PROGRAM, 0).expect("the program parses");
        let second = parser::parse_source(PROGRAM, 0).expect("the program parses");
        assert_eq!(format!("{first:?}"), format!("{second:?}"), "--emit=ast differs");

        let dir = std::env::temp_dir().join(format!("agc-repeat-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let input = dir.join("main.ag");
        std::fs::write(&input, PROGRAM).unwrap();
        let mut loader = ModuleLoader::new();
        // The repository root holds `std`.
        loader.add_search_dir(Path::new(env!("CARGO_MANIFEST_DIR")).join("../../.."));
        let options = FrontendOptions {
            entry_import: false,
            module: false,
            test_harness: false,
            warnings: WarningConfig::default(),
            tooling: None,
        };
        let analyzed = || {
            let unit = analyze(&input, PROGRAM, &loader, &options);
            let errors: Vec<_> =
                unit.diagnostics.iter().map(|error| error.render(&unit.sources)).collect();
            assert!(!unit.has_errors(), "{errors:?}");
            format!("{:?}", unit.program)
        };
        let (first, second) = (analyzed(), analyzed());
        std::fs::remove_dir_all(&dir).unwrap();
        for generated in ["__silver_dbg_1", ".agc.match_tuple.1.0"] {
            assert!(first.contains(generated), "the program has no {generated}");
        }
        assert!(first == second, "the second analysis of the unit differs from the first");
    }

    #[test]
    fn a_malformed_cfg_in_an_import_keeps_the_file_for_an_editor() {
        let dir = std::env::temp_dir().join(format!("agc-import-cfg-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let dir = std::fs::canonicalize(&dir).unwrap();
        let imported = dir.join("bad.ag");
        std::fs::write(
            &imported,
            "#[cfg()]\ni64 gated() { return 1; }\ni64 kept() { return 2; }\n",
        )
        .unwrap();
        let input = dir.join("main.ag");
        let program = "import bad;\ni64 run() { return kept(); }\n";
        let analyzed = |tooling| {
            let options = FrontendOptions {
                entry_import: false,
                module: false,
                test_harness: false,
                warnings: WarningConfig::default(),
                tooling,
            };
            analyze(&input, program, &ModuleLoader::new(), &options)
        };
        let message = crate::diagnostics::messages::CFG_REQUIRES_AT_LEAST_ONE_ARGUMENT;
        for tooling in [None, Some(Tooling::Diagnostics)] {
            let unit = analyzed(tooling);
            assert!(unit.diagnostics.iter().any(|error| error.message == message), "{tooling:?}");
        }
        // An editor still learns which files the analysis read, so fixing the
        // import analyzes the importer again.
        let unit = analyzed(Some(Tooling::Diagnostics));
        std::fs::remove_dir_all(&dir).unwrap();
        assert!(unit.source_files.contains(&imported), "{:?}", unit.source_files);
    }

    #[test]
    fn a_cfg_passed_to_a_user_macro_folds_where_it_is_written() {
        let program = "macro id(v) { return v; }\n\
             bool on() { return @id(@cfg(debug)); }\n\
             i64 line() { return @id(@line()); }\n";
        let dir = std::env::temp_dir().join(format!("agc-macro-cfg-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let input = dir.join("main.ag");
        let options = FrontendOptions {
            entry_import: false,
            module: false,
            test_harness: false,
            warnings: WarningConfig::default(),
            tooling: None,
        };
        let unit = analyze(&input, program, &ModuleLoader::new(), &options);
        std::fs::remove_dir_all(&dir).unwrap();
        let errors: Vec<_> =
            unit.diagnostics.iter().map(|error| error.render(&unit.sources)).collect();
        assert!(!unit.has_errors(), "{errors:?}");
        let text = format!("{:?}", unit.program);
        assert!(!text.contains("name: \"cfg\""), "an unfolded @cfg is left: {text}");
    }
}
