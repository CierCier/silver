//! Compiling one analyzed source file. The driver's inputs and the build
//! graph's dependency modules take the same steps from here: their libraries,
//! tree shaking, the codegen input, and the module object with its interface.

use std::path::Path;

use inkwell::targets::FileType;

use crate::attributes::{AttributeError, collect_program_link_libraries, extend_unique_libs};
use crate::codegen::CodegenError;
use crate::codegen::llvm_ir::{CodegenInput, CodegenOptions, LlvmIrGenerator};
use crate::frontend::Frontend;
use crate::module_artifact::{ModuleArtifact, ModuleCodeArtifacts};
use crate::semantic;
use crate::semantic::methods::LateMethods;
use crate::target::TargetSpec;

/// The `#[link]` libraries of the unit's program and of the modules it
/// imports, in the order they are first named.
pub(crate) fn native_libs(unit: &Frontend) -> Result<Vec<String>, AttributeError> {
    let own = collect_program_link_libraries(&unit.program)?;
    let mut libs = unit.link_libs.clone();
    extend_unique_libs(&mut libs, &own);
    for module in &unit.imported_modules {
        extend_unique_libs(&mut libs, &module.native_libs);
    }
    Ok(libs)
}

/// Prunes the items nothing reaches, after monomorphization: instantiated
/// generic bodies reference items no earlier scan can see (imported
/// templates arrive bodiless). Returns how many items there were before and
/// after.
pub(crate) fn tree_shake(unit: &mut Frontend, is_module: bool) -> (usize, usize) {
    let before = unit.program.items.len();
    crate::profiler::phase("tree-shake", || {
        semantic::tree_shake::eliminate_dead_ast_items(
            &mut unit.program,
            &unit.sources,
            Some(unit.file),
            is_module,
            &unit.monomorphs,
        )
    });
    (before, unit.program.items.len())
}

/// The late method table of `unit`, which takes over its checker.
pub(crate) fn late_methods(unit: &mut Frontend) -> LateMethods {
    LateMethods::new(
        &unit.program,
        &unit.imported_templates.items,
        std::mem::take(&mut unit.checker),
    )
}

/// Codegen's view of the analyzed `unit`, whose file and text are `source`.
pub(crate) fn codegen_input<'a>(
    unit: &'a Frontend,
    methods: &'a LateMethods,
    source: (&'a Path, &'a str),
    options: CodegenOptions<'a>,
) -> CodegenInput<'a> {
    CodegenInput {
        program: &unit.program,
        imported_modules: &unit.imported_modules,
        imported_templates: &unit.imported_templates,
        methods,
        ownership: &unit.init_plan,
        sources: &unit.sources,
        source,
        options,
    }
}

/// How a unit becomes a module.
pub(crate) struct ModuleUnit<'a> {
    /// The module's name and dotted path.
    pub names: (String, String),
    /// The file and text of the unit.
    pub source: (&'a Path, &'a str),
    pub target: &'a TargetSpec,
    pub code: ModuleCodeArtifacts,
    pub native_libs: Vec<String>,
    /// Whether the unit keeps its inlined globals as they are instead of
    /// making them private.
    pub shares_globals: bool,
    pub tree_shake: bool,
    pub codegen: CodegenOptions<'a>,
}

/// A module that [`emit_module`] wrote.
pub(crate) struct EmittedModule {
    /// The interface importers read, with the device code the object needs.
    pub artifact: ModuleArtifact,
    /// The items before and after tree shaking, when it ran.
    pub shaken: Option<(usize, usize)>,
}

/// Publishes `unit` as a module and writes its object to `object`. The unit
/// keeps its sources, so the caller can report a codegen error.
pub(crate) fn emit_module(
    unit: &mut Frontend,
    module: ModuleUnit,
    object: &Path,
) -> Result<EmittedModule, CodegenError> {
    let ModuleUnit {
        names,
        source,
        target,
        code,
        native_libs,
        shares_globals,
        tree_shake,
        codegen,
    } = module;
    let mut artifact = unit.publish(names, source, target, code, native_libs);
    // Publish source visibility before widening linkage for code generation.
    unit.export_own_items(shares_globals);
    let shaken = tree_shake.then(|| self::tree_shake(unit, true));
    let methods = late_methods(unit);
    let input = codegen_input(unit, &methods, source, codegen);
    let (_, device_bitcode, device_trap_symbols) =
        LlvmIrGenerator::emit_module_file(&input, FileType::Object, object)?;
    artifact.device_bitcode = device_bitcode;
    artifact.device_trap_symbols = device_trap_symbols;
    Ok(EmittedModule { artifact, shaken })
}
