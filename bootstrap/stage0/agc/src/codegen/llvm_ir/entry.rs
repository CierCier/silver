use rustc_hash::FxHashSet as HashSet;
use std::path::{Path, PathBuf};

use rustc_hash::FxHashMap as HashMap;

use inkwell::AddressSpace;
use inkwell::OptimizationLevel;
use inkwell::context::Context;
use inkwell::module::Linkage;
use inkwell::targets::{
    CodeModel, FileType, InitializationConfig, RelocMode, Target, TargetData, TargetMachine,
    TargetTriple,
};
use inkwell::types::{
    AsTypeRef, BasicMetadataTypeEnum, BasicType, BasicTypeEnum, IntType, StructType,
};
use inkwell::values::AsValueRef;
use inkwell::values::{BasicValue, BasicValueEnum, FunctionValue, IntValue, PointerValue};

use crate::codegen::abi;
use crate::codegen::llvm_ir::generate;
use crate::codegen::llvm_ir::{CalledMethod, CodegenInput, FunctionSig, LlvmIrGenerator};
use crate::codegen::{CodegenError, CodegenResult};
use crate::debug_info::DebugContext;
use crate::lexer::Span;
use crate::module_artifact::{ModuleArtifact, ModuleExport, ast_type_from_canonical_key};
use crate::parser::ast;
use crate::types::{StructAttributes, Type};
impl<'ctx> LlvmIrGenerator<'ctx> {
    pub(crate) fn is_private(visibility: &ast::Visibility) -> bool {
        matches!(visibility, ast::Visibility::Private)
    }

    pub(crate) fn method_effective_visibility(
        impl_visibility: &ast::Visibility,
        method_visibility: &ast::Visibility,
    ) -> ast::Visibility {
        if Self::is_private(impl_visibility) || Self::is_private(method_visibility) {
            ast::Visibility::Private
        } else {
            ast::Visibility::Public
        }
    }

    pub(crate) fn apply_function_linkage(
        &self,
        function: FunctionValue<'ctx>,
        visibility: &ast::Visibility,
        attributes: &[ast::Attribute],
    ) {
        let fn_name = function.get_name().to_str().unwrap_or("");
        // Monomorphized generic instances (e.g. alloc__1_u8__...) carry arity markers `__\d+_`
        // and use linkonce_odr so they are shared and deduplicated across compilation units.
        // Method instances (`Owner__method__<hash>`) are name-ambiguous with plain
        // methods, so monomorph tags those with the synthetic
        // `silver_monomorph_instance` attribute instead.
        let is_monomorph = (0..=9).any(|d| fn_name.contains(&format!("__{d}_")))
            || crate::semantic::monomorph::is_monomorph_instance(attributes);
        if is_monomorph {
            self.set_shared_linkage(function, Linkage::LinkOnceODR);
        } else if Self::is_private(visibility)
            && !(self.emit_bt_tables && matches!(fn_name, "main" | "__silver_main"))
        {
            function.set_linkage(Linkage::Internal);
        } else {
            function.set_linkage(Linkage::External);
        }
    }

    /// Lets the linker keep one of several identical definitions of `function`.
    fn set_shared_linkage(&self, function: FunctionValue<'ctx>, linkage: Linkage) {
        function.set_linkage(linkage);
        // COFF has no dedup for bare weak symbols: without an explicit COMDAT,
        // every object keeps its own `.weak.<name>.*` copy and the link fails
        // with duplicate symbols. An `any` COMDAT deduplicates on COFF exactly
        // like linkonce_odr does on ELF (this is what Clang emits for C++
        // inline functions).
        let comdat = self.module.get_or_insert_comdat(function.get_name().to_str().unwrap_or(""));
        comdat.set_selection_kind(inkwell::comdat::ComdatSelectionKind::Any);
        function.as_global_value().set_comdat(comdat);
    }

    /// Shares the exported method `symbol` of an impl such as `impl Box<Item>`.
    /// Importers get that impl as a template and emit the method too, and COFF
    /// rejects a strong definition next to theirs. Weak rather than linkonce:
    /// the module's object must keep a method that the module does not call.
    pub(crate) fn share_definition(&self, symbol: &str) {
        if let Some(function) = self.module.get_function(symbol)
            && function.get_linkage() == Linkage::External
        {
            self.set_shared_linkage(function, Linkage::WeakODR);
        }
    }

    /// Defines the libm functions that the UCRT has only as inline functions in
    /// `<math.h>`, so that calls to them link. As in that header, `hypotf` calls
    /// the exported `_hypotf`. Device code replaces both by name, so this must
    /// come after kernels are lowered and module bitcode is captured.
    pub(crate) fn define_ucrt_inline_functions(&self) -> CodegenResult<()> {
        if !self.module.get_triple().as_str().to_string_lossy().contains("msvc") {
            return Ok(());
        }
        let f32_ty = self.context.f32_type();
        for (name, callee, params) in [("fabsf", "llvm.fabs.f32", 1), ("hypotf", "_hypotf", 2)] {
            let ty = f32_ty.fn_type(&vec![f32_ty.into(); params], false);
            let Some(function) = self.module.get_function(name) else { continue };
            if function.count_basic_blocks() > 0
                || function.get_type() != ty
                || function.as_global_value().as_pointer_value().get_first_use().is_none()
            {
                continue;
            }
            let callee = self
                .module
                .get_function(callee)
                .unwrap_or_else(|| self.module.add_function(callee, ty, None));
            let builder = self.context.create_builder();
            builder.position_at_end(self.context.append_basic_block(function, "entry"));
            let args: Vec<_> = function.get_param_iter().map(Into::into).collect();
            let result = builder.build_call(callee, &args, "result")?;
            builder.build_return(result.try_as_basic_value().basic().as_ref().map(|value| value as _))?;
            self.set_shared_linkage(function, Linkage::LinkOnceODR);
        }
        Ok(())
    }

    /// Apply `#[inline(always)]` as the LLVM alwaysinline attribute, so the
    /// always-inline pass inlines the function into every caller.
    pub(crate) fn apply_inline_always_attribute(
        function: FunctionValue<'ctx>,
        attributes: &[ast::Attribute],
        context: &inkwell::context::Context,
    ) {
        if crate::attributes::function_always_inline(attributes) {
            let kind_id = inkwell::attributes::Attribute::get_named_enum_kind_id("alwaysinline");
            let attr = context.create_enum_attribute(kind_id, 0);
            function.add_attribute(inkwell::attributes::AttributeLoc::Function, attr);
        }
    }

    /// Apply `#[target_feature("name")]` attributes as an LLVM
    /// `target-features` function attribute, so the x86 backend may select
    /// instructions from the listed feature sets for this function only.
    /// Calling such a function on a CPU lacking the feature is illegal —
    /// guard with the runtime probes in `std/cpu.ag`.
    pub(crate) fn apply_target_feature_attributes(
        function: FunctionValue<'ctx>,
        attributes: &[ast::Attribute],
    ) {
        let Some(features) = crate::attributes::function_target_features(attributes) else {
            return;
        };
        let kind =
            std::ffi::CString::new("target-features").expect("target-features contains no NUL");
        let value = std::ffi::CString::new(features).expect("feature string contains no NUL");
        unsafe {
            llvm_sys::core::LLVMAddTargetDependentFunctionAttr(
                function.as_value_ref(),
                kind.as_ptr(),
                value.as_ptr(),
            );
        }
    }

    /// Generates the module of `input` up to its function bodies.
    fn begin(
        context: &'ctx Context,
        input: &CodegenInput<'ctx>,
    ) -> CodegenResult<(Self, TargetMachine, String)> {
        let options = &input.options;
        let module = context.create_module("silver");
        let builder = context.create_builder();
        // One resolved triple drives both the ABI handler and the module
        // triple: a windows triple must select Win64 struct passing, and the
        // default must be the host triple (not a hardcoded Linux triple).
        let triple = options.target.map(str::to_string).unwrap_or_else(|| {
            TargetMachine::get_default_triple()
                .as_str()
                .to_string_lossy()
                .into_owned()
        });
        let debug = options.debug_info.then(|| {
            let (path, text) = input.source;
            let main_file_id = crate::lexer::register_source(&path.to_string_lossy(), text);
            DebugContext::new(context, &module, main_file_id, path, text)
        });
        let mut generator = LlvmIrGenerator {
            ownership: input.ownership.clone(),
            owner_function: None,
            owner_states: HashMap::default(),
            indexed_owner_states: HashMap::default(),
            borrowed_binding_states: HashMap::default(),
            local_borrowed_owners: Vec::new(),
            promoted_ref_slots: HashMap::default(),
            dropping_self_owner: None,
            context,
            module,
            builder,
            current_fn: None,
            current_return_type: None,
            variables: vec![HashMap::default()],
            argument_type_scopes: Vec::new(),
            function_sigs: HashMap::default(),
            private_symbols: HashMap::default(),
            function_name_to_symbol: HashMap::default(),
            imported_function_links: HashMap::default(),
            extern_globals: HashMap::default(),
            global_variables: HashMap::default(),
            inline_global_owner: options.inline_global_owner.map(Path::to_path_buf),
            global_const_values: HashMap::default(),
            const_global_initializers: HashMap::default(),
            const_eval_stack: Vec::new(),
            const_int_cache: HashMap::default(),
            struct_types: HashMap::default(),
            struct_fields: HashMap::default(),
            union_types: HashSet::default(),
            struct_attributes: HashMap::default(),
            enum_variant_payload_types: HashMap::default(),
            enum_backing_types: HashMap::default(),
            enum_variants: HashMap::default(),
            enum_payload_layouts: HashMap::default(),
            defers: vec![vec![]],
            volatile_globals: HashSet::default(),
            type_aliases: HashSet::default(),
            static_local_counter: 0,
            method_receivers: HashMap::default(),
            method_overload_signatures: HashMap::default(),
            overloaded_method_names: HashSet::default(),
            string_constants: HashMap::default(),
            struct_generics: HashMap::default(),
            free_function_sigs: HashMap::default(),
            source_function_symbols: HashMap::default(),
            generic_impl_templates: HashMap::default(),
            methods: input.methods,
            imported_templates: input.imported_templates,
            generic_function_templates: HashMap::default(),
            late_instances: Default::default(),
            late_caller: None,
            kernel_entries: Vec::new(),
            kernel_ptx_placeholder: None,
            drop_trait_impl_owners: HashSet::default(),
            display_trait_impl_owners: HashSet::default(),
            loop_stack: Vec::new(),
            doc_comments: Vec::new(),
            loop_defers_base: Vec::new(),
            hidden_scopes: Vec::new(),
            symbol_table: Default::default(),
            debug,
            debug_nested: false,
            fn_source_info: rustc_hash::FxHashMap::default(),
            stable_places: rustc_hash::FxHashSet::default(),
            abi_handler: abi::get_abi_handler(&triple),
            temp_counter: 0,
            rvalue_temporaries: Default::default(),
            task_trampoline_counter: 0,
            leak_check: options.leak_check,
            sanitize: options.sanitize,
            no_sanitize_fns: HashSet::default(),
            emit_bt_tables: options.emit_bt_tables,
            root_symbols: HashSet::default(),
            keep_items: Vec::new(),
            noreturn_functions: Self::default_noreturn_functions(),
        };
        // The target layout comes before declaring imported modules, which
        // query the layout of imported enums.
        Target::initialize_all(&InitializationConfig::default());
        generator
            .module
            .set_triple(&inkwell::targets::TargetTriple::create(&triple));
        let machine = create_target_machine(&triple, generate::map_opt_level(options.opt_level))?;
        generator
            .module
            .set_data_layout(&machine.get_target_data().get_data_layout());
        generator.declare_imported_modules(input.program, input.imported_modules)?;
        Ok((generator, machine, triple))
    }

    /// The program's LLVM IR as text, before any optimization.
    pub fn generate_ir(input: &CodegenInput<'_>) -> CodegenResult<String> {
        let context = Context::create();
        let (mut generator, ..) = LlvmIrGenerator::begin(&context, input)?;
        generator.generate_program(input.program, input.imported_modules)?;
        generator.emit_sanitize_entry_thunk();
        generator.define_ucrt_inline_functions()?;
        generator.apply_sanitize_attributes();
        generator.collect_doc_comments(input.program);
        generator.emit_backtrace_table();
        Ok(generator.finish())
    }

    /// Emits an object or assembly file at `path`. Returns every file
    /// written, in link order; only `split` makes that more than one.
    pub fn emit_file(
        input: &CodegenInput<'_>,
        file_type: FileType,
        path: &Path,
    ) -> CodegenResult<Vec<PathBuf>> {
        Self::emit_file_inner(input, file_type, path, false).map(|(paths, _, _)| paths)
    }

    /// Emits a module object at `path` and returns its debug-stripped,
    /// pre-optimization LLVM bitcode plus any std trap symbol names for
    /// downstream `#[kernel]` device linking.
    pub fn emit_module_file(
        input: &CodegenInput<'_>,
        file_type: FileType,
        path: &Path,
    ) -> CodegenResult<(Vec<PathBuf>, Vec<u8>, Vec<String>)> {
        Self::emit_file_inner(input, file_type, path, true)
    }

    fn emit_file_inner(
        input: &CodegenInput<'_>,
        file_type: FileType,
        path: &Path,
        capture_bitcode: bool,
    ) -> CodegenResult<(Vec<PathBuf>, Vec<u8>, Vec<String>)> {
        use crate::profiler::phase;
        let options = &input.options;
        let context = Context::create();
        let (mut generator, machine, triple) = LlvmIrGenerator::begin(&context, input)?;
        let elf = !crate::codegen::abi::target_is_windows(Some(&triple))
            && !crate::codegen::abi::target_is_wasm(Some(&triple))
            && !triple.contains("apple");
        // Split objects rely on ELF symbol semantics and on bt_tables'
        // ELF writer for debug builds. Disable splitting under ASAN so
        // module-level sanitizer ctors and global redzone tables stay intact.
        let split =
            options.split && elf && file_type == FileType::Object && !options.sanitize.any();
        if !options.debug_info {
            generator.emit_bt_debug_tables(&crate::codegen::bt_tables::BtTables::default());
        }
        phase("codegen IR generation", || {
            generator.generate_program(input.program, input.imported_modules)?;
            generator.emit_sanitize_entry_thunk();
            Ok::<(), CodegenError>(())
        })?;
        phase("eliminate dead functions", || {
            generator.eliminate_dead_functions(&machine)
        })?;
        let (bitcode, trap_symbols) = if capture_bitcode {
            (
                super::nvptx::serialize_stripped_bitcode(&generator.module),
                generator.std_device_trap_symbols(),
            )
        } else {
            (Vec::new(), Vec::new())
        };
        generator.define_ucrt_inline_functions()?;
        phase("emit backtrace table", || {
            generator.emit_backtrace_table();
            if options.debug_info && elf && file_type == FileType::Object {
                generator.reserve_bt_debug_tables();
            }
        });
        // The inliner rewrites debug locations, so debug metadata must be
        // final before the opt pipeline runs.
        phase("finalize debug info", || generator.finalize_debug());
        generator.apply_sanitize_attributes();
        phase("LLVM opt passes", || {
            generate::run_module_optimization_passes(
                &generator.module,
                &machine,
                generate::wasm_min_opt_level(Some(&triple), options.opt_level),
                options.sanitize.address,
            )
        })?;
        let paths = generator.emit_machine_code(
            &machine,
            &triple,
            options.opt_level,
            file_type,
            path,
            split,
            options.debug_info,
        )?;
        Ok((paths, bitcode, trap_symbols))
    }

    /// Emits the finished module to `path`. With `split`, a large module
    /// becomes several objects emitted in parallel, written to
    /// [`part_object_path`]s (see partition.rs). `bt_tables` fills the
    /// backtrace tables from the objects' DWARF. Returns every file written,
    /// in link order.
    #[expect(
        clippy::too_many_arguments,
        reason = "codegen context threading; a config struct would hide more than it clarifies"
    )]
    fn emit_machine_code(
        &mut self,
        machine: &TargetMachine,
        triple: &str,
        opt_level: Option<&str>,
        file_type: FileType,
        path: &Path,
        split: bool,
        bt_tables: bool,
    ) -> CodegenResult<Vec<PathBuf>> {
        if file_type == FileType::Assembly {
            crate::profiler::begin_phase("LLVM machine emit");
            machine
                .write_to_file(&self.module, file_type, path)
                .map_err(|e| {
                    CodegenError::new(format!(
                        "failed to emit assembly file via LLVM target machine to {}: {e}",
                        path.display()
                    ))
                })?;
            crate::profiler::end_phase("LLVM machine emit");
            return Ok(vec![path.to_path_buf()]);
        }

        let level = generate::map_opt_level(opt_level);
        crate::profiler::begin_phase("partition module");
        let plan = split
            .then(|| super::partition::SplitPlan::prepare(&self.module, level))
            .flatten();
        crate::profiler::end_phase("partition module");

        crate::profiler::begin_phase("LLVM machine emit");
        let mut objects = match &plan {
            Some(plan) => plan.emit(&self.module, triple, level)?,
            // `fill_bt_tables` may emit this module again.
            None if bt_tables => vec![emit_object_from_copy(machine, &self.module)?],
            None => vec![emit_object(machine, &self.module)?],
        };
        crate::profiler::end_phase("LLVM machine emit");

        if bt_tables && self.emit_bt_tables {
            self.fill_bt_tables(machine, &mut objects)?;
        }

        objects
            .iter()
            .enumerate()
            .map(|(part, object)| {
                let part_path = part_object_path(path, part);
                std::fs::write(&part_path, object).map_err(|e| {
                    CodegenError::new(format!(
                        "failed to write object file {}: {e}",
                        part_path.display()
                    ))
                })?;
                Ok(part_path)
            })
            .collect()
    }

    /// The runtime backtrace walker needs exact source lines and spilled
    /// argument offsets, but DWARF sections are not loaded into the running
    /// binary. Parse the emitted objects and fold those into alloc'd,
    /// link-time-resolved tables in the first object, which holds the
    /// reserved table symbols and references every function.
    fn fill_bt_tables(
        &mut self,
        machine: &TargetMachine,
        objects: &mut [Vec<u8>],
    ) -> CodegenResult<()> {
        crate::profiler::begin_phase("DWARF backtrace parsing");
        let mut fn_debug = Vec::new();
        for object in objects.iter() {
            let mut debug = crate::codegen::dwarf_bt::parse_object_debug_lines(object);
            // Lines come keyed by symbol, parameters by DWARF linkage name,
            // which keeps a promoted local's original name.
            let linkage_name = |f: &crate::codegen::dwarf_bt::BtFnDebug| {
                super::partition::source_name(&f.name).to_string()
            };
            let targets: rustc_hash::FxHashSet<String> = debug.iter().map(linkage_name).collect();
            let params = crate::codegen::dwarf_bt::parse_object_params(object, &targets);
            let by_name: rustc_hash::FxHashMap<String, usize> = debug
                .iter()
                .enumerate()
                .map(|(i, f)| (linkage_name(f), i))
                .collect();
            for (name, p) in params {
                if let Some(&i) = by_name.get(&name) {
                    debug[i].params = p;
                }
            }
            fn_debug.append(&mut debug);
        }
        let tables = self.resolve_bt_tables(fn_debug);
        crate::profiler::end_phase("DWARF backtrace parsing");

        crate::profiler::begin_phase("write backtrace tables");
        let patched = crate::codegen::bt_tables::write_into_elf(&objects[0], &tables);
        crate::profiler::end_phase("write backtrace tables");
        match (patched, objects) {
            (Some(patched), [first, ..]) => *first = patched,
            // Not an ELF object with the reservation intact (COFF, or
            // reservation skipped): emit the tables as LLVM globals and
            // re-emit. Functions do not move, so the offsets still hold.
            (None, [only]) => {
                crate::profiler::begin_phase("LLVM machine emit (tables)");
                self.emit_bt_debug_tables(&tables);
                *only = emit_object_from_copy(machine, &self.module)?;
                crate::profiler::end_phase("LLVM machine emit (tables)");
            }
            // Split objects are ELF only and the first one references every
            // function, so the writer cannot miss a precondition here.
            _ => {
                return Err(CodegenError::new(
                    "internal error: backtrace tables do not fit the split objects",
                ));
            }
        }
        Ok(())
    }

    fn declare_imported_modules(
        &mut self,
        program: &ast::Program,
        imported_modules: &[ModuleArtifact],
    ) -> CodegenResult<()> {
        for module in imported_modules {
            for export in module.link_exports() {
                if export.is_struct() {
                    self.struct_types
                        .entry(export.name.clone())
                        .or_insert_with(|| self.context.opaque_struct_type(&export.name));
                    let types = imported_field_types(export)?;
                    let names = export.fields.iter().map(|field| field.name.clone());
                    let fields = names.zip(types).collect();
                    self.struct_fields.insert(export.name.clone(), fields);
                    if let Some(layout) = export.layout {
                        let attributes = StructAttributes {
                            packed: layout.packed,
                            align: layout.declared_align.map(|align| align as usize),
                            ..StructAttributes::default()
                        };
                        self.struct_attributes
                            .insert(export.name.clone(), attributes);
                    }
                    if !export.type_params.is_empty() {
                        self.struct_generics
                            .insert(export.name.clone(), export.type_params.clone());
                    }
                } else if export.is_enum() {
                    if let Some(backing) = &export.enum_backing_type {
                        if let Ok(ty) = ast_type_from_canonical_key(backing) {
                            if let ast::TypeKind::Primitive(primitive) = *ty.kind {
                                self.enum_backing_types
                                    .insert(export.name.clone(), primitive);
                            }
                        }
                    }
                    // Discriminants cross the boundary so imported enums
                    // match on the same values; payload layouts are set in
                    // the body phase below, once all struct bodies exist.
                    self.enum_variants
                        .insert(export.name.clone(), imported_variants(export));
                }
            }
        }

        // Register program structs and enums metadata before declaring imported functions
        for item in &program.items {
            match &item.kind {
                ast::ItemKind::Struct(struct_item) => {
                    self.register_struct_fields(struct_item, &item.attributes);
                }
                ast::ItemKind::Enum(enum_item) => {
                    self.register_enum_metadata(enum_item)?;
                }
                _ => {}
            }
        }

        // Lay out imported struct/enum bodies BEFORE function signatures
        // lower parameter types: a body set after its first use leaves the
        // declaration with opaque members, silently mistyping cross-unit
        // calls. Fixpoint over dependency order; leftovers keep today's
        // behavior in the loop below.
        self.lay_out_imported_types(imported_modules)?;

        // Pointer/reference-owner method aliases (`S*::m` -> `S::m`) are
        // registered after direct exports so every imported overload stays
        // reachable while direct `S::m` exports keep precedence.
        let mut pointer_owner_aliases: Vec<(String, String)> = Vec::new();
        for module in imported_modules {
            for (export, is_internal) in module
                .exports
                .iter()
                .map(|export| (export, false))
                .chain(module.internal_exports.iter().map(|export| (export, true)))
            {
                match export.kind {
                    crate::module_artifact::ExportKind::Function => {
                        // Generic function exports have no concrete signature
                        // to declare here (fn(T) -> T cannot lower); call sites
                        // monomorphize to mangled instances (identity__i64)
                        // which are declared from the monomorphized items.
                        if !export.type_params.is_empty() {
                            continue;
                        }
                        let llvm_name = export
                            .link_name
                            .clone()
                            .unwrap_or_else(|| export.name.clone());
                        if is_internal {
                            self.private_symbols.insert(
                                llvm_name.clone(),
                                super::PrivateScope::Module(module.source_path.clone()),
                            );
                        }
                        let (params, return_type) =
                            crate::types::parse_canonical_function_signature(&export.signature)
                                .map_err(CodegenError::new)?;
                        let param_ast = params
                            .into_iter()
                            .map(|param| param.to_ast())
                            .collect::<Vec<_>>();
                        let return_ast = if matches!(return_type, Type::Unit) {
                            None
                        } else {
                            Some(return_type.to_ast())
                        };
                        self.imported_function_links
                            .insert(export.name.clone(), llvm_name.clone());
                        // Method lookup names an array owner, also behind a
                        // reference or pointer, by the array's hashed token.
                        if let Some((owner, method)) = export.name.rsplit_once("::")
                            && owner.contains("Array<")
                            && let Ok(owner) = Type::from_canonical_key(owner)
                            && let array @ Type::Array { .. } = owner.strip_refs()
                        {
                            let alias = format!(
                                "{}::{method}",
                                crate::mangling::array_owner(&array.canonical_key())
                            );
                            self.register_source_function_symbol(&alias, &llvm_name);
                            self.imported_function_links
                                .insert(alias, llvm_name.clone());
                        } else if let Some((owner, method)) = export.name.rsplit_once("::")
                            && let Ok(owner_ty @ (Type::Pointer { .. } | Type::Reference { .. })) =
                                Type::from_canonical_key(owner)
                            && let Some(target) = Self::owner_name_from_type(&owner_ty.to_ast())
                        {
                            pointer_owner_aliases
                                .push((format!("{target}::{method}"), llvm_name.clone()));
                        }
                        self.register_source_function_symbol(&export.name, &llvm_name);
                        if let Some((owner, method)) = export.name.rsplit_once("::")
                            && crate::mangling::is_cast_method(method)
                            && let Ok(owner) = Type::from_canonical_key(owner)
                            && let Some(owner) = Self::owner_name_from_type(&owner.to_ast())
                        {
                            self.method_overload_signatures
                                .entry((owner, method.to_string()))
                                .or_default()
                                .push(super::FreeFunctionSig {
                                    params: param_ast.iter().map(|ty| Type::from_ast(ty).canonical_key()).collect(),
                                    return_type: return_ast.as_ref().map(|ty| Type::from_ast(ty).canonical_key()),
                                    is_variadic: false,
                                    declaration: None,
                                });
                        }
                        let signature = FunctionSig {
                            params: param_ast.clone(),
                            return_type: return_ast.clone(),
                            is_variadic: export.is_variadic,
                            is_slice_variadic: false,
                            linkage: export.abi.clone(),
                        };
                        self.register_function_signature(&llvm_name, signature.clone());
                        // The pass-1 scan for `impl Drop` sees only the items of
                        // `program`, not those of a module that is linked.
                        if export.impl_trait.as_deref() == Some("Drop")
                            && let Some((owner, _)) = export.name.rsplit_once("::")
                        {
                            self.drop_trait_impl_owners.insert(owner.to_string());
                        }
                        // Trait-visibility bridge: `impl Display for Owner`
                        // items from cached modules never enter
                        // `program.items`, so the pass-1
                        // `display_trait_impl_owners` scan cannot see them.
                        if export.impl_trait.as_deref() == Some("Display")
                            && let Some((owner, _)) = export.name.rsplit_once("::")
                        {
                            self.display_trait_impl_owners.insert(owner.to_string());
                        }
                        if self.module.get_function(&llvm_name).is_none() {
                            let fn_ty = self.lower_function_type(
                                &signature.params,
                                signature.return_type.as_ref(),
                                signature.is_variadic,
                                signature.linkage.clone(),
                            )?;
                            let function = self.module.add_function(&llvm_name, fn_ty, None);
                            self.apply_abi_attributes(function, &signature)?;
                        }
                    }
                    crate::module_artifact::ExportKind::Struct => {
                        let is_union = is_union(export);
                        if is_union {
                            self.union_types.insert(export.name.clone());
                        }
                        let Some(struct_ty) = self.struct_types.get(&export.name).copied() else {
                            continue;
                        };
                        if is_union {
                            self.set_union_body(struct_ty, export);
                        } else {
                            let types = imported_field_types(export)?;
                            self.set_struct_body(struct_ty, &types, export)?;
                        }
                    }
                    crate::module_artifact::ExportKind::Enum => {
                        if let Some(backing) = &export.enum_backing_type {
                            let ty =
                                ast_type_from_canonical_key(backing).map_err(CodegenError::new)?;
                            if let ast::TypeKind::Primitive(primitive) = *ty.kind {
                                self.enum_backing_types
                                    .insert(export.name.clone(), primitive);
                            }
                        }
                        self.enum_variants
                            .insert(export.name.clone(), imported_variants(export));
                        // Register payload layouts for imported enums with payload
                        // variants. Generic enums defer layout to the monomorphized
                        // concrete instantiation (fields may reference T).
                        if export.type_params.is_empty() {
                            let mut variant_payload_types: HashMap<String, Vec<ast::Type>> =
                                HashMap::default();
                            for variant in &export.enum_variants {
                                if variant.payload_types.is_empty() {
                                    continue;
                                }
                                let payload_types: Vec<ast::Type> = variant
                                    .payload_types
                                    .iter()
                                    .map(|key| ast_type_from_canonical_key(key))
                                    .collect::<Result<Vec<_>, _>>()
                                    .unwrap_or_else(|_| vec![]);
                                variant_payload_types.insert(variant.name.clone(), payload_types);
                            }
                            self.register_imported_payloads(&export.name, variant_payload_types)?;
                        }
                    }
                    crate::module_artifact::ExportKind::Trait => {}
                    crate::module_artifact::ExportKind::Constant
                    | crate::module_artifact::ExportKind::Global => {
                        if let Some(const_val_str) = &export.const_value {
                            if let Ok(val) = const_val_str.parse::<i128>() {
                                self.global_const_values.insert(export.name.clone(), val);
                            }
                        }
                        let link_name = export
                            .link_name
                            .clone()
                            .unwrap_or_else(|| export.name.clone());
                        let ty_ast = export
                            .type_key
                            .as_deref()
                            .map(ast_type_from_canonical_key)
                            .transpose()
                            .map_err(CodegenError::new)?;
                        if let Some(ast_ty) = ty_ast {
                            self.extern_globals
                                .insert(export.name.clone(), ast_ty.clone());
                            let llvm_ty = self.lower_basic_type(&ast_ty)?;
                            if self.module.get_global(&link_name).is_none() {
                                let global = self.module.add_global(
                                    llvm_ty,
                                    Some(inkwell::AddressSpace::default()),
                                    &link_name,
                                );
                                global.set_linkage(inkwell::module::Linkage::External);
                                if export.kind == crate::module_artifact::ExportKind::Constant {
                                    global.set_constant(true);
                                }
                            }
                        }
                    }
                    crate::module_artifact::ExportKind::TypeAlias => {
                        self.type_aliases.insert(export.name.clone());
                    }
                }
            }
        }
        for (alias, llvm_name) in pointer_owner_aliases {
            self.register_source_function_symbol(&alias, &llvm_name);
            self.imported_function_links
                .entry(alias)
                .or_insert(llvm_name);
        }

        Ok(())
    }

    /// Records the payload types of an imported enum and lays them out.
    fn register_imported_payloads(
        &mut self,
        name: &str,
        payload_types: HashMap<String, Vec<ast::Type>>,
    ) -> CodegenResult<()> {
        if let Some(struct_ty) =
            self.enum_payload_layout(payload_types.values().map(Vec::as_slice))?
        {
            self.enum_payload_layouts
                .insert(name.to_string(), struct_ty);
            self.struct_types.insert(name.to_string(), struct_ty);
        }
        self.enum_variant_payload_types
            .insert(name.to_string(), payload_types);
        Ok(())
    }

    fn lay_out_imported_types(&mut self, imported_modules: &[ModuleArtifact]) -> CodegenResult<()> {
        // Enums whose variants carry payloads (payload layouts required).
        let mut payload_enums: HashSet<String> = HashSet::default();
        for module in imported_modules {
            for export in module.link_exports() {
                if export.kind == crate::module_artifact::ExportKind::Enum
                    && export.type_params.is_empty()
                    && export
                        .enum_variants
                        .iter()
                        .any(|v| !v.payload_types.is_empty())
                {
                    payload_enums.insert(export.name.clone());
                }
            }
        }

        let mut bodied: HashSet<String> = HashSet::default();
        // Bounded fixpoint: each round sets every body whose members are
        // ready; dependency chains resolve round by round.
        let rounds = imported_modules.len() + 1;
        for _ in 0..rounds {
            let mut progress = false;
            for module in imported_modules {
                for export in module.link_exports() {
                    match export.kind {
                        crate::module_artifact::ExportKind::Struct => {
                            if bodied.contains(&export.name) || !export.type_params.is_empty() {
                                continue;
                            }
                            if is_union(export) {
                                if let Some(struct_ty) =
                                    self.struct_types.get(&export.name).copied()
                                {
                                    progress |= self.set_union_body(struct_ty, export);
                                    bodied.insert(export.name.clone());
                                }
                                continue;
                            }
                            let field_types = imported_field_types(export)?;
                            if !field_types
                                .iter()
                                .all(|t| self.imported_layout_ready(t, &bodied, &payload_enums))
                            {
                                continue;
                            }
                            if let Some(struct_ty) = self.struct_types.get(&export.name).copied() {
                                progress |=
                                    self.set_struct_body(struct_ty, &field_types, export)?;
                            } else {
                                // Lowering the fields still reports their errors.
                                for field in &field_types {
                                    self.lower_basic_type(field)?;
                                }
                            }
                            bodied.insert(export.name.clone());
                        }
                        crate::module_artifact::ExportKind::Enum => {
                            if bodied.contains(&export.name)
                                || !export.type_params.is_empty()
                                || !payload_enums.contains(&export.name)
                            {
                                continue;
                            }
                            let mut variant_payload_types: HashMap<String, Vec<ast::Type>> =
                                HashMap::default();
                            let mut ready = true;
                            for variant in &export.enum_variants {
                                if variant.payload_types.is_empty() {
                                    continue;
                                }
                                let payload_types: Vec<ast::Type> = variant
                                    .payload_types
                                    .iter()
                                    .map(|key| ast_type_from_canonical_key(key))
                                    .collect::<Result<Vec<_>, _>>()
                                    .map_err(CodegenError::new)?;
                                for pt in &payload_types {
                                    if !self.imported_layout_ready(pt, &bodied, &payload_enums) {
                                        ready = false;
                                        break;
                                    }
                                }
                                if !ready {
                                    break;
                                }
                                variant_payload_types.insert(variant.name.clone(), payload_types);
                            }
                            if !ready {
                                continue;
                            }
                            self.register_imported_payloads(&export.name, variant_payload_types)?;
                            bodied.insert(export.name.clone());
                            progress = true;
                        }
                        _ => {}
                    }
                }
            }
            if !progress {
                break;
            }
        }
        Ok(())
    }

    /// Gives an opaque imported union its byte storage. Returns whether it
    /// was opaque.
    fn set_union_body(&self, union_ty: StructType<'ctx>, export: &ModuleExport) -> bool {
        let opaque = union_ty.count_fields() == 0;
        if opaque {
            let size = export.layout.and_then(|l| l.size).unwrap_or(0);
            let bytes = self.context.i8_type().array_type(size as u32);
            union_ty.set_body(&[bytes.into()], false);
        }
        opaque
    }

    /// Lowers the fields of an imported struct and gives them to `struct_ty`
    /// if it is still opaque, which is what it returns.
    fn set_struct_body(
        &mut self,
        struct_ty: StructType<'ctx>,
        field_types: &[ast::Type],
        export: &ModuleExport,
    ) -> CodegenResult<bool> {
        let llvm_fields = field_types
            .iter()
            .map(|field| self.lower_basic_type(field))
            .collect::<CodegenResult<Vec<_>>>()?;
        let opaque = struct_ty.count_fields() == 0;
        if opaque {
            self.set_struct_layout(struct_ty, &export.name, llvm_fields)?;
        }
        Ok(opaque)
    }

    /// True when `ty` has a complete LLVM layout in this unit already:
    /// primitives and pointers never need member bodies; named types need a
    /// bodied struct (or a complete enum: backing plus payload layout when
    /// variants carry payloads). Anything else defers to a later fixpoint
    /// round.
    fn imported_layout_ready(
        &self,
        ty: &ast::Type,
        bodied: &HashSet<String>,
        payload_enums: &HashSet<String>,
    ) -> bool {
        match ty.kind.as_ref() {
            ast::TypeKind::Primitive(_)
            | ast::TypeKind::Function(_)
            | ast::TypeKind::Generic(_) => true,
            ast::TypeKind::Value(_) => false,
            ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_) | ast::TypeKind::Slice(_) => {
                true
            }
            ast::TypeKind::Array(a) => {
                self.imported_layout_ready(&a.element_type, bodied, payload_enums)
            }
            ast::TypeKind::Tuple(ts) => ts
                .iter()
                .all(|t| self.imported_layout_ready(t, bodied, payload_enums)),
            ast::TypeKind::Optional(inner) => {
                self.imported_layout_ready(inner, bodied, payload_enums)
            }
            ast::TypeKind::Named(named) => {
                if let Some(args) = &named.generics
                    && !args
                        .iter()
                        .all(|g| self.imported_layout_ready(g, bodied, payload_enums))
                {
                    return false;
                }
                if named.path.is_empty() {
                    return false;
                }
                let base = &named.path[0].name;
                if bodied.contains(base) {
                    return true;
                }
                if self.union_types.contains(base) {
                    return false;
                }
                if self.enum_backing_types.contains_key(base) {
                    return !payload_enums.contains(base)
                        || self.enum_payload_layouts.contains_key(base);
                }
                false
            }
        }
    }

    /// The primitive type `name` spells.
    fn primitive_named(name: &str) -> Option<ast::Type> {
        crate::types::parse_primitive_name(name).map(|primitive| ast::Type {
            kind: Box::new(ast::TypeKind::Primitive(primitive)),
            span: Span::default(),
        })
    }

    /// Fetch (or create) the canonical LLVM declaration for a WebAssembly
    /// intrinsic. `add_function` would produce a declaration without the
    /// intrinsic's required attributes/immarg markers, which the wasm backend
    /// then fails to select; `LLVMGetIntrinsicDeclaration` returns the proper
    /// signature-attributed intrinsic.
    fn wasm_intrinsic(
        &mut self,
        name: &str,
        params: &[BasicTypeEnum<'ctx>],
    ) -> FunctionValue<'ctx> {
        let cname = std::ffi::CString::new(name).expect("intrinsic name has no NUL");
        let mut param_refs: Vec<llvm_sys::prelude::LLVMTypeRef> =
            params.iter().map(|p| p.as_type_ref()).collect();
        let value = unsafe {
            let id = llvm_sys::core::LLVMLookupIntrinsicID(cname.as_ptr(), name.len());
            llvm_sys::core::LLVMGetIntrinsicDeclaration(
                self.module.as_mut_ptr(),
                id,
                param_refs.as_mut_ptr(),
                param_refs.len(),
            )
        };
        unsafe { FunctionValue::new(value) }.expect("intrinsic declaration is a FunctionValue")
    }

    /// True when this module targets a WebAssembly triple.
    pub(super) fn is_wasm_target(&self) -> bool {
        crate::codegen::abi::target_is_wasm(Some(
            self.module.get_triple().as_str().to_str().unwrap_or(""),
        ))
    }

    /// True when this module targets an x86-64 triple.
    pub(super) fn is_x86_64_target(&self) -> bool {
        crate::codegen::abi::target_is_x86_64(Some(
            self.module.get_triple().as_str().to_str().unwrap_or(""),
        ))
    }

    /// `@wasm_memory_size()` -> u32: current linear memory size in 64 KiB
    /// pages, via the `llvm.wasm.memory.size.i32` intrinsic. The memory index
    /// argument is always 0 (the default linear memory).
    pub(crate) fn wasm_memory_size_codegen(
        &mut self,
        expr: &ast::Expression,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if !self.is_wasm_target() {
            return Err(CodegenError::with_span(
                "@wasm_memory_size is only available on WebAssembly targets (the native linear memory model has no page counter)",
                expr.span,
            ));
        }
        let intrinsic_name = "llvm.wasm.memory.size.i32";
        let function = self.wasm_intrinsic(
            intrinsic_name,
            &[self.context.i32_type().as_basic_type_enum()],
        );
        let zero = self.context.i32_type().const_int(0, false);
        let call = self
            .builder
            .build_call(function, &[zero.into()], "wasm_memory_size")?;
        call.try_as_basic_value().basic().ok_or_else(|| {
            CodegenError::with_span("wasm memory.size returned void".to_string(), expr.span)
        })
    }

    /// `@wasm_memory_grow(delta)` -> i32: grow linear memory by `delta` pages,
    /// returning the previous size or -1, via `llvm.wasm.memory.grow.i32`.
    pub(crate) fn wasm_memory_grow_codegen(
        &mut self,
        expr: &ast::Expression,
        delta: BasicValueEnum<'ctx>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if !self.is_wasm_target() {
            return Err(CodegenError::with_span(
                "@wasm_memory_grow is only available on WebAssembly targets (native memory grows via the OS allocator seam instead)",
                expr.span,
            ));
        }
        let delta_u32 = if delta.is_int_value() {
            let i32_ty = self.context.i32_type();
            if delta.into_int_value().get_type().get_bit_width() == 32 {
                delta
            } else {
                self.builder
                    .build_int_cast(delta.into_int_value(), i32_ty, "wasm_grow_delta")?
                    .as_basic_value_enum()
            }
        } else {
            return Err(CodegenError::with_span(
                "@wasm_memory_grow expects an integer page delta",
                expr.span,
            ));
        };
        // i32 @llvm.wasm.memory.grow.i32(i32 immarg memidx, i32 delta)
        let intrinsic_name = "llvm.wasm.memory.grow.i32";
        let function = self.wasm_intrinsic(
            intrinsic_name,
            &[
                self.context.i32_type().as_basic_type_enum(),
                self.context.i32_type().as_basic_type_enum(),
            ],
        );
        let zero = self.context.i32_type().const_int(0, false);
        let call = self.builder.build_call(
            function,
            &[zero.into(), delta_u32.into()],
            "wasm_memory_grow",
        )?;
        call.try_as_basic_value().basic().ok_or_else(|| {
            CodegenError::with_span("wasm memory.grow returned void".to_string(), expr.span)
        })
    }

    /// `@call_main()` -> i32: locate the user program's `main` in the module
    /// (tree-shaking keeps it as a root) and call it, normalizing the exit code
    /// to i32 (void -> 0, i64 -> trunc). Used by the WebAssembly `_start`, which
    /// has no x86 asm trampoline to make the call signature-agnostic.
    pub(crate) fn call_main_codegen(
        &mut self,
        expr: &ast::Expression,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let function = self.module.get_function("main").ok_or_else(|| {
            CodegenError::with_span(
                "@call_main found no `main` function in the module".to_string(),
                expr.span,
            )
        })?;
        let call = self.builder.build_call(function, &[], "call_main")?;
        let Some(value) = call.try_as_basic_value().basic() else {
            // `void main()`: exit code 0.
            return Ok(self
                .context
                .i32_type()
                .const_int(0, false)
                .as_basic_value_enum());
        };
        if !value.is_int_value() {
            return Err(CodegenError::with_span(
                "`main` must return an integer (i32/i64) or void".to_string(),
                expr.span,
            ));
        }
        let int = value.into_int_value();
        let width = int.get_type().get_bit_width();
        if width == 32 {
            return Ok(value);
        }
        let normalized = if width < 32 {
            self.builder
                .build_int_z_extend(int, self.context.i32_type(), "main_rc")
        } else {
            self.builder
                .build_int_truncate(int, self.context.i32_type(), "main_rc")
        }?;
        Ok(normalized.as_basic_value_enum())
    }

    /// The LLVM type `@size`/`@align` ask about: a type name, else the static
    /// type of the operand expression without evaluating it.
    fn layout_query_type(
        &mut self,
        name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicTypeEnum<'ctx>> {
        let Some(ast::MacroArg::Expression(operand)) = args.first() else {
            return Err(CodegenError::with_span(
                format!("@{name} requires an expression argument"),
                expr.span,
            ));
        };
        let ast_ty = match operand.kind.as_ref() {
            ast::ExpressionKind::TypeName(ty) => ty.clone(),
            ast::ExpressionKind::Identifier(ident) => {
                if let Some(ty) = Self::primitive_named(&ident.name) {
                    ty
                } else if let Some(ty) = self.lookup_value_type(&ident.name) {
                    ty
                } else if let Some(ty) = self.recorded_expr_type(operand) {
                    ty
                } else {
                    named_type(&ident.name, ident.span, expr.span)
                }
            }
            _ => self
                .recorded_expr_type(operand)
                .or_else(|| self.resolve_argument_type(operand))
                .or_else(|| self.resolve_receiver_type(operand))
                .ok_or_else(|| {
                    CodegenError::with_span(
                        format!("cannot determine {name}: operand has no known type"),
                        operand.span,
                    )
                })?,
        };
        self.lower_basic_type(&ast_ty)
    }

    pub(crate) fn size_codegen(
        &mut self,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let ty = self.layout_query_type("size", expr, args)?;
        let size = self.target_data().get_abi_size(&ty);
        Ok(self.context.i64_type().const_int(size, false).into())
    }

    pub(crate) fn align_codegen(
        &mut self,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let ty = self.layout_query_type("align", expr, args)?;
        let align = u64::from(self.target_data().get_abi_alignment(&ty));
        Ok(self.context.i64_type().const_int(align, false).into())
    }

    pub(crate) fn hash_codegen(
        &mut self,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let Some(ast::MacroArg::Expression(inner_expr)) = args.first() else {
            return Err(CodegenError::with_span(
                "@hash requires an expression argument".to_string(),
                expr.span,
            ));
        };

        let val = self.emit_expression_value(inner_expr)?;
        let llvm_ty = val.get_type();
        let i64_ty = self.context.i64_type();
        let ptr_ty = self.context.ptr_type(AddressSpace::default());

        let inner_named =
            self.resolve_receiver_type(inner_expr)
                .and_then(|ty| match ty.kind.as_ref() {
                    ast::TypeKind::Named(named) => Some(named.clone()),
                    ast::TypeKind::Reference(r) => Self::extract_named_type(&r.inner).cloned(),
                    ast::TypeKind::Pointer(p) => Self::extract_named_type(&p.inner).cloned(),
                    _ => None,
                });
        let is_string_struct = inner_named
            .as_ref()
            .map(|named| named.path.last().map(|id| id.name.as_str()) == Some("String"))
            .unwrap_or(false);

        if is_string_struct {
            let hash_fn = self.module.get_function("hash_bytes").ok_or_else(|| {
                CodegenError::with_span("@hash requires `import std.hash;`".to_string(), expr.span)
            })?;
            let (data_ptr, len_val) = if val.is_struct_value() {
                let struct_val = val.into_struct_value();
                let data = self.extract_field(struct_val, 0, "str_data")?;
                let len = self.extract_field(struct_val, 1, "str_len")?;
                (data, len)
            } else if val.is_pointer_value() {
                let ptr = val.into_pointer_value();
                let string_struct_ty = self
                    .context
                    .struct_type(&[ptr_ty.into(), i64_ty.into(), i64_ty.into()], false);
                let data_gep =
                    self.builder
                        .build_struct_gep(string_struct_ty, ptr, 0, "str_data_gep")?;
                let data = self.builder.build_load(ptr_ty, data_gep, "str_data")?;
                let len_gep =
                    self.builder
                        .build_struct_gep(string_struct_ty, ptr, 1, "str_len_gep")?;
                let len = self.builder.build_load(i64_ty, len_gep, "str_len")?;
                (data, len)
            } else {
                return Err(CodegenError::with_span(
                    "unsupported String representation for @hash".to_string(),
                    expr.span,
                ));
            };
            let call = self.builder.build_call(
                hash_fn,
                &[data_ptr.into(), len_val.into()],
                "hash_string_call",
            )?;
            return call
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| CodegenError::new("hash_bytes returned void"));
        }

        if llvm_ty.is_pointer_type() {
            // str: hash the string CONTENT via std.hash.hash_str.
            let hash_fn = self.module.get_function("hash_str").ok_or_else(|| {
                CodegenError::with_span(
                    "@hash on a string requires `import std.hash;`".to_string(),
                    expr.span,
                )
            })?;
            let str_ptr = val.into_pointer_value();
            let call = self
                .builder
                .build_call(hash_fn, &[str_ptr.into()], "hash_str_call")?;
            return call
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| CodegenError::new("hash_str returned void"));
        }

        // Non-str: hash the raw byte representation via std.hash.hash_bytes.
        let hash_fn = self.module.get_function("hash_bytes").ok_or_else(|| {
            CodegenError::with_span("@hash requires `import std.hash;`".to_string(), expr.span)
        })?;
        let target_data =
            TargetData::create(self.module.get_data_layout().as_str().to_str().unwrap());
        let size = target_data.get_abi_size(&llvm_ty);
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for hash alloca"))?;
        let alloca = self.create_entry_alloca(function, "hash_val", llvm_ty)?;
        self.builder.build_store(alloca, val)?;
        let ptr = self
            .builder
            .build_pointer_cast(alloca, ptr_ty, "hash_ptr")?;
        let size_val = i64_ty.const_int(size, false);
        let call = self
            .builder
            .build_call(hash_fn, &[ptr.into(), size_val.into()], "hash_call")?;
        call.try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::new("hash_bytes returned void"))
    }

    /// Address operand of a raw-memory intrinsic. A borrow reference such as
    /// `&buf[0]` is a {data, state} carrier and lowers to its data pointer, as
    /// at a C call boundary.
    /// Any other aggregate is rejected rather than read through its first
    /// field.
    fn memory_intrinsic_pointer(
        &mut self,
        value: BasicValueEnum<'ctx>,
        operand: &ast::Expression,
        intrinsic: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        // Expressions the resolver does not type (a conditional choosing
        // between references, a call through a function-typed local) are
        // accepted when the value is exactly the reference carrier; user
        // structs are named LLVM types and never match it.
        let is_reference = match self.resolve_argument_type(operand) {
            Some(ty) => matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)),
            None => value.get_type() == self.reference_type().as_basic_type_enum(),
        };
        match value {
            BasicValueEnum::PointerValue(pointer) => Ok(pointer),
            BasicValueEnum::StructValue(_) if is_reference => {
                self.reference_data(value, operand.span)
            }
            _ => Err(CodegenError::with_span(
                crate::diagnostics::messages::memory_intrinsic_pointer_expected(intrinsic),
                operand.span,
            )),
        }
    }

    /// An integer operand of a memory intrinsic, at the width it declares.
    fn intrinsic_int(
        &self,
        value: BasicValueEnum<'ctx>,
        ty: IntType<'ctx>,
        expr: &ast::Expression,
    ) -> CodegenResult<IntValue<'ctx>> {
        self.builder
            .build_int_cast_sign_flag(value.into_int_value(), ty, false, "intrinsic.int")
            .map_err(|e| CodegenError::with_span(e.to_string(), expr.span))
    }

    /// `@memcpy`, `@memmove` and `@memset`: the LLVM intrinsic of that name.
    pub(crate) fn memory_codegen(
        &mut self,
        name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let fill = name == "memset";
        let second = if fill { "value" } else { "src" };
        let operand = |index: usize, what: &str| match args.get(index) {
            Some(ast::MacroArg::Expression(operand)) => Ok(operand),
            _ => Err(CodegenError::with_span(
                format!("@{name} expects {what}"),
                expr.span,
            )),
        };
        let dst = operand(0, "dst as first argument")?;
        let source = operand(1, &format!("{second} as second argument"))?;
        let len = operand(2, "len as third argument")?;
        let dst_value = self.emit_expression_value(dst)?;
        let source_value = self.emit_expression_value(source)?;
        let len_value = self.emit_expression_value(len)?;
        let dst_ptr = self.memory_intrinsic_pointer(dst_value, dst, name)?;
        let ptr_ty = self.context.ptr_type(AddressSpace::default());
        let i64_ty = self.context.i64_type();
        let (intrinsic, source_ty, source_value): (_, BasicMetadataTypeEnum, BasicValueEnum) =
            if fill {
                let i8_ty = self.context.i8_type();
                let byte = self.intrinsic_int(source_value, i8_ty, expr)?;
                ("llvm.memset.p0.i64".to_string(), i8_ty.into(), byte.into())
            } else {
                let src_ptr = self.memory_intrinsic_pointer(source_value, source, name)?;
                (
                    format!("llvm.{name}.p0.p0.i64"),
                    ptr_ty.into(),
                    src_ptr.into(),
                )
            };
        let len = self.intrinsic_int(len_value, i64_ty, expr)?;
        let bool_ty = self.context.bool_type();
        let function = self.module.get_function(&intrinsic).unwrap_or_else(|| {
            let parameters = [ptr_ty.into(), source_ty, i64_ty.into(), bool_ty.into()];
            let ty = self.context.void_type().fn_type(&parameters, false);
            self.module.add_function(&intrinsic, ty, None)
        });
        let not_volatile = bool_ty.const_zero();
        self.builder.build_call(
            function,
            &[
                dst_ptr.into(),
                source_value.into(),
                len.into(),
                not_volatile.into(),
            ],
            name,
        )?;
        Ok(dst_ptr.into())
    }

    pub(crate) fn drop_in_place_codegen(
        &mut self,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let operand = |index: usize, what: &str| match args.get(index) {
            Some(ast::MacroArg::Expression(operand)) => Ok(operand),
            _ => Err(CodegenError::with_span(
                format!("@drop_in_place requires {what}"),
                expr.span,
            )),
        };
        let (elem_ty, ptr_expr, count_expr) = if args.len() == 3 {
            let arg0 = operand(0, "expression arguments")?;
            let arg1 = operand(1, "ptr argument")?;
            let arg2 = operand(2, "count argument")?;
            let ty = match arg0.kind.as_ref() {
                ast::ExpressionKind::TypeName(t) => t.clone(),
                ast::ExpressionKind::Identifier(ident) => Self::primitive_named(&ident.name)
                    .unwrap_or_else(|| named_type(&ident.name, ident.span, expr.span)),
                _ => self.resolve_argument_type(arg0).ok_or_else(|| {
                    CodegenError::with_span(
                        "cannot resolve type for @drop_in_place".to_string(),
                        expr.span,
                    )
                })?,
            };
            (ty, arg1, arg2)
        } else if args.len() == 2 {
            let ptr_arg = operand(0, "ptr argument")?;
            let count_arg = operand(1, "count argument")?;
            let ptr_ty = self.resolve_argument_type(ptr_arg).ok_or_else(|| {
                CodegenError::with_span(
                    "cannot resolve pointer type for @drop_in_place".to_string(),
                    expr.span,
                )
            })?;
            let elem_ty = match ptr_ty.kind.as_ref() {
                ast::TypeKind::Pointer(pt) => (*pt.inner).clone(),
                ast::TypeKind::Reference(rt) => (*rt.inner).clone(),
                _ => {
                    return Err(CodegenError::with_span(
                        format!("@drop_in_place expects a pointer, got {:?}", ptr_ty.kind),
                        expr.span,
                    ));
                }
            };
            (elem_ty, ptr_arg, count_arg)
        } else {
            return Err(CodegenError::with_span(
                "@drop_in_place expects 2 or 3 arguments".to_string(),
                expr.span,
            ));
        };

        if !self.type_needs_drop_glue(&elem_ty, &mut Vec::new())? {
            return Ok(self.context.i64_type().const_zero().into());
        }

        let pointer_value = self.emit_expression_value(ptr_expr)?;
        let semantic_reference = self
            .resolve_argument_type(ptr_expr)
            .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)));
        let reference_state = if semantic_reference {
            Some(self.reference_state(pointer_value, ptr_expr.span)?)
        } else {
            None
        };
        let ptr_val = if semantic_reference {
            self.reference_data(pointer_value, ptr_expr.span)?
        } else {
            pointer_value.into_pointer_value()
        };
        let count_val = self.emit_expression_value(count_expr)?.into_int_value();
        let i64_type = self.context.i64_type();
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for @drop_in_place"))?;

        let entry_bb = self.builder.get_insert_block().unwrap();
        let loop_bb = self.context.append_basic_block(function, "dip.body");
        let merge_bb = self.context.append_basic_block(function, "dip.end");

        // Guard: ptr != null && count > 0
        let is_non_null = self.builder.build_is_not_null(ptr_val, "dip.is_non_null")?;
        let has_elems = self.builder.build_int_compare(
            inkwell::IntPredicate::SGT,
            count_val,
            i64_type.const_zero(),
            "dip.has_elems",
        )?;
        let should_enter = self
            .builder
            .build_and(is_non_null, has_elems, "dip.should_enter")?;

        self.builder
            .build_conditional_branch(should_enter, loop_bb, merge_bb)?;

        self.builder.position_at_end(loop_bb);
        let i_phi = self.builder.build_phi(i64_type, "dip.i")?;
        let zero = i64_type.const_zero();
        i_phi.add_incoming(&[(&zero, entry_bb)]);

        let i_val = i_phi.as_basic_value().into_int_value();
        let elem_llvm_ty = self.lower_basic_type(&elem_ty)?.as_basic_type_enum();
        let elem_ptr = unsafe {
            self.builder
                .build_gep(elem_llvm_ty, ptr_val, &[i_val], "dip.elem_ptr")?
        };

        if let Some(state) = reference_state {
            let state = self.reference_range_node(state, i_val)?;
            self.emit_borrowed_cleanup(elem_ptr, &elem_ty, state, expr.span)?;
        } else {
            self.emit_drop_glue_at_pointer(&elem_ty, elem_ptr)?;
        }

        let i_next =
            self.builder
                .build_int_add(i_val, i64_type.const_int(1, false), "dip.i_next")?;
        let loop_end_bb = self.builder.get_insert_block().unwrap();
        i_phi.add_incoming(&[(&i_next, loop_end_bb)]);

        let has_more = self.builder.build_int_compare(
            inkwell::IntPredicate::SLT,
            i_next,
            count_val,
            "dip.has_more",
        )?;

        self.builder
            .build_conditional_branch(has_more, loop_bb, merge_bb)?;

        self.builder.position_at_end(merge_bb);
        Ok(self.context.i64_type().const_zero().into())
    }

    /// Maximum recursion depth for the comptime struct-debug fallback in
    /// `emit_format_value`. Direct self-containment is impossible (infinite
    /// size) and pointer fields terminate at `write_ptr`; this is a safety
    /// net for pathological nesting.
    const MAX_FMT_DEBUG_DEPTH: u32 = 8;

    /// Write a literal string chunk to `writer_expr`.
    fn emit_write_str_lit(
        &mut self,
        writer_expr: &ast::Expression,
        text: &str,
        span: &Span,
    ) -> CodegenResult<()> {
        let method = identifier("write_str", *span);
        let lit_expr = synthetic(
            ast::ExpressionKind::Literal(ast::Literal::String(text.to_string())),
            *span,
        );
        self.emit_method_call_expression(writer_expr, &method, &[lit_expr], true, span)?;
        Ok(())
    }

    /// Dispatch one `{}` value through the `Display` trait guard.
    fn emit_display_fmt_call(
        &mut self,
        writer_expr: &ast::Expression,
        val_expr: &ast::Expression,
        span: &Span,
    ) -> CodegenResult<()> {
        let fmt_method = identifier("fmt", *span);
        let by_address = self.resolve_receiver_type(writer_expr).is_some_and(|ty| {
            matches!(
                ty.kind.as_ref(),
                ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_)
            )
        });
        let writer_arg = if by_address {
            writer_expr.clone()
        } else {
            synthetic(
                ast::ExpressionKind::Reference {
                    is_mutable: true,
                    expression: Box::new(writer_expr.clone()),
                },
                *span,
            )
        };
        let callee = CalledMethod::Named(Some("Display"));
        self.emit_method_call_with_values(callee, val_expr, &fmt_method, &[writer_arg], true, span, None)?;
        Ok(())
    }

    /// Clone `val_expr` for repeated field reads, spilling side-effecting
    /// expressions into a hidden temp so every field reads the same value.
    /// The temp is borrow-only (no drop flag), mirroring the fprint/sprint
    /// writer spills — the original keeps sole ownership.
    fn format_base_expr(
        &mut self,
        val_expr: &ast::Expression,
        span: &Span,
    ) -> CodegenResult<ast::Expression> {
        if matches!(
            val_expr.kind.as_ref(),
            ast::ExpressionKind::Identifier(_)
                | ast::ExpressionKind::FieldAccess { .. }
                | ast::ExpressionKind::Index { .. }
                | ast::ExpressionKind::Unary {
                    operator: ast::UnaryOperator::Dereference,
                    ..
                }
        ) {
            return Ok(val_expr.clone());
        }
        let value = self.emit_expression_value(val_expr)?;
        let function = self.current_fn.ok_or_else(|| {
            CodegenError::with_span("format fallback requires an active function", *span)
        })?;
        let name = format!("fmt.tmp.{}", self.temp_counter);
        self.temp_counter += 1;
        let tmp = self.create_entry_alloca(function, &name, value.get_type())?;
        self.builder.build_store(tmp, value)?;
        let ast_ty = self.require_expr_type(val_expr)?;
        self.declare_local(&name, tmp, ast_ty.clone(), false, false);
        self.register_temporary_owner(&identifier(&name, *span), &ast_ty, tmp)?;
        Ok(identifier_expression(&name, *span))
    }

    /// Comptime unit-enum fallback: the variant name (`Red`), `<unknown>`
    /// for a discriminant with no entry. Payload-carrying enums keep their
    /// tag-aware runtime behavior and are never dumped. Returns `Ok(false)`
    /// when `val_expr` is not a unit enum.
    fn emit_unit_enum_fallback(
        &mut self,
        writer_expr: &ast::Expression,
        val_expr: &ast::Expression,
        span: &Span,
        depth: u32,
    ) -> CodegenResult<bool> {
        if depth >= Self::MAX_FMT_DEBUG_DEPTH {
            self.emit_write_str_lit(writer_expr, "...", span)?;
            return Ok(true);
        }
        let Some(ty) = self.resolve_receiver_type(val_expr) else {
            return Ok(false);
        };
        let Some(named) = Self::extract_named_type(&ty).cloned() else {
            return Ok(false);
        };
        let base = named
            .path
            .last()
            .map(|s| s.name.clone())
            .unwrap_or_default();
        let monomorph = Self::monomorph_owner_name_from_named(&named);
        // Payload enums manage their variants at runtime; only unit enums
        // (every variant payload-free, no payload layout) dump names.
        if self.enum_payload_layouts.contains_key(&base)
            || self.enum_payload_layouts.contains_key(&monomorph)
        {
            return Ok(false);
        }
        if let Some(payloads) = self.enum_variant_payload_types.get(&base)
            && payloads.values().any(|v| !v.is_empty())
        {
            return Ok(false);
        }
        let Some(backing) = self
            .enum_backing_types
            .get(&base)
            .or_else(|| self.enum_backing_types.get(&monomorph))
            .cloned()
        else {
            return Ok(false);
        };
        let Some(variants) = self
            .enum_variants
            .get(&base)
            .or_else(|| self.enum_variants.get(&monomorph))
            .cloned()
        else {
            return Ok(false);
        };
        if variants.is_empty() {
            return Ok(false);
        }
        let base_expr = self.format_base_expr(val_expr, span)?;
        let value = self.emit_expression_value(&base_expr)?;
        let inkwell::values::BasicValueEnum::IntValue(disc) = value else {
            return Ok(false);
        };
        let int_ty = disc.get_type();
        let backing_llvm_ty = self.lower_basic_type(&ast::Type {
            kind: Box::new(ast::TypeKind::Primitive(backing)),
            span: *span,
        })?;
        if backing_llvm_ty != int_ty.as_basic_type_enum() {
            return Ok(false);
        }
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::with_span("@print requires an active function", *span))?;
        let end_bb = self.context.append_basic_block(function, "fmt.enum.end");
        let default_bb = self
            .context
            .append_basic_block(function, "fmt.enum.unknown");
        // Sorted for deterministic IR.
        let mut cases: Vec<(i128, String)> =
            variants.into_iter().map(|(name, v)| (v, name)).collect();
        cases.sort();
        let mut case_bbs = Vec::with_capacity(cases.len());
        for _ in &cases {
            case_bbs.push(self.context.append_basic_block(function, "fmt.enum.case"));
        }
        let width = int_ty.get_bit_width();
        let switch_cases: Vec<(
            inkwell::values::IntValue<'ctx>,
            inkwell::basic_block::BasicBlock<'ctx>,
        )> = cases
            .iter()
            .zip(case_bbs.iter())
            .map(|((disc_val, _), bb)| {
                let const_val = if width > 64 {
                    let words = [*disc_val as u64, ((*disc_val >> 64) as i64) as u64];
                    int_ty.const_int_arbitrary_precision(&words)
                } else {
                    int_ty.const_int(*disc_val as u64, false)
                };
                (const_val, *bb)
            })
            .collect();
        self.builder.build_switch(disc, default_bb, &switch_cases)?;
        for ((_, name), bb) in cases.iter().zip(case_bbs.iter()) {
            self.builder.position_at_end(*bb);
            self.emit_write_str_lit(writer_expr, name, span)?;
            self.builder.build_unconditional_branch(end_bb)?;
        }
        self.builder.position_at_end(default_bb);
        self.emit_write_str_lit(writer_expr, "<unknown>", span)?;
        self.builder.build_unconditional_branch(end_bb)?;
        self.builder.position_at_end(end_bb);
        Ok(true)
    }

    /// Comptime struct-debug fallback: `Name { field: value, ... }`.
    /// Returns `Ok(false)` when `val_expr` is not a plain struct, so the
    /// caller can fall through to the "does not implement Display" error.
    fn emit_struct_debug_fallback(
        &mut self,
        writer_expr: &ast::Expression,
        val_expr: &ast::Expression,
        span: &Span,
        depth: u32,
    ) -> CodegenResult<bool> {
        if depth >= Self::MAX_FMT_DEBUG_DEPTH {
            self.emit_write_str_lit(writer_expr, "...", span)?;
            return Ok(true);
        }
        let Some(ty) = self.resolve_receiver_type(val_expr) else {
            return Ok(false);
        };
        let Some((display_name, fields)) = self.struct_debug_fields(&ty) else {
            return Ok(false);
        };
        let base = self.format_base_expr(val_expr, span)?;
        if fields.is_empty() {
            self.emit_write_str_lit(writer_expr, &format!("{display_name} {{}}"), span)?;
            return Ok(true);
        }
        self.emit_write_str_lit(writer_expr, &format!("{display_name} {{ "), span)?;
        for (idx, (field_name, _)) in fields.iter().enumerate() {
            if idx > 0 {
                self.emit_write_str_lit(writer_expr, ", ", span)?;
            }
            self.emit_write_str_lit(writer_expr, &format!("{field_name}: "), span)?;
            let field_expr = synthetic(
                ast::ExpressionKind::FieldAccess {
                    object: Box::new(base.clone()),
                    field: identifier(field_name, val_expr.span),
                },
                val_expr.span,
            );
            self.emit_format_value(writer_expr, &field_expr, span, depth + 1)?;
        }
        self.emit_write_str_lit(writer_expr, " }", span)?;
        Ok(true)
    }

    /// Emit one `{}` placeholder value: `Display::fmt` via the trait guard
    /// (including the `String` fast path above), then primitive writers,
    /// then the comptime struct-debug fallback.
    pub(crate) fn emit_format_value(
        &mut self,
        writer_expr: &ast::Expression,
        val_expr: &ast::Expression,
        span: &Span,
        depth: u32,
    ) -> CodegenResult<()> {
        if self.is_string_type_expr(val_expr) {
            self.emit_display_fmt_call(writer_expr, val_expr, span)?;
            return Ok(());
        }
        if let Some(ty) = self.resolve_receiver_type(val_expr)
            && self.type_implements_display(&ty)
        {
            self.emit_display_fmt_call(writer_expr, val_expr, span)?;
            return Ok(());
        }
        match self.value_write_method_name(val_expr) {
            Ok(method_name) => {
                let method = identifier(&method_name, *span);
                self.emit_method_call_expression(
                    writer_expr,
                    &method,
                    std::slice::from_ref(val_expr),
                    true,
                    span,
                )?;
                Ok(())
            }
            Err(write_err) => {
                if self.emit_struct_debug_fallback(writer_expr, val_expr, span, depth)? {
                    return Ok(());
                }
                if self.emit_unit_enum_fallback(writer_expr, val_expr, span, depth)? {
                    return Ok(());
                }
                Err(CodegenError::with_span(write_err, val_expr.span))
            }
        }
    }

    pub(crate) fn print_codegen(
        &mut self,
        name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        // Determine writer and format-string arg index
        let (fmt_arg_idx, writer_expr) = match name {
            "fprint" => {
                let Some(ast::MacroArg::Expression(w)) = args.first() else {
                    return Err(CodegenError::with_span(
                        "@fprint expects a BufWriter* as first argument".to_string(),
                        expr.span,
                    ));
                };
                // Evaluate writer expression once and store in a temp
                let writer_val = self.emit_expression_value(w)?;
                let fn_ctx = self.current_fn.ok_or_else(|| {
                    CodegenError::with_span("@fprint requires an active function", expr.span)
                })?;
                let writer_tmp =
                    self.create_entry_alloca(fn_ctx, "fprint.writer", writer_val.get_type())?;
                self.builder.build_store(writer_tmp, writer_val)?;
                let ast_ty = self.require_expr_type(w)?;
                self.declare_local("__fprint_writer", writer_tmp, ast_ty, false, false);
                (1, identifier_expression("__fprint_writer", expr.span))
            }
            "sprint" | "format" => {
                let buf_writer_type = named_type("BufWriter", expr.span, expr.span);
                let buf_writer_llvm_ty = self.lower_basic_type(&buf_writer_type)?;
                let fn_ctx = self.current_fn.ok_or_else(|| {
                    CodegenError::with_span("@sprint requires an active function", expr.span)
                })?;
                let writer_tmp =
                    self.create_entry_alloca(fn_ctx, "sprint.writer", buf_writer_llvm_ty)?;
                self.store_value(writer_tmp, buf_writer_llvm_ty.const_zero())?;

                let zero_i64 = self.context.i64_type().const_int(0, false);
                let neg_one_i32 = self.context.i32_type().const_int(u64::MAX, true);

                // In-memory writers start on a 128-byte stack scratch buffer
                // (data points at it, cap = -128 sentinel) instead of a
                // 4096-byte heap allocation, so small @format/@sprint calls
                // never touch the heap. write() grows to heap when the
                // sentinel is exceeded and __promote_in_memory copies out
                // before the buffer is handed to a String / returned as str.
                let scratch_ty = self.context.i8_type().array_type(128);
                let scratch_ptr = self.create_entry_alloca(
                    fn_ctx,
                    "sprint.scratch",
                    inkwell::types::BasicTypeEnum::ArrayType(scratch_ty),
                )?;
                let scratch_addr = self.builder.build_ptr_to_int(
                    scratch_ptr,
                    self.context.i64_type(),
                    "sprint.scratch.addr",
                )?;
                let neg_128_i64 = self.context.i64_type().const_int((-128i64) as u64, true);

                // Initialize BufWriter fields: data=scratch, len=0, cap=-128,
                // fd=-1. fd=-1 marks this as a string-only writer (no file
                // descriptor), preventing flush from writing to a real fd.
                // mode = IOMODE_MEMORY (3) — marks this writer as an
                // in-memory @format/@sprint buffer. The runtime keys its
                // grow-into-heap path off this (u8 loads are exact), never
                // off fd, whose i32 slot reads as i64 with garbage upper
                // bits. An uninitialized mode would read as IOMODE_UNBUFFERED
                // (0) and silently drop all output since fd is -1.
                let mode = self.context.i8_type().const_int(3, false);
                let fields: [(u32, BasicValueEnum<'ctx>, &str); 5] = [
                    (0, scratch_addr.into(), "sprint.data"),
                    (1, zero_i64.into(), "sprint.len"),
                    (2, neg_128_i64.into(), "sprint.cap"),
                    (3, neg_one_i32.into(), "sprint.fd"),
                    (6, mode.into(), "sprint.mode"),
                ];
                for (index, value, name) in fields {
                    let slot = self.builder.build_struct_gep(
                        buf_writer_llvm_ty,
                        writer_tmp,
                        index,
                        name,
                    )?;
                    self.builder.build_store(slot, value)?;
                }

                let ty = buf_writer_type.clone();
                self.declare_local("__sprint_writer", writer_tmp, ty, false, false);
                self.register_owner_state(
                    &identifier("__sprint_writer", expr.span),
                    &buf_writer_type,
                    writer_tmp,
                    true,
                )?;
                (0, identifier_expression("__sprint_writer", expr.span))
            }
            _ => {
                // @print, @println, @eprint, @eprintln
                let writer_name = if name.starts_with("e") {
                    "STDERR"
                } else {
                    "STDOUT"
                };
                (0, identifier_expression(writer_name, expr.span))
            }
        };

        // Extract format string (must be a literal — validated by typeck)
        let fmt_str = match &args[fmt_arg_idx] {
            ast::MacroArg::Expression(e) => match &e.kind.as_ref() {
                ast::ExpressionKind::Literal(ast::Literal::String(s)) => s.clone(),
                _ => {
                    return Err(CodegenError::with_span(
                        crate::diagnostics::messages::format_string_must_be_literal().to_string(),
                        e.span,
                    ));
                }
            },
            _ => {
                return Err(CodegenError::with_span(
                    crate::diagnostics::messages::format_string_must_be_literal().to_string(),
                    expr.span,
                ));
            }
        };

        let segments = crate::builtin_macros::parse_format(&fmt_str);

        // Collect value arguments for placeholders
        let value_start = fmt_arg_idx + 1;
        let value_args: Vec<&ast::Expression> = args[value_start..]
            .iter()
            .map(|a| match a {
                ast::MacroArg::Expression(e) => e,
                _ => unreachable!("typeck verified all value args are expressions"),
            })
            .collect();

        // Emit method calls for each format segment
        let mut placeholder_idx = 0;
        for segment in &segments {
            match segment {
                crate::builtin_macros::FormatSegment::Literal(text) => {
                    self.emit_write_str_lit(&writer_expr, text, &expr.span)?;
                }
                crate::builtin_macros::FormatSegment::Placeholder => {
                    let val_expr = value_args[placeholder_idx];
                    placeholder_idx += 1;
                    self.emit_format_value(&writer_expr, val_expr, &expr.span, 0)?;
                }
            }
        }

        // For println/eprintln, append a newline
        if name == "println" || name == "eprintln" {
            self.emit_write_str_lit(&writer_expr, "\n", &expr.span)?;
        }

        if name == "sprint" || name == "format" {
            // Write a null terminator at the end of the buffer
            let method = identifier("write_u8", expr.span);
            let zero_expr = synthetic(
                ast::ExpressionKind::Literal(ast::Literal::Integer(0)),
                expr.span,
            );
            self.emit_method_call_expression(
                &writer_expr,
                &method,
                &[zero_expr],
                true,
                &expr.span,
            )?;

            // Hand the buffer off as an owned heap block: if the writer is
            // still on its stack scratch buffer (cap < 0), copy it out.
            let promote_method = identifier("__promote_in_memory", expr.span);
            self.emit_method_call_expression(&writer_expr, &promote_method, &[], true, &expr.span)?;
            // Ownership of the promoted allocation passes to the macro result.
            self.clear_drop_flag_of(&writer_expr)?;

            // Load `data` from the stack BufWriter
            let buf_writer_type = named_type("BufWriter", expr.span, expr.span);
            let buf_writer_llvm_ty = self.lower_basic_type(&buf_writer_type)?;
            let writer_tmp = self
                .variables
                .last()
                .and_then(|scope| scope.get("__sprint_writer"))
                .map(|info| info.ptr)
                .ok_or_else(|| {
                    CodegenError::with_span("sprint writer variable missing".to_string(), expr.span)
                })?;
            let data_ptr =
                self.builder
                    .build_struct_gep(buf_writer_llvm_ty, writer_tmp, 0, "sprint.data")?;
            let data_val =
                self.builder
                    .build_load(self.context.i64_type(), data_ptr, "sprint.data.val")?;

            if name == "format" {
                let string_type = named_type("String", expr.span, expr.span);
                let string_llvm_ty = self.lower_basic_type(&string_type)?;
                let fn_ctx = self.current_fn.ok_or_else(|| {
                    CodegenError::with_span("@format requires an active function", expr.span)
                })?;
                let string_tmp =
                    self.create_entry_alloca(fn_ctx, "format.string", string_llvm_ty)?;

                let data_as_ptr = self.builder.build_int_to_ptr(
                    data_val.into_int_value(),
                    self.context.ptr_type(inkwell::AddressSpace::default()),
                    "format.data.ptr",
                )?;

                // len in BufWriter includes the NUL byte we just wrote; String len is len - 1
                let len_ptr = self.builder.build_struct_gep(
                    buf_writer_llvm_ty,
                    writer_tmp,
                    1,
                    "format.len",
                )?;
                let len_val =
                    self.builder
                        .build_load(self.context.i64_type(), len_ptr, "format.len.val")?;
                let one_i64 = self.context.i64_type().const_int(1, false);
                let str_len_val = self.builder.build_int_sub(
                    len_val.into_int_value(),
                    one_i64,
                    "format.str.len",
                )?;

                let cap_ptr = self.builder.build_struct_gep(
                    buf_writer_llvm_ty,
                    writer_tmp,
                    2,
                    "format.cap",
                )?;
                let cap_val =
                    self.builder
                        .build_load(self.context.i64_type(), cap_ptr, "format.cap.val")?;

                // Store into String fields: 0=data, 1=len, 2=capacity
                let fields: [(u32, BasicValueEnum<'ctx>, &str); 3] = [
                    (0, data_as_ptr.into(), "str.data"),
                    (1, str_len_val.into(), "str.len"),
                    (2, cap_val, "str.cap"),
                ];
                for (index, value, name) in fields {
                    let slot =
                        self.builder
                            .build_struct_gep(string_llvm_ty, string_tmp, index, name)?;
                    self.builder.build_store(slot, value)?;
                }

                let loaded_str =
                    self.builder
                        .build_load(string_llvm_ty, string_tmp, "format.result")?;

                return Ok(loaded_str);
            }

            let str_val = self.builder.build_int_to_ptr(
                data_val.into_int_value(),
                self.context.ptr_type(inkwell::AddressSpace::default()),
                "sprint.str",
            )?;

            Ok(str_val.as_basic_value_enum())
        } else {
            // All non-sprint variants return void
            Ok(self.context.i8_type().const_zero().into())
        }
    }
}

fn is_union(export: &ModuleExport) -> bool {
    export
        .trait_items
        .iter()
        .any(|item| item.name == "__foreign_record_kind" && item.signature == "union")
}

fn imported_field_types(export: &ModuleExport) -> CodegenResult<Vec<ast::Type>> {
    export
        .fields
        .iter()
        .map(|field| ast_type_from_canonical_key(&field.type_key).map_err(CodegenError::new))
        .collect()
}

fn imported_variants(export: &ModuleExport) -> HashMap<String, i128> {
    export
        .enum_variants
        .iter()
        .map(|variant| (variant.name.clone(), variant.value))
        .collect()
}

/// A non-generic named type, such as `BufWriter`.
fn named_type(name: &str, name_span: Span, span: Span) -> ast::Type {
    ast::Type {
        kind: Box::new(ast::TypeKind::Named(ast::NamedType {
            path: vec![ast::Identifier {
                name: name.to_string(),
                span: name_span,
            }],
            generics: None,
        })),
        span,
    }
}

/// An expression the lowering builds itself, with no checked type.
pub(super) fn synthetic(kind: ast::ExpressionKind, span: Span) -> ast::Expression {
    ast::Expression {
        kind: Box::new(kind),
        span,
        ty: Default::default(),
        methods: Default::default(),
    }
}

fn identifier_expression(name: &str, span: Span) -> ast::Expression {
    synthetic(
        ast::ExpressionKind::Identifier(identifier(name, span)),
        span,
    )
}

fn identifier(name: &str, span: Span) -> ast::Identifier {
    ast::Identifier {
        name: name.to_string(),
        span,
    }
}

/// The one LLVM target machine configuration, shared by the main emit and
/// every split-object worker so all objects get identical code generation.
pub(crate) fn create_target_machine(
    triple: &str,
    level: OptimizationLevel,
) -> CodegenResult<TargetMachine> {
    let triple = TargetTriple::create(triple);
    let target = Target::from_triple(&triple)
        .map_err(|e| CodegenError::new(format!("failed to resolve LLVM target `{triple}`: {e}")))?;
    target
        .create_target_machine(
            &triple,
            "generic",
            "",
            level,
            RelocMode::Default,
            CodeModel::Default,
        )
        .ok_or_else(|| {
            CodegenError::new(format!(
                "failed to create LLVM target machine for `{triple}`"
            ))
        })
}

fn emit_object(
    machine: &TargetMachine,
    module: &inkwell::module::Module<'_>,
) -> CodegenResult<Vec<u8>> {
    let buffer = machine
        .write_to_memory_buffer(module, FileType::Object)
        .map_err(|e| CodegenError::new(format!("failed to emit object file via LLVM: {e}")))?;
    Ok(object_bytes(&buffer))
}

/// Emits `module` and leaves it as it is, so that it can be emitted again.
/// Code generation rewrites its input: stack coloring merges allocas.
fn emit_object_from_copy(
    machine: &TargetMachine,
    module: &inkwell::module::Module<'_>,
) -> CodegenResult<Vec<u8>> {
    // `clone` panics on an invalid module.
    module
        .verify()
        .map_err(|e| CodegenError::new(format!("generated invalid LLVM IR: {e}")))?;
    emit_object(machine, &module.clone())
}

/// An object's bytes without the NUL LLVM guarantees one past a buffer's end.
pub(crate) fn object_bytes(buffer: &inkwell::memory_buffer::MemoryBuffer<'_>) -> Vec<u8> {
    let bytes = buffer.as_slice();
    bytes[..bytes.len() - 1].to_vec()
}

/// Where split object `part` of `path` goes: part 0 is `path` itself, part
/// `k` is `name.k.ext` beside it.
pub(crate) fn part_object_path(path: &Path, part: usize) -> PathBuf {
    if part == 0 {
        return path.to_path_buf();
    }
    match path.extension().and_then(|ext| ext.to_str()) {
        Some(ext) => path.with_extension(format!("{part}.{ext}")),
        None => path.with_extension(part.to_string()),
    }
}
