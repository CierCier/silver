//! NVPTX PTX device module extraction and emission for stage0 `#[kernel]` entries.
//!
//! At the end of `generate_program` (before host dead-function elimination),
//! clones the host LLVM module into an isolated context, strips debug info,
//! validates host-vs-NVPTX ABI layout compatibility, wraps every lowered
//! `__kernel_entry_*` function as a `ptx_kernel` (CC 71) with a `byval`
//! argument pack and overflow-safe unsigned `i64` grid-stride loop, lowers
//! std abort paths to `llvm.trap`, maps pure `libm` calls to intrinsics or device functions,
//! rejects host-only operations/globals, runs LLVM `globaldce` + `default<O2>`,
//! and patches `@kernel_module()`'s placeholder global with the emitted PTX.

use std::ffi::{CStr, CString};

use inkwell::AddressSpace;
use inkwell::IntPredicate;
use inkwell::OptimizationLevel;
use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::context::Context;
use inkwell::memory_buffer::MemoryBuffer;
use inkwell::module::{Linkage, Module};
use inkwell::passes::PassBuilderOptions;
use inkwell::targets::{
    CodeModel, FileType, InitializationConfig, RelocMode, Target, TargetData, TargetMachine,
    TargetTriple,
};
use inkwell::types::{AnyType, AsTypeRef, BasicMetadataTypeEnum, StructType};
use inkwell::values::{AsValueRef, BasicValue, BasicValueEnum, FunctionValue};
use llvm_sys::analysis::{LLVMVerifierFailureAction, LLVMVerifyModule};
use llvm_sys::bit_writer::LLVMWriteBitcodeToMemoryBuffer;
use llvm_sys::comdat::LLVMSetComdat;
use llvm_sys::core::*;
use llvm_sys::debuginfo::LLVMStripModuleDebugInfo;
use llvm_sys::linker::LLVMLinkModules2;
use llvm_sys::prelude::{LLVMModuleRef, LLVMTypeRef, LLVMValueRef};
use llvm_sys::target::{
    LLVMABIAlignmentOfType, LLVMABISizeOfType, LLVMOffsetOfElement, LLVMStoreSizeOfType,
};
use llvm_sys::transforms::pass_builder::LLVMRunPasses;
use llvm_sys::{LLVMAttributeFunctionIndex, LLVMLinkage, LLVMOpcode};
use rustc_hash::FxHashSet as HashSet;

use super::LlvmIrGenerator;
use crate::codegen::{CodegenError, CodegenResult};
use crate::module_artifact::{ExportKind, ModuleAbi, ModuleArtifact};

#[path = "nvptx_math.rs"]
mod math;

/// LLVM calling convention ID for `ptx_kernel` (`.visible .entry`).
const PTX_KERNEL_CC: u32 = 71;

/// Conservative CUDA kernel parameter budget (bytes) covering `args` + padding + `count`.
const CUDA_MAX_PARAM_BYTES: u64 = 4096;

/// Target GPU architecture emitted in PTX. Forward-compatible via libcuda JIT
/// across Turing (sm_75), Ampere, Ada Lovelace (sm_89), Hopper, and Blackwell.
const NVPTX_TRIPLE: &str = "nvptx64-nvidia-cuda";
const NVPTX_CPU: &str = "sm_75";

/// Placeholder global name returned by `@kernel_module()` during Pass 2 and
/// replaced with the final PTX constant once all entries are emitted.
const PTX_PLACEHOLDER_NAME: &str = "__silver_kernel_ptx_placeholder";
const PTX_GLOBAL_NAME: &str = "__silver_kernel_ptx";

#[derive(Clone, Copy)]
enum LibmKind {
    F32Unary,
    F64Unary,
    F32Binary,
    F64Binary,
    F32Ternary,
    F64Ternary,
}

/// Device-safe pure `libm` functions rewritten to native LLVM intrinsics.
const LIBM_TO_INTRINSIC: &[(&str, &str, LibmKind)] = &[
    ("sqrt", "llvm.sqrt.f64", LibmKind::F64Unary),
    ("sqrtf", "llvm.sqrt.f32", LibmKind::F32Unary),
    ("fabs", "llvm.fabs.f64", LibmKind::F64Unary),
    ("fabsf", "llvm.fabs.f32", LibmKind::F32Unary),
    ("floor", "llvm.floor.f64", LibmKind::F64Unary),
    ("floorf", "llvm.floor.f32", LibmKind::F32Unary),
    ("ceil", "llvm.ceil.f64", LibmKind::F64Unary),
    ("ceilf", "llvm.ceil.f32", LibmKind::F32Unary),
    ("trunc", "llvm.trunc.f64", LibmKind::F64Unary),
    ("truncf", "llvm.trunc.f32", LibmKind::F32Unary),
    ("round", "llvm.round.f64", LibmKind::F64Unary),
    ("roundf", "llvm.round.f32", LibmKind::F32Unary),
    ("rint", "llvm.rint.f64", LibmKind::F64Unary),
    ("rintf", "llvm.rint.f32", LibmKind::F32Unary),
    ("fma", "llvm.fma.f64", LibmKind::F64Ternary),
    ("fmaf", "llvm.fma.f32", LibmKind::F32Ternary),
    ("fmin", "llvm.minnum.f64", LibmKind::F64Binary),
    ("fminf", "llvm.minnum.f32", LibmKind::F32Binary),
    ("fmax", "llvm.maxnum.f64", LibmKind::F64Binary),
    ("fmaxf", "llvm.maxnum.f32", LibmKind::F32Binary),
    ("copysign", "llvm.copysign.f64", LibmKind::F64Binary),
    ("copysignf", "llvm.copysign.f32", LibmKind::F32Binary),
];

/// A std function that never returns and that device code replaces with a trap.
pub(super) struct DeviceTrap {
    symbol: &'static str,
    /// Defining file, so a user function of the same name is not replaced.
    pub(super) source: &'static str,
    /// Pointer parameters, followed by this many `i64` parameters.
    params: (usize, usize),
}

pub(super) const DEVICE_TRAPS: &[DeviceTrap] = &[
    DeviceTrap {
        symbol: "abort",
        source: "std/mem/memory.ag",
        params: (0, 0),
    },
    DeviceTrap {
        symbol: "silver_abort",
        source: "std/mem/memory.ag",
        params: (0, 0),
    },
    DeviceTrap {
        symbol: super::operators::DIVISION_FAILED,
        source: "std/mem/memory.ag",
        params: (1, 4),
    },
    DeviceTrap {
        symbol: super::operators::SHIFT_FAILED,
        source: "std/mem/memory.ag",
        params: (1, 4),
    },
    DeviceTrap {
        symbol: "kernel_out_of_bounds",
        source: "std/kernel.ag",
        params: (2, 1),
    },
];

/// Host-only string function attributes that must not survive into the NVPTX module.
const HOST_ONLY_FN_ATTRS: &[&str] = &[
    "target-cpu",
    "target-features",
    "tune-cpu",
    "frame-pointer",
    "stack-protector-buffer-size",
    "probe-stack",
    "stack-probe-size",
    "no-trapping-math",
];

impl<'ctx> LlvmIrGenerator<'ctx> {
    /// Returns the pointer to the per-module `@kernel_module()` PTX placeholder
    /// global, creating it once on demand.
    pub(crate) fn kernel_ptx_placeholder_ptr(&mut self) -> BasicValueEnum<'ctx> {
        let gv = if let Some(existing) = self.kernel_ptx_placeholder {
            existing
        } else {
            let empty = self.context.const_string(b"", true);
            let global = self
                .module
                .add_global(empty.get_type(), None, PTX_PLACEHOLDER_NAME);
            global.set_initializer(&empty);
            global.set_constant(true);
            global.set_linkage(Linkage::Private);
            global.set_unnamed_addr(true);
            self.kernel_ptx_placeholder = Some(global);
            global
        };
        gv.as_pointer_value().as_basic_value_enum()
    }

    /// Collects the `DEVICE_TRAPS` symbols defined in this module from their
    /// canonical std source file.
    pub(super) fn std_device_trap_symbols(&self) -> Vec<String> {
        DEVICE_TRAPS
            .iter()
            .filter(|trap| {
                self.fn_source_info
                    .get(trap.symbol)
                    .is_some_and(|info| info.trap_source == Some(trap.source))
            })
            .map(|trap| trap.symbol.to_string())
            .collect()
    }

    /// Validates all `@kernel_entry` definitions, emits the NVPTX PTX device
    /// module when kernel entries exist on a 64-bit host, and replaces the
    /// `@kernel_module()` placeholder global with the final NUL-terminated PTX.
    pub(crate) fn emit_kernel_ptx_module(
        &mut self,
        imported_modules: &[ModuleArtifact],
    ) -> CodegenResult<()> {
        // Verify every `@kernel_entry` symbol resolved to a real defined
        // function in this module (rejects `extern` declarations with no body).
        for meta in &self.kernel_entries {
            let defined = self
                .module
                .get_function(&meta.symbol)
                .is_some_and(|f| f.count_basic_blocks() > 0);
            if !defined {
                return Err(CodegenError::new(format!(
                    "@kernel_entry symbol '{}' has no emitted function definition",
                    meta.symbol
                )));
            }
        }

        let kernel_metas: Vec<_> = self
            .kernel_entries
            .iter()
            .filter(|m| m.args_struct_name.is_some())
            .cloned()
            .collect();

        if kernel_metas.is_empty() {
            self.finalize_ptx_placeholder(b"");
            return Ok(());
        }

        // NVPTX is 64-bit, so a host of another pointer width lays out the
        // view structs and argument packs differently and gets no device code.
        // Its kernels still pass every device check.
        let host_td = TargetData::create(
            self.module
                .get_data_layout()
                .as_str()
                .to_str()
                .unwrap_or(""),
        );
        let shares_layout = host_td.get_pointer_byte_size(None) == 8;
        let ptx_bytes = self.build_nvptx_ptx(
            &kernel_metas,
            shares_layout.then_some(&host_td),
            imported_modules,
        )?;
        self.finalize_ptx_placeholder(if shares_layout { &ptx_bytes } else { b"" });
        Ok(())
    }

    fn finalize_ptx_placeholder(&mut self, ptx_bytes: &[u8]) {
        let Some(placeholder) = self.kernel_ptx_placeholder.take() else {
            return;
        };
        if ptx_bytes.is_empty() {
            return;
        }
        let ptx_const = self.context.const_string(ptx_bytes, true);
        let ptx_global = self
            .module
            .add_global(ptx_const.get_type(), None, PTX_GLOBAL_NAME);
        ptx_global.set_initializer(&ptx_const);
        ptx_global.set_constant(true);
        ptx_global.set_linkage(Linkage::Private);
        ptx_global.set_unnamed_addr(true);

        unsafe {
            LLVMReplaceAllUsesWith(placeholder.as_value_ref(), ptx_global.as_value_ref());
            placeholder.delete();
        }
    }

    /// `host_td` is the host layout that the device must match, `None` when the
    /// PTX is built only for its checks.
    fn build_nvptx_ptx(
        &self,
        entries: &[super::KernelEntryMeta<'ctx>],
        host_td: Option<&TargetData>,
        imported_modules: &[ModuleArtifact],
    ) -> CodegenResult<Vec<u8>> {
        Target::initialize_all(&InitializationConfig::default());
        let nv_triple = TargetTriple::create(NVPTX_TRIPLE);
        let nv_target = Target::from_triple(&nv_triple)
            .map_err(|e| CodegenError::new(format!("NVPTX target unavailable: {e}")))?;
        let nv_machine = nv_target
            .create_target_machine(
                &nv_triple,
                NVPTX_CPU,
                "",
                OptimizationLevel::Aggressive,
                RelocMode::Default,
                CodeModel::Default,
            )
            .ok_or_else(|| CodegenError::new("failed to create NVPTX TargetMachine"))?;
        let nv_td = nv_machine.get_target_data();

        // Clone host module -> strip debug info -> serialize bitcode into an
        // isolated LLVM Context so host debug metadata and types are untouched.
        let mut bitcode = serialize_stripped_bitcode(&self.module);
        bitcode.push(0);

        let nv_ctx = Context::create();
        let mem_buf = MemoryBuffer::create_from_memory_range(&bitcode, "nvptx");
        let nv_mod = Module::parse_bitcode_from_buffer(&mem_buf, &nv_ctx)
            .map_err(|e| CodegenError::new(format!("failed to reload module for NVPTX: {e}")))?;
        let nv_mod_ref = nv_mod.as_mut_ptr();

        // Clear module-level host inline assembly and host root metadata globals.
        nv_mod.set_inline_assembly("");
        delete_host_root_globals(&nv_mod);
        // `#[inline(always)]` serves the host pipeline. Here it would inline
        // the view accessors before they are simplified, which leaves their
        // bounds checks inside the kernel's loops; `default<O2>` does better.
        let always_inline = Attribute::get_named_enum_kind_id("alwaysinline");
        for function in nv_mod.get_functions() {
            function.remove_enum_attribute(AttributeLoc::Function, always_inline);
        }

        // 1. Validate ABI layout compatibility (host vs NVPTX) and wrap each
        //    kernel entry as a `ptx_kernel` (CC 71) with a `byval` parameter
        //    pack and overflow-safe unsigned `i64` grid-stride loop.
        let mut wrapper_names: HashSet<String> = HashSet::default();
        for meta in entries {
            let struct_name = meta
                .args_struct_name
                .as_deref()
                .ok_or_else(|| CodegenError::new("missing kernel args struct name"))?;
            let host_st = self.module.get_struct_type(struct_name).ok_or_else(|| {
                CodegenError::new(format!(
                    "host kernel argument struct '{struct_name}' not found"
                ))
            })?;
            let nv_st = nv_mod.get_struct_type(struct_name).ok_or_else(|| {
                CodegenError::new(format!(
                    "NVPTX kernel argument struct '{struct_name}' not found"
                ))
            })?;

            if let Some(host_td) = host_td {
                verify_type_layout_compat(
                    host_st.as_type_ref(),
                    host_td,
                    nv_st.as_type_ref(),
                    &nv_td,
                    struct_name,
                )?;

                // Verify every tensor element type `T` separately because LLVM
                // opaque pointers hide `T` inside `Input<T, D>` / `Output<T, D>`.
                for (elem_label, elem_ll_ty) in &meta.elem_types {
                    verify_type_layout_compat(
                        elem_ll_ty.as_type_ref(),
                        host_td,
                        elem_ll_ty.as_type_ref(),
                        &nv_td,
                        elem_label,
                    )?;
                }
            }

            let args_size = unsafe { LLVMABISizeOfType(nv_td.as_mut_ptr(), nv_st.as_type_ref()) };
            let args_align =
                unsafe { LLVMABIAlignmentOfType(nv_td.as_mut_ptr(), nv_st.as_type_ref()) };
            let align_u64 = u64::from(args_align.max(8));
            let padded_args = args_size.next_multiple_of(align_u64);
            if padded_args.saturating_add(8) > CUDA_MAX_PARAM_BYTES {
                return Err(CodegenError::new(format!(
                    "#[kernel] '{}' argument pack ({args_size} bytes) exceeds the {CUDA_MAX_PARAM_BYTES}-byte CUDA parameter limit",
                    meta.symbol
                )));
            }

            wrap_ptx_kernel(
                &nv_ctx,
                &nv_mod,
                &meta.symbol,
                nv_st,
                args_size,
                args_align.max(1),
            )?;
            wrapper_names.insert(meta.symbol.clone());
        }

        // 2. Replace std functions that never return with `@llvm.trap()` +
        //    `unreachable` so `globaldce` drops host abort/logging paths.
        for trap in DEVICE_TRAPS {
            let is_std_def = self
                .fn_source_info
                .get(trap.symbol)
                .is_some_and(|info| info.trap_source == Some(trap.source));
            rewrite_to_trap(&nv_ctx, &nv_mod, trap, is_std_def)?;
        }

        // 3. Internalize every non-wrapper function and every global so LLVM's
        //    `globaldce` cleanly strips all host-only code, globals, and cycles.
        internalize_and_strip_host_attrs(nv_mod_ref, &wrapper_names);
        nv_mod.set_triple(&nv_triple);
        nv_mod.set_data_layout(&nv_td.get_data_layout());

        // Run `globaldce` first to discard all unreachable host code/globals,
        // then link any reachable cross-module non-generic helper definitions
        // or constant globals from imported `.agm` bitcode before emitting
        // device math bodies for surviving `libm` calls.
        run_nvptx_passes(nv_mod_ref, &nv_machine, "globaldce")?;
        link_imported_device_bitcode(
            &nv_ctx,
            &nv_mod,
            &nv_triple,
            &nv_td,
            &nv_machine,
            &wrapper_names,
            imported_modules,
        )?;

        rewrite_libm_calls(&nv_ctx, &nv_mod)?;

        // 4. Validate the surviving reachable device graph strictly before
        //    running optimization passes.
        validate_nvptx_module(&nv_mod, false)?;
        verify_llvm_module(nv_mod_ref, "pre-opt NVPTX")?;

        // 5. Run full NVPTX optimization pipeline + post-opt DCE and re-check
        //    that no unsupported external runtime calls (e.g. `__divti3`) were
        //    introduced by optimization. Post-opt permits LLVM-introduced
        //    `llvm.*` intrinsics; any unlowered intrinsic is caught by the
        //    `.extern .func` check on emitted PTX below.
        run_nvptx_passes(nv_mod_ref, &nv_machine, "default<O2>,globaldce")?;
        validate_nvptx_module(&nv_mod, true)?;
        verify_llvm_module(nv_mod_ref, "post-opt NVPTX")?;

        // 6. Emit PTX assembly.
        let ptx_buf = nv_machine
            .write_to_memory_buffer(&nv_mod, FileType::Assembly)
            .map_err(|e| CodegenError::new(format!("NVPTX PTX emission failed: {e}")))?;
        let ptx_slice = ptx_buf.as_slice();
        let ptx_str = std::str::from_utf8(ptx_slice)
            .map_err(|e| CodegenError::new(format!("emitted PTX is not valid UTF-8: {e}")))?;

        // Reject any unresolved `.extern .func` left in emitted PTX.
        for line in ptx_str.lines() {
            let trimmed = line.trim();
            if trimmed.starts_with(".extern .func") {
                return Err(CodegenError::new(format!(
                    "emitted PTX contains unresolved external device declaration: {trimmed}"
                )));
            }
        }

        // Strip any trailing NUL bytes; `const_string(..., true)` appends one.
        let clean = ptx_str.trim_end_matches('\0').as_bytes().to_vec();
        Ok(clean)
    }
}

/// Clones `module`, strips debug info, and serializes it as LLVM bitcode.
pub(super) fn serialize_stripped_bitcode(module: &Module<'_>) -> Vec<u8> {
    unsafe {
        let cloned = LLVMCloneModule(module.as_mut_ptr());
        LLVMStripModuleDebugInfo(cloned);
        let raw_buf = LLVMWriteBitcodeToMemoryBuffer(cloned);
        LLVMDisposeModule(cloned);
        let ptr = LLVMGetBufferStart(raw_buf) as *const u8;
        let len = LLVMGetBufferSize(raw_buf);
        let bytes = std::slice::from_raw_parts(ptr, len).to_vec();
        LLVMDisposeMemoryBuffer(raw_buf);
        bytes
    }
}

/// Collects undefined external function declarations (excluding `llvm.*`
/// intrinsics) and uninitialized external globals currently referenced by
/// `nv_mod`.
fn collect_unresolved_symbols(nv_mod_ref: LLVMModuleRef) -> (HashSet<String>, HashSet<String>) {
    let mut fns = HashSet::default();
    let mut globals = HashSet::default();
    unsafe {
        let mut f = LLVMGetFirstFunction(nv_mod_ref);
        while !f.is_null() {
            if LLVMGetFirstBasicBlock(f).is_null() {
                let name = llvm_value_name(f);
                if !name.starts_with("llvm.") {
                    fns.insert(name);
                }
            }
            f = LLVMGetNextFunction(f);
        }
        let mut g = LLVMGetFirstGlobal(nv_mod_ref);
        while !g.is_null() {
            if LLVMGetInitializer(g).is_null() {
                globals.insert(llvm_value_name(g));
            }
            g = LLVMGetNextGlobal(g);
        }
    }
    (fns, globals)
}

/// Returns whether `module` exports a Silver-defined function or global whose
/// link name appears in `unresolved_fns` or `unresolved_globals`.
fn module_exports_unresolved(
    module: &ModuleArtifact,
    unresolved_fns: &HashSet<String>,
    unresolved_globals: &HashSet<String>,
) -> bool {
    if module.device_bitcode.is_empty() {
        return false;
    }
    module.link_exports().any(|export| {
        if export.abi != Some(ModuleAbi::Silver) {
            return false;
        }
        let sym = export.link_name.as_deref().unwrap_or(&export.name);
        match export.kind {
            ExportKind::Function => unresolved_fns.contains(sym),
            ExportKind::Constant | ExportKind::Global => unresolved_globals.contains(sym),
            _ => false,
        }
    })
}

/// Iteratively links reachable non-generic helper definitions and constant
/// globals from imported `.agm` device bitcode into `nv_mod`.
fn link_imported_device_bitcode<'nv>(
    nv_ctx: &'nv Context,
    nv_mod: &Module<'nv>,
    nv_triple: &TargetTriple,
    nv_td: &TargetData,
    nv_machine: &TargetMachine,
    wrapper_names: &HashSet<String>,
    imported_modules: &[ModuleArtifact],
) -> CodegenResult<()> {
    if imported_modules.is_empty() {
        return Ok(());
    }
    let nv_mod_ref = nv_mod.as_mut_ptr();
    let always_inline = Attribute::get_named_enum_kind_id("alwaysinline");
    let max_rounds = imported_modules.len().saturating_mul(4).saturating_add(16);

    for _ in 0..max_rounds {
        let (unresolved_fns, unresolved_globals) = collect_unresolved_symbols(nv_mod_ref);
        if unresolved_fns.is_empty() && unresolved_globals.is_empty() {
            break;
        }
        let mut linked_any = false;
        for module in imported_modules {
            if !module_exports_unresolved(module, &unresolved_fns, &unresolved_globals) {
                continue;
            }
            let mut bc = module.device_bitcode.clone();
            bc.push(0);
            let mem_buf = MemoryBuffer::create_from_memory_range(&bc, &module.module_path);
            let dep_mod = Module::parse_bitcode_from_buffer(&mem_buf, nv_ctx).map_err(|e| {
                CodegenError::new(format!(
                    "failed to load device bitcode for module '{}': {e}",
                    module.module_path
                ))
            })?;
            let dep_mod_ref = dep_mod.as_mut_ptr();

            dep_mod.set_inline_assembly("");
            delete_host_root_globals(&dep_mod);
            for function in dep_mod.get_functions() {
                function.remove_enum_attribute(AttributeLoc::Function, always_inline);
            }
            for trap in DEVICE_TRAPS {
                let is_std_def = module
                    .device_trap_symbols
                    .iter()
                    .any(|symbol| symbol == trap.symbol);
                rewrite_to_trap(nv_ctx, &dep_mod, trap, is_std_def)?;
            }

            // Keep External linkage only on definitions that resolve a symbol
            // currently unresolved in `nv_mod`; internalize and prune the rest
            // before linking to avoid symbol collisions and keep linking fast.
            let mut keep_external = HashSet::default();
            for name in &unresolved_fns {
                if dep_mod
                    .get_function(name)
                    .is_some_and(|f| f.count_basic_blocks() > 0)
                {
                    keep_external.insert(name.clone());
                }
            }
            for name in &unresolved_globals {
                if dep_mod
                    .get_global(name)
                    .is_some_and(|g| g.get_initializer().is_some())
                {
                    keep_external.insert(name.clone());
                }
            }
            if keep_external.is_empty() {
                continue;
            }

            internalize_and_strip_host_attrs(dep_mod_ref, &keep_external);
            dep_mod.set_triple(nv_triple);
            dep_mod.set_data_layout(&nv_td.get_data_layout());
            run_nvptx_passes(dep_mod_ref, nv_machine, "globaldce")?;

            // LLVMLinkModules2 unconditionally destroys `dep_mod_ref`.
            let link_failed = unsafe { LLVMLinkModules2(nv_mod_ref, dep_mod_ref) != 0 };
            std::mem::forget(dep_mod);
            if link_failed {
                return Err(CodegenError::new(format!(
                    "failed to link imported device bitcode from '{}'",
                    module.module_path
                )));
            }
            linked_any = true;
            internalize_and_strip_host_attrs(nv_mod_ref, wrapper_names);
            run_nvptx_passes(nv_mod_ref, nv_machine, "globaldce")?;
            break;
        }
        if !linked_any {
            break;
        }
    }
    Ok(())
}

fn delete_host_root_globals(nv_mod: &Module<'_>) {
    for name in [
        "llvm.used",
        "llvm.compiler.used",
        "llvm.global_ctors",
        "llvm.global_dtors",
    ] {
        if let Some(gv) = nv_mod.get_global(name) {
            unsafe {
                gv.delete();
            }
        }
    }
}

/// Recursively compares host and NVPTX layouts (size, alignment, field offsets,
/// and array strides) so by-value kernel argument packs and view structs are
/// guaranteed byte-identical across host and device.
fn verify_type_layout_compat(
    host_ty: LLVMTypeRef,
    host_td: &TargetData,
    nv_ty: LLVMTypeRef,
    nv_td: &TargetData,
    label: &str,
) -> CodegenResult<()> {
    unsafe {
        let host_kind = LLVMGetTypeKind(host_ty);
        let nv_kind = LLVMGetTypeKind(nv_ty);
        if host_kind != nv_kind {
            return Err(CodegenError::new(format!(
                "host/NVPTX type kind mismatch for '{label}'"
            )));
        }
        let host_size = LLVMStoreSizeOfType(host_td.as_mut_ptr(), host_ty);
        let nv_size = LLVMStoreSizeOfType(nv_td.as_mut_ptr(), nv_ty);
        let host_abi = LLVMABISizeOfType(host_td.as_mut_ptr(), host_ty);
        let nv_abi = LLVMABISizeOfType(nv_td.as_mut_ptr(), nv_ty);
        let host_align = LLVMABIAlignmentOfType(host_td.as_mut_ptr(), host_ty);
        let nv_align = LLVMABIAlignmentOfType(nv_td.as_mut_ptr(), nv_ty);
        if host_size != nv_size || host_abi != nv_abi || host_align != nv_align {
            return Err(CodegenError::new(format!(
                "host/NVPTX ABI layout mismatch for '{label}': host(size={host_size}, abi={host_abi}, align={host_align}) != nvptx(size={nv_size}, abi={nv_abi}, align={nv_align})"
            )));
        }
        match host_kind {
            llvm_sys::LLVMTypeKind::LLVMStructTypeKind => {
                let count = LLVMCountStructElementTypes(host_ty);
                if count != LLVMCountStructElementTypes(nv_ty) {
                    return Err(CodegenError::new(format!(
                        "host/NVPTX struct field count mismatch for '{label}'"
                    )));
                }
                for i in 0..count {
                    let h_off = LLVMOffsetOfElement(host_td.as_mut_ptr(), host_ty, i);
                    let n_off = LLVMOffsetOfElement(nv_td.as_mut_ptr(), nv_ty, i);
                    if h_off != n_off {
                        return Err(CodegenError::new(format!(
                            "host/NVPTX field offset mismatch at '{label}.{i}': host={h_off} != nvptx={n_off}"
                        )));
                    }
                    let h_elem = LLVMStructGetTypeAtIndex(host_ty, i);
                    let n_elem = LLVMStructGetTypeAtIndex(nv_ty, i);
                    verify_type_layout_compat(
                        h_elem,
                        host_td,
                        n_elem,
                        nv_td,
                        &format!("{label}.{i}"),
                    )?;
                }
            }
            llvm_sys::LLVMTypeKind::LLVMArrayTypeKind => {
                let h_len = LLVMGetArrayLength2(host_ty);
                let n_len = LLVMGetArrayLength2(nv_ty);
                if h_len != n_len {
                    return Err(CodegenError::new(format!(
                        "host/NVPTX array length mismatch for '{label}'"
                    )));
                }
                verify_type_layout_compat(
                    LLVMGetElementType(host_ty),
                    host_td,
                    LLVMGetElementType(nv_ty),
                    nv_td,
                    &format!("{label}[]"),
                )?;
            }
            _ => {}
        }
    }
    Ok(())
}

/// Renames the cloned host entry `<entry_name>` to `__agk_dev_<entry_name>`
/// (`internal alwaysinline`) and emits the public `ptx_kernel` (CC 71)
/// `@<entry_name>(ptr byval(%Args) align <align> %args, i64 %count)` wrapper.
fn wrap_ptx_kernel<'nv>(
    ctx: &'nv Context,
    nv_mod: &Module<'nv>,
    entry_name: &str,
    args_st: StructType<'nv>,
    args_size: u64,
    args_align: u32,
) -> CodegenResult<()> {
    let orig_fn = nv_mod.get_function(entry_name).ok_or_else(|| {
        CodegenError::new(format!("cloned NVPTX module missing entry '{entry_name}'"))
    })?;

    // Verify expected lowered entry ABI: `void(ptr, i64)`.
    let orig_ty = orig_fn.get_type();
    if orig_ty.get_return_type().is_some() || orig_ty.count_param_types() != 2 {
        return Err(CodegenError::new(format!(
            "#[kernel] entry '{entry_name}' has unexpected LLVM signature (expected void(ptr, i64))"
        )));
    }
    let param_tys = orig_ty.get_param_types();
    if !param_tys[0].is_pointer_type() || !param_tys[1].is_int_type() {
        return Err(CodegenError::new(format!(
            "#[kernel] entry '{entry_name}' has unexpected LLVM parameter types (expected ptr, i64)"
        )));
    }

    // Rename cloned entry to internal alwaysinline helper.
    let helper_name = format!("__agk_dev_{entry_name}");
    let c_helper = CString::new(helper_name.as_str()).unwrap();
    unsafe {
        LLVMSetValueName2(orig_fn.as_value_ref(), c_helper.as_ptr(), helper_name.len());
    }
    orig_fn.set_linkage(Linkage::Internal);
    let alwaysinline_kind = Attribute::get_named_enum_kind_id("alwaysinline");
    if alwaysinline_kind != 0 {
        orig_fn.add_attribute(
            AttributeLoc::Function,
            ctx.create_enum_attribute(alwaysinline_kind, 0),
        );
    }

    // Create public `ptx_kernel` entry wrapper with the original symbol name.
    let ptr_ty = ctx.ptr_type(AddressSpace::default());
    let i64_ty = ctx.i64_type();
    let wrapper_ty = ctx
        .void_type()
        .fn_type(&[ptr_ty.into(), i64_ty.into()], false);
    let wrapper = nv_mod.add_function(entry_name, wrapper_ty, Some(Linkage::External));
    wrapper.set_call_conventions(PTX_KERNEL_CC);

    // Attach `byval(%Args)` and `align <args_align>` to param 0.
    let byval_kind = Attribute::get_named_enum_kind_id("byval");
    let align_kind = Attribute::get_named_enum_kind_id("align");
    let byval_attr = ctx.create_type_attribute(byval_kind, args_st.as_any_type_enum());
    let align_attr = ctx.create_enum_attribute(align_kind, u64::from(args_align));
    wrapper.add_attribute(AttributeLoc::Param(0), byval_attr);
    wrapper.add_attribute(AttributeLoc::Param(0), align_attr);

    let builder = ctx.create_builder();
    let entry_bb = ctx.append_basic_block(wrapper, "entry");
    let loop_bb = ctx.append_basic_block(wrapper, "loop");
    let body_bb = ctx.append_basic_block(wrapper, "body");
    let done_bb = ctx.append_basic_block(wrapper, "done");

    builder.position_at_end(entry_bb);
    let args_param = wrapper.get_nth_param(0).unwrap().into_pointer_value();
    let count_param = wrapper.get_nth_param(1).unwrap().into_int_value();

    // Copy byval `.param` struct into aligned local storage so the inner entry
    // receives a generic `ptr`; LLVM's SROA + NVPTX passes eliminate the local
    // copy and fold field reads directly into `ld.param`.
    let args_local = builder.build_alloca(args_st, "args.local")?;
    if let Some(inst) = args_local.as_instruction() {
        let _ = inst.set_alignment(args_align);
    }
    builder.build_memcpy(
        args_local,
        args_align,
        args_param,
        args_align,
        i64_ty.const_int(args_size, false),
    )?;

    // Compute 64-bit unsigned start index and grid stride:
    //   start  = zext(ctaid.x) * zext(ntid.x) + zext(tid.x)
    //   stride = zext(ntid.x) * zext(nctaid.x)
    let tid = read_nvvm_sreg(ctx, nv_mod, &builder, "llvm.nvvm.read.ptx.sreg.tid.x")?;
    let ctaid = read_nvvm_sreg(ctx, nv_mod, &builder, "llvm.nvvm.read.ptx.sreg.ctaid.x")?;
    let ntid = read_nvvm_sreg(ctx, nv_mod, &builder, "llvm.nvvm.read.ptx.sreg.ntid.x")?;
    let nctaid = read_nvvm_sreg(ctx, nv_mod, &builder, "llvm.nvvm.read.ptx.sreg.nctaid.x")?;

    let block_off = builder.build_int_mul(ctaid, ntid, "block.off")?;
    let start = builder.build_int_add(block_off, tid, "gid.start")?;
    let stride = builder.build_int_mul(ntid, nctaid, "gid.stride")?;
    let zero = i64_ty.const_int(0, false);
    let non_empty = builder.build_int_compare(IntPredicate::SGT, count_param, zero, "count.pos")?;
    let in_start = builder.build_int_compare(IntPredicate::ULT, start, count_param, "start.in")?;
    let enter = builder.build_and(non_empty, in_start, "enter")?;
    builder.build_conditional_branch(enter, loop_bb, done_bb)?;

    builder.position_at_end(loop_bb);
    let idx_phi = builder.build_phi(i64_ty, "gid")?;
    idx_phi.add_incoming(&[(&start, entry_bb)]);
    builder.build_unconditional_branch(body_bb)?;

    builder.position_at_end(body_bb);
    let cur_idx = idx_phi.as_basic_value().into_int_value();
    builder.build_call(orig_fn, &[args_local.into(), cur_idx.into()], "")?;

    // Unsigned overflow-checked stride advance so `i + stride` cannot wrap.
    let uadd_ov = declare_intrinsic_i64_uadd_ov(ctx, nv_mod);
    let step_res = builder
        .build_call(uadd_ov, &[cur_idx.into(), stride.into()], "step")?
        .try_as_basic_value()
        .basic()
        .ok_or_else(|| CodegenError::new("uadd.with.overflow returned void"))?
        .into_struct_value();
    let next_idx = builder
        .build_extract_value(step_res, 0, "gid.next")?
        .into_int_value();
    let did_ov = builder
        .build_extract_value(step_res, 1, "gid.ov")?
        .into_int_value();
    let no_ov = builder.build_not(did_ov, "gid.no_ov")?;
    let next_in = builder.build_int_compare(IntPredicate::ULT, next_idx, count_param, "next.in")?;
    let cont = builder.build_and(no_ov, next_in, "cont")?;
    idx_phi.add_incoming(&[(&next_idx, body_bb)]);
    builder.build_conditional_branch(cont, loop_bb, done_bb)?;

    builder.position_at_end(done_bb);
    builder.build_return(None)?;

    Ok(())
}

fn read_nvvm_sreg<'nv>(
    ctx: &'nv Context,
    nv_mod: &Module<'nv>,
    builder: &inkwell::builder::Builder<'nv>,
    intrinsic: &str,
) -> CodegenResult<inkwell::values::IntValue<'nv>> {
    let f = nv_mod.get_function(intrinsic).unwrap_or_else(|| {
        let ty = ctx.i32_type().fn_type(&[], false);
        nv_mod.add_function(intrinsic, ty, None)
    });
    let val32 = builder
        .build_call(f, &[], "sreg")?
        .try_as_basic_value()
        .basic()
        .ok_or_else(|| CodegenError::new("nvvm sreg returned void"))?
        .into_int_value();
    builder
        .build_int_z_extend(val32, ctx.i64_type(), "sreg64")
        .map_err(|e| CodegenError::new(format!("nvptx zext: {e}")))
}

fn declare_intrinsic_i64_uadd_ov<'nv>(
    ctx: &'nv Context,
    nv_mod: &Module<'nv>,
) -> FunctionValue<'nv> {
    let name = "llvm.uadd.with.overflow.i64";
    nv_mod.get_function(name).unwrap_or_else(|| {
        let i64_ty = ctx.i64_type();
        let ret_ty = ctx.struct_type(&[i64_ty.into(), ctx.bool_type().into()], false);
        let fn_ty = ret_ty.fn_type(&[i64_ty.into(), i64_ty.into()], false);
        nv_mod.add_function(name, fn_ty, None)
    })
}

/// Redirects calls to `trap.symbol` to a device-local `internal` helper that
/// executes `llvm.trap(); unreachable`. Applies to the std definition
/// (`is_std_def`, verified by source path) or an external declaration with the
/// exact expected signature.
fn rewrite_to_trap<'nv>(
    ctx: &'nv Context,
    nv_mod: &Module<'nv>,
    trap: &DeviceTrap,
    is_std_def: bool,
) -> CodegenResult<()> {
    let Some(host_fn) = nv_mod.get_function(trap.symbol) else {
        return Ok(());
    };
    let (pointers, integers) = trap.params;
    let pointer = BasicMetadataTypeEnum::from(ctx.ptr_type(AddressSpace::default()));
    let mut params = vec![pointer; pointers];
    params.resize(pointers + integers, ctx.i64_type().into());
    let expected_ty = ctx.void_type().fn_type(&params, false);
    let is_decl = host_fn.count_basic_blocks() == 0;
    let replaceable = if is_decl {
        host_fn.get_linkage() == Linkage::External
    } else {
        is_std_def
    };
    if host_fn.get_type() != expected_ty || !replaceable {
        return Ok(());
    }
    let trap_ty = ctx.void_type().fn_type(&[], false);
    let intrinsic = nv_mod
        .get_function("llvm.trap")
        .unwrap_or_else(|| nv_mod.add_function("llvm.trap", trap_ty, None));
    let name = format!("__agk_device_{}", trap.symbol);
    let device_fn = nv_mod.add_function(&name, expected_ty, Some(Linkage::Internal));
    let builder = ctx.create_builder();
    builder.position_at_end(ctx.append_basic_block(device_fn, "entry"));
    builder.build_call(intrinsic, &[], "")?;
    builder.build_unreachable()?;
    unsafe {
        LLVMReplaceAllUsesWith(host_fn.as_value_ref(), device_fn.as_value_ref());
    }
    Ok(())
}

fn expected_libm_fn_type<'nv>(
    ctx: &'nv Context,
    kind: LibmKind,
) -> inkwell::types::FunctionType<'nv> {
    let f32_ty = ctx.f32_type();
    let f64_ty = ctx.f64_type();
    match kind {
        LibmKind::F32Unary => f32_ty.fn_type(&[f32_ty.into()], false),
        LibmKind::F64Unary => f64_ty.fn_type(&[f64_ty.into()], false),
        LibmKind::F32Binary => f32_ty.fn_type(&[f32_ty.into(), f32_ty.into()], false),
        LibmKind::F64Binary => f64_ty.fn_type(&[f64_ty.into(), f64_ty.into()], false),
        LibmKind::F32Ternary => {
            f32_ty.fn_type(&[f32_ty.into(), f32_ty.into(), f32_ty.into()], false)
        }
        LibmKind::F64Ternary => {
            f64_ty.fn_type(&[f64_ty.into(), f64_ty.into(), f64_ty.into()], false)
        }
    }
}

/// Maps supported pure `libm` external declarations (exact non-variadic
/// signatures only) to native LLVM intrinsics or self-contained device math.
fn rewrite_libm_calls<'nv>(ctx: &'nv Context, nv_mod: &Module<'nv>) -> CodegenResult<()> {
    for &(libm_name, intr_name, kind) in LIBM_TO_INTRINSIC {
        let Some(old_fn) = nv_mod.get_function(libm_name) else {
            continue;
        };
        if old_fn.count_basic_blocks() > 0 || old_fn.get_linkage() != Linkage::External {
            continue;
        }
        let expected_ty = expected_libm_fn_type(ctx, kind);
        let old_ty = old_fn.get_type();
        if old_ty.is_var_arg() || old_ty != expected_ty {
            continue;
        }
        let intr_fn = nv_mod
            .get_function(intr_name)
            .unwrap_or_else(|| nv_mod.add_function(intr_name, expected_ty, None));
        if intr_fn.get_type() != expected_ty {
            continue;
        }
        unsafe {
            LLVMReplaceAllUsesWith(old_fn.as_value_ref(), intr_fn.as_value_ref());
            old_fn.delete();
        }
    }
    math::rewrite_device_math_calls(ctx, nv_mod)
}

/// Internalizes every non-wrapper function and global, clears COMDATs,
/// sections, host attributes, and personality functions so `globaldce` can
/// cleanly prune all host code and globals.
fn internalize_and_strip_host_attrs(nv_mod_ref: LLVMModuleRef, wrapper_names: &HashSet<String>) {
    unsafe {
        let mut f = LLVMGetFirstFunction(nv_mod_ref);
        while !f.is_null() {
            let fname = llvm_value_name(f);
            LLVMSetComdat(f, std::ptr::null_mut());
            LLVMSetSection(f, c"".as_ptr());
            LLVMSetPersonalityFn(f, std::ptr::null_mut());
            strip_host_fn_attrs(f);
            let is_def = !LLVMGetFirstBasicBlock(f).is_null();
            if is_def && !wrapper_names.contains(&fname) {
                LLVMSetLinkage(f, LLVMLinkage::LLVMInternalLinkage);
            }
            f = LLVMGetNextFunction(f);
        }

        let mut g = LLVMGetFirstGlobal(nv_mod_ref);
        while !g.is_null() {
            let gname = llvm_value_name(g);
            LLVMSetComdat(g, std::ptr::null_mut());
            LLVMSetSection(g, c"".as_ptr());
            if !LLVMGetInitializer(g).is_null() && !wrapper_names.contains(&gname) {
                LLVMSetLinkage(g, LLVMLinkage::LLVMInternalLinkage);
            }
            g = LLVMGetNextGlobal(g);
        }

        let mut alias = LLVMGetFirstGlobalAlias(nv_mod_ref);
        while !alias.is_null() {
            let next = LLVMGetNextGlobalAlias(alias);
            LLVMSetLinkage(alias, LLVMLinkage::LLVMInternalLinkage);
            alias = next;
        }
    }
}

/// Removes the attributes that only host code uses.
///
/// # Safety
///
/// `f` must be a live function.
unsafe fn strip_host_fn_attrs(f: LLVMValueRef) {
    for &attr in HOST_ONLY_FN_ATTRS {
        let c = CString::new(attr).unwrap();
        unsafe {
            LLVMRemoveStringAttributeAtIndex(
                f,
                LLVMAttributeFunctionIndex,
                c.as_ptr(),
                attr.len() as u32,
            );
        }
    }
    for enum_name in [
        "uwtable",
        "ssp",
        "sspreq",
        "sspstrong",
        "sanitize_address",
        "sanitize_memory",
        "sanitize_thread",
        "sanitize_hwaddress",
    ] {
        let kind = Attribute::get_named_enum_kind_id(enum_name);
        if kind != 0 {
            unsafe {
                LLVMRemoveEnumAttributeAtIndex(f, LLVMAttributeFunctionIndex, kind);
            }
        }
    }
}

/// Validates every surviving function and global in the pruned NVPTX module:
/// rejects inline asm, indirect calls, exception handling, thread-local or
/// mutable globals, uninitialized extern globals, and unsupported external
/// function declarations.
fn validate_nvptx_module(nv_mod: &Module<'_>, allow_any_llvm_intrinsic: bool) -> CodegenResult<()> {
    let nv_mod_ref = nv_mod.as_mut_ptr();
    unsafe {
        // Every surviving global variable must be an initialized, non-TLS constant,
        // and its initializer must not transitively reference any mutable global.
        let mut g = LLVMGetFirstGlobal(nv_mod_ref);
        while !g.is_null() {
            let gname = llvm_value_name(g);
            if LLVMIsThreadLocal(g) != 0 {
                return Err(CodegenError::new(format!(
                    "#[kernel] cannot access thread-local global '{gname}' on GPU"
                )));
            }
            if LLVMIsGlobalConstant(g) == 0 {
                return Err(CodegenError::new(format!(
                    "#[kernel] cannot access mutable global '{gname}' on GPU"
                )));
            }
            let init = LLVMGetInitializer(g);
            if init.is_null() {
                return Err(CodegenError::new(format!(
                    "#[kernel] cannot reference external global '{gname}' on GPU"
                )));
            }
            let mut seen_consts = HashSet::default();
            validate_constant_refs(init, &mut seen_consts, &gname)?;
            g = LLVMGetNextGlobal(g);
        }

        // Validate every surviving function.
        let mut f = LLVMGetFirstFunction(nv_mod_ref);
        while !f.is_null() {
            let fname = llvm_value_name(f);
            let is_def = !LLVMGetFirstBasicBlock(f).is_null();
            if !is_def {
                let ok = if allow_any_llvm_intrinsic {
                    fname.starts_with("llvm.")
                } else {
                    is_allowed_nvptx_intrinsic(&fname)
                };
                if !ok {
                    return Err(CodegenError::new(format!(
                        "#[kernel] calls unsupported host or external function '{fname}' on GPU"
                    )));
                }
                f = LLVMGetNextFunction(f);
                continue;
            }
            let mut bb = LLVMGetFirstBasicBlock(f);
            while !bb.is_null() {
                let mut inst = LLVMGetFirstInstruction(bb);
                while !inst.is_null() {
                    let opcode = LLVMGetInstructionOpcode(inst);
                    match opcode {
                        LLVMOpcode::LLVMInvoke
                        | LLVMOpcode::LLVMLandingPad
                        | LLVMOpcode::LLVMResume
                        | LLVMOpcode::LLVMCatchPad
                        | LLVMOpcode::LLVMCleanupPad
                        | LLVMOpcode::LLVMCatchRet
                        | LLVMOpcode::LLVMCleanupRet
                        | LLVMOpcode::LLVMCatchSwitch => {
                            return Err(CodegenError::new(format!(
                                "#[kernel] function '{fname}' uses exception handling unsupported on GPU"
                            )));
                        }
                        LLVMOpcode::LLVMCall | LLVMOpcode::LLVMCallBr => {
                            let callee = LLVMGetCalledValue(inst);
                            if !LLVMIsAInlineAsm(callee).is_null() {
                                return Err(CodegenError::new(format!(
                                    "#[kernel] function '{fname}' uses host inline assembly unsupported on GPU"
                                )));
                            }
                            if LLVMIsAFunction(callee).is_null() {
                                return Err(CodegenError::new(format!(
                                    "#[kernel] function '{fname}' performs an indirect call unsupported on GPU"
                                )));
                            }
                        }
                        _ => {}
                    }
                    // Also inspect constant operands for hidden mutable-global references.
                    let num_ops = LLVMGetNumOperands(inst);
                    for i in 0..num_ops {
                        let op = LLVMGetOperand(inst, i as u32);
                        if !op.is_null() && !LLVMIsAConstant(op).is_null() {
                            let mut seen = HashSet::default();
                            validate_constant_refs(op, &mut seen, &fname)?;
                        }
                    }
                    inst = LLVMGetNextInstruction(inst);
                }
                bb = LLVMGetNextBasicBlock(bb);
            }
            f = LLVMGetNextFunction(f);
        }
    }
    Ok(())
}

/// Rejects a constant that refers, at any depth, to a global the device cannot
/// read: a thread-local, mutable or external one.
///
/// # Safety
///
/// `val` must be a live value.
unsafe fn validate_constant_refs(
    val: LLVMValueRef,
    seen: &mut HashSet<usize>,
    context_name: &str,
) -> CodegenResult<()> {
    let key = val as usize;
    if !seen.insert(key) {
        return Ok(());
    }
    unsafe {
        if !LLVMIsAGlobalVariable(val).is_null() {
            let gname = llvm_value_name(val);
            if LLVMIsThreadLocal(val) != 0 {
                return Err(CodegenError::new(format!(
                    "#[kernel] '{context_name}' references thread-local global '{gname}' unsupported on GPU"
                )));
            }
            if LLVMIsGlobalConstant(val) == 0 {
                return Err(CodegenError::new(format!(
                    "#[kernel] '{context_name}' references mutable global '{gname}' unsupported on GPU"
                )));
            }
            let init = LLVMGetInitializer(val);
            if init.is_null() {
                return Err(CodegenError::new(format!(
                    "#[kernel] '{context_name}' references external global '{gname}' unsupported on GPU"
                )));
            }
            return validate_constant_refs(init, seen, context_name);
        }
        if !LLVMIsAGlobalAlias(val).is_null() {
            let aliasee = LLVMAliasGetAliasee(val);
            if !aliasee.is_null() {
                return validate_constant_refs(aliasee, seen, context_name);
            }
        }
        if !LLVMIsAConstantExpr(val).is_null()
            || !LLVMIsAConstantStruct(val).is_null()
            || !LLVMIsAConstantArray(val).is_null()
            || !LLVMIsAConstantVector(val).is_null()
        {
            let n = LLVMGetNumOperands(val);
            for i in 0..n {
                let op = LLVMGetOperand(val, i as u32);
                if !op.is_null() {
                    validate_constant_refs(op, seen, context_name)?;
                }
            }
        }
    }
    Ok(())
}

fn is_allowed_nvptx_intrinsic(name: &str) -> bool {
    const EXACT: &[&str] = &[
        "llvm.trap",
        "llvm.assume",
        "llvm.nvvm.read.ptx.sreg.tid.x",
        "llvm.nvvm.read.ptx.sreg.tid.y",
        "llvm.nvvm.read.ptx.sreg.tid.z",
        "llvm.nvvm.read.ptx.sreg.ctaid.x",
        "llvm.nvvm.read.ptx.sreg.ctaid.y",
        "llvm.nvvm.read.ptx.sreg.ctaid.z",
        "llvm.nvvm.read.ptx.sreg.ntid.x",
        "llvm.nvvm.read.ptx.sreg.ntid.y",
        "llvm.nvvm.read.ptx.sreg.ntid.z",
        "llvm.nvvm.read.ptx.sreg.nctaid.x",
        "llvm.nvvm.read.ptx.sreg.nctaid.y",
        "llvm.nvvm.read.ptx.sreg.nctaid.z",
    ];
    if EXACT.contains(&name) {
        return true;
    }
    const PREFIXES: &[&str] = &[
        "llvm.memcpy.",
        "llvm.memset.",
        "llvm.memmove.",
        "llvm.lifetime.",
        "llvm.expect.",
        "llvm.uadd.with.overflow.",
        "llvm.sadd.with.overflow.",
        "llvm.usub.with.overflow.",
        "llvm.ssub.with.overflow.",
        "llvm.umul.with.overflow.",
        "llvm.smul.with.overflow.",
        "llvm.uadd.sat.",
        "llvm.sadd.sat.",
        "llvm.usub.sat.",
        "llvm.ssub.sat.",
        "llvm.fabs.",
        "llvm.sqrt.",
        "llvm.fma.",
        "llvm.fmuladd.",
        "llvm.minnum.",
        "llvm.maxnum.",
        "llvm.minimum.",
        "llvm.maximum.",
        "llvm.floor.",
        "llvm.ceil.",
        "llvm.trunc.",
        "llvm.round.",
        "llvm.rint.",
        "llvm.nearbyint.",
        "llvm.copysign.",
        "llvm.ldexp.",
        "llvm.abs.",
        "llvm.smax.",
        "llvm.smin.",
        "llvm.umax.",
        "llvm.umin.",
        "llvm.ctlz.",
        "llvm.cttz.",
        "llvm.ctpop.",
        "llvm.bitreverse.",
        "llvm.bswap.",
        "llvm.fshl.",
        "llvm.fshr.",
        "llvm.is.fpclass.",
        "llvm.scmp.",
        "llvm.ucmp.",
    ];
    PREFIXES.iter().any(|p| name.starts_with(p))
}

fn run_nvptx_passes(
    nv_mod_ref: LLVMModuleRef,
    nv_machine: &TargetMachine,
    passes: &str,
) -> CodegenResult<()> {
    let c_passes = CString::new(passes).unwrap();
    let options = PassBuilderOptions::create();
    unsafe {
        let err = LLVMRunPasses(
            nv_mod_ref,
            c_passes.as_ptr(),
            nv_machine.as_mut_ptr(),
            options.as_mut_ptr(),
        );
        if !err.is_null() {
            let msg_ptr = llvm_sys::error::LLVMGetErrorMessage(err);
            let msg = if msg_ptr.is_null() {
                "unknown NVPTX pass error".to_string()
            } else {
                let s = CStr::from_ptr(msg_ptr).to_string_lossy().into_owned();
                llvm_sys::error::LLVMDisposeErrorMessage(msg_ptr);
                s
            };
            return Err(CodegenError::new(format!(
                "NVPTX optimization passes ({passes}) failed: {msg}"
            )));
        }
    }
    Ok(())
}

fn verify_llvm_module(nv_mod_ref: LLVMModuleRef, stage: &str) -> CodegenResult<()> {
    let mut err_ptr: *mut std::os::raw::c_char = std::ptr::null_mut();
    let failed = unsafe {
        LLVMVerifyModule(
            nv_mod_ref,
            LLVMVerifierFailureAction::LLVMReturnStatusAction,
            &mut err_ptr,
        )
    };
    if failed != 0 {
        let msg = unsafe {
            if err_ptr.is_null() {
                "verification failed".to_string()
            } else {
                let s = CStr::from_ptr(err_ptr).to_string_lossy().into_owned();
                LLVMDisposeMessage(err_ptr);
                s
            }
        };
        return Err(CodegenError::new(format!(
            "{stage} IR verification failed: {msg}"
        )));
    }
    if !err_ptr.is_null() {
        unsafe {
            LLVMDisposeMessage(err_ptr);
        }
    }
    Ok(())
}

/// # Safety
///
/// `val` must be a live value.
unsafe fn llvm_value_name(val: LLVMValueRef) -> String {
    let mut len: usize = 0;
    let ptr = unsafe { LLVMGetValueName2(val, &mut len) };
    if ptr.is_null() || len == 0 {
        return String::new();
    }
    let slice = unsafe { std::slice::from_raw_parts(ptr as *const u8, len) };
    String::from_utf8_lossy(slice).into_owned()
}
