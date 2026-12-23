use std::ffi::CString;

use rustc_hash::FxHashMap as HashMap;

use crate::codegen::llvm_ir::{DeferAction, DeferredEntry, FunctionSig};
use inkwell::OptimizationLevel;
use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::context::AsContextRef;
use inkwell::module::{Linkage, Module};
use inkwell::passes::PassBuilderOptions;
use inkwell::targets::{TargetData, TargetMachine};
use inkwell::types::{AnyType, AsTypeRef};
use inkwell::values::{ArrayValue, AsValueRef, BasicValue, InstructionValue};
use llvm_sys::error::LLVMErrorRef;
use llvm_sys::prelude::LLVMValueRef;
use llvm_sys::transforms::pass_builder::{LLVMRunPasses, LLVMRunPassesOnFunction};

use crate::attributes::{function_has_no_sanitize, function_link_module, function_link_name};
use crate::codegen::bt_tables::{
    BT_ARGS, BT_ARGS_COUNT, BT_LINES, BT_LINES_COUNT, BT_SECTION, BtTables,
};
use crate::codegen::dwarf_bt::BtFnDebug;
use crate::codegen::llvm_ir::LlvmIrGenerator;
use crate::codegen::llvm_ir::aggregate::Operand;
use crate::codegen::{CodegenError, CodegenResult, SilverGenerator};
use crate::parser::ast;
use crate::symbol_table::{CompilerPhase, SymbolKind};
pub(crate) fn choose_enum_backing_type(min_value: i128, max_value: i128) -> ast::PrimitiveType {
    if min_value < 0 {
        if min_value >= i8::MIN as i128 && max_value <= i8::MAX as i128 {
            ast::PrimitiveType::I8
        } else if min_value >= i16::MIN as i128 && max_value <= i16::MAX as i128 {
            ast::PrimitiveType::I16
        } else if min_value >= i32::MIN as i128 && max_value <= i32::MAX as i128 {
            ast::PrimitiveType::I32
        } else if min_value >= i64::MIN as i128 && max_value <= i64::MAX as i128 {
            ast::PrimitiveType::I64
        } else {
            ast::PrimitiveType::I128
        }
    } else if max_value <= u8::MAX as i128 {
        ast::PrimitiveType::U8
    } else if max_value <= u16::MAX as i128 {
        ast::PrimitiveType::U16
    } else if max_value <= u32::MAX as i128 {
        ast::PrimitiveType::U32
    } else if max_value <= u64::MAX as i128 {
        ast::PrimitiveType::U64
    } else {
        ast::PrimitiveType::U128
    }
}

pub(crate) fn map_opt_level(opt_level: Option<&str>) -> OptimizationLevel {
    match opt_level.unwrap_or("0") {
        "0" => OptimizationLevel::None,
        "1" => OptimizationLevel::Less,
        "2" | "s" | "z" | "fast" => OptimizationLevel::Default,
        "3" => OptimizationLevel::Aggressive,
        _ => OptimizationLevel::Default,
    }
}

/// WebAssembly targets always run the IR optimization pipeline, even in debug
/// builds. LLVM 22's wasm backend does not truncate i64 GEP indices to the
/// 32-bit address width at `-O0`, emitting Wasm whose `i64.load` feeds an
/// `i32.load8_u` address operand (validation failure at instantiation);
/// InstCombine folds the index/truncates it and the output is valid.
/// `-O1`-equivalent IR is therefore the floor for wasm.
pub(crate) fn wasm_min_opt_level<'a>(
    target: Option<&str>,
    opt_level: Option<&'a str>,
) -> Option<&'a str> {
    if crate::codegen::abi::target_is_wasm(target) && matches!(opt_level, None | Some("0")) {
        Some("1")
    } else {
        opt_level
    }
}

/// Run a lightweight LLVM optimization pipeline on a module before machine-code
/// emission. Uses the new pass manager (LLVM 17+) via LLVMRunPasses.
/// At opt-level 0 this is a no-op.
/// True for generic-instance mangled names: `name__<types>__<16 hex>`.
/// These are re-instantiated per consumer, so unit objects keep them local
/// (COFF weak symbols never dedup across objects).
#[allow(dead_code)]
fn is_generic_instance_name(name: &str) -> bool {
    match name.rfind("__") {
        Some(pos) => {
            let hash = &name[pos + 2..];
            hash.len() == 16 && hash.chars().all(|c| c.is_ascii_hexdigit())
        }
        None => false,
    }
}

pub(crate) fn run_module_optimization_passes(
    module: &Module<'_>,
    machine: &TargetMachine,
    opt_level: Option<&str>,
    sanitize_address: bool,
) -> CodegenResult<()> {
    let level = opt_level.unwrap_or("0");
    if level == "0" && !sanitize_address {
        return Ok(());
    }
    // A lightweight pipeline: sroa, instcombine, reassociate, gvn, simplifycfg.
    // At higher opt levels also run an extra instcombine cleanup.
    //
    // sroa, not mem2reg: codegen reaches struct fields through GEPs and copies
    // aggregates with memcpy, which mem2reg cannot promote to registers.
    //
    // instcombine<no-verify-fixpoint> disables instcombine's fixpoint
    // *verification* (a sanity check). LLVM 22 falsely trips it on `nuw` GEPs
    // from struct field access, erroring "did not reach a fixpoint"; the pass
    // itself terminates correctly, so the check is safe to disable.
    let pipeline_str = if level == "0" {
        "asan"
    } else if matches!(level, "3" | "s" | "z" | "fast") {
        if sanitize_address {
            "always-inline,sroa,instcombine<no-verify-fixpoint>,reassociate,gvn,simplifycfg,instcombine<no-verify-fixpoint>,asan"
        } else {
            "always-inline,sroa,instcombine<no-verify-fixpoint>,reassociate,gvn,simplifycfg,instcombine<no-verify-fixpoint>"
        }
    } else if sanitize_address {
        "always-inline,sroa,instcombine<no-verify-fixpoint>,reassociate,gvn,simplifycfg,asan"
    } else {
        "always-inline,sroa,instcombine<no-verify-fixpoint>,reassociate,gvn,simplifycfg"
    };
    let pipeline = CString::new(pipeline_str)
        .expect("pipeline CString should not contain null bytes");

    // Found before the passes run, because inlining removes the calls.
    let kernel_workers = if sanitize_address {
        Vec::new()
    } else {
        kernel_workers(module)
    };

    let options = PassBuilderOptions::create();
    check_passes(unsafe {
        LLVMRunPasses(
            module.as_mut_ptr(),
            pipeline.as_ptr(),
            machine.as_mut_ptr(),
            options.as_mut_ptr(),
        )
    })?;
    for worker in kernel_workers
        .iter()
        .filter_map(|name| module.get_function(name))
    {
        check_passes(unsafe {
            LLVMRunPassesOnFunction(
                worker.as_value_ref(),
                KERNEL_WORKER_PASSES.as_ptr(),
                machine.as_mut_ptr(),
                options.as_mut_ptr(),
            )
        })?;
    }
    Ok(())
}

/// Loop passes for the CPU loop around an inlined kernel body. They unroll the
/// per-axis loops and keep the grid position in registers. The rest of the
/// module skips them to keep builds fast.
const KERNEL_WORKER_PASSES: &std::ffi::CStr = c"loop-mssa(loop-rotate,licm),loop(indvars,loop-unroll-full),sroa,instcombine<no-verify-fixpoint>,gvn,simplifycfg,loop-mssa(licm),instcombine<no-verify-fixpoint>,simplifycfg";

/// Names of the functions that call a kernel body: the workers
/// `kernel_cpu_parallel` runs. Names, because a pass may delete a function.
fn kernel_workers(module: &Module<'_>) -> Vec<String> {
    let mut workers = Vec::new();
    for body in module.get_functions() {
        if !body.get_name().to_bytes().starts_with(b"__kernel_body_") {
            continue;
        }
        let mut next = body.as_global_value().get_first_use();
        while let Some(call) = next {
            next = call.get_next_use();
            let caller = InstructionValue::try_from(call.get_user())
                .ok()
                .and_then(|call| call.get_parent()?.get_parent());
            let Some(caller) = caller else { continue };
            let name = caller.get_name().to_string_lossy().into_owned();
            // The GPU entry calls the body too, but never runs on the host.
            if !name.starts_with("__kernel_entry_") && !workers.contains(&name) {
                workers.push(name);
            }
        }
    }
    workers
}

fn check_passes(err: LLVMErrorRef) -> CodegenResult<()> {
    if err.is_null() {
        return Ok(());
    }
    let detail = unsafe {
        let msg = llvm_sys::error::LLVMGetErrorMessage(err);
        let text = std::ffi::CStr::from_ptr(msg).to_string_lossy().into_owned();
        llvm_sys::error::LLVMDisposeErrorMessage(msg);
        text
    };
    Err(CodegenError::new(format!(
        "LLVM optimization pipeline returned an error: {detail}"
    )))
}

impl<'ctx> LlvmIrGenerator<'ctx> {
    /// Emits a private NUL-terminated string global for the backtrace table.
    fn emit_bt_string(&mut self, ordinal: usize, text: &str) -> inkwell::values::GlobalValue<'ctx> {
        let bytes: Vec<u8> = text.bytes().chain(std::iter::once(0)).collect();
        let name_global = self.module.add_global(
            self.context.i8_type().array_type(bytes.len() as u32),
            None,
            &format!(".bt.str.{ordinal}"),
        );
        let chars: Vec<_> = bytes
            .iter()
            .map(|b| self.context.i8_type().const_int(*b as u64, false))
            .collect();
        let const_str = self.context.i8_type().const_array(&chars);
        name_global.set_initializer(&const_str);
        name_global.set_linkage(inkwell::module::Linkage::Private);
        name_global
    }

    /// Collects function doc comments so finish() can print them as `;`
    /// comments in textual IR (non-generic functions only — monomorphized
    /// instances would repeat the comment per instance). Only textual IR
    /// output calls this: the lookup scans every comment and item per item.
    pub(crate) fn collect_doc_comments(&mut self, program: &ast::Program) {
        for item in &program.items {
            if let ast::ItemKind::Function(func) = &item.kind
                && func.generics.is_none()
                && let Some(doc) = program.doc_comment_for(item)
            {
                let name = function_link_name(&item.attributes)
                    .map(str::to_string)
                    .unwrap_or_else(|| func.name.name.clone());
                self.doc_comments.push((name, doc));
            }
        }
    }

    /// Resolves parsed DWARF against this module: functions it defines and
    /// the ABI size of each source-level parameter.
    pub(crate) fn resolve_bt_tables(&self, fn_debug: Vec<BtFnDebug>) -> BtTables {
        let target_data =
            TargetData::create(self.module.get_data_layout().as_str().to_str().unwrap());
        BtTables::resolve(fn_debug, |name| {
            if let Some(info) = self.fn_source_info.get(name) {
                return Some(info.param_sizes.clone());
            }
            let function = self.module.get_function(name)?;
            Some(
                function
                    .get_param_iter()
                    .map(|param| target_data.get_abi_size(&param.get_type().as_any_type_enum()))
                    .collect(),
            )
        })
    }

    /// Defines the line and argument table symbols in their own ELF section
    /// with placeholder values, so `bt_tables::write_into_elf` can fill them
    /// in the emitted object instead of a second machine-code emit. The
    /// placeholder pointers make LLVM emit the section's relocation section
    /// and section symbol, which the writer reuses.
    pub(crate) fn reserve_bt_debug_tables(&mut self) {
        if !self.emit_bt_tables {
            return;
        }
        let zero = self.context.i64_type().const_zero();
        let placeholder = self
            .module
            .add_global(self.context.i64_type(), None, "__silver_bt_reserved");
        placeholder.set_initializer(&zero);
        placeholder.set_linkage(Linkage::Internal);
        placeholder.set_section(Some(BT_SECTION));
        let pointer = placeholder.as_pointer_value().into();
        for (name, value) in [
            (BT_LINES, pointer),
            (BT_LINES_COUNT, zero.into()),
            (BT_ARGS, pointer),
            (BT_ARGS_COUNT, zero.into()),
        ] {
            let global = self.define_bt_symbol(name, value);
            // Weak, not linkonce: the optimizer must keep the reservation
            // even when nothing in this module reads it.
            global.set_linkage(Linkage::WeakAny);
            global.set_section(Some(BT_SECTION));
        }
    }

    /// Emits the runtime's exact-line + argument tables as LLVM globals.
    /// `__silver_bt_lines` maps (function start, offset within function) to
    /// (line, file); `__silver_bt_args` carries each function's spilled
    /// arguments as rbp-relative frame slots. Empty tables still define the
    /// symbols, which the runtime always references.
    pub(crate) fn emit_bt_debug_tables(&mut self, tables: &BtTables) {
        if !self.emit_bt_tables {
            return;
        }
        let ptr_ty = self.context.ptr_type(inkwell::AddressSpace::default());
        let i64_ty = self.context.i64_type();
        let mut str_ordinal = 0usize;

        // ---- line records: {fn addr, offset, line, file ptr} ----
        let line_rec_ty = self.context.struct_type(
            &[i64_ty.into(), i64_ty.into(), i64_ty.into(), ptr_ty.into()],
            false,
        );
        let mut line_records: Vec<LLVMValueRef> = Vec::new();
        let mut file_globals: HashMap<&str, inkwell::values::GlobalValue> = HashMap::default();
        for function in &tables.functions {
            let Some(addr) = self.bt_function_address(&function.name) else {
                continue;
            };
            for line in &function.lines {
                let file = match file_globals.get(line.file.as_str()) {
                    Some(global) => *global,
                    None => {
                        let global = self.emit_bt_string(str_ordinal, &line.file);
                        str_ordinal += 1;
                        file_globals.insert(&line.file, global);
                        global
                    }
                };
                line_records.push(self.bt_const_struct(&mut [
                    addr,
                    i64_ty.const_int(line.offset, false).as_value_ref(),
                    i64_ty.const_int(line.line, false).as_value_ref(),
                    file.as_pointer_value().as_value_ref(),
                ]));
            }
        }
        let line_count = line_records.len() as u64;
        let lines = self.emit_bt_array("__silver_bt_lines_data", line_rec_ty, line_records);
        self.define_bt_symbol(BT_LINES, lines.into());
        self.define_bt_symbol(BT_LINES_COUNT, i64_ty.const_int(line_count, false).into());

        // ---- arg records: {fn addr, count, args ptr}; args = {name, fbreg, size} ----
        let arg_rec_ty = self
            .context
            .struct_type(&[ptr_ty.into(), i64_ty.into(), i64_ty.into()], false);
        let fn_arg_ty = self
            .context
            .struct_type(&[i64_ty.into(), i64_ty.into(), ptr_ty.into()], false);
        let mut fn_arg_records: Vec<LLVMValueRef> = Vec::new();
        for function in tables.functions_with_args() {
            let Some(addr) = self.bt_function_address(&function.name) else {
                continue;
            };
            let mut params: Vec<LLVMValueRef> = Vec::with_capacity(function.args.len());
            for arg in &function.args {
                let name = self.emit_bt_string(str_ordinal, &arg.name);
                str_ordinal += 1;
                params.push(self.bt_const_struct(&mut [
                    name.as_pointer_value().as_value_ref(),
                    i64_ty.const_int(arg.fbreg as u64, false).as_value_ref(),
                    i64_ty.const_int(arg.size, false).as_value_ref(),
                ]));
            }
            let params_data = self.emit_bt_array(
                &format!("__silver_bt_args_data.{str_ordinal}"),
                arg_rec_ty,
                params,
            );
            str_ordinal += 1;
            fn_arg_records.push(self.bt_const_struct(&mut [
                addr,
                i64_ty.const_int(function.args.len() as u64, false).as_value_ref(),
                params_data.as_value_ref(),
            ]));
        }
        let args_count = fn_arg_records.len() as u64;
        let args = self.emit_bt_array("__silver_bt_args_data", fn_arg_ty, fn_arg_records);
        self.define_bt_symbol(BT_ARGS, args.into());
        self.define_bt_symbol(BT_ARGS_COUNT, i64_ty.const_int(args_count, false).into());
    }

    /// `ptrtoint (ptr @name to i64)`, resolved to the function's address at
    /// link time.
    fn bt_function_address(&self, name: &str) -> Option<LLVMValueRef> {
        let function = self.module.get_function(name)?;
        Some(unsafe {
            llvm_sys::core::LLVMConstPtrToInt(
                function.as_value_ref(),
                self.context.i64_type().as_any_type_enum().as_type_ref(),
            )
        })
    }

    fn bt_const_struct(&self, fields: &mut [LLVMValueRef]) -> LLVMValueRef {
        unsafe {
            llvm_sys::core::LLVMConstStructInContext(
                self.context.as_ctx_ref(),
                fields.as_mut_ptr(),
                fields.len() as u32,
                0,
            )
        }
    }

    /// A private constant array of `records`, or null when there are none.
    fn emit_bt_array(
        &mut self,
        name: &str,
        record_ty: inkwell::types::StructType<'ctx>,
        mut records: Vec<LLVMValueRef>,
    ) -> inkwell::values::PointerValue<'ctx> {
        let ptr_ty = self.context.ptr_type(inkwell::AddressSpace::default());
        if records.is_empty() {
            return ptr_ty.const_null();
        }
        let global = self
            .module
            .add_global(record_ty.array_type(records.len() as u32), None, name);
        let array = unsafe {
            llvm_sys::core::LLVMConstArray2(
                record_ty.as_any_type_enum().as_type_ref(),
                records.as_mut_ptr(),
                records.len() as u64,
            )
        };
        global.set_initializer(&unsafe { ArrayValue::new(array) });
        global.set_linkage(Linkage::Private);
        global.as_pointer_value()
    }

    /// Defines a runtime-visible table symbol, reusing the runtime's own
    /// `extern "C"` declaration when the module already has one.
    fn define_bt_symbol(
        &mut self,
        name: &str,
        value: inkwell::values::BasicValueEnum<'ctx>,
    ) -> inkwell::values::GlobalValue<'ctx> {
        let global = self
            .module
            .get_global(name)
            .unwrap_or_else(|| self.module.add_global(value.get_type(), None, name));
        global.set_initializer(&value);
        global.set_linkage(Linkage::LinkOnceODR);
        global
    }

    /// Emits the runtime backtrace symbol table: one
    /// `{addr, name, file, line}` record per emitted function (address
    /// resolved at link time via ptrtoint; file/line come from the AST
    /// spans), plus a count global. The runtime resolves return addresses
    /// against this table when printing a stack trace on abort/assert.
    pub(crate) fn emit_backtrace_table(&mut self) {
        if !self.emit_bt_tables {
            // Per-module unit builds must not export the freestanding
            // CRT-compat markers: `_fltused` and `__chkstk` are process-
            // global, every unit inlines std/sys/os.ag which defines them,
            // and COFF has no dedup for plain external symbols (same
            // rationale as the backtrace tables below). The root object is
            // the copy that matters.
            // declare_imported_modules may also create extern declarations
            // for these names (they appear in unit .agm export tables), so
            // walk every global/function and internalize the DEFINITIONS
            // (initialized globals, functions with bodies).
            for global in self.module.get_globals() {
                let name = global.get_name().to_str().unwrap_or("");
                if (name == "_fltused" || name == "__chkstk") && global.get_initializer().is_some()
                {
                    // Internalize AND rename: the plain internalization can
                    // be undone when declare_imported_modules later creates
                    // an extern declaration of the same name from another
                    // unit's .agm export table, so the marker gets a
                    // unit-unique local name. Nothing references it.
                    global.set_linkage(inkwell::module::Linkage::Internal);
                    let _ = global.set_name(&format!("__silver_unit{}", name));
                }
            }
            for func in self.module.get_functions() {
                if func.get_name().to_str().unwrap_or("") == "__chkstk"
                    && func.count_basic_blocks() > 0
                {
                    func.set_linkage(inkwell::module::Linkage::Internal);
                }
            }
            return;
        }
        // WebAssembly has no instruction addresses: `ptrtoint(ptr @F to i64)`
        // is not a static-initializer constant there (function pointers are
        // table indices), and the runtime printer is a stub anyway. Define the
        // runtime-visible tables as empty so std/rt/backtrace.ag's externs
        // resolve and `bt_resolve` short-circuits on a zero count.
        if crate::codegen::abi::target_is_wasm(Some(
            self.module.get_triple().as_str().to_str().unwrap_or(""),
        )) {
            let ptr_ty = self.context.ptr_type(inkwell::AddressSpace::default());
            let zero_i64 = self.context.i64_type().const_zero();
            let ptr_zero = ptr_ty.const_null();
            let entries = self
                .module
                .get_global("__silver_bt_entries")
                .unwrap_or_else(|| self.module.add_global(ptr_ty, None, "__silver_bt_entries"));
            entries.set_initializer(&ptr_zero);
            let count = self
                .module
                .get_global("__silver_bt_count")
                .unwrap_or_else(|| {
                    self.module
                        .add_global(self.context.i64_type(), None, "__silver_bt_count")
                });
            count.set_initializer(&zero_i64);
            let lines = self
                .module
                .get_global("__silver_bt_lines")
                .unwrap_or_else(|| self.module.add_global(ptr_ty, None, "__silver_bt_lines"));
            lines.set_initializer(&ptr_zero);
            let lines_count = self
                .module
                .get_global("__silver_bt_lines_count")
                .unwrap_or_else(|| {
                    self.module.add_global(
                        self.context.i64_type(),
                        None,
                        "__silver_bt_lines_count",
                    )
                });
            lines_count.set_initializer(&zero_i64);
            let args = self
                .module
                .get_global("__silver_bt_args")
                .unwrap_or_else(|| self.module.add_global(ptr_ty, None, "__silver_bt_args"));
            args.set_initializer(&ptr_zero);
            let args_count = self
                .module
                .get_global("__silver_bt_args_count")
                .unwrap_or_else(|| {
                    self.module.add_global(
                        self.context.i64_type(),
                        None,
                        "__silver_bt_args_count",
                    )
                });
            args_count.set_initializer(&zero_i64);
            return;
        }
        let functions: Vec<_> = self
            .module
            .get_functions()
            .filter(|f| f.count_basic_blocks() > 0)
            .collect();
        if functions.is_empty() {
            return;
        }
        let record_ty = self.context.struct_type(
            &[
                self.context.i64_type().into(),
                self.context
                    .ptr_type(inkwell::AddressSpace::default())
                    .into(),
                self.context
                    .ptr_type(inkwell::AddressSpace::default())
                    .into(),
                self.context.i64_type().into(),
            ],
            false,
        );
        let array_ty = record_ty.array_type(functions.len() as u32);
        let mut records: Vec<LLVMValueRef> = Vec::with_capacity(functions.len());
        for (i, function) in functions.iter().enumerate() {
            let name = function.get_name().to_string_lossy().into_owned();
            let (file, line) = self
                .fn_source_info
                .get(&name)
                .map_or_else(|| ("unknown.ag".to_string(), 0), |info| (info.file.clone(), info.line));
            let name_global = self.emit_bt_string(i, &name);
            let file_global = self.emit_bt_string(i + functions.len(), &file);
            // ptrtoint (ptr @F to i64) — resolved to the function's
            // address at link time.
            let addr = unsafe {
                llvm_sys::core::LLVMConstPtrToInt(
                    function.as_value_ref(),
                    self.context.i64_type().as_any_type_enum().as_type_ref(),
                )
            };
            let name_ptr = name_global.as_pointer_value().as_value_ref();
            let file_ptr = file_global.as_pointer_value().as_value_ref();
            let line_const = self
                .context
                .i64_type()
                .const_int(line as u64, false)
                .as_value_ref();
            let record = unsafe {
                llvm_sys::core::LLVMConstStructInContext(
                    self.context.as_ctx_ref(),
                    [addr, name_ptr, file_ptr, line_const].as_mut_ptr(),
                    4,
                    0,
                )
            };
            records.push(record);
        }
        let existing_ptr = self.module.get_global("__silver_bt_entries");
        let existing_count = self.module.get_global("__silver_bt_count");
        let table = self.module.add_global(array_ty, None, "__silver_bt_data");
        let array = unsafe {
            llvm_sys::core::LLVMConstArray2(
                record_ty.as_any_type_enum().as_type_ref(),
                records.as_mut_ptr(),
                records.len() as u64,
            )
        };
        table.set_initializer(&unsafe { ArrayValue::new(array) });
        table.set_linkage(inkwell::module::Linkage::Private);
        // Runtime-visible symbols: a pointer to the table (the runtime cannot
        // declare an array of unknown length) and the entry count. The
        // runtime's own `extern "C"` declarations may already exist as bare
        // declarations in the module (inlined std/rt/backtrace.ag) — reuse
        // them so the definitions land on the same symbols.
        let table_ptr = if let Some(existing) = existing_ptr {
            existing
        } else {
            self.module.add_global(
                self.context.ptr_type(inkwell::AddressSpace::default()),
                None,
                "__silver_bt_entries",
            )
        };
        table_ptr.set_initializer(&table.as_pointer_value());
        // linkonce_odr: every object (including .agm library modules) emits
        // this table, and the linker keeps one copy — the application's own
        // (first in link order), whose addresses match the final binary.
        table_ptr.set_linkage(inkwell::module::Linkage::LinkOnceODR);
        let count = if let Some(existing) = existing_count {
            existing
        } else {
            self.module
                .add_global(self.context.i64_type(), None, "__silver_bt_count")
        };
        count.set_initializer(
            &self
                .context
                .i64_type()
                .const_int(functions.len() as u64, false),
        );
        count.set_linkage(inkwell::module::Linkage::LinkOnceODR);
    }

    /// Emits `i32 @__silver_invoke_main()` when the module defines
    /// `__silver_main` under `-fsanitize`, coercing `void`/`i32`/`i64`
    /// returns cleanly to `i32`. Also emits C `main` if `std.sys.entry` was
    /// not imported.
    pub(crate) fn emit_sanitize_entry_thunk(&mut self) {
        if !self.sanitize.any() {
            return;
        }
        let Some(user_main) = self.module.get_function("__silver_main") else {
            return;
        };
        if user_main.count_basic_blocks() == 0 {
            return;
        }
        let i32_ty = self.context.i32_type();
        let thunk_ty = i32_ty.fn_type(&[], false);
        let invoke_fn = self
            .module
            .get_function("__silver_invoke_main")
            .unwrap_or_else(|| self.module.add_function("__silver_invoke_main", thunk_ty, None));
        if invoke_fn.count_basic_blocks() == 0 {
            let bb = self.context.append_basic_block(invoke_fn, "entry");
            self.builder.position_at_end(bb);
            let call = self
                .builder
                .build_call(user_main, &[], "rc")
                .expect("build_call to __silver_main should succeed");
            let ret_val = match call.try_as_basic_value().basic() {
                None => i32_ty.const_zero(),
                Some(val) => {
                    if val.is_int_value() {
                        let iv = val.into_int_value();
                        if iv.get_type().get_bit_width() != 32 {
                            self.builder
                                .build_int_cast(iv, i32_ty, "rc32")
                                .expect("int cast for __silver_main return")
                        } else {
                            iv
                        }
                    } else {
                        i32_ty.const_zero()
                    }
                }
            };
            let _ = self.builder.build_return(Some(&ret_val));
        }
        if self.module.get_function("main").is_none() {
            let crt_main = self.module.add_function("main", thunk_ty, None);
            self.no_sanitize_fns.insert("main".to_string());
            let mbb = self.context.append_basic_block(crt_main, "entry");
            self.builder.position_at_end(mbb);
            let call = self
                .builder
                .build_call(invoke_fn, &[], "rc")
                .expect("build_call to __silver_invoke_main should succeed");
            let rc = call
                .try_as_basic_value()
                .basic()
                .map(|v| v.into_int_value())
                .unwrap_or_else(|| i32_ty.const_zero());
            let _ = self.builder.build_return(Some(&rc));
        }
    }

    /// Attaches `"frame-pointer"="all"` and `sanitize_address` to every
    /// defined non-exempt function in the module before the ASAN pass runs.
    pub(crate) fn apply_sanitize_attributes(&self) {
        if !self.sanitize.any() {
            return;
        }
        let fp_attr = self.context.create_string_attribute("frame-pointer", "all");
        let asan_kind = Attribute::get_named_enum_kind_id("sanitize_address");
        let asan_attr = self.context.create_enum_attribute(asan_kind, 0);
        for function in self.module.get_functions() {
            if function.count_basic_blocks() == 0 {
                continue;
            }
            let name = function.get_name().to_string_lossy();
            if name == "_start" {
                continue;
            }
            function.add_attribute(AttributeLoc::Function, fp_attr);
            if self.sanitize.address
                && name != "__silver_invoke_main"
                && !self.no_sanitize_fns.contains(name.as_ref())
            {
                function.add_attribute(AttributeLoc::Function, asan_attr);
            }
        }
    }

    pub(crate) fn eliminate_dead_functions(
        &mut self,
        machine: &inkwell::targets::TargetMachine,
    ) -> CodegenResult<()> {
        let has_main = self
            .module
            .get_function("main")
            .is_some_and(|f| f.count_basic_blocks() > 0)
            || self
                .module
                .get_function("__silver_main")
                .is_some_and(|f| f.count_basic_blocks() > 0);
        if !has_main {
            return Ok(());
        }

        let mut original_linkages: rustc_hash::FxHashMap<String, inkwell::module::Linkage> =
            rustc_hash::FxHashMap::default();

        // #[volatile] items: list them in `@llvm.used` so `globaldce`
        // treats them as roots. This is what keeps private (internal
        // linkage) functions and globals alive even when nothing in the
        // module references them — the same mechanism C's
        // `__attribute__((used))` lowers to.
        if !self.keep_items.is_empty() {
            let ptr_ty = self.context.ptr_type(inkwell::AddressSpace::default());
            let mut refs: Vec<LLVMValueRef> = Vec::new();
            for name in &self.keep_items {
                if let Some(global) = self.module.get_global(name) {
                    refs.push(global.as_pointer_value().as_value_ref());
                } else if let Some(function) = self.module.get_function(name) {
                    refs.push(function.as_global_value().as_pointer_value().as_value_ref());
                }
            }
            if !refs.is_empty() {
                let used_ty = ptr_ty.array_type(refs.len() as u32);
                let used = if let Some(existing) = self.module.get_global("llvm.used") {
                    existing
                } else {
                    self.module.add_global(used_ty, None, "llvm.used")
                };
                let array = unsafe {
                    llvm_sys::core::LLVMConstArray2(
                        ptr_ty.as_any_type_enum().as_type_ref(),
                        refs.as_mut_ptr(),
                        refs.len() as u64,
                    )
                };
                used.set_initializer(&unsafe { ArrayValue::new(array) });
                used.set_linkage(inkwell::module::Linkage::Appending);
                used.set_section(Some("llvm.metadata"));
            }
        }

        for function in self.module.get_functions() {
            if function.count_basic_blocks() == 0 {
                continue;
            }
            let name = function.get_name().to_string_lossy();
            let is_root = name == "main"
                || name == "_start"
                || name == "memset"
                || name == "memcpy"
                || name == "memmove"
                || name == "strlen"
                || name == "abort"
                || name.starts_with("__")
                || self.root_symbols.contains(name.as_ref());

            original_linkages.insert(name.into_owned(), function.get_linkage());
            if !is_root {
                function.set_linkage(inkwell::module::Linkage::Internal);
            }
        }

        let pipeline = std::ffi::CString::new("globaldce")
            .expect("pipeline CString should not contain null bytes");
        let options = inkwell::passes::PassBuilderOptions::create();
        unsafe {
            let err = llvm_sys::transforms::pass_builder::LLVMRunPasses(
                self.module.as_mut_ptr(),
                pipeline.as_ptr(),
                machine.as_mut_ptr(),
                options.as_mut_ptr(),
            );
            if !err.is_null() {
                let detail = {
                    let msg = llvm_sys::error::LLVMGetErrorMessage(err);
                    let text = if msg.is_null() {
                        "<no detail>".to_string()
                    } else {
                        std::ffi::CStr::from_ptr(msg).to_string_lossy().into_owned()
                    };
                    llvm_sys::error::LLVMDisposeErrorMessage(msg);
                    text
                };
                return Err(CodegenError::new(format!(
                    "globaldce returned an error: {detail}"
                )));
            }
        }

        for function in self.module.get_functions() {
            if function.count_basic_blocks() == 0 {
                continue;
            }
            let name = function.get_name().to_string_lossy();
            if let Some(orig) = original_linkages.get(name.as_ref()) {
                function.set_linkage(*orig);
            }
        }

        Ok(())
    }

    pub(crate) fn finalize_debug(&mut self) {
        if let Some(debug) = self.debug.take() {
            debug.finalize();
        }
    }

    /// Declare the global __silver_leak_check_enabled i1 flag.
    /// Called at the start of generate_program() before pass 1.
    pub(crate) fn declare_leak_check_flag(&self) {
        let global = self.module.add_global(
            self.context.bool_type(),
            None,
            "__silver_leak_check_enabled",
        );
        // Private (not external): the flag is a compile-time constant read by
        // whichever object contains the allocator. External linkage collides
        // when a library module object is linked against a consumer object
        // that also declares it.
        global.set_linkage(inkwell::module::Linkage::Private);
        global.set_constant(true);
        let initializer = self
            .context
            .bool_type()
            .const_int(self.leak_check as u64, false);
        global.set_initializer(&initializer);
    }

    pub(crate) fn declare_function_item(
        &mut self,
        func: &ast::FunctionItem,
        visibility: &ast::Visibility,
        attributes: &[ast::Attribute],
    ) -> CodegenResult<()> {
        if func.generics.is_some() {
            return Ok(());
        }
        if self.has_generic_placeholder_signature(&func.parameters, func.return_type.as_ref()) {
            return Ok(());
        }

        let keep_item = attributes.iter().any(|attr| attr.name.name == "volatile");
        let link_name = function_link_name(attributes);
        let symbol_name = if link_name.is_none() && self.sanitize.any() && func.name.name == "main" {
            "__silver_main".to_string()
        } else {
            self.free_function_symbol_name(
                &func.name.name,
                &Self::free_signature_from_ast(
                    &func.parameters,
                    func.return_type.as_ref(),
                    func.is_variadic,
                ),
            )
        };
        let llvm_name = link_name.unwrap_or(&symbol_name);
        if self.sanitize.address && function_has_no_sanitize(attributes, "address") {
            self.no_sanitize_fns.insert(llvm_name.to_string());
        }

        self.register_source_function_symbol(&func.name.name, &symbol_name);

        if keep_item {
            // #[volatile] — never dead-strip this item. root_symbols keeps
            // it out of the globaldce internalization pass; keep_items also
            // lists it in @llvm.used so private (internal-linkage) instances
            // survive even when nothing references them.
            self.root_symbols.insert(llvm_name.to_string());
            self.root_symbols.insert(func.name.name.clone());
            self.keep_items.push(llvm_name.to_string());
        }

        let has_variadic_param = func.parameters.iter().any(|p| p.is_variadic);
        let sig_params = func
            .parameters
            .iter()
            .map(|param| {
                if param.is_variadic {
                    ast::Type {
                        kind: Box::new(ast::TypeKind::Slice(Box::new(ast::SliceType {
                            element_type: Box::new(param.param_type.clone()),
                        }))),
                        span: param.param_type.span,
                    }
                } else {
                    param.param_type.clone()
                }
            })
            .collect::<Vec<_>>();

        self.register_function_signature(
            llvm_name,
            FunctionSig {
                params: sig_params.clone(),
                return_type: func.return_type.clone(),
                is_variadic: func.is_variadic,
                is_slice_variadic: has_variadic_param,
                linkage: None,
            },
            Some(func.name.span),
            SymbolKind::Function,
        );

        if link_name.is_some() {
            self.root_symbols.insert(llvm_name.to_string());
            self.root_symbols.insert(func.name.name.clone());
            // A link_name is an external ABI contract. Keep the definition in
            // the object even when the current translation unit has no direct
            // call; another linked module may reference it.
            self.keep_items.push(llvm_name.to_string());
            self.imported_function_links
                .insert(func.name.name.clone(), llvm_name.to_string());
            self.register_function_signature(
                &func.name.name,
                FunctionSig {
                    params: sig_params.clone(),
                    return_type: func.return_type.clone(),
                    is_variadic: func.is_variadic,
                    is_slice_variadic: has_variadic_param,
                    linkage: None,
                },
                Some(func.name.span),
                SymbolKind::Function,
            );
        }

        if self.module.get_function(llvm_name).is_none() {
            let fn_ty = self.lower_function_type(
                &sig_params,
                func.return_type.as_ref(),
                func.is_variadic,
                None,
            )?;
            let function = self.module.add_function(llvm_name, fn_ty, None);
            self.apply_function_linkage(function, visibility, attributes);
        }

        let Some(function) = self.module.get_function(llvm_name) else {
            return Err(CodegenError::with_span(
                format!("function `{}` declaration is missing", func.name.name),
                func.name.span,
            ));
        };
        self.apply_function_linkage(function, visibility, attributes);
        Self::apply_target_feature_attributes(function, attributes);
        Self::apply_inline_always_attribute(function, attributes, self.context);
        let is_noreturn = attributes.iter().any(|attr| attr.name.name == "noreturn")
            || self.noreturn_functions.contains(&func.name.name)
            || self.noreturn_functions.contains(llvm_name);
        if is_noreturn {
            self.noreturn_functions.insert(func.name.name.clone());
            self.noreturn_functions.insert(llvm_name.to_string());
            let noreturn_kind = Attribute::get_named_enum_kind_id("noreturn");
            let noreturn_attr = self.context.create_enum_attribute(noreturn_kind, 0);
            function.add_attribute(AttributeLoc::Function, noreturn_attr);
        }

        if llvm_name == "_start" {
            let body_is_pure_asm = func.body.statements.len() == 1
                && match &func.body.statements[0].kind {
                    ast::StatementKind::Expression(expr) => {
                        matches!(&*expr.kind, ast::ExpressionKind::Asm { .. })
                    }
                    _ => false,
                };
            if body_is_pure_asm {
                let naked_kind = Attribute::get_named_enum_kind_id("naked");
                let naked_attr = self.context.create_enum_attribute(naked_kind, 0);
                function.add_attribute(AttributeLoc::Function, naked_attr);
            }
        }
        Ok(())
    }

    pub(crate) fn emit_function_item_body(
        &mut self,
        func: &ast::FunctionItem,
        attributes: &[ast::Attribute],
    ) -> CodegenResult<()> {
        if func.generics.is_some() {
            return Ok(());
        }
        if self.has_generic_placeholder_signature(&func.parameters, func.return_type.as_ref()) {
            return Ok(());
        }

        if attributes.iter().any(|attr| attr.name.name == "agm_import") {
            return Ok(());
        }

        let link_name = function_link_name(attributes);
        let symbol_name = if link_name.is_none() && self.sanitize.any() && func.name.name == "main" {
            "__silver_main".to_string()
        } else {
            self.free_function_symbol_name(
                &func.name.name,
                &Self::free_signature_from_ast(
                    &func.parameters,
                    func.return_type.as_ref(),
                    func.is_variadic,
                ),
            )
        };
        let llvm_name = link_name.unwrap_or(&symbol_name);

        let Some(function) = self.module.get_function(llvm_name) else {
            return Err(CodegenError::with_span(
                format!("function `{}` declaration is missing", func.name.name),
                func.name.span,
            ));
        };

        self.emit_function_body(
            function,
            &func.parameters,
            func.return_type.as_ref(),
            &func.body,
            llvm_name,
            &func.name.span,
            false,
        )
    }

    /// Records an enum's variants and payload types. Its payload layout is
    /// computed on first use (`ensure_enum_payload_layout`), so a payload may
    /// name an enum declared later.
    pub(crate) fn register_enum_metadata(&mut self, item: &ast::EnumItem) -> CodegenResult<()> {
        let enum_name = item.name.name.clone();
        let enum_params: Vec<String> = item
            .generics
            .as_ref()
            .map(|generics| {
                generics
                    .params
                    .iter()
                    .filter_map(|param| {
                        if let ast::GenericParam::Type(type_param) = param {
                            Some(type_param.name.name.clone())
                        } else {
                            None
                        }
                    })
                    .collect()
            })
            .unwrap_or_default();
        if !enum_params.is_empty() {
            self.struct_generics.insert(enum_name.clone(), enum_params);
        }
        let mut variants = HashMap::default();
        let mut next_value = 0i128;
        let mut min_value = 0i128;
        let mut max_value = 0i128;
        let mut saw_any = false;

        for variant in &item.variants {
            let value = variant.discriminant.unwrap_or(next_value);
            variants.insert(variant.name.name.clone(), value);
            next_value = value.checked_add(1).unwrap_or(value);
            if !saw_any {
                min_value = value;
                max_value = value;
                saw_any = true;
            } else {
                min_value = min_value.min(value);
                max_value = max_value.max(value);
            }
            // Compute payload size for this variant using known type sizes
            let payload_types = match &variant.data {
                ast::EnumVariantData::Unit => vec![],
                ast::EnumVariantData::Tuple(types) => types.clone(),
                ast::EnumVariantData::Struct(fields) => {
                    fields.iter().map(|f| f.field_type.clone()).collect()
                }
            };
            if !payload_types.is_empty() {
                self.enum_variant_payload_types
                    .entry(item.name.name.clone())
                    .or_default()
                    .insert(variant.name.name.clone(), payload_types);
            }
        }

        self.enum_backing_types.insert(
            item.name.name.clone(),
            choose_enum_backing_type(min_value, max_value),
        );
        self.enum_variants.insert(item.name.name.clone(), variants);
        Ok(())
    }
}

impl<'ctx> SilverGenerator for LlvmIrGenerator<'ctx> {
    fn generate_program(&mut self, program: &ast::Program) -> CodegenResult<()> {
        self.declare_leak_check_flag();
        // Pass 0: register every struct's field metadata first, so a field
        // type may reference a struct defined later in the program (e.g.
        // HttpClient referencing ConnectionPool). Eagerly lowering field
        // types here would abort on forward references.
        for item in &program.items {
            if let ast::ItemKind::Struct(struct_item) = &item.kind {
                self.register_struct_fields(struct_item, &item.attributes);
            }
        }
        for item in &program.items {
            if let ast::ItemKind::Enum(enum_item) = &item.kind {
                self.register_enum_metadata(enum_item)?;
            }
        }
        // Constant initializers may name a constant declared later.
        for item in &program.items {
            if let ast::ItemKind::GlobalVariable(global) = &item.kind
                && !global.is_mutable
                && !global.is_volatile
                && let Some(init) = &global.initializer
            {
                self.const_global_initializers
                    .insert(global.name.name.clone(), (global.var_type.clone(), init.clone()));
            }
        }
        // Pass 0b: lay out struct and enum bodies (field types resolve now).
        for item in &program.items {
            match &item.kind {
                ast::ItemKind::Struct(struct_item) => {
                    self.generate_struct_item(struct_item, &item.visibility, &item.attributes)?;
                }
                ast::ItemKind::Enum(enum_item) => {
                    self.generate_enum_item(enum_item, &item.visibility, &item.attributes)?;
                }
                ast::ItemKind::TypeAlias(alias) => {
                    self.type_aliases.insert(alias.name.name.clone());
                }
                ast::ItemKind::Function(func) if func.generics.is_some() => {
                    let no_sanitize = self.sanitize.address
                        && function_has_no_sanitize(&item.attributes, "address");
                    self.generic_function_templates
                        .entry(func.name.name.clone())
                        .or_default()
                        .push((func.clone(), no_sanitize));
                }
                _ => {}
            }
        }

        // Pass 1a0: collect distinct free-function signatures per source name
        // so overloaded names get collision-safe symbols. Generics, placeholder
        // signatures, and #[link_name]-pinned functions are excluded (the
        // latter keep their user-chosen symbol verbatim).
        for item in &program.items {
            if let ast::ItemKind::Function(function_item) = &item.kind {
                if function_item.generics.is_some() {
                    continue;
                }
                if self.has_generic_placeholder_signature(
                    &function_item.parameters,
                    function_item.return_type.as_ref(),
                ) {
                    continue;
                }
                if function_link_name(&item.attributes).is_some() {
                    continue;
                }
                let sig = Self::free_signature_from_ast(
                    &function_item.parameters,
                    function_item.return_type.as_ref(),
                    function_item.is_variadic,
                );
                let signatures = self
                    .free_function_sigs
                    .entry(function_item.name.name.clone())
                    .or_default();
                if !signatures.contains(&sig) {
                    signatures.push(sig);
                }
            }
        }

        // Pass 1a: Declare all functions (declaration only, no bodies) so forward references resolve.
        for item in &program.items {
            if let ast::ItemKind::Function(function_item) = &item.kind {
                if function_item.generics.is_some() {
                    continue;
                }
                if self.has_generic_placeholder_signature(
                    &function_item.parameters,
                    function_item.return_type.as_ref(),
                ) {
                    continue;
                }
                let sig = Self::free_signature_from_ast(
                    &function_item.parameters,
                    function_item.return_type.as_ref(),
                    function_item.is_variadic,
                );
                let link_name = function_link_name(&item.attributes);
                let symbol_name = if let Some(ln) = link_name {
                    ln.to_string()
                } else if self.sanitize.any() && function_item.name.name == "main" {
                    "__silver_main".to_string()
                } else {
                    self.free_function_symbol_name(&function_item.name.name, &sig)
                };
                if self.module.get_function(&symbol_name).is_some() {
                    continue;
                }
                let sig_params = function_item
                    .parameters
                    .iter()
                    .map(|param| {
                        if param.is_variadic {
                            ast::Type {
                                kind: Box::new(ast::TypeKind::Slice(Box::new(ast::SliceType {
                                    element_type: Box::new(param.param_type.clone()),
                                }))),
                                span: param.param_type.span,
                            }
                        } else {
                            param.param_type.clone()
                        }
                    })
                    .collect::<Vec<_>>();
                let has_variadic_param = function_item.parameters.iter().any(|p| p.is_variadic);
                self.register_function_signature(
                    &symbol_name,
                    FunctionSig {
                        params: sig_params.clone(),
                        return_type: function_item.return_type.clone(),
                        is_variadic: function_item.is_variadic,
                        is_slice_variadic: has_variadic_param,
                        linkage: None,
                    },
                    Some(function_item.name.span),
                    SymbolKind::Function,
                );
                self.register_source_function_symbol(&function_item.name.name, &symbol_name);
                let fn_ty = self.lower_function_type(
                    &sig_params,
                    function_item.return_type.as_ref(),
                    function_item.is_variadic,
                    None,
                )?;
                self.module.add_function(&symbol_name, fn_ty, None);
            }
        }

        // Pass 1a: record the distinct parameter-type signatures of same-named
        // methods per owner so overloaded methods can be given distinct symbols
        // (codegen mangles by name only). Duplicate definitions with the same
        // signature collapse to the classic `<Owner>__<method>` symbol. The
        // filters mirror collect_impl_method_signatures exactly.
        for item in &program.items {
            if let ast::ItemKind::Impl(impl_item) = &item.kind {
                if impl_item.generics.is_some() {
                    continue;
                }
                if self.has_generic_placeholder_type(&impl_item.self_type) {
                    continue;
                }
                let Some(owner) = Self::owner_name_from_type(&impl_item.self_type) else {
                    continue;
                };
                for impl_item in &impl_item.items {
                    let (method_name, sig) = match impl_item {
                        ast::ImplItemKind::Function(func) => {
                            if func.generics.is_some() {
                                continue;
                            }
                            if self.has_generic_placeholder_signature(
                                &func.parameters,
                                func.return_type.as_ref(),
                            ) {
                                continue;
                            }
                            (
                                func.name.name.clone(),
                                Self::free_signature_from_ast(
                                    &func.parameters,
                                    func.return_type.as_ref(),
                                    func.is_variadic,
                                ),
                            )
                        }
                        ast::ImplItemKind::Cast(cast) => {
                            if self.has_generic_placeholder_signature(
                                &cast.parameters,
                                Some(&cast.target_type),
                            ) {
                                continue;
                            }
                            (
                                Self::cast_method_name(&cast.target_type),
                                Self::free_signature_from_ast(
                                    &cast.parameters,
                                    Some(&cast.target_type),
                                    false,
                                ),
                            )
                        }
                        _ => continue,
                    };
                    let key = (owner.clone(), method_name.clone());
                    let signatures = self.method_overload_signatures.entry(key).or_default();
                    if !signatures.contains(&sig) {
                        signatures.push(sig);
                    }
                    if signatures.len() > 1 {
                        self.overloaded_method_names.insert(method_name);
                    }
                }
            }
        }

        // Pass 1b: collect declarations/types so forward references can resolve.
        for item in &program.items {
            match &item.kind {
                ast::ItemKind::Struct(struct_item) => {
                    self.generate_struct_item(struct_item, &item.visibility, &item.attributes)?;
                }
                ast::ItemKind::Function(function_item) => {
                    self.declare_function_item(function_item, &item.visibility, &item.attributes)?;
                }
                ast::ItemKind::ExternFunction(extern_function_item) => {
                    self.generate_extern_function_item(
                        extern_function_item,
                        &item.visibility,
                        &item.attributes,
                    )?;
                }
                ast::ItemKind::ExternVariable(extern_variable_item) => {
                    self.generate_extern_variable_item(
                        extern_variable_item,
                        &item.visibility,
                        &item.attributes,
                    )?;
                }
                ast::ItemKind::GlobalVariable(global_variable_item) => {
                    self.generate_global_variable_item(
                        global_variable_item,
                        &item.visibility,
                        &item.attributes,
                    )?;
                }
                ast::ItemKind::ExternBlock(extern_block_item) => {
                    self.generate_extern_block_item(
                        extern_block_item,
                        &item.visibility,
                        &item.attributes,
                    )?;
                }
                ast::ItemKind::Impl(impl_item) => {
                    if self.has_generic_placeholder_type(&impl_item.self_type) {
                        self.generic_impl_templates.push(std::rc::Rc::new(impl_item.clone()));
                    }
                    self.collect_impl_method_signatures(impl_item, &item.visibility)?;
                    if Self::is_drop_trait_impl(impl_item)
                        && impl_item.generics.is_none()
                        && !self.has_generic_placeholder_type(&impl_item.self_type)
                        && let Some(owner) = Self::owner_name_from_type(&impl_item.self_type)
                    {
                        self.drop_trait_impl_owners.insert(owner);
                    }
                    if Self::is_display_trait_impl(impl_item)
                        && impl_item.generics.is_none()
                        && !self.has_generic_placeholder_type(&impl_item.self_type)
                        && let Some(owner) = Self::owner_name_from_type(&impl_item.self_type)
                    {
                        self.display_trait_impl_owners.insert(owner);
                    }
                }
                _ => {}
            }
        }

        // Pass 2: emit item bodies/remaining lowering.
        for item in &program.items {
            self.generate_item(item)?;
        }
        // Validate `@kernel_entry` definitions and emit NVPTX PTX for any
        // lowered `#[kernel]` entries before host dead-function elimination.
        self.emit_kernel_ptx_module()?;
        Ok(())
    }

    fn generate_item(&mut self, item: &ast::Item) -> CodegenResult<()> {
        match &item.kind {
            ast::ItemKind::Function(function_item) => {
                self.emit_function_item_body(function_item, &item.attributes)
            }
            ast::ItemKind::GlobalVariable(global_variable_item) => self
                .generate_global_variable_item(
                    global_variable_item,
                    &item.visibility,
                    &item.attributes,
                ),
            ast::ItemKind::Struct(struct_item) => {
                self.generate_struct_item(struct_item, &item.visibility, &item.attributes)
            }
            ast::ItemKind::Enum(enum_item) => {
                self.generate_enum_item(enum_item, &item.visibility, &item.attributes)
            }
            ast::ItemKind::Impl(impl_item) => {
                self.generate_impl_item(impl_item, &item.visibility, &item.attributes)
            }
            ast::ItemKind::Trait(trait_item) => {
                self.generate_trait_item(trait_item, &item.visibility, &item.attributes)
            }
            ast::ItemKind::Import(import_item) => {
                self.generate_import_item(import_item, &item.visibility, &item.attributes)
            }
            ast::ItemKind::ExternFunction(extern_function_item) => self
                .generate_extern_function_item(
                    extern_function_item,
                    &item.visibility,
                    &item.attributes,
                ),
            ast::ItemKind::ExternVariable(extern_variable_item) => self
                .generate_extern_variable_item(
                    extern_variable_item,
                    &item.visibility,
                    &item.attributes,
                ),
            ast::ItemKind::ExternBlock(extern_block_item) => self.generate_extern_block_item(
                extern_block_item,
                &item.visibility,
                &item.attributes,
            ),
            ast::ItemKind::Macro(_) => Ok(()),
            ast::ItemKind::TypeAlias(_) => Ok(()),
            // Expanded before codegen; a surviving block is a pipeline bug.
            ast::ItemKind::CfgIf(_) => Ok(()),
        }
    }

    fn generate_function_item(
        &mut self,
        func: &ast::FunctionItem,
        visibility: &ast::Visibility,
        attributes: &[ast::Attribute],
    ) -> CodegenResult<()> {
        self.declare_function_item(func, visibility, attributes)?;
        self.emit_function_item_body(func, attributes)
    }

    /// Register a struct's field metadata into `self.struct_fields` without
    /// laying out its LLVM body (all fields must be known before any body is
    /// laid out, so forward references resolve).
    fn register_struct_fields(&mut self, item: &ast::StructItem, attributes: &[ast::Attribute]) {
        let name = item.name.name.clone();
        if let Ok(attrs) = crate::types::parse_struct_attributes(attributes) {
            if attrs.packed {
                self.struct_packed.insert(name.clone());
            }
        }
        self.struct_fields.insert(
            name.clone(),
            item.fields
                .iter()
                .map(|field| (field.name.name.clone(), field.field_type.clone()))
                .collect(),
        );

        if let Some(generics) = &item.generics {
            let params = generics
                .params
                .iter()
                .filter_map(|param| match param {
                    ast::GenericParam::Type(type_param) => Some(type_param.name.name.clone()),
                    ast::GenericParam::Lifetime(_) | ast::GenericParam::Const { .. } => None,
                })
                .collect::<Vec<_>>();
            if !params.is_empty() {
                self.struct_generics.insert(name, params);
            }
        }
    }

    fn generate_struct_item(
        &mut self,
        item: &ast::StructItem,
        _visibility: &ast::Visibility,
        _attributes: &[ast::Attribute],
    ) -> CodegenResult<()> {
        let name = item.name.name.clone();
        // Generic templates are laid out on instantiation.
        if self.struct_generics.contains_key(&name) {
            self.struct_types
                .entry(item.name.name.clone())
                .or_insert_with(|| self.context.opaque_struct_type(&item.name.name));
            return Ok(());
        }

        self.struct_generics.remove(&name);

        let struct_ty = *self
            .struct_types
            .entry(name.clone())
            .or_insert_with(|| self.context.opaque_struct_type(&name));
        if !struct_ty.is_opaque() {
            return Ok(());
        }

        let is_packed = self.struct_packed.contains(&name);
        let mut field_types = Vec::with_capacity(item.fields.len());
        for field in &item.fields {
            field_types.push(self.lower_basic_type(&field.field_type)?);
        }
        struct_ty.set_body(&field_types, is_packed);

        Ok(())
    }

    fn generate_enum_item(
        &mut self,
        item: &ast::EnumItem,
        _visibility: &ast::Visibility,
        _attributes: &[ast::Attribute],
    ) -> CodegenResult<()> {
        self.register_enum_metadata(item)?;
        self.ensure_enum_payload_layout(&item.name.name)?;
        Ok(())
    }

    fn generate_impl_item(
        &mut self,
        item: &ast::ImplItem,
        visibility: &ast::Visibility,
        _attributes: &[ast::Attribute],
    ) -> CodegenResult<()> {
        if item.generics.is_some() {
            return Ok(());
        }
        if self.has_generic_placeholder_type(&item.self_type) {
            return Ok(());
        }
        if self.has_generic_placeholder_type(&item.self_type) {
            return Ok(());
        }

        let Some(owner) = Self::owner_name_from_type(&item.self_type) else {
            return Ok(());
        };
        if let Some(named) = Self::extract_named_type_owned(&item.self_type)
            && let Some(args) = &named.generics
        {
            let base_name = Self::named_type_name(&named);
            if base_name != owner
                && (self.enum_variants.contains_key(&base_name)
                    || self.enum_variant_payload_types.contains_key(&base_name))
                && !self.enum_variants.contains_key(&owner)
                && let Some(params) = self.struct_generics.get(&base_name)
                && params.len() == args.len()
            {
                let mapping = params
                    .iter()
                    .cloned()
                    .zip(args.iter().cloned())
                    .collect::<HashMap<_, _>>();
                self.register_monomorphized_enum(&base_name, &owner, &mapping)?;
            }
        }

        for impl_item in &item.items {
            match impl_item {
                ast::ImplItemKind::Function(original_func) => {
                    let mut func = (**original_func).clone();
                    if let Some(named) = Self::extract_named_type_owned(&item.self_type)
                        && named.generics.is_some()
                    {
                        let base_name = Self::named_type_name(&named);
                        if base_name != owner {
                            let concrete_owner = ast::Type {
                                kind: Box::new(ast::TypeKind::Named(ast::NamedType {
                                    path: vec![ast::Identifier {
                                        name: owner.clone(),
                                        span: func.name.span,
                                    }],
                                    generics: None,
                                })),
                                span: func.name.span,
                            };
                            let mut mapping = HashMap::default();
                            mapping.insert(base_name, concrete_owner);
                            Self::substitute_block_types(&mut func.body, &mapping);
                        }
                    }

                    if func.generics.is_some() {
                        continue;
                    }
                    if self.has_generic_placeholder_signature(
                        &func.parameters,
                        func.return_type.as_ref(),
                    ) {
                        continue;
                    }

                    let mangled_name = self.method_symbol_from_ast(
                        &owner,
                        &func.name.name,
                        &func.parameters,
                        func.return_type.as_ref(),
                        func.is_variadic,
                    );
                    let effective_visibility =
                        Self::method_effective_visibility(visibility, &func.visibility);
                    if self.module.get_function(&mangled_name).is_none() {
                        let fn_ty = self.lower_function_type(
                            &func
                                .parameters
                                .iter()
                                .map(|param| param.param_type.clone())
                                .collect::<Vec<_>>(),
                            func.return_type.as_ref(),
                            false,
                            None,
                        )?;
                        let function = self.module.add_function(&mangled_name, fn_ty, None);
                        self.apply_function_linkage(
                            function,
                            &effective_visibility,
                            &func.attributes,
                        );
                    }

                    let Some(function) = self.module.get_function(&mangled_name) else {
                        return Err(CodegenError::with_span(
                            format!("method `{mangled_name}` declaration is missing"),
                            func.span,
                        ));
                    };
                    self.apply_function_linkage(function, &effective_visibility, &func.attributes);
                    Self::apply_target_feature_attributes(function, &func.attributes);
                    Self::apply_inline_always_attribute(function, &func.attributes, self.context);
                    if self.sanitize.address && function_has_no_sanitize(&func.attributes, "address") {
                        self.no_sanitize_fns.insert(mangled_name.clone());
                    }

                    let saved_debug = self.debug.as_mut().map(|d| {
                        (
                            d.current_subprogram,
                            std::mem::take(&mut d.current_lexical_blocks),
                        )
                    });
                    self.emit_function_body(
                        function,
                        &func.parameters,
                        func.return_type.as_ref(),
                        &func.body,
                        &mangled_name,
                        &func.name.span,
                        false,
                    )?;
                    if let Some((saved_subprogram, saved_blocks)) = saved_debug {
                        let debug = self.debug.as_mut().expect("saved debug state");
                        debug.current_subprogram = saved_subprogram;
                        debug.current_lexical_blocks = saved_blocks;
                    }
                }
                ast::ImplItemKind::Cast(cast) => {
                    let cast_method_name = Self::cast_method_name(&cast.target_type);
                    let mangled_name = self.method_symbol_from_ast(
                        &owner,
                        &cast_method_name,
                        &cast.parameters,
                        Some(&cast.target_type),
                        false,
                    );
                    let effective_visibility =
                        Self::method_effective_visibility(visibility, &ast::Visibility::Private);
                    if self.module.get_function(&mangled_name).is_none() {
                        let fn_ty = self.lower_function_type(
                            &cast
                                .parameters
                                .iter()
                                .map(|param| param.param_type.clone())
                                .collect::<Vec<_>>(),
                            Some(&cast.target_type),
                            false,
                            None,
                        )?;
                        let function = self.module.add_function(&mangled_name, fn_ty, None);
                        self.apply_function_linkage(function, &effective_visibility, &[]);
                    }

                    let Some(function) = self.module.get_function(&mangled_name) else {
                        return Err(CodegenError::with_span(
                            format!("cast function `{mangled_name}` declaration is missing"),
                            cast.span,
                        ));
                    };
                    self.apply_function_linkage(function, &effective_visibility, &[]);

                    // Cast receivers are borrowed: skip the by-value self
                    // param's destructor so it does not free the caller's
                    // resources (see emit_function_body).
                    let saved_debug = self.debug.as_mut().map(|d| {
                        (
                            d.current_subprogram,
                            std::mem::take(&mut d.current_lexical_blocks),
                        )
                    });
                    self.emit_function_body(
                        function,
                        &cast.parameters,
                        Some(&cast.target_type),
                        &cast.body,
                        &mangled_name,
                        &cast.span,
                        true,
                    )?;
                    if let Some((saved_subprogram, saved_blocks)) = saved_debug {
                        let debug = self.debug.as_mut().expect("saved debug state");
                        debug.current_subprogram = saved_subprogram;
                        debug.current_lexical_blocks = saved_blocks;
                    }
                }
                _ => {}
            }
        }

        Ok(())
    }

    fn generate_trait_item(
        &mut self,
        _item: &ast::TraitItem,
        _visibility: &ast::Visibility,
        _attributes: &[ast::Attribute],
    ) -> CodegenResult<()> {
        // Traits are a compile-time abstraction; no direct LLVM IR is emitted.
        // Trait methods are concretized through impl blocks (generate_impl_item).
        Ok(())
    }

    fn generate_import_item(
        &mut self,
        _item: &ast::ImportItem,
        _visibility: &ast::Visibility,
        _attributes: &[ast::Attribute],
    ) -> CodegenResult<()> {
        // Imports are lowered before codegen by parser hooks.
        Ok(())
    }

    fn generate_extern_function_item(
        &mut self,
        item: &ast::ExternFunctionItem,
        _visibility: &ast::Visibility,
        attributes: &[ast::Attribute],
    ) -> CodegenResult<()> {
        let link_name = function_link_name(attributes);
        let llvm_name = link_name.unwrap_or(&item.name.name);

        // Aliases may expose the same C symbol using semantic references or
        // raw pointers. Preserve the original symbol's source signature.
        if llvm_name == item.name.name || self.signature_for_name(llvm_name).is_none() {
        self.register_function_signature(
            llvm_name,
            FunctionSig {
                params: item
                    .signature
                    .parameters
                    .iter()
                    .map(|param| param.param_type.clone())
                    .collect(),
                return_type: item.signature.return_type.clone(),
                is_variadic: item.signature.is_variadic,
                is_slice_variadic: false,
                linkage: Some(item.linkage.clone()),
            },
            Some(item.name.span),
            SymbolKind::ExternFunction,
        );
        }
        // Also register under source name so callers using it can resolve, and
        // record the source → linked-symbol mapping so call sites emit the
        // renamed symbol.
        if link_name.is_some() {
            self.imported_function_links
                .insert(item.name.name.clone(), llvm_name.to_string());
            self.register_function_signature(
                &item.name.name,
                FunctionSig {
                    params: item
                        .signature
                        .parameters
                        .iter()
                        .map(|param| param.param_type.clone())
                        .collect(),
                    return_type: item.signature.return_type.clone(),
                    is_variadic: item.signature.is_variadic,
                    is_slice_variadic: false,
                    linkage: Some(item.linkage.clone()),
                },
                Some(item.name.span),
                SymbolKind::ExternFunction,
            );
        }

        if self.module.get_function(llvm_name).is_none() {
            let sig = FunctionSig {
                params: item
                    .signature
                    .parameters
                    .iter()
                    .map(|param| param.param_type.clone())
                    .collect(),
                return_type: item.signature.return_type.clone(),
                is_variadic: item.signature.is_variadic,
                is_slice_variadic: false,
                linkage: Some(item.linkage.clone()),
            };
            let fn_ty = self.lower_function_type(
                &sig.params,
                sig.return_type.as_ref(),
                sig.is_variadic,
                sig.linkage.clone(),
            )?;
            let function = self.module.add_function(llvm_name, fn_ty, None);
            self.apply_abi_attributes(function, &sig)?;
        }
        // #[link_module("...")] declares a WebAssembly import: the function
        // resolves in the host environment under the named wasm module (e.g.
        // `wasi_snapshot_preview1`) rather than at link time. LLVM encodes it
        // as `wasm-import-module`/`wasm-import-name` attributes; on native
        // targets the attribute set is meaningless and is not emitted.
        if let Some(import_module) = function_link_module(attributes) {
            let triple = self
                .module
                .get_triple()
                .as_str()
                .to_str()
                .unwrap_or("")
                .to_string();
            if !crate::codegen::abi::target_is_wasm(Some(&triple)) {
                return Err(CodegenError::with_span(
                    format!(
                        "#[link_module] is only meaningful on WebAssembly targets (this module targets `{triple}`); use #[link(\"lib\")] + #[link_name] for native symbols"
                    ),
                    item.name.span,
                ));
            }
            if let Some(function) = self.module.get_function(llvm_name) {
                // LLVM encodes wasm imports as the string attributes
                // `wasm-import-module` / `wasm-import-name` (each value is the
                // actual module/symbol name).
                let import_module_attr = self
                    .context
                    .create_string_attribute("wasm-import-module", import_module);
                function.add_attribute(AttributeLoc::Function, import_module_attr);
                let import_name = link_name.unwrap_or(item.name.name.as_str());
                let import_name_attr =
                    self.context
                        .create_string_attribute("wasm-import-name", import_name);
                function.add_attribute(AttributeLoc::Function, import_name_attr);
            }
        }
        let is_noreturn = attributes.iter().any(|attr| attr.name.name == "noreturn")
            || self.noreturn_functions.contains(&item.name.name)
            || self.noreturn_functions.contains(llvm_name);
        if is_noreturn {
            self.noreturn_functions.insert(item.name.name.clone());
            self.noreturn_functions.insert(llvm_name.to_string());
            if let Some(function) = self.module.get_function(llvm_name) {
                let noreturn_kind = Attribute::get_named_enum_kind_id("noreturn");
                let noreturn_attr = self.context.create_enum_attribute(noreturn_kind, 0);
                function.add_attribute(AttributeLoc::Function, noreturn_attr);
            }
        }

        Ok(())
    }

    fn generate_extern_variable_item(
        &mut self,
        item: &ast::ExternVariableItem,
        _visibility: &ast::Visibility,
        _attributes: &[ast::Attribute],
    ) -> CodegenResult<()> {
        let llvm_ty = self.lower_basic_type(&item.var_type)?;
        let global = self
            .module
            .get_global(&item.name.name)
            .unwrap_or_else(|| self.module.add_global(llvm_ty, None, &item.name.name));
        if global.get_initializer().is_none() && global.get_linkage() != Linkage::LinkOnceODR {
            global.set_linkage(Linkage::External);
        }
        self.extern_globals
            .insert(item.name.name.clone(), item.var_type.clone());
        self.symbol_table.intern_symbol(
            format!("codegen::extern_var::{}", item.name.name),
            SymbolKind::ExternVariable,
            Some(item.name.span),
            CompilerPhase::Codegen,
        );
        Ok(())
    }

    fn generate_extern_block_item(
        &mut self,
        item: &ast::ExternBlockItem,
        visibility: &ast::Visibility,
        attributes: &[ast::Attribute],
    ) -> CodegenResult<()> {
        for function in &item.functions {
            // A member's own `#[link_name]` wins over the block-level one.
            let fn_attributes = if function_link_name(&function.attributes).is_some() {
                &function.attributes
            } else {
                attributes
            };
            self.generate_extern_function_item(function, visibility, fn_attributes)?;
        }
        for variable in &item.variables {
            self.generate_extern_variable_item(variable, visibility, attributes)?;
        }
        Ok(())
    }
    fn generate_block(&mut self, block: &ast::Block) -> CodegenResult<()> {
        let has_debug_scope = if let Some(debug) = &mut self.debug {
            let (line, col, _, _) = debug.span_to_line_col(&block.span);
            debug.push_lexical_block(&block.span, line, col)
        } else {
            false
        };

        self.push_scope();
        for statement in &block.statements {
            self.generate_statement(statement)?;
            let terminated = self
                .builder
                .get_insert_block()
                .and_then(|bb| bb.get_terminator())
                .is_some();
            if terminated {
                break;
            }
        }
        // Only fire defers for the innermost scope if the block hasn't
        // already been terminated (e.g. by a return/break/continue that
        // already handled the defers itself).
        if !self
            .builder
            .get_insert_block()
            .and_then(|bb| bb.get_terminator())
            .is_some()
        {
            self.emit_defers(1)?;
        }
        self.pop_scope();

        if has_debug_scope && let Some(debug) = &mut self.debug {
            debug.pop_lexical_block();
        }

        Ok(())
    }

    fn generate_statement(&mut self, statement: &ast::Statement) -> CodegenResult<()> {
        self.set_debug_location(&statement.span);
        match &statement.kind {
            ast::StatementKind::Block(block) => self.generate_block(block),
            ast::StatementKind::Expression(expr) => match expr.kind.as_ref() {
                ast::ExpressionKind::If {
                    condition,
                    then_branch,
                    else_branch,
                } => self.emit_if_statement(
                    condition,
                    then_branch,
                    else_branch.as_ref(),
                    &statement.span,
                ),
                ast::ExpressionKind::While { condition, body } => {
                    self.emit_while_statement(condition, body)
                }
                ast::ExpressionKind::For {
                    init,
                    condition,
                    increment,
                    body,
                } => self.emit_for_statement(init, condition, increment, body, &statement.span),
                ast::ExpressionKind::Match { expression, arms } => {
                    self.emit_match_statement(expression, arms)
                }
                ast::ExpressionKind::Block(block) => self.generate_block(block),
                ast::ExpressionKind::ForIn {
                    binding,
                    is_mutable,
                    iterable,
                    body,
                    item_type,
                    mode,
                    iterator_type,
                } => self.emit_for_in_statement(
                    binding,
                    *is_mutable,
                    iterable,
                    body,
                    item_type.as_deref(),
                    iterator_type.as_deref(),
                    *mode,
                    &statement.span,
                ),
                _ => self.emit_expression_statement(expr),
            },
            ast::StatementKind::Let(let_stmt) => self.emit_let_statement(let_stmt, &statement.span),
            ast::StatementKind::Defer(inner) => {
                let visible = self.variables.last().cloned().unwrap_or_default();
                if let Some(scope) = self.defers.last_mut() {
                    scope.push(DeferredEntry {
                        action: DeferAction::Statement(*inner.clone(), visible),
                        flag: None,
                    });
                }
                Ok(())
            }
            ast::StatementKind::Return(expr) => {
                // Evaluate return value FIRST, before running defers.
                // This prevents use-after-free when the return expression
                // references a variable whose destructor would be fired by
                // emit_defers (Bug A).
                let saved_value = if let Some(expr) = expr {
                    let expr_span = expr.span;
                    let return_type = self.current_return_type.clone();
                    let mut value = self.emit_value_with_target(expr, return_type.as_ref())?;
                    self.transfer_owner_value(expr)?;
                    // Implicit move: `return x;` for a droppable local transfers
                    // ownership to the caller. Clear x's drop flag so the defers
                    // below don't destroy the returned value — identical to
                    // `return move x;` (which clears the flag in expr.rs).
                    // Only direct identifier roots transfer; computed
                    // expressions (`return x + y;`, `return x.field;`, ternaries)
                    // leave the variable owned and still require explicit `move`.
                    if let ast::ExpressionKind::Identifier(ident) = expr.kind.as_ref() {
                        if let Some(flag_ptr) =
                            self.lookup_variable(&ident.name).and_then(|v| v.drop_flag)
                        {
                            self.builder
                                .build_store(flag_ptr, self.context.bool_type().const_int(0, false))
                                .map_err(|e| {
                                    CodegenError::new(format!("failed to clear drop flag: {e}"))
                                })?;
                        }
                        self.clear_field_flags(&ident.name)?;
                    }
                    if let Some(return_ty) = &return_type {
                        value =
                            self.cast_expr_to_ast_type(value, Some(expr), return_ty, &expr_span)?;
                    }
                    let ty = self.lower_result_type(return_type.as_ref())?.ok_or_else(|| {
                        CodegenError::with_span("value returned from a void function", expr_span)
                    })?;
                    // An in-memory result is written now; the defers cannot
                    // observe the caller's result slot.
                    self.internal_return_value(ty, Operand::Value(value))
                        .map_err(|e| CodegenError { span: e.span.or(Some(expr_span)), ..e })?
                } else {
                    None
                };
                // Now run defers (the return value is safely saved)
                self.emit_defers(self.defers.len())?;
                self.builder
                    .build_return(saved_value.as_ref().map(|value| value as &dyn BasicValue))
                    .map_err(|e| {
                        CodegenError::with_span(format!("failed to emit return: {e}"), statement.span)
                    })?;
                Ok(())
            }
            ast::StatementKind::Break(_) => {
                let loop_base = self.loop_defers_base.last().copied().unwrap_or(0);
                let levels = self.defers.len().saturating_sub(loop_base);
                self.emit_defers(levels)?;
                let Some((break_block, _)) = self.loop_stack.last().copied() else {
                    return Err(CodegenError::with_span(
                        "break used outside of a loop",
                        statement.span,
                    ));
                };
                self.builder
                    .build_unconditional_branch(break_block)
                    .map_err(|e| {
                        CodegenError::with_span(
                            format!("failed to emit break branch: {e}"),
                            statement.span,
                        )
                    })?;
                Ok(())
            }
            ast::StatementKind::Continue => {
                let loop_base = self.loop_defers_base.last().copied().unwrap_or(0);
                let levels = self.defers.len().saturating_sub(loop_base);
                self.emit_defers(levels)?;
                let Some((_, continue_block)) = self.loop_stack.last().copied() else {
                    return Err(CodegenError::with_span(
                        "continue used outside of a loop",
                        statement.span,
                    ));
                };
                self.builder
                    .build_unconditional_branch(continue_block)
                    .map_err(|e| {
                        CodegenError::with_span(
                            format!("failed to emit continue branch: {e}"),
                            statement.span,
                        )
                    })?;
                Ok(())
            }
        }
    }

    fn generate_expression(&mut self, expr: &ast::Expression) -> CodegenResult<()> {
        let _ = self.emit_expression_value(expr)?;
        Ok(())
    }

    fn generate_pattern(&mut self, pattern: &ast::Pattern) -> CodegenResult<()> {
        Err(CodegenError::with_span(
            "patterns must be generated in context (let binding or match arm)",
            pattern.span,
        ))
    }

    fn generate_type(&mut self, ty: &ast::Type) -> CodegenResult<()> {
        // Ensure the type is lowered and any dependent types (e.g., struct definitions)
        // are registered in the LLVM module.
        let _ = self.lower_basic_type(ty)?;
        Ok(())
    }

    fn generate_initializer_item(&mut self, _item: &ast::InitializerItem) -> CodegenResult<()> {
        Err(CodegenError::new(
            "initializer items must be generated with a target type context (use emit_typed_initializer_value or emit_const_initializer_value)",
        ))
    }

    fn generate_macro_arg(&mut self, _arg: &ast::MacroArg) -> CodegenResult<()> {
        Err(CodegenError::new(
            "macro arguments should be expanded before LLVM codegen",
        ))
    }

    fn generate_literal(&mut self, literal: &ast::Literal) -> CodegenResult<()> {
        // Scalar literals are emitted inline by emit_expression_value;
        // standalone generation has no side effect for non-string types.
        if let ast::Literal::String(value) = literal {
            let _ = self.intern_const_string_global(value);
        }
        Ok(())
    }

    fn finish(self) -> String {
        if let Some(debug) = self.debug {
            debug.finalize();
        }
        let ir = self.module.print_to_string().to_string();
        let mut result = ir;
        for (name, doc) in &self.doc_comments {
            result = splice_doc_comment(&result, name, doc);
        }
        result
    }
}

/// Insert a `; <doc>` comment block into the printed LLVM IR immediately
/// before the `define` line of the function `@name`.
fn splice_doc_comment(ir: &str, name: &str, doc: &str) -> String {
    let needle = format!("@{name}");
    let mut lines: Vec<String> = ir.lines().map(str::to_string).collect();
    let mut inserted = false;
    for (i, line) in lines.iter().enumerate() {
        if line.trim_start().starts_with("define") && line.contains(&needle) {
            let mut comment_lines: Vec<String> =
                doc.lines().map(|line| format!("; {line}")).collect();
            comment_lines.insert(0, String::new()); // blank line for readability
            lines.splice(i..i, comment_lines);
            inserted = true;
            break;
        }
    }
    let mut out = lines.join("\n");
    if inserted && !ir.ends_with('\n') {
        out.push('\n');
    }
    out
}
