use rustc_hash::FxHashMap as HashMap;

use crate::codegen::{CodegenError, CodegenResult};
use crate::codegen::llvm_ir::LlvmIrGenerator;
use crate::parser::ast;
use crate::semantic::typeck::TypeChecker;
use crate::types::Type;
use inkwell::values::{BasicValue, BasicValueEnum};

pub trait MacroHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type;

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>>;
}

pub struct MacroRegistry {
    handlers: HashMap<String, Box<dyn MacroHandler>>,
}

impl Default for MacroRegistry {
    fn default() -> Self {
        Self::new()
    }
}

impl MacroRegistry {
    pub fn new() -> Self {
        let mut registry = Self {
            handlers: HashMap::default(),
        };
        registry.register("size", Box::new(SizeHandler));
        registry.register("align", Box::new(AlignHandler));
        registry.register("hash", Box::new(HashHandler));
        registry.register("json", Box::new(JsonHandler));
        registry.register("from_json", Box::new(FromJsonHandler));
        registry.register("print", Box::new(PrintHandler));
        registry.register("println", Box::new(PrintHandler));
        registry.register("eprint", Box::new(PrintHandler));
        registry.register("eprintln", Box::new(PrintHandler));
        registry.register("fprint", Box::new(PrintHandler));
        registry.register("sprint", Box::new(PrintHandler));
        registry.register("format", Box::new(PrintHandler));
        registry.register("memcpy", Box::new(MemcpyHandler));
        registry.register("memset", Box::new(MemsetHandler));
        registry.register("memmove", Box::new(MemmoveHandler));
        registry.register("drop_in_place", Box::new(DropInPlaceHandler));
        registry.register("wasm_memory_size", Box::new(WasmMemorySizeHandler));
        registry.register("wasm_memory_grow", Box::new(WasmMemoryGrowHandler));
        registry.register("call_main", Box::new(CallMainHandler));
        registry.register("file", Box::new(FileHandler));
        registry.register("line", Box::new(LineHandler));
        registry.register("column", Box::new(ColumnHandler));
        registry.register("dbg", Box::new(DbgHandler));
        registry.register("kernel_module", Box::new(KernelModuleHandler));
        registry.register("kernel_entry", Box::new(KernelEntryHandler));
        registry
    }

    pub fn register(&mut self, name: &str, handler: Box<dyn MacroHandler>) {
        self.handlers.insert(name.to_string(), handler);
    }

    pub fn get(&self, name: &str) -> Option<&dyn MacroHandler> {
        self.handlers.get(name).map(|h| h.as_ref())
    }

    pub fn is_registered(&self, name: &str) -> bool {
        self.handlers.contains_key(name)
    }

    pub fn type_check(
        &self,
        name: &str,
        checker: &mut TypeChecker,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Option<Type> {
        self.get(name)
            .map(|h| h.type_check(checker, name, expr, args))
    }

    pub fn codegen<'ctx>(
        &self,
        name: &str,
        generator: &mut LlvmIrGenerator<'ctx>,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Option<CodegenResult<BasicValueEnum<'ctx>>> {
        self.get(name)
            .map(|h| h.codegen(generator, name, expr, args))
    }
}

pub struct SizeHandler;

impl MacroHandler for SizeHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        checker.size_typeck(expr, args)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        generator.size_codegen(expr, args)
    }
}
pub struct AlignHandler;

impl MacroHandler for AlignHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        checker.align_typeck(expr, args)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        generator.align_codegen(expr, args)
    }
}
pub struct JsonHandler;

impl MacroHandler for JsonHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        checker.json_typeck(expr, args)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        generator.json_codegen(expr, args)
    }
}

pub struct FromJsonHandler;

impl MacroHandler for FromJsonHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        checker.json_from_typeck(expr, args)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        generator.json_from_codegen(expr, args)
    }
}
pub struct HashHandler;

impl MacroHandler for HashHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        checker.hash_typeck(expr, args)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        generator.hash_codegen(expr, args)
    }
}
pub struct MemcpyHandler;

impl MacroHandler for MemcpyHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        checker.memcpy_typeck(expr, args)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        generator.memcpy_codegen(expr, args)
    }
}

pub struct MemsetHandler;

impl MacroHandler for MemsetHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        checker.memset_typeck(expr, args)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        generator.memset_codegen(expr, args)
    }
}

pub struct MemmoveHandler;

impl MacroHandler for MemmoveHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        checker.memmove_typeck(expr, args)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        generator.memmove_codegen(expr, args)
    }
}

pub struct DropInPlaceHandler;

impl MacroHandler for DropInPlaceHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        checker.drop_in_place_typeck(expr, args)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        generator.drop_in_place_codegen(expr, args)
    }
}

pub struct FileHandler;

pub struct CallMainHandler;

/// `@call_main()` -> i32: invoke the user program's `main` and yield its exit
/// code (0 for `void main`). Native targets call `main` from an x86 `_start`
/// blob that is signature-agnostic; wasm has no such trampoline, so the
/// portable Silver entry (std/sys/entry.ag, os.wasi branch) uses this builtin
/// to reach `main` with whatever declared return type it has.
impl MacroHandler for CallMainHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        if !args.is_empty() {
            checker.error("@call_main expects no arguments", expr.span);
        }
        Type::Primitive(ast::PrimitiveType::I32)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        _args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        generator.call_main_codegen(expr)
    }
}

pub struct WasmMemorySizeHandler;

/// `@wasm_memory_size()` -> u32: current linear memory size in 64 KiB pages.
/// Lowers to the `llvm.wasm.memory.size` intrinsic; a compile error on native
/// targets (there is no linear memory to query).
impl MacroHandler for WasmMemorySizeHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        if !args.is_empty() {
            checker.error(
                "@wasm_memory_size expects no arguments",
                expr.span,
            );
        }
        Type::Primitive(ast::PrimitiveType::U32)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        _args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        generator.wasm_memory_size_codegen(expr)
    }
}

pub struct WasmMemoryGrowHandler;

/// `@wasm_memory_grow(delta)` -> i32: grow linear memory by `delta` 64 KiB
/// pages, returning the previous size in pages or -1 on failure. Lowers to
/// the `llvm.wasm.memory.grow` intrinsic; a compile error on native targets.
impl MacroHandler for WasmMemoryGrowHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        if args.len() != 1 {
            checker.error(
                "@wasm_memory_grow expects exactly one argument (page delta)",
                expr.span,
            );
            return Type::Unknown;
        }
        let ast::MacroArg::Expression(inner) = &args[0] else {
            checker.error(
                "@wasm_memory_grow expects exactly one argument (page delta)",
                expr.span,
            );
            return Type::Unknown;
        };
        checker.check_expr(inner, None)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let Some(ast::MacroArg::Expression(inner)) = args.first() else {
            return Err(CodegenError::with_span(
                "@wasm_memory_grow expects exactly one argument (page delta)",
                expr.span,
            ));
        };
        let delta = generator.emit_expression_value(inner)?;
        generator.wasm_memory_grow_codegen(expr, delta)
    }
}

impl MacroHandler for FileHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        if !args.is_empty() {
            checker.error(crate::diagnostics::messages::file_expects_zero(), expr.span);
        }
        Type::Primitive(ast::PrimitiveType::Str)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        _args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let file_path = crate::lexer::source_file(expr.span.file)
            .map(|f| f.path)
            .unwrap_or_else(|| "<unknown>".to_string());
        generator
            .intern_string_literal(&file_path)
            .map(|ptr| ptr.as_basic_value_enum())
    }
}

pub struct KernelModuleHandler;

/// `@kernel_module()` -> `str`: PTX text for all kernel entries compiled into
/// this module (empty string until NVPTX device emission populates it).
impl MacroHandler for KernelModuleHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        if !args.is_empty() {
            checker.error("@kernel_module expects no arguments", expr.span);
        }
        Type::Primitive(ast::PrimitiveType::Str)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        _expr: &ast::Expression,
        _args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        Ok(generator.kernel_ptx_placeholder_ptr())
    }
}

pub struct KernelEntryHandler;

/// `@kernel_entry(entry(args...))` -> `str`: type-checks the synthetic entry
/// call so specialization and monomorphization keep the entry alive, records
/// its mangled LLVM symbol on the generator, and yields that symbol as `str`
/// without executing the call.
impl MacroHandler for KernelEntryHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        if args.len() != 1 {
            checker.error("@kernel_entry expects one entry call expression", expr.span);
            return Type::Primitive(ast::PrimitiveType::Str);
        }
        let ast::MacroArg::Expression(inner) = &args[0] else {
            checker.error("@kernel_entry expects one entry call expression", expr.span);
            return Type::Primitive(ast::PrimitiveType::Str);
        };
        checker.validate_kernel_entry_call(expr.span, inner);
        Type::Primitive(ast::PrimitiveType::Str)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let Some(ast::MacroArg::Expression(inner)) = args.first() else {
            return Err(CodegenError::with_span(
                "@kernel_entry expects one entry call expression",
                expr.span,
            ));
        };
        let ast::ExpressionKind::Call {
            function,
            arguments,
        } = inner.kind.as_ref()
        else {
            return Err(CodegenError::with_span(
                "@kernel_entry argument must be a function call",
                inner.span,
            ));
        };
        let ast::ExpressionKind::Identifier(ident) = function.kind.as_ref() else {
            return Err(CodegenError::with_span(
                "@kernel_entry callee must be a named function",
                function.span,
            ));
        };
        let is_local = generator
            .variables
            .iter()
            .rev()
            .any(|scope| scope.contains_key(&ident.name));
        if is_local || generator.global_variables.contains_key(&ident.name) {
            return Err(CodegenError::with_span(
                format!(
                    "@kernel_entry callee '{}' must be a free function, not a variable",
                    ident.name
                ),
                function.span,
            ));
        }
        let symbol = generator.resolve_free_function_symbol(&ident.name, arguments)?;
        if generator.module.get_function(&symbol).is_none() {
            return Err(CodegenError::with_span(
                format!(
                    "@kernel_entry callee '{}' does not resolve to an emitted function",
                    ident.name
                ),
                function.span,
            ));
        }
        let mut args_struct_name: Option<String> = None;
        let mut elem_types: Vec<(String, inkwell::types::BasicTypeEnum<'ctx>)> = Vec::new();
        if ident.name.starts_with("__kernel_entry_")
            && let Some(first_arg) = arguments.first()
        {
            let ast_ty = first_arg.ty.get().or_else(|| {
                if let ast::ExpressionKind::Identifier(arg_id) = first_arg.kind.as_ref() {
                    generator
                        .variables
                        .iter()
                        .rev()
                        .find_map(|scope| scope.get(&arg_id.name).map(|v| v.ty.clone()))
                } else {
                    None
                }
            });
            if let Some(ast_ty) = ast_ty {
                let lowered = generator.lower_basic_type(&ast_ty)?;
                if let inkwell::types::BasicTypeEnum::StructType(st) = lowered
                    && let Some(name) = st.get_name().and_then(|c| c.to_str().ok())
                {
                    let args_name = name.to_string();
                    args_struct_name = Some(args_name.clone());

                    let Some(args_fields) = LlvmIrGenerator::owner_name_candidates_from_type(&ast_ty)
                        .into_iter()
                        .find_map(|cand| generator.struct_fields.get(&cand).cloned())
                        .or_else(|| generator.struct_fields.get(&args_name).cloned())
                    else {
                        return Err(CodegenError::with_span(
                            format!(
                                "@kernel_entry '{}' could not resolve fields for argument struct '{args_name}'",
                                ident.name
                            ),
                            first_arg.span,
                        ));
                    };

                    for (field_name, field_ty) in args_fields {
                        if !field_name.starts_with("__agk_in_")
                            && !field_name.starts_with("__agk_out_")
                        {
                            continue;
                        }
                        let _ = generator.lower_basic_type(&field_ty)?;
                        let view_data_ty =
                            LlvmIrGenerator::owner_name_candidates_from_type(&field_ty)
                                .into_iter()
                                .find_map(|cand| generator.struct_fields.get(&cand))
                                .and_then(|fields| {
                                    fields.iter().find(|(n, _)| n == "data").map(|(_, t)| t.clone())
                                });
                        let elem_ast_ty = match view_data_ty.as_ref().map(|t| t.kind.as_ref()) {
                            Some(ast::TypeKind::Pointer(ptr)) => Some((*ptr.inner).clone()),
                            _ => match field_ty.kind.as_ref() {
                                ast::TypeKind::Named(named) => named
                                    .generics
                                    .as_ref()
                                    .and_then(|gs| gs.first().cloned()),
                                _ => None,
                            },
                        };
                        let Some(elem_ast_ty) = elem_ast_ty else {
                            return Err(CodegenError::with_span(
                                format!(
                                    "@kernel_entry '{}' could not resolve element type for view field '{field_name}'",
                                    ident.name
                                ),
                                first_arg.span,
                            ));
                        };
                        let elem_ll_ty = generator.lower_basic_type(&elem_ast_ty)?;
                        elem_types.push((format!("{args_name}.{field_name}[]"), elem_ll_ty));
                    }
                }
            }
            if args_struct_name.is_none() {
                return Err(CodegenError::with_span(
                    format!(
                        "@kernel_entry '{}' could not resolve its concrete kernel argument struct",
                        ident.name
                    ),
                    first_arg.span,
                ));
            }
        }
        if !generator.kernel_entries.iter().any(|m| m.symbol == symbol) {
            generator.kernel_entries.push(
                crate::codegen::llvm_ir::KernelEntryMeta {
                    symbol: symbol.clone(),
                    args_struct_name,
                    elem_types,
                },
            );
        }
        generator
            .intern_string_literal(&symbol)
            .map(|ptr| ptr.as_basic_value_enum())
    }
}

pub struct LineHandler;

impl MacroHandler for LineHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        if !args.is_empty() {
            checker.error(crate::diagnostics::messages::line_expects_zero(), expr.span);
        }
        Type::Primitive(ast::PrimitiveType::U32)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        _args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let line = expr.span.start_line as u64;
        let u32_ty = generator.context.i32_type();
        Ok(u32_ty.const_int(line, false).as_basic_value_enum())
    }
}

pub struct ColumnHandler;

impl MacroHandler for ColumnHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        if !args.is_empty() {
            checker.error(crate::diagnostics::messages::column_expects_zero(), expr.span);
        }
        Type::Primitive(ast::PrimitiveType::U32)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        _args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let col = expr.span.start_col as u64;
        let u32_ty = generator.context.i32_type();
        Ok(u32_ty.const_int(col, false).as_basic_value_enum())
    }
}

pub struct DbgHandler;

impl MacroHandler for DbgHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        if args.len() != 1 {
            checker.error(crate::diagnostics::messages::dbg_expects_one(), expr.span);
            return Type::Unknown;
        }
        let ast::MacroArg::Expression(inner) = &args[0] else {
            checker.error(crate::diagnostics::messages::dbg_expects_one(), expr.span);
            return Type::Unknown;
        };
        checker.check_expr(inner, None)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        _name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if let Some(ast::MacroArg::Expression(inner)) = args.first() {
            generator.emit_expression_value(inner)
        } else {
            Err(CodegenError::with_span(
                crate::diagnostics::messages::dbg_expects_one(),
                expr.span,
            ))
        }
    }
}

// ---------------------------------------------------------------------------
// Format string parsing & @print macro family
// ---------------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq)]
pub(crate) enum FormatSegment {
    Literal(String),
    Placeholder,
}

/// Parse a format string into segments.
/// `{{` and `}}` produce literal braces; `{}` produces Placeholder.
pub(crate) fn parse_format(fmt: &str) -> Vec<FormatSegment> {
    let mut segments = Vec::new();
    let mut chars = fmt.chars().peekable();
    let mut literal = String::new();

    while let Some(ch) = chars.next() {
        if ch == '{' {
            if chars.peek() == Some(&'{') {
                // Escaped brace: {{
                chars.next();
                literal.push('{');
            } else if chars.peek() == Some(&'}') {
                // Placeholder: {}
                chars.next();
                if !literal.is_empty() {
                    segments.push(FormatSegment::Literal(std::mem::take(&mut literal)));
                }
                segments.push(FormatSegment::Placeholder);
            } else {
                literal.push(ch);
            }
        } else if ch == '}' {
            if chars.peek() == Some(&'}') {
                // Escaped brace: }}
                chars.next();
                literal.push('}');
            } else {
                literal.push(ch);
            }
        } else {
            literal.push(ch);
        }
    }

    if !literal.is_empty() {
        segments.push(FormatSegment::Literal(literal));
    }

    segments
}

/// Handler for @print, @println, @eprint, @eprintln, @fprint, @sprint
pub(crate) struct PrintHandler;

impl MacroHandler for PrintHandler {
    fn type_check(
        &self,
        checker: &mut TypeChecker,
        name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> Type {
        checker.print_typeck(name, expr, args)
    }

    fn codegen<'ctx>(
        &self,
        generator: &mut LlvmIrGenerator<'ctx>,
        name: &str,
        expr: &ast::Expression,
        args: &[ast::MacroArg],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        generator.print_codegen(name, expr, args)
    }
}

pub fn handle_typeck(
    name: &str,
    checker: &mut TypeChecker,
    expr: &ast::Expression,
    args: &[ast::MacroArg],
) -> Option<Type> {
    let registry = MacroRegistry::new();
    registry.type_check(name, checker, expr, args)
}

pub fn handle_codegen<'ctx>(
    name: &str,
    generator: &mut LlvmIrGenerator<'ctx>,
    expr: &ast::Expression,
    args: &[ast::MacroArg],
) -> Option<CodegenResult<BasicValueEnum<'ctx>>> {
    let registry = MacroRegistry::new();
    registry.codegen(name, generator, expr, args)
}
