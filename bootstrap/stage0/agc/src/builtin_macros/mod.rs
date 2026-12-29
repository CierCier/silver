//! The builtin `@name(…)` macros: how each one type-checks and lowers.

use crate::codegen::llvm_ir::LlvmIrGenerator;
use crate::codegen::{CodegenError, CodegenResult};
use crate::diagnostics::messages;
use crate::parser::ast;
use crate::semantic::typeck::TypeChecker;
use crate::types::Type;
use inkwell::values::{BasicValue, BasicValueEnum};

/// The type of the builtin call `@name(args)`, or `None` if there is no such
/// builtin.
pub fn handle_typeck(
    name: &str,
    checker: &mut TypeChecker,
    expr: &ast::Expression,
    args: &[ast::MacroArg],
) -> Option<Type> {
    // Builtins that take nothing differ only in result type and message.
    let mut no_args = |ty, message: &str| {
        if !args.is_empty() {
            checker.error(message, expr.span);
        }
        Type::Primitive(ty)
    };
    Some(match name {
        "file" => no_args(ast::PrimitiveType::Str, messages::FILE_EXPECTS_ZERO),
        "line" => no_args(ast::PrimitiveType::U32, messages::LINE_EXPECTS_ZERO),
        "column" => no_args(ast::PrimitiveType::U32, messages::COLUMN_EXPECTS_ZERO),
        "call_main" => no_args(ast::PrimitiveType::I32, "@call_main expects no arguments"),
        "kernel_module" => {
            if expr.span.file != 0 {
                checker.error(
                    messages::const_generics::kernel_internal_macro("kernel_module"),
                    expr.span,
                );
            } else if !args.is_empty() {
                checker.error("@kernel_module expects no arguments", expr.span);
            }
            Type::Primitive(ast::PrimitiveType::Str)
        }
        "wasm_memory_size" => no_args(
            ast::PrimitiveType::U32,
            "@wasm_memory_size expects no arguments",
        ),
        "size" => checker.size_typeck(expr, args),
        "align" => checker.align_typeck(expr, args),
        "hash" => checker.hash_typeck(expr, args),
        "json" => checker.json_typeck(expr, args),
        "from_json" => checker.json_from_typeck(expr, args),
        "print" | "println" | "eprint" | "eprintln" | "fprint" | "sprint" | "format" => {
            checker.print_typeck(name, expr, args)
        }
        "memcpy" => checker.memcpy_typeck(expr, args),
        "memset" => checker.memset_typeck(expr, args),
        "memmove" => checker.memmove_typeck(expr, args),
        "drop_in_place" => checker.drop_in_place_typeck(expr, args),
        "wasm_memory_grow" => match args {
            [ast::MacroArg::Expression(delta)] => checker.check_expr(delta, None),
            _ => {
                checker.error(
                    "@wasm_memory_grow expects exactly one argument (page delta)",
                    expr.span,
                );
                Type::Unknown
            }
        },
        "dbg" => match args {
            [ast::MacroArg::Expression(value)] => checker.check_expr(value, None),
            _ => {
                checker.error(messages::DBG_EXPECTS_ONE, expr.span);
                Type::Unknown
            }
        },
        // The entry call is checked so that specialization and
        // monomorphization keep it alive; it is never executed.
        "kernel_entry" => {
            if expr.span.file != 0 {
                checker.error(messages::const_generics::kernel_internal_macro("kernel_entry"), expr.span);
            } else {
                match args {
                    [ast::MacroArg::Expression(call)] => {
                        checker.validate_kernel_entry_call(expr.span, call);
                    }
                    _ => checker.error("@kernel_entry expects one entry call expression", expr.span),
                }
            }
            Type::Primitive(ast::PrimitiveType::Str)
        }
        _ => return None,
    })
}

/// Lowers the builtin call `@name(args)`, or `None` if there is no such builtin.
pub fn handle_codegen<'ctx>(
    name: &str,
    generator: &mut LlvmIrGenerator<'ctx>,
    expr: &ast::Expression,
    args: &[ast::MacroArg],
) -> Option<CodegenResult<BasicValueEnum<'ctx>>> {
    let u32_constant = |generator: &LlvmIrGenerator<'ctx>, value: usize| {
        Ok(generator
            .context
            .i32_type()
            .const_int(value as u64, false)
            .as_basic_value_enum())
    };
    Some(match name {
        "size" => generator.size_codegen(expr, args),
        "align" => generator.align_codegen(expr, args),
        "hash" => generator.hash_codegen(expr, args),
        "json" => generator.json_codegen(expr, args),
        "from_json" => generator.json_from_codegen(expr, args),
        "print" | "println" | "eprint" | "eprintln" | "fprint" | "sprint" | "format" => {
            generator.print_codegen(name, expr, args)
        }
        "memcpy" | "memset" | "memmove" => generator.memory_codegen(name, expr, args),
        "drop_in_place" => generator.drop_in_place_codegen(expr, args),
        // Wasm reaches `main` here, having no `_start` trampoline that ignores
        // its signature.
        "call_main" => generator.call_main_codegen(expr),
        // `llvm.wasm.memory.size` / `.grow` in 64 KiB pages; errors on native targets.
        "wasm_memory_size" => generator.wasm_memory_size_codegen(expr),
        "wasm_memory_grow" => match args.first() {
            Some(ast::MacroArg::Expression(delta)) => generator
                .emit_expression_value(delta)
                .and_then(|delta| generator.wasm_memory_grow_codegen(expr, delta)),
            _ => Err(CodegenError::with_span(
                "@wasm_memory_grow expects exactly one argument (page delta)",
                expr.span,
            )),
        },
        "file" => {
            let path = crate::lexer::source_file(expr.span.file)
                .map_or_else(|| "<unknown>".to_string(), |file| file.path);
            generator
                .intern_string_literal(&path)
                .map(|ptr| ptr.as_basic_value_enum())
        }
        "line" => u32_constant(generator, expr.span.start_line as usize),
        "column" => u32_constant(generator, expr.span.start_col as usize),
        "dbg" => match args.first() {
            Some(ast::MacroArg::Expression(value)) => generator.emit_expression_value(value),
            _ => Err(CodegenError::with_span(
                messages::DBG_EXPECTS_ONE,
                expr.span,
            )),
        },
        // PTX text of every kernel entry in the module, filled in after device
        // emission.
        "kernel_module" => Ok(generator.kernel_ptx_placeholder_ptr()),
        "kernel_entry" => generator.kernel_entry_codegen(expr, args),
        _ => return None,
    })
}

impl<'ctx> LlvmIrGenerator<'ctx> {
    /// `@kernel_entry(entry(args...))`: records the entry's symbol for device
    /// codegen and yields it as a `str`.
    fn kernel_entry_codegen(
        &mut self,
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
        let is_local = self
            .variables
            .iter()
            .rev()
            .any(|scope| scope.contains_key(&ident.name));
        if is_local || self.global_variables.contains_key(&ident.name) {
            return Err(CodegenError::with_span(
                format!(
                    "@kernel_entry callee '{}' must be a free function, not a variable",
                    ident.name
                ),
                function.span,
            ));
        }
        let symbol = self.resolve_free_function_symbol(&ident.name, arguments, ident.span)?;
        if self.module.get_function(&symbol).is_none() {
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
                    self.variables
                        .iter()
                        .rev()
                        .find_map(|scope| scope.get(&arg_id.name).map(|v| v.ty.clone()))
                } else {
                    None
                }
            });
            if let Some(ast_ty) = ast_ty {
                let lowered = self.lower_basic_type(&ast_ty)?;
                if let inkwell::types::BasicTypeEnum::StructType(st) = lowered
                    && let Some(name) = st.get_name().and_then(|c| c.to_str().ok())
                {
                    let args_name = name.to_string();
                    args_struct_name = Some(args_name.clone());

                    let Some(args_fields) = Self::owner_name_candidates_from_type(&ast_ty)
                        .into_iter()
                        .find_map(|cand| self.struct_fields.get(&cand).cloned())
                        .or_else(|| self.struct_fields.get(&args_name).cloned())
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
                            && !field_name.starts_with("__agk_acc_")
                        {
                            continue;
                        }
                        let _ = self.lower_basic_type(&field_ty)?;
                        let view_data_ty = Self::owner_name_candidates_from_type(&field_ty)
                            .into_iter()
                            .find_map(|cand| self.struct_fields.get(&cand))
                            .and_then(|fields| {
                                fields
                                    .iter()
                                    .find(|(n, _)| n == "data")
                                    .map(|(_, t)| t.clone())
                            });
                        let elem_ast_ty = match view_data_ty.as_ref().map(|t| t.kind.as_ref()) {
                            Some(ast::TypeKind::Pointer(ptr)) => Some((*ptr.inner).clone()),
                            _ => match field_ty.kind.as_ref() {
                                ast::TypeKind::Named(named) => {
                                    named.generics.as_ref().and_then(|gs| gs.first().cloned())
                                }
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
                        let elem_ll_ty = self.lower_basic_type(&elem_ast_ty)?;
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
        if !self.kernel_entries.iter().any(|m| m.symbol == symbol) {
            self.kernel_entries
                .push(crate::codegen::llvm_ir::KernelEntryMeta {
                    symbol: symbol.clone(),
                    args_struct_name,
                    elem_types,
                });
        }
        self.intern_string_literal(&symbol)
            .map(|ptr| ptr.as_basic_value_enum())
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
