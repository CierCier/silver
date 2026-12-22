use rustc_hash::FxHashMap as HashMap;

use inkwell::AddressSpace;
use inkwell::FloatPredicate;
use inkwell::IntPredicate;
use inkwell::module::Linkage;
use inkwell::targets::TargetData;
use inkwell::types::{AnyType, BasicType, BasicTypeEnum};
use inkwell::values::{BasicValueEnum, FunctionValue, PointerValue};

use crate::codegen::SilverGenerator;
use crate::codegen::llvm_ir::LlvmIrGenerator;
use crate::codegen::llvm_ir::{FnSourceInfo, VarInfo};
use crate::codegen::llvm_ir::function_abi::PassMode;
use crate::codegen::{CodegenError, CodegenResult};
use crate::lexer::Span;
use crate::parser::ast;
use crate::types::Type;

/// A range over this type compares its bounds unsigned.
fn range_is_unsigned(ty: &ast::Type) -> bool {
    matches!(
        ty.kind.as_ref(),
        ast::TypeKind::Primitive(
            ast::PrimitiveType::U8
                | ast::PrimitiveType::U16
                | ast::PrimitiveType::U32
                | ast::PrimitiveType::U64
                | ast::PrimitiveType::U128
                | ast::PrimitiveType::Char
        )
    )
}

/// An integer AST type whose width is the width of an emitted literal.
/// Used when a range bound has no recorded integer type, so the loop
/// slot and later loads still agree.
fn emitted_integer_type(value: BasicValueEnum<'_>, span: Span) -> Option<ast::Type> {
    let BasicTypeEnum::IntType(int_ty) = value.get_type() else {
        return None;
    };
    let primitive = match int_ty.get_bit_width() {
        8 => ast::PrimitiveType::I8,
        16 => ast::PrimitiveType::I16,
        32 => ast::PrimitiveType::I32,
        64 => ast::PrimitiveType::I64,
        128 => ast::PrimitiveType::I128,
        _ => return None,
    };
    Some(ast::Type {
        kind: Box::new(ast::TypeKind::Primitive(primitive)),
        span,
    })
}

impl<'ctx> LlvmIrGenerator<'ctx> {
    #[expect(
        clippy::too_many_arguments,
        reason = "codegen context threading; a config struct would hide more than it clarifies"
    )]
    pub(crate) fn emit_function_body(
        &mut self,
        function: FunctionValue<'ctx>,
        parameters: &[ast::Parameter],
        return_type: Option<&ast::Type>,
        body: &ast::Block,
        fn_name: &str,
        fn_span: &Span,
        skip_first_param_drop: bool,
    ) -> CodegenResult<()> {
        if function.count_basic_blocks() > 0 {
            return Ok(());
        }
        self.ownership.ensure_function(parameters, return_type, body).map_err(CodegenError::new)?;

        // Keep a frame pointer in every function so the runtime backtrace
        // walker can follow the rbp chain at any opt level.
        let frame_ptr_attr = self.context.create_string_attribute("frame-pointer", "all");
        function.add_attribute(inkwell::attributes::AttributeLoc::Function, frame_ptr_attr);

        // Record source info for the runtime backtrace table. The lexer's
        // source registry holds every file's path; spans carry the line.
        let src_line = fn_span.start_line.max(1);
        let (src_file, trap_source) = crate::lexer::source_file(fn_span.file)
            .map(|sf| {
                let path = std::path::Path::new(&sf.path);
                let basename = path
                    .file_name()
                    .and_then(|n| n.to_str())
                    .unwrap_or("unknown.ag")
                    .to_string();
                let trap_source = super::nvptx::DEVICE_TRAPS
                    .iter()
                    .map(|trap| trap.source)
                    .find(|source| path.ends_with(source));
                (basename, trap_source)
            })
            .unwrap_or_else(|| ("unknown.ag".to_string(), None));

        let nested_emission = self.debug_nested;
        let ret_di = if nested_emission {
            None
        } else {
            return_type.and_then(|rt| self.debug_type_for(rt))
        };
        if let Some(debug) = &mut self.debug {
            let (line, _col, _, _) = debug.span_to_line_col(fn_span);
            let file = debug.file_for(fn_span);
            let subroutine_type = debug.create_subroutine_type(file, ret_di, &[]);
            if nested_emission {
                // Lazily-emitted generic instances: no subprogram / debug
                // records (their scopes would dangle under LLVM 22's
                // DbgRecord DIE construction).
                debug.current_subprogram = None;
            } else {
                let subprogram = debug.create_function(
                    fn_name,
                    fn_name,
                    file,
                    line,
                    subroutine_type,
                    false,
                    true,
                    line,
                );
                function.set_subprogram(subprogram);
                debug.current_subprogram = Some(subprogram);
            }
        }

        let entry = self.context.append_basic_block(function, "entry");
        self.builder.position_at_end(entry);

        self.set_debug_location(fn_span);

        let saved_return_type = self.current_return_type.clone();
        let saved_owner_function = self.owner_function.replace(crate::semantic::init_plan::FunctionId::for_body(parameters, return_type, body));
        self.current_fn = Some(function);
        self.current_return_type = return_type.cloned();
        self.push_scope();

        let param_ast_types: Vec<ast::Type> = parameters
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
            .collect();
        let param_types = param_ast_types
            .iter()
            .map(|ty| self.lower_basic_type(ty))
            .collect::<CodegenResult<Vec<_>>>()?;
        let target_data = self.target_data();
        let param_sizes = param_types.iter().map(|ty| target_data.get_abi_size(ty)).collect();
        self.fn_source_info.insert(
            fn_name.to_string(),
            FnSourceInfo {
                file: src_file,
                trap_source,
                line: src_line,
                param_sizes,
            },
        );
        let returns_in_memory = self
            .lower_result_type(return_type)?
            .is_some_and(|ty| PassMode::of(ty).returns_in_memory());
        let param_values = self.internal_params(function, &param_types, returns_in_memory)?;
        for (index, ((param, param_ast_ty), (&param_type, param_value))) in parameters
            .iter()
            .zip(&param_ast_types)
            .zip(param_types.iter().zip(param_values))
            .enumerate()
        {
            let alloca = self.create_entry_alloca(function, &param.name.name, param_type)?;
            self.store_operand(alloca, param_type, param_value).map_err(|e| {
                CodegenError::with_span(
                    format!("failed to store parameter `{}`: {e}", param.name.name),
                    param.span,
                )
            })?;
            if let Some(scope) = self.variables.last_mut() {
                scope.insert(
                    param.name.name.clone(),
                    VarInfo {
                        ptr: alloca,
                        ty: param_ast_ty.clone(),
                        is_mutable: param.is_mutable,
                        is_volatile: false,
                        drop_flag: None,
                        field_flags: Vec::new(),
                    },
                );
            }
            self.emit_debug_variable(
                &param.name.name,
                param_ast_ty,
                &param.name.span,
                alloca,
                Some(index as u32 + 1),
            )?;
        }

        // Set up drop flags and defers for parameters that implement Drop.
        for (param_index, param) in parameters.iter().enumerate() {
            // Cast receivers are borrowed views, not owned values: the caller
            // retains ownership, so the cast's by-value `self` copy must NOT
            // run the destructor on exit (it would free the caller's buffer
            // and dangle any view the cast returned).
            if skip_first_param_drop && param_index == 0 {
                continue;
            }
            // Skip pointer/reference types: the caller owns the pointee,
            // so we must NOT call the pointee's drop on function exit.
            // Also skip variadic slice params: the slice is a view of stack elements.
            if param.is_variadic
                || matches!(
                    param.param_type.kind.as_ref(),
                    ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_)
                )
            {
                continue;
            }
            let ty_for_drop = param.param_type.clone();
            let alloca = self
                .variables
                .last()
                .and_then(|scope| scope.get(&param.name.name))
                .map(|vi| vi.ptr)
                .ok_or_else(|| {
                    CodegenError::new(format!(
                        "parameter alloca for `{}` not found",
                        param.name.name
                    ))
                })?;
            if self.register_owner_state(&param.name, &ty_for_drop, alloca, true)? {
                continue;
            }
            self.register_drop_flag(&param.name.name, &ty_for_drop, alloca)?;
            // A by-value param is initialized with the caller's value: its
            // fields hold live resources, so mark them live for the cascade.
            if let Some(var) = self.lookup_variable(&param.name.name) {
                for (_, flag) in var.field_flags {
                    self.builder
                        .build_store(flag, self.context.bool_type().const_int(1, false))
                        .map_err(|e| {
                            CodegenError::with_span(
                                format!("failed to mark param fields: {e}"),
                                param.name.span,
                            )
                        })?;
                }
            }
        }

        self.generate_block(body)?;
        // Fire any remaining defers (e.g. parameter destructors that were
        // registered in the function scope but not in the body scope).
        // This must happen before the terminator check so that the block
        // created by emit_defers is properly terminated.
        if !self
            .builder
            .get_insert_block()
            .and_then(|bb| bb.get_terminator())
            .is_some()
        {
            self.emit_defers(self.defers.len())?;
        }

        let needs_terminator = self
            .builder
            .get_insert_block()
            .and_then(|bb| bb.get_terminator())
            .is_none();
        if needs_terminator {
            if return_type.is_some_and(|ret| !Self::is_void_primitive(ret)) {
                return Err(CodegenError::with_span(
                    format!("function `{fn_name}` may exit without returning a value"),
                    *fn_span,
                ));
            }
            self.builder
                .build_return(None)
                .map_err(|e| CodegenError::new(format!("failed to emit return: {e}")))?;
        }

        self.pop_scope();
        self.current_fn = None;
        self.current_return_type = saved_return_type;
        self.owner_function = saved_owner_function;
        self.static_local_counter = 0;
        if let Some(debug) = &mut self.debug {
            debug.current_subprogram = None;
        }
        Ok(())
    }

    pub(crate) fn emit_if_statement(
        &mut self,
        condition: &ast::Expression,
        then_branch: &ast::Block,
        else_branch: Option<&ast::Block>,
        _span: &Span,
    ) -> CodegenResult<()> {
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for if statement"))?;

        let then_bb = self.context.append_basic_block(function, "if.then");
        let else_bb = self.context.append_basic_block(function, "if.else");
        let cont_bb = self.context.append_basic_block(function, "if.cont");

        let cond_value = self.emit_expression_value(condition)?;
        let cond_bool = self.emit_as_bool(&cond_value, &condition.span)?;
        self.builder
            .build_conditional_branch(cond_bool, then_bb, else_bb)
            .map_err(|e| CodegenError::new(format!("failed to branch for if: {e}")))?;

        self.builder.position_at_end(then_bb);
        self.generate_block(then_branch)?;
        let then_terminated = self
            .builder
            .get_insert_block()
            .and_then(|bb| bb.get_terminator())
            .is_some();
        if !then_terminated {
            self.builder
                .build_unconditional_branch(cont_bb)
                .map_err(|e| CodegenError::new(format!("failed to branch from then: {e}")))?;
        }

        self.builder.position_at_end(else_bb);
        if let Some(else_block) = else_branch {
            self.generate_block(else_block)?;
        }
        let else_terminated = self
            .builder
            .get_insert_block()
            .and_then(|bb| bb.get_terminator())
            .is_some();
        if !else_terminated {
            self.builder
                .build_unconditional_branch(cont_bb)
                .map_err(|e| CodegenError::new(format!("failed to branch from else: {e}")))?;
        }
        // When both branches are terminated (e.g., both contain `return`),
        // `cont_bb` is unreachable.  Insert an `unreachable` terminator so
        // the parent's terminator check sees a terminated block.
        self.builder.position_at_end(cont_bb);
        if then_terminated && else_terminated {
            self.builder
                .build_unreachable()
                .map_err(|e| CodegenError::new(format!("failed to emit unreachable: {e}")))?;
        }
        Ok(())
    }

    /// Evaluates a loop condition in a temporary scope of its own. A
    /// call-result temporary built by the condition, such as the one behind
    /// `peek(&mk(i))`, drops before the branch, so each iteration drops its
    /// own temporary instead of the enclosing block dropping only the last.
    fn emit_loop_condition(
        &mut self,
        condition: &ast::Expression,
    ) -> CodegenResult<inkwell::values::IntValue<'ctx>> {
        self.push_scope();
        let cond_bool = self
            .emit_expression_value(condition)
            .and_then(|value| self.emit_as_bool(&value, &condition.span))
            .and_then(|cond_bool| self.end_temporary_scope().map(|()| cond_bool));
        self.pop_scope();
        cond_bool
    }

    /// Runs the drops of the innermost scope where control falls through.
    fn end_temporary_scope(&mut self) -> CodegenResult<()> {
        let terminated = self
            .builder
            .get_insert_block()
            .and_then(|bb| bb.get_terminator())
            .is_some();
        if terminated { Ok(()) } else { self.emit_defers(1) }
    }

    pub(crate) fn emit_while_statement(
        &mut self,
        condition: &ast::Expression,
        body: &ast::Block,
    ) -> CodegenResult<()> {
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for while statement"))?;

        let cond_bb = self.context.append_basic_block(function, "while.cond");
        let body_bb = self.context.append_basic_block(function, "while.body");
        let end_bb = self.context.append_basic_block(function, "while.end");

        self.builder
            .build_unconditional_branch(cond_bb)
            .map_err(|e| CodegenError::new(format!("failed to enter while condition: {e}")))?;

        self.builder.position_at_end(cond_bb);
        let cond_bool = self.emit_loop_condition(condition)?;
        self.builder
            .build_conditional_branch(cond_bool, body_bb, end_bb)
            .map_err(|e| CodegenError::new(format!("failed while condition branch: {e}")))?;

        self.loop_stack.push((end_bb, cond_bb));
        self.loop_defers_base.push(self.defers.len());
        self.builder.position_at_end(body_bb);
        self.generate_block(body)?;
        self.loop_defers_base.pop();
        let body_terminated = self
            .builder
            .get_insert_block()
            .and_then(|bb| bb.get_terminator())
            .is_some();
        if !body_terminated {
            self.builder
                .build_unconditional_branch(cond_bb)
                .map_err(|e| CodegenError::new(format!("failed to loop while body: {e}")))?;
        }
        self.loop_stack.pop();

        self.builder.position_at_end(end_bb);
        Ok(())
    }

    pub(crate) fn emit_for_statement(
        &mut self,
        init: &ast::LetStatement,
        condition: &ast::Expression,
        increment: &ast::Expression,
        body: &ast::Block,
        span: &Span,
    ) -> CodegenResult<()> {
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for for statement"))?;

        self.push_scope();

        self.emit_let_statement(init, span)?;

        let cond_bb = self.context.append_basic_block(function, "for.cond");
        let body_bb = self.context.append_basic_block(function, "for.body");
        let incr_bb = self.context.append_basic_block(function, "for.incr");
        let end_bb = self.context.append_basic_block(function, "for.end");

        self.builder
            .build_unconditional_branch(cond_bb)
            .map_err(|e| CodegenError::new(format!("failed to enter for condition: {e}")))?;

        self.builder.position_at_end(cond_bb);
        let cond_bool = self.emit_loop_condition(condition)?;
        self.builder
            .build_conditional_branch(cond_bool, body_bb, end_bb)
            .map_err(|e| CodegenError::new(format!("failed for condition branch: {e}")))?;

        self.loop_stack.push((end_bb, incr_bb));
        self.loop_defers_base.push(self.defers.len());
        self.builder.position_at_end(body_bb);
        self.generate_block(body)?;
        self.loop_defers_base.pop();
        let body_terminated = self
            .builder
            .get_insert_block()
            .and_then(|bb| bb.get_terminator())
            .is_some();
        if !body_terminated {
            self.builder
                .build_unconditional_branch(incr_bb)
                .map_err(|e| CodegenError::new(format!("failed to advance for loop: {e}")))?;
        }

        self.builder.position_at_end(incr_bb);
        self.push_scope();
        // The increment's temporaries drop each iteration, like the condition's.
        let increment_emitted = self
            .emit_expression_value(increment)
            .and_then(|_| self.end_temporary_scope());
        self.pop_scope();
        increment_emitted?;
        let incr_terminated = self
            .builder
            .get_insert_block()
            .and_then(|bb| bb.get_terminator())
            .is_some();
        if !incr_terminated {
            self.builder
                .build_unconditional_branch(cond_bb)
                .map_err(|e| CodegenError::new(format!("failed to close for loop: {e}")))?;
        }
        self.loop_stack.pop();

        self.builder.position_at_end(end_bb);
        self.pop_scope();
        Ok(())
    }

    #[expect(
        clippy::too_many_arguments,
        reason = "codegen context threading; a config struct would hide more than it clarifies"
    )]
    pub(crate) fn emit_for_in_statement(
        &mut self,
        binding: &ast::Identifier,
        is_mutable: bool,
        iterable: &ast::Expression,
        body: &ast::Block,
        _item_type: Option<&ast::Type>,
        iterator_type: Option<&ast::Type>,
        mode: ast::IterAccessMode,
        span: &Span,
    ) -> CodegenResult<()> {
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for for-in statement"))?;

        match iterable.kind.as_ref() {
            ast::ExpressionKind::Binary {
                left,
                operator: ast::BinaryOperator::Range,
                right,
            } => {
                self.push_scope();
                let start_val = self.emit_expression_value(left)?;
                let end_val = self.emit_expression_value(right)?;
                // The shape walk types every integer literal as `i32`. The
                // checker types a range by the bounds' natural width, and
                // the slot, the end bound, and loads of the loop variable
                // all use that type. `for n in 4294967296..4294967297` is
                // an `i64` slot that used to be read back as `i32`.
                let ast_ty = self
                    .recorded_integer_type(iterable)
                    .or_else(|| self.recorded_integer_type(left))
                    .or_else(|| emitted_integer_type(start_val, left.span))
                    .ok_or_else(|| {
                        CodegenError::with_span(
                            "internal compiler error: no resolved integer type for this range",
                            *span,
                        )
                    })?;
                let start_val =
                    self.cast_expr_to_ast_type(start_val, Some(left), &ast_ty, &left.span)?;
                let end_val =
                    self.cast_expr_to_ast_type(end_val, Some(right), &ast_ty, &right.span)?;

                let llvm_ty = start_val.get_type();
                let i_ptr = self.create_entry_alloca(function, &binding.name, llvm_ty)?;
                self.builder
                    .build_store(i_ptr, start_val)
                    .map_err(|e| CodegenError::new(format!("failed to init loop var: {e}")))?;
                if let Some(scope) = self.variables.last_mut() {
                    scope.insert(
                        binding.name.clone(),
                        VarInfo {
                            ptr: i_ptr,
                            ty: ast_ty.clone(),
                            is_mutable,
                            is_volatile: false,
                            drop_flag: None,
                            field_flags: Vec::new(),
                        },
                    );
                }
                self.emit_debug_variable(&binding.name, &ast_ty, span, i_ptr, None)?;

                let cond_bb = self.context.append_basic_block(function, "forin.cond");
                let body_bb = self.context.append_basic_block(function, "forin.body");
                let incr_bb = self.context.append_basic_block(function, "forin.incr");
                let end_bb = self.context.append_basic_block(function, "forin.end");

                self.builder
                    .build_unconditional_branch(cond_bb)
                    .map_err(|e| CodegenError::new(format!("failed to enter for-in cond: {e}")))?;

                self.builder.position_at_end(cond_bb);
                let i_val_raw = self
                    .builder
                    .build_load(llvm_ty, i_ptr, &binding.name)
                    .map_err(|e| CodegenError::new(format!("failed to load loop var: {e}")))?;
                let unsigned_range = range_is_unsigned(&ast_ty);
                let (i_val, end_val) = match (i_val_raw, end_val) {
                    (BasicValueEnum::IntValue(iv), BasicValueEnum::IntValue(ev)) => {
                        let iv_ty = iv.get_type();
                        let ev_ty = ev.get_type();
                        let iv_width = iv_ty.get_bit_width();
                        let ev_width = ev_ty.get_bit_width();
                        let ev = if iv_width > ev_width {
                            let extended = if unsigned_range {
                                self.builder.build_int_z_extend(ev, iv_ty, "forin.end.cast")
                            } else {
                                self.builder.build_int_s_extend(ev, iv_ty, "forin.end.cast")
                            };
                            extended.map_err(|e| {
                                CodegenError::new(format!("failed to extend end bound: {e}"))
                            })?
                        } else if iv_width < ev_width {
                            self.builder
                                .build_int_truncate(ev, iv_ty, "forin.end.cast")
                                .map_err(|e| {
                                    CodegenError::new(format!("failed to truncate end bound: {e}"))
                                })?
                        } else {
                            ev
                        };
                        (iv, ev)
                    }
                    _ => return Err(CodegenError::new("for-in range loop requires integer type")),
                };
                // The bounds now have the checker's width. An unsigned range
                // compared with a signed `slt` reads `200u8` as `-56`, so
                // `200..100` runs instead of being empty.
                let predicate = if unsigned_range {
                    inkwell::IntPredicate::ULT
                } else {
                    inkwell::IntPredicate::SLT
                };
                let is_slt = self
                    .builder
                    .build_int_compare(predicate, i_val, end_val, "forin.cmp")
                    .map_err(|e| CodegenError::new(format!("failed for-in cmp: {e}")))?;
                self.builder
                    .build_conditional_branch(is_slt, body_bb, end_bb)
                    .map_err(|e| CodegenError::new(format!("failed for-in branch: {e}")))?;

                self.loop_stack.push((end_bb, incr_bb));
                self.loop_defers_base.push(self.defers.len());
                self.builder.position_at_end(body_bb);
                self.generate_block(body)?;
                self.loop_defers_base.pop();

                let body_terminated = self
                    .builder
                    .get_insert_block()
                    .and_then(|bb| bb.get_terminator())
                    .is_some();
                if !body_terminated {
                    self.builder
                        .build_unconditional_branch(incr_bb)
                        .map_err(|e| CodegenError::new(format!("failed to advance for-in: {e}")))?;
                }
                self.builder.position_at_end(incr_bb);

                let i_val2_raw = self
                    .builder
                    .build_load(llvm_ty, i_ptr, &binding.name)
                    .map_err(|e| CodegenError::new(format!("failed to load loop var: {e}")))?;
                let i_val2 = match i_val2_raw {
                    BasicValueEnum::IntValue(iv) => iv,
                    _ => return Err(CodegenError::new("for-in range loop requires integer type")),
                };
                let one = i_val2.get_type().const_int(1, false);
                let next = self
                    .builder
                    .build_int_add(i_val2, one, "forin.incr")
                    .map_err(|e| CodegenError::new(format!("failed for-in incr: {e}")))?;
                self.builder
                    .build_store(i_ptr, next)
                    .map_err(|e| CodegenError::new(format!("failed to store incr: {e}")))?;

                self.builder
                    .build_unconditional_branch(cond_bb)
                    .map_err(|e| CodegenError::new(format!("failed to loop for-in: {e}")))?;
                self.loop_stack.pop();

                self.builder.position_at_end(end_bb);
                self.emit_defers(1)?;
                self.pop_scope();
                Ok(())
            }
            _ => {
                self.push_scope();

                let dummy_span = Span::default();
                let iter_name = "__forin_iter";
                let next_name = "__forin_next";

                let method_name = match mode {
                    ast::IterAccessMode::ByValue => "into_iter",
                    ast::IterAccessMode::ByPtr => "into_iter_ptr",
                    ast::IterAccessMode::ByConstPtr => "into_iter_const_ptr",
                };
                let into_iter_ident = ast::Identifier {
                    name: method_name.to_string(),
                    span: dummy_span,
                };
                let iterable_ast_ty = self.require_expr_type(iterable)?;
                let lends_view = Type::from_ast(&iterable_ast_ty).sequence_element().is_some();
                let iterator_val = if lends_view {
                    // An array or tuple lends a `Slice` view of itself to
                    // `into_iter`: it is neither copied nor consumed.
                    self.emit_method_call_expression(iterable, &into_iter_ident, &[], false, span)?
                } else {
                    self.emit_consuming_into_iter(
                        function,
                        iterable,
                        iterable_ast_ty,
                        mode,
                        &into_iter_ident,
                        span,
                    )?
                }
                .ok_or_else(|| CodegenError::new("into_iter() must not return void"))?;

                let iter_llvm_ty = iterator_val.get_type();

                // The iterator type must come from type checking. Guessing it
                // from the LLVM value is unsound: every `SliceIter<T>` lowers to
                // the same struct, so a `SliceIter<u8>` would be read as
                // `SliceIter<i64>` (#172).
                let Some(iter_ast_ty) = iterator_type.cloned() else {
                    return Err(CodegenError::with_span(
                        "internal compiler error: this for-in loop reached code generation \
                         without the iterator type resolved by type checking, so its element \
                         type is unknown; the pass that copies resolved iterator types onto \
                         the AST (`populate_for_in_iterator_types`) did not visit it",
                        *span,
                    ));
                };
                let iter_ptr = self.create_entry_alloca(function, iter_name, iter_llvm_ty)?;
                self.store_value(iter_ptr, iterator_val)
                    .map_err(|e| CodegenError::new(format!("failed to store iterator: {e}")))?;
                if let Some(scope) = self.variables.last_mut() {
                    scope.insert(
                        iter_name.to_string(),
                        VarInfo {
                            ptr: iter_ptr,
                            ty: iter_ast_ty.clone(),
                            is_mutable: true,
                            is_volatile: false,
                            drop_flag: None,
                            field_flags: Vec::new(),
                        },
                    );
                }
                // The iterator owns the container's buffers; register its
                // destructor so the loop-end scope exit frees them (no-op for
                // iterator types without a Drop impl).
                self.register_drop_flag(iter_name, &iter_ast_ty, iter_ptr)?;

                let next_ident = ast::Identifier {
                    name: "next".to_string(),
                    span: dummy_span,
                };
                let iter_expr = ast::Expression {
                    kind: Box::new(ast::ExpressionKind::Identifier(ast::Identifier {
                        name: iter_name.to_string(),
                        span: dummy_span,
                    })),
                    span: dummy_span,
                    ty: Default::default(),
                };
                let next_val = self
                    .emit_method_call_expression(&iter_expr, &next_ident, &[], false, span)?
                    .ok_or_else(|| CodegenError::new("next() must return Optional<T>"))?;

                let next_llvm_ty = next_val.get_type();
                let next_ptr = self.create_entry_alloca(function, next_name, next_llvm_ty)?;
                self.store_value(next_ptr, next_val)
                    .map_err(|e| CodegenError::new(format!("failed to store next result: {e}")))?;

                let cond_bb = self.context.append_basic_block(function, "forin.cond");
                let body_bb = self.context.append_basic_block(function, "forin.body");
                let advance_bb = self.context.append_basic_block(function, "forin.next");
                let end_bb = self.context.append_basic_block(function, "forin.end");

                self.builder
                    .build_unconditional_branch(cond_bb)
                    .map_err(|e| CodegenError::new(format!("failed to enter for-in cond: {e}")))?;

                self.builder.position_at_end(cond_bb);

                let opt_struct = self
                    .builder
                    .build_load(next_llvm_ty, next_ptr, "forin.opt")
                    .map_err(|e| CodegenError::new(format!("failed to load optional: {e}")))?;
                let opt_sv = match opt_struct {
                    BasicValueEnum::StructValue(sv) => sv,
                    _ => return Err(CodegenError::new("next() must return a struct Optional<T>")),
                };
                let is_present = self
                    .extract_field(opt_sv, 0, "forin.present")
                    .map_err(|e| CodegenError::new(format!("failed to extract present: {e}")))?;
                let is_present = self.emit_as_bool(&is_present, span)?;

                self.builder
                    .build_conditional_branch(is_present, body_bb, end_bb)
                    .map_err(|e| CodegenError::new(format!("failed for-in branch: {e}")))?;

                self.loop_stack.push((end_bb, advance_bb));
                self.loop_defers_base.push(self.defers.len());
                self.builder.position_at_end(body_bb);

                self.push_scope();
                let mut found_ast_ty = _item_type.cloned();
                let _item_llvm_ty = {
                    let owners = self.receiver_owner_candidates(&iter_expr);
                    let mut found = None;
                    for owner_name in &owners {
                        let mut resolved = None;
                        for mangled in
                            self.overloaded_method_candidates(owner_name, &next_ident.name)
                        {
                            if let Some(sig) = self.signature_for_name(&mangled) {
                                resolved = Some(sig);
                                break;
                            }
                        }
                        if let Some(sig) = resolved
                            && let Some(return_type) = &sig.return_type
                        {
                            let inner = match return_type.kind.as_ref() {
                                ast::TypeKind::Optional(inner) => Some(inner.as_ref()),
                                ast::TypeKind::Named(named)
                                    if named.path.last().map(|s| s.name.as_str())
                                        == Some("Optional") =>
                                {
                                    named.generics.as_ref().and_then(|g| g.first())
                                }
                                _ => None,
                            };
                            if let Some(inner_ty) = inner {
                                if found_ast_ty.is_none() {
                                    found_ast_ty = Some(inner_ty.clone());
                                }
                                found = Some(self.lower_basic_type(inner_ty)?);
                                break;
                            }
                        }
                    }
                    found.unwrap_or_else(|| self.context.i64_type().as_basic_type_enum())
                };
                let thing_loaded = self
                    .extract_field(opt_sv, 1, &binding.name)
                    .map_err(|e| CodegenError::new(format!("failed to extract thing: {e}")))?;

                let Some(ast_ty) = found_ast_ty else {
                    return Err(CodegenError::with_span(
                        format!(
                            "internal compiler error: cannot find the item type of this for-in \
                             loop: no `next()` returning `Optional<T>` was found for iterator \
                             type `{}`",
                            crate::types::Type::from_ast(&iter_ast_ty)
                        ),
                        *span,
                    ));
                };
                let debug_ty = ast_ty.clone();
                let var_ptr =
                    self.create_entry_alloca(function, &binding.name, thing_loaded.get_type())?;
                self.store_value(var_ptr, thing_loaded)
                    .map_err(|e| CodegenError::new(format!("failed to store loop var: {e}")))?;
                if let Some(scope) = self.variables.last_mut() {
                    scope.insert(
                        binding.name.clone(),
                        VarInfo {
                            ptr: var_ptr,
                            ty: ast_ty.clone(),
                            is_mutable,
                            is_volatile: false,
                            drop_flag: None,
                            field_flags: Vec::new(),
                        },
                    );
                }
                self.emit_debug_variable(&binding.name, &debug_ty, &binding.span, var_ptr, None)?;
                if !self.register_owner_state(binding, &ast_ty, var_ptr, true)? {
                    self.register_drop_flag(&binding.name, &ast_ty, var_ptr)?;
                }

                self.generate_block(body)?;

                let body_terminated = self
                    .builder
                    .get_insert_block()
                    .and_then(|bb| bb.get_terminator())
                    .is_some();
                if !body_terminated {
                    self.emit_defers(1)?;
                    self.builder
                        .build_unconditional_branch(advance_bb)
                        .map_err(|e| CodegenError::new(format!("failed to advance for-in: {e}")))?;
                }
                self.pop_scope();

                self.builder.position_at_end(advance_bb);
                let next_val2 = self
                    .emit_method_call_expression(&iter_expr, &next_ident, &[], false, span)?
                    .ok_or_else(|| CodegenError::new("next() must return Optional<T>"))?;
                self.store_value(next_ptr, next_val2)
                    .map_err(|e| CodegenError::new(format!("failed to store next result: {e}")))?;
                self.builder
                    .build_unconditional_branch(cond_bb)
                    .map_err(|e| CodegenError::new(format!("failed to loop for-in: {e}")))?;
                self.loop_defers_base.pop();
                self.loop_stack.pop();

                self.builder.position_at_end(end_bb);
                self.emit_defers(1)?;
                self.pop_scope();
                Ok(())
            }
        }
    }

    /// Copies a `for` loop's iterable into a hidden local, calls `into_iter`
    /// on it, and for a by-value loop over a direct local marks the source
    /// consumed: its drop flags are cleared and its storage zeroed, since the
    /// iterator now owns the container's buffers.
    fn emit_consuming_into_iter(
        &mut self,
        function: FunctionValue<'ctx>,
        iterable: &ast::Expression,
        iterable_ast_ty: ast::Type,
        mode: ast::IterAccessMode,
        into_iter_ident: &ast::Identifier,
        span: &Span,
    ) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
        let iterable_name = "__forin_iterable";
        let by_value = matches!(mode, ast::IterAccessMode::ByValue);
        let iterable_val = self.emit_expression_value(iterable)?;
        if by_value {
            if let ast::ExpressionKind::Identifier(ident) = iterable.kind.as_ref() {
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
        }
        let iterable_llvm_ty = iterable_val.get_type();
        let iterable_is_indirect = matches!(
            iterable_ast_ty.kind.as_ref(),
            ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_)
        );
        let iterable_ptr = self.create_entry_alloca(function, iterable_name, iterable_llvm_ty)?;
        self.store_value(iterable_ptr, iterable_val)
            .map_err(|e| CodegenError::new(format!("failed to store iterable: {e}")))?;
        if let Some(scope) = self.variables.last_mut() {
            scope.insert(
                iterable_name.to_string(),
                VarInfo {
                    ptr: iterable_ptr,
                    ty: iterable_ast_ty,
                    is_mutable: true,
                    is_volatile: false,
                    drop_flag: None,
                    field_flags: Vec::new(),
                },
            );
        }

        let dummy_span = Span::default();
        let iterable_expr = ast::Expression {
            kind: Box::new(ast::ExpressionKind::Identifier(ast::Identifier {
                name: iterable_name.to_string(),
                span: dummy_span,
            })),
            span: dummy_span,
            ty: Default::default(),
        };
        let iterator_val =
            self.emit_method_call_expression(&iterable_expr, into_iter_ident, &[], false, span)?;

        // Consuming containers become empty after transferring their
        // storage. Pointer receivers copy a borrow and remain usable.
        if by_value && !iterable_is_indirect {
            if let ast::ExpressionKind::Identifier(ident) = iterable.kind.as_ref() {
                if let Some(orig_ptr) = self.lookup_variable(&ident.name).map(|v| v.ptr) {
                    let zero = iterable_llvm_ty.const_zero();
                    self.store_value(orig_ptr, zero).map_err(|e| {
                        CodegenError::new(format!("failed to zero consumed iterable: {e}"))
                    })?;
                }
            }
        }
        Ok(iterator_val)
    }

    pub(crate) fn emit_let_statement(
        &mut self,
        let_stmt: &ast::LetStatement,
        span: &Span,
    ) -> CodegenResult<()> {
        match &let_stmt.pattern.kind {
            ast::PatternKind::Identifier(identifier) => {
                let (storage_ty, init_value, inferred_ty) = if let Some(init_expr) =
                    &let_stmt.initializer
                {
                    let mut init_value = if let ast::ExpressionKind::Initializer { items } =
                        init_expr.kind.as_ref()
                    {
                        let Some(annotation) = &let_stmt.type_annotation else {
                            return Err(CodegenError::with_span(
                                "initializer requires a type annotation in LLVM IR codegen",
                                init_expr.span,
                            ));
                        };
                        self.emit_typed_initializer_value(items, annotation, &init_expr.span)?
                    } else {
                        self.emit_value_with_target(init_expr, let_stmt.type_annotation.as_ref())?
                    };

                    let storage_ty = if let Some(annotation) = &let_stmt.type_annotation {
                        self.lower_basic_type(annotation)?
                    } else {
                        init_value.get_type()
                    };
                    if let Some(annotation) = &let_stmt.type_annotation {
                        init_value = self.cast_expr_to_ast_type(
                            init_value,
                            Some(init_expr),
                            annotation,
                            &init_expr.span,
                        )?;
                    }
                    let inferred_ty = if let Some(annotation) = &let_stmt.type_annotation {
                        annotation.clone()
                    } else {
                        self.require_expr_type(init_expr)?
                    };
                    (storage_ty, init_value, inferred_ty)
                } else {
                    let Some(annotation) = &let_stmt.type_annotation else {
                        return Err(CodegenError::with_span(
                            "let binding without initializer requires a type annotation in LLVM IR codegen",
                            *span,
                        ));
                    };
                    let storage_ty = self.lower_basic_type(annotation)?;
                    (storage_ty, storage_ty.const_zero(), annotation.clone())
                };
                let function = self
                    .current_fn
                    .ok_or_else(|| CodegenError::new("no active function for let statement"))?;

                if let_stmt.is_static {
                    let fn_name = function.get_name().to_string_lossy().into_owned();
                    let ordinal = {
                        let n = self.static_local_counter;
                        self.static_local_counter += 1;
                        n
                    };
                    let global_name = format!("{fn_name}.{}.{ordinal}", identifier.name);
                    let global = self.module.add_global(storage_ty, None, &global_name);
                    global.set_linkage(Linkage::Internal);
                    if let Some(init) = &let_stmt.initializer {
                        let const_val =
                            self.emit_const_value_for_type(init, &inferred_ty)
                                .map_err(|e| {
                                    if e.message
                                        == "global initializer must be a compile-time constant expression"
                                    {
                                        CodegenError::with_span(
                                            "static local initializer must be a compile-time constant",
                                            init.span,
                                        )
                                    } else {
                                        e
                                    }
                                })?;
                        global.set_initializer(&const_val);
                    }
                    if let Some(scope) = self.variables.last_mut() {
                        scope.insert(
                            identifier.name.clone(),
                            VarInfo {
                                ptr: global.as_pointer_value(),
                                ty: inferred_ty,
                                is_mutable: let_stmt.is_mutable,
                                is_volatile: let_stmt.is_volatile,
                                drop_flag: None,
                                field_flags: Vec::new(),
                            },
                        );
                    }
                    return Ok(());
                }

                if let Some(initializer) = &let_stmt.initializer { self.transfer_owner_value(initializer)?; }
                self.bind_local_variable(
                    function,
                    identifier,
                    inferred_ty,
                    storage_ty,
                    init_value,
                    let_stmt.is_mutable,
                    let_stmt.is_volatile,
                    let_stmt.initializer.is_some(),
                )?;
                Ok(())
            }
            ast::PatternKind::Tuple(sub_patterns) => {
                let Some(init_expr) = &let_stmt.initializer else {
                    return Err(CodegenError::with_span(
                        "destructuring let statement requires an initializer",
                        *span,
                    ));
                };
                let function = self
                    .current_fn
                    .ok_or_else(|| CodegenError::new("no active function for let statement"))?;

                let tuple_val = self.emit_expression_value(init_expr)?;
                self.transfer_owner_value(init_expr)?;
                let recorded_tuple = init_expr.ty.get();
                self.emit_tuple_destructuring(
                    function,
                    sub_patterns,
                    tuple_val,
                    let_stmt.type_annotation.as_ref().or(recorded_tuple.as_ref()),
                    let_stmt.is_mutable,
                    let_stmt.is_volatile,
                    span,
                )?;
                Ok(())
            }
            _ => Err(CodegenError::with_span(
                "unsupported pattern in let statement",
                let_stmt.pattern.span,
            )),
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn bind_local_variable(
        &mut self,
        function: inkwell::values::FunctionValue<'ctx>,
        identifier: &ast::Identifier,
        inferred_ty: ast::Type,
        storage_ty: inkwell::types::BasicTypeEnum<'ctx>,
        init_value: BasicValueEnum<'ctx>,
        is_mutable: bool,
        is_volatile: bool,
        has_initializer: bool,
    ) -> CodegenResult<()> {
        let alloca = self.create_entry_alloca(function, &identifier.name, storage_ty)?;
        let zero_fill_bytes =
            if !has_initializer && matches!(inferred_ty.kind.as_ref(), ast::TypeKind::Array(_)) {
                let target_data =
                    TargetData::create(self.module.get_data_layout().as_str().to_str().unwrap());
                Some(target_data.get_store_size(&storage_ty.as_any_type_enum()))
            } else {
                None
            };
        if let Some(size) = zero_fill_bytes.filter(|&size| size > 64) {
            self.build_memset(alloca, size, is_volatile)?;
        } else if is_volatile {
            self.emit_volatile_store(alloca, init_value)?;
        } else {
            self.store_value(alloca, init_value).map_err(|e| {
                CodegenError::with_span(
                    format!("failed to store local `{}`: {e}", identifier.name),
                    identifier.span,
                )
            })?;
        }

        let init_identifier = identifier.name.clone();
        let ty = inferred_ty;
        let ty_for_drop = ty.clone();
        if let Some(scope) = self.variables.last_mut() {
            scope.insert(
                identifier.name.clone(),
                VarInfo {
                    ptr: alloca,
                    ty,
                    is_mutable,
                    is_volatile,
                    drop_flag: None,
                    field_flags: Vec::new(),
                },
            );
        }

        self.emit_debug_variable(
            &identifier.name,
            &ty_for_drop,
            &identifier.span,
            alloca,
            None,
        )?;

        if matches!(
            ty_for_drop.kind.as_ref(),
            ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_)
        ) {
            return Ok(());
        }

        if self.register_owner_state(identifier, &ty_for_drop, alloca, has_initializer)? {
            return Ok(());
        }
        self.register_drop_flag(&identifier.name, &ty_for_drop, alloca)?;
        if let Some(var) = self.lookup_variable(&init_identifier) {
            if has_initializer {
                for (_, flag) in var.field_flags {
                    self.builder
                        .build_store(flag, self.context.bool_type().const_int(1, false))
                        .map_err(|e| {
                            CodegenError::with_span(
                                format!("failed to mark initialized fields: {e}"),
                                identifier.span,
                            )
                        })?;
                }
            } else if let Some(flag) = var.drop_flag {
                self.builder
                    .build_store(flag, self.context.bool_type().const_int(0, false))
                    .map_err(|e| {
                        CodegenError::with_span(
                            format!("failed to clear uninitialized drop flag: {e}"),
                            identifier.span,
                        )
                    })?;
            }
        }
        Ok(())
    }

    fn emit_tuple_destructuring(
        &mut self,
        function: inkwell::values::FunctionValue<'ctx>,
        sub_patterns: &[ast::Pattern],
        tuple_val: BasicValueEnum<'ctx>,
        annotation: Option<&ast::Type>,
        is_mutable: bool,
        is_volatile: bool,
        span: &Span,
    ) -> CodegenResult<()> {
        let elem_annotations = match annotation.and_then(|a| match a.kind.as_ref() {
            ast::TypeKind::Tuple(types) => Some(types),
            _ => None,
        }) {
            Some(types) => types.iter().map(Some).collect::<Vec<_>>(),
            None => vec![None; sub_patterns.len()],
        };

        for (i, sub_pat) in sub_patterns.iter().enumerate() {
            let elem_val = if tuple_val.is_struct_value() {
                self.extract_field(
                        tuple_val.into_struct_value(),
                        i as u32,
                        &format!("tuple.ext.{i}"),
                    )
                    .map_err(|e| {
                        CodegenError::with_span(
                            format!("failed to extract tuple element {i}: {e}"),
                            *span,
                        )
                    })?
            } else if tuple_val.is_pointer_value() {
                let ptr = tuple_val.into_pointer_value();
                let struct_ty = self
                    .lower_basic_type(annotation.unwrap())?
                    .into_struct_type();
                let elem_ptr = self
                    .builder
                    .build_struct_gep(struct_ty, ptr, i as u32, &format!("tuple.gep.{i}"))
                    .map_err(|e| {
                        CodegenError::with_span(
                            format!("failed to GEP tuple element {i}: {e}"),
                            *span,
                        )
                    })?;
                let elem_ty = struct_ty.get_field_type_at_index(i as u32).unwrap();
                self.load_value(elem_ty, elem_ptr, &format!("tuple.load.{i}"))
                    .map_err(|e| {
                        CodegenError::with_span(
                            format!("failed to load tuple element {i}: {e}"),
                            *span,
                        )
                    })?
            } else {
                return Err(CodegenError::with_span(
                    "cannot destructure non-aggregate value",
                    *span,
                ));
            };

            let elem_annotation = elem_annotations.get(i).copied().flatten();
            let mut elem_val = elem_val;
            if let Some(annot) = elem_annotation {
                elem_val = self.cast_value_to_ast_type(elem_val, annot, &sub_pat.span)?;
            }
            let elem_ast_type = elem_annotation.cloned().ok_or_else(|| {
                CodegenError::with_span(
                    "internal compiler error: tuple element has no resolved type",
                    sub_pat.span,
                )
            })?;

            match &sub_pat.kind {
                ast::PatternKind::Identifier(ident) => {
                    self.bind_local_variable(
                        function,
                        ident,
                        elem_ast_type,
                        elem_val.get_type(),
                        elem_val,
                        is_mutable,
                        is_volatile,
                        true,
                    )?;
                }
                ast::PatternKind::Wildcard => {
                    // The destructured tuple's owner is released, so an
                    // unnamed owning element would leak; a hidden binding
                    // (its name has spaces, so source cannot name it) drops it
                    // at scope exit.
                    if self.type_needs_drop_glue(&elem_ast_type, &mut Vec::new())? {
                        let hidden = ast::Identifier {
                            name: format!("unmoved tuple element {i}"),
                            span: sub_pat.span,
                        };
                        self.bind_local_variable(
                            function,
                            &hidden,
                            elem_ast_type,
                            elem_val.get_type(),
                            elem_val,
                            is_mutable,
                            is_volatile,
                            true,
                        )?;
                    }
                }
                ast::PatternKind::Tuple(nested) => {
                    self.emit_tuple_destructuring(
                        function,
                        nested,
                        elem_val,
                        elem_annotation,
                        is_mutable,
                        is_volatile,
                        &sub_pat.span,
                    )?;
                }
                _ => {
                    return Err(CodegenError::with_span(
                        "unsupported destructuring sub-pattern",
                        sub_pat.span,
                    ));
                }
            }
        }
        Ok(())
    }

    pub(crate) fn emit_match_statement(
        &mut self,
        expression: &ast::Expression,
        arms: &[ast::MatchArm],
    ) -> CodegenResult<()> {
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for match expression"))?;
        let (scrutinee, scrutinee_addr, scrutinee_temp) =
            self.emit_match_scrutinee(expression, arms)?;
        let end_bb = self.context.append_basic_block(function, "match.end");
        let mut cond_bb = self
            .builder
            .get_insert_block()
            .ok_or_else(|| CodegenError::new("builder is not positioned in a basic block"))?;

        // Enum arms read the scrutinee from one scratch copy, spilled in the
        // first enum arm's test block, which dominates every later test.
        let mut scrutinee_place: Option<(inkwell::types::StructType<'ctx>, PointerValue<'ctx>)> = None;
        // A guard that runs may write the scrutinee's storage, so a later
        // arm re-reads the copy from that storage instead of binding stale
        // payloads the write already replaced.
        let mut guard_ran = false;
        let mut all_arms_terminated = !arms.is_empty();
        for (arm_index, arm) in arms.iter().enumerate() {
            let arm_bb = self
                .context
                .append_basic_block(function, &format!("match.arm.{arm_index}"));
            let next_bb = self
                .context
                .append_basic_block(function, &format!("match.next.{arm_index}"));

            self.builder.position_at_end(cond_bb);

            match &arm.pattern.kind {
                ast::PatternKind::Wildcard
                | ast::PatternKind::Identifier(_)
                | ast::PatternKind::Move(_) => {
                    self.builder
                        .build_unconditional_branch(arm_bb)
                        .map_err(|e| CodegenError::new(format!("failed match branch: {e}")))?;
                }
                ast::PatternKind::Literal(literal) => {
                    let cond = match (&scrutinee, literal) {
                        (BasicValueEnum::IntValue(lhs), ast::Literal::Integer(value)) => {
                            let rhs = lhs.get_type().const_int(*value as u64, true);
                            self.builder
                                .build_int_compare(IntPredicate::EQ, *lhs, rhs, "match.int")
                                .map_err(|e| {
                                    CodegenError::new(format!("failed match int compare: {e}"))
                                })?
                        }
                        (BasicValueEnum::IntValue(lhs), ast::Literal::Bool(value)) => {
                            let rhs = lhs.get_type().const_int(u64::from(*value), false);
                            self.builder
                                .build_int_compare(IntPredicate::EQ, *lhs, rhs, "match.bool")
                                .map_err(|e| {
                                    CodegenError::new(format!("failed match bool compare: {e}"))
                                })?
                        }
                        (BasicValueEnum::IntValue(lhs), ast::Literal::Char(value)) => {
                            let rhs = lhs.get_type().const_int(*value as u64, false);
                            self.builder
                                .build_int_compare(IntPredicate::EQ, *lhs, rhs, "match.char")
                                .map_err(|e| {
                                    CodegenError::new(format!("failed match char compare: {e}"))
                                })?
                        }
                        (BasicValueEnum::FloatValue(lhs), ast::Literal::Float(value)) => {
                            let rhs = lhs.get_type().const_float(*value);
                            self.builder
                                .build_float_compare(FloatPredicate::OEQ, *lhs, rhs, "match.f")
                                .map_err(|e| {
                                    CodegenError::new(format!("failed match float compare: {e}"))
                                })?
                        }
                        (BasicValueEnum::PointerValue(_), ast::Literal::String(s)) => {
                            // String patterns compare via strcmp == 0.
                            let rhs = BasicValueEnum::PointerValue(self.intern_string_literal(s)?);
                            let cmp = self.emit_strcmp_comparison(
                                scrutinee,
                                &ast::BinaryOperator::Equal,
                                rhs,
                                &arm.pattern.span,
                            )?;
                            cmp.into_int_value()
                        }
                        (BasicValueEnum::StructValue(_), ast::Literal::String(s)) => self
                            .emit_match_str_eq(
                                expression,
                                scrutinee,
                                &scrutinee_addr,
                                s,
                                arm.pattern.span,
                            )?,
                        _ => {
                            return Err(CodegenError::with_span(
                                "unsupported match literal for scrutinee type",
                                arm.pattern.span,
                            ));
                        }
                    };

                    self.builder
                        .build_conditional_branch(cond, arm_bb, next_bb)
                        .map_err(|e| CodegenError::new(format!("failed match branch: {e}")))?;
                }
                ast::PatternKind::Enum {
                    path,
                    variant,
                    data,
                } => {
                    // Resolve the enum name: either the explicit `Enum.Variant`
                    // path, or (for bare `Variant` patterns) the scrutinee's
                    // enum type, which typeck already validated.
                    let enum_name = if path.len() == 1 {
                        path[0].name.clone()
                    } else if let Some(ty) = self.resolve_receiver_type(expression)
                        && let Some(named) = Self::extract_named_type_owned(&ty)
                        && named.path.len() == 1
                    {
                        named.path[0].name.clone()
                    } else {
                        return Err(CodegenError::with_span(
                            "enum type path must be a single name in match".to_string(),
                            arm.pattern.span,
                        ));
                    };
                    let concrete_name = self.concrete_enum_name(&enum_name, expression);
                    if let Some(struct_ty) = self.enum_payload_layouts.get(&concrete_name).cloned()
                    {
                        let scrut_ptr = match scrutinee_place {
                            Some((ty, ptr)) if ty == struct_ty => {
                                if guard_ran && let Some((live, _, _)) = &scrutinee_addr {
                                    let current = self
                                        .load_value(scrutinee.get_type(), *live, "match.scrut.reload")
                                        .map_err(|e| {
                                            CodegenError::new(format!("reload match scrutinee: {e}"))
                                        })?;
                                    self.store_value(ptr, current).map_err(|e| {
                                        CodegenError::new(format!("store match scrutinee: {e}"))
                                    })?;
                                }
                                ptr
                            }
                            _ => {
                                let function = self.insertion_function()?;
                                let ptr = self.create_entry_alloca(
                                    function,
                                    "match.scrut.ptr",
                                    struct_ty.as_basic_type_enum(),
                                )?;
                                // A scrutinee of another layout leaves the
                                // rest of the copy zeroed rather than undefined.
                                if scrutinee.get_type() != struct_ty.as_basic_type_enum() {
                                    self.store_value(ptr, struct_ty.const_zero()).map_err(|e| {
                                        CodegenError::new(format!("zero init match scrutinee: {e}"))
                                    })?;
                                }
                                self.store_value(ptr, scrutinee).map_err(|e| {
                                    CodegenError::new(format!("store match scrutinee: {e}"))
                                })?;
                                scrutinee_place = Some((struct_ty, ptr));
                                ptr
                            }
                        };
                        let tag_ptr = self
                            .builder
                            .build_struct_gep(struct_ty, scrut_ptr, 0, "match.tag.ptr")
                            .map_err(|e| CodegenError::new(format!("match tag GEP: {e}")))?;
                        let tag_load = self
                            .builder
                            .build_load(self.context.i16_type(), tag_ptr, "match.tag")
                            .map_err(|e| CodegenError::new(format!("match tag load: {e}")))?;
                        let tag_val = match tag_load {
                            BasicValueEnum::IntValue(v) => v,
                            _ => {
                                return Err(CodegenError::new(
                                    "enum tag is not an i16 value".to_string(),
                                ));
                            }
                        };
                        let expected_tag =
                            if let Some(variants) = self.enum_variants.get(&enum_name) {
                                if let Some(val) = variants.get(&variant.name) {
                                    self.context.i16_type().const_int(*val as u64, false)
                                } else {
                                    return Err(CodegenError::with_span(
                                        format!(
                                            "unknown variant '{}' in enum '{}'",
                                            variant.name, enum_name
                                        ),
                                        variant.span,
                                    ));
                                }
                            } else {
                                return Err(CodegenError::with_span(
                                    format!("unknown enum '{}' in match", enum_name),
                                    arm.pattern.span,
                                ));
                            };
                        let cond = self
                            .builder
                            .build_int_compare(
                                IntPredicate::EQ,
                                tag_val,
                                expected_tag,
                                "match.enum.tag",
                            )
                            .map_err(|e| {
                                CodegenError::new(format!("match enum tag compare: {e}"))
                            })?;
                        self.builder
                            .build_conditional_branch(cond, arm_bb, next_bb)
                            .map_err(|e| CodegenError::new(format!("match enum branch: {e}")))?;
                        self.builder.position_at_end(arm_bb);
                        self.push_scope();
                        if let Some(data_pattern) = data {
                            let payload_types = self
                                .enum_variant_payload_types
                                .get(&concrete_name)
                                .and_then(|m| m.get(&variant.name))
                                .cloned()
                                .unwrap_or_default();
                            let substitutions: HashMap<String, ast::Type> = if let Some(ty) =
                                self.resolve_receiver_type(expression)
                                && let Some(named) = Self::extract_named_type_owned(&ty)
                                && let Some(params) = self.struct_generics.get(&enum_name)
                                && let Some(args) = &named.generics
                                && params.len() == args.len()
                            {
                                params.iter().cloned().zip(args.iter().cloned()).collect()
                            } else {
                                HashMap::default()
                            };
                            let (bindings, any_move) =
                                Self::match_payload_bindings(data_pattern, payload_types.len());
                            if !bindings.is_empty() {
                                let data_ptr = self
                                    .builder
                                    .build_struct_gep(struct_ty, scrut_ptr, 1, "match.data.ptr")
                                    .map_err(|e| {
                                        CodegenError::new(format!("match data GEP: {e}"))
                                    })?;
                                let concrete_payload: Vec<ast::Type> = payload_types
                                    .iter()
                                    .map(|pt| Self::substitute_generic_type(pt, &substitutions))
                                    .collect();
                                let offsets = self.enum_payload_field_offsets(&concrete_payload)?;
                                // Resolve the scrutinee's storage and release its drop state
                                // before any arm binding can shadow its name.
                                let orig_ptr = if any_move {
                                    scrutinee_addr.as_ref().map(|(ptr, _, _)| *ptr)
                                } else {
                                    None
                                };
                                self.release_match_scrutinee_ownership(
                                    expression,
                                    any_move,
                                    &scrutinee_addr,
                                    scrutinee_temp,
                                )?;
                                for (i, concrete_pt) in concrete_payload.iter().enumerate() {
                                    let llvm_ty = self.lower_basic_type(concrete_pt)?;
                                    let byte_offset = offsets[i];
                                    let binding = bindings.get(i).cloned().flatten();
                                    if let Some((binding, is_move)) = binding {
                                        let binding = &binding;
                                        let field_ptr =
                                            if byte_offset == 0 {
                                                data_ptr
                                            } else {
                                                unsafe {
                                                    self.builder.build_gep(
                                                        self.context.i8_type(),
                                                        data_ptr,
                                                        &[self
                                                            .context
                                                            .i32_type()
                                                            .const_int(byte_offset, false)],
                                                        "match.field.gep",
                                                    )
                                                }
                                                .map_err(|e| {
                                                    CodegenError::new(format!(
                                                        "GEP match field: {e}"
                                                    ))
                                                })?
                                            };
                                        let cast_ptr = self
                                            .builder
                                            .build_pointer_cast(
                                                field_ptr,
                                                self.context.ptr_type(AddressSpace::default()),
                                                "data.cast",
                                            )
                                            .map_err(|e| {
                                                CodegenError::new(format!("pointer cast: {e}"))
                                            })?;
                                        let loaded = self
                                            .load_value(llvm_ty, cast_ptr, &binding.name)
                                            .map_err(|e| {
                                                CodegenError::new(format!("load data payload: {e}"))
                                            })?;
                                        let alloca = self.create_entry_alloca(
                                            function,
                                            &binding.name,
                                            llvm_ty,
                                        )?;
                                        self.store_value(alloca, loaded).map_err(|e| {
                                            CodegenError::new(format!("store data binding: {e}"))
                                        })?;
                                        self.emit_debug_variable(
                                            &binding.name,
                                            concrete_pt,
                                            &binding.span,
                                            alloca,
                                            None,
                                        )?;
                                        if let Some(scope) = self.variables.last_mut() {
                                            scope.insert(
                                                binding.name.clone(),
                                                VarInfo {
                                                    ptr: alloca,
                                                    ty: concrete_pt.clone(),
                                                    // An owned binding is mutable, as typeck binds it.
                                                    is_mutable: is_move || any_move,
                                                    is_volatile: false,
                                                    drop_flag: None,
                                                    field_flags: Vec::new(),
                                                },
                                            );
                                        }
                                        if is_move || any_move {
                                            if !self.register_owner_state(binding, concrete_pt, alloca, true)? {
                                                self.register_drop_flag(&binding.name, concrete_pt, alloca)?;
                                            }
                                        } else {
                                            self.borrowed_binding_states.insert(
                                                alloca, self.initialized_reference_state(),
                                            );
                                        }
                                        // When any payload moves, the arm owns
                                        // every payload, so each one leaves the
                                        // original storage, not just the moved one.
                                        if let Some(orig_ptr) = orig_ptr {
                                            let orig_data = self
                                                .builder
                                                .build_struct_gep(
                                                    struct_ty,
                                                    orig_ptr,
                                                    1,
                                                    "match.orig.data",
                                                )
                                                .map_err(|e| {
                                                    CodegenError::new(format!("orig data GEP: {e}"))
                                                })?;
                                            let slot_ptr = if byte_offset == 0 {
                                                orig_data
                                            } else {
                                                unsafe {
                                                    self.builder.build_gep(
                                                        self.context.i8_type(),
                                                        orig_data,
                                                        &[self
                                                            .context
                                                            .i32_type()
                                                            .const_int(byte_offset, false)],
                                                        "match.orig.slot",
                                                    )
                                                }
                                                .map_err(|e| {
                                                    CodegenError::new(format!("orig slot GEP: {e}"))
                                                })?
                                            };
                                            self.store_value(slot_ptr, llvm_ty.const_zero())
                                                .map_err(|e| {
                                                    CodegenError::new(format!(
                                                        "zero orig payload: {e}"
                                                    ))
                                                })?;
                                        }
                                    }
                                }
                            }
                        }
                    } else {
                        // Unit enum — compare integer discriminant
                        if let BasicValueEnum::IntValue(scrutinee_int) = scrutinee {
                            let expected =
                                if self.enum_variants.contains_key(&enum_name) {
                                    if let Some(value) =
                                        self.enum_member_constant(&enum_name, &variant.name)
                                    {
                                        value.into_int_value()
                                    } else {
                                        return Err(CodegenError::with_span(
                                            format!(
                                                "unknown variant '{}' in enum '{}'",
                                                variant.name, enum_name
                                            ),
                                            variant.span,
                                        ));
                                    }
                                } else {
                                    return Err(CodegenError::with_span(
                                        format!("unknown enum '{}' in match", enum_name),
                                        arm.pattern.span,
                                    ));
                                };
                            let cond = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::EQ,
                                    scrutinee_int,
                                    expected,
                                    "match.enum.disc",
                                )
                                .map_err(|e| {
                                    CodegenError::new(format!("match enum disc compare: {e}"))
                                })?;
                            self.builder
                                .build_conditional_branch(cond, arm_bb, next_bb)
                                .map_err(|e| {
                                    CodegenError::new(format!("match enum branch: {e}"))
                                })?;
                            self.builder.position_at_end(arm_bb);
                            self.push_scope();
                        } else {
                            return Err(CodegenError::with_span(
                                "unit enum match requires integer scrutinee".to_string(),
                                arm.pattern.span,
                            ));
                        }
                    }
                }
                _ => {
                    return Err(CodegenError::with_span(
                        "match pattern kind is not supported in LLVM IR codegen yet",
                        arm.pattern.span,
                    ));
                }
            }

            if !matches!(arm.pattern.kind, ast::PatternKind::Enum { .. }) {
                self.builder.position_at_end(arm_bb);
                self.push_scope();
            }

            if let ast::PatternKind::Identifier(identifier) = &arm.pattern.kind {
                let function = self.current_fn.ok_or_else(|| {
                    CodegenError::new("no active function for match identifier binding")
                })?;
                let bound_value = if guard_ran
                    && let Some((live, _, _)) = &scrutinee_addr
                {
                    self.load_value(scrutinee.get_type(), *live, "match.ident.reload")
                        .map_err(|e| {
                            CodegenError::with_span(
                                format!("reload match scrutinee: {e}"),
                                identifier.span,
                            )
                        })?
                } else {
                    scrutinee
                };
                let alloca =
                    self.create_entry_alloca(function, &identifier.name, bound_value.get_type())?;
                self.store_value(alloca, bound_value).map_err(|e| {
                    CodegenError::with_span(
                        format!("failed to bind match identifier `{}`: {e}", identifier.name),
                        identifier.span,
                    )
                })?;

                let inferred = self.require_expr_type(expression)?;
                if let Some(scope) = self.variables.last_mut() {
                    scope.insert(
                        identifier.name.clone(),
                        VarInfo {
                            ptr: alloca,
                            ty: inferred,
                            is_mutable: false,
                            is_volatile: false,
                            drop_flag: None,
                            field_flags: Vec::new(),
                        },
                    );
                }
            }

            if let Some(guard) = &arm.guard {
                guard_ran = true;
                let guard_val = self.emit_expression_value(guard)?;
                let guard_cond = match guard_val {
                    BasicValueEnum::IntValue(v) => v,
                    _ => {
                        return Err(CodegenError::with_span(
                            "match guard must evaluate to a boolean condition",
                            guard.span,
                        ));
                    }
                };
                let function = self
                    .current_fn
                    .ok_or_else(|| CodegenError::new("no active function for match guard"))?;
                let body_bb = self
                    .context
                    .append_basic_block(function, &format!("match.body.{arm_index}"));
                self.builder
                    .build_conditional_branch(guard_cond, body_bb, next_bb)
                    .map_err(|e| CodegenError::new(format!("failed match guard branch: {e}")))?;
                self.builder.position_at_end(body_bb);
            }

            self.emit_expression_statement(&arm.body)?;

            let arm_terminated = self
                .builder
                .get_insert_block()
                .and_then(|bb| bb.get_terminator())
                .is_some();
            if !arm_terminated {
                all_arms_terminated = false;
                // The arm scope holds its `move` bindings; release them here.
                self.emit_defers(1)?;
                self.builder
                    .build_unconditional_branch(end_bb)
                    .map_err(|e| CodegenError::new(format!("failed match arm end branch: {e}")))?;
            }
            self.pop_scope();

            match arm.pattern.kind {
                ast::PatternKind::Wildcard
                | ast::PatternKind::Identifier(_)
                | ast::PatternKind::Move(_) => {
                    cond_bb = next_bb;
                    if arm.guard.is_none() {
                        break;
                    }
                }
                _ => {
                    cond_bb = next_bb;
                }
            }
        }

        self.builder.position_at_end(cond_bb);
        let cond_terminated = self
            .builder
            .get_insert_block()
            .and_then(|bb| bb.get_terminator())
            .is_some();
        if !cond_terminated {
            if all_arms_terminated {
                self.builder
                    .build_unreachable()
                    .map_err(|e| CodegenError::new(format!("failed final match branch: {e}")))?;
            } else {
                self.builder
                    .build_unconditional_branch(end_bb)
                    .map_err(|e| CodegenError::new(format!("failed final match branch: {e}")))?;
            }
        }

        self.builder.position_at_end(end_bb);
        if all_arms_terminated {
            self.builder
                .build_unreachable()
                .map_err(|e| CodegenError::new(format!("failed match end unreachable: {e}")))?;
        }
        Ok(())
    }
}
