use inkwell::AddressSpace;
use inkwell::FloatPredicate;
use inkwell::IntPredicate;
use inkwell::attributes::AttributeLoc;
use inkwell::builder::BuilderError;
use inkwell::targets::TargetData;
use inkwell::types::BasicMetadataTypeEnum;
use inkwell::types::{BasicType, BasicTypeEnum};
use inkwell::values::{BasicMetadataValueEnum, BasicValue, BasicValueEnum, PointerValue};

use crate::codegen::llvm_ir::call::is_address_type;
use crate::codegen::llvm_ir::{CalledMethod, FunctionSig, LlvmIrGenerator, VarInfo};
use crate::codegen::{CodegenError, CodegenResult};
use crate::const_fold::is_comparison;
use crate::lexer::Span;
use crate::semantic::typeck::TypeChecker;
use crate::parser::ast;
use crate::semantic::typeck::{operator_method_name, unary_operator_method_name};

/// Unwraps a builder call, naming the operation that failed.
pub(super) fn built<'ctx>(
    result: Result<impl BasicValue<'ctx>, BuilderError>,
    what: &str,
    span: Span,
) -> CodegenResult<BasicValueEnum<'ctx>> {
    result
        .map(|v| v.as_basic_value_enum())
        .map_err(|e| CodegenError::with_span(format!("{what}: {e}"), span))
}

fn unsupported_cast<'ctx>(
    source: BasicTypeEnum<'ctx>,
    target: BasicTypeEnum<'ctx>,
    span: Span,
) -> CodegenError {
    CodegenError::with_span(
        format!(
            "unsupported cast from `{}` to `{}`",
            source.print_to_string(),
            target.print_to_string()
        ),
        span,
    )
}

/// The std function that reports a division with no result and stops.
pub(super) const DIVISION_FAILED: &str = "__silver_division_failed";
/// The std function that reports an out-of-range shift count and stops.
pub(super) const SHIFT_FAILED: &str = "__silver_shift_failed";

impl<'ctx> LlvmIrGenerator<'ctx> {
    /// A two-field aggregate such as a slice's `{ data, len }`.
    pub(super) fn build_pair(
        &self,
        ty: inkwell::types::StructType<'ctx>,
        first: impl BasicValue<'ctx>,
        second: impl BasicValue<'ctx>,
        names: [&str; 2],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let pair = self
            .builder
            .build_insert_value(ty.get_undef(), first, 0, names[0])?;
        let pair = self.builder.build_insert_value(pair, second, 1, names[1])?;
        Ok(pair.as_basic_value_enum())
    }

    fn compound_alias(
        &mut self,
        name: &str,
        ptr: PointerValue<'ctx>,
        ty: ast::Type,
        span: Span,
    ) -> ast::Expression {
        self.variables.last_mut().unwrap().insert(
            name.to_owned(),
            VarInfo {
                ptr,
                ty,
                is_mutable: true,
                is_volatile: false,
                drop_flag: None,
                field_flags: Vec::new(),
            },
        );
        ast::Expression {
            kind: Box::new(ast::ExpressionKind::Identifier(ast::Identifier {
                name: name.to_owned(),
                span,
            })),
            span,
            ty: Default::default(),
            methods: Default::default(),
        }
    }

    /// The declared index type of `object_ty`'s `__index_set`.
    fn index_set_parameter(&self, object_ty: &ast::Type) -> Option<ast::Type> {
        Self::owner_name_candidates_from_type(object_ty)
            .iter()
            .flat_map(|owner| self.overloaded_method_candidates(owner, "__index_set"))
            .filter_map(|symbol| self.signature_for_name(&symbol)?.params.get(1).cloned())
            .min_by_key(|ty| matches!(*ty.kind, ast::TypeKind::Primitive(_)))
    }

    fn emit_index_compound_assignment(
        &mut self,
        object: &ast::Expression,
        index: &ast::Expression,
        object_ty: &ast::Type,
        operator: &ast::BinaryOperator,
        right: &ast::Expression,
        whole_expr: &ast::Expression,
        methods: &ast::MethodSlot,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.push_scope();
        let result = (|| {
            let function = self
                .current_fn
                .ok_or_else(|| CodegenError::new("no active function for compound assignment"))?;
            let (object_ptr, temporary) = if let Ok((ptr, _)) = self.resolve_lvalue_ptr(object) {
                (ptr, false)
            } else {
                let value = self.emit_expression_value(object)?;
                let ptr =
                    self.create_entry_alloca(function, "compound.object", value.get_type())?;
                self.store_value(ptr, value)?;
                (ptr, true)
            };
            let object_alias = self.compound_alias(
                "$compound.object",
                object_ptr,
                object_ty.clone(),
                object.span,
            );
            if temporary {
                if !self.register_owner_state(
                    &ast::Identifier {
                        name: "$compound.object".to_string(),
                        span: object.span,
                    },
                    object_ty,
                    object_ptr,
                    true,
                )? {
                    self.register_drop_flag("$compound.object", object_ty, object_ptr)?;
                }
                self.set_all_field_flags(&object_alias)?;
            }
            // `t[{ i, j }] += v`: a brace index takes its type from `__index_set`.
            let index_ty = match index.kind.as_ref() {
                ast::ExpressionKind::Initializer { .. } => self.index_set_parameter(object_ty),
                _ => self.resolve_argument_type(index),
            }
            .ok_or_else(|| CodegenError::with_span("unknown index type", index.span))?;
            let index_value = self.emit_value_with_target(index, Some(&index_ty))?;
            let index_ptr =
                self.create_entry_alloca(function, "compound.index", index_value.get_type())?;
            self.builder.build_store(index_ptr, index_value)?;
            let index_alias =
                self.compound_alias("$compound.index", index_ptr, index_ty, index.span);
            let target = ast::Expression {
                kind: Box::new(ast::ExpressionKind::Index {
                    object: Box::new(object_alias),
                    index: Box::new(index_alias),
                }),
                span: whole_expr.span,
                ty: Default::default(),
                methods: methods.clone(),
            };
            let value_ty = self.resolve_argument_type(&target).ok_or_else(|| {
                CodegenError::with_span("unknown indexed value type", target.span)
            })?;
            let mut value = self.emit_binary_expression(&target, operator, right, whole_expr)?;
            // `f32_element += 0.5` computes an f64, which the element narrows.
            let element_ty = self.lower_basic_type(&value_ty)?;
            if element_ty.is_float_type() || element_ty.is_int_type() {
                value = self.cast_value_to_basic_type(value, element_ty, &whole_expr.span)?;
            } else if let Some(name) = operator_method_name(operator) {
                let method = ast::Identifier { name: name.to_string(), span: whole_expr.span };
                value = self.convert_operator_result(value, whole_expr, &target, &method, right, &value_ty)?;
            }
            let value_ptr =
                self.create_entry_alloca(function, "compound.value", value.get_type())?;
            self.store_value(value_ptr, value)?;
            let value_alias =
                self.compound_alias("$compound.value", value_ptr, value_ty, whole_expr.span);
            self.emit_binary_expression(
                &target,
                &ast::BinaryOperator::Assign,
                &value_alias,
                whole_expr,
            )?;
            self.emit_defers(1)?;
            Ok(value)
        })();
        self.pop_scope();
        result
    }

    pub(crate) fn emit_unary_expression(
        &mut self,
        operator: &ast::UnaryOperator,
        operand: &ast::Expression,
        whole_expr: &ast::Expression,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        match operator {
            ast::UnaryOperator::Plus
            | ast::UnaryOperator::Minus
            | ast::UnaryOperator::Not
            | ast::UnaryOperator::BitwiseNot => {
                // The type says who applies the operator, as emitting the
                // operand to look at its value would run its effects twice.
                if let Some(method_name) = unary_operator_method_name(operator)
                    && self.resolve_receiver_type(operand).is_some_and(|ty| self.defines_operators(&ty))
                {
                    let method_ident = ast::Identifier {
                        name: method_name.to_string(),
                        span: whole_expr.span,
                    };
                    let result = self.emit_recorded_method_call(
                        &whole_expr.methods,
                        operand,
                        &method_ident,
                        &[],
                        false,
                        &whole_expr.span,
                    )?;
                    return result.ok_or_else(|| CodegenError::with_span("operator returned void", whole_expr.span));
                }
                let operand_val = self.emit_expression_value(operand)?;
                match operator {
                    ast::UnaryOperator::Plus => Ok(operand_val),
                    ast::UnaryOperator::Minus => match operand_val {
                        BasicValueEnum::IntValue(value) => built(
                            self.builder.build_int_neg(value, "ineg"),
                            "failed integer negation",
                            whole_expr.span,
                        ),
                        BasicValueEnum::FloatValue(value) => built(
                            self.builder.build_float_neg(value, "fneg"),
                            "failed float negation",
                            whole_expr.span,
                        ),
                        _ => Err(CodegenError::with_span(
                            "unary minus requires numeric operand",
                            whole_expr.span,
                        )),
                    },
                    ast::UnaryOperator::Not => {
                        let value = self.emit_as_bool(&operand_val, &operand.span)?;
                        built(
                            self.builder.build_not(value, "lnot"),
                            "failed logical not",
                            whole_expr.span,
                        )
                    }
                    ast::UnaryOperator::BitwiseNot => {
                        let BasicValueEnum::IntValue(mut value) = operand_val else {
                            return Err(CodegenError::with_span(
                                "bitwise not requires integer operand",
                                whole_expr.span,
                            ));
                        };
                        if TypeChecker::is_context_typed_literal(operand)
                            && let Some(ast_ty) = self.recorded_expr_type(whole_expr)
                            && let Ok(BasicTypeEnum::IntType(target_ty)) =
                                self.lower_basic_type(&ast_ty)
                            && value.get_type() != target_ty
                        {
                            let signed = !self.expression_is_unsigned(operand);
                            value = self.builder.build_int_cast_sign_flag(
                                value,
                                target_ty,
                                signed,
                                "bnot.width",
                            )?;
                        }
                        built(
                            self.builder.build_not(value, "bnot"),
                            "failed bitwise not",
                            whole_expr.span,
                        )
                    }
                    _ => unreachable!("value-using unary arms are exhaustive above"),
                }
            }
            ast::UnaryOperator::Dereference => {
                let operand_ty = self.resolve_argument_type(operand).ok_or_else(|| {
                    CodegenError::with_span(
                        "cannot determine dereference operand type",
                        operand.span,
                    )
                })?;
                let inner_ty = match operand_ty.kind.as_ref() {
                    ast::TypeKind::Pointer(pointer) => &pointer.inner,
                    ast::TypeKind::Reference(reference) => &reference.inner,
                    _ => {
                        return Err(CodegenError::with_span(
                            "dereference requires pointer or reference operand",
                            whole_expr.span,
                        ));
                    }
                };
                let pointer_value = self.emit_expression_value(operand)?;
                let ptr_value = if matches!(operand_ty.kind.as_ref(), ast::TypeKind::Reference(_)) {
                    self.reference_data(pointer_value, operand.span)?
                } else if let BasicValueEnum::PointerValue(pointer) = pointer_value {
                    pointer
                } else {
                    return Err(CodegenError::with_span(
                        "dereference operand did not lower to a pointer",
                        whole_expr.span,
                    ));
                };
                let inner_llvm_ty = self.lower_basic_type(inner_ty)?;
                if self.lvalue_is_volatile(whole_expr) {
                    return self.emit_volatile_load(inner_llvm_ty, ptr_value, "deref.load");
                }
                self.load_value(inner_llvm_ty, ptr_value, "deref.load")
                    .map_err(|e| {
                        CodegenError::with_span(
                            format!("failed to load dereference result: {e}"),
                            whole_expr.span,
                        )
                    })
            }
            ast::UnaryOperator::Increment => self.emit_inc_dec(operand, true, false, whole_expr),
            ast::UnaryOperator::Decrement => self.emit_inc_dec(operand, false, false, whole_expr),
        }
    }

    pub(crate) fn emit_postfix_expression(
        &mut self,
        operator: &ast::UnaryOperator,
        operand: &ast::Expression,
        whole_expr: &ast::Expression,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        match operator {
            ast::UnaryOperator::Increment => self.emit_inc_dec(operand, true, true, whole_expr),
            ast::UnaryOperator::Decrement => self.emit_inc_dec(operand, false, true, whole_expr),
            _ => Err(CodegenError::with_span(
                "unsupported postfix operator in LLVM IR codegen",
                whole_expr.span,
            )),
        }
    }

    pub(crate) fn emit_inc_dec(
        &mut self,
        operand: &ast::Expression,
        increment: bool,
        return_old: bool,
        whole_expr: &ast::Expression,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.check_assignment_mutability(operand)?;
        let (target_ptr, target_ty) = self.resolve_lvalue_ptr(operand)?;
        let llvm_ty = self.lower_basic_type(&target_ty)?;
        let volatile = self.lvalue_is_volatile(operand);
        let current = if volatile {
            self.emit_volatile_load(llvm_ty, target_ptr, "incdec.load")?
        } else {
            self.builder
                .build_load(llvm_ty, target_ptr, "incdec.load")?
        };

        let updated = match current {
            BasicValueEnum::IntValue(value) => {
                let one = value.get_type().const_int(1, false);
                let next = if increment {
                    self.builder.build_int_add(value, one, "inc")?
                } else {
                    self.builder.build_int_sub(value, one, "dec")?
                };
                next.as_basic_value_enum()
            }
            BasicValueEnum::FloatValue(value) => {
                let one = value.get_type().const_float(1.0);
                let next = if increment {
                    self.builder.build_float_add(value, one, "finc")?
                } else {
                    self.builder.build_float_sub(value, one, "fdec")?
                };
                next.as_basic_value_enum()
            }
            _ => {
                return Err(CodegenError::with_span(
                    "increment/decrement requires numeric operand",
                    whole_expr.span,
                ));
            }
        };

        if volatile {
            self.emit_volatile_store(target_ptr, updated)?;
        } else {
            self.builder.build_store(target_ptr, updated)?;
        }

        if return_old { Ok(current) } else { Ok(updated) }
    }

    /// Check that an assignment target is mutable. Returns Ok(()) or a CodegenError
    /// with a message like "cannot assign to const variable 'x'".
    pub(crate) fn check_assignment_mutability(
        &mut self,
        target: &ast::Expression,
    ) -> CodegenResult<()> {
        match target.kind.as_ref() {
            ast::ExpressionKind::Identifier(ident) => {
                if let Some(info) = self.lookup_variable(&ident.name) {
                    if !info.is_mutable {
                        return Err(CodegenError::with_span(
                            format!("cannot assign to const variable '{}'", ident.name),
                            ident.span,
                        ));
                    }
                    Ok(())
                } else if self.global_variables.contains_key(&ident.name)
                    || self.extern_globals.contains_key(&ident.name)
                    || self.lookup_module_global(&ident.name).is_some()
                {
                    Ok(()) // globals are always mutable
                } else {
                    Err(CodegenError::with_span(
                        format!("unknown variable `{}`", ident.name),
                        ident.span,
                    ))
                }
            }
            ast::ExpressionKind::FieldAccess { object, .. } => {
                if let Some(ty) = self.resolve_receiver_type(object)
                    && matches!(
                        ty.kind.as_ref(),
                        ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_)
                    )
                {
                    return check_indirect_write(&ty, object.span);
                }
                self.check_assignment_mutability(object)
            }
            ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::Dereference,
                operand,
            } => {
                // *ptr = val — check pointer/reference type mutability
                if let ast::ExpressionKind::Identifier(ident) = operand.kind.as_ref()
                    && let Some(ty) = self.lookup_value_type(&ident.name)
                {
                    check_indirect_write(&ty, ident.span)?;
                }
                Ok(())
            }
            ast::ExpressionKind::Index { object, .. } => self.check_assignment_mutability(object),
            _ => Ok(()),
        }
    }

    pub(crate) fn emit_binary_expression(
        &mut self,
        left: &ast::Expression,
        operator: &ast::BinaryOperator,
        right: &ast::Expression,
        whole_expr: &ast::Expression,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        match operator {
            ast::BinaryOperator::LogicalAnd => {
                self.emit_short_circuit_logical(left, right, true, &whole_expr.span)
            }
            ast::BinaryOperator::LogicalOr => {
                self.emit_short_circuit_logical(left, right, false, &whole_expr.span)
            }
            ast::BinaryOperator::Assign => {
                // For Index on a non-pointer type, emit __index_set instead of direct store
                if let ast::ExpressionKind::Index { object, index } = left.kind.as_ref() {
                    let object_ty = self.indexed_type(object);
                    if !object_ty.is_some_and(|ty| Self::has_builtin_place_index(&ty)) {
                        self.check_assignment_mutability(left)?;
                        let method_ident = ast::Identifier {
                            name: "__index_set".to_string(),
                            span: left.span,
                        };
                        let call_result = self.emit_recorded_method_call(
                            &left.methods,
                            object,
                            &method_ident,
                            &[(**index).clone(), right.clone()],
                            true,
                            &whole_expr.span,
                        )?;
                        return Ok(call_result.unwrap_or_else(|| {
                            self.context.i32_type().const_zero().as_basic_value_enum()
                        }));
                    }
                }
                self.check_assignment_mutability(left)?;
                let target_place = self.resolve_lvalue_place(left)?;
                let (target_ptr, target_ty) = (target_place.ptr, target_place.ty);
                let projected_state = if self.owner_place(left)?.is_none() {
                    target_place.state
                } else {
                    None
                };
                let value = if let ast::ExpressionKind::Initializer { items } = right.kind.as_ref()
                {
                    self.emit_typed_initializer_value(items, &target_ty, &right.span)?
                } else {
                    let rhs = self.emit_value_with_target(right, Some(&target_ty))?;
                    self.cast_expr_to_ast_type(rhs, Some(right), &target_ty, &right.span)?
                };
                self.transfer_owner_value(right)?;
                // Release the value being overwritten so `x = y` on a
                // Drop-typed x does not leak the old resource (the scope-exit
                // drop then frees the new value). Skipped for literal
                // self-assignment (`x = x`) and unguarded lvalues.
                let is_self_assign = match (left.kind.as_ref(), right.kind.as_ref()) {
                    (ast::ExpressionKind::Identifier(l), ast::ExpressionKind::Identifier(r)) => {
                        l.name == r.name
                    }
                    _ => false,
                };
                if !is_self_assign {
                    if let Some(state) = projected_state {
                        self.emit_borrowed_cleanup(target_ptr, &target_ty, state, left.span)?;
                    } else {
                        self.emit_assignment_pre_drop(left, target_ptr, &target_ty)?;
                    }
                }
                let value = if let Some(slot_info) = self.promoted_ref_slots.get(&target_ptr).copied()
                    && let ast::TypeKind::Reference(reference) = target_ty.kind.as_ref()
                    && reference.is_mutable
                {
                    if is_self_assign {
                        value
                    } else {
                        let clean = self.sanitize_escaping_value(value, &target_ty, left.span)?;
                        let name = match left.kind.as_ref() {
                            ast::ExpressionKind::Identifier(ident) => ident.name.as_str(),
                            _ => "ref",
                        };
                        self.promote_external_mutable_reference(
                            clean,
                            &reference.inner,
                            name,
                            left.span,
                            Some(slot_info),
                        )?
                        .0
                    }
                } else {
                    self.sanitize_escaping_value(value, &target_ty, left.span)?
                };
                if self.lvalue_is_volatile(left) {
                    self.emit_volatile_store(target_ptr, value)?;
                } else {
                    self.store_value(target_ptr, value)?;
                }
                // The incoming value now lives in the target: mark the
                // overwritten field(s) as live so the scope-exit cascade
                // drops them.
                if let Some(state) = projected_state {
                    self.initialize_borrowed_place(target_ptr, &target_ty, state, left.span)?;
                } else {
                    self.mark_assigned(left)?;
                }
                Ok(value)
            }
            ast::BinaryOperator::AddAssign
            | ast::BinaryOperator::SubtractAssign
            | ast::BinaryOperator::MultiplyAssign
            | ast::BinaryOperator::DivideAssign
            | ast::BinaryOperator::ModuloAssign
            | ast::BinaryOperator::BitwiseAndAssign
            | ast::BinaryOperator::BitwiseOrAssign
            | ast::BinaryOperator::BitwiseXorAssign
            | ast::BinaryOperator::LeftShiftAssign
            | ast::BinaryOperator::RightShiftAssign => {
                self.check_assignment_mutability(left)?;
                let bin_op = match operator {
                    ast::BinaryOperator::AddAssign => ast::BinaryOperator::Add,
                    ast::BinaryOperator::SubtractAssign => ast::BinaryOperator::Subtract,
                    ast::BinaryOperator::MultiplyAssign => ast::BinaryOperator::Multiply,
                    ast::BinaryOperator::DivideAssign => ast::BinaryOperator::Divide,
                    ast::BinaryOperator::ModuloAssign => ast::BinaryOperator::Modulo,
                    ast::BinaryOperator::BitwiseAndAssign => ast::BinaryOperator::BitwiseAnd,
                    ast::BinaryOperator::BitwiseOrAssign => ast::BinaryOperator::BitwiseOr,
                    ast::BinaryOperator::BitwiseXorAssign => ast::BinaryOperator::BitwiseXor,
                    ast::BinaryOperator::LeftShiftAssign => ast::BinaryOperator::LeftShift,
                    ast::BinaryOperator::RightShiftAssign => ast::BinaryOperator::RightShift,
                    _ => unreachable!(),
                };
                if let ast::ExpressionKind::Index { object, index } = left.kind.as_ref()
                    && !is_address_of(object)
                    && let Some(object_ty) = self.resolve_argument_type(object)
                    && !matches!(
                        object_ty.kind.as_ref(),
                        ast::TypeKind::Pointer(_)
                            | ast::TypeKind::Array(_)
                            | ast::TypeKind::Tuple(_)
                    )
                {
                    return self.emit_index_compound_assignment(
                        object, index, &object_ty, &bin_op, right, whole_expr, &left.methods,
                    );
                }
                let target_place = self.resolve_lvalue_place(left)?;
                if self.overloads_operator(&bin_op, &target_place.ty, right) {
                    return self.emit_overloaded_compound_assignment(target_place, left, &bin_op, right, whole_expr);
                }
                let (target_ptr, target_ty) = (target_place.ptr, target_place.ty.clone());
                let llvm_ty = self.lower_basic_type(&target_ty)?;
                let lhs = if self.lvalue_is_volatile(left) {
                    self.emit_volatile_load(llvm_ty, target_ptr, "assign.load")?
                } else {
                    self.builder
                        .build_load(llvm_ty, target_ptr, "assign.load")?
                };
                let rhs = self.emit_expression_value(right)?;
                let is_unsigned = type_is_unsigned(&target_ty);
                // A pointer steps by an integer count, which keeps its type.
                let updated = if lhs.is_pointer_value() {
                    self.emit_arith_values(&lhs, &bin_op, &rhs, whole_expr, is_unsigned)?
                } else {
                    if matches!(
                        operator,
                        ast::BinaryOperator::LeftShiftAssign
                            | ast::BinaryOperator::RightShiftAssign
                    ) && lhs.is_int_value()
                        && rhs.is_int_value()
                    {
                        let right_unsigned = self.expression_is_unsigned(right);
                        let is_right =
                            matches!(operator, ast::BinaryOperator::RightShiftAssign);
                        self.emit_shift_check(
                            lhs.into_int_value(),
                            rhs.into_int_value(),
                            right_unsigned,
                            is_right,
                            &whole_expr.span,
                        )?;
                    }
                    let rhs = self.cast_value_to_basic_type(rhs, llvm_ty, &right.span)?;
                    self.emit_arith_values(&lhs, operator, &rhs, whole_expr, is_unsigned)?
                };
                self.emit_assignment_pre_drop(left, target_ptr, &target_ty)?;
                if self.lvalue_is_volatile(left) {
                    self.emit_volatile_store(target_ptr, updated)?;
                } else {
                    self.builder.build_store(target_ptr, updated)?;
                }
                self.mark_assigned(left)?;
                Ok(updated)
            }
            _ => {
                // `&i64 x` reads as its value in `x % 2` (see typeck's
                // `deref_primitive_operand`).
                // `==` and `!=` on two references compare addresses, so there
                // a reference is read through only when compared with a value.
                let equality = matches!(
                    operator,
                    ast::BinaryOperator::Equal | ast::BinaryOperator::NotEqual
                );
                let left_deref = if !equality || self.operand_is_value(right) {
                    self.auto_deref_operand(left)
                } else {
                    None
                };
                let right_deref = if !equality || self.operand_is_value(left) {
                    self.auto_deref_operand(right)
                } else {
                    None
                };
                let left = left_deref.as_ref().unwrap_or(left);
                let right = right_deref.as_ref().unwrap_or(right);
                // The type decides who applies the operator, not a value:
                // evaluating the lhs just to inspect it (then again inside
                // the __add dispatch) ran its side effects twice and leaked
                // the first result (String.from_str(x) + y).
                let overloaded = self
                    .resolve_receiver_type(left)
                    .is_some_and(|ty| self.overloads_operator(operator, &ty, right));
                if overloaded && let Some(method_name) = operator_method_name(operator) {
                    let method_ident = ast::Identifier {
                        name: method_name.to_string(),
                        span: whole_expr.span,
                    };
                    let result = self.emit_recorded_method_call(
                        &whole_expr.methods,
                        left,
                        &method_ident,
                        std::slice::from_ref(right),
                        false,
                        &whole_expr.span,
                    )?;
                    if let Some(val) = result {
                        if !is_comparison(operator) {
                            return Ok(val);
                        }
                        let bool_ty = ast::Type {
                            kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::Bool)),
                            span: whole_expr.span,
                        };
                        return self.convert_operator_result(val, whole_expr, left, &method_ident, right, &bool_ty);
                    }
                    return Err(CodegenError::with_span(
                        format!("operator '{method_name}' is not implemented for struct type"),
                        whole_expr.span,
                    ));
                }

                // For str equality (==, !=), use strcmp instead of pointer comparison
                if matches!(
                    operator,
                    ast::BinaryOperator::Equal | ast::BinaryOperator::NotEqual
                ) && (self.expression_is_str_type(left) || self.expression_is_str_type(right))
                {
                    let lhs = self.emit_expression_value(left)?;
                    let rhs = self.emit_expression_value(right)?;
                    return self.emit_strcmp_comparison(lhs, operator, rhs, &whole_expr.span);
                }
                let mut lhs = self.emit_expression_value(left)?;
                let mut rhs = self.emit_expression_value(right)?;
                // `&x` is a raw pointer here (`&buf[0] + n`), except next to a
                // reference, which it matches as a reference.
                let carrier = self.reference_type().as_basic_type_enum();
                match (lhs.get_type() == carrier, rhs.get_type() == carrier) {
                    (true, false) if is_address_of(left) => lhs = self.reference_data(lhs, left.span)?.into(),
                    (false, true) if is_address_of(right) => rhs = self.reference_data(rhs, right.span)?.into(),
                    _ => {}
                }
                // A float literal takes the other operand's type, as the
                // checker typed it: `f32 x * 3.0` is an f32.
                if let (BasicTypeEnum::FloatType(l), BasicTypeEnum::FloatType(r)) = (lhs.get_type(), rhs.get_type())
                    && l != r
                {
                    match (TypeChecker::is_context_typed_literal(left), TypeChecker::is_context_typed_literal(right)) {
                        (true, false) => lhs = self.cast_value_to_basic_type(lhs, r.into(), &left.span)?,
                        (false, true) => rhs = self.cast_value_to_basic_type(rhs, l.into(), &right.span)?,
                        _ => {}
                    }
                }
                // Pointer arithmetic (p + i, i + p, p - i) keeps the pointer
                // and integer operands at their own types; only numeric and
                // pointer/pointer pairs are normalized to a common type.
                let is_ptr_arith = matches!(
                    operator,
                    ast::BinaryOperator::Add | ast::BinaryOperator::Subtract
                ) && ((lhs.get_type().is_pointer_type()
                    && rhs.get_type().is_int_type())
                    || (lhs.get_type().is_int_type() && rhs.get_type().is_pointer_type()));
                // A shift keeps the value's type and signedness: the amount
                // takes the value's width, so `i8 x >> u16 n` stays an
                // arithmetic i8 shift (#214).
                let is_shift = matches!(
                    operator,
                    ast::BinaryOperator::LeftShift | ast::BinaryOperator::RightShift
                );
                // An integer literal takes the width the checker gave it, so
                // narrow arithmetic (`u8 x + 1`) stays in `u8` instead of
                // silently widening to `i64` in codegen, and `u128` literals
                // stored as negative `i128` bits keep all 128 bits. So does
                // the value of `1 << 100`; its count takes that width below.
                if !is_ptr_arith && (!is_shift || TypeChecker::is_context_typed_literal(whole_expr)) {
                    let coerce_int_literal = |this: &mut Self,
                                              operand: &ast::Expression,
                                              val: BasicValueEnum<'ctx>|
                     -> CodegenResult<BasicValueEnum<'ctx>> {
                        if !val.is_int_value() || !TypeChecker::is_context_typed_literal(operand)
                        {
                            return Ok(val);
                        }
                        let Some(ast_ty) = this.recorded_expr_type(operand) else {
                            return Ok(val);
                        };
                        let Ok(BasicTypeEnum::IntType(target_ty)) = this.lower_basic_type(&ast_ty)
                        else {
                            return Ok(val);
                        };
                        if val.get_type() == target_ty.as_basic_type_enum() {
                            return Ok(val);
                        }
                        let signed = !this.expression_is_unsigned(operand);
                        Ok(this
                            .builder
                            .build_int_cast_sign_flag(
                                val.into_int_value(),
                                target_ty,
                                signed,
                                "lit.width",
                            )?
                            .as_basic_value_enum())
                    };
                    lhs = coerce_int_literal(self, left, lhs)?;
                    if !is_shift {
                        rhs = coerce_int_literal(self, right, rhs)?;
                    }
                }
                if is_shift && lhs.is_int_value() && rhs.is_int_value() {
                    let right_unsigned = self.expression_is_unsigned(right);
                    let is_right = matches!(operator, ast::BinaryOperator::RightShift);
                    self.emit_shift_check(
                        lhs.into_int_value(),
                        rhs.into_int_value(),
                        right_unsigned,
                        is_right,
                        &whole_expr.span,
                    )?;
                }
                if is_shift
                    && lhs.get_type().is_int_type()
                    && rhs.get_type().is_int_type()
                    && lhs.get_type() != rhs.get_type()
                {
                    rhs = self
                        .builder
                        .build_int_cast_sign_flag(
                            rhs.into_int_value(),
                            lhs.get_type().into_int_type(),
                            false,
                            "shift.amount",
                        )?
                        .as_basic_value_enum();
                }
                // Mixed widths meet at the wider operand's type, which decides
                // the signedness: `u8 a < i16 b` compares signed (#214).
                let int_widths = match (lhs.get_type(), rhs.get_type()) {
                    (BasicTypeEnum::IntType(l), BasicTypeEnum::IntType(r)) => {
                        Some((l.get_bit_width(), r.get_bit_width()))
                    }
                    _ => None,
                };
                let wider_operand = match int_widths {
                    Some((l, r)) if !is_shift && l > r => Some(left),
                    Some((l, r)) if !is_shift && l < r => Some(right),
                    _ => None,
                };
                if !is_ptr_arith && rhs.get_type() != lhs.get_type() {
                    if let Some((lhs_w, rhs_w)) = int_widths {
                        // Mixed-width integer comparison (e.g. `buf[i] ==
                        // 'x'`: u8 vs char, or an i32 vs an i64 literal):
                        // widen the narrower operand to the wider type so
                        // values are preserved instead of truncated.
                        if lhs_w < rhs_w {
                            let left_unsigned = self.expression_is_unsigned(left);
                            lhs = self
                                .widen_int_value(
                                    lhs.into_int_value(),
                                    rhs.get_type().into_int_type(),
                                    left_unsigned,
                                    &left.span,
                                )?
                                .as_basic_value_enum();
                        } else if rhs_w < lhs_w {
                            let right_unsigned = self.expression_is_unsigned(right);
                            rhs = self
                                .widen_int_value(
                                    rhs.into_int_value(),
                                    lhs.get_type().into_int_type(),
                                    right_unsigned,
                                    &right.span,
                                )?
                                .as_basic_value_enum();
                        }
                    } else if lhs.get_type().is_int_type() && rhs.get_type().is_float_type() {
                        // Integer with float (`x + 0.5`): the checker typed
                        // the result as the float, so convert the integer
                        // side instead of truncating the float (#214).
                        let unsigned = self.expression_is_unsigned(left);
                        lhs =
                            self.int_operand_to_float(lhs, rhs.get_type(), unsigned, &left.span)?;
                    } else if lhs.get_type().is_float_type() && rhs.get_type().is_int_type() {
                        let unsigned = self.expression_is_unsigned(right);
                        rhs =
                            self.int_operand_to_float(rhs, lhs.get_type(), unsigned, &right.span)?;
                    } else if lhs.get_type().is_float_type()
                        && rhs.get_type().is_float_type()
                        && lhs.get_type().into_float_type().get_bit_width()
                            < rhs.get_type().into_float_type().get_bit_width()
                    {
                        // Float widening (f32 with f64) goes to the wider one.
                        lhs = self.cast_value_to_basic_type(lhs, rhs.get_type(), &left.span)?;
                    } else {
                        rhs = self.cast_value_to_basic_type(rhs, lhs.get_type(), &right.span)?;
                    }
                }
                let is_unsigned = match wider_operand {
                    Some(operand) => self.expression_is_unsigned(operand),
                    None => self.expression_is_unsigned(left),
                };
                self.emit_binary_values(&lhs, operator, &rhs, whole_expr, is_unsigned)
            }
        }
    }

    /// Whether `ty`, or what it refers to, is of a type whose methods are its
    /// operators. Numbers, `str`, raw pointers and unit enums have them built in.
    pub(crate) fn defines_operators(&self, ty: &ast::Type) -> bool {
        match ty.kind.as_ref() {
            ast::TypeKind::Reference(reference) => self.defines_operators(&reference.inner),
            ast::TypeKind::Slice(_) | ast::TypeKind::Array(_) | ast::TypeKind::Tuple(_) => true,
            ast::TypeKind::Named(named) => {
                let key = Self::named_type_key(named);
                self.struct_fields.contains_key(&key)
                    || self.struct_fields.contains_key(&named.path[0].name)
                    || self.enum_payload_layouts.contains_key(&key)
            }
            _ => false,
        }
    }

    /// Whether a method of `left`, the type of the left operand, is the
    /// `operator`. `==` and `!=` between references compare addresses.
    pub(crate) fn overloads_operator(
        &mut self,
        operator: &ast::BinaryOperator,
        left: &ast::Type,
        right: &ast::Expression,
    ) -> bool {
        let may_be_identity = matches!(left.kind.as_ref(), ast::TypeKind::Reference(_))
            && matches!(operator, ast::BinaryOperator::Equal | ast::BinaryOperator::NotEqual);
        self.defines_operators(left) && (!may_be_identity || self.operand_is_value(right))
    }

    /// `left operator= right` with the operator's method. `place` is where `left`
    /// is, which this does not evaluate again.
    fn emit_overloaded_compound_assignment(
        &mut self,
        place: super::reference::ResolvedPlace<'ctx>,
        left: &ast::Expression,
        operator: &ast::BinaryOperator,
        right: &ast::Expression,
        whole_expr: &ast::Expression,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let Some(method_name) = operator_method_name(operator) else {
            return Err(CodegenError::with_span("operator not found for this type", whole_expr.span));
        };
        let method = ast::Identifier { name: method_name.to_string(), span: whole_expr.span };
        // `a += b` on an `&mut M` works on what `a` refers to.
        let reference = match place.ty.kind.as_ref() {
            ast::TypeKind::Reference(_) => {
                let ty = self.lower_basic_type(&place.ty)?;
                Some(self.load_place(left, ty, place.ptr, "assign.reference")?)
            }
            _ => None,
        };
        let referent = reference.map(|_| dereferenced(left));
        let left = referent.as_ref().unwrap_or(left);
        let place = self.dereference_reference_place(place, left.span)?;
        let (target_ptr, target_ty) = (place.ptr, place.ty.clone());
        // A place behind a reference keeps its state with its owner.
        let borrowed_state = if self.owner_place(left)?.is_none() { place.state } else { None };
        let llvm_ty = self.lower_basic_type(&target_ty)?;
        let current = self.load_place(left, llvm_ty, target_ptr, "assign.load")?;
        let result = self
            .emit_method_call_with_values(
                CalledMethod::Checked(&whole_expr.methods),
                left,
                &method,
                std::slice::from_ref(right),
                false,
                &whole_expr.span,
                Some((place, current)),
            )?
            .ok_or_else(|| CodegenError::with_span("operator returned void", whole_expr.span))?;
        let updated = self.convert_operator_result(result, whole_expr, left, &method, right, &target_ty)?;
        let signature = self.operator_signature(whole_expr, left, &method, right)?;
        let takes_value = signature.is_some_and(|signature| signature.params.first().is_some_and(|ty| !is_address_type(ty)));
        match borrowed_state {
            // The method has dropped the old value already.
            Some(_) if takes_value => {}
            Some(state) => self.emit_borrowed_cleanup(target_ptr, &target_ty, state, left.span)?,
            None => self.emit_assignment_pre_drop(left, target_ptr, &target_ty)?,
        }
        if self.lvalue_is_volatile(left) {
            self.emit_volatile_store(target_ptr, updated)?;
        } else {
            self.store_value(target_ptr, updated)?;
        }
        match borrowed_state {
            Some(state) => self.initialize_borrowed_place(target_ptr, &target_ty, state, left.span)?,
            None => self.mark_assigned(left)?,
        }
        Ok(reference.unwrap_or(updated))
    }

    /// Converts an integer operand to the float type of the other operand,
    /// honouring its signedness (`u32 + 0.5` must not read a large value as
    /// negative).
    fn int_operand_to_float(
        &mut self,
        value: BasicValueEnum<'ctx>,
        float_ty: BasicTypeEnum<'ctx>,
        unsigned: bool,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let int_val = value.into_int_value();
        if unsigned && int_val.get_type().get_bit_width() < 128 {
            return built(
                self.builder.build_unsigned_int_to_float(
                    int_val,
                    float_ty.into_float_type(),
                    "cast.u2f",
                ),
                "unsigned float cast failed",
                *span,
            );
        }
        self.cast_value_to_basic_type(value, float_ty, span)
    }

    /// `*operand` when `operand` is a reference to a number, `char` or `bool`,
    /// which binary operators read by value.
    fn auto_deref_operand(&mut self, operand: &ast::Expression) -> Option<ast::Expression> {
        // `&x` is an address, not a value to read through; `&r` of a
        // reference reborrows it.
        if let ast::ExpressionKind::Reference { expression, .. } = operand.kind.as_ref() {
            if super::symbols::refers_to_reference(operand) {
                return None;
            }
            return self.auto_deref_operand(expression);
        }
        let ty = self.resolve_receiver_type(operand)?;
        let ast::TypeKind::Reference(reference) = ty.kind.as_ref() else {
            return None;
        };
        let ast::TypeKind::Primitive(primitive) = reference.inner.kind.as_ref() else {
            return None;
        };
        if matches!(
            primitive,
            ast::PrimitiveType::Str | ast::PrimitiveType::Void
        ) {
            return None;
        }
        Some(dereferenced(operand))
    }

    /// True when `operand` is known to be neither a reference nor a pointer.
    fn operand_is_value(&mut self, operand: &ast::Expression) -> bool {
        if matches!(operand.kind.as_ref(), ast::ExpressionKind::Literal(_)) {
            return true;
        }
        self.resolve_receiver_type(operand).is_some_and(|ty| {
            !matches!(
                ty.kind.as_ref(),
                ast::TypeKind::Reference(_) | ast::TypeKind::Pointer(_)
            )
        })
    }

    /// Check whether an expression evaluates to `str` type.
    /// Handles the most common expression forms; returns `false` for unhandled kinds
    /// (falling back to standard pointer comparison in those cases).
    pub(crate) fn expression_is_str_type(&mut self, expr: &ast::Expression) -> bool {
        let str_ty = ast::TypeKind::Primitive(ast::PrimitiveType::Str);
        if let ast::ExpressionKind::Literal(ast::Literal::String(_)) = expr.kind.as_ref() {
            return true;
        }
        self.resolve_receiver_type(expr)
            .is_some_and(|ty| *ty.kind == str_ty)
    }

    /// Determine whether an expression evaluates to an unsigned integer type.
    /// Used to pick unsigned LLVM compare predicates (ULT/UGT/ULE/UGE) and
    /// zero-extending casts.
    pub(crate) fn expression_is_unsigned(&mut self, expr: &ast::Expression) -> bool {
        // The shape of `0 + x` or `c ? 0 : x` starts with the literal, whose own
        // type says nothing about `x`.
        self.recorded_integer_type(expr)
            .or_else(|| self.resolve_receiver_type(expr))
            .is_some_and(|ty| type_is_unsigned(&ty))
    }

    /// Emit `strcmp(left, right)` and compare the result against zero.
    /// Used for `str == str` and `str != str` comparisons.
    ///
    /// If either operand is a null pointer, falls back to pointer equality
    /// (null check semantics like `other == (str)0`).
    pub(crate) fn emit_strcmp_comparison(
        &mut self,
        lhs: BasicValueEnum<'ctx>,
        operator: &ast::BinaryOperator,
        rhs: BasicValueEnum<'ctx>,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        // Both values must be pointers (str is ptr_type)
        let (BasicValueEnum::PointerValue(lhs_ptr), BasicValueEnum::PointerValue(rhs_ptr)) =
            (lhs, rhs)
        else {
            return Err(CodegenError::with_span(
                "strcmp requires pointer operands",
                *span,
            ));
        };

        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for strcmp"))?;
        let i1_ty = self.context.bool_type();
        let i32_ty = self.context.i32_type();
        let i64_ty = self.context.i64_type();
        let ptr_ty = self.context.ptr_type(AddressSpace::default());

        // Declare strcmp if not already present: int strcmp(const char*, const char*)
        let strcmp_ty = i32_ty.fn_type(&[ptr_ty.into(), ptr_ty.into()], false);
        let strcmp_fn = self
            .module
            .get_function("strcmp")
            .unwrap_or_else(|| self.module.add_function("strcmp", strcmp_ty, None));

        // Check: if lhs_ptr == null || rhs_ptr == null → use pointer equality
        let lhs_is_null = self.builder.build_is_null(lhs_ptr, "strcmp.lhs_null")?;
        let rhs_is_null = self.builder.build_is_null(rhs_ptr, "strcmp.rhs_null")?;
        let any_null = self
            .builder
            .build_or(lhs_is_null, rhs_is_null, "strcmp.any_null")?;

        // Create blocks: then compare pointers, else call strcmp, merge
        let ptr_cmp_bb = self.context.append_basic_block(function, "strcmp.ptr");
        let strcmp_bb = self.context.append_basic_block(function, "strcmp.call");
        let merge_bb = self.context.append_basic_block(function, "strcmp.merge");

        self.builder
            .build_conditional_branch(any_null, ptr_cmp_bb, strcmp_bb)?;

        // Block 1: pointer comparison
        self.builder.position_at_end(ptr_cmp_bb);
        let ptr_pred = match operator {
            ast::BinaryOperator::Equal => IntPredicate::EQ,
            ast::BinaryOperator::NotEqual => IntPredicate::NE,
            _ => unreachable!(),
        };
        let lhs_int = self
            .builder
            .build_ptr_to_int(lhs_ptr, i64_ty, "strcmp.ptr.lhs")?;
        let rhs_int = self
            .builder
            .build_ptr_to_int(rhs_ptr, i64_ty, "strcmp.ptr.rhs")?;
        let ptr_result =
            self.builder
                .build_int_compare(ptr_pred, lhs_int, rhs_int, "strcmp.ptr.cmp")?;
        let ptr_result_bb = self
            .builder
            .get_insert_block()
            .ok_or_else(|| CodegenError::new("missing ptr cmp block"))?;
        self.builder.build_unconditional_branch(merge_bb)?;

        // Block 2: strcmp call
        self.builder.position_at_end(strcmp_bb);
        let call_result =
            self.builder
                .build_call(strcmp_fn, &[lhs_ptr.into(), rhs_ptr.into()], "strcmp")?;
        let result_val = call_result
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::new("strcmp returned void"))?;
        let result_int = result_val.into_int_value();

        // Compare strcmp result against 0
        let zero = i32_ty.const_zero();
        let cmp = self
            .builder
            .build_int_compare(ptr_pred, result_int, zero, "strcmp.cmp")?;
        let strcmp_result_bb = self
            .builder
            .get_insert_block()
            .ok_or_else(|| CodegenError::new("missing strcmp block"))?;
        self.builder.build_unconditional_branch(merge_bb)?;

        // Merge block: phi node for the result
        self.builder.position_at_end(merge_bb);
        let phi = self.builder.build_phi(i1_ty, "strcmp.result")?;
        phi.add_incoming(&[(&ptr_result, ptr_result_bb), (&cmp, strcmp_result_bb)]);
        Ok(phi.as_basic_value().as_basic_value_enum())
    }

    /// Emits short-circuiting `&&` / `||` semantics with explicit control flow.
    ///
    /// - `&&`: false short-circuits directly to `logic.cont`
    /// - `||`: true short-circuits directly to `logic.cont`
    ///
    /// A PHI in `logic.cont` merges the short-circuit constant and RHS result.
    pub(crate) fn emit_short_circuit_logical(
        &mut self,
        left: &ast::Expression,
        right: &ast::Expression,
        is_and: bool,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for logical expression"))?;

        let lhs_value = self.emit_expression_value(left)?;
        let lhs_bool = self.emit_as_bool(&lhs_value, &left.span)?;
        let lhs_block = self
            .builder
            .get_insert_block()
            .ok_or_else(|| CodegenError::new("builder is not positioned in a basic block"))?;

        let rhs_bb = self.context.append_basic_block(function, "logic.rhs");
        let cont_bb = self.context.append_basic_block(function, "logic.cont");

        if is_and {
            self.builder
                .build_conditional_branch(lhs_bool, rhs_bb, cont_bb)?;
        } else {
            self.builder
                .build_conditional_branch(lhs_bool, cont_bb, rhs_bb)?;
        }

        self.builder.position_at_end(rhs_bb);
        let rhs_value = self.emit_expression_value(right)?;
        let rhs_bool = self.emit_as_bool(&rhs_value, &right.span)?;
        let rhs_end = self
            .builder
            .get_insert_block()
            .ok_or_else(|| CodegenError::new("missing rhs insertion block"))?;
        let rhs_terminated = rhs_end.get_terminator().is_some();
        if !rhs_terminated {
            self.builder.build_unconditional_branch(cont_bb)?;
        }

        self.builder.position_at_end(cont_bb);
        let phi = self
            .builder
            .build_phi(self.context.bool_type(), "logic.phi")?;

        let short_const = self
            .context
            .bool_type()
            .const_int(u64::from(!is_and), false);
        let mut incoming: Vec<(
            &dyn BasicValue<'ctx>,
            inkwell::basic_block::BasicBlock<'ctx>,
        )> = vec![(&short_const, lhs_block)];

        if !rhs_terminated {
            incoming.push((&rhs_bool, rhs_end));
        }

        if incoming.len() < 2 {
            return Err(CodegenError::with_span(
                "logical expression has no value-producing rhs path",
                *span,
            ));
        }

        phi.add_incoming(&incoming);
        Ok(phi.as_basic_value())
    }

    pub(crate) fn emit_arith_values(
        &mut self,
        lhs: &BasicValueEnum<'ctx>,
        operator: &ast::BinaryOperator,
        rhs: &BasicValueEnum<'ctx>,
        whole_expr: &ast::Expression,
        is_unsigned: bool,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        // Pointer arithmetic: p + i, i + p, p - i. The offset is scaled by
        // the pointee size via GEP; str pointers step in bytes. Uses plain
        // (non-inbounds) GEP so p - n beyond the object stays defined.
        if matches!(
            operator,
            ast::BinaryOperator::Add | ast::BinaryOperator::Subtract
        ) {
            let (left_ast, right_ast) = match whole_expr.kind.as_ref() {
                ast::ExpressionKind::Binary { left, right, .. } => (left.as_ref(), right.as_ref()),
                _ => (whole_expr, whole_expr),
            };
            if let (BasicValueEnum::PointerValue(ptr), BasicValueEnum::IntValue(offset)) =
                (lhs, rhs)
            {
                let offset = self.pointer_offset(right_ast, *offset)?;
                return self.emit_pointer_arith(*ptr, offset, operator, left_ast);
            }
            if *operator == ast::BinaryOperator::Add
                && let (BasicValueEnum::IntValue(offset), BasicValueEnum::PointerValue(ptr)) =
                    (lhs, rhs)
            {
                let offset = self.pointer_offset(left_ast, *offset)?;
                return self.emit_pointer_arith(*ptr, offset, operator, right_ast);
            }
        }
        match (lhs, rhs) {
            (BasicValueEnum::IntValue(lhs), BasicValueEnum::IntValue(rhs)) => {
                let remainder = matches!(
                    operator,
                    ast::BinaryOperator::Modulo | ast::BinaryOperator::ModuloAssign
                );
                if remainder
                    || matches!(
                        operator,
                        ast::BinaryOperator::Divide | ast::BinaryOperator::DivideAssign
                    )
                {
                    self.emit_division_check(*lhs, *rhs, is_unsigned, remainder, &whole_expr.span)?;
                }
                // 128-bit mul/div/rem: route through the std compiler-rt
                // helpers (see call_rt_helper — LLVM's implicit RTLIB
                // lowering disagrees with the std definitions on Win64).
                // Add/sub are inline on both platforms.
                if lhs.get_type().get_bit_width() == 128 {
                    let helper = match operator {
                        ast::BinaryOperator::Multiply | ast::BinaryOperator::MultiplyAssign => {
                            Some("__multi3")
                        }
                        ast::BinaryOperator::Divide | ast::BinaryOperator::DivideAssign => {
                            Some(if is_unsigned { "__udivti3" } else { "__divti3" })
                        }
                        ast::BinaryOperator::Modulo | ast::BinaryOperator::ModuloAssign => {
                            Some(if is_unsigned { "__umodti3" } else { "__modti3" })
                        }
                        _ => None,
                    };
                    if let Some(name) = helper {
                        return Ok(self
                            .call_wide_int_helper(name, *lhs, *rhs, &whole_expr.span)?
                            .into());
                    }
                }
                let value = match operator {
                    ast::BinaryOperator::Add | ast::BinaryOperator::AddAssign => {
                        self.builder.build_int_add(*lhs, *rhs, "iadd")?
                    }
                    ast::BinaryOperator::Subtract | ast::BinaryOperator::SubtractAssign => {
                        self.builder.build_int_sub(*lhs, *rhs, "isub")?
                    }
                    ast::BinaryOperator::Multiply | ast::BinaryOperator::MultiplyAssign => {
                        self.builder.build_int_mul(*lhs, *rhs, "imul")?
                    }
                    ast::BinaryOperator::Divide | ast::BinaryOperator::DivideAssign => {
                        // Signed vs unsigned division matters once the high bit
                        // is set (e.g. u64::MAX / 10 must not be -1 / 10).
                        if is_unsigned {
                            self.builder.build_int_unsigned_div(*lhs, *rhs, "idiv")?
                        } else {
                            self.builder.build_int_signed_div(*lhs, *rhs, "idiv")?
                        }
                    }
                    ast::BinaryOperator::Modulo | ast::BinaryOperator::ModuloAssign => {
                        if is_unsigned {
                            self.builder.build_int_unsigned_rem(*lhs, *rhs, "irem")?
                        } else {
                            self.builder.build_int_signed_rem(*lhs, *rhs, "irem")?
                        }
                    }
                    ast::BinaryOperator::BitwiseAnd | ast::BinaryOperator::BitwiseAndAssign => {
                        self.builder.build_and(*lhs, *rhs, "band")?
                    }
                    ast::BinaryOperator::BitwiseOr | ast::BinaryOperator::BitwiseOrAssign => {
                        self.builder.build_or(*lhs, *rhs, "bor")?
                    }
                    ast::BinaryOperator::BitwiseXor | ast::BinaryOperator::BitwiseXorAssign => {
                        self.builder.build_xor(*lhs, *rhs, "bxor")?
                    }
                    ast::BinaryOperator::LeftShift | ast::BinaryOperator::LeftShiftAssign => {
                        self.builder.build_left_shift(*lhs, *rhs, "shl")?
                    }
                    ast::BinaryOperator::RightShift | ast::BinaryOperator::RightShiftAssign => self
                        .builder
                        .build_right_shift(*lhs, *rhs, !is_unsigned, "shr")?,
                    _ => {
                        return Err(CodegenError::with_span(
                            "unsupported arithmetic operation",
                            whole_expr.span,
                        ));
                    }
                };
                Ok(value.as_basic_value_enum())
            }
            (BasicValueEnum::FloatValue(lhs), BasicValueEnum::FloatValue(rhs)) => {
                let value = match operator {
                    ast::BinaryOperator::Add | ast::BinaryOperator::AddAssign => {
                        self.builder.build_float_add(*lhs, *rhs, "fadd")?
                    }
                    ast::BinaryOperator::Subtract | ast::BinaryOperator::SubtractAssign => {
                        self.builder.build_float_sub(*lhs, *rhs, "fsub")?
                    }
                    ast::BinaryOperator::Multiply | ast::BinaryOperator::MultiplyAssign => {
                        self.builder.build_float_mul(*lhs, *rhs, "fmul")?
                    }
                    ast::BinaryOperator::Divide | ast::BinaryOperator::DivideAssign => {
                        self.builder.build_float_div(*lhs, *rhs, "fdiv")?
                    }
                    ast::BinaryOperator::Modulo | ast::BinaryOperator::ModuloAssign => {
                        let ty = lhs.get_type();
                        let helper = if ty == self.context.f64_type() {
                            Some("__silver_fmod")
                        } else if ty == self.context.f32_type() {
                            Some("__silver_fmodf")
                        } else if ty == self.context.x86_f80_type() {
                            if !self.is_x86_64_target() {
                                return Err(CodegenError::with_span(
                                    "`f80` remainder (`%`) is only supported on x86-64 targets",
                                    whole_expr.span,
                                ));
                            }
                            Some("__silver_fmodl")
                        } else {
                            None
                        };
                        if let Some(name) = helper {
                            let basic = ty.as_basic_type_enum();
                            let result = self.call_rt_helper(
                                name,
                                &[basic, basic],
                                Some(basic),
                                &[lhs.as_basic_value_enum(), rhs.as_basic_value_enum()],
                                &whole_expr.span,
                            )?;
                            result
                                .ok_or_else(|| {
                                    CodegenError::with_span(
                                        format!("{name} returned no value"),
                                        whole_expr.span,
                                    )
                                })?
                                .into_float_value()
                        } else {
                            self.builder.build_float_rem(*lhs, *rhs, "frem")?
                        }
                    }
                    _ => {
                        return Err(CodegenError::with_span(
                            "unsupported float arithmetic operation",
                            whole_expr.span,
                        ));
                    }
                };
                Ok(value.as_basic_value_enum())
            }
            _ => Err(CodegenError::with_span(
                "binary arithmetic requires matching numeric types",
                whole_expr.span,
            )),
        }
    }

    /// `value` of the integer `expr` as an i64 element count. LLVM reads a
    /// narrower index as signed, so a `u8` of 200 has to be widened first.
    pub(crate) fn pointer_offset(
        &mut self,
        expr: &ast::Expression,
        value: inkwell::values::IntValue<'ctx>,
    ) -> CodegenResult<inkwell::values::IntValue<'ctx>> {
        let i64_ty = self.context.i64_type();
        if value.get_type().get_bit_width() > 64 {
            return Ok(self.builder.build_int_truncate(value, i64_ty, "ptr.count")?);
        }
        let unsigned = self.expression_is_unsigned(expr);
        self.widen_int_value(value, i64_ty, unsigned, &expr.span)
    }

    /// Lower pointer arithmetic `ptr +/- offset` (scaled by the pointee
    /// size). The pointer expression's type drives the element width; `str`
    /// steps in bytes.
    fn emit_pointer_arith(
        &mut self,
        ptr: inkwell::values::PointerValue<'ctx>,
        offset: inkwell::values::IntValue<'ctx>,
        operator: &ast::BinaryOperator,
        pointer_expr: &ast::Expression,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let element_ty = self.pointer_arith_element_type(pointer_expr)?;
        let index = if *operator == ast::BinaryOperator::Subtract {
            self.builder.build_int_neg(offset, "ptr.back")?
        } else {
            offset
        };
        let gep = unsafe {
            self.builder
                .build_gep(element_ty, ptr, &[index], "ptr.offset")?
        };
        Ok(gep.as_basic_value_enum())
    }

    /// LLVM element type for pointer arithmetic on `expr` (the pointer side
    /// of p + i): the pointee type, or i8 for str.
    fn pointer_arith_element_type(
        &mut self,
        pointer_expr: &ast::Expression,
    ) -> CodegenResult<BasicTypeEnum<'ctx>> {
        if let Some(ty) = self.resolve_receiver_type(pointer_expr) {
            match ty.kind.as_ref() {
                ast::TypeKind::Pointer(pointer) => {
                    return self.lower_basic_type(&pointer.inner);
                }
                ast::TypeKind::Reference(reference) => {
                    return self.lower_basic_type(&reference.inner);
                }
                ast::TypeKind::Primitive(ast::PrimitiveType::Str) => {
                    return Ok(self.context.i8_type().into());
                }
                _ => {}
            }
        }
        // Fall back to byte steps when the type cannot be resolved.
        Ok(self.context.i8_type().into())
    }

    pub(crate) fn emit_binary_values(
        &mut self,
        lhs: &BasicValueEnum<'ctx>,
        operator: &ast::BinaryOperator,
        rhs: &BasicValueEnum<'ctx>,
        whole_expr: &ast::Expression,
        is_unsigned: bool,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        match operator {
            ast::BinaryOperator::Add
            | ast::BinaryOperator::Subtract
            | ast::BinaryOperator::Multiply
            | ast::BinaryOperator::Divide
            | ast::BinaryOperator::Modulo => {
                self.emit_arith_values(lhs, operator, rhs, whole_expr, is_unsigned)
            }
            ast::BinaryOperator::Equal
            | ast::BinaryOperator::NotEqual
            | ast::BinaryOperator::Less
            | ast::BinaryOperator::Greater
            | ast::BinaryOperator::LessEqual
            | ast::BinaryOperator::GreaterEqual => {
                self.emit_compare_values(lhs, operator, rhs, whole_expr, is_unsigned)
            }
            ast::BinaryOperator::LogicalAnd | ast::BinaryOperator::LogicalOr => {
                let lhs_bool = self.emit_as_bool(lhs, &whole_expr.span)?;
                let rhs_bool = self.emit_as_bool(rhs, &whole_expr.span)?;
                let value = if matches!(operator, ast::BinaryOperator::LogicalAnd) {
                    self.builder.build_and(lhs_bool, rhs_bool, "land")?
                } else {
                    self.builder.build_or(lhs_bool, rhs_bool, "lor")?
                };
                Ok(value.as_basic_value_enum())
            }
            ast::BinaryOperator::BitwiseAnd
            | ast::BinaryOperator::BitwiseOr
            | ast::BinaryOperator::BitwiseXor
            | ast::BinaryOperator::LeftShift
            | ast::BinaryOperator::RightShift => {
                let what = match operator {
                    ast::BinaryOperator::BitwiseAnd => "bitwise and",
                    ast::BinaryOperator::BitwiseOr => "bitwise or",
                    ast::BinaryOperator::BitwiseXor => "bitwise xor",
                    ast::BinaryOperator::LeftShift => "left shift",
                    _ => "right shift",
                };
                if !lhs.is_int_value() || !rhs.is_int_value() {
                    return Err(CodegenError::with_span(
                        format!("{what} requires integer operands"),
                        whole_expr.span,
                    ));
                }
                self.emit_arith_values(lhs, operator, rhs, whole_expr, is_unsigned)
            }
            _ => Err(CodegenError::with_span(
                format!(
                    "binary operator {:?} is not supported for these operand types",
                    operator
                ),
                whole_expr.span,
            )),
        }
    }

    pub(crate) fn emit_compare_values(
        &mut self,
        lhs: &BasicValueEnum<'ctx>,
        operator: &ast::BinaryOperator,
        rhs: &BasicValueEnum<'ctx>,
        whole_expr: &ast::Expression,
        is_unsigned: bool,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        match (lhs, rhs) {
            (BasicValueEnum::IntValue(lhs), BasicValueEnum::IntValue(rhs)) => {
                use IntPredicate::{EQ, NE, SGE, SGT, SLE, SLT, UGE, UGT, ULE, ULT};
                let (signed, unsigned) = match operator {
                    ast::BinaryOperator::Equal => (EQ, EQ),
                    ast::BinaryOperator::NotEqual => (NE, NE),
                    ast::BinaryOperator::Less => (SLT, ULT),
                    ast::BinaryOperator::Greater => (SGT, UGT),
                    ast::BinaryOperator::LessEqual => (SLE, ULE),
                    ast::BinaryOperator::GreaterEqual => (SGE, UGE),
                    _ => {
                        return Err(CodegenError::with_span(
                            "unsupported integer comparison",
                            whole_expr.span,
                        ));
                    }
                };
                let pred = if is_unsigned { unsigned } else { signed };
                let value = self.builder.build_int_compare(pred, *lhs, *rhs, "icmp")?;
                Ok(value.as_basic_value_enum())
            }
            (BasicValueEnum::FloatValue(lhs), BasicValueEnum::FloatValue(rhs)) => {
                let value = match operator {
                    ast::BinaryOperator::Equal | ast::BinaryOperator::NotEqual => {
                        // `expr.compare`: floating-point equality is reflexive
                        // (NaN == NaN is true, NaN != NaN is false) and != is !(==).
                        let oeq = self.builder.build_float_compare(
                            FloatPredicate::OEQ,
                            *lhs,
                            *rhs,
                            "fcmp.oeq",
                        )?;
                        let lhs_nan = self.builder.build_float_compare(
                            FloatPredicate::UNO,
                            *lhs,
                            *lhs,
                            "fcmp.lnan",
                        )?;
                        let rhs_nan = self.builder.build_float_compare(
                            FloatPredicate::UNO,
                            *rhs,
                            *rhs,
                            "fcmp.rnan",
                        )?;
                        let both_nan = self.builder.build_and(lhs_nan, rhs_nan, "fcmp.bothnan")?;
                        let eq = self.builder.build_or(oeq, both_nan, "fcmp.eq")?;
                        if *operator == ast::BinaryOperator::NotEqual {
                            self.builder.build_not(eq, "fcmp.ne")?
                        } else {
                            eq
                        }
                    }
                    ast::BinaryOperator::Less => {
                        self.builder
                            .build_float_compare(FloatPredicate::OLT, *lhs, *rhs, "fcmp")?
                    }
                    ast::BinaryOperator::Greater => {
                        self.builder
                            .build_float_compare(FloatPredicate::OGT, *lhs, *rhs, "fcmp")?
                    }
                    ast::BinaryOperator::LessEqual => {
                        self.builder
                            .build_float_compare(FloatPredicate::OLE, *lhs, *rhs, "fcmp")?
                    }
                    ast::BinaryOperator::GreaterEqual => {
                        self.builder
                            .build_float_compare(FloatPredicate::OGE, *lhs, *rhs, "fcmp")?
                    }
                    _ => {
                        return Err(CodegenError::with_span(
                            "unsupported float comparison",
                            whole_expr.span,
                        ));
                    }
                };
                Ok(value.as_basic_value_enum())
            }
            (BasicValueEnum::PointerValue(lhs), BasicValueEnum::PointerValue(rhs)) => {
                let pred = match operator {
                    ast::BinaryOperator::Equal => IntPredicate::EQ,
                    ast::BinaryOperator::NotEqual => IntPredicate::NE,
                    _ => {
                        return Err(CodegenError::with_span(
                            "pointer comparisons only support == and !=",
                            whole_expr.span,
                        ));
                    }
                };
                let intptr = self.context.i64_type();
                let lhs_int = self.builder.build_ptr_to_int(*lhs, intptr, "pcmp.lhs")?;
                let rhs_int = self.builder.build_ptr_to_int(*rhs, intptr, "pcmp.rhs")?;
                let value = self
                    .builder
                    .build_int_compare(pred, lhs_int, rhs_int, "pcmp")?;
                Ok(value.as_basic_value_enum())
            }
            (BasicValueEnum::StructValue(lhs), BasicValueEnum::StructValue(rhs))
                if matches!(
                    operator,
                    ast::BinaryOperator::Equal | ast::BinaryOperator::NotEqual
                ) =>
            {
                let (reference_operands, function_operands) =
                    if let ast::ExpressionKind::Binary { left, right, .. } =
                        whole_expr.kind.as_ref()
                    {
                        let left_ty = self.resolve_argument_type(left);
                        let right_ty = self.resolve_argument_type(right);
                        let refs = left_ty
                            .as_ref()
                            .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)))
                            && right_ty.as_ref().is_some_and(|ty| {
                                matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_))
                            });
                        let funcs = left_ty
                            .as_ref()
                            .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Function(_)))
                            && right_ty.as_ref().is_some_and(|ty| {
                                matches!(ty.kind.as_ref(), ast::TypeKind::Function(_))
                            });
                        (refs, funcs)
                    } else {
                        (false, false)
                    };
                if reference_operands {
                    let lhs_data = self.extract_field(*lhs, 0, "reference.cmp.lhs")?;
                    let rhs_data = self.extract_field(*rhs, 0, "reference.cmp.rhs")?;
                    return self.emit_compare_values(
                        &lhs_data,
                        operator,
                        &rhs_data,
                        whole_expr,
                        is_unsigned,
                    );
                }
                if function_operands {
                    let lhs_int = self.extract_field(*lhs, 0, "fn.cmp.lhs.internal")?;
                    let rhs_int = self.extract_field(*rhs, 0, "fn.cmp.rhs.internal")?;
                    let lhs_for = self.extract_field(*lhs, 1, "fn.cmp.lhs.foreign")?;
                    let rhs_for = self.extract_field(*rhs, 1, "fn.cmp.rhs.foreign")?;
                    let eq_int = self
                        .emit_compare_values(
                            &lhs_int,
                            &ast::BinaryOperator::Equal,
                            &rhs_int,
                            whole_expr,
                            is_unsigned,
                        )?
                        .into_int_value();
                    let eq_for = self
                        .emit_compare_values(
                            &lhs_for,
                            &ast::BinaryOperator::Equal,
                            &rhs_for,
                            whole_expr,
                            is_unsigned,
                        )?
                        .into_int_value();
                    let both_eq = self.builder.build_and(eq_int, eq_for, "fn.cmp.eq")?;
                    let result = if *operator == ast::BinaryOperator::NotEqual {
                        self.builder.build_not(both_eq, "fn.cmp.ne")?
                    } else {
                        both_eq
                    };
                    return Ok(result.as_basic_value_enum());
                }
                return Err(CodegenError::with_span(
                    "comparison requires matching numeric types",
                    whole_expr.span,
                ));
            }
            _ => Err(CodegenError::with_span(
                "comparison requires matching numeric types",
                whole_expr.span,
            )),
        }
    }

    pub(crate) fn emit_as_bool(
        &mut self,
        value: &BasicValueEnum<'ctx>,
        span: &Span,
    ) -> CodegenResult<inkwell::values::IntValue<'ctx>> {
        match value {
            BasicValueEnum::IntValue(v) => {
                if v.get_type().get_bit_width() == 1 {
                    Ok(*v)
                } else {
                    let zero = v.get_type().const_zero();
                    self.builder
                        .build_int_compare(IntPredicate::NE, *v, zero, "tobool")
                        .map_err(|e| CodegenError::new(format!("int-to-bool failed: {e}")))
                }
            }
            BasicValueEnum::FloatValue(v) => {
                let zero = v.get_type().const_zero();
                self.builder
                    .build_float_compare(FloatPredicate::UNE, *v, zero, "tobool")
                    .map_err(|e| CodegenError::new(format!("float-to-bool failed: {e}")))
            }
            _ => Err(CodegenError::with_span(
                "expression cannot be used as a boolean condition",
                *span,
            )),
        }
    }

    /// Stops the program before a division that has no result. LLVM leaves
    /// such a division undefined, so it must never run.
    fn emit_division_check(
        &mut self,
        lhs: inkwell::values::IntValue<'ctx>,
        rhs: inkwell::values::IntValue<'ctx>,
        is_unsigned: bool,
        remainder: bool,
        span: &Span,
    ) -> CodegenResult<()> {
        let ty = rhs.get_type();
        let zero = self.builder.build_int_compare(IntPredicate::EQ, rhs, ty.const_zero(), "div.zero")?;
        let kind = u64::from(is_unsigned) | u64::from(remainder) << 1;
        self.emit_division_stop(zero, lhs, !is_unsigned, kind, span)?;
        if is_unsigned {
            return Ok(());
        }
        let minus_one = ty.const_all_ones();
        let lowest = Self::signed_min_const(ty);
        let by_minus_one = self.builder.build_int_compare(IntPredicate::EQ, rhs, minus_one, "div.neg1")?;
        let is_lowest = self.builder.build_int_compare(IntPredicate::EQ, lhs, lowest, "div.min")?;
        let overflows = self.builder.build_and(by_minus_one, is_lowest, "div.overflow")?;
        self.emit_division_stop(overflows, lhs, true, kind | 4, span)
    }

    /// Calls `__silver_division_failed`, which defines `kind`, if `failed`.
    fn emit_division_stop(
        &mut self,
        failed: inkwell::values::IntValue<'ctx>,
        lhs: inkwell::values::IntValue<'ctx>,
        signed: bool,
        kind: u64,
        span: &Span,
    ) -> CodegenResult<()> {
        if failed.get_zero_extended_constant() == Some(0) {
            return Ok(());
        }
        let function = self.insertion_function()?;
        let failed_bb = self.context.append_basic_block(function, "div.failed");
        let ok_bb = self.context.append_basic_block(function, "div.ok");
        self.builder.build_conditional_branch(failed, failed_bb, ok_bb)?;

        self.builder.position_at_end(failed_bb);
        let i64_ty = self.context.i64_type();
        let wide = self.context.i128_type();
        let left = self.builder.build_int_cast_sign_flag(lhs, wide, signed, "div.left")?;
        let low = self.builder.build_int_truncate(left, i64_ty, "div.low")?;
        let shift = wide.const_int(64, false);
        let high = self.builder.build_right_shift(left, shift, false, "div.high")?;
        let high = self.builder.build_int_truncate(high, i64_ty, "div.high")?;
        let path = crate::lexer::source_file(span.file).map(|file| file.path).unwrap_or_default();
        let file = std::path::Path::new(&path).file_name().and_then(|name| name.to_str()).unwrap_or("?");
        let file = self.intern_const_string_global(file);
        let line = i64_ty.const_int(span.start_line as u64, false);
        let stop = self.module.get_function(DIVISION_FAILED).unwrap_or_else(|| {
            let mut params: [BasicMetadataTypeEnum; 5] = [i64_ty.into(); 5];
            params[0] = file.get_type().into();
            let ty = self.context.void_type().fn_type(&params, false);
            self.module.add_function(DIVISION_FAILED, ty, None)
        });
        let kind = i64_ty.const_int(kind, false);
        let arguments = [file.into(), line.into(), low.into(), high.into(), kind.into()];
        let call = self.builder.build_call(stop, &arguments, "")?;
        for attribute in ["noreturn", "cold"] {
            call.add_attribute(AttributeLoc::Function, self.enum_attribute(attribute));
        }
        self.builder.build_unreachable()?;
        self.builder.position_at_end(ok_bb);
        Ok(())
    }

    /// Stops the program before a shift whose count is negative or at least
    /// the bit width of `lhs`. Checked on `rhs` at its own width before any
    /// narrowing cast, so `u8(1) << i32(256)` still traps.
    fn emit_shift_check(
        &mut self,
        lhs: inkwell::values::IntValue<'ctx>,
        rhs: inkwell::values::IntValue<'ctx>,
        rhs_unsigned: bool,
        is_right: bool,
        span: &Span,
    ) -> CodegenResult<()> {
        let left_bits = lhs.get_type().get_bit_width();
        let rhs_ty = rhs.get_type();
        // Because `left_bits` <= 128 and every integer type is at least 8 bits
        // wide, `left_bits` fits in `rhs_ty`. An unsigned compare catches both
        // negative signed counts (high bit set => >= 128) and counts >= width.
        let limit = rhs_ty.const_int(u64::from(left_bits), false);
        let failed = self
            .builder
            .build_int_compare(IntPredicate::UGE, rhs, limit, "shift.oob")?;
        if failed.get_zero_extended_constant() == Some(0) {
            return Ok(());
        }
        let function = self.insertion_function()?;
        let failed_bb = self.context.append_basic_block(function, "shift.failed");
        let ok_bb = self.context.append_basic_block(function, "shift.ok");
        self.builder.build_conditional_branch(failed, failed_bb, ok_bb)?;

        self.builder.position_at_end(failed_bb);
        let i64_ty = self.context.i64_type();
        let wide = self.context.i128_type();
        let count = self
            .builder
            .build_int_cast_sign_flag(rhs, wide, !rhs_unsigned, "shift.count")?;
        let low = self.builder.build_int_truncate(count, i64_ty, "shift.low")?;
        let shift64 = wide.const_int(64, false);
        let high = self
            .builder
            .build_right_shift(count, shift64, false, "shift.high")?;
        let high = self.builder.build_int_truncate(high, i64_ty, "shift.high")?;
        let path = crate::lexer::source_file(span.file)
            .map(|file| file.path)
            .unwrap_or_default();
        let file = std::path::Path::new(&path)
            .file_name()
            .and_then(|name| name.to_str())
            .unwrap_or("?");
        let file = self.intern_const_string_global(file);
        let line = i64_ty.const_int(span.start_line as u64, false);
        let stop = self.module.get_function(SHIFT_FAILED).unwrap_or_else(|| {
            let mut params: [BasicMetadataTypeEnum; 5] = [i64_ty.into(); 5];
            params[0] = file.get_type().into();
            let ty = self.context.void_type().fn_type(&params, false);
            self.module.add_function(SHIFT_FAILED, ty, None)
        });
        let kind = u64::from(is_right) | (u64::from(rhs_unsigned) << 1) | (u64::from(left_bits) << 2);
        let kind = i64_ty.const_int(kind, false);
        let arguments = [file.into(), line.into(), low.into(), high.into(), kind.into()];
        let call = self.builder.build_call(stop, &arguments, "")?;
        for attribute in ["noreturn", "cold"] {
            call.add_attribute(AttributeLoc::Function, self.enum_attribute(attribute));
        }
        self.builder.build_unreachable()?;
        self.builder.position_at_end(ok_bb);
        Ok(())
    }

    /// A 128-bit multiplication, division or remainder through its helper.
    pub(crate) fn call_wide_int_helper(
        &mut self,
        name: &'static str,
        lhs: inkwell::values::IntValue<'ctx>,
        rhs: inkwell::values::IntValue<'ctx>,
        span: &Span,
    ) -> CodegenResult<inkwell::values::IntValue<'ctx>> {
        let ty = lhs.get_type().as_basic_type_enum();
        let result = self.call_rt_helper(name, &[ty, ty], Some(ty), &[lhs.into(), rhs.into()], span)?;
        Ok(result
            .ok_or_else(|| CodegenError::with_span(format!("{name} returned no value"), *span))?
            .into_int_value())
    }

    /// Calls a pure-Silver compiler-rt helper with value-semantics 128-bit
    /// arguments. LLVM's implicit RTLIB lowering for 128-bit integers passes
    /// them by-reference on Win64 while the std definitions use register
    /// pairs, so 128-bit mul/div/rem and int<->float casts must go through
    /// explicit, compiler-shaped calls instead of IR ops.
    fn call_rt_helper(
        &mut self,
        name: &'static str,
        params: &[BasicTypeEnum<'ctx>],
        ret: Option<BasicTypeEnum<'ctx>>,
        args: &[BasicValueEnum<'ctx>],
        span: &Span,
    ) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
        let param_meta: Vec<BasicMetadataTypeEnum<'ctx>> =
            params.iter().map(|t| (*t).into()).collect();
        let fn_ty = match ret {
            Some(r) => r.fn_type(&param_meta, false),
            None => self.context.void_type().fn_type(&param_meta, false),
        };
        let fun = match self.module.get_function(name) {
            Some(f) => {
                if f.get_type() != fn_ty {
                    return Err(CodegenError::with_span(
                        format!("reused RT helper '{name}' with mismatched signature"),
                        *span,
                    ));
                }
                f
            }
            None => self.module.add_function(name, fn_ty, None),
        };
        let call_args: Vec<BasicMetadataValueEnum<'ctx>> =
            args.iter().map(|v| (*v).into()).collect();
        let call = self.builder.build_call(fun, &call_args, "rt.call")?;
        if ret.is_some() {
            let v = call
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| CodegenError::with_span("128-bit helper returned void", *span))?;
            Ok(Some(v))
        } else {
            Ok(None)
        }
    }

    pub(crate) fn cast_value_to_basic_type(
        &mut self,
        value: BasicValueEnum<'ctx>,
        target: BasicTypeEnum<'ctx>,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if value.get_type() == target {
            return Ok(value);
        }

        let value_bits = match value {
            BasicValueEnum::IntValue(iv) => Some(iv.get_type().get_bit_width()),
            _ => None,
        };
        let target_bits = match target {
            BasicTypeEnum::IntType(it) => Some(it.get_bit_width()),
            _ => None,
        };
        if value_bits == Some(128) && matches!(target, BasicTypeEnum::FloatType(_)) {
            // i128/u128 -> float via the std helper (see call_rt_helper).
            let int_val = match value {
                BasicValueEnum::IntValue(iv) => iv,
                _ => unreachable!(),
            };
            let f64_ty = self.context.f64_type();
            let wide = self
                .call_rt_helper(
                    "__floattidf",
                    &[int_val.get_type().as_basic_type_enum()],
                    Some(f64_ty.as_basic_type_enum()),
                    &[int_val.as_basic_value_enum()],
                    span,
                )?
                .unwrap()
                .into_float_value();
            return built(
                self.builder
                    .build_float_cast(wide, target.into_float_type(), "cast.f128.fcast"),
                "float cast failed",
                *span,
            );
        }
        if matches!(value, BasicValueEnum::FloatValue(_)) && target_bits == Some(128) {
            // float -> i128/u128 via the std helper.
            let f64_ty = self.context.f64_type();
            let wide = match value {
                BasicValueEnum::FloatValue(fv) if fv.get_type().get_bit_width() == 64 => fv,
                BasicValueEnum::FloatValue(fv) => {
                    self.builder
                        .build_float_cast(fv, f64_ty, "cast.f128.fcast")?
                }
                _ => unreachable!(),
            };
            let i128_ty = self
                .context
                .custom_width_int_type(std::num::NonZeroU32::new(128).unwrap())
                .map_err(|e| {
                    CodegenError::with_span(format!("i128 type unavailable: {e}"), *span)
                })?;
            let r = self
                .call_rt_helper(
                    "__fixdfti",
                    &[f64_ty.as_basic_type_enum()],
                    Some(i128_ty.as_basic_type_enum()),
                    &[wide.as_basic_value_enum()],
                    span,
                )?
                .unwrap();
            return Ok(r);
        }

        match (value, target) {
            // A bool (`i1`) widens with zero extension: `true` is 1, not -1.
            (BasicValueEnum::IntValue(int_val), BasicTypeEnum::IntType(int_ty))
                if int_val.get_type().get_bit_width() == 1 =>
            {
                built(
                    self.builder
                        .build_int_z_extend_or_bit_cast(int_val, int_ty, "cast.b2i"),
                    "integer cast failed",
                    *span,
                )
            }
            (BasicValueEnum::IntValue(int_val), BasicTypeEnum::IntType(int_ty)) => built(
                self.builder.build_int_cast(int_val, int_ty, "cast.i2i"),
                "integer cast failed",
                *span,
            ),
            (BasicValueEnum::IntValue(int_val), BasicTypeEnum::FloatType(float_ty))
                if int_val.get_type().get_bit_width() == 1 =>
            {
                built(
                    self.builder
                        .build_unsigned_int_to_float(int_val, float_ty, "cast.b2f"),
                    "int-to-float cast failed",
                    *span,
                )
            }
            (BasicValueEnum::IntValue(int_val), BasicTypeEnum::FloatType(float_ty)) => built(
                self.builder
                    .build_signed_int_to_float(int_val, float_ty, "cast.i2f"),
                "int-to-float cast failed",
                *span,
            ),
            (BasicValueEnum::FloatValue(float_val), BasicTypeEnum::IntType(int_ty)) => built(
                self.builder
                    .build_float_to_signed_int(float_val, int_ty, "cast.f2i"),
                "float-to-int cast failed",
                *span,
            ),
            (BasicValueEnum::FloatValue(float_val), BasicTypeEnum::FloatType(float_ty)) => built(
                self.builder
                    .build_float_cast(float_val, float_ty, "cast.f2f"),
                "float cast failed",
                *span,
            ),
            (BasicValueEnum::PointerValue(ptr_val), BasicTypeEnum::PointerType(ptr_ty)) => built(
                self.builder.build_pointer_cast(ptr_val, ptr_ty, "cast.p2p"),
                "pointer cast failed",
                *span,
            ),
            (BasicValueEnum::PointerValue(ptr_val), BasicTypeEnum::IntType(int_ty)) => built(
                self.builder.build_ptr_to_int(ptr_val, int_ty, "cast.p2i"),
                "pointer-to-int cast failed",
                *span,
            ),
            (BasicValueEnum::IntValue(int_val), BasicTypeEnum::PointerType(ptr_ty)) => built(
                self.builder.build_int_to_ptr(int_val, ptr_ty, "cast.i2p"),
                "int-to-pointer cast failed",
                *span,
            ),
            (
                BasicValueEnum::StructValue(struct_val),
                BasicTypeEnum::StructType(target_struct_ty),
            ) => {
                if struct_val.get_type() == target_struct_ty {
                    Ok(struct_val.as_basic_value_enum())
                } else {
                    let src_fields = struct_val.get_type().get_field_types();
                    let dst_fields = target_struct_ty.get_field_types();
                    if src_fields.len() == dst_fields.len() {
                        let mut result = target_struct_ty.get_undef();
                        for (i, dst_ty) in dst_fields.iter().enumerate() {
                            let elem = self.extract_field(
                                struct_val,
                                i as u32,
                                &format!("struct.cast.ext.{i}"),
                            )?;
                            let casted = self.cast_value_to_basic_type(elem, *dst_ty, span)?;
                            result = self
                                .builder
                                .build_insert_value(
                                    result,
                                    casted,
                                    i as u32,
                                    &format!("struct.cast.ins.{i}"),
                                )?
                                .into_struct_value();
                        }
                        Ok(result.as_basic_value_enum())
                    } else {
                        self.coerce_to_aggregate(value, target_struct_ty, span)
                    }
                }
            }
            (BasicValueEnum::StructValue(struct_val), BasicTypeEnum::PointerType(ptr_ty)) => {
                let data = self.extract_field(struct_val, 0, "slice.to_ptr")?;
                let BasicValueEnum::PointerValue(ptr) = data else {
                    return Err(unsupported_cast(value.get_type(), target, *span));
                };
                if ptr.get_type() == ptr_ty {
                    return Ok(ptr.as_basic_value_enum());
                }
                built(
                    self.builder.build_pointer_cast(ptr, ptr_ty, "cast.slice2p"),
                    "pointer cast failed",
                    *span,
                )
            }
            // `r` of `let r = &x;` is kept as a plain address.
            (BasicValueEnum::PointerValue(data), BasicTypeEnum::StructType(struct_ty))
                if struct_ty == self.reference_type() =>
            {
                self.build_reference(data, self.initialized_reference_state())
            }
            (BasicValueEnum::PointerValue(_), BasicTypeEnum::StructType(struct_ty)) => {
                self.coerce_to_aggregate(value, struct_ty, span)
            }
            (BasicValueEnum::ArrayValue(arr_val), BasicTypeEnum::ArrayType(target_arr_ty)) => {
                let function = self
                    .current_fn
                    .ok_or_else(|| CodegenError::new("no active function for array cast"))?;
                let target_alloca = self.create_entry_alloca(
                    function,
                    "cast.arr.dst",
                    target_arr_ty.as_basic_type_enum(),
                )?;
                self.store_value(target_alloca, target_arr_ty.const_zero())?;
                let src_alloca = self.create_entry_alloca(
                    function,
                    "cast.arr.src",
                    arr_val.get_type().as_basic_type_enum(),
                )?;
                self.builder.build_store(src_alloca, arr_val)?;

                let target_data =
                    TargetData::create(self.module.get_data_layout().as_str().to_str().unwrap());
                let src_size = target_data.get_abi_size(&arr_val.get_type());
                let dst_size = target_data.get_abi_size(&target_arr_ty);
                let copy_size = src_size.min(dst_size);

                self.build_memcpy(target_alloca, 1, src_alloca, 1, copy_size)?;
                let loaded =
                    self.builder
                        .build_load(target_arr_ty, target_alloca, "cast.arr.loaded")?;
                Ok(loaded)
            }
            (source, _) => Err(unsupported_cast(source.get_type(), target, *span)),
        }
    }

    /// Casts a value to a slice or `String` struct, the only aggregates a
    /// different type converts to.
    fn coerce_to_aggregate(
        &mut self,
        value: BasicValueEnum<'ctx>,
        target: inkwell::types::StructType<'ctx>,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if let Some(coerced) = self.try_coerce_to_slice(value, None, target, span)? {
            return Ok(coerced);
        }
        self.try_coerce_to_string(value, target, span)?
            .ok_or_else(|| unsupported_cast(value.get_type(), target.into(), *span))
    }

    pub(crate) fn try_coerce_to_slice(
        &mut self,
        mut value: BasicValueEnum<'ctx>,
        source_expr: Option<&ast::Expression>,
        target_struct_ty: inkwell::types::StructType<'ctx>,
        span: &Span,
    ) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
        let dst_fields = target_struct_ty.get_field_types();
        if dst_fields.len() != 2 || !dst_fields[0].is_pointer_type() || !dst_fields[1].is_int_type()
        {
            return Ok(None);
        }

        let ptr_ty = self.context.ptr_type(inkwell::AddressSpace::default());
        let i64_ty = self.context.i64_type();

        // 1. Check if source_expr is a string literal -> compile-time constant length!
        if let Some(expr) = source_expr {
            if let ast::ExpressionKind::Literal(ast::Literal::String(s)) = expr.kind.as_ref() {
                if let BasicValueEnum::PointerValue(ptr_val) = value {
                    let const_len = i64_ty.const_int(s.len() as u64, false);
                    let names = ["lit2slice.ptr", "lit2slice.len"];
                    return self
                        .build_pair(target_struct_ty, ptr_val, const_len, names)
                        .map(Some);
                }
            }

            let src_ast_ty = self.resolve_argument_type(expr);
            if let Some(src_ty) = src_ast_ty {
                let mut is_ref = false;
                let mut inner_ty = &src_ty;
                if let ast::TypeKind::Reference(r) = src_ty.kind.as_ref() {
                    is_ref = true;
                    inner_ty = &r.inner;
                    value = self.reference_data(value, *span)?.as_basic_value_enum();
                } else if let ast::TypeKind::Pointer(p) = src_ty.kind.as_ref() {
                    is_ref = true;
                    inner_ty = &p.inner;
                }

                // A borrowed str or slice addresses its stored value, not its bytes.
                if is_ref
                    && matches!(
                        inner_ty.kind.as_ref(),
                        ast::TypeKind::Primitive(ast::PrimitiveType::Str) | ast::TypeKind::Slice(_)
                    )
                {
                    let inner_llvm_ty = self.lower_basic_type(inner_ty)?;
                    value = self.load_value(
                        inner_llvm_ty,
                        value.into_pointer_value(),
                        "slice.borrow.value",
                    )?;
                }

                // Check for String or Vec
                let is_string_or_vec = match inner_ty.kind.as_ref() {
                    ast::TypeKind::Named(named) => {
                        let name = named.path.last().map(|id| id.name.as_str());
                        name == Some("String") || name == Some("Vec")
                    }
                    _ => false,
                };

                if is_string_or_vec {
                    let (data_ptr, len_val) = if is_ref {
                        let ptr_val = value.into_pointer_value();
                        let three_field_ty = self
                            .context
                            .struct_type(&[ptr_ty.into(), i64_ty.into(), i64_ty.into()], false);
                        let data_gep = self.builder.build_struct_gep(
                            three_field_ty,
                            ptr_val,
                            0,
                            "obj.ref.data",
                        )?;
                        let data = self.builder.build_load(ptr_ty, data_gep, "obj.data")?;
                        let len_gep = self.builder.build_struct_gep(
                            three_field_ty,
                            ptr_val,
                            1,
                            "obj.ref.len",
                        )?;
                        let len = self.builder.build_load(i64_ty, len_gep, "obj.len")?;
                        (data, len)
                    } else if value.is_struct_value() {
                        let struct_val = value.into_struct_value();
                        let data = self.extract_field(struct_val, 0, "obj.data")?;
                        let len = self.extract_field(struct_val, 1, "obj.len")?;
                        (data, len)
                    } else {
                        return Ok(None);
                    };

                    let cast_ptr = self.cast_value_to_basic_type(data_ptr, dst_fields[0], span)?;
                    let cast_len = self.cast_value_to_basic_type(len_val, dst_fields[1], span)?;
                    let names = ["slice.res.ptr", "slice.res.len"];
                    return self
                        .build_pair(target_struct_ty, cast_ptr, cast_len, names)
                        .map(Some);
                }

                // Check for Array
                if let ast::TypeKind::Array(array) = inner_ty.kind.as_ref() {
                    let const_len = i64_ty.const_int(array.size as u64, false);
                    let elem_0_ptr = if is_ref {
                        let ptr_val = value.into_pointer_value();
                        let array_llvm_ty = self.lower_basic_type(inner_ty)?;
                        let zero = self.context.i32_type().const_zero();
                        unsafe {
                            self.builder.build_in_bounds_gep(
                                array_llvm_ty,
                                ptr_val,
                                &[zero, zero],
                                "arr.slice.ptr",
                            )?
                        }
                    } else if value.is_pointer_value() {
                        value.into_pointer_value()
                    } else {
                        return Ok(None);
                    };

                    let cast_ptr = self.cast_value_to_basic_type(
                        elem_0_ptr.as_basic_value_enum(),
                        dst_fields[0],
                        span,
                    )?;
                    let names = ["slice.arr.ptr", "slice.arr.len"];
                    return self
                        .build_pair(target_struct_ty, cast_ptr, const_len, names)
                        .map(Some);
                }
            }
        }

        // 2. StructValue with >= 2 fields (e.g. String or Vec passed by value without source_expr):
        if let BasicValueEnum::StructValue(struct_val) = value {
            let src_fields = struct_val.get_type().get_field_types();
            if src_fields.len() >= 2
                && src_fields[0].is_pointer_type()
                && src_fields[1].is_int_type()
            {
                let elem_ptr = self.extract_field(struct_val, 0, "slice.cast.ptr")?;
                let cast_ptr = self.cast_value_to_basic_type(elem_ptr, dst_fields[0], span)?;
                let len_val = self.extract_field(struct_val, 1, "slice.cast.len")?;
                let cast_len = self.cast_value_to_basic_type(len_val, dst_fields[1], span)?;
                let names = ["slice.res.ptr", "slice.res.len"];
                return self
                    .build_pair(target_struct_ty, cast_ptr, cast_len, names)
                    .map(Some);
            }
        }

        // 3. Fallback for PointerValue (C-string str -> Slice<u8> via strlen):
        if let BasicValueEnum::PointerValue(ptr_val) = value {
            let strlen_ty = i64_ty.fn_type(&[ptr_ty.into()], false);
            let strlen_fn = self
                .module
                .get_function("strlen")
                .unwrap_or_else(|| self.module.add_function("strlen", strlen_ty, None));
            let len_call = self
                .builder
                .build_call(strlen_fn, &[ptr_val.into()], "str.len")?;
            let len_val = len_call
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| CodegenError::with_span("strlen returned void", *span))?
                .into_int_value();
            let names = ["str2slice.ptr", "str2slice.len"];
            return self
                .build_pair(target_struct_ty, ptr_val, len_val, names)
                .map(Some);
        }

        Ok(None)
    }

    pub(crate) fn try_coerce_to_string(
        &mut self,
        value: BasicValueEnum<'ctx>,
        target_struct_ty: inkwell::types::StructType<'ctx>,
        span: &Span,
    ) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
        let dst_fields = target_struct_ty.get_field_types();
        if dst_fields.len() != 3
            || !dst_fields[0].is_pointer_type()
            || !dst_fields[1].is_int_type()
            || !dst_fields[2].is_int_type()
        {
            return Ok(None);
        }

        let is_string = target_struct_ty.get_name().is_some_and(|n| {
            let s = n.to_str().unwrap_or("");
            let s = s.trim_start_matches('%');
            s == "String" || s.ends_with(".String") || s.ends_with("::String")
        });
        if !is_string {
            return Ok(None);
        }

        if !value.is_pointer_value() {
            return Ok(None);
        }

        let mut candidates = self.overloaded_method_candidates("String", "from_str");
        if !candidates.contains(&"String__from_str".to_string()) {
            candidates.push("String__from_str".to_string());
        }

        for candidate in candidates {
            if let Some(from_str_fn) = self.module.get_function(&candidate) {
                let result = self
                    .call_function(from_str_fn, &[value], "lit2str")?
                    .ok_or_else(|| {
                        CodegenError::with_span("String.from_str returned void".to_string(), *span)
                    })?;
                return Ok(Some(result));
            }
        }
        Ok(None)
    }

    pub(crate) fn cast_expr_to_ast_type(
        &mut self,
        value: BasicValueEnum<'ctx>,
        source_expr: Option<&ast::Expression>,
        target_type: &ast::Type,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let target = self.lower_basic_type(target_type)?;
        if value.get_type() != target
            && let Some(source_type) = source_expr.and_then(|expr| self.resolve_argument_type(expr))
            && let (ast::TypeKind::Tuple(from), ast::TypeKind::Tuple(to)) =
                (source_type.kind.as_ref(), target_type.kind.as_ref())
        {
            return self.convert_tuple(value, from, to, target, span);
        }
        // A `&place` is emitted as a reference struct. The checker may spell
        // that type as a reference or as a pointer (they share a
        // representation). Casting either to an integer or a raw pointer
        // takes the address, not the struct (#179).
        let value = if (target.is_pointer_type() || target.is_int_type())
            && value.is_struct_value()
            && source_expr
                .and_then(|expr| self.resolve_argument_type(expr))
                .is_some_and(|ty| {
                    matches!(
                        ty.kind.as_ref(),
                        ast::TypeKind::Reference(_) | ast::TypeKind::Pointer(_)
                    )
                }) {
            self.reference_data(value, *span)?.as_basic_value_enum()
        } else {
            value
        };
        if let BasicTypeEnum::StructType(target_struct_ty) = target {
            if let Some(coerced) =
                self.try_coerce_to_slice(value, source_expr, target_struct_ty, span)?
            {
                return Ok(coerced);
            }
            if let Some(coerced) = self.try_coerce_to_string(value, target_struct_ty, span)? {
                return Ok(coerced);
            }
        }
        if type_is_unsigned(target_type) && matches!(value, BasicValueEnum::FloatValue(_)) {
            return self.cast_unsigned_value_to_ast_type(value, target_type, span);
        }
        if source_expr.is_some_and(|expr| self.expression_is_unsigned(expr)) {
            return self.cast_unsigned_value_to_ast_type(value, target_type, span);
        }
        self.cast_value_to_basic_type(value, target, span)
    }

    /// Converts a tuple element by element: the types say what the values do
    /// not, namely signs and user-defined casts. The tuple is consumed.
    fn convert_tuple(
        &mut self,
        tuple: BasicValueEnum<'ctx>,
        from: &[ast::Type],
        to: &[ast::Type],
        target: BasicTypeEnum<'ctx>,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let BasicTypeEnum::StructType(target) = target else {
            return Err(unsupported_cast(tuple.get_type(), target, *span));
        };
        let mut converted = target.get_undef();
        for (index, (from, to)) in from.iter().zip(to).enumerate() {
            let element = self.extract_field(tuple.into_struct_value(), index as u32, "tuple.element")?;
            let element = self.convert_value(element, from, to, span)?;
            converted = self
                .builder
                .build_insert_value(converted, element, index as u32, "tuple.converted")?
                .into_struct_value();
        }
        Ok(converted.as_basic_value_enum())
    }

    /// Converts an owned value that no expression of its own stands for. One
    /// that a cast only borrows is dropped with the scope.
    fn convert_value(
        &mut self,
        value: BasicValueEnum<'ctx>,
        from: &ast::Type,
        to: &ast::Type,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let target = self.lower_basic_type(to)?;
        if value.get_type() == target {
            return Ok(value);
        }
        if let (ast::TypeKind::Tuple(from), ast::TypeKind::Tuple(to)) = (from.kind.as_ref(), to.kind.as_ref()) {
            return self.convert_tuple(value, from, to, target, span);
        }
        if let Some(cast) = self.user_cast_between(from, to) {
            if !is_address_type(from) && self.type_needs_drop_glue(from, &mut Vec::new())? {
                self.spill_owned_value(value, from, *span)?;
            }
            return self.call_user_cast(cast, value, Some(from.clone()), span);
        }
        if type_is_unsigned(from) {
            return self.cast_unsigned_value_to_ast_type(value, to, span);
        }
        self.cast_value_to_ast_type(value, to, span)
    }

    /// The signature of the method that `whole_expr`, an operator, calls.
    fn operator_signature(
        &mut self,
        whole_expr: &ast::Expression,
        left: &ast::Expression,
        method: &ast::Identifier,
        right: &ast::Expression,
    ) -> CodegenResult<Option<FunctionSig>> {
        let callee = CalledMethod::Checked(&whole_expr.methods);
        let called = self.called_method(left, method, std::slice::from_ref(right), callee)?;
        Ok(called.and_then(|(symbol, _)| self.signature_for_name(&symbol)))
    }

    /// Converts what the method of an operator returned to `target`: a compound
    /// assignment stores the type of its place, and a comparison gives a `bool`.
    fn convert_operator_result(
        &mut self,
        value: BasicValueEnum<'ctx>,
        whole_expr: &ast::Expression,
        left: &ast::Expression,
        method: &ast::Identifier,
        right: &ast::Expression,
        target: &ast::Type,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if value.get_type() == self.lower_basic_type(target)? {
            return Ok(value);
        }
        let signature = self.operator_signature(whole_expr, left, method, right)?;
        let returned = signature.and_then(|signature| signature.return_type).ok_or_else(|| {
            CodegenError::with_span("internal compiler error: no result type for this operator", whole_expr.span)
        })?;
        self.convert_value(value, &returned, target, &whole_expr.span)
    }

    pub(crate) fn cast_value_to_ast_type(
        &mut self,
        value: BasicValueEnum<'ctx>,
        target_type: &ast::Type,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.cast_expr_to_ast_type(value, None, target_type, span)
    }

    /// The `cast Target(...)` method for the source expression's type, if any.
    /// A raw pointer converts as an address, not as what it points to.
    pub(crate) fn user_cast(
        &mut self,
        source_expr: &ast::Expression,
        target_type: &ast::Type,
    ) -> Option<inkwell::values::FunctionValue<'ctx>> {
        let source_type = self.resolve_argument_type(source_expr);
        if source_type.is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Pointer(_))) {
            return None;
        }
        let owners = self.receiver_owner_candidates(source_expr);
        self.cast_method_of(&owners, target_type)
    }

    /// As `user_cast`, for a value that no expression of its own stands for.
    pub(crate) fn user_cast_between(&self, from: &ast::Type, to: &ast::Type) -> Option<inkwell::values::FunctionValue<'ctx>> {
        let mut owner = from;
        while let ast::TypeKind::Reference(reference) = owner.kind.as_ref() {
            owner = &reference.inner;
        }
        if is_address_type(owner) {
            return None;
        }
        self.cast_method_of(&Self::owner_name_candidates_from_type(owner), to)
    }

    fn cast_method_of(
        &self,
        owners: &[String],
        target_type: &ast::Type,
    ) -> Option<inkwell::values::FunctionValue<'ctx>> {
        let cast_method_name = Self::cast_method_name(target_type);
        owners.iter().find_map(|owner| {
            self.overloaded_method_candidates(owner, &cast_method_name)
                .iter()
                .find_map(|name| self.module.get_function(name))
        })
    }

    /// Converts `value`, of `source_expr`, with the `user_cast` that exists for
    /// it. The cast borrows its operand, so a temporary one is dropped with the
    /// scope.
    pub(crate) fn apply_user_cast(
        &mut self,
        value: BasicValueEnum<'ctx>,
        source_expr: &ast::Expression,
        target_type: &ast::Type,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.own_cast_temporary(value, source_expr)?;
        let source_type = self.resolve_argument_type(source_expr);
        let cast = self
            .user_cast(source_expr, target_type)
            .ok_or_else(|| CodegenError::with_span("no user-defined cast for this type", *span))?;
        self.call_user_cast(cast, value, source_type, span)
    }

    fn call_user_cast(
        &mut self,
        cast: inkwell::values::FunctionValue<'ctx>,
        value: BasicValueEnum<'ctx>,
        source_type: Option<ast::Type>,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let value = match source_type {
            Some(ty) => self.load_reference_value(value, ty, *span)?,
            None => value,
        };
        self.call_function(cast, &[value], "cast.arg")?
            .ok_or_else(|| CodegenError::with_span("user-defined cast returned void", *span))
    }

    /// The root variable behind a possibly-nested lvalue (`a.b.c` -> `a`),
    /// so its drop flag can guard a pre-drop. Returns None for unguarded
    /// lvalues (index expressions, temporaries).
    fn assignment_guard_flag(&mut self, left: &ast::Expression) -> Option<PointerValue<'ctx>> {
        let mut expr = left;
        loop {
            match expr.kind.as_ref() {
                ast::ExpressionKind::Identifier(ident) => {
                    return self.lookup_variable(&ident.name).and_then(|v| v.drop_flag);
                }
                ast::ExpressionKind::FieldAccess { object, .. } => expr = object,
                _ => return None,
            }
        }
    }

    /// Emit a flag-guarded destructor call for the value about to be
    /// overwritten by an assignment: load the owner's drop flag and call
    /// `drop_fn(target_ptr)` only when it is still set (the value was not
    /// moved out).
    fn emit_guarded_drop(
        &mut self,
        flag_ptr: PointerValue<'ctx>,
        drop_fn: &str,
        target_ptr: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for pre-drop"))?;
        let flag_val =
            self.builder
                .build_load(self.context.bool_type(), flag_ptr, "predrop.flag")?;
        let run_bb = self.context.append_basic_block(function, "predrop.run");
        let after_bb = self.context.append_basic_block(function, "predrop.after");
        self.builder
            .build_conditional_branch(flag_val.into_int_value(), run_bb, after_bb)?;
        self.builder.position_at_end(run_bb);
        if let Some(func) = self.module.get_function(drop_fn) {
            self.call_destructor(func, target_ptr, "predrop")?;
        }
        self.builder.build_unconditional_branch(after_bb)?;
        self.builder.position_at_end(after_bb);
        Ok(())
    }

    /// Split an lvalue into its root variable name and the dotted field
    /// path from the root outward (`a.b.c` -> `("a", "b.c")`). Returns
    /// None for non-field/identifier lvalues.
    pub(crate) fn lvalue_root_and_path(&self, left: &ast::Expression) -> Option<(String, String)> {
        let mut path = Vec::new();
        let mut expr = left;
        loop {
            match expr.kind.as_ref() {
                ast::ExpressionKind::Identifier(ident) => {
                    path.reverse();
                    return Some((ident.name.clone(), path.join(".")));
                }
                ast::ExpressionKind::FieldAccess { object, field } => {
                    path.push(field.name.clone());
                    expr = object;
                }
                ast::ExpressionKind::Index { object, index } => {
                    if let ast::ExpressionKind::Literal(ast::Literal::Integer(i)) =
                        index.kind.as_ref()
                    {
                        path.push(i.to_string());
                        expr = object;
                    } else {
                        return None;
                    }
                }
                _ => return None,
            }
        }
    }

    /// GEP to a dotted field path (`f.g`) from a struct pointer, walking
    /// struct_fields for each segment.
    fn resolve_field_path_ptr(
        &mut self,
        base_ptr: PointerValue<'ctx>,
        base_ty: &ast::Type,
        path: &str,
        span: &Span,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let mut ptr = base_ptr;
        let mut ty = base_ty.clone();
        for segment in path.split('.') {
            if let ast::TypeKind::Tuple(types) = ty.kind.as_ref() {
                let Ok(index) = segment.parse::<usize>() else {
                    return Err(CodegenError::with_span(
                        format!("invalid tuple index '{segment}' in field path"),
                        *span,
                    ));
                };
                if index >= types.len() {
                    return Err(CodegenError::with_span(
                        format!("tuple index '{segment}' out of bounds in field path"),
                        *span,
                    ));
                }
                let mut field_llvm_types = Vec::with_capacity(types.len());
                for t in types {
                    field_llvm_types.push(self.lower_basic_type(t)?);
                }
                let tuple_struct_ty = self.context.struct_type(&field_llvm_types, false);
                ptr = self
                    .builder
                    .build_struct_gep(tuple_struct_ty, ptr, index as u32, segment)?;
                ty = types[index].clone();
                continue;
            }
            if let ast::TypeKind::Array(array) = ty.kind.as_ref() {
                let Ok(index) = segment.parse::<usize>() else {
                    return Err(CodegenError::with_span(
                        format!("invalid array index '{segment}' in field path"),
                        *span,
                    ));
                };
                let array_llvm_ty = self.lower_basic_type(&ty)?;
                let zero = self.context.i64_type().const_zero();
                let idx_val = self.context.i64_type().const_int(index as u64, false);
                ptr = unsafe {
                    self.builder
                        .build_in_bounds_gep(array_llvm_ty, ptr, &[zero, idx_val], segment)
                }?;
                ty = (*array.element_type).clone();
                continue;
            }
            let Some(named) = Self::extract_named_type(&ty).cloned() else {
                return Err(CodegenError::with_span(
                    format!("field path {path} crosses a non-struct type"),
                    *span,
                ));
            };
            let named_key = Self::named_type_key(&named);
            let fields = self
                .struct_fields
                .get(&named_key)
                .cloned()
                .unwrap_or_default();
            let Some(index) = fields.iter().position(|(name, _)| name == segment) else {
                return Err(CodegenError::with_span(
                    format!("unknown field '{segment}' in field path {path}"),
                    *span,
                ));
            };
            let struct_ty = match self.struct_types.get(&named_key) {
                Some(st) => *st,
                None => {
                    return Err(CodegenError::with_span(
                        format!("no layout for struct '{segment}' in field path"),
                        *span,
                    ));
                }
            };
            ptr = if self.union_types.contains(&named_key) {
                ptr
            } else {
                self.builder
                    .build_struct_gep(struct_ty, ptr, index as u32, segment)?
            };
            ty = fields[index].1.clone();
        }
        Ok(ptr)
    }

    /// Before overwriting a Drop-typed lvalue (`x = y` or `x.f = y`),
    /// release the value currently stored there so it is not leaked; the
    /// scope-exit drop then frees the incoming value. Field targets are
    /// guarded by their own per-field flag, which is only set once the
    /// field has been assigned — uninitialized fields are never dropped.
    fn emit_assignment_pre_drop(
        &mut self,
        left: &ast::Expression,
        target_ptr: PointerValue<'ctx>,
        target_ty: &ast::Type,
    ) -> CodegenResult<()> {
        if let Some((owner, node)) = self.owner_place(left)? {
            return self.emit_owner_cleanup(&owner, node);
        }
        match left.kind.as_ref() {
            ast::ExpressionKind::Identifier(_) => {
                // Wholesale variable overwrite: own drop plus the live
                // field cascade, in scope-exit order.
                if let Some(drop_fn) = self.get_drop_function_name(target_ty)? {
                    if let Some(flag_ptr) = self.assignment_guard_flag(left) {
                        self.emit_guarded_drop(flag_ptr, &drop_fn, target_ptr)?;
                    }
                }
                if let ast::ExpressionKind::Identifier(ident) = left.kind.as_ref()
                    && let Some(var) = self.lookup_variable(&ident.name)
                {
                    // field_flags are in registration order (fields last
                    // first); reversed = scope-exit order (own drop before
                    // each field's nested drops, fields in declaration
                    // order).
                    for (path, flag) in var.field_flags.iter().rev() {
                        let field_ptr =
                            self.resolve_field_path_ptr(target_ptr, target_ty, path, &left.span)?;
                        let Some(field_drop) = self
                            .get_drop_function_name(&self.field_type_at_path(target_ty, path)?)?
                        else {
                            continue;
                        };
                        self.emit_guarded_drop(*flag, &field_drop, field_ptr)?;
                    }
                }
                Ok(())
            }
            ast::ExpressionKind::FieldAccess { .. } | ast::ExpressionKind::Index { .. } => {
                let Some((root_name, path)) = self.lvalue_root_and_path(left) else {
                    return Ok(());
                };
                let Some(var) = self.lookup_variable(&root_name) else {
                    return Ok(());
                };
                // Drop the target field's own value plus any nested fields
                // whose paths extend it, in scope-exit order (own first,
                // then nested). target_ptr already points at the target
                // field, so nested paths resolve relative to it.
                let prefix = format!("{path}.");
                let mut matching: Vec<&(String, PointerValue<'ctx>)> = var
                    .field_flags
                    .iter()
                    .filter(|(p, _)| *p == path || p.starts_with(&prefix))
                    .collect();
                if matching.is_empty() {
                    return Ok(());
                }
                // field_flags are in registration order; reversed matches
                // scope-exit order.
                matching.reverse();
                for (fp, flag) in matching {
                    let (field_ptr, field_ty) = match fp.strip_prefix(&prefix) {
                        Some(rel) if !rel.is_empty() => (
                            self.resolve_field_path_ptr(target_ptr, target_ty, rel, &left.span)?,
                            self.field_type_at_path(target_ty, rel)?,
                        ),
                        _ => (target_ptr, target_ty.clone()),
                    };
                    let Some(field_drop) = self.get_drop_function_name(&field_ty)? else {
                        continue;
                    };
                    self.emit_guarded_drop(*flag, &field_drop, field_ptr)?;
                }
                Ok(())
            }
            _ => Ok(()),
        }
    }

    /// Resolve the type of a dotted field path from a base type.
    pub(crate) fn field_type_at_path(
        &self,
        base_ty: &ast::Type,
        path: &str,
    ) -> CodegenResult<ast::Type> {
        let mut ty = base_ty.clone();
        for segment in path.split('.') {
            if let ast::TypeKind::Tuple(types) = ty.kind.as_ref() {
                let Ok(index) = segment.parse::<usize>() else {
                    return Err(CodegenError::new(format!(
                        "invalid tuple index '{segment}' in field path"
                    )));
                };
                if index >= types.len() {
                    return Err(CodegenError::new(format!(
                        "tuple index '{segment}' out of bounds in field path"
                    )));
                }
                ty = types[index].clone();
                continue;
            }
            if let ast::TypeKind::Array(array) = ty.kind.as_ref() {
                let Ok(_index) = segment.parse::<usize>() else {
                    return Err(CodegenError::new(format!(
                        "invalid array index '{segment}' in field path"
                    )));
                };
                ty = (*array.element_type).clone();
                continue;
            }
            let Some(named) = Self::extract_named_type(&ty).cloned() else {
                return Err(CodegenError::new(format!(
                    "field path {path} crosses a non-struct type"
                )));
            };
            let named_key = Self::named_type_key(&named);
            let fields = self
                .struct_fields
                .get(&named_key)
                .cloned()
                .unwrap_or_default();
            let Some((_, field_ty)) = fields.iter().find(|(name, _)| name == segment) else {
                return Err(CodegenError::new(format!(
                    "unknown field '{segment}' in field path {path}"
                )));
            };
            ty = field_ty.clone();
        }
        Ok(ty)
    }

    /// Marks what an assignment to `left` stored as live.
    fn mark_assigned(&mut self, left: &ast::Expression) -> CodegenResult<()> {
        match left.kind.as_ref() {
            ast::ExpressionKind::FieldAccess { .. } | ast::ExpressionKind::Index { .. } => {
                self.set_assigned_field_flags(left)
            }
            ast::ExpressionKind::Identifier(_) => self.set_all_field_flags(left),
            _ => Ok(()),
        }
    }

    /// Set a per-field drop flag (marks a field as holding a live value).
    fn set_field_flag(&mut self, flag: PointerValue<'ctx>) -> CodegenResult<()> {
        self.builder
            .build_store(flag, self.context.bool_type().const_int(1, false))?;
        Ok(())
    }

    /// After assigning a whole struct value to `left`, mark every registered
    /// field as live.
    fn set_all_field_flags(&mut self, left: &ast::Expression) -> CodegenResult<()> {
        if self.transition_owner_expr(left, true)? {
            return Ok(());
        }
        if let ast::ExpressionKind::Identifier(ident) = left.kind.as_ref()
            && let Some(var) = self.lookup_variable(&ident.name)
        {
            if let Some(drop_flag) = var.drop_flag {
                self.set_field_flag(drop_flag)?;
            }
            for (_, flag) in &var.field_flags {
                self.set_field_flag(*flag)?;
            }
        }
        Ok(())
    }

    /// After assigning a field of `left`, mark that field (and any nested
    /// path extending it) as live, as well as the root container.
    fn set_assigned_field_flags(&mut self, left: &ast::Expression) -> CodegenResult<()> {
        if self.transition_owner_expr(left, true)? {
            return Ok(());
        }
        let Some((root_name, path)) = self.lvalue_root_and_path(left) else {
            return Ok(());
        };
        let Some(var) = self.lookup_variable(&root_name) else {
            return Ok(());
        };
        if let Some(drop_flag) = var.drop_flag {
            self.set_field_flag(drop_flag)?;
        }
        let prefix = format!("{path}.");
        for (p, flag) in &var.field_flags {
            let is_subtree = *p == path || p.starts_with(&prefix);
            let is_ancestor = path.starts_with(&format!("{p}."));
            if is_subtree || is_ancestor {
                self.set_field_flag(*flag)?;
            }
        }
        Ok(())
    }

    /// Like `cast_value_to_ast_type`, but widens integer values from an
    /// *unsigned* source with zero-extension. LLVM integer types are signless,
    /// and the generic int cast sign-extends, which corrupts e.g.
    /// `(i32)(u8)255`. Widen an integer value to a wider type, zero- or
    /// sign-extending according to the operand's unsignedness (u8/u16 and
    /// chars widen by zero; signed ints by sign — identical for values that
    /// fit).
    fn widen_int_value(
        &mut self,
        value: inkwell::values::IntValue<'ctx>,
        target: inkwell::types::IntType<'ctx>,
        is_unsigned: bool,
        span: &Span,
    ) -> CodegenResult<inkwell::values::IntValue<'ctx>> {
        let widened = if is_unsigned {
            self.builder
                .build_int_z_extend_or_bit_cast(value, target, "cmp.zext")
        } else {
            self.builder
                .build_int_s_extend_or_bit_cast(value, target, "cmp.sext")
        };
        widened.map_err(|e| {
            let extend = if is_unsigned { "zero" } else { "sign" };
            CodegenError::with_span(format!("{extend}-extend failed: {e}"), *span)
        })
    }

    /// Zero-extend (or bit-cast) an integer value to a wider type; used for
    /// unsigned sources where the generic int cast would sign-extend.
    pub(crate) fn cast_unsigned_value_to_ast_type(
        &mut self,
        value: BasicValueEnum<'ctx>,
        target_type: &ast::Type,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let target = self.lower_basic_type(target_type)?;
        match (value, target) {
            (BasicValueEnum::IntValue(int_val), BasicTypeEnum::IntType(int_ty)) => {
                let src_width = int_val.get_type().get_bit_width();
                let dst_width = int_ty.get_bit_width();
                if dst_width > src_width {
                    built(
                        self.builder
                            .build_int_z_extend_or_bit_cast(int_val, int_ty, "cast.u2i"),
                        "unsigned int cast failed",
                        *span,
                    )
                } else {
                    self.cast_value_to_basic_type(value, target, span)
                }
            }
            // u128 -> float FIRST: the generic unsigned arm below would
            // otherwise shadow this case, and the implicit 128-bit runtime
            // lowering it triggers uses the C-ABI helper convention that is
            // incompatible with the Silver-shaped helpers on Win64.
            (BasicValueEnum::IntValue(int_val), BasicTypeEnum::FloatType(float_ty))
                if int_val.get_type().get_bit_width() == 128 =>
            {
                let f64_ty = self.context.f64_type();
                let wide = self
                    .call_rt_helper(
                        "__floatuntidf",
                        &[int_val.get_type().as_basic_type_enum()],
                        Some(f64_ty.as_basic_type_enum()),
                        &[int_val.as_basic_value_enum()],
                        span,
                    )?
                    .unwrap()
                    .into_float_value();
                built(
                    self.builder
                        .build_float_cast(wide, float_ty, "cast.u128f.fcast"),
                    "float cast failed",
                    *span,
                )
            }
            // u32/u64 -> float: x86 has no direct unsigned conversion, so the
            // signed helper (cvtsi2sd) would flip values >= 2^63 negative.
            (BasicValueEnum::IntValue(int_val), BasicTypeEnum::FloatType(float_ty)) => built(
                self.builder
                    .build_unsigned_int_to_float(int_val, float_ty, "cast.u2f"),
                "unsigned float cast failed",
                *span,
            ),
            (BasicValueEnum::FloatValue(float_val), BasicTypeEnum::IntType(int_ty))
                if int_ty.get_bit_width() < 128 =>
            {
                built(
                    self.builder
                        .build_float_to_unsigned_int(float_val, int_ty, "cast.f2u"),
                    "unsigned float cast failed",
                    *span,
                )
            }
            // float -> u128: the signed helper saturates at i128::MAX; the
            // unsigned variant covers the upper half of the u128 range.
            (BasicValueEnum::FloatValue(_), BasicTypeEnum::IntType(int_ty))
                if int_ty.get_bit_width() == 128 =>
            {
                let f64_ty = self.context.f64_type();
                let wide = match value {
                    BasicValueEnum::FloatValue(fv) if fv.get_type().get_bit_width() == 64 => fv,
                    BasicValueEnum::FloatValue(fv) => {
                        self.builder
                            .build_float_cast(fv, f64_ty, "cast.u128.fcast")?
                    }
                    _ => unreachable!(),
                };
                self.call_rt_helper(
                    "__fixunsdfti",
                    &[f64_ty.as_basic_type_enum()],
                    Some(int_ty.as_basic_type_enum()),
                    &[wide.as_basic_value_enum()],
                    span,
                )?
                .ok_or_else(|| {
                    CodegenError::with_span("unsigned 128-bit cast returned void", *span)
                })
            }
            _ => self.cast_value_to_basic_type(value, target, span),
        }
    }
}

/// Rejects a write through an immutable pointer or reference.
fn check_indirect_write(ty: &ast::Type, span: Span) -> CodegenResult<()> {
    let message = match ty.kind.as_ref() {
        ast::TypeKind::Pointer(ptr) if !ptr.is_mutable => "cannot write through immutable pointer",
        ast::TypeKind::Reference(r) if !r.is_mutable => "cannot write through immutable reference",
        _ => return Ok(()),
    };
    Err(CodegenError::with_span(message, span))
}

/// True when the type is an unsigned integer primitive.
fn type_is_unsigned(ty: &ast::Type) -> bool {
    matches!(
        ty.kind.as_ref(),
        ast::TypeKind::Primitive(
            ast::PrimitiveType::U8
                | ast::PrimitiveType::U16
                | ast::PrimitiveType::U32
                | ast::PrimitiveType::U64
                | ast::PrimitiveType::U128
        )
    )
}

fn is_address_of(expression: &ast::Expression) -> bool {
    matches!(expression.kind.as_ref(), ast::ExpressionKind::Reference { .. })
}

/// `*reference`.
fn dereferenced(reference: &ast::Expression) -> ast::Expression {
    ast::Expression {
        kind: Box::new(ast::ExpressionKind::Unary {
            operator: ast::UnaryOperator::Dereference,
            operand: Box::new(reference.clone()),
        }),
        span: reference.span,
        ty: Default::default(),
        methods: Default::default(),
    }
}
