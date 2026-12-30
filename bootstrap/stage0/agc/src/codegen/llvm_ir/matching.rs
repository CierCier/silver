//! Arm lowering shared by `match` statements and `match` expressions.

use rustc_hash::FxHashMap as HashMap;

use inkwell::basic_block::BasicBlock;
use inkwell::types::{BasicType, StructType};
use inkwell::values::{BasicValue, BasicValueEnum, IntValue, PointerValue};
use inkwell::{AddressSpace, FloatPredicate, IntPredicate};

use crate::codegen::llvm_ir::{LlvmIrGenerator, VarInfo};
use crate::codegen::{CodegenError, CodegenResult};
use crate::parser::ast;

/// The matched value and what the arms share while testing it.
struct Scrutinee<'a, 'ctx> {
    expression: &'a ast::Expression,
    /// The `__eq` that compares it with a string pattern.
    comparison: &'a ast::MethodSlot,
    value: BasicValueEnum<'ctx>,
    /// Its own storage, when it is a place.
    address: Option<(PointerValue<'ctx>, ast::Type, Option<PointerValue<'ctx>>)>,
    temporary: Option<PointerValue<'ctx>>,
    /// Enum arms read one scratch copy, spilled in the first enum arm's test
    /// block, which dominates every later test.
    place: Option<(StructType<'ctx>, PointerValue<'ctx>)>,
    /// A guard that runs may write the scrutinee's storage, so a later arm
    /// re-reads it instead of binding payloads the write already replaced.
    guard_ran: bool,
}

impl<'ctx> LlvmIrGenerator<'ctx> {
    /// Emits the tests, bindings and guards of `arms`, calling `emit_body` with
    /// each arm's scope open and the block after the match. Returns that block
    /// and the block reached when no arm matched.
    pub(crate) fn emit_match_arms(
        &mut self,
        expression: &ast::Expression,
        comparison: &ast::MethodSlot,
        arms: &[ast::MatchArm],
        label: &str,
        mut emit_body: impl FnMut(&mut Self, &ast::MatchArm, BasicBlock<'ctx>) -> CodegenResult<()>,
    ) -> CodegenResult<(BasicBlock<'ctx>, BasicBlock<'ctx>)> {
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for match expression"))?;
        let (value, address, temporary) = self.emit_match_scrutinee(expression, arms)?;
        let mut scrutinee = Scrutinee {
            expression,
            comparison,
            value,
            address,
            temporary,
            place: None,
            guard_ran: false,
        };
        let end_bb = self
            .context
            .append_basic_block(function, &format!("{label}.end"));
        let mut test_bb = self.insertion_block()?;

        for (index, arm) in arms.iter().enumerate() {
            let arm_bb = self
                .context
                .append_basic_block(function, &format!("{label}.arm.{index}"));
            let next_bb = self
                .context
                .append_basic_block(function, &format!("{label}.next.{index}"));
            self.builder.position_at_end(test_bb);

            let catch_all = match &arm.pattern.kind {
                ast::PatternKind::Wildcard
                | ast::PatternKind::Identifier(_)
                | ast::PatternKind::Move(_) => {
                    self.builder.build_unconditional_branch(arm_bb)?;
                    true
                }
                ast::PatternKind::Literal(literal) => {
                    let matched = self.emit_match_literal_test(&scrutinee, literal, arm, label)?;
                    self.builder
                        .build_conditional_branch(matched, arm_bb, next_bb)?;
                    false
                }
                ast::PatternKind::NegativeInteger(value) => {
                    let matched = self.emit_match_negative_int_test(&scrutinee, *value, arm, label)?;
                    self.builder
                        .build_conditional_branch(matched, arm_bb, next_bb)?;
                    false
                }
                ast::PatternKind::Nan => {
                    let BasicValueEnum::FloatValue(value) = scrutinee.value else {
                        return Err(CodegenError::with_span(
                            "'nan' pattern requires a floating-point scrutinee",
                            arm.pattern.span,
                        ));
                    };
                    let matched = self.builder.build_float_compare(
                        FloatPredicate::UNO,
                        value,
                        value,
                        &format!("{label}.nan"),
                    )?;
                    self.builder
                        .build_conditional_branch(matched, arm_bb, next_bb)?;
                    false
                }
                ast::PatternKind::Inf { negative } => {
                    let BasicValueEnum::FloatValue(value) = scrutinee.value else {
                        return Err(CodegenError::with_span(
                            "'inf' pattern requires a floating-point scrutinee",
                            arm.pattern.span,
                        ));
                    };
                    let inf = if *negative { f64::NEG_INFINITY } else { f64::INFINITY };
                    let expected = value.get_type().const_float(inf);
                    let matched = self.builder.build_float_compare(
                        FloatPredicate::OEQ,
                        value,
                        expected,
                        &format!("{label}.inf"),
                    )?;
                    self.builder
                        .build_conditional_branch(matched, arm_bb, next_bb)?;
                    false
                }
                ast::PatternKind::Range {
                    start,
                    end,
                    inclusive,
                } => {
                    let matched =
                        self.emit_match_range_test(&scrutinee, start, end, *inclusive, arm, label)?;
                    self.builder
                        .build_conditional_branch(matched, arm_bb, next_bb)?;
                    false
                }
                ast::PatternKind::Enum { .. } => {
                    self.emit_match_enum_arm(&mut scrutinee, arm, arm_bb, next_bb)?;
                    false
                }
                _ => {
                    return Err(CodegenError::with_span(
                        "match pattern kind is not supported in LLVM IR codegen yet",
                        arm.pattern.span,
                    ));
                }
            };
            // An enum arm has entered its block to bind the payload.
            if !matches!(arm.pattern.kind, ast::PatternKind::Enum { .. }) {
                self.builder.position_at_end(arm_bb);
                self.push_scope();
            }
            if let ast::PatternKind::Identifier(identifier) = &arm.pattern.kind {
                self.bind_match_value(&scrutinee, identifier)?;
            }

            if let Some(guard) = &arm.guard {
                scrutinee.guard_ran = true;
                let BasicValueEnum::IntValue(condition) = self.emit_expression_value(guard)? else {
                    return Err(CodegenError::with_span(
                        "match guard must evaluate to a boolean condition",
                        guard.span,
                    ));
                };
                let body_bb = self
                    .context
                    .append_basic_block(function, &format!("{label}.body.{index}"));
                self.builder
                    .build_conditional_branch(condition, body_bb, next_bb)?;
                self.builder.position_at_end(body_bb);
            }

            emit_body(self, arm, end_bb)?;
            self.pop_scope();
            test_bb = next_bb;
            if catch_all && arm.guard.is_none() {
                break;
            }
        }
        Ok((end_bb, test_bb))
    }

    fn emit_match_negative_int_test(
        &mut self,
        scrutinee: &Scrutinee<'_, 'ctx>,
        literal: i128,
        arm: &ast::MatchArm,
        label: &str,
    ) -> CodegenResult<IntValue<'ctx>> {
        let BasicValueEnum::IntValue(value) = scrutinee.value else {
            return Err(CodegenError::with_span(
                "negative integer pattern requires an integer scrutinee",
                arm.pattern.span,
            ));
        };
        let int_ty = value.get_type();
        let expected = if int_ty.get_bit_width() > 64 {
            let bits = literal as u128;
            int_ty.const_int_arbitrary_precision(&[bits as u64, (bits >> 64) as u64])
        } else {
            int_ty.const_int(literal as i64 as u64, true)
        };
        let name = format!("{label}.neg_int");
        Ok(self
            .builder
            .build_int_compare(IntPredicate::EQ, value, expected, &name)?)
    }

    fn emit_match_range_test(
        &mut self,
        scrutinee: &Scrutinee<'_, 'ctx>,
        start: &ast::Expression,
        end: &ast::Expression,
        inclusive: bool,
        arm: &ast::MatchArm,
        label: &str,
    ) -> CodegenResult<IntValue<'ctx>> {
        let scrutinee_ty = self.require_expr_type(scrutinee.expression)?;
        // A bare integer literal scrutinee (`match 15 { lo..hi: ... }`) lowers
        // as `i64` even when the checker typed it as `i32`; coerce it to its
        // checked scalar type so both `icmp` operands always share one width.
        let scrutinee_val = self.cast_expr_to_ast_type(
            scrutinee.value,
            Some(scrutinee.expression),
            &scrutinee_ty,
            &scrutinee.expression.span,
        )?;
        let BasicValueEnum::IntValue(value) = scrutinee_val else {
            return Err(CodegenError::with_span(
                "range pattern requires an integer or char scrutinee",
                arm.pattern.span,
            ));
        };
        let unsigned = super::operators::range_is_unsigned(&scrutinee_ty);
        let (start_int, end_int) = self.emit_range_bounds(start, end, &scrutinee_ty)?;
        let lower_pred = if unsigned {
            IntPredicate::UGE
        } else {
            IntPredicate::SGE
        };
        let upper_pred = match (unsigned, inclusive) {
            (true, true) => IntPredicate::ULE,
            (true, false) => IntPredicate::ULT,
            (false, true) => IntPredicate::SLE,
            (false, false) => IntPredicate::SLT,
        };
        let ge_start = self.builder.build_int_compare(
            lower_pred,
            value,
            start_int,
            &format!("{label}.range.lo"),
        )?;
        let upper_ok = self.builder.build_int_compare(
            upper_pred,
            value,
            end_int,
            &format!("{label}.range.hi"),
        )?;
        Ok(self
            .builder
            .build_and(ge_start, upper_ok, &format!("{label}.range"))?)
    }

    fn emit_match_literal_test(
        &mut self,
        scrutinee: &Scrutinee<'_, 'ctx>,
        literal: &ast::Literal,
        arm: &ast::MatchArm,
        label: &str,
    ) -> CodegenResult<IntValue<'ctx>> {
        let span = arm.pattern.span;
        Ok(match (scrutinee.value, literal) {
            (BasicValueEnum::IntValue(value), ast::Literal::Integer(literal)) => {
                let expected = value
                    .get_type()
                    .const_int_from_string(
                        &literal.to_string(),
                        inkwell::types::StringRadix::Decimal,
                    )
                    .unwrap_or_else(|| value.get_type().const_int(*literal as u64, true));
                let name = format!("{label}.int");
                self.builder
                    .build_int_compare(IntPredicate::EQ, value, expected, &name)?
            }
            (BasicValueEnum::IntValue(value), ast::Literal::Bool(literal)) => {
                let expected = value.get_type().const_int(u64::from(*literal), false);
                let name = format!("{label}.bool");
                self.builder
                    .build_int_compare(IntPredicate::EQ, value, expected, &name)?
            }
            (BasicValueEnum::IntValue(value), ast::Literal::Char(literal)) => {
                let expected = value.get_type().const_int(*literal as u64, false);
                let name = format!("{label}.char");
                self.builder
                    .build_int_compare(IntPredicate::EQ, value, expected, &name)?
            }
            (BasicValueEnum::FloatValue(value), ast::Literal::Float(literal)) => {
                let expected = value.get_type().const_float(*literal);
                let name = format!("{label}.f");
                self.builder
                    .build_float_compare(FloatPredicate::OEQ, value, expected, &name)?
            }
            (BasicValueEnum::PointerValue(_), ast::Literal::String(literal)) => {
                let expected = self.intern_string_literal(literal)?.as_basic_value_enum();
                let equal = &ast::BinaryOperator::Equal;
                self.emit_strcmp_comparison(scrutinee.value, equal, expected, &span)?
                    .into_int_value()
            }
            (BasicValueEnum::StructValue(_), ast::Literal::String(literal)) => self
                .emit_match_str_eq(
                    scrutinee.expression,
                    scrutinee.comparison,
                    scrutinee.value,
                    &scrutinee.address,
                    literal,
                    span,
                )?,
            _ => {
                return Err(CodegenError::with_span(
                    "unsupported match literal for scrutinee type",
                    span,
                ));
            }
        })
    }

    /// Tests an enum pattern and leaves the builder in `arm_bb`, in a new scope
    /// holding the payload bindings.
    fn emit_match_enum_arm(
        &mut self,
        scrutinee: &mut Scrutinee<'_, 'ctx>,
        arm: &ast::MatchArm,
        arm_bb: BasicBlock<'ctx>,
        next_bb: BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        let ast::PatternKind::Enum {
            path,
            variant,
            data,
        } = &arm.pattern.kind
        else {
            unreachable!("caller matched an enum pattern");
        };
        // The type checker validated any enum that the pattern names. That name
        // is of the template where the scrutinee's enum is a const instance.
        let enum_name = if let Some(ty) = self.resolve_receiver_type(scrutinee.expression)
            && let Some(named) = Self::extract_named_type_owned(&ty)
            && named.path.len() == 1
        {
            named.path[0].name.clone()
        } else if path.len() == 1 {
            path[0].name.clone()
        } else {
            return Err(CodegenError::with_span(
                "enum type path must be a single name in match",
                arm.pattern.span,
            ));
        };
        let unknown_enum = || {
            CodegenError::with_span(
                format!("unknown enum '{enum_name}' in match"),
                arm.pattern.span,
            )
        };
        let unknown_variant = || {
            CodegenError::with_span(
                format!("unknown variant '{}' in enum '{enum_name}'", variant.name),
                variant.span,
            )
        };
        let concrete_name = self.concrete_enum_name(&enum_name, scrutinee.expression);

        let Some(struct_ty) = self.enum_payload_layouts.get(&concrete_name).copied() else {
            // A unit enum is its discriminant.
            let BasicValueEnum::IntValue(value) = scrutinee.value else {
                return Err(CodegenError::with_span(
                    "unit enum match requires integer scrutinee",
                    arm.pattern.span,
                ));
            };
            if !self.enum_variants.contains_key(&enum_name) {
                return Err(unknown_enum());
            }
            let expected = self
                .enum_member_constant(&enum_name, &variant.name)
                .ok_or_else(unknown_variant)?
                .into_int_value();
            let matched = self.builder.build_int_compare(
                IntPredicate::EQ,
                value,
                expected,
                "match.enum.disc",
            )?;
            self.builder
                .build_conditional_branch(matched, arm_bb, next_bb)?;
            self.builder.position_at_end(arm_bb);
            self.push_scope();
            return Ok(());
        };

        let place = self.spill_match_scrutinee(scrutinee, struct_ty)?;
        let tag_ptr = self
            .builder
            .build_struct_gep(struct_ty, place, 0, "match.tag.ptr")?;
        let tag = self
            .builder
            .build_load(self.context.i16_type(), tag_ptr, "match.tag")?
            .into_int_value();
        let discriminant = *self
            .enum_variants
            .get(&enum_name)
            .ok_or_else(unknown_enum)?
            .get(&variant.name)
            .ok_or_else(unknown_variant)?;
        let expected = self
            .context
            .i16_type()
            .const_int(discriminant as u64, false);
        let matched =
            self.builder
                .build_int_compare(IntPredicate::EQ, tag, expected, "match.enum.tag")?;
        self.builder
            .build_conditional_branch(matched, arm_bb, next_bb)?;
        self.builder.position_at_end(arm_bb);
        self.push_scope();

        let Some(data) = data else { return Ok(()) };
        let payload_types = self
            .enum_variant_payload_types
            .get(&concrete_name)
            .and_then(|variants| variants.get(&variant.name))
            .cloned()
            .unwrap_or_default();
        let substitutions: HashMap<String, ast::Type> = self
            .resolve_receiver_type(scrutinee.expression)
            .and_then(|ty| Self::extract_named_type_owned(&ty))
            .map(|named| self.type_arguments(&enum_name, &named))
            .unwrap_or_default();
        let (bindings, any_move) = Self::match_payload_bindings(data, payload_types.len());
        if bindings.is_empty() {
            return Ok(());
        }
        let data_ptr = self
            .builder
            .build_struct_gep(struct_ty, place, 1, "match.data.ptr")?;
        let payload: Vec<ast::Type> = payload_types
            .iter()
            .map(|ty| Self::substitute_generic_type(ty, &substitutions))
            .collect();
        let offsets = self.enum_payload_field_offsets(&payload)?;
        // Resolve the scrutinee's storage and release its drop state before any
        // arm binding can shadow its name. When any payload moves, the arm owns
        // every payload, so each one leaves that storage. An enum with nothing
        // to drop is copied: its storage stays usable.
        let consumed = any_move
            && match self.resolve_receiver_type(scrutinee.expression) {
                Some(ty) => self.type_needs_drop_glue(&ty, &mut Vec::new())?,
                None => true,
            };
        let moved_from = scrutinee
            .address
            .as_ref()
            .filter(|_| consumed)
            .map(|(ptr, _, _)| *ptr);
        self.release_match_scrutinee_ownership(
            scrutinee.expression,
            consumed,
            &scrutinee.address,
            scrutinee.temporary,
        )?;
        for (index, ty) in payload.iter().enumerate() {
            let llvm_ty = self.lower_basic_type(ty)?;
            let Some((binding, is_move)) = bindings.get(index).cloned().flatten() else {
                continue;
            };
            let field = self.payload_field_ptr(data_ptr, offsets[index], "match.field.gep")?;
            let field = self.builder.build_pointer_cast(
                field,
                self.context.ptr_type(AddressSpace::default()),
                "data.cast",
            )?;
            let value = self.load_value(llvm_ty, field, &binding.name)?;
            let function = self.insertion_function()?;
            let slot = self.create_entry_alloca(function, &binding.name, llvm_ty)?;
            let clean = self.sanitize_escaping_value(value, ty, binding.span)?;
            let (value, promoted_slot) = if let ast::TypeKind::Reference(reference) = ty.kind.as_ref()
                && reference.is_mutable
                && self.is_tracked_borrow(&binding)
            {
                self.promote_external_mutable_reference(
                    clean,
                    &reference.inner,
                    &binding.name,
                    binding.span,
                    None,
                )?
            } else {
                (clean, None)
            };
            self.store_value(slot, value)?;
            if let Some(info) = promoted_slot {
                self.promoted_ref_slots.insert(slot, info);
            }
            self.emit_debug_variable(&binding.name, ty, &binding.span, slot, None)?;
            // An owned binding is mutable, as typeck binds it.
            self.insert_match_binding(&binding.name, slot, ty.clone(), is_move || any_move);
            if is_move || any_move {
                if !self.register_owner_state(&binding, ty, slot, true)? {
                    self.register_drop_flag(&binding.name, ty, slot)?;
                }
            } else {
                // The matched enum keeps the payload the tag proved present.
                self.borrowed_binding_states
                    .insert(slot, self.initialized_reference_state());
            }
            if let Some(origin) = moved_from {
                let data =
                    self.builder
                        .build_struct_gep(struct_ty, origin, 1, "match.orig.data")?;
                let moved = self.payload_field_ptr(data, offsets[index], "match.orig.slot")?;
                self.store_value(moved, llvm_ty.const_zero())?;
            }
        }
        Ok(())
    }

    fn spill_match_scrutinee(
        &mut self,
        scrutinee: &mut Scrutinee<'_, 'ctx>,
        struct_ty: StructType<'ctx>,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let value_ty = scrutinee.value.get_type();
        if let Some((ty, place)) = scrutinee.place
            && ty == struct_ty
        {
            if scrutinee.guard_ran
                && let Some((live, _, _)) = &scrutinee.address
            {
                let current = self.load_value(value_ty, *live, "match.scrut.reload")?;
                self.store_value(place, current)?;
            }
            return Ok(place);
        }
        let function = self.insertion_function()?;
        let place =
            self.create_entry_alloca(function, "match.scrut.ptr", struct_ty.as_basic_type_enum())?;
        // A scrutinee of another layout leaves the rest of the copy zeroed
        // rather than undefined.
        if value_ty != struct_ty.as_basic_type_enum() {
            self.store_value(place, struct_ty.const_zero())?;
        }
        self.store_value(place, scrutinee.value)?;
        scrutinee.place = Some((struct_ty, place));
        Ok(place)
    }

    fn payload_field_ptr(
        &self,
        data: PointerValue<'ctx>,
        offset: u64,
        name: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        if offset == 0 {
            return Ok(data);
        }
        let index = self.context.i32_type().const_int(offset, false);
        // SAFETY: the offset lies inside the enum's payload storage.
        Ok(unsafe {
            self.builder
                .build_gep(self.context.i8_type(), data, &[index], name)
        }?)
    }

    /// Binds the whole scrutinee to an identifier pattern.
    fn bind_match_value(
        &mut self,
        scrutinee: &Scrutinee<'_, 'ctx>,
        identifier: &ast::Identifier,
    ) -> CodegenResult<()> {
        let value = if scrutinee.guard_ran
            && let Some((live, _, _)) = &scrutinee.address
        {
            self.load_value(scrutinee.value.get_type(), *live, "match.ident.reload")?
        } else {
            scrutinee.value
        };
        let function = self.insertion_function()?;
        let slot = self.create_entry_alloca(function, &identifier.name, value.get_type())?;
        self.store_value(slot, value)?;
        let ty = self.require_expr_type(scrutinee.expression)?;
        self.insert_match_binding(&identifier.name, slot, ty, false);
        Ok(())
    }

    fn insert_match_binding(
        &mut self,
        name: &str,
        ptr: PointerValue<'ctx>,
        ty: ast::Type,
        is_mutable: bool,
    ) {
        if let Some(scope) = self.variables.last_mut() {
            let info = VarInfo {
                ptr,
                ty,
                is_mutable,
                is_volatile: false,
                drop_flag: None,
                field_flags: Vec::new(),
            };
            scope.insert(name.to_string(), info);
        }
    }
}
