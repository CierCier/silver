use super::LlvmIrGenerator;
use crate::codegen::{CodegenError, CodegenResult};
use crate::diagnostics::messages as msg;
use crate::parser::ast::{self, CheckedMathOp as Op, ExpressionKind as E};
use inkwell::IntPredicate;
use inkwell::types::IntType;
use inkwell::values::{BasicValue, BasicValueEnum, IntValue};

impl<'ctx> LlvmIrGenerator<'ctx> {
    pub(super) fn emit_checked_math(
        &mut self,
        expr: &ast::Expression,
        op: Op,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let E::MethodCall {
            receiver,
            arguments,
            ..
        } = expr.kind.as_ref()
        else {
            unreachable!()
        };
        let ty = self
            .recorded_expr_type(expr)
            .ok_or_else(|| CodegenError::with_span(msg::MISSING_CHECKED_MATH_TYPE, expr.span))?;
        let ast::TypeKind::Named(result) = ty.kind.as_ref() else {
            unreachable!()
        };
        let generics = result.generics.as_ref().unwrap();
        let target_ty = &generics[0];
        let err_ty = &generics[1];
        let int_ty = self.lower_basic_type(target_ty)?.into_int_type();
        let bits = int_ty.get_bit_width();
        let signed = matches!(
            target_ty.kind.as_ref(),
            ast::TypeKind::Primitive(
                ast::PrimitiveType::I8
                    | ast::PrimitiveType::I16
                    | ast::PrimitiveType::I32
                    | ast::PrimitiveType::I64
                    | ast::PrimitiveType::I128
            )
        );

        let err_int = self.lower_basic_type(err_ty)?.into_int_type();
        let err_variants = self.enum_variants.get("MathError").ok_or_else(|| {
            CodegenError::with_span("MathError enum is not registered", expr.span)
        })?;
        let variant_tag = |name: &str| -> CodegenResult<IntValue<'ctx>> {
            let tag = err_variants.get(name).copied().ok_or_else(|| {
                CodegenError::with_span(
                    format!("MathError enum is missing variant `{name}`"),
                    expr.span,
                )
            })?;
            Ok(err_int.const_int(tag as u64, false))
        };
        let tag_overflow = variant_tag("Overflow")?;
        let tag_underflow = variant_tag("Underflow")?;
        let tag_div_zero = variant_tag("DivisionByZero")?;

        let lhs = self.emit_checked_int_value(receiver, Some(int_ty), signed)?;

        let (valid, value, err_code) = match op {
            Op::Add => {
                let rhs = self.emit_checked_int_value(&arguments[0], Some(int_ty), signed)?;
                let (sum, ov) = self.emit_overflow_intrinsic(
                    if signed { "sadd" } else { "uadd" },
                    int_ty,
                    lhs,
                    rhs,
                    &expr.span,
                )?;
                let ok = self.builder.build_not(ov, "checked.ok")?;
                let err = if signed {
                    let rhs_neg = self.builder.build_int_compare(
                        IntPredicate::SLT,
                        rhs,
                        int_ty.const_zero(),
                        "checked.neg",
                    )?;
                    self.builder
                        .build_select(rhs_neg, tag_underflow, tag_overflow, "checked.err")?
                        .into_int_value()
                } else {
                    tag_overflow
                };
                (ok, sum, err)
            }
            Op::Sub => {
                let rhs = self.emit_checked_int_value(&arguments[0], Some(int_ty), signed)?;
                let (diff, ov) = self.emit_overflow_intrinsic(
                    if signed { "ssub" } else { "usub" },
                    int_ty,
                    lhs,
                    rhs,
                    &expr.span,
                )?;
                let ok = self.builder.build_not(ov, "checked.ok")?;
                let err = if signed {
                    let rhs_pos = self.builder.build_int_compare(
                        IntPredicate::SGT,
                        rhs,
                        int_ty.const_zero(),
                        "checked.pos",
                    )?;
                    self.builder
                        .build_select(rhs_pos, tag_underflow, tag_overflow, "checked.err")?
                        .into_int_value()
                } else {
                    tag_underflow
                };
                (ok, diff, err)
            }
            Op::Mul => {
                let rhs = self.emit_checked_int_value(&arguments[0], Some(int_ty), signed)?;
                if bits == 128 {
                    self.emit_checked_mul_128(
                        lhs,
                        rhs,
                        signed,
                        tag_overflow,
                        tag_underflow,
                        &expr.span,
                    )?
                } else {
                    let (prod, ov) = self.emit_overflow_intrinsic(
                        if signed { "smul" } else { "umul" },
                        int_ty,
                        lhs,
                        rhs,
                        &expr.span,
                    )?;
                    let ok = self.builder.build_not(ov, "checked.ok")?;
                    let err = if signed {
                        let lhs_neg = self.builder.build_int_compare(
                            IntPredicate::SLT,
                            lhs,
                            int_ty.const_zero(),
                            "checked.lneg",
                        )?;
                        let rhs_neg = self.builder.build_int_compare(
                            IntPredicate::SLT,
                            rhs,
                            int_ty.const_zero(),
                            "checked.rneg",
                        )?;
                        let diff_sign = self.builder.build_xor(lhs_neg, rhs_neg, "checked.sign")?;
                        self.builder
                            .build_select(diff_sign, tag_underflow, tag_overflow, "checked.err")?
                            .into_int_value()
                    } else {
                        tag_overflow
                    };
                    (ok, prod, err)
                }
            }
            Op::Div | Op::Rem => {
                let rhs = self.emit_checked_int_value(&arguments[0], Some(int_ty), signed)?;
                let is_zero = self.builder.build_int_compare(
                    IntPredicate::EQ,
                    rhs,
                    int_ty.const_zero(),
                    "checked.zero",
                )?;
                let (ok, err, safe_lhs, safe_rhs) = if signed {
                    let min_val = Self::signed_min_const(int_ty);
                    let is_min = self.builder.build_int_compare(
                        IntPredicate::EQ,
                        lhs,
                        min_val,
                        "checked.min",
                    )?;
                    let is_neg1 = self.builder.build_int_compare(
                        IntPredicate::EQ,
                        rhs,
                        int_ty.const_all_ones(),
                        "checked.neg1",
                    )?;
                    let is_min_neg1 =
                        self.builder.build_and(is_min, is_neg1, "checked.min_neg1")?;
                    let bad = self.builder.build_or(is_zero, is_min_neg1, "checked.bad")?;
                    let ok = self.builder.build_not(bad, "checked.ok")?;
                    let err = self
                        .builder
                        .build_select(is_zero, tag_div_zero, tag_overflow, "checked.err")?
                        .into_int_value();
                    let safe_lhs = self
                        .builder
                        .build_select(ok, lhs, int_ty.const_zero(), "checked.slhs")?
                        .into_int_value();
                    let safe_rhs = self
                        .builder
                        .build_select(ok, rhs, int_ty.const_int(1, false), "checked.srhs")?
                        .into_int_value();
                    (ok, err, safe_lhs, safe_rhs)
                } else {
                    let ok = self.builder.build_not(is_zero, "checked.ok")?;
                    let safe_rhs = self
                        .builder
                        .build_select(ok, rhs, int_ty.const_int(1, false), "checked.srhs")?
                        .into_int_value();
                    (ok, tag_div_zero, lhs, safe_rhs)
                };
                let wide = int_ty.get_bit_width() == 128;
                let res = match (op, signed) {
                    (Op::Div | Op::Rem, _) if wide => {
                        let helper = match (op, signed) {
                            (Op::Div, true) => "__divti3",
                            (Op::Div, false) => "__udivti3",
                            (_, true) => "__modti3",
                            (_, false) => "__umodti3",
                        };
                        self.call_wide_int_helper(helper, safe_lhs, safe_rhs, &expr.span)?
                    }
                    (Op::Div, true) => {
                        self.builder
                            .build_int_signed_div(safe_lhs, safe_rhs, "checked.sdiv")?
                    }
                    (Op::Div, false) => {
                        self.builder
                            .build_int_unsigned_div(safe_lhs, safe_rhs, "checked.udiv")?
                    }
                    (Op::Rem, true) => {
                        self.builder
                            .build_int_signed_rem(safe_lhs, safe_rhs, "checked.srem")?
                    }
                    (Op::Rem, false) => {
                        self.builder
                            .build_int_unsigned_rem(safe_lhs, safe_rhs, "checked.urem")?
                    }
                    _ => unreachable!(),
                };
                (ok, res, err)
            }
            Op::Neg => {
                if signed {
                    let min_val = Self::signed_min_const(int_ty);
                    let ok = self.builder.build_int_compare(
                        IntPredicate::NE,
                        lhs,
                        min_val,
                        "checked.ok",
                    )?;
                    let res = self.builder.build_int_neg(lhs, "checked.neg")?;
                    (ok, res, tag_overflow)
                } else {
                    let ok = self.builder.build_int_compare(
                        IntPredicate::EQ,
                        lhs,
                        int_ty.const_zero(),
                        "checked.ok",
                    )?;
                    (ok, int_ty.const_zero(), tag_underflow)
                }
            }
            Op::Abs => {
                let min_val = Self::signed_min_const(int_ty);
                let ok = self.builder.build_int_compare(
                    IntPredicate::NE,
                    lhs,
                    min_val,
                    "checked.ok",
                )?;
                let is_neg = self.builder.build_int_compare(
                    IntPredicate::SLT,
                    lhs,
                    int_ty.const_zero(),
                    "checked.neg",
                )?;
                let negated = self.builder.build_int_neg(lhs, "checked.abs.neg")?;
                let res = self
                    .builder
                    .build_select(is_neg, negated, lhs, "checked.abs")?
                    .into_int_value();
                (ok, res, tag_overflow)
            }
            Op::Shl | Op::Shr => {
                let shift_arg = &arguments[0];
                let shift_signed = !self.checked_int_is_unsigned(shift_arg);
                let raw_shift = self.emit_checked_int_value(shift_arg, None, shift_signed)?;
                let i128_ty = self.context.i128_type();
                let is_neg = if shift_signed {
                    self.builder.build_int_compare(
                        IntPredicate::SLT,
                        raw_shift,
                        raw_shift.get_type().const_zero(),
                        "checked.shneg",
                    )?
                } else {
                    self.context.bool_type().const_zero()
                };
                let wide_shift = self.builder.build_int_cast_sign_flag(
                    raw_shift,
                    i128_ty,
                    shift_signed,
                    "checked.shwide",
                )?;
                let too_big = self.builder.build_int_compare(
                    IntPredicate::UGE,
                    wide_shift,
                    i128_ty.const_int(u64::from(bits), false),
                    "checked.shbig",
                )?;
                let bad = self.builder.build_or(is_neg, too_big, "checked.shbad")?;
                let ok = self.builder.build_not(bad, "checked.ok")?;
                let err = self
                    .builder
                    .build_select(is_neg, tag_underflow, tag_overflow, "checked.err")?
                    .into_int_value();
                let shift_amt = self.builder.build_int_truncate_or_bit_cast(
                    wide_shift,
                    int_ty,
                    "checked.shamt",
                )?;
                let safe_amt = self
                    .builder
                    .build_select(ok, shift_amt, int_ty.const_zero(), "checked.sshamt")?
                    .into_int_value();
                let res = match op {
                    Op::Shl => self.builder.build_left_shift(lhs, safe_amt, "checked.shl")?,
                    Op::Shr => {
                        self.builder
                            .build_right_shift(lhs, safe_amt, signed, "checked.shr")?
                    }
                    _ => unreachable!(),
                };
                (ok, res, err)
            }
        };

        self.pack_checked_result(result, &ty, valid, value, err_code)
    }

    pub(super) fn signed_min_const(int_ty: IntType<'ctx>) -> IntValue<'ctx> {
        let bits = int_ty.get_bit_width();
        if bits == 128 {
            int_ty.const_int_arbitrary_precision(&[0, 1u64 << 63])
        } else {
            int_ty.const_int(1u64 << (bits - 1), false)
        }
    }

    fn checked_int_is_unsigned(&mut self, expr: &ast::Expression) -> bool {
        if let Some(ty) = self
            .recorded_expr_type(expr)
            .or_else(|| self.resolve_receiver_type(expr))
        {
            let inner = match ty.kind.as_ref() {
                ast::TypeKind::Reference(r) => &r.inner,
                _ => &ty,
            };
            if let ast::TypeKind::Primitive(prim) = inner.kind.as_ref() {
                return matches!(
                    prim,
                    ast::PrimitiveType::U8
                        | ast::PrimitiveType::U16
                        | ast::PrimitiveType::U32
                        | ast::PrimitiveType::U64
                        | ast::PrimitiveType::U128
                );
            }
        }
        self.expression_is_unsigned(expr)
    }

    fn emit_checked_int_value(
        &mut self,
        expr: &ast::Expression,
        expected: Option<IntType<'ctx>>,
        signed: bool,
    ) -> CodegenResult<IntValue<'ctx>> {
        if let E::Literal(ast::Literal::Integer(value)) = expr.kind.as_ref()
            && let Some(target_ty) = expected
        {
            return Ok(if target_ty.get_bit_width() == 128 {
                target_ty.const_int_arbitrary_precision(&[*value as u64, (*value >> 64) as u64])
            } else {
                target_ty.const_int(*value as u64, false)
            });
        }
        if let Some(target_ty) = expected
            && let E::Unary { operator, operand } = expr.kind.as_ref()
            && matches!(
                operator,
                ast::UnaryOperator::Plus
                    | ast::UnaryOperator::Minus
                    | ast::UnaryOperator::BitwiseNot
            )
        {
            let inner = self.emit_checked_int_value(operand, Some(target_ty), signed)?;
            return Ok(match operator {
                ast::UnaryOperator::Plus => inner,
                ast::UnaryOperator::Minus => self.builder.build_int_neg(inner, "checked.uneg")?,
                ast::UnaryOperator::BitwiseNot => self.builder.build_not(inner, "checked.bnot")?,
                _ => unreachable!(),
            });
        }
        let mut val = self.emit_expression_value(expr)?;
        // Auto-dereference `&T` / `&mut T` to primitive integer, matching operators.
        if !val.is_int_value()
            && let Some(ty) = self.resolve_receiver_type(expr)
            && let ast::TypeKind::Reference(reference) = ty.kind.as_ref()
        {
            let ptr = self.reference_data(val, expr.span)?;
            let inner_llvm = self.lower_basic_type(&reference.inner)?;
            val = self.load_value(inner_llvm, ptr, "checked.deref")?;
        }
        let iv = val.into_int_value();
        if let Some(target_ty) = expected
            && iv.get_type() != target_ty
        {
            return Ok(self.builder.build_int_cast_sign_flag(
                iv,
                target_ty,
                signed,
                "checked.cast",
            )?);
        }
        Ok(iv)
    }

    fn emit_overflow_intrinsic(
        &mut self,
        op: &str,
        int_ty: IntType<'ctx>,
        lhs: IntValue<'ctx>,
        rhs: IntValue<'ctx>,
        span: &crate::lexer::Span,
    ) -> CodegenResult<(IntValue<'ctx>, IntValue<'ctx>)> {
        let name = format!("llvm.{op}.with.overflow.i{}", int_ty.get_bit_width());
        let ret_ty = self
            .context
            .struct_type(&[int_ty.into(), self.context.bool_type().into()], false);
        let intrinsic = self.module.get_function(&name).unwrap_or_else(|| {
            let fn_ty = ret_ty.fn_type(&[int_ty.into(), int_ty.into()], false);
            self.module.add_function(&name, fn_ty, None)
        });
        let call = self
            .builder
            .build_call(intrinsic, &[lhs.into(), rhs.into()], "checked.ov")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::with_span(format!("{name} returned void"), *span))?
            .into_struct_value();
        let val = self
            .builder
            .build_extract_value(call, 0, "checked.val")?
            .into_int_value();
        let ov = self
            .builder
            .build_extract_value(call, 1, "checked.flag")?
            .into_int_value();
        Ok((val, ov))
    }

    /// Exact inline 128-bit checked multiplication without `__muloti4`.
    fn emit_checked_mul_128(
        &mut self,
        lhs: IntValue<'ctx>,
        rhs: IntValue<'ctx>,
        signed: bool,
        tag_overflow: IntValue<'ctx>,
        tag_underflow: IntValue<'ctx>,
        span: &crate::lexer::Span,
    ) -> CodegenResult<(IntValue<'ctx>, IntValue<'ctx>, IntValue<'ctx>)> {
        let i128_ty = self.context.i128_type();
        let zero = i128_ty.const_zero();
        let (neg, a, b) = if signed {
            let a_neg =
                self.builder
                    .build_int_compare(IntPredicate::SLT, lhs, zero, "mul128.aneg")?;
            let b_neg =
                self.builder
                    .build_int_compare(IntPredicate::SLT, rhs, zero, "mul128.bneg")?;
            let neg = self.builder.build_xor(a_neg, b_neg, "mul128.neg")?;
            let abs_a = self
                .builder
                .build_select(
                    a_neg,
                    self.builder.build_int_neg(lhs, "mul128.an")?,
                    lhs,
                    "mul128.absa",
                )?
                .into_int_value();
            let abs_b = self
                .builder
                .build_select(
                    b_neg,
                    self.builder.build_int_neg(rhs, "mul128.bn")?,
                    rhs,
                    "mul128.absb",
                )?
                .into_int_value();
            (Some(neg), abs_a, abs_b)
        } else {
            (None, lhs, rhs)
        };

        let shift64 = i128_ty.const_int(64, false);
        let lo_mask = i128_ty.const_int(u64::MAX, false);
        let a_hi = self.builder.build_right_shift(a, shift64, false, "mul128.ahi")?;
        let a_lo = self.builder.build_and(a, lo_mask, "mul128.alo")?;
        let b_hi = self.builder.build_right_shift(b, shift64, false, "mul128.bhi")?;
        let b_lo = self.builder.build_and(b, lo_mask, "mul128.blo")?;

        let a_hi_nz = self.builder.build_int_compare(IntPredicate::NE, a_hi, zero, "mul128.ahinz")?;
        let b_hi_nz = self.builder.build_int_compare(IntPredicate::NE, b_hi, zero, "mul128.bhinz")?;
        let both_hi = self.builder.build_and(a_hi_nz, b_hi_nz, "mul128.bothhi")?;

        let lo_lo = self.builder.build_int_mul(a_lo, b_lo, "mul128.lolo")?;
        let cross1 = self.builder.build_int_mul(a_hi, b_lo, "mul128.c1")?;
        let cross2 = self.builder.build_int_mul(a_lo, b_hi, "mul128.c2")?;
        let cross = self.builder.build_int_add(cross1, cross2, "mul128.cross")?;
        let cross_hi = self
            .builder
            .build_right_shift(cross, shift64, false, "mul128.chi")?;
        let cross_ov =
            self.builder
                .build_int_compare(IntPredicate::NE, cross_hi, zero, "mul128.cov")?;
        let cross_shifted = self
            .builder
            .build_left_shift(cross, shift64, "mul128.cshift")?;
        let (mag, add_ov) =
            self.emit_overflow_intrinsic("uadd", i128_ty, lo_lo, cross_shifted, span)?;
        let mag_ov = self.builder.build_or(
            both_hi,
            self.builder.build_or(cross_ov, add_ov, "mul128.ov1")?,
            "mul128.magov",
        )?;

        if let Some(is_neg) = neg {
            let max_pos = i128_ty.const_int_arbitrary_precision(&[u64::MAX, (1u64 << 63) - 1]);
            let max_neg = i128_ty.const_int_arbitrary_precision(&[0, 1u64 << 63]);
            let limit = self
                .builder
                .build_select(is_neg, max_neg, max_pos, "mul128.lim")?
                .into_int_value();
            let too_big = self
                .builder
                .build_int_compare(IntPredicate::UGT, mag, limit, "mul128.gt")?;
            let ov = self.builder.build_or(mag_ov, too_big, "mul128.ov")?;
            let ok = self.builder.build_not(ov, "checked.ok")?;
            let signed_res = self
                .builder
                .build_select(
                    is_neg,
                    self.builder.build_int_neg(mag, "mul128.resneg")?,
                    mag,
                    "mul128.res",
                )?
                .into_int_value();
            let err = self
                .builder
                .build_select(is_neg, tag_underflow, tag_overflow, "checked.err")?
                .into_int_value();
            Ok((ok, signed_res, err))
        } else {
            let ok = self.builder.build_not(mag_ov, "checked.ok")?;
            Ok((ok, mag, tag_overflow))
        }
    }

    fn pack_checked_result(
        &mut self,
        result: &ast::NamedType,
        ty: &ast::Type,
        valid: IntValue<'ctx>,
        value: IntValue<'ctx>,
        err_code: IntValue<'ctx>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let name = self.register_named_enum_monomorph(result, "Result");
        let layout = self.lower_basic_type(ty)?.into_struct_type();
        let slot = self.create_entry_alloca(self.insertion_function()?, &name, layout.into())?;
        self.store_value(slot, layout.const_zero())?;
        let tags = &self.enum_variants[&name];
        let ok_tag = self
            .context
            .i16_type()
            .const_int(tags["Ok"] as u64, false);
        let err_tag = self
            .context
            .i16_type()
            .const_int(tags["Err"] as u64, false);
        let tag_ptr = self
            .builder
            .build_struct_gep(layout, slot, 0, "checked.tag.ptr")?;
        let data_ptr = self
            .builder
            .build_struct_gep(layout, slot, 1, "checked.payload")?;

        let func = self.insertion_function()?;
        let ok_bb = self.context.append_basic_block(func, "checked.ok");
        let err_bb = self.context.append_basic_block(func, "checked.err");
        let done_bb = self.context.append_basic_block(func, "checked.done");
        self.builder
            .build_conditional_branch(valid, ok_bb, err_bb)?;

        self.builder.position_at_end(ok_bb);
        self.builder.build_store(tag_ptr, ok_tag)?;
        self.store_value(data_ptr, value.as_basic_value_enum())?;
        self.builder.build_unconditional_branch(done_bb)?;

        self.builder.position_at_end(err_bb);
        self.builder.build_store(tag_ptr, err_tag)?;
        self.store_value(data_ptr, err_code.as_basic_value_enum())?;
        self.builder.build_unconditional_branch(done_bb)?;

        self.builder.position_at_end(done_bb);
        self.load_stable_value(layout.into(), slot, &name)
            .map_err(Into::into)
    }
}
