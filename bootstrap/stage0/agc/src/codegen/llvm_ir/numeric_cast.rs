use super::LlvmIrGenerator;
use crate::codegen::{CodegenError, CodegenResult};
use crate::diagnostics::messages as msg;
use crate::parser::ast::{self, ExpressionKind as E, NumericCast as Cast};
use inkwell::types::{BasicType, IntType};
use inkwell::values::{BasicValue, BasicValueEnum, FloatValue, IntValue};
use inkwell::{FloatPredicate, IntPredicate};

impl<'ctx> LlvmIrGenerator<'ctx> {
    pub(super) fn emit_numeric_cast(
        &mut self,
        expr: &ast::Expression,
        cast: &Cast,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let (E::Call { arguments, .. } | E::MethodCall { arguments, .. }) = expr.kind.as_ref()
        else {
            unreachable!()
        };
        let arg = &arguments[0];
        let ty = self
            .recorded_expr_type(expr)
            .ok_or_else(|| CodegenError::with_span(msg::MISSING_CAST_TYPE, expr.span))?;
        if matches!(cast, Cast::Format) {
            let fmt =
                super::entry::synthetic(E::Literal(ast::Literal::String("{}".into())), expr.span);
            return self.print_codegen(
                "format",
                expr,
                &[
                    ast::MacroArg::Expression(fmt),
                    ast::MacroArg::Expression(arg.clone()),
                ],
            );
        }
        if let Cast::Parse(name) = cast {
            let function = super::entry::synthetic(
                E::Identifier(ast::Identifier {
                    name: name.clone(),
                    span: expr.span,
                }),
                expr.span,
            );
            return self
                .emit_call_expression(&function, arguments, false, &expr.span)?
                .ok_or_else(|| CodegenError::with_span(msg::MISSING_PARSE_RESULT, expr.span));
        }
        // The lexer stores the upper half of u128 as negative i128 bits.
        // Preserve all 128 bits even when those bits fit a signed i64.
        if matches!(cast, Cast::Direct)
            && let E::Literal(ast::Literal::Integer(value)) = arg.kind.as_ref()
            && *value < 0
        {
            if matches!(
                ty.kind.as_ref(),
                ast::TypeKind::Primitive(
                    ast::PrimitiveType::F32 | ast::PrimitiveType::F64 | ast::PrimitiveType::F80
                )
            ) {
                let float_ty = self.lower_basic_type(&ty)?.into_float_type();
                let magnitude = (*value as u128).to_string();
                // Decimal digits from `u128::to_string` are always a valid LLVM float literal.
                return Ok(unsafe { float_ty.const_float_from_string(&magnitude) }
                    .as_basic_value_enum());
            }
            let magnitude = self
                .context
                .i128_type()
                .const_int_arbitrary_precision(&[*value as u64, (*value >> 64) as u64]);
            return self.cast_unsigned_value_to_ast_type(magnitude.into(), &ty, &expr.span);
        }
        let source = self.emit_expression_value(arg)?;
        match cast {
            Cast::Identity => {
                self.clear_drop_flag_of(arg)?;
                return Ok(source);
            }
            Cast::UnsignedTag => {
                return self.cast_unsigned_value_to_ast_type(source, &ty, &expr.span);
            }
            Cast::Direct => {
                if let BasicValueEnum::IntValue(iv) = source
                    && iv.get_type().get_bit_width() == 128
                    && matches!(
                        ty.kind.as_ref(),
                        ast::TypeKind::Primitive(
                            ast::PrimitiveType::F32
                                | ast::PrimitiveType::F64
                                | ast::PrimitiveType::F80
                        )
                    )
                {
                    let signed = !self.expression_is_unsigned(arg);
                    return self.emit_int128_to_float(iv, signed, &ty, &expr.span);
                }
                return self.cast_expr_to_ast_type(source, Some(arg), &ty, &expr.span);
            }
            Cast::User => return self.apply_user_cast(source, arg, &ty, &expr.span),
            _ => {}
        }
        let ast::TypeKind::Named(result) = ty.kind.as_ref() else {
            unreachable!()
        };
        let target = &result.generics.as_ref().unwrap()[0];
        let int = self.lower_basic_type(target)?.into_int_type();
        let bits = int.get_bit_width();
        let b = &self.builder;
        let (valid, value) = match cast {
            Cast::Float { signed, precision } => {
                let f = source.into_float_value();
                let ft = f.get_type();
                let exponent = bits - u32::from(*signed);
                let limit = ft.const_float(2f64.powi(exponent as i32));
                // The first invalid negative is min-1. When it rounds to min,
                // no representable fraction lies below min that truncates to min.
                let (predicate, lower) = if !signed {
                    (FloatPredicate::OGT, ft.const_float(-1.0))
                } else if exponent < *precision {
                    let min = b.build_float_neg(limit, "cast.min")?;
                    (
                        FloatPredicate::OGT,
                        b.build_float_sub(min, ft.const_float(1.0), "cast.below")?,
                    )
                } else {
                    (FloatPredicate::OGE, b.build_float_neg(limit, "cast.min")?)
                };
                let low = b.build_float_compare(predicate, f, lower, "cast.low")?;
                let high = b.build_float_compare(FloatPredicate::OLT, f, limit, "cast.high")?;
                let ok = b.build_and(low, high, "cast.valid")?;
                // Never feed NaN or an out-of-domain value to fptosi/fptoui.
                let safe = b.build_select(ok, f, ft.const_zero(), "cast.safe")?;
                let converted = self.emit_in_range_float_to_int(
                    safe.into_float_value(),
                    int,
                    *signed,
                    &expr.span,
                )?;
                (ok, converted)
            }
            Cast::Integer {
                signed,
                target_signed,
            } => {
                let x = source.into_int_value();
                let converted = b.build_int_cast_sign_flag(x, int, *signed, "cast.int")?;
                let back = b.build_int_cast_sign_flag(
                    converted,
                    x.get_type(),
                    *target_signed,
                    "cast.back",
                )?;
                let mut ok = b.build_int_compare(IntPredicate::EQ, back, x, "cast.exact")?;
                if signed != target_signed {
                    let s = if *signed { x } else { converted };
                    let positive = b.build_int_compare(
                        IntPredicate::SGE,
                        s,
                        s.get_type().const_zero(),
                        "cast.sign",
                    )?;
                    ok = b.build_and(ok, positive, "cast.valid")?;
                }
                (ok, converted)
            }
            Cast::Scalar | Cast::Tags(_) => {
                let wide = self.context.i128_type();
                let unsigned = self.expression_is_unsigned(arg);
                let b = &self.builder;
                let x = b.build_int_cast_sign_flag(
                    source.into_int_value(),
                    wide,
                    !unsigned,
                    "cast.wide",
                )?;
                let ok = if let Cast::Tags(tags) = cast {
                    let mut found = self.context.bool_type().const_zero();
                    for tag in tags.iter().filter(|v| !unsigned || **v >= 0) {
                        let n =
                            wide.const_int_arbitrary_precision(&[*tag as u64, (*tag >> 64) as u64]);
                        let eq = b.build_int_compare(IntPredicate::EQ, x, n, "cast.tag")?;
                        found = b.build_or(found, eq, "cast.found")?;
                    }
                    found
                } else {
                    let range = b.build_int_compare(
                        IntPredicate::ULE,
                        x,
                        wide.const_int(0x10ffff, false),
                        "char.range",
                    )?;
                    let offset =
                        b.build_int_sub(x, wide.const_int(0xd800, false), "char.offset")?;
                    let scalar = b.build_int_compare(
                        IntPredicate::UGE,
                        offset,
                        wide.const_int(0x800, false),
                        "char.scalar",
                    )?;
                    b.build_and(range, scalar, "char.valid")?
                };
                (ok, b.build_int_cast(x, int, "cast.value")?)
            }
            _ => unreachable!(),
        };
        let name = self.register_named_enum_monomorph(result, "Result");
        let layout = self.lower_basic_type(&ty)?.into_struct_type();
        let slot = self.create_entry_alloca(self.insertion_function()?, &name, layout.into())?;
        self.store_value(slot, layout.const_zero())?;
        let tags = &self.enum_variants[&name];
        let tag = |variant: &str| {
            self.context
                .i16_type()
                .const_int(tags[variant] as u64, false)
        };
        let tag_value = self
            .builder
            .build_select(valid, tag("Ok"), tag("Err"), "cast.tag")?;
        let tag_ptr = self
            .builder
            .build_struct_gep(layout, slot, 0, "cast.tag.ptr")?;
        self.builder.build_store(tag_ptr, tag_value)?;
        let data = self
            .builder
            .build_struct_gep(layout, slot, 1, "cast.payload")?;
        // CastError.OutOfRange is zero, including any unused payload bytes.
        let payload = self
            .builder
            .build_select(valid, value, int.const_zero(), "cast.data")?;
        self.store_value(data, payload.as_basic_value_enum())?;
        self.load_stable_value(layout.into(), slot, &name)
            .map_err(Into::into)
    }

    /// Exact round-to-nearest-even conversion from `i128` or `u128` to `f32`,
    /// `f64`, or `f80` without an intermediate `f64` rounding step.
    fn emit_int128_to_float(
        &mut self,
        value: inkwell::values::IntValue<'ctx>,
        signed: bool,
        target_ty: &ast::Type,
        span: &crate::lexer::Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let i128_ty = self.context.i128_type();
        let i64_ty = self.context.i64_type();
        let i32_ty = self.context.i32_type();
        let float_ty = self.lower_basic_type(target_ty)?.into_float_type();
        let prec: u64 = match target_ty.kind.as_ref() {
            ast::TypeKind::Primitive(ast::PrimitiveType::F32) => 24,
            ast::TypeKind::Primitive(ast::PrimitiveType::F64) => 53,
            ast::TypeKind::Primitive(ast::PrimitiveType::F80) => 64,
            _ => unreachable!(),
        };

        let (neg, mag) = if signed {
            let is_neg = self.builder.build_int_compare(
                IntPredicate::SLT,
                value,
                i128_ty.const_zero(),
                "i128f.neg",
            )?;
            let negated = self.builder.build_int_neg(value, "i128f.abs")?;
            let mag = self
                .builder
                .build_select(is_neg, negated, value, "i128f.mag")?
                .into_int_value();
            (Some(is_neg), mag)
        } else {
            (None, value)
        };

        let shift64 = i128_ty.const_int(64, false);
        let hi_128 = self.builder.build_right_shift(mag, shift64, false, "i128f.hi128")?;
        let hi = self.builder.build_int_truncate(hi_128, i64_ty, "i128f.hi")?;
        let lo = self.builder.build_int_truncate(mag, i64_ty, "i128f.lo")?;
        let is_small = self.builder.build_int_compare(
            IntPredicate::EQ,
            hi,
            i64_ty.const_zero(),
            "i128f.small",
        )?;

        let func = self.insertion_function()?;
        let small_bb = self.context.append_basic_block(func, "i128f.small");
        let wide_bb = self.context.append_basic_block(func, "i128f.wide");
        let merge_bb = self.context.append_basic_block(func, "i128f.merge");
        self.builder
            .build_conditional_branch(is_small, small_bb, wide_bb)?;

        // Fits in u64: LLVM's native uitofp i64 -> f32/f64/f80 rounds once.
        self.builder.position_at_end(small_bb);
        let small_val = self
            .builder
            .build_unsigned_int_to_float(lo, float_ty, "i128f.lo.f")?;
        self.builder.build_unconditional_branch(merge_bb)?;
        let small_end = self.builder.get_insert_block().unwrap();

        // hi != 0: round mag directly to `prec` bits (ties to even), then scale by 2^exp.
        self.builder.position_at_end(wide_bb);
        let ctlz = self.module.get_function("llvm.ctlz.i64").unwrap_or_else(|| {
            let fn_ty = i64_ty.fn_type(
                &[i64_ty.into(), self.context.bool_type().into()],
                false,
            );
            self.module.add_function("llvm.ctlz.i64", fn_ty, None)
        });
        let lz = self
            .builder
            .build_call(
                ctlz,
                &[hi.into(), self.context.bool_type().const_int(1, false).into()],
                "i128f.lz",
            )?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::with_span("llvm.ctlz.i64 returned void", *span))?
            .into_int_value();
        let bits = self
            .builder
            .build_int_sub(i64_ty.const_int(128, false), lz, "i128f.bits")?;
        let shift = self
            .builder
            .build_int_sub(bits, i64_ty.const_int(prec, false), "i128f.shift")?;
        let shift128 = self.builder.build_int_z_extend(shift, i128_ty, "i128f.shift128")?;
        let top128 = self
            .builder
            .build_right_shift(mag, shift128, false, "i128f.top128")?;
        let top = self.builder.build_int_truncate(top128, i64_ty, "i128f.top")?;
        let one128 = i128_ty.const_int(1, false);
        let mask = self.builder.build_int_sub(
            self.builder.build_left_shift(one128, shift128, "i128f.p2")?,
            one128,
            "i128f.mask",
        )?;
        let discarded = self.builder.build_and(mag, mask, "i128f.disc")?;
        let half_shift = self.builder.build_int_sub(shift128, one128, "i128f.hshift")?;
        let half = self.builder.build_left_shift(one128, half_shift, "i128f.half")?;
        let gt_half = self.builder.build_int_compare(
            IntPredicate::UGT,
            discarded,
            half,
            "i128f.gt",
        )?;
        let eq_half = self.builder.build_int_compare(
            IntPredicate::EQ,
            discarded,
            half,
            "i128f.eq",
        )?;
        let lsb = self
            .builder
            .build_and(top, i64_ty.const_int(1, false), "i128f.lsb")?;
        let is_odd = self.builder.build_int_compare(
            IntPredicate::NE,
            lsb,
            i64_ty.const_zero(),
            "i128f.odd",
        )?;
        let tie_up = self.builder.build_and(eq_half, is_odd, "i128f.tie")?;
        let round_up = self.builder.build_or(gt_half, tie_up, "i128f.up")?;
        let round_inc = self.builder.build_int_z_extend(round_up, i64_ty, "i128f.inc")?;
        let rounded = self.builder.build_int_add(top, round_inc, "i128f.rounded")?;
        let carry_limit = if prec == 64 { 0 } else { 1u64 << prec };
        let carry = self.builder.build_int_compare(
            IntPredicate::EQ,
            rounded,
            i64_ty.const_int(carry_limit, false),
            "i128f.carry",
        )?;
        let leading = i64_ty.const_int(1u64 << (prec - 1), false);
        let mantissa = self
            .builder
            .build_select(carry, leading, rounded, "i128f.mant")?
            .into_int_value();
        let carry_i64 = self.builder.build_int_z_extend(carry, i64_ty, "i128f.carry64")?;
        let exp = self.builder.build_int_add(shift, carry_i64, "i128f.exp")?;

        let mant_f = self
            .builder
            .build_unsigned_int_to_float(mantissa, float_ty, "i128f.mant.f")?;
        let scale = match target_ty.kind.as_ref() {
            ast::TypeKind::Primitive(ast::PrimitiveType::F32) => {
                let exp32 = self.builder.build_int_truncate(exp, i32_ty, "i128f.exp32")?;
                let biased = self
                    .builder
                    .build_int_add(exp32, i32_ty.const_int(127, false), "i128f.biased")?;
                let bits32 = self.builder.build_left_shift(
                    biased,
                    i32_ty.const_int(23, false),
                    "i128f.sbits",
                )?;
                self.builder
                    .build_bit_cast(bits32, self.context.f32_type(), "i128f.scale")?
                    .into_float_value()
            }
            ast::TypeKind::Primitive(ast::PrimitiveType::F64) => {
                let biased = self
                    .builder
                    .build_int_add(exp, i64_ty.const_int(1023, false), "i128f.biased")?;
                let bits64 = self.builder.build_left_shift(
                    biased,
                    i64_ty.const_int(52, false),
                    "i128f.sbits",
                )?;
                self.builder
                    .build_bit_cast(bits64, self.context.f64_type(), "i128f.scale")?
                    .into_float_value()
            }
            ast::TypeKind::Primitive(ast::PrimitiveType::F80) => {
                let biased = self
                    .builder
                    .build_int_add(exp, i64_ty.const_int(1023, false), "i128f.biased")?;
                let bits64 = self.builder.build_left_shift(
                    biased,
                    i64_ty.const_int(52, false),
                    "i128f.sbits",
                )?;
                let scale64 = self
                    .builder
                    .build_bit_cast(bits64, self.context.f64_type(), "i128f.scale64")?
                    .into_float_value();
                self.builder
                    .build_float_ext(scale64, float_ty, "i128f.scale")?
            }
            _ => unreachable!(),
        };
        let wide_val = self.builder.build_float_mul(mant_f, scale, "i128f.wide")?;
        self.builder.build_unconditional_branch(merge_bb)?;
        let wide_end = self.builder.get_insert_block().unwrap();

        self.builder.position_at_end(merge_bb);
        let phi = self.builder.build_phi(float_ty, "i128f.res")?;
        phi.add_incoming(&[(&small_val, small_end), (&wide_val, wide_end)]);
        let magnitude_f = phi.as_basic_value().into_float_value();
        let result = if let Some(is_neg) = neg {
            let neg_f = self.builder.build_float_neg(magnitude_f, "i128f.negf")?;
            self.builder
                .build_select(is_neg, neg_f, magnitude_f, "i128f.signed")?
        } else {
            magnitude_f.as_basic_value_enum()
        };
        Ok(result)
    }

    /// Exact truncation toward zero from a range-checked `f80` value into
    /// `i128` or `u128`, preserving all 64 significand bits.
    fn emit_f80_to_int128(
        &mut self,
        value: inkwell::values::FloatValue<'ctx>,
        signed: bool,
    ) -> CodegenResult<inkwell::values::IntValue<'ctx>> {
        let ft = value.get_type();
        let i64_ty = self.context.i64_type();
        let i128_ty = self.context.i128_type();
        let (neg, mag_f) = if signed {
            let is_neg = self.builder.build_float_compare(
                FloatPredicate::OLT,
                value,
                ft.const_zero(),
                "f80i.neg",
            )?;
            let negated = self.builder.build_float_neg(value, "f80i.abs")?;
            let mag = self
                .builder
                .build_select(is_neg, negated, value, "f80i.mag")?
                .into_float_value();
            (Some(is_neg), mag)
        } else {
            (None, value)
        };

        let two64 = ft.const_float(18446744073709551616.0);
        let is_large = self
            .builder
            .build_float_compare(FloatPredicate::OGE, mag_f, two64, "f80i.large")?;
        let func = self.insertion_function()?;
        let small_bb = self.context.append_basic_block(func, "f80i.small");
        let large_bb = self.context.append_basic_block(func, "f80i.large");
        let merge_bb = self.context.append_basic_block(func, "f80i.merge");
        self.builder
            .build_conditional_branch(is_large, large_bb, small_bb)?;

        self.builder.position_at_end(small_bb);
        let small_lo = self
            .builder
            .build_float_to_unsigned_int(mag_f, i64_ty, "f80i.lo")?;
        let small_val = self
            .builder
            .build_int_z_extend(small_lo, i128_ty, "f80i.small128")?;
        self.builder.build_unconditional_branch(merge_bb)?;
        let small_end = self.builder.get_insert_block().unwrap();

        self.builder.position_at_end(large_bb);
        let scaled = self.builder.build_float_div(mag_f, two64, "f80i.scaled")?;
        let hi = self
            .builder
            .build_float_to_unsigned_int(scaled, i64_ty, "f80i.hi")?;
        let hi_f = self
            .builder
            .build_unsigned_int_to_float(hi, ft, "f80i.hif")?;
        let hi_scaled = self.builder.build_float_mul(hi_f, two64, "f80i.hiscaled")?;
        let rem_f = self.builder.build_float_sub(mag_f, hi_scaled, "f80i.rem")?;
        let lo = self
            .builder
            .build_float_to_unsigned_int(rem_f, i64_ty, "f80i.remlo")?;
        let hi128 = self.builder.build_int_z_extend(hi, i128_ty, "f80i.hi128")?;
        let hi_shifted = self.builder.build_left_shift(
            hi128,
            i128_ty.const_int(64, false),
            "f80i.hishift",
        )?;
        let lo128 = self.builder.build_int_z_extend(lo, i128_ty, "f80i.lo128")?;
        let large_val = self.builder.build_or(hi_shifted, lo128, "f80i.large128")?;
        self.builder.build_unconditional_branch(merge_bb)?;
        let large_end = self.builder.get_insert_block().unwrap();

        self.builder.position_at_end(merge_bb);
        let phi = self.builder.build_phi(i128_ty, "f80i.mag")?;
        phi.add_incoming(&[(&small_val, small_end), (&large_val, large_end)]);
        let mag = phi.as_basic_value().into_int_value();
        if let Some(is_neg) = neg {
            let neg_mag = self.builder.build_int_neg(mag, "f80i.negmag")?;
            Ok(self
                .builder
                .build_select(is_neg, neg_mag, mag, "f80i.signed")?
                .into_int_value())
        } else {
            Ok(mag)
        }
    }

    /// Converts a float already known to be finite and within the target
    /// integer's truncated range.
    pub(crate) fn emit_in_range_float_to_int(
        &mut self,
        value: FloatValue<'ctx>,
        int_ty: IntType<'ctx>,
        signed: bool,
        span: &crate::lexer::Span,
    ) -> CodegenResult<IntValue<'ctx>> {
        let bits = int_ty.get_bit_width();
        let ft = value.get_type();
        if bits == 128 {
            if ft == self.context.x86_f80_type() {
                return self.emit_f80_to_int128(value, signed);
            }
            let f64_ty = self.context.f64_type();
            let wide = if ft == f64_ty {
                value
            } else {
                self.builder
                    .build_float_cast(value, f64_ty, "cast.f128.fcast")?
            };
            let helper = if signed { "__fixdfti" } else { "__fixunsdfti" };
            let r = self
                .call_rt_helper(
                    helper,
                    &[f64_ty.as_basic_type_enum()],
                    Some(int_ty.as_basic_type_enum()),
                    &[wide.as_basic_value_enum()],
                    span,
                )?
                .ok_or_else(|| CodegenError::with_span("128-bit float cast returned void", *span))?;
            return Ok(r.into_int_value());
        }
        if signed {
            self.builder
                .build_float_to_signed_int(value, int_ty, "cast.f2i")
                .map_err(|e| CodegenError::with_span(format!("float-to-int cast failed: {e}"), *span))
        } else {
            self.builder
                .build_float_to_unsigned_int(value, int_ty, "cast.f2u")
                .map_err(|e| CodegenError::with_span(format!("unsigned float cast failed: {e}"), *span))
        }
    }

    /// Saturating float-to-integer conversion (`conv.cast`): truncates toward
    /// zero, maps NaN to 0, and clamps out-of-range values to `[min, max]`.
    pub(crate) fn emit_saturating_float_to_int(
        &mut self,
        value: FloatValue<'ctx>,
        int_ty: IntType<'ctx>,
        signed: bool,
        span: &crate::lexer::Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let bits = int_ty.get_bit_width();
        let ft = value.get_type();
        let zero_f = ft.const_zero();
        if bits == 1 {
            return self
                .builder
                .build_float_compare(FloatPredicate::UNE, value, zero_f, "cast.f2b")
                .map(|v| v.as_basic_value_enum())
                .map_err(|e| CodegenError::with_span(format!("float-to-bool cast failed: {e}"), *span));
        }
        let zero_i = int_ty.const_zero();
        if !signed {
            // `2^bits` is exact in f64/f80 for all widths, exact in f32 up to
            // 64 bits, and +inf in f32 for 128 bits (larger than every finite f32).
            let limit = ft.const_float(2f64.powi(bits as i32));
            let is_high = self
                .builder
                .build_float_compare(FloatPredicate::OGE, value, limit, "sat.high")?;
            let is_low_or_nan = self
                .builder
                .build_float_compare(FloatPredicate::ULE, value, zero_f, "sat.low")?;
            let out_of_range = self.builder.build_or(is_high, is_low_or_nan, "sat.oob")?;
            let safe = self
                .builder
                .build_select(out_of_range, zero_f, value, "sat.safe")?
                .into_float_value();
            let converted = self.emit_in_range_float_to_int(safe, int_ty, false, span)?;
            let max_val = int_ty.const_all_ones();
            let clamped_high = self
                .builder
                .build_select(is_high, max_val, converted, "sat.clamped_hi")?
                .into_int_value();
            let result = self
                .builder
                .build_select(is_low_or_nan, zero_i, clamped_high, "sat.res")?;
            return Ok(result);
        }
        // `2^(bits - 1)` and `-2^(bits - 1)` are exact in f32, f64, and f80
        // for every signed integer width `8..=128`.
        let limit = ft.const_float(2f64.powi((bits - 1) as i32));
        let neg_limit = self.builder.build_float_neg(limit, "sat.neg_limit")?;
        let is_nan = self
            .builder
            .build_float_compare(FloatPredicate::UNO, value, value, "sat.nan")?;
        let is_high = self
            .builder
            .build_float_compare(FloatPredicate::OGE, value, limit, "sat.high")?;
        let is_low = self
            .builder
            .build_float_compare(FloatPredicate::OLE, value, neg_limit, "sat.low")?;
        let oob1 = self.builder.build_or(is_nan, is_high, "sat.oob1")?;
        let out_of_range = self.builder.build_or(oob1, is_low, "sat.oob")?;
        let safe = self
            .builder
            .build_select(out_of_range, zero_f, value, "sat.safe")?
            .into_float_value();
        let converted = self.emit_in_range_float_to_int(safe, int_ty, true, span)?;
        let (min_val, max_val) = if bits == 128 {
            (
                int_ty.const_int_arbitrary_precision(&[0, 1u64 << 63]),
                int_ty.const_int_arbitrary_precision(&[u64::MAX, (1u64 << 63) - 1]),
            )
        } else {
            (
                int_ty.const_int(1u64 << (bits - 1), false),
                int_ty.const_int((1u64 << (bits - 1)) - 1, false),
            )
        };
        let clamped_high = self
            .builder
            .build_select(is_high, max_val, converted, "sat.clamped_hi")?
            .into_int_value();
        let clamped_low = self
            .builder
            .build_select(is_low, min_val, clamped_high, "sat.clamped_lo")?
            .into_int_value();
        let result = self
            .builder
            .build_select(is_nan, zero_i, clamped_low, "sat.res")?;
        Ok(result)
    }
}
