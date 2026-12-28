use super::LlvmIrGenerator;
use crate::codegen::{CodegenError, CodegenResult};
use crate::diagnostics::messages as msg;
use crate::parser::ast::{self, ExpressionKind as E, NumericCast as Cast};
use inkwell::values::{BasicValue, BasicValueEnum};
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
            Cast::Direct => return self.cast_expr_to_ast_type(source, Some(arg), &ty, &expr.span),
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
                (
                    ok,
                    self.cast_expr_to_ast_type(safe, Some(arg), target, &expr.span)?
                        .into_int_value(),
                )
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
}
