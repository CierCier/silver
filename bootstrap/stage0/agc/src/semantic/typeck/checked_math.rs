use super::*;
use ast::{CheckedMathOp as Op, PrimitiveType as P};

impl TypeChecker {
    pub(super) fn check_checked_math(
        &mut self,
        expr: &ast::Expression,
        receiver_ty: &Type,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
    ) -> Option<Type> {
        let op = Op::from_method_name(&method.name)?;
        let recv = self.deref_primitive_operand(receiver_ty.clone());
        let Type::Primitive(prim) = &recv else {
            return None;
        };
        let is_int = matches!(
            prim,
            P::I8 | P::I16 | P::I32 | P::I64 | P::I128 | P::U8 | P::U16 | P::U32 | P::U64 | P::U128
        );
        if !is_int {
            // `f64` has no built-in one, so a trait can declare it.
            if self.methods.contains_key(&(self.method_key(&recv), method.name.clone())) {
                return None;
            }
            for arg in arguments {
                self.check_expr(arg, None);
            }
            self.error(msg::checked_math_non_integer(&method.name, &recv), method.span);
            return Some(Type::Unknown);
        }
        let signed = matches!(prim, P::I8 | P::I16 | P::I32 | P::I64 | P::I128);
        if op == Op::Abs && !signed {
            for arg in arguments {
                self.check_expr(arg, None);
            }
            self.error(msg::checked_math_unsigned_abs(&recv), method.span);
            return Some(Type::Unknown);
        }
        let expected_arity = op.arity();
        if arguments.len() != expected_arity {
            for arg in arguments {
                self.check_expr(arg, None);
            }
            self.error(
                msg::checked_math_arity(&method.name, expected_arity, arguments.len()),
                expr.span,
            );
            return Some(Type::Unknown);
        }
        match op {
            Op::Add | Op::Sub | Op::Mul | Op::Div | Op::Rem => {
                let arg = &arguments[0];
                let checked = self.check_expr(arg, Some(&recv));
                let arg_ty = self.deref_primitive_operand(checked);
                if arg_ty != Type::Unknown && arg_ty != recv {
                    self.error(
                        msg::checked_math_operand_mismatch(&method.name, &recv, &arg_ty),
                        arg.span,
                    );
                    return Some(Type::Unknown);
                }
            }
            Op::Shl | Op::Shr => {
                let arg = &arguments[0];
                let checked = self.check_expr(arg, Some(&Type::Primitive(P::U32)));
                let count = self.deref_primitive_operand(checked);
                if !matches!(count, Type::Primitive(P::U8 | P::U16 | P::U32) | Type::Unknown) {
                    self.error(msg::checked_math_shift_count(&method.name, &count), arg.span);
                    return Some(Type::Unknown);
                }
            }
            Op::Neg | Op::Abs => {}
        }
        let valid_math_error = self.enum_defs.get("MathError").is_some_and(|def| {
            ["Overflow", "Underflow", "DivisionByZero"].iter().all(|name| {
                def.variants
                    .get(*name)
                    .is_some_and(|variant| variant.payload.is_empty())
            })
        });
        if !valid_math_error {
            self.error(msg::INVALID_MATH_ERROR, expr.span);
            return Some(Type::Unknown);
        }
        *expr.ty.checked_math.borrow_mut() = Some(op);
        Some(Type::Named {
            path: vec!["Result".into()],
            generics: vec![
                recv,
                Type::Named {
                    path: vec!["MathError".into()],
                    generics: vec![],
                },
            ],
        })
    }

    /// Rejects a method that would hide a built-in one of the integer types.
    /// `std.integer` declares the built-in ones for generic code.
    pub(super) fn check_built_in_conflict(&mut self, self_ty: &Type, method: &ast::Identifier) {
        let Type::Primitive(prim) = self_ty else {
            return;
        };
        let Some((_, signed)) = Self::integer_layout(prim).filter(|_| *prim != P::Char) else {
            return;
        };
        let built_in = match Op::from_method_name(&method.name) {
            Some(Op::Abs) => signed,
            Some(_) => true,
            None => matches!(method.name.as_str(), "low_bits" | "same_bits"),
        };
        let in_std = crate::lexer::source_file(method.span.file)
            .is_some_and(|file| std::path::Path::new(&file.path).ends_with("std/integer.ag"));
        if built_in && !in_std {
            self.error(msg::built_in_method_conflict(&method.name, self_ty), method.span);
        }
    }
}
