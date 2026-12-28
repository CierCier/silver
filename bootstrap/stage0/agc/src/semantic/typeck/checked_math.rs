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
                let checked = self.check_expr(arg, None);
                let arg_ty = self.deref_primitive_operand(checked);
                let arg_is_int = matches!(
                    arg_ty,
                    Type::Primitive(
                        P::I8
                            | P::I16
                            | P::I32
                            | P::I64
                            | P::I128
                            | P::U8
                            | P::U16
                            | P::U32
                            | P::U64
                            | P::U128
                    )
                );
                if arg_ty != Type::Unknown && !arg_is_int {
                    self.error(msg::checked_math_shift_non_integer(&method.name, &arg_ty), arg.span);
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
}
