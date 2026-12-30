//! Operators: unary, binary and assignment, the conditional forms and
//! address-of / move, with the overload and generic-guard rules they share.

use super::overload::MethodSite;
use super::*;

const BOOL: Type = Type::Primitive(ast::PrimitiveType::Bool);

/// `char` against `u8` or `u16`, which compare without a cast.
fn is_char_byte_pair(left: &Type, right: &Type) -> bool {
    use ast::PrimitiveType as P;
    let is_char = |ty: &Type| matches!(ty, Type::Primitive(P::Char));
    let fits = |ty: &Type| matches!(ty, Type::Primitive(P::Char | P::U8 | P::U16));
    is_char(left) && fits(right) || is_char(right) && fits(left)
}

impl TypeChecker {
    pub(super) fn check_unary(
        &mut self,
        operator: &ast::UnaryOperator,
        operand: &ast::Expression,
        expr: &ast::Expression,
        expected: Option<&Type>,
    ) -> Type {
        use ast::UnaryOperator as Op;
        let span = expr.span;
        // Signed literals: `-n` / `+n` are range-checked as a single value
        // (so `i8 x = -128` is legal while `u8 x = -5` errors) instead of
        // checking the positive magnitude in isolation.
        if matches!(operator, Op::Minus | Op::Plus)
            && let ast::ExpressionKind::Literal(ast::Literal::Integer(n)) = operand.kind.as_ref()
        {
            let ty = self.type_integer_literal_value(
                *n as u128,
                *operator == Op::Minus,
                expected,
                &span,
            );
            set_expression_type(operand, ty.clone());
            return ty;
        }
        // `-'é'` is the negated code point.
        if *operator == Op::Minus
            && let ast::ExpressionKind::Literal(ast::Literal::Char(value)) = operand.kind.as_ref()
            && let Some(Type::Primitive(prim)) = expected
            && Self::integer_layout(prim).is_some()
            && *prim != ast::PrimitiveType::Char
        {
            let ty = Type::Primitive(prim.clone());
            self.char_misfit(*value, true, expected, span);
            set_expression_type(operand, ty.clone());
            return ty;
        }
        let operand_expected = expected.filter(|ty| self.is_numeric_type(ty) || is_bool(ty));
        let ty = self.check_operand(operand, operand_expected);
        let (builtin, result) = match operator {
            Op::Plus | Op::Minus => (self.is_numeric_type(&ty), ty.clone()),
            Op::Not => (is_bool(&ty), BOOL),
            Op::BitwiseNot => (self.is_integer_type(&ty), ty.clone()),
            Op::Dereference => {
                return match ty {
                    Type::Pointer { inner, .. } | Type::Reference { inner, .. } => *inner,
                    _ => {
                        self.error(
                            format!(
                                "dereference requires pointer or reference operand, found {ty}"
                            ),
                            span,
                        );
                        ty
                    }
                };
            }
            Op::Increment | Op::Decrement => {
                if !self.is_incdec_type(&ty) {
                    self.error("increment/decrement requires numeric or pointer operand", span);
                }
                return ty;
            }
        };
        if builtin {
            return result;
        }
        // `+` has no overload.
        if let Some(method) = unary_operator_method_name(operator)
            && !self.enum_backing_type(&ty).is_some()
            && !matches!(ty, Type::Pointer { .. })
            && let Some(overloaded) = self.resolve_method_overload_types(
                &ty,
                method,
                &[],
                None,
                MethodCallStyle::Instance,
                None,
                MethodSite::of(expr, span),
            )
        {
            return overloaded;
        }
        let requirement = match operator {
            Op::Plus | Op::Minus => "unary +/- requires numeric operand",
            Op::Not => "logical not requires bool",
            _ => "bitwise not requires integer",
        };
        self.error(format!("{requirement}, found {ty}"), span);
        result
    }

    pub(super) fn check_postfix(
        &mut self,
        operator: &ast::UnaryOperator,
        operand: &ast::Expression,
        span: Span,
    ) -> Type {
        let ty = self.check_expr(operand, None);
        if !matches!(operator, ast::UnaryOperator::Increment | ast::UnaryOperator::Decrement) {
            self.error(msg::INVALID_POSTFIX_OPERATOR, span);
            return Type::Unknown;
        }
        if !self.is_incdec_type(&ty) {
            self.error(
                format!("increment/decrement requires numeric or pointer operand, found {ty}"),
                span,
            );
        }
        ty
    }

    pub(super) fn check_binary(&mut self, expr: &ast::Expression, expected: Option<&Type>) -> Type {
        use ast::BinaryOperator as Op;
        let ast::ExpressionKind::Binary { left, operator, right } = expr.kind.as_ref() else {
            unreachable!("check_binary takes a binary expression");
        };
        match operator {
            Op::Add | Op::Subtract | Op::Multiply | Op::Divide | Op::Modulo => {
                self.check_arithmetic(expr, left, operator, right, expected)
            }
            Op::Equal
            | Op::NotEqual
            | Op::Less
            | Op::Greater
            | Op::LessEqual
            | Op::GreaterEqual => self.check_comparison(expr, left, operator, right),
            Op::LogicalAnd | Op::LogicalOr => {
                let left_ty = self.check_expr(left, None);
                let right_ty = self.check_expr(right, None);
                for ty in [left_ty, right_ty] {
                    if !is_bool(&ty) && !self.is_implicitly_castable(&ty, &BOOL) {
                        self.error(
                            format!("logical operator requires bool operands, found {ty}"),
                            expr.span,
                        );
                    }
                }
                BOOL
            }
            Op::BitwiseAnd | Op::BitwiseOr | Op::BitwiseXor | Op::LeftShift | Op::RightShift => {
                self.check_bitwise(expr, left, operator, right, expected)
            }
            Op::Assign => self.check_assignment(expr, left, right),
            Op::Range | Op::RangeInclusive => {
                self.check_range_value(expr, left, operator, right, expected)
            }
            _ => self.check_compound_assignment(expr, left, operator, right),
        }
    }

    /// A range that is not the iterable of a `for`: a `Range<T>` or
    /// `RangeInclusive<T>` of `std.range`, which code generation builds from
    /// the fields named here.
    fn check_range_value(
        &mut self,
        expr: &ast::Expression,
        left: &ast::Expression,
        operator: &ast::BinaryOperator,
        right: &ast::Expression,
        expected: Option<&Type>,
    ) -> Type {
        let (name, fields): (_, &[&str]) = match operator {
            ast::BinaryOperator::Range => ("Range", &["start", "end"]),
            _ => ("RangeInclusive", &["start", "end", "exhausted"]),
        };
        let expected = match expected {
            Some(Type::Named { path, generics })
                if path
                    .last()
                    .is_some_and(|path| matches!(path.as_str(), "Range" | "RangeInclusive")) =>
            {
                generics.first()
            }
            _ => None,
        };
        let element = self.check_range_bounds(left, right, expected, expr.span);
        if element == Type::Unknown {
            return Type::Unknown;
        }
        let valid_range = self.struct_defs.get(name).is_some_and(|def| {
            if def.type_params.len() != 1 || def.field_order != fields {
                return false;
            }
            let param =
                Type::Named { path: vec![def.type_params[0].clone()], generics: Vec::new() };
            def.fields.get("start") == Some(&param)
                && def.fields.get("end") == Some(&param)
                && (fields.len() == 2
                    || def.fields.get("exhausted")
                        == Some(&Type::Primitive(ast::PrimitiveType::Bool)))
        });
        if !valid_range {
            self.error(msg::range_type_missing(name), expr.span);
            return Type::Unknown;
        }
        Type::Named { path: vec![name.to_string()], generics: vec![element] }
    }

    /// The operands of an arithmetic or bitwise operator, references to
    /// primitives read through. `None` when one already has its own error.
    fn check_value_operands(
        &mut self,
        left: &ast::Expression,
        right: &ast::Expression,
        expected: Option<&Type>,
    ) -> Option<(Type, Type)> {
        let numeric_expected = expected.filter(|ty| self.is_numeric_type(ty)).cloned();
        let (left_ty, right_ty) =
            self.check_binary_operands(left, right, numeric_expected.as_ref());
        let left_ty = self.deref_primitive_operand(left_ty);
        let right_ty = self.deref_primitive_operand(right_ty);
        (left_ty != Type::Unknown && right_ty != Type::Unknown).then_some((left_ty, right_ty))
    }

    fn check_arithmetic(
        &mut self,
        expr: &ast::Expression,
        left: &ast::Expression,
        operator: &ast::BinaryOperator,
        right: &ast::Expression,
        expected: Option<&Type>,
    ) -> Type {
        let Some((left_ty, right_ty)) = self.check_value_operands(left, right, expected) else {
            return Type::Unknown;
        };
        // Pointer arithmetic: p + i, i + p, p - i (str is a byte pointer,
        // so s + n / s - n work too).
        if let Some(pointer) = self.pointer_arith_result(&left_ty, &right_ty, operator) {
            return pointer;
        }
        if self.is_numeric_type(&left_ty) && self.is_numeric_type(&right_ty) {
            return self.common_numeric_type(&left_ty, &right_ty).unwrap_or_else(|| {
                self.error(Self::mixed_operands_message(&left_ty, &right_ty), expr.span);
                Type::Unknown
            });
        }
        // `check_instance_operator` holds each instance to this type.
        if self.defer_operator_if_generic(
            &left_ty,
            &right_ty,
            operator,
            MethodSite::of(expr, expr.span),
        ) {
            return left_ty.referent().clone();
        }
        if let Some(ty) = self.resolve_operator_overload(&left_ty, &right_ty, operator, expr) {
            return ty;
        }
        self.error(
            format!("binary operator requires numeric operands, got {left_ty} and {right_ty}"),
            expr.span,
        );
        Type::Unknown
    }

    fn check_bitwise(
        &mut self,
        expr: &ast::Expression,
        left: &ast::Expression,
        operator: &ast::BinaryOperator,
        right: &ast::Expression,
        expected: Option<&Type>,
    ) -> Type {
        let Some((left_ty, right_ty)) = self.check_value_operands(left, right, expected) else {
            return Type::Unknown;
        };
        if self.is_integer_type(&left_ty) && self.is_integer_type(&right_ty) {
            if matches!(operator, ast::BinaryOperator::LeftShift | ast::BinaryOperator::RightShift)
            {
                return left_ty;
            }
            return self.common_numeric_type(&left_ty, &right_ty).unwrap_or_else(|| {
                self.error(Self::mixed_operands_message(&left_ty, &right_ty), expr.span);
                Type::Unknown
            });
        }
        if self.defer_operator_if_generic(
            &left_ty,
            &right_ty,
            operator,
            MethodSite::of(expr, expr.span),
        ) {
            return left_ty.referent().clone();
        }
        if !self.enum_backing_type(&left_ty).is_some()
            && let Some(ty) = self.resolve_operator_overload(&left_ty, &right_ty, operator, expr)
        {
            return ty;
        }
        if self.enum_backing_type(&left_ty).is_some() || self.enum_backing_type(&right_ty).is_some()
        {
            self.error(msg::bitwise_operator_requires_integers(&left_ty, &right_ty), expr.span);
        }
        Type::Unknown
    }

    fn check_comparison(
        &mut self,
        expr: &ast::Expression,
        left: &ast::Expression,
        operator: &ast::BinaryOperator,
        right: &ast::Expression,
    ) -> Type {
        let is_null = |e: &ast::Expression| {
            matches!(e.kind.as_ref(), ast::ExpressionKind::Literal(ast::Literal::Null))
        };
        let is_equality =
            matches!(operator, ast::BinaryOperator::Equal | ast::BinaryOperator::NotEqual);
        let (left_ty, right_ty) = if is_equality && (is_null(left) || is_null(right)) {
            if is_null(left) && is_null(right) {
                self.error(msg::AMBIGUOUS_NULL, expr.span);
                return BOOL;
            }
            if is_null(right) {
                let left_ty = self.check_expr(left, None);
                if left_ty == Type::Unknown {
                    return BOOL;
                }
                let right_ty = self.check_expr(right, Some(&left_ty));
                (left_ty, right_ty)
            } else {
                let right_ty = self.check_expr(right, None);
                if right_ty == Type::Unknown {
                    return BOOL;
                }
                let left_ty = self.check_expr(left, Some(&right_ty));
                (left_ty, right_ty)
            }
        } else {
            self.check_binary_operands(left, right, None)
        };
        if left_ty == Type::Unknown || right_ty == Type::Unknown {
            return BOOL;
        }
        let is_address = |ty: &Type| matches!(ty, Type::Reference { .. } | Type::Pointer { .. });
        // `==` and `!=` on two references compare addresses.
        let identity = is_equality && is_address(&left_ty) && is_address(&right_ty);
        let (left_ty, right_ty) = if identity {
            (left_ty, right_ty)
        } else {
            (self.deref_primitive_operand(left_ty), self.deref_primitive_operand(right_ty))
        };
        // char vs byte (u8/u16): both widen losslessly, so `buf[i] == 'x'`
        // needs no cast.
        if is_char_byte_pair(&left_ty, &right_ty) {
            return BOOL;
        }
        if self.is_numeric_type(&left_ty) && self.is_numeric_type(&right_ty) {
            // Mixed operands need a lossless common type, as in arithmetic,
            // so `i32 -1 < u32 1` never silently becomes an unsigned
            // comparison (#214).
            if self.common_numeric_type(&left_ty, &right_ty).is_none() {
                self.error(Self::mixed_operands_message(&left_ty, &right_ty), expr.span);
            }
            return BOOL;
        }
        // References are ordered by what they refer to, raw pointers by address.
        let is_function = is_equality && matches!(left_ty, Type::Function { .. });
        if left_ty == right_ty
            && (identity || is_function || matches!(left_ty, Type::Pointer { .. }))
        {
            return BOOL;
        }
        // Matching generic type params: the comparison is checked at
        // monomorphization time via the recorded implicit guard.
        if left_ty == right_ty
            && left_ty.referent().bare_name().is_some_and(|name| !self.known_types.contains(name))
        {
            self.defer_operator_if_generic(
                &left_ty,
                &right_ty,
                operator,
                MethodSite::of(expr, expr.span),
            );
            return BOOL;
        }
        if let Some(ty) = self.resolve_operator_overload(&left_ty, &right_ty, operator, expr) {
            if !self.is_implicitly_castable(&ty, &BOOL) {
                self.error(format!("comparison operator must return bool, found {ty}"), expr.span);
            }
            return BOOL;
        }
        if left_ty != right_ty
            && !self.defer_operator_if_generic(
                &left_ty,
                &right_ty,
                operator,
                MethodSite::of(expr, expr.span),
            )
        {
            self.error(
                format!("comparison operands must match, got {left_ty} and {right_ty}"),
                expr.span,
            );
        }
        BOOL
    }

    /// Rejects writing through a `const` binding or one of its fields.
    fn check_target_mutable(&mut self, target: &ast::Expression) {
        let (ident, field) = match target.kind.as_ref() {
            ast::ExpressionKind::Identifier(ident) => (ident, false),
            ast::ExpressionKind::FieldAccess { object, .. } => match object.kind.as_ref() {
                ast::ExpressionKind::Identifier(ident) => (ident, true),
                _ => return,
            },
            _ => return,
        };
        if matches!(self.lookup(&ident.name), Some((_, false))) {
            let message = if field {
                msg::cannot_assign_const_field(&ident.name)
            } else {
                msg::cannot_assign_const(&ident.name)
            };
            self.error(message, ident.span);
        }
    }

    fn check_assignment(
        &mut self,
        expr: &ast::Expression,
        left: &ast::Expression,
        right: &ast::Expression,
    ) -> Type {
        let left_ty = self.check_expr(left, None);
        // The target's type flows into the value, as in a `let` with an
        // annotation: `items[0] = { .id = 1 }` (#179).
        let target = (left_ty != Type::Unknown).then_some(&left_ty);
        let right_ty = self.check_expr(right, target);
        self.record_implicit_cast(right, &right_ty, &left_ty);
        if !self.lambdas.frames.is_empty() && !self.type_is_copy(&right_ty) {
            self.consume_capture(right);
        }
        if is_mutex_type(&left_ty) && !is_mutex_type(&right_ty) && right_ty != Type::Unknown {
            // Assigning a plain value to a `shared T` meant its value.
            let name = match left.kind.as_ref() {
                ast::ExpressionKind::Identifier(identifier) => identifier.name.as_str(),
                _ => "this value",
            };
            self.error(msg::shared_value_outside_lock(name), expr.span);
        } else if left_ty != right_ty && !self.is_implicitly_castable(&right_ty, &left_ty) {
            self.error(
                msg::assignment_type_mismatch(&left_ty, &right_ty)
                    + &self.lossy_conversion_note(&right_ty, &left_ty),
                expr.span,
            );
        }
        self.check_target_mutable(left);
        self.record_index_set(left, &left_ty);
        left_ty
    }

    /// Records which `__index_set` stores `value` in `target`, if it has type
    /// parameters. Storing by an index is not checked against its declaration.
    fn record_index_set(&mut self, target: &ast::Expression, value: &Type) {
        let ast::ExpressionKind::Index { object, index } = target.kind.as_ref() else { return };
        let (Some(object), Some(index)) = (object.ty.get(), index.ty.get()) else { return };
        let (object, index) = (Type::from_ast(&object), Type::from_ast(&index));
        // Any other type stores in place.
        let mut owner = &object;
        while let Type::Reference { inner, .. } = owner {
            owner = inner;
        }
        if !matches!(owner, Type::Named { .. } | Type::Slice { .. }) {
            return;
        }
        let method = ast::BoundMethod {
            receiver: object,
            is_static: false,
            of_trait: None,
            of_trait_args: Vec::new(),
            arguments: vec![index, value.clone()],
            type_arguments: Vec::new(),
        };
        let choice = if self.is_current_type_param(&method.receiver) {
            Some(ast::MethodChoice::Bound(method))
        } else {
            match self.method_of_instance(target, "__index_set", &method) {
                Ok(found) => found.declared.map(ast::MethodChoice::Declared),
                Err(errors) => return self.errors.extend(errors),
            }
        };
        if let Some(choice) = choice {
            target.methods.set(ast::MethodCallee { name: "__index_set".to_string(), choice });
        }
    }

    fn check_compound_assignment(
        &mut self,
        expr: &ast::Expression,
        left: &ast::Expression,
        operator: &ast::BinaryOperator,
        right: &ast::Expression,
    ) -> Type {
        let left_ty = self.check_expr(left, None);
        let operand = self.deref_primitive_operand(left_ty.clone());
        let target = self.numeric_type(&operand).is_some().then_some(&operand);
        let right_ty = self.check_expr(right, target);
        self.check_target_mutable(left);
        self.record_index_set(left, &left_ty);
        let Some(base) = operator.compound_base() else {
            unreachable!("not a compound assignment");
        };
        if self.enum_backing_type(&left_ty).is_some() {
            let right_ty = self.deref_primitive_operand(right_ty);
            if left_ty != right_ty && !self.is_implicitly_castable(&right_ty, &left_ty) {
                self.error(
                    msg::assignment_type_mismatch(&left_ty, &right_ty)
                        + &self.lossy_conversion_note(&right_ty, &left_ty),
                    expr.span,
                );
            }
            use ast::BinaryOperator as Op;
            if matches!(
                base,
                Op::BitwiseAnd | Op::BitwiseOr | Op::BitwiseXor | Op::LeftShift | Op::RightShift
            ) && (!self.is_integer_type(&left_ty) || !self.is_integer_type(&right_ty))
            {
                self.error(
                    msg::bitwise_assignment_requires_integers(&left_ty, &right_ty),
                    expr.span,
                );
            }
        } else {
            // `p += n` steps a raw pointer, as `p + n` does.
            let stepped = matches!(left_ty, Type::Pointer { .. })
                .then(|| self.pointer_arith_result(&left_ty, &right_ty, &base))
                .flatten();
            let result = stepped
                .or_else(|| self.resolve_operator_overload(&left_ty, &right_ty, &base, expr));
            // `a += b` on an `&mut M` stores an `M` in what `a` refers to.
            let stored = left_ty.referent();
            if let Some(result) = result
                && result != *stored
                && !self.is_implicitly_castable(&result, stored)
            {
                self.error(msg::assignment_type_mismatch(stored, &result), expr.span);
            }
        }
        left_ty
    }

    pub(super) fn check_ternary(
        &mut self,
        expr: &ast::Expression,
        condition: &ast::Expression,
        then_expr: &ast::Expression,
        else_expr: &ast::Expression,
        expected: Option<&Type>,
    ) -> Type {
        let is_operand = std::mem::take(&mut self.ternary_is_operand) && expected.is_some();
        self.check_condition("ternary", condition);
        // A literal branch takes the other branch's type (#214).
        let adopts = |this: &mut Self, typed: &ast::Expression, literal: &ast::Expression| {
            let typed_ty = this.check_expr(typed, None);
            let hint = this.numeric_type(&typed_ty).is_some().then(|| typed_ty.clone());
            let literal_ty = this.check_expr(literal, hint.as_ref());
            (typed_ty, literal_ty)
        };
        let is_null = |e: &ast::Expression| {
            matches!(e.kind.as_ref(), ast::ExpressionKind::Literal(ast::Literal::Null))
        };
        let then_null = is_null(then_expr);
        let else_null = is_null(else_expr);
        let then_literal = Self::is_context_typed_literal(then_expr);
        let else_literal = Self::is_context_typed_literal(else_expr);
        let (then_ty, else_ty) = if expected.is_none() && else_null && !then_null {
            let then_ty = self.check_expr(then_expr, None);
            let hint = (then_ty != Type::Unknown).then_some(&then_ty);
            let else_ty = self.check_expr(else_expr, hint);
            (then_ty, else_ty)
        } else if expected.is_none() && then_null && !else_null {
            let else_ty = self.check_expr(else_expr, None);
            let hint = (else_ty != Type::Unknown).then_some(&else_ty);
            let then_ty = self.check_expr(then_expr, hint);
            (then_ty, else_ty)
        } else if expected.is_none() && then_null && else_null {
            self.error(msg::AMBIGUOUS_NULL, expr.span);
            return Type::Unknown;
        } else if expected.is_none() && else_literal && !then_literal {
            adopts(self, then_expr, else_expr)
        } else if expected.is_none() && then_literal && !else_literal {
            let (else_ty, then_ty) = adopts(self, else_expr, then_expr);
            (then_ty, else_ty)
        } else if is_operand && then_literal != else_literal {
            let (typed, literal) =
                if else_literal { (then_expr, else_expr) } else { (else_expr, then_expr) };
            let typed_ty = self.check_operand(typed, expected);
            let adopts = self.numeric_type(&typed_ty).is_some()
                && Self::literal_can_adopt(literal, &typed_ty);
            let literal_ty =
                self.check_expr(literal, if adopts { Some(&typed_ty) } else { expected });
            if else_literal { (typed_ty, literal_ty) } else { (literal_ty, typed_ty) }
        } else if is_operand && !then_literal {
            (self.check_operand(then_expr, expected), self.check_operand(else_expr, expected))
        } else {
            // `flag ? <past i64> : 1`: both branches take the wide type.
            let wide = (expected.is_none() && Self::is_integer_literal_tree(expr))
                .then_some(Type::Primitive(ast::PrimitiveType::I128));
            let mut check = |branch| {
                let hint = wide.as_ref().filter(|_| Self::natural_literal_type(branch).is_some());
                self.check_expr(branch, expected.or(hint))
            };
            (check(then_expr), check(else_expr))
        };
        if then_ty == else_ty || then_ty == Type::Unknown || else_ty == Type::Unknown {
            return if then_ty == Type::Unknown { else_ty } else { then_ty };
        }
        if let Some(expected) = expected
            && self.is_assignable(expected, &then_ty)
            && self.is_assignable(expected, &else_ty)
        {
            if is_operand && let Some(common) = self.common_numeric_type(&then_ty, &else_ty) {
                return common;
            }
            return expected.clone();
        }
        self.error(
            format!("ternary branches must have the same type, found {then_ty} and {else_ty}"),
            expr.span,
        );
        then_ty
    }

    pub(super) fn check_unwrap_or(
        &mut self,
        value: &ast::Expression,
        fallback: &ast::Expression,
    ) -> Type {
        let value_ty = self.check_expr(value, None);
        let target = match &value_ty {
            Type::Optional { inner } => Some((**inner).clone()),
            Type::Named { path, generics } => path
                .last()
                .filter(|name| matches!(name.as_str(), "Optional" | "Result" | "SysResult"))
                .and_then(|_| generics.first().cloned()),
            Type::Pointer { .. } => Some(value_ty.clone()),
            _ => None,
        };
        let Some(target) = target else {
            if value_ty != Type::Unknown {
                self.error(
                    format!("unwrap-or operator '?' requires Optional, Result, or pointer on left-hand side, found {value_ty}"),
                    value.span,
                );
            }
            return Type::Unknown;
        };
        let fallback_ty = self.check_expr(fallback, Some(&target));
        if !self.is_assignable(&target, &fallback_ty) {
            self.error(
                format!("unwrap-or fallback type mismatch: expected {target}, found {fallback_ty}"),
                fallback.span,
            );
        }
        target
    }

    pub(super) fn check_condition(&mut self, construct: &str, condition: &ast::Expression) {
        let ty = self.check_expr(condition, None);
        if !is_bool(&ty) {
            self.error(format!("{construct} condition must be bool, found {ty}"), condition.span);
        }
    }

    pub(super) fn check_address_of(
        &mut self,
        expr: &ast::Expression,
        place: &ast::Expression,
    ) -> Type {
        let inner = self.check_expr(place, None);
        if self.is_unaligned_sequence(place, &inner) {
            self.error(msg::packed_field_view(&inner), expr.span);
        }
        // Reject address-of on volatile variables (local or global): the
        // pointee could be observed changing underneath, so a plain pointer
        // view would bypass the volatile access guarantees. Field chains and
        // array element accesses are walked to the root, so
        // `&volatile_arr[0]` is rejected too.
        let mut root = place;
        while let ast::ExpressionKind::FieldAccess { object, .. } = root.kind.as_ref() {
            root = object;
        }
        while let ast::ExpressionKind::Index { object, .. } = root.kind.as_ref() {
            root = object;
        }
        if let ast::ExpressionKind::Identifier(ident) = root.kind.as_ref() {
            let is_local = self.scopes.iter().any(|scope| scope.contains_key(ident.name.as_str()));
            let volatile = if is_local {
                self.is_volatile_local(&ident.name)
            } else {
                self.volatile_globals.contains(&ident.name)
            };
            if volatile {
                self.error(
                    format!("cannot take the address of volatile variable '{}'", ident.name),
                    expr.span,
                );
            }
        }
        // `&r` of a reference reborrows it.
        if matches!(inner, Type::Reference { .. }) {
            return inner;
        }
        // Constness of &expr depends on the source variable: if the source is
        // const, the pointer is immutable regardless of syntax. An unknown or
        // global name, or any other expression, is assumed mutable.
        let source_is_mutable = match place.kind.as_ref() {
            ast::ExpressionKind::Identifier(ident) => {
                self.lookup(&ident.name).is_none_or(|(_, mutable)| mutable)
            }
            _ => true,
        };
        Type::Pointer { is_mutable: source_is_mutable, is_volatile: false, inner: Box::new(inner) }
    }

    pub(super) fn check_move(&mut self, expr: &ast::Expression, place: &ast::Expression) -> Type {
        let ty = self.check_expr(place, None);
        match place.kind.as_ref() {
            ast::ExpressionKind::Identifier(ident) => {
                if self.is_static_var(&ident.name) {
                    self.error(
                        format!("cannot move out of static variable '{}'", ident.name),
                        expr.span,
                    );
                }
            }
            // Any addressable place may transfer ownership.
            ast::ExpressionKind::FieldAccess { .. }
            | ast::ExpressionKind::Index { .. }
            | ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, .. } => {}
            _ => self.error(msg::MOVE_OPERAND_PLACE, place.span),
        }
        ty
    }

    /// A reference to a number, `char` or `bool` reads as its value in an
    /// arithmetic, bitwise or comparison operator (`x % 2` for `&i64 x`).
    /// Codegen loads it the same way (`auto_deref_operand`).
    pub(super) fn deref_primitive_operand(&self, ty: Type) -> Type {
        match ty {
            Type::Reference { inner, .. } if Self::is_operator_primitive(&inner) => *inner,
            other => other,
        }
    }

    pub(super) fn is_operator_primitive(ty: &Type) -> bool {
        matches!(ty, Type::Primitive(p) if !matches!(p, ast::PrimitiveType::Str | ast::PrimitiveType::Void))
    }

    /// Result type of pointer arithmetic, or None when the operand shapes do
    /// not form a pointer + integer pair. `str` counts as a byte pointer, so
    /// `s + n`, `n + s`, and `s - n` are valid on strings.
    pub(super) fn pointer_arith_result(
        &self,
        left: &Type,
        right: &Type,
        operator: &ast::BinaryOperator,
    ) -> Option<Type> {
        let is_ptr = |ty: &Type| {
            matches!(ty, Type::Pointer { .. } | Type::Primitive(ast::PrimitiveType::Str))
        };
        match operator {
            ast::BinaryOperator::Add | ast::BinaryOperator::Subtract
                if is_ptr(left) && self.is_integer_type(right) =>
            {
                Some(left.clone())
            }
            ast::BinaryOperator::Add if is_ptr(right) && self.is_integer_type(left) => {
                Some(right.clone())
            }
            _ => None,
        }
    }

    pub(super) fn is_incdec_type(&self, ty: &Type) -> bool {
        is_numeric(ty) || matches!(ty, Type::Pointer { .. })
    }

    pub(super) fn numeric_rank(p: &ast::PrimitiveType) -> u32 {
        match p {
            ast::PrimitiveType::Bool => 1,
            ast::PrimitiveType::I8 => 10,
            ast::PrimitiveType::U8 => 11,
            ast::PrimitiveType::I16 => 20,
            ast::PrimitiveType::U16 => 21,
            ast::PrimitiveType::Char => 29,
            ast::PrimitiveType::I32 => 30,
            ast::PrimitiveType::U32 => 31,
            ast::PrimitiveType::I64 => 40,
            ast::PrimitiveType::U64 => 41,
            ast::PrimitiveType::I128 => 50,
            ast::PrimitiveType::U128 => 51,
            ast::PrimitiveType::F32 => 60,
            ast::PrimitiveType::F64 => 70,
            ast::PrimitiveType::F80 => 80,
            ast::PrimitiveType::C32 => 90,
            ast::PrimitiveType::C64 => 100,
            ast::PrimitiveType::C80 => 110,
            _ => 0,
        }
    }

    pub(super) fn common_numeric_type(&self, left: &Type, right: &Type) -> Option<Type> {
        let left_prim = self.numeric_type(left)?;
        let right_prim = self.numeric_type(right)?;
        if left_prim == right_prim {
            return Some(Type::Primitive(left_prim));
        }
        let common = if Self::numeric_rank(&left_prim) >= Self::numeric_rank(&right_prim) {
            left_prim.clone()
        } else {
            right_prim.clone()
        };
        // Mixed operands meet only at a type both widen to without loss
        // (#214): `i32 + u32` and `i64 * f64` need an explicit `as`.
        let lossless = |p: &ast::PrimitiveType| {
            Self::scalar_conversion_loss(p, &common).is_none_or(|loss| loss.is_none())
        };
        (lossless(&left_prim) && lossless(&right_prim)).then_some(Type::Primitive(common))
    }

    /// Error text for numeric operands that have no lossless common type.
    pub(super) fn mixed_operands_message(left: &Type, right: &Type) -> String {
        msg::mixed_numeric_operands(left, right)
    }

    /// The type of the bounds of `lo..hi` or `lo..=hi`, `Unknown` after an
    /// error. A literal bound takes the other bound's type; two literals take
    /// `expected`, or their natural type (i32, then i64), not the i128 literal
    /// default (#214).
    pub(super) fn check_range_bounds(
        &mut self,
        left: &ast::Expression,
        right: &ast::Expression,
        expected: Option<&Type>,
        span: Span,
    ) -> Type {
        let natural = Self::literal_integer_value(left)
            .zip(Self::literal_integer_value(right))
            .map(|(lo, hi)| {
                let lo = Self::literal_natural_type(lo);
                let hi = Self::literal_natural_type(hi);
                Type::Primitive(if Self::numeric_rank(&lo) >= Self::numeric_rank(&hi) {
                    lo
                } else {
                    hi
                })
            });
        let expected = expected.filter(|ty| is_integer(ty)).or(natural.as_ref());
        let (left_ty, right_ty) = self.check_binary_operands(left, right, expected);
        if left_ty == Type::Unknown || right_ty == Type::Unknown {
            return Type::Unknown;
        }
        // `is_integer` holds for `char`, and not for an enum.
        let requirement = if !is_integer(&left_ty) || !is_integer(&right_ty) {
            "integers or chars"
        } else if left_ty != right_ty {
            "the same type"
        } else {
            return left_ty;
        };
        self.error(msg::range_bounds_mismatch(requirement, &left_ty, &right_ty), span);
        Type::Unknown
    }

    /// Checks the operands of a binary operator. A literal operand takes the
    /// other operand's numeric type (`x + 1`, `b == 'a'`), so it never forces
    /// a wider or mixed type (#214). Other operands see `expected`.
    pub(super) fn check_binary_operands(
        &mut self,
        left: &ast::Expression,
        right: &ast::Expression,
        expected: Option<&Type>,
    ) -> (Type, Type) {
        let left_literal = Self::is_context_typed_literal(left);
        let right_literal = Self::is_context_typed_literal(right);
        if left_literal == right_literal {
            return (self.check_operand(left, expected), self.check_operand(right, expected));
        }
        let (typed, literal) = if right_literal { (left, right) } else { (right, left) };
        let typed_ty = self.check_operand(typed, expected);
        let operand = self.deref_primitive_operand(typed_ty.clone());
        let adopts =
            self.numeric_type(&operand).is_some() && Self::literal_can_adopt(literal, &operand);
        let literal_ty = self.check_expr(literal, if adopts { Some(&operand) } else { expected });
        if right_literal { (typed_ty, literal_ty) } else { (literal_ty, typed_ty) }
    }

    /// Checks an operand of an arithmetic operator. The width of
    /// `(flag ? byte : 9) * byte` comes from its operands, not from `expected`,
    /// the type of the whole expression, which literals alone can take.
    fn check_operand(&mut self, operand: &ast::Expression, expected: Option<&Type>) -> Type {
        self.ternary_is_operand =
            matches!(operand.kind.as_ref(), ast::ExpressionKind::Ternary { .. });
        self.check_expr(operand, expected)
    }

    /// True when `ty` is a non-enum type whose `__eq(&self, str) -> bool`
    /// overload lets `match` compare it against string-literal patterns.
    /// `site` is the scrutinee, so the probe restores the resolution a call
    /// scrutinee recorded there: move checking reads it for out-parameters.
    pub(super) fn has_str_eq_overload(&mut self, ty: &Type, site: MethodSite) -> bool {
        let candidate = match ty {
            Type::Slice { .. } => true,
            Type::Named { path, .. } => !(path.len() == 1 && self.enum_defs.contains_key(&path[0])),
            _ => false,
        };
        if !candidate {
            return false;
        }
        let (found, method) = self.probing_at(site.span, |checker| {
            checker.resolve_method_overload_types(
                ty,
                "__eq",
                &[Type::Primitive(ast::PrimitiveType::Str)],
                None,
                MethodCallStyle::Instance,
                None,
                site,
            )
        });
        // The match keeps the scrutinee, so the method may only borrow it.
        found == Some(Type::Primitive(ast::PrimitiveType::Bool))
            && method.is_none_or(|method| method.reference_parameters.contains(&0))
    }

    /// Runs `probe`, which resolves a method at the place of another call, and
    /// keeps what that call resolved to. Also returns the probed method.
    pub(super) fn probing_at<R>(
        &mut self,
        span: Span,
        probe: impl FnOnce(&mut Self) -> R,
    ) -> (R, Option<ResolvedCallable>) {
        let site = (span.file, span.start, span.end, span.expansion);
        let call = self.resolved_callables.remove(&site);
        let result = probe(self);
        let probed = self.resolved_callables.remove(&site);
        if let Some(call) = call {
            self.resolved_callables.insert(site, call);
        }
        (result, probed)
    }

    pub(super) fn resolve_operator_overload(
        &mut self,
        left: &Type,
        right: &Type,
        operator: &ast::BinaryOperator,
        expr: &ast::Expression,
    ) -> Option<Type> {
        if self.enum_backing_type(left).is_some() {
            return None;
        }
        // A `shared T` is a Mutex<T>: its value is reached only by locking it.
        if let Some(operand) = shared_operand(left, right, expr) {
            self.error(msg::shared_value_outside_lock(&operand), expr.span);
            // Already reported: the unknown type suppresses follow-on errors.
            return Some(Type::Unknown);
        }

        let name = operator_method_name(operator)?;
        let result =
            self.operator_overload_probe(left, right, operator, MethodSite::of(expr, expr.span));
        if result.is_none() {
            if self.defer_operator_if_generic(
                left,
                right,
                operator,
                MethodSite::of(expr, expr.span),
            ) {
                // Recorded as an implicit guard; enforced at instantiation.
                return None;
            }
            // The operand has its own error.
            if *left != Type::Unknown && *right != Type::Unknown {
                self.error(msg::missing_operator(name, left), expr.span);
            }
        }
        result
    }

    /// True when `ty` (through pointers and references) names a type
    /// parameter of the item being checked.
    pub(super) fn is_current_type_param(&self, ty: &Type) -> bool {
        match ty {
            Type::Pointer { inner, .. } | Type::Reference { inner, .. } => {
                self.is_current_type_param(inner)
            }
            _ => ty.bare_name().is_some_and(|name| self.current_type_params.contains(name)),
        }
    }

    /// True for a bare type-parameter reference (`T`, not `Vec<T>` and not a
    /// known concrete type) — the operands whose operators become implicit
    /// guards on generic functions.
    pub(super) fn is_bare_type_param(&self, ty: &Type) -> bool {
        match ty {
            Type::Pointer { inner, .. } | Type::Reference { inner, .. } => {
                self.is_bare_type_param(inner)
            }
            _ => ty.bare_name().is_some_and(|name| {
                self.current_type_params.contains(name) || !self.known_types.contains(name)
            }),
        }
    }

    pub(super) fn is_generic_operand(&self, left: &Type, right: &Type) -> bool {
        self.is_bare_type_param(left) || self.is_bare_type_param(right)
    }

    /// Record an operator-on-type-param requirement during generic body
    /// checking. Returns true when the operands are bare type params (the
    /// check is deferred to instantiation); false for concrete operands.
    pub(super) fn defer_operator_if_generic(
        &mut self,
        left: &Type,
        right: &Type,
        op: &ast::BinaryOperator,
        site: MethodSite,
    ) -> bool {
        if !self.is_generic_operand(left, right) {
            return false;
        }
        let origin_span = site.span;
        if let Some(methods) = site.methods
            && let Some(name) = operator_method_name(op)
        {
            let choice = ast::MethodChoice::Bound(ast::BoundMethod {
                receiver: left.clone(),
                is_static: false,
                of_trait: None,
                of_trait_args: Vec::new(),
                arguments: vec![right.clone()],
                type_arguments: Vec::new(),
            });
            methods.set(ast::MethodCallee { name: name.to_string(), choice });
        }
        self.current_implicit_reqs.push(ImplicitReq {
            left: left.clone(),
            right: right.clone(),
            op: op.clone(),
            origin_span,
        });
        true
    }

    pub(crate) fn binary_operator_symbol(op: &ast::BinaryOperator) -> &'static str {
        use ast::BinaryOperator::*;
        match op {
            Add | AddAssign => "+",
            Subtract | SubtractAssign => "-",
            Multiply | MultiplyAssign => "*",
            Divide | DivideAssign => "/",
            Modulo | ModuloAssign => "%",
            Equal => "==",
            NotEqual => "!=",
            Less => "<",
            Greater => ">",
            LessEqual => "<=",
            GreaterEqual => ">=",
            BitwiseAnd | BitwiseAndAssign => "&",
            BitwiseOr | BitwiseOrAssign => "|",
            BitwiseXor | BitwiseXorAssign => "^",
            LeftShift | LeftShiftAssign => "<<",
            RightShift | RightShiftAssign => ">>",
            LogicalAnd => "&&",
            LogicalOr => "||",
            Assign => "=",
            Range => "..",
            RangeInclusive => "..=",
        }
    }

    /// Enforce recorded implicit guards for one concrete instantiation. The
    /// substituted operand types must support the operator (builtin or an
    /// `__<op>` overload), otherwise the call site errors.
    pub(super) fn check_implicit_guards(
        &mut self,
        key: &str,
        mapping: &HashMap<String, Type>,
        span: Span,
    ) {
        let Some(reqs) = self.implicit_reqs.get(key).cloned() else {
            return;
        };
        for req in reqs {
            let left = req.left.substitute(mapping);
            let right = req.right.substitute(mapping);
            if !self.is_concrete_type(&left) || !self.is_concrete_type(&right) {
                continue;
            }
            let supported = |checker: &mut Self| {
                checker.operator_is_supported(&left, &right, &req.op, MethodSite::probe(span))
            };
            if self.probing_at(span, supported).0.is_none() {
                self.error(
                    msg::implicit_guard_missing(
                        Self::binary_operator_symbol(&req.op),
                        &left,
                        &right,
                    ),
                    span,
                );
                self.error(
                    msg::implicit_guard_origin(Self::binary_operator_symbol(&req.op)),
                    req.origin_span,
                );
            }
        }
    }

    /// Whether a binary operator is supported on these (concrete) operand
    /// types: a builtin numeric/pointer/string path or a `__<op>` overload.
    /// Mirrors the body-check logic in the binary-expression arms.
    pub(super) fn operator_is_supported(
        &mut self,
        left: &Type,
        right: &Type,
        op: &ast::BinaryOperator,
        site: MethodSite,
    ) -> Option<Type> {
        use ast::BinaryOperator::*;
        let is_address = |ty: &Type| matches!(ty, Type::Reference { .. } | Type::Pointer { .. });
        let identity = matches!(op, Equal | NotEqual) && is_address(left) && is_address(right);
        let read = |ty: &Type| {
            if identity { ty.clone() } else { self.deref_primitive_operand(ty.clone()) }
        };
        let (left, right) = (&read(left), &read(right));
        match op {
            Add | Subtract | Multiply | Divide | Modulo => {
                if let Some(ptr_ty) = self.pointer_arith_result(left, right, op) {
                    return Some(ptr_ty);
                }
                if self.is_numeric_type(left) && self.is_numeric_type(right) {
                    return self.common_numeric_type(left, right);
                }
                self.operator_overload_probe(left, right, op, site)
            }
            Equal | NotEqual | Less | Greater | LessEqual | GreaterEqual => {
                if is_char_byte_pair(left, right) {
                    return Some(BOOL);
                }
                if self.is_numeric_type(left) && self.is_numeric_type(right) {
                    return self.common_numeric_type(left, right).map(|_| BOOL);
                }
                let is_function =
                    matches!(op, Equal | NotEqual) && matches!(left, Type::Function { .. });
                if left == right
                    && (identity || is_function || matches!(left, Type::Pointer { .. }))
                {
                    return Some(BOOL);
                }
                // str equality/inequality lowers to strcmp.
                if matches!(op, Equal | NotEqual) && is_string(left) && is_string(right) {
                    return Some(BOOL);
                }
                self.operator_overload_probe(left, right, op, site)
            }
            BitwiseAnd | BitwiseOr | BitwiseXor | LeftShift | RightShift => {
                if self.is_integer_type(left) && self.is_integer_type(right) {
                    // A shift keeps its left type; the others need a
                    // lossless common type, as in a concrete body (#214).
                    if matches!(op, LeftShift | RightShift) {
                        return Some(left.clone());
                    }
                    return self.common_numeric_type(left, right);
                }
                self.operator_overload_probe(left, right, op, site)
            }
            _ => None,
        }
    }

    /// Probe for a `__<op>` overload without emitting errors.
    pub(super) fn operator_overload_probe(
        &mut self,
        left: &Type,
        right: &Type,
        op: &ast::BinaryOperator,
        site: MethodSite,
    ) -> Option<Type> {
        // A raw pointer is never read as what it points to.
        if self.enum_backing_type(left).is_some() || matches!(left, Type::Pointer { .. }) {
            return None;
        }
        let name = operator_method_name(op)?;
        self.resolve_method_overload_types(
            left,
            name,
            std::slice::from_ref(right),
            None,
            MethodCallStyle::Instance,
            None,
            site,
        )
    }
}
