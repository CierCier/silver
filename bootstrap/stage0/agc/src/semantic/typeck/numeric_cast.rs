use super::user_cast::cast_target;
use super::*;
use ast::{ExpressionKind as E, NumericCast as Cast, PrimitiveType as P};

impl TypeChecker {
    pub(super) fn check_numeric_cast(
        &mut self,
        expr: &ast::Expression,
        function: &ast::Expression,
        args: &[ast::Expression],
        bits: Option<&str>,
    ) -> Option<Type> {
        // A default method that was copied into an impl has the type that stands
        // for its associated type in the place of that name.
        let name = match function.kind.as_ref() {
            E::Identifier(id) if !self.is_local_binding(&id.name) => Some(&id.name),
            E::TypeName(ty) => match ty.kind.as_ref() {
                ast::TypeKind::Named(named) if named.generics.is_none() => {
                    named.path.first().filter(|_| named.path.len() == 1).map(|id| &id.name)
                }
                _ => None,
            },
            _ => None,
        };
        // `T(value)` in the instance of a const-generic function, which has the
        // type that stands for `T` in its place.
        let instance = matches!(function.kind.as_ref(), E::TypeName(_))
            && matches!(expr.ty.numeric_cast.borrow().as_deref(), Some(Cast::Identity));
        let to = match function.kind.as_ref() {
            E::TypeName(ty) if instance => Type::from_ast(ty),
            _ if let Some(name) = name.filter(|_| bits.is_none()) => {
                if let Some(p) = crate::types::parse_primitive_name(name) {
                    Type::Primitive(p)
                } else if self.current_type_params.contains(name)
                    || self.enum_defs.contains_key(name)
                    || name == "String"
                {
                    Type::Named { path: vec![name.clone()], generics: vec![] }
                } else if self.functions.contains_key(name) {
                    // An imported type can share its name with a function here.
                    return None;
                } else if self.is_cast_target(name) {
                    Type::Named { path: vec![name.clone()], generics: vec![] }
                } else {
                    let aliased = Type::from_ast(self.type_aliases.get(name)?);
                    Self::expand_imported_type_aliases(aliased, &self.type_aliases)
                }
            }
            E::TypeName(ty)
                if matches!(*ty.kind, ast::TypeKind::Primitive(_))
                    || (bits.is_none()
                        && (expr.ty.numeric_cast.borrow().is_some()
                            || self.is_generic_cast_target(ty))) =>
            {
                Type::from_ast(ty)
            }
            _ => return None,
        };
        function.ty.set(to.to_ast());
        self.reject_wasm_extended_float(&to, function.span);
        let [arg] = args else {
            self.error(msg::numeric_cast_arity(&to), expr.span);
            return Some(Type::Unknown);
        };
        let generic = to.bare_name().is_some_and(|name| self.current_type_params.contains(name));
        let literal = match arg.kind.as_ref() {
            E::Unary { operator: ast::UnaryOperator::Minus, operand } => operand.kind.as_ref(),
            other => other,
        };
        if bits.is_none()
            && to == Type::Primitive(P::F32)
            && let E::Literal(ast::Literal::Float(value)) = literal
            && !(*value as f32).is_finite()
        {
            self.error(msg::FLOAT_LITERAL_RANGE, arg.span);
        }
        let integer = matches!(literal, E::Literal(ast::Literal::Integer(_)));
        let float = matches!(literal, E::Literal(ast::Literal::Float(_)));
        let context = bits.is_none()
            && ((integer && is_numeric(&to) && to != Type::Primitive(P::Char))
                || (float && matches!(to, Type::Primitive(P::F32 | P::F64 | P::F80))));
        let wide = Type::Primitive(P::U128);
        let operand =
            if context || bits.is_some() { None } else { self.cast_literal_type(arg, &to) };
        let expected = if context {
            Some(&to)
        } else {
            operand.as_ref().or(Self::needs_u128(arg).then_some(&wide))
        };
        let from = self.check_expr(arg, expected);
        if from == Type::Unknown && !self.errors.is_empty() {
            // The operand's own error says what is wrong.
            return Some(Type::Unknown);
        }
        let kind = if generic && (integer || float) && bits.is_none() {
            Ok(Cast::GenericLiteral)
        } else if instance && from == to {
            // As in any generic body, whatever casts the type defines.
            Ok(Cast::Identity)
        } else if let Some(kind) = Self::classify_character(arg, &to).filter(|_| bits.is_none()) {
            Ok(kind)
        } else {
            self.classify_numeric_cast(&from, &to, bits)
        };
        let kind = match kind {
            Ok(k) => k,
            Err(message) => {
                self.error(message, expr.span);
                return Some(Type::Unknown);
            }
        };
        let user = matches!(kind, Cast::User).then(|| self.user_cast(&from, &to)).flatten();
        let checked = !matches!(
            kind,
            Cast::GenericLiteral
                | Cast::Direct
                | Cast::Address
                | Cast::Identity
                | Cast::UnsignedTag
                | Cast::Format
                | Cast::User
        );
        *expr.ty.numeric_cast.borrow_mut() = Some(Box::new(kind));
        Some(if let Some(result) = user {
            result
        } else if checked {
            Type::Named {
                path: vec!["Result".into()],
                generics: vec![
                    to,
                    Type::Named { path: vec!["CastError".into()], generics: vec![] },
                ],
            }
        } else {
            to
        })
    }

    /// How a character literal whose code fits the integer type `to` converts.
    pub(crate) fn classify_character(arg: &ast::Expression, to: &Type) -> Option<Cast> {
        let E::Literal(ast::Literal::Char(value)) = arg.kind.as_ref() else { return None };
        let Type::Primitive(p) = to else { return None };
        let fits = Self::integer_layout(p).is_some()
            && Self::integer_value_fits(i128::from(u32::from(*value)), p);
        fits.then_some(Cast::Direct)
    }

    /// Whether a `cast` block converts something to the struct `name`.
    fn is_cast_target(&self, name: &str) -> bool {
        self.casts.iter().any(|cast| cast_target(&cast.to).bare_name() == Some(name))
    }

    /// Whether a `cast` block converts something to an instance of the generic
    /// type that `ty` names.
    fn is_generic_cast_target(&self, ty: &ast::Type) -> bool {
        let targets = || self.casts.iter().map(|cast| cast_target(&cast.to));
        match Type::from_ast(ty) {
            Type::Slice { .. } => targets().any(|to| matches!(to, Type::Slice { .. })),
            Type::Named { path: named, .. } => {
                !self.functions.contains_key(&named.join("::"))
                    && targets().any(|to| {
                        matches!(to, Type::Named { path, generics }
                            if !generics.is_empty() && *path == named)
                    })
            }
            _ => false,
        }
    }

    /// Instances inherit recorded expression types without a second body
    /// check. Only a generic literal needs its concrete target checked here.
    pub(crate) fn check_cast_instance(expr: &ast::Expression) -> Vec<TypeError> {
        let E::Call { function, arguments } = expr.kind.as_ref() else { unreachable!() };
        let mut checker = Self::new();
        let result = checker.check_numeric_cast(expr, function, arguments, None);
        if checker.errors.is_empty()
            && !matches!(expr.ty.numeric_cast.borrow().as_deref(), Some(Cast::Direct))
        {
            checker.error(msg::GENERIC_LITERAL_TARGET, expr.span);
        }
        if let Some(ty) = result {
            expr.ty.set(ty.to_ast());
        }
        checker.errors
    }

    pub(crate) fn classify_numeric_cast(
        &self,
        from: &Type,
        to: &Type,
        bits: Option<&str>,
    ) -> Result<Cast, String> {
        let integer = |ty: &Type| match ty {
            Type::Primitive(p) if *p != P::Char => Self::integer_layout(p),
            _ => None,
        };
        if let Some(method) = bits {
            let widths = integer(from).zip(integer(to));
            return match method {
                "low_bits" if widths.is_some_and(|((a, _), (b, _))| a > b) => Ok(Cast::Direct),
                "same_bits" if widths.is_some_and(|((a, _), (b, _))| a == b) => Ok(Cast::Direct),
                "low_bits" => Err(msg::LOW_BITS_WIDTH.into()),
                _ => Err(msg::SAME_BITS_WIDTH.into()),
            };
        }
        if from == to {
            return Ok(match from {
                Type::Named { .. } if self.user_cast(from, to).is_some() => Cast::User,
                Type::Named { .. } => Cast::Identity,
                _ => Cast::Direct,
            });
        }
        // One that a `cast` block defines means the same for every type parameter.
        if self.user_cast(from, to).is_some() {
            return Ok(Cast::User);
        }
        if [from, to]
            .iter()
            .any(|ty| ty.bare_name().is_some_and(|name| self.current_type_params.contains(name)))
        {
            return Err(msg::GENERIC_CAST.into());
        }
        if to.bare_name() == Some("String")
            && (integer(from).is_some()
                || matches!(from, Type::Primitive(P::Bool | P::F32 | P::F64 | P::F80)))
        {
            return Ok(Cast::Format);
        }
        // An address fills 64 bits whatever the target, so that a program does
        // not depend on the width of its pointers. A `str` parses instead.
        let address = match (from, to) {
            (
                Type::Pointer { .. } | Type::Function { .. },
                Type::Primitive(P::I64 | P::U64) | Type::Function { .. },
            )
            | (Type::Primitive(P::I64 | P::U64), Type::Function { .. }) => true,
            (Type::Pointer { inner, .. }, Type::Primitive(P::Str)) => Self::is_byte_element(inner),
            // Only an alias names a pointer type here; `Ptr<T>(p)` is parsed.
            (_, Type::Pointer { .. }) => self.is_pointer_castable(from, to),
            _ => false,
        };
        if address {
            if let Some(function) = [from, to].into_iter().find(|ty| takes_references(ty)) {
                return Err(msg::function_without_address(function));
            }
            return Ok(Cast::Address);
        }
        if *to == Type::Primitive(P::Str) {
            return Err(msg::STR_NUMBER.into());
        }
        let tags = |ty: &Type| {
            let Type::Named { path, .. } = ty else {
                return None;
            };
            self.enum_backing_type(ty)?;
            Some(
                self.enum_defs
                    .get(&path[0])?
                    .variants
                    .values()
                    .map(|v| v.value)
                    .collect::<Vec<_>>(),
            )
        };
        if (*from == Type::Primitive(P::Str) || from.bare_name() == Some("String"))
            && (integer(to).is_some() || matches!(to, Type::Primitive(P::F32 | P::F64 | P::F80)))
        {
            return Ok(Cast::Parse(format!("__silver_parse_{to}")));
        }
        if let Some((b, target_signed)) = integer(to) {
            if let Some((a, signed)) = integer(from) {
                return Ok(
                    if (signed == target_signed && a <= b) || (!signed && target_signed && a < b) {
                        Cast::Direct
                    } else {
                        Cast::Integer { signed, target_signed }
                    },
                );
            }
            if let Type::Primitive(p) = from {
                if *p == P::Bool {
                    return Ok(Cast::Direct);
                }
                if let Some((precision, false)) = Self::float_layout(p) {
                    return Ok(Cast::Float { signed: target_signed, precision });
                }
            }
            if let Some(values) = tags(from)
                && let Type::Primitive(p) = to
            {
                let (_, signed) =
                    Self::integer_layout(&self.enum_backing_type(from).unwrap()).unwrap();
                if values.iter().all(|&v| Self::integer_value_fits(v, p)) {
                    return Ok(if signed { Cast::Direct } else { Cast::UnsignedTag });
                }
                return Ok(Cast::Integer { signed, target_signed });
            }
            if *from == Type::Primitive(P::Char) {
                return Ok(if b >= 32 {
                    Cast::Direct
                } else {
                    Cast::Integer { signed: false, target_signed }
                });
            }
        }
        if integer(from).is_some() {
            if *to == Type::Primitive(P::Char) {
                return Ok(Cast::Scalar);
            }
            if let Some(values) = tags(to) {
                return Ok(Cast::Tags(values));
            }
        }
        if matches!(to, Type::Primitive(P::F32 | P::F64 | P::F80))
            && (integer(from).is_some()
                || matches!(from, Type::Primitive(P::F32 | P::F64 | P::F80)))
        {
            return Ok(Cast::Direct);
        }
        Err(msg::invalid_cast(from, to))
    }
}

/// Whether a function of type `ty` takes or returns a reference. Its value is a
/// pair of pointers, one for each calling convention.
fn takes_references(ty: &Type) -> bool {
    let Type::Function { params, return_type } = ty else { return false };
    params
        .iter()
        .chain([return_type.as_ref()])
        .any(|ty| matches!(ty, Type::Reference { .. }) || takes_references(ty))
}
