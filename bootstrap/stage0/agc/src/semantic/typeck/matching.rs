//! `match`: one arm loop over the patterns each kind of scrutinee takes.

use super::overload::MethodSite;
use super::*;

const BOOL: Type = Type::Primitive(ast::PrimitiveType::Bool);

/// What the arm patterns of a match dispatch on.
enum Scrutinee {
    /// An enum, with its type parameters mapped to the scrutinee's arguments,
    /// so payload bindings get the concrete types.
    Enum(String, HashMap<String, Type>),
    /// A primitive compared against literal patterns.
    Value(ast::PrimitiveType),
    Tuple,
}

impl TypeChecker {
    fn missing_arms(owner: &str, missing: &[&str], span: Span) -> TypeError {
        let message = msg::non_exhaustive_match(owner, missing);
        let code = DiagnosticCode::NonExhaustiveMatch {
            owner: owner.into(),
            missing: missing.iter().map(|name| (*name).into()).collect(),
        };
        TypeError { message, span, code: Some(code) }
    }

    pub(super) fn check_match(
        &mut self,
        expr: &ast::Expression,
        expression: &ast::Expression,
        arms: &[ast::MatchArm],
        expected: Option<&Type>,
    ) -> Type {
        // A literal scrutinee has its natural type (i32, then i64), not the
        // i128 literal default, so `match 3 { n: n }` binds an i32 that
        // widens implicitly (#214).
        let scrutinee_ty = if Self::literal_integer_value(expression).is_some() {
            self.check_expr_with_literal_naturals(expression)
        } else {
            self.check_expr(expression, None)
        };
        if let Some(function) = &self.current_function {
            let span = expression.span;
            self.scrutinee_types
                .entry(((span.file, span.start, span.end, span.expansion), function.clone()))
                .or_insert_with(|| scrutinee_ty.to_ast());
        }
        if scrutinee_ty != Type::Unknown
            && !is_integer(&scrutinee_ty)
            && let Some(arm) =
                arms.iter().find(|arm| matches!(arm.pattern.kind, ast::PatternKind::Range { .. }))
        {
            self.error(msg::range_pattern_non_ordered_scrutinee(&scrutinee_ty), arm.pattern.span);
            return self.check_unmatched_arms(arms);
        }
        // The shared value keeps owning a locked scrutinee's payload.
        let locked = reads_locked_value(expression);
        // A non-enum type with `__eq(&self, str) -> bool` (`Slice<u8>`,
        // `String`) matches string-literal patterns through that overload,
        // like a `str` value.
        let string_pattern = arms.iter().find(|arm| {
            matches!(arm.pattern.kind, ast::PatternKind::Literal(ast::Literal::String(_)))
        });
        // The match compares, so the record is its own: the scrutinee can be a
        // call of another `__eq`.
        let site = MethodSite::of(expr, expression.span);
        let site =
            MethodSite { methods: site.methods.filter(|_| string_pattern.is_some()), ..site };
        let str_eq = self.has_str_eq_overload(&scrutinee_ty, site);
        let catches_all = arms.iter().any(|arm| {
            arm.guard.is_none()
                && matches!(
                    arm.pattern.kind,
                    ast::PatternKind::Wildcard | ast::PatternKind::Identifier(_)
                )
        });
        if string_pattern.is_some() && !catches_all {
            self.error(msg::NON_EXHAUSTIVE_STRING_MATCH, expr.span);
        }

        let scrutinee = match &scrutinee_ty {
            Type::Named { path, generics } if !str_eq => {
                match path
                    .first()
                    .filter(|_| path.len() == 1)
                    .and_then(|name| Some((name, self.enum_defs.get(name)?)))
                {
                    Some((name, def)) => {
                        let arguments =
                            def.type_params.iter().cloned().zip(generics.iter().cloned()).collect();
                        Some(Scrutinee::Enum(name.clone(), arguments))
                    }
                    None => {
                        if let Some(arm) = string_pattern {
                            self.error(
                                msg::string_pattern_needs_eq(&scrutinee_ty),
                                arm.pattern.span,
                            );
                        } else {
                            let suggestion = self.type_suggestion(&path[0]);
                            self.unknown_name(
                                msg::unknown_enum_type(&path[0], suggestion.as_deref()),
                                expr.span,
                                &path[0],
                                suggestion,
                            );
                        }
                        return self.check_unmatched_arms(arms);
                    }
                }
            }
            Type::Primitive(primitive) => Some(Scrutinee::Value(primitive.clone())),
            _ if str_eq => Some(Scrutinee::Value(ast::PrimitiveType::Str)),
            Type::Tuple(_) => Some(Scrutinee::Tuple),
            _ => None,
        };
        use ast::PrimitiveType as P;
        let Some(scrutinee) = scrutinee.filter(|kind| {
            !matches!(kind, Scrutinee::Value(P::F80 | P::C32 | P::C64 | P::C80 | P::Void))
        }) else {
            self.error("match expression requires an enum type or a primitive int/float/bool/char/str value", expr.span);
            return self.check_unmatched_arms(arms);
        };

        match &scrutinee {
            Scrutinee::Enum(name, _) if !catches_all => {
                let mut missing: Vec<&str> = self.enum_defs[name]
                    .variants
                    .keys()
                    .map(String::as_str)
                    .filter(|variant| {
                        !arms.iter().any(|arm| {
                            arm.guard.is_none()
                                && matches!(&arm.pattern.kind,
                                    ast::PatternKind::Enum { variant: named, .. } if named.name == *variant)
                        })
                    })
                    .collect();
                if !missing.is_empty() {
                    missing.sort_unstable();
                    self.errors.push(Self::missing_arms(name, &missing, expr.span));
                }
            }
            Scrutinee::Tuple if self.type_has_drop_impl(&scrutinee_ty.to_ast()) => {
                // A `[a, b]` arm pattern is a hidden binding of the whole tuple
                // that the arm destructures, so an owning tuple would be copied.
                self.error(
                    format!(
                        "cannot match on tuple `{scrutinee_ty}` by value: it owns data that would be duplicated; destructure it with `let [a, b] = move tuple;`"
                    ),
                    expression.span,
                );
            }
            // The strings were checked with their patterns, above.
            Scrutinee::Value(P::Bool) if !catches_all => {
                let missing: Vec<&str> = [(true, "true"), (false, "false")]
                    .into_iter()
                    .filter(|(value, _)| {
                        !arms.iter().any(|arm| {
                            arm.guard.is_none()
                                && matches!(&arm.pattern.kind,
                                    ast::PatternKind::Literal(ast::Literal::Bool(covered)) if covered == value)
                        })
                    })
                    .map(|(_, name)| name)
                    .collect();
                if !missing.is_empty() {
                    self.errors.push(Self::missing_arms("bool", &missing, expr.span));
                }
            }
            Scrutinee::Value(_) | Scrutinee::Tuple if !catches_all && string_pattern.is_none() => {
                self.error(msg::match_needs_catch_all(&scrutinee_ty), expr.span);
            }
            _ => {}
        }

        let mut arm_types = Vec::new();
        for arm in arms {
            self.push_scope();
            let mut owned = Vec::new();
            match (&scrutinee, &arm.pattern.kind) {
                (_, ast::PatternKind::Wildcard) => {}
                (Scrutinee::Enum(..), ast::PatternKind::Identifier(_)) => {}
                (_, ast::PatternKind::Identifier(ident)) => {
                    self.bind(&ident.name, scrutinee_ty.clone(), false, ident.span);
                }
                // A top-level `move v` pattern is only meaningful on enum
                // payloads; reject it here.
                (Scrutinee::Enum(..), ast::PatternKind::Move(_)) => self.error(
                    "move patterns are only supported on enum payload bindings (Event(move v))",
                    arm.pattern.span,
                ),
                (Scrutinee::Enum(name, arguments), ast::PatternKind::Enum { path, variant, data }) => {
                    if let [named] = path.as_slice()
                        && named.name != *name
                        && self.enum_defs.contains_key(&named.name)
                    {
                        self.error(msg::pattern_of_another_enum(&named.name, &scrutinee_ty), arm.pattern.span);
                    } else if let Some(data) = data {
                        owned = self.bind_payload(name, &variant.name, arguments, data, locked);
                    }
                }
                (Scrutinee::Value(P::F32 | P::F64), ast::PatternKind::Nan | ast::PatternKind::Inf { .. }) => {}
                (_, ast::PatternKind::Nan) => {
                    self.error(msg::float_pattern_on_non_float("nan", &scrutinee_ty), arm.pattern.span);
                }
                (_, ast::PatternKind::Inf { negative }) => {
                    let shown = if *negative { "-inf" } else { "inf" };
                    self.error(msg::float_pattern_on_non_float(shown, &scrutinee_ty), arm.pattern.span);
                }
                (
                    Scrutinee::Value(primitive),
                    ast::PatternKind::Range { start, end, .. },
                ) if is_integer(&Type::Primitive(primitive.clone())) => {
                    self.check_range_pattern(primitive, start, end, &scrutinee_ty, arm.pattern.span);
                }
                (_, ast::PatternKind::Range { .. }) => {
                    self.error(msg::range_pattern_non_ordered_scrutinee(&scrutinee_ty), arm.pattern.span);
                }
                (Scrutinee::Enum(name, _), _) => self.error(
                    format!(
                        "unsupported pattern in enum match arm; expected a variant pattern like '{name}.Variant(...)', a binding, or '_'"
                    ),
                    arm.pattern.span,
                ),
                (Scrutinee::Value(primitive), ast::PatternKind::Literal(literal)) => {
                    self.check_literal_pattern(primitive, literal, &scrutinee_ty, arm.pattern.span);
                }
                (Scrutinee::Value(primitive), ast::PatternKind::NegativeInteger(n)) => {
                    self.check_negative_integer_pattern(primitive, *n, &scrutinee_ty, arm.pattern.span);
                }
                (Scrutinee::Value(_), _) => self.error(
                    format!(
                        "unsupported pattern in match on a {scrutinee_ty} value; expected a literal pattern, range pattern, binding, or '_'"
                    ),
                    arm.pattern.span,
                ),
                (Scrutinee::Tuple, _) => self.error(
                    format!("unsupported pattern in match on tuple `{scrutinee_ty}`; expected `[a, b]`, a binding, or '_'"),
                    arm.pattern.span,
                ),
            }
            if let Some(guard) = &arm.guard {
                let ty = self.check_expr(guard, Some(&BOOL));
                if !matches!(scrutinee, Scrutinee::Tuple) && ty != BOOL && ty != Type::Unknown {
                    self.error(
                        format!("match guard expression must have type 'bool', found '{ty}'"),
                        guard.span,
                    );
                }
            }
            // `null` takes the type of the other arms, which can come later.
            let is_open_null = expected.is_none() && is_null(&arm.body);
            arm_types.push(if is_open_null {
                Type::Null
            } else {
                let known: Vec<Type> =
                    arm_types.iter().filter(|ty| **ty != Type::Null).cloned().collect();
                self.check_match_arm_body(&arm.body, &known, expected)
            });
            // Yielding an owning payload binding would give the match result a
            // second owner of the locked storage.
            if locked
                && let ast::ExpressionKind::Identifier(name) = arm.body.kind.as_ref()
                && owned.contains(&name.name.as_str())
            {
                self.error(msg::move_out_of_lock(&name.name), arm.body.span);
            }
            self.pop_scope();
        }
        let known = arm_types.iter().find(|ty| !matches!(ty, Type::Null | Type::Never)).cloned();
        for (ty, arm) in arm_types.iter_mut().zip(arms).filter(|(ty, _)| **ty == Type::Null) {
            *ty = self.check_expr(&arm.body, known.as_ref());
        }
        self.unify_match_arms(&arm_types, arms, expected)
    }

    fn check_unmatched_arms(&mut self, arms: &[ast::MatchArm]) -> Type {
        for arm in arms {
            self.check_expr(&arm.body, None);
        }
        Type::Unknown
    }

    /// Binds the payload pattern of one variant arm and returns the names that
    /// borrow an owning payload.
    fn bind_payload<'a>(
        &mut self,
        enum_name: &str,
        variant: &str,
        arguments: &HashMap<String, Type>,
        data: &'a ast::Pattern,
        locked: bool,
    ) -> Vec<&'a str> {
        let payload = self
            .enum_defs
            .get(enum_name)
            .and_then(|def| def.variants.get(variant))
            .map(|info| info.payload.clone())
            .unwrap_or_default();
        let bindings = match &data.kind {
            ast::PatternKind::Identifier(_) | ast::PatternKind::Move(_) if payload.is_empty() => {
                &[]
            }
            ast::PatternKind::Identifier(_) | ast::PatternKind::Move(_) => {
                std::slice::from_ref(data)
            }
            ast::PatternKind::Tuple(bindings) => bindings.as_slice(),
            _ => {
                self.error(msg::PAYLOAD_PATTERN, data.span);
                &[]
            }
        };
        // One `move` element gives the arm every payload, so each named
        // element binds owned and mutable, like a single `move` payload.
        let any_move = bindings.iter().any(|sub| matches!(sub.kind, ast::PatternKind::Move(_)));
        let mut owned = Vec::new();
        for (index, sub) in bindings.iter().enumerate() {
            let (binding, is_move) = match &sub.kind {
                ast::PatternKind::Identifier(binding) => (binding, any_move),
                ast::PatternKind::Move(binding) => (binding, true),
                ast::PatternKind::Wildcard => continue,
                _ => {
                    self.error(msg::PAYLOAD_PATTERN, sub.span);
                    continue;
                }
            };
            if locked && matches!(sub.kind, ast::PatternKind::Move(_)) {
                self.error(msg::move_out_of_lock(&binding.name), sub.span);
            }
            let Some(declared) = payload.get(index) else {
                continue;
            };
            let bound = self.substitute_type_params(&Type::from_ast(declared), arguments);
            if !is_move && self.type_has_drop_impl(&bound.to_ast()) {
                owned.push(binding.name.as_str());
            }
            self.bind(&binding.name, bound, is_move, binding.span);
        }
        owned
    }

    fn check_literal_pattern(
        &mut self,
        primitive: &ast::PrimitiveType,
        literal: &ast::Literal,
        scrutinee_ty: &Type,
        span: Span,
    ) {
        use ast::Literal as L;
        use ast::PrimitiveType as P;
        let is_integer = is_integer(&Type::Primitive(primitive.clone()));
        let matches_type = match (primitive, literal) {
            (P::F32 | P::F64, L::Float(_))
            | (P::Bool, L::Bool(_))
            | (P::Char, L::Char(_))
            | (P::Str, L::String(_)) => true,
            (_, L::Integer(_)) => is_integer && *primitive != P::Char,
            // A byte converts losslessly to `char`, so a `char` pattern
            // matches a `u8` holding its value; one above U+00FF never could
            // (#210).
            (P::U8, L::Char(ch)) => {
                if u32::from(*ch) > 0xFF {
                    self.error(msg::char_pattern_outside_byte(*ch), span);
                }
                true
            }
            _ => false,
        };
        if !matches_type {
            self.error(
                format!("match pattern type does not match scrutinee type {scrutinee_ty}"),
                span,
            );
        } else if let L::Integer(n) = literal {
            // An integer pattern must fit the scrutinee, or a truncated
            // compare picks the wrong arm.
            let fits =
                if *n < 0 { *primitive == P::U128 } else { Self::const_value_fits(primitive, *n) };
            if !fits {
                let shown = if *n < 0 { (*n as u128).to_string() } else { n.to_string() };
                self.error(msg::pattern_does_not_fit(&shown, scrutinee_ty), span);
            }
        } else if let L::Float(v) = literal {
            let overflows = match primitive {
                P::F64 => !v.is_finite(),
                P::F32 => !(*v as f32).is_finite(),
                _ => false,
            };
            if overflows {
                self.error(msg::float_pattern_overflows(scrutinee_ty), span);
            }
        }
    }

    fn check_negative_integer_pattern(
        &mut self,
        primitive: &ast::PrimitiveType,
        value: i128,
        scrutinee_ty: &Type,
        span: Span,
    ) {
        let is_int = is_integer(&Type::Primitive(primitive.clone()))
            && *primitive != ast::PrimitiveType::Char;
        if !is_int {
            self.error(
                format!("match pattern type does not match scrutinee type {scrutinee_ty}"),
                span,
            );
        } else if !Self::const_value_fits(primitive, value) {
            self.error(msg::pattern_does_not_fit(&value.to_string(), scrutinee_ty), span);
        }
    }

    fn check_range_pattern(
        &mut self,
        primitive: &ast::PrimitiveType,
        start: &ast::Expression,
        end: &ast::Expression,
        scrutinee_ty: &Type,
        span: Span,
    ) {
        use ast::PrimitiveType as P;
        let start_char =
            matches!(start.kind.as_ref(), ast::ExpressionKind::Literal(ast::Literal::Char(_)));
        let end_char =
            matches!(end.kind.as_ref(), ast::ExpressionKind::Literal(ast::Literal::Char(_)));
        if *primitive == P::U8 && start_char != end_char {
            self.error(msg::RANGE_PATTERN_MIXED_CHAR, span);
        }
        for bound in [start, end] {
            if let ast::ExpressionKind::Literal(ast::Literal::Char(ch)) = bound.kind.as_ref() {
                if *primitive == P::U8 {
                    if u32::from(*ch) > 0xFF {
                        self.error(msg::char_pattern_outside_byte(*ch), bound.span);
                    }
                    self.check_expr(bound, None);
                    continue;
                }
                if *primitive == P::Char {
                    self.check_expr(bound, Some(scrutinee_ty));
                    continue;
                }
                self.check_expr(bound, None);
                self.error(msg::range_pattern_bound_mismatch("char", scrutinee_ty), bound.span);
                continue;
            }
            // Reject bare integer literals on a `char` scrutinee rather than
            // letting them adopt `char`.
            let expected = if *primitive == P::Char && Self::is_integer_literal_tree(bound) {
                None
            } else {
                Some(scrutinee_ty)
            };
            let ty = self.check_expr(bound, expected);
            if ty == Type::Unknown || ty == *scrutinee_ty {
                continue;
            }
            let lossless_int = *primitive != P::Char
                && ty != Type::Primitive(P::Char)
                && is_integer(&ty)
                && self.is_implicitly_castable(&ty, scrutinee_ty);
            if !lossless_int {
                self.error(msg::range_pattern_bound_mismatch(&ty, scrutinee_ty), bound.span);
            }
        }
    }
}

fn is_null(expression: &ast::Expression) -> bool {
    matches!(expression.kind.as_ref(), ast::ExpressionKind::Literal(ast::Literal::Null))
}
