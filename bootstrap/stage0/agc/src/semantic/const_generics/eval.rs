//! Typed compile-time values. Source spans and expression spelling never enter a key.
use super::*;
use crate::const_fold::ConstIntShape;
use crate::semantic::macro_fold::eval_binary_op;
use crate::semantic::typeck::TypeChecker;
use ast::{BinaryOperator as B, Literal as L, UnaryOperator as U};

#[derive(Clone, Debug)]
pub(super) struct Value {
    pub ty: Type,
    pub data: Data,
}

#[derive(Clone, Debug)]
pub(super) enum Data {
    Scalar(L),
    Symbol(String),
    Fields(Vec<(String, Value)>),
    Variant(Vec<Identifier>, Identifier, Vec<Value>),
}

impl Value {
    pub fn integer(n: i128, span: Span) -> Self {
        Self {
            ty: primitive(P::I64, span),
            data: Data::Scalar(L::Integer(n)),
        }
    }
    pub fn as_int(&self) -> Option<i128> {
        if let Data::Scalar(L::Integer(n)) = self.data {
            Some(n)
        } else {
            None
        }
    }
    pub fn boolean(&self) -> Option<bool> {
        if let Data::Scalar(L::Bool(v)) = self.data {
            Some(v)
        } else {
            None
        }
    }
    pub fn key(&self) -> String {
        let payload = match &self.data {
            Data::Symbol(name) => format!("symbol({name})"),
            Data::Scalar(L::Float(n)) => format!("f{:016x}", n.to_bits()),
            Data::Scalar(L::Complex(r, i)) => format!("c{:016x}{:016x}", r.to_bits(), i.to_bits()),
            Data::Scalar(lit) => format!("{lit:?}"),
            Data::Fields(items) => format!(
                "{:?}",
                items.iter().map(|(n, v)| (n, v.key())).collect::<Vec<_>>()
            ),
            Data::Variant(_, variant, fields) => format!(
                "{}{:?}",
                variant.name,
                fields.iter().map(Value::key).collect::<Vec<_>>()
            ),
        };
        format!("{}={payload}", key(&self.ty))
    }
    /// The value as a source program writes it, where it has a literal.
    pub fn spelling(&self) -> String {
        match &self.data {
            Data::Scalar(L::Integer(n)) => n.to_string(),
            Data::Scalar(L::Bool(v)) => v.to_string(),
            Data::Scalar(L::Char(c)) => format!("{c:?}"),
            Data::Scalar(L::Float(n)) => format!("{n:?}"),
            _ => self.key(),
        }
    }
    pub fn expr(&self, span: Span) -> Expression {
        self.expression(span, false)
    }
    pub(super) fn expression(&self, span: Span, typed: bool) -> Expression {
        let with_ty = |e: Expression, ty: &Type| {
            if typed {
                e.ty.set(ty.clone());
            }
            e
        };
        let kind = match &self.data {
            Data::Symbol(name) => {
                let id = E::Identifier(Identifier {
                    name: name.clone(),
                    span,
                });
                if let K::Reference(r) = self.ty.kind.as_ref() {
                    E::Reference {
                        is_mutable: false,
                        expression: Box::new(with_ty(expr(id, span), &r.inner)),
                    }
                } else {
                    id
                }
            }
            Data::Scalar(lit) => {
                let literal = match lit {
                    L::Integer(n) => {
                        let e = integer(*n, span);
                        if typed {
                            stamp_integer_type(&e, &self.ty);
                        }
                        e
                    }
                    _ => with_ty(expr(E::Literal(lit.clone()), span), &self.ty),
                };
                if matches!(lit, L::Integer(_) | L::Float(_) | L::Complex(..)) {
                    E::Cast {
                        expression: Box::new(literal),
                        target_type: Box::new(self.ty.clone()),
                    }
                } else {
                    *literal.kind
                }
            }
            Data::Fields(items) => match self.ty.kind.as_ref() {
                K::Tuple(_) => E::Tuple(
                    items
                        .iter()
                        .map(|(_, v)| v.expression(span, typed))
                        .collect(),
                ),
                K::Named(_) => E::Initializer {
                    items: items
                        .iter()
                        .map(|(name, v)| InitializerItem::Field {
                            name: Identifier {
                                name: name.clone(),
                                span,
                            },
                            value: v.expression(span, typed),
                        })
                        .collect(),
                },
                _ => E::Initializer {
                    items: items
                        .iter()
                        .map(|(_, v)| InitializerItem::Positional(v.expression(span, typed)))
                        .collect(),
                },
            },
            Data::Variant(path, variant, fields) => {
                let owner = Box::new(with_ty(
                    expr(E::Identifier(path[0].clone()), span),
                    &self.ty,
                ));
                if fields.is_empty() {
                    E::FieldAccess {
                        object: owner,
                        field: variant.clone(),
                    }
                } else {
                    E::MethodCall {
                        receiver: owner,
                        method: variant.clone(),
                        arguments: fields
                            .iter()
                            .map(|v| v.expression(span, typed))
                            .collect(),
                    }
                }
            }
        };
        with_ty(expr(kind, span), &self.ty)
    }
    fn convert(mut self, expected: Option<&Type>, explicit: bool, span: Span) -> Result<Self> {
        let Some(target) = expected else {
            return Ok(self);
        };
        let same_type = key(target) == key(&self.ty);
        if !same_type {
            let (K::Primitive(from), K::Primitive(to)) =
                (self.ty.kind.as_ref(), target.kind.as_ref())
            else {
                return fail(span, msg::CONVERSION);
            };
            if !explicit && TypeChecker::scalar_conversion_loss(from, to) != Some(None) {
                return fail(span, msg::CONVERSION);
            }
            let integer =
                ConstIntShape::primitive(target).filter(|_| !matches!(to, P::Bool | P::Char));
            self.data = match (&self.data, to) {
                // An explicit conversion to bool tests for zero.
                (Data::Scalar(L::Integer(n)), P::Bool) => Data::Scalar(L::Bool(*n != 0)),
                (Data::Scalar(L::Float(n)), P::Bool) => Data::Scalar(L::Bool(*n != 0.0)),
                (Data::Scalar(L::Integer(n)), P::F32 | P::F64 | P::F80) => {
                    Data::Scalar(L::Float(*n as f64))
                }
                (Data::Scalar(L::Integer(n)), P::Char) => {
                    if explicit {
                        return fail(span, msg::CONVERSION);
                    }
                    Data::Scalar(L::Char(
                        u32::try_from(*n)
                            .ok()
                            .and_then(char::from_u32)
                            .ok_or_else(|| error(span, msg::CONVERSION))?,
                    ))
                }
                (Data::Scalar(L::Integer(n)), _) if integer.is_some() => {
                    Data::Scalar(L::Integer(*n))
                }
                (Data::Scalar(L::Bool(b)), _) if integer.is_some() => {
                    Data::Scalar(L::Integer(i128::from(*b)))
                }
                (Data::Scalar(L::Char(c)), _) if integer.is_some() => {
                    Data::Scalar(L::Integer(i128::from(u32::from(*c))))
                }
                (Data::Scalar(L::Float(n)), _) if let Some(shape) = integer => {
                    // Explicit float-to-integer casts truncate toward zero,
                    // map NaN to 0, and saturate to the target range (`conv.cast`).
                    let v = if n.is_nan() {
                        0
                    } else if shape.unsigned {
                        if *n <= 0.0 {
                            0
                        } else if *n >= 2f64.powi(shape.bits as i32) {
                            shape.wrap(u128::MAX as i128)
                        } else {
                            shape.wrap((n.trunc() as u128) as i128)
                        }
                    } else {
                        let limit = 2f64.powi((shape.bits - 1) as i32);
                        let min_val = if shape.bits == 128 {
                            i128::MIN
                        } else {
                            -(1i128 << (shape.bits - 1))
                        };
                        let max_val = if shape.bits == 128 {
                            i128::MAX
                        } else {
                            (1i128 << (shape.bits - 1)) - 1
                        };
                        if *n >= limit {
                            max_val
                        } else if *n <= -limit {
                            min_val
                        } else {
                            n.trunc() as i128
                        }
                    };
                    Data::Scalar(L::Integer(v))
                }
                (Data::Scalar(L::Float(n)), P::F32 | P::F64 | P::F80) => Data::Scalar(L::Float(*n)),
                _ => return fail(span, msg::CONVERSION),
            };
        }
        self.ty = target.clone();
        match (&mut self.data, target.kind.as_ref()) {
            (Data::Scalar(L::Integer(n)), _) => {
                let shape =
                    ConstIntShape::primitive(target).ok_or_else(|| error(span, msg::CONVERSION))?;
                // A value already typed as `u128` stores values >= 2^127 as
                // negative `i128` bit patterns, which are already in range.
                let already_u128 = same_type && shape.unsigned && shape.bits == 128;
                if !explicit && !already_u128 && (shape.wrap(*n) != *n || shape.unsigned && *n < 0) {
                    return fail(span, msg::RANGE);
                }
                *n = shape.wrap(*n);
            }
            (Data::Scalar(L::Float(n)), K::Primitive(P::F32)) => *n = (*n as f32) as f64,
            (Data::Scalar(L::Complex(r, i)), K::Primitive(P::C32)) => {
                *r = (*r as f32) as f64;
                *i = (*i as f32) as f64;
            }
            _ => {}
        }
        Ok(self)
    }
}

fn stamp_integer_type(e: &Expression, ty: &Type) {
    e.ty.set(ty.clone());
    match e.kind.as_ref() {
        E::Unary { operand, .. } => stamp_integer_type(operand, ty),
        E::Binary { left, right, .. } => {
            stamp_integer_type(left, ty);
            stamp_integer_type(right, ty);
        }
        _ => {}
    }
}

/// Spell a computed integer as source does: a negative value is a minus over
/// its magnitude, since a negative literal payload means lexer overflow.
pub(super) fn integer(n: i128, span: Span) -> Expression {
    let minus = |operand: Expression| {
        expr(
            E::Unary {
                operator: U::Minus,
                operand: Box::new(operand),
            },
            span,
        )
    };
    match n.checked_neg() {
        _ if n >= 0 => expr(E::Literal(L::Integer(n)), span),
        Some(magnitude) => minus(expr(E::Literal(L::Integer(magnitude)), span)),
        None => expr(
            E::Binary {
                left: Box::new(minus(expr(E::Literal(L::Integer(i128::MAX)), span))),
                operator: B::Subtract,
                right: Box::new(expr(E::Literal(L::Integer(1)), span)),
            },
            span,
        ),
    }
}

fn literal(lit: &L, span: Span, hint: Option<&Type>) -> Result<Value> {
    let context = hint.and_then(|t| {
        if let K::Primitive(p) = t.kind.as_ref() {
            Some(p)
        } else {
            None
        }
    });
    let p = match lit {
        L::Integer(n) if matches!(context, Some(P::F32 | P::F64 | P::F80)) => {
            let target_prim = context.unwrap();
            let (mantissa, _) = TypeChecker::float_layout(target_prim).unwrap();
            let magnitude = n.unsigned_abs();
            if !TypeChecker::magnitude_fits_mantissa(magnitude, mantissa) {
                return fail(
                    span,
                    crate::diagnostics::messages::integer_literal_not_exact(
                        *n < 0,
                        magnitude,
                        &Resolved::Primitive(target_prim.clone()),
                    ),
                );
            }
            return literal(&L::Float(*n as f64), span, hint);
        }
        L::Integer(_) => context
            .filter(|p| !matches!(p, P::Bool | P::Char))
            .cloned()
            .unwrap_or(P::I64),
        L::Float(_) => context
            .filter(|p| matches!(p, P::F32 | P::F64 | P::F80))
            .cloned()
            .unwrap_or(P::F64),
        L::Complex(..) => context
            .filter(|p| matches!(p, P::C32 | P::C64 | P::C80))
            .cloned()
            .unwrap_or(P::C64),
        L::String(_) => P::Str,
        L::Char(_) => P::Char,
        L::Bool(_) => P::Bool,
        L::Null => return fail(span, msg::UNSUPPORTED),
    };
    let ty = primitive(p, span);
    Value {
        ty: ty.clone(),
        data: Data::Scalar(lit.clone()),
    }
    .convert(Some(&ty), false, span)
}

fn binary(left: Value, op: &B, right: Value, span: Span) -> Result<Value> {
    let (left, right) = if key(&left.ty) == key(&right.ty) {
        (left, right)
    } else if let Ok(l) = left.clone().convert(Some(&right.ty), false, span) {
        (l, right)
    } else {
        let r = right.convert(Some(&left.ty), false, span)?;
        (left, r)
    };
    let (Data::Scalar(l), Data::Scalar(r)) = (&left.data, &right.data) else {
        return fail(span, msg::UNSUPPORTED);
    };
    let out = match (l, r) {
        (L::Integer(a), L::Integer(b)) => {
            let (a, b) = (*a, *b);
            let val = match op {
                B::Add => a.checked_add(b),
                B::Subtract => a.checked_sub(b),
                B::Multiply => a.checked_mul(b),
                B::Divide | B::Modulo if b == 0 => return fail(span, msg::ZERO),
                B::Divide => a.checked_div(b),
                B::Modulo => a.checked_rem(b),
                B::BitwiseAnd => Some(a & b),
                B::BitwiseOr => Some(a | b),
                B::BitwiseXor => Some(a ^ b),
                B::LeftShift | B::RightShift => {
                    let bits = ConstIntShape::primitive(&left.ty).unwrap().bits;
                    let n = u32::try_from(b)
                        .ok()
                        .filter(|n| *n < bits)
                        .ok_or_else(|| error(span, msg::RANGE))?;
                    if *op == B::LeftShift {
                        a.checked_shl(n).filter(|v| (*v >> n) == a)
                    } else {
                        a.checked_shr(n)
                    }
                }
                _ => return comparison(a, b, op, span),
            };
            L::Integer(val.ok_or_else(|| error(span, msg::RANGE))?)
        }
        (L::Float(a), L::Float(b)) if matches!(op, B::Equal | B::NotEqual) => {
            let eq = (a == b) || (a.is_nan() && b.is_nan());
            return literal(&L::Bool(eq == (*op == B::Equal)), span, None);
        }
        (L::Float(a), L::Float(b))
            if matches!(
                op,
                B::Less | B::Greater | B::GreaterEqual | B::LessEqual
            ) =>
        {
            return comparison(*a, *b, op, span);
        }
        _ => eval_binary_op(l, op, r).ok_or_else(|| error(span, msg::UNSUPPORTED))?,
    };
    literal(&out, span, Some(&left.ty))
}

fn comparison<T: PartialOrd>(a: T, b: T, op: &B, span: Span) -> Result<Value> {
    let value = match op {
        B::Equal => a == b,
        B::NotEqual => a != b,
        B::Greater => a > b,
        B::Less => a < b,
        B::GreaterEqual => a >= b,
        B::LessEqual => a <= b,
        _ => return fail(span, msg::UNSUPPORTED),
    };
    literal(&L::Bool(value), span, None)
}

impl Engine {
    /// Whether ternary arms of types `a` and `b` meet in one type: the
    /// expected type, or either arm's type, by implicit conversion.
    fn common_type(a: &Type, b: &Type, expected: Option<&Type>) -> bool {
        let converts = |from: &Type, to: &Type| {
            key(from) == key(to)
                || matches!(
                    (from.kind.as_ref(), to.kind.as_ref()),
                    (K::Primitive(f), K::Primitive(t))
                        if TypeChecker::scalar_conversion_loss(f, t) == Some(None)
                )
        };
        match expected {
            Some(t) => converts(a, t) && converts(b, t),
            None => converts(a, b) || converts(b, a),
        }
    }

    /// `t` with type aliases expanded, so `Num` and its target `i64` compare
    /// equal.
    pub(super) fn unalias(&self, t: &Type) -> Type {
        let mut t = t.clone();
        TypeChecker::resolve_type_aliases_in_type(&mut t, &self.aliases);
        t
    }

    /// The type of `e` read from its form, without evaluating it.
    fn static_type(&self, e: &Expression, expected: Option<&Type>, env: &Env) -> Option<Type> {
        let s = e.span;
        match e.kind.as_ref() {
            E::Literal(lit) => literal(lit, s, expected).ok().map(|v| v.ty),
            E::Cast { target_type, .. } => Some(*target_type.clone()),
            E::Identifier(id) => match env.locals.get(&id.name) {
                Some(local) => local.clone(),
                None => env
                    .values
                    .get(&id.name)
                    .map(|v| v.ty.clone())
                    .or_else(|| self.globals.get(&id.name).map(|g| g.item.var_type.clone())),
            },
            E::Unary {
                operator: U::Not, ..
            } => Some(primitive(P::Bool, s)),
            E::Unary {
                operator: U::Dereference,
                operand,
            } => match self.unalias(&self.static_type(operand, None, env)?).kind.as_ref() {
                K::Reference(r) => Some(*r.inner.clone()),
                K::Pointer(p) => Some(*p.inner.clone()),
                _ => None,
            },
            E::Unary { operand, .. } => self.static_type(operand, expected, env),
            // The declared return type, so a call that does not run is not
            // evaluated to learn it.
            E::Call { function, .. } => match function.kind.as_ref() {
                E::Identifier(id) => {
                    if let Some(p) = crate::types::parse_primitive_name(&id.name) {
                        return Some(primitive(p, e.span));
                    }
                    // A local or a bound parameter hides a global function.
                    let bound = match env.locals.get(&id.name) {
                        Some(local) => Some(local.as_ref()?),
                        None => env.values.get(&id.name).map(|v| &v.ty),
                    };
                    match bound {
                        Some(ty) => match self.unalias(ty).kind.as_ref() {
                            K::Function(f) => Some(*f.return_type.clone()),
                            _ => None,
                        },
                        None => match self.returns.get(&id.name)?.as_slice() {
                            [only] => only.clone(),
                            _ => None,
                        },
                    }
                }
                _ => None,
            },
            E::Binary {
                left,
                operator,
                right,
            } => match operator {
                B::Equal
                | B::NotEqual
                | B::Less
                | B::Greater
                | B::LessEqual
                | B::GreaterEqual
                | B::LogicalAnd
                | B::LogicalOr => Some(primitive(P::Bool, s)),
                _ => {
                    // A literal operand takes the other operand's type.
                    let side = |x: &Expression, y: &Expression| {
                        if matches!(*x.kind, E::Literal(_)) {
                            self.static_type(y, expected, env)
                                .or_else(|| self.static_type(x, expected, env))
                        } else {
                            self.static_type(x, expected, env)
                        }
                    };
                    side(left, right)
                }
            },
            E::Ternary { then_expr, .. } => self.static_type(then_expr, expected, env),
            _ => None,
        }
    }
    pub fn eval(&self, e: &Expression, expected: Option<&Type>, env: &Env) -> Result<Value> {
        self.evaluate(e, expected, env, 0)
    }
    fn evaluate(
        &self,
        e: &Expression,
        expected: Option<&Type>,
        env: &Env,
        depth: usize,
    ) -> Result<Value> {
        let s = e.span;
        if depth > 96 {
            return fail(s, msg::CYCLE);
        }
        // A value converts to an alias as to the type it names.
        let unaliased;
        let expected = match expected {
            Some(t) if !self.aliases.is_empty() => {
                unaliased = self.unalias(t);
                Some(&unaliased)
            }
            other => other,
        };
        let sub = |e: &Expression, ty: Option<&Type>| self.evaluate(e, ty, env, depth + 1);
        let v = match e.kind.as_ref() {
            // The lexer stores a magnitude above i128::MAX as its bit pattern,
            // and the evaluator has no unsigned 128-bit representation for it.
            E::Literal(L::Integer(n)) if *n < 0 => return fail(s, msg::RANGE),
            E::Literal(lit) => literal(lit, s, expected)?,
            E::Identifier(id) => match env.values.get(&id.name) {
                Some(v) => v.clone(),
                None if !env.locals.contains_key(&id.name)
                    && self
                        .function_types
                        .get(&id.name)
                        .is_some_and(Option::is_some) =>
                {
                    Value {
                        ty: self.function_types[&id.name].clone().unwrap(),
                        data: Data::Symbol(id.name.clone()),
                    }
                }
                None if !env.locals.contains_key(&id.name) => {
                    let decl = self
                        .globals
                        .get(&id.name)
                        .ok_or_else(|| error(s, msg::UNKNOWN))?;
                    if decl.visibility.is_inaccessible_from(s.file) {
                        let kind = if decl.item.is_mutable { "global" } else { "constant" };
                        return fail(s, messages::private_item(kind, &id.name));
                    }
                    if let Some(v) = self.global_values.borrow().get(&id.name) {
                        return v.clone().convert(expected, false, s);
                    }
                    let g = &decl.item;
                    if g.is_mutable || g.is_volatile {
                        return fail(s, msg::UNKNOWN);
                    }
                    // Only a completed value is cached; a cycle still reaches
                    // the depth limit.
                    let v = self.evaluate(
                        g.initializer
                            .as_ref()
                            .ok_or_else(|| error(s, msg::UNKNOWN))?,
                        Some(&g.var_type),
                        &Env::default(),
                        depth + 1,
                    )?;
                    self.global_values
                        .borrow_mut()
                        .insert(id.name.clone(), v.clone());
                    v
                }
                None => return fail(s, msg::UNKNOWN),
            },
            E::Reference {
                is_mutable: false,
                expression,
            } => {
                let E::Identifier(id) = expression.kind.as_ref() else {
                    return fail(s, msg::UNSUPPORTED);
                };
                if env.locals.contains_key(&id.name) {
                    return fail(s, msg::UNKNOWN);
                }
                let decl = self
                    .globals
                    .get(&id.name)
                    .ok_or_else(|| error(s, msg::UNKNOWN))?;
                if decl.visibility.is_inaccessible_from(id.span.file) {
                    let kind = if decl.item.is_mutable { "global" } else { "constant" };
                    return fail(id.span, messages::private_item(kind, &id.name));
                }
                let global = &decl.item;
                if global.is_mutable || global.is_volatile {
                    return fail(s, msg::UNKNOWN);
                }
                Value {
                    ty: ty(
                        K::Reference(ReferenceType {
                            inner: Box::new(global.var_type.clone()),
                            is_mutable: false,
                            lifetime: None,
                        }),
                        s,
                    ),
                    data: Data::Symbol(id.name.clone()),
                }
            }
            E::Comptime(inner) => sub(inner, expected)?,
            E::Cast {
                expression,
                target_type,
            } => sub(expression, None)?.convert(Some(target_type), true, s)?,
            E::Ternary {
                condition,
                then_expr,
                else_expr,
            } => {
                let yes = sub(condition, None)?
                    .boolean()
                    .ok_or_else(|| error(s, msg::CONVERSION))?;
                let (chosen, other) = if yes {
                    (then_expr, else_expr)
                } else {
                    (else_expr, then_expr)
                };
                let value = sub(chosen, expected)?;
                // The arms share a type, as in ordinary checking, but the
                // other arm never runs, so its type is read from its form: a
                // guarded division by zero or recursive call is valid.
                if let Some(other_ty) = self.static_type(other, expected, env)
                    && !Self::common_type(
                        &self.unalias(&value.ty),
                        &self.unalias(&other_ty),
                        expected,
                    )
                {
                    return fail(s, msg::CONVERSION);
                }
                value
            }
            E::Binary {
                left,
                operator,
                right,
            } => {
                let hint = if matches!(
                    operator,
                    B::Equal | B::NotEqual | B::Greater | B::Less | B::GreaterEqual | B::LessEqual
                ) {
                    None
                } else {
                    expected
                };
                let left_literal = matches!(*left.kind, E::Literal(_));
                let (l, r) = if left_literal
                    && !matches!(*right.kind, E::Literal(_))
                    && !matches!(operator, B::LogicalAnd | B::LogicalOr)
                {
                    let r = sub(right, None)?;
                    (sub(left, Some(&r.ty))?, r)
                } else {
                    let l = sub(left, hint.filter(|_| left_literal))?;
                    if matches!(
                        (operator, l.boolean()),
                        (B::LogicalAnd, Some(false)) | (B::LogicalOr, Some(true))
                    ) {
                        return l.convert(expected, false, s);
                    }
                    let r = sub(
                        right,
                        if matches!(*right.kind, E::Literal(_)) {
                            Some(&l.ty)
                        } else {
                            None
                        },
                    )?;
                    (l, r)
                };
                binary(l, operator, r, s)?
            }
            E::Unary { operator, operand } => {
                if let (U::Minus, E::Literal(L::Integer(n))) = (operator, operand.kind.as_ref())
                    && *n >= 0
                {
                    return literal(
                        &L::Integer(n.checked_neg().ok_or_else(|| error(s, msg::RANGE))?),
                        s,
                        expected,
                    )?
                    .convert(expected, false, s);
                }
                let inner = sub(operand, None)?;
                let out = match (operator, &inner.data) {
                    (U::Minus, Data::Scalar(L::Integer(n))) => {
                        L::Integer(n.checked_neg().ok_or_else(|| error(s, msg::RANGE))?)
                    }
                    (U::Minus, Data::Scalar(L::Float(n))) => L::Float(-n),
                    (U::Not, Data::Scalar(L::Bool(b))) => L::Bool(!b),
                    (U::BitwiseNot, Data::Scalar(L::Integer(n))) => {
                        L::Integer(ConstIntShape::primitive(&inner.ty).unwrap().wrap(!n))
                    }
                    (U::Plus, Data::Scalar(l)) => l.clone(),
                    _ => return fail(s, msg::UNSUPPORTED),
                };
                literal(&out, s, Some(&inner.ty))?
            }
            E::Tuple(items) => {
                let mut fields = vec![];
                for (i, x) in items.iter().enumerate() {
                    let hint = expected.and_then(|t| match t.kind.as_ref() {
                        K::Tuple(ts) => ts.get(i),
                        _ => None,
                    });
                    fields.push((i.to_string(), sub(x, hint)?));
                }
                Value {
                    ty: ty(
                        K::Tuple(fields.iter().map(|(_, v)| v.ty.clone()).collect()),
                        s,
                    ),
                    data: Data::Fields(fields),
                }
            }
            E::FieldAccess { object, field }
            | E::MethodCall {
                receiver: object,
                method: field,
                ..
            } if matches!(object.kind.as_ref(), E::Identifier(id) if self.enums.contains_key(&id.name) && !env.locals.contains_key(&id.name)) =>
            {
                let E::Identifier(id) = object.kind.as_ref() else {
                    unreachable!()
                };
                let fields = if let E::MethodCall { arguments, .. } = e.kind.as_ref() {
                    arguments.clone()
                } else {
                    vec![]
                };
                let constructor = expr(
                    E::EnumVariant {
                        path: vec![id.clone()],
                        variant: field.clone(),
                        fields,
                    },
                    s,
                );
                self.aggregate(&constructor, Some(&named(&id.name, s)), env, depth + 1)?
            }
            E::FieldAccess { object, field }
                if matches!(field.name.as_str(), "min" | "max")
                    && matches!(object.kind.as_ref(), E::TypeName(_) | E::Identifier(_)) =>
            {
                let target_ty = match object.kind.as_ref() {
                    E::TypeName(t) => Some(t.clone()),
                    E::Identifier(id) if !env.locals.contains_key(&id.name) => env
                        .types
                        .get(&id.name)
                        .cloned()
                        .or_else(|| crate::types::parse_primitive_name(&id.name).map(|p| primitive(p, s))),
                    _ => None,
                };
                if let Some(ty) = target_ty
                    && let Some(shape) = crate::const_fold::ConstIntShape::primitive(&ty)
                    && shape.bits >= 8
                {
                    let val = match (field.name.as_str(), shape.unsigned) {
                        ("min", true) => 0,
                        ("min", false) if shape.bits == 128 => i128::MIN,
                        ("min", false) => -(1i128 << (shape.bits - 1)),
                        ("max", true) => shape.mask() as i128,
                        ("max", false) if shape.bits == 128 => i128::MAX,
                        ("max", false) => (1i128 << (shape.bits - 1)) - 1,
                        _ => unreachable!(),
                    };
                    Value { ty, data: Data::Scalar(L::Integer(val)) }
                } else {
                    let value = sub(object, None)?;
                    let Data::Fields(fields) = value.data else {
                        return fail(s, msg::UNKNOWN);
                    };
                    fields
                        .into_iter()
                        .find(|(name, _)| *name == field.name)
                        .ok_or_else(|| error(s, msg::AGGREGATE))?
                        .1
                }
            }
            E::FieldAccess { object, field } => {
                let value = sub(object, None)?;
                let Data::Fields(fields) = value.data else {
                    return fail(s, msg::UNKNOWN);
                };
                fields
                    .into_iter()
                    .find(|(name, _)| *name == field.name)
                    .ok_or_else(|| error(s, msg::AGGREGATE))?
                    .1
            }
            E::Index { object, index } => {
                let value = sub(object, None)?;
                let i = sub(index, None)?
                    .as_int()
                    .and_then(|i| usize::try_from(i).ok())
                    .ok_or_else(|| error(s, msg::INDEX))?;
                let Data::Fields(fields) = value.data else {
                    return fail(s, msg::UNKNOWN);
                };
                fields.get(i).ok_or_else(|| error(s, msg::INDEX))?.1.clone()
            }
            E::MacroCall { name, args } if name.name == "size" && args.len() == 1 => {
                let t = match &args[0] {
                    MacroArg::Type(t) => t.clone(),
                    MacroArg::Expression(x) => match x.kind.as_ref() {
                        E::TypeName(t) => t.clone(),
                        E::Identifier(id) => env
                            .types
                            .get(&id.name)
                            .cloned()
                            .or_else(|| env.locals.get(&id.name).and_then(Clone::clone))
                            .or_else(|| {
                                self.globals
                                    .get(&id.name)
                                    .filter(|g| !g.visibility.is_inaccessible_from(id.span.file))
                                    .map(|g| g.item.var_type.clone())
                            })
                            .or_else(|| self.aliases.get(&id.name).cloned())
                            .or_else(|| {
                                crate::types::parse_primitive_name(&id.name)
                                    .map(|p| primitive(p, s))
                            })
                            .ok_or_else(|| error(s, msg::UNKNOWN))?,
                        _ => self
                            .static_type(x, None, env)
                            .or_else(|| sub(x, None).ok().map(|v| v.ty))
                            .ok_or_else(|| error(s, msg::UNKNOWN))?,
                    },
                    _ => return fail(s, msg::UNSUPPORTED),
                };
                let t = self.concrete_arrays(&t, env, depth + 1)?;
                Value::integer(
                    self.layout(&t).ok_or_else(|| error(s, msg::UNKNOWN))? as i128,
                    s,
                )
            }
            E::Call {
                function,
                arguments,
            } if matches!(function.kind.as_ref(), E::Identifier(id)
                if crate::types::parse_primitive_name(&id.name).is_some()) =>
            {
                let E::Identifier(id) = function.kind.as_ref() else {
                    unreachable!()
                };
                let [arg] = arguments.as_slice() else {
                    return fail(s, msg::ARG_COUNT);
                };
                let target = primitive(crate::types::parse_primitive_name(&id.name).unwrap(), s);
                if let Some((negated, magnitude)) = TypeChecker::literal_sign_and_magnitude(arg)
                    && !matches!(
                        *target.kind,
                        K::Primitive(P::Bool | P::Char | P::Str | P::Void)
                    )
                {
                    if let K::Primitive(p) = target.kind.as_ref()
                        && let Some((mantissa, _)) = TypeChecker::float_layout(p)
                    {
                        if !TypeChecker::magnitude_fits_mantissa(magnitude, mantissa) {
                            return fail(
                                arg.span,
                                crate::diagnostics::messages::integer_literal_not_exact(
                                    negated,
                                    magnitude,
                                    &Resolved::from_ast(&target),
                                ),
                            );
                        }
                        if !negated && i128::try_from(magnitude).is_err() {
                            return literal(&L::Float(magnitude as f64), arg.span, Some(&target));
                        }
                    }
                    sub(arg, Some(&target))?
                } else {
                    let float_literal = match arg.kind.as_ref() {
                        E::Unary {
                            operator: U::Minus,
                            operand,
                        } => operand.kind.as_ref(),
                        other => other,
                    };
                    if *target.kind == K::Primitive(P::F32)
                        && let E::Literal(L::Float(v)) = float_literal
                        && !(*v as f32).is_finite()
                    {
                        return fail(arg.span, crate::diagnostics::messages::FLOAT_LITERAL_RANGE);
                    }
                    let value = sub(arg, None)?;
                    let kind = TypeChecker::new()
                        .classify_numeric_cast(
                            &Resolved::from_ast(&value.ty),
                            &Resolved::from_ast(&target),
                            None,
                        )
                        .map_err(|message| error(s, message))?;
                    if !matches!(kind, NumericCast::Direct) {
                        return fail(s, msg::CONVERSION);
                    }
                    value.convert(Some(&target), true, s)?
                }
            }
            E::MethodCall {
                receiver,
                method,
                arguments,
            } if matches!(method.name.as_str(), "low_bits" | "same_bits")
                && matches!(*receiver.kind, E::TypeName(_)) =>
            {
                let E::TypeName(target) = receiver.kind.as_ref() else {
                    unreachable!()
                };
                let [arg] = arguments.as_slice() else {
                    return fail(s, msg::ARG_COUNT);
                };
                let value = sub(arg, None)?;
                TypeChecker::new()
                    .classify_numeric_cast(
                        &Resolved::from_ast(&value.ty),
                        &Resolved::from_ast(target),
                        Some(&method.name),
                    )
                    .map_err(|message| error(s, message))?;
                value.convert(Some(target), true, s)?
            }
            E::Call {
                function,
                arguments,
            } => {
                let E::Identifier(id) = function.kind.as_ref() else {
                    return fail(s, msg::UNSUPPORTED);
                };
                if env.locals.contains_key(&id.name) {
                    return fail(s, msg::UNKNOWN);
                }
                // A parameter bound to a function calls that function, not a
                // global of the parameter's name.
                let callee = match env.values.get(&id.name) {
                    Some(Value {
                        ty: bound,
                        data: Data::Symbol(target),
                    }) if matches!(bound.kind.as_ref(), K::Function(_)) => target,
                    Some(_) => return fail(s, msg::UNKNOWN),
                    None => &id.name,
                };
                let f = self
                    .pure
                    .get(callee)
                    .and_then(Option::as_ref)
                    .ok_or_else(|| error(s, msg::UNSUPPORTED))?;
                if f.parameters.len() != arguments.len() {
                    return fail(s, msg::ARG_COUNT);
                }
                let mut scope = Env::default();
                for (param, arg) in f.parameters.iter().zip(arguments) {
                    scope
                        .values
                        .insert(param.name.name.clone(), sub(arg, Some(&param.param_type))?);
                }
                let mut result = None;
                for st in &f.body.statements {
                    match &st.kind {
                        StatementKind::Let(l) if !l.is_volatile && !l.is_static => {
                            let PatternKind::Identifier(id) = &l.pattern.kind else {
                                return fail(s, msg::UNSUPPORTED);
                            };
                            let init = l
                                .initializer
                                .as_ref()
                                .ok_or_else(|| error(s, msg::UNKNOWN))?;
                            let val =
                                self.evaluate(init, l.type_annotation.as_ref(), &scope, depth + 1)?;
                            scope.values.insert(id.name.clone(), val);
                        }
                        StatementKind::Return(Some(x)) => {
                            result = Some(self.evaluate(
                                x,
                                f.return_type.as_ref(),
                                &scope,
                                depth + 1,
                            )?);
                            break;
                        }
                        _ => return fail(s, msg::UNSUPPORTED),
                    }
                }
                result.ok_or_else(|| error(s, msg::UNSUPPORTED))?
            }
            E::Initializer { .. }
            | E::StructLiteral { .. }
            | E::Array(_)
            | E::EnumVariant { .. } => self.aggregate(e, expected, env, depth + 1)?,
            _ => return fail(s, msg::UNSUPPORTED),
        };
        v.convert(expected, false, s)
    }

    /// `Array<i32, 4>` names the same type as `i32[4]` for layout queries.
    pub(super) fn concrete_arrays(&self, t: &Type, env: &Env, depth: usize) -> Result<Type> {
        let s = t.span;
        let mut out = t.clone();
        match out.kind.as_mut() {
            K::Named(n) if bare(t).is_none() && n.path.len() == 1 && n.path[0].name == "Array" => {
                let Some([element, length]) = n.generics.as_deref() else {
                    return fail(s, msg::LENGTH);
                };
                let length = match length.kind.as_ref() {
                    K::Value(e) => self.evaluate(e, Some(&primitive(P::I64, s)), env, depth)?,
                    _ => {
                        let e = expr(
                            E::Identifier(
                                bare(length)
                                    .map(|n| Identifier {
                                        name: n.into(),
                                        span: s,
                                    })
                                    .ok_or_else(|| error(s, msg::LENGTH))?,
                            ),
                            s,
                        );
                        self.evaluate(&e, Some(&primitive(P::I64, s)), env, depth)?
                    }
                };
                let size = length
                    .as_int()
                    .and_then(|n| i64::try_from(n).ok())
                    .filter(|n| *n >= 0)
                    .ok_or_else(|| error(s, msg::LENGTH))?;
                *out.kind = K::Array(Box::new(ArrayType {
                    element_type: Box::new(self.concrete_arrays(element, env, depth + 1)?),
                    size,
                    span: s,
                }));
            }
            K::Array(a) => {
                *a.element_type = self.concrete_arrays(&a.element_type, env, depth + 1)?
            }
            _ => {}
        }
        Ok(out)
    }

    fn aggregate(
        &self,
        e: &Expression,
        expected: Option<&Type>,
        env: &Env,
        depth: usize,
    ) -> Result<Value> {
        let s = e.span;
        let ty = match e.kind.as_ref() {
            E::StructLiteral { path, .. } => ty(
                K::Named(NamedType {
                    path: path.clone(),
                    generics: None,
                }),
                s,
            ),
            _ => expected.cloned().ok_or_else(|| error(s, msg::AGGREGATE))?,
        };
        if let E::EnumVariant {
            path,
            variant,
            fields,
        } = e.kind.as_ref()
        {
            let def = self
                .enums
                .get(&key(&ty))
                .and_then(|d| d.variants.iter().find(|v| v.name.name == variant.name))
                .ok_or_else(|| error(s, msg::AGGREGATE))?;
            let ts = match &def.data {
                EnumVariantData::Tuple(ts) => ts.as_slice(),
                EnumVariantData::Unit => &[],
                _ => return fail(s, msg::UNSUPPORTED),
            };
            if ts.len() != fields.len() {
                return fail(s, msg::AGGREGATE);
            }
            let args = fields
                .iter()
                .zip(ts)
                .map(|(x, t)| self.evaluate(x, Some(t), env, depth))
                .collect::<Result<_>>()?;
            return Ok(Value {
                ty,
                data: Data::Variant(path.clone(), variant.clone(), args),
            });
        }
        let mut supplied = vec![];
        match e.kind.as_ref() {
            E::Initializer { items } => {
                for it in items {
                    match it {
                        InitializerItem::Positional(x) => supplied.push((None, x)),
                        InitializerItem::Field { name, value } => {
                            supplied.push((Some(name.name.as_str()), value))
                        }
                        _ => return fail(s, msg::UNSUPPORTED),
                    }
                }
            }
            E::StructLiteral { fields, .. } => supplied.extend(
                fields
                    .iter()
                    .map(|f| (Some(f.name.name.as_str()), &f.value)),
            ),
            E::Array(items) => supplied.extend(items.iter().map(|x| (None, x))),
            _ => return fail(s, msg::UNSUPPORTED),
        }
        let mut out = vec![];
        match ty.kind.as_ref() {
            K::Array(a) if a.size as usize == supplied.len() => {
                for (i, (name, x)) in supplied.iter().enumerate() {
                    if name.is_some() {
                        return fail(s, msg::AGGREGATE);
                    }
                    out.push((
                        i.to_string(),
                        self.evaluate(x, Some(&a.element_type), env, depth)?,
                    ));
                }
            }
            K::Named(_) => {
                let fields = self
                    .fields
                    .get(&key(&ty))
                    .ok_or_else(|| error(s, msg::AGGREGATE))?;
                if fields.len() != supplied.len() {
                    return fail(s, msg::AGGREGATE);
                }
                for (i, f) in fields.iter().enumerate() {
                    let name = f.name.name.as_str();
                    let x = supplied
                        .iter()
                        .find(|(n, _)| *n == Some(name))
                        .or_else(|| supplied.get(i).filter(|(n, _)| n.is_none()))
                        .ok_or_else(|| error(s, msg::AGGREGATE))?
                        .1;
                    out.push((
                        name.to_owned(),
                        self.evaluate(x, Some(&f.field_type), env, depth)?,
                    ));
                }
            }
            _ => return fail(s, msg::AGGREGATE),
        }
        Ok(Value {
            ty,
            data: Data::Fields(out),
        })
    }
}
