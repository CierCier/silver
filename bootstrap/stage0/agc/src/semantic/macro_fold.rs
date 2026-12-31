//! Computes the value of an expanded macro whose statements only work on
//! constants, so that it can initialize a global.
//!
//! A value keeps the type its local was declared with, and arithmetic works
//! in that type like the running program. Whatever is not understood exactly
//! is left to the running program.

use rustc_hash::FxHashMap as HashMap;

use crate::const_fold::{ConstIntShape, ConstOperand, fold_const_binary, is_comparison};
use crate::parser::ast::{
    BinaryOperator, Block, Expression, ExpressionKind, Literal, PatternKind, PrimitiveType,
    StatementKind, Type, TypeKind, UnaryOperator,
};

/// The type of a value.
#[derive(Clone, Copy, PartialEq)]
enum Kind {
    Integer(ConstIntShape),
    Bool,
    Char,
    F32,
    F64,
    String,
}

impl Kind {
    fn of(ty: &Type) -> Option<Self> {
        match ty.kind.as_ref() {
            TypeKind::Primitive(PrimitiveType::Bool) => Some(Self::Bool),
            TypeKind::Primitive(PrimitiveType::Char) => Some(Self::Char),
            TypeKind::Primitive(PrimitiveType::F32) => Some(Self::F32),
            TypeKind::Primitive(PrimitiveType::F64) => Some(Self::F64),
            TypeKind::Primitive(PrimitiveType::Str) => Some(Self::String),
            _ => ConstIntShape::primitive(ty).map(Self::Integer),
        }
    }

    fn primitive(self) -> PrimitiveType {
        use PrimitiveType as P;
        match self {
            Self::Bool => P::Bool,
            Self::Char => P::Char,
            Self::Integer(ConstIntShape { bits, unsigned }) => match (bits, unsigned) {
                (8, false) => P::I8,
                (16, false) => P::I16,
                (32, false) => P::I32,
                (64, false) => P::I64,
                (_, false) => P::I128,
                (8, true) => P::U8,
                (16, true) => P::U16,
                (32, true) => P::U32,
                (64, true) => P::U64,
                (_, true) => P::U128,
            },
            Self::F32 => P::F32,
            Self::F64 => P::F64,
            Self::String => P::Str,
        }
    }
}

/// `value` in `kind`, or `None` for a literal number, which takes the type of
/// what it is used with. Bools and chars are `Literal::Integer` here.
#[derive(Clone)]
struct Constant {
    value: Literal,
    kind: Option<Kind>,
}

impl Constant {
    fn new(value: Literal, kind: Option<Kind>) -> Self {
        Self { value, kind }
    }

    fn literal(literal: &Literal) -> Option<Self> {
        Some(match literal {
            // The parser wraps literals past `i128::MAX`.
            Literal::Integer(value) if *value < 0 => return None,
            Literal::Bool(value) => {
                Self::new(Literal::Integer(i128::from(*value)), Some(Kind::Bool))
            }
            Literal::Char(value) => {
                Self::new(Literal::Integer(i128::from(u32::from(*value))), Some(Kind::Char))
            }
            Literal::String(_) => Self::new(literal.clone(), Some(Kind::String)),
            Literal::Null => return None,
            _ => Self::new(literal.clone(), None),
        })
    }

    fn is_true(&self) -> Option<bool> {
        match self {
            Self { value: Literal::Integer(value), kind: Some(Kind::Bool) } => Some(*value != 0),
            _ => None,
        }
    }

    /// The value as `kind`, when that is an implicit conversion.
    fn convert(self, kind: Kind) -> Option<Self> {
        if self.kind == Some(kind) {
            return Some(self);
        }
        let value = match (self.value, self.kind, kind) {
            (_, _, Kind::Bool | Kind::Char) | (_, Some(Kind::Bool | Kind::Char), _) => return None,
            (Literal::Integer(value), None, Kind::Integer(to)) => {
                let fits = to.wrap(value) == value && !(to.unsigned && value < 0);
                fits.then_some(Literal::Integer(value))?
            }
            (Literal::Integer(value), Some(Kind::Integer(from)), Kind::Integer(to)) => {
                let widens = from.unsigned == to.unsigned && from.bits <= to.bits;
                widens.then_some(Literal::Integer(value))?
            }
            (Literal::Integer(value), None, Kind::F32) => ((value as f32) as i128 == value)
                .then_some(Literal::Float(f64::from(value as f32)))?,
            (Literal::Integer(value), None, Kind::F64) => {
                ((value as f64) as i128 == value).then_some(Literal::Float(value as f64))?
            }
            (Literal::Float(value), None, Kind::F32) => Literal::Float(f64::from(value as f32)),
            (Literal::Float(value), None | Some(Kind::F32), Kind::F64) => Literal::Float(value),
            _ => return None,
        };
        Some(Self::new(value, Some(kind)))
    }

    /// The type a `let` without one gives its variable.
    fn infer(self) -> Option<Self> {
        let kind = match (&self.value, self.kind) {
            (_, Some(kind)) => kind,
            (Literal::Integer(value), None) => {
                let shape = |bits| ConstIntShape { bits, unsigned: false };
                Kind::Integer(
                    [shape(32), shape(64)].into_iter().find(|s| s.wrap(*value) == *value)?,
                )
            }
            (Literal::Float(_), None) => Kind::F64,
            _ => return None,
        };
        self.convert(kind)
    }

    fn into_expression(self, template: &Expression) -> Option<Expression> {
        let expression = |kind| Expression {
            kind: Box::new(kind),
            span: template.span,
            ty: Default::default(),
            methods: Default::default(),
        };
        let literal = |literal| expression(ExpressionKind::Literal(literal));
        let value = match (self.value, self.kind) {
            (Literal::Integer(value), Some(Kind::Bool)) => {
                return Some(literal(Literal::Bool(value != 0)));
            }
            (Literal::Integer(value), Some(Kind::Char)) => {
                return Some(literal(Literal::Char(char::from_u32(u32::try_from(value).ok()?)?)));
            }
            (Literal::Integer(value), _) if value < 0 => expression(ExpressionKind::Unary {
                operator: UnaryOperator::Minus,
                operand: Box::new(literal(Literal::Integer(value.checked_neg()?))),
            }),
            (Literal::Float(value), _) if !value.is_finite() => return None,
            (value, _) => literal(value),
        };
        let Some(kind) = self.kind.filter(|kind| *kind != Kind::String) else {
            return Some(value);
        };
        let target_type =
            Type { kind: Box::new(TypeKind::Primitive(kind.primitive())), span: template.span };
        Some(expression(ExpressionKind::Cast {
            expression: Box::new(value),
            target_type: Box::new(target_type),
        }))
    }
}

/// The value of `expansion` where `expected` is wanted, or `None` when it is
/// not a constant.
pub(super) fn fold(expansion: &Expression, expected: Option<&Type>) -> Option<Expression> {
    let mut folder = Folder { locals: HashMap::default() };
    folder.expression(expansion, expected.and_then(Kind::of))?.into_expression(expansion)
}

struct Folder {
    locals: HashMap<String, Variable>,
}

#[derive(Clone)]
struct Variable {
    value: Constant,
    is_mutable: bool,
}

impl Folder {
    /// The value of `block`, if it ends in one; outer `None` when it does
    /// anything that is not a constant.
    fn block(&mut self, block: &Block, context: Option<Kind>) -> Option<Option<Constant>> {
        let mut shadowed = Vec::new();
        let mut result = None;
        for statement in &block.statements {
            result = None;
            match &statement.kind {
                StatementKind::Let(local) if !local.is_static && !local.is_volatile => {
                    let PatternKind::Identifier(name) = &local.pattern.kind else {
                        return None;
                    };
                    let initializer = local.initializer.as_ref()?;
                    let value = match &local.type_annotation {
                        Some(ty) => {
                            let kind = Kind::of(ty)?;
                            self.expression(initializer, Some(kind))?.convert(kind)?
                        }
                        None => self.expression(initializer, None)?.infer()?,
                    };
                    let previous = self.locals.insert(
                        name.name.clone(),
                        Variable { value, is_mutable: local.is_mutable },
                    );
                    shadowed.push((&name.name, previous));
                }
                StatementKind::Block(inner) => {
                    self.block(inner, None)?;
                }
                StatementKind::Expression(expression) => match expression.kind.as_ref() {
                    ExpressionKind::Binary { left, operator, right }
                        if operator.is_assignment() =>
                    {
                        self.assign(left, operator, right)?;
                    }
                    ExpressionKind::If { condition, then_branch, else_branch } => {
                        let taken = if self.expression(condition, None)?.is_true()? {
                            Some(then_branch)
                        } else {
                            else_branch.as_ref()
                        };
                        if let Some(taken) = taken {
                            result = self.block(taken, context)?;
                        }
                    }
                    _ => result = Some(self.expression(expression, context)?),
                },
                _ => return None,
            }
        }
        for (name, previous) in shadowed.into_iter().rev() {
            match previous {
                Some(value) => self.locals.insert(name.clone(), value),
                None => self.locals.remove(name),
            };
        }
        Some(result)
    }

    fn assign(
        &mut self,
        target: &Expression,
        operator: &BinaryOperator,
        value: &Expression,
    ) -> Option<()> {
        let ExpressionKind::Identifier(name) = target.kind.as_ref() else {
            return None;
        };
        // Checking the expansion reports a write to a `const`.
        let current = self.locals.get(&name.name).filter(|local| local.is_mutable)?.value.clone();
        let kind = current.kind?;
        let mut value = self.expression(value, Some(kind))?;
        if let Some(operator) = operator.compound_base() {
            value = binary(current, &operator, value, Some(kind))?;
        }
        self.locals.get_mut(&name.name)?.value = value.convert(kind)?;
        Some(())
    }

    /// The value of `expression`; `context` is the type wanted of it.
    fn expression(&mut self, expression: &Expression, context: Option<Kind>) -> Option<Constant> {
        match expression.kind.as_ref() {
            ExpressionKind::Literal(literal) => Constant::literal(literal),
            ExpressionKind::Identifier(name) => Some(self.locals.get(&name.name)?.value.clone()),
            ExpressionKind::Binary { left, operator, right } if !operator.is_assignment() => {
                let context = context.filter(|_| !is_comparison(operator));
                let lhs = self.expression(left, context)?;
                let decides = match operator {
                    BinaryOperator::LogicalAnd => Some(false),
                    BinaryOperator::LogicalOr => Some(true),
                    _ => None,
                };
                if decides.is_some() && lhs.is_true()? == (decides == Some(true)) {
                    return Some(lhs);
                }
                let rhs = self.expression(right, lhs.kind.or(context))?;
                if lhs.kind.is_none()
                    && rhs.kind == Some(Kind::F32)
                    && context != Some(Kind::F32)
                    && !matches!(left.kind.as_ref(), ExpressionKind::Literal(_))
                {
                    // `left` was computed as an f64.
                    return None;
                }
                binary(lhs, operator, rhs, context)
            }
            ExpressionKind::Unary { operator, operand } => {
                unary(operator, self.expression(operand, context)?)
            }
            ExpressionKind::Ternary { condition, then_expr, else_expr } => {
                let taken = if self.expression(condition, None)?.is_true()? {
                    then_expr
                } else {
                    else_expr
                };
                self.expression(taken, context)
            }
            ExpressionKind::Block(block) => self.block(block, context)?,
            _ => None,
        }
    }
}

fn unary(operator: &UnaryOperator, operand: Constant) -> Option<Constant> {
    let shape = match operand.kind {
        Some(Kind::Integer(shape)) => shape,
        _ => ConstIntShape::WIDE,
    };
    let value = match (operator, &operand.value, operand.kind) {
        (UnaryOperator::Not, Literal::Integer(value), Some(Kind::Bool)) => {
            Literal::Integer(i128::from(*value == 0))
        }
        (_, _, Some(Kind::Bool | Kind::Char)) => return None,
        (UnaryOperator::Minus, Literal::Integer(value), _) if !shape.unsigned => {
            Literal::Integer(shape.wrap(value.checked_neg()?))
        }
        (UnaryOperator::BitwiseNot, Literal::Integer(value), Some(_)) => {
            Literal::Integer(shape.wrap(!value))
        }
        (UnaryOperator::Minus, Literal::Float(value), _) => Literal::Float(-value),
        (UnaryOperator::Minus, Literal::Complex(re, im), _) => Literal::Complex(-re, -im),
        _ => return None,
    };
    Some(Constant::new(value, operand.kind))
}

/// `left operator right`; `context` types an operation on two literals.
fn binary(
    mut left: Constant,
    operator: &BinaryOperator,
    mut right: Constant,
    context: Option<Kind>,
) -> Option<Constant> {
    use BinaryOperator as Op;
    if matches!(operator, Op::LeftShift | Op::RightShift) {
        // The left operand alone types a shift.
        right.kind = match right.kind {
            None | Some(Kind::Integer(_)) => None,
            _ => return None,
        };
    } else {
        match (left.kind, right.kind) {
            (None, Some(kind)) => left = left.convert(kind)?,
            (Some(kind), None) => right = right.convert(kind)?,
            (left, right) if left != right => return None,
            _ => {}
        }
    }
    let truth = |value: bool| Constant::new(Literal::Integer(i128::from(value)), Some(Kind::Bool));
    match (&left.value, &right.value) {
        (Literal::Integer(l), Literal::Integer(r)) => {
            let logical = matches!(operator, Op::LogicalAnd | Op::LogicalOr);
            match left.kind {
                Some(Kind::Bool) if !logical && !matches!(operator, Op::Equal | Op::NotEqual) => {
                    return None;
                }
                Some(Kind::Char) if logical || !is_comparison(operator) => return None,
                Some(Kind::Bool | Kind::Char) => {}
                _ if logical => return None,
                // Literals have no type to wrap in: leave big ones alone.
                None if i64::try_from(*l).is_err()
                    || i64::try_from(*r).is_err()
                    || (*operator == Op::LeftShift && *r > 62) =>
                {
                    return None;
                }
                _ => {}
            }
            let shape = |kind| match kind {
                Some(Kind::Integer(shape)) => Some(shape),
                Some(Kind::Bool) => Some(ConstIntShape::BOOL),
                Some(Kind::Char) => Some(ConstIntShape::CHAR),
                _ => None,
            };
            let operand = |value: &i128, kind| ConstOperand { value: *value, shape: shape(kind) };
            let folded = fold_const_binary(
                operator,
                operand(l, left.kind),
                operand(r, right.kind),
                ConstIntShape::WIDE,
            )?;
            let kind = if is_comparison(operator) { Some(Kind::Bool) } else { left.kind };
            Some(Constant::new(Literal::Integer(folded.value), kind))
        }
        (Literal::Float(l), Literal::Float(r)) => {
            let single = left.kind.or(context) == Some(Kind::F32);
            // Rounding a double result gives the single result of `+ - * /`.
            let round = |value: f64| if single { f64::from(value as f32) } else { value };
            let result =
                eval_binary_op(&Literal::Float(round(*l)), operator, &Literal::Float(round(*r)))?;
            match result {
                Literal::Float(value) => {
                    Some(Constant::new(Literal::Float(round(value)), left.kind))
                }
                Literal::Bool(value) => Some(truth(value)),
                _ => None,
            }
        }
        (l, r) => match eval_binary_op(l, operator, r)? {
            Literal::Bool(value) => Some(truth(value)),
            value => Some(Constant::new(value, left.kind)),
        },
    }
}

/// `left op right` for two values that are not integers.
pub(super) fn eval_binary_op(
    left: &Literal,
    op: &BinaryOperator,
    right: &Literal,
) -> Option<Literal> {
    use BinaryOperator as Op;
    Some(match (left, op, right) {
        (Literal::Float(l), Op::Add, Literal::Float(r)) => Literal::Float(l + r),
        (Literal::Float(l), Op::Subtract, Literal::Float(r)) => Literal::Float(l - r),
        (Literal::Float(l), Op::Multiply, Literal::Float(r)) => Literal::Float(l * r),
        (Literal::Float(l), Op::Divide, Literal::Float(r)) => Literal::Float(l / r),
        (Literal::Float(l), Op::Less, Literal::Float(r)) => Literal::Bool(l < r),
        (Literal::Float(l), Op::LessEqual, Literal::Float(r)) => Literal::Bool(l <= r),
        (Literal::Float(l), Op::Greater, Literal::Float(r)) => Literal::Bool(l > r),
        (Literal::Float(l), Op::GreaterEqual, Literal::Float(r)) => Literal::Bool(l >= r),
        (Literal::Float(l), Op::Equal | Op::NotEqual, Literal::Float(r)) => {
            let eq = (l == r) || (l.is_nan() && r.is_nan());
            Literal::Bool(eq == (*op == Op::Equal))
        }
        (Literal::Complex(a, b), Op::Add, Literal::Complex(c, d)) => Literal::Complex(a + c, b + d),
        (Literal::Complex(a, b), Op::Subtract, Literal::Complex(c, d)) => {
            Literal::Complex(a - c, b - d)
        }
        (Literal::Complex(a, b), Op::Multiply, Literal::Complex(c, d)) => {
            Literal::Complex(a * c - b * d, a * d + b * c)
        }
        (Literal::Bool(l), Op::LogicalAnd, Literal::Bool(r)) => Literal::Bool(*l && *r),
        (Literal::Bool(l), Op::LogicalOr, Literal::Bool(r)) => Literal::Bool(*l || *r),
        (Literal::String(l), Op::Add, Literal::String(r)) => Literal::String(format!("{l}{r}")),
        (l, Op::Equal | Op::NotEqual, r)
            if std::mem::discriminant(l) == std::mem::discriminant(r) =>
        {
            Literal::Bool((l == r) == (*op == Op::Equal))
        }
        _ => return None,
    })
}
