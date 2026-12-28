use crate::const_fold::ConstIntShape;
use crate::parser::ast;
use crate::parser::visit::{VisitMut, walk_expression_mut, walk_item_mut};

/// Folds `comptime (literal as T)` in function bodies.
pub fn fold_comptime_casts(program: &mut ast::Program) {
    program.items.iter_mut().for_each(|item| ComptimeCasts.item(item));
}

struct ComptimeCasts;

impl VisitMut for ComptimeCasts {
    fn item(&mut self, item: &mut ast::Item) {
        // A global's initializer is left to constant folding.
        if matches!(item.kind, ast::ItemKind::Function(_) | ast::ItemKind::Impl(_)) {
            walk_item_mut(self, item);
        }
    }

    fn expression(&mut self, expression: &mut ast::Expression) {
        walk_expression_mut(self, expression);
        if let ast::ExpressionKind::Comptime(inner) = expression.kind.as_ref()
            && let Some(folded) = fold_comptime_cast(inner)
        {
            *expression = folded;
        }
    }
}

fn fold_comptime_cast(inner: &ast::Expression) -> Option<ast::Expression> {
    let ast::ExpressionKind::Cast {
        expression,
        target_type,
    } = inner.kind.as_ref()
    else {
        return None;
    };
    let ast::ExpressionKind::Literal(source_literal) = expression.kind.as_ref() else {
        return None;
    };
    let folded = cast_literal(source_literal, target_type)?;
    let expression = |kind| ast::Expression { kind: Box::new(kind), span: inner.span, ty: Default::default(), methods: Default::default() };
    // A negative literal is written as the negation of its magnitude.
    if let ast::Literal::Integer(value) = folded
        && value < 0
        && ConstIntShape::primitive(target_type).is_some_and(|shape| !shape.unsigned)
    {
        let magnitude = expression(ast::ExpressionKind::Literal(ast::Literal::Integer(value.wrapping_neg())));
        return Some(expression(ast::ExpressionKind::Unary {
            operator: ast::UnaryOperator::Minus,
            operand: Box::new(magnitude),
        }));
    }
    Some(expression(ast::ExpressionKind::Literal(folded)))
}

fn cast_literal(source: &ast::Literal, target_type: &ast::Type) -> Option<ast::Literal> {
    let ast::TypeKind::Primitive(target) = target_type.kind.as_ref() else {
        return None;
    };
    match target {
        ast::PrimitiveType::Bool => Some(ast::Literal::Bool(match source {
            ast::Literal::Bool(value) => *value,
            ast::Literal::Integer(value) => *value != 0,
            ast::Literal::Float(value) => *value != 0.0,
            ast::Literal::Char(value) => *value != '\0',
            _ => return None,
        })),
        ast::PrimitiveType::Char => match source {
            ast::Literal::Char(value) => Some(ast::Literal::Char(*value)),
            ast::Literal::Integer(value) => {
                let code = u32::try_from(*value).ok()?;
                let value = char::from_u32(code)?;
                Some(ast::Literal::Char(value))
            }
            _ => None,
        },
        ast::PrimitiveType::F32 | ast::PrimitiveType::F64 | ast::PrimitiveType::F80 => {
            let mut value = match source {
                ast::Literal::Float(value) => *value,
                ast::Literal::Integer(value) => *value as u128 as f64,
                ast::Literal::Bool(value) => {
                    if *value {
                        1.0
                    } else {
                        0.0
                    }
                }
                ast::Literal::Char(value) => u32::from(*value) as f64,
                _ => return None,
            };
            if matches!(target, ast::PrimitiveType::F32) {
                value = (value as f32) as f64;
            }
            Some(ast::Literal::Float(value))
        }
        _ => {
            let shape = ConstIntShape::primitive(target_type)?;
            Some(ast::Literal::Integer(shape.wrap(source_to_i128(source)?)))
        }
    }
}

fn source_to_i128(source: &ast::Literal) -> Option<i128> {
    match source {
        ast::Literal::Integer(value) => Some(*value),
        ast::Literal::Float(value) => value.is_finite().then_some(*value as i128),
        ast::Literal::Bool(value) => Some(i128::from(*value)),
        ast::Literal::Char(value) => Some(u32::from(*value) as i128),
        _ => None,
    }
}
