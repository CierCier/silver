//! Finds expressions the type checker left without a resolved type (#179).
//!
//! Codegen must read every expression's type from the type checker and never
//! guess it. This audit lists the expressions that would force a guess today.
//! Generic functions and impls are skipped: their monomorphized copies are
//! what codegen sees.

use crate::lexer::Span;
use crate::parser::ast;
use std::collections::BTreeMap;

/// One expression with no resolved type.
pub struct Untyped {
    pub span: Span,
    pub kind: &'static str,
}

pub fn untyped_expressions(program: &ast::Program) -> Vec<Untyped> {
    let mut out = Vec::new();
    for item in &program.items {
        match &item.kind {
            ast::ItemKind::Function(function) if function.generics.is_none() => {
                audit_block(&function.body, &mut out);
            }
            ast::ItemKind::Impl(impl_item) if impl_item.generics.is_none() => {
                for member in &impl_item.items {
                    if let ast::ImplItemKind::Function(function) = member
                        && function.generics.is_none()
                    {
                        audit_block(&function.body, &mut out);
                    }
                }
            }
            _ => {}
        }
    }
    out
}

fn audit_block(block: &ast::Block, out: &mut Vec<Untyped>) {
    block.for_each_expression(&mut |expression| audit_expression(expression, out));
}

fn audit_expression(expression: &ast::Expression, out: &mut Vec<Untyped>) {
    if !expression.ty.is_set() {
        out.push(Untyped {
            span: expression.span,
            kind: kind_name(&expression.kind),
        });
    }
    expression.for_each_child(&mut |child| audit_expression(child, out));
}

/// Counts untyped expressions per kind, for the `SILVER_TYPE_AUDIT` report.
pub fn summary(untyped: &[Untyped]) -> BTreeMap<&'static str, usize> {
    let mut counts = BTreeMap::new();
    for entry in untyped {
        *counts.entry(entry.kind).or_insert(0) += 1;
    }
    counts
}

fn kind_name(kind: &ast::ExpressionKind) -> &'static str {
    use ast::ExpressionKind as K;
    match kind {
        K::Lambda { .. } => "lambda",
        K::Literal(_) => "literal",
        K::Identifier(_) => "identifier",
        K::TypeName(_) => "type name",
        K::Binary { .. } => "binary",
        K::Unary { .. } => "unary",
        K::Postfix { .. } => "postfix",
        K::Call { .. } => "call",
        K::MethodCall { .. } => "method call",
        K::FieldAccess { .. } => "field access",
        K::Index { .. } => "index",
        K::Slice { .. } => "slice",
        K::If { .. } => "if",
        K::Ternary { .. } => "ternary",
        K::UnwrapOr { .. } => "unwrap-or",
        K::While { .. } => "while",
        K::ForIn { .. } => "for-in",
        K::For { .. } => "for",
        K::Match { .. } => "match",
        K::Block(_) => "block",
        K::Initializer { .. } => "initializer",
        K::Asm { .. } => "asm",
        K::Array(_) => "array",
        K::Tuple(_) => "tuple",
        K::StructLiteral { .. } => "struct literal",
        K::Cast { .. } => "cast",
        K::Move(_) => "move",
        K::Reference { .. } => "reference",
        K::Launch(_) => "launch",
        K::Wait(_) => "wait",
        K::EnumVariant { .. } => "enum variant",
        K::Comptime(_) => "comptime",
        K::MacroCall { .. } => "macro call",
    }
}
