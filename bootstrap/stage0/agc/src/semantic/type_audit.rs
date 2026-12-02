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
            ast::ItemKind::Impl(impl_item)
                if impl_item.generics.is_none() && impl_item.implicit_type_params.is_empty() =>
            {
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
    match expression.ty.get() {
        None => out.push(Untyped {
            span: expression.span,
            kind: kind_name(&expression.kind),
        }),
        Some(ty) if mentions_type_parameter(&ty) => out.push(Untyped {
            span: expression.span,
            kind: "expression typed with a type parameter",
        }),
        Some(_) => {}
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

/// A non-generic body should never hold a type parameter. Type parameters
/// are not tracked here, so this flags the conventional short uppercase
/// names (`T`, `U`, `K`, `V`, `E`); it is a report for investigation only.
fn mentions_type_parameter(ty: &ast::Type) -> bool {
    use ast::TypeKind as K;
    match ty.kind.as_ref() {
        K::Primitive(_) => false,
        K::Named(named) => {
            let short_param = named.path.len() == 1
                && named.generics.is_none()
                && named.path[0].name.len() <= 2
                && named.path[0].name.chars().all(|c| c.is_ascii_uppercase());
            short_param
                || named
                    .generics
                    .iter()
                    .flatten()
                    .any(mentions_type_parameter)
        }
        K::Generic(_) => true,
        K::Reference(reference) => mentions_type_parameter(&reference.inner),
        K::Pointer(pointer) => mentions_type_parameter(&pointer.inner),
        K::Slice(slice) => mentions_type_parameter(&slice.element_type),
        K::Array(array) => mentions_type_parameter(&array.element_type),
        K::Optional(inner) => mentions_type_parameter(inner),
        K::Function(function) => {
            function.parameters.iter().any(mentions_type_parameter)
                || mentions_type_parameter(&function.return_type)
        }
        K::Tuple(items) => items.iter().any(mentions_type_parameter),
    }
}
