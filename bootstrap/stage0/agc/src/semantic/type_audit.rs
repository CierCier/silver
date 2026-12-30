//! Finds expressions the type checker left without a resolved type (#179).
//!
//! Codegen must read every expression's type from the type checker and never
//! guess it. This audit lists the expressions that would force a guess today.
//! Generic functions and impls are skipped: their monomorphized copies are
//! what codegen sees.

use crate::lexer::Span;
use crate::parser::ast;
use rustc_hash::FxHashSet as HashSet;
use std::collections::BTreeMap;

/// One expression with no resolved type.
pub struct Untyped {
    pub span: Span,
    pub kind: String,
}

pub fn untyped_expressions(program: &ast::Program) -> Vec<Untyped> {
    let declared: HashSet<String> = program
        .items
        .iter()
        .filter_map(|item| match &item.kind {
            ast::ItemKind::Struct(item) => Some(item.name.name.clone()),
            ast::ItemKind::Enum(item) => Some(item.name.name.clone()),
            ast::ItemKind::TypeAlias(item) => Some(item.name.name.clone()),
            _ => None,
        })
        .collect();
    let mut out = Vec::new();
    for item in &program.items {
        match &item.kind {
            ast::ItemKind::Function(function) if function.generics.is_none() => {
                audit_block(&function.body, &declared, &mut out);
            }
            ast::ItemKind::Impl(impl_item)
                if impl_item.generics.is_none() && impl_item.implicit_type_params.is_empty() =>
            {
                for member in &impl_item.items {
                    if let ast::ImplItemKind::Function(function) = member
                        && function.generics.is_none()
                    {
                        audit_block(&function.body, &declared, &mut out);
                    }
                }
            }
            _ => {}
        }
    }
    out
}

fn audit_block(block: &ast::Block, declared: &HashSet<String>, out: &mut Vec<Untyped>) {
    block.for_each_expression(&mut |expression| audit_expression(expression, declared, out));
}

fn audit_expression(expression: &ast::Expression, declared: &HashSet<String>, out: &mut Vec<Untyped>) {
    match expression.ty.get() {
        None => out.push(Untyped {
            span: expression.span,
            kind: kind_name(&expression.kind).to_string(),
        }),
        Some(ty) if mentions_type_parameter(&ty, declared) => out.push(Untyped {
            span: expression.span,
            kind: format!(
                "{} typed `{}`, which names a type parameter",
                kind_name(&expression.kind),
                crate::types::Type::from_ast(&ty)
            ),
        }),
        Some(_) => {}
    }
    expression.for_each_child(&mut |child| audit_expression(child, declared, out));
}

/// Counts untyped expressions per kind, for the `SILVER_TYPE_AUDIT` report.
pub fn summary(untyped: &[Untyped]) -> BTreeMap<&str, usize> {
    let mut counts = BTreeMap::new();
    for entry in untyped {
        *counts.entry(entry.kind.as_str()).or_insert(0) += 1;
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
fn mentions_type_parameter(ty: &ast::Type, declared: &HashSet<String>) -> bool {
    use ast::TypeKind as K;
    match ty.kind.as_ref() {
        K::Primitive(_) => false,
        K::Value(_) => true,
        K::Named(named) => {
            let short_param = named.path.len() == 1
                && named.generics.is_none()
                && !declared.contains(&named.path[0].name)
                && named.path[0].name.len() <= 2
                && named.path[0].name.chars().all(|c| c.is_ascii_uppercase());
            short_param
                || named
                    .generics
                    .iter()
                    .flatten()
                    .any(|inner| mentions_type_parameter(inner, declared))
        }
        K::Generic(_) => true,
        K::Reference(reference) => mentions_type_parameter(&reference.inner, declared),
        K::Pointer(pointer) => mentions_type_parameter(&pointer.inner, declared),
        K::Slice(slice) => mentions_type_parameter(&slice.element_type, declared),
        K::Array(array) => mentions_type_parameter(&array.element_type, declared),
        K::Optional(inner) => mentions_type_parameter(inner, declared),
        K::Function(function) => {
            function.parameters.iter().any(|inner| mentions_type_parameter(inner, declared))
                || mentions_type_parameter(&function.return_type, declared)
        }
        K::Tuple(items) => items.iter().any(|inner| mentions_type_parameter(inner, declared)),
    }
}
