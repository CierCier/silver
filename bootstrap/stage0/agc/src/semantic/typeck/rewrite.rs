//! What typeck writes back into the AST, so later passes see it spelled out.

use super::*;
use crate::parser::visit::{VisitMut, walk_expression_mut, walk_item_mut, walk_statement_mut};

fn rewrite_items(program: &mut ast::Program, mut visitor: impl VisitMut) {
    program.items.iter_mut().for_each(|item| visitor.item(item));
}

/// What typeck decided to spell out, by the place of the expression.
#[derive(Default)]
pub struct Rewrites {
    pub casts: ImplicitCasts,
    pub loops: HashMap<CallSiteKey, IterationType>,
    pub constructors: HashMap<CallSiteKey, BareConstructorRewrite>,
    pub type_arguments: CallTypeArguments,
}

/// The type arguments of each call of a generic function, in declaration order.
/// Copies of one body share their spans, so the callee's checked type, by its
/// canonical key, tells the copies of a call apart. It decides the arguments:
/// they come from the parameters, the result and the bounds on those.
pub type CallTypeArguments = HashMap<CallSiteKey, HashMap<String, Vec<ast::Type>>>;

impl Rewrites {
    /// Writes out the user-defined casts that convert a stored value on their own,
    /// so ownership checks and codegen treat them like any other cast. It runs
    /// before lambdas are lowered: their captures share spans with the source.
    pub fn write_casts(&self, item: &mut ast::Item) {
        if !self.casts.is_empty() {
            WrittenCasts(&self.casts).item(item);
        }
    }

    /// Writes out the type arguments that a call left to be inferred. They are in
    /// the terms of the calling body, so an instance of that body gets its own by
    /// substitution, and nothing has to infer them again.
    pub fn write_type_arguments(&self, item: &mut ast::Item) {
        if !self.type_arguments.is_empty() {
            TypeArguments(&self.type_arguments).item(item);
        }
    }

    /// Gives each for-in loop its iterator and item types (#172), and rewrites
    /// bare enum constructors (`Some(x)`, `None`, `Ok(x)`, `Err(x)`) into the
    /// `Enum<V>.Variant(...)` constructions their expected types selected.
    pub fn write_loops_and_constructors(&self, item: &mut ast::Item) {
        if !self.loops.is_empty() {
            ForInTypes(&self.loops).item(item);
        }
        if !self.constructors.is_empty() {
            BareConstructors(&self.constructors).item(item);
        }
    }
}

/// Writes `name(..)` as `name<A, B>(..)`.
pub(crate) fn write_type_arguments(function: &mut ast::Expression, arguments: &[ast::Type]) {
    let ast::ExpressionKind::Identifier(name) = function.kind.as_ref() else { return };
    let named = ast::NamedType { path: vec![name.clone()], generics: Some(arguments.to_vec()) };
    let ty = ast::Type { kind: Box::new(ast::TypeKind::Named(named)), span: function.span };
    *function.kind = ast::ExpressionKind::TypeName(ty);
}

struct TypeArguments<'a>(&'a CallTypeArguments);

impl VisitMut for TypeArguments<'_> {
    fn expression(&mut self, expr: &mut ast::Expression) {
        if let ast::ExpressionKind::Call { function, .. } = expr.kind.as_mut()
            && let Some(copies) = self.0.get(&site_key(expr.span))
            && let Some(callee) = function.ty.get()
            && let Some(arguments) = copies.get(&Type::from_ast(&callee).canonical_key())
        {
            write_type_arguments(function, arguments);
        }
        walk_expression_mut(self, expr);
    }
}

struct ForInTypes<'a>(&'a HashMap<CallSiteKey, IterationType>);

impl VisitMut for ForInTypes<'_> {
    fn expression(&mut self, expr: &mut ast::Expression) {
        if let ast::ExpressionKind::ForIn {
            iterator_type,
            item_type,
            ..
        } = expr.kind.as_mut()
            && let Some(types) = self.0.get(&site_key(expr.span))
        {
            *iterator_type = Some(Box::new(types.iterator.clone()));
            if item_type.is_none() {
                *item_type = types.item.clone().map(Box::new);
            }
        }
        walk_expression_mut(self, expr);
    }
}

/// Materializes inferred `let x = expr;` bindings as annotated lets, so
/// escape, move and borrow checks, monomorphization and codegen need no
/// inference of their own.
pub fn populate_inferred_let_types(
    program: &mut ast::Program,
    inferred: &HashMap<CallSiteKey, (Type, Span)>,
) {
    rewrite_items(program, InferredLets(inferred));
}

struct InferredLets<'a>(&'a HashMap<CallSiteKey, (Type, Span)>);

impl InferredLets<'_> {
    fn annotate(&self, binding: &mut ast::LetStatement, span: Span) {
        if binding.type_annotation.is_none()
            && let Some((ty, _)) = self.0.get(&site_key(span))
        {
            binding.type_annotation = Some(ty.to_ast());
        }
    }
}

impl VisitMut for InferredLets<'_> {
    fn statement(&mut self, statement: &mut ast::Statement) {
        if let ast::StatementKind::Let(binding) = &mut statement.kind {
            self.annotate(binding, statement.span);
        }
        walk_statement_mut(self, statement);
    }

    fn expression(&mut self, expr: &mut ast::Expression) {
        // `check_let` keys a loop counter by its pattern span: the loop's
        // initializer has no statement span of its own.
        if let ast::ExpressionKind::For { init, .. } = expr.kind.as_mut() {
            self.annotate(init, init.pattern.span);
        }
        walk_expression_mut(self, expr);
    }
}

/// Lambda bodies and calls are lowered from copies, which it also has to visit.
pub(super) struct WrittenCasts<'a>(pub(super) &'a ImplicitCasts);

impl VisitMut for WrittenCasts<'_> {
    fn expression(&mut self, expr: &mut ast::Expression) {
        walk_expression_mut(self, expr);
        if let Some((from, to)) = self.0.get(&site_key(expr.span))
            && expr.ty.get().is_some_and(|ty| Type::from_ast(&ty) == *from)
        {
            let target = to.to_ast();
            let cast = ast::ExpressionKind::Cast {
                expression: Box::new(expr.clone()),
                target_type: Box::new(target.clone()),
            };
            *expr = typed(cast, target, expr.span);
        }
    }
}

/// Replaces `(T)place`, where `place` is a `T` already, by `place`. Otherwise
/// later passes would take the cast for a new value with an owner of its own.
/// A user-defined `cast T(T self)` stays. Generic instances have to be there
/// already: in a template, `T` does not tell whether it has such a cast.
pub fn remove_same_type_casts(program: &mut ast::Program, imported_modules: &[ModuleArtifact]) {
    let mut user_defined = HashSet::default();
    for item in &program.items {
        let ast::ItemKind::Impl(impl_item) = &item.kind else { continue };
        let owner = Type::from_ast(&impl_item.self_type);
        user_defined.extend(impl_item.items.iter().filter_map(|member| match member {
            ast::ImplItemKind::Cast(cast) if Type::from_ast(&cast.target_type) == owner => Some(owner.canonical_key()),
            _ => None,
        }));
    }
    for export in imported_modules.iter().flat_map(|module| &module.exports) {
        if let Some((owner, method)) = export.name.rsplit_once("::")
            && Type::from_canonical_key(owner).is_ok_and(|owner| method == crate::mangling::cast_method(&owner))
        {
            user_defined.insert(owner.to_string());
        }
    }
    rewrite_items(program, SameTypeCasts { user_defined });
}

struct SameTypeCasts {
    /// The types that define a cast to themselves.
    user_defined: HashSet<String>,
}

impl VisitMut for SameTypeCasts {
    fn expression(&mut self, expr: &mut ast::Expression) {
        walk_expression_mut(self, expr);
        let ast::ExpressionKind::Cast { expression, target_type } = expr.kind.as_ref() else { return };
        let place = matches!(
            expression.kind.as_ref(),
            ast::ExpressionKind::Identifier(_)
                | ast::ExpressionKind::FieldAccess { .. }
                | ast::ExpressionKind::Index { .. }
                | ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, .. }
        );
        let aggregate = matches!(
            target_type.kind.as_ref(),
            ast::TypeKind::Named(_) | ast::TypeKind::Tuple(_) | ast::TypeKind::Array(_)
        );
        let same_type = expression.ty.get().is_some_and(|ty| {
            let ty = Type::from_ast(&ty);
            ty == Type::from_ast(target_type) && !self.user_defined.contains(&ty.canonical_key())
        });
        if place && aggregate && same_type {
            *expr = expression.as_ref().clone();
        }
    }
}

struct BareConstructors<'a>(&'a HashMap<CallSiteKey, BareConstructorRewrite>);

/// A node typeck synthesizes, carrying the type it already resolved.
fn typed(kind: ast::ExpressionKind, ty: ast::Type, span: Span) -> ast::Expression {
    let expr = ast::Expression {
        span,
        kind: Box::new(kind),
        ty: Default::default(),
        methods: Default::default(),
    };
    expr.ty.set(ty);
    expr
}

fn named_type(name: &str, generics: Vec<ast::Type>, span: Span) -> ast::Type {
    ast::Type {
        kind: Box::new(ast::TypeKind::Named(ast::NamedType {
            path: vec![ast::Identifier {
                name: name.to_string(),
                span,
            }],
            generics: (!generics.is_empty()).then_some(generics),
        })),
        span,
    }
}

/// `Err(code, msg)` is `Err(Error.new((i64)code, msg))`; literal operands
/// take those parameter types.
fn error_value(code: ast::Expression, message: ast::Expression, span: Span) -> ast::Expression {
    record_literal_type(&code, &Type::Primitive(ast::PrimitiveType::I64));
    record_literal_type(&message, &Type::Primitive(ast::PrimitiveType::Str));
    let i64_type = ast::Type {
        kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::I64)),
        span,
    };
    let code = typed(
        ast::ExpressionKind::Cast {
            expression: Box::new(code),
            target_type: Box::new(i64_type.clone()),
        },
        i64_type,
        span,
    );
    let error_type = named_type("Error", Vec::new(), span);
    let receiver = typed(
        ast::ExpressionKind::TypeName(error_type.clone()),
        error_type.clone(),
        span,
    );
    typed(
        ast::ExpressionKind::MethodCall {
            receiver: Box::new(receiver),
            method: ast::Identifier {
                name: "new".to_string(),
                span,
            },
            arguments: vec![code, message],
        },
        error_type,
        span,
    )
}

impl VisitMut for BareConstructors<'_> {
    fn item(&mut self, item: &mut ast::Item) {
        // Trait default bodies are checked as the impl methods they become.
        if !matches!(item.kind, ast::ItemKind::Trait(_)) {
            walk_item_mut(self, item);
        }
    }

    fn expression(&mut self, expr: &mut ast::Expression) {
        let span = expr.span;
        let Some(rewrite) = self.0.get(&site_key(span)) else {
            return walk_expression_mut(self, expr);
        };
        // Prefer the type recorded on the expression itself: rewrites are
        // keyed by span, which a generic body and its instances share, and
        // the recorded type is the one substituted for this instance (#179).
        let recorded = expr.ty.get().filter(|ty| {
            matches!(ty.kind.as_ref(), ast::TypeKind::Named(named)
                if named.path.last().is_some_and(|last| last.name == rewrite.enum_name))
        });
        let enum_type = recorded
            .unwrap_or_else(|| named_type(&rewrite.enum_name, rewrite.generics.clone(), span));
        let receiver = typed(ast::ExpressionKind::TypeName(enum_type.clone()), enum_type, span);
        let mut arguments = match expr.kind.as_ref() {
            ast::ExpressionKind::Call { arguments, .. }
            | ast::ExpressionKind::MethodCall { arguments, .. } => arguments.clone(),
            _ => Vec::new(),
        };
        for argument in &mut arguments {
            self.expression(argument);
        }
        if rewrite.variant == "Err" && arguments.len() == 2 {
            let message = arguments.pop().expect("two arguments");
            let code = arguments.pop().expect("two arguments");
            arguments.push(error_value(code, message, span));
        }
        let name = ast::Identifier {
            name: rewrite.variant.clone(),
            span,
        };
        *expr.kind = if arguments.is_empty()
            && matches!(expr.kind.as_ref(), ast::ExpressionKind::Identifier(_))
        {
            ast::ExpressionKind::FieldAccess {
                object: Box::new(receiver),
                field: name,
            }
        } else {
            ast::ExpressionKind::MethodCall {
                receiver: Box::new(receiver),
                method: name,
                arguments,
            }
        };
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::frontend::{self, FrontendOptions};
    use crate::module_loader::ModuleLoader;
    use crate::semantic::linter::WarningConfig;

    /// The source text each rewritten constructor and its receiver point to.
    struct Receivers<'a>(&'a str, Vec<(String, String)>);

    impl VisitMut for Receivers<'_> {
        fn expression(&mut self, expr: &mut ast::Expression) {
            if let ast::ExpressionKind::FieldAccess { object: receiver, .. }
            | ast::ExpressionKind::MethodCall { receiver, .. } = expr.kind.as_ref()
                && matches!(receiver.kind.as_ref(), ast::ExpressionKind::TypeName(_))
            {
                let text = |span: Span| self.0[span.start..span.end].to_string();
                self.1.push((text(expr.span), text(receiver.span)));
            }
            walk_expression_mut(self, expr);
        }
    }

    #[test]
    fn a_rewritten_constructor_keeps_its_source_position() {
        let source = "enum Optional<T> { Some(T); None; }\n\
             Optional<i64> pick(bool b) { if (b) { return Some(7); } return None; }";
        let mut unit = frontend::analyze(
            std::path::Path::new("unit.ag"),
            source,
            &ModuleLoader::new(),
            &FrontendOptions {
                entry_import: false,
                module: false,
                test_harness: false,
                warnings: WarningConfig::from_flags(&["no-unused".to_string()]),
                tooling: None,
            },
        );
        assert!(!unit.has_errors(), "{:?}", unit.diagnostics);
        let mut receivers = Receivers(source, Vec::new());
        unit.program.items.iter_mut().for_each(|item| receivers.item(item));
        let same = |text: &str| (text.to_string(), text.to_string());
        assert_eq!(receivers.1, [same("Some(7)"), same("None")]);
    }
}
