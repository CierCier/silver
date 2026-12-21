//! Find the first private template that a published template names. A module
//! interface carries only public templates, so an importer could not
//! specialize the private one.
//!
//! A call such as `width<N>()` parses as a type name, so it always names the
//! template. A bare name, such as `width` in `width(x)`, names a local instead
//! once a parameter, `let`, loop or match binding of that name is in scope.

use super::Set;
use crate::parser::ast::*;

pub(super) fn private_use<'a>(item: &Item, private: &'a Set<String>) -> Option<&'a str> {
    if private.is_empty() {
        return None;
    }
    let mut scan = Scan {
        private,
        bound: vec![],
        found: None,
    };
    scan.item(item);
    scan.found
}

#[derive(Clone, Copy, PartialEq)]
enum Namespace {
    Value,
    Type,
}
use Namespace::{Type as Ty, Value as Val};

struct Scan<'a> {
    private: &'a Set<String>,
    /// Private template names hidden by a binding, innermost last.
    bound: Vec<(Namespace, &'a str)>,
    found: Option<&'a str>,
}

impl<'a> Scan<'a> {
    fn scoped(&mut self, f: impl FnOnce(&mut Self)) {
        let depth = self.bound.len();
        f(self);
        self.bound.truncate(depth);
    }

    fn bind(&mut self, namespace: Namespace, name: &str) {
        if let Some(name) = self.private.get(name) {
            self.bound.push((namespace, name));
        }
    }

    fn uses(&mut self, namespace: Namespace, name: &str) {
        if self.found.is_none()
            && let Some(name) = self.private.get(name)
            && !self.bound.contains(&(namespace, name.as_str()))
        {
            self.found = Some(name);
        }
    }

    fn uses_path(&mut self, path: &[Identifier]) {
        if let Some(last) = path.last() {
            self.uses(Ty, &last.name);
        }
    }

    fn item(&mut self, item: &Item) {
        match &item.kind {
            ItemKind::Function(f) => self.scoped(|s| {
                s.generics(&f.generics);
                s.function(&f.parameters, f.return_type.as_ref(), Some(&f.body));
            }),
            ItemKind::Struct(d) => self.scoped(|s| {
                s.generics(&d.generics);
                d.fields.iter().for_each(|f| s.ty(&f.field_type));
            }),
            ItemKind::Enum(d) => self.scoped(|s| {
                s.generics(&d.generics);
                for variant in &d.variants {
                    match &variant.data {
                        EnumVariantData::Unit => {}
                        EnumVariantData::Tuple(types) => types.iter().for_each(|t| s.ty(t)),
                        EnumVariantData::Struct(fields) => {
                            fields.iter().for_each(|f| s.ty(&f.field_type))
                        }
                    }
                }
            }),
            ItemKind::Impl(d) => self.scoped(|s| {
                s.generics(&d.generics);
                s.ty(&d.self_type);
                if let Some(t) = &d.trait_ref {
                    s.trait_ref(t);
                }
                for member in &d.items {
                    match member {
                        ImplItemKind::Function(f) => s.scoped(|s| {
                            s.generics(&f.generics);
                            f.body_bounds.iter().for_each(|p| s.predicate(p));
                            s.function(&f.parameters, f.return_type.as_ref(), Some(&f.body));
                        }),
                        ImplItemKind::AssociatedType(a) => s.ty(&a.type_def),
                        ImplItemKind::Cast(c) => s.scoped(|s| {
                            s.ty(&c.target_type);
                            s.function(&c.parameters, None, Some(&c.body));
                        }),
                    }
                }
            }),
            ItemKind::Trait(d) => self.scoped(|s| {
                s.generics(&d.generics);
                d.super_traits.iter().for_each(|b| s.trait_ref(&b.trait_ref));
                for member in &d.items {
                    match member {
                        TraitItemKind::Function(f) => s.scoped(|s| {
                            s.generics(&f.generics);
                            s.function(&f.parameters, f.return_type.as_ref(), f.default_body.as_ref());
                        }),
                        TraitItemKind::AssociatedType(a) => {
                            a.bounds.iter().for_each(|b| s.trait_ref(&b.trait_ref));
                            if let Some(t) = &a.default {
                                s.ty(t);
                            }
                        }
                        TraitItemKind::AssociatedFunctionValue(v) => {
                            v.fn_type.parameters.iter().for_each(|t| s.ty(t));
                            s.ty(&v.fn_type.return_type);
                        }
                    }
                }
            }),
            ItemKind::GlobalVariable(g) => {
                self.ty(&g.var_type);
                if let Some(e) = &g.initializer {
                    self.expr(e);
                }
            }
            ItemKind::TypeAlias(a) => self.ty(&a.type_def),
            _ => {}
        }
    }

    /// Binds every parameter name before the bounds, which may name any of them.
    fn generics(&mut self, generics: &Option<Generics>) {
        let Some(g) = generics else { return };
        for param in &g.params {
            match param {
                GenericParam::Type(t) => self.bind(Ty, &t.name.name),
                GenericParam::Const { name, .. } => {
                    self.bind(Ty, &name.name);
                    self.bind(Val, &name.name);
                }
                GenericParam::Lifetime(_) => {}
            }
        }
        for param in &g.params {
            match param {
                GenericParam::Type(t) => {
                    t.bounds.iter().for_each(|b| self.trait_ref(&b.trait_ref));
                    if let Some(d) = &t.default {
                        self.ty(d);
                    }
                }
                GenericParam::Const { ty, .. } => self.ty(ty),
                GenericParam::Lifetime(_) => {}
            }
        }
        if let Some(w) = &g.where_clause {
            w.predicates.iter().for_each(|p| self.predicate(p));
        }
    }

    fn predicate(&mut self, predicate: &WherePredicate) {
        if let WherePredicate::Type { bounded_type, bounds } = predicate {
            self.ty(bounded_type);
            bounds.iter().for_each(|b| self.trait_ref(&b.trait_ref));
        }
    }

    fn trait_ref(&mut self, t: &TraitRef) {
        t.generics.iter().flatten().for_each(|a| self.ty(a));
        t.assoc_bindings.iter().for_each(|(_, a)| self.ty(a));
    }

    fn function(&mut self, parameters: &[Parameter], ret: Option<&Type>, body: Option<&Block>) {
        for p in parameters {
            self.ty(&p.param_type);
            self.bind(Val, &p.name.name);
        }
        if let Some(t) = ret {
            self.ty(t);
        }
        if let Some(b) = body {
            self.block(b);
        }
    }

    fn block(&mut self, block: &Block) {
        self.scoped(|s| block.statements.iter().for_each(|st| s.stmt(st)));
    }

    fn stmt(&mut self, stmt: &Statement) {
        match &stmt.kind {
            StatementKind::Block(b) => self.block(b),
            StatementKind::Expression(e) => self.expr(e),
            StatementKind::Let(l) => self.binding(l),
            StatementKind::Return(e) | StatementKind::Break(e) => {
                if let Some(e) = e {
                    self.expr(e);
                }
            }
            StatementKind::Continue => {}
            StatementKind::Defer(s) => self.stmt(s),
        }
    }

    /// The initializer runs before the names it binds exist.
    fn binding(&mut self, l: &LetStatement) {
        if let Some(t) = &l.type_annotation {
            self.ty(t);
        }
        if let Some(e) = &l.initializer {
            self.expr(e);
        }
        self.pattern(&l.pattern);
    }

    fn pattern(&mut self, pattern: &Pattern) {
        match &pattern.kind {
            PatternKind::Identifier(id) | PatternKind::Move(id) => self.bind(Val, &id.name),
            PatternKind::Tuple(items) => items.iter().for_each(|p| self.pattern(p)),
            PatternKind::Struct { path, fields } => {
                self.uses_path(path);
                for f in fields {
                    match &f.pattern {
                        Some(p) => self.pattern(p),
                        None => self.bind(Val, &f.name.name),
                    }
                }
            }
            PatternKind::Enum { path, data, .. } => {
                self.uses_path(path);
                if let Some(p) = data {
                    self.pattern(p);
                }
            }
            PatternKind::Range { start, end, .. } => {
                self.expr(start);
                self.expr(end);
            }
            PatternKind::Literal(_) | PatternKind::Wildcard => {}
        }
    }

    fn expr(&mut self, e: &Expression) {
        match e.kind.as_ref() {
            ExpressionKind::Identifier(id) => self.uses(Val, &id.name),
            ExpressionKind::TypeName(t) => self.ty(t),
            ExpressionKind::Cast { expression, target_type } => {
                self.expr(expression);
                self.ty(target_type);
            }
            ExpressionKind::Block(b) => self.block(b),
            ExpressionKind::Lambda { parameters, body } => self.scoped(|s| {
                for p in parameters {
                    if let Some(t) = &p.type_annotation {
                        s.ty(t);
                    }
                    s.bind(Val, &p.name.name);
                }
                s.block(body);
            }),
            ExpressionKind::If { condition, then_branch, else_branch } => {
                self.expr(condition);
                self.block(then_branch);
                if let Some(b) = else_branch {
                    self.block(b);
                }
            }
            ExpressionKind::While { condition, body } => {
                self.expr(condition);
                self.block(body);
            }
            ExpressionKind::For { init, condition, increment, body } => self.scoped(|s| {
                s.binding(init);
                s.expr(condition);
                s.expr(increment);
                s.block(body);
            }),
            ExpressionKind::ForIn { binding, iterable, body, item_type, iterator_type, .. } => {
                self.expr(iterable);
                for t in [item_type, iterator_type].into_iter().flatten() {
                    self.ty(t);
                }
                self.scoped(|s| {
                    s.bind(Val, &binding.name);
                    s.block(body);
                });
            }
            ExpressionKind::Match { expression, arms } => {
                self.expr(expression);
                for arm in arms {
                    self.scoped(|s| {
                        s.pattern(&arm.pattern);
                        if let Some(g) = &arm.guard {
                            s.expr(g);
                        }
                        s.expr(&arm.body);
                    });
                }
            }
            ExpressionKind::StructLiteral { path, fields } => {
                self.uses_path(path);
                fields.iter().for_each(|f| self.expr(&f.value));
            }
            ExpressionKind::EnumVariant { path, fields, .. } => {
                self.uses_path(path);
                fields.iter().for_each(|f| self.expr(f));
            }
            ExpressionKind::MacroCall { args, .. } => {
                for arg in args {
                    match arg {
                        MacroArg::Expression(e) => self.expr(e),
                        MacroArg::Type(t) => self.ty(t),
                        MacroArg::Statement(s) => self.stmt(s),
                        MacroArg::Item(i) => self.item(i),
                        MacroArg::Identifier(id) => self.uses(Val, &id.name),
                        MacroArg::Pattern(p) => self.scoped(|s| s.pattern(p)),
                        MacroArg::Literal(_) => {}
                    }
                }
            }
            _ => e.for_each_child(&mut |child| self.expr(child)),
        }
    }

    fn ty(&mut self, t: &Type) {
        match t.kind.as_ref() {
            TypeKind::Value(e) => self.expr(e),
            TypeKind::Named(n) => {
                self.uses_path(&n.path);
                n.generics.iter().flatten().for_each(|a| self.ty(a));
            }
            TypeKind::Generic(g) => {
                self.uses(Ty, &g.name.name);
                g.args.iter().for_each(|a| self.ty(a));
            }
            TypeKind::Pointer(p) => self.ty(&p.inner),
            TypeKind::Reference(r) => self.ty(&r.inner),
            TypeKind::Optional(o) => self.ty(o),
            TypeKind::Slice(s) => self.ty(&s.element_type),
            TypeKind::Array(a) => self.ty(&a.element_type),
            TypeKind::Tuple(items) => items.iter().for_each(|i| self.ty(i)),
            TypeKind::Function(f) => {
                f.parameters.iter().for_each(|p| self.ty(p));
                self.ty(&f.return_type);
            }
            TypeKind::Primitive(_) => {}
        }
    }
}
