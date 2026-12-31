//! Methods called on a type parameter resolve through its declared bounds
//! (#179). `impl<T{Dispose}> ...` lets the body call `value.dispose()` on a
//! `T`, typed from `Dispose`'s signature; a method no bound provides is an
//! error that names the bounds, never a guess from the call site.

use super::overload::MethodSite;
use super::{
    ImplicitMethodReq, MethodCallStyle, TypeChecker, TypeError, record_contextual_literal_types,
};
use crate::diagnostics::messages as msg;
use crate::lexer::Span;
use crate::parser::ast;
use crate::semantic::monomorph::type_mentions_vars;
use crate::types::Type;
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

/// One trait method as a bound sees it: `Self` and the trait's own type
/// parameters are still unsubstituted.
#[derive(Debug, Clone)]
pub(super) struct BoundMethodSig {
    /// Receiver parameter (`self`, `&self`, `&mut self`, `*self`) when `has_receiver`.
    receiver_param: Option<Type>,
    /// Parameters after the receiver (all of them for a static method).
    params: Vec<Type>,
    return_type: Type,
    pub(super) has_receiver: bool,
    /// The method's own type parameters (`U echo<U>(self, U value)`),
    /// inferred from each call's arguments.
    type_params: Vec<String>,
}

/// The trait whose method a call means, its bound type arguments, and what the
/// call binds the method's own type parameters to.
pub(super) type TraitMethod = (String, Vec<Type>, Vec<(String, Type)>);

/// A trait's methods, type parameters and supertraits, for bound lookup.
#[derive(Debug, Clone, Default)]
pub(super) struct BoundTraitSig {
    type_params: Vec<String>,
    /// Associated type names (`type Item;`), which a bound binds by name.
    assoc_types: Vec<String>,
    /// The overloads of each method name.
    pub(super) methods: HashMap<String, Vec<BoundMethodSig>>,
    /// Supertrait edges as written, over this trait's parameters and `Self`.
    super_traits: Vec<DeclaredBound>,
}

/// One bound of a type parameter: the trait and its written arguments.
#[derive(Debug, Clone)]
pub(super) struct DeclaredBound {
    pub(super) trait_name: String,
    generics: Vec<Type>,
    assoc_bindings: Vec<(String, Type)>,
}

/// Adds `bound` to `out`, or merges it into the entry naming the same
/// trait: missing arguments are filled and new bindings added. Returns
/// whether `out` changed.
fn merge_bound(out: &mut Vec<DeclaredBound>, bound: DeclaredBound) -> bool {
    let Some(seen) = out.iter_mut().find(|seen| {
        seen.trait_name == bound.trait_name
            && (seen.generics.is_empty()
                || bound.generics.is_empty()
                || seen.generics == bound.generics)
    }) else {
        out.push(bound);
        return true;
    };
    let mut changed = false;
    if seen.generics.is_empty() && !bound.generics.is_empty() {
        seen.generics = bound.generics;
        changed = true;
    }
    for (name, ty) in bound.assoc_bindings {
        if !seen.assoc_bindings.iter().any(|(n, _)| *n == name) {
            seen.assoc_bindings.push((name, ty));
            changed = true;
        }
    }
    changed
}

/// True when `ty` is `Self` itself, through pointers and references.
fn is_self_receiver(ty: &Type) -> bool {
    match ty {
        Type::Pointer { inner, .. } | Type::Reference { inner, .. } => is_self_receiver(inner),
        _ => ty.bare_name() == Some("Self"),
    }
}

fn split_receiver(params: Vec<Type>, return_type: Type) -> BoundMethodSig {
    let has_receiver = params.first().is_some_and(is_self_receiver);
    let receiver_param = has_receiver.then(|| params[0].clone());
    let params = if has_receiver {
        params[1..].to_vec()
    } else {
        params
    };
    BoundMethodSig {
        receiver_param,
        params,
        return_type,
        has_receiver,
        type_params: Vec::new(),
    }
}

fn declared_bound(bound: &ast::TraitBound) -> Option<DeclaredBound> {
    let trait_name = bound.trait_ref.path.last()?.name.clone();
    Some(DeclaredBound {
        trait_name,
        generics: bound
            .trait_ref
            .generics
            .iter()
            .flatten()
            .map(Type::from_ast)
            .collect(),
        assoc_bindings: bound
            .trait_ref
            .assoc_bindings
            .iter()
            .map(|(name, ty)| (name.name.clone(), Type::from_ast(ty)))
            .collect(),
    })
}

/// An imported supertrait edge. If an argument's key does not parse, the
/// edge keeps no arguments, as if it were written without them.
fn imported_bound(super_ref: &crate::module_artifact::ModuleTraitRef) -> DeclaredBound {
    DeclaredBound {
        trait_name: super_ref.name.clone(),
        generics: super_ref
            .generics
            .iter()
            .map(|key| Type::from_canonical_key(key))
            .collect::<Result<_, _>>()
            .unwrap_or_default(),
        assoc_bindings: super_ref
            .assoc_bindings
            .iter()
            .filter_map(|(name, key)| Some((name.clone(), Type::from_canonical_key(key).ok()?)))
            .collect(),
    }
}

impl TypeChecker {
    /// Records every trait's method signatures, local and imported.
    pub(super) fn collect_bound_trait_sigs(&mut self, program: &ast::Program) {
        for module in &self.imported_modules {
            for export in &module.exports {
                if !matches!(export.kind, crate::module_artifact::ExportKind::Trait) {
                    continue;
                }
                let mut sig = BoundTraitSig {
                    type_params: export.type_params.clone(),
                    super_traits: export.super_traits.iter().map(imported_bound).collect(),
                    ..BoundTraitSig::default()
                };
                for item in &export.trait_items {
                    if item.signature == "associated_type" {
                        sig.assoc_types.push(item.name.clone());
                    } else if let Ok((params, ret)) =
                        crate::types::parse_canonical_function_signature(&item.signature)
                    {
                        let mut method_sig = split_receiver(params, ret);
                        method_sig.type_params = item.type_params.clone();
                        sig.methods.entry(item.name.clone()).or_default().push(method_sig);
                    }
                }
                self.bound_trait_sigs.insert(export.name.clone(), sig);
            }
        }
        for item in &program.items {
            let ast::ItemKind::Trait(trait_item) = &item.kind else {
                continue;
            };
            let mut sig = BoundTraitSig {
                // Declaration order: bound arguments pair with these by position.
                type_params: trait_item
                    .generics
                    .iter()
                    .flat_map(|generics| &generics.params)
                    .filter_map(|param| match param {
                        ast::GenericParam::Type(param) => Some(param.name.name.clone()),
                        _ => None,
                    })
                    .collect(),
                super_traits: trait_item
                    .super_traits
                    .iter()
                    .filter_map(declared_bound)
                    .collect(),
                ..BoundTraitSig::default()
            };
            for member in &trait_item.items {
                if let ast::TraitItemKind::AssociatedType(assoc) = member {
                    sig.assoc_types.push(assoc.name.name.clone());
                }
                if let ast::TraitItemKind::Function(func) = member {
                    let params = func
                        .parameters
                        .iter()
                        .map(|param| Type::from_ast(&param.param_type))
                        .collect();
                    let ret = func
                        .return_type
                        .as_ref()
                        .map(Type::from_ast)
                        .unwrap_or(Type::Unit);
                    let mut method_sig = split_receiver(params, ret);
                    method_sig.type_params = Self::type_param_names(func.generics.as_ref())
                        .collect();
                    sig.methods.entry(func.name.name.clone()).or_default().push(method_sig);
                }
            }
            self.bound_trait_sigs
                .insert(trait_item.name.name.clone(), sig);
        }
    }

    /// Sets the bounds in scope for one body: `T{A, B}` parameters and
    /// `where X{A}` predicates of the impl and the function.
    /// The other names in `type_params` have no bounds, unless one is a type
    /// from another file that the impl names (`impl Reader<File>`).
    pub(super) fn set_current_bounds(
        &mut self,
        type_params: &HashSet<String>,
        generics: &[Option<&ast::Generics>],
    ) {
        self.current_bounds = type_params
            .iter()
            .filter(|name| !self.known_types.contains(*name))
            .map(|name| (name.clone(), Vec::new()))
            .collect();
        for generics in generics.iter().flatten() {
            for param in &generics.params {
                if let ast::GenericParam::Type(param) = param {
                    let entry = self
                        .current_bounds
                        .entry(param.name.name.clone())
                        .or_default();
                    entry.extend(param.bounds.iter().filter_map(declared_bound));
                }
            }
            if let Some(clause) = &generics.where_clause {
                self.add_body_bounds(&clause.predicates);
            }
        }
    }

    /// Adds a method's `body_bounds` (a trait default's `where` over the
    /// impl's own parameters) to the bounds in scope.
    pub(super) fn add_body_bounds(&mut self, predicates: &[ast::WherePredicate]) {
        for predicate in predicates {
            let ast::WherePredicate::Type {
                bounded_type,
                bounds,
            } = predicate
            else {
                continue;
            };
            if let Some(name) = Type::from_ast(bounded_type).bare_name() {
                let entry = self.current_bounds.entry(name.to_string()).or_default();
                entry.extend(bounds.iter().filter_map(declared_bound));
            }
        }
    }

    /// The function type a callable bound gives the type parameter `ty`
    /// (`F` in `F{Out(Item)}`), when it has one (#217).
    pub(super) fn callable_bound_of(&self, ty: &Type) -> Option<Type> {
        self.current_bounds.get(ty.bare_name()?)?.iter().find_map(|bound| {
            (bound.trait_name == crate::traits::BUILTIN_CALLABLE)
                .then(|| bound.generics.first().cloned())
                .flatten()
        })
    }

    /// The associated type `assoc` that a bound gives the type parameter
    /// `param` (`Item` in `I{Iterator<Item = i64>}`).
    pub(super) fn declared_associated_type(&self, param: &str, trait_name: &str, assoc: &str) -> Option<Type> {
        let bound = self.expanded_bounds(param).into_iter().find(|bound| bound.trait_name == trait_name)?;
        bound.assoc_bindings.into_iter().find(|(name, _)| name == assoc).map(|(_, ty)| ty)
    }

    /// The bounded parameter a method receiver names (`T`, `&T`, `T*`).
    pub(super) fn bounded_receiver_name(&self, ty: &Type) -> Option<String> {
        match ty {
            Type::Pointer { inner, .. } | Type::Reference { inner, .. } => self.bounded_receiver_name(inner),
            _ => ty
                .bare_name()
                .filter(|name| self.current_bounds.contains_key(*name))
                .map(str::to_string),
        }
    }

    /// Every bound of `param`, with supertraits expanded. Entries naming
    /// the same trait are merged before any is expanded, so a supertrait
    /// edge sees every argument and binding written for its child
    /// (`T{Iterator}` with `where T{Iterator<Item = i64>}`), in any order.
    fn expanded_bounds(&self, param: &str) -> Vec<DeclaredBound> {
        let mut out: Vec<DeclaredBound> = Vec::new();
        for bound in self.current_bounds.get(param).cloned().unwrap_or_default() {
            merge_bound(&mut out, bound);
        }
        // Merging only ever adds, so this reaches a fixed point.
        loop {
            let mut changed = false;
            let mut index = 0;
            while index < out.len() {
                for super_bound in self.super_bounds(param, &out[index]) {
                    changed |= merge_bound(&mut out, super_bound);
                }
                index += 1;
            }
            if !changed {
                break;
            }
        }
        out
    }

    /// The supertraits of `bound`, with the child's arguments and bindings
    /// substituted into each edge (`trait Child<X> = Parent<X, Item = X>`),
    /// and `Self` read as the bounded parameter `param`.
    fn super_bounds(&self, param: &str, bound: &DeclaredBound) -> Vec<DeclaredBound> {
        let Some(sig) = self.bound_trait_sigs.get(&bound.trait_name) else {
            return Vec::new();
        };
        let mut mapping: HashMap<String, Type> = HashMap::default();
        mapping.insert(
            "Self".to_string(),
            Type::Named {
                path: vec![param.to_string()],
                generics: Vec::new(),
            },
        );
        for (name, ty) in sig.type_params.iter().zip(&bound.generics) {
            mapping.insert(name.clone(), ty.clone());
        }
        for (name, ty) in &bound.assoc_bindings {
            mapping.insert(name.clone(), ty.clone());
        }
        // The child's parameters and associated types it was not given yet
        // (`T{Child}` before another bound supplies `Child<i64>` or
        // `Child<Item = i64>`). An edge argument naming one
        // is left out rather than recorded with the child's own parameter
        // name, so `merge_bound` can fill it once the child's argument is
        // known, whatever order the bounds were written in.
        let unbound: rustc_hash::FxHashSet<String> = sig
            .type_params
            .iter()
            .chain(&sig.assoc_types)
            .filter(|name| !mapping.contains_key(*name))
            .cloned()
            .collect();
        // Checked on the edge as written, before substitution: a caller's
        // type or the receiver may share a name with a child parameter.
        let known = |ty: &Type| !type_mentions_vars(ty, &unbound);
        sig.super_traits
            .iter()
            .map(|edge| DeclaredBound {
                trait_name: edge.trait_name.clone(),
                generics: if edge.generics.iter().all(known) {
                    edge.generics.iter().map(|ty| ty.substitute(&mapping)).collect()
                } else {
                    Vec::new()
                },
                assoc_bindings: edge
                    .assoc_bindings
                    .iter()
                    .filter(|(_, ty)| known(ty))
                    .map(|(n, ty)| (n.clone(), ty.substitute(&mapping)))
                    .collect(),
            })
            .collect()
    }

    /// Whether `ty` is a type parameter in scope whose bounds include
    /// `trait_name<args>`, directly or through a supertrait.
    pub(super) fn is_declared_bound(&self, ty: &Type, trait_name: &str, args: &[Type]) -> bool {
        let Type::Named { path, generics } = ty else {
            return false;
        };
        let [param] = path.as_slice() else {
            return false;
        };
        let matches = |declared: &[Type]| {
            declared.is_empty() || declared.iter().zip(args).all(|(declared, wanted)| self.could_be(wanted, declared))
        };
        generics.is_empty()
            && self.current_bounds.contains_key(param)
            && self
                .expanded_bounds(param)
                .iter()
                .any(|bound| bound.trait_name == trait_name && matches(&bound.generics))
    }

    /// Reports each supertrait of the implemented trait that `self_ty` does
    /// not implement under the impl's own bounds.
    pub(super) fn check_super_traits(
        &mut self,
        implementation: &ast::ImplItem,
        self_ty: &Type,
        type_params: &HashSet<String>,
    ) {
        let Some(trait_ref) = &implementation.trait_ref else {
            return;
        };
        let Some(sig) =
            trait_ref.path.last().and_then(|name| self.bound_trait_sigs.get(&name.name)).cloned()
        else {
            return;
        };
        self.set_current_bounds(type_params, &[implementation.generics.as_ref()]);
        let mut mapping: HashMap<String, Type> = HashMap::default();
        mapping.insert("Self".to_string(), self_ty.clone());
        let written = trait_ref.generics.as_deref().unwrap_or_default();
        mapping.extend(sig.type_params.iter().cloned().zip(written.iter().map(Type::from_ast)));
        for item in &implementation.items {
            if let ast::ImplItemKind::AssociatedType(assoc) = item {
                mapping.insert(assoc.name.name.clone(), Type::from_ast(&assoc.type_def));
            }
        }
        for edge in &sig.super_traits {
            let args: Vec<Type> = edge.generics.iter().map(|ty| ty.substitute(&mapping)).collect();
            if self.has_trait_impl(&edge.trait_name, self_ty, &args, 0) {
                continue;
            }
            let missing = self
                .alias_missing_trait(&edge.trait_name, self_ty, &args)
                .unwrap_or_else(|| msg::bound_text(&edge.trait_name, &args));
            let name = trait_ref.path.last().map(|name| name.name.as_str()).unwrap_or_default();
            self.error(msg::missing_super_trait(&missing, name), trait_ref.span);
        }
        self.current_bounds.clear();
    }

    /// Types `value[index]` for a type parameter with a bound that declares
    /// `__index_get`.
    pub(super) fn index_through_bound(
        &mut self,
        object_ty: &Type,
        index: &ast::Expression,
        site: MethodSite,
    ) -> Option<Type> {
        let span = site.span;
        let method = ast::Identifier { name: "__index_get".to_string(), span };
        let param = self.bounded_receiver_name(object_ty)?;
        let declares = |bound: &DeclaredBound| {
            self.bound_trait_sigs
                .get(&bound.trait_name)
                .is_some_and(|sig| sig.methods.contains_key(&method.name))
        };
        if !self.expanded_bounds(&param).iter().any(declares) {
            return None;
        }
        let index_ty = self.check_expr_with_literal_naturals(index);
        let (element, chosen) = self.resolve_bound_method(
            object_ty,
            &param,
            &method,
            std::slice::from_ref(index),
            std::slice::from_ref(&index_ty),
            MethodCallStyle::Instance,
            span,
        );
        // Each instantiation needs the concrete `__index_get` generated.
        let style = MethodCallStyle::Instance;
        self.require_method(object_ty, &method.name, vec![index_ty], chosen, style, site);
        Some(element)
    }

    /// Records a call of a type parameter's method. Each instance has to have
    /// one, and calls its own.
    pub(super) fn require_method(
        &mut self,
        receiver: &Type,
        name: &str,
        arguments: Vec<Type>,
        chosen: Option<TraitMethod>,
        style: MethodCallStyle,
        site: MethodSite,
    ) {
        let is_static = style == MethodCallStyle::Static;
        let (of_trait, of_trait_args, type_arguments) = chosen.map_or(
            (None, Vec::new(), Vec::new()),
            |(trait_name, trait_args, type_args)| (Some(trait_name), trait_args, type_args),
        );
        let method = ast::BoundMethod {
            receiver: receiver.clone(),
            is_static,
            of_trait,
            of_trait_args,
            arguments,
            type_arguments,
        };
        if let Some(methods) = site.methods {
            let choice = ast::MethodChoice::Bound(method.clone());
            methods.set(ast::MethodCallee { name: name.to_string(), choice });
        }
        let name = name.to_string();
        self.current_implicit_method_reqs.push(ImplicitMethodReq { name, method, origin_span: site.span });
    }

    /// Resolves `Trait.method(x, rest...)` when `x` has bounded type-parameter
    /// type `arg0_ty` (`param` is the parameter name).
    #[expect(clippy::too_many_arguments, reason = "the parts of one qualified call")]
    pub(super) fn resolve_trait_qualified_bound_method(
        &mut self,
        receiver_arg: &ast::Expression,
        arg0_ty: &Type,
        param: &str,
        trait_name: &str,
        trait_args: &[Type],
        method: &ast::Identifier,
        rest_args: &[ast::Expression],
        site: MethodSite,
    ) -> Type {
        let span = site.span;
        let rest_types: Vec<Type> = rest_args
            .iter()
            .map(|arg| self.check_expr_with_literal_naturals(arg))
            .collect();
        let bounds: Vec<DeclaredBound> = self
            .expanded_bounds(param)
            .into_iter()
            .filter(|bound| {
                bound.trait_name == trait_name
                    && (trait_args.is_empty() || bound.generics == trait_args)
            })
            .collect();
        if bounds.is_empty() {
            self.error(msg::type_param_missing_bound(param, trait_name), span);
            return Type::Unknown;
        }
        if bounds.len() > 1 {
            let names: Vec<String> = bounds
                .iter()
                .map(|b| msg::bound_text(&b.trait_name, &b.generics))
                .collect();
            self.error(msg::bound_method_ambiguous(param, &method.name, &names), span);
            return Type::Unknown;
        }
        let bound = bounds.into_iter().next().unwrap();
        let Some(sig) = self.bound_trait_sigs.get(trait_name) else {
            self.error(msg::trait_has_no_method(trait_name, &method.name), span);
            return Type::Unknown;
        };
        let trait_params = sig.type_params.clone();
        let mut overloads: Vec<BoundMethodSig> = sig
            .methods
            .get(&method.name)
            .into_iter()
            .flatten()
            .filter(|s| s.has_receiver)
            .cloned()
            .collect();
        if overloads.is_empty() {
            self.error(msg::trait_has_no_method(trait_name, &method.name), span);
            return Type::Unknown;
        }
        let mut mapping = bound_mapping(arg0_ty, &bound, &trait_params);
        if overloads.len() > 1 {
            let fitting = overloads
                .iter()
                .position(|s| self.bound_overload_fits(s, &mapping, rest_args, &rest_types));
            overloads.swap(0, fitting.unwrap_or(0));
        }
        let method_sig = overloads.remove(0);
        let fresh_params: Vec<String> = method_sig
            .type_params
            .iter()
            .map(|name| format!("{name}#method"))
            .collect();
        for (name, fresh) in method_sig.type_params.iter().zip(&fresh_params) {
            mapping.insert(
                name.clone(),
                Type::Named { path: vec![fresh.clone()], generics: Vec::new() },
            );
        }
        let recv_param = method_sig
            .receiver_param
            .as_ref()
            .map(|p| p.substitute(&mapping))
            .unwrap_or_else(|| arg0_ty.clone());
        let mut params: Vec<Type> = method_sig
            .params
            .iter()
            .map(|p| p.substitute(&mapping))
            .collect();
        let mut inferred: HashMap<String, Type> = HashMap::default();
        if !fresh_params.is_empty() {
            for (param_ty, arg_ty) in params.iter().zip(&rest_types) {
                self.infer_type_params(param_ty, arg_ty, &fresh_params, &mut inferred);
            }
            for (name, fresh) in method_sig.type_params.iter().zip(&fresh_params) {
                if !inferred.contains_key(fresh) {
                    self.error(
                        msg::bound_method_uninferred(&method.name, trait_name, name),
                        span,
                    );
                    return Type::Unknown;
                }
            }
            params = params.iter().map(|p| p.substitute(&inferred)).collect();
        }
        let recv_ok = self.is_assignable(&recv_param, arg0_ty)
            || matches!(
                &recv_param,
                Type::Reference { is_mutable: false, inner } if self.is_assignable(inner, arg0_ty)
            );
        if !recv_ok {
            self.error(
                msg::bound_method_argument(
                    &method.name,
                    trait_name,
                    &recv_param.to_string(),
                    &arg0_ty.to_string(),
                ),
                receiver_arg.span,
            );
        }
        self.reject_pointer_argument(receiver_arg, &recv_param);
        if params.len() != rest_types.len() {
            self.error(
                msg::bound_method_arity(&method.name, trait_name, params.len(), rest_types.len()),
                span,
            );
            return Type::Unknown;
        }
        let mut settled_rest_types = Vec::with_capacity(rest_types.len());
        for ((param_ty, arg_ty), argument) in params.iter().zip(&rest_types).zip(rest_args) {
            let arg_ty = if self.is_assignable(param_ty, arg_ty) {
                arg_ty.clone()
            } else {
                self.check_expr(argument, Some(param_ty))
            };
            if !self.is_assignable(param_ty, &arg_ty) {
                self.error(
                    msg::bound_method_argument(
                        &method.name,
                        trait_name,
                        &param_ty.to_string(),
                        &arg_ty.to_string(),
                    ),
                    argument.span,
                );
            }
            self.reject_pointer_argument(argument, param_ty);
            settled_rest_types.push(arg_ty);
        }
        record_contextual_literal_types(rest_args, &params, None);
        let ret = method_sig.return_type.substitute(&mapping);
        let ret = if inferred.is_empty() { ret } else { ret.substitute(&inferred) };
        let mut all_params = Vec::with_capacity(1 + params.len());
        all_params.push(recv_param);
        all_params.extend(params);
        self.record_callable(
            span,
            method.span,
            true,
            (&all_params[..], &ret, &[]),
            &HashMap::default(),
            &ret,
        );
        let own = method_sig.type_params.into_iter().zip(&fresh_params);
        let type_arguments = own.map(|(name, fresh)| (name, inferred[fresh].clone())).collect();
        self.require_method(
            arg0_ty,
            &method.name,
            settled_rest_types,
            Some((trait_name.to_string(), bound.generics, type_arguments)),
            MethodCallStyle::Instance,
            site,
        );
        ret
    }

    /// Types a method call on a bounded type parameter from the one bound
    /// that declares the method, and returns which one it is. Reports an error
    /// when no bound (or more than one) provides it.
    #[expect(clippy::too_many_arguments, reason = "the parts of one method call")]
    pub(super) fn resolve_bound_method(
        &mut self,
        receiver_ty: &Type,
        param: &str,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
        arg_types: &[Type],
        style: MethodCallStyle,
        span: Span,
    ) -> (Type, Option<TraitMethod>) {
        let bounds = self.expanded_bounds(param);
        let is_callable = |sig: &&BoundMethodSig| sig.has_receiver == (style == MethodCallStyle::Instance);
        let mut found: Vec<(DeclaredBound, BoundMethodSig, Vec<String>)> = Vec::new();
        for bound in &bounds {
            let Some(sig) = self.bound_trait_sigs.get(&bound.trait_name) else {
                continue;
            };
            let type_params = sig.type_params.clone();
            let mut overloads: Vec<BoundMethodSig> =
                sig.methods.get(&method.name).into_iter().flatten().filter(is_callable).cloned().collect();
            if overloads.len() > 1 {
                let mapping = bound_mapping(receiver_ty, bound, &type_params);
                let fitting = overloads.iter().position(|sig| self.bound_overload_fits(sig, &mapping, arguments, arg_types));
                overloads.swap(0, fitting.unwrap_or(0));
            }
            found.extend(overloads.into_iter().next().map(|sig| (bound.clone(), sig, type_params)));
        }
        let bound_names: Vec<String> = bounds.iter().map(|b| b.trait_name.clone()).collect();
        match found.len() {
            0 => {
                let mut providers: Vec<String> = self
                    .bound_trait_sigs
                    .iter()
                    .filter(|(_, sig)| {
                        sig.methods.get(&method.name).is_some_and(|overloads| overloads.iter().any(|sig| is_callable(&sig)))
                    })
                    .map(|(name, _)| name.clone())
                    .collect();
                providers.sort();
                self.errors.push(TypeError {
                    message: msg::method_not_in_bounds(param, &method.name, &bound_names, &providers),
                    span,
                });
                (Type::Unknown, None)
            }
            1 => {
                let (bound, method_sig, trait_params) = found.remove(0);
                let mut mapping = bound_mapping(receiver_ty, &bound, &trait_params);
                // The method's own type parameters get names no source type
                // can spell, so a trait argument that names a caller's type
                // parameter (`T{Sink<U>}` with `put<U>`) is not mistaken
                // for the method's `U` during inference.
                let fresh_params: Vec<String> =
                    method_sig.type_params.iter().map(|name| format!("{name}#method")).collect();
                for (name, fresh) in method_sig.type_params.iter().zip(&fresh_params) {
                    mapping.insert(
                        name.clone(),
                        Type::Named { path: vec![fresh.clone()], generics: Vec::new() },
                    );
                }
                let mut params: Vec<Type> = method_sig
                    .params
                    .iter()
                    .map(|p| p.substitute(&mapping))
                    .collect();
                // The method's own type parameters are inferred from the
                // arguments, as for any generic call. One left uninferred
                // keeps its declared name.
                let mut inferred: HashMap<String, Type> = HashMap::default();
                if !fresh_params.is_empty() {
                    for (param_ty, arg_ty) in params.iter().zip(arg_types) {
                        self.infer_type_params(param_ty, arg_ty, &fresh_params, &mut inferred);
                    }
                    // A method type parameter no argument fixes (`U make<U>()`)
                    // has no type to give the call: report it, never guess.
                    for (name, fresh) in method_sig.type_params.iter().zip(&fresh_params) {
                        if !inferred.contains_key(fresh) {
                            self.errors.push(TypeError {
                                message: msg::bound_method_uninferred(
                                    &method.name,
                                    &bound.trait_name,
                                    name,
                                ),
                                span,
                            });
                            return (Type::Unknown, None);
                        }
                    }
                    params = params.iter().map(|p| p.substitute(&inferred)).collect();
                }
                if params.len() != arg_types.len() {
                    self.errors.push(TypeError {
                        message: msg::bound_method_arity(
                            &method.name,
                            &bound.trait_name,
                            params.len(),
                            arg_types.len(),
                        ),
                        span,
                    });
                    return (Type::Unknown, None);
                }
                for ((param_ty, arg_ty), argument) in params.iter().zip(arg_types).zip(arguments) {
                    // A literal takes its type from the parameter (`give(5)`
                    // with an `i64` parameter): check it again against it.
                    let arg_ty = if self.is_assignable(param_ty, arg_ty) {
                        arg_ty.clone()
                    } else {
                        self.check_expr(argument, Some(param_ty))
                    };
                    if !self.is_assignable(param_ty, &arg_ty) {
                        self.errors.push(TypeError {
                            message: msg::bound_method_argument(
                                &method.name,
                                &bound.trait_name,
                                &param_ty.to_string(),
                                &arg_ty.to_string(),
                            ),
                            span: argument.span,
                        });
                    }
                }
                record_contextual_literal_types(arguments, &params, None);
                let ret = method_sig.return_type.substitute(&mapping);
                let ret = if inferred.is_empty() { ret } else { ret.substitute(&inferred) };
                let own = method_sig.type_params.into_iter().zip(&fresh_params);
                let type_arguments = own.map(|(name, fresh)| (name, inferred[fresh].clone())).collect();
                (ret, Some((bound.trait_name, bound.generics, type_arguments)))
            }
            _ => {
                let names: Vec<String> = found.iter().map(|(b, _, _)| b.trait_name.clone()).collect();
                self.errors.push(TypeError {
                    message: msg::bound_method_ambiguous(param, &method.name, &names),
                    span,
                });
                (Type::Unknown, None)
            }
        }
    }

    /// Whether a call with `arguments` fits one overload of a bound's
    /// method. A literal may take its type from the parameter.
    fn bound_overload_fits(
        &mut self,
        sig: &BoundMethodSig,
        mapping: &HashMap<String, Type>,
        arguments: &[ast::Expression],
        arg_types: &[Type],
    ) -> bool {
        // The method's own type parameters take any argument.
        let own = sig.type_params.iter().map(|name| (name.clone(), Type::Unknown)).collect();
        sig.params.len() == arg_types.len()
            && sig.params.iter().zip(arg_types).zip(arguments).all(|((param, arg), argument)| {
                let param = param.substitute(mapping);
                if self.is_assignable(&param, arg) || param.substitute(&own) != param {
                    return true;
                }
                let reported = self.errors.len();
                let typed = self.check_expr(argument, Some(&param));
                let fits = self.errors.len() == reported && self.is_assignable(&param, &typed);
                self.errors.truncate(reported);
                fits
            })
    }
}

/// What a bound's method signature says in terms of the caller: `Self`, the
/// trait's arguments and its associated types.
fn bound_mapping(receiver: &Type, bound: &DeclaredBound, trait_params: &[String]) -> HashMap<String, Type> {
    let mut receiver = receiver;
    while let Type::Pointer { inner, .. } | Type::Reference { inner, .. } = receiver {
        receiver = inner;
    }
    let mut mapping: HashMap<String, Type> = HashMap::default();
    mapping.insert("Self".to_string(), receiver.clone());
    mapping.extend(trait_params.iter().cloned().zip(bound.generics.iter().cloned()));
    for (name, ty) in &bound.assoc_bindings {
        mapping.insert(name.clone(), ty.clone());
        mapping.insert(format!("Self.{name}"), ty.clone());
    }
    mapping
}
