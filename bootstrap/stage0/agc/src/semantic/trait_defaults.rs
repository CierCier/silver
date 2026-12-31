//! Trait default methods as ordinary impl methods: each `impl Trait for X`
//! receives a copy of every default body it does not define, so type
//! checking, monomorphization and codegen need no separate dispatch for
//! defaults. A copy spells `Self` as the impl's type, each associated type
//! as the impl's definition (`Item` becomes `U` under `type Item = U;`) and
//! each trait type parameter as the impl's argument for it. A `where` clause
//! on a default that bounds an associated type or trait parameter decides
//! which impls get it: `Item sum(self) where Item: Numeric` goes only to
//! impls whose `Item` has an `impl Numeric`, or is one of the impl's own
//! type parameters (checked when instantiated).

use crate::source_map::SourceMap;
use rustc_hash::FxHashMap as HashMap;

use crate::module_artifact::ModuleArtifact;
use crate::parser::ast;
use crate::types::Type;

use super::monomorph::{substitute_ast_type, substitute_block_types, type_param_names};

/// Gives every trait impl in `program` the default methods it lacks. The trait
/// can be one of `modules`.
pub fn materialize_trait_defaults(
    program: &mut ast::Program,
    modules: &[ModuleArtifact],
    sources: &SourceMap,
) {
    let targets = (0..program.items.len()).collect::<Vec<_>>();
    materialize(sources, &mut program.items, modules, &targets, false);
}

/// Gives the trait impls at `targets`, specialized instances of const
/// templates, their defaults now that `Self` is concrete. Each copy is an
/// instance too, so two modules that specialize the same impl do not define
/// one symbol twice. Returns each changed impl with the index of its first
/// copy.
pub fn materialize_instances(
    sources: &SourceMap,
    items: &mut [ast::Item],
    modules: &[ModuleArtifact],
    targets: &[usize],
) -> Vec<(usize, usize)> {
    materialize(sources, items, modules, targets, true)
}

fn materialize(
    sources: &SourceMap,
    items: &mut [ast::Item],
    modules: &[ModuleArtifact],
    targets: &[usize],
    instance: bool,
) -> Vec<(usize, usize)> {
    if targets.is_empty() {
        return Vec::new();
    }
    let imported = || modules.iter().flat_map(ModuleArtifact::template_items);
    let mut traits: HashMap<String, ast::TraitItem> = HashMap::default();
    for item in items.iter().chain(imported()) {
        if let ast::ItemKind::Trait(trait_item) = &item.kind
            && trait_has_defaults(trait_item)
        {
            traits.entry(trait_item.name.name.clone()).or_insert_with(|| trait_item.clone());
        }
    }
    if traits.is_empty() {
        return Vec::new();
    }
    // (trait name, implementing type, whether that type is over the impl's
    // own parameters) of every trait impl, for `where` bounds.
    let mut implemented: Vec<(String, Type, bool)> = Vec::new();
    for item in items.iter().chain(imported()) {
        if let ast::ItemKind::Impl(impl_item) = &item.kind
            && let Some(trait_name) =
                impl_item.trait_ref.as_ref().and_then(|trait_ref| trait_ref.path.last())
        {
            let self_type = Type::from_ast(&impl_item.self_type);
            let open = mentions_any(&self_type, &impl_type_params(impl_item));
            implemented.push((trait_name.name.clone(), self_type, open));
        }
    }
    let mut changed = Vec::new();
    for &index in targets {
        let ast::ItemKind::Impl(impl_item) = &mut items[index].kind else {
            continue;
        };
        let Some(trait_name) =
            impl_item.trait_ref.as_ref().and_then(|trait_ref| trait_ref.path.last())
        else {
            continue;
        };
        if let Some(trait_item) = traits.get(&trait_name.name) {
            let start = impl_item.items.len();
            copy_defaults(sources, impl_item, trait_item, &implemented, instance);
            if impl_item.items.len() > start {
                changed.push((index, start));
            }
        }
    }
    changed
}

fn trait_has_defaults(trait_item: &ast::TraitItem) -> bool {
    trait_item.items.iter().any(|member| {
        matches!(member, ast::TraitItemKind::Function(function) if function.default_body.is_some())
    })
}

fn copy_defaults(
    sources: &SourceMap,
    impl_item: &mut ast::ImplItem,
    trait_item: &ast::TraitItem,
    implemented: &[(String, Type, bool)],
    instance: bool,
) {
    // `Self` of `impl Len for i32[N]` has no resolved type until const
    // lowering specializes the impl, which then materializes its defaults.
    if impl_item
        .generics
        .as_ref()
        .is_some_and(|g| g.params.iter().any(|p| matches!(p, ast::GenericParam::Const { .. })))
    {
        return;
    }
    let mapping = trait_names(impl_item, trait_item);
    let impl_params = impl_type_params(impl_item);

    let mut copies = Vec::new();
    for member in &trait_item.items {
        let ast::TraitItemKind::Function(function) = member else {
            continue;
        };
        let Some(body) = &function.default_body else {
            continue;
        };
        // An impl method replaces the default of its name; among overloads,
        // the one with its parameter types after the receiver.
        let overloaded = trait_item
            .items
            .iter()
            .filter(|other| {
                matches!(other, ast::TraitItemKind::Function(f) if f.name.name == function.name.name)
            })
            .count()
            > 1;
        let arguments = |parameters: &[ast::Parameter]| -> Vec<Type> {
            parameters
                .iter()
                .filter(|parameter| parameter.name.name != "self")
                .map(|parameter| {
                    Type::from_ast(&substitute_ast_type(&parameter.param_type, &mapping))
                })
                .collect()
        };
        let declared = impl_item.items.iter().any(|existing| {
            matches!(existing, ast::ImplItemKind::Function(f) if f.name.name == function.name.name
                && (!overloaded || arguments(&f.parameters) == arguments(&function.parameters)))
        });
        if declared || !bounds_hold(function, &mapping, &impl_params, implemented) {
            continue;
        }
        let own = own_param_names(function, &mapping, &impl_params);
        copies.push(instantiate(
            sources,
            function,
            body,
            &impl_item.self_type,
            &mapping,
            &impl_params,
            &own,
        ));
    }
    impl_item.items.extend(copies.into_iter().map(|mut f| {
        if instance {
            f.attributes.push(crate::semantic::monomorph::monomorph_instance_attr());
        }
        ast::ImplItemKind::Function(Box::new(f))
    }));
}

/// Gives `impl_item` the default method of `trait_item` whose name is at `start`,
/// as `materialize_trait_defaults` did in the module that publishes the impl.
/// False if there is none.
pub(crate) fn copy_default(
    sources: &SourceMap,
    impl_item: &mut ast::ImplItem,
    trait_item: &ast::TraitItem,
    start: usize,
) -> bool {
    let function = trait_item.items.iter().find_map(|member| match member {
        ast::TraitItemKind::Function(function) if function.name.span.start == start => {
            Some(function)
        }
        _ => None,
    });
    let Some((function, body)) =
        function.and_then(|function| Some((function, function.default_body.as_ref()?)))
    else {
        return false;
    };
    let mapping = trait_names(impl_item, trait_item);
    let impl_params = impl_type_params(impl_item);
    let own = own_param_names(function, &mapping, &impl_params);
    let copy =
        instantiate(sources, function, body, &impl_item.self_type, &mapping, &impl_params, &own);
    impl_item.items.push(ast::ImplItemKind::Function(Box::new(copy)));
    true
}

/// What the names of `trait_item` mean in `impl_item`: `Self`, the trait's type
/// parameters and its associated types.
fn trait_names(impl_item: &ast::ImplItem, trait_item: &ast::TraitItem) -> HashMap<String, Type> {
    let mut mapping: HashMap<String, Type> = HashMap::default();
    mapping.insert("Self".to_string(), Type::from_ast(&impl_item.self_type));
    let params = trait_item.generics.as_ref().map(|generics| {
        generics
            .params
            .iter()
            .filter_map(|param| match param {
                ast::GenericParam::Type(type_param) => Some(type_param.name.name.clone()),
                ast::GenericParam::Lifetime(_) | ast::GenericParam::Const { .. } => None,
            })
            .collect::<Vec<_>>()
    });
    let args = impl_item.trait_ref.as_ref().and_then(|trait_ref| trait_ref.generics.as_ref());
    if let (Some(params), Some(args)) = (params, args)
        && params.len() == args.len()
    {
        for (param, arg) in params.into_iter().zip(args) {
            mapping.insert(param, Type::from_ast(arg));
        }
    }
    for member in &impl_item.items {
        if let ast::ImplItemKind::AssociatedType(assoc) = member {
            mapping.insert(assoc.name.name.clone(), Type::from_ast(&assoc.type_def));
        }
    }
    mapping
}

/// New names for the type parameters of `function` that mean something else in
/// the impl: they are its own, one of its parameters, or in a type that replaces
/// a name of the trait.
fn own_param_names(
    function: &ast::TraitFunction,
    mapping: &HashMap<String, Type>,
    impl_params: &[String],
) -> HashMap<String, String> {
    let own = type_param_names(function.generics.as_ref());
    let is_taken = |name: &String| {
        impl_params.contains(name)
            || mapping
                .iter()
                .any(|(from, to)| from == name || mentions_any(to, std::slice::from_ref(name)))
    };
    let mut names = HashMap::default();
    for param in own.iter().filter(|param| is_taken(param)) {
        let mut name = format!("{param}__own");
        while is_taken(&name) || own.contains(&name) {
            name.push('_');
        }
        names.insert(param.clone(), name);
    }
    names
}

/// The type parameters an impl declares, explicitly or implicitly.
fn impl_type_params(impl_item: &ast::ImplItem) -> Vec<String> {
    let mut params: Vec<String> = impl_item.implicit_type_params.clone();
    if let Some(generics) = &impl_item.generics {
        for param in &generics.params {
            if let ast::GenericParam::Type(type_param) = param {
                params.push(type_param.name.name.clone());
            }
        }
    }
    params
}

/// The single name a `where` predicate bounds when `mapping` binds it
/// (`Item` in `where Item: Numeric`), else None.
fn mapped_bounded_name<'a>(
    predicate: &'a ast::WherePredicate,
    mapping: &HashMap<String, Type>,
) -> Option<&'a str> {
    let ast::WherePredicate::Type { bounded_type, .. } = predicate else {
        return None;
    };
    let ast::TypeKind::Named(named) = bounded_type.kind.as_ref() else {
        return None;
    };
    let name = named.path.first()?.name.as_str();
    (named.path.len() == 1 && named.generics.is_none() && mapping.contains_key(name))
        .then_some(name)
}

/// True when the impl satisfies every `where` bound `function` places on the
/// trait's associated types and parameters.
fn bounds_hold(
    function: &ast::TraitFunction,
    mapping: &HashMap<String, Type>,
    impl_params: &[String],
    implemented: &[(String, Type, bool)],
) -> bool {
    let Some(clause) =
        function.generics.as_ref().and_then(|generics| generics.where_clause.as_ref())
    else {
        return true;
    };
    clause.predicates.iter().all(|predicate| {
        let Some(name) = mapped_bounded_name(predicate, mapping) else {
            return true;
        };
        let ast::WherePredicate::Type { bounds, .. } = predicate else {
            return true;
        };
        let bound_type = &mapping[name];
        if matches!(bound_type, Type::Named { path, generics }
            if path.len() == 1 && generics.is_empty() && impl_params.contains(&path[0]))
        {
            return true;
        }
        // `Wrapper<T>` over the impl's own `T` matches any impl of the bound
        // for `Wrapper`, and a generic impl (`impl<T> Gate for Wrapper<T>`)
        // covers every `Wrapper<...>`; concrete types must match exactly.
        let generic = mentions_any(bound_type, impl_params);
        bounds.iter().all(|bound| {
            let Some(trait_name) = bound.trait_ref.path.last() else {
                return true;
            };
            implemented.iter().any(|(implemented_trait, ty, open)| {
                *implemented_trait == trait_name.name
                    && (ty == bound_type || ((generic || *open) && same_head(ty, bound_type)))
            })
        })
    })
}

/// True when both are named types with the same path (`Vec<T>`, `Vec<U>`).
fn same_head(left: &Type, right: &Type) -> bool {
    matches!((left, right), (Type::Named { path: a, .. }, Type::Named { path: b, .. }) if a == b)
}

/// True when `ty` names one of `params` anywhere inside it.
fn mentions_any(ty: &Type, params: &[String]) -> bool {
    params.iter().any(|param| {
        let mut probe: HashMap<String, Type> = HashMap::default();
        probe.insert(param.clone(), Type::Unknown);
        ty.substitute(&probe) != *ty
    })
}

/// Returns the impl method that trait default `function` becomes under
/// `mapping`, with the names in `own` for its type parameters.
fn instantiate(
    sources: &SourceMap,
    function: &ast::TraitFunction,
    body: &ast::Block,
    self_type: &ast::Type,
    mapping: &HashMap<String, Type>,
    impl_params: &[String],
    own: &HashMap<String, String>,
) -> ast::ImplFunction {
    let mut mapping = mapping.clone();
    for (param, name) in own {
        mapping
            .insert(param.clone(), Type::Named { path: vec![name.clone()], generics: Vec::new() });
    }
    let mapping = &mapping;
    // Receivers still spell `Self` here, which classification expects.
    let method_kind = crate::parser::classify_impl_method(&function.parameters, self_type);
    let parameters = function
        .parameters
        .iter()
        .map(|param| ast::Parameter {
            param_type: substitute_ast_type(&param.param_type, mapping),
            ..param.clone()
        })
        .collect();
    let return_type = function.return_type.as_ref().map(|ty| substitute_ast_type(ty, mapping));
    let mut body = body.clone();
    // Each impl's copy means its own overloads, casts and lambdas.
    super::macro_expand::separate_copy(sources, &mut body);
    substitute_block_types(&mut body, mapping);
    // Bounds on the trait's names were settled when choosing this impl.
    // Where a name maps to one of the impl's own type parameters, the body
    // still relies on the bound (`sum` calls `add` on `T`), so it moves to
    // `body_bounds` over the substituted type (#179).
    let mut generics = function.generics.clone();
    // A bound's arguments can name the trait's types too: `F{Out(Item)}`
    // in `map` takes this impl's `Item` (#217).
    if let Some(generics) = generics.as_mut() {
        for param in &mut generics.params {
            if let ast::GenericParam::Type(param) = param {
                if let Some(name) = own.get(&param.name.name) {
                    param.name.name = name.clone();
                }
                for bound in &mut param.bounds {
                    substitute_trait_ref(&mut bound.trait_ref, mapping);
                }
            }
        }
    }
    let mut body_bounds = Vec::new();
    if let Some(clause) = generics.as_mut().and_then(|g| g.where_clause.as_mut()) {
        clause.predicates.retain_mut(|predicate| {
            let is_own = match mapped_bounded_name(predicate, mapping) {
                Some(name) => own.contains_key(name),
                None => return true,
            };
            if let ast::WherePredicate::Type { bounded_type, bounds } = predicate
                && is_own
            {
                *bounded_type = substitute_ast_type(bounded_type, mapping);
                bounds
                    .iter_mut()
                    .for_each(|bound| substitute_trait_ref(&mut bound.trait_ref, mapping));
                return true;
            }
            if let ast::WherePredicate::Type { bounded_type, bounds } = predicate {
                let substituted = substitute_ast_type(bounded_type, mapping);
                if matches!(Type::from_ast(&substituted), Type::Named { path, generics }
                    if path.len() == 1 && generics.is_empty()
                        && impl_params.contains(&path[0]))
                {
                    bounds
                        .iter_mut()
                        .for_each(|bound| substitute_trait_ref(&mut bound.trait_ref, mapping));
                    body_bounds.push(ast::WherePredicate::Type {
                        bounded_type: substituted,
                        bounds: bounds.clone(),
                    });
                }
            }
            false
        });
    }
    if let Some(g) = generics.as_mut()
        && g.where_clause.as_ref().is_some_and(|clause| clause.predicates.is_empty())
    {
        g.where_clause = None;
    }
    let generics = generics.filter(|g| !g.params.is_empty() || g.where_clause.is_some());
    ast::ImplFunction {
        name: function.name.clone(),
        generics,
        is_variadic: false,
        parameters,
        method_kind,
        visibility: ast::Visibility::Public,
        return_type,
        body,
        attributes: Vec::new(),
        body_bounds,
        span: function.span,
    }
}

fn substitute_trait_ref(trait_ref: &mut ast::TraitRef, mapping: &HashMap<String, Type>) {
    for arg in trait_ref.generics.iter_mut().flatten() {
        *arg = substitute_ast_type(arg, mapping);
    }
    for (_, value) in &mut trait_ref.assoc_bindings {
        *value = substitute_ast_type(value, mapping);
    }
}
