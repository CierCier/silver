use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use crate::lexer::Span;
use crate::parser::ast;
use crate::types::Type;
use crate::semantic::type_properties::{TypePropertiesContext, is_copy_with};

#[derive(Debug, Clone)]
pub struct TraitError {
    pub message: String,
    pub span: Span,
}

#[derive(Debug, Default)]
pub struct TraitRegistry {
    traits: HashMap<String, TraitDef>,
    local_types: HashMap<String, Span>,
    trait_names: HashSet<String>,
    /// Trait aliases from cached imports and the names of their traits.
    imported_aliases: HashMap<String, Vec<String>>,
}

#[derive(Debug, Clone)]
struct TraitDef {
    name: String,
    /// The overloads of each method name.
    methods: HashMap<String, Vec<TraitMethod>>,
    assoc_types: HashMap<String, TraitAssocType>,
    assoc_fn_values: HashMap<String, TraitAssocFnValue>,
    super_traits: Vec<String>,
    type_params: Vec<String>,
    type_param_bounds: HashMap<String, Vec<ast::TraitBound>>,
    /// `trait X = A + B;`: implemented through its traits, never directly.
    is_alias: bool,
    span: Span,
}

#[derive(Debug, Clone)]
struct TraitAssocFnValue {
    name: String,
    fn_type: Type,
    span: Span,
}

#[derive(Debug, Clone)]
struct TraitMethod {
    name: String,
    params: Vec<Type>,
    return_type: Option<Type>,
    has_default: bool,
}

#[derive(Debug, Clone)]
struct TraitAssocType {
    name: String,
    has_default: bool,
    span: Span,
}

impl TraitRegistry {
    pub fn collect(program: &ast::Program) -> (Self, Vec<TraitError>) {
        let mut registry = TraitRegistry::default();
        let mut errors = Vec::new();
        let mut trait_names = HashSet::default();

        for item in &program.items {
            match &item.kind {
                ast::ItemKind::Struct(struct_item) => {
                    registry
                        .local_types
                        .insert(struct_item.name.name.clone(), struct_item.name.span);
                }
                ast::ItemKind::Enum(enum_item) => {
                    registry
                        .local_types
                        .insert(enum_item.name.name.clone(), enum_item.name.span);
                }
                ast::ItemKind::Trait(trait_item) => {
                    trait_names.insert(trait_item.name.name.clone());
                }
                _ => {}
            }
        }

        registry.trait_names = trait_names;

        for item in &program.items {
            let ast::ItemKind::Trait(trait_item) = &item.kind else {
                continue;
            };

            if registry.traits.contains_key(&trait_item.name.name) {
                errors.push(TraitError {
                    message: format!("duplicate trait definition '{}'", trait_item.name.name),
                    span: trait_item.name.span,
                });
                continue;
            }

            let mut def = TraitDef {
                name: trait_item.name.name.clone(),
                methods: HashMap::default(),
                assoc_types: HashMap::default(),
                assoc_fn_values: HashMap::default(),
                super_traits: Vec::new(),
                type_params: Vec::new(),
                type_param_bounds: HashMap::default(),
                is_alias: trait_item.is_alias,
                span: trait_item.name.span,
            };

            if let Some(generics) = &trait_item.generics {
                for param in &generics.params {
                    if let ast::GenericParam::Type(type_param) = param {
                        def.type_params.push(type_param.name.name.clone());
                        if !type_param.bounds.is_empty() {
                            def.type_param_bounds
                                .insert(type_param.name.name.clone(), type_param.bounds.clone());
                        }
                    }
                }
            }

            for bound in &trait_item.super_traits {
                let super_name = trait_name_from_ref(&bound.trait_ref);
                if super_name.is_empty() {
                    errors.push(TraitError {
                        message: "invalid super trait reference".to_string(),
                        span: bound.trait_ref.span,
                    });
                    continue;
                }
                if bound.trait_ref.path.len() > 1 {
                    errors.push(TraitError {
                        message: format!(
                            "unknown super trait '{}'",
                            trait_path_key(&bound.trait_ref.path)
                        ),
                        span: bound.trait_ref.span,
                    });
                    continue;
                }
                if !registry.trait_names.contains(&super_name) && super_name != trait_item.name.name
                {
                    errors.push(TraitError {
                        message: format!("unknown super trait '{}'", super_name),
                        span: bound.trait_ref.span,
                    });
                }
                def.super_traits.push(super_name);
            }

            if let Some(generics) = &trait_item.generics {
                validate_generic_bounds(
                    &registry.trait_names,
                    &generics.params,
                    generics.where_clause.as_ref(),
                    &mut errors,
                );
            }

            for trait_member in &trait_item.items {
                match trait_member {
                    ast::TraitItemKind::Function(func) => {
                        let name = func.name.name.clone();
                        let params: Vec<Type> = func
                            .parameters
                            .iter()
                            .map(|param| Type::from_ast(&param.param_type))
                            .collect();
                        let overloads = def.methods.entry(name.clone()).or_default();
                        if overloads.iter().any(|method| method.params == params) {
                            errors.push(TraitError {
                                message: format!(
                                    "duplicate trait method '{}' in trait '{}'",
                                    name, trait_item.name.name
                                ),
                                span: func.name.span,
                            });
                            continue;
                        }
                        let return_type = func.return_type.as_ref().map(Type::from_ast);
                        overloads.push(TraitMethod {
                            name,
                            params,
                            return_type,
                            has_default: func.default_body.is_some(),
                        });
                    }
                    ast::TraitItemKind::AssociatedType(assoc) => {
                        let name = assoc.name.name.clone();
                        if def.assoc_types.contains_key(&name) {
                            errors.push(TraitError {
                                message: format!(
                                    "duplicate associated type '{}' in trait '{}'",
                                    name, trait_item.name.name
                                ),
                                span: assoc.name.span,
                            });
                            continue;
                        }
                        def.assoc_types.insert(
                            name.clone(),
                            TraitAssocType {
                                name,
                                has_default: assoc.default.is_some(),
                                span: assoc.name.span,
                            },
                        );

                        for bound in &assoc.bounds {
                            validate_bound_trait(&registry.trait_names, bound, &mut errors);
                        }
                    }
                    ast::TraitItemKind::AssociatedFunctionValue(fv) => {
                        let name = fv.name.name.clone();
                        if def.assoc_fn_values.contains_key(&name) {
                            errors.push(TraitError {
                                message: format!(
                                    "duplicate associated function value '{}' in trait '{}'",
                                    name, trait_item.name.name
                                ),
                                span: fv.name.span,
                            });
                            continue;
                        }
                        let fn_type = Type::Function {
                            params: fv.fn_type.parameters.iter().map(Type::from_ast).collect(),
                            return_type: Box::new(Type::from_ast(&fv.fn_type.return_type)),
                        };
                        def.assoc_fn_values.insert(
                            name.clone(),
                            TraitAssocFnValue {
                                name,
                                fn_type,
                                span: fv.span,
                            },
                        );
                    }
                }
            }

            registry.traits.insert(def.name.clone(), def);
        }

        registry.report_supertrait_cycles(program, &mut errors);
        (registry, errors)
    }

    /// A trait that reaches itself through its supertraits has no base to
    /// stand on; report each such trait once, naming the path back.
    fn report_supertrait_cycles(&self, program: &ast::Program, errors: &mut Vec<TraitError>) {
        fn path_back(
            registry: &TraitRegistry,
            start: &str,
            current: &str,
            path: &mut Vec<String>,
            seen: &mut HashSet<String>,
        ) -> bool {
            let Some(def) = registry.traits.get(current) else {
                return false;
            };
            for next in &def.super_traits {
                path.push(next.clone());
                if next == start {
                    return true;
                }
                if seen.insert(next.clone()) && path_back(registry, start, next, path, seen) {
                    return true;
                }
                path.pop();
            }
            false
        }
        for item in &program.items {
            let ast::ItemKind::Trait(trait_item) = &item.kind else {
                continue;
            };
            let name = &trait_item.name.name;
            let mut path = vec![name.clone()];
            if path_back(self, name, name, &mut path, &mut HashSet::default()) {
                errors.push(TraitError {
                    message: format!(
                        "trait `{}` is its own supertrait: {}",
                        name,
                        path.join(" -> ")
                    ),
                    span: trait_item.name.span,
                });
            }
        }
    }

    pub fn validate_impls(
        &self,
        program: &ast::Program,
        imported_modules: &[crate::module_artifact::ModuleArtifact],
    ) -> Vec<TraitError> {
        let mut errors = Vec::new();
        let mut copy = CopyCheck::new(program, imported_modules);
        let mut impl_keys = HashMap::default();

        for item in &program.items {
            let ast::ItemKind::Impl(impl_item) = &item.kind else {
                continue;
            };

            let Some(trait_ref) = &impl_item.trait_ref else {
                continue;
            };

            let trait_key = trait_path_key(&trait_ref.path);
            let trait_name = trait_name_from_ref(trait_ref);
            if trait_ref.path.len() > 1 {
                errors.push(TraitError {
                    message: format!("unknown trait '{}'", trait_key),
                    span: trait_ref.span,
                });
                continue;
            }
            let trait_def = match self.traits.get(&trait_name) {
                Some(def) => def,
                None => {
                    if self.imported_aliases.contains_key(&trait_name) {
                        errors.push(alias_impl_error(&trait_name, trait_ref.span));
                    } else if !self.trait_names.contains(&trait_name) {
                        errors.push(TraitError {
                            message: format!("unknown trait '{}'", trait_key),
                            span: trait_ref.span,
                        });
                    }
                    continue;
                }
            };
            if trait_def.is_alias {
                errors.push(alias_impl_error(&trait_def.name, trait_ref.span));
                continue;
            }

            let self_key = type_key(&Type::from_ast(&impl_item.self_type));
            let args = trait_ref
                .generics
                .as_deref()
                .unwrap_or_default()
                .iter()
                .map(|arg| type_key(&Type::from_ast(arg)))
                .collect::<Vec<_>>();
            let impl_key = if args.is_empty() {
                format!("{} for {}", trait_key, self_key)
            } else {
                format!("{}<{}> for {}", trait_key, args.join(","), self_key)
            };
            if impl_keys.contains_key(&impl_key) {
                errors.push(TraitError {
                    message: format!("conflicting impl for '{}'", impl_key),
                    span: trait_ref.span,
                });
            } else {
                impl_keys.insert(impl_key.clone(), trait_ref.span);
            }

            if is_foreign_trait(trait_ref) && !self.is_local_type(&impl_item.self_type) {
                errors.push(TraitError {
                    message: format!("orphan rule violation for '{}'", impl_key),
                    span: trait_ref.span,
                });
            }

            let mut impl_generics = impl_generic_names(&impl_item.generics);
            impl_generics.extend(impl_item.implicit_type_params.iter().cloned());
            validate_impl_bounds(
                &self.trait_names,
                &impl_item.generics,
                &impl_generics,
                self,
                program,
                &mut copy,
                &mut errors,
            );

            let mut subst = HashMap::default();
            let expected_params = trait_def.type_params.len();
            let provided_params = trait_ref.generics.as_ref().map(|g| g.len()).unwrap_or(0);
            if expected_params != provided_params {
                errors.push(TraitError {
                    message: format!(
                        "trait '{}' expects {} type parameters, found {}",
                        trait_def.name, expected_params, provided_params
                    ),
                    span: trait_ref.span,
                });
            } else if let Some(generics) = &trait_ref.generics {
                for (name, ty) in trait_def.type_params.iter().zip(generics.iter()) {
                    subst.insert(name.clone(), Type::from_ast(ty));
                }
            }
            // `Self` is the implicit first trait type parameter; bind it to
            // the impl's self type so trait signatures using `Self` unify.
            subst.insert("Self".to_string(), Type::from_ast(&impl_item.self_type));

            for (param_name, bounds) in &trait_def.type_param_bounds {
                let Some(arg_type) = subst.get(param_name) else {
                    continue;
                };
                let concrete = !contains_impl_generic(arg_type, &impl_generics);
                for bound in bounds {
                    if bound.is_optional {
                        continue;
                    }
                    validate_bound_trait(&self.trait_names, bound, &mut errors);
                    if !concrete {
                        continue;
                    }
                    let trait_name = trait_name_from_ref(&bound.trait_ref);
                    // A callable bound is checked by the type checker, which
                    // knows each lambda's generated type and call mode.
                    if trait_name == BUILTIN_CALLABLE {
                        continue;
                    }
                    if trait_name == BUILTIN_COPY && bound.trait_ref.generics.is_none() {
                        if !copy.holds(arg_type) {
                            errors.push(TraitError {
                                message: crate::diagnostics::messages::bound_requires_copy(
                                    &type_key(arg_type),
                                ),
                                span: bound.trait_ref.span,
                            });
                        }
                        continue;
                    }
                    if trait_name.is_empty() || bound.trait_ref.path.len() > 1 {
                        continue;
                    }
                    if !self.has_impl(&trait_name, arg_type, program, &mut copy, &mut Vec::new()) {
                        errors.push(TraitError {
                            message: crate::diagnostics::messages::unmet_bound(arg_type, &trait_name, "", ""),
                            span: bound.trait_ref.span,
                        });
                    }
                }
            }

            let mut subst = HashMap::default();
            let expected_params = trait_def.type_params.len();
            let provided_params = trait_ref.generics.as_ref().map(|g| g.len()).unwrap_or(0);
            if expected_params != provided_params {
                errors.push(TraitError {
                    message: format!(
                        "trait '{}' expects {} type parameters, found {}",
                        trait_def.name, expected_params, provided_params
                    ),
                    span: trait_ref.span,
                });
            } else if let Some(generics) = &trait_ref.generics {
                for (name, ty) in trait_def.type_params.iter().zip(generics.iter()) {
                    subst.insert(name.clone(), Type::from_ast(ty));
                }
            }
            // `Self` is the implicit first trait type parameter; bind it to
            // the impl's self type so trait signatures using `Self` unify.
            subst.insert("Self".to_string(), Type::from_ast(&impl_item.self_type));

            let mut impl_methods: HashMap<String, Vec<ast::ImplFunction>> = HashMap::default();
            let mut impl_assoc: HashMap<String, ast::ImplAssociatedType> = HashMap::default();

            for impl_item in &impl_item.items {
                match impl_item {
                    ast::ImplItemKind::Function(func) => {
                        impl_methods
                            .entry(func.name.name.clone())
                            .or_default()
                            .push((**func).clone());
                    }
                    ast::ImplItemKind::AssociatedType(assoc) => {
                        impl_assoc.insert(assoc.name.name.clone(), assoc.clone());
                    }
                    ast::ImplItemKind::Cast(_) => {}
                }
            }

            // Insert associated types into subst so method signatures can
            // reference them (e.g. fn next(&self) -> Optional<Item>)
            for (name, assoc) in &impl_assoc {
                subst.insert(name.clone(), Type::from_ast(&assoc.type_def));
            }

            let mut impl_subst = HashMap::default();

            for method in trait_def.methods.values().flatten() {
                if method.has_default {
                    continue;
                }
                // The overload whose parameters match, else one to report on.
                let overload = impl_methods.get(&method.name).and_then(|overloads| {
                    overloads
                        .iter()
                        .find(|function| {
                            let mut trial = impl_subst.clone();
                            function.parameters.len() == method.params.len()
                                && method.params.iter().zip(&function.parameters).all(
                                    |(expected, found)| {
                                        let found = Type::from_ast(&found.param_type);
                                        unify_type(
                                            expected,
                                            &found,
                                            &subst,
                                            &impl_generics,
                                            &mut trial,
                                        )
                                    },
                                )
                        })
                        .or_else(|| overloads.first())
                });
                let Some(impl_method) = overload else {
                    errors.push(TraitError {
                        message: format!(
                            "missing method '{}' for trait '{}'",
                            method.name, trait_def.name
                        ),
                        span: trait_def.span,
                    });
                    continue;
                };

                let params = impl_method
                    .parameters
                    .iter()
                    .map(|param| Type::from_ast(&param.param_type))
                    .collect::<Vec<_>>();
                if params.len() != method.params.len() {
                    errors.push(TraitError {
                        message: format!("method '{}' parameter count mismatch", method.name),
                        span: impl_method.span,
                    });
                    continue;
                }
                for (idx, (expected, found)) in method.params.iter().zip(params.iter()).enumerate()
                {
                    if !unify_type(expected, found, &subst, &impl_generics, &mut impl_subst) {
                        errors.push(TraitError {
                            message: format!(
                                "method '{}' parameter {} type mismatch",
                                method.name, idx
                            ),
                            span: impl_method.span,
                        });
                        break;
                    }
                }

                let return_type = impl_method.return_type.as_ref().map(Type::from_ast);
                let matches = match (&method.return_type, &return_type) {
                    (Some(expected), Some(found)) => {
                        unify_type(expected, found, &subst, &impl_generics, &mut impl_subst)
                    }
                    (None, None) => true,
                    _ => false,
                };
                if !matches {
                    errors.push(TraitError {
                        message: format!("method '{}' return type mismatch", method.name),
                        span: impl_method.span,
                    });
                }
            }

            for assoc in trait_def.assoc_types.values() {
                if assoc.has_default {
                    continue;
                }
                if !impl_assoc.contains_key(&assoc.name) {
                    errors.push(TraitError {
                        message: format!(
                            "missing associated type '{}' for trait '{}'",
                            assoc.name, trait_def.name
                        ),
                        span: assoc.span,
                    });
                }
            }

            for fv in trait_def.assoc_fn_values.values() {
                let Some(impl_method) = impl_methods.get(&fv.name).and_then(|f| f.first()) else {
                    errors.push(TraitError {
                        message: format!(
                            "missing associated function value '{}' for trait '{}'",
                            fv.name, trait_def.name
                        ),
                        span: fv.span,
                    });
                    continue;
                };

                if impl_method.method_kind != ast::MethodKind::Static {
                    errors.push(TraitError {
                        message: format!(
                            "associated function value '{}' must be a static function (no self parameter)",
                            fv.name
                        ),
                        span: impl_method.span,
                    });
                    continue;
                }

                let params: Vec<Type> = impl_method
                    .parameters
                    .iter()
                    .map(|p| Type::from_ast(&p.param_type))
                    .collect();
                let expected_fn = &fv.fn_type;
                let Type::Function {
                    params: expected_params,
                    return_type: expected_ret,
                } = expected_fn
                else {
                    continue;
                };

                if params.len() != expected_params.len() {
                    errors.push(TraitError {
                        message: format!(
                            "associated function value '{}' parameter count mismatch: expected {}, found {}",
                            fv.name, expected_params.len(), params.len()
                        ),
                        span: impl_method.span,
                    });
                    continue;
                }

                for (idx, (expected, found)) in
                    expected_params.iter().zip(params.iter()).enumerate()
                {
                    if !unify_type(expected, found, &subst, &impl_generics, &mut impl_subst) {
                        errors.push(TraitError {
                            message: format!(
                                "associated function value '{}' parameter {} type mismatch",
                                fv.name, idx
                            ),
                            span: impl_method.span,
                        });
                        break;
                    }
                }

                let return_type = impl_method.return_type.as_ref().map(Type::from_ast);
                let matches = match (expected_ret.as_ref(), &return_type) {
                    (expected, Some(found)) => {
                        unify_type(expected, found, &subst, &impl_generics, &mut impl_subst)
                    }
                    (Type::Unit, None) => true,
                    _ => false,
                };
                if !matches {
                    errors.push(TraitError {
                        message: format!(
                            "associated function value '{}' return type mismatch",
                            fv.name
                        ),
                        span: impl_method.span,
                    });
                }
            }
        }

        errors
    }
}

fn type_key(ty: &Type) -> String {
    ty.canonical_key()
}

fn trait_name_from_ref(trait_ref: &ast::TraitRef) -> String {
    trait_ref
        .path
        .last()
        .map(|id| id.name.clone())
        .unwrap_or_default()
}

/// The bound satisfied exactly by implicitly copied types. It has no
/// declaration; it is decided from the type's ownership.
pub const BUILTIN_COPY: &str = "Copy";

/// The bound a function type written as a bound stands for: `F{Out(Item)}`
/// holds for function values and non-consuming lambdas with that signature
/// (#217). The name cannot be written in source.
pub const BUILTIN_CALLABLE: &str = "callable()";

/// The function type of a callable bound, when `bound` is one.
pub fn callable_bound_signature(trait_ref: &ast::TraitRef) -> Option<&ast::Type> {
    if trait_ref.path.len() != 1 || trait_ref.path[0].name != BUILTIN_CALLABLE {
        return None;
    }
    trait_ref.generics.as_ref()?.first()
}

/// The copy rule, built on first use.
struct CopyCheck<'a> {
    program: &'a ast::Program,
    imported_modules: &'a [crate::module_artifact::ModuleArtifact],
    context: Option<TypePropertiesContext>,
}

impl<'a> CopyCheck<'a> {
    fn new(
        program: &'a ast::Program,
        imported_modules: &'a [crate::module_artifact::ModuleArtifact],
    ) -> Self {
        Self {
            program,
            imported_modules,
            context: None,
        }
    }

    fn holds(&mut self, ty: &Type) -> bool {
        let (program, imported_modules) = (self.program, self.imported_modules);
        let context = self
            .context
            .get_or_insert_with(|| copy_rules(program, imported_modules));
        is_copy_with(&ty.to_ast(), context)
    }
}

/// The implicit-copy rule over `program` and the precompiled modules it
/// imports: `Drop` impls own resources, and structs and enums are Copy only
/// when every field or payload is.
fn copy_rules(
    program: &ast::Program,
    imported_modules: &[crate::module_artifact::ModuleArtifact],
) -> TypePropertiesContext {
    let mut context = TypePropertiesContext::new();
    context.insert_module_exports(imported_modules);
    let parameters = |generics: &Option<ast::Generics>| -> Vec<String> {
        generics
            .iter()
            .flat_map(|generics| &generics.params)
            .filter_map(|param| match param {
                ast::GenericParam::Type(param) => Some(param.name.name.clone()),
                ast::GenericParam::Lifetime(_) | ast::GenericParam::Const { .. } => None,
            })
            .collect()
    };
    for item in &program.items {
        match &item.kind {
            ast::ItemKind::Struct(strct) => context.insert_generic_struct(
                strct.name.name.clone(),
                parameters(&strct.generics),
                strct.fields.iter().map(|field| field.field_type.clone()).collect(),
            ),
            ast::ItemKind::Enum(enumeration) => context.insert_generic_struct(
                enumeration.name.name.clone(),
                parameters(&enumeration.generics),
                enumeration
                    .variants
                    .iter()
                    .flat_map(|variant| match &variant.data {
                        ast::EnumVariantData::Unit => Vec::new(),
                        ast::EnumVariantData::Tuple(types) => types.clone(),
                        ast::EnumVariantData::Struct(fields) => {
                            fields.iter().map(|field| field.field_type.clone()).collect()
                        }
                    })
                    .collect(),
            ),
            ast::ItemKind::Impl(implementation)
                if implementation
                    .trait_ref
                    .as_ref()
                    .is_some_and(|trait_ref| trait_name_from_ref(trait_ref) == "Drop") =>
            {
                let owner = type_key(&Type::from_ast(&implementation.self_type));
                let base = owner.split('<').next().unwrap_or_default().to_string();
                context.drop_bases.insert(base);
            }
            _ => {}
        }
    }
    context
}

fn validate_bound_trait(
    trait_names: &HashSet<String>,
    bound: &ast::TraitBound,
    errors: &mut Vec<TraitError>,
) {
    let name = trait_name_from_ref(&bound.trait_ref);
    if name.is_empty() {
        errors.push(TraitError {
            message: "invalid trait bound".to_string(),
            span: bound.trait_ref.span,
        });
        return;
    }
    if bound.trait_ref.path.len() > 1 {
        errors.push(TraitError {
            message: format!("unknown trait '{}'", trait_path_key(&bound.trait_ref.path)),
            span: bound.trait_ref.span,
        });
        return;
    }
    if !trait_names.contains(&name) && name != BUILTIN_COPY && name != BUILTIN_CALLABLE {
        errors.push(TraitError {
            message: format!("unknown trait '{}'", trait_path_key(&bound.trait_ref.path)),
            span: bound.trait_ref.span,
        });
    }
}

fn validate_generic_bounds(
    trait_names: &HashSet<String>,
    params: &[ast::GenericParam],
    where_clause: Option<&ast::WhereClause>,
    errors: &mut Vec<TraitError>,
) {
    for param in params {
        if let ast::GenericParam::Type(type_param) = param {
            for bound in &type_param.bounds {
                validate_bound_trait(trait_names, bound, errors);
            }
        }
    }

    if let Some(where_clause) = where_clause {
        for predicate in &where_clause.predicates {
            if let ast::WherePredicate::Type { bounds, .. } = predicate {
                for bound in bounds {
                    validate_bound_trait(trait_names, bound, errors);
                }
            }
        }
    }
}

fn validate_impl_bounds(
    trait_names: &HashSet<String>,
    generics: &Option<ast::Generics>,
    impl_generics: &HashSet<String>,
    registry: &TraitRegistry,
    program: &ast::Program,
    copy: &mut CopyCheck,
    errors: &mut Vec<TraitError>,
) {
    let Some(generics) = generics else {
        return;
    };

    for param in &generics.params {
        if let ast::GenericParam::Type(type_param) = param {
            for bound in &type_param.bounds {
                validate_bound_trait(trait_names, bound, errors);
            }
        }
    }

    if let Some(where_clause) = &generics.where_clause {
        for predicate in &where_clause.predicates {
            let ast::WherePredicate::Type {
                bounded_type,
                bounds,
            } = predicate
            else {
                continue;
            };
            let bounded = Type::from_ast(bounded_type);
            let concrete = !contains_impl_generic(&bounded, impl_generics);
            for bound in bounds {
                validate_bound_trait(trait_names, bound, errors);
                if concrete {
                    let trait_name = trait_name_from_ref(&bound.trait_ref);
                    if !trait_name.is_empty()
                        && !registry.has_impl(&trait_name, &bounded, program, copy, &mut Vec::new())
                    {
                        errors.push(TraitError {
                            message: crate::diagnostics::messages::unmet_bound(&bounded, &trait_name, "", ""),
                            span: bound.trait_ref.span,
                        });
                    }
                }
            }
        }
    }
}

fn impl_generic_names(generics: &Option<ast::Generics>) -> HashSet<String> {
    let mut names = HashSet::default();
    let Some(generics) = generics else {
        return names;
    };
    for param in &generics.params {
        if let ast::GenericParam::Type(type_param) = param {
            names.insert(type_param.name.name.clone());
        }
    }
    names
}

fn substitute_type(ty: &Type, subst: &HashMap<String, Type>) -> Type {
    ty.substitute(subst)
}

fn unify_type(
    expected: &Type,
    found: &Type,
    subst: &HashMap<String, Type>,
    impl_generics: &HashSet<String>,
    impl_subst: &mut HashMap<String, Type>,
) -> bool {
    let expected = substitute_type(expected, subst);

    if let Type::Named { path, generics } = found
        && path.len() == 1
        && impl_generics.contains(&path[0])
    {
        if !generics.is_empty() {
            return false;
        }
        let name = path[0].clone();
        if let Some(existing) = impl_subst.get(&name) {
            return existing == &expected;
        }
        impl_subst.insert(name, expected.clone());
        return true;
    }

    if let (Type::Reference { inner: exp_inner, .. }, _) = (&expected, found) {
        if unify_type(exp_inner, found, subst, impl_generics, impl_subst) {
            return true;
        }
    }
    if let (_, Type::Reference { inner: found_inner, .. }) = (&expected, found) {
        if unify_type(&expected, found_inner, subst, impl_generics, impl_subst) {
            return true;
        }
    }
    if let (Type::Pointer { inner: exp_inner, .. }, _) = (&expected, found) {
        if unify_type(exp_inner, found, subst, impl_generics, impl_subst) {
            return true;
        }
    }
    if let (_, Type::Pointer { inner: found_inner, .. }) = (&expected, found) {
        if unify_type(&expected, found_inner, subst, impl_generics, impl_subst) {
            return true;
        }
    }

    match (&expected, found) {
        (Type::Unknown, _) => true,
        (Type::Array { element, size }, Type::Array { element: other, size: len }) => {
            size == len && unify_type(element, other, subst, impl_generics, impl_subst)
        }
        (Type::Primitive(_), _) | (Type::Unit, _) => &expected == found,
        (
            Type::Named { path, generics },
            Type::Named {
                path: found_path,
                generics: found_generics,
            },
        ) => {
            if path != found_path || generics.len() != found_generics.len() {
                return false;
            }
            for (exp, got) in generics.iter().zip(found_generics.iter()) {
                if !unify_type(exp, got, subst, impl_generics, impl_subst) {
                    return false;
                }
            }
            true
        }
        (
            Type::Reference { is_mutable, inner },
            Type::Reference {
                is_mutable: found_mut,
                inner: found_inner,
            },
        ) => {
            is_mutable == found_mut
                && unify_type(inner, found_inner, subst, impl_generics, impl_subst)
        }
        (
            Type::Pointer {
                is_mutable,
                is_volatile,
                inner,
            },
            Type::Pointer {
                is_mutable: found_mut,
                is_volatile: found_volatile,
                inner: found_inner,
            },
        ) => {
            is_mutable == found_mut
                && is_volatile == found_volatile
                && unify_type(inner, found_inner, subst, impl_generics, impl_subst)
        }
        (
            Type::Slice { element },
            Type::Slice {
                element: found_elem,
            },
        ) => unify_type(element, found_elem, subst, impl_generics, impl_subst),
        (Type::Optional { inner }, Type::Optional { inner: found_inner }) => {
            unify_type(inner, found_inner, subst, impl_generics, impl_subst)
        }
        (Type::Tuple(items), Type::Tuple(found_items)) => {
            if items.len() != found_items.len() {
                return false;
            }
            for (exp, got) in items.iter().zip(found_items.iter()) {
                if !unify_type(exp, got, subst, impl_generics, impl_subst) {
                    return false;
                }
            }
            true
        }
        (
            Type::Function {
                params,
                return_type,
            },
            Type::Function {
                params: found_params,
                return_type: found_return,
            },
        ) => {
            if params.len() != found_params.len() {
                return false;
            }
            for (exp, got) in params.iter().zip(found_params.iter()) {
                if !unify_type(exp, got, subst, impl_generics, impl_subst) {
                    return false;
                }
            }
            unify_type(return_type, found_return, subst, impl_generics, impl_subst)
        }
        _ => false,
    }
}

fn contains_impl_generic(ty: &Type, impl_generics: &HashSet<String>) -> bool {
    match ty {
        Type::Named { path, generics } => {
            if path.len() == 1 && impl_generics.contains(&path[0]) {
                return true;
            }
            generics
                .iter()
                .any(|inner| contains_impl_generic(inner, impl_generics))
        }
        Type::Reference { inner, .. }
        | Type::Pointer { inner, .. }
        | Type::Slice { element: inner, .. }
        | Type::Array { element: inner, .. }
        | Type::Optional { inner }
        | Type::Task(inner) => contains_impl_generic(inner, impl_generics),
        Type::Tuple(items) => items
            .iter()
            .any(|inner| contains_impl_generic(inner, impl_generics)),
        Type::Function {
            params,
            return_type,
        } => {
            params
                .iter()
                .any(|inner| contains_impl_generic(inner, impl_generics))
                || contains_impl_generic(return_type, impl_generics)
        }
        Type::Primitive(_) | Type::Unit | Type::Never | Type::Unknown => false,
    }
}

impl TraitRegistry {
    /// Whether `ty` meets `trait_name`: `Copy` by the structural copy rule,
    /// an alias through each of its traits, anything else by an impl.
    /// `visiting` ends alias cycles, which `collect` reports as errors.
    fn has_impl(
        &self,
        trait_name: &str,
        ty: &Type,
        program: &ast::Program,
        copy: &mut CopyCheck,
        visiting: &mut Vec<String>,
    ) -> bool {
        if trait_name == BUILTIN_COPY {
            return copy.holds(ty);
        }
        if let Some(def) = self.traits.get(trait_name)
            && def.is_alias
        {
            return self.alias_holds(trait_name, &def.super_traits, ty, program, copy, visiting);
        }
        if let Some(supers) = self.imported_aliases.get(trait_name) {
            return self.alias_holds(trait_name, supers, ty, program, copy, visiting);
        }
        let self_key = type_key(ty);
        for item in &program.items {
            let ast::ItemKind::Impl(impl_item) = &item.kind else {
                continue;
            };
            let Some(trait_ref) = &impl_item.trait_ref else {
                continue;
            };
            let name = trait_name_from_ref(trait_ref);
            if name != trait_name {
                continue;
            }
            let impl_key = type_key(&Type::from_ast(&impl_item.self_type));
            if impl_key == self_key {
                return true;
            }
        }
        false
    }

    /// Whether `ty` meets each trait of alias `alias`.
    fn alias_holds(
        &self,
        alias: &str,
        supers: &[String],
        ty: &Type,
        program: &ast::Program,
        copy: &mut CopyCheck,
        visiting: &mut Vec<String>,
    ) -> bool {
        if visiting.iter().any(|name| name == alias) {
            return false;
        }
        visiting.push(alias.to_string());
        let holds = supers
            .iter()
            .all(|name| self.has_impl(name, ty, program, copy, visiting));
        visiting.pop();
        holds
    }

    fn is_local_type(&self, ty: &ast::Type) -> bool {
        match ty.kind.as_ref() {
            ast::TypeKind::Named(named) => {
                if let Some(first) = named.path.first() {
                    self.local_types.contains_key(&first.name)
                } else {
                    false
                }
            }
            _ => false,
        }
    }
}

fn is_foreign_trait(trait_ref: &ast::TraitRef) -> bool {
    trait_ref.path.len() > 1
}

fn alias_impl_error(alias: &str, span: Span) -> TraitError {
    TraitError {
        message: format!(
            "`{alias}` is a trait alias and cannot be implemented directly; a type implements it by implementing each of its traits"
        ),
        span,
    }
}

fn trait_path_key(path: &[ast::Identifier]) -> String {
    let mut key = String::new();
    for (idx, part) in path.iter().enumerate() {
        if idx > 0 {
            key.push_str("::");
        }
        key.push_str(&part.name);
    }
    key
}

pub fn validate_traits(program: &ast::Program) -> Vec<TraitError> {
    let (registry, mut errors) = TraitRegistry::collect(program);
    errors.extend(registry.validate_impls(program, &[]));
    sort_trait_errors(&mut errors);
    errors
}

pub fn validate_traits_with_imports(
    program: &ast::Program,
    imported_traits: &HashSet<String>,
    imported_modules: &[crate::module_artifact::ModuleArtifact],
) -> Vec<TraitError> {
    let (mut registry, mut errors) = TraitRegistry::collect(program);
    registry.trait_names.extend(imported_traits.iter().cloned());
    for export in imported_modules.iter().flat_map(|module| &module.exports) {
        if export.is_trait() && export.is_alias {
            let supers = export.super_traits.iter().map(|edge| edge.name.clone()).collect();
            registry.imported_aliases.insert(export.name.clone(), supers);
        }
    }
    errors.extend(registry.validate_impls(program, imported_modules));
    sort_trait_errors(&mut errors);
    errors
}

// STD-001 (plan S2-2a): missing-method/assoc-type errors are discovered by
// iterating FxHashMap (`methods.values()` etc.), whose order is arbitrary.
// Sort by (file, start, end, message) so the output is deterministic.
fn sort_trait_errors(errors: &mut Vec<TraitError>) {
    errors.sort_by(|a, b| {
        (a.span.file, a.span.start, a.span.end, &a.message).cmp(&(
            b.span.file,
            b.span.start,
            b.span.end,
            &b.message,
        ))
    });
}

#[cfg(test)]
mod tests {
    use crate::lexer;
    use crate::parser::Parser;

    fn trait_errors(source: &str) -> Vec<String> {
        let tokens = lexer::lex(source).expect("probe should lex");
        let (program, errors) = Parser::new(tokens).parse_program();
        assert!(errors.is_empty(), "probe should parse: {errors:?}");
        super::validate_traits(&program).into_iter().map(|error| error.message).collect()
    }

    /// Aliases that name each other are reported, and checking an impl
    /// against them ends instead of recursing.
    #[test]
    fn a_supertrait_cycle_is_an_error() {
        let errors = trait_errors(
            "trait A = B;\ntrait B = A;\ntrait Needs = A {}\nstruct S {}\nimpl Needs for S {}\n",
        );
        assert!(
            errors.iter().any(|e| e == "trait `A` is its own supertrait: A -> B -> A"),
            "{errors:?}"
        );
    }

    /// `Copy` reached through an alias is decided by the copy rule, as a
    /// direct `Copy` bound is.
    #[test]
    fn copy_through_an_alias_uses_the_copy_rule() {
        let base = "trait Copy {}\ntrait Copies = Copy;\ntrait Uses<T{Copies}> {}\nstruct S { i64 x; }\n";
        assert_eq!(trait_errors(&format!("{base}impl Uses<i64> for S {{}}\n")), Vec::<String>::new());
        let errors = trait_errors(&format!("{base}impl Uses<String> for S {{}}\n"));
        assert!(errors.iter().any(|e| e.contains("Copies")), "{errors:?}");
    }

    /// A trait parameter bounded by `Copy` takes only implicitly copied types.
    #[test]
    fn a_copy_bound_on_a_trait_parameter_rejects_owners() {
        let prelude = "trait Drop { void drop(*self); }\n\
            trait Needs<T{Copy}> { }\n\
            struct Text { i64 len; }\n\
            impl Drop for Text { void drop(*self) {} }\n\
            struct Holder { Text text; }\n\
            struct Plain { i64 n; }\n\
            struct Sink { i64 n; }\n";
        for owner in ["Text", "Holder"] {
            let errors = trait_errors(&format!("{prelude}impl Needs<{owner}> for Sink {{ }}\n"));
            let rejected = crate::diagnostics::messages::bound_requires_copy(&owner);
            assert!(errors.iter().any(|message| message == &rejected), "{owner}: {errors:?}");
        }
        let errors = trait_errors(&format!("{prelude}impl Needs<Plain> for Sink {{ }}\n"));
        assert!(errors.is_empty(), "{errors:?}");
    }

    /// A precompiled module's owning type fails the bound too, and a slice of
    /// it is a view that passes.
    #[test]
    fn a_copy_bound_sees_owners_from_precompiled_modules() {
        let dir = std::env::temp_dir().join(format!("agc-copy-import-{}", std::process::id()));
        std::fs::create_dir_all(&dir).expect("create temp dir");
        let path = dir.join("text.ag");
        std::fs::write(
            &path,
            "trait Drop { void drop(*self); }\n\
             struct Text { u8* bytes; }\n\
             impl Drop for Text { void drop(*self) {} }\n",
        )
        .expect("write module");
        let module = crate::module_artifact::ModuleArtifact::from_source(&path).expect("module");
        std::fs::remove_dir_all(&dir).ok();
        let check = |target: &str| {
            let source = format!(
                "trait Needs<T{{Copy}}> {{ }}\nstruct Sink {{ i64 n; }}\nimpl Needs<{target}> for Sink {{ }}\n"
            );
            let tokens = lexer::lex(&source).expect("probe should lex");
            let (program, errors) = Parser::new(tokens).parse_program();
            assert!(errors.is_empty(), "probe should parse: {errors:?}");
            super::validate_traits_with_imports(&program, &Default::default(), &[module.clone()])
                .into_iter()
                .map(|error| error.message)
                .collect::<Vec<_>>()
        };
        let rejected = crate::diagnostics::messages::bound_requires_copy(&"Text");
        assert!(check("Text").contains(&rejected), "{:?}", check("Text"));
        assert!(check("Slice<Text>").is_empty(), "{:?}", check("Slice<Text>"));
    }
}
