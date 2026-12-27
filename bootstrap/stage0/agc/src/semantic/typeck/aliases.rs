//! Type aliases, expanded in place in the source and in imported signatures.

use super::*;
use crate::parser::visit::{VisitMut, walk_declared_types, walk_generics, walk_item_mut, walk_type_mut};

type Aliases = HashMap<String, ast::Type>;

struct Expand<'a> {
    aliases: &'a Aliases,
    /// Aliases being expanded, so that a cycle stops.
    visiting: HashSet<String>,
}

impl VisitMut for Expand<'_> {
    fn item(&mut self, item: &mut ast::Item) {
        walk_item_mut(self, item);
        walk_declared_types(self, item);
    }

    fn ty(&mut self, ty: &mut ast::Type) {
        if let ast::TypeKind::Named(named) = ty.kind.as_ref()
            && named.generics.is_none()
            && let [name] = named.path.as_slice()
            && let Some(aliased) = self.aliases.get(&name.name)
        {
            let name = name.name.clone();
            if self.visiting.insert(name.clone()) {
                let mut expanded = aliased.clone();
                self.ty(&mut expanded);
                self.visiting.remove(&name);
                *ty = expanded;
            }
            return;
        }
        walk_type_mut(self, ty);
    }
}

/// A generic parameter hides the alias of the same name in its item.
/// `None` when the item hides none.
fn aliases_visible_in(item: &ast::Item, aliases: &Aliases) -> Option<Aliases> {
    let generics = match &item.kind {
        ast::ItemKind::Struct(d) => d.generics.as_ref(),
        ast::ItemKind::Enum(d) => d.generics.as_ref(),
        ast::ItemKind::Function(d) => d.generics.as_ref(),
        ast::ItemKind::Impl(d) => d.generics.as_ref(),
        ast::ItemKind::Trait(d) => d.generics.as_ref(),
        _ => None,
    }?;
    let hidden: Vec<&str> = generics
        .params
        .iter()
        .filter_map(|param| match param {
            ast::GenericParam::Type(t) => Some(t.name.name.as_str()),
            ast::GenericParam::Const { name, .. } => Some(name.name.as_str()),
            ast::GenericParam::Lifetime(_) => None,
        })
        .filter(|name| aliases.contains_key(*name))
        .collect();
    (!hidden.is_empty()).then(|| {
        let mut visible = aliases.clone();
        visible.retain(|name, _| !hidden.contains(&name.as_str()));
        visible
    })
}

/// The program's own type aliases, then those its modules export.
pub(super) fn declared_aliases(program: &ast::Program, modules: &[ModuleArtifact]) -> Aliases {
    let mut aliases: Aliases = program
        .items
        .iter()
        .filter_map(|item| match &item.kind {
            ast::ItemKind::TypeAlias(alias) => {
                Some((alias.name.name.clone(), alias.type_def.clone()))
            }
            _ => None,
        })
        .collect();
    for export in modules.iter().flat_map(|module| &module.exports) {
        if export.kind == crate::module_artifact::ExportKind::TypeAlias
            && let Some(Ok(type_def)) = export.type_key.as_deref().map(ast_type_from_canonical_key)
        {
            aliases.entry(export.name.clone()).or_insert(type_def);
        }
    }
    aliases
}

pub(super) fn expand_generics(generics: &mut ast::Generics, aliases: &Aliases) {
    walk_generics(
        &mut Expand {
            aliases,
            visiting: HashSet::default(),
        },
        Some(generics),
    );
}

fn expand_program(program: &mut ast::Program, aliases: &Aliases) {
    for item in &mut program.items {
        // A macro body is expanded where it is used.
        if matches!(item.kind, ast::ItemKind::Macro(_)) {
            continue;
        }
        let mut visible = aliases_visible_in(item, aliases);
        // Within an impl, `Self` is one more name for its type. Later passes
        // look `Self` up by a struct name, which a pointer impl does not have,
        // so its signatures spell it out too.
        if let ast::ItemKind::Impl(impl_item) = &item.kind {
            visible
                .get_or_insert_with(|| aliases.clone())
                .insert("Self".to_string(), impl_item.self_type.clone());
        }
        let mut expand = Expand {
            aliases: visible.as_ref().unwrap_or(aliases),
            visiting: HashSet::default(),
        };
        expand.item(item);
        if let ast::ItemKind::Impl(impl_item) = &mut item.kind {
            keep_mentioned_params(impl_item);
        }
    }
}

/// The parser takes every name in an impl's type that its file does not declare
/// for a type parameter. The type itself (`Vec` in `impl Vec<T>`) and an alias
/// that is spelled out by now are none, and nothing could ever bind them.
fn keep_mentioned_params(impl_item: &mut ast::ImplItem) {
    let mut owner = Type::from_ast(&impl_item.self_type);
    while let Type::Reference { inner, .. } | Type::Pointer { inner, .. } = owner {
        owner = *inner;
    }
    let is_param = |name: &String| {
        owner.any(&|part| !std::ptr::eq(part, &owner) && part.bare_name() == Some(name.as_str()))
    };
    impl_item.implicit_type_params.retain(is_param);
}

impl TypeChecker {
    pub fn resolve_type_aliases_in_program(program: &mut ast::Program) {
        Self::resolve_type_aliases_in_program_with_imports(program, &[]);
    }

    pub fn resolve_type_aliases_in_program_with_imports(
        program: &mut ast::Program,
        modules: &[ModuleArtifact],
    ) {
        let aliases = declared_aliases(program, modules);
        expand_program(program, &aliases);
    }

    pub(crate) fn resolve_type_aliases_in_type(ty: &mut ast::Type, aliases: &Aliases) {
        Expand {
            aliases,
            visiting: HashSet::default(),
        }
        .ty(ty);
    }

    pub(super) fn expand_imported_type_aliases(ty: Type, aliases: &Aliases) -> Type {
        fn expand(ty: &Type, aliases: &Aliases, visiting: &mut HashSet<String>) -> Type {
            ty.rewrite(&mut |ty| {
                let Type::Named { path, generics } = ty else {
                    return None;
                };
                let [name] = path.as_slice() else { return None };
                let aliased = aliases.get(name).filter(|_| generics.is_empty())?;
                if !visiting.insert(name.clone()) {
                    return None;
                }
                let expanded = expand(&Type::from_ast(aliased), aliases, visiting);
                visiting.remove(name);
                Some(expanded)
            })
        }
        expand(&ty, aliases, &mut HashSet::default())
    }
}
