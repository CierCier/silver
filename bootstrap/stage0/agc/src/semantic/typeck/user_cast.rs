//! Casts that a `cast` block defines, which only `T(value)` runs.

use super::*;
use crate::diagnostics::messages as msg;
use crate::parser::visit::{Visit, walk_type};

/// A user-defined cast `cast to(from self)`, of a generic impl if it has
/// `type_params`.
#[derive(Debug, Clone)]
pub(super) struct UserCast {
    pub(super) type_params: Vec<String>,
    pub(super) from: Type,
    pub(super) to: Type,
    pub(super) bounds: Vec<TypeBoundPredicate>,
}

/// The operand type and the target of a cast that gives a `result`, with the type
/// parameters numbered: two impls can name theirs differently.
fn conversion(operand: &Type, result: &Type, is_param: impl Fn(&String) -> bool) -> (Type, Type) {
    let mut names: Vec<String> = Vec::new();
    let mut number = |ty: &Type| {
        ty.rewrite(&mut |part| {
            let name = part.bare_name().map(str::to_string).filter(&is_param)?;
            let index = names.iter().position(|known| *known == name).unwrap_or_else(|| {
                names.push(name);
                names.len() - 1
            });
            Some(Type::Named { path: vec![format!("#{index}")], generics: Vec::new() })
        })
    };
    (number(operand), number(cast_target(result)))
}

/// The type that `T(value)` names to run a cast that gives a `result`: a cast
/// that can fail gives a `Result<T, E>`.
pub(crate) fn cast_target(result: &Type) -> &Type {
    match result {
        Type::Named { path, generics } if path.as_slice() == ["Result"] && generics.len() == 2 => {
            &generics[0]
        }
        _ => result,
    }
}

impl TypeChecker {
    /// What the user-defined cast from `from`, or from the value it refers to,
    /// to `to` gives.
    pub(super) fn user_cast(&self, from: &Type, to: &Type) -> Option<Type> {
        let from = from.referent();
        self.casts.iter().find_map(|cast| {
            let mut mapping = HashMap::default();
            let result = self
                .infer_type_params(&cast.from, from, &cast.type_params, &mut mapping)
                .then(|| cast.to.substitute(&mapping))?;
            (cast.from.substitute(&mapping) == *from
                && cast_target(&result) == to
                && self.bounds_hold(&cast.bounds, &mapping, 0))
            .then_some(result)
        })
    }

    /// The type that the number `literal` has as the operand of a user-defined
    /// cast to `to`, if only one kind of number has such a cast.
    pub(super) fn cast_literal_type(&self, literal: &ast::Expression, to: &Type) -> Option<Type> {
        if !Self::is_context_typed_literal(literal) {
            return None;
        }
        let mut numbers = self.casts.iter().filter_map(|cast| match &cast.from {
            from @ Type::Primitive(p) if cast_target(&cast.to) == to && is_numeric(from) => {
                (p != &ast::PrimitiveType::Char).then_some(from)
            }
            _ => None,
        });
        let number = numbers.next()?;
        numbers.next().is_none().then(|| number.clone())
    }

    pub(super) fn check_impl_cast(
        &mut self,
        self_ty: &Type,
        cast: &ast::ImplCast,
        impl_type_params: &HashSet<String>,
    ) {
        let own = |ty| self.substitute_self_type(&Type::from_ast(ty), self_ty);
        let (operand, is_known) = match cast.parameters.as_slice() {
            [operand] => {
                (own(&operand.param_type), can_own_casts(&operand.param_type, impl_type_params))
            }
            _ => (Type::Unknown, false),
        };
        let result = own(&cast.target_type);
        if operand != *self_ty && (cast_target(&result) != self_ty || !is_known) {
            self.error(msg::cast_operand_mismatch(self_ty), cast.span);
        } else if self
            .casts
            .iter()
            .filter(|known| {
                conversion(&known.from, &known.to, |name| known.type_params.contains(name))
                    == conversion(&operand, &result, |name| impl_type_params.contains(name))
            })
            .count()
            > 1
        {
            self.error(msg::duplicate_cast(&operand, cast_target(&result)), cast.span);
        }
        self.current_type_params = impl_type_params.clone();
        let impl_generics = self.current_impl_generics.clone();
        self.set_current_bounds(impl_type_params, &[impl_generics.as_ref()]);
        self.check_body(&cast.parameters, Some(&cast.target_type), &cast.body, Some(self_ty));
        self.end_body();
    }
}

/// Moves each cast from another type to its impl's own type into an impl of that
/// other type: later passes look a cast up by the type of its operand. Importers
/// get the impls as they are written. Aliases and `Self` are written out already.
pub fn move_to_operands(program: &mut ast::Program) {
    let mut moved = Vec::new();
    for item in &mut program.items {
        let ast::ItemKind::Impl(source) = &mut item.kind else { continue };
        let own = Type::from_ast(&source.self_type);
        let generics = &source.generics;
        source.items.retain(|member| {
            let ast::ImplItemKind::Cast(cast) = member else { return true };
            let [operand] = cast.parameters.as_slice() else { return true };
            let from = Type::from_ast(&operand.param_type);
            if from == own {
                return true;
            }
            moved.push(ast::Item {
                kind: ast::ItemKind::Impl(ast::ImplItem {
                    generics: generics.clone(),
                    trait_ref: None,
                    self_type: operand.param_type.clone(),
                    items: vec![ast::ImplItemKind::Cast(cast.clone())],
                }),
                span: cast.span,
                visibility: item.visibility.clone(),
                attributes: item.attributes.clone(),
            });
            false
        });
    }
    program.items.append(&mut moved);
}

/// Whether an impl of `ty` can hold a cast: `ty` is a number, a `str` or a type
/// with a name, and says what each of `params` is.
fn can_own_casts(ty: &ast::Type, params: &HashSet<String>) -> bool {
    struct Names<'a>(HashSet<&'a str>);
    impl<'a> Visit<'a> for Names<'a> {
        fn ty(&mut self, ty: &'a ast::Type) {
            if let ast::TypeKind::Named(named) = ty.kind.as_ref()
                && let [name] = named.path.as_slice()
            {
                self.0.insert(&name.name);
            }
            walk_type(self, ty);
        }
    }
    let mut names = Names(HashSet::default());
    names.ty(ty);
    match ty.kind.as_ref() {
        ast::TypeKind::Primitive(_) => params.is_empty(),
        ast::TypeKind::Named(named) => {
            !named.path.first().is_some_and(|name| params.contains(&name.name))
                && params.iter().all(|param| names.0.contains(param.as_str()))
        }
        _ => false,
    }
}
