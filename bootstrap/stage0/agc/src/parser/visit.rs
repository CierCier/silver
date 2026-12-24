//! The one mutable walk over the AST. Passes override the node kind they care
//! about and call the matching `walk_*` function to continue below it.

use super::ast::*;

pub trait VisitMut {
    fn item(&mut self, item: &mut Item) {
        walk_item(self, item)
    }

    fn statement(&mut self, statement: &mut Statement) {
        walk_statement(self, statement)
    }

    fn expression(&mut self, value: &mut Expression) {
        walk_expression(self, value)
    }

    fn ty(&mut self, ty: &mut Type) {
        walk_type(self, ty)
    }

    fn program(&mut self, program: &mut Program) {
        for item in &mut program.items {
            self.item(item);
        }
    }

    fn block(&mut self, block: &mut Block) {
        for statement in &mut block.statements {
            self.statement(statement);
        }
    }
}

pub fn walk_item<V: VisitMut + ?Sized>(visitor: &mut V, item: &mut Item) {
    match &mut item.kind {
        ItemKind::Function(function) => {
            walk_generics(visitor, function.generics.as_mut());
            walk_signature(
                visitor,
                &mut function.parameters,
                function.return_type.as_mut(),
            );
            visitor.block(&mut function.body);
        }
        ItemKind::GlobalVariable(variable) => {
            visitor.ty(&mut variable.var_type);
            if let Some(value) = &mut variable.initializer {
                visitor.expression(value);
            }
        }
        ItemKind::Struct(item) => {
            walk_generics(visitor, item.generics.as_mut());
            for field in &mut item.fields {
                visitor.ty(&mut field.field_type);
            }
        }
        ItemKind::Enum(item) => {
            walk_generics(visitor, item.generics.as_mut());
            for variant in &mut item.variants {
                match &mut variant.data {
                    EnumVariantData::Tuple(types) => types.iter_mut().for_each(|ty| visitor.ty(ty)),
                    EnumVariantData::Struct(fields) => fields
                        .iter_mut()
                        .for_each(|field| visitor.ty(&mut field.field_type)),
                    EnumVariantData::Unit => {}
                }
            }
        }
        ItemKind::Impl(item) => {
            walk_generics(visitor, item.generics.as_mut());
            if let Some(trait_ref) = &mut item.trait_ref {
                walk_trait_ref(visitor, trait_ref);
            }
            visitor.ty(&mut item.self_type);
            for member in &mut item.items {
                match member {
                    ImplItemKind::Function(function) => {
                        walk_generics(visitor, function.generics.as_mut());
                        function
                            .body_bounds
                            .iter_mut()
                            .for_each(|bound| walk_predicate(visitor, bound));
                        walk_signature(
                            visitor,
                            &mut function.parameters,
                            function.return_type.as_mut(),
                        );
                        visitor.block(&mut function.body);
                    }
                    ImplItemKind::Cast(cast) => {
                        walk_signature(visitor, &mut cast.parameters, Some(&mut cast.target_type));
                        visitor.block(&mut cast.body);
                    }
                    ImplItemKind::AssociatedType(associated) => {
                        visitor.ty(&mut associated.type_def)
                    }
                }
            }
        }
        ItemKind::Trait(item) => {
            walk_generics(visitor, item.generics.as_mut());
            for bound in &mut item.super_traits {
                walk_trait_ref(visitor, &mut bound.trait_ref);
            }
            for member in &mut item.items {
                match member {
                    TraitItemKind::Function(function) => {
                        walk_generics(visitor, function.generics.as_mut());
                        walk_signature(
                            visitor,
                            &mut function.parameters,
                            function.return_type.as_mut(),
                        );
                        if let Some(body) = &mut function.default_body {
                            visitor.block(body);
                        }
                    }
                    TraitItemKind::AssociatedType(associated) => {
                        if let Some(default) = &mut associated.default {
                            visitor.ty(default);
                        }
                    }
                    TraitItemKind::AssociatedFunctionValue(value) => {
                        value
                            .fn_type
                            .parameters
                            .iter_mut()
                            .for_each(|ty| visitor.ty(ty));
                        visitor.ty(&mut value.fn_type.return_type);
                    }
                }
            }
        }
        ItemKind::ExternFunction(function) => walk_signature(
            visitor,
            &mut function.signature.parameters,
            function.signature.return_type.as_mut(),
        ),
        ItemKind::ExternBlock(block) => {
            for function in &mut block.functions {
                let signature = &mut function.signature;
                walk_signature(
                    visitor,
                    &mut signature.parameters,
                    signature.return_type.as_mut(),
                );
            }
            for variable in &mut block.variables {
                visitor.ty(&mut variable.var_type);
            }
        }
        ItemKind::ExternVariable(variable) => visitor.ty(&mut variable.var_type),
        ItemKind::Macro(definition) => visitor.block(&mut definition.body),
        ItemKind::TypeAlias(_) | ItemKind::Import(_) | ItemKind::CfgIf(_) => {}
    }
}

fn walk_signature<V: VisitMut + ?Sized>(
    visitor: &mut V,
    parameters: &mut [Parameter],
    result: Option<&mut Type>,
) {
    for parameter in parameters {
        visitor.ty(&mut parameter.param_type);
    }
    if let Some(result) = result {
        visitor.ty(result);
    }
}

pub fn walk_generics<V: VisitMut + ?Sized>(visitor: &mut V, generics: Option<&mut Generics>) {
    let Some(generics) = generics else { return };
    for param in &mut generics.params {
        match param {
            GenericParam::Type(param) => {
                for bound in &mut param.bounds {
                    walk_trait_ref(visitor, &mut bound.trait_ref);
                }
                if let Some(default) = &mut param.default {
                    visitor.ty(default);
                }
            }
            GenericParam::Const { ty, .. } => visitor.ty(ty),
            GenericParam::Lifetime(_) => {}
        }
    }
    for predicate in generics
        .where_clause
        .iter_mut()
        .flat_map(|clause| &mut clause.predicates)
    {
        walk_predicate(visitor, predicate);
    }
}

fn walk_predicate<V: VisitMut + ?Sized>(visitor: &mut V, predicate: &mut WherePredicate) {
    if let WherePredicate::Type {
        bounded_type,
        bounds,
    } = predicate
    {
        visitor.ty(bounded_type);
        for bound in bounds {
            walk_trait_ref(visitor, &mut bound.trait_ref);
        }
    }
}

fn walk_trait_ref<V: VisitMut + ?Sized>(visitor: &mut V, trait_ref: &mut TraitRef) {
    for ty in trait_ref.generics.iter_mut().flatten() {
        visitor.ty(ty);
    }
    for (_, ty) in &mut trait_ref.assoc_bindings {
        visitor.ty(ty);
    }
}

/// Visits the types inside `ty`. Value arguments are expressions, not types,
/// and are left to const evaluation.
pub fn walk_type<V: VisitMut + ?Sized>(visitor: &mut V, ty: &mut Type) {
    match ty.kind.as_mut() {
        TypeKind::Named(named) => named
            .generics
            .iter_mut()
            .flatten()
            .for_each(|ty| visitor.ty(ty)),
        TypeKind::Generic(generic) => generic.args.iter_mut().for_each(|ty| visitor.ty(ty)),
        TypeKind::Reference(reference) => visitor.ty(&mut reference.inner),
        TypeKind::Pointer(pointer) => visitor.ty(&mut pointer.inner),
        TypeKind::Slice(slice) => visitor.ty(&mut slice.element_type),
        TypeKind::Array(array) => visitor.ty(&mut array.element_type),
        TypeKind::Optional(inner) => visitor.ty(inner),
        TypeKind::Function(function) => {
            function.parameters.iter_mut().for_each(|ty| visitor.ty(ty));
            visitor.ty(&mut function.return_type);
        }
        TypeKind::Tuple(items) => items.iter_mut().for_each(|ty| visitor.ty(ty)),
        TypeKind::Primitive(_) | TypeKind::Value(_) => {}
    }
}

pub fn walk_statement<V: VisitMut + ?Sized>(visitor: &mut V, statement: &mut Statement) {
    match &mut statement.kind {
        StatementKind::Block(block) => visitor.block(block),
        StatementKind::Expression(value)
        | StatementKind::Return(Some(value))
        | StatementKind::Break(Some(value)) => visitor.expression(value),
        StatementKind::Let(binding) => walk_let(visitor, binding),
        StatementKind::Defer(statement) => visitor.statement(statement),
        StatementKind::Return(None) | StatementKind::Break(None) | StatementKind::Continue => {}
    }
}

fn walk_let<V: VisitMut + ?Sized>(visitor: &mut V, binding: &mut LetStatement) {
    if let Some(ty) = &mut binding.type_annotation {
        visitor.ty(ty);
    }
    if let Some(value) = &mut binding.initializer {
        visitor.expression(value);
    }
}

pub fn walk_expression<V: VisitMut + ?Sized>(visitor: &mut V, value: &mut Expression) {
    match value.kind.as_mut() {
        ExpressionKind::Lambda { parameters, body } => {
            for ty in parameters
                .iter_mut()
                .filter_map(|parameter| parameter.type_annotation.as_mut())
            {
                visitor.ty(ty);
            }
            visitor.block(body);
        }
        ExpressionKind::Block(body) => visitor.block(body),
        ExpressionKind::TypeName(ty) => visitor.ty(ty),
        ExpressionKind::Binary { left, right, .. } => {
            visitor.expression(left);
            visitor.expression(right);
        }
        ExpressionKind::Cast {
            expression,
            target_type,
        } => {
            visitor.ty(target_type);
            visitor.expression(expression);
        }
        ExpressionKind::Unary { operand, .. }
        | ExpressionKind::Postfix { operand, .. }
        | ExpressionKind::Move(operand)
        | ExpressionKind::Comptime(operand)
        | ExpressionKind::Launch(operand)
        | ExpressionKind::Wait(operand)
        | ExpressionKind::Reference {
            expression: operand,
            ..
        } => visitor.expression(operand),
        ExpressionKind::Call {
            function,
            arguments,
        } => {
            visitor.expression(function);
            arguments
                .iter_mut()
                .for_each(|value| visitor.expression(value));
        }
        ExpressionKind::MethodCall {
            receiver,
            arguments,
            ..
        } => {
            visitor.expression(receiver);
            arguments
                .iter_mut()
                .for_each(|value| visitor.expression(value));
        }
        ExpressionKind::FieldAccess { object, .. } => visitor.expression(object),
        ExpressionKind::Index { object, index } => {
            visitor.expression(object);
            visitor.expression(index);
        }
        ExpressionKind::Slice {
            object,
            start,
            end,
            step,
        } => {
            visitor.expression(object);
            for bound in [start, end, step].into_iter().flatten() {
                visitor.expression(bound);
            }
        }
        ExpressionKind::If {
            condition,
            then_branch,
            else_branch,
        } => {
            visitor.expression(condition);
            visitor.block(then_branch);
            if let Some(body) = else_branch {
                visitor.block(body);
            }
        }
        ExpressionKind::Ternary {
            condition,
            then_expr,
            else_expr,
        } => {
            visitor.expression(condition);
            visitor.expression(then_expr);
            visitor.expression(else_expr);
        }
        ExpressionKind::UnwrapOr { value, fallback } => {
            visitor.expression(value);
            visitor.expression(fallback);
        }
        ExpressionKind::While { condition, body } => {
            visitor.expression(condition);
            visitor.block(body);
        }
        ExpressionKind::ForIn {
            iterable,
            body,
            item_type,
            ..
        } => {
            visitor.expression(iterable);
            if let Some(ty) = item_type {
                visitor.ty(ty);
            }
            visitor.block(body);
        }
        ExpressionKind::For {
            init,
            condition,
            increment,
            body,
        } => {
            walk_let(visitor, init);
            visitor.expression(condition);
            visitor.expression(increment);
            visitor.block(body);
        }
        ExpressionKind::Match {
            expression: scrutinee,
            arms,
        } => {
            visitor.expression(scrutinee);
            for arm in arms {
                if let Some(guard) = &mut arm.guard {
                    visitor.expression(guard);
                }
                visitor.expression(&mut arm.body);
            }
        }
        ExpressionKind::Initializer { items } => {
            for item in items {
                match item {
                    InitializerItem::Positional(value) | InitializerItem::Field { value, .. } => {
                        visitor.expression(value)
                    }
                    InitializerItem::Index { index, value } => {
                        visitor.expression(index);
                        visitor.expression(value);
                    }
                }
            }
        }
        ExpressionKind::Array(values)
        | ExpressionKind::Tuple(values)
        | ExpressionKind::EnumVariant { fields: values, .. }
        | ExpressionKind::Asm { inputs: values, .. } => {
            values
                .iter_mut()
                .for_each(|value| visitor.expression(value));
        }
        ExpressionKind::StructLiteral { fields, .. } => {
            fields
                .iter_mut()
                .for_each(|field| visitor.expression(&mut field.value));
        }
        ExpressionKind::MacroCall { args, .. } => {
            for argument in args {
                match argument {
                    MacroArg::Expression(value) => visitor.expression(value),
                    MacroArg::Type(ty) => visitor.ty(ty),
                    _ => {}
                }
            }
        }
        ExpressionKind::Literal(_) | ExpressionKind::Identifier(_) => {}
    }
}

/// Calls a closure on every expression, leaves first.
struct PostOrder<'a, F>(&'a mut F);

impl<F: FnMut(&mut Expression)> VisitMut for PostOrder<'_, F> {
    fn expression(&mut self, value: &mut Expression) {
        walk_expression(self, value);
        (self.0)(value);
    }
}

/// Visit expressions from the leaves outward, including nested statement bodies.
pub fn expressions_in_program(program: &mut Program, visit: &mut impl FnMut(&mut Expression)) {
    PostOrder(visit).program(program);
}

pub fn expressions_in_block(block: &mut Block, visit: &mut impl FnMut(&mut Expression)) {
    PostOrder(visit).block(block);
}

pub fn expression(value: &mut Expression, visit: &mut impl FnMut(&mut Expression)) {
    PostOrder(visit).expression(value);
}
