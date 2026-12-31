//! The traversal of the AST. A pass implements `Visit` or `VisitMut`, overrides
//! the nodes it cares about and calls the matching `walk_*` function to go on
//! into their children. Children are visited in source order. A value inside a
//! type (`T[N]`) is not an expression of the program; a pass that cares
//! overrides `ty`.

use super::ast::*;

macro_rules! visitor {
    ($Visit:ident $(<$lt:lifetime>)?, $walk_item:ident, $walk_function:ident, $walk_block:ident, $walk_statement:ident, $walk_local:ident,
     $walk_expression:ident, $walk_type:ident, $iter:ident, $as_ref:ident $(, $mut:tt)?) => {
        pub trait $Visit $(<$lt>)? {
            fn item(&mut self, item: & $($lt)? $($mut)? Item) {
                $walk_item(self, item)
            }
            fn block(&mut self, block: & $($lt)? $($mut)? Block) {
                $walk_block(self, block)
            }
            fn statement(&mut self, statement: & $($lt)? $($mut)? Statement) {
                $walk_statement(self, statement)
            }
            /// The signature and body of a function, method or cast; a trait
            /// method has no body to walk.
            fn function(
                &mut self,
                _generics: Option<& $($lt)? Generics>,
                parameters: & $($lt)? $($mut)? [Parameter],
                return_type: Option<& $($lt)? $($mut)? Type>,
                body: Option<& $($lt)? $($mut)? Block>,
            ) {
                $walk_function(self, parameters, return_type, body)
            }
            /// A `let`, including a `for` loop's.
            fn local(&mut self, local: & $($lt)? $($mut)? LetStatement) {
                $walk_local(self, local)
            }
            fn expression(&mut self, expression: & $($lt)? $($mut)? Expression) {
                $walk_expression(self, expression)
            }
            fn ty(&mut self, ty: & $($lt)? $($mut)? Type) {
                $walk_type(self, ty)
            }
        }

        pub fn $walk_item<$($lt,)? V: $Visit $(<$lt>)? + ?Sized>(v: &mut V, item: & $($lt)? $($mut)? Item) {
            macro_rules! function {
                ($f:ident) => {
                    v.function(
                        $f.generics.as_ref(),
                        & $($mut)? $f.parameters,
                        $f.return_type.$as_ref(),
                        Some(& $($mut)? $f.body),
                    )
                };
            }
            match & $($mut)? item.kind {
                ItemKind::Function(f) => function!(f),
                ItemKind::Macro(f) => function!(f),
                ItemKind::GlobalVariable(variable) => {
                    v.ty(& $($mut)? variable.var_type);
                    if let Some(value) = & $($mut)? variable.initializer {
                        v.expression(value);
                    }
                }
                ItemKind::Struct(item) => {
                    for field in & $($mut)? item.fields {
                        v.ty(& $($mut)? field.field_type);
                    }
                }
                ItemKind::Enum(item) => {
                    for variant in & $($mut)? item.variants {
                        match & $($mut)? variant.data {
                            EnumVariantData::Unit => {}
                            EnumVariantData::Tuple(types) => types.$iter().for_each(|ty| v.ty(ty)),
                            EnumVariantData::Struct(fields) => {
                                for field in fields {
                                    v.ty(& $($mut)? field.field_type);
                                }
                            }
                        }
                    }
                }
                ItemKind::Impl(implementation) => {
                    v.ty(& $($mut)? implementation.self_type);
                    for member in & $($mut)? implementation.items {
                        match member {
                            ImplItemKind::Function(f) => function!(f),
                            ImplItemKind::Cast(cast) => v.function(
                                None,
                                & $($mut)? cast.parameters,
                                Some(& $($mut)? cast.target_type),
                                Some(& $($mut)? cast.body),
                            ),
                            ImplItemKind::AssociatedType(_) => {}
                        }
                    }
                }
                ItemKind::Trait(item) => {
                    for member in & $($mut)? item.items {
                        if let TraitItemKind::Function(f) = member {
                            let parameters = & $($mut)? f.parameters;
                            v.function(f.generics.as_ref(), parameters, f.return_type.$as_ref(), None);
                        }
                    }
                }
                ItemKind::Import(_)
                | ItemKind::ExternFunction(_)
                | ItemKind::ExternVariable(_)
                | ItemKind::ExternBlock(_)
                | ItemKind::TypeAlias(_)
                | ItemKind::CfgIf(_) => {}
            }
        }

        pub fn $walk_function<$($lt,)? V: $Visit $(<$lt>)? + ?Sized>(
            v: &mut V,
            parameters: & $($lt)? $($mut)? [Parameter],
            return_type: Option<& $($lt)? $($mut)? Type>,
            body: Option<& $($lt)? $($mut)? Block>,
        ) {
            for parameter in parameters {
                v.ty(& $($mut)? parameter.param_type);
            }
            if let Some(ty) = return_type {
                v.ty(ty);
            }
            if let Some(body) = body {
                v.block(body);
            }
        }

        pub fn $walk_block<$($lt,)? V: $Visit $(<$lt>)? + ?Sized>(v: &mut V, block: & $($lt)? $($mut)? Block) {
            for statement in & $($mut)? block.statements {
                v.statement(statement);
            }
        }

        pub fn $walk_statement<$($lt,)? V: $Visit $(<$lt>)? + ?Sized>(v: &mut V, statement: & $($lt)? $($mut)? Statement) {
            match & $($mut)? statement.kind {
                StatementKind::Block(block) => v.block(block),
                StatementKind::Let(local) => v.local(local),
                StatementKind::Expression(value)
                | StatementKind::Return(Some(value))
                | StatementKind::Break(Some(value)) => v.expression(value),
                StatementKind::Defer(inner) => v.statement(inner),
                StatementKind::Return(None) | StatementKind::Break(None) | StatementKind::Continue => {}
            }
        }

        pub fn $walk_local<$($lt,)? V: $Visit $(<$lt>)? + ?Sized>(v: &mut V, local: & $($lt)? $($mut)? LetStatement) {
            if let Some(ty) = & $($mut)? local.type_annotation {
                v.ty(ty);
            }
            if let Some(value) = & $($mut)? local.initializer {
                v.expression(value);
            }
        }

        pub fn $walk_expression<$($lt,)? V: $Visit $(<$lt>)? + ?Sized>(v: &mut V, expression: & $($lt)? $($mut)? Expression) {
            match expression.kind.$as_ref() {
                ExpressionKind::Lambda { parameters, body } => {
                    for parameter in parameters {
                        if let Some(ty) = & $($mut)? parameter.type_annotation {
                            v.ty(ty);
                        }
                    }
                    v.block(body);
                }
                ExpressionKind::Block(block) => v.block(block),
                ExpressionKind::Literal(_) | ExpressionKind::Identifier(_) => {}
                ExpressionKind::TypeName(ty) => v.ty(ty),
                ExpressionKind::Binary { left, right, .. } => {
                    v.expression(left);
                    v.expression(right);
                }
                ExpressionKind::Unary { operand, .. }
                | ExpressionKind::Postfix { operand, .. }
                | ExpressionKind::Move(operand)
                | ExpressionKind::Comptime(operand)
                | ExpressionKind::Launch(operand)
                | ExpressionKind::Wait(operand)
                | ExpressionKind::Reference { expression: operand, .. }
                | ExpressionKind::FieldAccess { object: operand, .. } => v.expression(operand),
                ExpressionKind::Cast { expression, target_type } => {
                    v.expression(expression);
                    v.ty(target_type);
                }
                ExpressionKind::Call { function, arguments } => {
                    v.expression(function);
                    arguments.$iter().for_each(|argument| v.expression(argument));
                }
                ExpressionKind::MethodCall { receiver, arguments, .. } => {
                    v.expression(receiver);
                    arguments.$iter().for_each(|argument| v.expression(argument));
                }
                ExpressionKind::Index { object, index } => {
                    v.expression(object);
                    v.expression(index);
                }
                ExpressionKind::Slice { object, start, end, step } => {
                    v.expression(object);
                    for bound in [start, end, step].into_iter().flatten() {
                        v.expression(bound);
                    }
                }
                ExpressionKind::If { condition, then_branch, else_branch } => {
                    v.expression(condition);
                    v.block(then_branch);
                    if let Some(block) = else_branch {
                        v.block(block);
                    }
                }
                ExpressionKind::Ternary { condition, then_expr, else_expr } => {
                    v.expression(condition);
                    v.expression(then_expr);
                    v.expression(else_expr);
                }
                ExpressionKind::UnwrapOr { value, fallback } => {
                    v.expression(value);
                    v.expression(fallback);
                }
                ExpressionKind::While { condition, body } => {
                    v.expression(condition);
                    v.block(body);
                }
                ExpressionKind::ForIn { iterable, body, item_type, iterator_type, .. } => {
                    v.expression(iterable);
                    v.block(body);
                    for ty in [item_type, iterator_type].into_iter().flatten() {
                        v.ty(ty);
                    }
                }
                ExpressionKind::For { init, condition, increment, body } => {
                    v.local(init);
                    v.expression(condition);
                    v.expression(increment);
                    v.block(body);
                }
                ExpressionKind::Match { expression, arms } => {
                    v.expression(expression);
                    for arm in arms {
                        if let PatternKind::Range { start, end, .. } = & $($mut)? arm.pattern.kind {
                            v.expression(start);
                            v.expression(end);
                        }
                        if let Some(guard) = & $($mut)? arm.guard {
                            v.expression(guard);
                        }
                        v.expression(& $($mut)? arm.body);
                    }
                }
                ExpressionKind::Initializer { items } => {
                    for item in items {
                        match item {
                            InitializerItem::Positional(value) | InitializerItem::Field { value, .. } => {
                                v.expression(value)
                            }
                            InitializerItem::Index { index, value } => {
                                v.expression(index);
                                v.expression(value);
                            }
                        }
                    }
                }
                ExpressionKind::Asm { inputs: values, .. }
                | ExpressionKind::Array(values)
                | ExpressionKind::Tuple(values)
                | ExpressionKind::EnumVariant { fields: values, .. } => {
                    values.$iter().for_each(|value| v.expression(value));
                }
                ExpressionKind::StructLiteral { fields, .. } => {
                    for field in fields {
                        v.expression(& $($mut)? field.value);
                    }
                }
                ExpressionKind::MacroCall { args, .. } => {
                    for argument in args {
                        match argument {
                            MacroArg::Expression(value) => v.expression(value),
                            MacroArg::Statement(statement) => v.statement(statement),
                            MacroArg::Type(_)
                            | MacroArg::Pattern(_)
                            | MacroArg::Item(_)
                            | MacroArg::Literal(_)
                            | MacroArg::Identifier(_) => {}
                        }
                    }
                }
            }
        }

        pub fn $walk_type<$($lt,)? V: $Visit $(<$lt>)? + ?Sized>(v: &mut V, ty: & $($lt)? $($mut)? Type) {
            match ty.kind.$as_ref() {
                TypeKind::Named(named) => {
                    if let Some(args) = & $($mut)? named.generics {
                        args.$iter().for_each(|arg| v.ty(arg));
                    }
                }
                TypeKind::Generic(generic) => generic.args.$iter().for_each(|arg| v.ty(arg)),
                TypeKind::Reference(reference) => v.ty(& $($mut)? reference.inner),
                TypeKind::Pointer(pointer) => v.ty(& $($mut)? pointer.inner),
                TypeKind::Slice(slice) => v.ty(& $($mut)? slice.element_type),
                TypeKind::Array(array) => v.ty(& $($mut)? array.element_type),
                TypeKind::Optional(inner) => v.ty(inner),
                TypeKind::Function(function) => {
                    function.parameters.$iter().for_each(|parameter| v.ty(parameter));
                    v.ty(& $($mut)? function.return_type);
                }
                TypeKind::Tuple(items) => items.$iter().for_each(|item| v.ty(item)),
                TypeKind::Primitive(_) | TypeKind::Value(_) => {}
            }
        }
    };
}

visitor!(
    Visit<'a>,
    walk_item,
    walk_function,
    walk_block,
    walk_statement,
    walk_local,
    walk_expression,
    walk_type,
    iter,
    as_ref
);
visitor!(
    VisitMut,
    walk_item_mut,
    walk_function_mut,
    walk_block_mut,
    walk_statement_mut,
    walk_local_mut,
    walk_expression_mut,
    walk_type_mut,
    iter_mut,
    as_mut,
    mut
);

fn walk_trait_ref(v: &mut (impl VisitMut + ?Sized), trait_ref: &mut TraitRef) {
    trait_ref.generics.iter_mut().flatten().for_each(|ty| v.ty(ty));
    trait_ref.assoc_bindings.iter_mut().for_each(|(_, ty)| v.ty(ty));
}

fn walk_bounds(v: &mut (impl VisitMut + ?Sized), bounds: &mut [TraitBound]) {
    bounds.iter_mut().for_each(|bound| walk_trait_ref(v, &mut bound.trait_ref));
}

fn walk_predicate(v: &mut (impl VisitMut + ?Sized), predicate: &mut WherePredicate) {
    if let WherePredicate::Type { bounded_type, bounds } = predicate {
        v.ty(bounded_type);
        walk_bounds(v, bounds);
    }
}

/// The types in generic parameters: bounds, defaults, const types and the
/// where clause.
pub fn walk_generics(v: &mut (impl VisitMut + ?Sized), generics: Option<&mut Generics>) {
    let Some(generics) = generics else { return };
    for param in &mut generics.params {
        match param {
            GenericParam::Type(param) => {
                walk_bounds(v, &mut param.bounds);
                param.default.iter_mut().for_each(|ty| v.ty(ty));
            }
            GenericParam::Const { ty, .. } => v.ty(ty),
            GenericParam::Lifetime(_) => {}
        }
    }
    if let Some(clause) = &mut generics.where_clause {
        clause.predicates.iter_mut().for_each(|predicate| walk_predicate(v, predicate));
    }
}

/// The types of an item's declaration that `walk_item` leaves out: generics,
/// trait references, associated types and extern declarations. Only a pass
/// that renames types needs them.
pub fn walk_declared_types(v: &mut (impl VisitMut + ?Sized), item: &mut Item) {
    match &mut item.kind {
        ItemKind::Struct(item) => walk_generics(v, item.generics.as_mut()),
        ItemKind::Enum(item) => walk_generics(v, item.generics.as_mut()),
        ItemKind::Function(f) => walk_generics(v, f.generics.as_mut()),
        ItemKind::Impl(item) => {
            walk_generics(v, item.generics.as_mut());
            item.trait_ref.iter_mut().for_each(|trait_ref| walk_trait_ref(v, trait_ref));
            for member in &mut item.items {
                match member {
                    ImplItemKind::Function(f) => {
                        walk_generics(v, f.generics.as_mut());
                        f.body_bounds.iter_mut().for_each(|predicate| walk_predicate(v, predicate));
                    }
                    ImplItemKind::AssociatedType(associated) => v.ty(&mut associated.type_def),
                    ImplItemKind::Cast(_) => {}
                }
            }
        }
        ItemKind::Trait(item) => {
            walk_generics(v, item.generics.as_mut());
            item.super_traits.iter_mut().for_each(|bound| walk_trait_ref(v, &mut bound.trait_ref));
            for member in &mut item.items {
                match member {
                    TraitItemKind::Function(f) => walk_generics(v, f.generics.as_mut()),
                    TraitItemKind::AssociatedType(associated) => {
                        associated.default.iter_mut().for_each(|ty| v.ty(ty))
                    }
                    TraitItemKind::AssociatedFunctionValue(value) => {
                        value.fn_type.parameters.iter_mut().for_each(|ty| v.ty(ty));
                        v.ty(&mut value.fn_type.return_type);
                    }
                }
            }
        }
        ItemKind::ExternFunction(f) => walk_function_mut(
            v,
            &mut f.signature.parameters,
            f.signature.return_type.as_mut(),
            None,
        ),
        ItemKind::ExternBlock(block) => {
            for f in &mut block.functions {
                walk_function_mut(
                    v,
                    &mut f.signature.parameters,
                    f.signature.return_type.as_mut(),
                    None,
                );
            }
            block.variables.iter_mut().for_each(|variable| v.ty(&mut variable.var_type));
        }
        ItemKind::ExternVariable(variable) => v.ty(&mut variable.var_type),
        _ => {}
    }
}

struct LeavesFirst<F>(F);

impl<F: FnMut(&mut Expression)> VisitMut for LeavesFirst<F> {
    fn item(&mut self, item: &mut Item) {
        walk_item_mut(self, item)
    }
    fn expression(&mut self, expression: &mut Expression) {
        walk_expression_mut(self, expression);
        (self.0)(expression);
    }
}

/// Visit expressions from the leaves outward, including nested statement bodies.
pub fn expressions_in_program(program: &mut Program, visit: &mut impl FnMut(&mut Expression)) {
    let mut visitor = LeavesFirst(visit);
    program.items.iter_mut().for_each(|item| visitor.item(item));
}

pub fn expressions_in_block(block: &mut Block, visit: &mut impl FnMut(&mut Expression)) {
    LeavesFirst(visit).block(block)
}

pub fn expression(value: &mut Expression, visit: &mut impl FnMut(&mut Expression)) {
    LeavesFirst(visit).expression(value)
}
