use super::{MethodSig, StructDef, TypeChecker};
use crate::diagnostics::messages as msg;
use crate::lexer::Span;
use crate::parser::{ast, visit};
use crate::semantic::const_generics::flow::pattern_names;
use crate::semantic::methods::method_declaration;
use crate::semantic::type_properties::{TypePropertiesContext, is_copy_with};
use crate::symbol_table::CompilerSymbolTable;
use crate::types::{Type, struct_layout};
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::BTreeMap;
use std::rc::Rc;

// Macro expansions copy body spans, so the expansion id is part of node identity.
type ExprKey = (u32, usize, usize, u32);

#[derive(Default)]
pub(super) struct LambdaState {
    pub symbols: CompilerSymbolTable,
    pub frames: Vec<CaptureFrame>,
    replacements: HashMap<ExprKey, ast::Expression>,
    items: Vec<ast::Item>,
    callable_types: HashSet<String>,
    method_receivers: HashMap<ExprKey, ast::Expression>,
    /// Lambda arguments whose parameter is a callable-bound type parameter
    /// (#217): they may capture, since they become their own type.
    callable_arguments: HashSet<ExprKey>,
    checked_types: HashMap<ExprKey, Type>,
    binding_origins: HashMap<ExprKey, (usize, Type)>,
    /// For each scope, the `const` locals with a literal value.
    pub constants: Vec<HashMap<String, ast::Expression>>,
    /// The value for each place where a lambda uses one of them from outside.
    constant_uses: HashMap<ExprKey, ast::Expression>,
    /// Locals that a lambda uses and does not list, until the end of the function
    /// says how to capture them.
    unlisted: Vec<Unlisted>,
}

struct Unlisted {
    name: ast::Identifier,
    access: Access,
    is_copy: bool,
    lambda: Span,
}

pub(super) struct CaptureFrame {
    scope_start: usize,
    /// In the order of the list, which is the order of the lambda's fields.
    captures: Vec<Capture>,
    occurrences: HashMap<ExprKey, String>,
    implicit_moves: HashSet<ExprKey>,
    pub returns: Vec<Type>,
}

impl CaptureFrame {
    fn capture(&self, name: &str) -> Option<&Capture> {
        self.captures.iter().find(|capture| capture.name == name)
    }
}

struct Capture {
    name: String,
    ty: Type,
    /// What the list says. `None` if the name is not in it, which is an error.
    listed: Option<ast::CaptureMode>,
    span: Span,
    /// The most that the body does with it, and where.
    access: Access,
    accessed_at: Span,
}

impl Capture {
    /// How the lambda holds it.
    fn mode(&self) -> ast::CaptureMode {
        self.listed.unwrap_or(match self.access {
            Access::Shared => ast::CaptureMode::Shared,
            Access::Mutable => ast::CaptureMode::Mutable,
            Access::Owned => ast::CaptureMode::Move,
        })
    }
}

/// What a lambda's body does with a captured local.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum Access {
    Shared,
    Mutable,
    Owned,
}

fn key(span: Span) -> ExprKey {
    (span.file, span.start, span.end, span.expansion)
}

fn identifier(name: &str, span: Span) -> ast::Identifier {
    ast::Identifier { name: name.to_string(), span }
}

fn expression(kind: ast::ExpressionKind, span: Span) -> ast::Expression {
    ast::Expression {
        kind: Box::new(kind),
        span,
        ty: Default::default(),
        methods: Default::default(),
    }
}

/// A generated node that carries the type the checker would give it (#179).
fn typed(kind: ast::ExpressionKind, span: Span, ty: &Type) -> ast::Expression {
    let node = expression(kind, span);
    node.ty.set(ty.to_ast());
    node
}

fn variable(name: &str, span: Span) -> ast::Expression {
    expression(ast::ExpressionKind::Identifier(identifier(name, span)), span)
}

fn dereference(operand: ast::Expression, span: Span, ty: &Type) -> ast::Expression {
    let operator = ast::UnaryOperator::Dereference;
    typed(ast::ExpressionKind::Unary { operator, operand: Box::new(operand) }, span, ty)
}

/// `T name = value;` in a generated body.
fn binding_statement(
    name: &str,
    ty: &Type,
    value: ast::Expression,
    is_mutable: bool,
    span: Span,
) -> ast::Statement {
    let pattern = ast::Pattern { kind: ast::PatternKind::Identifier(identifier(name, span)), span };
    let binding = ast::LetStatement {
        pattern,
        type_annotation: Some(ty.to_ast()),
        initializer: Some(value),
        is_mutable,
        is_static: false,
        is_volatile: false,
    };
    ast::Statement { kind: ast::StatementKind::Let(binding), span }
}

fn item(kind: ast::ItemKind, span: Span) -> ast::Item {
    ast::Item { kind, span, visibility: ast::Visibility::Private, attributes: Vec::new() }
}

/// The type a lambda returns `value` as when nothing else says: `&place` is
/// a reference, although it has the type of a raw pointer on its own. With a
/// raw pointer or `null` in another arm, it stays a raw pointer.
pub(super) fn as_reference(value: &ast::Expression, ty: Type) -> Type {
    let joined = |arms: &[&ast::Expression]| {
        let mut found = arms.iter().map(|arm| as_reference(arm, ty.clone()));
        let first = found.next().unwrap_or_else(|| ty.clone());
        if found.all(|other| other == first) { first } else { ty.clone() }
    };
    match (value.kind.as_ref(), &ty) {
        (ast::ExpressionKind::Reference { is_mutable, .. }, Type::Pointer { inner, .. }) => {
            Type::Reference { is_mutable: *is_mutable, inner: inner.clone() }
        }
        (ast::ExpressionKind::Ternary { then_expr, else_expr, .. }, _) => {
            joined(&[then_expr, else_expr])
        }
        (ast::ExpressionKind::Match { arms, .. }, _) => {
            joined(&arms.iter().map(|arm| &arm.body).collect::<Vec<_>>())
        }
        _ => ty,
    }
}

fn place_root(expression: &ast::Expression) -> Option<&ast::Identifier> {
    match expression.kind.as_ref() {
        ast::ExpressionKind::Identifier(name) => Some(name),
        ast::ExpressionKind::FieldAccess { object, .. }
        | ast::ExpressionKind::Index { object, .. } => place_root(object),
        ast::ExpressionKind::Move(value) => place_root(value),
        ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, operand } => {
            place_root(operand)
        }
        _ => None,
    }
}

impl TypeChecker {
    /// Notes the type of an expression in a lambda, and what it does with a
    /// captured local, once the types of its parts are known.
    pub(super) fn record_lambda_type(&mut self, expression: &ast::Expression, ty: &Type) {
        if self.lambdas.frames.is_empty() {
            return;
        }
        self.lambdas.checked_types.insert(key(expression.span), ty.clone());
        use ast::ExpressionKind as E;
        match expression.kind.as_ref() {
            E::Move(value) => self.demand_capture(value, Access::Owned),
            E::Reference { is_mutable: true, expression: value } => {
                self.demand_capture(value, Access::Mutable)
            }
            E::Binary { left, operator, .. } if operator.is_assignment() => {
                self.demand_capture(left, Access::Mutable)
            }
            _ => {}
        }
    }

    /// True when values of `ty` copy implicitly: no `Drop` implementation
    /// and no owned field or payload. This is the built-in `Copy` bound.
    pub(super) fn type_is_copy(&self, ty: &Type) -> bool {
        let mut context = TypePropertiesContext::new();
        context.insert_module_exports(&self.imported_modules);
        context.drop_bases.extend(self.drop_owner_bases.iter().cloned());
        for (name, definition) in &self.struct_defs {
            context.insert_generic_struct(
                name.clone(),
                definition.type_params.clone(),
                definition.fields.values().map(Type::to_ast).collect(),
            );
        }
        for (name, definition) in &self.enum_defs {
            context.insert_generic_struct(
                name.clone(),
                definition.type_params.clone(),
                definition
                    .variants
                    .values()
                    .flat_map(|variant| variant.payload.iter().cloned())
                    .collect(),
            );
        }
        is_copy_with(&ty.to_ast(), &context)
    }

    pub(super) fn consume_capture(&mut self, expression: &ast::Expression) {
        if self.lambdas.frames.is_empty() {
            return;
        }
        if self
            .lambdas
            .checked_types
            .get(&key(expression.span))
            .is_some_and(|ty| self.type_is_copy(ty))
        {
            self.demand_capture(expression, Access::Shared);
            return;
        }
        // Using a `&mut` borrows what it refers to again, and the capture keeps it.
        let is_reference = |ty: &Type| matches!(ty, Type::Reference { .. });
        if !matches!(expression.kind.as_ref(), ast::ExpressionKind::Move(_))
            && self.lambdas.checked_types.get(&key(expression.span)).is_some_and(is_reference)
        {
            self.demand_capture(expression, Access::Mutable);
            return;
        }
        // A value built from other expressions consumes those instead.
        let parts: Vec<&ast::Expression> = match expression.kind.as_ref() {
            ast::ExpressionKind::Match { arms, .. } => arms.iter().map(|arm| &arm.body).collect(),
            ast::ExpressionKind::Block(block) => match block.statements.last() {
                Some(ast::Statement { kind: ast::StatementKind::Expression(value), .. }) => {
                    vec![value]
                }
                _ => Vec::new(),
            },
            ast::ExpressionKind::Ternary { then_expr, else_expr, .. } => vec![then_expr, else_expr],
            ast::ExpressionKind::UnwrapOr { value, fallback } => vec![value, fallback],
            ast::ExpressionKind::Array(items)
            | ast::ExpressionKind::Tuple(items)
            | ast::ExpressionKind::EnumVariant { fields: items, .. } => items.iter().collect(),
            ast::ExpressionKind::StructLiteral { fields, .. } => {
                fields.iter().map(|field| &field.value).collect()
            }
            ast::ExpressionKind::Initializer { items } => items
                .iter()
                .map(|item| {
                    let (ast::InitializerItem::Positional(value)
                    | ast::InitializerItem::Field { value, .. }
                    | ast::InitializerItem::Index { value, .. }) = item;
                    value
                })
                .collect(),
            _ => return self.consume_place(expression),
        };
        for part in parts {
            self.consume_capture(part);
        }
    }

    fn consume_place(&mut self, expression: &ast::Expression) {
        self.demand_capture(expression, Access::Owned);
        if matches!(expression.kind.as_ref(), ast::ExpressionKind::Move(_)) {
            return;
        }
        let Some(name) = place_root(expression) else {
            return;
        };
        for frame in &mut self.lambdas.frames {
            if frame.capture(&name.name).is_some_and(|capture| capture.access == Access::Owned)
                && frame.occurrences.contains_key(&key(name.span))
            {
                frame.implicit_moves.insert(key(expression.span));
            }
        }
    }

    pub(super) fn capture_argument(&mut self, expression: &ast::Expression, parameter: &Type) {
        if self.lambdas.frames.is_empty() {
            return;
        }
        let is_pointer = matches!(
            self.lambdas.checked_types.get(&key(expression.span)),
            Some(Type::Pointer { .. })
        );
        match parameter {
            // The pointer itself is only read.
            Type::Reference { .. } | Type::Pointer { .. } if is_pointer => {
                self.demand_capture(expression, Access::Shared)
            }
            Type::Reference { is_mutable: true, .. } | Type::Pointer { is_mutable: true, .. } => {
                self.demand_capture(expression, Access::Mutable)
            }
            Type::Reference { .. } | Type::Pointer { .. } => {
                self.demand_capture(expression, Access::Shared)
            }
            _ if self.type_is_copy(parameter) => self.demand_capture(expression, Access::Shared),
            _ => self.consume_capture(expression),
        }
    }

    pub(super) fn capture_method_receiver(&mut self, span: Span, parameter: &Type) {
        if let Some(receiver) = self.lambdas.method_receivers.get(&key(span)).cloned() {
            self.capture_argument(&receiver, parameter);
        }
    }

    pub(super) fn demand_capture(&mut self, expression: &ast::Expression, access: Access) {
        let Some(name) = place_root(expression) else {
            return;
        };
        let binding_key = key(name.span);
        // Result walks can revisit identifiers after their arm scopes have closed.
        let (scope, ty) = if let Some(binding) = self.lambdas.binding_origins.get(&binding_key) {
            binding.clone()
        } else {
            let Some(binding) = self.binding_scope(&name.name) else {
                return;
            };
            self.lambdas.binding_origins.insert(binding_key, binding.clone());
            binding
        };
        let access = match access {
            Access::Owned if self.type_is_copy(&ty) => Access::Shared,
            Access::Mutable if self.leaves_through_pointer(expression, &ty) => Access::Shared,
            _ => access,
        };
        if self.constant_from_outside(&name.name, scope).is_some() {
            return;
        }
        for frame in self.lambdas.frames.iter_mut().rev() {
            if scope >= frame.scope_start {
                break;
            }
            if let Some(capture) = frame.captures.iter_mut().find(|known| known.name == name.name) {
                if access > capture.access {
                    capture.access = access;
                    capture.accessed_at = expression.span;
                }
                if capture.listed.is_some() {
                    // The list already says what this takes from the lambda around it.
                    break;
                }
                continue;
            }
            frame.captures.push(Capture {
                name: name.name.clone(),
                ty: ty.clone(),
                listed: None,
                span: name.span,
                access,
                accessed_at: expression.span,
            });
        }
    }

    /// Whether the place `expression`, in a local of type `root`, is behind a raw
    /// pointer. A write to it does not change the local.
    fn leaves_through_pointer(&self, expression: &ast::Expression, root: &Type) -> bool {
        let is_pointer = |ty: &Type| matches!(ty, Type::Pointer { .. });
        let leaves = |value: &ast::Expression| {
            let found = self.lambdas.checked_types.get(&key(value.span));
            let is_root = matches!(value.kind.as_ref(), ast::ExpressionKind::Identifier(_));
            found.or(is_root.then_some(root)).is_some_and(is_pointer)
                || self.leaves_through_pointer(value, root)
        };
        match expression.kind.as_ref() {
            ast::ExpressionKind::FieldAccess { object, .. }
            | ast::ExpressionKind::Index { object, .. } => leaves(object),
            ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, operand } => {
                leaves(operand)
            }
            _ => false,
        }
    }

    /// Remembers a `const` local with a literal value. A lambda uses that value, so it
    /// needs no capture.
    pub(super) fn note_constant(&mut self, local: &ast::LetStatement) {
        let (ast::PatternKind::Identifier(name), Some(value)) =
            (&local.pattern.kind, &local.initializer)
        else {
            return;
        };
        let digits = match value.kind.as_ref() {
            ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Minus, operand } => operand,
            _ => value,
        };
        if local.is_mutable
            || local.is_static
            || local.is_volatile
            || !matches!(digits.kind.as_ref(), ast::ExpressionKind::Literal(_))
        {
            return;
        }
        if let Some(scope) = self.lambdas.constants.last_mut() {
            scope.insert(name.name.clone(), value.clone());
        }
    }

    /// The value of the constant `name` of `scope`, if the innermost lambda uses it from
    /// outside.
    fn constant_from_outside(&self, name: &str, scope: usize) -> Option<&ast::Expression> {
        let frame = self.lambdas.frames.last()?;
        self.lambdas.constants.get(scope)?.get(name).filter(|_| scope < frame.scope_start)
    }

    /// The innermost scope that binds `name`, and the type it gives it.
    fn binding_scope(&self, name: &str) -> Option<(usize, Type)> {
        self.scopes
            .iter()
            .enumerate()
            .rev()
            .find_map(|(index, scope)| scope.get(name).map(|(ty, _)| (index, ty.clone())))
    }

    pub(super) fn observe_lambda_access(&mut self, expression: &ast::Expression) {
        if self.lambdas.frames.is_empty() {
            return;
        }
        use ast::ExpressionKind as E;
        match expression.kind.as_ref() {
            E::Identifier(name) => {
                self.demand_capture(expression, Access::Shared);
                let scope = self.binding_scope(&name.name).map(|(index, _)| index);
                if let Some(mut constant) =
                    scope.and_then(|scope| self.constant_from_outside(&name.name, scope)).cloned()
                {
                    constant.span = expression.span;
                    self.lambdas.constant_uses.insert(key(expression.span), constant);
                    return;
                }
                for frame in &mut self.lambdas.frames {
                    if frame.capture(&name.name).is_some()
                        && scope.is_some_and(|index| index < frame.scope_start)
                    {
                        frame.occurrences.insert(key(expression.span), name.name.clone());
                    }
                }
            }
            E::MethodCall { receiver, .. } => {
                self.lambdas
                    .method_receivers
                    .insert(key(expression.span), receiver.as_ref().clone());
            }
            _ => {}
        }
    }

    pub(super) fn check_lambda(
        &mut self,
        parameters: &[ast::LambdaParameter],
        listed: &[ast::LambdaCapture],
        body: &ast::Block,
        expected: Option<&Type>,
        span: Span,
    ) -> Type {
        if !self.current_type_params.is_empty() {
            self.error(msg::LAMBDA_IN_GENERIC_SCOPE, span);
            return Type::Unknown;
        }
        if let Some(replacement) = self.lambdas.replacements.get(&key(span)) {
            return match replacement.kind.as_ref() {
                ast::ExpressionKind::Identifier(name) => self
                    .function_symbols
                    .values()
                    .find(|sig| sig.source.name.name == name.name)
                    .map(|sig| Type::Function {
                        params: sig.params.clone(),
                        return_type: Box::new(sig.return_type.clone()),
                    })
                    .unwrap_or(Type::Unknown),
                ast::ExpressionKind::StructLiteral { path, .. } => Type::Named {
                    path: path.iter().map(|name| name.name.clone()).collect(),
                    generics: Vec::new(),
                },
                _ => Type::Unknown,
            };
        }
        let expected_signature = match expected {
            Some(Type::Function { params, return_type }) => Some((params, return_type.as_ref())),
            _ => None,
        };
        // An unknown expected return (a method's own type parameter, as in
        // `map`'s `Out`) is decided by the body.
        let expected_return = expected_signature
            .map(|(_, result)| result)
            .filter(|result| !matches!(result, Type::Unknown));
        let captures = self.listed_captures(parameters, listed);
        let before = self.errors.len();
        let outer_return = self.current_return.take();
        let outer_defer = std::mem::replace(&mut self.defer_depth, 0);
        let outer_loops = std::mem::replace(&mut self.loop_depth, 0);
        self.current_return = expected_return.cloned();
        self.lambdas.frames.push(CaptureFrame {
            scope_start: self.scopes.len(),
            captures,
            occurrences: HashMap::default(),
            implicit_moves: HashSet::default(),
            returns: Vec::new(),
        });
        self.push_scope();
        let mut resolved_parameters = Vec::new();
        // `(&x)` copies a Copy value out of its argument: the generated
        // function takes the argument under a fresh name and its body starts
        // by binding `x` to the value.
        let mut copied_parameters: Vec<(String, Type, String, Option<bool>)> = Vec::new();
        for (index, parameter) in parameters.iter().enumerate() {
            let contextual = expected_signature.and_then(|(params, _)| params.get(index)).cloned();
            let mut ty = parameter
                .type_annotation
                .as_ref()
                .map(|ty| self.type_from_ast(ty))
                .or(contextual)
                .unwrap_or_else(|| {
                    self.error(
                        msg::lambda_parameter_needs_type(&parameter.name.name),
                        parameter.span,
                    );
                    Type::Unknown
                });
            let mut binding = None;
            if parameter.mode == ast::LambdaParameterMode::Shared
                && parameter.type_annotation.is_none()
                && !matches!(ty, Type::Unknown)
            {
                let value = match &ty {
                    Type::Reference { inner, .. } => inner.as_ref().clone(),
                    other => other.clone(),
                };
                if self.type_is_copy(&value) {
                    binding = Some(value);
                } else if !matches!(ty, Type::Reference { .. }) {
                    self.error(
                        msg::lambda_reference_pattern_needs_copy(&parameter.name.name, &value),
                        parameter.span,
                    );
                }
            } else if matches!(
                parameter.mode,
                ast::LambdaParameterMode::Shared | ast::LambdaParameterMode::Mutable
            ) {
                let mutable = parameter.mode == ast::LambdaParameterMode::Mutable;
                if parameter.type_annotation.is_some() || !matches!(ty, Type::Reference { .. }) {
                    ty = Type::Reference { is_mutable: mutable, inner: Box::new(ty) };
                }
            }
            let bound_ty = binding.clone().unwrap_or_else(|| ty.clone());
            self.bind(&parameter.name.name, bound_ty.clone(), true, parameter.span);
            self.expr_types
                .insert((parameter.name.span.start, parameter.name.span.end), bound_ty.to_string());
            let mut parameter_name = parameter.name.clone();
            if let Some(value) = binding {
                parameter_name.name = format!("__silver_copy_{}", parameter.name.name);
                copied_parameters.push((
                    parameter.name.name.clone(),
                    value,
                    parameter_name.name.clone(),
                    match &ty {
                        Type::Reference { is_mutable, .. } => Some(*is_mutable),
                        _ => None,
                    },
                ));
            }
            resolved_parameters.push(ast::Parameter {
                name: parameter_name,
                param_type: ty.to_ast(),
                is_mutable: true,
                is_variadic: false,
                span: parameter.span,
            });
        }
        self.check_block(body);
        self.pop_scope();
        let Some(frame) = self.lambdas.frames.pop() else {
            return Type::Unknown;
        };
        self.check_captures(&frame, self.errors.len() > before, span);
        self.current_return = outer_return;
        self.defer_depth = outer_defer;
        self.loop_depth = outer_loops;
        let return_type = if frame.returns.is_empty() {
            Type::Unit
        } else {
            expected_return
                .cloned()
                .or_else(|| frame.returns.first().cloned())
                .unwrap_or(Type::Unit)
        };
        let return_type = if Self::is_void_like(&return_type) {
            Type::Primitive(ast::PrimitiveType::Void)
        } else {
            return_type
        };
        for returned in &frame.returns {
            if !self.is_assignable(&return_type, returned)
                && !self.is_implicitly_castable(returned, &return_type)
            {
                self.error(msg::return_type_mismatch(&return_type, returned), span);
            }
        }
        let parameter_types: Vec<_> = resolved_parameters
            .iter()
            .map(|parameter| Type::from_ast(&parameter.param_type))
            .collect();
        let mut name =
            format!("{}{}_{}", crate::semantic::LAMBDA_TYPE_PREFIX, span.file, span.start);
        if span.expansion != 0 {
            name = format!("{name}_m{}", span.expansion);
        }
        while self.functions.contains_key(&name) || self.known_types.contains(&name) {
            name.push('_');
        }
        let mut lowered_body = body.clone();
        let mut constants = BTreeMap::new();
        visit::expressions_in_block(&mut lowered_body, &mut |expression| {
            replace_checked(&self.lambdas.replacements, expression);
            if let ast::ExpressionKind::Identifier(name) = expression.kind.as_mut()
                && let Some(constant) = self.lambdas.constant_uses.get(&key(expression.span))
            {
                let declared = format!("__silver_const_{}", name.name);
                constants.entry(declared.clone()).or_insert_with(|| constant.clone());
                name.name = declared;
            }
        });
        if Self::is_void_like(&return_type) {
            normalize_void_returns(&mut lowered_body);
        }
        for (position, (name, value, source, through_reference)) in
            copied_parameters.into_iter().enumerate()
        {
            let mut initializer = variable(&source, span);
            if let Some(is_mutable) = through_reference {
                let reference = Type::Reference { is_mutable, inner: Box::new(value.clone()) };
                initializer.ty.set(reference.to_ast());
                initializer = dereference(initializer, span, &value);
            }
            initializer.ty.set(value.to_ast());
            let binding = binding_statement(&name, &value, initializer, true, span);
            lowered_body.statements.insert(position, binding);
        }
        for (name, value) in constants {
            let ty = value.ty.get().map_or(Type::Unknown, |ty| Type::from_ast(&ty));
            lowered_body.statements.insert(0, binding_statement(&name, &ty, value, false, span));
        }
        if frame.captures.is_empty() {
            let function = ast::FunctionItem {
                name: identifier(&name, span),
                generics: None,
                is_variadic: false,
                parameters: resolved_parameters,
                return_type: Some(return_type.to_ast()),
                body: lowered_body,
            };
            let mut symbols = std::mem::take(&mut self.lambdas.symbols);
            self.collect_function_item(
                &function,
                false,
                false,
                ast::Visibility::Private,
                &mut symbols,
            );
            self.lambdas.symbols = symbols;
            self.lambdas.items.push(item(ast::ItemKind::Function(function), span));
            self.lambdas.replacements.insert(key(span), variable(&name, span));
            return Type::Function { params: parameter_types, return_type: Box::new(return_type) };
        }
        if matches!(expected, Some(Type::Function { .. }))
            && !self.lambdas.callable_arguments.contains(&key(span))
        {
            self.error(msg::CAPTURING_LAMBDA_NOT_FUNCTION_POINTER, span);
            return Type::Unknown;
        }
        let captures = frame.captures;
        // A `copy` or `&` capture is only read, or the list is an error already.
        let access = captures
            .iter()
            .filter(|capture| {
                !matches!(capture.mode(), ast::CaptureMode::Copy | ast::CaptureMode::Shared)
            })
            .map(|capture| capture.access)
            .max()
            .unwrap_or(Access::Shared);
        let closure_type = Type::Named { path: vec![name.clone()], generics: Vec::new() };
        let mut fields = Vec::new();
        let mut initializers = Vec::new();
        let mut replacements = HashMap::default();
        let mut body_names: HashSet<_> =
            parameters.iter().map(|parameter| parameter.name.name.clone()).collect();
        visit::expressions_in_block(&mut lowered_body, &mut |expression| {
            if let ast::ExpressionKind::Identifier(name) = expression.kind.as_ref() {
                body_names.insert(name.name.clone());
            }
        });
        let mut environment_name = format!("{name}_env");
        while body_names.contains(&environment_name) {
            environment_name.push('_');
        }
        for capture in captures {
            let capture_name = capture.name.clone();
            let mode = capture.mode();
            let is_mutable = mode == ast::CaptureMode::Mutable;
            // `&r` of a reference `r` is a reborrow, not a reference to a reference.
            let (by_value, ty) = match (&capture.ty, mode) {
                (_, ast::CaptureMode::Copy | ast::CaptureMode::Move) => (true, capture.ty.clone()),
                (Type::Reference { inner, is_mutable: true }, ast::CaptureMode::Shared) => {
                    (true, Type::Reference { is_mutable, inner: inner.clone() })
                }
                (Type::Reference { .. }, _) => (true, capture.ty.clone()),
                _ => (false, Type::Reference { is_mutable, inner: Box::new(capture.ty.clone()) }),
            };
            fields.push(ast::Field {
                name: identifier(&capture_name, capture.span),
                field_type: ty.to_ast(),
                visibility: ast::Visibility::Private,
                tags: HashMap::default(),
                span: capture.span,
            });
            // The lowered nodes get the capture's types (#179); the
            // environment variable is typed once its type is known below.
            let source = variable(&capture_name, capture.span);
            source.ty.set(capture.ty.to_ast());
            let value_kind = if mode == ast::CaptureMode::Move {
                ast::ExpressionKind::Move(Box::new(source))
            } else if ty == capture.ty {
                *source.kind
            } else {
                let place = match &ty {
                    Type::Reference { inner, .. } if by_value => {
                        dereference(source, capture.span, inner)
                    }
                    _ => source,
                };
                ast::ExpressionKind::Reference { is_mutable, expression: Box::new(place) }
            };
            initializers.push(ast::FieldInit {
                name: identifier(&capture_name, capture.span),
                value: typed(value_kind, capture.span, &ty),
            });
            let field = ast::ExpressionKind::FieldAccess {
                object: Box::new(variable(&environment_name, span)),
                field: identifier(&capture_name, capture.span),
            };
            let mut access = typed(field, capture.span, &ty);
            if !by_value {
                access = dereference(access, capture.span, &capture.ty);
            }
            replacements.insert(capture_name, access);
        }
        visit::expressions_in_block(&mut lowered_body, &mut |expression| {
            if matches!(expression.kind.as_ref(), ast::ExpressionKind::Identifier(_))
                && let Some(name) = frame.occurrences.get(&key(expression.span))
                && let Some(replacement) = replacements.get(name)
            {
                let span = expression.span;
                *expression = replacement.clone();
                expression.span = span;
            }
            if frame.implicit_moves.contains(&key(expression.span)) {
                *expression.kind = ast::ExpressionKind::Move(Box::new(expression.clone()));
            }
        });
        let receiver_type = if access == Access::Owned {
            closure_type.clone()
        } else {
            Type::Reference {
                is_mutable: access == Access::Mutable,
                inner: Box::new(closure_type.clone()),
            }
        };
        visit::expressions_in_block(&mut lowered_body, &mut |expression| {
            if let ast::ExpressionKind::Identifier(identifier) = expression.kind.as_ref()
                && identifier.name == environment_name
                && !expression.ty.is_set()
            {
                expression.ty.set(receiver_type.to_ast());
            }
        });
        resolved_parameters.insert(
            0,
            ast::Parameter {
                name: identifier(&environment_name, span),
                param_type: receiver_type.to_ast(),
                is_mutable: true,
                is_variadic: false,
                span,
            },
        );
        let method = ast::ImplFunction {
            name: identifier("__call", span),
            generics: None,
            is_variadic: false,
            parameters: resolved_parameters,
            return_type: Some(return_type.to_ast()),
            body: lowered_body,
            visibility: ast::Visibility::Private,
            method_kind: if access == Access::Owned {
                ast::MethodKind::InstanceValue
            } else {
                ast::MethodKind::InstancePointer { is_mutable: access == Access::Mutable }
            },
            attributes: Vec::new(),
            body_bounds: Vec::new(),
            span,
        };
        let implementation = ast::ImplItem {
            generics: None,
            trait_ref: None,
            self_type: closure_type.to_ast(),
            items: vec![ast::ImplItemKind::Function(Box::new(method.clone()))],
        };
        let definition = ast::StructItem { name: identifier(&name, span), generics: None, fields };
        self.known_types.insert(name.clone());
        self.struct_defs.insert(
            name.clone(),
            StructDef {
                type_params: Vec::new(),
                field_order: definition.fields.iter().map(|f| f.name.name.clone()).collect(),
                fields: definition
                    .fields
                    .iter()
                    .map(|field| (field.name.name.clone(), Type::from_ast(&field.field_type)))
                    .collect(),
                private_fields: HashMap::default(),
                // Captures are checked field by field.
                thread_safe: false,
                packed: false,
                aligned: false,
                module: None,
            },
        );
        let field_types: Vec<_> =
            definition.fields.iter().map(|field| Type::from_ast(&field.field_type)).collect();
        let layout =
            struct_layout(&self.type_ctx, &field_types, &crate::types::StructAttributes::default());
        self.type_ctx.register_named(&[name.clone()], layout);
        let symbol = self.lambdas.symbols.intern(method_declaration(&implementation, &method));
        self.method_symbols.insert(
            symbol,
            MethodSig {
                params: method
                    .parameters
                    .iter()
                    .map(|param| Type::from_ast(&param.param_type))
                    .collect(),
                return_type,
                type_params: Vec::new(),
                owner: closure_type.clone(),
                bounds: Vec::new(),
                source_impl: Rc::new(implementation.clone()),
                source_method: Rc::new(method),
            },
        );
        self.methods.insert((name.clone(), "__call".to_string()), vec![symbol]);
        self.lambdas.callable_types.insert(name.clone());
        self.lambdas.items.push(item(ast::ItemKind::Struct(definition), span));
        self.lambdas.items.push(item(ast::ItemKind::Impl(implementation), span));
        let closure = ast::ExpressionKind::StructLiteral {
            path: vec![identifier(&name, span)],
            fields: initializers,
        };
        self.lambdas.replacements.insert(key(span), expression(closure, span));
        closure_type
    }

    /// The captures that the list of a lambda names, which are uses of them in the
    /// function around it.
    fn listed_captures(
        &mut self,
        parameters: &[ast::LambdaParameter],
        listed: &[ast::LambdaCapture],
    ) -> Vec<Capture> {
        let mut captures: Vec<Capture> = Vec::new();
        for capture in listed {
            let Some(name) = capture.name() else {
                self.error(msg::CAPTURE_IS_A_NAME, capture.span);
                continue;
            };
            let local = self.binding_scope(&name.name);
            let is_constant = local.as_ref().is_some_and(|(scope, _)| {
                self.lambdas.constants.get(*scope).is_some_and(|all| all.contains_key(&name.name))
            });
            let Some((_, ty)) = local.filter(|_| !is_constant) else {
                if is_constant || self.lookup_type(&name.name).is_some() {
                    self.error(msg::capture_needless(&name.name), capture.span);
                }
                continue;
            };
            let is_taken = captures.iter().any(|known| known.name == name.name)
                || parameters.iter().any(|parameter| parameter.name.name == name.name);
            if is_taken {
                self.error(msg::capture_repeated(&name.name), capture.span);
                continue;
            }
            self.check_expr(&capture.value, None);
            let access = match capture.mode {
                ast::CaptureMode::Copy | ast::CaptureMode::Shared => Access::Shared,
                ast::CaptureMode::Mutable => Access::Mutable,
                ast::CaptureMode::Move => Access::Owned,
            };
            self.demand_capture(&capture.value, access);
            captures.push(Capture {
                name: name.name.clone(),
                ty,
                listed: Some(capture.mode),
                span: name.span,
                access: Access::Shared,
                accessed_at: capture.span,
            });
        }
        captures
    }

    /// Compares what the body of the lambda at `span` did with what its list says.
    fn check_captures(&mut self, frame: &CaptureFrame, has_errors: bool, span: Span) {
        use ast::CaptureMode as Mode;
        for capture in &frame.captures {
            let name = &capture.name;
            let is_copy = self.type_is_copy(&capture.ty);
            let Some(mode) = capture.listed else {
                // The lambda around this one misses the same use.
                if self.lambdas.unlisted.iter().any(|known| known.name.span == capture.span) {
                    continue;
                }
                self.lambdas.unlisted.push(Unlisted {
                    name: identifier(name, capture.span),
                    access: capture.access,
                    is_copy,
                    lambda: span,
                });
                continue;
            };
            let problem = match (mode, capture.access) {
                (Mode::Copy, _) if !is_copy => {
                    Some((msg::capture_copy_needs_copy(name, &capture.ty), capture.span))
                }
                (Mode::Copy, Access::Mutable) => {
                    Some((msg::capture_copy_is_read_only(name), capture.accessed_at))
                }
                (Mode::Shared, Access::Mutable) => {
                    Some((msg::capture_borrow_is_read_only(name), capture.accessed_at))
                }
                (Mode::Shared | Mode::Mutable, Access::Owned) => {
                    Some((msg::capture_borrow_keeps_value(name), capture.accessed_at))
                }
                _ if !has_errors && !frame.occurrences.values().any(|used| used == name) => {
                    Some((msg::capture_unused(name), capture.span))
                }
                _ => None,
            };
            if let Some((message, span)) = problem {
                self.error(message, span);
            }
        }
    }

    /// Reports the locals that the lambdas of `body` use and do not list.
    pub(super) fn report_unlisted_captures(&mut self, body: &ast::Block) {
        for unlisted in std::mem::take(&mut self.lambdas.unlisted) {
            let Unlisted { name, access, is_copy, lambda } = unlisted;
            let is_used_after = LaterUse::find(&name.name, lambda, body);
            let name_text = &name.name;
            let advice = match access {
                _ if !is_used_after => msg::capture_with("move ", name_text),
                Access::Mutable => msg::capture_with("&mut ", name_text),
                Access::Owned => msg::capture_clone(name_text),
                Access::Shared if is_copy => msg::capture_with("copy ", name_text),
                Access::Shared => msg::capture_with("&", name_text),
            };
            self.error(msg::capture_missing(name_text, &advice), name.span);
        }
    }

    /// The type of a local that `local` declares with the function type `declared` and a
    /// lambda, as in `i64 add(i64) = (x) [copy n] => x + n;`. A lambda that captures keeps
    /// its own type.
    pub(super) fn declared_lambda(
        &mut self,
        local: &ast::LetStatement,
        value: &ast::Expression,
        declared: &Type,
    ) -> Option<Type> {
        // Only this form writes the name inside its type. An alias for a function pointer
        // stays one.
        let name = local.pattern.span;
        let holds_name = local.type_annotation.as_ref().is_some_and(|ty| {
            matches!(*ty.kind, ast::TypeKind::Function(_))
                && ty.span.start <= name.start
                && name.end <= ty.span.end
        });
        let ast::ExpressionKind::Lambda { parameters, .. } = value.kind.as_ref() else {
            return None;
        };
        if !holds_name || local.is_static {
            return None;
        }
        if let Type::Function { params, .. } = declared
            && params.len() != parameters.len()
        {
            self.error(msg::lambda_parameter_count(params.len(), parameters.len()), value.span);
            return Some(declared.clone());
        }
        self.allow_capturing_argument(value.span);
        let lambda = self.check_expr(value, Some(declared));
        if !self.lambdas.frames.is_empty() && !self.type_is_copy(&lambda) {
            self.consume_capture(value);
        }
        if let Some((signature, _)) = self.callable_signature(&lambda)
            && !self.is_assignable(declared, &signature)
        {
            self.error(msg::type_mismatch(declared, &signature), value.span);
            return Some(declared.clone());
        }
        Some(if matches!(lambda, Type::Named { .. }) { lambda } else { declared.clone() })
    }

    /// Lets the lambda at `span` capture although its context gives it a
    /// function type: the context is a callable bound (#217).
    pub(super) fn allow_capturing_argument(&mut self, span: Span) {
        self.lambdas.callable_arguments.insert(key(span));
    }

    /// The call signature of a value of type `ty`, as a function type, and
    /// whether it can be called only once. Function values and lambda types
    /// are callable; anything else is not.
    pub(super) fn callable_signature(&self, ty: &Type) -> Option<(Type, bool)> {
        match ty {
            Type::Function { .. } => Some((ty.clone(), false)),
            Type::Named { path, generics } if generics.is_empty() && path.len() == 1 => {
                let name = &path[0];
                if !self.lambdas.callable_types.contains(name) {
                    return None;
                }
                let symbol = self.methods.get(&(name.clone(), "__call".to_string()))?.first()?;
                let signature = self.method_symbols.get(symbol)?;
                let once =
                    matches!(signature.source_method.method_kind, ast::MethodKind::InstanceValue);
                Some((
                    Type::Function {
                        params: signature.params.iter().skip(1).cloned().collect(),
                        return_type: Box::new(signature.return_type.clone()),
                    },
                    once,
                ))
            }
            _ => None,
        }
    }

    /// Whether a value of type `ty` holds a lambda that borrows captures,
    /// and whether any of those borrows is mutable: `Some(false)` for shared
    /// borrows only. A call that takes such a lambda and returns it inside
    /// its result (`map` returning `MapIter<.., F>`) passes the borrows on
    /// to the result (#217).
    pub(super) fn lambda_borrows_in(&self, ty: &Type) -> Option<bool> {
        let mut found: Option<bool> = None;
        self.collect_lambda_borrows(ty, &mut found, 0);
        found
    }

    fn collect_lambda_borrows(&self, ty: &Type, found: &mut Option<bool>, depth: usize) {
        if depth > 32 {
            return;
        }
        match ty {
            Type::Named { path, generics } => {
                if generics.is_empty()
                    && path.len() == 1
                    && self.lambdas.callable_types.contains(&path[0])
                    && let Some(definition) = self.struct_defs.get(&path[0])
                {
                    for field in definition.fields.values() {
                        if let Type::Reference { is_mutable, .. } = field {
                            *found = Some(found.unwrap_or(false) || *is_mutable);
                        }
                    }
                }
                for generic in generics {
                    self.collect_lambda_borrows(generic, found, depth + 1);
                }
            }
            Type::Reference { inner, .. } | Type::Pointer { inner, .. } => {
                self.collect_lambda_borrows(inner, found, depth + 1);
            }
            _ => {}
        }
    }

    pub(super) fn check_lambda_call(
        &mut self,
        function: &ast::Expression,
        arguments: &[ast::Expression],
        span: Span,
        checked_callee: Option<&Type>,
    ) -> Option<Type> {
        let ty = match function.kind.as_ref() {
            ast::ExpressionKind::Identifier(name) => self.lookup_type(&name.name)?,
            _ => checked_callee?.clone(),
        };
        let Type::Named { path, .. } = &ty else {
            return None;
        };
        if !path.last().is_some_and(|name| self.lambdas.callable_types.contains(name)) {
            return None;
        }
        let method_call = ast::ExpressionKind::MethodCall {
            receiver: Box::new(function.clone()),
            method: identifier("__call", span),
            arguments: arguments.to_vec(),
        };
        let call = expression(method_call, span);
        let result = self.check_expr(&call, None);
        self.lambdas.replacements.insert(key(span), call);
        Some(result)
    }

    /// Materialize checked lambdas before ownership analysis and code generation.
    pub fn lower_lambdas(&mut self, program: &mut ast::Program) {
        if self.lambdas.replacements.is_empty() {
            return;
        }
        program.items.append(&mut self.lambdas.items);
        let mut changed = true;
        while changed {
            changed = false;
            visit::expressions_in_program(program, &mut |expression| {
                changed |= replace_checked(&self.lambdas.replacements, expression);
            });
        }
    }
}

/// Puts the generated code in place of a checked lambda or lambda call.
fn replace_checked(
    replacements: &HashMap<ExprKey, ast::Expression>,
    expression: &mut ast::Expression,
) -> bool {
    if !matches!(
        expression.kind.as_ref(),
        ast::ExpressionKind::Lambda { .. } | ast::ExpressionKind::Call { .. }
    ) {
        return false;
    }
    let Some(replacement) = replacements.get(&key(expression.span)) else {
        return false;
    };
    // The replacement stands for the checked lambda or call, so it keeps that
    // expression's resolved type (#179).
    let checked = expression.ty.get();
    *expression = replacement.clone();
    if !expression.ty.is_set()
        && let Some(ty) = checked
    {
        expression.ty.set(ty);
    }
    true
}

fn normalize_void_returns(body: &mut ast::Block) {
    fn normalize_block(block: &mut ast::Block) {
        for statement in &mut block.statements {
            if matches!(statement.kind, ast::StatementKind::Return(Some(_))) {
                let old = std::mem::replace(&mut statement.kind, ast::StatementKind::Return(None));
                if let ast::StatementKind::Return(Some(expression)) = old {
                    statement.kind = ast::StatementKind::Block(ast::Block {
                        statements: vec![
                            ast::Statement {
                                span: expression.span,
                                kind: ast::StatementKind::Expression(expression),
                            },
                            ast::Statement {
                                span: statement.span,
                                kind: ast::StatementKind::Return(None),
                            },
                        ],
                        span: statement.span,
                    });
                }
            }
        }
    }
    visit::expressions_in_block(body, &mut |expression| match expression.kind.as_mut() {
        ast::ExpressionKind::Block(block)
        | ast::ExpressionKind::While { body: block, .. }
        | ast::ExpressionKind::ForIn { body: block, .. }
        | ast::ExpressionKind::For { body: block, .. } => normalize_block(block),
        ast::ExpressionKind::If { then_branch, else_branch, .. } => {
            normalize_block(then_branch);
            if let Some(block) = else_branch {
                normalize_block(block);
            }
        }
        _ => {}
    });
    normalize_block(body);
}

/// The part of a function in which a local exists.
#[derive(Clone, Copy)]
enum Extent<'a> {
    Block(&'a ast::Block),
    /// A loop or a `match` that declares it.
    Expression(&'a ast::Expression),
}

/// Finds the innermost extent of a local `name` that a lambda is in.
struct Declaration<'a, 'ast> {
    name: &'a str,
    lambda: Span,
    extent: Extent<'ast>,
}

fn holds(span: Span, lambda: Span) -> bool {
    span.file == lambda.file && span.start <= lambda.start && lambda.end <= span.end
}

fn binds(pattern: &ast::Pattern, name: &str) -> bool {
    let mut names = Vec::new();
    pattern_names(pattern, &mut names);
    names.iter().any(|found| found.name == name)
}

impl<'ast> visit::Visit<'ast> for Declaration<'_, 'ast> {
    fn block(&mut self, block: &'ast ast::Block) {
        let declares = |statement: &ast::Statement| {
            statement.span.start < self.lambda.start
                && matches!(&statement.kind, ast::StatementKind::Let(local)
                    if binds(&local.pattern, self.name))
        };
        if holds(block.span, self.lambda) && block.statements.iter().any(declares) {
            self.extent = Extent::Block(block);
        }
        visit::walk_block(self, block);
    }

    fn expression(&mut self, expression: &'ast ast::Expression) {
        let declares = match expression.kind.as_ref() {
            ast::ExpressionKind::ForIn { binding, .. } => binding.name == self.name,
            ast::ExpressionKind::Match { arms, .. } => arms
                .iter()
                .any(|arm| holds(arm.body.span, self.lambda) && binds(&arm.pattern, self.name)),
            _ => false,
        };
        if declares && holds(expression.span, self.lambda) {
            self.extent = Extent::Expression(expression);
        }
        visit::walk_expression(self, expression);
    }
}

/// Whether a function can use a local again after it made a lambda.
struct LaterUse<'a> {
    name: &'a str,
    lambda: Span,
    in_defer: bool,
    found: bool,
}

impl<'a> LaterUse<'a> {
    fn find(name: &'a str, lambda: Span, body: &ast::Block) -> bool {
        let mut declaration = Declaration { name, lambda, extent: Extent::Block(body) };
        visit::Visit::block(&mut declaration, body);
        let mut search = Self { name, lambda, in_defer: false, found: false };
        match declaration.extent {
            Extent::Block(block) => visit::walk_block(&mut search, block),
            Extent::Expression(expression) => visit::walk_expression(&mut search, expression),
        }
        search.found
    }
}

impl<'ast> visit::Visit<'ast> for LaterUse<'_> {
    fn statement(&mut self, statement: &'ast ast::Statement) {
        let outer = self.in_defer;
        self.in_defer |= matches!(statement.kind, ast::StatementKind::Defer(_));
        visit::walk_statement(self, statement);
        self.in_defer = outer;
    }

    fn expression(&mut self, expression: &'ast ast::Expression) {
        use ast::ExpressionKind as E;
        match expression.kind.as_ref() {
            E::Identifier(name) if name.name == self.name => {
                self.found |= self.in_defer || name.span.start >= self.lambda.end;
            }
            // The next turn of a loop makes the lambda again.
            E::While { .. } | E::For { .. } | E::ForIn { .. }
                if holds(expression.span, self.lambda) =>
            {
                self.found = true;
            }
            _ => visit::walk_expression(self, expression),
        }
    }
}
