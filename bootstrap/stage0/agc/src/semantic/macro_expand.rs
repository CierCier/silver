//! Native Silver Macro System.
//!
//! Provides compile-time macro expansion and comptime evaluation.
//! Macros are defined with native Silver function syntax:
//!   `macro T id(args...) { ... }` or `macro id(args...) { ... }`
//! and invoked with `@id(args...)`.
//!
//! Supports:
//! - Comptime evaluation / constant folding for literals and pure computations.
//! - AST expansion and inlining for expressions and statements.
//! - Typed variadics `T... args` with `.len` introspection, indexing, and `for (x in args)` loop unrolling.
//! - Macro hygiene for local variables declared with `let`.
//! - Nested / recursive macro expansion to fixpoint.

use std::sync::atomic::{AtomicUsize, Ordering};
use rustc_hash::FxHashMap as HashMap;

use crate::lexer::Span;
use crate::diagnostics::messages as msg;
use crate::semantic::analyzer::SemanticError;
use crate::parser::visit::{
    self, VisitMut, walk_expression_mut, walk_item_mut, walk_statement_mut, walk_type_mut,
};
use crate::parser::ast::{
    self, BinaryOperator, Block, Expression, ExpressionKind, Identifier, InitializerItem, Item,
    ItemKind, Literal, MacroArg, MacroDef, PatternKind, Statement, StatementKind,
    UnaryOperator,
};

static MACRO_COUNTER: AtomicUsize = AtomicUsize::new(1);

const MAX_EXPANSION_DEPTH: usize = 128;

/// Expands all user-defined macros throughout the program.
struct MacroContext<'a> {
    macro_table: &'a HashMap<String, MacroDef>,
    struct_defs: &'a HashMap<String, ast::StructItem>,
    ret_type: Option<ast::Type>,
    scope_types: HashMap<String, ast::Type>,
    fn_signatures: HashMap<String, Vec<ast::Type>>,
    /// The type wanted of the next expression walked.
    expected: Option<ast::Type>,
    depth: usize,
    errors: Vec<SemanticError>,
}

/// Expands all user-defined macros throughout the program.
pub fn expand_macros_in_program(program: &mut ast::Program) -> Vec<SemanticError> {
    let mut macro_table: HashMap<String, MacroDef> = HashMap::default();
    let mut struct_defs: HashMap<String, ast::StructItem> = HashMap::default();
    let mut fn_signatures: HashMap<String, Vec<ast::Type>> = HashMap::default();

    for item in &program.items {
        match &item.kind {
            ItemKind::Macro(def) => {
                macro_table.insert(def.name.name.clone(), def.clone());
            }
            ItemKind::Struct(s) => {
                struct_defs.insert(s.name.name.clone(), s.clone());
            }
            ItemKind::Function(func) => {
                let params = func.parameters.iter().map(|p| p.param_type.clone()).collect();
                fn_signatures.insert(func.name.name.clone(), params);
            }
            ItemKind::Impl(impl_item) => {
                for member in &impl_item.items {
                    if let ast::ImplItemKind::Function(func) = member {
                        let params = func.parameters.iter().map(|p| p.param_type.clone()).collect();
                        fn_signatures.insert(func.name.name.clone(), params);
                    }
                }
            }
            _ => {}
        }
    }

    if macro_table.is_empty() {
        return Vec::new();
    }

    let mut ctx = MacroContext {
        macro_table: &macro_table,
        struct_defs: &struct_defs,
        ret_type: None,
        scope_types: HashMap::default(),
        expected: None,
        depth: 0,
        fn_signatures,
        errors: Vec::new(),
    };

    program.items.iter_mut().for_each(|item| ctx.item(item));
    ctx.errors
}

/// Folds `@cfg` in `macros` and `program` and expands `macros` in items
/// parsed apart from the program that defines them, such as the published
/// templates of an imported module.
pub fn expand_imported_macros(
    macros: &[Item],
    program: &mut ast::Program,
    cfg: &crate::cfg::CfgSet,
) -> Vec<SemanticError> {
    if macros.is_empty() {
        crate::semantic::cfg_hook::fold_and_prune(program, cfg);
        return Vec::new();
    }
    program.items.splice(0..0, macros.iter().cloned());
    crate::semantic::cfg_hook::fold_and_prune(program, cfg);
    let errors = expand_macros_in_program(program);
    program.items.drain(..macros.len());
    errors
}

impl MacroContext<'_> {
    fn expect(&mut self, expression: &mut Expression, ty: Option<ast::Type>) {
        self.expected = ty;
        self.expression(expression);
    }

    /// Runs `walk` with `parameters` in scope and `return_type` wanted by `return`.
    fn scoped<'p>(
        &mut self,
        parameters: impl Iterator<Item = (&'p Identifier, Option<&'p ast::Type>)>,
        return_type: Option<ast::Type>,
        walk: impl FnOnce(&mut Self),
    ) {
        let previous_return = std::mem::replace(&mut self.ret_type, return_type);
        let previous_scope = self.scope_types.clone();
        for (name, ty) in parameters {
            if let Some(ty) = ty {
                self.scope_types.insert(name.name.clone(), ty.clone());
            }
        }
        walk(self);
        self.ret_type = previous_return;
        self.scope_types = previous_scope;
    }

    fn initializer(&mut self, items: &mut [InitializerItem], expected: Option<&ast::Type>) {
        let kind = expected.map(|ty| ty.kind.as_ref());
        let (name, type_args) = match kind {
            Some(ast::TypeKind::Named(named)) => (named.path.last(), named.generics.as_deref()),
            Some(ast::TypeKind::Generic(generic)) => (Some(&generic.name), Some(generic.args.as_slice())),
            _ => (None, None),
        };
        let definition = name.and_then(|name| self.struct_defs.get(&name.name));
        for (position, item) in items.iter_mut().enumerate() {
            let (index, field, value) = match item {
                InitializerItem::Positional(value) => (None, None, value),
                InitializerItem::Field { name, value } => (None, Some(&name.name), value),
                InitializerItem::Index { index, value } => (Some(index), None, value),
            };
            let indexed = index.is_some();
            if let Some(index) = index {
                self.expression(index);
            }
            let wanted = match (definition, kind) {
                (Some(definition), _) if !indexed => {
                    let field = match field {
                        Some(name) => definition.fields.iter().find(|field| &field.name.name == name),
                        None => definition.fields.get(position),
                    };
                    field.map(|field| field_type(definition, type_args, field))
                }
                (Some(_), _) => None,
                (None, Some(ast::TypeKind::Array(array))) => Some((*array.element_type).clone()),
                (None, Some(ast::TypeKind::Slice(slice))) => Some((*slice.element_type).clone()),
                (None, Some(ast::TypeKind::Tuple(types))) if !indexed => types.get(position).cloned(),
                _ => None,
            };
            self.expect(value, wanted);
        }
    }

    /// Replaces a call of a user macro with its expansion.
    fn invoke(&mut self, expr: &mut Expression, expected: Option<ast::Type>) {
        let ExpressionKind::MacroCall { name, args } = expr.kind.as_ref() else {
            return;
        };
        let Some(def) = self.macro_table.get(&name.name) else {
            return;
        };
        let mut type_args: Vec<ast::Type> = Vec::new();
        let mut call_args: Vec<Expression> = Vec::new();
        for argument in args {
            match argument {
                MacroArg::Type(ty) => type_args.push(ty.clone()),
                MacroArg::Expression(value) => call_args.push(value.clone()),
                _ => {}
            }
        }

        let variadic = def.parameters.last().is_some_and(|p| p.is_variadic);
        let fixed = def.parameters.len() - usize::from(variadic);
        let message = if def.parameters.iter().take(fixed).any(|p| p.is_variadic) {
            Some(msg::macro_variadic_must_be_last(&name.name))
        } else if call_args.len() < fixed || (!variadic && call_args.len() != fixed) {
            Some(msg::macro_arity(&name.name, fixed, variadic, call_args.len()))
        } else {
            None
        };
        if let Some(message) = message {
            self.errors.push(SemanticError { message, span: expr.span });
            return;
        }

        *expr = expand_macro_invocation(def, &type_args, &call_args, expected.as_ref(), expr.span);
        // Re-expand in case the macro returned another macro call
        self.depth += 1;
        self.expect(expr, expected);
        self.depth -= 1;
    }
}

impl VisitMut for MacroContext<'_> {
    fn function(
        &mut self,
        _generics: Option<&ast::Generics>,
        parameters: &mut [ast::Parameter],
        return_type: Option<&mut ast::Type>,
        body: Option<&mut Block>,
    ) {
        let parameters = parameters.iter().map(|p| (&p.name, Some(&p.param_type)));
        self.scoped(parameters, return_type.cloned(), |ctx| {
            body.into_iter().for_each(|body| ctx.block(body));
        });
    }

    fn item(&mut self, item: &mut Item) {
        if let ItemKind::GlobalVariable(global) = &mut item.kind {
            if let Some(value) = &mut global.initializer {
                self.expect(value, Some(global.var_type.clone()));
            }
        } else {
            // A macro's own body has no parameters in scope: it is typed where
            // it is expanded.
            if let ItemKind::Macro(definition) = &mut item.kind {
                self.block(&mut definition.body);
            } else {
                walk_item_mut(self, item);
            }
        }
    }

    fn block(&mut self, block: &mut Block) {
        if self.depth >= MAX_EXPANSION_DEPTH {
            return;
        }
        let mut statements = Vec::with_capacity(block.statements.len());
        for mut statement in block.statements.drain(..) {
            self.statement(&mut statement);
            // A macro call that expanded into a block is spliced into the
            // enclosing block.
            if let StatementKind::Expression(expr) = &statement.kind
                && let ExpressionKind::Block(inner) = expr.kind.as_ref()
            {
                statements.extend(inner.statements.clone());
                continue;
            }
            statements.push(statement);
        }
        block.statements = statements;
    }

    fn statement(&mut self, statement: &mut Statement) {
        if self.depth >= MAX_EXPANSION_DEPTH {
            return;
        }
        match &mut statement.kind {
            StatementKind::Block(block) => {
                let previous_scope = self.scope_types.clone();
                self.block(block);
                self.scope_types = previous_scope;
            }
            StatementKind::Let(binding) => {
                if let PatternKind::Identifier(name) = &binding.pattern.kind
                    && let Some(ty) = &binding.type_annotation
                {
                    self.scope_types.insert(name.name.clone(), ty.clone());
                }
                if let Some(value) = &mut binding.initializer {
                    self.expect(value, binding.type_annotation.clone());
                }
            }
            StatementKind::Return(Some(value)) => self.expect(value, self.ret_type.clone()),
            StatementKind::Defer(inner) => {
                self.depth += 1;
                self.statement(inner);
                self.depth -= 1;
            }
            _ => walk_statement_mut(self, statement),
        }
    }

    fn expression(&mut self, expr: &mut Expression) {
        let expected = self.expected.take();
        if self.depth >= MAX_EXPANSION_DEPTH {
            return;
        }
        let wanted = expected.as_ref().map(|ty| ty.kind.as_ref());
        match expr.kind.as_mut() {
            ExpressionKind::Lambda { parameters, body } => {
                let parameters = parameters.iter().map(|p| (&p.name, p.type_annotation.as_ref()));
                self.scoped(parameters, None, |ctx| ctx.block(body));
            }
            ExpressionKind::Binary { left, operator: BinaryOperator::Assign, right } => {
                let target = match left.kind.as_ref() {
                    ExpressionKind::Identifier(name) => self.scope_types.get(&name.name).cloned(),
                    _ => None,
                };
                self.expression(left);
                self.expect(right, target);
            }
            ExpressionKind::Unary { operand, .. }
            | ExpressionKind::Postfix { operand, .. }
            | ExpressionKind::Move(operand)
            | ExpressionKind::Launch(operand)
            | ExpressionKind::Wait(operand)
            | ExpressionKind::Comptime(operand)
            | ExpressionKind::Reference { expression: operand, .. } => self.expect(operand, expected),
            ExpressionKind::Cast { expression, target_type } => {
                self.expect(expression, Some((**target_type).clone()));
            }
            ExpressionKind::Call { function, arguments } => {
                self.expression(function);
                let parameters = match function.kind.as_ref() {
                    ExpressionKind::Identifier(name) => self.fn_signatures.get(&name.name).cloned(),
                    _ => None,
                };
                for (i, argument) in arguments.iter_mut().enumerate() {
                    self.expect(argument, parameters.as_ref().and_then(|p| p.get(i)).cloned());
                }
            }
            ExpressionKind::MethodCall { receiver, method, arguments } => {
                self.expression(receiver);
                let parameters = self.fn_signatures.get(&method.name).cloned();
                let count = arguments.len();
                for (i, argument) in arguments.iter_mut().enumerate() {
                    // A receiver parameter takes the first slot.
                    let wanted = parameters.as_ref().and_then(|p| p.get(i + usize::from(p.len() == count + 1)));
                    self.expect(argument, wanted.cloned());
                }
            }
            ExpressionKind::Ternary { condition, then_expr, else_expr } => {
                self.expression(condition);
                self.expect(then_expr, expected.clone());
                self.expect(else_expr, expected);
            }
            ExpressionKind::UnwrapOr { value, fallback } => {
                self.expression(value);
                self.expect(fallback, expected);
            }
            ExpressionKind::Match { expression, arms } => {
                self.expression(expression);
                for arm in arms {
                    if let Some(guard) = &mut arm.guard {
                        self.expression(guard);
                    }
                    self.expect(&mut arm.body, expected.clone());
                }
            }
            ExpressionKind::Array(items) => {
                let element = match wanted {
                    Some(ast::TypeKind::Array(array)) => Some(&array.element_type),
                    Some(ast::TypeKind::Slice(slice)) => Some(&slice.element_type),
                    _ => None,
                };
                for item in items {
                    self.expect(item, element.map(|ty| (**ty).clone()));
                }
            }
            ExpressionKind::Tuple(items) => {
                for (i, item) in items.iter_mut().enumerate() {
                    let element = match wanted {
                        Some(ast::TypeKind::Tuple(types)) => types.get(i).cloned(),
                        _ => None,
                    };
                    self.expect(item, element);
                }
            }
            ExpressionKind::Initializer { items } => self.initializer(items, expected.as_ref()),
            ExpressionKind::StructLiteral { path, fields } => {
                let definition = path.last().and_then(|name| self.struct_defs.get(&name.name));
                let type_args = match wanted {
                    Some(ast::TypeKind::Named(named)) => named.generics.as_deref(),
                    Some(ast::TypeKind::Generic(generic)) => Some(generic.args.as_slice()),
                    _ => None,
                };
                for field in fields {
                    let wanted = definition.and_then(|definition| {
                        let found = definition.fields.iter().find(|f| f.name.name == field.name.name)?;
                        Some(field_type(definition, type_args, found))
                    });
                    self.expect(&mut field.value, wanted);
                }
            }
            ExpressionKind::MacroCall { .. } => {
                walk_expression_mut(self, expr);
                self.invoke(expr, expected);
            }
            _ => walk_expression_mut(self, expr),
        }
    }
}

fn expansion_id(counter: usize) -> u32 {
    u32::try_from(counter + 1).unwrap_or(u32::MAX)
}

/// Marks a node copied by macro expansion so span-keyed analyses can tell
/// repeated copies of the same source apart.
fn tag_expansion(expression: &mut Expression, expansion: u32) {
    expression.span.expansion = expansion;
    if let ExpressionKind::Identifier(name) = expression.kind.as_mut() {
        name.span.expansion = expansion;
    }
}

fn tag_expansion_in_block(block: &mut Block, expansion: u32) {
    visit::expressions_in_block(block, &mut |expression| {
        tag_expansion(expression, expansion);
    });
}

/// Expands a single user macro invocation.
fn expand_macro_invocation(
    def: &MacroDef,
    type_args: &[ast::Type],
    args: &[Expression],
    expected: Option<&ast::Type>,
    call_span: Span,
) -> Expression {
    // Generic type substitution:
    let mut type_subst: HashMap<String, ast::Type> = HashMap::default();
    if let Some(generics) = &def.generics {
        let generic_names: Vec<String> = generics.params.iter().map(param_name).collect();

        // 1. Explicit type arguments have highest priority:
        for (i, name) in generic_names.iter().enumerate() {
            if i < type_args.len() {
                type_subst.insert(name.clone(), type_args[i].clone());
            }
        }

        // 2. Unify with expected return type if available:
        if let (Some(ret_ty), Some(exp_ty)) = (&def.return_type, expected) {
            unify_type(ret_ty, exp_ty, &generic_names, &mut type_subst);
        }

        // 3. Infer from call arguments for any remaining unmapped parameters:
        for name in &generic_names {
            if !type_subst.contains_key(name) {
                if let Some(inferred) = infer_generic_param_type(name, def, args) {
                    type_subst.insert(name.clone(), inferred);
                }
            }
        }
    }

    // Parameter matching:
    let mut param_subst: HashMap<String, Expression> = HashMap::default();
    let mut vararg_subst: Option<(String, Vec<Expression>)> = None;

    for (i, param) in def.parameters.iter().enumerate() {
        if param.is_variadic {
            let varargs = if i < args.len() {
                args[i..].to_vec()
            } else {
                Vec::new()
            };
            vararg_subst = Some((param.name.name.clone(), varargs));
            break;
        } else if i < args.len() {
            param_subst.insert(param.name.name.clone(), args[i].clone());
        }
    }

    // Macro hygiene: rename local `let` variables in the body to prevent collisions
    let macro_id = MACRO_COUNTER.fetch_add(1, Ordering::Relaxed);
    let mut hygiene_map: HashMap<String, String> = HashMap::default();
    collect_local_bindings_in_block(&def.body, &mut hygiene_map, macro_id);

    let mut body = def.body.clone();
    tag_expansion_in_block(&mut body, expansion_id(macro_id));
    Substitution { hygiene: hygiene_map, params: param_subst.clone(), varargs: vararg_subst.clone() }
        .block(&mut body);
    if !type_subst.is_empty() {
        SubstituteTypes(&type_subst).block(&mut body);
    }

    // Try compile-time evaluation if all arguments are constant
    let mut const_env: HashMap<String, ConstVal> = HashMap::default();
    for (param_name, expr) in &param_subst {
        if let Some(cval) = expr_to_const_val(expr) {
            const_env.insert(param_name.clone(), cval);
        }
    }
    if let Some(folded) = try_eval_const_block(&body, &const_env) {
        let expression = |kind| Expression { kind: Box::new(kind), span: call_span, ty: Default::default() };
        let literal = match folded {
            ConstVal::Negative(magnitude) => {
                return expression(ExpressionKind::Unary {
                    operator: UnaryOperator::Minus,
                    operand: Box::new(expression(ExpressionKind::Literal(Literal::Integer(magnitude as i128)))),
                });
            }
            ConstVal::Magnitude(m) => Literal::Integer(m as i128),
            ConstVal::Float(f) => Literal::Float(f),
            ConstVal::Complex(re, im) => Literal::Complex(re, im),
            ConstVal::Bool(b) => Literal::Bool(b),
            ConstVal::String(s) => Literal::String(s),
            ConstVal::Char(c) => Literal::Char(c),
        };
        return expression(ExpressionKind::Literal(literal));
    }

    // Convert if-else ending with returns to ternary if applicable, or return expr to expression stmt:
    if let Some(last) = body.statements.last_mut() {
        if let Some(ternary) = try_convert_if_to_ternary(last) {
            *last = Statement {
                kind: StatementKind::Expression(ternary),
                span: last.span,
            };
        } else if let StatementKind::Return(Some(ret_expr)) = &mut last.kind {
            *last = Statement {
                kind: StatementKind::Expression(ret_expr.clone()),
                span: ret_expr.span,
            };
        }
    }

    // Check if the body is a single expression:
    if body.statements.len() == 1 {
        if let StatementKind::Expression(expr) = &body.statements[0].kind {
            return expr.clone();
        }
    }

    Expression {
        kind: Box::new(ExpressionKind::Block(body)),
        span: call_span,
        ty: Default::default(),
    }
}

fn try_convert_if_to_ternary(stmt: &Statement) -> Option<Expression> {
    if let StatementKind::Expression(expr) = &stmt.kind {
        if let ExpressionKind::If {
            condition,
            then_branch,
            else_branch: Some(else_branch),
        } = expr.kind.as_ref()
        {
            let then_ret = match &then_branch.statements.last()?.kind {
                StatementKind::Return(Some(r)) => r.clone(),
                StatementKind::Expression(e) => e.clone(),
                _ => return None,
            };
            let else_ret = match &else_branch.statements.last()?.kind {
                StatementKind::Return(Some(r)) => r.clone(),
                StatementKind::Expression(e) => e.clone(),
                _ => return None,
            };
            return Some(Expression {
                kind: Box::new(ExpressionKind::Ternary {
                    condition: condition.clone(),
                    then_expr: Box::new(then_ret),
                    else_expr: Box::new(else_ret),
                }),
                span: expr.span,
                ty: Default::default(),
            });
        }
    }
    None
}

/// Collects local variable names from `let` statements in a block and maps them to unique hygienic names.
fn collect_local_bindings_in_block(
    block: &Block,
    hygiene_map: &mut HashMap<String, String>,
    macro_id: usize,
) {
    for stmt in &block.statements {
        match &stmt.kind {
            StatementKind::Let(let_stmt) => {
                if let PatternKind::Identifier(id) = &let_stmt.pattern.kind {
                    hygiene_map.insert(
                        id.name.clone(),
                        format!("{}_m{}", id.name, macro_id),
                    );
                }
            }
            StatementKind::Block(inner) => {
                collect_local_bindings_in_block(inner, hygiene_map, macro_id);
            }
            StatementKind::Expression(expr) => {
                if let ExpressionKind::ForIn { binding, body, .. } = expr.kind.as_ref() {
                    hygiene_map.insert(
                        binding.name.clone(),
                        format!("{}_m{}", binding.name, macro_id),
                    );
                    collect_local_bindings_in_block(body, hygiene_map, macro_id);
                }
            }
            _ => {}
        }
    }
}

/// Applies hygiene renaming, parameter substitution, variadic unrolling, and
/// `.len` replacement to a macro body.
#[derive(Clone)]
struct Substitution {
    hygiene: HashMap<String, String>,
    params: HashMap<String, Expression>,
    varargs: Option<(String, Vec<Expression>)>,
}

impl Substitution {
    /// The variadic arguments, when `expression` names them.
    fn varargs_named(&self, expression: &Expression) -> Option<&[Expression]> {
        let (name, values) = self.varargs.as_ref()?;
        match expression.kind.as_ref() {
            ExpressionKind::Identifier(id) if &id.name == name => Some(values),
            _ => None,
        }
    }

    /// What a use of a parameter, a hygienic local or the variadics becomes.
    fn replacement(&self, expr: &Expression) -> Option<Expression> {
        let rewritten = |kind| Expression { kind: Box::new(kind), span: expr.span, ty: Default::default() };
        let count = |values: &[Expression]| {
            rewritten(ExpressionKind::Literal(Literal::Integer(values.len() as i128)))
        };
        match expr.kind.as_ref() {
            ExpressionKind::Identifier(id) => self.hygiene.get(&id.name).map(|name| {
                rewritten(ExpressionKind::Identifier(Identifier { name: name.clone(), span: id.span }))
            }),
            ExpressionKind::FieldAccess { object, field } if field.name == "len" => {
                self.varargs_named(object).map(count)
            }
            ExpressionKind::MethodCall { receiver, method, arguments }
                if method.name == "len" && arguments.is_empty() =>
            {
                self.varargs_named(receiver).map(count)
            }
            ExpressionKind::Index { object, index } => match index.kind.as_ref() {
                ExpressionKind::Literal(Literal::Integer(i)) => {
                    self.varargs_named(object)?.get(*i as usize).cloned()
                }
                _ => None,
            },
            _ => None,
        }
    }
}

impl VisitMut for Substitution {
    fn block(&mut self, block: &mut Block) {
        let mut statements = Vec::with_capacity(block.statements.len());
        for mut statement in block.statements.drain(..) {
            // `for (x in args)` over the variadics is unrolled.
            if let StatementKind::Expression(expr) = &statement.kind
                && let ExpressionKind::ForIn { binding, iterable, body, .. } = expr.kind.as_ref()
                && let Some(varargs) = self.varargs_named(iterable)
            {
                for argument in varargs {
                    let mut unrolled = body.clone();
                    let mut iteration = self.clone();
                    iteration.params.insert(binding.name.clone(), argument.clone());
                    if let Some(renamed) = self.hygiene.get(&binding.name) {
                        iteration.params.insert(renamed.clone(), argument.clone());
                    }
                    iteration.block(&mut unrolled);
                    statements.extend(unrolled.statements);
                }
                continue;
            }
            self.statement(&mut statement);
            statements.push(statement);
        }
        block.statements = statements;
    }

    fn statement(&mut self, statement: &mut Statement) {
        if let StatementKind::Let(binding) = &mut statement.kind
            && let PatternKind::Identifier(id) = &mut binding.pattern.kind
            && let Some(renamed) = self.hygiene.get(&id.name)
        {
            id.name = renamed.clone();
        }
        walk_statement_mut(self, statement);
    }

    fn expression(&mut self, expr: &mut Expression) {
        if let ExpressionKind::Identifier(id) = expr.kind.as_ref()
            && let Some(argument) = self.params.get(&id.name)
        {
            *expr = argument.clone();
            // Each copy of an argument may resolve in a different scope (for
            // example inside and outside a lambda), so give it its own identity.
            // Remap per distinct id so nested expansions inside the argument
            // stay distinct from each other.
            let mut fresh: HashMap<u32, u32> = HashMap::default();
            visit::expression(expr, &mut |expression| {
                let id = *fresh.entry(expression.span.expansion).or_insert_with(|| {
                    expansion_id(MACRO_COUNTER.fetch_add(1, Ordering::Relaxed))
                });
                tag_expansion(expression, id);
            });
            return;
        }
        if let Some(replacement) = self.replacement(expr) {
            *expr = replacement;
            return;
        }
        match expr.kind.as_mut() {
            ExpressionKind::Lambda { parameters, body } => {
                let mut scoped = self.clone();
                for parameter in parameters {
                    let name = &parameter.name.name;
                    scoped.hygiene.remove(name);
                    scoped.params.remove(name);
                    if scoped.varargs.as_ref().is_some_and(|(varargs, _)| varargs == name) {
                        scoped.varargs = None;
                    }
                }
                scoped.block(body);
            }
            // Parameters are not substituted inside these.
            ExpressionKind::Match { .. }
            | ExpressionKind::Initializer { .. }
            | ExpressionKind::StructLiteral { .. }
            | ExpressionKind::EnumVariant { .. }
            | ExpressionKind::Asm { .. } => {}
            _ => walk_expression_mut(self, expr),
        }
    }
}

// ----------------------------------------------------------------------------
// Compile-Time Constant Evaluator
// ----------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq)]
pub(super) enum ConstVal {
    Magnitude(u128),
    Negative(u128),
    Float(f64),
    Complex(f64, f64),
    Bool(bool),
    String(String),
    Char(char),
}

impl ConstVal {
    pub(super) fn from_literal(lit: &Literal) -> Self {
        match lit {
            Literal::Integer(n) => ConstVal::Magnitude(*n as u128),
            Literal::Float(f) => ConstVal::Float(*f),
            Literal::Complex(re, im) => ConstVal::Complex(*re, *im),
            Literal::Bool(b) => ConstVal::Bool(*b),
            Literal::String(s) => ConstVal::String(s.clone()),
            Literal::Char(c) => ConstVal::Char(*c),
        }
    }
}

fn expr_to_const_val(expr: &Expression) -> Option<ConstVal> {
    match expr.kind.as_ref() {
        ExpressionKind::Literal(lit) => Some(ConstVal::from_literal(lit)),
        ExpressionKind::Unary {
            operator: UnaryOperator::Minus,
            operand,
        } => {
            let inner = expr_to_const_val(operand)?;
            match inner {
                ConstVal::Magnitude(0) => Some(ConstVal::Magnitude(0)),
                ConstVal::Magnitude(m) => Some(ConstVal::Negative(m)),
                ConstVal::Negative(m) => Some(ConstVal::Magnitude(m)),
                ConstVal::Float(f) => Some(ConstVal::Float(-f)),
                ConstVal::Complex(re, im) => Some(ConstVal::Complex(-re, -im)),
                _ => None,
            }
        }
        _ => None,
    }
}

fn try_eval_const_block(block: &Block, env: &HashMap<String, ConstVal>) -> Option<ConstVal> {
    let mut local_env = env.clone();
    for stmt in &block.statements {
        match &stmt.kind {
            StatementKind::Let(let_stmt) => {
                if let PatternKind::Identifier(id) = &let_stmt.pattern.kind {
                    if let Some(init) = &let_stmt.initializer {
                        let val = try_eval_const_expr(init, &local_env)?;
                        local_env.insert(id.name.clone(), val);
                    }
                } else {
                    return None;
                }
            }
            StatementKind::Expression(expr) => {
                if let ExpressionKind::Binary { left, operator: BinaryOperator::Assign, right } = expr.kind.as_ref() {
                    if let ExpressionKind::Identifier(id) = left.kind.as_ref() {
                        let val = try_eval_const_expr(right, &local_env)?;
                        local_env.insert(id.name.clone(), val);
                    } else {
                        return None;
                    }
                } else if let ExpressionKind::Binary { left, operator, right } = expr.kind.as_ref() {
                    let bin_op = match operator {
                        BinaryOperator::AddAssign => BinaryOperator::Add,
                        BinaryOperator::SubtractAssign => BinaryOperator::Subtract,
                        BinaryOperator::MultiplyAssign => BinaryOperator::Multiply,
                        BinaryOperator::DivideAssign => BinaryOperator::Divide,
                        BinaryOperator::ModuloAssign => BinaryOperator::Modulo,
                        BinaryOperator::BitwiseAndAssign => BinaryOperator::BitwiseAnd,
                        BinaryOperator::BitwiseOrAssign => BinaryOperator::BitwiseOr,
                        BinaryOperator::BitwiseXorAssign => BinaryOperator::BitwiseXor,
                        BinaryOperator::LeftShiftAssign => BinaryOperator::LeftShift,
                        BinaryOperator::RightShiftAssign => BinaryOperator::RightShift,
                        _ => return None,
                    };
                    if let ExpressionKind::Identifier(id) = left.kind.as_ref() {
                        let cur = local_env.get(&id.name)?.clone();
                        let rhs = try_eval_const_expr(right, &local_env)?;
                        let new_val = eval_binary_op(&cur, &bin_op, &rhs)?;
                        local_env.insert(id.name.clone(), new_val);
                    } else {
                        return None;
                    }
                } else if let ExpressionKind::If { condition, then_branch, else_branch } = expr.kind.as_ref() {
                    let cond_val = try_eval_const_expr(condition, &local_env)?;
                    if let ConstVal::Bool(b) = cond_val {
                        if b {
                            if let Some(ret) = try_eval_const_block(then_branch, &local_env) {
                                return Some(ret);
                            }
                        } else if let Some(else_b) = else_branch {
                            if let Some(ret) = try_eval_const_block(else_b, &local_env) {
                                return Some(ret);
                            }
                        }
                    } else {
                        return None;
                    }
                }
            }
            StatementKind::Return(Some(ret_expr)) => {
                return try_eval_const_expr(ret_expr, &local_env);
            }
            _ => return None,
        }
    }

    if let Some(last) = block.statements.last() {
        if let StatementKind::Expression(expr) = &last.kind {
            return try_eval_const_expr(expr, &local_env);
        }
    }

    None
}

fn try_eval_const_expr(expr: &Expression, env: &HashMap<String, ConstVal>) -> Option<ConstVal> {
    match expr.kind.as_ref() {
        ExpressionKind::Literal(lit) => Some(ConstVal::from_literal(lit)),
        ExpressionKind::Identifier(id) => env.get(&id.name).cloned(),
        ExpressionKind::Binary { left, operator, right } => {
            let l = try_eval_const_expr(left, env)?;
            let r = try_eval_const_expr(right, env)?;
            eval_binary_op(&l, operator, &r)
        }
        ExpressionKind::Unary { operator, operand } => {
            let val = try_eval_const_expr(operand, env)?;
            eval_unary_op(operator, &val)
        }
        ExpressionKind::If { condition, then_branch, else_branch } => {
            let cond_val = try_eval_const_expr(condition, env)?;
            if let ConstVal::Bool(b) = cond_val {
                if b {
                    try_eval_const_block(then_branch, env)
                } else if let Some(else_b) = else_branch {
                    try_eval_const_block(else_b, env)
                } else {
                    None
                }
            } else {
                None
            }
        }
        ExpressionKind::Block(block) => try_eval_const_block(block, env),
        _ => None,
    }
}

pub(super) fn eval_binary_op(left: &ConstVal, op: &BinaryOperator, right: &ConstVal) -> Option<ConstVal> {
    match (left, right) {
        (ConstVal::Float(l), ConstVal::Float(r)) => match op {
            BinaryOperator::Add => Some(ConstVal::Float(l + r)),
            BinaryOperator::Subtract => Some(ConstVal::Float(l - r)),
            BinaryOperator::Multiply => Some(ConstVal::Float(l * r)),
            BinaryOperator::Divide => Some(ConstVal::Float(l / r)),
            BinaryOperator::Equal => Some(ConstVal::Bool((l - r).abs() < f64::EPSILON)),
            BinaryOperator::NotEqual => Some(ConstVal::Bool((l - r).abs() >= f64::EPSILON)),
            BinaryOperator::Less => Some(ConstVal::Bool(l < r)),
            BinaryOperator::LessEqual => Some(ConstVal::Bool(l <= r)),
            BinaryOperator::Greater => Some(ConstVal::Bool(l > r)),
            BinaryOperator::GreaterEqual => Some(ConstVal::Bool(l >= r)),
            _ => None,
        },
        (ConstVal::Complex(r1, i1), ConstVal::Complex(r2, i2)) => match op {
            BinaryOperator::Add => Some(ConstVal::Complex(r1 + r2, i1 + i2)),
            BinaryOperator::Subtract => Some(ConstVal::Complex(r1 - r2, i1 - i2)),
            BinaryOperator::Multiply => Some(ConstVal::Complex(
                r1 * r2 - i1 * i2,
                r1 * i2 + i1 * r2,
            )),
            BinaryOperator::Equal => Some(ConstVal::Bool(
                (r1 - r2).abs() < f64::EPSILON && (i1 - i2).abs() < f64::EPSILON,
            )),
            BinaryOperator::NotEqual => Some(ConstVal::Bool(
                (r1 - r2).abs() >= f64::EPSILON || (i1 - i2).abs() >= f64::EPSILON,
            )),
            _ => None,
        },
        (ConstVal::Bool(l), ConstVal::Bool(r)) => match op {
            BinaryOperator::LogicalAnd => Some(ConstVal::Bool(*l && *r)),
            BinaryOperator::LogicalOr => Some(ConstVal::Bool(*l || *r)),
            BinaryOperator::Equal => Some(ConstVal::Bool(l == r)),
            BinaryOperator::NotEqual => Some(ConstVal::Bool(l != r)),
            _ => None,
        },
        (ConstVal::String(l), ConstVal::String(r)) => match op {
            BinaryOperator::Add => Some(ConstVal::String(format!("{l}{r}"))),
            BinaryOperator::Equal => Some(ConstVal::Bool(l == r)),
            BinaryOperator::NotEqual => Some(ConstVal::Bool(l != r)),
            _ => None,
        },
        (ConstVal::Char(l), ConstVal::Char(r)) => match op {
            BinaryOperator::Equal => Some(ConstVal::Bool(l == r)),
            BinaryOperator::NotEqual => Some(ConstVal::Bool(l != r)),
            _ => None,
        },
        (l, r) => {
            let (l_neg, l_val) = const_val_as_int(l)?;
            let (r_neg, r_val) = const_val_as_int(r)?;
            eval_int_binary_op(l_neg, l_val, op, r_neg, r_val)
        }
    }
}

fn const_val_as_int(val: &ConstVal) -> Option<(bool, u128)> {
    match val {
        ConstVal::Magnitude(m) => Some((false, *m)),
        ConstVal::Negative(m) => Some((true, *m)),
        _ => None,
    }
}

fn eval_int_binary_op(
    l_neg: bool,
    l: u128,
    op: &BinaryOperator,
    r_neg: bool,
    r: u128,
) -> Option<ConstVal> {
    match op {
        BinaryOperator::Add => Some(add_int(l_neg, l, r_neg, r)),
        BinaryOperator::Subtract => {
            let (neg_r_neg, neg_r) = if r == 0 {
                (false, 0)
            } else {
                (!r_neg, r)
            };
            Some(add_int(l_neg, l, neg_r_neg, neg_r))
        }
        BinaryOperator::Multiply => {
            if l == 0 || r == 0 {
                return Some(ConstVal::Magnitude(0));
            }
            let mag = l.wrapping_mul(r);
            if mag == 0 {
                Some(ConstVal::Magnitude(0))
            } else if l_neg == r_neg {
                Some(ConstVal::Magnitude(mag))
            } else {
                Some(ConstVal::Negative(mag))
            }
        }
        BinaryOperator::Divide => {
            if r == 0 {
                return None;
            }
            let mag = l / r;
            if mag == 0 {
                Some(ConstVal::Magnitude(0))
            } else if l_neg == r_neg {
                Some(ConstVal::Magnitude(mag))
            } else {
                Some(ConstVal::Negative(mag))
            }
        }
        BinaryOperator::Modulo => {
            if r == 0 {
                return None;
            }
            let mag = l % r;
            if mag == 0 {
                Some(ConstVal::Magnitude(0))
            } else if l_neg {
                Some(ConstVal::Negative(mag))
            } else {
                Some(ConstVal::Magnitude(mag))
            }
        }
        BinaryOperator::BitwiseAnd => {
            let lb = to_bits(l_neg, l);
            let rb = to_bits(r_neg, r);
            Some(ConstVal::Magnitude(lb & rb))
        }
        BinaryOperator::BitwiseOr => {
            let lb = to_bits(l_neg, l);
            let rb = to_bits(r_neg, r);
            Some(ConstVal::Magnitude(lb | rb))
        }
        BinaryOperator::BitwiseXor => {
            let lb = to_bits(l_neg, l);
            let rb = to_bits(r_neg, r);
            Some(ConstVal::Magnitude(lb ^ rb))
        }
        BinaryOperator::LeftShift => {
            let lb = to_bits(l_neg, l);
            Some(ConstVal::Magnitude(lb.wrapping_shl(r as u32)))
        }
        BinaryOperator::RightShift => {
            let lb = to_bits(l_neg, l);
            Some(ConstVal::Magnitude(lb.wrapping_shr(r as u32)))
        }
        BinaryOperator::Equal => {
            if l == 0 && r == 0 {
                Some(ConstVal::Bool(true))
            } else {
                Some(ConstVal::Bool(l_neg == r_neg && l == r))
            }
        }
        BinaryOperator::NotEqual => {
            if l == 0 && r == 0 {
                Some(ConstVal::Bool(false))
            } else {
                Some(ConstVal::Bool(l_neg != r_neg || l != r))
            }
        }
        BinaryOperator::Less => {
            Some(ConstVal::Bool(int_less(l_neg, l, r_neg, r)))
        }
        BinaryOperator::LessEqual => {
            Some(ConstVal::Bool(int_less(l_neg, l, r_neg, r) || int_equal(l_neg, l, r_neg, r)))
        }
        BinaryOperator::Greater => {
            Some(ConstVal::Bool(!int_less(l_neg, l, r_neg, r) && !int_equal(l_neg, l, r_neg, r)))
        }
        BinaryOperator::GreaterEqual => {
            Some(ConstVal::Bool(!int_less(l_neg, l, r_neg, r)))
        }
        _ => None,
    }
}

fn add_int(l_neg: bool, l: u128, r_neg: bool, r: u128) -> ConstVal {
    match (l_neg, r_neg) {
        (false, false) => ConstVal::Magnitude(l.wrapping_add(r)),
        (true, true) => {
            let sum = l.wrapping_add(r);
            if sum == 0 {
                ConstVal::Magnitude(0)
            } else {
                ConstVal::Negative(sum)
            }
        }
        (false, true) => {
            if l >= r {
                ConstVal::Magnitude(l - r)
            } else {
                ConstVal::Negative(r - l)
            }
        }
        (true, false) => {
            if r >= l {
                ConstVal::Magnitude(r - l)
            } else {
                ConstVal::Negative(l - r)
            }
        }
    }
}

fn to_bits(is_neg: bool, mag: u128) -> u128 {
    if is_neg {
        (!mag).wrapping_add(1)
    } else {
        mag
    }
}

fn int_equal(l_neg: bool, l: u128, r_neg: bool, r: u128) -> bool {
    if l == 0 && r == 0 {
        true
    } else {
        l_neg == r_neg && l == r
    }
}

fn int_less(l_neg: bool, l: u128, r_neg: bool, r: u128) -> bool {
    if l == 0 && r == 0 {
        return false;
    }
    match (l_neg, r_neg) {
        (true, false) => r > 0 || l > 0,
        (false, true) => false,
        (false, false) => l < r,
        (true, true) => l > r,
    }
}

fn eval_unary_op(op: &UnaryOperator, val: &ConstVal) -> Option<ConstVal> {
    match (op, val) {
        (UnaryOperator::Minus, ConstVal::Magnitude(0)) => Some(ConstVal::Magnitude(0)),
        (UnaryOperator::Minus, ConstVal::Magnitude(m)) => Some(ConstVal::Negative(*m)),
        (UnaryOperator::Minus, ConstVal::Negative(m)) => Some(ConstVal::Magnitude(*m)),
        (UnaryOperator::Minus, ConstVal::Float(f)) => Some(ConstVal::Float(-f)),
        (UnaryOperator::Minus, ConstVal::Complex(re, im)) => Some(ConstVal::Complex(-re, -im)),
        (UnaryOperator::Not, ConstVal::Bool(b)) => Some(ConstVal::Bool(!b)),
        (UnaryOperator::BitwiseNot, ConstVal::Magnitude(m)) => Some(ConstVal::Magnitude(!m)),
        (UnaryOperator::BitwiseNot, ConstVal::Negative(m)) => {
            Some(ConstVal::Magnitude(m.wrapping_sub(1)))
        }
        _ => None,
    }
}

/// Replaces a macro's generic parameters in the types written in its body.
struct SubstituteTypes<'a>(&'a HashMap<String, ast::Type>);

impl VisitMut for SubstituteTypes<'_> {
    fn ty(&mut self, ty: &mut ast::Type) {
        match ty.kind.as_mut() {
            ast::TypeKind::Named(named) if named.path.len() == 1 && named.generics.is_none() => {
                if let Some(replacement) = self.0.get(&named.path[0].name) {
                    *ty = replacement.clone();
                }
            }
            // A bound such as `T data[N]` names a const parameter in a value.
            ast::TypeKind::Value(value) => {
                if let ExpressionKind::Identifier(id) = value.kind.as_ref()
                    && let Some(replacement) = self.0.get(&id.name)
                {
                    *ty = replacement.clone();
                    return;
                }
                visit::expression(value, &mut |node| {
                    let ExpressionKind::Identifier(id) = node.kind.as_ref() else {
                        return;
                    };
                    match self.0.get(&id.name).map(|r| r.kind.as_ref()) {
                        Some(ast::TypeKind::Value(replacement)) => *node = (**replacement).clone(),
                        Some(ast::TypeKind::Named(named))
                            if named.path.len() == 1 && named.generics.is_none() =>
                        {
                            *node.kind = ExpressionKind::Identifier(named.path[0].clone())
                        }
                        _ => {}
                    }
                });
            }
            _ => walk_type_mut(self, ty),
        }
    }
}

/// The type of `field` in an instance of `definition` with `type_args`.
fn field_type(definition: &ast::StructItem, type_args: Option<&[ast::Type]>, field: &ast::Field) -> ast::Type {
    let mut ty = field.field_type.clone();
    if let (Some(generics), Some(args)) = (&definition.generics, type_args) {
        let subst = generics.params.iter().map(param_name).zip(args.iter().cloned()).collect();
        SubstituteTypes(&subst).ty(&mut ty);
    }
    ty
}

fn param_name(param: &ast::GenericParam) -> String {
    match param {
        ast::GenericParam::Type(param) => param.name.name.clone(),
        ast::GenericParam::Lifetime(param) => param.name.name.clone(),
        ast::GenericParam::Const { name, .. } => name.name.clone(),
    }
}

fn paths_match(a: &[ast::Identifier], b: &[ast::Identifier]) -> bool {
    a.len() == b.len() && a.iter().zip(b.iter()).all(|(x, y)| x.name == y.name)
}

fn unify_type(
    pattern: &ast::Type,
    concrete: &ast::Type,
    generics: &[String],
    subst: &mut HashMap<String, ast::Type>,
) {
    match (pattern.kind.as_ref(), concrete.kind.as_ref()) {
        (ast::TypeKind::Named(pat_named), _) => {
            if pat_named.path.len() == 1
                && pat_named.generics.is_none()
                && generics.contains(&pat_named.path[0].name)
            {
                subst.entry(pat_named.path[0].name.clone()).or_insert_with(|| concrete.clone());
                return;
            }
            if let ast::TypeKind::Named(con_named) = concrete.kind.as_ref() {
                if paths_match(&pat_named.path, &con_named.path) {
                    if let (Some(pat_gen), Some(con_gen)) = (&pat_named.generics, &con_named.generics) {
                        for (p, c) in pat_gen.iter().zip(con_gen.iter()) {
                            unify_type(p, c, generics, subst);
                        }
                    }
                }
            } else if let ast::TypeKind::Generic(con_gen) = concrete.kind.as_ref() {
                if pat_named.path.len() == 1 && pat_named.path[0].name == con_gen.name.name {
                    if let Some(pat_gen) = &pat_named.generics {
                        for (p, c) in pat_gen.iter().zip(con_gen.args.iter()) {
                            unify_type(p, c, generics, subst);
                        }
                    }
                }
            }
        }
        (ast::TypeKind::Generic(pat_gen), _) => {
            if pat_gen.args.is_empty() && generics.contains(&pat_gen.name.name) {
                subst.entry(pat_gen.name.name.clone()).or_insert_with(|| concrete.clone());
                return;
            }
            if let ast::TypeKind::Generic(con_gen) = concrete.kind.as_ref() {
                if pat_gen.name.name == con_gen.name.name {
                    for (p, c) in pat_gen.args.iter().zip(con_gen.args.iter()) {
                        unify_type(p, c, generics, subst);
                    }
                }
            } else if let ast::TypeKind::Named(con_named) = concrete.kind.as_ref() {
                if con_named.path.len() == 1 && con_named.path[0].name == pat_gen.name.name {
                    if let Some(con_gen_args) = &con_named.generics {
                        for (p, c) in pat_gen.args.iter().zip(con_gen_args.iter()) {
                            unify_type(p, c, generics, subst);
                        }
                    }
                }
            }
        }
        (ast::TypeKind::Slice(pat_slice), ast::TypeKind::Slice(con_slice)) => {
            unify_type(&pat_slice.element_type, &con_slice.element_type, generics, subst);
        }
        (ast::TypeKind::Array(pat_arr), ast::TypeKind::Array(con_arr)) => {
            unify_type(&pat_arr.element_type, &con_arr.element_type, generics, subst);
        }
        (ast::TypeKind::Pointer(pat_ptr), ast::TypeKind::Pointer(con_ptr)) => {
            unify_type(&pat_ptr.inner, &con_ptr.inner, generics, subst);
        }
        (ast::TypeKind::Optional(pat_opt), ast::TypeKind::Optional(con_opt)) => {
            unify_type(pat_opt, con_opt, generics, subst);
        }
        (ast::TypeKind::Reference(pat_ref), ast::TypeKind::Reference(con_ref)) => {
            unify_type(&pat_ref.inner, &con_ref.inner, generics, subst);
        }
        (ast::TypeKind::Tuple(pat_tuple), ast::TypeKind::Tuple(con_tuple)) => {
            for (p, c) in pat_tuple.iter().zip(con_tuple.iter()) {
                unify_type(p, c, generics, subst);
            }
        }
        _ => {}
    }
}

fn infer_generic_param_type(
    param_name: &str,
    def: &MacroDef,
    args: &[Expression],
) -> Option<ast::Type> {
    for (i, p) in def.parameters.iter().enumerate() {
        if type_uses_param(&p.param_type, param_name) {
            if p.is_variadic {
                if i < args.len() {
                    return infer_type_from_expr(&args[i]);
                }
            } else if i < args.len() {
                return infer_type_from_expr(&args[i]);
            }
        }
    }
    if let Some(first) = args.first() {
        infer_type_from_expr(first)
    } else {
        None
    }
}

fn type_uses_param(ty: &ast::Type, name: &str) -> bool {
    match ty.kind.as_ref() {
        ast::TypeKind::Named(named) => {
            if named.path.len() == 1 && named.path[0].name == name {
                return true;
            }
            if let Some(generics) = &named.generics {
                return generics.iter().any(|g| type_uses_param(g, name));
            }
            false
        }
        ast::TypeKind::Slice(slice) => type_uses_param(&slice.element_type, name),
        ast::TypeKind::Array(arr) => type_uses_param(&arr.element_type, name),
        ast::TypeKind::Pointer(ptr) => type_uses_param(&ptr.inner, name),
        ast::TypeKind::Optional(inner) => type_uses_param(inner, name),
        _ => false,
    }
}

fn infer_type_from_expr(expr: &Expression) -> Option<ast::Type> {
    match expr.kind.as_ref() {
        ExpressionKind::Literal(lit) => match lit {
            Literal::Integer(_) => Some(ast::Type {
                kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::I32)),
                span: expr.span,
            }),
            Literal::Float(_) => Some(ast::Type {
                kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::F64)),
                span: expr.span,
            }),
            Literal::String(_) => Some(ast::Type {
                kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::Str)),
                span: expr.span,
            }),
            Literal::Char(_) => Some(ast::Type {
                kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::Char)),
                span: expr.span,
            }),
            Literal::Bool(_) => Some(ast::Type {
                kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::Bool)),
                span: expr.span,
            }),
            _ => None,
        },
        ExpressionKind::TypeName(ty) => Some(ty.clone()),
        ExpressionKind::Cast { target_type, .. } => Some((**target_type).clone()),
        _ => None,
    }
}
