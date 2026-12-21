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
        fn_signatures,
        errors: Vec::new(),
    };

    for item in &mut program.items {
        expand_macros_in_item(item, &mut ctx);
    }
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

fn expand_macros_in_item(item: &mut Item, ctx: &mut MacroContext) {
    match &mut item.kind {
        ItemKind::Function(func) => {
            let prev_ret = ctx.ret_type.clone();
            let prev_scope = ctx.scope_types.clone();
            ctx.ret_type = func.return_type.clone();
            for p in &func.parameters {
                ctx.scope_types.insert(p.name.name.clone(), p.param_type.clone());
            }
            expand_macros_in_block(&mut func.body, ctx, 0);
            ctx.ret_type = prev_ret;
            ctx.scope_types = prev_scope;
        }
        ItemKind::Impl(impl_item) => {
            for member in &mut impl_item.items {
                match member {
                    ast::ImplItemKind::Function(func) => {
                        let prev_ret = ctx.ret_type.clone();
                        let prev_scope = ctx.scope_types.clone();
                        ctx.ret_type = func.return_type.clone();
                        for p in &func.parameters {
                            ctx.scope_types.insert(p.name.name.clone(), p.param_type.clone());
                        }
                        expand_macros_in_block(&mut func.body, ctx, 0);
                        ctx.ret_type = prev_ret;
                        ctx.scope_types = prev_scope;
                    }
                    ast::ImplItemKind::Cast(cast) => {
                        let prev_ret = ctx.ret_type.clone();
                        let prev_scope = ctx.scope_types.clone();
                        ctx.ret_type = Some(cast.target_type.clone());
                        for p in &cast.parameters {
                            ctx.scope_types.insert(p.name.name.clone(), p.param_type.clone());
                        }
                        expand_macros_in_block(&mut cast.body, ctx, 0);
                        ctx.ret_type = prev_ret;
                        ctx.scope_types = prev_scope;
                    }
                    _ => {}
                }
            }
        }
        ItemKind::GlobalVariable(global) => {
            if let Some(init) = &mut global.initializer {
                expand_macros_in_expr(init, ctx, Some(&global.var_type), 0);
            }
        }
        ItemKind::Macro(def) => {
            expand_macros_in_block(&mut def.body, ctx, 0);
        }
        _ => {}
    }
}

fn expand_macros_in_block(block: &mut Block, ctx: &mut MacroContext, depth: usize) {
    if depth >= MAX_EXPANSION_DEPTH {
        return;
    }

    let mut new_statements = Vec::with_capacity(block.statements.len());

    for mut stmt in block.statements.drain(..) {
        expand_macros_in_statement(&mut stmt, ctx, depth);

        // If this statement was a macro call that expanded into a block of statements,
        // splice the inner statements directly into the enclosing block.
        if let StatementKind::Expression(ref expr) = stmt.kind {
            if let ExpressionKind::Block(inner_block) = expr.kind.as_ref() {
                new_statements.extend(inner_block.statements.clone());
                continue;
            }
        }

        new_statements.push(stmt);
    }

    block.statements = new_statements;
}

fn expand_macros_in_statement(
    stmt: &mut Statement,
    ctx: &mut MacroContext,
    depth: usize,
) {
    if depth >= MAX_EXPANSION_DEPTH {
        return;
    }

    match &mut stmt.kind {
        StatementKind::Block(inner) => {
            let prev_scope = ctx.scope_types.clone();
            expand_macros_in_block(inner, ctx, depth);
            ctx.scope_types = prev_scope;
        }
        StatementKind::Expression(expr) => {
            expand_macros_in_expr(expr, ctx, None, depth);
        }
        StatementKind::Let(let_stmt) => {
            if let ast::PatternKind::Identifier(ident) = &let_stmt.pattern.kind {
                if let Some(ty) = &let_stmt.type_annotation {
                    ctx.scope_types.insert(ident.name.clone(), ty.clone());
                }
            }
            if let Some(init) = &mut let_stmt.initializer {
                expand_macros_in_expr(init, ctx, let_stmt.type_annotation.as_ref(), depth);
            }
        }
        StatementKind::Return(Some(expr)) => {
            let ret_ty = ctx.ret_type.clone();
            expand_macros_in_expr(expr, ctx, ret_ty.as_ref(), depth);
        }
        StatementKind::Return(None) => {}
        StatementKind::Break(Some(expr)) => {
            expand_macros_in_expr(expr, ctx, None, depth);
        }
        StatementKind::Break(None) | StatementKind::Continue => {}
        StatementKind::Defer(inner) => {
            expand_macros_in_statement(inner, ctx, depth + 1);
        }
    }
}

fn expand_macros_in_expr(
    expr: &mut Expression,
    ctx: &mut MacroContext,
    expected: Option<&ast::Type>,
    depth: usize,
) {
    if depth >= MAX_EXPANSION_DEPTH {
        return;
    }

    // First, recursively expand subexpressions:
    match expr.kind.as_mut() {
        ExpressionKind::Lambda { parameters, body } => {
            let previous_return = ctx.ret_type.take();
            let previous_scope = ctx.scope_types.clone();
            for parameter in parameters {
                if let Some(ty) = &parameter.type_annotation { ctx.scope_types.insert(parameter.name.name.clone(), ty.clone()); }
            }
            expand_macros_in_block(body, ctx, depth);
            ctx.scope_types = previous_scope;
            ctx.ret_type = previous_return;
        }
        ExpressionKind::Binary { left, operator, right } => {
            if *operator == BinaryOperator::Assign {
                let lhs_exp = if let ExpressionKind::Identifier(ident) = left.kind.as_ref() {
                    ctx.scope_types.get(&ident.name).cloned()
                } else {
                    None
                };
                expand_macros_in_expr(left, ctx, None, depth);
                expand_macros_in_expr(right, ctx, lhs_exp.as_ref(), depth);
            } else {
                expand_macros_in_expr(left, ctx, None, depth);
                expand_macros_in_expr(right, ctx, None, depth);
            }
        }
        ExpressionKind::Unary { operand, .. }
        | ExpressionKind::Postfix { operand, .. }
        | ExpressionKind::Move(operand)
        | ExpressionKind::Launch(operand)
        | ExpressionKind::Wait(operand)
        | ExpressionKind::Comptime(operand)
        | ExpressionKind::Reference { expression: operand, .. } => {
            expand_macros_in_expr(operand, ctx, expected, depth);
        }
        ExpressionKind::Cast { expression: operand, target_type } => {
            expand_macros_in_expr(operand, ctx, Some(target_type.as_ref()), depth);
        }
        ExpressionKind::Call { function, arguments } => {
            expand_macros_in_expr(function, ctx, None, depth);
            let fn_params = if let ExpressionKind::Identifier(ident) = function.kind.as_ref() {
                ctx.fn_signatures.get(&ident.name).cloned()
            } else {
                None
            };
            for (i, arg) in arguments.iter_mut().enumerate() {
                let exp = fn_params.as_ref().and_then(|p| p.get(i));
                expand_macros_in_expr(arg, ctx, exp, depth);
            }
        }
        ExpressionKind::MethodCall { receiver, method, arguments } => {
            expand_macros_in_expr(receiver, ctx, None, depth);
            let method_params = ctx.fn_signatures.get(&method.name).cloned();
            let num_args = arguments.len();
            for (i, arg) in arguments.iter_mut().enumerate() {
                let exp = method_params.as_ref().and_then(|p| {
                    if p.len() == num_args + 1 {
                        p.get(i + 1)
                    } else {
                        p.get(i)
                    }
                });
                expand_macros_in_expr(arg, ctx, exp, depth);
            }
        }
        ExpressionKind::FieldAccess { object, .. } => {
            expand_macros_in_expr(object, ctx, None, depth);
        }
        ExpressionKind::Index { object, index } => {
            expand_macros_in_expr(object, ctx, None, depth);
            expand_macros_in_expr(index, ctx, None, depth);
        }
        ExpressionKind::Slice { object, start, end, step } => {
            expand_macros_in_expr(object, ctx, None, depth);
            if let Some(s) = start { expand_macros_in_expr(s, ctx, None, depth); }
            if let Some(e) = end { expand_macros_in_expr(e, ctx, None, depth); }
            if let Some(st) = step { expand_macros_in_expr(st, ctx, None, depth); }
        }
        ExpressionKind::If { condition, then_branch, else_branch } => {
            expand_macros_in_expr(condition, ctx, None, depth);
            expand_macros_in_block(then_branch, ctx, depth);
            if let Some(else_b) = else_branch {
                expand_macros_in_block(else_b, ctx, depth);
            }
        }
        ExpressionKind::Ternary { condition, then_expr, else_expr } => {
            expand_macros_in_expr(condition, ctx, None, depth);
            expand_macros_in_expr(then_expr, ctx, expected, depth);
            expand_macros_in_expr(else_expr, ctx, expected, depth);
        }
        ExpressionKind::UnwrapOr { value, fallback } => {
            expand_macros_in_expr(value, ctx, None, depth);
            expand_macros_in_expr(fallback, ctx, expected, depth);
        }
        ExpressionKind::While { condition, body } => {
            expand_macros_in_expr(condition, ctx, None, depth);
            expand_macros_in_block(body, ctx, depth);
        }
        ExpressionKind::ForIn { iterable, body, .. } => {
            expand_macros_in_expr(iterable, ctx, None, depth);
            expand_macros_in_block(body, ctx, depth);
        }
        ExpressionKind::For { init, condition, increment, body } => {
            if let Some(init_expr) = &mut init.initializer {
                expand_macros_in_expr(init_expr, ctx, None, depth);
            }
            expand_macros_in_expr(condition, ctx, None, depth);
            expand_macros_in_expr(increment, ctx, None, depth);
            expand_macros_in_block(body, ctx, depth);
        }
        ExpressionKind::Block(b) => {
            expand_macros_in_block(b, ctx, depth);
        }
        ExpressionKind::Array(items) => {
            let elem_exp = match expected.map(|t| t.kind.as_ref()) {
                Some(ast::TypeKind::Array(arr)) => Some(&*arr.element_type),
                Some(ast::TypeKind::Slice(slice)) => Some(&*slice.element_type),
                _ => None,
            };
            for item in items {
                expand_macros_in_expr(item, ctx, elem_exp, depth);
            }
        }
        ExpressionKind::Tuple(items) => {
            let elem_types = match expected.map(|t| t.kind.as_ref()) {
                Some(ast::TypeKind::Tuple(tup)) => Some(tup),
                _ => None,
            };
            for (i, item) in items.iter_mut().enumerate() {
                let exp = elem_types.and_then(|t| t.get(i));
                expand_macros_in_expr(item, ctx, exp, depth);
            }
        }
        ExpressionKind::Initializer { items } => {
            let struct_name = match expected.map(|t| t.kind.as_ref()) {
                Some(ast::TypeKind::Named(named)) => named.path.last().map(|id| id.name.as_str()),
                Some(ast::TypeKind::Generic(g_ty)) => Some(g_ty.name.name.as_str()),
                _ => None,
            };
            let type_args: Option<Vec<ast::Type>> = match expected.map(|t| t.kind.as_ref()) {
                Some(ast::TypeKind::Named(named)) => named.generics.clone(),
                Some(ast::TypeKind::Generic(g_ty)) => Some(g_ty.args.clone()),
                _ => None,
            };
            let struct_item = struct_name.and_then(|name| ctx.struct_defs.get(name));

            if let Some(struct_item) = struct_item {
                for (i, item) in items.iter_mut().enumerate() {
                    match item {
                        InitializerItem::Positional(expr) => {
                            let field_ty = get_struct_field_type(struct_item, type_args.as_deref(), i);
                            expand_macros_in_expr(expr, ctx, field_ty.as_ref(), depth);
                        }
                        InitializerItem::Field { name, value } => {
                            let field_ty = get_struct_field_type_by_name(struct_item, type_args.as_deref(), &name.name);
                            expand_macros_in_expr(value, ctx, field_ty.as_ref(), depth);
                        }
                        InitializerItem::Index { index, value } => {
                            expand_macros_in_expr(index, ctx, None, depth);
                            expand_macros_in_expr(value, ctx, None, depth);
                        }
                    }
                }
            } else if let Some(ast::TypeKind::Array(arr)) = expected.map(|t| t.kind.as_ref()) {
                for item in items {
                    match item {
                        InitializerItem::Positional(expr) | InitializerItem::Field { value: expr, .. } => {
                            expand_macros_in_expr(expr, ctx, Some(&arr.element_type), depth);
                        }
                        InitializerItem::Index { index, value } => {
                            expand_macros_in_expr(index, ctx, None, depth);
                            expand_macros_in_expr(value, ctx, Some(&arr.element_type), depth);
                        }
                    }
                }
            } else if let Some(ast::TypeKind::Slice(slice)) = expected.map(|t| t.kind.as_ref()) {
                for item in items {
                    match item {
                        InitializerItem::Positional(expr) | InitializerItem::Field { value: expr, .. } => {
                            expand_macros_in_expr(expr, ctx, Some(&slice.element_type), depth);
                        }
                        InitializerItem::Index { index, value } => {
                            expand_macros_in_expr(index, ctx, None, depth);
                            expand_macros_in_expr(value, ctx, Some(&slice.element_type), depth);
                        }
                    }
                }
            } else if let Some(ast::TypeKind::Tuple(types)) = expected.map(|t| t.kind.as_ref()) {
                for (i, item) in items.iter_mut().enumerate() {
                    match item {
                        InitializerItem::Positional(expr) => {
                            expand_macros_in_expr(expr, ctx, types.get(i), depth);
                        }
                        InitializerItem::Field { value, .. } => {
                            expand_macros_in_expr(value, ctx, types.get(i), depth);
                        }
                        InitializerItem::Index { index, value } => {
                            expand_macros_in_expr(index, ctx, None, depth);
                            expand_macros_in_expr(value, ctx, None, depth);
                        }
                    }
                }
            } else {
                for item in items {
                    match item {
                        InitializerItem::Positional(expr) | InitializerItem::Field { value: expr, .. } => {
                            expand_macros_in_expr(expr, ctx, None, depth);
                        }
                        InitializerItem::Index { index, value } => {
                            expand_macros_in_expr(index, ctx, None, depth);
                            expand_macros_in_expr(value, ctx, None, depth);
                        }
                    }
                }
            }
        }
        ExpressionKind::StructLiteral { path, fields } => {
            let struct_item = path.last().and_then(|id| ctx.struct_defs.get(&id.name));
            let type_args: Option<Vec<ast::Type>> = match expected.map(|t| t.kind.as_ref()) {
                Some(ast::TypeKind::Named(named)) => named.generics.clone(),
                Some(ast::TypeKind::Generic(g_ty)) => Some(g_ty.args.clone()),
                _ => None,
            };
            for field in fields {
                let field_ty = struct_item.and_then(|s| {
                    get_struct_field_type_by_name(s, type_args.as_deref(), &field.name.name)
                });
                expand_macros_in_expr(&mut field.value, ctx, field_ty.as_ref(), depth);
            }
        }
        ExpressionKind::Match { expression, arms } => {
            expand_macros_in_expr(expression, ctx, None, depth);
            for arm in arms {
                if let Some(guard) = &mut arm.guard {
                    expand_macros_in_expr(guard, ctx, None, depth);
                }
                expand_macros_in_expr(&mut arm.body, ctx, expected, depth);
            }
        }
        ExpressionKind::EnumVariant { fields, .. } => {
            for field in fields {
                expand_macros_in_expr(field, ctx, None, depth);
            }
        }
        ExpressionKind::Asm { inputs, .. } => {
            for input in inputs {
                expand_macros_in_expr(input, ctx, None, depth);
            }
        }
        ExpressionKind::MacroCall { name, args } => {
            // Expand arguments first
            for arg in args.iter_mut() {
                if let MacroArg::Expression(arg_expr) = arg {
                    expand_macros_in_expr(arg_expr, ctx, None, depth);
                }
            }

            // Check if name is a user macro
            if let Some(def) = ctx.macro_table.get(&name.name).cloned() {
                let mut type_args: Vec<ast::Type> = Vec::new();
                let mut call_args: Vec<Expression> = Vec::new();
                for a in args.iter() {
                    match a {
                        MacroArg::Type(ty) => type_args.push(ty.clone()),
                        MacroArg::Expression(e) => call_args.push(e.clone()),
                        _ => {}
                    }
                }

                let variadic = def.parameters.last().is_some_and(|p| p.is_variadic);
                let fixed = def.parameters.len() - usize::from(variadic);
                if def.parameters.iter().take(fixed).any(|p| p.is_variadic) {
                    ctx.errors.push(SemanticError {
                        message: msg::macro_variadic_must_be_last(&name.name),
                        span: expr.span,
                    });
                    return;
                }
                if call_args.len() < fixed || (!variadic && call_args.len() != fixed) {
                    ctx.errors.push(SemanticError {
                        message: msg::macro_arity(&name.name, fixed, variadic, call_args.len()),
                        span: expr.span,
                    });
                    return;
                }

                let expanded = expand_macro_invocation(&def, &type_args, &call_args, expected, expr.span, ctx.macro_table, depth + 1);
                *expr = expanded;
                // Re-expand in case the macro returned another macro call
                expand_macros_in_expr(expr, ctx, expected, depth + 1);
                return;
            }
        }
        _ => {}
    }
}

fn is_signed_type(ty: &ast::Type) -> bool {
    match ty.kind.as_ref() {
        ast::TypeKind::Primitive(prim) => matches!(
            prim,
            ast::PrimitiveType::I8
                | ast::PrimitiveType::I16
                | ast::PrimitiveType::I32
                | ast::PrimitiveType::I64
                | ast::PrimitiveType::I128
        ),
        _ => false,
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
    crate::parser::visit::expressions_in_block(block, &mut |expression| {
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
    _macro_table: &HashMap<String, MacroDef>,
    _depth: usize,
) -> Expression {
    // Generic type substitution:
    let mut type_subst: HashMap<String, ast::Type> = HashMap::default();
    if let Some(generics) = &def.generics {
        let generic_names: Vec<String> = generics
            .params
            .iter()
            .map(|param| match param {
                ast::GenericParam::Type(tp) => tp.name.name.clone(),
                ast::GenericParam::Lifetime(lp) => lp.name.name.clone(),
                ast::GenericParam::Const { name, .. } => name.name.clone(),
            })
            .collect();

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
    apply_hygiene_and_subst(&mut body, &hygiene_map, &param_subst, &vararg_subst);
    if !type_subst.is_empty() {
        substitute_types_in_block(&mut body, &type_subst);
    }

    // Try compile-time evaluation if all arguments are constant
    let mut const_env: HashMap<String, ConstVal> = HashMap::default();
    for (param_name, expr) in &param_subst {
        if let Some(cval) = expr_to_const_val(expr) {
            const_env.insert(param_name.clone(), cval);
        }
    }
    if let Some((_vararg_name, varargs)) = &vararg_subst {
        let mut vararg_lits = Vec::new();
        for arg in varargs {
            if let Some(cval) = expr_to_const_val(arg) {
                vararg_lits.push(cval);
            }
        }
    }

    if let Some(folded_val) = try_eval_const_block(&body, &const_env) {
        let is_signed = match def.return_type.clone() {
            Some(mut ret_ty) => {
                substitute_type(&mut ret_ty, &type_subst);
                is_signed_type(&ret_ty)
            }
            None => expected.map(is_signed_type).unwrap_or(false),
        };
        let _ = is_signed;
        let folded_expr = match folded_val {
            ConstVal::Negative(pos) => Expression {
                kind: Box::new(ExpressionKind::Unary {
                    operator: ast::UnaryOperator::Minus,
                    operand: Box::new(Expression {
                        kind: Box::new(ExpressionKind::Literal(Literal::Integer(pos as i128))),
                        span: call_span,
                        ty: Default::default(),
                    }),
                }),
                span: call_span,
                ty: Default::default(),
            },
            ConstVal::Magnitude(m) => Expression {
                kind: Box::new(ExpressionKind::Literal(Literal::Integer(m as i128))),
                span: call_span,
                ty: Default::default(),
            },
            ConstVal::Float(f) => Expression {
                kind: Box::new(ExpressionKind::Literal(Literal::Float(f))),
                span: call_span,
                ty: Default::default(),
            },
            ConstVal::Complex(re, im) => Expression {
                kind: Box::new(ExpressionKind::Literal(Literal::Complex(re, im))),
                span: call_span,
                ty: Default::default(),
            },
            ConstVal::Bool(b) => Expression {
                kind: Box::new(ExpressionKind::Literal(Literal::Bool(b))),
                span: call_span,
                ty: Default::default(),
            },
            ConstVal::String(s) => Expression {
                kind: Box::new(ExpressionKind::Literal(Literal::String(s))),
                span: call_span,
                ty: Default::default(),
            },
            ConstVal::Char(c) => Expression {
                kind: Box::new(ExpressionKind::Literal(Literal::Char(c))),
                span: call_span,
                ty: Default::default(),
            },
        };
        return folded_expr;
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

/// Applies hygiene renaming, parameter substitution, variadic unrolling, and `.len` replacement to a block.
fn apply_hygiene_and_subst(
    block: &mut Block,
    hygiene_map: &HashMap<String, String>,
    param_subst: &HashMap<String, Expression>,
    vararg_subst: &Option<(String, Vec<Expression>)>,
) {
    let mut new_statements = Vec::with_capacity(block.statements.len());

    for mut stmt in block.statements.drain(..) {
        // Check for variadic `for x in args` loop unrolling:
        if let StatementKind::Expression(ref expr) = stmt.kind {
            if let ExpressionKind::ForIn { binding, iterable, body, .. } = expr.kind.as_ref() {
                if let ExpressionKind::Identifier(iter_id) = iterable.kind.as_ref() {
                    if let Some((vararg_name, varargs)) = vararg_subst {
                        if &iter_id.name == vararg_name {
                            // Unroll loop for each variadic argument!
                            for arg in varargs {
                                let mut unrolled_body = body.clone();
                                let mut loop_subst = param_subst.clone();
                                loop_subst.insert(binding.name.clone(), arg.clone());
                                if let Some(hyg_name) = hygiene_map.get(&binding.name) {
                                    loop_subst.insert(hyg_name.clone(), arg.clone());
                                }
                                apply_hygiene_and_subst(
                                    &mut unrolled_body,
                                    hygiene_map,
                                    &loop_subst,
                                    vararg_subst,
                                );
                                new_statements.extend(unrolled_body.statements);
                            }
                            continue;
                        }
                    }
                }
            }
        }

        apply_hygiene_and_subst_in_statement(&mut stmt, hygiene_map, param_subst, vararg_subst);
        new_statements.push(stmt);
    }

    block.statements = new_statements;
}

fn apply_hygiene_and_subst_in_statement(
    stmt: &mut Statement,
    hygiene_map: &HashMap<String, String>,
    param_subst: &HashMap<String, Expression>,
    vararg_subst: &Option<(String, Vec<Expression>)>,
) {
    match &mut stmt.kind {
        StatementKind::Block(inner) => {
            apply_hygiene_and_subst(inner, hygiene_map, param_subst, vararg_subst);
        }
        StatementKind::Expression(expr) => {
            apply_hygiene_and_subst_in_expr(expr, hygiene_map, param_subst, vararg_subst);
        }
        StatementKind::Let(let_stmt) => {
            if let PatternKind::Identifier(id) = &mut let_stmt.pattern.kind {
                if let Some(new_name) = hygiene_map.get(&id.name) {
                    id.name = new_name.clone();
                }
            }
            if let Some(init) = &mut let_stmt.initializer {
                apply_hygiene_and_subst_in_expr(init, hygiene_map, param_subst, vararg_subst);
            }
        }
        StatementKind::Return(Some(expr)) => {
            apply_hygiene_and_subst_in_expr(expr, hygiene_map, param_subst, vararg_subst);
        }
        StatementKind::Return(None) => {}
        StatementKind::Break(Some(expr)) => {
            apply_hygiene_and_subst_in_expr(expr, hygiene_map, param_subst, vararg_subst);
        }
        StatementKind::Break(None) | StatementKind::Continue => {}
        StatementKind::Defer(inner) => {
            apply_hygiene_and_subst_in_statement(inner, hygiene_map, param_subst, vararg_subst);
        }
    }
}

fn apply_hygiene_and_subst_in_expr(
    expr: &mut Expression,
    hygiene_map: &HashMap<String, String>,
    param_subst: &HashMap<String, Expression>,
    vararg_subst: &Option<(String, Vec<Expression>)>,
) {
    // Check if expr is an identifier matching a parameter
    if let ExpressionKind::Identifier(id) = expr.kind.as_ref() {
        if let Some(subst) = param_subst.get(&id.name) {
            *expr = subst.clone();
            // Each copy of an argument may resolve in a different scope (for
            // example inside and outside a lambda), so give it its own identity.
            // Remap per distinct id so nested expansions inside the argument
            // stay distinct from each other.
            let mut fresh: HashMap<u32, u32> = HashMap::default();
            crate::parser::visit::expression(expr, &mut |expression| {
                let id = *fresh.entry(expression.span.expansion).or_insert_with(|| {
                    expansion_id(MACRO_COUNTER.fetch_add(1, Ordering::Relaxed))
                });
                tag_expansion(expression, id);
            });
            return;
        }
        if let Some(hyg_name) = hygiene_map.get(&id.name) {
            *expr = Expression {
                kind: Box::new(ExpressionKind::Identifier(Identifier {
                    name: hyg_name.clone(),
                    span: id.span,
                })),
                span: expr.span,
                ty: Default::default(),
            };
            return;
        }
    }

    // Check for `varargs.len`:
    if let ExpressionKind::FieldAccess { object, field } = expr.kind.as_ref() {
        if field.name == "len" {
            if let ExpressionKind::Identifier(id) = object.kind.as_ref() {
                if let Some((vararg_name, varargs)) = vararg_subst {
                    if &id.name == vararg_name {
                        *expr = Expression {
                            kind: Box::new(ExpressionKind::Literal(Literal::Integer(varargs.len() as i128))),
                            span: expr.span,
                            ty: Default::default(),
                        };
                        return;
                    }
                }
            }
        }
    }

    // Check for `varargs.len()`:
    if let ExpressionKind::MethodCall { receiver, method, arguments } = expr.kind.as_ref() {
        if method.name == "len" && arguments.is_empty() {
            if let ExpressionKind::Identifier(id) = receiver.kind.as_ref() {
                if let Some((vararg_name, varargs)) = vararg_subst {
                    if &id.name == vararg_name {
                        *expr = Expression {
                            kind: Box::new(ExpressionKind::Literal(Literal::Integer(varargs.len() as i128))),
                            span: expr.span,
                            ty: Default::default(),
                        };
                        return;
                    }
                }
            }
        }
    }

    // Check for `varargs[index]`:
    if let ExpressionKind::Index { object, index } = expr.kind.as_ref() {
        if let ExpressionKind::Identifier(id) = object.kind.as_ref() {
            if let Some((vararg_name, varargs)) = vararg_subst {
                if &id.name == vararg_name {
                    if let ExpressionKind::Literal(Literal::Integer(idx)) = index.kind.as_ref() {
                        let i = *idx as usize;
                        if i < varargs.len() {
                            *expr = varargs[i].clone();
                            return;
                        }
                    }
                }
            }
        }
    }

    match expr.kind.as_mut() {
        ExpressionKind::Lambda { parameters, body } => {
            let mut scoped_hygiene = hygiene_map.clone();
            let mut scoped_subst = param_subst.clone();
            let mut scoped_varargs = vararg_subst.clone();
            for parameter in parameters {
                scoped_hygiene.remove(&parameter.name.name);
                scoped_subst.remove(&parameter.name.name);
                if scoped_varargs
                    .as_ref()
                    .is_some_and(|(name, _)| name == &parameter.name.name)
                {
                    scoped_varargs = None;
                }
            }
            apply_hygiene_and_subst(body, &scoped_hygiene, &scoped_subst, &scoped_varargs);
        }
        ExpressionKind::Binary { left, right, .. } => {
            apply_hygiene_and_subst_in_expr(left, hygiene_map, param_subst, vararg_subst);
            apply_hygiene_and_subst_in_expr(right, hygiene_map, param_subst, vararg_subst);
        }
        ExpressionKind::Unary { operand, .. }
        | ExpressionKind::Postfix { operand, .. }
        | ExpressionKind::Move(operand)
        | ExpressionKind::Launch(operand)
        | ExpressionKind::Wait(operand)
        | ExpressionKind::Comptime(operand)
        | ExpressionKind::Reference { expression: operand, .. }
        | ExpressionKind::Cast { expression: operand, .. } => {
            apply_hygiene_and_subst_in_expr(operand, hygiene_map, param_subst, vararg_subst);
        }
        ExpressionKind::Call { function, arguments } => {
            apply_hygiene_and_subst_in_expr(function, hygiene_map, param_subst, vararg_subst);
            for arg in arguments {
                apply_hygiene_and_subst_in_expr(arg, hygiene_map, param_subst, vararg_subst);
            }
        }
        ExpressionKind::MethodCall { receiver, arguments, .. } => {
            apply_hygiene_and_subst_in_expr(receiver, hygiene_map, param_subst, vararg_subst);
            for arg in arguments {
                apply_hygiene_and_subst_in_expr(arg, hygiene_map, param_subst, vararg_subst);
            }
        }
        ExpressionKind::FieldAccess { object, .. } => {
            apply_hygiene_and_subst_in_expr(object, hygiene_map, param_subst, vararg_subst);
        }
        ExpressionKind::Index { object, index } => {
            apply_hygiene_and_subst_in_expr(object, hygiene_map, param_subst, vararg_subst);
            apply_hygiene_and_subst_in_expr(index, hygiene_map, param_subst, vararg_subst);
        }
        ExpressionKind::Slice { object, start, end, step } => {
            apply_hygiene_and_subst_in_expr(object, hygiene_map, param_subst, vararg_subst);
            if let Some(s) = start {
                apply_hygiene_and_subst_in_expr(s, hygiene_map, param_subst, vararg_subst);
            }
            if let Some(e) = end {
                apply_hygiene_and_subst_in_expr(e, hygiene_map, param_subst, vararg_subst);
            }
            if let Some(st) = step {
                apply_hygiene_and_subst_in_expr(st, hygiene_map, param_subst, vararg_subst);
            }
        }
        ExpressionKind::If { condition, then_branch, else_branch } => {
            apply_hygiene_and_subst_in_expr(condition, hygiene_map, param_subst, vararg_subst);
            apply_hygiene_and_subst(then_branch, hygiene_map, param_subst, vararg_subst);
            if let Some(else_b) = else_branch {
                apply_hygiene_and_subst(else_b, hygiene_map, param_subst, vararg_subst);
            }
        }
        ExpressionKind::Ternary { condition, then_expr, else_expr } => {
            apply_hygiene_and_subst_in_expr(condition, hygiene_map, param_subst, vararg_subst);
            apply_hygiene_and_subst_in_expr(then_expr, hygiene_map, param_subst, vararg_subst);
            apply_hygiene_and_subst_in_expr(else_expr, hygiene_map, param_subst, vararg_subst);
        }
        ExpressionKind::UnwrapOr { value, fallback } => {
            apply_hygiene_and_subst_in_expr(value, hygiene_map, param_subst, vararg_subst);
            apply_hygiene_and_subst_in_expr(fallback, hygiene_map, param_subst, vararg_subst);
        }
        ExpressionKind::While { condition, body } => {
            apply_hygiene_and_subst_in_expr(condition, hygiene_map, param_subst, vararg_subst);
            apply_hygiene_and_subst(body, hygiene_map, param_subst, vararg_subst);
        }
        ExpressionKind::ForIn { iterable, body, .. } => {
            apply_hygiene_and_subst_in_expr(iterable, hygiene_map, param_subst, vararg_subst);
            apply_hygiene_and_subst(body, hygiene_map, param_subst, vararg_subst);
        }
        ExpressionKind::For { init, condition, increment, body } => {
            if let Some(init_expr) = &mut init.initializer {
                apply_hygiene_and_subst_in_expr(init_expr, hygiene_map, param_subst, vararg_subst);
            }
            apply_hygiene_and_subst_in_expr(condition, hygiene_map, param_subst, vararg_subst);
            apply_hygiene_and_subst_in_expr(increment, hygiene_map, param_subst, vararg_subst);
            apply_hygiene_and_subst(body, hygiene_map, param_subst, vararg_subst);
        }
        ExpressionKind::Block(b) => {
            apply_hygiene_and_subst(b, hygiene_map, param_subst, vararg_subst);
        }
        ExpressionKind::Array(items) | ExpressionKind::Tuple(items) => {
            for item in items {
                apply_hygiene_and_subst_in_expr(item, hygiene_map, param_subst, vararg_subst);
            }
        }
        ExpressionKind::MacroCall { args, .. } => {
            for arg in args {
                if let MacroArg::Expression(arg_expr) = arg {
                    apply_hygiene_and_subst_in_expr(arg_expr, hygiene_map, param_subst, vararg_subst);
                }
            }
        }
        _ => {}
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

fn substitute_types_in_block(block: &mut Block, subst: &HashMap<String, ast::Type>) {
    if subst.is_empty() {
        return;
    }
    for stmt in &mut block.statements {
        substitute_types_in_statement(stmt, subst);
    }
}

fn substitute_types_in_statement(stmt: &mut Statement, subst: &HashMap<String, ast::Type>) {
    match &mut stmt.kind {
        StatementKind::Let(let_stmt) => {
            if let Some(ty) = &mut let_stmt.type_annotation {
                substitute_type(ty, subst);
            }
            if let Some(init) = &mut let_stmt.initializer {
                substitute_types_in_expr(init, subst);
            }
        }
        StatementKind::Expression(expr)
        | StatementKind::Return(Some(expr))
        | StatementKind::Break(Some(expr)) => {
            substitute_types_in_expr(expr, subst);
        }
        StatementKind::Block(b) => {
            substitute_types_in_block(b, subst);
        }
        StatementKind::Defer(s) => {
            substitute_types_in_statement(s, subst);
        }
        _ => {}
    }
}

fn substitute_types_in_expr(expr: &mut Expression, subst: &HashMap<String, ast::Type>) {
    match expr.kind.as_mut() {
        ExpressionKind::TypeName(ty) => {
            substitute_type(ty, subst);
        }
        ExpressionKind::Cast { target_type, expression } => {
            substitute_type(target_type, subst);
            substitute_types_in_expr(expression, subst);
        }
        ExpressionKind::Binary { left, right, .. } => {
            substitute_types_in_expr(left, subst);
            substitute_types_in_expr(right, subst);
        }
        ExpressionKind::Unary { operand, .. }
        | ExpressionKind::Postfix { operand, .. }
        | ExpressionKind::Move(operand)
        | ExpressionKind::Launch(operand)
        | ExpressionKind::Wait(operand)
        | ExpressionKind::Comptime(operand)
        | ExpressionKind::Reference { expression: operand, .. } => {
            substitute_types_in_expr(operand, subst);
        }
        ExpressionKind::Call { function, arguments } => {
            substitute_types_in_expr(function, subst);
            for a in arguments {
                substitute_types_in_expr(a, subst);
            }
        }
        ExpressionKind::MethodCall { receiver, arguments, .. } => {
            substitute_types_in_expr(receiver, subst);
            for a in arguments {
                substitute_types_in_expr(a, subst);
            }
        }
        ExpressionKind::FieldAccess { object, .. } => {
            substitute_types_in_expr(object, subst);
        }
        ExpressionKind::Index { object, index } => {
            substitute_types_in_expr(object, subst);
            substitute_types_in_expr(index, subst);
        }
        ExpressionKind::Slice { object, start, end, step } => {
            substitute_types_in_expr(object, subst);
            if let Some(s) = start { substitute_types_in_expr(s, subst); }
            if let Some(e) = end { substitute_types_in_expr(e, subst); }
            if let Some(st) = step { substitute_types_in_expr(st, subst); }
        }
        ExpressionKind::If { condition, then_branch, else_branch } => {
            substitute_types_in_expr(condition, subst);
            substitute_types_in_block(then_branch, subst);
            if let Some(eb) = else_branch { substitute_types_in_block(eb, subst); }
        }
        ExpressionKind::Ternary { condition, then_expr, else_expr } => {
            substitute_types_in_expr(condition, subst);
            substitute_types_in_expr(then_expr, subst);
            substitute_types_in_expr(else_expr, subst);
        }
        ExpressionKind::Block(b) => {
            substitute_types_in_block(b, subst);
        }
        ExpressionKind::Array(items) | ExpressionKind::Tuple(items) => {
            for item in items {
                substitute_types_in_expr(item, subst);
            }
        }
        ExpressionKind::ForIn { iterable, body, .. } => {
            substitute_types_in_expr(iterable, subst);
            substitute_types_in_block(body, subst);
        }
        ExpressionKind::While { condition, body } => {
            substitute_types_in_expr(condition, subst);
            substitute_types_in_block(body, subst);
        }
        _ => {}
    }
}

fn substitute_type(ty: &mut ast::Type, subst: &HashMap<String, ast::Type>) {
    match ty.kind.as_mut() {
        ast::TypeKind::Named(named) => {
            if named.path.len() == 1 && named.generics.is_none() {
                if let Some(replacement) = subst.get(&named.path[0].name) {
                    *ty = replacement.clone();
                    return;
                }
            }
            if let Some(generics) = &mut named.generics {
                for g in generics {
                    substitute_type(g, subst);
                }
            }
        }
        ast::TypeKind::Pointer(ptr) => {
            substitute_type(&mut ptr.inner, subst);
        }
        ast::TypeKind::Slice(slice) => {
            substitute_type(&mut slice.element_type, subst);
        }
        ast::TypeKind::Array(arr) => {
            substitute_type(&mut arr.element_type, subst);
        }
        ast::TypeKind::Optional(inner) => {
            substitute_type(inner, subst);
        }
        ast::TypeKind::Reference(ref_type) => {
            substitute_type(&mut ref_type.inner, subst);
        }
        ast::TypeKind::Tuple(types) => {
            for t in types {
                substitute_type(t, subst);
            }
        }
        ast::TypeKind::Function(fn_type) => {
            for p in &mut fn_type.parameters {
                substitute_type(p, subst);
            }
            substitute_type(&mut fn_type.return_type, subst);
        }
        // A bound such as `T data[N]` names a const parameter in a value.
        ast::TypeKind::Value(value) => {
            if let ExpressionKind::Identifier(id) = value.kind.as_ref()
                && let Some(replacement) = subst.get(&id.name)
            {
                *ty = replacement.clone();
                return;
            }
            crate::parser::visit::expression(value, &mut |node| {
                let ExpressionKind::Identifier(id) = node.kind.as_ref() else {
                    return;
                };
                match subst.get(&id.name).map(|r| r.kind.as_ref()) {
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
        _ => {}
    }
}

fn get_struct_field_type(
    struct_item: &ast::StructItem,
    type_args: Option<&[ast::Type]>,
    field_idx: usize,
) -> Option<ast::Type> {
    let field = struct_item.fields.get(field_idx)?;
    let mut field_ty = field.field_type.clone();
    if let (Some(generics), Some(args)) = (&struct_item.generics, type_args) {
        let mut subst = HashMap::default();
        for (i, param) in generics.params.iter().enumerate() {
            let param_name = match param {
                ast::GenericParam::Type(tp) => &tp.name.name,
                ast::GenericParam::Lifetime(lp) => &lp.name.name,
                ast::GenericParam::Const { name, .. } => &name.name,
            };
            if i < args.len() {
                subst.insert(param_name.clone(), args[i].clone());
            }
        }
        if !subst.is_empty() {
            substitute_type(&mut field_ty, &subst);
        }
    }
    Some(field_ty)
}

fn get_struct_field_type_by_name(
    struct_item: &ast::StructItem,
    type_args: Option<&[ast::Type]>,
    field_name: &str,
) -> Option<ast::Type> {
    let field = struct_item.fields.iter().find(|f| f.name.name == field_name)?;
    let mut field_ty = field.field_type.clone();
    if let (Some(generics), Some(args)) = (&struct_item.generics, type_args) {
        let mut subst = HashMap::default();
        for (i, param) in generics.params.iter().enumerate() {
            let param_name = match param {
                ast::GenericParam::Type(tp) => &tp.name.name,
                ast::GenericParam::Lifetime(lp) => &lp.name.name,
                ast::GenericParam::Const { name, .. } => &name.name,
            };
            if i < args.len() {
                subst.insert(param_name.clone(), args[i].clone());
            }
        }
        if !subst.is_empty() {
            substitute_type(&mut field_ty, &subst);
        }
    }
    Some(field_ty)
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
