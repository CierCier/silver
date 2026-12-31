//! Native Silver Macro System.
//!
//! Provides compile-time macro expansion and comptime evaluation.
//! Macros are defined with native Silver function syntax:
//!   `macro T id(args...) { ... }` or `macro id(args...) { ... }`
//! and invoked with `@id(args...)`.
//!
//! Supports:
//! - Comptime evaluation of literals and pure computations (`macro_fold`).
//! - AST expansion and inlining for expressions and statements.
//! - Typed variadics `T... args` with `.len` introspection, indexing, and `for (x in args)` loop unrolling.
//! - Macro hygiene for the locals of a macro body.
//! - Nested / recursive macro expansion to fixpoint.

use rustc_hash::FxHashMap as HashMap;
use std::cell::RefCell;
use std::rc::Rc;

use crate::diagnostics::messages as msg;
use crate::lexer::Span;
use crate::parser::ast::{
    self, BinaryOperator, Block, Expression, ExpressionKind, Identifier, InitializerItem, Item,
    ItemKind, Literal, MacroArg, MacroDef, PatternKind, Statement, StatementKind,
};
use crate::parser::visit::{
    self, Visit, VisitMut, walk_expression, walk_expression_mut, walk_item_mut, walk_local_mut,
    walk_statement, walk_statement_mut, walk_type_mut,
};
use crate::semantic::analyzer::SemanticError;
use crate::semantic::macro_fold;
use crate::source_map::SourceMap;

const MAX_EXPANSION_DEPTH: usize = 128;

/// Expands all user-defined macros throughout the program.
struct MacroContext<'a> {
    sources: &'a SourceMap,
    macro_table: &'a HashMap<String, (MacroDef, ast::Visibility)>,
    struct_defs: &'a HashMap<String, ast::StructItem>,
    ret_type: Option<ast::Type>,
    scope_types: HashMap<String, ast::Type>,
    fn_signatures: HashMap<String, Vec<ast::Type>>,
    /// The type wanted of the next expression walked.
    expected: Option<ast::Type>,
    /// Whether nothing uses the value of the next expression walked.
    discarded: bool,
    /// Whether the next block walked has the value of its last expression.
    has_value: bool,
    depth: usize,
    errors: Vec<SemanticError>,
}

/// Expands all user-defined macros throughout the program.
pub fn expand_macros_in_program(
    program: &mut ast::Program,
    sources: &SourceMap,
) -> Vec<SemanticError> {
    let mut macro_table: HashMap<String, (MacroDef, ast::Visibility)> = HashMap::default();
    let mut struct_defs: HashMap<String, ast::StructItem> = HashMap::default();
    let mut fn_signatures: HashMap<String, Vec<ast::Type>> = HashMap::default();

    let mut declare = |name: &Identifier, parameters: &[ast::Parameter]| {
        let params = parameters.iter().map(|p| p.param_type.clone()).collect();
        fn_signatures.insert(name.name.clone(), params);
    };

    for item in &program.items {
        match &item.kind {
            ItemKind::Macro(def) => {
                macro_table.insert(def.name.name.clone(), (def.clone(), item.visibility.clone()));
            }
            ItemKind::Struct(s) => {
                struct_defs.insert(s.name.name.clone(), s.clone());
            }
            ItemKind::Function(func) => declare(&func.name, &func.parameters),
            ItemKind::Impl(impl_item) => {
                for member in &impl_item.items {
                    if let ast::ImplItemKind::Function(func) = member {
                        declare(&func.name, &func.parameters);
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
        sources,
        macro_table: &macro_table,
        struct_defs: &struct_defs,
        ret_type: None,
        scope_types: HashMap::default(),
        expected: None,
        discarded: false,
        has_value: false,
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
    sources: &SourceMap,
) -> Vec<SemanticError> {
    if macros.is_empty() {
        crate::semantic::cfg_hook::fold_and_prune(program, cfg, sources);
        return Vec::new();
    }
    program.items.splice(0..0, macros.iter().cloned());
    crate::semantic::cfg_hook::fold_and_prune(program, cfg, sources);
    let errors = expand_macros_in_program(program, sources);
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
            Some(ast::TypeKind::Generic(generic)) => {
                (Some(&generic.name), Some(generic.args.as_slice()))
            }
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
                        Some(name) => {
                            definition.fields.iter().find(|field| &field.name.name == name)
                        }
                        None => definition.fields.get(position),
                    };
                    field.map(|field| field_type(definition, type_args, field))
                }
                (Some(_), _) => None,
                (None, Some(ast::TypeKind::Array(array))) => Some((*array.element_type).clone()),
                (None, Some(ast::TypeKind::Slice(slice))) => Some((*slice.element_type).clone()),
                (None, Some(ast::TypeKind::Tuple(types))) if !indexed => {
                    types.get(position).cloned()
                }
                _ => None,
            };
            self.expect(value, wanted);
        }
    }

    /// Replaces a call of a user macro with its expansion.
    fn invoke(&mut self, expr: &mut Expression, expected: Option<ast::Type>, discarded: bool) {
        let ExpressionKind::MacroCall { name, args } = expr.kind.as_ref() else {
            return;
        };
        let Some((def, visibility)) = self.macro_table.get(&name.name) else {
            return;
        };
        if matches!(visibility, ast::Visibility::Private)
            && self.sources.outside_file(def.name.span.file, expr.span.file)
        {
            self.errors.push(SemanticError {
                message: msg::private_item("macro", &name.name),
                span: expr.span,
            });
            return;
        }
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

        match expand_macro_invocation(
            self.sources,
            def,
            &type_args,
            &call_args,
            expected.as_ref(),
            discarded,
            expr.span,
        ) {
            Ok(expansion) => *expr = expansion,
            Err(error) => {
                self.errors.push(error);
                return;
            }
        }
        // Re-expand in case the macro returned another macro call
        self.depth += 1;
        self.discarded = discarded;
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
        let has_value = std::mem::take(&mut self.has_value);
        let count = block.statements.len();
        let mut statements = Vec::with_capacity(count);
        for (index, mut statement) in block.statements.drain(..).enumerate() {
            self.discarded = matches!(statement.kind, StatementKind::Expression(_))
                && !(has_value && index + 1 == count);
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
        let discarded = std::mem::take(&mut self.discarded);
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
            | ExpressionKind::Reference { expression: operand, .. } => {
                self.expect(operand, expected)
            }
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
                    let wanted = parameters
                        .as_ref()
                        .and_then(|p| p.get(i + usize::from(p.len() == count + 1)));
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
                    arm.tests_mut().for_each(|test| self.expression(test));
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
                        let found =
                            definition.fields.iter().find(|f| f.name.name == field.name.name)?;
                        Some(field_type(definition, type_args, found))
                    });
                    self.expect(&mut field.value, wanted);
                }
            }
            ExpressionKind::MacroCall { .. } => {
                walk_expression_mut(self, expr);
                self.invoke(expr, expected, discarded);
            }
            ExpressionKind::Block(block) => {
                self.has_value = !discarded;
                self.block(block);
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

fn tag_pattern_expansion(pattern: &mut ast::Pattern, expansion: u32) {
    pattern.span.expansion = expansion;
    match &mut pattern.kind {
        PatternKind::Identifier(id) | PatternKind::Move(id) => {
            id.span.expansion = expansion;
        }
        PatternKind::Tuple(items) => {
            for item in items {
                tag_pattern_expansion(item, expansion);
            }
        }
        PatternKind::Struct { fields, .. } => {
            for field in fields {
                field.name.span.expansion = expansion;
                if let Some(p) = &mut field.pattern {
                    tag_pattern_expansion(p, expansion);
                }
            }
        }
        PatternKind::Enum { data, .. } => {
            if let Some(p) = data {
                tag_pattern_expansion(p, expansion);
            }
        }
        PatternKind::Literal(_)
        | PatternKind::Wildcard
        | PatternKind::NegativeInteger(_)
        | PatternKind::Nan
        | PatternKind::Inf { .. }
        | PatternKind::Range { .. } => {}
    }
}

struct TagExpansion(u32);

impl VisitMut for TagExpansion {
    fn block(&mut self, block: &mut Block) {
        block.span.expansion = self.0;
        for statement in &mut block.statements {
            self.statement(statement);
        }
    }

    fn statement(&mut self, statement: &mut Statement) {
        statement.span.expansion = self.0;
        walk_statement_mut(self, statement);
    }

    fn local(&mut self, local: &mut ast::LetStatement) {
        tag_pattern_expansion(&mut local.pattern, self.0);
        walk_local_mut(self, local);
    }

    fn expression(&mut self, expression: &mut Expression) {
        tag_expansion(expression, self.0);
        match expression.kind.as_mut() {
            ExpressionKind::ForIn { binding, .. } => binding.span.expansion = self.0,
            ExpressionKind::Match { arms, .. } => {
                for arm in arms {
                    tag_pattern_expansion(&mut arm.pattern, self.0);
                }
            }
            _ => {}
        }
        walk_expression_mut(self, expression);
    }
}

struct RemapExpansion<'a>(&'a SourceMap, HashMap<u32, u32>);

impl RemapExpansion<'_> {
    fn remap(&mut self, old: u32) -> u32 {
        let expansions = self.0.expansions();
        *self.1.entry(old).or_insert_with(|| expansion_id(expansions.next_macro_expansion()))
    }

    fn remap_pattern(&mut self, pattern: &mut ast::Pattern) {
        let id = self.remap(pattern.span.expansion);
        pattern.span.expansion = id;
        match &mut pattern.kind {
            PatternKind::Identifier(ident) | PatternKind::Move(ident) => {
                ident.span.expansion = self.remap(ident.span.expansion);
            }
            PatternKind::Tuple(items) => {
                for item in items {
                    self.remap_pattern(item);
                }
            }
            PatternKind::Struct { fields, .. } => {
                for field in fields {
                    field.name.span.expansion = self.remap(field.name.span.expansion);
                    if let Some(p) = &mut field.pattern {
                        self.remap_pattern(p);
                    }
                }
            }
            PatternKind::Enum { data, .. } => {
                if let Some(p) = data {
                    self.remap_pattern(p);
                }
            }
            PatternKind::Literal(_)
            | PatternKind::Wildcard
            | PatternKind::NegativeInteger(_)
            | PatternKind::Nan
            | PatternKind::Inf { .. }
            | PatternKind::Range { .. } => {}
        }
    }
}

impl VisitMut for RemapExpansion<'_> {
    fn block(&mut self, block: &mut Block) {
        block.span.expansion = self.remap(block.span.expansion);
        for statement in &mut block.statements {
            self.statement(statement);
        }
    }

    fn statement(&mut self, statement: &mut Statement) {
        statement.span.expansion = self.remap(statement.span.expansion);
        walk_statement_mut(self, statement);
    }

    fn local(&mut self, local: &mut ast::LetStatement) {
        self.remap_pattern(&mut local.pattern);
        walk_local_mut(self, local);
    }

    fn expression(&mut self, expression: &mut Expression) {
        let id = self.remap(expression.span.expansion);
        tag_expansion(expression, id);
        match expression.kind.as_mut() {
            ExpressionKind::ForIn { binding, .. } => {
                binding.span.expansion = self.remap(binding.span.expansion);
            }
            ExpressionKind::Match { arms, .. } => {
                for arm in arms {
                    self.remap_pattern(&mut arm.pattern);
                }
            }
            _ => {}
        }
        walk_expression_mut(self, expression);
    }
}

/// Gives the nodes of `block`, a copy of a body that other copies share spans
/// with, expansion ids of their own.
pub(crate) fn separate_copy(sources: &SourceMap, block: &mut Block) {
    RemapExpansion(sources, HashMap::default()).block(block);
}

fn tag_expansion_in_block(block: &mut Block, expansion: u32) {
    TagExpansion(expansion).block(block);
}

/// Expands a single user macro invocation.
fn expand_macro_invocation(
    sources: &SourceMap,
    def: &MacroDef,
    type_args: &[ast::Type],
    args: &[Expression],
    expected: Option<&ast::Type>,
    discarded: bool,
    call_span: Span,
) -> Result<Expression, SemanticError> {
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
            if !type_subst.contains_key(name)
                && let Some(inferred) = infer_generic_param_type(name, def, args)
            {
                type_subst.insert(name.clone(), inferred);
            }
        }
    }

    let mut names: HashMap<String, Named> = HashMap::default();
    for (i, param) in def.parameters.iter().enumerate() {
        let value = if param.is_variadic {
            Named::Variadic(args.get(i..).unwrap_or_default().into())
        } else {
            Named::Argument(Rc::new(args[i].clone()))
        };
        names.insert(param.name.name.clone(), value);
    }

    let macro_id = sources.expansions().next_macro_expansion();
    let mut body = def.body.clone();
    tag_expansion_in_block(&mut body, expansion_id(macro_id));
    let errors = RefCell::new(Vec::new());
    Substitution { sources, names, macro_id, errors: &errors }.block(&mut body);
    if let Some(error) = errors.into_inner().into_iter().next() {
        return Err(error);
    }
    if !type_subst.is_empty() {
        SubstituteTypes(&type_subst).block(&mut body);
    }

    if let Some(span) = returns_in(&body) {
        body = returned_value(body).ok_or_else(|| SemanticError {
            message: msg::macro_return_not_final(&def.name.name),
            span,
        })?;
    } else if !discarded {
        choose_value(&mut body);
    }
    let value = block_value(body, call_span);
    Ok(macro_fold::fold(&value, expected).unwrap_or(value))
}

/// The expression that has the value of `block`.
fn block_value(mut block: Block, span: Span) -> Expression {
    if let [Statement { kind: StatementKind::Expression(_), .. }] = block.statements.as_slice()
        && let Some(Statement { kind: StatementKind::Expression(value), .. }) =
            block.statements.pop()
    {
        return value;
    }
    Expression {
        kind: Box::new(ExpressionKind::Block(block)),
        span,
        ty: Default::default(),
        methods: Default::default(),
    }
}

/// Rewrites a body that returns a value into a block that ends in that value:
/// a `return` in the program's own code would leave the calling function.
/// `None` when a path has no value, or a `return` is somewhere it cannot
/// become one, such as a loop.
fn returned_value(mut block: Block) -> Option<Block> {
    let position =
        block.statements.iter().position(|statement| statement_returns(statement).is_some())?;
    let mut rest = block.statements.split_off(position + 1);
    let Statement { kind, span } = block.statements.pop()?;
    let value = match kind {
        StatementKind::Return(value) => value?,
        StatementKind::Expression(expression) => {
            let span = expression.span;
            let (condition, mut then_branch, else_branch) = match *expression.kind {
                ExpressionKind::If { condition, then_branch, else_branch } => {
                    (condition, then_branch, else_branch)
                }
                // What is left of an `if` on `@cfg`.
                ExpressionKind::Block(inner) if always_returns(&inner) => {
                    let value = block_value(returned_value(inner)?, span);
                    block
                        .statements
                        .push(Statement { kind: StatementKind::Expression(value), span });
                    return Some(block);
                }
                _ => return None,
            };
            let empty = || Block { statements: Vec::new(), span };
            let mut else_branch = else_branch.unwrap_or_else(empty);
            // What follows belongs to the branch that does not return.
            if !rest.is_empty() {
                let open = match (always_returns(&then_branch), always_returns(&else_branch)) {
                    (true, true) => None,
                    (true, false) => Some(&mut else_branch),
                    (false, true) => Some(&mut then_branch),
                    (false, false) => return None,
                };
                if let Some(open) = open {
                    let scoped = |s: &Statement| {
                        matches!(s.kind, StatementKind::Let(_) | StatementKind::Defer(_))
                    };
                    if open.statements.iter().any(scoped) {
                        // The branch's locals and defers end before what follows.
                        let scope = std::mem::replace(open, empty());
                        open.statements.push(Statement { kind: StatementKind::Block(scope), span });
                    }
                    open.statements.append(&mut rest);
                }
            }
            Expression {
                kind: Box::new(ExpressionKind::Ternary {
                    condition,
                    then_expr: Box::new(block_value(returned_value(then_branch)?, span)),
                    else_expr: Box::new(block_value(returned_value(else_branch)?, span)),
                }),
                span,
                ty: Default::default(),
                methods: Default::default(),
            }
        }
        StatementKind::Block(inner) if always_returns(&inner) => {
            block_value(returned_value(inner)?, span)
        }
        _ => return None,
    };
    block.statements.push(Statement { span: value.span, kind: StatementKind::Expression(value) });
    Some(block)
}

/// Makes an `if` at the end of `block` whose branches both end in an
/// expression give the value of the branch taken.
fn choose_value(block: &mut Block) {
    let Some(Statement { kind: StatementKind::Expression(expression), .. }) =
        block.statements.last_mut()
    else {
        return;
    };
    let span = expression.span;
    let ExpressionKind::If { condition, then_branch, else_branch: Some(else_branch) } =
        expression.kind.as_mut()
    else {
        return;
    };
    choose_value(then_branch);
    choose_value(else_branch);
    let ends_in_value = |block: &Block| {
        matches!(
            block.statements.last(),
            Some(Statement { kind: StatementKind::Expression(_), .. })
        )
    };
    if ends_in_value(then_branch) && ends_in_value(else_branch) {
        *expression.kind = ExpressionKind::Ternary {
            condition: condition.clone(),
            then_expr: Box::new(block_value(then_branch.clone(), span)),
            else_expr: Box::new(block_value(else_branch.clone(), span)),
        };
    }
}

fn always_returns(block: &Block) -> bool {
    block.statements.iter().any(|statement| match &statement.kind {
        StatementKind::Return(_) => true,
        StatementKind::Block(inner) => always_returns(inner),
        StatementKind::Expression(expression) => match expression.kind.as_ref() {
            ExpressionKind::If { then_branch, else_branch: Some(else_branch), .. } => {
                always_returns(then_branch) && always_returns(else_branch)
            }
            ExpressionKind::Block(inner) => always_returns(inner),
            _ => false,
        },
        _ => false,
    })
}

/// Finds a statement that leaves the code it is in: a `return`, or a `break`
/// or `continue` of a loop around that code.
#[derive(Default)]
struct Exits {
    returns: Option<Span>,
    leaves_loop: Option<Span>,
}

impl<'a> Visit<'a> for Exits {
    fn statement(&mut self, statement: &'a Statement) {
        match &statement.kind {
            StatementKind::Return(_) => self.returns = self.returns.or(Some(statement.span)),
            StatementKind::Break(_) | StatementKind::Continue => {
                self.leaves_loop = self.leaves_loop.or(Some(statement.span));
            }
            _ => {}
        }
        walk_statement(self, statement);
    }

    fn expression(&mut self, expression: &'a Expression) {
        match expression.kind.as_ref() {
            ExpressionKind::Lambda { .. } => {}
            ExpressionKind::While { .. }
            | ExpressionKind::For { .. }
            | ExpressionKind::ForIn { .. } => {
                let outer = self.leaves_loop;
                walk_expression(self, expression);
                self.leaves_loop = outer;
            }
            _ => walk_expression(self, expression),
        }
    }
}

fn statement_returns(statement: &Statement) -> Option<Span> {
    let mut exits = Exits::default();
    exits.statement(statement);
    exits.returns
}

fn returns_in(block: &Block) -> Option<Span> {
    block.statements.iter().find_map(statement_returns)
}

/// What a name in a macro body stands for.
#[derive(Clone)]
enum Named {
    Argument(Rc<Expression>),
    Variadic(Rc<[Expression]>),
    /// A local of the body, under a name that no caller uses.
    Local(String),
}

/// Applies hygiene renaming, parameter substitution, variadic unrolling, and
/// `.len` replacement to a macro body.
#[derive(Clone)]
struct Substitution<'a> {
    sources: &'a SourceMap,
    names: HashMap<String, Named>,
    macro_id: usize,
    errors: &'a RefCell<Vec<SemanticError>>,
}

impl Substitution<'_> {
    /// Renames a local from its declaration on.
    fn declare(&mut self, name: &mut Identifier) {
        let renamed = format!("{}_m{}", name.name, self.macro_id);
        let original = std::mem::replace(&mut name.name, renamed.clone());
        self.names.insert(original, Named::Local(renamed));
    }

    /// Renames the locals a `let` declares.
    fn declare_pattern(&mut self, pattern: &mut ast::Pattern) {
        match &mut pattern.kind {
            PatternKind::Identifier(name) | PatternKind::Move(name) => self.declare(name),
            PatternKind::Tuple(items) => {
                items.iter_mut().for_each(|item| self.declare_pattern(item))
            }
            _ => self.bind_pattern(pattern),
        }
    }

    /// Leaves the names a pattern binds alone. They cannot be renamed: a name
    /// in a pattern may also be a variant.
    fn bind_pattern(&mut self, pattern: &ast::Pattern) {
        match &pattern.kind {
            PatternKind::Identifier(name) | PatternKind::Move(name) => {
                self.names.remove(&name.name);
            }
            PatternKind::Tuple(items) => items.iter().for_each(|item| self.bind_pattern(item)),
            PatternKind::Struct { fields, .. } => {
                for field in fields {
                    match &field.pattern {
                        Some(pattern) => self.bind_pattern(pattern),
                        None => {
                            self.names.remove(&field.name.name);
                        }
                    }
                }
            }
            PatternKind::Enum { data, .. } => {
                data.iter().for_each(|data| self.bind_pattern(data));
            }
            PatternKind::Literal(_)
            | PatternKind::Wildcard
            | PatternKind::NegativeInteger(_)
            | PatternKind::Nan
            | PatternKind::Inf { .. }
            | PatternKind::Range { .. } => {}
        }
    }

    /// The variadic arguments, when `expression` names them.
    fn varargs_named(&self, expression: &Expression) -> Option<Rc<[Expression]>> {
        let ExpressionKind::Identifier(id) = expression.kind.as_ref() else {
            return None;
        };
        match self.names.get(&id.name)? {
            Named::Variadic(values) => Some(values.clone()),
            _ => None,
        }
    }

    /// What a use of a hygienic local or the variadics becomes.
    fn replacement(&self, expr: &Expression) -> Option<Expression> {
        let rewritten = |kind| Expression {
            kind: Box::new(kind),
            span: expr.span,
            ty: Default::default(),
            methods: Default::default(),
        };
        let count = |values: Rc<[Expression]>| {
            rewritten(ExpressionKind::Literal(Literal::Integer(values.len() as i128)))
        };
        match expr.kind.as_ref() {
            ExpressionKind::Identifier(id) => match self.names.get(&id.name)? {
                Named::Local(name) => Some(rewritten(ExpressionKind::Identifier(Identifier {
                    name: name.clone(),
                    span: id.span,
                }))),
                _ => None,
            },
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

impl VisitMut for Substitution<'_> {
    fn block(&mut self, block: &mut Block) {
        let mut scope = self.clone();
        let mut statements = Vec::with_capacity(block.statements.len());
        for mut statement in block.statements.drain(..) {
            // `for (x in args)` over the variadics is unrolled.
            if let StatementKind::Expression(expr) = &statement.kind
                && let ExpressionKind::ForIn { binding, iterable, body, .. } = expr.kind.as_ref()
                && let Some(varargs) = scope.varargs_named(iterable)
            {
                let mut exits = Exits::default();
                body.statements.iter().for_each(|statement| exits.statement(statement));
                if let Some(span) = exits.leaves_loop {
                    let message = msg::MACRO_VARIADIC_LOOP_EXIT.to_string();
                    self.errors.borrow_mut().push(SemanticError { message, span });
                }
                for argument in varargs.iter() {
                    let mut unrolled = body.clone();
                    let mut iteration = scope.clone();
                    let argument = Named::Argument(Rc::new(argument.clone()));
                    iteration.names.insert(binding.name.clone(), argument);
                    iteration.block(&mut unrolled);
                    statements.push(Statement {
                        kind: StatementKind::Block(unrolled),
                        span: statement.span,
                    });
                }
                continue;
            }
            scope.statement(&mut statement);
            statements.push(statement);
        }
        block.statements = statements;
    }

    fn local(&mut self, local: &mut ast::LetStatement) {
        walk_local_mut(self, local);
        self.declare_pattern(&mut local.pattern);
    }

    fn expression(&mut self, expr: &mut Expression) {
        if let ExpressionKind::Identifier(id) = expr.kind.as_ref()
            && let Some(Named::Argument(argument)) = self.names.get(&id.name)
        {
            *expr = (**argument).clone();
            // Each copy of an argument may resolve in a different scope (for
            // example inside and outside a lambda), so give it its own identity.
            // Remap per distinct id so nested expansions inside the argument
            // stay distinct from each other.
            let mut remapper = RemapExpansion(self.sources, HashMap::default());
            remapper.expression(expr);
            return;
        }
        if let Some(replacement) = self.replacement(expr) {
            *expr = replacement;
            return;
        }
        match expr.kind.as_mut() {
            ExpressionKind::Lambda { parameters, .. } => {
                let mut scope = self.clone();
                parameters.iter_mut().for_each(|parameter| scope.declare(&mut parameter.name));
                walk_expression_mut(&mut scope, expr);
            }
            ExpressionKind::For { .. } => walk_expression_mut(&mut self.clone(), expr),
            ExpressionKind::ForIn { binding, iterable, body, .. } => {
                self.expression(iterable);
                let mut scope = self.clone();
                scope.declare(binding);
                scope.block(body);
            }
            ExpressionKind::Match { expression, arms } => {
                self.expression(expression);
                for arm in arms {
                    let mut scope = self.clone();
                    if let PatternKind::Range { start, end, .. } = &mut arm.pattern.kind {
                        scope.expression(start);
                        scope.expression(end);
                    }
                    scope.bind_pattern(&arm.pattern);
                    arm.guard.iter_mut().for_each(|guard| scope.expression(guard));
                    scope.expression(&mut arm.body);
                }
            }
            _ => walk_expression_mut(self, expr),
        }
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
fn field_type(
    definition: &ast::StructItem,
    type_args: Option<&[ast::Type]>,
    field: &ast::Field,
) -> ast::Type {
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
    if let Some((path, args)) = applied_type(pattern) {
        if let ([name], None) = (path, args)
            && generics.contains(&name.name)
        {
            subst.entry(name.name.clone()).or_insert_with(|| concrete.clone());
        } else if let Some(args) = args
            && let Some((concrete_path, Some(concrete_args))) = applied_type(concrete)
            && paths_match(path, concrete_path)
        {
            for (p, c) in args.iter().zip(concrete_args) {
                unify_type(p, c, generics, subst);
            }
        }
        return;
    }
    let inner = match (pattern.kind.as_ref(), concrete.kind.as_ref()) {
        (ast::TypeKind::Slice(p), ast::TypeKind::Slice(c)) => (&p.element_type, &c.element_type),
        (ast::TypeKind::Array(p), ast::TypeKind::Array(c)) => (&p.element_type, &c.element_type),
        (ast::TypeKind::Pointer(p), ast::TypeKind::Pointer(c)) => (&p.inner, &c.inner),
        (ast::TypeKind::Optional(p), ast::TypeKind::Optional(c)) => (p, c),
        (ast::TypeKind::Reference(p), ast::TypeKind::Reference(c)) => (&p.inner, &c.inner),
        (ast::TypeKind::Tuple(p), ast::TypeKind::Tuple(c)) => {
            for (p, c) in p.iter().zip(c) {
                unify_type(p, c, generics, subst);
            }
            return;
        }
        _ => return,
    };
    unify_type(inner.0, inner.1, generics, subst);
}

/// The path and type arguments of a named or generic type.
fn applied_type(ty: &ast::Type) -> Option<(&[ast::Identifier], Option<&[ast::Type]>)> {
    match ty.kind.as_ref() {
        ast::TypeKind::Named(named) => Some((&named.path, named.generics.as_deref())),
        ast::TypeKind::Generic(generic) => Some((
            std::slice::from_ref(&generic.name),
            Some(generic.args.as_slice()).filter(|args| !args.is_empty()),
        )),
        _ => None,
    }
}

fn infer_generic_param_type(
    param_name: &str,
    def: &MacroDef,
    args: &[Expression],
) -> Option<ast::Type> {
    for (i, p) in def.parameters.iter().enumerate() {
        if i < args.len() && type_uses_param(&p.param_type, param_name) {
            return infer_type_from_expr(&args[i]);
        }
    }
    args.first().and_then(infer_type_from_expr)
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
        ExpressionKind::Literal(lit) => {
            let primitive = match lit {
                Literal::Integer(_) => ast::PrimitiveType::I32,
                Literal::Float(_) => ast::PrimitiveType::F64,
                Literal::String(_) => ast::PrimitiveType::Str,
                Literal::Char(_) => ast::PrimitiveType::Char,
                Literal::Bool(_) => ast::PrimitiveType::Bool,
                Literal::Complex(..) | Literal::Null => return None,
            };
            let kind = Box::new(ast::TypeKind::Primitive(primitive));
            Some(ast::Type { kind, span: expr.span })
        }
        ExpressionKind::TypeName(ty) => Some(ty.clone()),
        ExpressionKind::Cast { target_type, .. } => Some((**target_type).clone()),
        _ => None,
    }
}
