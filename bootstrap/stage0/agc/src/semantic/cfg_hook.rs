//! Folds `@cfg(key)` expressions and prunes dead branches, before symbol
//! analysis and type checking:
//!   - `@cfg(key)` with `key` absent from the cfg set → literal `false`.
//!   - `@cfg(key)` with a custom key present → literal `true`.
//!   - `@cfg(cpu.feature)` with the key present → identifier `g_has_feature`,
//!     the runtime probe global set by `__silver_cpu_init` before `main`.
//!   - `if (true/false)` with a literal condition collapses to the live
//!     branch. This is required, not an optimization: the dead branch may
//!     reference items the cfg gate removed, so type checking must never see
//!     it. Malformed `@cfg` calls are left untouched and fail in typeck with
//!     the unknown-builtin-macro diagnostic.

use crate::cfg::CfgSet;
use crate::lexer::Span;
use crate::parser::ast;
use crate::parser::visit::{VisitMut, walk_block_mut, walk_expression_mut, walk_item_mut};
use crate::source_map::SourceMap;

/// Fold every `@cfg(...)` expression in the program and collapse
/// constant-condition ifs. Runs after the item gate and before semantic
/// analysis, because the analyzer validates identifiers: dead branches
/// referencing gated-out items must already be gone.
pub fn fold_and_prune(program: &mut ast::Program, cfg: &CfgSet, sources: &SourceMap) {
    let mut fold = Fold { cfg, sources };
    program.items.iter_mut().for_each(|item| fold.item(item));
}

struct Fold<'a> {
    cfg: &'a CfgSet,
    sources: &'a SourceMap,
}

impl Fold<'_> {
    /// Expands the builtin macros that depend on the cfg set or on where
    /// they are written. Other calls keep their name, and their arguments
    /// fold, since a user macro may pass one on to where nothing folds it.
    fn builtin(&mut self, expression: &mut ast::Expression) {
        let ast::ExpressionKind::MacroCall { name, args } = expression.kind.as_ref() else {
            return;
        };
        let span = expression.span;
        // An expansion may hold `@cfg(debug)` of its own, which folds so that
        // release builds compile an assertion away entirely.
        let (folded, again) = match name.name.as_str() {
            "cfg" => (eval_cfg_call(self.cfg, args, span), false),
            "assert" => (expand_assert(self.sources, args, span), true),
            "dbg" => (expand_dbg(self.sources, args, span), true),
            "file" if args.is_empty() => {
                let file = ast::Literal::String(file_name(self.sources, span));
                (Some(literal(file, span)), false)
            }
            "line" if args.is_empty() => {
                (Some(literal(ast::Literal::Integer(span.start_line as i128), span)), false)
            }
            "column" if args.is_empty() => {
                (Some(literal(ast::Literal::Integer(span.start_col as i128), span)), false)
            }
            _ => (None, false),
        };
        match folded {
            Some(folded) => {
                *expression = folded;
                if again {
                    self.expression(expression);
                }
            }
            None => walk_expression_mut(self, expression),
        }
    }
}

impl VisitMut for Fold<'_> {
    fn item(&mut self, item: &mut ast::Item) {
        match &mut item.kind {
            ast::ItemKind::Trait(trait_item) => {
                for member in &mut trait_item.items {
                    if let ast::TraitItemKind::Function(f) = member
                        && let Some(body) = &mut f.default_body
                    {
                        self.block(body);
                    }
                }
            }
            // Defensive: expansion runs before folding, so no CfgIf survives.
            // Recurse anyway so direct fold_and_prune callers still fold inner.
            ast::ItemKind::CfgIf(cfg_if) => {
                for inner in cfg_if.then_items.iter_mut().chain(cfg_if.else_items.iter_mut()) {
                    self.item(inner);
                }
            }
            _ => walk_item_mut(self, item),
        }
    }

    fn expression(&mut self, expression: &mut ast::Expression) {
        let span = expression.span;
        match expression.kind.as_mut() {
            ast::ExpressionKind::MacroCall { .. } => self.builtin(expression),
            // A constant condition keeps only the live branch.
            ast::ExpressionKind::If { condition, then_branch, else_branch } => {
                self.expression(condition);
                if let ast::ExpressionKind::Literal(ast::Literal::Bool(value)) = &*condition.kind {
                    let mut chosen = if *value {
                        then_branch.clone()
                    } else {
                        else_branch
                            .clone()
                            .unwrap_or_else(|| ast::Block { statements: Vec::new(), span })
                    };
                    walk_block_mut(self, &mut chosen);
                    *expression = expr(ast::ExpressionKind::Block(chosen), span);
                } else {
                    self.block(then_branch);
                    if let Some(else_branch) = else_branch {
                        self.block(else_branch);
                    }
                }
            }
            ast::ExpressionKind::Ternary { condition, then_expr, else_expr } => {
                self.expression(condition);
                if let ast::ExpressionKind::Literal(ast::Literal::Bool(value)) = &*condition.kind {
                    let mut chosen = (**if *value { then_expr } else { else_expr }).clone();
                    self.expression(&mut chosen);
                    *expression = chosen;
                } else {
                    self.expression(then_expr);
                    self.expression(else_expr);
                }
            }
            // Short-circuit-safe folding: `false && X` is false and `true && X`
            // is X, likewise for `||`. The skipped side was never evaluated.
            ast::ExpressionKind::Binary { left, right, operator } => {
                self.expression(left);
                self.expression(right);
                let decides = match operator {
                    ast::BinaryOperator::LogicalAnd => false,
                    ast::BinaryOperator::LogicalOr => true,
                    _ => return,
                };
                if let ast::ExpressionKind::Literal(ast::Literal::Bool(value)) = &*left.kind {
                    *expression = if *value == decides {
                        literal(ast::Literal::Bool(decides), span)
                    } else {
                        (**right).clone()
                    };
                }
            }
            ast::ExpressionKind::Unary { operator, operand } => {
                self.expression(operand);
                if *operator == ast::UnaryOperator::Not
                    && let ast::ExpressionKind::Literal(ast::Literal::Bool(value)) = &*operand.kind
                {
                    *expression = literal(ast::Literal::Bool(!value), span);
                }
            }
            _ => walk_expression_mut(self, expression),
        }
    }
}

fn expr(kind: ast::ExpressionKind, span: Span) -> ast::Expression {
    ast::Expression {
        kind: Box::new(kind),
        span,
        ty: Default::default(),
        methods: Default::default(),
    }
}

fn literal(value: ast::Literal, span: Span) -> ast::Expression {
    expr(ast::ExpressionKind::Literal(value), span)
}

fn identifier(name: &str, span: Span) -> ast::Identifier {
    ast::Identifier { name: name.to_string(), span }
}

fn variable(name: &str, span: Span) -> ast::Expression {
    expr(ast::ExpressionKind::Identifier(identifier(name, span)), span)
}

fn file_name(sources: &SourceMap, span: Span) -> String {
    sources.path(span.file).unwrap_or_else(|| "<unknown>".to_string())
}

fn macro_call(name: &str, args: Vec<ast::MacroArg>, span: Span) -> ast::Expression {
    expr(ast::ExpressionKind::MacroCall { name: identifier(name, span), args }, span)
}

fn statement(value: ast::Expression, span: Span) -> ast::Statement {
    ast::Statement { kind: ast::StatementKind::Expression(value), span }
}

/// `if (condition) { body; }`
fn when(condition: ast::Expression, body: ast::Expression, span: Span) -> ast::Expression {
    let then_branch = ast::Block { statements: vec![statement(body, span)], span };
    let condition = Box::new(condition);
    expr(ast::ExpressionKind::If { condition, then_branch, else_branch: None }, span)
}

/// Expand `@assert(cond)` / `@assert(cond, "message")` into
/// `if (@cfg(debug)) { if (!(cond)) { __silver_assert_failed(file, line, msg); } }`.
/// The cfg fold then keeps the check in debug builds and prunes it in
/// release builds (the report call is never referenced there). Returns None
/// for malformed calls, which then fail in typeck as an unknown macro.
/// The function a failed `@assert` calls, which `std.mem.memory` defines.
pub(crate) const ASSERT_FAILED: &str = "__silver_assert_failed";

fn expand_assert(
    sources: &SourceMap,
    args: &[ast::MacroArg],
    span: Span,
) -> Option<ast::Expression> {
    let (cond, message) = match args {
        [ast::MacroArg::Expression(cond)] => {
            (cond, literal(ast::Literal::String("assertion failed".to_string()), span))
        }
        [ast::MacroArg::Expression(cond), ast::MacroArg::Expression(message)] => {
            (cond, message.clone())
        }
        _ => return None,
    };
    let arguments = vec![
        literal(ast::Literal::String(file_name(sources, span)), span),
        literal(ast::Literal::Integer(span.start_line as i128), span),
        message,
    ];
    let function = Box::new(variable(ASSERT_FAILED, span));
    let report = expr(ast::ExpressionKind::Call { function, arguments }, span);
    let failed = ast::ExpressionKind::Unary {
        operator: ast::UnaryOperator::Not,
        operand: Box::new(cond.clone()),
    };
    let debug = macro_call("cfg", vec![ast::MacroArg::Identifier(identifier("debug", span))], span);
    Some(when(debug, when(expr(failed, span), report, span), span))
}

fn expand_dbg(sources: &SourceMap, args: &[ast::MacroArg], span: Span) -> Option<ast::Expression> {
    let [ast::MacroArg::Expression(inner)] = args else {
        return None;
    };
    let expr_text = sources
        .file(inner.span.file)
        .and_then(|f| {
            let text = f.text.get(inner.span.start..inner.span.end)?.trim();
            (!text.is_empty()).then(|| text.to_string())
        })
        .unwrap_or_else(|| "<expr>".to_string());

    let var_name = format!("__silver_dbg_{}", sources.expansions().next_binding());
    let format = format!(
        "[{}:{}:{}] {} = {{}}",
        file_name(sources, span),
        span.start_line,
        span.start_col,
        expr_text
    );

    let binding = ast::LetStatement {
        pattern: ast::Pattern {
            kind: ast::PatternKind::Identifier(identifier(&var_name, span)),
            span,
        },
        type_annotation: None,
        initializer: Some(inner.clone()),
        is_mutable: false,
        is_static: false,
        is_volatile: false,
    };
    let print = macro_call(
        "eprintln",
        vec![
            ast::MacroArg::Expression(literal(ast::Literal::String(format), span)),
            ast::MacroArg::Expression(variable(&var_name, span)),
        ],
        span,
    );
    let result = expr(ast::ExpressionKind::Move(Box::new(variable(&var_name, span))), span);
    let statements = vec![
        ast::Statement { kind: ast::StatementKind::Let(binding), span },
        statement(print, span),
        statement(result, span),
    ];
    Some(expr(ast::ExpressionKind::Block(ast::Block { statements, span }), span))
}

/// Evaluate `@cfg(...)` against the cfg set. Returns `None` (leave the call
/// for typeck to reject) when the arguments are malformed.
fn eval_cfg_call(cfg: &CfgSet, args: &[ast::MacroArg], span: Span) -> Option<ast::Expression> {
    if args.len() != 1 {
        return None;
    }
    let key = match &args[0] {
        ast::MacroArg::Expression(expr) => expression_key(expr)?,
        ast::MacroArg::Identifier(id) => id.name.clone(),
        _ => return None,
    };
    if !cfg.contains(&key) {
        return Some(literal(ast::Literal::Bool(false), span));
    }
    if let Some(suffix) = key.strip_prefix("cpu.") {
        // Present CPU feature: fold to a read of the runtime probe global
        // (`g_has_<feature>`) initialized by `__silver_cpu_init` in
        // std/cpu.ag. Unknown features surface as unknown-variable errors in
        // typeck when std/cpu.ag does not define the global.
        let global = format!("g_has_{}", sanitize_feature(suffix));
        return Some(variable(&global, span));
    }
    Some(literal(ast::Literal::Bool(true), span))
}

/// Extract a dotted key like `cpu.sse41` from an argument expression
/// (`cpu.sse41` parses as a field-access chain; strings are accepted too).
fn expression_key(expr: &ast::Expression) -> Option<String> {
    match &*expr.kind {
        ast::ExpressionKind::Identifier(id) => Some(id.name.clone()),
        ast::ExpressionKind::Literal(ast::Literal::String(value)) => Some(value.clone()),
        ast::ExpressionKind::FieldAccess { object, field } => {
            Some(format!("{}.{}", expression_key(object)?, field.name))
        }
        _ => None,
    }
}

/// Map a feature suffix to a global name: `sse4.1` → `sse4_1`.
fn sanitize_feature(suffix: &str) -> String {
    suffix
        .chars()
        .map(|ch| if ch.is_ascii_alphanumeric() || ch == '_' { ch } else { '_' })
        .collect()
}
