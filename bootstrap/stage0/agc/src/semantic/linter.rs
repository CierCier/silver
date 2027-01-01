//! Linter and compiler warning passes.
//!
//! Checks Silver AST programs for:
//! 1. Unused local variables and parameters (with `_` prefix ignore support).
//! 2. Unreachable statements following unconditional terminators (return, break, continue).
//!
//! Warnings are filtered to user source files (inlined standard library files
//! do not produce lint warnings).

use crate::diagnostics::{DiagnosticCode, messages as msg};
use crate::lexer::Span;
use crate::parser::ast;
use crate::parser::visit::{Visit, walk_expression, walk_local};
use crate::source_map::SourceMap;
use rustc_hash::FxHashSet;

#[derive(Debug, Clone)]
pub struct LintWarning {
    pub code: DiagnosticCode,
    pub message: String,
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct WarningConfig {
    pub unused_variables: bool,
    pub unused_parameters: bool,
    pub unreachable_code: bool,
    /// Inferred unsafe operations (`semantic/unsafety.rs`).
    pub unsafe_operations: bool,
    pub warnings_as_errors: bool,
}

impl Default for WarningConfig {
    fn default() -> Self {
        Self {
            unused_variables: true,
            unused_parameters: true,
            unreachable_code: true,
            unsafe_operations: true,
            warnings_as_errors: false,
        }
    }
}

impl WarningConfig {
    pub fn from_flags(flags: &[String]) -> Self {
        let mut cfg = Self::default();
        for flag in flags {
            match flag.as_str() {
                "all" | "Wall" | "extra" | "Wextra" => {
                    cfg.unused_variables = true;
                    cfg.unused_parameters = true;
                    cfg.unreachable_code = true;
                    cfg.unsafe_operations = true;
                }
                "unsafe" | "Wunsafe" => cfg.unsafe_operations = true,
                "no-unsafe" | "Wno-unsafe" => cfg.unsafe_operations = false,
                "unused" | "Wunused" | "unused-variables" | "Wunused-variables" => {
                    cfg.unused_variables = true;
                    cfg.unused_parameters = true;
                }
                "unreachable-code" | "Wunreachable-code" => {
                    cfg.unreachable_code = true;
                }
                "error" | "Werror" => {
                    cfg.warnings_as_errors = true;
                }
                "no-unused" | "Wno-unused" | "no-unused-variables" | "Wno-unused-variables" => {
                    cfg.unused_variables = false;
                    cfg.unused_parameters = false;
                }
                "no-unreachable-code" | "Wno-unreachable-code" => {
                    cfg.unreachable_code = false;
                }
                "no-error" | "Wno-error" => {
                    cfg.warnings_as_errors = false;
                }
                "no-all" | "Wno-all" => {
                    cfg.unused_variables = false;
                    cfg.unused_parameters = false;
                    cfg.unreachable_code = false;
                    cfg.unsafe_operations = false;
                }
                _ => {}
            }
        }
        cfg
    }
}

#[derive(Debug, Clone)]
struct Binding {
    name: String,
    span: Span,
    is_param: bool,
    used: bool,
}

struct Linter<'a> {
    sources: &'a SourceMap,
    config: &'a WarningConfig,
    const_reads: &'a FxHashSet<(u32, usize)>,
    warnings: Vec<LintWarning>,
    scopes: Vec<Vec<Binding>>,
}

impl<'a> Linter<'a> {
    fn push_scope(&mut self) {
        self.scopes.push(Vec::new());
    }

    fn pop_scope(&mut self) {
        if let Some(scope) = self.scopes.pop() {
            for b in scope {
                if b.used
                    || b.name.starts_with('_')
                    || b.name.starts_with('.')
                    || !self.is_user_file(b.span.file)
                {
                    continue;
                }
                let message = if b.is_param {
                    self.config.unused_parameters.then(|| msg::unused_parameter(&b.name))
                } else {
                    self.config.unused_variables.then(|| msg::unused_variable(&b.name))
                };
                self.warnings.extend(message.map(|message| LintWarning {
                    message,
                    span: b.span,
                    code: if b.is_param {
                        DiagnosticCode::UnusedParameter
                    } else {
                        DiagnosticCode::UnusedVariable
                    },
                }));
            }
        }
    }

    fn is_user_file(&self, file_id: u32) -> bool {
        if file_id == 0 {
            return true;
        }
        if let Some(sf) = self.sources.file(file_id) {
            // Windows paths use backslashes; without this, std lints reach
            // users. On Unix a backslash is a filename character.
            let path = if cfg!(windows) { sf.path.replace('\\', "/") } else { sf.path.clone() };
            !path.contains("/std/") && !path.starts_with("std/")
        } else {
            true
        }
    }

    fn add_binding(&mut self, name: &str, span: Span, is_param: bool) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.push(Binding {
                name: name.to_string(),
                span,
                is_param,
                used: self.const_reads.contains(&(span.file, span.start)),
            });
        }
    }

    fn mark_used(&mut self, name: &str) {
        for scope in self.scopes.iter_mut().rev() {
            for b in scope.iter_mut().rev() {
                if b.name == name {
                    b.used = true;
                    return;
                }
            }
        }
    }

    fn lint_program(&mut self, program: &ast::Program) {
        for item in &program.items {
            match &item.kind {
                ast::ItemKind::Function(func) => {
                    self.lint_function(&func.parameters, &func.body, false)
                }
                ast::ItemKind::Impl(imp) => {
                    for member in &imp.items {
                        if let ast::ImplItemKind::Function(func) = member {
                            // Do not warn on "self" parameter
                            self.lint_function(&func.parameters, &func.body, true);
                        }
                    }
                }
                _ => {}
            }
        }
    }

    fn lint_function(&mut self, parameters: &[ast::Parameter], body: &ast::Block, method: bool) {
        self.push_scope();
        for param in parameters {
            if !(method && param.name.name == "self") {
                self.add_binding(&param.name.name, param.name.span, true);
            }
        }
        self.block(body);
        self.pop_scope();
    }

    fn add_pattern_bindings(&mut self, pattern: &ast::Pattern) {
        match &pattern.kind {
            ast::PatternKind::Identifier(ident) => {
                self.add_binding(&ident.name, ident.span, false);
            }
            ast::PatternKind::Tuple(items) => {
                for item in items {
                    self.add_pattern_bindings(item);
                }
            }
            _ => {}
        }
    }
}

impl<'ast> Visit<'ast> for Linter<'_> {
    fn block(&mut self, block: &'ast ast::Block) {
        self.push_scope();
        let mut terminated = false;
        let mut warned_unreachable = false;

        for stmt in &block.statements {
            if terminated && self.config.unreachable_code && !warned_unreachable {
                if self.is_user_file(stmt.span.file) {
                    self.warnings.push(LintWarning {
                        code: DiagnosticCode::UnreachableCode,
                        message: msg::UNREACHABLE_STATEMENT.to_string(),
                        span: stmt.span,
                    });
                }
                warned_unreachable = true;
            }

            self.statement(stmt);

            if statement_terminates(stmt) {
                terminated = true;
            }
        }
        self.pop_scope();
    }

    fn local(&mut self, local: &'ast ast::LetStatement) {
        walk_local(self, local);
        self.add_pattern_bindings(&local.pattern);
    }

    fn expression(&mut self, expr: &'ast ast::Expression) {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Lambda { parameters, captures, body } => {
                captures.iter().for_each(|capture| self.expression(&capture.value));
                self.push_scope();
                for parameter in parameters {
                    self.add_binding(&parameter.name.name, parameter.name.span, true);
                }
                self.block(body);
                self.pop_scope();
            }
            ast::ExpressionKind::Identifier(ident) => self.mark_used(&ident.name),
            ast::ExpressionKind::For { .. } => {
                self.push_scope();
                walk_expression(self, expr);
                self.pop_scope();
            }
            ast::ExpressionKind::ForIn { binding, iterable, body, .. } => {
                self.expression(iterable);
                self.push_scope();
                self.add_binding(&binding.name, binding.span, false);
                self.block(body);
                self.pop_scope();
            }
            ast::ExpressionKind::Match { expression, arms } => {
                self.expression(expression);
                for arm in arms {
                    if let ast::PatternKind::Range { start, end, .. } = &arm.pattern.kind {
                        self.expression(start);
                        self.expression(end);
                    }
                    self.push_scope();
                    if let ast::PatternKind::Identifier(ident) = &arm.pattern.kind {
                        self.add_binding(&ident.name, ident.span, false);
                    }
                    if let Some(guard) = &arm.guard {
                        self.expression(guard);
                    }
                    self.expression(&arm.body);
                    self.pop_scope();
                }
            }
            _ => walk_expression(self, expr),
        }
    }
}

fn statement_terminates(stmt: &ast::Statement) -> bool {
    match &stmt.kind {
        ast::StatementKind::Return(_)
        | ast::StatementKind::Break
        | ast::StatementKind::Continue => true,
        ast::StatementKind::Expression(expr) => match expr.kind.as_ref() {
            ast::ExpressionKind::Call { function, .. } => {
                matches!(
                    function.kind.as_ref(),
                    ast::ExpressionKind::Identifier(id)
                        if matches!(
                            id.name.as_str(),
                            "abort"
                                | "silver_rt_abort"
                                | "exit"
                                | "sys_exit"
                                | "sys_exit_group"
                                | "__optional_abort"
                                | "__result_abort"
                        )
                )
            }
            _ => false,
        },
        _ => false,
    }
}

/// Run all lint warning checks on `program`. `reads` holds the declarations of
/// bindings that compile-time evaluation read, which count as used.
pub(crate) fn lint_with_const_reads(
    program: &ast::Program,
    sources: &SourceMap,
    config: &WarningConfig,
    reads: &FxHashSet<(u32, usize)>,
) -> Vec<LintWarning> {
    let mut linter =
        Linter { sources, config, const_reads: reads, warnings: Vec::new(), scopes: Vec::new() };
    linter.lint_program(program);
    linter.warnings
}
