pub mod ast;
mod cursor;
mod expressions;
pub mod import_hook;
mod items;
mod patterns;
mod recover;
mod statements;
mod types;
#[cfg(test)]
mod tests;
pub mod visit;

pub use ast::*;
pub use import_hook::FileImportResolverHook;
pub(crate) use items::classify_impl_method;
pub(crate) use patterns::HIDDEN_PREFIX;
pub use recover::{parse_recovering, source_tokens};

use crate::diagnostics::Diagnostic;
use crate::lexer::{LexToken, Span, Token, lex_with_source};
use cursor::{Names, Parser};

/// Why a file did not parse, and where.
#[derive(Debug, Clone, PartialEq)]
pub struct ParseError {
    pub message: String,
    pub span: Span,
}

impl std::fmt::Display for ParseError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.message)
    }
}

impl std::error::Error for ParseError {}

/// Parses the text of `file`. A program with a syntax error is never returned:
/// codegen would report its missing parts far from the real cause.
pub fn parse_source(source: &str, file: u32) -> Result<Program, Vec<Diagnostic>> {
    parse_published(source, file, &[])
}

/// Parses a declaration cut out of a module where `type_names` are types.
pub fn parse_published(source: &str, file: u32, type_names: &[String]) -> Result<Program, Vec<Diagnostic>> {
    let tokens = lex_with_source(source, file).map_err(|errors| {
        errors.into_iter().map(|error| Diagnostic::error(error.span, error.kind.to_string())).collect::<Vec<_>>()
    })?;
    parse_with(tokens, Names::of_types(type_names))
        .map_err(|error| vec![Diagnostic::error(error.span, error.message)])
}

pub fn parse_tokens(tokens: Vec<LexToken>) -> Result<Program, ParseError> {
    parse_with(tokens, Names::default())
}

fn parse_with(tokens: Vec<LexToken>, names: Names) -> Result<Program, ParseError> {
    let (tokens, comments) = split_comments(tokens);
    let mut program = Parser::new(&tokens, names).program()?;
    program.comments = comments;
    Ok(program)
}

/// The names that are types in `source`, which `parse_published` needs to read
/// one of its declarations. `source` has parsed before.
pub fn type_names(source: &str) -> Vec<String> {
    let Ok(tokens) = lex_with_source(source, 0) else {
        return Vec::new();
    };
    let (tokens, _) = split_comments(tokens);
    let mut parser = Parser::new(&tokens, Names::default());
    let _ = parser.program();
    let mut names: Vec<String> = parser.names.types.into_iter().collect();
    names.sort_unstable();
    names
}

/// The parser never sees comments; the program keeps them in source order.
fn split_comments(tokens: Vec<LexToken>) -> (Vec<LexToken>, Vec<CommentItem>) {
    let mut comments = Vec::new();
    let mut code = Vec::with_capacity(tokens.len());
    for token in tokens {
        match token.kind {
            Token::Comment { kind, text } => comments.push(CommentItem { kind, text, span: token.span }),
            Token::Eof => {}
            _ => code.push(token),
        }
    }
    (code, comments)
}
