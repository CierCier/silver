pub mod ast;
#[cfg(test)]
mod const_generics_tests;
pub mod error;
pub mod expr_parser;
pub mod import_hook;
pub mod prt_parser;
mod recover;
pub mod visit;

pub use ast::*;
pub use error::ParseError;
pub use import_hook::FileImportResolverHook;
pub use recover::{parse_recovering, source_tokens};

use crate::diagnostics::Diagnostic;
use crate::lexer::{LexToken, Token, lex_with_source};

/// Parses the text of `file`. A program with a syntax error is never returned:
/// codegen would report its missing parts far from the real cause.
pub fn parse_source(source: &str, file: u32) -> Result<Program, Vec<Diagnostic>> {
    let tokens = lex_with_source(source, file).map_err(|errors| {
        errors.into_iter().map(|error| Diagnostic::error(error.span, error.kind.to_string())).collect::<Vec<_>>()
    })?;
    parse_tokens(tokens).map_err(|error| vec![Diagnostic::error(*error.span(), error.to_string())])
}

pub fn parse_tokens(tokens: Vec<LexToken>) -> Result<Program, ParseError> {
    let (tokens, comments) = split_comments(tokens);
    let mut program = prt_parser::PRT_Parser::new().parse_program(&tokens)?;
    program.comments = comments;
    Ok(program)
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
