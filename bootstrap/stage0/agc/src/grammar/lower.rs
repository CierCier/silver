//! Lowers an Elise `SourceGraph` into a strongly-typed Silver `ast::Program`.

use crate::diagnostics::Diagnostic;
use crate::lexer::{LexToken, Span};
use crate::parser::ast::*;
use crate::parser::prt_parser::PRT_Parser;
use elise_core::SourceGraph;

/// Parses the text of `file`. A program with a syntax error is never returned:
/// codegen would report its missing parts far from the real cause.
pub fn parse_source(source: &str, file: u32) -> Result<Program, Vec<Diagnostic>> {
    let graph = super::parse_ag(source);
    let program = lower_source_graph(&graph, file)?;
    if !graph.has_errors() {
        return Ok(program);
    }
    let errors = graph.errors().iter().map(|error| {
        let span = Span {
            start: error.start as usize,
            end: error.end as usize,
            file,
            ..Default::default()
        };
        Diagnostic::error(span, error.message.clone())
    });
    Err(errors.collect())
}

/// Lowers a `SourceGraph` produced by `parse_ag` into a Silver `ast::Program`.
fn lower_source_graph(graph: &SourceGraph, file: u32) -> Result<Program, Vec<Diagnostic>> {
    let src = graph.text();
    let mut comments = Vec::new();

    let all_tokens = crate::lexer::lex_with_source(src, file).map_err(|errors| {
        let errors = errors.into_iter();
        errors.map(|error| Diagnostic::error(error.span, error.kind.to_string())).collect::<Vec<_>>()
    })?;

    let code_tokens: Vec<LexToken> = all_tokens
        .into_iter()
        .filter(|token| match &token.kind {
            crate::lexer::Token::Comment { kind, text } => {
                comments.push(CommentItem {
                    kind: *kind,
                    text: text.clone(),
                    span: token.span,
                });
                false
            }
            crate::lexer::Token::Eof => false,
            _ => true,
        })
        .collect();

    let mut parser = PRT_Parser::new(None);
    let mut program = parser
        .parse_program(&code_tokens)
        .map_err(|error| vec![Diagnostic::error(*error.span(), error.to_string())])?;
    program.comments = comments;
    Ok(program)
}
