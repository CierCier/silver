//! Forms that Silver no longer accepts.
//!
//! The parser still recognizes each one, so that the error names its
//! replacement (`C4` in docs/spec/changing-silver.md). It rejects them here,
//! before any of them can reach a later pass.

use super::ParseError;
use crate::diagnostics::messages::retired;
use crate::lexer::{LexToken, Token};

/// The first token in `tokens` that only a retired form spells.
pub(super) fn retired_tokens(tokens: &[LexToken]) -> Result<(), ParseError> {
    for token in tokens {
        let message = match &token.kind {
            Token::Lifetime(_) => retired::LIFETIME,
            _ => continue,
        };
        return Err(ParseError { message: message.to_string(), span: token.span });
    }
    Ok(())
}
