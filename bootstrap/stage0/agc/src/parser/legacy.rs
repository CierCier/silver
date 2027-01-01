//! Forms that Silver no longer accepts.
//!
//! The parser still recognizes each one, so that the error names its
//! replacement (`C4` in docs/spec/changing-silver.md). It rejects them here,
//! before any of them can reach a later pass.

use super::ParseError;
use super::ast;
use super::cursor::Parser;
use crate::diagnostics::messages::retired;
use crate::lexer::{LexToken, Token};

/// The first token in `tokens` that only a retired form spells.
pub(super) fn retired_tokens(tokens: &[LexToken]) -> Result<(), ParseError> {
    for token in tokens {
        let message = match &token.kind {
            Token::Lifetime(_) => retired::LIFETIME,
            Token::Increment => retired::INCREMENT,
            Token::Decrement => retired::DECREMENT,
            _ => continue,
        };
        return Err(ParseError { message: message.to_string(), span: token.span });
    }
    Ok(())
}

/// The source of `tokens`, with a space after each comma and between words.
fn spelled(tokens: &[LexToken]) -> String {
    let is_word = |c: char| c == '_' || c.is_alphanumeric();
    tokens.iter().map(|token| token.text.as_str()).fold(String::new(), |mut text, part| {
        if text.ends_with(is_word) && part.starts_with(is_word) {
            text.push(' ');
        }
        text.push_str(part);
        if part == "," {
            text.push(' ');
        }
        text
    })
}

impl Parser<'_> {
    /// `static` among the qualifiers of a top-level declaration, which
    /// `private` replaces. A local can still be `static`.
    pub(super) fn retired_static_item(&self) -> Result<(), ParseError> {
        let qualifiers = self.tokens[self.pos..self.end].iter().take_while(|token| {
            matches!(token.kind, Token::Static | Token::Volatile | Token::Const)
        });
        match qualifiers.into_iter().find(|token| token.kind == Token::Static) {
            Some(token) => {
                Err(ParseError { message: retired::STATIC_ITEM.to_string(), span: token.span })
            }
            None => Ok(()),
        }
    }

    /// `T a = 1, b;`, at the comma: one declaration names one variable.
    pub(super) fn retired_declarator_list<T>(
        &self,
        type_tokens: std::ops::Range<usize>,
    ) -> Result<T, ParseError> {
        let ty = spelled(&self.tokens[type_tokens]);
        Err(ParseError { message: retired::declarator_list(&ty), span: self.here() })
    }

    /// `R(A) name = value;`, at the `=`, for a `ty` written at `type_tokens`: the
    /// types of the parameters follow the name.
    pub(super) fn retired_function_pointer(
        &self,
        ty: &ast::Type,
        type_tokens: std::ops::Range<usize>,
        name: &ast::Identifier,
    ) -> Result<(), ParseError> {
        if !matches!(*ty.kind, ast::TypeKind::Function(_)) {
            return Ok(());
        }
        let end = type_tokens.end;
        let open =
            type_tokens.clone().find(|&index| self.close_of(index) == Some(end - 1)).unwrap_or(end);
        let result = spelled(&self.tokens[type_tokens.start..open]);
        let parameters = spelled(&self.tokens[open..end]);
        let message = retired::function_pointer(&result, &parameters, &name.name);
        Err(ParseError { message, span: name.span })
    }

    /// `let a, b = ...`, which destructures as `let [a, b] = ...`.
    pub(super) fn retired_let_list<T>(&self) -> Result<T, ParseError> {
        let names =
            self.tokens[self.pos..self.end].iter().take_while(|token| token.kind != Token::Assign);
        let names = spelled(&names.cloned().collect::<Vec<_>>());
        Err(ParseError { message: retired::let_list(names.trim_end()), span: self.here() })
    }

    /// `&str` as a declared type, which read as `[u8]`. A type is tried, not
    /// required, so the error waits in `type_error` for the item to fail.
    pub(super) fn retired_str_view<T>(&mut self, span: crate::lexer::Span) -> Option<T> {
        self.type_error = Some(ParseError { message: retired::STR_VIEW.to_string(), span });
        None
    }

    /// `(move T x) => ...`, at the `move`: a parameter takes its argument by
    /// value without it.
    pub(super) fn retired_move_parameter<T>(&self) -> Result<T, ParseError> {
        Err(ParseError { message: retired::MOVE_PARAMETER.to_string(), span: self.here() })
    }

    /// `a[start:end:step]`, at the second `:`.
    pub(super) fn retired_slice_step<T>(&self) -> Result<T, ParseError> {
        Err(ParseError { message: retired::SLICE_STEP.to_string(), span: self.here() })
    }

    /// `break value;`, at the value: a loop yields no value.
    pub(super) fn retired_break_value<T>(&self) -> Result<T, ParseError> {
        Err(ParseError { message: retired::BREAK_VALUE.to_string(), span: self.here() })
    }

    /// `for *x in v` or `for const *x in v`, at the `*`.
    pub(super) fn retired_pointer_binding<T>(&self) -> Result<T, ParseError> {
        Err(ParseError { message: retired::POINTER_BINDING.to_string(), span: self.here() })
    }

    /// `(T)value`, at the `(` that `close` ends.
    pub(super) fn retired_cast<T>(&self, close: usize, ty: &ast::Type) -> Result<T, ParseError> {
        use ast::PrimitiveType as P;
        let open = self.pos + 1;
        let written = spelled(&self.tokens[open..close]);
        let form = match ty.kind.as_ref() {
            ast::TypeKind::Pointer(_) => {
                retired::CastForm::Pointer(spelled(&self.tokens[open..close - 1]))
            }
            ast::TypeKind::Reference(_) => retired::CastForm::Reference,
            ast::TypeKind::Function(_) => retired::CastForm::Function,
            ast::TypeKind::Primitive(primitive) => match primitive {
                P::Bool => retired::CastForm::Bool,
                P::F32 | P::F64 | P::F80 | P::Char | P::Str | P::Void => retired::CastForm::Other,
                _ => retired::CastForm::Integer,
            },
            _ => retired::CastForm::Other,
        };
        let span = self.here().with_end(self.tokens[close].span.end);
        Err(ParseError { message: retired::cast(&written, form), span })
    }

    /// The attribute named `name`, at the cursor, when only a retired form
    /// spells it.
    pub(super) fn retired_attribute(&self, name: &str) -> Result<(), ParseError> {
        let message = match name {
            "cfg" => {
                let arguments = match self.close_of(self.pos + 1) {
                    Some(close) if self.nth(1) == Some(&Token::LeftParen) => {
                        &self.tokens[self.pos + 2..close]
                    }
                    _ => &[],
                };
                let keys: Vec<String> = arguments
                    .split(|token| token.kind == Token::Comma)
                    .filter(|key| !key.is_empty())
                    .map(spelled)
                    .collect();
                retired::cfg_attribute(&keys)
            }
            "serialise" => retired::SERIALISE.to_string(),
            "volatile" | "export" => retired::keep_attribute(name),
            "serialize" => {
                let Some(close) = self.close_of(self.pos + 1) else { return Ok(()) };
                let formats = &self.tokens[self.pos + 2..close];
                let unbuilt = formats.iter().find_map(|token| match &token.kind {
                    Token::Identifier(format) | Token::StringLiteral(format)
                        if ["yaml", "yml", "toml"]
                            .iter()
                            .any(|unbuilt| format.eq_ignore_ascii_case(unbuilt)) =>
                    {
                        Some(format.as_str())
                    }
                    _ => None,
                });
                match unbuilt {
                    Some(format) => retired::serialize_format(format),
                    None => return Ok(()),
                }
            }
            _ => return Ok(()),
        };
        Err(ParseError { message, span: self.here() })
    }

    /// `where T{A}` for a `T` of the same parameter list, which takes the bound
    /// itself: `<T{A}>`. A `where` clause bounds other names, such as an
    /// associated type.
    pub(super) fn own_parameter_where(
        &self,
        generics: Option<&ast::Generics>,
        predicate: &ast::WherePredicate,
        first: usize,
    ) -> Result<(), ParseError> {
        let ast::TypeKind::Named(named) = predicate.bounded_type.kind.as_ref() else {
            return Ok(());
        };
        let ([name], None) = (named.path.as_slice(), &named.generics) else {
            return Ok(());
        };
        let declared = generics.iter().flat_map(|generics| &generics.params).any(
            |param| matches!(param, ast::GenericParam::Type(param) if param.name.name == name.name),
        );
        if !declared {
            return Ok(());
        }
        let written = spelled(&self.tokens[first..self.pos]);
        let message = retired::own_parameter_where(&name.name, &written);
        Err(ParseError { message, span: self.span_from(first) })
    }
}
