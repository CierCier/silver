//! Whitespace layout. Tokens and comments are never changed.

use agc::lexer::{CommentKind, LexToken, Token};
use agc::parser::source_tokens;
use lsp_types::TextEdit;
use serde::Deserialize;

use crate::text::{Bytes, Text};

const MAX_TAB_SIZE: u32 = 256;

#[derive(Debug, Clone, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Options {
    pub tab_size: u32,
    pub insert_spaces: bool,
    #[serde(default = "yes")]
    pub insert_final_newline: bool,
}

fn yes() -> bool {
    true
}

impl Default for Options {
    fn default() -> Self {
        Self { tab_size: 4, insert_spaces: true, insert_final_newline: true }
    }
}

impl Options {
    pub fn are_valid(&self) -> bool {
        (1..=MAX_TAB_SIZE).contains(&self.tab_size)
    }

    fn indentation(&self, depth: usize) -> String {
        if self.insert_spaces {
            " ".repeat(depth * self.tab_size as usize)
        } else {
            "\t".repeat(depth)
        }
    }
}

struct Writer<'a> {
    text: String,
    depth: usize,
    newline: &'static str,
    options: &'a Options,
}

impl Writer<'_> {
    fn at_line_start(&self) -> bool {
        self.text.is_empty() || self.text.ends_with(['\n', '\r'])
    }

    fn end_line(&mut self) {
        if !self.at_line_start() {
            self.text.push_str(self.newline);
        } else if self.text.ends_with('\r') && self.newline != "\r" {
            self.text.push('\n');
        }
    }

    fn token(&mut self, text: &str, spaced: bool) {
        if self.at_line_start() {
            self.text.push_str(&self.options.indentation(self.depth));
        } else if spaced && !self.text.ends_with([' ', '\t']) {
            self.text.push(' ');
        }
        self.text.push_str(text);
    }
}

/// The line ending between two tokens. A comment can hold others.
fn newline_style(text: &str, tokens: &[LexToken]) -> &'static str {
    let starts = std::iter::once(0).chain(tokens.iter().map(|token| token.span.end));
    let ends = tokens.iter().map(|token| token.span.start).chain([text.len()]);
    let gap = starts.zip(ends).map(|(start, end)| &text[start..end]);
    match gap.into_iter().find(|gap| gap.contains(['\r', '\n'])) {
        Some(gap) if gap.contains("\r\n") => "\r\n",
        Some(gap) if gap.contains('\r') => "\r",
        _ => "\n",
    }
}

/// Unary operators and generic brackets look like binary operators.
fn keeps_spacing(token: &Token) -> bool {
    matches!(
        token,
        Token::Star
            | Token::BitwiseAnd
            | Token::Less
            | Token::Greater
            | Token::Minus
            | Token::Question
            | Token::DotDot
            | Token::DotDotEq
            | Token::DotDotDot
    )
}

fn wants_space(previous: &LexToken, current: &LexToken) -> bool {
    let as_written = current.span.start > previous.span.end;
    match (&previous.kind, &current.kind) {
        (
            _,
            Token::Semicolon
            | Token::Comma
            | Token::RightParen
            | Token::RightBracket
            | Token::Dot
            | Token::DoubleColon,
        )
        | (
            Token::LeftParen
            | Token::LeftBracket
            | Token::Dot
            | Token::DoubleColon
            | Token::At
            | Token::Hash
            | Token::Not
            | Token::BitwiseNot,
            _,
        ) => false,
        // `a ? b : c` and `case : value`.
        (_, Token::Colon) => as_written,
        (Token::If | Token::While | Token::For | Token::Match | Token::Return | Token::In, _) => {
            true
        }
        (Token::Assign, Token::LeftParen | Token::LeftBracket) => true,
        (before, Token::LeftParen | Token::LeftBracket) if is_operand_end(before) => false,
        (before, after) if keeps_spacing(before) || keeps_spacing(after) => as_written,
        (_, Token::LeftParen | Token::LeftBracket) => as_written,
        _ => true,
    }
}

/// Whether a `(` or `[` after `token` calls or indexes it.
fn is_operand_end(token: &Token) -> bool {
    matches!(
        token,
        Token::Identifier(_) | Token::RightParen | Token::RightBracket | Token::StringLiteral(_)
    )
}

/// Whether `tokens` start with the capture list of a lambda, as in `[copy n] =>`.
fn opens_captures(tokens: &[LexToken]) -> bool {
    tokens.first().is_some_and(|first| first.kind == Token::LeftBracket)
        && tokens
            .iter()
            .position(|token| token.kind == Token::RightBracket)
            .and_then(|close| tokens.get(close + 1))
            .is_some_and(|after| after.kind == Token::FatArrow)
}

/// `text` in the standard layout. `None` when it does not parse, or when the
/// layout would change a token.
pub fn format(text: &str, options: &Options) -> Option<String> {
    let tokens = checked_tokens(text)?;
    let mut writer =
        Writer { text: String::new(), depth: 0, newline: newline_style(text, &tokens), options };
    let mut groups: Vec<&Token> = Vec::new();
    for (index, token) in tokens.iter().enumerate() {
        let previous = index.checked_sub(1).map(|index| &tokens[index]);
        let next = tokens.get(index + 1);
        let kind = &token.kind;
        let closes_empty = *kind == Token::RightBrace
            && previous.is_some_and(|previous| previous.kind == Token::LeftBrace);
        if *kind == Token::RightBrace {
            writer.depth = writer.depth.saturating_sub(1);
            if !closes_empty {
                writer.end_line();
            }
        }
        if let Some(previous) = previous {
            let gap = &text[previous.span.end..token.span.start];
            // A blank line can keep a doc comment apart from the next item.
            if gap.matches('\n').count().max(gap.matches('\r').count()) >= 2 {
                writer.end_line();
                writer.text.push_str(writer.newline);
            } else if matches!(kind, Token::Comment { .. }) && gap.contains(['\n', '\r']) {
                writer.end_line();
            }
        }
        let spaced = !closes_empty
            && previous.is_some_and(|previous| {
                wants_space(previous, token)
                    || previous.kind == Token::RightParen && opens_captures(&tokens[index..])
            });
        writer.token(&text[token.span.start..token.span.end], spaced);
        match kind {
            Token::LeftBrace => {
                groups.push(kind);
                writer.depth += 1;
                if next.is_some_and(|next| next.kind != Token::RightBrace) {
                    writer.end_line();
                }
            }
            Token::LeftParen | Token::LeftBracket => groups.push(kind),
            Token::RightParen | Token::RightBracket => {
                groups.pop();
            }
            Token::RightBrace => {
                groups.pop();
                let continues = next.is_some_and(|next| {
                    matches!(
                        next.kind,
                        Token::Semicolon
                            | Token::Comma
                            | Token::RightParen
                            | Token::RightBracket
                            | Token::Dot
                            | Token::Else
                    )
                });
                if !continues {
                    writer.end_line();
                }
            }
            Token::Semicolon if groups.last() != Some(&&Token::LeftParen) => writer.end_line(),
            Token::Comma if groups.last() == Some(&&Token::LeftBrace) => writer.end_line(),
            Token::Comment { kind, .. } => {
                let is_line = matches!(kind, CommentKind::Line | CommentKind::DocLine);
                let ends_line = next.is_none_or(|next| {
                    text[token.span.end..next.span.start].contains(['\n', '\r'])
                });
                if is_line || ends_line {
                    writer.end_line();
                }
            }
            _ => {}
        }
    }
    if options.insert_final_newline || text.ends_with(['\n', '\r']) {
        writer.end_line();
    } else {
        writer.text.truncate(writer.text.trim_end_matches(['\n', '\r']).len());
    }
    let same = checked_tokens(&writer.text)?
        .iter()
        .map(|token| &token.text)
        .eq(tokens.iter().map(|token| &token.text));
    same.then_some(writer.text)
}

/// The tokens of `text` when it is a complete program.
fn checked_tokens(text: &str) -> Option<Vec<LexToken>> {
    agc::parser::parse_source(text, 0).ok()?;
    Some(source_tokens(text))
}

pub fn document_edits(text: &Text, options: &Options) -> Vec<TextEdit> {
    match format(&text.content, options) {
        Some(formatted) if formatted != text.content => {
            vec![TextEdit::new(text.range((0, text.content.len())), formatted)]
        }
        _ => Vec::new(),
    }
}

/// Edits to the whitespace that lies inside `ranges`.
pub fn range_edits(text: &Text, options: &Options, mut ranges: Vec<Bytes>) -> Vec<TextEdit> {
    ranges.sort_unstable();
    let mut selected: Vec<Bytes> = Vec::new();
    for range in ranges {
        match selected.last_mut() {
            Some(last) if range.0 <= last.1 => last.1 = last.1.max(range.1),
            _ => selected.push(range),
        }
    }
    if selected.is_empty() {
        return Vec::new();
    }
    let Some(formatted) = format(&text.content, options) else {
        return Vec::new();
    };
    let gaps = |source: &str| -> Vec<Bytes> {
        let mut from = 0;
        let mut gaps: Vec<Bytes> = Vec::new();
        for token in source_tokens(source) {
            gaps.push((from, token.span.start));
            from = token.span.end;
        }
        gaps.push((from, source.len()));
        gaps
    };
    let mut edits = Vec::new();
    for (old, new) in gaps(&text.content).into_iter().zip(gaps(&formatted)) {
        let (before, after) = (&text.content[old.0..old.1], &formatted[new.0..new.1]);
        let (prefix, suffix) = common_ends(before, after);
        let span = (old.0 + prefix, old.1 - suffix);
        let replacement = &after[prefix..after.len() - suffix];
        let inside = selected.iter().any(|range| range.0 <= span.0 && span.1 <= range.1);
        if inside && (span.0 < span.1 || !replacement.is_empty()) {
            edits.push(TextEdit::new(text.range(span), replacement.to_string()));
        }
    }
    edits
}

/// Lengths of the shared start and end of two whitespace runs. They never
/// split a CRLF, which is one line boundary in a position.
fn common_ends(before: &str, after: &str) -> (usize, usize) {
    let (old, new) = (before.as_bytes(), after.as_bytes());
    let splits = |at: usize| at > 0 && at < old.len() && old[at - 1] == b'\r' && old[at] == b'\n';
    let mut prefix = old.iter().zip(new).take_while(|(old, new)| old == new).count();
    if splits(prefix) {
        prefix -= 1;
    }
    let mut suffix = old[prefix..]
        .iter()
        .rev()
        .zip(new[prefix..].iter().rev())
        .take_while(|(old, new)| old == new)
        .count();
    if suffix > 0 && splits(old.len() - suffix) {
        suffix -= 1;
    }
    (prefix, suffix)
}

/// Indents the line of `offset` for its brace depth.
pub fn on_type_edits(text: &Text, options: &Options, offset: usize) -> Vec<TextEdit> {
    let content = &text.content;
    if agc::lexer::lex_as_written(content, 0).is_err() {
        return Vec::new();
    }
    let start = content[..offset].rfind('\n').map_or(0, |newline| newline + 1);
    let indent = content[start..].len() - content[start..].trim_start_matches([' ', '\t']).len();
    let first = start + indent;
    let mut depth = 0usize;
    for token in source_tokens(content) {
        if token.span.start >= first {
            break;
        }
        // The line continues a string or a comment.
        if first < token.span.end || (first == token.span.end && start > token.span.start) {
            return Vec::new();
        }
        match token.kind {
            Token::LeftBrace => depth += 1,
            Token::RightBrace => depth = depth.saturating_sub(1),
            _ => {}
        }
    }
    if content[first..].starts_with('}') {
        depth = depth.saturating_sub(1);
    }
    let wanted = options.indentation(depth);
    if wanted == content[start..first] {
        return Vec::new();
    }
    vec![TextEdit::new(text.range((start, first)), wanted)]
}
