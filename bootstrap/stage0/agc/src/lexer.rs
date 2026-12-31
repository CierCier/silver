use std::fmt;

use crate::diagnostics::messages as msg;

/// Kinds of comments captured by the lexer (previously discarded).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CommentKind {
    /// `// ...`
    Line,
    /// `/// ...` — documentation comment
    DocLine,
    /// `/* ... */`
    Block,
    /// `/** ... */` — documentation comment
    DocBlock,
}

impl CommentKind {
    pub fn is_doc(&self) -> bool {
        matches!(self, CommentKind::DocLine | CommentKind::DocBlock)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Token {
    // Literals
    IntLiteral(i128),
    FloatLiteral(f64),
    StringLiteral(String),
    CharLiteral(char),
    /// `'a`, which the parser rejects: Silver has no lifetime names.
    Lifetime(String),
    BoolLiteral(bool),

    // Keywords
    Struct,
    Enum,
    Impl,
    Trait,
    // (Fn removed — trait methods use C-style syntax)
    Mut,
    Const,
    Static,
    Volatile,
    If,
    Else,
    While,
    For,
    Match,
    Break,
    Continue,
    Return,
    Type,
    Let,
    SelfType,
    Defer,
    Import,
    Comptime,
    Cast,
    Move,
    Extern,
    // (Pub removed — items public by default, Private to opt out)
    Private,
    Asm,
    As,
    In,
    True,
    False,
    Null,
    // Spawn/join keywords (fearless concurrency): `launch` starts a detached
    // OS thread running the wrapped call; `wait` joins a Task and reads its
    // result.
    Launch,
    Wait,

    // Integer Types
    I8,
    I16,
    I32,
    I64,
    I128,
    U8,
    U16,
    U32,
    U64,
    U128,

    // Floating Point Types
    F32,
    F64,
    F80,

    // Other Types
    Bool,
    Str,
    Char,
    Void,

    // Operators
    Plus,
    Minus,
    Star,
    Slash,
    Percent,
    Equal,
    NotEqual,
    Less,
    Greater,
    LessEqual,
    GreaterEqual,
    And,
    Or,
    Not,
    Assign,
    FatArrow,
    PlusAssign,
    MinusAssign,
    StarAssign,
    SlashAssign,
    PercentAssign,
    BitwiseAndAssign,
    BitwiseOrAssign,
    BitwiseXorAssign,
    LeftShiftAssign,
    RightShiftAssign,

    BitwiseAnd,
    BitwiseOr,
    BitwiseXor,
    BitwiseNot,
    /// `++` and `--`, which the parser rejects: Silver writes `x += 1`.
    Increment,
    Decrement,

    // Delimiters
    LeftParen,
    RightParen,
    LeftBrace,
    RightBrace,
    LeftBracket,
    RightBracket,
    Semicolon,
    Comma,
    Dot,
    DotDot,
    DotDotEq,
    DotDotDot,
    Colon,
    DoubleColon,
    Question,
    At,
    Hash,

    // Keywords
    Macro,

    // Special
    Identifier(String),
    /// A captured comment (`//`, `///`, `/* */`, `/** */`) with its content.
    /// Previously discarded by the lexer; now surfaced so the parser can
    /// attach them to the AST and dispatch them (LLVM IR comments, LSP docs).
    Comment {
        kind: CommentKind,
        text: String,
    },
    Eof,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LexError {
    UnexpectedChar {
        found: char,
        span: (usize, usize),
    },
    UnexpectedEof {
        span: (usize, usize),
    },
    InvalidNumber {
        span: (usize, usize),
        message: String,
    },
    InvalidString {
        span: (usize, usize),
        message: String,
    },
    InvalidChar {
        span: (usize, usize),
        message: String,
    },
    /// A malformed `lock` statement (see `sync_sugar`).
    InvalidSyntax {
        span: (usize, usize),
        message: String,
    },
}

// Compatibility types for the existing main.rs interface
#[derive(Debug, Clone)]
pub struct LexToken {
    pub kind: Token,
    pub span: Span,
    pub text: String,
}

#[derive(Clone, Copy, PartialEq, Eq, Default, Hash)]
pub struct Span {
    pub start: usize,
    pub end: usize,
    /// Source file id (index into the process-wide source registry); 0 means
    /// unregistered (e.g. synthetic spans, in-memory lexing in tests).
    pub file: u32,
    /// 1-based line/column of the span start; 0 means unknown.
    pub start_line: u32,
    pub start_col: u32,
    /// 1-based line/column of the span end; 0 means unknown.
    pub end_line: u32,
    pub end_col: u32,
    /// Macro expansion that copied this node from a macro body; 0 for source
    /// nodes. Lets span-keyed analyses tell repeated expansions apart.
    pub expansion: u32,
}

/// One line per span (`12..18 @3:5`, with the file and expansion when set),
/// so a dumped AST (`--emit=ast`) stays readable.
impl std::fmt::Debug for Span {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}..{} @{}:{}", self.start, self.end, self.start_line, self.start_col)?;
        if self.file != 0 {
            write!(f, " file {}", self.file)?;
        }
        if self.expansion != 0 {
            write!(f, " expansion {}", self.expansion)?;
        }
        Ok(())
    }
}

impl Span {
    /// Synthetic span with no source location (file 0, unknown line/col).
    pub fn new(start: usize, end: usize) -> Self {
        Self { start, end, ..Self::default() }
    }

    /// Span running from `self.start` through `other.end`, carrying `self`'s
    /// file and start location plus `other`'s end location. Used to combine
    /// two token spans when building AST nodes.
    pub fn extend_to(&self, other: &Span) -> Self {
        Self { end: other.end, end_line: other.end_line, end_col: other.end_col, ..*self }
    }

    /// Keep the start location and file, but set a new end byte offset.
    pub fn with_end(&self, end: usize) -> Self {
        Self { end, end_line: 0, end_col: 0, ..*self }
    }

    /// True when the span carries no usable source location.
    pub fn is_synthetic(&self) -> bool {
        self.file == 0 || self.start_line == 0
    }
}

#[derive(Debug, Clone)]
pub struct LexErrorCompat {
    pub kind: LexError,
    pub span: Span,
}

// Public interface function expected by main.rs
pub fn lex(input: &str) -> Result<Vec<LexToken>, Vec<LexErrorCompat>> {
    lex_with_source(input, 0)
}

/// Lex a source file with an explicit file id (from the source registry).
pub fn lex_with_source(input: &str, file: u32) -> Result<Vec<LexToken>, Vec<LexErrorCompat>> {
    // `shared` and `lock` are rewritten before any later pass sees them.
    crate::sync_sugar::desugar(lex_as_written(input, file)?).map_err(|error| {
        vec![LexErrorCompat {
            kind: LexError::InvalidSyntax {
                span: (error.span.start, error.span.end),
                message: error.message,
            },
            span: error.span,
        }]
    })
}

/// The tokens the source spells, with `shared` and `lock` still identifiers.
/// Formatters and highlighters need these.
pub fn lex_as_written(input: &str, file: u32) -> Result<Vec<LexToken>, Vec<LexErrorCompat>> {
    Lexer::with_source(input.to_string(), file).tokenize_with_spans().map_err(|error| {
        let byte_span = match error {
            LexError::UnexpectedChar { span, .. }
            | LexError::UnexpectedEof { span }
            | LexError::InvalidNumber { span, .. }
            | LexError::InvalidString { span, .. }
            | LexError::InvalidChar { span, .. }
            | LexError::InvalidSyntax { span, .. } => span,
        };
        let (start_line, start_col) = line_col_at(input, byte_span.0);
        let (end_line, end_col) = line_col_at(input, byte_span.1);
        vec![LexErrorCompat {
            kind: error,
            span: Span {
                start: byte_span.0,
                end: byte_span.1,
                file,
                start_line,
                start_col,
                end_line,
                end_col,
                expansion: 0,
            },
        }]
    })
}

/// Compute 1-based (line, column) for a byte offset in `text`.
pub fn line_col_at(text: &str, offset: usize) -> (u32, u32) {
    let mut line = 1u32;
    let mut col = 1u32;
    // A span can end inside a multi-byte character (for example a lexer error
    // that stopped mid-character); clamp to the previous char boundary rather
    // than panic on the slice.
    let mut end = offset.min(text.len());
    while !text.is_char_boundary(end) {
        end -= 1;
    }
    for ch in text[..end].chars() {
        if ch == '\n' {
            line += 1;
            col = 1;
        } else {
            col += 1;
        }
    }
    (line, col)
}

/// A registered source file: path + full text, indexed by file id.
#[derive(Debug, Clone)]
pub struct SourceFile {
    pub path: String,
    pub text: String,
    /// The file that generated this synthetic source, if any.
    pub owner: Option<u32>,
}

thread_local! {
    static SOURCE_REGISTRY: std::cell::RefCell<Vec<SourceFile>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

/// Register a source file's path and text, returning its file id (1-based;
/// id 0 is reserved for synthetic/unregistered spans). Re-registering the
/// same path returns the existing id.
pub fn register_source(path: &str, text: &str) -> u32 {
    register_unless(path, text, None, |file| file.owner.is_none() && file.path == path)
}

/// Register a source fragment (such as a macro or generic template parsed
/// from a module artifact). Deduplicates by both `path` and `text`, so
/// separate fragments from the same file keep their own spans and text.
pub fn register_source_fragment(path: &str, text: &str) -> u32 {
    register_unless(path, text, None, |file| {
        file.owner.is_none() && file.path == path && file.text == text
    })
}

/// Register generated source owned by `owner` (such as a synthesized `impl`
/// for a type declared in `owner`). It keeps its own text and spans while
/// module export and ownership checks still see `owner`.
pub fn register_derived_source(owner: u32, path: &str, text: &str) -> u32 {
    let owner = Some(owner).filter(|&id| id != 0);
    register_unless(path, text, owner, |file| {
        file.owner == owner && file.path == path && file.text == text
    })
}

fn register_unless(
    path: &str,
    text: &str,
    owner: Option<u32>,
    known: impl Fn(&SourceFile) -> bool,
) -> u32 {
    SOURCE_REGISTRY.with(|registry| {
        let mut files = registry.borrow_mut();
        if let Some(index) = files.iter().position(known) {
            return index as u32 + 1;
        }
        files.push(SourceFile { path: path.to_string(), text: text.to_string(), owner });
        files.len() as u32
    })
}

/// Look up a registered source file by id (0 = unregistered).
pub fn source_file(file: u32) -> Option<SourceFile> {
    if file == 0 {
        return None;
    }
    SOURCE_REGISTRY.with(|registry| registry.borrow().get(file as usize - 1).cloned())
}

/// Whether `file` is `owner` or generated source derived from `owner`.
pub fn belongs_to(file: u32, owner: u32) -> bool {
    file == owner
        || SOURCE_REGISTRY.with(|registry| {
            let index = (file as usize).checked_sub(1);
            index.and_then(|index| registry.borrow().get(index)?.owner) == Some(owner)
        })
}

/// Unregistered spans have no source boundary. Generated code belongs to its source.
pub(crate) fn outside_file(declaration: u32, usage: u32) -> bool {
    declaration != 0 && usage != 0 && !belongs_to(usage, declaration)
}

/// The registered source text covered by `span`, if any.
pub fn slice_span(span: Span) -> Option<String> {
    let index = (span.file as usize).checked_sub(1)?;
    SOURCE_REGISTRY.with(|registry| {
        registry.borrow().get(index)?.text.get(span.start..span.end).map(str::to_string)
    })
}

#[derive(Debug, Clone)]
pub struct Lexer {
    input: String,
    position: usize,
    line: usize,
    column: usize,
    file: u32,
}

impl Lexer {
    pub fn with_source(input: String, file: u32) -> Self {
        Self { input, position: 0, line: 1, column: 1, file }
    }

    pub fn tokenize_with_spans(&mut self) -> Result<Vec<LexToken>, LexError> {
        let mut tokens = Vec::new();
        loop {
            self.skip_whitespace();
            let start = self.position;
            let (start_line, start_col) = (self.line as u32, self.column as u32);
            let (kind, text) = if self.is_at_end() {
                (Token::Eof, Some(String::new()))
            } else if self.starts_comment() {
                let (kind, text) = self.next_comment()?;
                (Token::Comment { kind, text: text.clone() }, Some(text))
            } else {
                (self.next_token()?, None)
            };
            // A comment's text is its content; any other token's is its source spelling.
            let text = text
                .unwrap_or_else(|| self.input.get(start..self.position).unwrap_or("").to_string());
            let done = kind == Token::Eof;
            let span = Span {
                start,
                end: self.position,
                file: self.file,
                start_line,
                start_col,
                end_line: self.line as u32,
                end_col: self.column as u32,
                expansion: 0,
            };
            tokens.push(LexToken { kind, span, text });
            if done {
                return Ok(tokens);
            }
        }
    }

    /// The first of `pairs` whose character comes next is consumed and chosen.
    fn choose<const N: usize>(&mut self, pairs: [(char, Token); N], otherwise: Token) -> Token {
        pairs
            .into_iter()
            .find(|(next, _)| self.match_char(*next))
            .map_or(otherwise, |(_, token)| token)
    }

    fn next_token(&mut self) -> Result<Token, LexError> {
        let start_pos = self.position;
        let ch = self.advance_utf8_char();

        Ok(match ch {
            // Single character tokens
            '(' => Token::LeftParen,
            ')' => Token::RightParen,
            '{' => Token::LeftBrace,
            '}' => Token::RightBrace,
            '[' => Token::LeftBracket,
            ']' => Token::RightBracket,
            ';' => Token::Semicolon,
            ',' => Token::Comma,
            '?' => Token::Question,
            '@' => Token::At,
            '#' => Token::Hash,
            '~' => Token::BitwiseNot,

            // Operators that might be compound
            '.' if self.match_char('.') => {
                self.choose([('.', Token::DotDotDot), ('=', Token::DotDotEq)], Token::DotDot)
            }
            '.' => Token::Dot,
            '+' => self.choose([('+', Token::Increment), ('=', Token::PlusAssign)], Token::Plus),
            '-' => self.choose([('-', Token::Decrement), ('=', Token::MinusAssign)], Token::Minus),
            '*' => self.choose([('=', Token::StarAssign)], Token::Star),
            '/' => self.choose([('=', Token::SlashAssign)], Token::Slash),
            '%' => self.choose([('=', Token::PercentAssign)], Token::Percent),
            '=' => self.choose([('=', Token::Equal), ('>', Token::FatArrow)], Token::Assign),
            '!' => self.choose([('=', Token::NotEqual)], Token::Not),
            '<' | '>' if self.peek() == ch && self.peek_next() == Some('=') => {
                self.advance();
                self.advance();
                if ch == '<' { Token::LeftShiftAssign } else { Token::RightShiftAssign }
            }
            '<' => self.choose([('=', Token::LessEqual)], Token::Less),
            '>' => self.choose([('=', Token::GreaterEqual)], Token::Greater),
            '&' => {
                self.choose([('&', Token::And), ('=', Token::BitwiseAndAssign)], Token::BitwiseAnd)
            }
            '|' => self.choose([('|', Token::Or), ('=', Token::BitwiseOrAssign)], Token::BitwiseOr),
            '^' => self.choose([('=', Token::BitwiseXorAssign)], Token::BitwiseXor),
            ':' => self.choose([(':', Token::DoubleColon)], Token::Colon),

            '"' => return self.string_literal(),
            '\'' => return self.char_literal(),
            '0'..='9' => return self.number_literal(ch),
            'a'..='z' | 'A'..='Z' | '_' => return Ok(self.identifier_or_keyword(ch)),

            _ => {
                return Err(LexError::UnexpectedChar {
                    found: ch,
                    span: (start_pos, self.position),
                });
            }
        })
    }

    /// The character an escape spells in both string and char literals.
    fn simple_escape(escaped: char) -> Option<char> {
        match escaped {
            'n' => Some('\n'),
            't' => Some('\t'),
            'r' => Some('\r'),
            '0' => Some('\0'),
            '\\' | '"' | '\'' => Some(escaped),
            _ => None,
        }
    }

    fn string_error(&self, start: usize, message: impl Into<String>) -> LexError {
        LexError::InvalidString { span: (start, self.position), message: message.into() }
    }

    fn string_literal(&mut self) -> Result<Token, LexError> {
        let start = self.position - 1;
        // Raw bytes: `\xNN` escapes must contribute exact bytes (C-like
        // semantics), so the literal is assembled byte-wise and validated as
        // UTF-8 at the end (Silver `str` is UTF-8 text).
        let mut bytes: Vec<u8> = Vec::new();
        let push = |bytes: &mut Vec<u8>, ch: char| {
            bytes.extend_from_slice(ch.encode_utf8(&mut [0; 4]).as_bytes())
        };

        while !self.is_at_end() && self.peek() != '"' {
            let ch = self.advance_utf8_char();
            if ch != '\\' {
                push(&mut bytes, ch);
                continue;
            }
            if self.is_at_end() {
                return Err(self.string_error(start, "Unterminated string literal"));
            }
            let escaped = self.advance();
            match escaped {
                'x' => {
                    let (hi, lo) = (self.advance(), self.advance());
                    let (Some(high), Some(low)) = (hi.to_digit(16), lo.to_digit(16)) else {
                        return Err(
                            self.string_error(start, format!("Invalid hex escape: \\x{hi}{lo}"))
                        );
                    };
                    bytes.push((high * 16 + low) as u8);
                }
                'u' => push(&mut bytes, self.unicode_escape(start)?),
                _ => match Self::simple_escape(escaped) {
                    Some(ch) => push(&mut bytes, ch),
                    None => {
                        return Err(self
                            .string_error(start, format!("Invalid escape sequence: \\{escaped}")));
                    }
                },
            }
        }

        if self.is_at_end() {
            return Err(self.string_error(start, "Unterminated string literal"));
        }

        self.advance(); // consume closing quote
        let Ok(value) = String::from_utf8(bytes) else {
            return Err(self.string_error(
                start,
                "string literal contains bytes that are not valid UTF-8; \
                    use \\u{} escapes or literal characters for text",
            ));
        };
        Ok(Token::StringLiteral(value))
    }

    /// The `{...}` part of a `\u{...}` escape.
    fn unicode_escape(&mut self, start: usize) -> Result<char, LexError> {
        if !self.match_char('{') {
            return Err(self.string_error(start, "Expected `{` after \\u"));
        }
        let mut codepoint: u32 = 0;
        let mut digits = 0u8;
        while !self.is_at_end() && self.peek() != '}' && digits < 6 {
            let Some(digit) = self.advance().to_digit(16) else {
                return Err(self.string_error(start, "Invalid hex digit in \\u escape"));
            };
            codepoint = codepoint * 16 + digit;
            digits += 1;
        }
        if digits == 0 {
            return Err(self.string_error(start, "Empty \\u{} escape"));
        }
        if !self.match_char('}') {
            return Err(self.string_error(start, "Unclosed \\u{ escape"));
        }
        char::from_u32(codepoint).ok_or_else(|| {
            self.string_error(start, format!("Invalid Unicode scalar: \\u{{{codepoint:X}}}"))
        })
    }

    fn char_literal(&mut self) -> Result<Token, LexError> {
        let start_pos = self.position - 1;
        let error = |lexer: &Self, message: String| LexError::InvalidChar {
            span: (start_pos, lexer.position),
            message,
        };
        let unterminated =
            |lexer: &Self| error(lexer, "Unterminated character literal".to_string());

        if self.is_at_end() {
            return Err(unterminated(self));
        }

        // A char literal holds one Unicode scalar value, which can span several
        // UTF-8 bytes (`'é'`, `'€'`), so read the body as a whole char.
        let ch = self.advance_utf8_char();
        if (ch.is_ascii_alphabetic() || ch == '_') && (self.is_at_end() || self.peek() != '\'') {
            // A retired lifetime name; ASCII, as in the grammar lexer.
            let mut name = String::from(ch);
            while !self.is_at_end() && (self.peek().is_ascii_alphanumeric() || self.peek() == '_') {
                name.push(self.advance());
            }
            return Ok(Token::Lifetime(name));
        }

        let value = if ch == '\\' {
            if self.is_at_end() {
                return Err(unterminated(self));
            }
            let escaped = self.advance();
            Self::simple_escape(escaped)
                .ok_or_else(|| error(self, format!("Invalid escape sequence: \\{escaped}")))?
        } else {
            ch
        };

        if !self.match_char('\'') {
            return Err(unterminated(self));
        }
        Ok(Token::CharLiteral(value))
    }

    /// Append the digits of `radix` that come next, skipping `_` separators.
    fn digits(&mut self, radix: u32, out: &mut String) {
        while !self.is_at_end() && (self.peek().is_digit(radix) || self.peek() == '_') {
            let ch = self.advance();
            if ch != '_' {
                out.push(ch);
            }
        }
    }

    fn number_literal(&mut self, first_digit: char) -> Result<Token, LexError> {
        let start_pos = self.position - 1;
        let error = |lexer: &Self, message: String| LexError::InvalidNumber {
            span: (start_pos, lexer.position),
            message,
        };

        // Full u128 range: values above i128::MAX wrap to their bit pattern;
        // the type checker reinterprets the literal against the target type.
        if first_digit == '0' && !self.is_at_end() {
            if let upper @ ('X' | 'B' | 'O') = self.peek() {
                self.advance();
                return Err(LexError::InvalidSyntax {
                    span: (start_pos, self.position),
                    message: msg::retired::uppercase_radix(upper),
                });
            }
            let prefixed = match self.peek() {
                'x' => Some((16, "hex", 'x')),
                'b' => Some((2, "binary", 'b')),
                'o' => Some((8, "octal", 'o')),
                _ => None,
            };
            if let Some((radix, name, prefix)) = prefixed {
                self.advance();
                let mut digits = String::new();
                self.digits(radix, &mut digits);
                if digits.is_empty() {
                    let message =
                        format!("Invalid {name} literal: expected {name} digits after 0{prefix}");
                    return Err(error(self, message));
                }
                let value = u128::from_str_radix(&digits, radix)
                    .map_err(|_| error(self, format!("Invalid {name} number")))?;
                return Ok(Token::IntLiteral(value as i128));
            }
        }

        let mut number = String::from(first_digit);
        self.digits(10, &mut number);
        let float = !self.is_at_end()
            && self.peek() == '.'
            && self.peek_next().is_some_and(|c| c.is_ascii_digit());
        if float {
            number.push(self.advance()); // consume '.'
            self.digits(10, &mut number);
        }
        let kind = if float { "floating point" } else { "integer" };
        let invalid = |lexer: &Self| error(lexer, format!("Invalid {kind} number"));

        if float {
            Ok(Token::FloatLiteral(number.parse().map_err(|_| invalid(self))?))
        } else {
            let value = number.parse::<u128>().map_err(|_| invalid(self))?;
            Ok(Token::IntLiteral(value as i128))
        }
    }

    fn identifier_or_keyword(&mut self, first_char: char) -> Token {
        let mut identifier = String::from(first_char);

        while !self.is_at_end() && (self.peek().is_ascii_alphanumeric() || self.peek() == '_') {
            identifier.push(self.advance());
        }

        match identifier.as_str() {
            // Keywords
            "struct" => Token::Struct,
            "enum" => Token::Enum,
            "impl" => Token::Impl,
            "trait" => Token::Trait,
            // (fn keyword removed — trait methods use C-style)
            "mut" => Token::Mut,
            "const" => Token::Const,
            "static" => Token::Static,
            "volatile" => Token::Volatile,
            "if" => Token::If,
            "else" => Token::Else,
            "while" => Token::While,
            "for" => Token::For,
            "match" => Token::Match,
            "break" => Token::Break,
            "continue" => Token::Continue,
            "return" => Token::Return,
            "let" => Token::Let,
            "defer" => Token::Defer,
            "import" => Token::Import,
            "comptime" => Token::Comptime,
            "cast" => Token::Cast,
            "move" => Token::Move,
            "type" => Token::Type,
            "Self" => Token::SelfType,
            "extern" => Token::Extern,
            // (pub keyword removed — items public by default)
            "private" => Token::Private,
            "asm" => Token::Asm,
            "as" => Token::As,
            "in" => Token::In,
            "macro" => Token::Macro,
            "true" => Token::True,
            "false" => Token::False,
            "null" => Token::Null,
            "launch" => Token::Launch,
            "wait" => Token::Wait,

            // Integer types
            "i8" => Token::I8,
            "i16" => Token::I16,
            "i32" => Token::I32,
            "i64" => Token::I64,
            "i128" => Token::I128,
            "u8" => Token::U8,
            "u16" => Token::U16,
            "u32" => Token::U32,
            "u64" => Token::U64,
            "u128" => Token::U128,

            // Floating point types
            "f32" => Token::F32,
            "f64" => Token::F64,
            "f80" => Token::F80,

            // Other types
            "bool" => Token::Bool,
            "str" => Token::Str,
            "char" => Token::Char,
            "void" => Token::Void,

            // Not a keyword, it's an identifier
            _ => Token::Identifier(identifier),
        }
    }

    /// True when the scanner is positioned at a comment start (`//` or `/*`).
    fn starts_comment(&self) -> bool {
        self.peek() == '/' && matches!(self.peek_next(), Some('/') | Some('*'))
    }

    /// Lex a comment starting at the current `/`. Returns the kind and the
    /// content text with the comment delimiters stripped.
    fn next_comment(&mut self) -> Result<(CommentKind, String), LexError> {
        let start_pos = self.position;
        self.advance(); // consume '/'
        let (kind, content_start) = match self.peek() {
            '/' => {
                self.advance(); // consume second '/'
                if self.peek() == '/' {
                    self.advance(); // third '/' -> doc comment
                    (CommentKind::DocLine, self.position)
                } else {
                    (CommentKind::Line, self.position)
                }
            }
            '*' => {
                self.advance(); // consume '*'
                if self.peek() == '*' {
                    self.advance(); // second '*' -> doc comment
                    (CommentKind::DocBlock, self.position)
                } else {
                    (CommentKind::Block, self.position)
                }
            }
            _ => unreachable!("starts_comment guarantees a comment start"),
        };

        match kind {
            CommentKind::Line | CommentKind::DocLine => {
                while !self.is_at_end() && self.peek() != '\n' {
                    self.advance();
                }
            }
            CommentKind::Block | CommentKind::DocBlock => {
                let mut depth = 1usize;
                let mut content_end = self.position;
                while !self.is_at_end() && depth > 0 {
                    let ch = self.advance();
                    if ch == '/' && !self.is_at_end() && self.peek() == '*' {
                        self.advance();
                        depth += 1;
                    } else if ch == '*' && !self.is_at_end() && self.peek() == '/' {
                        self.advance();
                        depth -= 1;
                        if depth == 0 {
                            // Content ends right before the closing `*/`.
                            content_end = self.position - 2;
                        }
                    }
                }
                if depth > 0 {
                    return Err(LexError::UnexpectedEof { span: (start_pos, self.position) });
                }
                let text = self.input[content_start..content_end].trim().to_string();
                return Ok((kind, text));
            }
        }

        let text = self.input[content_start..self.position].trim().to_string();
        Ok((kind, text))
    }

    fn skip_whitespace(&mut self) {
        while !self.is_at_end() {
            match self.peek() {
                ' ' | '\r' | '\t' | '\n' => {
                    self.advance();
                }
                _ => break,
            }
        }
    }

    fn advance(&mut self) -> char {
        let ch = *self.input.as_bytes().get(self.position).unwrap_or(&0) as char;
        self.position += 1;
        if ch == '\n' {
            self.line += 1;
            self.column = 1;
        } else {
            self.column += 1;
        }
        ch
    }

    fn advance_utf8_char(&mut self) -> char {
        let ch = self.input[self.position..].chars().next().unwrap_or('\0');
        self.position += ch.len_utf8();
        if ch == '\n' {
            self.line += 1;
            self.column = 1;
        } else {
            self.column += 1;
        }
        ch
    }

    fn peek(&self) -> char {
        self.input.as_bytes().get(self.position).copied().unwrap_or(0) as char
    }

    fn peek_next(&self) -> Option<char> {
        let bytes = self.input.as_bytes();
        bytes.get(self.position + 1).copied().map(|b| b as char)
    }

    fn match_char(&mut self, expected: char) -> bool {
        if self.is_at_end() || self.peek() != expected {
            false
        } else {
            self.advance();
            true
        }
    }

    fn is_at_end(&self) -> bool {
        self.position >= self.input.len()
    }
}

impl Token {
    pub fn keyword_name(&self) -> Option<&'static str> {
        match self {
            Token::I8 => Some("i8"),
            Token::I16 => Some("i16"),
            Token::I32 => Some("i32"),
            Token::I64 => Some("i64"),
            Token::I128 => Some("i128"),
            Token::U8 => Some("u8"),
            Token::U16 => Some("u16"),
            Token::U32 => Some("u32"),
            Token::U64 => Some("u64"),
            Token::U128 => Some("u128"),
            Token::F32 => Some("f32"),
            Token::F64 => Some("f64"),
            Token::F80 => Some("f80"),
            Token::Bool => Some("bool"),
            Token::Str => Some("str"),
            Token::Char => Some("char"),
            Token::Void => Some("void"),
            Token::Static => Some("static"),
            Token::Volatile => Some("volatile"),
            _ => None,
        }
    }
}

impl fmt::Display for Token {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Token::IntLiteral(n) => write!(f, "{}", n),
            Token::FloatLiteral(n) => write!(f, "{}", n),
            Token::StringLiteral(s) => write!(f, "\"{}\"", s),
            Token::CharLiteral(c) => write!(f, "'{}'", c),
            Token::Lifetime(l) => write!(f, "'{}", l),
            Token::BoolLiteral(b) => write!(f, "{}", b),
            Token::Null => write!(f, "null"),
            Token::Identifier(s) => write!(f, "{}", s),
            _ => write!(f, "{:?}", self),
        }
    }
}

impl fmt::Display for LexError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            LexError::UnexpectedChar { found, .. } if !found.is_ascii() => {
                f.write_str(&msg::non_ascii_character(*found))
            }
            LexError::UnexpectedChar { found, .. } => {
                write!(f, "unexpected character '{}'", found)
            }
            LexError::UnexpectedEof { .. } => {
                write!(f, "unexpected end of file")
            }
            LexError::InvalidNumber { message, .. } => {
                write!(f, "invalid number literal: {message}")
            }
            LexError::InvalidString { message, .. } => {
                write!(f, "invalid string literal: {message}")
            }
            LexError::InvalidChar { message, .. } => {
                write!(f, "invalid character literal: {message}")
            }
            LexError::InvalidSyntax { message, .. } => write!(f, "{message}"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn names_are_ascii() {
        // Two-byte characters, whose bytes may look like Latin-1 letters, and longer ones.
        for found in ('\u{80}'..='\u{24f}').chain(['\u{301}', 'Ω', '変', '𝑥']) {
            for (source, start) in [(format!("{found}a"), 0), (format!("a{found}b"), 1)] {
                let errors = lex(&source).expect_err(&source);
                let span = (start, start + found.len_utf8());
                assert!(
                    matches!(&errors[0].kind, LexError::UnexpectedChar { found: c, span: s } if *c == found && *s == span),
                    "{source}: {errors:?}"
                );
            }
        }
        assert!(matches!(&lex("_aZ9").unwrap()[0].kind, Token::Identifier(name) if name == "_aZ9"));
    }

    #[test]
    fn radix_prefixes_are_lowercase() {
        for (source, upper) in [("0X1F", 'X'), ("0B101", 'B'), ("0O17", 'O')] {
            let errors = lex(source).expect_err(source);
            let expected = msg::retired::uppercase_radix(upper);
            assert!(
                matches!(&errors[0].kind, LexError::InvalidSyntax { message, span: (0, 2) } if *message == expected),
                "{source}: {errors:?}"
            );
        }
        assert!(matches!(lex("0x1F").unwrap()[0].kind, Token::IntLiteral(31)));
    }
}
