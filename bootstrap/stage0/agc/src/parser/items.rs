//! Programs and items.

use super::ParseError;
use super::ast;
use super::cursor::{Names, Parser, ident, type_name};
use super::types::Grammar;
use crate::attributes;
use crate::diagnostics::messages as msg;
use crate::lexer::{LexToken, Span, Token};

const MUT_QUALIFIER: &str =
    "`mut` is not a declaration qualifier; variables are mutable by default, use `const` for immutable values";

/// Declaration qualifiers. Like `const`, they qualify the declaration, not the type.
#[derive(Clone, Copy, Default, PartialEq, Eq)]
pub(super) struct Qualifiers {
    pub is_static: bool,
    pub is_volatile: bool,
    pub is_const: bool,
}

/// One name of `T a = 1, *b;`.
pub(super) struct Declarator {
    pub name: ast::Identifier,
    pub ty: ast::Type,
    pub initializer: Option<ast::Expression>,
    pub tags: rustc_hash::FxHashMap<String, String>,
    pub span: Span,
}

/// Routes a declaration's leading `volatile` onto a pointer's pointee
/// (`volatile T*` is a pointer to volatile T). Returns whether the declaration
/// itself is still volatile.
pub(super) fn volatile_binding(ty: &mut ast::Type, is_volatile: bool) -> bool {
    match ty.kind.as_mut() {
        ast::TypeKind::Pointer(pointer) if is_volatile => {
            pointer.is_volatile = true;
            false
        }
        _ => is_volatile,
    }
}

/// Routes a local's leading `const` onto the innermost pointee (`const T*`, as
/// for parameters and fields). Returns false when the type is not a pointer and
/// the binding itself is const.
pub(super) fn const_pointee(ty: &mut ast::Type) -> bool {
    let ast::TypeKind::Pointer(pointer) = ty.kind.as_mut() else {
        return false;
    };
    if !const_pointee(&mut pointer.inner) {
        pointer.is_mutable = false;
    }
    true
}

impl Names {
    pub(super) fn of_types(names: &[String]) -> Self {
        Self { types: names.iter().cloned().collect(), ..Self::default() }
    }

    fn declare(&mut self, name: &str) {
        self.types.insert(name.to_string());
        self.declared.insert(name.to_string());
    }

    /// Type names and imports, which may be used before they appear.
    pub(crate) fn seed(&mut self, tokens: &[LexToken]) {
        let mut depth = 0usize;
        for (index, token) in tokens.iter().enumerate() {
            match token.kind {
                Token::LeftParen | Token::LeftBracket | Token::LeftBrace => depth += 1,
                Token::RightParen | Token::RightBracket | Token::RightBrace => depth = depth.saturating_sub(1),
                // A conditional block holds items as well.
                Token::Struct | Token::Enum | Token::Trait => {
                    if let Some(Token::Identifier(name)) = tokens.get(index + 1).map(|next| &next.kind) {
                        self.declare(name);
                    }
                }
                Token::Import if depth == 0 => self.seed_import(&tokens[index + 1..]),
                _ => {}
            }
        }
    }

    /// The module name of an import and the names it selects.
    fn seed_import(&mut self, path: &[LexToken]) {
        let mut last = None;
        for (index, token) in path.iter().enumerate() {
            match &token.kind {
                Token::Identifier(name) => last = Some(name),
                Token::Dot => {}
                Token::Semicolon => return self.types.extend(last.cloned()),
                Token::LeftBrace => {
                    self.types.extend(last.cloned());
                    let selected = path[index + 1..]
                        .iter()
                        .take_while(|token| token.kind != Token::RightBrace);
                    return self.types.extend(selected.filter_map(|token| match &token.kind {
                        Token::Identifier(name) => Some(name.clone()),
                        _ => None,
                    }));
                }
                _ => return,
            }
        }
    }
}

impl<'t> Parser<'t> {
    /// Runs `parse` with `params` as type names, which they are in the bodies of
    /// their declaration and nowhere else.
    fn with_type_params<T>(&mut self, params: Vec<String>, parse: impl FnOnce(&mut Self) -> T) -> T {
        let added: Vec<String> = params.into_iter().filter(|name| self.names.types.insert(name.clone())).collect();
        let parsed = parse(self);
        for name in &added {
            self.names.types.remove(name);
        }
        parsed
    }

    /// Every item. The program has no comments: the lexer's caller keeps them.
    pub(super) fn program(&mut self) -> Result<ast::Program, ParseError> {
        self.names.seed(self.tokens);
        let mut attributes = Vec::new();
        let mut items = Vec::new();
        while !self.eof() {
            // A lookahead error from an item that parsed belongs to no failure.
            self.type_error = None;
            let item = self.item();
            if let Some(error) = self.too_deep.take() {
                return Err(error);
            }
            let Some((item, program_attributes)) = item.map_err(|error| self.type_error.take().unwrap_or(error))?
            else {
                break;
            };
            if matches!(item.kind, ast::ItemKind::CfgIf(_))
                || item.attributes.iter().any(|attr| attr.name.name == "cfg")
            {
                let mut item = item;
                item.attributes.extend(program_attributes);
                items.push(item);
            } else {
                attributes.extend(program_attributes);
                items.push(item);
            }
        }
        let span = match (items.first(), items.last()) {
            (Some(first), Some(last)) => Span::new(first.span.start, last.span.end),
            _ => self.tokens.last().map(|token| token.span).unwrap_or_default(),
        };
        Ok(ast::Program {
            attributes,
            items,
            comments: Vec::new(),
            span,
        })
    }

    /// The item at the cursor and the program attributes written on it, or
    /// `None` when only attributes are left.
    fn item(&mut self) -> Result<Option<(ast::Item, Vec<ast::Attribute>)>, ParseError> {
        let start = self.pos;
        let attributes = self.attributes()?;
        let visibility = self.visibility();
        if self.eof() {
            return Ok(None);
        }
        let kind = match self.peek() {
            Some(Token::Mut) => return self.error(MUT_QUALIFIER),
            Some(Token::If) => ast::ItemKind::CfgIf(self.nested(Self::cfg_if)?),
            Some(Token::Import) => ast::ItemKind::Import(self.import()?),
            Some(Token::Extern) => self.extern_item()?,
            Some(Token::Struct) => ast::ItemKind::Struct(self.struct_item()?),
            Some(Token::Enum) => ast::ItemKind::Enum(self.enum_item()?),
            Some(Token::Trait) => ast::ItemKind::Trait(self.trait_item()?),
            Some(Token::Impl) => ast::ItemKind::Impl(self.impl_item()?),
            Some(Token::Macro) => ast::ItemKind::Macro(self.macro_item()?),
            Some(Token::Type) => ast::ItemKind::TypeAlias(self.type_alias()?),
            _ => self.declaration_item()?,
        };
        let (program_attributes, attributes) = attributes::filter_program_attributes(attributes);
        let item = ast::Item {
            kind,
            span: self.span_from(start),
            visibility,
            attributes,
        };
        Ok(Some((item, program_attributes)))
    }

    /// A function or a global variable.
    fn declaration_item(&mut self) -> Result<ast::ItemKind, ParseError> {
        let start = self.pos;
        let declares = match self.peek() {
            Some(Token::Identifier(_)) => self.names_a_type(),
            Some(token) => Self::starts_type(token),
            None => false,
        };
        let is_function = self.looks_like_function();
        if !declares && !(is_function && matches!(self.peek(), Some(Token::Identifier(_)))) {
            return self.error("expected a declaration");
        }
        if !is_function {
            return Ok(ast::ItemKind::GlobalVariable(self.global()?));
        }
        match self.tokens[start].kind {
            Token::Static => self.error("static functions are not supported"),
            Token::Volatile => self.error("volatile functions are not supported"),
            _ => Ok(ast::ItemKind::Function(self.function()?)),
        }
    }

    /// `Type name(` or `Type name<`, after any qualifiers.
    fn looks_like_function(&mut self) -> bool {
        let start = self.pos;
        if self.qualifiers().is_none() {
            self.pos = start;
        }
        let found = self.ty(Grammar::Declaration).is_some()
            && matches!(self.peek(), Some(Token::Identifier(_)))
            && match self.nth(1) {
                Some(Token::Less) => self
                    .angle_close(self.pos + 1)
                    .is_some_and(|close| self.tokens.get(close + 1).is_some_and(|t| t.kind == Token::LeftParen)),
                next => next == Some(&Token::LeftParen),
            };
        self.pos = start;
        found
    }

    /// Qualifiers, each at most once, in any order. `None` on a repeat.
    pub(super) fn qualifiers(&mut self) -> Option<Qualifiers> {
        let mut found = Qualifiers::default();
        loop {
            let flag = match self.peek() {
                Some(Token::Static) => &mut found.is_static,
                Some(Token::Volatile) => &mut found.is_volatile,
                Some(Token::Const) => &mut found.is_const,
                _ => return Some(found),
            };
            if std::mem::replace(flag, true) {
                return None;
            }
            self.pos += 1;
        }
    }

    fn visibility(&mut self) -> ast::Visibility {
        if self.eat(&Token::Private) {
            ast::Visibility::Private
        } else {
            ast::Visibility::Public
        }
    }

    fn attributes(&mut self) -> Result<Vec<ast::Attribute>, ParseError> {
        let mut attributes = Vec::new();
        while self.at(&Token::Hash) && self.nth(2).is_some() {
            self.pos += 1;
            if !self.at(&Token::LeftBracket) {
                return self.error("expected '[' after '#'");
            }
            let close = self.bracket(&Token::LeftBracket, "unterminated attribute list")?;
            self.inside(close, |p| {
                while !p.eof() {
                    // `#[volatile]` is spelled with the qualifier keyword.
                    let name = match p.peek() {
                        Some(Token::Identifier(name)) => name.clone(),
                        Some(Token::Volatile) => "volatile".to_string(),
                        _ => return p.error("expected attribute name"),
                    };
                    let span = p.here();
                    p.pos += 1;
                    let mut args = Vec::new();
                    if p.at(&Token::LeftParen) {
                        let close = p.bracket(&Token::LeftParen, "unterminated attribute arguments")?;
                        args = p.inside(close, Self::attribute_args)?;
                    }
                    let end = p.prev().end;
                    attributes.push(ast::Attribute {
                        name: ident(name, span),
                        args,
                        span: span.with_end(end),
                    });
                    p.eat(&Token::Comma);
                }
                Ok(())
            })?;
        }
        Ok(attributes)
    }

    fn attribute_args(&mut self) -> Result<Vec<ast::AttributeArg>, ParseError> {
        let mut args = Vec::new();
        while let Some(token) = self.peek() {
            args.push(match token {
                Token::Identifier(_) => {
                    // Dotted path: `cpu.sse41`.
                    let mut path = vec![self.ident("expected identifier")?];
                    while self.eat(&Token::Dot) {
                        path.push(self.ident("expected identifier after '.' in attribute path")?);
                    }
                    match <[_; 1]>::try_from(path) {
                        Ok([name]) => ast::AttributeArg::Identifier(name),
                        Err(path) => ast::AttributeArg::Path(path),
                    }
                }
                _ => match Self::literal(token) {
                    Some(literal @ (ast::Literal::Integer(_) | ast::Literal::String(_) | ast::Literal::Bool(_))) => {
                        self.pos += 1;
                        ast::AttributeArg::Literal(literal)
                    }
                    _ => return self.error("invalid attribute argument"),
                },
            });
            if !self.eof() {
                self.expect(&Token::Comma, "expected ',' between attribute arguments")?;
            }
        }
        Ok(args)
    }

    /// `if (@cfg(...)) { items } [else { items } | else if ...]`.
    fn cfg_if(&mut self) -> Result<ast::CfgIfItem, ParseError> {
        let start = self.pos;
        self.pos += 1;
        if !self.at(&Token::LeftParen) {
            return self.error_at(self.tokens[start].span, "expected '(' after top-level 'if'");
        }
        let condition = self.parenthesized("unterminated top-level if condition")?;
        if !self.at(&Token::LeftBrace) {
            return self.error("expected '{' after top-level if condition");
        }
        let then_items = self.cfg_block("unterminated top-level if block")?;
        let mut else_items = Vec::new();
        if self.eat(&Token::Else) {
            if self.at(&Token::If) {
                let nested = self.pos;
                let cfg = self.nested(Self::cfg_if)?;
                else_items.push(ast::Item {
                    kind: ast::ItemKind::CfgIf(cfg),
                    span: self.span_from(nested),
                    visibility: ast::Visibility::Public,
                    attributes: Vec::new(),
                });
            } else if self.at(&Token::LeftBrace) {
                else_items = self.cfg_block("unterminated top-level else block")?;
            } else {
                return self.error("expected '{' or 'if' after 'else'");
            }
        }
        Ok(ast::CfgIfItem {
            condition,
            then_items,
            else_items,
            span: self.span_from(start),
        })
    }

    fn cfg_block(&mut self, unterminated: &str) -> Result<Vec<ast::Item>, ParseError> {
        let close = self.bracket(&Token::LeftBrace, unterminated)?;
        // Stray `;` between items are allowed here.
        let items = self.members(close, |p| {
            Ok(if p.eat(&Token::Semicolon) {
                None
            } else {
                p.item()?.map(|(mut item, program_attributes)| {
                    item.attributes.extend(program_attributes);
                    item
                })
            })
        })?;
        Ok(items.into_iter().flatten().collect())
    }

    /// `import a.b;` or `import a.b { name, other as alias };`.
    fn import(&mut self) -> Result<ast::ImportItem, ParseError> {
        self.pos += 1;
        let mut path = vec![self.ident("invalid import path segment")?];
        while self.eat(&Token::Dot) {
            path.push(self.ident("invalid import path segment")?);
        }
        // A module alias has no meaning to the compiler, but editors rewrite the
        // path of `import a as b;`, so it must parse.
        if self.eat(&Token::As) {
            self.ident("expected a name after 'as'")?;
        }
        if !self.at(&Token::LeftBrace) {
            self.expect(&Token::Semicolon, "expected ';' after import path")?;
            return Ok(ast::ImportItem { path, selection: None });
        }
        let close = self.bracket(&Token::LeftBrace, "expected '}' to close the selective import list")?;
        let selection = self.inside(close, Self::import_selection)?;
        self.expect(&Token::Semicolon, "unexpected tokens after the selective import list")?;
        Ok(ast::ImportItem {
            path,
            selection: Some(selection),
        })
    }

    fn import_selection(&mut self) -> Result<Vec<ast::ImportedName>, ParseError> {
        if self.eof() {
            return self.error("selective import list cannot be empty; use `import <module>;` for all items");
        }
        let names = self.list(&Token::RightBrace, |p| {
            let name = p.ident("expected an item name in the selective import list")?;
            let local_name = if p.eat(&Token::As) {
                p.ident("expected a name after 'as'")?
            } else {
                name.clone()
            };
            Ok(ast::ImportedName { name, local_name })
        })?;
        if !self.eof() {
            return self.error("expected ',' or '}' in the selective import list");
        }
        Ok(names)
    }

    fn linkage(&mut self) -> Result<ast::ExternLinkage, ParseError> {
        let span = self.here();
        let Some(Token::StringLiteral(abi)) = self.peek() else {
            return Ok(ast::ExternLinkage::C);
        };
        let abi = abi.clone();
        self.pos += 1;
        match abi.as_str() {
            "C" => Ok(ast::ExternLinkage::C),
            "Silver" => Ok(ast::ExternLinkage::Silver),
            "system" => Ok(ast::ExternLinkage::System),
            "Rust" => Ok(ast::ExternLinkage::Rust),
            "cdecl" => Ok(ast::ExternLinkage::Cdecl),
            "stdcall" => Ok(ast::ExternLinkage::Stdcall),
            "fastcall" => Ok(ast::ExternLinkage::Fastcall),
            _ => self.error_at(
                span,
                format!(
                    "unknown extern ABI '{abi}'; expected \"C\", \"system\", \"cdecl\", \"stdcall\", \"fastcall\", \"Rust\" or \"Silver\""
                ),
            ),
        }
    }

    /// One extern declaration or an `extern "ABI" { ... }` block.
    fn extern_item(&mut self) -> Result<ast::ItemKind, ParseError> {
        self.pos += 1;
        let linkage = self.linkage()?;
        if !self.at(&Token::LeftBrace) {
            // The item carries the attributes of a lone declaration.
            return self.extern_member(linkage, Vec::new());
        }
        let close = self.bracket(&Token::LeftBrace, "unterminated extern block")?;
        let mut block = ast::ExternBlockItem {
            linkage,
            functions: Vec::new(),
            variables: Vec::new(),
        };
        self.inside(close, |p| {
            while !p.eof() {
                let attributes = p.attributes()?;
                if p.terminator().is_none() {
                    return p.error("unterminated extern block declaration");
                }
                match p.extern_member(block.linkage.clone(), attributes)? {
                    ast::ItemKind::ExternFunction(function) => block.functions.push(function),
                    ast::ItemKind::ExternVariable(variable) => block.variables.push(variable),
                    _ => unreachable!("an extern member is a function or a variable"),
                }
            }
            Ok(())
        })?;
        Ok(ast::ItemKind::ExternBlock(block))
    }

    fn extern_member(
        &mut self,
        linkage: ast::ExternLinkage,
        attributes: Vec<ast::Attribute>,
    ) -> Result<ast::ItemKind, ParseError> {
        let ty = self.require_ty("invalid extern declaration type")?;
        let name = self.ident("expected extern declaration name")?;
        if self.eat(&Token::Semicolon) {
            return Ok(ast::ItemKind::ExternVariable(ast::ExternVariableItem {
                name,
                var_type: ty,
                linkage,
            }));
        }
        self.expect(&Token::LeftParen, "expected '(' or ';' after extern declaration name")?;
        let mut parameters: Vec<ast::Parameter> = Vec::new();
        let mut is_variadic = false;
        while !self.eof() && !self.eat(&Token::RightParen) {
            if self.variadic_marker()? {
                is_variadic = true;
                continue;
            }
            let first = self.here();
            let is_mutable = !self.at(&Token::Const);
            let param_type = self.require_ty("invalid extern parameter type")?;
            let (name, end) = match self.peek() {
                Some(Token::Identifier(_)) => {
                    let name = self.ident("expected parameter name")?;
                    let end = name.span.end;
                    (name, end)
                }
                // Unnamed parameters are numbered.
                _ => (
                    ident(format!("__p{}", parameters.len()), param_type.span),
                    param_type.span.end,
                ),
            };
            parameters.push(ast::Parameter {
                name,
                param_type,
                is_mutable,
                is_variadic: false,
                span: first.with_end(end),
            });
            self.eat(&Token::Comma);
        }
        self.expect(&Token::Semicolon, "expected ';' after extern declaration")?;
        Ok(ast::ItemKind::ExternFunction(ast::ExternFunctionItem {
            name,
            signature: ast::FunctionSignature {
                parameters,
                return_type: Some(ty),
                is_variadic,
            },
            linkage,
            attributes,
        }))
    }

    /// A bare `...` closing a parameter list.
    fn variadic_marker(&mut self) -> Result<bool, ParseError> {
        if !self.eat(&Token::DotDotDot) {
            return Ok(false);
        }
        if !self.at(&Token::RightParen) {
            return self.error_at(self.prev(), "variadic marker must be last parameter");
        }
        Ok(true)
    }

    fn struct_item(&mut self) -> Result<ast::StructItem, ParseError> {
        self.pos += 1;
        let name = self.declared_name("expected struct identifier")?;
        let generics = self.header()?;
        if !self.at(&Token::LeftBrace) {
            return self.error("expected '{' after struct name");
        }
        let close = self.bracket(&Token::LeftBrace, "unterminated struct body")?;
        let mut fields = Vec::new();
        self.inside(close, |p| {
            while !p.eof() {
                let visibility = p.visibility();
                let semicolon = (p.pos..p.end).find(|&index| p.tokens[index].kind == Token::Semicolon);
                let Some(semicolon) = semicolon else {
                    return p.error("expected ';' after struct field");
                };
                for field in p.within(semicolon, |p| p.declarators(false, true))? {
                    fields.push(ast::Field {
                        name: field.name,
                        field_type: field.ty,
                        visibility: visibility.clone(),
                        tags: field.tags,
                        span: field.span,
                    });
                }
                p.pos = semicolon + 1;
            }
            Ok(())
        })?;
        Ok(ast::StructItem { name, generics, fields })
    }

    fn declared_name(&mut self, message: &str) -> Result<ast::Identifier, ParseError> {
        let Some(name) = self.peek().and_then(type_name) else {
            return self.error(message);
        };
        self.pos += 1;
        Ok(ident(name, self.prev()))
    }

    /// `"key:value key2:value2"` literals after a field name.
    fn tags(&mut self) -> Result<rustc_hash::FxHashMap<String, String>, ParseError> {
        let mut tags = rustc_hash::FxHashMap::default();
        while let Some(Token::StringLiteral(text)) = self.peek() {
            for pair in text.split_whitespace() {
                let Some((key, value)) = pair.split_once(':') else {
                    return self.error(format!("tag entry `{pair}` must be a key:value pair"));
                };
                let is_key = key.starts_with(|c: char| c == '_' || c.is_ascii_alphabetic())
                    && key.chars().all(|c| c == '_' || c.is_ascii_alphanumeric());
                if !is_key || value.is_empty() || value.contains(':') {
                    return self.error(format!("invalid tag entry `{pair}`; expected key:value"));
                }
                if tags.insert(key.to_string(), value.to_string()).is_some() {
                    return self.error(format!("duplicate tag key `{key}`"));
                }
            }
            self.pos += 1;
        }
        Ok(tags)
    }

    /// `T a = 1, b[2], c`, reading to the current bound.
    pub(super) fn declarators(
        &mut self,
        allow_initializers: bool,
        allow_tags: bool,
    ) -> Result<Vec<Declarator>, ParseError> {
        if self.at(&Token::Mut) {
            return self.error(MUT_QUALIFIER);
        }
        let base = self.require_ty("expected declaration type")?;
        let height = self.type_height;
        let mut declarators = Vec::new();
        loop {
            let name = self.ident("expected declaration name")?;
            let ty = self.declared_array(base.clone(), height)?;
            let tags = if allow_tags { self.tags()? } else { Default::default() };
            let mut end = self.prev().end;
            let mut initializer = None;
            if self.at(&Token::Assign) {
                if !allow_initializers {
                    return self.error("initializer is not allowed in this declaration");
                }
                let assign = self.here();
                self.pos += 1;
                if self.eof() || self.at(&Token::Comma) {
                    return self.error_at(assign, "expected initializer expression");
                }
                let value = self.expression()?;
                end = value.span.end;
                initializer = Some(value);
            }
            declarators.push(Declarator {
                name,
                ty,
                initializer,
                tags,
                span: base.span.with_end(end),
            });
            if self.eof() {
                return Ok(declarators);
            }
            self.expect(&Token::Comma, "expected ',' or end of declaration")?;
            if self.eof() {
                return self.error_at(self.prev(), "expected declaration name after ','");
            }
        }
    }

    fn global(&mut self) -> Result<ast::GlobalVariableItem, ParseError> {
        let start = self.pos;
        let Some(qualifiers) = self.qualifiers() else {
            return self.error("duplicate declaration qualifier");
        };
        self.through_semicolon("expected a function, or a global variable ending in ';'", |p| {
            let mut var_type = p.require_ty("expected global variable type")?;
            let height = p.type_height;
            let name = p.ident("expected global variable name")?;
            let is_volatile = volatile_binding(&mut var_type, qualifiers.is_volatile);
            if p.at(&Token::LeftBracket) && p.nth(1).is_some() {
                var_type = p.declared_array(var_type, height)?;
                // Concrete dimensions of a global span its qualifiers too.
                let full = p.span_from(start);
                let mut dimension = &mut var_type;
                while let ast::TypeKind::Array(array) = dimension.kind.as_mut() {
                    dimension.span = full;
                    array.span = full;
                    dimension = &mut array.element_type;
                }
            }
            let initializer = if p.eat(&Token::Assign) {
                Some(p.whole_expression()?)
            } else {
                None
            };
            if !p.eof() {
                return p.error("unsupported global variable declaration syntax");
            }
            Ok(ast::GlobalVariableItem {
                name,
                var_type,
                initializer,
                is_mutable: !qualifiers.is_const,
                is_static: qualifiers.is_static,
                is_volatile,
            })
        })
    }

    fn type_alias(&mut self) -> Result<ast::TypeAliasItem, ParseError> {
        self.pos += 1;
        let name = self.ident("expected type alias identifier")?;
        self.expect(&Token::Assign, "expected '=' in type alias")?;
        let type_def = self.require_ty("expected type in type alias")?;
        self.expect(&Token::Semicolon, "expected ';' after type alias")?;
        Ok(ast::TypeAliasItem { name, type_def })
    }

    fn macro_item(&mut self) -> Result<ast::MacroDef, ParseError> {
        self.pos += 1;
        let start = self.pos;
        // Generics may precede the name, as `<T>` or `[T]`.
        let mut generics = self.generics()?;
        if generics.is_none() && self.at(&Token::LeftBracket) {
            self.pos += 1;
            let mut seen = Vec::<String>::new();
            let params = self.list(&Token::RightBracket, |p| {
                let name = p.ident("expected a type parameter name")?;
                if seen.iter().any(|prev| prev == &name.name) {
                    return p.error_at(name.span, msg::duplicate_generic_parameter(&name.name));
                }
                seen.push(name.name.clone());
                let span = name.span;
                Ok(ast::GenericParam::Type(ast::TypeParam {
                    name,
                    bounds: Vec::new(),
                    default: None,
                    span,
                }))
            })?;
            self.expect(&Token::RightBracket, "expected ']' after macro type parameters")?;
            let span = self.span_from(start);
            if params.is_empty() {
                return self.error_at(span, msg::EMPTY_GENERIC_PARAM_LIST);
            }
            generics = Some(ast::Generics {
                params,
                where_clause: None,
                span,
            });
        }
        // `macro i32 add(...)` names a return type, `macro add(...)` does not.
        let saved_type_error = self.type_error.take();
        let return_type = self.speculate(|p| {
            let ty = p.ty(Grammar::Declaration)?;
            let named = matches!(p.peek(), Some(Token::Identifier(_)))
                && matches!(p.nth(1), Some(Token::LeftParen | Token::Less));
            named.then_some(ty)
        });
        // Without a name either, the type's own error says more.
        let name = self.ident("expected macro identifier")?;
        if return_type.is_none() {
            self.type_error = saved_type_error;
        }
        if generics.is_none() {
            generics = self.generics()?;
        }
        generics = self.where_clause(generics)?;
        if !self.eat(&Token::LeftParen) {
            return self.error_at(name.span, "expected '(' after macro name");
        }
        let mut parameters = Vec::new();
        let mut is_variadic = false;
        while !self.eof() && !self.at(&Token::RightParen) {
            let parameter = self.macro_parameter()?;
            is_variadic |= parameter.is_variadic;
            self.eat(&Token::Comma);
            if parameter.is_variadic && !self.at(&Token::RightParen) {
                return self.error_at(parameter.name.span, "variadic parameter must be the last parameter");
            }
            parameters.push(parameter);
        }
        self.expect(&Token::RightParen, "unterminated macro parameter list")?;
        if !self.at(&Token::LeftBrace) {
            return self.error("expected '{' for macro body");
        }
        let body = self.with_type_params(type_params(generics.as_ref()), |p| p.block("unterminated macro body"))?;
        Ok(ast::MacroDef {
            name,
            generics,
            is_variadic,
            parameters,
            return_type,
            body,
        })
    }

    /// `name`, `...name`, `T name` or `T... name`. Untyped ones are `void`.
    fn macro_parameter(&mut self) -> Result<ast::Parameter, ParseError> {
        let mut is_variadic = self.eat(&Token::DotDotDot);
        let mut typed = None;
        if !is_variadic {
            typed = self.speculate(|p| {
                let ty = p.ty(Grammar::Declaration)?;
                let variadic = p.eat(&Token::DotDotDot);
                matches!(p.peek(), Some(Token::Identifier(_))).then_some((ty, variadic))
            });
        }
        let name = self.ident("expected parameter identifier")?;
        let untyped = || {
            let kind = Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::Void));
            (ast::Type { kind, span: name.span }, is_variadic)
        };
        let (param_type, variadic) = typed.unwrap_or_else(untyped);
        is_variadic = variadic;
        let span = param_type.span.extend_to(&name.span);
        Ok(ast::Parameter {
            name,
            param_type,
            is_mutable: false,
            is_variadic,
            span,
        })
    }

    fn enum_item(&mut self) -> Result<ast::EnumItem, ParseError> {
        self.pos += 1;
        let name = self.declared_name("expected enum identifier")?;
        let generics = self.header()?;
        if !self.at(&Token::LeftBrace) {
            return self.error("expected '{' after enum name");
        }
        let close = self.bracket(&Token::LeftBrace, "unterminated enum body")?;
        let variants = self.members(close, Self::variant)?;
        Ok(ast::EnumItem {
            name,
            generics,
            variants,
        })
    }

    fn variant(&mut self) -> Result<ast::EnumVariant, ParseError> {
        let name = self.ident("expected enum variant identifier")?;
        let data = if self.eat(&Token::LeftParen) {
            let mut fields = Vec::new();
            while !self.eat(&Token::RightParen) {
                if self.eof() {
                    return self.error("unterminated tuple variant");
                }
                fields.push(self.require_ty("invalid tuple variant field type")?);
                self.eat(&Token::Comma);
            }
            ast::EnumVariantData::Tuple(fields)
        } else if self.eat(&Token::LeftBrace) {
            let mut fields = Vec::new();
            while !self.eat(&Token::RightBrace) {
                if self.eof() {
                    return self.error("unterminated struct variant");
                }
                let field_type = self.require_ty("invalid struct variant field type")?;
                let name = self.ident("expected identifier as field name")?;
                let tags = self.tags()?;
                let span = field_type.span.extend_to(&self.prev());
                fields.push(ast::Field {
                    name,
                    field_type,
                    visibility: ast::Visibility::Private,
                    tags,
                    span,
                });
                self.eat(&Token::Semicolon);
            }
            ast::EnumVariantData::Struct(fields)
        } else {
            ast::EnumVariantData::Unit
        };
        let discriminant = if self.eat(&Token::Assign) {
            Some(self.discriminant()?)
        } else {
            None
        };
        let display = self.display_tag()?;
        let semicolon = self.expect(&Token::Semicolon, "expected ';' after enum variant")?;
        let span = name.span.with_end(semicolon.end);
        Ok(ast::EnumVariant {
            name,
            data,
            discriminant,
            display,
            span,
        })
    }

    /// `"display:some text"` after a variant. The text runs to the closing quote.
    fn display_tag(&mut self) -> Result<Option<String>, ParseError> {
        let Some(Token::StringLiteral(tag)) = self.peek() else {
            return Ok(None);
        };
        let Some(text) = tag.strip_prefix("display:").filter(|text| !text.is_empty()) else {
            return self.error(msg::invalid_variant_tag(tag));
        };
        let text = text.to_string();
        self.pos += 1;
        if matches!(self.peek(), Some(Token::StringLiteral(_))) {
            return self.error(msg::ONE_VARIANT_TAG);
        }
        Ok(Some(text))
    }

    fn discriminant(&mut self) -> Result<i128, ParseError> {
        let negative = self.eat(&Token::Minus);
        if !matches!(self.peek(), Some(Token::IntLiteral(_))) {
            return self.error("enum discriminant must be an integer literal");
        }
        // Integer tokens keep u128 bit patterns; enum tags are signed, so the
        // spelling is read again.
        let spelling = self.tokens[self.pos].text.replace('_', "");
        let (digits, radix) = match spelling.get(..2) {
            Some("0x" | "0X") => (&spelling[2..], 16),
            Some("0b" | "0B") => (&spelling[2..], 2),
            Some("0o" | "0O") => (&spelling[2..], 8),
            _ => (spelling.as_str(), 10),
        };
        let value = u128::from_str_radix(digits, radix).ok().and_then(|magnitude| {
            if negative {
                0i128.checked_sub_unsigned(magnitude)
            } else {
                i128::try_from(magnitude).ok()
            }
        });
        let Some(value) = value else {
            return self.error(msg::enum_discriminant_literal_out_of_range());
        };
        self.pos += 1;
        Ok(value)
    }

    fn trait_item(&mut self) -> Result<ast::TraitItem, ParseError> {
        self.pos += 1;
        let name = self.declared_name("expected trait identifier")?;
        let generics = self.trait_generics()?;
        if self.at(&Token::Colon) {
            return self.error("supertraits are written `trait X = A + B`, not `trait X: A`");
        }
        let mut super_traits = Vec::new();
        if self.eat(&Token::Assign) {
            loop {
                if matches!(
                    self.peek(),
                    None | Some(Token::Plus | Token::LeftBrace | Token::Semicolon)
                ) {
                    return self.error("expected a supertrait after `=` in `trait X = A + B`");
                }
                let start = self.here();
                super_traits.push(self.bound()?);
                // A trait may be named `where`; only one after a trait
                // reference starts a clause.
                match self.peek() {
                    Some(Token::Plus) => self.pos += 1,
                    None | Some(Token::LeftBrace | Token::Semicolon) => break,
                    Some(Token::Identifier(word)) if word == "where" => break,
                    _ => return self.error_at(start, "invalid trait reference"),
                }
            }
        }
        let generics = self.where_clause(generics)?;
        // `trait X = A + B;` is an alias: every type that implements all of its
        // supertraits implements it.
        if self.at(&Token::Semicolon) {
            if super_traits.is_empty() {
                return self.error("a trait without a body is an alias and needs its traits: `trait X = A + B;`");
            }
            self.pos += 1;
            return Ok(ast::TraitItem {
                name,
                generics,
                super_traits,
                items: Vec::new(),
                is_alias: true,
            });
        }
        if !self.at(&Token::LeftBrace) {
            return self.error("expected trait body");
        }
        let close = self.bracket(&Token::LeftBrace, "unterminated trait body")?;
        let items = self.with_type_params(type_params(generics.as_ref()), |p| p.members(close, Self::trait_member))?;
        Ok(ast::TraitItem {
            name,
            generics,
            super_traits,
            items,
            is_alias: false,
        })
    }

    /// `type Name [: A + B] [= T];`, `name: Fn;` or a method.
    fn trait_member(&mut self) -> Result<ast::TraitItemKind, ParseError> {
        let start = self.pos;
        if self.eat(&Token::Type) {
            let name = self.ident("expected associated type name")?;
            let mut bounds = Vec::new();
            if self.eat(&Token::Colon) {
                loop {
                    bounds.push(self.bound()?);
                    if !self.eat(&Token::Plus) {
                        break;
                    }
                }
            }
            let default = if self.eat(&Token::Assign) {
                Some(self.require_ty("invalid associated type default")?)
            } else {
                None
            };
            self.expect(&Token::Semicolon, "expected ';' after associated type")?;
            let span = self.span_from(start);
            return Ok(ast::TraitItemKind::AssociatedType(ast::AssociatedType {
                name,
                bounds,
                default,
                span,
            }));
        }
        if matches!(self.peek(), Some(Token::Identifier(_))) && self.nth(1) == Some(&Token::Colon) {
            let name = self.ident("expected associated function value name")?;
            self.pos += 1;
            let ty = self.require_ty("invalid associated function value type")?;
            self.expect(&Token::Semicolon, "expected ';' after associated function value")?;
            let ast::TypeKind::Function(fn_type) = *ty.kind else {
                return self.error_at(ty.span, "associated function value must have a function type");
            };
            let value = ast::AssociatedFunctionValue {
                name,
                fn_type,
                span: self.span_from(start),
            };
            return Ok(ast::TraitItemKind::AssociatedFunctionValue(value));
        }
        let return_type = self.speculate(|p| {
            let ty = p.ty(Grammar::Declaration)?;
            let method = matches!(p.peek(), Some(Token::Identifier(_)))
                && matches!(p.nth(1), Some(Token::LeftParen | Token::Less));
            method.then_some(ty)
        });
        let Some(return_type) = return_type else {
            return self.error("unsupported trait item");
        };
        let name = self.ident("expected trait method name")?;
        let generics = self.generics()?;
        self.expect(&Token::LeftParen, "expected '(' after trait method name")?;
        let (parameters, _) = self.parameters(true)?;
        let generics = self.where_clause(generics)?;
        let default_body = if self.eat(&Token::Semicolon) {
            None
        } else {
            let params = type_params(generics.as_ref());
            Some(self.with_type_params(params, |p| p.block("unterminated trait method body"))?)
        };
        Ok(ast::TraitItemKind::Function(ast::TraitFunction {
            name,
            generics,
            parameters,
            return_type: Some(return_type),
            default_body,
            span: self.span_from(start),
        }))
    }

    /// The parameters after `(`, through `)`, and whether a bare `...` ends
    /// them. Trait methods take no variadics.
    fn parameters(&mut self, in_trait: bool) -> Result<(Vec<ast::Parameter>, bool), ParseError> {
        let mut parameters = Vec::new();
        let mut is_variadic = false;
        while !self.eof() && !self.eat(&Token::RightParen) {
            if !in_trait && self.variadic_marker()? {
                is_variadic = true;
                continue;
            }
            // `self` receiver sugar is for the first parameter only.
            if parameters.is_empty()
                && let Some(receiver) = self.receiver()
            {
                parameters.push(receiver);
                self.eat(&Token::Comma);
                continue;
            }
            let is_mutable = !self.at(&Token::Const);
            let nested_reference = !in_trait && self.at(&Token::And);
            let param_type = self.require_ty(match (in_trait, nested_reference) {
                (true, _) => "invalid trait method parameter type",
                (false, true) => "a reference to a reference (`&&T`) is not supported",
                (false, false) => "invalid parameter type",
            })?;
            let variadic = !in_trait && self.eat(&Token::DotDotDot);
            let name = self.ident(if in_trait {
                "expected trait method parameter name"
            } else {
                "expected parameter identifier"
            })?;
            let span = param_type.span.extend_to(&name.span);
            self.eat(&Token::Comma);
            if variadic && !self.at(&Token::RightParen) {
                return self.error_at(name.span, "variadic parameter must be the last parameter");
            }
            parameters.push(ast::Parameter {
                name,
                param_type,
                is_mutable,
                is_variadic: variadic,
                span,
            });
        }
        Ok((parameters, is_variadic))
    }

    /// `self`, `&self`, `&mut self` or `*self`, typed `Self`; an impl replaces
    /// that with its own type.
    fn receiver(&mut self) -> Option<ast::Parameter> {
        self.speculate(|p| {
            let start = p.pos;
            let pointer = p.eat(&Token::Star);
            let reference = !pointer && p.eat(&Token::BitwiseAnd);
            let is_mutable = reference && p.eat(&Token::Mut);
            let is_self = matches!(p.peek(), Some(Token::Identifier(name)) if name == "self")
                && matches!(p.nth(1), Some(Token::RightParen | Token::Comma));
            if !is_self {
                return None;
            }
            let name = ident("self", p.here());
            p.pos += 1;
            let span = p.span_from(start);
            let self_type = ast::Type {
                kind: Box::new(ast::TypeKind::Named(ast::NamedType {
                    path: vec![ident("Self", name.span)],
                    generics: None,
                })),
                span: name.span,
            };
            let kind = if reference {
                ast::TypeKind::Reference(ast::ReferenceType {
                    is_mutable,
                    lifetime: None,
                    inner: Box::new(self_type),
                })
            } else if pointer {
                let inner = Box::new(self_type);
                ast::TypeKind::Pointer(ast::PointerType {
                    inner,
                    is_mutable: true,
                    is_volatile: false,
                })
            } else {
                *self_type.kind
            };
            let param_type = ast::Type {
                kind: Box::new(kind),
                span,
            };
            let is_mutable = !reference || is_mutable;
            Some(ast::Parameter {
                name,
                param_type,
                is_mutable,
                is_variadic: false,
                span,
            })
        })
    }

    fn function(&mut self) -> Result<ast::FunctionItem, ParseError> {
        let return_type = self.require_ty("invalid function return type")?;
        let name = self.ident("expected function identifier")?;
        let generics = self.generics()?;
        if !self.at(&Token::LeftParen) {
            return self.error_at(name.span, "expected '(' after function name");
        }
        self.bracket(&Token::LeftParen, "unterminated function parameter list")?;
        self.pos += 1;
        let (parameters, is_variadic) = self.parameters(false)?;
        let generics = self.where_clause(generics)?;
        if !self.at(&Token::LeftBrace) {
            return self.error("expected function block");
        }
        let body = self.with_type_params(type_params(generics.as_ref()), |p| p.block("unterminated function block"))?;
        Ok(ast::FunctionItem {
            name,
            generics,
            is_variadic,
            parameters,
            return_type: Some(return_type),
            body,
        })
    }

    fn impl_item(&mut self) -> Result<ast::ImplItem, ParseError> {
        let keyword = self.here();
        self.pos += 1;
        let generics = self.generics()?;
        // A type can have the name `where`, but no type follows it then.
        if self.at_where() && !matches!(self.nth(1), Some(Token::Less | Token::For | Token::LeftBrace)) {
            return self.error(msg::WHERE_BEFORE_IMPL_TYPE);
        }
        let Some(body) = (self.pos..self.end).find(|&index| self.tokens[index].kind == Token::LeftBrace) else {
            return self.error_at(keyword, "expected impl body");
        };
        let mut trait_ref = None;
        if let Some(index) = (self.pos..body).find(|&index| self.tokens[index].kind == Token::For) {
            let start = self.here();
            trait_ref = Some(self.within(index, |p| {
                let trait_ref = p.trait_ref()?;
                if !p.eof() {
                    return p.error_at(start, "invalid trait reference");
                }
                Ok(trait_ref)
            })?);
            self.pos += 1;
        }
        let self_type = self.require_ty("invalid impl self type")?;
        let generics = self.where_clause(generics)?;
        if !self.at(&Token::LeftBrace) {
            return self.error("unexpected tokens before impl body");
        }
        let close = self.bracket(&Token::LeftBrace, "unterminated impl body")?;
        // Implicit parameters are decided now, from this file's types: a type
        // declared elsewhere must not steal a parameter's name.
        let mut explicit = generics.iter().flat_map(|generics| &generics.params);
        let mut implicit_type_params = Vec::new();
        if explicit.all(|param| matches!(param, ast::GenericParam::Lifetime(_))) {
            implicit_params(&self_type, &self.names, &mut implicit_type_params);
        }
        let params = type_params(generics.as_ref()).into_iter().chain(implicit_type_params.clone()).collect();
        let items = self.with_type_params(params, |p| p.members(close, |p| p.impl_member(&self_type)))?;
        Ok(ast::ImplItem {
            generics,
            trait_ref,
            self_type,
            items,
            implicit_type_params,
        })
    }

    fn impl_member(&mut self, self_type: &ast::Type) -> Result<ast::ImplItemKind, ParseError> {
        let start = self.pos;
        if self.eat(&Token::Cast) {
            return Ok(ast::ImplItemKind::Cast(self.impl_cast(start)?));
        }
        if self.eat(&Token::Type) {
            let name = self.ident("expected associated type name")?;
            self.expect(&Token::Assign, "expected '=' for impl associated type")?;
            let type_def = self.require_ty("invalid associated type value")?;
            self.expect(&Token::Semicolon, "expected ';' after associated type")?;
            let span = self.span_from(start);
            return Ok(ast::ImplItemKind::AssociatedType(ast::ImplAssociatedType {
                name,
                type_def,
                span,
            }));
        }
        let attributes = self.attributes()?;
        if self.eof() {
            return self.error_at(self.tokens[start].span, "invalid impl item");
        }
        let mut method = self.method(self_type)?;
        method.attributes = attributes;
        Ok(ast::ImplItemKind::Function(Box::new(method)))
    }

    fn method(&mut self, self_type: &ast::Type) -> Result<ast::ImplFunction, ParseError> {
        let start = self.pos;
        let visibility = self.visibility();
        let item_start = self.pos;
        // A method takes no `where` after its parameters; check the header's
        // shape before reading it as a function.
        self.require_ty("invalid method return type")?;
        self.ident("expected method identifier")?;
        self.generics()?;
        if !self.at(&Token::LeftParen) {
            return self.error("expected '(' after method name");
        }
        let close = self.bracket(&Token::LeftParen, "unterminated method parameter list")?;
        self.pos = close + 1;
        self.bracket(&Token::LeftBrace, "unterminated method block")?;
        self.pos = item_start;
        let mut function = self.function()?;
        let method_kind = classify_impl_method(&function.parameters, self_type);
        // Give a `Self` receiver the impl's concrete type.
        if method_kind != ast::MethodKind::Static
            && let Some(first) = function.parameters.first_mut()
        {
            match first.param_type.kind.as_mut() {
                kind if kind.is_self_named() => first.param_type = self_type.clone(),
                ast::TypeKind::Reference(reference) if reference.inner.kind.is_self_named() => {
                    reference.inner = Box::new(self_type.clone());
                }
                ast::TypeKind::Pointer(pointer) if pointer.inner.kind.is_self_named() => {
                    pointer.inner = Box::new(self_type.clone());
                }
                _ => {}
            }
        }
        Ok(ast::ImplFunction {
            name: function.name,
            generics: function.generics,
            is_variadic: function.is_variadic,
            parameters: function.parameters,
            method_kind,
            visibility,
            return_type: function.return_type,
            body: function.body,
            attributes: Vec::new(),
            body_bounds: Vec::new(),
            span: self.span_from(start),
        })
    }

    fn impl_cast(&mut self, start: usize) -> Result<ast::ImplCast, ParseError> {
        let target_type = self.require_ty("invalid cast target type")?;
        if !self.at(&Token::LeftParen) {
            return self.error("expected '(' after cast target type");
        }
        let close = self.bracket(&Token::LeftParen, "unterminated cast parameter list")?;
        self.pos += 1;
        let mut parameters = Vec::new();
        while self.pos < close {
            if self.eat(&Token::Comma) {
                continue;
            }
            let first = self.here();
            let is_mutable = !self.at(&Token::Const);
            let param_type = self.require_ty("invalid cast parameter type")?;
            let name = self.ident("expected cast parameter name")?;
            let span = first.extend_to(&name.span);
            parameters.push(ast::Parameter {
                name,
                param_type,
                is_mutable,
                is_variadic: false,
                span,
            });
        }
        self.pos = close + 1;
        if !self.at(&Token::LeftBrace) {
            return self.error("expected '{' after cast parameters");
        }
        let body = self.block("unterminated cast body")?;
        let span = self.tokens[start].span.with_end(self.prev().end);
        Ok(ast::ImplCast {
            target_type,
            parameters,
            body,
            span,
        })
    }
}

fn type_params(generics: Option<&ast::Generics>) -> Vec<String> {
    let params = generics.iter().flat_map(|generics| &generics.params);
    params
        .filter_map(|param| match param {
            ast::GenericParam::Type(param) => Some(param.name.name.clone()),
            _ => None,
        })
        .collect()
}

/// The bare names in an impl's self type that no type in this file declares.
fn implicit_params(ty: &ast::Type, names: &Names, params: &mut Vec<String>) {
    let mut add = |name: &str| {
        if !names.declared.contains(name) && !params.iter().any(|param| param == name) {
            params.push(name.to_string());
        }
    };
    let inner: Vec<&ast::Type> = match ty.kind.as_ref() {
        ast::TypeKind::Named(named) => {
            if let [name] = &named.path[..] {
                add(&name.name);
            }
            named.generics.iter().flatten().collect()
        }
        ast::TypeKind::Generic(generic) => {
            add(&generic.name.name);
            generic.args.iter().collect()
        }
        ast::TypeKind::Reference(reference) => vec![&reference.inner],
        ast::TypeKind::Pointer(pointer) => vec![&pointer.inner],
        ast::TypeKind::Slice(slice) => vec![&slice.element_type],
        ast::TypeKind::Array(array) => vec![&array.element_type],
        ast::TypeKind::Optional(inner) => vec![inner],
        ast::TypeKind::Function(function) => function.parameters.iter().chain([&*function.return_type]).collect(),
        _ => return,
    };
    for ty in inner {
        implicit_params(ty, names, params);
    }
}

/// How a method receives `self`, judged by its first parameter.
pub(crate) fn classify_impl_method(parameters: &[ast::Parameter], self_type: &ast::Type) -> ast::MethodKind {
    let Some(first) = parameters.first().filter(|first| first.name.name == "self") else {
        return ast::MethodKind::Static;
    };
    let is_self = |ty: &ast::Type| ty.kind.is_self_named() || same_shape(ty, self_type);
    if is_self(&first.param_type) {
        return ast::MethodKind::InstanceValue;
    }
    match first.param_type.kind.as_ref() {
        ast::TypeKind::Pointer(pointer) if is_self(&pointer.inner) => ast::MethodKind::InstancePointer {
            is_mutable: pointer.is_mutable,
        },
        ast::TypeKind::Reference(reference) if is_self(&reference.inner) => ast::MethodKind::InstancePointer {
            is_mutable: reference.is_mutable,
        },
        _ => ast::MethodKind::Static,
    }
}

/// Type equality that ignores spans.
fn same_shape(left: &ast::Type, right: &ast::Type) -> bool {
    use ast::TypeKind as T;
    let all = |a: &[ast::Type], b: &[ast::Type]| a.len() == b.len() && a.iter().zip(b).all(|(a, b)| same_shape(a, b));
    match (left.kind.as_ref(), right.kind.as_ref()) {
        (T::Primitive(a), T::Primitive(b)) => a == b,
        (T::Generic(a), T::Generic(b)) => a.name.name == b.name.name && all(&a.args, &b.args),
        (T::Named(a), T::Named(b)) => {
            a.path
                .iter()
                .map(|segment| &segment.name)
                .eq(b.path.iter().map(|segment| &segment.name))
                && match (&a.generics, &b.generics) {
                    (None, None) => true,
                    (Some(a), Some(b)) => all(a, b),
                    _ => false,
                }
        }
        (T::Reference(a), T::Reference(b)) => a.is_mutable == b.is_mutable && same_shape(&a.inner, &b.inner),
        (T::Pointer(a), T::Pointer(b)) => a.is_mutable == b.is_mutable && same_shape(&a.inner, &b.inner),
        (T::Optional(a), T::Optional(b)) => same_shape(a, b),
        (T::Tuple(a), T::Tuple(b)) => all(a, b),
        (T::Function(a), T::Function(b)) => {
            all(&a.parameters, &b.parameters) && same_shape(&a.return_type, &b.return_type)
        }
        _ => false,
    }
}
