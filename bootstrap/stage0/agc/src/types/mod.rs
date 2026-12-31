use rustc_hash::FxHashMap as HashMap;
use std::fmt;

use crate::lexer::Span;
use crate::parser::ast;

#[derive(Debug, Clone, PartialEq)]
pub enum Type {
    Unit,
    /// Bottom / never type: produced by a block that unconditionally diverges
    /// via `continue`, `break`, or `return`. Compatible with any expected type
    /// in a match arm or block position.
    Never,
    Primitive(ast::PrimitiveType),
    Named {
        path: Vec<String>,
        generics: Vec<Type>,
    },
    Reference {
        is_mutable: bool,
        inner: Box<Type>,
    },
    Pointer {
        is_mutable: bool,
        /// Pointee volatility (`volatile T*`); mirror of `PointerType::is_volatile`.
        is_volatile: bool,
        inner: Box<Type>,
    },
    Slice {
        element: Box<Type>,
    },
    /// A handle to a detached OS thread (`launch f(...)`). Carries the
    /// callee's return type; `wait` joins the thread and yields it. A Task is
    /// a plain value (an i64 handle to a thread-registry slot) with no Drop.
    Task(Box<Type>),
    Array {
        element: Box<Type>,
        size: usize,
    },
    Optional {
        inner: Box<Type>,
    },
    Tuple(Vec<Type>),
    Function {
        params: Vec<Type>,
        return_type: Box<Type>,
    },
    /// Untyped `null` literal during overload/argument resolution; never reaches codegen.
    Null,
    Unknown,
}

impl Type {
    /// Internal reference adaptation changes both reference and callable storage.
    pub(crate) fn uses_reference_abi(&self) -> bool {
        match self {
            Type::Reference { .. } => true,
            Type::Function { params, return_type } => {
                params.iter().any(Self::uses_reference_abi) || return_type.uses_reference_abi()
            }
            _ => false,
        }
    }

    /// The name of a type written as one identifier without arguments, as a
    /// type parameter is.
    pub fn bare_name(&self) -> Option<&str> {
        match self {
            Type::Named { path, generics } if generics.is_empty() && path.len() == 1 => {
                Some(&path[0])
            }
            _ => None,
        }
    }

    /// True when the type mentions 80-bit floats (`f80`/`c80`) anywhere,
    /// including nested positions (`Vec<f80>`, `f80*`, `f80` return types).
    /// Used by the WebAssembly target gate: wasm has no 80-bit float type.
    pub fn contains_extended_float(&self) -> bool {
        self.any(&|ty| {
            matches!(ty, Type::Primitive(ast::PrimitiveType::F80 | ast::PrimitiveType::C80))
        })
    }

    /// True when `null` may adopt this type (raw pointer, function pointer, or `str`).
    /// References are never nullable.
    pub fn is_nullable(&self) -> bool {
        matches!(
            self,
            Type::Pointer { .. } | Type::Function { .. } | Type::Primitive(ast::PrimitiveType::Str)
        )
    }

    /// True when any part of the type is still unknown (or an unresolved `null`).
    pub fn contains_unknown(&self) -> bool {
        self.any(&|ty| matches!(ty, Type::Unknown | Type::Null))
    }

    /// Whether `matches` holds for this type or any part of it.
    pub fn any(&self, matches: &impl Fn(&Type) -> bool) -> bool {
        matches(self)
            || match self {
                Type::Named { generics: items, .. } | Type::Tuple(items) => {
                    items.iter().any(|item| item.any(matches))
                }
                Type::Reference { inner, .. }
                | Type::Pointer { inner, .. }
                | Type::Slice { element: inner }
                | Type::Task(inner)
                | Type::Optional { inner }
                | Type::Array { element: inner, .. } => inner.any(matches),
                Type::Function { params, return_type } => {
                    params.iter().any(|param| param.any(matches)) || return_type.any(matches)
                }
                Type::Primitive(_) | Type::Unit | Type::Never | Type::Null | Type::Unknown => false,
            }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TypeLayout {
    pub size: Option<usize>,
    pub align: Option<usize>,
}

impl TypeLayout {
    const UNKNOWN: Self = Self { size: None, align: None };

    pub fn known(size: usize, align: usize) -> Self {
        Self { size: Some(size), align: Some(align) }
    }
}

#[derive(Debug, Clone)]
pub struct TypeContext {
    pointer_size: usize,
    pointer_align: usize,
    named_layouts: HashMap<String, TypeLayout>,
}

#[derive(Debug, Clone, Default)]
pub struct StructAttributes {
    /// `#[safe]`: the author vouches the struct may be moved to and shared
    /// with other threads, so the Send gate trusts its fields.
    pub safe: bool,
    pub packed: bool,
    pub repr_c: bool,
    pub align: Option<usize>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StructAttrError {
    pub message: String,
    pub span: Span,
}

/// The largest alignment `#[align]` accepts, which is also rustc's limit.
const MAX_STRUCT_ALIGN: usize = 1 << 29;

impl Default for TypeContext {
    fn default() -> Self {
        Self::new(8)
    }
}

impl TypeContext {
    pub fn new(pointer_size: usize) -> Self {
        Self { pointer_size, pointer_align: pointer_size, named_layouts: HashMap::default() }
    }

    pub fn register_named(&mut self, path: &[String], layout: TypeLayout) {
        self.named_layouts.insert(path.join("::"), layout);
    }

    pub fn layout_of(&self, ty: &Type) -> TypeLayout {
        match ty {
            Type::Unit | Type::Never => TypeLayout::known(0, 1),
            Type::Primitive(p) => primitive_layout(p, self.pointer_size),
            Type::Named { path, .. } => {
                self.named_layouts.get(&path.join("::")).copied().unwrap_or(TypeLayout::UNKNOWN)
            }
            Type::Reference { .. } => TypeLayout::known(2 * self.pointer_size, self.pointer_align),
            Type::Function { .. } if ty.uses_reference_abi() => {
                TypeLayout::known(2 * self.pointer_size, self.pointer_align)
            }
            Type::Pointer { .. } | Type::Function { .. } => {
                TypeLayout::known(self.pointer_size, self.pointer_align)
            }
            Type::Optional { inner } => {
                let inner_layout = self.layout_of(inner);
                // Optional<T> = { bool present; T thing; }
                // Size = align_to(bool_size, inner.align) + inner.size, then aligned to max(bool_align, inner.align)
                let bool_layout = TypeLayout::known(1, 1);
                let offset =
                    align_to(bool_layout.size.unwrap_or(0), inner_layout.align.unwrap_or(1));
                let total_size = offset + inner_layout.size.unwrap_or(0);
                let overall_align = inner_layout.align.unwrap_or(1).max(1);
                TypeLayout::known(total_size, overall_align)
            }
            Type::Task(_) => TypeLayout::known(self.pointer_size, self.pointer_align),
            Type::Slice { .. } => TypeLayout::known(16, 8),
            Type::Array { element, size } => {
                let elem_layout = self.layout_of(element);
                if let (Some(size_val), Some(align)) = (elem_layout.size, elem_layout.align) {
                    TypeLayout::known(size_val * *size, align)
                } else {
                    TypeLayout { size: None, align: elem_layout.align }
                }
            }
            Type::Tuple(items) => struct_layout(self, items, &StructAttributes::default()),
            Type::Null | Type::Unknown => TypeLayout::UNKNOWN,
        }
    }
}

pub fn parse_struct_attributes(
    attributes: &[ast::Attribute],
) -> Result<StructAttributes, StructAttrError> {
    let mut out = StructAttributes::default();

    for attr in attributes {
        let fail =
            |message: &str| Err(StructAttrError { message: message.to_string(), span: attr.span });
        match attr.name.name.as_str() {
            "safe" if !attr.args.is_empty() => return fail("safe takes no arguments"),
            "safe" => out.safe = true,
            "packed" if !attr.args.is_empty() => return fail("packed takes no arguments"),
            "packed" => out.packed = true,
            "repr" => match attr.args.as_slice() {
                [ast::AttributeArg::Identifier(ident)] if ident.name == "C" => out.repr_c = true,
                [_] => return fail("repr only supports C"),
                _ => return fail("repr expects one argument"),
            },
            "align" => {
                let [argument] = attr.args.as_slice() else {
                    return fail("align expects one integer argument");
                };
                let ast::AttributeArg::Literal(ast::Literal::Integer(value)) = argument else {
                    return fail("align expects an integer literal");
                };
                if *value <= 0 {
                    return fail("align must be greater than zero");
                }
                let align = match usize::try_from(*value) {
                    Ok(align) if align <= MAX_STRUCT_ALIGN => align,
                    _ => return fail("align value is too large"),
                };
                if !align.is_power_of_two() {
                    return fail("align must be a power of two");
                }
                out.align = Some(align);
            }
            "serialize" | "serialise" => {
                if let Err(message) = crate::semantic::serialize::check_serialize_attribute(attr) {
                    return fail(&message);
                }
            }
            // cfg survives gating on items whose predicate matched; it has no
            // layout meaning here.
            "link" | "cfg" => {}
            crate::semantic::monomorph::MONOMORPH_INSTANCE_ATTR if attr.span.file == 0 => {}
            name => return fail(&format!("unknown struct attribute '{name}'")),
        }
    }

    if out.packed && out.align.is_some() {
        return Err(StructAttrError {
            message: "packed and align cannot be combined".to_string(),
            span: attributes
                .iter()
                .find(|attr| attr.name.name == "packed")
                .map(|attr| attr.span)
                .unwrap_or_else(Span::default),
        });
    }

    Ok(out)
}

/// The byte offset of each field, when every size before it is known.
pub fn field_offsets(
    ctx: &TypeContext,
    fields: &[Type],
    attrs: &StructAttributes,
) -> Option<Vec<usize>> {
    let mut end = 0;
    fields
        .iter()
        .map(|field| {
            let layout = ctx.layout_of(field);
            let offset = if attrs.packed { end } else { align_to(end, layout.align?) };
            end = offset + layout.size?;
            Some(offset)
        })
        .collect()
}

pub fn struct_layout(ctx: &TypeContext, fields: &[Type], attrs: &StructAttributes) -> TypeLayout {
    if attrs.packed {
        let mut total = 0usize;
        for field in fields {
            let layout = ctx.layout_of(field);
            let Some(size) = layout.size else {
                return TypeLayout { size: None, align: Some(1) };
            };
            total = total.saturating_add(size);
        }
        return TypeLayout::known(total, 1);
    }

    let mut offset = 0usize;
    let mut max_align = 1usize;
    for field in fields {
        let layout = ctx.layout_of(field);
        let Some(align) = layout.align else {
            return TypeLayout::UNKNOWN;
        };
        let Some(size) = layout.size else {
            return TypeLayout { size: None, align: Some(align) };
        };
        max_align = max_align.max(align);
        offset = align_to(offset, align);
        offset = offset.saturating_add(size);
    }

    let overall_align = attrs.align.unwrap_or(max_align).max(max_align);
    let total = align_to(offset, overall_align);
    TypeLayout::known(total, overall_align)
}

impl Type {
    /// The element type of a fixed-size array or of a non-empty tuple whose
    /// elements all have one type. Such a value is laid out as consecutive
    /// elements, so it lends a `Slice` view to method calls (`a.iter()`,
    /// `for x in a`).
    pub fn sequence_element(&self) -> Option<&Type> {
        match self {
            Type::Array { element, .. } => Some(element),
            Type::Tuple(items) => {
                let (first, rest) = items.split_first()?;
                rest.iter().all(|item| item == first).then_some(first)
            }
            _ => None,
        }
    }

    /// The element type and length of an array or homogeneous tuple; see
    /// `sequence_element`.
    pub fn sequence_view(ty: &ast::Type) -> Option<(ast::Type, usize)> {
        let len = match ty.kind.as_ref() {
            ast::TypeKind::Array(array) => usize::try_from(array.size).ok()?,
            ast::TypeKind::Tuple(items) => items.len(),
            _ => return None,
        };
        Type::from_ast(ty).sequence_element().map(|element| (element.to_ast(), len))
    }

    pub fn from_ast(ty: &ast::Type) -> Self {
        match ty.kind.as_ref() {
            ast::TypeKind::Value(_) => Type::Unknown,
            ast::TypeKind::Primitive(p) => Type::Primitive(p.clone()),
            ast::TypeKind::Named(named) => {
                let path: Vec<String> = named.path.iter().map(|id| id.name.clone()).collect();
                let generics: Vec<Type> = named
                    .generics
                    .as_ref()
                    .map(|gs| gs.iter().map(Type::from_ast).collect())
                    .unwrap_or_default();
                if path.len() == 1 && path[0] == "Slice" && generics.len() == 1 {
                    return Type::Slice { element: Box::new(generics.into_iter().next().unwrap()) };
                }
                if path.len() == 1 && path[0] == "Task" && generics.len() == 1 {
                    return Type::Task(Box::new(generics.into_iter().next().unwrap()));
                }
                Type::Named { path, generics }
            }
            ast::TypeKind::Generic(generic) => Type::Named {
                path: vec![generic.name.name.clone()],
                generics: generic.args.iter().map(Type::from_ast).collect(),
            },
            ast::TypeKind::Reference(reference) => Type::Reference {
                is_mutable: reference.is_mutable,
                inner: Box::new(Type::from_ast(&reference.inner)),
            },
            ast::TypeKind::Pointer(pointer) => Type::Pointer {
                is_mutable: pointer.is_mutable,
                is_volatile: pointer.is_volatile,
                inner: Box::new(Type::from_ast(&pointer.inner)),
            },
            ast::TypeKind::Slice(slice) => {
                Type::Slice { element: Box::new(Type::from_ast(&slice.element_type)) }
            }
            ast::TypeKind::Optional(inner) => {
                Type::Optional { inner: Box::new(Type::from_ast(inner)) }
            }
            ast::TypeKind::Array(array) => Type::Array {
                element: Box::new(Type::from_ast(&array.element_type)),
                size: array.size as usize,
            },
            ast::TypeKind::Function(func) => Type::Function {
                params: func.parameters.iter().map(Type::from_ast).collect(),
                return_type: Box::new(Type::from_ast(&func.return_type)),
            },
            ast::TypeKind::Tuple(items) => Type::Tuple(items.iter().map(Type::from_ast).collect()),
        }
    }

    pub fn from_canonical_key(text: &str) -> Result<Type, String> {
        let mut parser = TypeParser::new(text);
        let ty = parser.parse_type()?;
        parser.skip_ws();
        if !parser.is_eof() {
            return Err(format!("unexpected trailing input in type: '{}'", text));
        }
        Ok(ty)
    }

    pub fn to_ast(&self) -> ast::Type {
        fn ident(name: &str) -> ast::Identifier {
            ast::Identifier { name: name.to_string(), span: Span::default() }
        }

        fn lower(ty: &Type) -> ast::TypeKind {
            match ty {
                Type::Unit | Type::Never => ast::TypeKind::Tuple(Vec::new()),
                Type::Primitive(primitive) => ast::TypeKind::Primitive(primitive.clone()),
                Type::Named { path, generics } => ast::TypeKind::Named(ast::NamedType {
                    path: path.iter().map(|segment| ident(segment)).collect(),
                    generics: if generics.is_empty() {
                        None
                    } else {
                        Some(generics.iter().map(Type::to_ast).collect())
                    },
                }),
                Type::Reference { is_mutable, inner } => {
                    ast::TypeKind::Reference(ast::ReferenceType {
                        is_mutable: *is_mutable,
                        lifetime: None,
                        inner: Box::new(inner.to_ast()),
                    })
                }
                Type::Pointer { is_mutable, is_volatile, inner } => {
                    ast::TypeKind::Pointer(ast::PointerType {
                        is_mutable: *is_mutable,
                        is_volatile: *is_volatile,
                        inner: Box::new(inner.to_ast()),
                    })
                }
                Type::Slice { element } => ast::TypeKind::Named(ast::NamedType {
                    path: vec![ident("Slice")],
                    generics: Some(vec![element.to_ast()]),
                }),
                Type::Task(inner) => ast::TypeKind::Named(ast::NamedType {
                    path: vec![ident("Task")],
                    generics: Some(vec![inner.to_ast()]),
                }),
                Type::Array { element, size } => ast::TypeKind::Array(Box::new(ast::ArrayType {
                    element_type: Box::new(element.to_ast()),
                    size: *size as i64,
                    span: Span::default(),
                })),
                Type::Optional { inner } => ast::TypeKind::Optional(Box::new(inner.to_ast())),
                Type::Tuple(items) => {
                    ast::TypeKind::Tuple(items.iter().map(Type::to_ast).collect())
                }
                Type::Function { params, return_type } => {
                    ast::TypeKind::Function(ast::FunctionType {
                        parameters: params.iter().map(Type::to_ast).collect(),
                        return_type: Box::new(return_type.to_ast()),
                    })
                }
                Type::Null | Type::Unknown => ast::TypeKind::Named(ast::NamedType {
                    path: vec![ident("unknown")],
                    generics: None,
                }),
            }
        }

        ast::Type { kind: Box::new(lower(self)), span: Span::default() }
    }

    pub fn substitute(&self, mapping: &HashMap<String, Type>) -> Type {
        self.rewrite(&mut |ty| match ty {
            Type::Named { path, .. } if path.len() == 1 => mapping.get(&path[0]).cloned(),
            _ => None,
        })
    }

    /// Rebuilds the type from the root down: `replace` answers for a whole
    /// subtree, or `None` to keep the node and rewrite its parts.
    pub fn rewrite(&self, replace: &mut impl FnMut(&Type) -> Option<Type>) -> Type {
        if let Some(replaced) = replace(self) {
            return replaced;
        }
        let mut boxed = |inner: &Type| Box::new(inner.rewrite(replace));
        match self {
            Type::Named { path, generics } => Type::Named {
                path: path.clone(),
                generics: generics.iter().map(|inner| *boxed(inner)).collect(),
            },
            Type::Reference { is_mutable, inner } => {
                Type::Reference { is_mutable: *is_mutable, inner: boxed(inner) }
            }
            Type::Pointer { is_mutable, is_volatile, inner } => Type::Pointer {
                is_mutable: *is_mutable,
                is_volatile: *is_volatile,
                inner: boxed(inner),
            },
            Type::Slice { element } => Type::Slice { element: boxed(element) },
            Type::Task(inner) => Type::Task(boxed(inner)),
            Type::Array { element, size } => Type::Array { element: boxed(element), size: *size },
            Type::Optional { inner } => Type::Optional { inner: boxed(inner) },
            Type::Tuple(items) => Type::Tuple(items.iter().map(|inner| *boxed(inner)).collect()),
            Type::Function { params, return_type } => Type::Function {
                params: params.iter().map(|inner| *boxed(inner)).collect(),
                return_type: boxed(return_type),
            },
            Type::Primitive(_) | Type::Unit | Type::Never | Type::Null | Type::Unknown => {
                self.clone()
            }
        }
    }

    pub fn strip_refs(&self) -> &Type {
        match self {
            Type::Reference { inner, .. } | Type::Pointer { inner, .. } => inner.strip_refs(),
            _ => self,
        }
    }

    /// The type behind any references, but not behind a raw pointer.
    pub fn referent(&self) -> &Type {
        match self {
            Type::Reference { inner, .. } => inner.referent(),
            _ => self,
        }
    }

    pub fn canonical_key(&self) -> String {
        let list =
            |items: &[Type]| items.iter().map(Type::canonical_key).collect::<Vec<_>>().join(",");
        match self {
            Type::Pointer { is_mutable, is_volatile, inner } => {
                let mutability = match (is_mutable, is_volatile) {
                    (true, _) => "mut ",
                    (false, true) => "const ",
                    (false, false) => "",
                };
                let volatility = if *is_volatile { "volatile " } else { "" };
                format!("*{mutability}{volatility}{}", inner.canonical_key())
            }
            Type::Reference { is_mutable, inner } => {
                let mutability = if *is_mutable { "mut " } else { "" };
                format!("&{mutability}{}", inner.canonical_key())
            }
            Type::Unit => "!unit".to_string(),
            Type::Never => "!never".to_string(),
            Type::Primitive(p) => format!("{:?}", p).to_lowercase(),
            Type::Named { path, generics } if generics.is_empty() => path.join("::"),
            Type::Named { path, generics } => format!("{}<{}>", path.join("::"), list(generics)),
            Type::Array { element, size } => {
                format!("Array<{}, {}>", element.canonical_key(), size)
            }
            Type::Slice { element } => format!("Slice<{}>", element.canonical_key()),
            Type::Task(inner) => format!("Task<{}>", inner.canonical_key()),
            Type::Optional { inner } => format!("optional<{}>", inner.canonical_key()),
            Type::Tuple(items) => format!("({})", list(items)),
            Type::Function { params, return_type } => {
                format!("fn({}) -> {}", list(params), return_type.canonical_key())
            }
            Type::Null => "!null".to_string(),
            Type::Unknown => "!unknown".to_string(),
        }
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let list =
            |items: &[Type]| items.iter().map(Type::to_string).collect::<Vec<_>>().join(", ");
        match self {
            Type::Unit => write!(f, "void"),
            Type::Never => write!(f, "!"),
            Type::Primitive(p) => write!(f, "{}", format!("{:?}", p).to_lowercase()),
            Type::Named { path, generics } if generics.is_empty() => {
                write!(f, "{}", path.join("::"))
            }
            Type::Named { path, generics } => write!(f, "{}<{}>", path.join("::"), list(generics)),
            Type::Reference { is_mutable: true, inner } => write!(f, "&mut {inner}"),
            Type::Reference { is_mutable: false, inner } => write!(f, "&{inner}"),
            Type::Pointer { inner, .. } if matches!(inner.as_ref(), Type::Unit) => {
                write!(f, "void*")
            }
            Type::Pointer { is_mutable, is_volatile, inner } => {
                let constness = if *is_mutable { "" } else { "const " };
                let volatility = if *is_volatile { "volatile " } else { "" };
                write!(f, "{constness}{volatility}{inner}*")
            }
            Type::Slice { element } => write!(f, "Slice<{}>", element),
            Type::Task(inner) => write!(f, "Task<{}>", inner),
            Type::Array { element, size } => write!(f, "Array<{}, {}>", element, size),
            Type::Optional { inner } => write!(f, "Optional<{}>", inner),
            Type::Tuple(items) => write!(f, "[{}]", list(items)),
            Type::Function { params, return_type } => {
                write!(f, "{}({})", return_type, list(params))
            }
            Type::Null => write!(f, "null"),
            Type::Unknown => write!(f, "unknown"),
        }
    }
}

pub fn parse_canonical_function_signature(text: &str) -> Result<(Vec<Type>, Type), String> {
    let mut parser = TypeParser::new(text);
    let ty = parser.parse_type()?;
    parser.skip_ws();
    if !parser.is_eof() {
        return Err(format!("unexpected trailing input in signature: '{}'", text));
    }
    match ty {
        Type::Function { params, return_type } => Ok((params, *return_type)),
        _ => Err(format!("expected function signature, found '{text}'")),
    }
}

struct TypeParser<'a> {
    text: &'a str,
    bytes: &'a [u8],
    pos: usize,
}

impl<'a> TypeParser<'a> {
    fn new(text: &'a str) -> Self {
        Self { text, bytes: text.as_bytes(), pos: 0 }
    }

    fn is_eof(&self) -> bool {
        self.pos >= self.bytes.len()
    }

    fn peek(&self) -> Option<u8> {
        self.bytes.get(self.pos).copied()
    }

    fn skip_ws(&mut self) {
        while matches!(self.peek(), Some(b' ' | b'\t' | b'\n' | b'\r')) {
            self.pos += 1;
        }
    }

    fn consume_byte(&mut self, byte: u8) -> bool {
        if self.peek() == Some(byte) {
            self.pos += 1;
            return true;
        }
        false
    }

    fn consume_str(&mut self, text: &str) -> bool {
        let bytes = text.as_bytes();
        if self.pos + bytes.len() > self.bytes.len() {
            return false;
        }
        if &self.bytes[self.pos..self.pos + bytes.len()] == bytes {
            self.pos += bytes.len();
            return true;
        }
        false
    }

    fn expect_byte(&mut self, byte: u8) -> Result<(), String> {
        if self.consume_byte(byte) {
            Ok(())
        } else {
            Err(format!("expected '{}' in type '{}'", byte as char, self.text))
        }
    }

    fn expect_str(&mut self, text: &str) -> Result<(), String> {
        if self.consume_str(text) {
            Ok(())
        } else {
            Err(format!("expected '{}' in type '{}'", text, self.text))
        }
    }

    fn parse_ident(&mut self) -> Result<String, String> {
        self.skip_ws();
        let start = self.pos;
        let Some(first) = self.peek() else {
            return Err(format!("expected identifier in type '{0}'", self.text));
        };
        if !(first.is_ascii_alphabetic() || first == b'_') {
            return Err(format!("invalid identifier start in type '{0}'", self.text));
        }
        self.pos += 1;
        while let Some(ch) = self.peek() {
            if ch.is_ascii_alphanumeric() || ch == b'_' {
                self.pos += 1;
            } else {
                break;
            }
        }
        Ok(self.text[start..self.pos].to_string())
    }

    fn parse_type_list(&mut self, terminator: u8) -> Result<Vec<Type>, String> {
        let mut items = Vec::new();
        self.skip_ws();
        if self.peek() == Some(terminator) {
            self.pos += 1;
            return Ok(items);
        }
        loop {
            let ty = self.parse_type()?;
            items.push(ty);
            self.skip_ws();
            match self.peek() {
                Some(b',') => {
                    self.pos += 1;
                    continue;
                }
                Some(c) if c == terminator => {
                    self.pos += 1;
                    break;
                }
                _ => {
                    return Err(format!(
                        "expected ',' or '{}' in type '{}'",
                        terminator as char, self.text
                    ));
                }
            }
        }
        Ok(items)
    }
    fn parse_usize(&mut self) -> Result<usize, String> {
        self.skip_ws();
        let start = self.pos;
        while self.peek().is_some_and(|byte| byte.is_ascii_digit()) {
            self.pos += 1;
        }
        if start == self.pos {
            return Err(format!("expected array size in type '{}'", self.text));
        }
        self.text[start..self.pos]
            .parse()
            .map_err(|_| format!("invalid array size in type '{}'", self.text))
    }

    fn parse_type(&mut self) -> Result<Type, String> {
        self.skip_ws();
        if self.consume_byte(b'*') {
            let is_mutable = if self.consume_str("mut ") {
                true
            } else {
                self.consume_str("const ");
                false
            };
            let is_volatile = self.consume_str("volatile ");
            let inner = self.parse_type()?;
            return Ok(Type::Pointer { is_mutable, is_volatile, inner: Box::new(inner) });
        }
        if self.consume_byte(b'&') {
            let is_mutable = self.consume_str("mut ");
            let inner = self.parse_type()?;
            return Ok(Type::Reference { is_mutable, inner: Box::new(inner) });
        }
        if self.consume_byte(b'[') {
            let element = self.parse_type()?;
            self.skip_ws();
            self.expect_byte(b']')?;
            return Ok(Type::Slice { element: Box::new(element) });
        }
        if self.consume_str("optional<") {
            let inner = self.parse_type()?;
            self.expect_byte(b'>')?;
            return Ok(Type::Optional { inner: Box::new(inner) });
        }
        if self.consume_str("fn(") {
            let params = self.parse_type_list(b')')?;
            self.skip_ws();
            self.expect_str("->")?;
            let return_type = self.parse_type()?;
            return Ok(Type::Function { params, return_type: Box::new(return_type) });
        }
        if self.consume_str("Array<") {
            let element = self.parse_type()?;
            self.skip_ws();
            self.expect_byte(b',')?;
            let size = self.parse_usize()?;
            self.skip_ws();
            self.expect_byte(b'>')?;
            return Ok(Type::Array { element: Box::new(element), size });
        }
        // Types without a name of their own: `!` keeps them apart from a
        // struct called `unit`.
        if self.consume_byte(b'!') {
            return match self.parse_ident()?.as_str() {
                "unit" => Ok(Type::Unit),
                "never" => Ok(Type::Never),
                "null" => Ok(Type::Null),
                "unknown" => Ok(Type::Unknown),
                _ => Err(format!("invalid type '{}'", self.text)),
            };
        }
        if self.consume_byte(b'(') {
            let items = self.parse_type_list(b')')?;
            return Ok(Type::Tuple(items));
        }

        let mut path = Vec::new();
        path.push(self.parse_ident()?);
        while self.consume_str("::") {
            path.push(self.parse_ident()?);
        }

        let mut generics = Vec::new();
        if self.consume_byte(b'<') {
            generics = self.parse_type_list(b'>')?;
        }

        if path.len() == 1 && path[0] == "Slice" && generics.len() == 1 {
            return Ok(Type::Slice { element: Box::new(generics.into_iter().next().unwrap()) });
        }
        if path.len() == 1 && path[0] == "Task" && generics.len() == 1 {
            return Ok(Type::Task(Box::new(generics.into_iter().next().unwrap())));
        }

        if generics.is_empty()
            && let [name] = path.as_slice()
            && let Some(primitive) = parse_primitive_name(name)
        {
            return Ok(Type::Primitive(primitive));
        }

        Ok(Type::Named { path, generics })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_type_reads_back_from_its_key() {
        let named = |name: &str| Type::Named { path: vec![name.to_string()], generics: Vec::new() };
        let i32_type = || Type::Primitive(ast::PrimitiveType::I32);
        let slice = || Type::Slice { element: Box::new(i32_type()) };
        let mut types = vec![
            Type::Unit,
            Type::Never,
            Type::Null,
            Type::Unknown,
            i32_type(),
            Type::Primitive(ast::PrimitiveType::Str),
            slice(),
            // Names that read like a built-in type.
            named("unit"),
            named("never"),
            named("unknown"),
            named("unit_test"),
            named("structure"),
            Type::Named {
                path: vec!["net".into(), "Map".into()],
                generics: vec![slice(), named("K")],
            },
            Type::Array { element: Box::new(slice()), size: 4 },
            Type::Task(Box::new(i32_type())),
            Type::Optional { inner: Box::new(slice()) },
            Type::Tuple(vec![i32_type(), slice()]),
            Type::Tuple(Vec::new()),
            Type::Function { params: vec![slice(), i32_type()], return_type: Box::new(Type::Unit) },
        ];
        for inner in types.clone() {
            for is_mutable in [false, true] {
                types.push(Type::Reference { is_mutable, inner: Box::new(inner.clone()) });
                for is_volatile in [false, true] {
                    types.push(Type::Pointer {
                        is_mutable,
                        is_volatile,
                        inner: Box::new(inner.clone()),
                    });
                }
            }
        }
        // Compose each constructor with every seed, including qualified names
        // and both pointer qualifiers. Keep the product bounded and deterministic.
        let empty = HashMap::default();
        for (index, ty) in types.iter().enumerate() {
            let other = &types[types.len() - 1 - index];
            let inner = Box::new(ty.clone());
            for nested in [
                ty.clone(),
                Type::Array { element: inner.clone(), size: index },
                Type::Task(inner.clone()),
                Type::Slice { element: inner.clone() },
                Type::Optional { inner: inner.clone() },
                Type::Tuple(vec![ty.clone(), other.clone()]),
                Type::Function { params: vec![other.clone()], return_type: inner },
                Type::Named {
                    path: vec!["net".into(), "Map".into()],
                    generics: vec![ty.clone(), other.clone()],
                },
            ] {
                assert_eq!(nested.substitute(&empty), nested);
                assert_eq!(Type::from_canonical_key(&nested.canonical_key()), Ok(nested));
            }
        }
    }
}

pub(crate) fn parse_primitive_name(name: &str) -> Option<ast::PrimitiveType> {
    match name {
        "i8" => Some(ast::PrimitiveType::I8),
        "i16" => Some(ast::PrimitiveType::I16),
        "i32" => Some(ast::PrimitiveType::I32),
        "i64" => Some(ast::PrimitiveType::I64),
        "i128" => Some(ast::PrimitiveType::I128),
        "u8" => Some(ast::PrimitiveType::U8),
        "u16" => Some(ast::PrimitiveType::U16),
        "u32" => Some(ast::PrimitiveType::U32),
        "u64" => Some(ast::PrimitiveType::U64),
        "u128" => Some(ast::PrimitiveType::U128),
        "f32" => Some(ast::PrimitiveType::F32),
        "f64" => Some(ast::PrimitiveType::F64),
        "f80" => Some(ast::PrimitiveType::F80),
        "c32" => Some(ast::PrimitiveType::C32),
        "c64" => Some(ast::PrimitiveType::C64),
        "c80" => Some(ast::PrimitiveType::C80),
        "bool" => Some(ast::PrimitiveType::Bool),
        "str" => Some(ast::PrimitiveType::Str),
        "char" => Some(ast::PrimitiveType::Char),
        "void" => Some(ast::PrimitiveType::Void),
        _ => None,
    }
}

pub fn is_numeric(ty: &Type) -> bool {
    use ast::PrimitiveType as P;
    matches!(ty, Type::Primitive(P::F32 | P::F64 | P::F80 | P::C32 | P::C64 | P::C80))
        || is_integer(ty)
}

pub fn is_integer(ty: &Type) -> bool {
    use ast::PrimitiveType as P;
    matches!(
        ty,
        Type::Primitive(
            P::I8
                | P::I16
                | P::I32
                | P::I64
                | P::I128
                | P::U8
                | P::U16
                | P::U32
                | P::U64
                | P::U128
                | P::Char
        )
    )
}

pub fn is_bool(ty: &Type) -> bool {
    matches!(ty, Type::Primitive(ast::PrimitiveType::Bool))
}

pub fn is_string(ty: &Type) -> bool {
    matches!(ty, Type::Primitive(ast::PrimitiveType::Str))
}

pub fn is_void(ty: &Type) -> bool {
    matches!(ty, Type::Primitive(ast::PrimitiveType::Void))
}

/// The smallest integer type that holds every discriminant of an enum.
pub fn choose_enum_backing_type(min_value: i128, max_value: i128) -> ast::PrimitiveType {
    use ast::PrimitiveType as P;
    let fits = |min: i128, max: i128| min_value >= min && max_value <= max;
    if min_value < 0 {
        if fits(i8::MIN.into(), i8::MAX.into()) {
            P::I8
        } else if fits(i16::MIN.into(), i16::MAX.into()) {
            P::I16
        } else if fits(i32::MIN.into(), i32::MAX.into()) {
            P::I32
        } else if fits(i64::MIN.into(), i64::MAX.into()) {
            P::I64
        } else {
            P::I128
        }
    } else if max_value <= u8::MAX.into() {
        P::U8
    } else if max_value <= u16::MAX.into() {
        P::U16
    } else if max_value <= u32::MAX.into() {
        P::U32
    } else if max_value <= u64::MAX.into() {
        P::U64
    } else {
        P::U128
    }
}

fn primitive_layout(primitive: &ast::PrimitiveType, pointer_size: usize) -> TypeLayout {
    match primitive {
        ast::PrimitiveType::I8 | ast::PrimitiveType::U8 => TypeLayout::known(1, 1),
        ast::PrimitiveType::I16 | ast::PrimitiveType::U16 => TypeLayout::known(2, 2),
        ast::PrimitiveType::I32 | ast::PrimitiveType::U32 => TypeLayout::known(4, 4),
        ast::PrimitiveType::I64 | ast::PrimitiveType::U64 => TypeLayout::known(8, 8),
        ast::PrimitiveType::I128 | ast::PrimitiveType::U128 => TypeLayout::known(16, 16),
        ast::PrimitiveType::F32 => TypeLayout::known(4, 4),
        ast::PrimitiveType::F64 => TypeLayout::known(8, 8),
        ast::PrimitiveType::F80 => TypeLayout::known(16, 16),
        ast::PrimitiveType::C32 => TypeLayout::known(8, 4),
        ast::PrimitiveType::C64 => TypeLayout::known(16, 8),
        ast::PrimitiveType::C80 => TypeLayout::known(32, 16),
        ast::PrimitiveType::Bool => TypeLayout::known(1, 1),
        ast::PrimitiveType::Char => TypeLayout::known(4, 4),
        ast::PrimitiveType::Str => TypeLayout::known(pointer_size, pointer_size),
        ast::PrimitiveType::Void => TypeLayout::known(0, 1),
    }
}

#[cfg(test)]
mod reference_layout_tests {
    use super::*;

    #[test]
    fn carrier_layouts_follow_target_pointer_size() {
        let reference = Type::Reference {
            is_mutable: true,
            inner: Box::new(Type::Primitive(ast::PrimitiveType::I64)),
        };
        let callback =
            Type::Function { params: vec![reference.clone()], return_type: Box::new(Type::Unit) };
        let plain = Type::Function { params: Vec::new(), return_type: Box::new(Type::Unit) };
        let pointer = Type::Pointer {
            is_mutable: true,
            is_volatile: false,
            inner: Box::new(callback.clone()),
        };
        for size in [4, 8] {
            let context = TypeContext::new(size);
            assert_eq!(context.layout_of(&reference), TypeLayout::known(2 * size, size));
            assert_eq!(context.layout_of(&callback), TypeLayout::known(2 * size, size));
            assert_eq!(context.layout_of(&plain), TypeLayout::known(size, size));
            assert_eq!(context.layout_of(&pointer), TypeLayout::known(size, size));
            let record = struct_layout(
                &context,
                &[
                    Type::Primitive(ast::PrimitiveType::U8),
                    reference.clone(),
                    callback.clone(),
                    pointer.clone(),
                ],
                &StructAttributes::default(),
            );
            assert_eq!(record, TypeLayout::known(6 * size, size));
        }
    }
}

fn align_to(value: usize, align: usize) -> usize {
    if align == 0 {
        return value;
    }
    let rem = value % align;
    if rem == 0 { value } else { value + (align - rem) }
}
