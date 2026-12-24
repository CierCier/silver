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

    /// True when the type mentions 80-bit floats (`f80`/`c80`) anywhere,
    /// including nested positions (`Vec<f80>`, `f80*`, `f80` return types).
    /// Used by the WebAssembly target gate: wasm has no 80-bit float type.
    pub fn contains_extended_float(&self) -> bool {
        match self {
            Type::Primitive(ast::PrimitiveType::F80 | ast::PrimitiveType::C80) => true,
            Type::Primitive(_) | Type::Unit | Type::Never | Type::Unknown => false,
            Type::Named { generics, .. } => generics.iter().any(Self::contains_extended_float),
            Type::Reference { inner, .. }
            | Type::Pointer { inner, .. }
            | Type::Slice { element: inner }
            | Type::Task(inner)
            | Type::Optional { inner }
            | Type::Array {
                element: inner, ..
            } => inner.contains_extended_float(),
            Type::Tuple(items) => items.iter().any(Self::contains_extended_float),
            Type::Function {
                params,
                return_type,
            } => {
                params.iter().any(Self::contains_extended_float)
                    || return_type.contains_extended_float()
            }
        }
    }

    /// True when any part of the type is still unknown.
    pub fn contains_unknown(&self) -> bool {
        match self {
            Type::Unknown => true,
            Type::Primitive(_) | Type::Unit | Type::Never => false,
            Type::Named { generics, .. } => generics.iter().any(Self::contains_unknown),
            Type::Reference { inner, .. }
            | Type::Pointer { inner, .. }
            | Type::Slice { element: inner }
            | Type::Task(inner)
            | Type::Optional { inner }
            | Type::Array {
                element: inner, ..
            } => inner.contains_unknown(),
            Type::Tuple(items) => items.iter().any(Self::contains_unknown),
            Type::Function {
                params,
                return_type,
            } => params.iter().any(Self::contains_unknown) || return_type.contains_unknown(),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TypeLayout {
    pub size: Option<usize>,
    pub align: Option<usize>,
}

impl TypeLayout {
    pub fn known(size: usize, align: usize) -> Self {
        Self {
            size: Some(size),
            align: Some(align),
        }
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
    pub serialize_formats: Vec<crate::semantic::serialize::SerializationFormat>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StructAttrError {
    pub message: String,
    pub span: Span,
}

impl Default for TypeContext {
    fn default() -> Self {
        Self::new(8)
    }
}

impl TypeContext {
    pub fn new(pointer_size: usize) -> Self {
        Self {
            pointer_size,
            pointer_align: pointer_size,
            named_layouts: HashMap::default(),
        }
    }

    pub fn register_named(&mut self, path: &[String], layout: TypeLayout) {
        self.named_layouts.insert(path.join("::"), layout);
    }

    pub fn layout_of(&self, ty: &Type) -> TypeLayout {
        match ty {
            Type::Unit | Type::Never => TypeLayout::known(0, 1),
            Type::Primitive(p) => primitive_layout(p, self.pointer_size),
            Type::Named { path, .. } => self
                .named_layouts
                .get(&path.join("::"))
                .copied()
                .unwrap_or(TypeLayout {
                    size: None,
                    align: None,
                }),
            Type::Reference { .. } => {
                TypeLayout::known(2 * self.pointer_size, self.pointer_align)
            }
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
                let offset = align_to(
                    bool_layout.size.unwrap_or(0),
                    inner_layout.align.unwrap_or(1),
                );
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
                    TypeLayout {
                        size: None,
                        align: elem_layout.align,
                    }
                }
            }
            Type::Tuple(items) => tuple_layout(self, items),
            Type::Unknown => TypeLayout {
                size: None,
                align: None,
            },
        }
    }
}

pub fn parse_struct_attributes(
    attributes: &[ast::Attribute],
) -> Result<StructAttributes, StructAttrError> {
    let mut out = StructAttributes {
        safe: false,
        packed: false,
        repr_c: false,
        align: None,
        serialize_formats: Vec::new(),
    };

    for attr in attributes {
        match attr.name.name.as_str() {
            "safe" => {
                if !attr.args.is_empty() {
                    return Err(StructAttrError {
                        message: "safe takes no arguments".to_string(),
                        span: attr.span,
                    });
                }
                out.safe = true;
            }
            "packed" => {
                if !attr.args.is_empty() {
                    return Err(StructAttrError {
                        message: "packed takes no arguments".to_string(),
                        span: attr.span,
                    });
                }
                out.packed = true;
            }
            "repr" => {
                if attr.args.len() != 1 {
                    return Err(StructAttrError {
                        message: "repr expects one argument".to_string(),
                        span: attr.span,
                    });
                }
                match &attr.args[0] {
                    ast::AttributeArg::Identifier(ident) if ident.name == "C" => {
                        out.repr_c = true;
                    }
                    _ => {
                        return Err(StructAttrError {
                            message: "repr only supports C".to_string(),
                            span: attr.span,
                        });
                    }
                }
            }
            "align" => {
                if attr.args.len() != 1 {
                    return Err(StructAttrError {
                        message: "align expects one integer argument".to_string(),
                        span: attr.span,
                    });
                }
                let ast::AttributeArg::Literal(ast::Literal::Integer(value)) = &attr.args[0] else {
                    return Err(StructAttrError {
                        message: "align expects an integer literal".to_string(),
                        span: attr.span,
                    });
                };
                if *value <= 0 {
                    return Err(StructAttrError {
                        message: "align must be greater than zero".to_string(),
                        span: attr.span,
                    });
                }
                let align = usize::try_from(*value).map_err(|_| StructAttrError {
                    message: "align value is too large".to_string(),
                    span: attr.span,
                })?;
                if !align.is_power_of_two() {
                    return Err(StructAttrError {
                        message: "align must be a power of two".to_string(),
                        span: attr.span,
                    });
                }
                out.align = Some(align);
            }
            "serialize" | "serialise" => {
                let formats = crate::semantic::serialize::parse_serialize_attribute(attr)
                    .map_err(|msg| StructAttrError {
                        message: msg,
                        span: attr.span,
                    })?;
                out.serialize_formats.extend(formats);
            }
            "link" => {}
            // cfg survives gating on items whose predicate matched; it has no
            // layout meaning here.
            "cfg" => {}
            _ => {
                return Err(StructAttrError {
                    message: format!("unknown struct attribute '{}'", attr.name.name),
                    span: attr.span,
                });
            }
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
pub fn field_offsets(ctx: &TypeContext, fields: &[Type], attrs: &StructAttributes) -> Option<Vec<usize>> {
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
                return TypeLayout {
                    size: None,
                    align: Some(1),
                };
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
            return TypeLayout {
                size: None,
                align: None,
            };
        };
        let Some(size) = layout.size else {
            return TypeLayout {
                size: None,
                align: Some(align),
            };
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
                    return Type::Slice {
                        element: Box::new(generics.into_iter().next().unwrap()),
                    };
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
            ast::TypeKind::Slice(slice) => Type::Slice {
                element: Box::new(Type::from_ast(&slice.element_type)),
            },
            ast::TypeKind::Optional(inner) => Type::Optional {
                inner: Box::new(Type::from_ast(inner)),
            },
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
            ast::Identifier {
                name: name.to_string(),
                span: Span::default(),
            }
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
                Type::Pointer {
                    is_mutable,
                    is_volatile,
                    inner,
                } => ast::TypeKind::Pointer(ast::PointerType {
                    is_mutable: *is_mutable,
                    is_volatile: *is_volatile,
                    inner: Box::new(inner.to_ast()),
                }),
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
                Type::Function {
                    params,
                    return_type,
                } => ast::TypeKind::Function(ast::FunctionType {
                    parameters: params.iter().map(Type::to_ast).collect(),
                    return_type: Box::new(return_type.to_ast()),
                }),
                Type::Unknown => ast::TypeKind::Named(ast::NamedType {
                    path: vec![ident("unknown")],
                    generics: None,
                }),
            }
        }

        ast::Type {
            kind: Box::new(lower(self)),
            span: Span::default(),
        }
    }

    pub fn substitute(&self, mapping: &HashMap<String, Type>) -> Type {
        match self {
            Type::Named { path, generics } => {
                if path.len() == 1
                    && let Some(mapped) = mapping.get(&path[0])
                {
                    return mapped.clone();
                }
                Type::Named {
                    path: path.clone(),
                    generics: generics
                        .iter()
                        .map(|inner| inner.substitute(mapping))
                        .collect(),
                }
            }
            Type::Reference { is_mutable, inner } => Type::Reference {
                is_mutable: *is_mutable,
                inner: Box::new(inner.substitute(mapping)),
            },
            Type::Pointer {
                is_mutable,
                is_volatile,
                inner,
            } => Type::Pointer {
                is_mutable: *is_mutable,
                is_volatile: *is_volatile,
                inner: Box::new(inner.substitute(mapping)),
            },
            Type::Slice { element } => Type::Slice {
                element: Box::new(element.substitute(mapping)),
            },
            Type::Task(inner) => Type::Task(Box::new(inner.substitute(mapping))),
            Type::Array { element, size } => Type::Array {
                element: Box::new(element.substitute(mapping)),
                size: *size,
            },
            Type::Optional { inner } => Type::Optional {
                inner: Box::new(inner.substitute(mapping)),
            },
            Type::Tuple(items) => Type::Tuple(
                items
                    .iter()
                    .map(|inner| inner.substitute(mapping))
                    .collect(),
            ),
            Type::Function {
                params,
                return_type,
            } => Type::Function {
                params: params
                    .iter()
                    .map(|inner| inner.substitute(mapping))
                    .collect(),
                return_type: Box::new(return_type.substitute(mapping)),
            },
            Type::Primitive(_) | Type::Unit | Type::Never | Type::Unknown => self.clone(),
        }
    }

    pub fn strip_refs(&self) -> &Type {
        match self {
            Type::Reference { inner, .. } | Type::Pointer { inner, .. } => inner.strip_refs(),
            _ => self,
        }
    }

    pub fn canonical_key(&self) -> String {
        match self {
            Type::Pointer {
                is_mutable,
                is_volatile,
                inner,
            } => {
                if *is_mutable {
                    if *is_volatile {
                        format!("*mut volatile {}", inner.canonical_key())
                    } else {
                        format!("*mut {}", inner.canonical_key())
                    }
                } else if *is_volatile {
                    format!("*const volatile {}", inner.canonical_key())
                } else {
                    format!("*{}", inner.canonical_key())
                }
            }
            Type::Reference { is_mutable, inner } => {
                let mutability = if *is_mutable { "mut " } else { "" };
                format!("&{mutability}{}", inner.canonical_key())
            }
            Type::Unit => "unit".to_string(),
            Type::Never => "never".to_string(),
            Type::Primitive(p) => format!("{:?}", p).to_lowercase(),
            Type::Named { path, generics } => {
                if generics.is_empty() {
                    path.join("::")
                } else {
                    let args = generics
                        .iter()
                        .map(|inner| inner.canonical_key())
                        .collect::<Vec<_>>()
                        .join(",");
                    format!("{}<{}>", path.join("::"), args)
                }
            }
            Type::Array { element, size } => {
                format!("Array<{}, {}>", element.canonical_key(), size)
            }
            Type::Slice { element } => format!("Slice<{}>", element.canonical_key()),
            Type::Task(inner) => format!("Task<{}>", inner.canonical_key()),
            Type::Optional { inner } => format!("optional<{}>", inner.canonical_key()),
            Type::Tuple(items) => {
                let args = items
                    .iter()
                    .map(|inner| inner.canonical_key())
                    .collect::<Vec<_>>()
                    .join(",");
                format!("({})", args)
            }
            Type::Function {
                params,
                return_type,
            } => {
                let args = params
                    .iter()
                    .map(|inner| inner.canonical_key())
                    .collect::<Vec<_>>()
                    .join(",");
                format!("fn({args}) -> {}", return_type.canonical_key())
            }
            Type::Unknown => "unknown".to_string(),
        }
    }

}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Type::Unit => write!(f, "void"),
            Type::Never => write!(f, "!"),
            Type::Primitive(p) => write!(f, "{}", format!("{:?}", p).to_lowercase()),
            Type::Named { path, generics } => {
                let name = path.join("::");
                if generics.is_empty() {
                    write!(f, "{}", name)
                } else {
                    let args: Vec<String> = generics.iter().map(|g| g.to_string()).collect();
                    write!(f, "{}<{}>", name, args.join(", "))
                }
            }
            Type::Reference { is_mutable, inner } => {
                if *is_mutable {
                    write!(f, "&mut {}", inner)
                } else {
                    write!(f, "&{}", inner)
                }
            }
            Type::Pointer {
                is_mutable,
                is_volatile,
                inner,
            } => {
                if matches!(inner.as_ref(), Type::Unit) {
                    write!(f, "void*")
                } else if *is_mutable {
                    if *is_volatile {
                        write!(f, "volatile {}*", inner)
                    } else {
                        write!(f, "{}*", inner)
                    }
                } else if *is_volatile {
                    write!(f, "const volatile {}*", inner)
                } else {
                    write!(f, "const {}*", inner)
                }
            }
            Type::Slice { element } => write!(f, "Slice<{}>", element),
            Type::Task(inner) => write!(f, "Task<{}>", inner),
            Type::Array { element, size } => write!(f, "Array<{}, {}>", element, size),
            Type::Optional { inner } => write!(f, "Optional<{}>", inner),
            Type::Tuple(items) => {
                let args: Vec<String> = items.iter().map(|t| t.to_string()).collect();
                write!(f, "[{}]", args.join(", "))
            }
            Type::Function {
                params,
                return_type,
            } => {
                let args: Vec<String> = params.iter().map(|p| p.to_string()).collect();
                write!(f, "{}({})", return_type, args.join(", "))
            }
            Type::Unknown => write!(f, "unknown"),
        }
    }
}

pub fn parse_canonical_function_signature(text: &str) -> Result<(Vec<Type>, Type), String> {
    let mut parser = TypeParser::new(text);
    let ty = parser.parse_type()?;
    parser.skip_ws();
    if !parser.is_eof() {
        return Err(format!(
            "unexpected trailing input in signature: '{}'",
            text
        ));
    }
    match ty {
        Type::Function {
            params,
            return_type,
        } => Ok((params, *return_type)),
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
        Self {
            text,
            bytes: text.as_bytes(),
            pos: 0,
        }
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
            Err(format!(
                "expected '{}' in type '{}'",
                byte as char, self.text
            ))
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
            return Ok(Type::Pointer {
                is_mutable,
                is_volatile,
                inner: Box::new(inner),
            });
        }
        if self.consume_byte(b'&') {
            let is_mutable = self.consume_str("mut ");
            if !is_mutable && self.consume_str("str") {
                return Ok(Type::Slice {
                    element: Box::new(Type::Primitive(ast::PrimitiveType::U8)),
                });
            }
            let inner = self.parse_type()?;
            if !is_mutable && matches!(&inner, Type::Slice { .. }) {
                return Ok(inner);
            }
            return Ok(Type::Reference {
                is_mutable,
                inner: Box::new(inner),
            });
        }
        if self.consume_byte(b'[') {
            let element = self.parse_type()?;
            self.skip_ws();
            self.expect_byte(b']')?;
            return Ok(Type::Slice {
                element: Box::new(element),
            });
        }
        if self.consume_str("unit") {
            return Ok(Type::Unit);
        }
        if self.consume_str("unknown") {
            return Ok(Type::Unknown);
        }
        if self.consume_str("optional<") {
            let inner = self.parse_type()?;
            self.expect_byte(b'>')?;
            return Ok(Type::Optional {
                inner: Box::new(inner),
            });
        }
        if self.consume_str("fn(") {
            let params = self.parse_type_list(b')')?;
            self.skip_ws();
            self.expect_str("->")?;
            let return_type = self.parse_type()?;
            return Ok(Type::Function {
                params,
                return_type: Box::new(return_type),
            });
        }
        if self.consume_str("Array<") {
            let element = self.parse_type()?;
            self.skip_ws();
            self.expect_byte(b',')?;
            let size = self.parse_usize()?;
            self.skip_ws();
            self.expect_byte(b'>')?;
            return Ok(Type::Array {
                element: Box::new(element),
                size,
            });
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
            return Ok(Type::Slice {
                element: Box::new(generics.into_iter().next().unwrap()),
            });
        }
        if path.len() == 1 && path[0] == "Task" && generics.len() == 1 {
            return Ok(Type::Task(Box::new(generics.into_iter().next().unwrap())));
        }

        if generics.is_empty()
            && path.len() == 1
            && let Some(primitive) = parse_primitive_name(&path[0])
        {
            return Ok(Type::Primitive(primitive));
        }

        Ok(Type::Named { path, generics })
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
    matches!(
        ty,
        Type::Primitive(
            ast::PrimitiveType::I8
                | ast::PrimitiveType::I16
                | ast::PrimitiveType::I32
                | ast::PrimitiveType::I64
                | ast::PrimitiveType::I128
                | ast::PrimitiveType::U8
                | ast::PrimitiveType::U16
                | ast::PrimitiveType::U32
                | ast::PrimitiveType::U64
                | ast::PrimitiveType::U128
                | ast::PrimitiveType::F32
                | ast::PrimitiveType::F64
                | ast::PrimitiveType::F80
                | ast::PrimitiveType::C32
                | ast::PrimitiveType::C64
                | ast::PrimitiveType::C80
                | ast::PrimitiveType::Char
        )
    )
}

pub fn is_integer(ty: &Type) -> bool {
    matches!(
        ty,
        Type::Primitive(
            ast::PrimitiveType::I8
                | ast::PrimitiveType::I16
                | ast::PrimitiveType::I32
                | ast::PrimitiveType::I64
                | ast::PrimitiveType::I128
                | ast::PrimitiveType::U8
                | ast::PrimitiveType::U16
                | ast::PrimitiveType::U32
                | ast::PrimitiveType::U64
                | ast::PrimitiveType::U128
                | ast::PrimitiveType::Char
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
    if min_value < 0 {
        if min_value >= i8::MIN as i128 && max_value <= i8::MAX as i128 {
            ast::PrimitiveType::I8
        } else if min_value >= i16::MIN as i128 && max_value <= i16::MAX as i128 {
            ast::PrimitiveType::I16
        } else if min_value >= i32::MIN as i128 && max_value <= i32::MAX as i128 {
            ast::PrimitiveType::I32
        } else if min_value >= i64::MIN as i128 && max_value <= i64::MAX as i128 {
            ast::PrimitiveType::I64
        } else {
            ast::PrimitiveType::I128
        }
    } else if max_value <= u8::MAX as i128 {
        ast::PrimitiveType::U8
    } else if max_value <= u16::MAX as i128 {
        ast::PrimitiveType::U16
    } else if max_value <= u32::MAX as i128 {
        ast::PrimitiveType::U32
    } else if max_value <= u64::MAX as i128 {
        ast::PrimitiveType::U64
    } else {
        ast::PrimitiveType::U128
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

fn tuple_layout(ctx: &TypeContext, items: &[Type]) -> TypeLayout {
    let mut offset = 0usize;
    let mut max_align = 1usize;

    for item in items {
        let layout = ctx.layout_of(item);
        let Some(align) = layout.align else {
            return TypeLayout {
                size: None,
                align: None,
            };
        };
        let Some(size) = layout.size else {
            return TypeLayout {
                size: None,
                align: Some(align),
            };
        };
        max_align = max_align.max(align);
        offset = align_to(offset, align);
        offset = offset.saturating_add(size);
    }

    let total = align_to(offset, max_align);
    TypeLayout::known(total, max_align)
}

#[cfg(test)]
mod reference_layout_tests {
    use super::*;

    #[test]
    fn carrier_layouts_follow_target_pointer_size() {
        let reference = Type::Reference {
            is_mutable: true, inner: Box::new(Type::Primitive(ast::PrimitiveType::I64)),
        };
        let callback = Type::Function {
            params: vec![reference.clone()], return_type: Box::new(Type::Unit),
        };
        let plain = Type::Function { params: Vec::new(), return_type: Box::new(Type::Unit) };
        let pointer = Type::Pointer {
            is_mutable: true, is_volatile: false, inner: Box::new(callback.clone()),
        };
        for size in [4, 8] {
            let context = TypeContext::new(size);
            assert_eq!(context.layout_of(&reference), TypeLayout::known(2 * size, size));
            assert_eq!(context.layout_of(&callback), TypeLayout::known(2 * size, size));
            assert_eq!(context.layout_of(&plain), TypeLayout::known(size, size));
            assert_eq!(context.layout_of(&pointer), TypeLayout::known(size, size));
            let record = struct_layout(&context,
                &[Type::Primitive(ast::PrimitiveType::U8), reference.clone(), callback.clone(), pointer.clone()],
                &StructAttributes::default());
            assert_eq!(record, TypeLayout::known(6 * size, size));
        }
    }
}

fn align_to(value: usize, align: usize) -> usize {
    if align == 0 {
        return value;
    }
    let rem = value % align;
    if rem == 0 {
        value
    } else {
        value + (align - rem)
    }
}
