//! The declarations and names of one file, from its syntax alone.
//!
//! Locals are bound here. A name that needs another file or a type is left as
//! a [`Role`] for `resolve` to bind with the checker's facts.

use agc::lexer::Span;
use agc::parser::ast::{self, ExpressionKind, ItemKind, PatternKind, StatementKind, TypeKind};
use agc::sync_sugar::locked_name;
use rustc_hash::FxHashMap;

use crate::text::{Bytes, Text};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DeclKind {
    Function,
    Method,
    Struct,
    Enum,
    Trait,
    TypeAlias,
    Macro,
    Global,
    Constant,
    Field,
    Variant,
    TypeParameter,
    Parameter,
    Local,
}

impl DeclKind {
    pub fn is_type(self) -> bool {
        matches!(self, Self::Struct | Self::Enum | Self::Trait | Self::TypeAlias)
    }

    pub fn is_callable(self) -> bool {
        matches!(self, Self::Function | Self::Method | Self::Macro)
    }
}

#[derive(Debug, Clone)]
pub struct Decl {
    pub name: String,
    pub kind: DeclKind,
    pub name_span: Bytes,
    /// The whole declaration, including its body.
    pub span: Bytes,
    /// The type or trait this is a member of.
    pub container: Option<String>,
    /// The trait of the impl block that holds this method.
    pub trait_name: Option<String>,
    /// The declaration as written, without its body, on one line.
    pub signature: String,
    pub doc: Option<String>,
    /// The written type of a variable, field or parameter.
    pub type_text: Option<String>,
    /// The initializer that gives an unannotated local its type.
    pub initializer: Option<Bytes>,
    /// Parameters as written, without the receiver.
    pub parameters: Vec<String>,
    pub parameter_names: Vec<String>,
    /// Called on a value rather than on the type.
    pub has_receiver: bool,
    pub is_private: bool,
    /// A `const`, which nothing can assign.
    pub is_constant: bool,
    /// Generated wrapper (such as `try_<name>` for a `#[kernel]`) that shares
    /// its source span with another declaration.
    pub is_synthetic: bool,
    /// Where a local, parameter or type parameter can be named.
    pub scope: Option<Bytes>,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Role {
    /// The name of a declaration of this file.
    Declaration(usize),
    /// A use of a local, parameter or type parameter of this file.
    Local(usize),
    /// A free name in an expression. `call` is the call it is the callee of.
    Value {
        call: Option<Bytes>,
    },
    Type,
    Macro,
    /// `receiver.name`. `call` is the whole method call.
    Member {
        receiver: Bytes,
        call: Option<Bytes>,
    },
    /// `Type.name` or `Type::name`.
    /// `arguments` are those written after the type.
    StaticMember {
        owner: String,
        arguments: Vec<Bytes>,
        call: Option<Bytes>,
    },
    /// `.name = value` in the literal at `literal`.
    LiteralField {
        literal: Bytes,
        owner: Option<String>,
    },
    /// A variant named without its enum, matched against `scrutinee`.
    Variant {
        scrutinee: Bytes,
    },
    /// Segment of the import with this index.
    Module(usize),
    /// A name the import with this index selects. `alias` is its local name.
    Imported {
        import: usize,
    },
}

#[derive(Debug, Clone)]
pub struct Name {
    pub span: Bytes,
    pub role: Role,
}

#[derive(Debug, Clone)]
pub struct Import {
    pub path: Vec<String>,
    pub path_span: Bytes,
    pub span: Bytes,
    /// Each selected name and its local alias.
    pub selection: Option<Vec<(String, String)>>,
}

/// A call's arguments, for parameter hints.
#[derive(Debug, Clone)]
pub struct Call {
    pub span: Bytes,
    pub callee: Bytes,
    pub arguments: Vec<Bytes>,
}

/// An impl block.
#[derive(Debug, Clone)]
pub struct Implementation {
    pub trait_name: Option<String>,
    pub type_name: String,
    pub type_span: Bytes,
    /// The type arguments written after the trait.
    pub trait_arguments: Vec<Bytes>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NodeKind {
    Item,
    Statement,
    Expression,
    /// An expression that its statement may run more than once or not at all:
    /// a loop head, an operand after `&&`, or a branch.
    Conditional,
}

#[derive(Debug, Clone, Default)]
pub struct FileIndex {
    pub decls: Vec<Decl>,
    /// Sorted by position.
    pub names: Vec<Name>,
    pub imports: Vec<Import>,
    pub calls: Vec<Call>,
    pub implementations: Vec<Implementation>,
    pub nodes: Vec<(Bytes, NodeKind)>,
}

impl FileIndex {
    pub fn build(text: &Text) -> Self {
        let program = agc::parser::parse_recovering(&text.content, 0);
        let mut walker = Walker {
            text,
            comments: program.comments.iter().filter(|comment| comment.kind.is_doc()).collect(),
            index: Self::default(),
            scopes: Vec::new(),
        };
        walker.items(&program.items);
        let mut index = walker.index;
        // Desugared syntax repeats source names.
        index.names.sort_by_key(|name| (name.span, matches!(name.role, Role::Value { .. })));
        index.names.dedup_by_key(|name| name.span);
        index
    }

    /// The name that contains or ends at `offset`.
    pub fn name_at(&self, offset: usize) -> Option<&Name> {
        let after = self.names.partition_point(|name| name.span.0 <= offset);
        self.names[..after].last().filter(|name| offset <= name.span.1)
    }

    /// Locals, parameters and type parameters that can be named at `offset`,
    /// innermost first.
    pub fn locals_at(&self, offset: usize) -> impl Iterator<Item = (usize, &Decl)> {
        let mut locals: Vec<(usize, &Decl)> = self
            .decls
            .iter()
            .enumerate()
            .filter(|(_, decl)| {
                decl.scope.is_some_and(|(start, end)| start <= offset && offset <= end)
            })
            .collect();
        locals.sort_by_key(|(_, decl)| std::cmp::Reverse(decl.name_span.0));
        locals.into_iter()
    }

    /// The declarations that are not local to a scope or compiler-synthesized.
    pub fn outer(&self) -> impl Iterator<Item = &Decl> {
        self.decls.iter().filter(|decl| decl.scope.is_none() && !decl.is_synthetic)
    }

    /// `outer`, in the order of their names in the source.
    pub fn outer_in_order(&self) -> Vec<&Decl> {
        let mut decls: Vec<&Decl> = self.outer().collect();
        decls.sort_by_key(|decl| decl.name_span);
        decls
    }

    pub fn top_level(&self) -> impl Iterator<Item = (usize, &Decl)> {
        self.decls
            .iter()
            .enumerate()
            .filter(|(_, decl)| decl.container.is_none() && decl.scope.is_none())
    }
}

/// `Vec` of `Vec<T>`, `&Vec<T>` or `Vec<T>*`; `Slice` for arrays and tuples,
/// whose methods are those of their slice view.
fn container_name(ty: &ast::Type) -> String {
    match ty.kind.as_ref() {
        TypeKind::Named(named) => {
            named.path.last().map(|name| name.name.clone()).unwrap_or_default()
        }
        TypeKind::Generic(generic) => generic.name.name.clone(),
        TypeKind::Reference(reference) => container_name(&reference.inner),
        TypeKind::Pointer(pointer) => container_name(&pointer.inner),
        TypeKind::Slice(_) | TypeKind::Array(_) | TypeKind::Tuple(_) => "Slice".to_string(),
        TypeKind::Optional(_) => "Optional".to_string(),
        TypeKind::Primitive(primitive) => format!("{primitive:?}").to_lowercase(),
        TypeKind::Function(_) | TypeKind::Value(_) => String::new(),
    }
}

fn bytes(span: Span) -> Bytes {
    (span.start, span.end)
}

fn named_generic_args<'a>(ty: &'a ast::Type, name: &str, arity: usize) -> Option<&'a [ast::Type]> {
    match ty.kind.as_ref() {
        TypeKind::Named(named) => {
            if named.path.last().is_some_and(|seg| seg.name == name) {
                named.generics.as_deref().filter(|args| args.len() == arity)
            } else {
                None
            }
        }
        TypeKind::Generic(generic) if generic.name.name == name && generic.args.len() == arity => {
            Some(&generic.args)
        }
        _ => None,
    }
}

struct Walker<'a> {
    text: &'a Text,
    comments: Vec<&'a ast::CommentItem>,
    index: FileIndex,
    /// Locals in scope: name to declaration, innermost scope last.
    scopes: Vec<(FxHashMap<String, usize>, usize)>,
}

impl Walker<'_> {
    /// `span` of the source on one line, up to the body.
    fn signature(&self, start: usize, end: usize) -> String {
        self.text
            .slice((start, end))
            .trim_end_matches([';', '{', ' ', '\n', '\r', '\t'])
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" ")
    }

    /// The source of a node, on one line.
    fn written(&self, span: Span) -> String {
        self.signature(span.start, span.end)
    }

    /// The doc comment that ends on the line before `start`, or before the
    /// attributes above it.
    fn doc(&self, start: usize) -> Option<String> {
        let mut lines = Vec::new();
        let mut boundary = start;
        for comment in self.comments.iter().rev().filter(|comment| comment.span.end <= start) {
            let between = self.text.slice((comment.span.end, boundary));
            let only_attributes = between.trim().is_empty()
                || (between.trim_start().starts_with("#[") && !between.contains([';', '}']));
            if !only_attributes || between.contains("\n\n") {
                break;
            }
            lines.push(clean_doc(&comment.text));
            boundary = comment.span.start;
        }
        lines.reverse();
        (!lines.is_empty()).then(|| lines.join("\n"))
    }

    fn decl(
        &mut self,
        name: &ast::Identifier,
        kind: DeclKind,
        span: Bytes,
        signature: String,
    ) -> usize {
        let decl = self.index.decls.len();
        self.index.decls.push(Decl {
            name: name.name.clone(),
            kind,
            name_span: bytes(name.span),
            span,
            container: None,
            trait_name: None,
            signature,
            doc: None,
            type_text: None,
            initializer: None,
            parameters: Vec::new(),
            parameter_names: Vec::new(),
            has_receiver: false,
            is_private: false,
            is_constant: kind == DeclKind::Constant,
            is_synthetic: false,
            scope: None,
        });
        self.name(name.span, &name.name, Role::Declaration(decl));
        decl
    }

    /// Records a name the source spells. Desugaring makes nodes that do not.
    fn name(&mut self, span: Span, text: &str, role: Role) {
        // `lock x { }` calls a method named like the keyword.
        let is_keyword = text == "lock" && agc::sync_sugar::is_synthesized(span);
        if self.text.slice(bytes(span)) == text && !text.is_empty() && !is_keyword {
            self.index.names.push(Name { span: bytes(span), role });
        }
    }

    fn enter(&mut self, end: usize) {
        // An unfinished scope is still open where the next token would go.
        let end = if self.text.slice((0, end)).ends_with('}') {
            end
        } else {
            let rest = self.text.slice((end, self.text.content.len()));
            end + rest.len() - rest.trim_start().len()
        };
        self.scopes.push((FxHashMap::default(), end));
    }

    fn leave(&mut self) {
        self.scopes.pop();
    }

    /// Declares a local visible from `from` to the end of the current scope.
    fn local(
        &mut self,
        name: &ast::Identifier,
        kind: DeclKind,
        from: usize,
        ty: Option<&ast::Type>,
    ) -> usize {
        let type_text = ty.map(|ty| self.written(ty.span));
        let signature = match (&type_text, kind) {
            (_, DeclKind::TypeParameter) => name.name.clone(),
            (Some(ty), _) => format!("{ty} {}", name.name),
            (None, _) => format!("let {}", name.name),
        };
        let decl = self.decl(name, kind, bytes(name.span), signature);
        let end = self.scopes.last().map_or(from, |(_, end)| *end);
        self.index.decls[decl].scope = Some((from, end));
        self.index.decls[decl].type_text = type_text;
        self.bind(&name.name, decl);
        decl
    }

    /// Makes `name` mean `decl` until the current scope ends.
    fn bind(&mut self, name: &str, decl: usize) {
        if let Some((scope, _)) = self.scopes.last_mut() {
            scope.insert(name.to_string(), decl);
        }
    }

    fn lookup(&self, name: &str) -> Option<usize> {
        self.scopes.iter().rev().find_map(|(scope, _)| scope.get(name).copied())
    }

    fn items(&mut self, items: &[ast::Item]) {
        for item in items {
            self.item(item);
        }
    }

    fn item(&mut self, item: &ast::Item) {
        self.index.nodes.push((bytes(item.span), NodeKind::Item));
        let start = item
            .attributes
            .last()
            .map_or(item.span.start, |attribute| attribute.span.end)
            .max(item.span.start);
        let start = start
            + self
                .text
                .slice((start, item.span.end))
                .find(|character: char| character.is_alphanumeric() || character == '_')
                .unwrap_or(0);
        let end = item.span.end;
        let span = (start, end);
        let first_decl = self.index.decls.len();
        match &item.kind {
            ItemKind::Function(function) => {
                let signature = self.signature(start, function.body.span.start.max(start));
                let decl = self.decl(&function.name, DeclKind::Function, span, signature);
                self.function(
                    decl,
                    end,
                    function.generics.as_ref(),
                    &function.parameters,
                    function.return_type.as_ref(),
                    Some(&function.body),
                );
                if agc::attributes::kernel_attribute(&item.attributes).is_some() {
                    self.index_kernel(decl, function, span);
                }
            }
            ItemKind::Macro(definition) => {
                let signature = self.signature(start, definition.body.span.start.max(start));
                let decl = self.decl(&definition.name, DeclKind::Macro, span, signature);
                self.function(
                    decl,
                    end,
                    definition.generics.as_ref(),
                    &definition.parameters,
                    definition.return_type.as_ref(),
                    Some(&definition.body),
                );
            }
            ItemKind::GlobalVariable(variable) => {
                let kind = if variable.is_mutable { DeclKind::Global } else { DeclKind::Constant };
                let decl = self.decl(&variable.name, kind, span, self.signature(start, end));
                self.index.decls[decl].type_text = Some(self.written(variable.var_type.span));
                self.ty(&variable.var_type);
                if let Some(value) = &variable.initializer {
                    self.expression(value);
                }
            }
            ItemKind::Struct(definition) => {
                self.decl(&definition.name, DeclKind::Struct, span, self.signature(start, end));
                self.enter(end);
                self.generics(definition.generics.as_ref());
                for field in &definition.fields {
                    self.field(field, &definition.name.name);
                }
                self.leave();
            }
            ItemKind::Enum(definition) => {
                self.decl(&definition.name, DeclKind::Enum, span, self.signature(start, end));
                self.enter(end);
                self.generics(definition.generics.as_ref());
                for variant in &definition.variants {
                    let signature = self.written(variant.span);
                    let decl =
                        self.decl(&variant.name, DeclKind::Variant, bytes(variant.span), signature);
                    self.index.decls[decl].container = Some(definition.name.name.clone());
                    self.index.decls[decl].doc = self.doc(variant.span.start);
                    match &variant.data {
                        ast::EnumVariantData::Unit => {}
                        ast::EnumVariantData::Tuple(types) => {
                            self.index.decls[decl].parameters =
                                types.iter().map(|ty| self.written(ty.span)).collect();
                            types.iter().for_each(|ty| self.ty(ty));
                        }
                        ast::EnumVariantData::Struct(fields) => {
                            fields.iter().for_each(|field| self.field(field, &variant.name.name));
                        }
                    }
                }
                self.leave();
            }
            ItemKind::Trait(definition) => self.trait_item(definition, span),
            ItemKind::Impl(implementation) => self.implementation(implementation, end),
            ItemKind::Import(import) => self.import(import, span),
            ItemKind::ExternFunction(function) => {
                self.extern_function(function, span);
            }
            ItemKind::ExternVariable(variable) => self.extern_variable(variable, span),
            ItemKind::ExternBlock(block) => {
                for function in &block.functions {
                    let parameters = &function.signature.parameters;
                    let from = function
                        .signature
                        .return_type
                        .as_ref()
                        .map_or(function.name.span.start, |ty| ty.span.start);
                    let to = parameters
                        .last()
                        .map_or(function.name.span.end, |parameter| parameter.span.end);
                    let to =
                        self.text.slice((to, end)).find(')').map_or(to, |close| to + close + 1);
                    self.extern_function(function, (from, to));
                }
                for variable in &block.variables {
                    let span = (variable.var_type.span.start, variable.name.span.end);
                    self.extern_variable(variable, span);
                }
            }
            ItemKind::TypeAlias(alias) => {
                self.decl(&alias.name, DeclKind::TypeAlias, span, self.signature(start, end));
                self.ty(&alias.type_def);
            }
            ItemKind::CfgIf(block) => {
                self.items(&block.then_items);
                self.items(&block.else_items);
            }
        }
        if first_decl < self.index.decls.len()
            && self.index.decls[first_decl].container.is_none()
            && !matches!(
                item.kind,
                ItemKind::CfgIf(_) | ItemKind::Impl(_) | ItemKind::ExternBlock(_)
            )
        {
            let doc = self.doc(item.span.start);
            let is_private = item.visibility == ast::Visibility::Private;
            for index in first_decl..self.index.decls.len() {
                let decl = &mut self.index.decls[index];
                if decl.container.is_none() && (index == first_decl || decl.is_synthetic) {
                    decl.doc = doc.clone();
                    decl.is_private = is_private;
                }
            }
        }
    }

    /// Rewrites a `#[kernel]` declaration's exposed signature/parameters to its
    /// host launch form and synthesizes the companion `try_<name>` declaration.
    fn index_kernel(&mut self, decl: usize, function: &ast::FunctionItem, span: Bytes) {
        let Some(first) = function.parameters.first() else {
            return;
        };
        let Some(rank_args) = named_generic_args(&first.param_type, "Kernel", 1) else {
            return;
        };
        let rank_text = self.written(rank_args[0].span);
        let generics_text = if function.generics.is_some() {
            let after_name = function.name.span.end;
            let header_end = function.body.span.start.max(after_name);
            let slice = self.text.slice((after_name, header_end));
            slice.find('(').map(|open| slice[..open].trim().to_string()).unwrap_or_default()
        } else {
            String::new()
        };

        let mut host_params = Vec::with_capacity(function.parameters.len());
        let mut host_param_names = Vec::with_capacity(function.parameters.len());
        host_params.push("&Device dev".to_string());
        host_param_names.push("dev".to_string());
        for parameter in function.parameters.iter().skip(1) {
            let param_text =
                if let Some(args) = named_generic_args(&parameter.param_type, "Input", 2) {
                    format!(
                        "&Tensor<{}, {}> {}",
                        self.written(args[0].span),
                        self.written(args[1].span),
                        parameter.name.name
                    )
                } else if let Some(args) = named_generic_args(&parameter.param_type, "Output", 2)
                    .or_else(|| named_generic_args(&parameter.param_type, "Accum", 2))
                {
                    format!(
                        "&mut Tensor<{}, {}> {}",
                        self.written(args[0].span),
                        self.written(args[1].span),
                        parameter.name.name
                    )
                } else {
                    format!("{} {}", self.written(parameter.param_type.span), parameter.name.name)
                };
            host_params.push(param_text);
            host_param_names.push(parameter.name.name.clone());
        }

        let returns_elem = function.return_type.as_ref().filter(|ret| {
            !matches!(ret.kind.as_ref(), TypeKind::Primitive(ast::PrimitiveType::Void))
        });
        let (loud_ret, try_ret) = match returns_elem {
            Some(elem) => {
                let tensor = format!("Tensor<{}, {rank_text}>", self.written(elem.span));
                (tensor.clone(), format!("Result<{tensor}, KernelError>"))
            }
            None => ("void".to_string(), "Result<i64, KernelError>".to_string()),
        };

        let name = &function.name.name;
        let param_list = host_params.join(", ");
        let loud_sig = format!("#[kernel] {loud_ret} {name}{generics_text}({param_list})");
        let try_name = format!("try_{name}");
        let try_sig = format!("{try_ret} {try_name}{generics_text}({param_list})");

        let record = &mut self.index.decls[decl];
        record.signature = loud_sig;
        record.parameters = host_params.clone();
        record.parameter_names = host_param_names.clone();

        self.index.decls.push(Decl {
            name: try_name,
            kind: DeclKind::Function,
            name_span: bytes(function.name.span),
            span,
            container: None,
            trait_name: None,
            signature: try_sig,
            doc: None,
            type_text: None,
            initializer: None,
            parameters: host_params,
            parameter_names: host_param_names,
            has_receiver: false,
            is_private: false,
            is_constant: false,
            is_synthetic: true,
            scope: None,
        });
    }

    fn field(&mut self, field: &ast::Field, container: &str) {
        let type_text = self.written(field.field_type.span);
        let signature = format!("{type_text} {}", field.name.name);
        let decl = self.decl(&field.name, DeclKind::Field, bytes(field.span), signature);
        let doc = self.doc(field.span.start);
        let record = &mut self.index.decls[decl];
        record.container = Some(container.to_string());
        record.type_text = Some(type_text);
        record.is_private = field.visibility == ast::Visibility::Private;
        record.doc = doc;
        self.ty(&field.field_type);
    }

    fn trait_item(&mut self, definition: &ast::TraitItem, span: Bytes) {
        let end = self.text.slice(span).find('{').map_or(span.1, |open| span.0 + open);
        self.decl(&definition.name, DeclKind::Trait, span, self.signature(span.0, end));
        self.enter(span.1);
        self.generics(definition.generics.as_ref());
        for bound in &definition.super_traits {
            self.trait_ref(&bound.trait_ref);
        }
        for member in &definition.items {
            match member {
                ast::TraitItemKind::Function(function) => {
                    let to = function
                        .default_body
                        .as_ref()
                        .map_or(function.span.end, |body| body.span.start);
                    let signature = self.signature(function.span.start, to);
                    let decl = self.decl(
                        &function.name,
                        DeclKind::Method,
                        bytes(function.span),
                        signature,
                    );
                    self.member(decl, &definition.name.name, None, function.span.start);
                    self.function(
                        decl,
                        function.span.end,
                        function.generics.as_ref(),
                        &function.parameters,
                        function.return_type.as_ref(),
                        function.default_body.as_ref(),
                    );
                }
                ast::TraitItemKind::AssociatedType(associated) => {
                    let container = &definition.name.name;
                    self.associated_type(&associated.name, associated.span, container, None);
                }
                ast::TraitItemKind::AssociatedFunctionValue(_) => {}
            }
        }
        self.leave();
    }

    fn member(&mut self, decl: usize, container: &str, trait_name: Option<&str>, start: usize) {
        let doc = self.doc(start);
        let record = &mut self.index.decls[decl];
        record.container = Some(container.to_string());
        record.trait_name = trait_name.map(str::to_string);
        record.doc = doc;
    }

    /// An associated type, which the members after it can name.
    fn associated_type(
        &mut self,
        name: &ast::Identifier,
        span: Span,
        container: &str,
        trait_name: Option<&str>,
    ) {
        let decl = self.decl(name, DeclKind::TypeAlias, bytes(span), self.written(span));
        self.member(decl, container, trait_name, span.start);
        self.bind(&name.name, decl);
    }

    fn implementation(&mut self, implementation: &ast::ImplItem, end: usize) {
        let container = container_name(&implementation.self_type);
        let trait_name = implementation
            .trait_ref
            .as_ref()
            .and_then(|trait_ref| trait_ref.path.last())
            .map(|name| name.name.clone());
        self.index.implementations.push(Implementation {
            trait_name: trait_name.clone(),
            type_name: container.clone(),
            type_span: bytes(implementation.self_type.span),
            trait_arguments: implementation
                .trait_ref
                .iter()
                .flat_map(|trait_ref| trait_ref.generics.iter().flatten())
                .map(|argument| bytes(argument.span))
                .collect(),
        });
        self.enter(end);
        self.generics(implementation.generics.as_ref());
        self.implicit_parameters(&implementation.self_type, &implementation.implicit_type_params);
        if let Some(trait_ref) = &implementation.trait_ref {
            self.trait_ref(trait_ref);
        }
        self.ty(&implementation.self_type);
        for member in &implementation.items {
            match member {
                ast::ImplItemKind::Function(function) => {
                    let start = function
                        .attributes
                        .last()
                        .map_or(function.span.start, |attribute| attribute.span.end)
                        .max(function.span.start);
                    let signature = self
                        .signature(start, function.body.span.start.max(start))
                        .trim_start_matches([']', ' '])
                        .to_string();
                    let decl = self.decl(
                        &function.name,
                        DeclKind::Method,
                        bytes(function.span),
                        signature,
                    );
                    self.member(decl, &container, trait_name.as_deref(), function.span.start);
                    self.index.decls[decl].is_private =
                        function.visibility == ast::Visibility::Private;
                    self.function(
                        decl,
                        function.span.end,
                        function.generics.as_ref(),
                        &function.parameters,
                        function.return_type.as_ref(),
                        Some(&function.body),
                    );
                }
                ast::ImplItemKind::AssociatedType(associated) => {
                    let of_trait = trait_name.as_deref();
                    self.associated_type(&associated.name, associated.span, &container, of_trait);
                    self.ty(&associated.type_def);
                }
                ast::ImplItemKind::Cast(cast) => {
                    self.enter(cast.span.end);
                    self.ty(&cast.target_type);
                    self.parameters(&cast.parameters);
                    self.block(&cast.body);
                    self.leave();
                }
            }
        }
        self.leave();
    }

    /// `T` of `impl Vec<T>`, which has no generics list, is declared by its
    /// first use.
    fn implicit_parameters(&mut self, ty: &ast::Type, names: &[String]) {
        let arguments = match ty.kind.as_ref() {
            TypeKind::Named(named) => named.generics.as_deref().unwrap_or_default(),
            TypeKind::Generic(generic) => &generic.args,
            TypeKind::Reference(reference) => {
                return self.implicit_parameters(&reference.inner, names);
            }
            TypeKind::Pointer(pointer) => return self.implicit_parameters(&pointer.inner, names),
            _ => return,
        };
        for argument in arguments {
            if let TypeKind::Named(named) = argument.kind.as_ref()
                && let [name] = named.path.as_slice()
                && names.contains(&name.name)
                && self.lookup(&name.name).is_none()
            {
                self.local(name, DeclKind::TypeParameter, name.span.start, None);
            } else {
                self.implicit_parameters(argument, names);
            }
        }
    }

    fn import(&mut self, import: &ast::ImportItem, span: Bytes) {
        let index = self.index.imports.len();
        for segment in &import.path {
            self.name(segment.span, &segment.name, Role::Module(index));
        }
        for selected in import.selection.iter().flatten() {
            self.name(selected.name.span, &selected.name.name, Role::Imported { import: index });
            if selected.local_name.span != selected.name.span {
                let role = Role::Imported { import: index };
                self.name(selected.local_name.span, &selected.local_name.name, role);
            }
        }
        let path_span = match (import.path.first(), import.path.last()) {
            (Some(first), Some(last)) => (first.span.start, last.span.end),
            _ => span,
        };
        self.index.imports.push(Import {
            path: import.path.iter().map(|segment| segment.name.clone()).collect(),
            path_span,
            span,
            selection: import.selection.as_ref().map(|names| {
                names
                    .iter()
                    .map(|name| (name.name.name.clone(), name.local_name.name.clone()))
                    .collect()
            }),
        });
    }

    fn extern_function(&mut self, function: &ast::ExternFunctionItem, span: Bytes) {
        let decl =
            self.decl(&function.name, DeclKind::Function, span, self.signature(span.0, span.1));
        self.function(
            decl,
            span.1,
            None,
            &function.signature.parameters,
            function.signature.return_type.as_ref(),
            None,
        );
        let doc = self.doc(span.0);
        self.index.decls[decl].doc = doc;
    }

    fn extern_variable(&mut self, variable: &ast::ExternVariableItem, span: Bytes) {
        let decl =
            self.decl(&variable.name, DeclKind::Global, span, self.signature(span.0, span.1));
        self.index.decls[decl].type_text = Some(self.written(variable.var_type.span));
        self.ty(&variable.var_type);
    }

    fn function(
        &mut self,
        decl: usize,
        end: usize,
        generics: Option<&ast::Generics>,
        parameters: &[ast::Parameter],
        return_type: Option<&ast::Type>,
        body: Option<&ast::Block>,
    ) {
        let receiver = parameters.first().is_some_and(|parameter| parameter.name.name == "self");
        let explicit = &parameters[usize::from(receiver)..];
        let written: Vec<String> =
            explicit.iter().map(|parameter| self.written(parameter.span)).collect();
        let record = &mut self.index.decls[decl];
        record.has_receiver = receiver;
        record.parameters = written;
        record.parameter_names =
            explicit.iter().map(|parameter| parameter.name.name.clone()).collect();
        self.enter(end);
        self.generics(generics);
        if let Some(ty) = return_type {
            self.ty(ty);
        }
        self.parameters(parameters);
        if let Some(body) = body {
            self.block(body);
        }
        self.leave();
    }

    fn parameters(&mut self, parameters: &[ast::Parameter]) {
        for parameter in parameters {
            self.local(
                &parameter.name,
                DeclKind::Parameter,
                parameter.span.start,
                Some(&parameter.param_type),
            );
            self.ty(&parameter.param_type);
        }
    }

    fn generics(&mut self, generics: Option<&ast::Generics>) {
        let Some(generics) = generics else { return };
        for parameter in &generics.params {
            match parameter {
                ast::GenericParam::Type(parameter) => {
                    let start = parameter.name.span.start;
                    self.local(&parameter.name, DeclKind::TypeParameter, start, None);
                }
                ast::GenericParam::Const { name, ty } => {
                    self.local(name, DeclKind::TypeParameter, name.span.start, Some(ty));
                    self.ty(ty);
                }
                ast::GenericParam::Lifetime(_) => {}
            }
        }
        for parameter in &generics.params {
            if let ast::GenericParam::Type(parameter) = parameter {
                parameter.bounds.iter().for_each(|bound| self.trait_ref(&bound.trait_ref));
                parameter.default.iter().for_each(|ty| self.ty(ty));
            }
        }
        for predicate in generics.where_clause.iter().flat_map(|clause| &clause.predicates) {
            if let ast::WherePredicate::Type { bounded_type, bounds } = predicate {
                self.ty(bounded_type);
                bounds.iter().for_each(|bound| self.trait_ref(&bound.trait_ref));
            }
        }
    }

    fn trait_ref(&mut self, trait_ref: &ast::TraitRef) {
        self.type_path(&trait_ref.path);
        trait_ref.generics.iter().flatten().for_each(|ty| self.ty(ty));
        for (_, ty) in &trait_ref.assoc_bindings {
            self.ty(ty);
        }
    }

    fn type_path(&mut self, path: &[ast::Identifier]) {
        if let Some(name) = path.last() {
            let role = match self.lookup(&name.name) {
                Some(decl) if path.len() == 1 => Role::Local(decl),
                _ => Role::Type,
            };
            self.name(name.span, &name.name, role);
        }
    }

    fn ty(&mut self, ty: &ast::Type) {
        match ty.kind.as_ref() {
            TypeKind::Named(named) => {
                self.type_path(&named.path);
                named.generics.iter().flatten().for_each(|argument| self.ty(argument));
            }
            TypeKind::Generic(generic) => {
                self.type_path(std::slice::from_ref(&generic.name));
                generic.args.iter().for_each(|argument| self.ty(argument));
            }
            TypeKind::Reference(reference) => self.ty(&reference.inner),
            TypeKind::Pointer(pointer) => self.ty(&pointer.inner),
            TypeKind::Slice(slice) => self.ty(&slice.element_type),
            TypeKind::Array(array) => self.ty(&array.element_type),
            TypeKind::Optional(inner) => self.ty(inner),
            TypeKind::Function(function) => {
                function.parameters.iter().for_each(|parameter| self.ty(parameter));
                self.ty(&function.return_type);
            }
            TypeKind::Tuple(types) => types.iter().for_each(|element| self.ty(element)),
            TypeKind::Value(value) => self.expression(value),
            TypeKind::Primitive(_) => {}
        }
    }

    fn block(&mut self, block: &ast::Block) {
        self.enter(block.span.end);
        for statement in &block.statements {
            self.statement(statement);
        }
        self.leave();
    }

    fn statement(&mut self, statement: &ast::Statement) {
        self.index.nodes.push((bytes(statement.span), NodeKind::Statement));
        match &statement.kind {
            StatementKind::Block(block) => self.block(block),
            StatementKind::Expression(expression) => self.expression(expression),
            StatementKind::Let(binding) => self.binding(binding, statement.span.end),
            StatementKind::Return(value) | StatementKind::Break(value) => {
                value.iter().for_each(|value| self.expression(value));
            }
            StatementKind::Continue => {}
            StatementKind::Defer(inner) => self.statement(inner),
        }
    }

    fn binding(&mut self, binding: &ast::LetStatement, end: usize) {
        if let Some(ty) = &binding.type_annotation {
            self.ty(ty);
        }
        if let Some(value) = &binding.initializer {
            self.expression(value);
        }
        let from = binding.initializer.as_ref().map_or(end, |value| value.span.end);
        if let PatternKind::Identifier(name) = &binding.pattern.kind {
            // The locals of a lock block. `lock a as b` declares `b`.
            if let Some(locked) = locked_name(&name.name) {
                if self.text.slice(bytes(name.span)) == locked {
                    let alias = ast::Identifier { name: locked.to_string(), span: name.span };
                    let decl = self.local(&alias, DeclKind::Local, from, None);
                    self.bind(&name.name, decl);
                }
                return;
            }
            let decl = self.local(name, DeclKind::Local, from, binding.type_annotation.as_ref());
            self.index.decls[decl].is_constant = !binding.is_mutable;
            self.index.decls[decl].initializer =
                binding.initializer.as_ref().map(|value| bytes(value.span));
        } else {
            self.pattern(&binding.pattern, from, None);
        }
    }

    fn pattern(&mut self, pattern: &ast::Pattern, from: usize, scrutinee: Option<Bytes>) {
        match &pattern.kind {
            // A lone capitalized name in a `match` is a variant.
            PatternKind::Identifier(name)
                if scrutinee.is_some() && name.name.starts_with(char::is_uppercase) =>
            {
                let role = Role::Variant { scrutinee: scrutinee.unwrap_or_default() };
                self.name(name.span, &name.name, role);
            }
            PatternKind::Identifier(name) | PatternKind::Move(name) => {
                self.local(name, DeclKind::Local, from, None);
            }
            PatternKind::Tuple(patterns) => {
                patterns.iter().for_each(|pattern| self.pattern(pattern, from, None));
            }
            PatternKind::Struct { path, fields } => {
                self.type_path(path);
                let owner = path.last().map(|name| name.name.clone());
                for field in fields {
                    let role =
                        Role::LiteralField { literal: bytes(pattern.span), owner: owner.clone() };
                    self.name(field.name.span, &field.name.name, role);
                    match &field.pattern {
                        Some(pattern) => self.pattern(pattern, from, None),
                        None => {
                            self.local(&field.name, DeclKind::Local, from, None);
                        }
                    }
                }
            }
            PatternKind::Enum { path, variant, data } => {
                self.type_path(path);
                let role = match (path.last(), scrutinee) {
                    (Some(owner), _) => Role::StaticMember {
                        owner: owner.name.clone(),
                        arguments: Vec::new(),
                        call: None,
                    },
                    (None, Some(scrutinee)) => Role::Variant { scrutinee },
                    (None, None) => Role::Value { call: None },
                };
                self.name(variant.span, &variant.name, role);
                if let Some(data) = data {
                    self.pattern(data, from, None);
                }
            }
            PatternKind::Range { start, end, .. } => {
                self.conditional(start);
                self.conditional(end);
            }
            PatternKind::Literal(_)
            | PatternKind::Wildcard
            | PatternKind::NegativeInteger(_)
            | PatternKind::Nan
            | PatternKind::Inf { .. } => {}
        }
    }

    /// Records `name` as a use of a local or as `role`.
    fn value(&mut self, name: &ast::Identifier, role: Role) {
        if let Some(locked) = locked_name(&name.name) {
            if let Some(decl) = self.lookup(&name.name).or_else(|| self.lookup(locked)) {
                self.name(name.span, locked, Role::Local(decl));
            }
            return;
        }
        let role = self.lookup(&name.name).map_or(role, Role::Local);
        self.name(name.span, &name.name, role);
    }

    /// The type a static access goes through: a name that is not a local.
    fn static_owner(&self, expression: &ast::Expression) -> Option<String> {
        match expression.kind.as_ref() {
            ExpressionKind::Identifier(name)
                if self.lookup(&name.name).is_none()
                    && name.name.starts_with(char::is_uppercase) =>
            {
                Some(name.name.clone())
            }
            ExpressionKind::TypeName(ty) => Some(container_name(ty)),
            _ => None,
        }
    }

    fn member_role(&self, object: &ast::Expression, call: Option<Bytes>) -> Role {
        match self.static_owner(object) {
            Some(owner) => {
                let arguments = match object.kind.as_ref() {
                    ExpressionKind::TypeName(ty) => match ty.kind.as_ref() {
                        TypeKind::Named(named) => named.generics.as_deref().unwrap_or_default(),
                        TypeKind::Generic(generic) => &generic.args,
                        _ => &[],
                    },
                    _ => &[],
                };
                let arguments = arguments.iter().map(|argument| bytes(argument.span)).collect();
                Role::StaticMember { owner, arguments, call }
            }
            None => Role::Member { receiver: bytes(object.span), call },
        }
    }

    fn expression(&mut self, expression: &ast::Expression) {
        let span = bytes(expression.span);
        self.index.nodes.push((span, NodeKind::Expression));
        match expression.kind.as_ref() {
            ExpressionKind::Identifier(name) => self.value(name, Role::Value { call: None }),
            ExpressionKind::TypeName(ty) => self.ty(ty),
            ExpressionKind::Call { function, arguments } => {
                match function.kind.as_ref() {
                    ExpressionKind::Identifier(name) => {
                        self.value(name, Role::Value { call: Some(span) });
                        self.call(span, name, arguments);
                    }
                    // `f<T>(x)` reads as a type until it is resolved.
                    ExpressionKind::TypeName(ty) if matches!(ty.kind.as_ref(), TypeKind::Named(named) if named.path.len() == 1) => {
                        if let TypeKind::Named(named) = ty.kind.as_ref() {
                            let name = &named.path[0];
                            self.value(name, Role::Value { call: Some(span) });
                            self.call(span, name, arguments);
                            named.generics.iter().flatten().for_each(|argument| self.ty(argument));
                        }
                    }
                    ExpressionKind::FieldAccess { object, field } => {
                        self.expression(object);
                        let role = self.member_role(object, Some(span));
                        self.name(field.span, &field.name, role);
                        self.call(span, field, arguments);
                    }
                    _ => self.expression(function),
                }
                arguments.iter().for_each(|argument| self.expression(argument));
            }
            ExpressionKind::MethodCall { receiver, method, arguments } => {
                self.expression(receiver);
                let role = self.member_role(receiver, Some(span));
                self.name(method.span, &method.name, role);
                self.call(span, method, arguments);
                arguments.iter().for_each(|argument| self.expression(argument));
            }
            ExpressionKind::FieldAccess { object, field } => {
                self.expression(object);
                let role = self.member_role(object, None);
                self.name(field.span, &field.name, role);
            }
            ExpressionKind::EnumVariant { path, variant, fields } => {
                self.type_path(path);
                let owner = path.last().map(|name| name.name.clone()).unwrap_or_default();
                let role = Role::StaticMember { owner, arguments: Vec::new(), call: Some(span) };
                self.name(variant.span, &variant.name, role);
                fields.iter().for_each(|field| self.expression(field));
            }
            ExpressionKind::Lambda { parameters, body } => {
                self.enter(span.1);
                for parameter in parameters {
                    let ty = parameter.type_annotation.as_ref();
                    let start = parameter.span.start;
                    self.local(&parameter.name, DeclKind::Parameter, start, ty);
                    if let Some(ty) = ty {
                        self.ty(ty);
                    }
                }
                self.block(body);
                self.leave();
            }
            ExpressionKind::Block(block) => self.block(block),
            ExpressionKind::If { condition, then_branch, else_branch } => {
                self.expression(condition);
                self.block(then_branch);
                if let Some(branch) = else_branch {
                    self.block(branch);
                }
            }
            ExpressionKind::While { condition, body } => {
                self.index.nodes.push((bytes(condition.span), NodeKind::Conditional));
                self.expression(condition);
                self.block(body);
            }
            ExpressionKind::ForIn { binding, iterable, body, item_type, .. } => {
                self.expression(iterable);
                self.enter(body.span.end);
                self.local(binding, DeclKind::Local, body.span.start, item_type.as_deref());
                self.block(body);
                self.leave();
            }
            ExpressionKind::For { init, condition, increment, body } => {
                self.enter(body.span.end);
                let from = init.initializer.as_ref().map_or(span.0, |value| value.span.end);
                self.binding(init, from);
                let head = (condition.span.start, increment.span.end);
                self.index.nodes.push((head, NodeKind::Conditional));
                self.expression(condition);
                self.expression(increment);
                self.block(body);
                self.leave();
            }
            ExpressionKind::Match { expression: scrutinee, arms } => {
                self.expression(scrutinee);
                for arm in arms {
                    self.enter(arm.body.span.end.max(arm.span.end));
                    let from = arm.pattern.span.start;
                    self.pattern(&arm.pattern, from, Some(bytes(scrutinee.span)));
                    arm.guard.iter().chain([&arm.body]).for_each(|part| self.conditional(part));
                    self.leave();
                }
            }
            ExpressionKind::StructLiteral { path, fields } => {
                self.type_path(path);
                let owner = path.last().map(|name| name.name.clone());
                for field in fields {
                    let role = Role::LiteralField { literal: span, owner: owner.clone() };
                    self.name(field.name.span, &field.name.name, role);
                    self.expression(&field.value);
                }
            }
            ExpressionKind::Initializer { items } => {
                for item in items {
                    match item {
                        ast::InitializerItem::Positional(value) => self.expression(value),
                        ast::InitializerItem::Field { name, value } => {
                            let role = Role::LiteralField { literal: span, owner: None };
                            self.name(name.span, &name.name, role);
                            self.expression(value);
                        }
                        ast::InitializerItem::Index { index, value } => {
                            self.expression(index);
                            self.expression(value);
                        }
                    }
                }
            }
            ExpressionKind::Cast { expression, target_type } => {
                self.expression(expression);
                self.ty(target_type);
            }
            ExpressionKind::MacroCall { name, args } => {
                self.name(name.span, &name.name, Role::Macro);
                for argument in args {
                    match argument {
                        ast::MacroArg::Expression(value) => self.expression(value),
                        ast::MacroArg::Type(ty) => self.ty(ty),
                        ast::MacroArg::Statement(statement) => self.statement(statement),
                        ast::MacroArg::Identifier(name) => {
                            self.value(name, Role::Value { call: None });
                        }
                        ast::MacroArg::Pattern(_)
                        | ast::MacroArg::Item(_)
                        | ast::MacroArg::Literal(_) => {}
                    }
                }
            }
            ExpressionKind::Binary {
                left,
                operator: ast::BinaryOperator::LogicalAnd | ast::BinaryOperator::LogicalOr,
                right,
            } => {
                self.expression(left);
                self.conditional(right);
            }
            ExpressionKind::Ternary { condition, then_expr, else_expr } => {
                self.expression(condition);
                self.conditional(then_expr);
                self.conditional(else_expr);
            }
            ExpressionKind::Literal(_)
            | ExpressionKind::Binary { .. }
            | ExpressionKind::Unary { .. }
            | ExpressionKind::Postfix { .. }
            | ExpressionKind::Index { .. }
            | ExpressionKind::Slice { .. }
            | ExpressionKind::UnwrapOr { .. }
            | ExpressionKind::Asm { .. }
            | ExpressionKind::Array(_)
            | ExpressionKind::Tuple(_)
            | ExpressionKind::Move(_)
            | ExpressionKind::Reference { .. }
            | ExpressionKind::Launch(_)
            | ExpressionKind::Wait(_)
            | ExpressionKind::Comptime(_) => {
                expression.for_each_child(&mut |child| self.expression(child));
            }
        }
    }

    fn conditional(&mut self, expression: &ast::Expression) {
        self.index.nodes.push((bytes(expression.span), NodeKind::Conditional));
        self.expression(expression);
    }

    fn call(&mut self, span: Bytes, callee: &ast::Identifier, arguments: &[ast::Expression]) {
        if self.text.slice(bytes(callee.span)) == callee.name {
            self.index.calls.push(Call {
                span,
                callee: bytes(callee.span),
                arguments: arguments.iter().map(|argument| bytes(argument.span)).collect(),
            });
        }
    }
}

/// Doc text without `///` leftovers and block comment margins.
fn clean_doc(text: &str) -> String {
    let lines = text.lines().map(|line| {
        // Prose keeps its indentation: an indented line is an example.
        let margin = line.trim_start().strip_prefix('*');
        margin.map_or(line, |rest| rest.strip_prefix(' ').unwrap_or(rest)).trim_end()
    });
    lines.collect::<Vec<_>>().join("\n").trim().to_string()
}
