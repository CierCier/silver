use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use crate::diagnostics::{DiagnosticCode, messages as msg};
use crate::lexer::Span;
use crate::module_artifact::{ExportKind, ModuleArtifact};
use crate::parser::ast;
use crate::parser::visit::{Visit, walk_block, walk_expression, walk_item, walk_type};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemanticError {
    pub code: Option<DiagnosticCode>,
    pub message: String,
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum SymbolKind {
    Struct,
    Enum,
    Trait,
    Function,
    GlobalVariable,
    ExternVariable,
    TypeAlias,
}

pub struct Analyzer {
    sources: std::sync::Arc<crate::source_map::SourceMap>,
    errors: Vec<SemanticError>,
    symbols: HashMap<String, SymbolKind>,
    private_names: HashMap<String, u32>,
    type_params: Vec<HashSet<String>>,
    /// The names bound in each enclosing block.
    scopes: Vec<HashSet<String>>,
    imported_symbols: HashMap<String, SymbolKind>,
    imported_types: HashSet<String>,
    imported_traits: HashSet<String>,
}

impl Analyzer {
    /// An analyzer of a program whose files `sources` holds.
    pub fn new(sources: std::sync::Arc<crate::source_map::SourceMap>) -> Self {
        Self {
            sources,
            errors: Vec::new(),
            symbols: HashMap::default(),
            private_names: HashMap::default(),
            type_params: Vec::new(),
            scopes: Vec::new(),
            imported_symbols: HashMap::default(),
            imported_types: HashSet::default(),
            imported_traits: HashSet::default(),
        }
    }

    pub fn inject_imported_modules(&mut self, modules: &[ModuleArtifact]) {
        for module in modules {
            for export in &module.exports {
                let name = || export.name.clone();
                let kind = match export.kind {
                    ExportKind::Function => SymbolKind::Function,
                    ExportKind::Struct => SymbolKind::Struct,
                    ExportKind::Enum => SymbolKind::Enum,
                    ExportKind::Trait => SymbolKind::Trait,
                    ExportKind::Constant | ExportKind::Global => SymbolKind::GlobalVariable,
                    ExportKind::TypeAlias => SymbolKind::TypeAlias,
                };
                self.imported_symbols.insert(name(), kind);
                if matches!(kind, SymbolKind::Struct | SymbolKind::Enum | SymbolKind::TypeAlias) {
                    self.imported_types.insert(name());
                } else if kind == SymbolKind::Trait {
                    self.imported_traits.insert(name());
                }
            }
        }
    }

    pub fn analyze_program(&mut self, program: &ast::Program) -> Vec<SemanticError> {
        self.scopes.clear();
        self.check_attributes(&program.attributes);
        self.collect_symbols(program);
        for item in &program.items {
            self.item(item);
        }
        self.errors.clone()
    }

    fn check_attributes(&mut self, attributes: &[ast::Attribute]) {
        for attr in attributes {
            if !crate::attributes::is_known_attribute(&attr.name.name) {
                self.errors.push(SemanticError {
                    code: None,
                    message: msg::unknown_attribute(&attr.name.name),
                    span: attr.span,
                });
            }
        }
    }

    fn check_visibility(&mut self, name: &ast::Identifier) {
        if let Some(&file) = self.private_names.get(&name.name)
            && self.sources.outside_file(file, name.span.file)
        {
            let kind = match self.has_symbol(&name.name) {
                Some(SymbolKind::GlobalVariable | SymbolKind::ExternVariable) => "global",
                Some(SymbolKind::Trait) => "trait",
                _ => "type",
            };
            self.errors.push(SemanticError {
                code: None,
                message: msg::private_item(kind, &name.name),
                span: name.span,
            });
        }
    }

    fn collect_symbols(&mut self, program: &ast::Program) {
        for item in &program.items {
            let mut register = |name: &ast::Identifier, kind: SymbolKind| {
                // Functions need the selected overload before visibility is known.
                if kind != SymbolKind::Function
                    && item.visibility == ast::Visibility::Private
                    && !super::monomorph::is_monomorph_instance(&item.attributes)
                {
                    self.private_names.insert(name.name.clone(), name.span.file);
                }
                self.insert_symbol(name, kind);
            };
            match &item.kind {
                ast::ItemKind::Struct(struct_item) => {
                    register(&struct_item.name, SymbolKind::Struct);
                }
                ast::ItemKind::Enum(enum_item) => {
                    register(&enum_item.name, SymbolKind::Enum);
                }
                ast::ItemKind::Trait(trait_item) => {
                    register(&trait_item.name, SymbolKind::Trait);
                }
                ast::ItemKind::TypeAlias(alias) => {
                    register(&alias.name, SymbolKind::TypeAlias);
                }
                ast::ItemKind::Function(func) => {
                    register(&func.name, SymbolKind::Function);
                }
                ast::ItemKind::GlobalVariable(var) => {
                    register(&var.name, SymbolKind::GlobalVariable);
                }
                ast::ItemKind::ExternFunction(func) => {
                    register(&func.name, SymbolKind::Function);
                }
                ast::ItemKind::ExternVariable(var) => {
                    register(&var.name, SymbolKind::ExternVariable);
                }
                ast::ItemKind::ExternBlock(block) => {
                    for func in &block.functions {
                        register(&func.name, SymbolKind::Function);
                    }
                    for var in &block.variables {
                        register(&var.name, SymbolKind::ExternVariable);
                    }
                }
                _ => {}
            }
        }
    }

    fn insert_symbol(&mut self, ident: &ast::Identifier, kind: SymbolKind) {
        // `Ptr<T>` always means `T*`, so a declaration would never be used.
        if ident.name == "Ptr" {
            self.errors.push(SemanticError {
                code: None,
                message: msg::PTR_IS_BUILT_IN.to_string(),
                span: ident.span,
            });
            return;
        }
        if let Some(existing) = self.symbols.get(&ident.name) {
            if matches!(existing, SymbolKind::Function) && matches!(kind, SymbolKind::Function) {
                return;
            }
            self.errors.push(SemanticError {
                code: None,
                message: msg::duplicate_declaration(*existing, &ident.name),
                span: ident.span,
            });
            return;
        }
        self.symbols.insert(ident.name.clone(), kind);
    }

    fn has_symbol(&self, name: &str) -> Option<SymbolKind> {
        self.symbols.get(name).copied().or_else(|| self.imported_symbols.get(name).copied())
    }

    /// Checks the signature and body of a function, method or cast.
    fn check_function(
        &mut self,
        parameters: &[ast::Parameter],
        return_type: &Option<ast::Type>,
        body: &ast::Block,
    ) {
        self.push_var_scope();
        for param in parameters {
            self.ty(&param.param_type);
            self.bind_var(&param.name, param.span);
        }
        if let Some(return_type) = return_type {
            self.ty(return_type);
        }
        self.block(body);
        self.pop_var_scope();
    }

    fn check_impl(&mut self, impl_item: &ast::ImplItem) {
        self.push_type_params(impl_item.generics.as_ref());
        if let Some(scope) = self.type_params.last_mut() {
            scope.insert("Self".to_string());
        }
        self.check_impl_arguments(impl_item);
        self.check_generics_bounds(impl_item.generics.as_ref());
        if let Some(trait_ref) = &impl_item.trait_ref
            && trait_ref.path.len() == 1
        {
            self.check_visibility(&trait_ref.path[0]);
            let name = &trait_ref.path[0].name;
            if self.has_symbol(name).is_none() {
                let suggestion = self.trait_suggestion(name);
                self.errors.push(SemanticError {
                    message: msg::unknown_trait(name, suggestion.as_deref()),
                    code: Some(DiagnosticCode::UnknownName { name: name.clone(), suggestion }),
                    span: trait_ref.span,
                });
            }
        }
        self.ty(&impl_item.self_type);
        // Lint: inherent method named 'drop' that should be a Drop trait impl
        if impl_item.trait_ref.is_none() {
            for item in &impl_item.items {
                if let ast::ImplItemKind::Function(func) = item
                    && func.name.name == "drop"
                    && !func.parameters.is_empty()
                {
                    self.errors.push(SemanticError {
                        code: None,
                        message: msg::INHERENT_DROP_NOT_TRAIT_IMPL.to_string(),
                        span: func.name.span,
                    });
                }
            }
        }
        for item in &impl_item.items {
            match item {
                ast::ImplItemKind::Function(func) => {
                    self.check_attributes(&func.attributes);
                    self.push_type_params(func.generics.as_ref());
                    self.check_generics_bounds(func.generics.as_ref());
                    self.check_function(&func.parameters, &func.return_type, &func.body);
                    self.pop_type_params();
                }
                ast::ImplItemKind::AssociatedType(assoc) => self.ty(&assoc.type_def),
                ast::ImplItemKind::Cast(cast) => {
                    self.ty(&cast.target_type);
                    self.check_function(&cast.parameters, &None, &cast.body);
                }
            }
        }
        self.pop_type_params();
    }

    /// A name in the arguments of an impl's type that names no type: the impl
    /// meant a parameter, which it must declare (`impl<T> Box<T>`).
    fn check_impl_arguments(&mut self, impl_item: &ast::ImplItem) {
        let mut undeclared = Vec::new();
        UndeclaredArguments { analyzer: self, names: &mut undeclared }
            .arguments(&impl_item.self_type);
        if undeclared.is_empty() {
            return;
        }
        let written =
            self.sources.slice(impl_item.self_type.span).unwrap_or_else(|| "Box<T>".into());
        let names: Vec<&str> = undeclared.iter().map(|name| name.name.as_str()).collect();
        for name in &undeclared {
            self.errors.push(SemanticError {
                message: msg::undeclared_impl_parameter(&name.name, &names, &written),
                span: name.span,
                code: None,
            });
        }
        // Read as parameters from here on, so that each is reported once.
        if let Some(scope) = self.type_params.last_mut() {
            scope.extend(undeclared.into_iter().map(|name| name.name));
        }
    }

    /// Whether `name` is a type that a declaration or an import defines.
    fn is_type_name(&self, name: &str) -> bool {
        self.has_symbol(name).is_some() || self.imported_types.contains(name)
    }

    fn check_trait(&mut self, trait_item: &ast::TraitItem) {
        self.push_type_params(trait_item.generics.as_ref());
        self.check_generics_bounds(trait_item.generics.as_ref());
        // `Self` is the implicit first type parameter of every trait, and
        // method signatures may name associated types.
        if let Some(scope) = self.type_params.last_mut() {
            scope.insert("Self".to_string());
            for item in &trait_item.items {
                if let ast::TraitItemKind::AssociatedType(assoc) = item {
                    scope.insert(assoc.name.name.clone());
                }
            }
        }
        for item in &trait_item.items {
            match item {
                ast::TraitItemKind::Function(func) => {
                    self.push_type_params(func.generics.as_ref());
                    self.check_generics_bounds(func.generics.as_ref());
                    for param in &func.parameters {
                        self.ty(&param.param_type);
                    }
                    if let Some(return_type) = &func.return_type {
                        self.ty(return_type);
                    }
                    self.pop_type_params();
                }
                ast::TraitItemKind::AssociatedType(assoc) => {
                    self.check_trait_bounds(&assoc.bounds);
                    if let Some(default) = &assoc.default {
                        self.ty(default);
                    }
                }
                ast::TraitItemKind::AssociatedFunctionValue(value) => {
                    for param in &value.fn_type.parameters {
                        self.ty(param);
                    }
                    self.ty(&value.fn_type.return_type);
                }
            }
        }
        self.pop_type_params();
    }

    fn check_generics_bounds(&mut self, generics: Option<&ast::Generics>) {
        let Some(generics) = generics else {
            return;
        };
        for param in &generics.params {
            if let ast::GenericParam::Type(type_param) = param {
                self.check_trait_bounds(&type_param.bounds);
            }
        }
        if let Some(where_clause) = &generics.where_clause {
            for predicate in &where_clause.predicates {
                self.ty(&predicate.bounded_type);
                self.check_trait_bounds(&predicate.bounds);
            }
        }
    }

    fn check_trait_bounds(&mut self, bounds: &[ast::TraitBound]) {
        for bound in bounds {
            let path = &bound.trait_ref.path;
            let Some(last) = path.last() else {
                continue;
            };
            self.check_visibility(last);
            let name = &last.name;
            if path.len() == 1
                && (name == crate::traits::BUILTIN_COPY || name == crate::traits::BUILTIN_CALLABLE)
            {
                continue;
            }
            let (message, code) = match self.has_symbol(name) {
                Some(SymbolKind::Trait) => continue,
                Some(_) => (msg::not_a_trait(name), None),
                None => {
                    let suggestion = self.trait_suggestion(name);
                    (
                        msg::unknown_trait(name, suggestion.as_deref()),
                        Some(DiagnosticCode::UnknownName { name: name.clone(), suggestion }),
                    )
                }
            };
            self.errors.push(SemanticError { code, message, span: last.span });
        }
    }

    fn push_type_params(&mut self, generics: Option<&ast::Generics>) {
        let mut params = HashSet::default();
        if let Some(generics) = generics {
            for param in &generics.params {
                if let ast::GenericParam::Type(type_param) = param {
                    params.insert(type_param.name.name.clone());
                }
            }
        }
        self.type_params.push(params);
    }

    fn pop_type_params(&mut self) {
        self.type_params.pop();
    }

    fn is_type_param(&self, name: &str) -> bool {
        for scope in self.type_params.iter().rev() {
            if scope.contains(name) {
                return true;
            }
        }
        false
    }

    fn push_var_scope(&mut self) {
        self.scopes.push(HashSet::default());
    }

    fn pop_var_scope(&mut self) {
        self.scopes.pop();
    }

    fn is_bound(&self, name: &str) -> bool {
        self.scopes.iter().any(|scope| scope.contains(name))
    }

    fn bind_var(&mut self, ident: &ast::Identifier, span: Span) {
        if self.scopes.last_mut().is_some_and(|scope| !scope.insert(ident.name.clone())) {
            self.errors.push(SemanticError {
                code: None,
                message: msg::duplicate_variable(&ident.name),
                span,
            });
        }
    }

    fn bind_pattern(&mut self, pattern: &ast::Pattern) {
        match &pattern.kind {
            ast::PatternKind::Identifier(ident) | ast::PatternKind::Move(ident) => {
                self.bind_var(ident, pattern.span);
            }
            ast::PatternKind::Tuple(items) => {
                for item in items {
                    self.bind_pattern(item);
                }
            }
            ast::PatternKind::Struct { fields, .. } => {
                for field in fields {
                    if let Some(inner) = &field.pattern {
                        self.bind_pattern(inner);
                    }
                }
            }
            ast::PatternKind::Enum { data, .. } => {
                if let Some(inner) = data {
                    self.bind_pattern(inner);
                }
            }
            ast::PatternKind::Range { start, end, .. } => {
                self.expression(start);
                self.expression(end);
            }
            ast::PatternKind::Literal(_)
            | ast::PatternKind::NegativeInteger(_)
            | ast::PatternKind::Nan
            | ast::PatternKind::Inf { .. }
            | ast::PatternKind::Wildcard => {}
        }
    }

    fn resolve_var(&mut self, ident: &ast::Identifier) {
        if self.is_bound(&ident.name) {
            return;
        }
        if crate::intrinsics::is_atomic_intrinsic_name(&ident.name) {
            return;
        }
        if matches!(ident.name.as_str(), "Some" | "None" | "Ok" | "Err") {
            return;
        }
        if self.has_symbol(&ident.name).is_some() {
            self.check_visibility(ident);
            return;
        }

        let suggestion = self.identifier_suggestion(&ident.name);
        self.errors.push(SemanticError {
            message: msg::unknown_identifier(&ident.name, suggestion.as_deref()),
            code: Some(DiagnosticCode::UnknownName { name: ident.name.clone(), suggestion }),
            span: ident.span,
        });
    }

    fn mark_mutated(&mut self, expr: &ast::Expression) {
        if let Some(name) = self.lvalue_root(expr) {
            if self.is_bound(&name) {
                return;
            }
            if matches!(
                self.has_symbol(&name),
                Some(SymbolKind::GlobalVariable) | Some(SymbolKind::ExternVariable)
            ) {
                return;
            }
            let suggestion = self.identifier_suggestion(&name);
            self.errors.push(SemanticError {
                message: msg::unknown_identifier(&name, suggestion.as_deref()),
                code: Some(DiagnosticCode::UnknownName { name: name.clone(), suggestion }),
                span: expr.span,
            });
        }
    }

    fn lvalue_root(&self, expr: &ast::Expression) -> Option<String> {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Identifier(ident) => Some(ident.name.clone()),
            ast::ExpressionKind::FieldAccess { object, .. } => self.lvalue_root(object),
            ast::ExpressionKind::Index { object, .. } => self.lvalue_root(object),
            ast::ExpressionKind::Reference { expression, .. } => self.lvalue_root(expression),
            ast::ExpressionKind::Move(inner) => self.lvalue_root(inner),
            _ => None,
        }
    }

    fn trait_suggestion(&self, name: &str) -> Option<String> {
        let candidates: Vec<&str> = self
            .symbols
            .iter()
            .filter(|(_, k)| **k == SymbolKind::Trait)
            .map(|(s, _)| s.as_str())
            .chain(self.imported_traits.iter().map(|s| s.as_str()))
            .collect();
        crate::diagnostics::find_best_match(name, candidates)
    }

    fn type_suggestion(&self, name: &str) -> Option<String> {
        let candidates: Vec<&str> = self
            .symbols
            .iter()
            .filter(|(_, k)| {
                matches!(
                    **k,
                    SymbolKind::Struct
                        | SymbolKind::Enum
                        | SymbolKind::Trait
                        | SymbolKind::TypeAlias
                )
            })
            .map(|(s, _)| s.as_str())
            .chain(self.imported_types.iter().map(|s| s.as_str()))
            .chain([
                "i8", "i16", "i32", "i64", "i128", "u8", "u16", "u32", "u64", "u128", "f32", "f64",
                "bool", "str", "char", "void",
            ])
            .collect();
        crate::diagnostics::find_best_match(name, candidates)
    }

    fn identifier_suggestion(&self, name: &str) -> Option<String> {
        let candidates: Vec<&str> = self
            .symbols
            .keys()
            .map(|s| s.as_str())
            .chain(self.imported_symbols.keys().map(|s| s.as_str()))
            .collect();
        crate::diagnostics::find_best_match(name, candidates)
    }
}

impl<'ast> Visit<'ast> for Analyzer {
    fn item(&mut self, item: &'ast ast::Item) {
        self.check_attributes(&item.attributes);
        match &item.kind {
            ast::ItemKind::Struct(struct_item) => {
                let mut seen = HashSet::default();
                for field in &struct_item.fields {
                    if !seen.insert(field.name.name.as_str()) {
                        self.errors.push(SemanticError {
                            code: None,
                            message: msg::duplicate_field(&field.name.name, &struct_item.name.name),
                            span: field.name.span,
                        });
                    }
                }
                self.push_type_params(struct_item.generics.as_ref());
                self.check_generics_bounds(struct_item.generics.as_ref());
                walk_item(self, item);
                self.pop_type_params();
            }
            ast::ItemKind::Enum(enum_item) => {
                let mut seen = HashSet::default();
                for variant in &enum_item.variants {
                    if !seen.insert(variant.name.name.as_str()) {
                        self.errors.push(SemanticError {
                            code: None,
                            message: msg::duplicate_variant(
                                &variant.name.name,
                                &enum_item.name.name,
                            ),
                            span: variant.name.span,
                        });
                    }
                }
                self.push_type_params(enum_item.generics.as_ref());
                self.check_generics_bounds(enum_item.generics.as_ref());
                walk_item(self, item);
                self.pop_type_params();
            }
            ast::ItemKind::Function(func) => {
                self.push_type_params(func.generics.as_ref());
                self.check_generics_bounds(func.generics.as_ref());
                self.check_function(&func.parameters, &func.return_type, &func.body);
                self.pop_type_params();
            }
            ast::ItemKind::Trait(trait_item) => self.check_trait(trait_item),
            ast::ItemKind::Impl(impl_item) => self.check_impl(impl_item),
            ast::ItemKind::GlobalVariable(_) => walk_item(self, item),
            ast::ItemKind::TypeAlias(alias) => PrivateTypes(self).ty(&alias.type_def),
            ast::ItemKind::ExternVariable(var) => self.ty(&var.var_type),
            ast::ItemKind::ExternFunction(f) => PrivateTypes(self).signature(&f.signature),
            ast::ItemKind::ExternBlock(block) => {
                for f in &block.functions {
                    self.check_attributes(&f.attributes);
                    PrivateTypes(self).signature(&f.signature);
                }
                for var in &block.variables {
                    PrivateTypes(self).ty(&var.var_type);
                }
            }
            _ => {}
        }
    }

    fn block(&mut self, block: &'ast ast::Block) {
        self.push_var_scope();
        walk_block(self, block);
        self.pop_var_scope();
    }

    /// Annotation validity is left to the type checker. Check privacy before aliases expand.
    fn local(&mut self, local: &'ast ast::LetStatement) {
        if let Some(ty) = &local.type_annotation {
            PrivateTypes(self).ty(ty);
        }
        if let Some(value) = &local.initializer {
            self.expression(value);
        }
        self.bind_pattern(&local.pattern);
    }

    fn ty(&mut self, ty: &'ast ast::Type) {
        let name = match ty.kind.as_ref() {
            ast::TypeKind::Value(value) => return self.expression(value),
            ast::TypeKind::Named(named) => match named.path.last() {
                Some(name) if named.path.len() == 1 => {
                    if self.is_type_param(&name.name) {
                        return;
                    }
                    if name.name == "Ptr" {
                        match named.generics.as_deref() {
                            None => self.errors.push(SemanticError {
                                code: None,
                                message: msg::PTR_NEEDS_TYPE_ARG.to_string(),
                                span: ty.span,
                            }),
                            Some([arg]) if matches!(*arg.kind, ast::TypeKind::Value(_)) => {
                                self.errors.push(SemanticError {
                                    code: None,
                                    message: msg::const_generics::TYPE.to_string(),
                                    span: arg.span,
                                });
                            }
                            Some([arg]) => PrivateTypes(self).ty(arg),
                            Some(args) => self.errors.push(SemanticError {
                                code: None,
                                message: msg::ptr_arity(args.len()),
                                span: ty.span,
                            }),
                        }
                        return;
                    }
                    // `Task<T>` is the builtin handle type of `launch`.
                    Some(name).filter(|name| name.name != "Task")
                }
                name => name,
            },
            ast::TypeKind::Generic(generic) => {
                Some(&generic.name).filter(|name| !self.is_type_param(&name.name))
            }
            _ => None,
        };
        if let Some(name) = name {
            self.check_visibility(name);
        }
        if let Some(name) = name
            && !self.is_type_name(&name.name)
        {
            let suggestion = self.type_suggestion(&name.name);
            self.errors.push(SemanticError {
                message: msg::unknown_type(&name.name, suggestion.as_deref()),
                code: Some(DiagnosticCode::UnknownName { name: name.name.clone(), suggestion }),
                span: name.span,
            });
        }
        walk_type(self, ty);
    }

    fn expression(&mut self, expr: &'ast ast::Expression) {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Lambda { parameters, captures, body } => {
                captures.iter().for_each(|capture| self.expression(&capture.value));
                self.push_var_scope();
                for parameter in parameters {
                    if let Some(ty) = &parameter.type_annotation {
                        self.ty(ty);
                    }
                    self.bind_var(&parameter.name, parameter.span);
                }
                self.block(body);
                self.pop_var_scope();
            }
            ast::ExpressionKind::Identifier(ident) => self.resolve_var(ident),
            ast::ExpressionKind::TypeName(ty) => PrivateTypes(self).ty(ty),
            ast::ExpressionKind::MacroCall { .. } => {}
            ast::ExpressionKind::Binary { left, operator, .. } => {
                if *operator == ast::BinaryOperator::Assign || operator.is_compound_assignment() {
                    self.mark_mutated(left);
                }
                walk_expression(self, expr);
            }
            ast::ExpressionKind::Call { function, arguments }
                if matches!(function.kind.as_ref(), ast::ExpressionKind::Identifier(id)
                    if self.is_type_param(&id.name) || crate::types::parse_primitive_name(&id.name).is_some()) =>
            {
                for argument in arguments {
                    self.expression(argument);
                }
            }
            // `T.method()` on a type parameter names no variable.
            ast::ExpressionKind::MethodCall { receiver, arguments, .. } => {
                if !matches!(receiver.kind.as_ref(), ast::ExpressionKind::Identifier(ident)
                    if self.is_type_param(&ident.name) && !self.is_bound(&ident.name))
                {
                    self.expression(receiver);
                }
                for argument in arguments {
                    self.expression(argument);
                }
            }
            // `T.min` / `T.max` on a type parameter names no variable.
            ast::ExpressionKind::FieldAccess { object, .. } => {
                if !matches!(object.kind.as_ref(), ast::ExpressionKind::Identifier(ident)
                    if self.is_type_param(&ident.name) && !self.is_bound(&ident.name))
                {
                    self.expression(object);
                }
            }
            ast::ExpressionKind::For { .. } => {
                self.push_var_scope();
                walk_expression(self, expr);
                self.pop_var_scope();
            }
            ast::ExpressionKind::Match { expression, arms } => {
                self.expression(expression);
                for arm in arms {
                    self.push_var_scope();
                    self.bind_pattern(&arm.pattern);
                    if let Some(guard) = &arm.guard {
                        self.expression(guard);
                    }
                    self.expression(&arm.body);
                    self.pop_var_scope();
                }
            }
            ast::ExpressionKind::Cast { expression, target_type } => {
                PrivateTypes(self).ty(target_type);
                self.expression(expression);
            }
            ast::ExpressionKind::ForIn { binding, iterable, body, .. } => {
                self.expression(iterable);
                self.push_var_scope();
                self.bind_var(binding, binding.span);
                self.block(body);
                self.pop_var_scope();
            }
            _ => walk_expression(self, expr),
        }
    }
}

struct PrivateTypes<'a>(&'a mut Analyzer);

impl PrivateTypes<'_> {
    fn signature(&mut self, signature: &ast::FunctionSignature) {
        self.function(None, &signature.parameters, signature.return_type.as_ref(), None);
    }
}

impl<'ast> Visit<'ast> for PrivateTypes<'_> {
    fn ty(&mut self, ty: &'ast ast::Type) {
        let name = match ty.kind.as_ref() {
            ast::TypeKind::Named(named) => named.path.last(),
            ast::TypeKind::Generic(generic) => Some(&generic.name),
            _ => None,
        };
        if let Some(name) = name
            && !self.0.is_type_param(&name.name)
        {
            self.0.check_visibility(name);
        }
        walk_type(self, ty);
    }
}

/// The bare names in the type arguments of an impl's type that are neither a
/// declared type nor a parameter in scope.
struct UndeclaredArguments<'a, 'n> {
    analyzer: &'a Analyzer,
    names: &'n mut Vec<ast::Identifier>,
}

impl UndeclaredArguments<'_, '_> {
    fn arguments(&mut self, ty: &ast::Type) {
        let arguments: &[ast::Type] = match ty.kind.as_ref() {
            ast::TypeKind::Named(named) => named.generics.as_deref().unwrap_or_default(),
            ast::TypeKind::Generic(generic) => &generic.args,
            ast::TypeKind::Reference(reference) => return self.arguments(&reference.inner),
            ast::TypeKind::Pointer(pointer) => return self.arguments(&pointer.inner),
            _ => return,
        };
        for argument in arguments {
            self.ty(argument);
        }
    }
}

impl<'ast> Visit<'ast> for UndeclaredArguments<'_, '_> {
    fn ty(&mut self, ty: &'ast ast::Type) {
        if let ast::TypeKind::Named(named) = ty.kind.as_ref()
            && let [name] = named.path.as_slice()
            && name.name != "Task"
            && !self.analyzer.is_type_name(&name.name)
            && !self.analyzer.is_type_param(&name.name)
            && !self.names.iter().any(|seen| seen.name == name.name)
        {
            self.names.push(name.clone());
        }
        walk_type(self, ty);
    }
}
