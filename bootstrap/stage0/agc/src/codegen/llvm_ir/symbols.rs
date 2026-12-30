use rustc_hash::FxHashMap as HashMap;
use rustc_hash::FxHashSet;

use inkwell::targets::TargetData;
use inkwell::types::{BasicType, BasicTypeEnum, StructType};
use inkwell::values::{BasicValue, BasicValueEnum, FunctionValue};

use crate::codegen::llvm_ir::{GenericMethod, LlvmIrGenerator};
use crate::codegen::llvm_ir::{FreeFunctionSig, FunctionSig};
use crate::codegen::{CodegenError, CodegenResult};
use crate::diagnostics::messages as msg;
use crate::lexer::Span;
use crate::parser::ast;
use crate::semantic::methods::ImplTemplate;
use crate::semantic::typeck::{TypeChecker, operator_method_name, unary_operator_method_name};
use crate::parser::visit::{Visit, VisitMut, walk_expression, walk_expression_mut};
use crate::semantic::monomorph::{declaration_key, impl_arguments, instance_declaration, mangle_function_instance, signature, template_type_params};
use crate::types::Type;

/// Applies a generic mapping to the types in a cloned body.
struct SubstituteTypes<'a>(&'a HashMap<String, ast::Type>);

impl VisitMut for SubstituteTypes<'_> {
    fn ty(&mut self, ty: &mut ast::Type) {
        *ty = LlvmIrGenerator::substitute_generic_type(ty, self.0);
    }

    fn expression(&mut self, expr: &mut ast::Expression) {
        let mapping = self.0;
        // Enum constructors are parsed as field access on a bare identifier
        // (`Result.Ok(value)`), not as a `TypeName`. Rewrite that identifier
        // when a generic impl maps its enum owner to a concrete monomorph.
        if let ast::ExpressionKind::Identifier(identifier) = expr.kind.as_ref()
            && let Some(concrete_ty) = mapping.get(&identifier.name)
        {
            *expr.kind = ast::ExpressionKind::TypeName(concrete_ty.clone());
            return;
        }
        match expr.kind.as_mut() {
            ast::ExpressionKind::TypeName(ty) => {
                // A whole-enum rewrite (e.g. base `Optional` -> concrete
                // `Optional__i32` in a monomorphized impl body) replaces the
                // entire type; otherwise substitute generics normally.
                if let ast::TypeKind::Named(named) = ty.kind.as_ref()
                    && named.path.len() == 1
                    && named.generics.is_none()
                    && let Some(concrete_ty) = mapping.get(&named.path[0].name)
                    && let ast::TypeKind::Named(concrete_named) = concrete_ty.kind.as_ref()
                    && concrete_named.path.last().map(|id| id.name.as_str())
                        != Some(named.path[0].name.as_str())
                {
                    *ty = concrete_ty.clone();
                } else {
                    self.ty(ty);
                }
            }
            ast::ExpressionKind::EnumVariant { path, fields, .. } => {
                if path.len() == 1
                    && let Some(concrete_ty) = mapping.get(&path[0].name)
                    && let ast::TypeKind::Named(named) = concrete_ty.kind.as_ref()
                    && let Some(owner) = named.path.last()
                {
                    path[0].name = owner.name.clone();
                }
                for field in fields {
                    self.expression(field);
                }
            }
            // The arms below leave parts of a node unsubstituted: index and
            // slice bounds, lambda parameter types, `for in` types, asm
            // operands and macro statements.
            ast::ExpressionKind::Index { object, .. }
            | ast::ExpressionKind::Slice { object, .. } => self.expression(object),
            ast::ExpressionKind::Lambda { body, .. } => self.block(body),
            ast::ExpressionKind::ForIn { iterable, body, .. } => {
                self.expression(iterable);
                self.block(body);
            }
            ast::ExpressionKind::Asm { .. } => {}
            ast::ExpressionKind::MacroCall { args, .. } => {
                for arg in args {
                    if let ast::MacroArg::Expression(value) = arg {
                        self.expression(value);
                    }
                }
            }
            _ => walk_expression_mut(self, expr),
        }
    }
}

/// After substituting generic types in a cloned body, rewrites the remaining
/// TypeName-style generic function calls (e.g. `alloc<i32>(4)`) to identifier
/// calls (e.g. `alloc__i32_i64(4)`), matching the monomorphized functions
/// already declared.
struct RewriteCallSites<'a, 'ctx>(&'a LlvmIrGenerator<'ctx>);

impl VisitMut for RewriteCallSites<'_, '_> {
    fn expression(&mut self, expr: &mut ast::Expression) {
        let call = expr.span;
        if let ast::ExpressionKind::Call { function, arguments } = expr.kind.as_mut() {
            self.0.rewrite_generic_callee(function, arguments.len(), call);
        }
        walk_expression_mut(self, expr);
    }
}

/// Collects the free-function calls with concrete generic type args as
/// (name, args, value arity, call).
struct ConcreteGenericCalls<'a>(&'a mut Vec<(String, Vec<ast::Type>, usize, Span)>);

impl<'ast> Visit<'ast> for ConcreteGenericCalls<'_> {
    fn expression(&mut self, expr: &'ast ast::Expression) {
        if let ast::ExpressionKind::Call { function, arguments } = expr.kind.as_ref()
            && let ast::ExpressionKind::TypeName(ty) = function.kind.as_ref()
            && let ast::TypeKind::Named(named) = ty.kind.as_ref()
            && named.path.len() == 1
            && let Some(generics) = named.generics.as_ref().filter(|generics| !generics.is_empty())
        {
            self.0.push((named.path[0].name.clone(), generics.to_vec(), arguments.len(), expr.span));
        }
        walk_expression(self, expr);
    }
}

impl<'ctx> LlvmIrGenerator<'ctx> {
    pub(crate) fn substitute_generic_type(
        ty: &ast::Type,
        substitutions: &HashMap<String, ast::Type>,
    ) -> ast::Type {
        let kind = match ty.kind.as_ref() {
            ast::TypeKind::Generic(generic) if generic.args.is_empty() => substitutions
                .get(&generic.name.name)
                .map(|t| t.kind.clone())
                .unwrap_or_else(|| ty.kind.clone()),
            ast::TypeKind::Named(named) => {
                if named.path.len() == 1
                    && named.generics.is_none()
                    && let Some(mapped) = substitutions.get(&named.path[0].name)
                {
                    return ast::Type {
                        kind: mapped.kind.clone(),
                        span: ty.span,
                    };
                }
                let generics = named.generics.as_ref().map(|args| {
                    args.iter()
                        .map(|arg| Self::substitute_generic_type(arg, substitutions))
                        .collect::<Vec<_>>()
                });
                Box::new(ast::TypeKind::Named(ast::NamedType {
                    path: named.path.clone(),
                    generics,
                }))
            }
            ast::TypeKind::Reference(reference) => {
                Box::new(ast::TypeKind::Reference(ast::ReferenceType {
                    is_mutable: reference.is_mutable,
                    lifetime: reference.lifetime.clone(),
                    inner: Box::new(Self::substitute_generic_type(
                        &reference.inner,
                        substitutions,
                    )),
                }))
            }
            ast::TypeKind::Pointer(pointer) => Box::new(ast::TypeKind::Pointer(ast::PointerType {
                is_mutable: pointer.is_mutable,
                is_volatile: pointer.is_volatile,
                inner: Box::new(Self::substitute_generic_type(&pointer.inner, substitutions)),
            })),
            ast::TypeKind::Slice(slice) => {
                Box::new(ast::TypeKind::Slice(Box::new(ast::SliceType {
                    element_type: Box::new(Self::substitute_generic_type(
                        &slice.element_type,
                        substitutions,
                    )),
                })))
            }
            ast::TypeKind::Optional(inner) => Box::new(ast::TypeKind::Optional(Box::new(
                Self::substitute_generic_type(inner, substitutions),
            ))),
            ast::TypeKind::Function(function) => {
                Box::new(ast::TypeKind::Function(ast::FunctionType {
                    parameters: function
                        .parameters
                        .iter()
                        .map(|param| Self::substitute_generic_type(param, substitutions))
                        .collect(),
                    return_type: Box::new(Self::substitute_generic_type(
                        &function.return_type,
                        substitutions,
                    )),
                }))
            }
            ast::TypeKind::Tuple(items) => Box::new(ast::TypeKind::Tuple(
                items
                    .iter()
                    .map(|item| Self::substitute_generic_type(item, substitutions))
                    .collect(),
            )),
            _ => ty.kind.clone(),
        };

        ast::Type {
            kind,
            span: ty.span,
        }
    }

    /// What the declared type parameters of `base` stand for in `named`; empty
    /// for a type that is not an instance of a generic one.
    pub(crate) fn type_arguments(
        &self,
        base: &str,
        named: &ast::NamedType,
    ) -> HashMap<String, ast::Type> {
        match (self.struct_generics.get(base), &named.generics) {
            (Some(params), Some(args)) if params.len() == args.len() => {
                params.iter().cloned().zip(args.iter().cloned()).collect()
            }
            _ => HashMap::default(),
        }
    }

    pub(crate) fn ensure_named_struct_type(
        &mut self,
        named: &ast::NamedType,
    ) -> CodegenResult<StructType<'ctx>> {
        let base_name = Self::named_type_name(named);
        let key = Self::named_type_key(named);

        let struct_ty = *self
            .struct_types
            .entry(key.clone())
            .or_insert_with(|| self.context.opaque_struct_type(&key));

        if !struct_ty.is_opaque() {
            return Ok(struct_ty);
        }

        if let Some(layout) = self
            .enum_payload_layouts
            .get(&key)
            .or_else(|| self.enum_payload_layouts.get(&base_name))
        {
            return Ok(*layout);
        }
        if let Some(layout) = self.ensure_enum_payload_layout(&key)? {
            return Ok(layout);
        }
        if self.enum_backing_types.contains_key(&base_name)
            || self.enum_variants.contains_key(&base_name)
        {
            let backing = self
                .enum_backing_types
                .get(&base_name)
                .cloned()
                .unwrap_or(ast::PrimitiveType::I32);
            let llvm_ty = self.lower_basic_type(&ast::Type {
                kind: Box::new(ast::TypeKind::Primitive(backing)),
                span: Span::default(),
            })?;
            struct_ty.set_body(&[llvm_ty], false);
            return Ok(struct_ty);
        }

        if base_name == "Slice" && !self.struct_fields.contains_key("Slice") {
            let ptr_ty = self.context.ptr_type(inkwell::AddressSpace::default());
            let i64_ty = self.context.i64_type();
            struct_ty.set_body(&[ptr_ty.into(), i64_ty.into()], false);
            return Ok(struct_ty);
        }

        let template_fields = match self.struct_fields.get(&base_name).cloned() {
            Some(fields) => fields,
            None if base_name.starts_with("__") => {
                struct_ty.set_body(&[], false);
                return Ok(struct_ty);
            }
            None => {
                return Err(CodegenError::new(format!(
                    "missing field metadata for struct `{base_name}`"
                )));
            }
        };

        let concrete_fields = if let Some(params) = self.struct_generics.get(&base_name) {
            let args = named.generics.as_ref().ok_or_else(|| {
                CodegenError::new(format!(
                    "generic struct `{base_name}` requires concrete type arguments"
                ))
            })?;
            if params.len() != args.len() {
                return Err(CodegenError::new(format!(
                    "generic struct `{base_name}` expected {} type arguments, got {}",
                    params.len(),
                    args.len()
                )));
            }
            let substitutions: HashMap<String, ast::Type> =
                params.iter().cloned().zip(args.iter().cloned()).collect();
            template_fields
                .iter()
                .map(|(name, ty)| {
                    (
                        name.clone(),
                        Self::substitute_generic_type(ty, &substitutions),
                    )
                })
                .collect::<Vec<_>>()
        } else {
            template_fields
        };

        self.struct_fields
            .insert(key.clone(), concrete_fields.clone());

        let mut lowered = Vec::with_capacity(concrete_fields.len());
        for (_, field_ty) in &concrete_fields {
            lowered.push(self.lower_basic_type(field_ty)?);
        }
        self.set_struct_layout(struct_ty, &base_name, lowered)?;
        Ok(struct_ty)
    }

    /// Gives `struct_ty` the body of struct `name`, whose fields lower to
    /// `fields`. LLVM has no attribute for the alignment of a struct, so
    /// `#[align(n)]` adds a last field that takes no space and has alignment
    /// `n`. It raises the alignment, and pads the size, wherever the type is
    /// used. The declared fields keep their indices.
    pub(crate) fn set_struct_layout(
        &self,
        struct_ty: StructType<'ctx>,
        name: &str,
        mut fields: Vec<BasicTypeEnum<'ctx>>,
    ) -> CodegenResult<()> {
        let attributes = self.struct_attributes.get(name);
        let is_packed = attributes.is_some_and(|attributes| attributes.packed);
        if let Some(align) = attributes.and_then(|attributes| attributes.align) {
            let align = align as u32;
            let natural = self.context.struct_type(&fields, false);
            if !natural.is_sized() {
                return Err(CodegenError::new(msg::aligned_struct_undefined(name)));
            }
            let target_data = self.target_data();
            if target_data.get_abi_alignment(&natural) < align {
                // A vector, because no declared field has one: the C ABI has to
                // tell this field from a declared array of no elements.
                let vector = self.context.i8_type().vec_type(align);
                if target_data.get_abi_alignment(&vector) != align {
                    return Err(CodegenError::new(msg::no_type_of_alignment(align)));
                }
                fields.push(vector.array_type(0).into());
            }
        }
        struct_ty.set_body(&fields, is_packed);
        Ok(())
    }

    /// An LLVM type whose size and alignment are `align` bytes.
    fn type_of_alignment(&self, align: u32) -> CodegenResult<BasicTypeEnum<'ctx>> {
        let target_data = self.target_data();
        let i8_type = self.context.i8_type();
        [
            i8_type,
            self.context.i16_type(),
            self.context.i32_type(),
            self.context.i64_type(),
            self.context.i128_type(),
        ]
        .into_iter()
        .map(BasicTypeEnum::from)
        // No integer type has an alignment above 16. A vector has its size's.
        .chain([i8_type.vec_type(align).into()])
        .find(|ty| target_data.get_abi_alignment(ty) == align)
        .ok_or_else(|| CodegenError::new(msg::no_type_of_alignment(align)))
    }

    pub(crate) fn enum_backing_type_for_named(
        &self,
        named: &ast::NamedType,
    ) -> Option<ast::PrimitiveType> {
        if named.path.len() != 1 {
            return None;
        }
        self.enum_backing_types.get(&named.path[0].name).cloned()
    }

    pub(crate) fn enum_member_constant(
        &self,
        enum_name: &str,
        variant_name: &str,
    ) -> Option<BasicValueEnum<'ctx>> {
        let backing = self.enum_backing_types.get(enum_name)?;
        let value = self.enum_variants.get(enum_name)?.get(variant_name)?;
        let int_ty = match backing {
            ast::PrimitiveType::I8 | ast::PrimitiveType::U8 => self.context.i8_type(),
            ast::PrimitiveType::I16 | ast::PrimitiveType::U16 => self.context.i16_type(),
            ast::PrimitiveType::I32 | ast::PrimitiveType::U32 => self.context.i32_type(),
            ast::PrimitiveType::I64 | ast::PrimitiveType::U64 => self.context.i64_type(),
            ast::PrimitiveType::I128 | ast::PrimitiveType::U128 => self.context.i128_type(),
            _ => return None,
        };
        let raw = *value as u128;
        let words = if int_ty.get_bit_width() <= 64 {
            vec![raw as u64]
        } else {
            vec![raw as u64, (raw >> 64) as u64]
        };
        Some(
            int_ty
                .const_int_arbitrary_precision(&words)
                .as_basic_value_enum(),
        )
    }

    pub(crate) fn path_name(path: &[ast::Identifier]) -> String {
        path.iter()
            .map(|segment| segment.name.as_str())
            .collect::<Vec<_>>()
            .join("::")
    }

    pub(crate) fn sanitize_monomorph(value: &str) -> String {
        let mut out = String::new();
        let mut last_underscore = false;
        for ch in value.chars() {
            if ch.is_ascii_alphanumeric() {
                out.push(ch);
                last_underscore = false;
            } else if !last_underscore {
                out.push('_');
                last_underscore = true;
            }
        }
        if out.is_empty() { "_".to_string() } else { out }
    }

    pub(crate) fn monomorph_owner_name_from_named(named: &ast::NamedType) -> String {
        let base = Self::named_type_name(named);
        if let Some(args) = &named.generics {
            let parts = args
                .iter()
                .map(|arg| crate::mangling::sanitize_type_key(&Type::from_ast(arg).canonical_key()))
                .collect::<Vec<_>>();
            if parts.is_empty() {
                base
            } else {
                format!("{}__{}", base, parts.join("_"))
            }
        } else {
            base
        }
    }

    pub(crate) fn mangle_method_name(owner: &str, method: &str) -> String {
        format!("{owner}__{method}")
    }

    /// Full canonical signature of a free function item (concrete types),
    /// used for overload detection and collision-safe symbol hashing.
    pub(crate) fn free_signature_from_ast(
        params: &[ast::Parameter],
        return_type: Option<&ast::Type>,
        is_variadic: bool,
    ) -> FreeFunctionSig {
        FreeFunctionSig {
            params: params
                .iter()
                .map(|param| {
                    let mut ty = Type::from_ast(&param.param_type);
                    if param.is_variadic {
                        ty = Type::Slice {
                            element: Box::new(ty),
                        };
                    }
                    ty.canonical_key()
                })
                .collect(),
            return_type: return_type.map(|ret| Type::from_ast(ret).canonical_key()),
            is_variadic: is_variadic || params.iter().any(|p| p.is_variadic),
            declaration: None,
            is_generic_instance: false,
            of_trait: None,
        }
    }

    /// LLVM symbol for a free function: the plain name when the name has a
    /// single signature, `{name}__{hash}` when overloaded (see
    /// crate::mangling for the collision guarantees).
    pub(crate) fn free_function_symbol_name(&self, name: &str, sig: &FreeFunctionSig) -> String {
        if self
            .free_function_sigs
            .get(name)
            .is_some_and(|sigs| sigs.len() > 1)
        {
            crate::mangling::overloaded_free_function_symbol(
                name,
                &sig.params,
                sig.return_type.as_deref(),
                sig.is_variadic,
            )
        } else {
            name.to_string()
        }
    }

    /// Record a source function name -> LLVM symbol so call sites can
    /// enumerate overload candidates. Only overloaded names need entries;
    /// single-signature and extern names resolve through the plain-name
    /// fallback.
    pub(crate) fn register_source_function_symbol(&mut self, source: &str, symbol: &str) {
        if source == symbol {
            return;
        }
        self.source_function_symbols
            .entry(source.to_string())
            .or_default()
            .push(symbol.to_string());
    }

    pub(crate) fn effective_function_symbol<'a>(&'a self, source: &'a str) -> &'a str {
        // Sanitized builds declare the user's `main` as `__silver_main` (the
        // CRT owns `main`), so a function value `main` must name that symbol.
        if source == "main"
            && self.sanitize.any()
            && !self.imported_function_links.contains_key(source)
            && self.module.get_function("__silver_main").is_some()
        {
            return "__silver_main";
        }
        self.imported_function_links
            .get(source)
            .map(String::as_str)
            .unwrap_or(source)
    }

    /// The candidates without type parameters. When `of_trait` is `Some`,
    /// restricts to methods declared in an `impl <trait> for ...` block.
    pub(crate) fn plain_method_candidates(
        &self,
        owner: &str,
        method: &str,
        of_trait: Option<&str>,
    ) -> Vec<String> {
        let key = (owner.to_string(), method.to_string());
        let signatures = self.method_overload_signatures.get(&key).into_iter().flatten();
        let plain = signatures.filter(|sig| {
            !sig.is_generic_instance
                && of_trait.is_none_or(|trait_name| sig.of_trait.as_deref() == Some(trait_name))
        });
        plain.map(|sig| self.overloaded_method_symbol_name(owner, method, sig)).collect()
    }

    /// Codegen symbol for `(owner, method)` with the given full signature
    /// (params including the receiver, return, variadic). Every method
    /// symbol carries an FNV-1a-64 hash of its full signature, so distinct
    /// methods — even ones whose (owner, method) strings concatenate
    /// identically, e.g. `Foo.bar__baz` vs `Foo__bar.baz` — never collide.
    pub(crate) fn overloaded_method_symbol_name(
        &self,
        owner: &str,
        method: &str,
        sig: &FreeFunctionSig,
    ) -> String {
        crate::mangling::method_symbol(
            owner,
            method,
            &sig.params,
            sig.return_type.as_deref(),
            sig.is_variadic,
            sig.declaration.as_deref(),
        )
    }

    pub(crate) fn method_signature(impl_item: &ast::ImplItem, method: &ast::ImplFunction) -> FreeFunctionSig {
        let generic_decl = instance_declaration(&method.attributes).map(str::to_string);
        let is_generic_instance = generic_decl.is_some();
        let of_trait = impl_item
            .trait_ref
            .as_ref()
            .and_then(|trait_ref| trait_ref.path.last())
            .map(|id| id.name.clone());
        let declaration = generic_decl.or_else(|| {
            impl_item
                .trait_ref
                .as_ref()
                .map(|_| crate::semantic::methods::method_declaration(impl_item, method))
        });
        let sig = Self::free_signature_from_ast(&method.parameters, method.return_type.as_ref(), method.is_variadic);
        FreeFunctionSig { declaration, is_generic_instance, of_trait, ..sig }
    }

    pub(crate) fn cast_symbol(&self, owner: &str, cast: &ast::ImplCast) -> String {
        let sig = Self::free_signature_from_ast(&cast.parameters, Some(&cast.target_type), false);
        self.overloaded_method_symbol_name(owner, &Self::cast_method_name(&cast.target_type), &sig)
    }

    /// Candidate symbols for a call to `(owner, method)` — one hashed symbol
    /// per recorded signature. Falls back to the classic `<Owner>__<method>`
    /// name when the signature table has no entry (e.g. methods materialized
    /// lazily before registration).
    pub(crate) fn overloaded_method_candidates(&self, owner: &str, method: &str) -> Vec<String> {
        let key = (owner.to_string(), method.to_string());
        match self.method_overload_signatures.get(&key) {
            Some(signatures) if !signatures.is_empty() => signatures
                .iter()
                .map(|sig| self.overloaded_method_symbol_name(owner, method, sig))
                .collect(),
            _ => vec![Self::mangle_method_name(owner, method)],
        }
    }

    /// The return type of the overload a free-function call resolves to,
    /// when the callee names an overload set. `None` leaves the caller's own lookup, which
    /// reads the first signature under the name, to the unambiguous cases.
    /// A borrowed call result (`&make(1, 2)`) is spilled with this type, so
    /// it must be the overload the call itself emits.
    fn overloaded_call_return_type(&mut self, expr: &ast::Expression) -> Option<Option<ast::Type>> {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Call {
                function,
                arguments,
            } => {
                let ast::ExpressionKind::Identifier(ident) = function.kind.as_ref() else {
                    return None;
                };
                if self
                    .source_function_symbols
                    .get(&ident.name)
                    .is_none_or(|set| set.len() < 2)
                {
                    return None;
                }
                let symbol = self
                    .resolve_free_function_symbol(&ident.name, arguments, ident.span)
                    .ok()?;
                self.signature_for_name(&symbol).map(|sig| sig.return_type)
            }
            _ => None,
        }
    }

    /// The return type of `receiver.method(arguments)`. The receiver's
    /// owners are resolved once: an overloaded method takes the return type
    /// of the overload the call selects (a borrowed result is spilled with
    /// it), any other the first signature found under an owner. Resolving
    /// the receiver twice per level would double the work at every level
    /// of a method chain. Selecting an overload may declare it in the
    /// module; it emits no instructions.
    fn method_call_return_type(
        &mut self,
        receiver: &ast::Expression,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
    ) -> Option<ast::Type> {
        let (owners, receiver_type) = self.receiver_owner(receiver);
        let generic = receiver_type.map_or_else(Vec::new, |ty| self.generic_methods(&ty, &method.name, None));
        let imported_overloads: usize = owners
            .iter()
            .filter_map(|owner| {
                self.source_function_symbols
                    .get(&format!("{owner}::{}", method.name))
            })
            .map(Vec::len)
            .sum();
        if self.overloaded_method_names.contains(&method.name) || imported_overloads > 1 || generic.len() > 1 {
            let overloads: usize = owners
                .iter()
                .map(|owner| self.overloaded_method_candidates(owner, &method.name).len())
                .sum::<usize>()
                + imported_overloads
                + generic.len();
            if overloads > 1
                && let Ok(Some((symbol, _))) =
                    self.select_method_overload_among(&owners, generic.clone(), None, receiver, method, arguments)
                && let Some(sig) = self.signature_for_name(&symbol)
            {
                return sig.return_type;
            }
        }
        for owner_name in &owners {
            for mangled in self.overloaded_method_candidates(owner_name, &method.name) {
                if let Some(sig) = self.signature_for_name(&mangled)
                    && sig.return_type.is_some()
                {
                    return sig.return_type;
                }
            }
            let method_key = format!("{owner_name}::{}", method.name);
            for imported_link in self
                .source_function_symbols
                .get(&method_key)
                .into_iter()
                .flatten()
                .chain(self.imported_function_links.get(&method_key))
            {
                if let Some(sig) = self.signature_for_name(imported_link)
                    && sig.return_type.is_some()
                {
                    return sig.return_type;
                }
            }
        }
        if let Some(method) = generic.into_iter().next() {
            return method.return_type;
        }
        self.signature_for_name(&method.name)
            .and_then(|sig| sig.return_type)
    }

    /// Pure (side-effect-free) type of an argument expression, used to match
    /// overload candidates. Covers identifiers, literals, casts, references,
    /// and call/method-call return types; avoids `resolve_lvalue_ptr`, which
    /// emits IR for field/index/deref addresses.
    pub(crate) fn resolve_argument_type(&mut self, expr: &ast::Expression) -> Option<ast::Type> {
        if let Some(shaped) = self.resolve_argument_type_shape(expr) {
            return Some(shaped);
        }
        self.recorded_expr_type(expr)
    }

    fn resolve_argument_type_shape(&mut self, expr: &ast::Expression) -> Option<ast::Type> {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Call { .. }
                if let Some(return_type) = self.overloaded_call_return_type(expr) =>
            {
                return_type
            }
            ast::ExpressionKind::TypeName(ty) => Some(ty.clone()),
            ast::ExpressionKind::Identifier(identifier) => self.lookup_value_type(&identifier.name),
            ast::ExpressionKind::Cast { target_type, .. } => Some((**target_type).clone()),
            ast::ExpressionKind::Reference {
                is_mutable,
                expression,
            } => {
                let inner_ty = self.resolve_argument_type(expression)?;
                Some(reference_to(inner_ty, *is_mutable, refers_to_reference(expr), expr.span))
            }
            ast::ExpressionKind::Literal(ast::Literal::Null) => expr.ty.get(),
            ast::ExpressionKind::Literal(lit) => literal_type(lit, expr.span),
            ast::ExpressionKind::Match { expression, arms } => {
                let scrutinee_ty = self.resolve_argument_type(expression);
                let mut result = None;
                for arm in arms {
                    let mut bindings = HashMap::default();
                    if let Some(scrutinee_ty) = &scrutinee_ty {
                        self.collect_match_pattern_types(&arm.pattern, scrutinee_ty, &mut bindings);
                    } else if Self::match_pattern_binds(&arm.pattern) {
                        return None;
                    }
                    self.argument_type_scopes.push(bindings);
                    let arm_ty = self.resolve_argument_type(&arm.body);
                    self.argument_type_scopes.pop();
                    let arm_ty = arm_ty?;
                    if result.is_none() {
                        result = Some(arm_ty);
                    }
                }
                result
            }
            ast::ExpressionKind::Call { function, .. } => {
                if let ast::ExpressionKind::Identifier(ident) = function.kind.as_ref()
                    && let Some(sig) = self.signature_for_name(&ident.name)
                {
                    return sig.return_type.clone();
                }
                None
            }
            ast::ExpressionKind::MethodCall {
                receiver,
                method,
                arguments,
            } => Self::chosen_return_type(expr, &method.name)
                .or_else(|| self.method_call_return_type(receiver, method, arguments)),
            ast::ExpressionKind::FieldAccess { object, field } => {
                let mut obj_ty = self.resolve_argument_type(object)?;
                loop {
                    let inner = match obj_ty.kind.as_ref() {
                        ast::TypeKind::Pointer(ptr) => Some((*ptr.inner).clone()),
                        ast::TypeKind::Reference(reference) => Some((*reference.inner).clone()),
                        _ => None,
                    };
                    match inner {
                        Some(next) => obj_ty = next,
                        None => break,
                    }
                }
                if let ast::TypeKind::Named(named) = obj_ty.kind.as_ref() {
                    let _ = self.ensure_named_struct_type(named);
                }
                for candidate in Self::owner_name_candidates_from_type(&obj_ty) {
                    if let Some(fields) = self.struct_fields.get(&candidate) {
                        if let Some((_, field_ty)) =
                            fields.iter().find(|(name, _)| *name == field.name)
                        {
                            return Some(field_ty.clone());
                        }
                    }
                }
                None
            }
            ast::ExpressionKind::Index { .. } if let Some(element) = Self::chosen_return_type(expr, "__index_get") => {
                Some(element)
            }
            ast::ExpressionKind::Index { object, index } => {
                let obj_ty = self.resolve_argument_type(object)?;
                // Indexing through a reference indexes its referent: `a[0]`
                // on `&S[2]` is an `S`, not the array.
                let obj_ty = match obj_ty.kind.as_ref() {
                    ast::TypeKind::Reference(reference)
                        if matches!(
                            reference.inner.kind.as_ref(),
                            ast::TypeKind::Array(_)
                                | ast::TypeKind::Slice(_)
                                | ast::TypeKind::Tuple(_)
                                | ast::TypeKind::Named(_)
                                | ast::TypeKind::Primitive(ast::PrimitiveType::Str)
                        ) =>
                    {
                        (*reference.inner).clone()
                    }
                    _ => obj_ty,
                };
                match obj_ty.kind.as_ref() {
                    ast::TypeKind::Pointer(ptr) => Some((*ptr.inner).clone()),
                    ast::TypeKind::Reference(reference) => Some((*reference.inner).clone()),
                    ast::TypeKind::Array(array) => Some((*array.element_type).clone()),
                    ast::TypeKind::Tuple(elements) => match index.kind.as_ref() {
                        ast::ExpressionKind::Literal(ast::Literal::Integer(value)) => {
                            usize::try_from(*value)
                                .ok()
                                .and_then(|i| elements.get(i).cloned())
                        }
                        _ => None,
                    },
                    ast::TypeKind::Primitive(ast::PrimitiveType::Str) => {
                        Some(primitive_type(ast::PrimitiveType::U8, expr.span))
                    }
                    ast::TypeKind::Slice(slice) => Some((*slice.element_type).clone()),
                    ast::TypeKind::Named(named) => {
                        if let Some(args) = &named.generics
                            && let Some(first) = args.first()
                        {
                            return Some(first.clone());
                        }
                        // IndexedAccess impl: the `__index_get` return type is
                        // the element type (e.g. String -> u8).
                        for owner in Self::owner_name_candidates_from_type(&obj_ty) {
                            for mangled in self.overloaded_method_candidates(&owner, "__index_get")
                            {
                                if let Some(sig) = self.signature_for_name(&mangled) {
                                    return sig.return_type;
                                }
                            }
                        }
                        None
                    }
                    _ => None,
                }
            }
            ast::ExpressionKind::Slice { object, .. } => {
                let obj_ty = self.resolve_argument_type(object)?;
                match obj_ty.kind.as_ref() {
                    ast::TypeKind::Array(array) => {
                        Some(slice_of((*array.element_type).clone(), object.span))
                    }
                    ast::TypeKind::Primitive(ast::PrimitiveType::Str) => {
                        let byte = primitive_type(ast::PrimitiveType::U8, object.span);
                        Some(slice_of(byte, object.span))
                    }
                    ast::TypeKind::Slice(_) => Some(obj_ty),
                    _ => None,
                }
            }
            ast::ExpressionKind::Binary { left, operator, right } => {
                if yields_bool(operator) {
                    Some(primitive_type(ast::PrimitiveType::Bool, expr.span))
                } else if operator.is_range() {
                    self.recorded_expr_type(expr)
                } else {
                    let left_ty = peel_primitive_reference(self.resolve_argument_type(left));
                    if left_ty.as_ref().is_some_and(|ty| self.overloads_operator(operator, ty, right)) {
                        return self.overloaded_operator_type(expr).or(left_ty);
                    }
                    numeric_binary_result(expr, left_ty)
                }
            }
            ast::ExpressionKind::Unary { operand, operator } => match operator {
                ast::UnaryOperator::Dereference => {
                    // `*p` — the pointee type, not the pointer itself.
                    let pointee = self.resolve_argument_type(operand)?;
                    match pointee.kind.as_ref() {
                        ast::TypeKind::Pointer(ptr) => Some((*ptr.inner).clone()),
                        ast::TypeKind::Reference(reference) => Some((*reference.inner).clone()),
                        _ => None,
                    }
                }
                _ => {
                    let operand_ty = self.resolve_argument_type(operand);
                    self.unary_result(expr, operator, operand_ty)
                }
            },
            ast::ExpressionKind::Move(inner) | ast::ExpressionKind::Comptime(inner) => {
                self.resolve_argument_type(inner)
            }
            ast::ExpressionKind::Ternary { then_expr, else_expr, .. } => {
                let typed = ternary_typed_branches(then_expr, else_expr);
                let recorded = expr.ty.get().filter(|_| typed.is_empty());
                recorded.or_else(|| typed.iter().find_map(|branch| self.resolve_argument_type(branch)))
            }
            ast::ExpressionKind::UnwrapOr { value: _, fallback } => self
                .resolve_receiver_type(expr)
                .or_else(|| self.resolve_argument_type(fallback)),
            _ => None,
        }
    }

    fn match_pattern_binds(pattern: &ast::Pattern) -> bool {
        match &pattern.kind {
            ast::PatternKind::Identifier(_) | ast::PatternKind::Move(_) => true,
            ast::PatternKind::Tuple(patterns) => patterns.iter().any(Self::match_pattern_binds),
            ast::PatternKind::Enum { data, .. } => {
                data.as_deref().is_some_and(Self::match_pattern_binds)
            }
            ast::PatternKind::Struct { fields, .. } => fields
                .iter()
                .any(|field| field.pattern.as_ref().is_none_or(Self::match_pattern_binds)),
            _ => false,
        }
    }

    fn collect_match_pattern_types(
        &self,
        pattern: &ast::Pattern,
        ty: &ast::Type,
        bindings: &mut HashMap<String, ast::Type>,
    ) {
        match &pattern.kind {
            ast::PatternKind::Identifier(identifier) | ast::PatternKind::Move(identifier) => {
                bindings.insert(identifier.name.clone(), ty.clone());
            }
            ast::PatternKind::Tuple(patterns) => {
                if let ast::TypeKind::Tuple(types) = ty.kind.as_ref() {
                    for (pattern, ty) in patterns.iter().zip(types) {
                        self.collect_match_pattern_types(pattern, ty, bindings);
                    }
                }
            }
            ast::PatternKind::Enum { variant, data, .. } => {
                let Some(named) = Self::extract_named_type_owned(ty) else {
                    return;
                };
                let enum_name = Self::named_type_name(&named);
                let Some(payload_types) = self
                    .enum_variant_payload_types
                    .get(&enum_name)
                    .and_then(|variants| variants.get(&variant.name))
                    .cloned()
                else {
                    return;
                };
                let substitutions = self.type_arguments(&enum_name, &named);
                let payload_types: Vec<ast::Type> = payload_types
                    .iter()
                    .map(|ty| {
                        if substitutions.is_empty() {
                            ty.clone()
                        } else {
                            Self::substitute_generic_type(ty, &substitutions)
                        }
                    })
                    .collect();
                if let Some(data) = data {
                    match &data.kind {
                        ast::PatternKind::Tuple(patterns) => {
                            for (pattern, ty) in patterns.iter().zip(&payload_types) {
                                self.collect_match_pattern_types(pattern, ty, bindings);
                            }
                        }
                        _ => {
                            if let Some(ty) = payload_types.first() {
                                self.collect_match_pattern_types(data, ty, bindings);
                            }
                        }
                    }
                }
            }
            _ => {}
        }
    }

    pub(crate) fn cast_method_name(target_type: &ast::Type) -> String {
        crate::mangling::cast_method(&Type::from_ast(target_type))
    }

    pub(crate) fn owner_name_from_type(ty: &ast::Type) -> Option<String> {
        match ty.kind.as_ref() {
            ast::TypeKind::Array(_) => Some(crate::mangling::array_owner(
                &Type::from_ast(ty).canonical_key(),
            )),
            ast::TypeKind::Named(named) => Some(Self::monomorph_owner_name_from_named(named)),
            ast::TypeKind::Reference(reference) => Self::owner_name_from_type(&reference.inner),
            ast::TypeKind::Pointer(pointer) => Self::owner_name_from_type(&pointer.inner),
            ast::TypeKind::Primitive(p) => Some(format!("{:?}", p).to_lowercase()),
            _ => None,
        }
    }

    pub(crate) fn owner_name_candidates_from_type(ty: &ast::Type) -> Vec<String> {
        match ty.kind.as_ref() {
            ast::TypeKind::Array(_) => Self::owner_name_from_type(ty).into_iter().collect(),
            ast::TypeKind::Named(named) => {
                let mut out = Vec::new();
                let monomorph = Self::monomorph_owner_name_from_named(named);
                out.push(monomorph.clone());
                let key = Self::named_type_key(named);
                if key != monomorph {
                    out.push(key);
                }
                let base = Self::named_type_name(named);
                if base != monomorph {
                    out.push(base);
                }
                out
            }
            ast::TypeKind::Reference(reference) => {
                Self::owner_name_candidates_from_type(&reference.inner)
            }
            ast::TypeKind::Pointer(pointer) => {
                Self::owner_name_candidates_from_type(&pointer.inner)
            }
            ast::TypeKind::Slice(slice) => {
                let named = ast::NamedType {
                    path: vec![ast::Identifier {
                        name: "Slice".to_string(),
                        span: ty.span,
                    }],
                    generics: Some(vec![*slice.element_type.clone()]),
                };
                Self::owner_name_candidates_from_type(&ast::Type {
                    kind: Box::new(ast::TypeKind::Named(named)),
                    span: ty.span,
                })
            }
            ast::TypeKind::Primitive(p) => vec![format!("{:?}", p).to_lowercase()],
            _ => Vec::new(),
        }
    }

    pub(crate) fn substitute_block_types(
        block: &mut ast::Block,
        mapping: &HashMap<String, ast::Type>,
    ) {
        SubstituteTypes(mapping).block(block);
    }

    /// After substituting generic types in a cloned body, rewrite any remaining
    /// TypeName-style generic function calls (e.g. `alloc<i32>(4)`) to Identifier
    /// calls (e.g. `alloc__i32_i64(4)`). Uses the LLVM module to look up whether
    /// a monomorphized function with the expected mangled name was already declared.
    pub(crate) fn rewrite_call_sites_in_block(&self, block: &mut ast::Block) {
        RewriteCallSites(self).block(block);
    }

    /// Points a `name<T..>(..)` callee at its declared monomorphized instance.
    fn rewrite_generic_callee(&self, function: &mut ast::Expression, arity: usize, call: Span) {
        // Check if this is a TypeName call that should be rewritten.
        if let ast::ExpressionKind::TypeName(ty) = function.kind.as_mut()
            && let ast::TypeKind::Named(named) = ty.kind.as_mut()
            && let Some(generics) = &named.generics
            && !generics.is_empty()
            && generics.iter().all(|g| !self.type_has_type_param(g))
        {
            // All concrete args -> this is a generic function call.
            // Monomorphized instances are declared in Pass 1a under
            // `{name}__{K}_{args}__{P}_{params}__{hash}`; match the
            // registered instance with the same type-arg count and
            // list and the same value arity (P = arity).
            let fn_name = named
                .path
                .iter()
                .map(|id| id.name.as_str())
                .collect::<Vec<_>>()
                .join(".");
            let rhs_args: Vec<Type> = generics.iter().map(Type::from_ast).collect();
            let arg_keys = rhs_args
                .iter()
                .map(|ty| crate::mangling::sanitize_type_key(&ty.canonical_key()))
                .collect::<Vec<_>>();
            let base_prefix = format!("{fn_name}__{}_{}__", arg_keys.len(), arg_keys.join("_"));
            // The params part is `{P}_{param1}_{param2}__{hash}`: after
            // the value-arity count comes a single underscore, then the
            // sanitized param types.
            let param_prefix = format!("{base_prefix}{}_", arity);
            let found = if let Some(chosen) = self.imported_templates.chosen(call) {
                // Until the chosen instance is declared the call stays as it is.
                let templates = self.generic_function_templates.get(&fn_name).into_iter().flatten();
                let template = templates.map(|(template, _)| template).find(|template| signature(template) == *chosen);
                let instance = template.map(|template| {
                    let params = template_type_params(template);
                    let mapping = params.into_iter().zip(rhs_args.iter().cloned()).collect();
                    mangle_function_instance(template, &rhs_args, &mapping)
                });
                instance.filter(|instance| self.function_name_to_symbol.contains_key(instance))
            } else {
                let names = self.function_name_to_symbol.keys();
                names.filter(|name| name.starts_with(&param_prefix)).min_by_key(|name| name.len()).cloned()
            };
            if let Some(mangled) = found {
                *function = ast::Expression {
                    kind: Box::new(ast::ExpressionKind::Identifier(ast::Identifier {
                        name: mangled,
                        span: function.span,
                    })),
                    span: function.span,
                    ty: Default::default(),
                    methods: Default::default(),
                };
            }
        }
    }

    /// Emit generic free-function instances referenced by `block` that the
    /// semantic monomorph pass never requested — nested calls inside
    /// lazily instantiated generic impl methods (e.g. `realloc<T>` inside
    /// `Vec<T>.push`). Two-phase: declare every reachable instance first
    /// (so call-site rewriting sees them), then emit the bodies.
    fn emit_missing_generic_free_instances(
        &mut self,
        outer_body: &mut ast::Block,
    ) -> CodegenResult<()> {
        // Worklist of (template name, concrete type args, value arity, call).
        let mut pending: Vec<(String, Vec<ast::Type>, usize, Span)> = Vec::new();
        ConcreteGenericCalls(&mut pending).block(outer_body);
        // The instance that holds each pending call.
        let mut callers = vec![self.late_caller.clone(); pending.len()];
        let mut declared: FxHashSet<String> = FxHashSet::default();
        let mut bodies: Vec<(ast::FunctionItem, String)> = Vec::new();
        let mut i = 0;
        while i < pending.len() {
            let (fn_name, args, arg_count, call) = pending[i].clone();
            let caller = callers[i].clone();
            i += 1;
            let Some(templates) = self.generic_function_templates.get(&fn_name) else {
                continue;
            };
            // Without the checker's choice, one of several overloads would be a guess.
            let chosen = self.imported_templates.chosen(call);
            let mut fitting = templates.iter().filter(|(template, _)| {
                template.parameters.len() == arg_count
                    && chosen.is_none_or(|chosen| signature(template) == *chosen)
                    && template.generics.as_ref().is_some_and(|generics| {
                        let types = generics.params.iter().filter(|param| matches!(param, ast::GenericParam::Type(_)));
                        types.count() == args.len()
                    })
            });
            let (Some((template, template_no_sanitize)), None) = (fitting.next().cloned(), fitting.next()) else {
                continue;
            };
            let Some(generics) = &template.generics else {
                continue;
            };
            let mut mapping: HashMap<String, ast::Type> = HashMap::default();
            let mut type_params: Vec<String> = Vec::new();
            for param in &generics.params {
                if let ast::GenericParam::Type(tp) = param {
                    type_params.push(tp.name.name.clone());
                }
            }
            for (p, a) in type_params.iter().zip(args.iter()) {
                mapping.insert(p.clone(), a.clone());
            }
            let sem_args: Vec<crate::types::Type> =
                args.iter().map(crate::types::Type::from_ast).collect();
            let sem_mapping: HashMap<String, crate::types::Type> = mapping
                .iter()
                .map(|(k, v)| (k.clone(), crate::types::Type::from_ast(v)))
                .collect();
            let instance = mangle_function_instance(
                &template,
                &sem_args,
                &sem_mapping,
            );
            if self.module.get_function(&instance).is_some() || !declared.insert(instance.clone()) {
                continue;
            }
            let name = Type::Named { path: vec![fn_name.clone()], generics: sem_args.clone() }.to_string();
            let declared_at = declaration_key(template.name.span);
            self.late_instances
                .insert(caller.as_deref(), &instance, declared_at, name, sem_args.iter())
                .map_err(|growth| CodegenError { message: growth.message(), span: Some(call) })?;
            // Substitute the body so nested generic calls become concrete
            // and can be collected into the worklist.
            let mut func = template;
            for param in &mut func.parameters {
                param.param_type = Self::substitute_generic_type(&param.param_type, &mapping);
            }
            if let Some(ret) = &mut func.return_type {
                *ret = Self::substitute_generic_type(ret, &mapping);
            }
            self.settle_calls(&mut func.body, &sem_mapping)?;
            Self::substitute_block_types(&mut func.body, &mapping);
            ConcreteGenericCalls(&mut pending).block(&func.body);
            callers.resize(pending.len(), Some(instance.clone()));
            // Declare (signature + symbol table) before any body emission.
            let signature = Self::declared_signature(
                &func.parameters,
                func.return_type.as_ref(),
                func.is_variadic,
            );
            let sig_params = signature.params.clone();
            self.register_function_signature(&instance, signature);
            self.register_source_function_symbol(&fn_name, &instance);
            let fn_ty = self.lower_function_type(
                &sig_params,
                func.return_type.as_ref(),
                func.is_variadic,
                None,
            )?;
            let lazy_fn = self.module.add_function(&instance, fn_ty, None);
            self.apply_function_linkage(lazy_fn, &ast::Visibility::Private, &[]);
            if template_no_sanitize {
                self.no_sanitize_fns.insert(instance.clone());
            }
            bodies.push((func, instance));
        }
        // Second phase: rewrite + emit every declared body (all instances
        // exist now, so call-site rewriting resolves them).
        for (mut func, instance) in bodies {
            self.rewrite_call_sites_in_block(&mut func.body);
            let function = self
                .module
                .get_function(&instance)
                .ok_or_else(|| CodegenError::new(format!("missing instance {instance}")))?;
            let caller = self.late_caller.replace(instance.clone());
            self.emit_nested_function(
                function,
                &func.parameters,
                func.return_type.as_ref(),
                &func.body,
                &instance,
                &func.name.span,
                false,
            )?;
            self.late_caller = caller;
        }
        // Re-rewrite the outer body now that its callees exist: the earlier
        // rewrite (before declaration) left concrete generic calls in
        // TypeName form, which codegen resolves through the legacy mangling.
        self.rewrite_call_sites_in_block(outer_body);
        Ok(())
    }

    /// Check if an AST type contains any unresolved type parameter (which would
    /// mean it's still a generic type, not a concrete instantiation).
    pub(crate) fn type_has_type_param(&self, ty: &ast::Type) -> bool {
        match ty.kind.as_ref() {
            ast::TypeKind::Primitive(_) => false,
            ast::TypeKind::Named(named) => {
                // A singleton named type with no generics and uppercase first
                // char is likely a type parameter — UNLESS a concrete type
                // claims the name (a user struct may be named `Item` or
                // `Cookie`, which the uppercase heuristic would otherwise
                // misread as a parameter and silently skip instantiating).
                if named.path.len() == 1 && named.generics.is_none() {
                    let name = &named.path[0].name;
                    let first = name.chars().next();
                    if matches!(first, Some(c) if c.is_uppercase())
                        && !(self.struct_fields.contains_key(name)
                            || self.enum_backing_types.contains_key(name)
                            || self.type_aliases.contains(name))
                    {
                        return true;
                    }
                    false
                } else if let Some(generics) = &named.generics {
                    generics.iter().any(|g| self.type_has_type_param(g))
                } else {
                    false
                }
            }
            ast::TypeKind::Pointer(ptr) => self.type_has_type_param(&ptr.inner),
            ast::TypeKind::Reference(inner) => self.type_has_type_param(&inner.inner),
            ast::TypeKind::Optional(inner) => self.type_has_type_param(inner),
            ast::TypeKind::Slice(slice) => self.type_has_type_param(&slice.element_type),
            ast::TypeKind::Array(arr) => self.type_has_type_param(&arr.element_type),
            _ => false,
        }
    }

    /// Register a monomorphized generic enum (`Optional__i32`) from its base
    /// definition + concrete type-arg mapping: variant tag values, substituted
    /// payload types, and the `{i16, [N x i8]}` payload layout. Called when a
    /// generic enum-impl method is materialized on the fly and the concrete
    /// enum was not yet registered by monomorph.
    pub(crate) fn register_monomorphized_enum(
        &mut self,
        base_name: &str,
        mangled_name: &str,
        mapping: &HashMap<String, ast::Type>,
    ) -> CodegenResult<()> {
        let variants = self
            .enum_variants
            .get(base_name)
            .cloned()
            .unwrap_or_default();
        self.enum_variants
            .insert(mangled_name.to_string(), variants);

        if let Some(backing) = self.enum_backing_types.get(base_name) {
            self.enum_backing_types
                .insert(mangled_name.to_string(), backing.clone());
        }

        let base_payloads = self
            .enum_variant_payload_types
            .get(base_name)
            .cloned()
            .unwrap_or_default();
        let mut substituted: HashMap<String, Vec<ast::Type>> = HashMap::default();
        for (variant, payload) in base_payloads {
            let concrete: Vec<ast::Type> = payload
                .iter()
                .map(|pt| Self::substitute_generic_type(pt, mapping))
                .collect();
            substituted.insert(variant, concrete);
        }
        let layout = self.enum_payload_layout(substituted.values().map(Vec::as_slice))?;
        self.enum_variant_payload_types
            .insert(mangled_name.to_string(), substituted);

        if let Some(struct_ty) = layout {
            self.enum_payload_layouts
                .insert(mangled_name.to_string(), struct_ty);
            self.struct_types
                .insert(mangled_name.to_string(), struct_ty);
        }
        Ok(())
    }

    /// The payload of one variant, laid out as a struct of its field types so
    /// that every field is naturally aligned within the payload storage.
    fn enum_variant_payload_struct(
        &mut self,
        payload_types: &[ast::Type],
    ) -> CodegenResult<StructType<'ctx>> {
        let mut fields = Vec::with_capacity(payload_types.len());
        for payload_type in payload_types {
            let field = self.lower_basic_type(payload_type)?;
            if !field.is_sized() {
                return Err(CodegenError::with_span(
                    "enum payload type is not fully defined",
                    payload_type.span,
                ));
            }
            fields.push(field);
        }
        Ok(self.context.struct_type(&fields, false))
    }

    /// Byte offset of each payload field of one variant, relative to the
    /// enum's payload storage (field 1 of its layout).
    pub(crate) fn enum_payload_field_offsets(
        &mut self,
        payload_types: &[ast::Type],
    ) -> CodegenResult<Vec<u64>> {
        let payload = self.enum_variant_payload_struct(payload_types)?;
        let target_data = self.target_data();
        Ok((0..payload_types.len() as u32)
            .map(|index| target_data.offset_of_element(&payload, index).unwrap_or(0))
            .collect())
    }

    /// The `{ i16 tag, [k x iA] }` layout of a payload enum, or `None` when no
    /// variant carries a payload. The storage element `iA`, or a vector above
    /// 16 bytes, has the alignment of the most-aligned variant payload, so the
    /// payload starts at an offset aligned for every field it can hold.
    pub(crate) fn enum_payload_layout<'a>(
        &mut self,
        variants: impl IntoIterator<Item = &'a [ast::Type]>,
    ) -> CodegenResult<Option<StructType<'ctx>>> {
        let target_data = self.target_data();
        let mut size = 0;
        let mut align = 0;
        for payload_types in variants {
            if payload_types.is_empty() {
                continue;
            }
            let payload = self.enum_variant_payload_struct(payload_types)?;
            size = size.max(target_data.get_abi_size(&payload));
            align = align.max(target_data.get_abi_alignment(&payload));
        }
        if align == 0 {
            return Ok(None);
        }
        let element = self.type_of_alignment(align)?;
        let storage = element.array_type(size.div_ceil(u64::from(align)) as u32);
        Ok(Some(self.context.struct_type(
            &[self.context.i16_type().into(), storage.into()],
            false,
        )))
    }

    /// The registered name whose payload layout describes `scrutinee`, a value
    /// of the enum `enum_name`: its monomorphized instance when it has one. A
    /// generic base layout lowers type parameters to placeholders, so its
    /// payload offset can differ from the instance's.
    pub(crate) fn concrete_enum_name(
        &mut self,
        enum_name: &str,
        scrutinee: &ast::Expression,
    ) -> String {
        if let Some(ty) = self.resolve_receiver_type(scrutinee)
            && let Some(named) = Self::extract_named_type_owned(&ty)
            && named.path.len() == 1
            && named.path[0].name == enum_name
        {
            let monomorph = Self::monomorph_owner_name_from_named(&named);
            if self.enum_payload_layouts.contains_key(&monomorph)
                || self.enum_variant_payload_types.contains_key(&monomorph)
            {
                return monomorph;
            }
        }
        enum_name.to_string()
    }

    /// The payload layout of the registered enum `name`, computed on first
    /// use; `None` when it has no payload variant.
    pub(crate) fn ensure_enum_payload_layout(
        &mut self,
        name: &str,
    ) -> CodegenResult<Option<StructType<'ctx>>> {
        if let Some(layout) = self.enum_payload_layouts.get(name) {
            return Ok(Some(*layout));
        }
        let Some(payloads) = self.enum_variant_payload_types.get(name).cloned() else {
            return Ok(None);
        };
        let layout = self.enum_payload_layout(payloads.values().map(Vec::as_slice))?;
        if let Some(layout) = layout {
            self.enum_payload_layouts.insert(name.to_string(), layout);
            self.struct_types.insert(name.to_string(), layout);
        }
        Ok(layout)
    }

    pub(crate) fn target_data(&self) -> TargetData {
        TargetData::create(self.module.get_data_layout().as_str().to_str().unwrap())
    }

    /// The base name of a type if it is a `Named` with generics, else the type's
    /// own name (single-segment Named) or empty.
    fn named_base_name(ty: &ast::Type) -> String {
        match ty.kind.as_ref() {
            ast::TypeKind::Named(named) if named.generics.is_some() => Self::named_type_name(named),
            ast::TypeKind::Named(named) if named.path.len() == 1 => named.path[0].name.clone(),
            _ => String::new(),
        }
    }

    /// The mangled owner name for a type (e.g. `Optional__i32` for
    /// `Optional<i32>`), or the bare name when not generic.
    fn mangled_name_for_type(ty: &ast::Type) -> String {
        match ty.kind.as_ref() {
            ast::TypeKind::Named(named) => Self::monomorph_owner_name_from_named(named),
            _ => Self::named_base_name(ty),
        }
    }

    /// What the type parameters of a generic impl stand for in its type with
    /// `args`, if the impl is for those and its bounds hold.
    pub(crate) fn impl_mapping(
        &self,
        template: &ast::ImplItem,
        args: &[ast::Type],
    ) -> Option<HashMap<String, ast::Type>> {
        // The type can be a pointer to the one that has the parameters.
        let named = Self::extract_named_type_owned(&template.self_type)?;
        let types = |types: &[ast::Type]| types.iter().map(Type::from_ast).collect::<Vec<_>>();
        let mapping = impl_arguments(template, &types(named.generics.as_ref()?), &types(args), Default::default())?;
        self.methods
            .impl_applies(template, &mapping)
            .then(|| mapping.into_iter().map(|(param, arg)| (param, arg.to_ast())).collect())
    }

    /// The methods called `method_name` that generic impls declare for
    /// `receiver_type`, with `required_trait` only those of its impls.
    pub(crate) fn generic_methods(
        &self,
        receiver_type: &ast::Type,
        method_name: &str,
        required_trait: Option<&str>,
    ) -> Vec<GenericMethod> {
        let Some(named) = Self::extract_named_type_owned(receiver_type) else {
            return Vec::new();
        };
        let Some(args) = &named.generics else {
            return Vec::new();
        };
        let base = Self::named_type_name(&named);
        let mut methods = Vec::new();
        for template in self.generic_impl_templates.get(&base).into_iter().flatten() {
            let trait_name = || template.impl_item.trait_ref.as_ref().and_then(|trait_ref| trait_ref.path.last());
            if required_trait.is_some_and(|required| trait_name().is_none_or(|name| name.name != required)) {
                continue;
            }
            let mut mapping = None;
            for (index, function) in template.methods.iter().enumerate() {
                if function.name.name != method_name || function.generics.is_some() {
                    continue;
                }
                let Some(mapping) = mapping.get_or_insert_with(|| self.impl_mapping(&template.impl_item, args)) else {
                    break;
                };
                methods.push(self.generic_method(template, index, mapping));
            }
        }
        methods
    }

    /// The method `index` of `template` with `mapping` for its type parameters.
    fn generic_method(
        &self,
        template: &std::sync::Arc<ImplTemplate>,
        index: usize,
        mapping: &HashMap<String, ast::Type>,
    ) -> GenericMethod {
        let function = &template.methods[index];
        let types = mapping.iter().map(|(param, ty)| (param.clone(), Type::from_ast(ty))).collect();
        let instance = template.instance(index, types);
        let self_type = Self::substitute_generic_type(&template.impl_item.self_type, mapping);
        let base = Self::extract_named_type_owned(&self_type).map(|named| Self::named_type_name(&named));
        let mut parameters = function.parameters.clone();
        for param in &mut parameters {
            param.param_type = Self::substitute_generic_type(&param.param_type, mapping);
        }
        let return_type =
            function.return_type.as_ref().map(|return_ty| Self::substitute_generic_type(return_ty, mapping));
        GenericMethod {
            template: template.clone(),
            index,
            base: base.unwrap_or_default(),
            owner: Self::owner_name_from_type(&self_type).unwrap_or_default(),
            mapping: mapping.clone(),
            parameters,
            return_type,
            is_variadic: function.is_variadic,
            // It carries a hash of the substituted signature, and agrees with the
            // declaration of the instance in the program.
            symbol: instance.symbol(),
        }
    }

    /// The method that type checking chose for a call, which has an instance
    /// in the program unless the call is in a body that is instantiated here.
    pub(crate) fn chosen_method(&mut self, method: &ast::DeclaredMethod) -> CodegenResult<(String, FunctionValue<'ctx>)> {
        if method.type_arguments.is_empty()
            && let Some(symbol) = self.concrete_method_symbols.get(&method.declaration).cloned()
        {
            let function = self.module.get_function(&symbol);
            let missing = || CodegenError::new(msg::missing_generic_instance(&symbol));
            return function.ok_or_else(missing).map(|function| (symbol, function));
        }
        let templates = self.methods.templates();
        let Some((template, index, types)) = templates.find(method) else {
            return Err(CodegenError::new(msg::missing_generic_instance(&method.declaration)));
        };
        let symbol = template.instance(index, types.clone()).symbol();
        if self.module.get_function(&symbol).is_none() {
            let mapping = types.iter().map(|(param, ty)| (param.clone(), ty.to_ast())).collect();
            let method = self.generic_method(template, index, &mapping);
            self.instantiate_generic_method(method)?;
        }
        let function = self.module.get_function(&symbol);
        let missing = || CodegenError::new(msg::missing_generic_instance(&symbol));
        function.ok_or_else(missing).map(|function| (symbol, function))
    }

    /// The type of `expr`, if it is the result of the chosen method `name`.
    fn chosen_return_type(expr: &ast::Expression, name: &str) -> Option<ast::Type> {
        match expr.methods.get(name)?.choice {
            ast::MethodChoice::Declared(ast::DeclaredMethod {
                signature: Type::Function { return_type, .. }, ..
            }) if *return_type != Type::Unit => Some(return_type.to_ast()),
            _ => None,
        }
    }

    /// Emits a generic impl's method for one type, unless the module has it.
    pub(crate) fn instantiate_generic_method(&mut self, method: GenericMethod) -> CodegenResult<()> {
        let GenericMethod { base: base_name, owner, mapping, symbol: mangled_name, .. } = method;
        let function = &method.template.methods[method.index];
        if self.module.get_function(&mangled_name).is_some() {
            return Ok(());
        }
        let arguments: std::collections::BTreeMap<_, _> =
            mapping.iter().map(|(param, ty)| (param, Type::from_ast(ty))).collect();
        let types: HashMap<_, _> = arguments.iter().map(|(param, ty)| ((*param).clone(), ty.clone())).collect();
        let instance = method.template.instance(method.index, types.clone());
        let (owner_type, name) = (instance.owner(), instance.name());
        self.late_instances
            .insert(
                self.late_caller.as_deref(),
                &mangled_name,
                declaration_key(function.name.span),
                format!("{owner_type}.{}", function.name.name),
                arguments.values(),
            )
            .map_err(|growth| CodegenError { message: growth.message(), span: Some(function.name.span) })?;
        let caller = self.late_caller.replace(mangled_name.clone());
        let mut func = function.clone();
        func.name.name = name;
        self.settle_calls(&mut func.body, &types)?;
        func.parameters = method.parameters;
        func.return_type = method.return_type;
        // Rewrite bare references to the enum's own base name inside
        // the method body (e.g. `Optional.Some(x)` in `impl Optional<T>`
        // instantiated for `Optional<i32>`) so variant construction
        // targets the concrete monomorphized enum.
        let mut body_mapping = mapping.clone();
        body_mapping.insert(
            base_name.clone(),
            ast::Type {
                kind: Box::new(ast::TypeKind::Named(ast::NamedType {
                    path: vec![ast::Identifier {
                        name: owner.clone(),
                        span: func.name.span,
                    }],
                    generics: None,
                })),
                span: func.name.span,
            },
        );
        Self::substitute_block_types(&mut func.body, &body_mapping);
        self.rewrite_call_sites_in_block(&mut func.body);
        // The semantic monomorph pass never saw this method body;
        // emit generic free-function instances it calls (e.g.
        // realloc<i64> in Vec<i64>.push) before emitting the body.
        self.emit_missing_generic_free_instances(&mut func.body)?;

        // If the owner is a generic enum being instantiated on the fly
        // (method call reached before monomorph registered the concrete
        // enum), register the mangled enum's variants, payload types,
        // and layout so enum construction inside the method body can
        // resolve `Optional__i32.Some(...)`.
        if base_name != owner
            && (self.enum_variants.contains_key(&base_name)
                || self.enum_variant_payload_types.contains_key(&base_name))
            && !self.enum_variants.contains_key(&owner)
        {
            self.register_monomorphized_enum(&base_name, &owner, &mapping)?;
        }
        // Also register any generic enum referenced in the signature
        // (e.g. `next() -> Optional<T>` for a struct impl): the return
        // type's concrete enum (`Optional__i32`) must exist before the
        // signature is lowered so it resolves to the 4-byte layout.
        let mut signature_types: Vec<ast::Type> = func
            .parameters
            .iter()
            .map(|p| p.param_type.clone())
            .collect();
        if let Some(ret) = &func.return_type {
            signature_types.push(ret.clone());
        }
        for sig_ty in signature_types {
            let sig_base = Self::named_base_name(&sig_ty);
            let sig_owner = Self::mangled_name_for_type(&sig_ty);
            // The enum's own parameters map to the type's arguments
            // (`T` to `HashMapEntry<i64, i64>` in
            // `Optional<HashMapEntry<i64, i64>>`), not the impl's.
            if sig_base != sig_owner
                && (self.enum_variants.contains_key(&sig_base)
                    || self.enum_variant_payload_types.contains_key(&sig_base))
                && !self.enum_variants.contains_key(&sig_owner)
                && let Some(named) = Self::extract_named_type_owned(&sig_ty)
                && let Some(args) = &named.generics
                && let Some(params) = self.struct_generics.get(&sig_base)
                && params.len() == args.len()
            {
                let enum_mapping = params
                    .iter()
                    .cloned()
                    .zip(args.iter().cloned())
                    .collect::<HashMap<_, _>>();
                self.register_monomorphized_enum(&sig_base, &sig_owner, &enum_mapping)?;
            }
        }

        // Other modules can hold the same instance.
        func.attributes.push(crate::semantic::monomorph::monomorph_instance_attr());
        let signature = Self::declared_signature(
            &func.parameters,
            func.return_type.as_ref(),
            func.is_variadic,
        );
        let function = self.declare_method(&mangled_name, signature, &func.visibility, &func.attributes)?;
        if self.sanitize.address
            && crate::attributes::function_has_no_sanitize(&func.attributes, "address")
        {
            self.no_sanitize_fns.insert(mangled_name.clone());
        }

        let expects_ref = takes_receiver_by_ref(&func.parameters);
        self.method_receivers
            .insert((owner.clone(), func.name.name.clone()), expects_ref);

        let is_drop_method = method
            .template
            .impl_item
            .trait_ref
            .as_ref()
            .is_some_and(|trait_ref| {
                trait_ref
                    .path
                    .last()
                    .is_some_and(|segment| segment.name == "Drop")
            })
            && method.template.methods[method.index].name.name == "drop";

        self.emit_nested_function(
            function,
            &func.parameters,
            func.return_type.as_ref(),
            &func.body,
            &mangled_name,
            &func.name.span,
            is_drop_method,
        )?;
        self.late_caller = caller;
        Ok(())
    }

    /// Finds the methods that a body calls once it is instantiated with `types`.
    fn settle_calls(&self, body: &mut ast::Block, types: &HashMap<String, Type>) -> CodegenResult<()> {
        let settled = self.methods.settle(body, types);
        settled.map_err(|error| CodegenError { message: error.message, span: error.span })
    }

    /// Emits a function in the middle of another, whose state it keeps.
    #[allow(clippy::too_many_arguments)]
    fn emit_nested_function(
        &mut self,
        function: FunctionValue<'ctx>,
        parameters: &[ast::Parameter],
        return_type: Option<&ast::Type>,
        body: &ast::Block,
        name: &str,
        span: &Span,
        is_drop_method: bool,
    ) -> CodegenResult<()> {
        let saved_fn = self.current_fn;
        let saved_block = self.builder.get_insert_block();
        let saved_defers = std::mem::replace(&mut self.defers, vec![Vec::new()]);
        let saved_variables = std::mem::replace(&mut self.variables, vec![HashMap::default()]);
        let saved_argument_types = std::mem::take(&mut self.argument_type_scopes);
        let saved_hidden = std::mem::take(&mut self.hidden_scopes);
        let saved_loops = std::mem::take(&mut self.loop_stack);
        let saved_loop_defers = std::mem::take(&mut self.loop_defers_base);
        let saved_temporaries = std::mem::take(&mut self.rvalue_temporaries);
        let saved_statics = self.static_local_counter;
        let saved_nested = std::mem::replace(&mut self.debug_nested, true);
        let saved_debug = self
            .debug
            .as_mut()
            .map(|debug| (debug.current_subprogram, std::mem::take(&mut debug.current_lexical_blocks)));

        self.emit_function_body(
            function,
            parameters,
            return_type,
            body,
            name,
            span,
            false,
            is_drop_method,
        )?;

        self.current_fn = saved_fn;
        self.defers = saved_defers;
        self.variables = saved_variables;
        self.argument_type_scopes = saved_argument_types;
        self.hidden_scopes = saved_hidden;
        self.loop_stack = saved_loops;
        self.loop_defers_base = saved_loop_defers;
        self.rvalue_temporaries = saved_temporaries;
        self.static_local_counter = saved_statics;
        self.debug_nested = saved_nested;
        if let (Some(debug), Some((subprogram, blocks))) = (self.debug.as_mut(), saved_debug) {
            debug.current_subprogram = subprogram;
            debug.current_lexical_blocks = blocks;
        }
        if let Some(block) = saved_block {
            self.builder.position_at_end(block);
        }
        Ok(())
    }

    /// The type the checker recorded for `expr`, when it is concrete.
    /// Named structs are declared so a later field or method use has a layout.
    ///
    /// `&place` is emitted as a reference struct. The checker spells that
    /// type as a pointer; codegen's existing paths unwrap a reference. Report
    /// it as a reference so those paths see the value they actually built.
    pub(crate) fn recorded_expr_type(&mut self, expr: &ast::Expression) -> Option<ast::Type> {
        let ty = expr.ty.get()?;
        if self.has_generic_placeholder_type(&ty) {
            return None;
        }
        let ty = match (expr.kind.as_ref(), ty.kind.as_ref()) {
            (
                ast::ExpressionKind::Reference { is_mutable, .. },
                ast::TypeKind::Pointer(pointer),
            ) => ast::Type {
                kind: Box::new(ast::TypeKind::Reference(ast::ReferenceType {
                    inner: pointer.inner.clone(),
                    is_mutable: *is_mutable,
                    lifetime: None,
                })),
                span: ty.span,
            },
            _ => ty,
        };
        self.ensure_recorded_type(&ty);
        Some(ty)
    }

    /// The type of `expr`, an operator that is a method of its first operand:
    /// what the method returns, which need not be the operand's type. A compound
    /// assignment has the type that the checker gave it.
    fn overloaded_operator_type(&mut self, expr: &ast::Expression) -> Option<ast::Type> {
        let name = match expr.kind.as_ref() {
            ast::ExpressionKind::Binary { operator, .. } => operator_method_name(operator),
            ast::ExpressionKind::Unary { operator, .. } => unary_operator_method_name(operator),
            _ => None,
        };
        name.and_then(|name| Self::chosen_return_type(expr, name)).or_else(|| self.recorded_expr_type(expr))
    }

    /// The type of a unary operator other than `*`.
    fn unary_result(
        &mut self,
        expr: &ast::Expression,
        operator: &ast::UnaryOperator,
        operand: Option<ast::Type>,
    ) -> Option<ast::Type> {
        if operand.as_ref().is_some_and(|ty| self.defines_operators(ty)) {
            return self.overloaded_operator_type(expr).or(operand);
        }
        match operator {
            ast::UnaryOperator::Not => Some(primitive_type(ast::PrimitiveType::Bool, expr.span)),
            _ => operand,
        }
    }

    /// The checker's integer type for `expr`, ignoring the shape walk.
    /// That walk reports `i32` for every integer literal, which is narrower
    /// than a value such as `4294967296` (#179).
    pub(crate) fn recorded_integer_type(&self, expr: &ast::Expression) -> Option<ast::Type> {
        let ty = expr.ty.get()?;
        if self.has_generic_placeholder_type(&ty) {
            return None;
        }
        match ty.kind.as_ref() {
            ast::TypeKind::Primitive(
                prim @ (ast::PrimitiveType::I8
                | ast::PrimitiveType::I16
                | ast::PrimitiveType::I32
                | ast::PrimitiveType::I64
                | ast::PrimitiveType::I128
                | ast::PrimitiveType::U8
                | ast::PrimitiveType::U16
                | ast::PrimitiveType::U32
                | ast::PrimitiveType::U64
                | ast::PrimitiveType::U128),
            ) => Some(ast::Type {
                kind: Box::new(ast::TypeKind::Primitive(prim.clone())),
                span: ty.span,
            }),
            _ => None,
        }
    }

    /// The checker's type of the bounds of a range: an integer type or `char`.
    pub(crate) fn recorded_range_type(&self, expr: &ast::Expression) -> Option<ast::Type> {
        self.recorded_integer_type(expr).or_else(|| {
            let is_char = |ty: &ast::Type| *ty.kind == ast::TypeKind::Primitive(ast::PrimitiveType::Char);
            expr.ty.get().filter(is_char)
        })
    }

    fn ensure_recorded_type(&mut self, ty: &ast::Type) {
        match ty.kind.as_ref() {
            ast::TypeKind::Named(named) => {
                let _ = self.ensure_named_struct_type(named);
            }
            ast::TypeKind::Reference(reference) => self.ensure_recorded_type(&reference.inner),
            ast::TypeKind::Pointer(pointer) => self.ensure_recorded_type(&pointer.inner),
            ast::TypeKind::Slice(slice) => self.ensure_recorded_type(&slice.element_type),
            ast::TypeKind::Array(array) => self.ensure_recorded_type(&array.element_type),
            ast::TypeKind::Optional(inner) => self.ensure_recorded_type(inner),
            ast::TypeKind::Tuple(items) => {
                for item in items {
                    self.ensure_recorded_type(item);
                }
            }
            ast::TypeKind::Function(function) => {
                self.ensure_recorded_type(&function.return_type);
                for parameter in &function.parameters {
                    self.ensure_recorded_type(parameter);
                }
            }
            _ => {}
        }
    }

    /// The checker's type for `expr`. A missing type is an internal error:
    /// codegen does not guess one from an LLVM value (#179).
    pub(crate) fn require_expr_type(&mut self, expr: &ast::Expression) -> CodegenResult<ast::Type> {
        self.resolve_receiver_type(expr).ok_or_else(|| {
            CodegenError::with_span(
                "internal compiler error: no resolved type for this expression",
                expr.span,
            )
        })
    }

    pub(crate) fn resolve_receiver_type(&mut self, expr: &ast::Expression) -> Option<ast::Type> {
        if let Some(shaped) = self.resolve_receiver_type_shape(expr) {
            return Some(shaped);
        }
        self.recorded_expr_type(expr)
    }

    /// Structural type, used where the backend's lowering was written against
    /// the expression shape. The checker's recorded type fills the gaps so a
    /// missing shape is not guessed from an LLVM value (#179).
    fn resolve_receiver_type_shape(&mut self, expr: &ast::Expression) -> Option<ast::Type> {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Call { .. }
                if let Some(return_type) = self.overloaded_call_return_type(expr) =>
            {
                return_type
            }
            ast::ExpressionKind::TypeName(ty) => Some(ty.clone()),
            ast::ExpressionKind::Identifier(identifier) => self.lookup_value_type(&identifier.name),
            // Lambda lowering wraps owned capture reads in `move`.
            ast::ExpressionKind::Move(inner) => self.resolve_receiver_type(inner),
            ast::ExpressionKind::Cast { target_type, .. } => Some((**target_type).clone()),
            ast::ExpressionKind::Tuple(items) => {
                let mut elem_types = Vec::with_capacity(items.len());
                for item in items {
                    elem_types.push(self.resolve_receiver_type(item)?);
                }
                Some(ast::Type {
                    kind: Box::new(ast::TypeKind::Tuple(elem_types)),
                    span: expr.span,
                })
            }
            ast::ExpressionKind::FieldAccess { .. }
            | ast::ExpressionKind::Index { .. }
            | ast::ExpressionKind::Slice { .. }
            | ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::Dereference,
                ..
            } => self.resolve_argument_type(expr),
            ast::ExpressionKind::Ternary { then_expr, else_expr, .. } => {
                let typed = ternary_typed_branches(then_expr, else_expr);
                let recorded = expr.ty.get().filter(|_| typed.is_empty());
                recorded.or_else(|| typed.iter().find_map(|branch| self.resolve_receiver_type(branch)))
            }
            ast::ExpressionKind::Reference {
                is_mutable,
                expression,
            } => {
                let inner_ty = self.resolve_receiver_type(expression)?;
                Some(reference_to(inner_ty, *is_mutable, refers_to_reference(expr), expr.span))
            }
            ast::ExpressionKind::Literal(ast::Literal::Null) => expr.ty.get(),
            ast::ExpressionKind::Literal(lit) => literal_type(lit, expr.span),
            ast::ExpressionKind::Call { function, .. } => {
                if let ast::ExpressionKind::Identifier(ident) = function.kind.as_ref()
                    && let Some(sig) = self.signature_for_name(&ident.name)
                {
                    return sig.return_type.clone();
                }
                if let Some(func_ty) = self.resolve_receiver_type(function) {
                    match func_ty.kind.as_ref() {
                        ast::TypeKind::Function(func) => Some((*func.return_type).clone()),
                        ast::TypeKind::Pointer(ptr) => {
                            if let ast::TypeKind::Function(func) = ptr.inner.kind.as_ref() {
                                Some((*func.return_type).clone())
                            } else {
                                None
                            }
                        }
                        _ => None,
                    }
                } else {
                    None
                }
            }
            // `launch f(..)` yields `Task<R>` for the callee's return type R,
            // so `wait launch f(..)` needs no named handle.
            ast::ExpressionKind::Launch(call) => {
                // An imported function's signature is registered under its
                // link name, which is also what the launch emitter calls.
                let linked = match call.kind.as_ref() {
                    ast::ExpressionKind::Call { function, .. } => match function.kind.as_ref() {
                        ast::ExpressionKind::Identifier(ident) => self
                            .imported_function_links
                            .get(&ident.name)
                            .and_then(|link| self.signature_for_name(link))
                            .and_then(|sig| sig.return_type),
                        _ => None,
                    },
                    _ => None,
                };
                let result = linked
                    .or_else(|| self.resolve_receiver_type(call))
                    .unwrap_or_else(|| primitive_type(ast::PrimitiveType::Void, expr.span));
                Some(named_type("Task", Some(vec![result]), expr.span))
            }
            ast::ExpressionKind::MethodCall {
                receiver,
                method,
                arguments,
            } => Self::chosen_return_type(expr, &method.name)
                .or_else(|| self.method_call_return_type(receiver, method, arguments)),
            ast::ExpressionKind::Binary { left, operator, right } => {
                if yields_bool(operator) {
                    Some(primitive_type(ast::PrimitiveType::Bool, expr.span))
                } else if operator.is_range() {
                    self.recorded_expr_type(expr)
                } else {
                    let left_ty = peel_primitive_reference(self.resolve_receiver_type(left));
                    if left_ty.as_ref().is_some_and(|ty| self.overloads_operator(operator, ty, right)) {
                        return self.overloaded_operator_type(expr).or(left_ty);
                    }
                    numeric_binary_result(expr, left_ty)
                }
            }
            ast::ExpressionKind::Unary { operand, operator } => {
                let operand_ty = self.resolve_receiver_type(operand);
                self.unary_result(expr, operator, operand_ty)
            }
            ast::ExpressionKind::UnwrapOr { value, fallback } => {
                if let Some(val_ty) = self.resolve_receiver_type(value) {
                    match val_ty.kind.as_ref() {
                        ast::TypeKind::Optional(inner) => return Some((**inner).clone()),
                        ast::TypeKind::Named(named)
                            if let Some("Optional" | "Result" | "SysResult") =
                                named.path.last().map(|s| s.name.as_str())
                                && let Some(args) = &named.generics =>
                        {
                            return args.first().cloned();
                        }
                        ast::TypeKind::Pointer(_) => return Some(val_ty.clone()),
                        _ => {}
                    }
                }
                self.resolve_receiver_type(fallback)
            }
            ast::ExpressionKind::MacroCall { name, .. } => match name.name.as_str() {
                "json" => Some(primitive_type(ast::PrimitiveType::Str, expr.span)),
                "format" => Some(named_type("String", None, expr.span)),
                "hash" | "size" | "align" => Some(primitive_type(ast::PrimitiveType::I64, expr.span)),
                _ => None,
            },
            _ => None,
        }
    }

    pub(crate) fn receiver_owner_candidates(&mut self, expr: &ast::Expression) -> Vec<String> {
        self.receiver_owner(expr).0
    }

    /// The owner names a receiver's methods can go by, and its type if known.
    pub(crate) fn receiver_owner(&mut self, expr: &ast::Expression) -> (Vec<String>, Option<ast::Type>) {
        if let ast::ExpressionKind::StructLiteral { path, .. } = expr.kind.as_ref() {
            return (vec![Self::path_name(path)], self.resolve_receiver_type(expr));
        }
        let ty = self.resolve_receiver_type(expr);
        let owners = match (&ty, expr.kind.as_ref()) {
            (Some(ty), _) => Self::owner_name_candidates_from_type(ty),
            (None, ast::ExpressionKind::Identifier(identifier)) => vec![Self::sanitize_monomorph(&identifier.name)],
            _ => Vec::new(),
        };
        (owners, ty)
    }

    pub(crate) fn has_generic_placeholder_type(&self, ty: &ast::Type) -> bool {
        match ty.kind.as_ref() {
            ast::TypeKind::Generic(_) => true,
            ast::TypeKind::Named(named) => {
                if named.path.len() == 1 && named.generics.is_none() {
                    let candidate = &named.path[0].name;
                    if self.is_generic_placeholder_name(candidate) {
                        return true;
                    }
                }
                named
                    .generics
                    .as_ref()
                    .map(|args| {
                        args.iter()
                            .any(|arg| self.has_generic_placeholder_type(arg))
                    })
                    .unwrap_or(false)
            }
            ast::TypeKind::Reference(reference) => {
                self.has_generic_placeholder_type(&reference.inner)
            }
            ast::TypeKind::Pointer(pointer) => self.has_generic_placeholder_type(&pointer.inner),
            ast::TypeKind::Slice(slice) => self.has_generic_placeholder_type(&slice.element_type),
            ast::TypeKind::Optional(inner) => self.has_generic_placeholder_type(inner),
            ast::TypeKind::Function(function) => {
                self.has_generic_placeholder_type(&function.return_type)
                    || function
                        .parameters
                        .iter()
                        .any(|param| self.has_generic_placeholder_type(param))
            }
            ast::TypeKind::Tuple(items) => items
                .iter()
                .any(|item| self.has_generic_placeholder_type(item)),
            _ => false,
        }
    }

    pub(crate) fn is_generic_placeholder_name(&self, name: &str) -> bool {
        // A name is only a generic placeholder when no concrete type claims
        // it: std's Result<T, E> registers "T" and "E" as parameter names
        // program-wide, so a user struct (or alias) named `T` must not be
        // misread as a placeholder — doing so silently dropped every free
        // function mentioning it (never declared, "unknown function" at
        // call sites).
        if self.struct_fields.contains_key(name)
            || self.enum_backing_types.contains_key(name)
            || self.struct_types.contains_key(name)
            || self.type_aliases.contains(name)
        {
            return false;
        }
        self.struct_generics
            .values()
            .any(|params| params.iter().any(|p| p == name))
    }

    pub(crate) fn has_generic_placeholder_signature(
        &self,
        params: &[ast::Parameter],
        return_type: Option<&ast::Type>,
    ) -> bool {
        params
            .iter()
            .any(|param| self.has_generic_placeholder_type(&param.param_type))
            || return_type
                .map(|ret| self.has_generic_placeholder_type(ret))
                .unwrap_or(false)
    }

    pub(crate) fn is_drop_trait_impl(item: &ast::ImplItem) -> bool {
        item.trait_ref.as_ref().is_some_and(|trait_ref| {
            trait_ref.path.last().map(|id| id.name.as_str()) == Some("Drop")
        })
    }

    pub(crate) fn is_display_trait_impl(item: &ast::ImplItem) -> bool {
        item.trait_ref.as_ref().is_some_and(|trait_ref| {
            trait_ref.path.last().map(|id| id.name.as_str()) == Some("Display")
        })
    }

    /// Pass-1 collection for impl methods.
    ///
    /// Registers receiver mode and declares mangled LLVM function signatures so
    /// method calls can resolve before bodies are emitted.
    pub(crate) fn collect_impl_method_signatures(
        &mut self,
        item: &ast::ImplItem,
        impl_visibility: &ast::Visibility,
    ) -> CodegenResult<()> {
        if Self::is_template_impl(item) {
            return Ok(());
        }

        let Some(owner) = Self::owner_name_from_type(&item.self_type) else {
            return Ok(());
        };

        for impl_item in &item.items {
            match impl_item {
                ast::ImplItemKind::Function(func) => {
                    if func.generics.is_some() {
                        continue;
                    }
                    if self.has_generic_placeholder_signature(
                        &func.parameters,
                        func.return_type.as_ref(),
                    ) {
                        continue;
                    }

                    let expects_ref = takes_receiver_by_ref(&func.parameters);
                    self.method_receivers
                        .entry((owner.clone(), func.name.name.clone()))
                        .or_insert(expects_ref);

                    let mangled_name = self.overloaded_method_symbol_name(
                        &owner,
                        &func.name.name,
                        &Self::method_signature(item, func),
                    );
                    if item.trait_ref.is_some() && instance_declaration(&func.attributes).is_none() {
                        self.concrete_method_symbols.insert(
                            crate::semantic::methods::method_declaration(item, func),
                            mangled_name.clone(),
                        );
                    }
                    let effective_visibility =
                        Self::method_effective_visibility(impl_visibility, &func.visibility);
                    if effective_visibility == ast::Visibility::Private {
                        self.private_symbols.insert(
                            mangled_name.clone(),
                            super::PrivateScope::File(func.name.span.file),
                        );
                    }
                    let signature = Self::declared_signature(
                        &func.parameters,
                        func.return_type.as_ref(),
                        func.is_variadic,
                    );
                    self.declare_method(
                        &mangled_name,
                        signature,
                        &effective_visibility,
                        &func.attributes,
                    )?;
                }
                ast::ImplItemKind::Cast(cast) => {
                    if self.has_generic_placeholder_signature(
                        &cast.parameters,
                        Some(&cast.target_type),
                    ) {
                        continue;
                    }
                    let mangled_name = self.cast_symbol(&owner, cast);
                    let signature = Self::declared_signature(&cast.parameters, Some(&cast.target_type), false);
                    self.declare_method(&mangled_name, signature, impl_visibility, &[])?;
                }
                _ => {}
            }
        }

        Ok(())
    }

    /// Records a method's signature and declares it unless the module has it,
    /// then gives it the impl's linkage.
    fn declare_method(
        &mut self,
        symbol: &str,
        signature: FunctionSig,
        visibility: &ast::Visibility,
        attributes: &[ast::Attribute],
    ) -> CodegenResult<FunctionValue<'ctx>> {
        self.register_function_signature(symbol, signature.clone());
        let function = match self.module.get_function(symbol) {
            Some(function) => function,
            None => {
                let fn_ty = self.lower_function_type(
                    &signature.params,
                    signature.return_type.as_ref(),
                    signature.is_variadic,
                    None,
                )?;
                self.module.add_function(symbol, fn_ty, None)
            }
        };
        self.apply_function_linkage(function, visibility, attributes);
        Self::apply_target_feature_attributes(function, attributes);
        Self::apply_inline_always_attribute(function, attributes, self.context);
        Ok(function)
    }
}

fn takes_receiver_by_ref(parameters: &[ast::Parameter]) -> bool {
    parameters.first().is_some_and(|param| {
        matches!(
            param.param_type.kind.as_ref(),
            ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_)
        )
    })
}

fn type_of(kind: ast::TypeKind, span: Span) -> ast::Type {
    ast::Type {
        kind: Box::new(kind),
        span,
    }
}

fn primitive_type(primitive: ast::PrimitiveType, span: Span) -> ast::Type {
    type_of(ast::TypeKind::Primitive(primitive), span)
}

fn named_type(name: &str, generics: Option<Vec<ast::Type>>, span: Span) -> ast::Type {
    let name = ast::Identifier {
        name: name.to_string(),
        span,
    };
    let path = vec![name];
    type_of(
        ast::TypeKind::Named(ast::NamedType { path, generics }),
        span,
    )
}

fn slice_of(element: ast::Type, span: Span) -> ast::Type {
    let element_type = Box::new(element);
    type_of(
        ast::TypeKind::Slice(Box::new(ast::SliceType { element_type })),
        span,
    )
}

/// The type of `&inner`; referencing a reference adds no level.
/// Whether `&place` refers to a place that holds a reference. The checker gives
/// it that type only where a generic body borrows a `T` that is a reference in
/// this instance; `&r` of a written reference reborrows what `r` refers to.
pub(crate) fn refers_to_reference(expr: &ast::Expression) -> bool {
    matches!(expr.kind.as_ref(), ast::ExpressionKind::Reference { .. })
        && expr.ty.get().is_some_and(|ty| {
            let (ast::TypeKind::Pointer(ast::PointerType { inner, .. })
            | ast::TypeKind::Reference(ast::ReferenceType { inner, .. })) = ty.kind.as_ref()
            else {
                return false;
            };
            matches!(inner.kind.as_ref(), ast::TypeKind::Reference(_))
        })
}

/// The type of a borrow of an `inner`. Unless it refers to a `slot` that holds a
/// reference, that is the reference itself.
fn reference_to(inner: ast::Type, is_mutable: bool, slot: bool, span: Span) -> ast::Type {
    if !slot && matches!(inner.kind.as_ref(), ast::TypeKind::Reference(_)) {
        return inner;
    }
    type_of(
        ast::TypeKind::Reference(ast::ReferenceType {
            inner: Box::new(inner),
            is_mutable,
            lifetime: None,
        }),
        span,
    )
}

fn literal_type(literal: &ast::Literal, span: Span) -> Option<ast::Type> {
    let primitive = match literal {
        ast::Literal::Integer(_) => ast::PrimitiveType::I32,
        ast::Literal::Float(_) => ast::PrimitiveType::F64,
        ast::Literal::Complex(_, _) => ast::PrimitiveType::C64,
        ast::Literal::String(_) => ast::PrimitiveType::Str,
        ast::Literal::Char(_) => ast::PrimitiveType::Char,
        ast::Literal::Bool(_) => ast::PrimitiveType::Bool,
        ast::Literal::Null => return None,
    };
    Some(primitive_type(primitive, span))
}

/// True for the comparison and logical operators.
fn yields_bool(operator: &ast::BinaryOperator) -> bool {
    use ast::BinaryOperator as Op;
    matches!(
        operator,
        Op::Equal
            | Op::NotEqual
            | Op::Less
            | Op::Greater
            | Op::LessEqual
            | Op::GreaterEqual
            | Op::LogicalAnd
            | Op::LogicalOr
    )
}

/// An operator reads a reference to a number, `char` or `bool` as its value,
/// so `r + 1` has the referenced type.
fn peel_primitive_reference(ty: Option<ast::Type>) -> Option<ast::Type> {
    let ty = ty?;
    if let ast::TypeKind::Reference(reference) = ty.kind.as_ref()
        && let ast::TypeKind::Primitive(primitive) = reference.inner.kind.as_ref()
        && !matches!(
            primitive,
            ast::PrimitiveType::Str | ast::PrimitiveType::Void
        )
    {
        return Some((*reference.inner).clone());
    }
    Some(ty)
}

/// The branches that give a `?:` its type: a literal takes the type of the
/// other branch.
fn ternary_typed_branches<'a>(
    then_expr: &'a ast::Expression,
    else_expr: &'a ast::Expression,
) -> Vec<&'a ast::Expression> {
    let mut branches = vec![then_expr, else_expr];
    branches.retain(|branch| {
        !TypeChecker::is_context_typed_literal(branch)
            && !matches!(branch.kind.as_ref(), ast::ExpressionKind::Literal(ast::Literal::Null))
    });
    branches
}

/// The type of numeric arithmetic is the checker's recorded result (#214):
/// the left operand alone names the narrower type of `int op float`,
/// `f32 op f64` and `u8 op i16`, and nothing when it is unresolved. A pointer
/// keeps its existing resolution.
fn numeric_binary_result(
    expr: &ast::Expression,
    left_ty: Option<ast::Type>,
) -> Option<ast::Type> {
    let is_float = |ty: &ast::Type| {
        matches!(
            ty.kind.as_ref(),
            ast::TypeKind::Primitive(
                ast::PrimitiveType::F32 | ast::PrimitiveType::F64 | ast::PrimitiveType::F80
            )
        )
    };
    let is_int = |ty: &ast::Type| {
        use ast::PrimitiveType as P;
        matches!(
            ty.kind.as_ref(),
            ast::TypeKind::Primitive(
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
            )
        )
    };
    let Some(recorded) = expr.ty.get() else {
        return left_ty;
    };
    // `&buf[0] + n` and `n + p` are pointers, whatever the left operand is.
    if matches!(recorded.kind.as_ref(), ast::TypeKind::Pointer(_)) {
        return Some(recorded);
    }
    // A float result wins over an integer, a narrower float, or an
    // unresolved left operand.
    if is_float(&recorded) && left_ty.as_ref().is_none_or(|ty| is_int(ty) || is_float(ty)) {
        return Some(recorded);
    }
    // An integer result wins over an integer left operand: `u8 + i16` is i16,
    // and the literal in `0 + x` says nothing about `x`.
    if is_int(&recorded) && left_ty.as_ref().is_some_and(is_int) {
        return Some(recorded);
    }
    left_ty
}
