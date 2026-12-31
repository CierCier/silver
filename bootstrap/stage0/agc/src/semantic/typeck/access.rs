//! Indexing, slicing and field reads.

use super::overload::MethodSite;
use super::*;

const I64: Type = Type::Primitive(ast::PrimitiveType::I64);

impl TypeChecker {
    fn require_integer(&mut self, ty: &Type, what: &str, span: Span) {
        if !is_integer(ty) {
            self.error(format!("{what} must be integer, found {ty}"), span);
        }
    }

    pub(super) fn check_index(
        &mut self,
        expr: &ast::Expression,
        object: &ast::Expression,
        index: &ast::Expression,
    ) -> Type {
        let object_ty = self.check_expr(object, None);
        let index_ty = self.check_expr(index, None);
        // One reference is looked through, as is `&[T; N]` for its array.
        let view = match &object_ty {
            Type::Reference { inner, .. } => inner.as_ref(),
            other => other,
        };
        match view {
            Type::Slice { element } => {
                self.require_integer(&index_ty, "slice index", index.span);
                (**element).clone()
            }
            Type::Pointer { inner, .. } => match &**inner {
                Type::Slice { element } => {
                    self.require_integer(&index_ty, "slice index", index.span);
                    (**element).clone()
                }
                element => {
                    self.require_integer(&index_ty, "pointer index", index.span);
                    element.clone()
                }
            },
            // str is a byte pointer: s[i] reads the i-th byte.
            Type::Primitive(ast::PrimitiveType::Str) => {
                self.require_integer(&index_ty, "string index", index.span);
                Type::Primitive(ast::PrimitiveType::U8)
            }
            Type::Tuple(elements) => {
                let Some(position) = Self::literal_integer_value(index) else {
                    self.error("tuple index must be a constant integer literal", index.span);
                    return Type::Unknown;
                };
                if position < 0 || position as usize >= elements.len() {
                    self.error(
                        format!(
                            "tuple index out of bounds: index is {position}, but tuple has {} elements",
                            elements.len()
                        ),
                        index.span,
                    );
                    return Type::Unknown;
                }
                elements[position as usize].clone()
            }
            Type::Array { element, size } => {
                if *size == 0 {
                    self.error("cannot index into zero-size array", object.span);
                    return Type::Unknown;
                }
                self.require_integer(&index_ty, "array index", index.span);
                if is_integer(&index_ty) { (**element).clone() } else { Type::Unknown }
            }
            _ => {
                if let Some(element) = self.resolve_method_overload_types(
                    &object_ty,
                    "__index_get",
                    &[index_ty],
                    Some(std::slice::from_ref(index)),
                    MethodCallStyle::Instance,
                    None,
                    MethodSite::of(expr, object.span),
                ) {
                    self.record_indexed_element(expr.span, &object_ty, &element);
                    element
                } else if let Some(element) =
                    self.index_through_bound(&object_ty, index, MethodSite::of(expr, expr.span))
                {
                    element
                } else {
                    self.error(
                        format!("indexing requires array or pointer type with integer index, found {object_ty}"),
                        object.span,
                    );
                    Type::Unknown
                }
            }
        }
    }

    pub(super) fn check_slice(
        &mut self,
        expr: &ast::Expression,
        object: &ast::Expression,
        [start, end, step]: [Option<&ast::Expression>; 3],
        expected: Option<&Type>,
    ) -> Type {
        let object_ty = self.check_expr(object, None);
        // `__slice_get` takes a start and an end, then the step if written.
        let mut bounds = Vec::new();
        for (bound, what) in
            [(start, "slice start index"), (end, "slice end index"), (step, "slice step")]
        {
            if let Some(bound) = bound {
                let ty = self.check_expr(bound, Some(&I64));
                self.require_integer(&ty, what, bound.span);
                bounds.push(ty);
            } else if bounds.len() < 2 {
                bounds.push(I64);
            }
        }
        let reject_builtin_step = |checker: &mut Self, step: Option<&ast::Expression>| {
            if let Some(step) = step {
                checker.error(
                    "slice step is not supported on built-in arrays, slices, or str".to_string(),
                    step.span,
                );
            }
        };
        if let ast::ExpressionKind::Identifier(ident) = object.kind.as_ref()
            && let Some(Type::Array { element, .. }) = self.lookup_type(&ident.name)
        {
            reject_builtin_step(self, step);
            return Type::Slice { element };
        }
        if self.is_unaligned_sequence(object, &object_ty) {
            self.error(msg::packed_field_view(&object_ty), expr.span);
            return Type::Unknown;
        }
        let view = match &object_ty {
            Type::Pointer { inner, .. } | Type::Reference { inner, .. } => &**inner,
            ty => ty,
        };
        // An array or homogeneous tuple, directly or behind one pointer or
        // reference, is viewed as its elements.
        if let Some(element) = view.sequence_element() {
            reject_builtin_step(self, step);
            return Type::Slice { element: Box::new(element.clone()) };
        }
        match view {
            Type::Primitive(ast::PrimitiveType::Str) => {
                reject_builtin_step(self, step);
                if matches!(
                    expected,
                    Some(
                        Type::Primitive(ast::PrimitiveType::Str)
                            | Type::Pointer { .. }
                            | Type::Reference { .. }
                    )
                ) {
                    Type::Primitive(ast::PrimitiveType::Str)
                } else {
                    Type::Slice { element: Box::new(Type::Primitive(ast::PrimitiveType::U8)) }
                }
            }
            Type::Array { element, .. } | Type::Slice { element } => {
                reject_builtin_step(self, step);
                Type::Slice { element: element.clone() }
            }
            _ => self
                .resolve_method_overload_types(
                    &object_ty,
                    "__slice_get",
                    &bounds,
                    None,
                    MethodCallStyle::Instance,
                    None,
                    MethodSite::of(expr, object.span),
                )
                .unwrap_or_else(|| {
                    self.error(format!("cannot slice type {object_ty}"), object.span);
                    Type::Unknown
                }),
        }
    }

    fn is_numeric_bound_primitive(ty: &Type) -> bool {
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
                    | P::F32
                    | P::F64
                    | P::F80
            )
        )
    }

    fn type_param_has_numeric_bound(&self, param: &str) -> bool {
        self.current_bounds.get(param).is_some_and(|bounds| {
            bounds.iter().any(|bound| {
                matches!(bound.trait_name.as_str(), "Numeric" | "Integer" | "SignedInteger")
            })
        })
    }

    pub(super) fn check_field_access(
        &mut self,
        object: &ast::Expression,
        field: &ast::Identifier,
        expected: Option<&Type>,
    ) -> Type {
        // Numeric bounds: `i64.max`, `u8.min`, `f64.max`, `Byte.max`, or
        // `T.max` on a type parameter bounded by Numeric / Integer / SignedInteger.
        if matches!(field.name.as_str(), "min" | "max") {
            match object.kind.as_ref() {
                ast::ExpressionKind::Identifier(ident)
                    if self.current_type_params.contains(&ident.name)
                        && !self.is_local_binding(&ident.name) =>
                {
                    let param_ty =
                        Type::Named { path: vec![ident.name.clone()], generics: Vec::new() };
                    set_expression_type(object, param_ty.clone());
                    if self.type_param_has_numeric_bound(&ident.name) {
                        return param_ty;
                    }
                    self.error(
                        msg::numeric_bound_needs_trait(&ident.name, &field.name),
                        field.span,
                    );
                    return Type::Unknown;
                }
                ast::ExpressionKind::TypeName(ty) => {
                    let resolved = self.type_from_ast(ty);
                    if Self::is_numeric_bound_primitive(&resolved) {
                        set_expression_type(object, resolved.clone());
                        return resolved;
                    }
                }
                ast::ExpressionKind::Identifier(ident)
                    if !self.is_local_binding(&ident.name)
                        && self.type_aliases.contains_key(&ident.name) =>
                {
                    let resolved = self.type_from_ast(&ast::Type {
                        kind: Box::new(ast::TypeKind::Named(ast::NamedType {
                            path: vec![ident.clone()],
                            generics: None,
                        })),
                        span: ident.span,
                    });
                    if Self::is_numeric_bound_primitive(&resolved) {
                        set_expression_type(object, resolved.clone());
                        return resolved;
                    }
                }
                _ => {}
            }
        }
        let object_ty = self.check_expr(object, None);
        if matches!(field.name.as_str(), "min" | "max")
            && Self::is_numeric_bound_primitive(object_ty.strip_refs())
        {
            self.error(
                msg::numeric_bound_on_value(&field.name, object_ty.strip_refs()),
                field.span,
            );
            return Type::Unknown;
        }
        if !matches!(
            object.kind.as_ref(),
            ast::ExpressionKind::Identifier(_)
                | ast::ExpressionKind::FieldAccess { .. }
                | ast::ExpressionKind::Index { .. }
                | ast::ExpressionKind::TypeName(_)
        ) && !matches!(object_ty, Type::Unknown)
        {
            let span = object.span;
            self.field_rvalue_types
                .entry((span.file, span.start, span.end, span.expansion))
                .or_insert_with(|| object_ty.to_ast());
        }
        if let Type::Named { path, .. } = &object_ty
            && let [enum_name] = path.as_slice()
            && self.enum_defs.contains_key(enum_name)
        {
            let named = match object.kind.as_ref() {
                ast::ExpressionKind::Identifier(ident) => Some(&ident.name),
                ast::ExpressionKind::TypeName(ty) => match ty.kind.as_ref() {
                    ast::TypeKind::Named(named) if named.path.len() == 1 => {
                        Some(&named.path[0].name)
                    }
                    _ => None,
                },
                _ => None,
            };
            if named != Some(enum_name) {
                self.error(msg::ENUM_MEMBERS_TYPE_SCOPED, object.span);
                return Type::Unknown;
            }
        }
        let Some(mut field_ty) = self.resolve_field_access_type(&object_ty, &field.name) else {
            let suggestion = self.field_suggestion(&object_ty, &field.name);
            self.unknown_name(
                msg::unknown_field(&field.name, &object_ty, suggestion.as_deref()),
                field.span,
                &field.name,
                suggestion,
            );
            return Type::Unknown;
        };
        self.check_struct_field_visibility(&object_ty, &field.name, field.span);
        if let Type::Named { path, generics } = &mut field_ty
            && generics.is_empty()
            && let Some(Type::Named { path: expected_path, generics: expected_generics }) = expected
            && path == expected_path
        {
            *generics = expected_generics.clone();
        }
        field_ty
    }
}
