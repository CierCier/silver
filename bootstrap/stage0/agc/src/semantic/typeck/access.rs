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

    pub(super) fn check_index(&mut self, expr: &ast::Expression, object: &ast::Expression, index: &ast::Expression) -> Type {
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
                } else if let Some(element) = self.index_through_bound(&object_ty, index, MethodSite::of(expr, expr.span)) {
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
        for (bound, what) in [(start, "slice start index"), (end, "slice end index"), (step, "slice step")] {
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
                    Some(Type::Primitive(ast::PrimitiveType::Str) | Type::Pointer { .. } | Type::Reference { .. })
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

    pub(super) fn check_field_access(
        &mut self,
        object: &ast::Expression,
        field: &ast::Identifier,
        expected: Option<&Type>,
    ) -> Type {
        let object_ty = self.check_expr(object, None);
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
                    ast::TypeKind::Named(named) if named.path.len() == 1 => Some(&named.path[0].name),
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
            self.error(msg::unknown_field(&field.name, &object_ty, &suggestion), field.span);
            return Type::Unknown;
        };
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
