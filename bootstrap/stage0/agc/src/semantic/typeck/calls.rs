//! Call expressions: what is being called, and the checks each form adds
//! around overload resolution.

use super::*;

/// `name(P, Q)`, as overload errors list a candidate.
pub(super) fn signature_text(name: &str, params: &[Type]) -> String {
    format!("{name}({})", params.iter().map(Type::to_string).collect::<Vec<_>>().join(", "))
}

/// `(T, U)`, or the lone type, as overload errors list the arguments.
pub(super) fn argument_description(types: &[Type]) -> String {
    match types {
        [only] => only.to_string(),
        _ => format!("({})", types.iter().map(Type::to_string).collect::<Vec<_>>().join(", ")),
    }
}

impl TypeChecker {
    pub(super) fn check_launch(&mut self, inner: &ast::Expression) -> Type {
        // WebAssembly (WASI preview1) is single-threaded: reject `launch` here
        // so `agc check` catches it and users get a target-specific message
        // before codegen.
        if crate::codegen::abi::target_is_wasm(Some(&self.target_triple)) {
            self.error("`launch` is not supported on WebAssembly targets: WASI preview1 is single-threaded", inner.span);
        }
        // `launch f(args...)`: the callee must be a directly-named function
        // (no indirect/fn-pointer launch in v1). The wrapped call goes through
        // the normal overload path, and the result is a Task<ret>.
        let call = match inner.kind.as_ref() {
            ast::ExpressionKind::Call { function, arguments } => match function.kind.as_ref() {
                ast::ExpressionKind::Identifier(ident) => Some((function, ident, Vec::new(), arguments)),
                // `launch worker<i64>(...)`
                ast::ExpressionKind::TypeName(ty) => match ty.kind.as_ref() {
                    ast::TypeKind::Named(named) if named.path.len() == 1 => {
                        let explicit = named.generics.iter().flatten().map(Type::from_ast).collect();
                        Some((function, &named.path[0], explicit, arguments))
                    }
                    _ => None,
                },
                _ => None,
            },
            _ => None,
        };
        let Some((function, ident, explicit_types, arguments)) = call else {
            self.error(
                "launch operand must be a call to a named function (function pointers are not supported in v1)",
                inner.span,
            );
            return Type::Unknown;
        };
        let (call_ty, arg_types) =
            self.resolve_overload_with_explicit(function, ident, &explicit_types, arguments, inner.span);
        // The structural Send gate runs on every argument: launch MOVES its
        // args into the child thread, so shared-ownership (Rc), GC-handle and
        // raw-pointer types are rejected. A reference passed to a reference
        // parameter is a borrow (a scoped launch); its pointee must be Send.
        let span = inner.span;
        let borrowed_parameters = self
            .resolved_callables
            .get(&(span.file, span.start, span.end, span.expansion))
            .map(|callable| callable.reference_parameters.clone())
            .unwrap_or_default();
        for (index, (arg, arg_ty)) in arguments.iter().zip(&arg_types).enumerate() {
            let borrows = borrowed_parameters.contains(&index);
            // A borrowed argument shares its referent with the child, so the
            // gate applies to the pointee. `&x` types as a pointer until the
            // call coerces it; a raw pointer variable is not a tracked borrow
            // and stays gated.
            let crossing_ty = match arg_ty {
                Type::Reference { inner, .. } if borrows => inner.as_ref(),
                Type::Pointer { inner, .. }
                    if borrows && matches!(arg.kind.as_ref(), ast::ExpressionKind::Reference { .. }) =>
                {
                    // `&r` of a reference `r` passes `r` itself, as overload
                    // resolution adapts it.
                    match inner.as_ref() {
                        Type::Reference { inner, .. } => inner.as_ref(),
                        inner => inner,
                    }
                }
                other => other,
            };
            if let Err(reason) = self.check_send(crossing_ty) {
                let passed = if borrows { format!("&{crossing_ty}") } else { arg_ty.to_string() };
                self.error(format!("launch argument of type {passed} is not Send: {reason}"), arg.span);
            }
        }
        // The launched call is checked by overload resolution, not check_expr,
        // so record its type here.
        set_expression_type(inner, call_ty.clone());
        if call_ty == Type::Unknown {
            return call_ty;
        }
        Type::Task(Box::new(call_ty))
    }

    pub(super) fn check_call(
        &mut self,
        expr: &ast::Expression,
        function: &ast::Expression,
        arguments: &[ast::Expression],
        expected: Option<&Type>,
    ) -> Type {
        let checked_callee = (!matches!(function.kind.as_ref(), ast::ExpressionKind::Identifier(_)))
            .then(|| self.check_expr(function, None));
        if let Some(result) = self.check_lambda_call(function, arguments, expr.span, checked_callee.as_ref()) {
            return result;
        }
        match function.kind.as_ref() {
            ast::ExpressionKind::Identifier(ident) => self.check_named_call(expr, function, ident, arguments, expected),
            ast::ExpressionKind::TypeName(ty) => self.check_generic_call(expr, function, ty, arguments),
            _ => {
                let fn_ty = checked_callee.unwrap_or_else(|| self.check_expr(function, None));
                self.check_value_call(expr, fn_ty, arguments)
            }
        }
    }

    fn check_named_call(
        &mut self,
        expr: &ast::Expression,
        function: &ast::Expression,
        ident: &ast::Identifier,
        arguments: &[ast::Expression],
        expected: Option<&Type>,
    ) -> Type {
        // Bare enum constructor with expected-type inference:
        // `Optional<i32> x = Some(42);` / `Result<i32,str> r = Ok(7);`.
        if !self.functions.contains_key(&ident.name) {
            let arguments: Vec<&ast::Expression> = arguments.iter().collect();
            if let Some(bare) = self.check_bare_enum_constructor(&ident.name, &arguments, expected, &expr.span) {
                return bare;
            }
        }
        // Atomic intrinsics (`__atomic_*`) are recognized by name; they never
        // live in the symbol table.
        if let Some(result) = self.try_resolve_atomic_intrinsic(function, &ident.name, arguments, expr.span) {
            return result;
        }
        // A local or parameter shadows a global function of the same name for
        // its whole scope.
        if self.functions.contains_key(&ident.name) && !self.is_local_binding(&ident.name) {
            return self.resolve_overload(function, ident, arguments, expr.span);
        }
        // The callee may be a fn pointer variable, or a callable-bound
        // parameter called through its bound (`f(x)` with `F{U(T)}`, #217).
        let fn_ty = self.check_expr(function, None);
        let fn_ty = self.callable_bound_of(&fn_ty).unwrap_or(fn_ty);
        let Type::Function { params, return_type } = &fn_ty else {
            if self.is_bare_type_param(&fn_ty) {
                // What `F` is, and so whether it can be called, is known per
                // instantiation.
                for argument in arguments {
                    self.check_expr(argument, None);
                }
            } else {
                self.error(msg::not_callable(&ident.name), expr.span);
            }
            return Type::Unknown;
        };
        let arg_types = self.check_indirect_arguments(arguments, params);
        if arguments.len() != params.len() {
            self.error(
                format!(
                    "function '{}' expected {} arguments, got {}",
                    ident.name,
                    params.len(),
                    arguments.len()
                ),
                expr.span,
            );
        }
        record_contextual_literal_types(arguments, params, None);
        for (i, (param_ty, arg_ty)) in params.iter().zip(&arg_types).enumerate() {
            self.capture_argument(&arguments[i], param_ty);
            // A literal argument fills the parameter when its value fits, as
            // in a named call (#214).
            if !self.is_assignable(param_ty, arg_ty)
                && !self.is_argument_castable(Some(&arguments[i]), arg_ty, param_ty)
            {
                let hint = self.argument_rejection_hint(
                    std::slice::from_ref(&arguments[i]),
                    std::slice::from_ref(arg_ty),
                    std::slice::from_ref(param_ty),
                    i,
                );
                self.error(
                    format!(
                        "mismatched argument type for parameter {}: expected {param_ty}, got {arg_ty}{hint}",
                        i + 1
                    ),
                    arguments[i].span,
                );
            }
        }
        *return_type.clone()
    }

    fn check_indirect_arguments(&mut self, arguments: &[ast::Expression], params: &[Type]) -> Vec<Type> {
        arguments
            .iter()
            .enumerate()
            .map(|(index, arg)| {
                if matches!(arg.kind.as_ref(), ast::ExpressionKind::Lambda { .. }) {
                    self.check_expr(arg, params.get(index))
                } else {
                    self.check_expr_with_literal_naturals(arg)
                }
            })
            .collect()
    }

    /// `f<T>(...)`: a call with explicit type arguments.
    fn check_generic_call(
        &mut self,
        expr: &ast::Expression,
        function: &ast::Expression,
        ty: &ast::Type,
        arguments: &[ast::Expression],
    ) -> Type {
        let problem = match ty.kind.as_ref() {
            ast::TypeKind::Named(named) => match named.path.as_slice() {
                [ident] if self.functions.contains_key(&ident.name) => {
                    let explicit: Vec<Type> = named.generics.iter().flatten().map(Type::from_ast).collect();
                    return self
                        .resolve_overload_with_explicit(function, ident, &explicit, arguments, expr.span)
                        .0;
                }
                [ident] => msg::type_not_callable(&ident.name).into(),
                _ => "cannot call a namespaced type path; calls must use a single function name".into(),
            },
            _ => msg::type_expression_not_callable().into(),
        };
        self.reject_call(arguments, problem, expr.span)
    }

    fn reject_call(&mut self, arguments: &[ast::Expression], problem: String, span: Span) -> Type {
        for argument in arguments {
            self.check_expr(argument, None);
        }
        self.error(problem, span);
        Type::Unknown
    }

    /// A call of a computed function value.
    fn check_value_call(&mut self, expr: &ast::Expression, fn_ty: Type, arguments: &[ast::Expression]) -> Type {
        // A callable-bound parameter is called through its bound
        // (`(self.f)(x)` with `F{U(T)}`, #217).
        let fn_ty = self.callable_bound_of(&fn_ty).unwrap_or(fn_ty);
        let Type::Function { params, return_type } = &fn_ty else {
            return self.reject_call(arguments, msg::expr_not_callable(&fn_ty), expr.span);
        };
        let arg_types = self.check_indirect_arguments(arguments, params);
        for (i, (param_ty, arg_ty)) in params.iter().zip(&arg_types).enumerate() {
            self.capture_argument(&arguments[i], param_ty);
            let literal_ok = Self::literal_integer_value(&arguments[i]).is_some_and(|value| {
                matches!(param_ty, Type::Primitive(prim) if Self::integer_value_fits(value, prim))
            });
            if !literal_ok && !self.is_assignable(param_ty, arg_ty) && !self.is_implicitly_castable(arg_ty, param_ty) {
                self.error(
                    format!("mismatched argument type for parameter {}: expected {param_ty}, got {arg_ty}", i + 1),
                    arguments[i].span,
                );
            }
        }
        if arguments.len() != params.len() {
            self.error(format!("expected {} arguments, got {}", params.len(), arguments.len()), expr.span);
        }
        *return_type.clone()
    }

    pub(super) fn check_method_call(
        &mut self,
        expr: &ast::Expression,
        receiver: &ast::Expression,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
        expected: Option<&Type>,
    ) -> Type {
        let style = self.method_call_style(receiver);
        // What this call's result must become: its own expected type, or the
        // one the calls chained after it pass back (#210).
        let chain = match self.chain_expectation.take() {
            Some(pending) if pending.target == expr.span => Some(pending),
            _ => expected.filter(|ty| !ty.contains_unknown()).map(|ty| ChainExpectation {
                target: expr.span,
                calls: Vec::new(),
                expected: ty.clone(),
            }),
        };
        let receiver_ty = match receiver.kind.as_ref() {
            ast::ExpressionKind::Identifier(ident)
                if style == MethodCallStyle::Static && self.current_type_params.contains(&ident.name) =>
            {
                Type::Named { path: vec![ident.name.clone()], generics: Vec::new() }
            }
            kind => {
                if let Some(chain) = &chain
                    && matches!(kind, ast::ExpressionKind::MethodCall { .. })
                {
                    let mut calls = vec![(method.name.clone(), arguments.len(), style)];
                    calls.extend(chain.calls.iter().cloned());
                    self.chain_expectation = Some(ChainExpectation {
                        target: receiver.span,
                        calls,
                        expected: chain.expected.clone(),
                    });
                }
                let ty = self.check_expr(receiver, None);
                self.chain_expectation = None;
                ty
            }
        };
        // `Task<T>` is builtin; `started()` is its only method.
        if let Type::Task(_) = &receiver_ty {
            if method.name == "started" && arguments.is_empty() {
                return Type::Primitive(ast::PrimitiveType::Bool);
            }
            self.error(msg::unknown_task_method(&method.name), method.span);
            return Type::Unknown;
        }
        // A type parameter named like an enum is not that enum.
        if let Type::Named { path, .. } = &receiver_ty
            && let [enum_name] = path.as_slice()
            && !self.is_current_type_param(&receiver_ty)
            && let Some(enum_def) = self.enum_defs.get(enum_name)
            && let Some(variant) = enum_def.variants.get(&method.name)
        {
            let (type_params, payload) = (enum_def.type_params.clone(), variant.payload.clone());
            return self.check_variant_call(expr, &receiver_ty, method, type_params, &payload, arguments, expected);
        }
        if self.is_unaligned_sequence(receiver, &receiver_ty) {
            self.error(msg::packed_field_method(&method.name, &receiver_ty), expr.span);
            return Type::Unknown;
        }
        self.resolve_method_overload(&receiver_ty, method, arguments, style, expected, chain.as_ref(), expr.span)
    }

    /// `Enum.Variant(...)`.
    #[allow(clippy::too_many_arguments)]
    fn check_variant_call(
        &mut self,
        expr: &ast::Expression,
        enum_ty: &Type,
        variant: &ast::Identifier,
        type_params: Vec<String>,
        payload: &[ast::Type],
        arguments: &[ast::Expression],
        expected: Option<&Type>,
    ) -> Type {
        let Type::Named { path, generics } = enum_ty else {
            unreachable!("an enum type is named");
        };
        let receiver_mapping: HashMap<String, Type> =
            type_params.iter().cloned().zip(generics.iter().cloned()).collect();
        let expected_types: Vec<Type> = payload
            .iter()
            .map(|ty| Type::from_ast(ty).substitute(&receiver_mapping))
            .collect();
        if arguments.len() != payload.len() {
            self.error(msg::variant_arg_count_mismatch(&variant.name, payload.len(), arguments.len()), expr.span);
            return enum_ty.clone();
        }
        let mut arg_types = Vec::with_capacity(arguments.len());
        for (i, arg) in arguments.iter().enumerate() {
            let arg_ty = self.check_expr(arg, expected_types.get(i));
            self.check_payload_moved(arg, &arg_ty);
            arg_types.push(arg_ty);
        }
        if !receiver_mapping.is_empty() || type_params.is_empty() {
            return enum_ty.clone();
        }
        // For a generic enum (`Optional.Some(x)`), infer the type args from
        // the argument types so the result is `Optional<i32>` rather than bare
        // `Optional`.
        let mut mapping = HashMap::default();
        let inferred = expected_types
            .iter()
            .zip(&arg_types)
            .all(|(declared, found)| self.infer_type_params(declared, found, &type_params, &mut mapping));
        if !inferred {
            return enum_ty.clone();
        }
        // Unmapped or partially mapped type parameters (e.g. `Optional.None`
        // or `Result.Ok(x)` missing E) come from the expected type when it is
        // the same enum with concrete args.
        if let Some(Type::Named { path: expected_path, generics: expected_args }) = expected
            && expected_path == path
            && expected_args.len() == type_params.len()
        {
            for (param, argument) in type_params.iter().zip(expected_args) {
                mapping.entry(param.clone()).or_insert_with(|| argument.clone());
            }
        }
        let complete = type_params.iter().all(|param| mapping.contains_key(param));
        let generics: Vec<Type> = type_params
            .iter()
            .map(|param| {
                mapping
                    .get(param)
                    .cloned()
                    .unwrap_or_else(|| Type::Named { path: vec![param.clone()], generics: Vec::new() })
            })
            .collect();
        // Written out for code generation, which lays the payload out by
        // these types.
        if complete {
            self.bare_constructors.insert(
                (expr.span.file, expr.span.start, expr.span.end),
                BareConstructorRewrite {
                    enum_name: path[0].clone(),
                    variant: variant.name.clone(),
                    generics: generics.iter().map(Type::to_ast).collect(),
                },
            );
        }
        Type::Named { path: path.clone(), generics }
    }

    /// Move-in enforcement: an owned payload (a Drop type, or a type parameter
    /// that may instantiate to one) passed as a named lvalue must be `move`d,
    /// or the source keeps its drop flag and the enum's copy shares the same
    /// buffers.
    fn check_payload_moved(&mut self, arg: &ast::Expression, arg_ty: &Type) {
        // A lock block's value is `(*__lock_N__name)`.
        let locked = match arg.kind.as_ref() {
            ast::ExpressionKind::Identifier(_) | ast::ExpressionKind::FieldAccess { .. } => None,
            ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, operand } => {
                let ast::ExpressionKind::Identifier(pointer) = operand.kind.as_ref() else {
                    return;
                };
                let Some(name) = crate::sync_sugar::locked_name(&pointer.name) else {
                    return;
                };
                Some(name)
            }
            _ => return,
        };
        // The concrete argument type, resolved through the expected payload
        // type: in a concrete enum impl the arg is i64 even though the enum
        // definition still shows T.
        if self.type_has_drop_impl(&arg_ty.to_ast()) {
            let message = match locked {
                Some(name) => msg::move_out_of_lock(name),
                None => msg::payload_must_be_moved(arg_ty),
            };
            self.error(message, arg.span);
        }
    }

    /// Compiler intrinsics `__atomic_<op>_<width>` and `__atomic_fence`, or
    /// `None` when `name` is not one. They are never generic, so only the
    /// plain-call path asks.
    fn try_resolve_atomic_intrinsic(
        &mut self,
        callee: &ast::Expression,
        name: &str,
        arguments: &[ast::Expression],
        span: Span,
    ) -> Option<Type> {
        use ast::PrimitiveType as P;
        let order = Type::Primitive(P::I32);
        let (params, result): (Vec<Type>, Type) = match name.strip_prefix("__atomic_")? {
            "fence" => (vec![order], Type::Unit),
            body => {
                let (op, width) = body.rsplit_once('_')?;
                let element = Type::Primitive(match width {
                    "i8" => P::I8,
                    "i32" => P::I32,
                    "i64" => P::I64,
                    _ => return None,
                });
                let address = Type::Pointer {
                    is_mutable: true,
                    is_volatile: false,
                    inner: Box::new(element.clone()),
                };
                match op {
                    "load" => (vec![address, order], element),
                    "store" => (vec![address, element, order], Type::Unit),
                    "exchange" | "fetch_add" | "fetch_sub" => (vec![address, element.clone(), order], element),
                    "cmpxchg" => (
                        vec![address, element.clone(), element, order.clone(), order],
                        Type::Primitive(P::Bool),
                    ),
                    _ => return None,
                }
            }
        };

        // Integer literals (e.g. the ordering constant) are accepted when
        // they fit the expected width.
        let arg_types: Vec<Type> = arguments
            .iter()
            .map(|arg| self.check_expr_with_literal_naturals(arg))
            .collect();
        set_expression_type(callee, Type::Function { params: params.clone(), return_type: Box::new(result.clone()) });
        record_contextual_literal_types(arguments, &params, None);
        if arguments.len() != params.len() {
            self.error(
                format!(
                    "atomic intrinsic '{name}' expected {} arguments, got {}",
                    params.len(),
                    arguments.len()
                ),
                span,
            );
        }
        for (i, (param_ty, arg_ty)) in params.iter().zip(&arg_types).enumerate() {
            let literal_ok = Self::literal_integer_value(&arguments[i]).is_some_and(|value| {
                matches!(param_ty, Type::Primitive(prim) if Self::integer_value_fits(value, prim))
            });
            // The address parameter accepts a pointer of any mutability: LLVM
            // atomic operations do not distinguish constness at runtime, and
            // wrappers hand over `&self.value` through a const `&Self` receiver.
            let address_ok = i == 0
                && matches!(
                    (param_ty, arg_ty),
                    (Type::Pointer { inner: expected, .. }, Type::Pointer { inner: found, .. })
                        if self.is_assignable(expected, found)
                );
            if !literal_ok
                && !address_ok
                && !self.is_assignable(param_ty, arg_ty)
                && !self.is_implicitly_castable(arg_ty, param_ty)
            {
                self.error(
                    format!("atomic intrinsic '{name}' parameter {i}: expected {param_ty}, got {arg_ty}"),
                    arguments[i].span,
                );
            }
        }
        Some(result)
    }
}
