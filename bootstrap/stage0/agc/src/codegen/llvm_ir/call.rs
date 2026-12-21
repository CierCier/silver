use crate::codegen::llvm_ir::HashMap;
use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::types::{BasicType, BasicTypeEnum};
use inkwell::values::{
    BasicMetadataValueEnum, BasicValue, BasicValueEnum, CallSiteValue, FunctionValue,
    InstructionOpcode, InstructionValue,
};
use inkwell::{AtomicOrdering, AtomicRMWBinOp};

use crate::codegen::SilverGenerator;
use crate::codegen::abi::AbiSlot;
use crate::codegen::llvm_ir::LlvmIrGenerator;
use crate::codegen::llvm_ir::aggregate::Operand;
use crate::codegen::llvm_ir::function_abi::Callee;
use crate::codegen::llvm_ir::{DeferAction, DeferredEntry, FunctionSig};
use crate::codegen::{CodegenError, CodegenResult};
use crate::lexer::Span;
use crate::parser::ast;
use crate::types::Type;

impl<'ctx> LlvmIrGenerator<'ctx> {
    pub(crate) fn emit_expression_statement(
        &mut self,
        expr: &ast::Expression,
    ) -> CodegenResult<()> {
        // Instructions after this one belong to the discarded expression.
        let marker = self
            .builder
            .get_insert_block()
            .and_then(|bb| bb.get_last_instruction());
        match expr.kind.as_ref() {
            ast::ExpressionKind::Call {
                function,
                arguments,
            } => {
                let value = self.emit_call_expression(function, arguments, true, &expr.span)?;
                self.drop_discarded_value(expr, marker, value)
            }
            ast::ExpressionKind::MethodCall {
                receiver,
                method,
                arguments,
            } => {
                let value = self
                    .emit_method_call_expression(receiver, method, arguments, true, &expr.span)?;
                self.drop_discarded_value(expr, marker, value)
            }
            ast::ExpressionKind::Block(block) => self.generate_block(block),
            ast::ExpressionKind::Match { expression, arms } => {
                self.emit_match_statement(expression, arms)
            }
            ast::ExpressionKind::Move(_)
            | ast::ExpressionKind::Ternary { .. }
            | ast::ExpressionKind::UnwrapOr { .. } => {
                let value = self.emit_expression_value(expr)?;
                self.drop_discarded_value(expr, marker, Some(value))
            }
            _ => {
                let _ = self.emit_expression_value(expr)?;
                Ok(())
            }
        }
    }

    /// Drops an owned rvalue that an expression statement discards.
    fn drop_discarded_value(
        &mut self,
        expr: &ast::Expression,
        marker: Option<InstructionValue<'ctx>>,
        value: Option<BasicValueEnum<'ctx>>,
    ) -> CodegenResult<()> {
        let Some(value) = value else {
            return Ok(());
        };
        let terminated = self
            .builder
            .get_insert_block()
            .and_then(|bb| bb.get_terminator())
            .is_some();
        if !terminated
            && let Some(ty) = self
                .selected_callee_return_type(expr, marker)
                .or_else(|| self.indirect_callee_return_type(expr))
                .or_else(|| self.resolve_argument_type(expr))
            && self.type_needs_drop_glue(&ty, &mut Vec::new())?
        {
            let function = self.insertion_function()?;
            let slot = self.create_entry_alloca(function, "discarded.owned", value.get_type())?;
            self.store_value(slot, value)
                .map_err(|e| CodegenError::new(format!("store discarded owned value: {e}")))?;
            self.emit_drop_glue_at_pointer(&ty, slot)?;
        }
        Ok(())
    }

    /// The return type of a discarded call through a function-typed value,
    /// such as a local callback.
    fn indirect_callee_return_type(&mut self, expr: &ast::Expression) -> Option<ast::Type> {
        let ast::ExpressionKind::Call { function, .. } = expr.kind.as_ref() else {
            return None;
        };
        match self.resolve_argument_type(function)?.kind.as_ref() {
            ast::TypeKind::Function(function_type) => Some((*function_type.return_type).clone()),
            _ => None,
        }
    }

    /// The declared return type of the function a discarded call targets: the
    /// last call emitted after `marker`. Overloads share a name, so the callee
    /// that overload resolution chose is the only reliable source of the type.
    /// Returns `None` when that call is indirect or the expression emitted no
    /// call at all, such as an atomic load, so the caller falls back.
    fn selected_callee_return_type(
        &self,
        expr: &ast::Expression,
        marker: Option<InstructionValue<'ctx>>,
    ) -> Option<ast::Type> {
        if !matches!(
            expr.kind.as_ref(),
            ast::ExpressionKind::Call { .. } | ast::ExpressionKind::MethodCall { .. }
        ) {
            return None;
        }
        let mut instruction = self.builder.get_insert_block()?.get_last_instruction();
        while let Some(current) = instruction {
            if Some(current) == marker {
                return None;
            }
            if current.get_opcode() == InstructionOpcode::Call {
                let callee = CallSiteValue::try_from(current)
                    .ok()
                    .and_then(|call| call.get_called_fn_value())?;
                let name = callee.get_name().to_str().ok()?;
                // Intrinsics such as a memcpy of the result are not the call.
                if !name.starts_with("llvm.") {
                    return self.signature_for_name(name).and_then(|sig| sig.return_type);
                }
            }
            instruction = current.get_previous_instruction();
        }
        None
    }

    pub(crate) fn emit_indirect_call_expression(
        &mut self,
        fn_ptr_val: BasicValueEnum<'ctx>,
        func_type: &ast::FunctionType,
        arguments: &[ast::Expression],
        allow_void: bool,
        span: &Span,
    ) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
        let fn_type = self.lower_function_type(
            &func_type.parameters,
            Some(&func_type.return_type),
            false,
            None,
        )?;

        let declared_param_count = func_type.parameters.len();

        let carried = Self::function_has_reference_abi(&func_type.parameters, Some(&func_type.return_type));
        let mut args = Vec::with_capacity(arguments.len());
        for (index, argument) in arguments.iter().enumerate() {
            let semantic_reference = func_type.parameters.get(index)
                .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)));
            let mut value = if semantic_reference { self.emit_reference_argument(argument)? }
                else { self.emit_value_with_target(argument, func_type.parameters.get(index))? };
            if index < declared_param_count {
                if let Some(casted) = self.try_apply_user_cast(
                    value,
                    argument,
                    &func_type.parameters[index],
                    &argument.span,
                )? {
                    value = casted;
                } else {
                    value = self.cast_expr_to_ast_type(
                        value,
                        Some(argument),
                        &func_type.parameters[index],
                        &argument.span,
                    )?;
                }
            }
            args.push(if carried { Operand::Value(value) } else { self.internal_argument(value)? });
        }

        if carried {
            let values = args
                .into_iter()
                .map(|arg| self.operand_value(arg, "arg").map_err(|e| CodegenError::new(e.to_string())))
                .collect::<CodegenResult<Vec<_>>>()?;
            return self.emit_carried_indirect_call(fn_ptr_val, func_type, &values);
        }
        let (_, value) = self.build_internal_call(
            Callee::Indirect(fn_type, fn_ptr_val.into_pointer_value()),
            &func_type.parameters,
            Some(&func_type.return_type),
            &args,
            "calltmp",
        )?;

        if let Some(value) = value {
            Ok(Some(value))
        } else if allow_void {
            Ok(None)
        } else {
            Err(CodegenError::with_span(
                "void function call cannot be used as a value",
                *span,
            ))
        }
    }

    pub(crate) fn emit_call_expression(
        &mut self,
        function_expr: &ast::Expression,
        arguments: &[ast::Expression],
        allow_void: bool,
        span: &Span,
    ) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
        let is_indirect =
            if let ast::ExpressionKind::Identifier(identifier) = function_expr.kind.as_ref() {
                self.lookup_storage(&identifier.name)
                    .and_then(|(_, ty)| match ty.kind.as_ref() {
                        ast::TypeKind::Function(f) => Some(f.clone()),
                        ast::TypeKind::Pointer(p) => {
                            if let ast::TypeKind::Function(f) = p.inner.kind.as_ref() {
                                Some(f.clone())
                            } else {
                                None
                            }
                        }
                        _ => None,
                    })
            } else {
                self.resolve_receiver_type(function_expr)
                    .and_then(|ty| match ty.kind.as_ref() {
                        ast::TypeKind::Function(f) => Some(f.clone()),
                        ast::TypeKind::Pointer(p) => {
                            if let ast::TypeKind::Function(f) = p.inner.kind.as_ref() {
                                Some(f.clone())
                            } else {
                                None
                            }
                        }
                        _ => None,
                    })
            };

        if let Some(func_type) = is_indirect {
            let fn_ptr = self.emit_expression_value(function_expr)?;
            return self.emit_indirect_call_expression(
                fn_ptr, &func_type, arguments, allow_void, span,
            );
        }

        // A callable-bound value (`f(x)` or `(self.f)(x)` with `F{U(T)}`)
        // whose instance is a lambda calls that lambda's `__call` (#217).
        if !matches!(function_expr.kind.as_ref(), ast::ExpressionKind::Identifier(identifier)
                if self.lookup_storage(&identifier.name).is_none())
            && let Some(ty) = self.resolve_receiver_type(function_expr)
            && let ast::TypeKind::Named(named) = ty.kind.as_ref()
            && named.path.len() == 1
            && named.path[0].name.starts_with(crate::semantic::LAMBDA_TYPE_PREFIX)
        {
            let method = ast::Identifier {
                name: "__call".to_string(),
                span: *span,
            };
            return self.emit_method_call_expression(function_expr, &method, arguments, allow_void, span);
        }

        let (fn_name, explicit_generics) = match function_expr.kind.as_ref() {
            ast::ExpressionKind::Identifier(identifier) => (identifier.name.clone(), None),
            ast::ExpressionKind::TypeName(ty) => {
                if let ast::TypeKind::Named(named) = ty.kind.as_ref() {
                    if named.path.len() == 1 {
                        (named.path[0].name.clone(), named.generics.clone())
                    } else {
                        return Err(CodegenError::with_span(
                            "only direct function calls are supported in LLVM IR codegen",
                            function_expr.span,
                        ));
                    }
                } else {
                    return Err(CodegenError::with_span(
                        "only direct function calls are supported in LLVM IR codegen",
                        function_expr.span,
                    ));
                }
            }
            _ => {
                return Err(CodegenError::with_span(
                    "only direct function calls are supported in LLVM IR codegen",
                    function_expr.span,
                ));
            }
        };

        // Atomic intrinsics (`__atomic_*`) lower to LLVM atomic instructions
        // directly; they never exist as LLVM functions.
        if let Some(emitted) =
            self.try_emit_atomic_intrinsic(&fn_name, arguments, allow_void, span)?
        {
            return Ok(emitted);
        }

        let llvm_name = if let Some(generics) = explicit_generics {
            if !generics.is_empty() {
                let type_args: Vec<Type> = generics.iter().map(Type::from_ast).collect();
                let arg_keys = type_args
                    .iter()
                    .map(|ty| crate::mangling::sanitize_type_key(&ty.canonical_key()))
                    .collect::<Vec<_>>();
                let base_prefix = format!("{fn_name}__{}_{}__", arg_keys.len(), arg_keys.join("_"));
                let param_prefix = format!("{base_prefix}{}_", arguments.len());
                let found = self
                    .function_name_to_symbol
                    .keys()
                    .filter(|name| name.starts_with(&param_prefix))
                    .min_by_key(|name| name.len())
                    .cloned();
                if let Some(mangled) = found {
                    self.imported_function_links
                        .get(&mangled)
                        .cloned()
                        .unwrap_or(mangled)
                } else {
                    let mangled = crate::semantic::monomorph::mangle_name(&fn_name, &type_args);
                    self.imported_function_links
                        .get(&mangled)
                        .cloned()
                        .unwrap_or(mangled)
                }
            } else {
                self.imported_function_links
                    .get(&fn_name)
                    .cloned()
                    .unwrap_or_else(|| fn_name.clone())
            }
        } else {
            self.resolve_free_function_symbol(&fn_name, arguments)?
        };
        let function = self.module.get_function(&llvm_name).ok_or_else(|| {
            CodegenError::with_span(
                format!("unknown function `{}`", fn_name),
                function_expr.span,
            )
        })?;
        let signature = self
            .signature_for_name(&fn_name)
            .or_else(|| self.signature_for_name(&llvm_name));
        let declared_param_count = signature
            .as_ref()
            .map(|sig| sig.params.len())
            .unwrap_or_else(|| function.get_type().get_param_types().len());
        let is_variadic = signature
            .as_ref()
            .map(|sig| sig.is_variadic)
            .unwrap_or_else(|| function.get_type().is_var_arg());

        let is_slice_variadic = signature
            .as_ref()
            .map(|sig| sig.is_slice_variadic)
            .unwrap_or(false);

        let internal = signature.as_ref().is_some_and(|sig| Self::internal_abi(sig.linkage.as_ref()));
        let mut args = Vec::with_capacity(arguments.len());
        if is_slice_variadic {
            let fixed_count = declared_param_count.saturating_sub(1);
            for (index, argument) in arguments.iter().take(fixed_count).enumerate() {
                let param_ty = signature.as_ref().and_then(|sig| sig.params.get(index));
                let semantic_reference = param_ty
                    .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)));
                let mut value = if semantic_reference { self.emit_reference_argument(argument)? }
                    else { self.emit_value_with_target(argument, param_ty)? };
                if let Some(signature) = &signature {
                    if signature.linkage.is_none() && !semantic_reference {
                        let arg_drops =
                            self.argument_moves_to_callee(argument, signature.params.get(index));
                        if arg_drops {
                            self.clear_drop_flag_of(argument)?;
                        }
                    }

                    if let Some(casted) = self.try_apply_user_cast(
                        value,
                        argument,
                        &signature.params[index],
                        &argument.span,
                    )? {
                        value = casted;
                    } else {
                        value = self.cast_expr_to_ast_type(
                            value,
                            Some(argument),
                            &signature.params[index],
                            &argument.span,
                        )?;
                    }

                    if let Some(linkage) = &signature.linkage {
                        value =
                            self.coerce_value_to_abi(value, &signature.params[index], linkage, AbiSlot::Argument)?;
                    }
                }
                args.push(if internal { self.internal_argument(value)? } else { Operand::Value(value) });
            }
            let trailing_args = &arguments[fixed_count..];
            let slice_ty = &signature.as_ref().unwrap().params[fixed_count];
            let slice_val =
                self.emit_variadic_slice_pack(slice_ty, trailing_args, function_expr.span)?;
            args.push(Operand::Value(slice_val));
        } else {
            for (index, argument) in arguments.iter().enumerate() {
                let source_type = self.resolve_argument_type(argument);
                let param_ty = signature.as_ref().and_then(|sig| sig.params.get(index));
                let semantic_reference = param_ty
                    .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)));
                let mut value = if semantic_reference { self.emit_reference_argument(argument)? }
                    else { self.emit_value_with_target(argument, param_ty)? };
                if index < declared_param_count {
                    if let Some(signature) = &signature {
                        // By-value argument of a Drop type: the callee's
                        // parameter destructor runs on exit, transferring
                        // ownership. Clear the caller's flag to avoid a
                        // double free; extern functions never drop params.
                        if signature.linkage.is_none() && !semantic_reference {
                            let arg_drops = self
                                .argument_moves_to_callee(argument, signature.params.get(index));
                            if arg_drops {
                                self.clear_drop_flag_of(argument)?;
                            }
                        }

                        // Prefer a user-defined cast method (e.g. a struct arg that
                        // `cast i32`s into an i32 parameter) over builtin casts.
                        if let Some(casted) = self.try_apply_user_cast(
                            value,
                            argument,
                            &signature.params[index],
                            &argument.span,
                        )? {
                            value = casted;
                        } else {
                            value = self.cast_expr_to_ast_type(
                                value,
                                Some(argument),
                                &signature.params[index],
                                &argument.span,
                            )?;
                        }

                        if let Some(linkage) = &signature.linkage {
                            value =
                                self.coerce_value_to_abi(value, &signature.params[index], linkage, AbiSlot::Argument)?;
                        }
                    }
                } else if is_variadic {
                    value = self.apply_variadic_default_promotion(
                        value,
                        source_type.as_ref(),
                        &argument.span,
                        signature.as_ref().and_then(|sig| sig.linkage.as_ref()),
                    )?;
                }
                args.push(if internal { self.internal_argument(value)? } else { Operand::Value(value) });
            }
        }

        let (call, value) = match &signature {
            Some(sig) if internal => {
                self.build_internal_call(
                    Callee::Direct(function),
                    &sig.params,
                    sig.return_type.as_ref(),
                    &args,
                    "calltmp",
                )?
            }
            _ => {
                let args = args
                    .into_iter()
                    .map(|arg| self.operand_value(arg, "arg").map(Into::into).map_err(|e| CodegenError::new(e.to_string())))
                    .collect::<CodegenResult<Vec<BasicMetadataValueEnum<'ctx>>>>()?;
                self.build_foreign_call(function, signature.as_ref(), args, "calltmp")?
            }
        };
        let is_noreturn = self.noreturn_functions.contains(&fn_name)
            || self
                .noreturn_functions
                .contains(function.get_name().to_str().unwrap_or(""));
        if is_noreturn {
            let noreturn_kind = Attribute::get_named_enum_kind_id("noreturn");
            let noreturn_attr = self.context.create_enum_attribute(noreturn_kind, 0);
            call.add_attribute(AttributeLoc::Function, noreturn_attr);
            self.builder
                .build_unreachable()
                .map_err(|e| CodegenError::new(format!("failed to emit unreachable: {e}")))?;
        }
        if let Some(value) = value {
            Ok(Some(value))
        } else if allow_void {
            Ok(None)
        } else {
            Err(CodegenError::with_span(
                "void function call cannot be used as a value",
                *span,
            ))
        }
    }

    /// Lowers a method call to a regular function call.
    ///
    /// Resolution strategy:
    /// 1) try `<Owner>__<method>` (mangled impl function)
    /// 2) fall back to `<method>`
    ///
    /// Receiver is passed either by value or pointer depending on the
    /// collected impl metadata / function signature.
    ///
    /// True when the callee runs a destructor on this by-value parameter at
    /// function exit: a non-pointer/reference type with a Drop impl, cascaded
    /// struct field drops, or an enum payload cascade.
    pub(crate) fn param_type_drops_on_exit(&mut self, ty: &ast::Type) -> CodegenResult<bool> {
        match ty.kind.as_ref() {
            ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_) => return Ok(false),
            ast::TypeKind::Tuple(elements) => {
                for element in elements {
                    if self.param_type_drops_on_exit(element)? {
                        return Ok(true);
                    }
                }
                return Ok(false);
            }
            ast::TypeKind::Array(array) => {
                return self.param_type_drops_on_exit(&array.element_type);
            }
            _ => {}
        }
        if self
            .get_drop_function_name(ty)
            .map(|drop_fn| drop_fn.is_some())
            .unwrap_or(false)
        {
            return Ok(true);
        }
        // Struct without its own Drop impl but with droppable fields:
        if self.struct_has_field_drops(ty)? {
            return Ok(true);
        }
        // An enum WITHOUT a Drop impl of its own still drops its payload at
        // scope exit via the tag-aware cascade — a by-value transfer must
        // clear the caller's flag for it too.
        self.enum_has_payload_cascade(ty)
    }

    fn struct_has_field_drops(&mut self, ty: &ast::Type) -> CodegenResult<bool> {
        let Some(named) = Self::extract_named_type_owned(ty) else {
            return Ok(false);
        };
        let base_name = named.path.last().map(|s| &s.name[..]).unwrap_or_default();
        if base_name == "Task"
            || self.enum_backing_type_for_named(&named).is_some()
            || (named.path.len() == 1
                && self.enum_payload_layouts.contains_key(&named.path[0].name))
        {
            return Ok(false);
        }
        let named_key = Self::named_type_key(&named);
        if !self.struct_fields.contains_key(base_name)
            && !self.struct_fields.contains_key(&named_key)
        {
            return Ok(false);
        }
        let fields: Vec<(String, ast::Type)> = match self.struct_fields.get(&named_key) {
            Some(f) => f.clone(),
            None => match self.struct_fields.get(base_name) {
                Some(f) => f.clone(),
                None => return Ok(false),
            },
        };
        for (_, fty) in fields {
            if self.param_type_drops_on_exit(&fty)? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// True when `ty` is an enum with a payload cascade (a payload layout
    /// whose variants carry Drop-typed values) and no Drop impl of its own.
    fn enum_has_payload_cascade(&mut self, ty: &ast::Type) -> CodegenResult<bool> {
        let Some(named) = Self::extract_named_type_owned(ty) else {
            return Ok(false);
        };
        if named.path.len() != 1 {
            return Ok(false);
        }
        let enum_name = &named.path[0].name;
        if !self.enum_payload_layouts.contains_key(enum_name) {
            return Ok(false);
        }
        if self
            .get_drop_function_name(ty)
            .map(|drop_fn| drop_fn.is_some())
            .unwrap_or(false)
        {
            // Has its own Drop impl: the body manages the payload.
            return Ok(false);
        }
        let substitutions: HashMap<String, ast::Type> = if let Some(params) =
            self.struct_generics.get(enum_name)
            && let Some(args) = &named.generics
            && params.len() == args.len()
        {
            params.iter().cloned().zip(args.iter().cloned()).collect()
        } else {
            HashMap::default()
        };
        let Some(payloads) = self.enum_variant_payload_types.get(enum_name).cloned() else {
            return Ok(false);
        };
        let mut has_drop = false;
        for types in payloads.values() {
            for pt in types {
                let concrete_pt = if substitutions.is_empty() {
                    pt.clone()
                } else {
                    Self::substitute_generic_type(pt, &substitutions)
                };
                if self.param_type_drops_on_exit(&concrete_pt)? {
                    has_drop = true;
                }
            }
        }
        Ok(has_drop)
    }

    /// Clear the tracked drop flag of `expr` when it names a local or
    /// parameter: ownership of the value is being transferred to a by-value
    /// callee that will run the destructor on its copy.
    /// Whether a by-value `argument` for parameter `param` passes ownership
    /// to the callee, which drops it. A `Slice` parameter only views a `Vec`
    /// or array argument, which keeps its owner.
    fn argument_moves_to_callee(&mut self, argument: &ast::Expression, param: Option<&ast::Type>) -> bool {
        if param.is_some_and(|param| match param.kind.as_ref() {
            ast::TypeKind::Named(named) => named.path.last().is_some_and(|seg| seg.name == "Slice"),
            _ => false,
        }) {
            return false;
        }
        match self.resolve_argument_type(argument) {
            Some(arg_ty) => self.param_type_drops_on_exit(&arg_ty).unwrap_or(false),
            None => match param {
                Some(param) => self.param_type_drops_on_exit(param).unwrap_or(false),
                None => false,
            },
        }
    }

    pub(crate) fn clear_drop_flag_of(&mut self, expr: &ast::Expression) -> CodegenResult<()> {
        if self.release_indexed_owner(expr)? {
            return Ok(());
        }
        if let ast::ExpressionKind::Identifier(ident) = expr.kind.as_ref() {
            if let Some(flag_ptr) = self.lookup_variable(&ident.name).and_then(|v| v.drop_flag) {
                self.builder
                    .build_store(flag_ptr, self.context.bool_type().const_int(0, false))
                    .map_err(|e| CodegenError::new(format!("failed to clear drop flag: {e}")))?;
            }
            self.clear_field_flags(&ident.name)?;
        } else if let Some((root_name, path)) = self.lvalue_root_and_path(expr) {
            self.clear_field_flags_for_path(&root_name, &path)?;
        } else {
            self.release_rvalue_field(expr)?;
        }
        Ok(())
    }

    pub(crate) fn emit_variadic_slice_pack(
        &mut self,
        slice_ast_ty: &ast::Type,
        arguments: &[ast::Expression],
        span: Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let function_ctx = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for variadic stack pack"))?;
        let elem_ast_ty = match slice_ast_ty.kind.as_ref() {
            ast::TypeKind::Slice(s) => &s.element_type,
            _ => {
                return Err(CodegenError::with_span(
                    "expected slice type for variadic parameter",
                    span,
                ));
            }
        };
        let elem_llvm_ty = self.lower_basic_type(elem_ast_ty)?;
        let i64_ty = self.context.i64_type();
        let len_val = i64_ty.const_int(arguments.len() as u64, false);

        let data_ptr = if arguments.is_empty() {
            self.context
                .ptr_type(inkwell::AddressSpace::default())
                .const_null()
        } else {
            let arr_llvm_ty = elem_llvm_ty.array_type(arguments.len() as u32);
            let arr_alloca =
                self.create_entry_alloca(function_ctx, "variadic.pack", arr_llvm_ty.into())?;
            for (i, arg) in arguments.iter().enumerate() {
                let mut arg_val = self.emit_value_with_target(arg, Some(elem_ast_ty))?;
                if let Some(casted) =
                    self.try_apply_user_cast(arg_val, arg, elem_ast_ty, &arg.span)?
                {
                    arg_val = casted;
                } else {
                    arg_val =
                        self.cast_expr_to_ast_type(arg_val, Some(arg), elem_ast_ty, &arg.span)?;
                }
                let idx_val = i64_ty.const_int(i as u64, false);
                let elem_ptr = unsafe {
                    self.builder
                        .build_gep(
                            arr_llvm_ty,
                            arr_alloca,
                            &[i64_ty.const_zero(), idx_val],
                            "var.elem.ptr",
                        )
                        .map_err(|e| CodegenError::with_span(e.to_string(), arg.span))?
                };
                self.store_value(elem_ptr, arg_val).map_err(|e| {
                    CodegenError::with_span(
                        format!("failed to store variadic element: {e}"),
                        arg.span,
                    )
                })?;
                if self.param_type_drops_on_exit(elem_ast_ty).unwrap_or(false) {
                    self.clear_drop_flag_of(arg)?;
                }
            }
            let zero = i64_ty.const_zero();
            unsafe {
                self.builder
                    .build_gep(arr_llvm_ty, arr_alloca, &[zero, zero], "var.data.ptr")
                    .map_err(|e| CodegenError::with_span(e.to_string(), span))?
            }
        };

        let slice_struct_ty = match self.lower_basic_type(slice_ast_ty)? {
            BasicTypeEnum::StructType(st) => st,
            _ => {
                return Err(CodegenError::with_span(
                    "expected struct type for slice",
                    span,
                ));
            }
        };
        let s0 = slice_struct_ty.get_undef();
        let s1 = self
            .builder
            .build_insert_value(s0, data_ptr, 0, "var.slice.ptr")
            .map_err(|e| CodegenError::with_span(e.to_string(), span))?;
        let s2 = self
            .builder
            .build_insert_value(s1, len_val, 1, "var.slice.len")
            .map_err(|e| CodegenError::with_span(e.to_string(), span))?;
        Ok(s2.as_basic_value_enum())
    }

    /// Whether `arguments` match the callee's parameter types, skipping the
    /// first `skip` params (the receiver for instance methods). Returns true
    /// when the signature is unknown so arity alone decides. Argument types
    /// come from a side-effect-free resolver, so casts (`(i64)x`) participate
    /// in matching as their target type.
    fn argument_types_match(
        &mut self,
        signature: Option<&FunctionSig>,
        arguments: &[ast::Expression],
        skip: usize,
    ) -> bool {
        let Some(sig) = signature else {
            return true;
        };
        if sig.params.len() < skip + arguments.len() {
            return false;
        }
        for (i, argument) in arguments.iter().enumerate() {
            let param_ty = Type::from_ast(&sig.params[skip + i]);
            let Some(arg_ty) = self.resolve_argument_type(argument) else {
                return false;
            };
            let arg_ty = Type::from_ast(&arg_ty);
            let borrowed_match = matches!(&param_ty, Type::Reference { is_mutable: false, inner } if inner.as_ref() == &arg_ty);
            if arg_ty != param_ty && !borrowed_match {
                return false;
            }
        }
        true
    }

    /// True when a literal argument's value does not fit its parameter in
    /// `signature`, as `300` does not fit a `u8`.
    /// Parameters before `skip` (a method receiver) take no argument.
    fn literal_argument_misfits(
        signature: Option<&FunctionSig>,
        arguments: &[ast::Expression],
        skip: usize,
    ) -> bool {
        let Some(sig) = signature else {
            return false;
        };
        // A typed variadic `u8... xs` packs its trailing arguments into a
        // slice of u8, so they are checked against the element type.
        let fixed = if sig.is_slice_variadic { sig.params.len().saturating_sub(1) } else { sig.params.len() };
        let rest_element = sig
            .params
            .last()
            .filter(|_| sig.is_slice_variadic)
            .and_then(|rest| match rest.kind.as_ref() {
                ast::TypeKind::Slice(slice) => Some(slice.element_type.as_ref()),
                _ => None,
            });
        arguments.iter().enumerate().any(|(index, argument)| {
            let position = skip + index;
            let param = if position < fixed { sig.params.get(position) } else { rest_element };
            let Some(param) = param else {
                return false;
            };
            matches!(param.kind.as_ref(), ast::TypeKind::Primitive(prim)
                if crate::semantic::typeck::TypeChecker::is_context_typed_literal(argument)
                    // Some(_) is any misfit, including one past i128, as
                    // the checker's `is_argument_castable` reads it.
                    && crate::semantic::typeck::TypeChecker::const_literal_misfit(argument, prim)
                        .is_some())
        })
    }

    /// Resolve the LLVM symbol for a direct call to a (non-generic) free
    /// function. Single-signature names resolve through the plain-name
    /// fallback (extern, #[link_name], imported, and un-overloaded functions
    /// alike); overloaded names pick the candidate whose arity and argument
    /// types match, mirroring method-call resolution.
    pub(crate) fn resolve_free_function_symbol(
        &mut self,
        name: &str,
        arguments: &[ast::Expression],
    ) -> CodegenResult<String> {
        // Overloaded names enumerate their hashed symbols from
        // source_function_symbols. Use the 1:1 effective-symbol mapping only
        // when no overload set exists.
        let candidates = self
            .source_function_symbols
            .get(name)
            .cloned()
            .unwrap_or_else(|| vec![self.effective_function_symbol(name).to_string()]);
        if candidates.len() <= 1 {
            return Ok(candidates
                .into_iter()
                .next()
                .unwrap_or_else(|| name.to_string()));
        }
        let mut arity_match: Option<String> = None;
        let mut type_match: Option<String> = None;
        for candidate in &candidates {
            let signature = self.signature_for_name(candidate);
            let declared = signature
                .as_ref()
                .map(|sig| sig.params.len())
                .unwrap_or_else(|| {
                    self.module
                        .get_function(candidate)
                        .map(|f| f.get_type().get_param_types().len())
                        .unwrap_or(0)
                });
            let variadic = signature
                .as_ref()
                .map(|sig| sig.is_variadic)
                .unwrap_or(false);
            let slice_variadic = signature
                .as_ref()
                .map(|sig| sig.is_slice_variadic)
                .unwrap_or(false);
            if !variadic && !slice_variadic && declared != arguments.len() {
                continue;
            }
            if slice_variadic && arguments.len() < declared.saturating_sub(1) {
                continue;
            }
            // The checker ruled out a candidate whose parameter cannot hold
            // a literal argument (`pick(300)` is not `pick(u8)`), so the
            // arity fallback must not pick it either (#214).
            if Self::literal_argument_misfits(signature.as_ref(), arguments, 0) {
                continue;
            }
            if variadic
                || slice_variadic
                || self.argument_types_match(signature.as_ref(), arguments, 0)
            {
                type_match = Some(candidate.clone());
                break;
            }
            if arity_match.is_none() {
                arity_match = Some(candidate.clone());
            }
        }
        Ok(type_match
            .or(arity_match)
            .unwrap_or_else(|| name.to_string()))
    }

    /// Whether a method receiver names a type (a static call) rather than
    /// a value.
    fn receiver_names_type(&mut self, receiver: &ast::Expression) -> bool {
        match receiver.kind.as_ref() {
            ast::ExpressionKind::TypeName(_) => true,
            // `Duration.from_nanos`: the checker records the type name itself.
            // That is not a value. A value binding of the same name still wins.
            ast::ExpressionKind::Identifier(identifier) => match self.lookup_value_type(&identifier.name) {
                Some(_) => false,
                None => match self.resolve_receiver_type(receiver) {
                    Some(ty) => matches!(
                        ty.kind.as_ref(),
                        ast::TypeKind::Named(named)
                            if named.path.last().is_some_and(|name| name.name == identifier.name)
                    ),
                    None => true,
                },
            },
            _ => false,
        }
    }

    /// The method overload a call `receiver.method(arguments)` resolves to,
    /// declaring it in the module if needed, or `None` when no candidate
    /// is known (generic impl methods are instantiated by the caller).
    pub(crate) fn select_method_overload(
        &mut self,
        receiver: &ast::Expression,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
    ) -> CodegenResult<Option<(String, FunctionValue<'ctx>)>> {
        let owners = self.receiver_owner_candidates(receiver);
        self.select_method_overload_among(&owners, receiver, method, arguments)
    }

    /// `select_method_overload` for a receiver whose owner candidates are
    /// already known, so callers that resolved them do not resolve the
    /// receiver again.
    pub(crate) fn select_method_overload_among(
        &mut self,
        owners: &[String],
        receiver: &ast::Expression,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
    ) -> CodegenResult<Option<(String, FunctionValue<'ctx>)>> {
        let mut candidates = Vec::new();
        for owner_name in owners {
            candidates.extend(self.overloaded_method_candidates(owner_name, &method.name));
            // An imported overload set keeps every link; the single-link map
            // holds only the last one registered.
            let method_key = format!("{owner_name}::{}", method.name);
            let imported = self
                .source_function_symbols
                .get(&method_key)
                .into_iter()
                .flatten()
                .chain(self.imported_function_links.get(&method_key));
            for link in imported {
                if !candidates.contains(link) {
                    candidates.push(link.clone());
                }
            }
        }
        candidates.push(method.name.clone());

        // Overload resolution: filter candidates by arity (instance methods
        // declare `args + 1` params, static/by-value-receiver methods `args`),
        // then prefer an exact argument-type match against the parameter
        // types. A type match beats the instance/static ordering; when no
        // argument types can be proven (or none match), fall back to the
        // first arity match so untypable expressions keep resolving.
        // A type receiver must select the static form (params == args); a
        // value receiver the instance form (params == args + 1). Arity alone
        // is ambiguous when a static method happens to take args + 1
        // parameters (e.g. the HttpRequest.new overloads) — that would pick
        // the instance form and emit the type name as a receiver value. An
        // identifier that fails type resolution is a type name (mirrors
        // receiver_owner_candidates); imported/unknown types stay static.
        let receiver_is_type = self.receiver_names_type(receiver);
        let mut instance_type: Option<(String, FunctionValue<'ctx>)> = None;
        let mut static_type: Option<(String, FunctionValue<'ctx>)> = None;
        let mut instance_fallback: Option<(String, FunctionValue<'ctx>)> = None;
        let mut static_fallback: Option<(String, FunctionValue<'ctx>)> = None;
        for name in &candidates {
            let function = if let Some(function) = self.module.get_function(name) {
                function
            } else if let Some(sig) = self.signature_for_name(name) {
                let fn_ty = self.lower_function_type(
                    &sig.params,
                    sig.return_type.as_ref(),
                    sig.is_variadic,
                    None,
                )?;
                let function = self.module.add_function(name, fn_ty, None);
                self.apply_function_linkage(function, &ast::Visibility::Public, &[]);
                function
            } else {
                continue;
            };
            let signature = self.signature_for_name(name);
            let declared = signature
                .as_ref()
                .map(|sig| sig.params.len())
                .unwrap_or_else(|| function.get_type().get_param_types().len());
            let variadic = signature
                .as_ref()
                .map(|sig| sig.is_variadic)
                .unwrap_or_else(|| function.get_type().is_var_arg());
            let slice_variadic = signature
                .as_ref()
                .map(|sig| sig.is_slice_variadic)
                .unwrap_or(false);
            let arity_matches = if slice_variadic {
                let fixed_needed = if receiver_is_type {
                    declared.saturating_sub(1)
                } else {
                    declared.saturating_sub(2)
                };
                arguments.len() >= fixed_needed
            } else {
                (receiver_is_type && declared == arguments.len())
                    || (!receiver_is_type && declared == arguments.len() + 1)
            };
            if variadic || arity_matches {
                let offset = if receiver_is_type { 0 } else { 1 };
                // As for free functions: the checker ruled out a method
                // whose parameter cannot hold a literal argument (#214).
                if Self::literal_argument_misfits(signature.as_ref(), arguments, offset) {
                    continue;
                }
                if variadic
                    || slice_variadic
                    || self.argument_types_match(signature.as_ref(), arguments, offset)
                {
                    if receiver_is_type {
                        if static_type.is_none() {
                            static_type = Some((name.clone(), function));
                        }
                    } else if instance_type.is_none() {
                        instance_type = Some((name.clone(), function));
                    }
                } else if receiver_is_type {
                    if static_fallback.is_none() {
                        static_fallback = Some((name.clone(), function));
                    }
                } else if instance_fallback.is_none() {
                    instance_fallback = Some((name.clone(), function));
                }
            }
        }
        Ok(instance_type
            .or(static_type)
            .or(instance_fallback)
            .or(static_fallback))
    }

    pub(crate) fn emit_method_call_expression(
        &mut self,
        receiver: &ast::Expression,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
        allow_void: bool,
        span: &Span,
    ) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
        self.emit_method_call_with_values(receiver, method, arguments, allow_void, span, None)
    }

    /// An array value such as `(flag ? a : b)` lowers to the address of the
    /// moved array. Loads the array itself, so the receiver that takes it
    /// owns its elements.
    fn load_moved_array(
        &mut self,
        value: &mut BasicValueEnum<'ctx>,
        ty: Option<&ast::Type>,
        span: Span,
    ) -> CodegenResult<()> {
        let Some(ty) = ty.filter(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Array(_))) else {
            return Ok(());
        };
        if !value.is_pointer_value() {
            return Ok(());
        }
        let array_ty = self.lower_basic_type(ty)?;
        *value = self
            .load_value(array_ty, value.into_pointer_value(), "method.recv.array")
            .map_err(|e| {
                CodegenError::with_span(format!("failed to load array receiver: {e}"), span)
            })?;
        Ok(())
    }

    pub(crate) fn emit_method_call_with_values(
        &mut self,
        receiver: &ast::Expression,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
        allow_void: bool,
        span: &Span,
        prepared: Option<(super::reference::ResolvedPlace<'ctx>, BasicValueEnum<'ctx>)>,
    ) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
        if method.name == "started"
            && arguments.is_empty()
            && let Some(receiver_ty) = self.resolve_receiver_type(receiver)
            && Self::task_result_type(&receiver_ty).is_some()
        {
            return self.emit_task_started(receiver, span).map(Some);
        }
        // A direct array method takes precedence over the borrowed slice view.
        if prepared.is_none()
            && let Some(receiver_ty) = self.resolve_receiver_type(receiver)
            && let Some(element) = Type::from_ast(&receiver_ty).strip_refs().sequence_element()
            && !Self::owner_name_candidates_from_type(&receiver_ty).iter().any(|owner| {
                // An array method, local or imported, hides the Slice method
                // of its name, as in type checking.
                self.method_overload_signatures.contains_key(&(owner.clone(), method.name.clone()))
                    || self.imported_function_links.contains_key(&format!("{owner}::{}", method.name))
            })
        {
            let view = ast::Expression {
                kind: Box::new(ast::ExpressionKind::Slice {
                    object: Box::new(receiver.clone()),
                    start: None,
                    end: None,
                    step: None,
                }),
                span: receiver.span,
                ty: Default::default(),
            };
            view.ty.set(Type::Slice { element: Box::new(element.clone()) }.to_ast());
            return self
                .emit_method_call_with_values(&view, method, arguments, allow_void, span, None);
        }
        let selected = self.select_method_overload(receiver, method, arguments)?;
        let selected_name = selected.as_ref().map(|(name, _)| name.clone());
        let selected_fn = selected.map(|(_, function)| function);

        let (function, lazy_name): (_, Option<String>) = if let Some(function) = selected_fn
        {
            (function, None)
        } else {
            let receiver_ty = self.resolve_receiver_type(receiver);

            if let Some(receiver_ty) = receiver_ty {
                if let Some(instantiated_name) =
                    self.try_instantiate_generic_impl_method_for_type(&receiver_ty, &method.name)?
                {
                    let function = self
                        .module
                        .get_function(&instantiated_name)
                        .ok_or_else(|| {
                            CodegenError::with_span(
                                format!("failed to materialize method `{}`", method.name),
                                method.span,
                            )
                        })?;
                    (function, Some(instantiated_name))
                } else {
                    return Err(CodegenError::with_span(
                        format!("unknown method `{}`", method.name),
                        method.span,
                    ));
                }
            } else {
                return Err(CodegenError::with_span(
                    format!("unknown method `{}`", method.name),
                    method.span,
                ));
            }
        };

        // The lazy path materializes (and registers) the mangled instance
        // after selection ran: resolve the signature against the MATERIALIZED
        // name. Otherwise conversion, drop-flag clearing, user casts, and ABI
        // coercion are silently skipped for lazily-instantiated generic
        // methods (native targets tolerate the resulting int-width
        // mismatches; wasm validation rejects them).
        let call_name = selected_name
            .or(lazy_name)
            .unwrap_or_else(|| method.name.clone());
        let signature = self.signature_for_name(&call_name);
        let declared_param_count = signature
            .as_ref()
            .map(|sig| sig.params.len())
            .unwrap_or_else(|| function.get_type().get_param_types().len());
        let is_variadic = signature
            .as_ref()
            .map(|sig| sig.is_variadic)
            .unwrap_or_else(|| function.get_type().is_var_arg());
        let is_slice_variadic = signature
            .as_ref()
            .map(|sig| sig.is_slice_variadic)
            .unwrap_or(false);

        let inferred_param_count = function.get_type().get_param_types().len();
        let inject_receiver = if is_slice_variadic {
            !self.receiver_names_type(receiver)
        } else {
            signature
                .as_ref()
                .map(|sig| sig.params.len() == arguments.len() + 1)
                .unwrap_or(inferred_param_count == arguments.len() + 1)
        };

        let internal = signature.as_ref().is_some_and(|sig| Self::internal_abi(sig.linkage.as_ref()));
        let mut args = Vec::with_capacity(arguments.len() + usize::from(inject_receiver));
        // The drop flag of a spilled receiver temporary, cleared by an explicit `drop()`.
        let mut receiver_temporary_flag = None;
        if inject_receiver {
            fn indirection_depth(mut ty: &ast::Type) -> usize {
                let mut depth = 0;
                loop {
                    match ty.kind.as_ref() {
                        ast::TypeKind::Pointer(p) => {
                            depth += 1;
                            ty = &p.inner;
                        }
                        ast::TypeKind::Reference(r) => {
                            depth += 1;
                            ty = &r.inner;
                        }
                        _ => return depth,
                    }
                }
            }
            let semantic_reference = signature.as_ref().and_then(|sig| sig.params.first())
                .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)));
            let receiver_ty = self.resolve_receiver_type(receiver);
            let recv_depth = receiver_ty.as_ref().map_or(0, indirection_depth);
            let receiver_is_pointer = recv_depth > 0;

            let expects_ref = signature
                .as_ref()
                .and_then(|sig| sig.params.first())
                .map(|first| {
                    matches!(
                        first.kind.as_ref(),
                        ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_)
                    )
                })
                .unwrap_or_else(|| {
                    function
                        .get_type()
                        .get_param_types()
                        .first()
                        .map(|param| param.is_pointer_type())
                        .unwrap_or(false)
                });
            let first_depth = signature
                .as_ref()
                .and_then(|sig| sig.params.first())
                .map_or_else(|| usize::from(expects_ref), indirection_depth);
            // Compare pointer/reference depth so `impl S* { f(&self) }`
            // (depth 2) borrows `p` (depth 1) instead of wrapping `p` itself,
            // while `impl S { f(&self) }` (depth 1) still auto-borrows `*p`.
            let borrow_receiver = first_depth > recv_depth;
            let deref_receiver = first_depth < recv_depth;
            let expected_receiver_llvm_ty = if !deref_receiver {
                None
            } else if let Some(signature) = &signature {
                if let Some(first_param) = signature.params.first() {
                    Some(self.lower_basic_type(first_param)?)
                } else {
                    None
                }
            } else {
                None
            };

            let receiver_arg = if let Some((place, value)) = prepared {
                if borrow_receiver {
                    if semantic_reference {
                        let volatile = self.lvalue_is_volatile(receiver);
                        self.reference_to_place(place, receiver.span, volatile)?
                    } else { place.ptr.as_basic_value_enum() }
                } else if deref_receiver {
                    let receiver_ptr = if receiver_ty.as_ref()
                        .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_))) {
                        self.reference_data(value, receiver.span)?
                    } else if let BasicValueEnum::PointerValue(pointer) = value {
                        pointer
                    } else {
                        return Err(CodegenError::with_span(
                            "pointer receiver did not lower to a pointer",
                            receiver.span,
                        ));
                    };
                    if let Some(expected_receiver_ty) = expected_receiver_llvm_ty {
                        self.load_value(expected_receiver_ty, receiver_ptr, "method.recv.load")
                            .map(|value| value.as_basic_value_enum())
                            .map_err(|e| {
                                CodegenError::with_span(
                                    format!("failed to load pointer receiver: {e}"),
                                    receiver.span,
                                )
                            })?
                    } else {
                        value
                    }
                } else if expects_ref {
                    if semantic_reference && value.is_pointer_value() {
                        self.build_reference(value.into_pointer_value(), self.initialized_reference_state())?
                    } else { value }
                } else {
                    if signature.as_ref().is_some_and(|sig| sig.linkage.is_none())
                        && receiver_ty.as_ref().is_some_and(|ty| {
                            self.param_type_drops_on_exit(ty).unwrap_or(false)
                        })
                    {
                        self.clear_drop_flag_of(receiver)?;
                    }
                    value
                }
            } else if deref_receiver {
                let receiver_value = self.emit_expression_value(receiver)?;
                let receiver_ptr = if receiver_ty.as_ref()
                    .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_))) {
                    self.reference_data(receiver_value, receiver.span)?
                } else if let BasicValueEnum::PointerValue(pointer) = receiver_value {
                    pointer
                } else {
                    return Err(CodegenError::with_span(
                        "pointer receiver did not lower to a pointer",
                        receiver.span,
                    ));
                };
                if let Some(expected_receiver_ty) = expected_receiver_llvm_ty {
                    self.load_value(expected_receiver_ty, receiver_ptr, "method.recv.load")
                        .map(|value| value.as_basic_value_enum())
                        .map_err(|e| {
                            CodegenError::with_span(
                                format!("failed to load pointer receiver: {e}"),
                                receiver.span,
                            )
                        })?
                } else {
                    receiver_value
                }
            } else if borrow_receiver {
                if let Ok(place) = self.resolve_lvalue_place(receiver) {
                    if semantic_reference {
                        let volatile = self.lvalue_is_volatile(receiver);
                        self.reference_to_place(place, receiver.span, volatile)?
                    } else { place.ptr.as_basic_value_enum() }
                } else {
                    let mut value = self.emit_expression_value(receiver)?;
                    let function_ctx = self.current_fn.ok_or_else(|| {
                        CodegenError::new("no active function for method call")
                    })?;
                    // The temporary owns an array receiver, whether moved
                    // from a place or returned by value, and drops its
                    // elements through its owner state, also for `*self`.
                    self.load_moved_array(&mut value, receiver_ty.as_ref(), receiver.span)?;
                    let owned_array = receiver_ty
                        .as_ref()
                        .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Array(_)));
                    let temp = self.create_entry_alloca(
                        function_ctx,
                        "method.recv.tmp",
                        value.get_type(),
                    )?;
                    self.store_value(temp, value).map_err(|e| {
                        CodegenError::with_span(
                            format!("failed to spill receiver for method call: {e}"),
                            receiver.span,
                        )
                    })?;

                    // If the spilled temporary owns heap memory (implements Drop),
                    // register a deferred cleanup so it doesn't leak.  Without this,
                    // chained calls like s.trim().replace(...).split(...) leak the
                    // intermediate String buffers.
                    if let Some(ref receiver_ty) = receiver_ty
                        && !receiver_is_pointer
                        && !semantic_reference
                        && !owned_array
                        && let Some(drop_fn_name) = self.get_drop_function_name(receiver_ty)?
                    {
                        let flag_name = format!("method.recv.tmp.{}.drop", self.temp_counter);
                        self.temp_counter += 1;
                        let flag_alloca =
                            self.create_entry_drop_flag(function_ctx, &flag_name)?;
                        self.builder
                            .build_store(
                                flag_alloca,
                                self.context.bool_type().const_int(1, false),
                            )
                            .map_err(|e| {
                                CodegenError::new(format!("failed to init temp drop flag: {e}"))
                            })?;
                        if let Some(scope) = self.defers.last_mut() {
                            scope.push(DeferredEntry {
                                action: DeferAction::DropCall(drop_fn_name, temp),
                                flag: Some(flag_alloca),
                            });
                        }
                        receiver_temporary_flag = Some(flag_alloca);
                    }

                    if semantic_reference || owned_array {
                        let ty = receiver_ty.as_ref().ok_or_else(|| CodegenError::with_span(
                            crate::diagnostics::messages::reference_state_unavailable(), receiver.span,
                        ))?;
                        let name = format!("method.recv.owner.{}", self.temp_counter);
                        self.temp_counter += 1;
                        let identifier = ast::Identifier { name, span: receiver.span };
                        self.register_owner_state(&identifier, ty, temp, true)?;
                    }
                    if semantic_reference {
                        let state = self.owner_node_for_storage(temp)
                            .unwrap_or_else(|| self.initialized_reference_state());
                        self.build_reference(temp, state)?
                    } else { temp.as_basic_value_enum() }
                }
            } else if expects_ref {
                let value = self.emit_expression_value(receiver)?;
                if semantic_reference && value.is_pointer_value() {
                    self.build_reference(value.into_pointer_value(), self.initialized_reference_state())?
                } else { value }
            } else {
                // An array receiver passes by value, not as a decayed pointer.
                let value = if receiver_ty
                    .as_ref()
                    .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Array(_)))
                {
                    let mut value = self.emit_expression_value(receiver)?;
                    self.load_moved_array(&mut value, receiver_ty.as_ref(), receiver.span)?;
                    value
                } else {
                    self.emit_value_with_target(
                        receiver,
                        signature.as_ref().and_then(|s| s.params.first()),
                    )?
                };
                // By-value receiver of a Drop type: the callee's parameter
                // destructor runs on function exit, so ownership transfers
                // to the callee. Clear the caller's drop flag, otherwise
                // both the callee's copy and the original free the same
                // resources (double free). Extern functions never drop
                // their parameters and are excluded.
                let receiver_drops = if let Some(receiver_ty) = &receiver_ty {
                    self.param_type_drops_on_exit(receiver_ty).unwrap_or(false)
                } else if let Some(signature) = &signature {
                    signature
                        .params
                        .first()
                        .is_some_and(|ty| self.param_type_drops_on_exit(ty).unwrap_or(false))
                } else {
                    false
                };
                if receiver_drops
                    && signature
                        .as_ref()
                        .map(|s| s.linkage.is_none())
                        .unwrap_or(true)
                {
                    self.clear_drop_flag_of(receiver)?;
                }
                value
            };

            let receiver_arg = if let Some(signature) = &signature {
                if let Some(first_param) = signature.params.first() {
                    // Prefer a user-defined cast method for the receiver.
                    let cast_arg = if let Some(casted) = self.try_apply_user_cast(
                        receiver_arg,
                        receiver,
                        first_param,
                        &receiver.span,
                    )? {
                        casted
                    } else {
                        self.cast_expr_to_ast_type(
                            receiver_arg,
                            Some(receiver),
                            first_param,
                            &receiver.span,
                        )?
                    };
                    // Apply ABI coercion for extern methods
                    if let Some(linkage) = &signature.linkage {
                        self.coerce_value_to_abi(cast_arg, first_param, linkage, AbiSlot::Argument)?
                    } else {
                        cast_arg
                    }
                } else {
                    receiver_arg
                }
            } else {
                receiver_arg
            };
            args.push(if internal { self.internal_argument(receiver_arg)? } else { Operand::Value(receiver_arg) });
        }

        if is_slice_variadic {
            let fixed_count = declared_param_count.saturating_sub(usize::from(inject_receiver) + 1);
            for (index, argument) in arguments.iter().take(fixed_count).enumerate() {
                let param_index = index + usize::from(inject_receiver);
                let expects_ref = signature
                    .as_ref()
                    .and_then(|sig| sig.params.get(param_index))
                    .map(|p| {
                        matches!(
                            p.kind.as_ref(),
                            ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_)
                        )
                    })
                    .unwrap_or(false);
                let semantic_reference = signature.as_ref().and_then(|sig| sig.params.get(param_index))
                    .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)));
                let mut value = if semantic_reference {
                    self.emit_reference_argument(argument)?
                } else if expects_ref
                    && self
                        .resolve_argument_type(argument)
                        .map(|t| {
                            !matches!(
                                t.kind.as_ref(),
                                ast::TypeKind::Pointer(_)
                                    | ast::TypeKind::Reference(_)
                                    | ast::TypeKind::Primitive(ast::PrimitiveType::Str)
                            )
                        })
                        .unwrap_or(false)
                {
                    if let Ok((ptr, _)) = self.resolve_lvalue_ptr(argument) {
                        ptr.as_basic_value_enum()
                    } else {
                        let val = self.emit_expression_value(argument)?;
                        let function_ctx = self.current_fn.ok_or_else(|| {
                            CodegenError::new("no active function for argument spill")
                        })?;
                        let temp =
                            self.create_entry_alloca(function_ctx, "arg.ref.tmp", val.get_type())?;
                        self.store_value(temp, val).map_err(|e| {
                            CodegenError::with_span(
                                format!("failed to spill argument for reference param: {e}"),
                                argument.span,
                            )
                        })?;
                        temp.as_basic_value_enum()
                    }
                } else {
                    let param_ty = signature.as_ref().and_then(|sig| sig.params.get(param_index));
                    self.emit_value_with_target(argument, param_ty)?
                };
                if let Some(signature) = &signature {
                    if signature.linkage.is_none() {
                        let arg_drops = !expects_ref
                            && self.argument_moves_to_callee(
                                argument,
                                signature.params.get(param_index),
                            );
                        if arg_drops {
                            self.clear_drop_flag_of(argument)?;
                        }
                    }
                    if let Some(casted) = self.try_apply_user_cast(
                        value,
                        argument,
                        &signature.params[param_index],
                        &argument.span,
                    )? {
                        value = casted;
                    } else {
                        value = self.cast_expr_to_ast_type(
                            value,
                            Some(argument),
                            &signature.params[param_index],
                            &argument.span,
                        )?;
                    }
                    if let Some(linkage) = &signature.linkage {
                        value = self.coerce_value_to_abi(
                            value,
                            &signature.params[param_index],
                            linkage,
                            AbiSlot::Argument,
                        )?;
                    }
                }
                args.push(if internal { self.internal_argument(value)? } else { Operand::Value(value) });
            }
            let trailing_args = &arguments[fixed_count..];
            let slice_param_index = fixed_count + usize::from(inject_receiver);
            let slice_ty = &signature.as_ref().unwrap().params[slice_param_index];
            let slice_val = self.emit_variadic_slice_pack(slice_ty, trailing_args, method.span)?;
            args.push(Operand::Value(slice_val));
        } else {
            for (index, argument) in arguments.iter().enumerate() {
                let source_type = self.resolve_argument_type(argument);
                let param_index = index + usize::from(inject_receiver);
                let expects_ref = signature
                    .as_ref()
                    .and_then(|sig| sig.params.get(param_index))
                    .map(|p| {
                        matches!(
                            p.kind.as_ref(),
                            ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_)
                        )
                    })
                    .unwrap_or(false);
                let semantic_reference = signature.as_ref().and_then(|sig| sig.params.get(param_index))
                    .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)));
                let mut value = if semantic_reference {
                    self.emit_reference_argument(argument)?
                } else if expects_ref
                    && self
                        .resolve_argument_type(argument)
                        .map(|t| {
                            !matches!(
                                t.kind.as_ref(),
                                ast::TypeKind::Pointer(_)
                                    | ast::TypeKind::Reference(_)
                                    | ast::TypeKind::Primitive(ast::PrimitiveType::Str)
                            )
                        })
                        .unwrap_or(false)
                {
                    if let Ok((ptr, _)) = self.resolve_lvalue_ptr(argument) {
                        ptr.as_basic_value_enum()
                    } else {
                        let val = self.emit_expression_value(argument)?;
                        let function_ctx = self.current_fn.ok_or_else(|| {
                            CodegenError::new("no active function for argument spill")
                        })?;
                        let temp =
                            self.create_entry_alloca(function_ctx, "arg.ref.tmp", val.get_type())?;
                        self.store_value(temp, val).map_err(|e| {
                            CodegenError::with_span(
                                format!("failed to spill argument for reference param: {e}"),
                                argument.span,
                            )
                        })?;
                        temp.as_basic_value_enum()
                    }
                } else {
                    let param_ty = signature.as_ref().and_then(|sig| sig.params.get(param_index));
                    self.emit_value_with_target(argument, param_ty)?
                };
                if param_index < declared_param_count {
                    if let Some(signature) = &signature {
                        // By-value argument of a Drop type: the callee's
                        // parameter destructor runs on exit, transferring
                        // ownership. Clear the caller's flag to avoid a
                        // double free; extern functions never drop params.
                        if signature.linkage.is_none() {
                            let arg_drops = !expects_ref
                                && self.argument_moves_to_callee(
                                    argument,
                                    signature.params.get(param_index),
                                );
                            if arg_drops {
                                self.clear_drop_flag_of(argument)?;
                            }
                        }
                        // Prefer a user-defined cast method over builtin casts.
                        if let Some(casted) = self.try_apply_user_cast(
                            value,
                            argument,
                            &signature.params[param_index],
                            &argument.span,
                        )? {
                            value = casted;
                        } else {
                            value = self.cast_expr_to_ast_type(
                                value,
                                Some(argument),
                                &signature.params[param_index],
                                &argument.span,
                            )?;
                        }
                        // Apply ABI coercion for extern methods
                        if let Some(linkage) = &signature.linkage {
                            value = self.coerce_value_to_abi(
                                value,
                                &signature.params[param_index],
                                linkage,
                            AbiSlot::Argument,
                            )?;
                        }
                    }
                } else if is_variadic {
                    value = self.apply_variadic_default_promotion(
                        value,
                        source_type.as_ref(),
                        &argument.span,
                        signature.as_ref().and_then(|sig| sig.linkage.as_ref()),
                    )?;
                }
                args.push(if internal { self.internal_argument(value)? } else { Operand::Value(value) });
            }
        }

        let name = format!("call.{call_name}");
        let (_, value) = match &signature {
            Some(sig) if internal => {
                self.build_internal_call(Callee::Direct(function), &sig.params, sig.return_type.as_ref(), &args, &name)?
            }
            _ => {
                let args = args
                    .into_iter()
                    .map(|arg| self.operand_value(arg, "arg").map(Into::into).map_err(|e| CodegenError::new(e.to_string())))
                    .collect::<CodegenResult<Vec<BasicMetadataValueEnum<'ctx>>>>()?;
                self.build_foreign_call(function, signature.as_ref(), args, &name)?
            }
        };
        // If this is an explicit drop() call, clear the drop flag so
        // the implicit destructor at scope exit doesn't double-free.
        if method.name == "drop" {
            self.clear_drop_flag_of(receiver)?;
            if let Some(flag) = receiver_temporary_flag {
                self.builder
                    .build_store(flag, self.context.bool_type().const_int(0, false))
                    .map_err(|e| CodegenError::new(format!("failed to clear temp drop flag: {e}")))?;
            }
        }

        if let Some(value) = value {
            Ok(Some(value))
        } else if allow_void {
            Ok(None)
        } else {
            Err(CodegenError::with_span(
                "void method call cannot be used as a value",
                *span,
            ))
        }
    }

    pub(crate) fn apply_variadic_default_promotion(
        &mut self,
        value: BasicValueEnum<'ctx>,
        source_type: Option<&ast::Type>,
        span: &Span,
        linkage: Option<&ast::ExternLinkage>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if matches!(linkage, Some(ast::ExternLinkage::C)) {
            if value.get_type() == self.reference_type().into() {
                self.require_initialized_c_reference(value, *span)?;
                return self.reference_data(value, *span).map(Into::into);
            }
            if value.get_type() == self.callable_type().into() {
                return self.callable_entry(value, true).map(Into::into);
            }
        }
        let Some(source_type) = source_type else {
            return Ok(value);
        };
        match value {
            BasicValueEnum::FloatValue(float_value) => {
                if matches!(
                    source_type.kind.as_ref(),
                    ast::TypeKind::Primitive(ast::PrimitiveType::F32)
                ) && float_value.get_type() == self.context.f32_type()
                {
                    self.builder
                        .build_float_ext(float_value, self.context.f64_type(), "vararg.fpext")
                        .map(|v| v.as_basic_value_enum())
                        .map_err(|e| {
                            CodegenError::with_span(
                                format!("failed variadic float promotion: {e}"),
                                *span,
                            )
                        })
                } else {
                    Ok(value)
                }
            }
            BasicValueEnum::IntValue(int_value) => {
                let signed = match source_type.kind.as_ref() {
                    ast::TypeKind::Primitive(
                        ast::PrimitiveType::I8 | ast::PrimitiveType::I16,
                    ) => true,
                    ast::TypeKind::Primitive(
                        ast::PrimitiveType::Bool
                        | ast::PrimitiveType::U8
                        | ast::PrimitiveType::U16,
                    ) => false,
                    _ => return Ok(value),
                };
                if int_value.get_type().get_bit_width() < 32 {
                    let promoted = if signed {
                        self.builder.build_int_s_extend(
                            int_value,
                            self.context.i32_type(),
                            "vararg.sext",
                        )
                    } else {
                        self.builder.build_int_z_extend(
                            int_value,
                            self.context.i32_type(),
                            "vararg.zext",
                        )
                    };
                    promoted
                        .map(|v| v.as_basic_value_enum())
                        .map_err(|e| {
                            CodegenError::with_span(
                                format!("failed variadic integer promotion: {e}"),
                                *span,
                            )
                        })
                } else {
                    Ok(value)
                }
            }
            _ => Ok(value),
        }
    }

    /// Lowers a call to a `__atomic_*` intrinsic into the matching LLVM atomic
    /// instruction. Returns `Ok(None)` when `name` is not an atomic intrinsic;
    /// `Ok(Some(None))` for a successfully emitted void intrinsic; and
    /// `Ok(Some(Some(v)))` for a value-producing intrinsic.
    ///
    /// The element width is encoded in the name suffix (`_i8`/`_i32`/`_i64`),
    /// since Silver emits opaque LLVM pointers and the pointee type is not
    /// recoverable from the pointer value. The ordering argument must be an
    /// integer literal: LLVM requires a constant ordering in the instruction.
    fn try_emit_atomic_intrinsic(
        &mut self,
        name: &str,
        arguments: &[ast::Expression],
        allow_void: bool,
        span: &Span,
    ) -> CodegenResult<Option<Option<BasicValueEnum<'ctx>>>> {
        let Some(body) = name.strip_prefix("__atomic_") else {
            return Ok(None);
        };
        let (op, width): (&str, u32) = match body {
            "load_i8" => ("load", 8),
            "load_i32" => ("load", 32),
            "load_i64" => ("load", 64),
            "store_i8" => ("store", 8),
            "store_i32" => ("store", 32),
            "store_i64" => ("store", 64),
            "exchange_i8" => ("exchange", 8),
            "exchange_i32" => ("exchange", 32),
            "exchange_i64" => ("exchange", 64),
            "fetch_add_i8" => ("fetch_add", 8),
            "fetch_add_i32" => ("fetch_add", 32),
            "fetch_add_i64" => ("fetch_add", 64),
            "fetch_sub_i8" => ("fetch_sub", 8),
            "fetch_sub_i32" => ("fetch_sub", 32),
            "fetch_sub_i64" => ("fetch_sub", 64),
            "cmpxchg_i8" => ("cmpxchg", 8),
            "cmpxchg_i32" => ("cmpxchg", 32),
            "cmpxchg_i64" => ("cmpxchg", 64),
            "fence" => ("fence", 0),
            _ => return Ok(None),
        };

        let int_ty = match width {
            8 => Some(self.context.i8_type()),
            32 => Some(self.context.i32_type()),
            64 => Some(self.context.i64_type()),
            _ => None,
        };

        // Emit all argument values; arity/type correctness is enforced by typeck.
        let mut values: Vec<BasicValueEnum<'ctx>> = arguments
            .iter()
            .map(|a| self.emit_expression_value(a))
            .collect::<CodegenResult<_>>()?;

        if op != "fence"
            && arguments.first().and_then(|arg| self.resolve_argument_type(arg))
                .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)))
        {
            values[0] = self.reference_data(values[0], arguments[0].span)?.as_basic_value_enum();
        }

        // `order` (and the two cmpxchg orders) must be compile-time constants.
        // Accept an integer literal or a reference to an immutable global
        // constant that holds a single integer literal (e.g. `seq_cst`).
        let order_of = |consts: &rustc_hash::FxHashMap<String, i128>,
                        idx: usize|
         -> CodegenResult<AtomicOrdering> {
            let int = values[idx].into_int_value();
            let mut value = int.get_zero_extended_constant();
            if value.is_none()
                && let ast::ExpressionKind::Identifier(ident) = &arguments[idx].kind.as_ref()
            {
                value = consts.get(&ident.name).copied().map(|v| v as u64);
            }
            let Some(value) = value else {
                return Err(CodegenError::with_span(
                    format!(
                        "atomic intrinsic '{}': ordering must be a literal constant",
                        name
                    ),
                    *span,
                ));
            };
            Ok(match value {
                0 => AtomicOrdering::Monotonic,
                1 => AtomicOrdering::Acquire,
                2 => AtomicOrdering::Release,
                3 => AtomicOrdering::AcquireRelease,
                4 => AtomicOrdering::SequentiallyConsistent,
                _ => {
                    return Err(CodegenError::with_span(
                        format!(
                            "atomic intrinsic '{}': invalid ordering {} (expected 0..=4)",
                            name, value
                        ),
                        *span,
                    ));
                }
            })
        };

        let void_err = || {
            Err(CodegenError::with_span(
                "void function call cannot be used as a value",
                *span,
            ))
        };

        // Silver integer literals default to i64, so a value argument must be
        // coerced to the width named in the intrinsic suffix (truncate when
        // wider, zero-extend when narrower) before it can drive an atomic op.
        let coerce = |v: BasicValueEnum<'ctx>, ty: inkwell::types::IntType<'ctx>| {
            let int = v.into_int_value();
            let from = int.get_type().get_bit_width();
            let to = ty.get_bit_width();
            let coerced = if from == to {
                int
            } else if from > to {
                self.builder
                    .build_int_truncate(int, ty, "atomic.trunc")
                    .map_err(|e| CodegenError::new(format!("atomic width truncate: {e}")))?
            } else {
                self.builder
                    .build_int_z_extend(int, ty, "atomic.zext")
                    .map_err(|e| CodegenError::new(format!("atomic width extend: {e}")))?
            };
            Ok(coerced)
        };
        let elem_ty = || int_ty.expect("elemental atomic op carries a width");

        match op {
            "load" => {
                let addr = values[0].into_pointer_value();
                let ordering = order_of(&self.global_const_values, 1)?;
                let int_ty = int_ty.expect("load carries an element width");
                let value = self
                    .builder
                    .build_load(int_ty, addr, "atomic.load")
                    .map_err(|e| CodegenError::new(format!("atomic load failed: {e}")))?;
                value
                    .as_instruction_value()
                    .expect("load produces an instruction")
                    .set_atomic_ordering(ordering)
                    .map_err(|e| CodegenError::new(format!("atomic load ordering: {e}")))?;
                Ok(Some(Some(value)))
            }
            "store" => {
                if !allow_void {
                    return void_err();
                }
                let addr = values[0].into_pointer_value();
                let val = coerce(values[1], elem_ty())?;
                let ordering = order_of(&self.global_const_values, 2)?;
                self.builder
                    .build_store(addr, val)
                    .map_err(|e| CodegenError::new(format!("atomic store failed: {e}")))?
                    .set_atomic_ordering(ordering)
                    .map_err(|e| CodegenError::new(format!("atomic store ordering: {e}")))?;
                Ok(Some(None))
            }
            "exchange" | "fetch_add" | "fetch_sub" => {
                let addr = values[0].into_pointer_value();
                let val = coerce(values[1], elem_ty())?;
                let ordering = order_of(&self.global_const_values, 2)?;
                let rmw = match op {
                    "exchange" => AtomicRMWBinOp::Xchg,
                    "fetch_add" => AtomicRMWBinOp::Add,
                    "fetch_sub" => AtomicRMWBinOp::Sub,
                    _ => unreachable!(),
                };
                let result = self
                    .builder
                    .build_atomicrmw(rmw, addr, val, ordering)
                    .map_err(|e| CodegenError::new(format!("atomicrmw failed: {e}")))?;
                Ok(Some(Some(result.as_basic_value_enum())))
            }
            "cmpxchg" => {
                let addr = values[0].into_pointer_value();
                let expected = coerce(values[1], elem_ty())?;
                let desired = coerce(values[2], elem_ty())?;
                let success = order_of(&self.global_const_values, 3)?;
                let failure = order_of(&self.global_const_values, 4)?;
                let pair = self
                    .builder
                    .build_cmpxchg(addr, expected, desired, success, failure)
                    .map_err(|e| CodegenError::new(format!("cmpxchg failed: {e}")))?;
                // cmpxchg yields `{T old, i1 success}` on this LLVM; the flag
                // is a real extractvalue (operand access would return the address).
                let flag = self
                    .extract_field(pair, 1, "cmpxchg.ok")
                    .map_err(|e| CodegenError::new(format!("cmpxchg flag: {e}")))?;
                Ok(Some(Some(flag)))
            }
            "fence" => {
                if !allow_void {
                    return void_err();
                }
                let ordering = order_of(&self.global_const_values, 0)?;
                if !matches!(
                    ordering,
                    AtomicOrdering::Acquire
                        | AtomicOrdering::Release
                        | AtomicOrdering::AcquireRelease
                        | AtomicOrdering::SequentiallyConsistent
                ) {
                    return Err(CodegenError::with_span(
                        format!(
                            "atomic intrinsic '{}': fence requires an acquire, release, acq_rel, or seq_cst ordering",
                            name
                        ),
                        *span,
                    ));
                }
                // A fence is a void instruction: naming it produces
                // `%atomic.fence = fence acquire`, which the LLVM verifier
                // rejects ("instructions returning void cannot have a name")
                // and crashes the backend. Emit it unnamed.
                self.builder
                    .build_fence(ordering, false, "")
                    .map_err(|e| CodegenError::new(format!("fence failed: {e}")))?;
                Ok(Some(None))
            }
            _ => unreachable!("atomic op table covers load/store/exchange/fetch/cmpxchg/fence"),
        }
    }
}
