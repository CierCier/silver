use inkwell::attributes::AttributeLoc;
use inkwell::types::{BasicType, BasicTypeEnum};
use inkwell::values::{
    AsValueRef, BasicMetadataValueEnum, BasicValue, BasicValueEnum, CallSiteValue, FunctionValue,
    InstructionOpcode, InstructionValue,
};
use inkwell::{AtomicOrdering, AtomicRMWBinOp};

use crate::codegen::llvm_ir::{CalledMethod, GenericMethod, LlvmIrGenerator};
use crate::codegen::llvm_ir::aggregate::Operand;
use crate::codegen::llvm_ir::function_abi::Callee;
use crate::codegen::llvm_ir::operators::built;
use crate::codegen::llvm_ir::FunctionSig;
use crate::codegen::{CodegenError, CodegenResult};
use crate::lexer::Span;
use crate::parser::ast;
use crate::types::Type;

/// See `overload_rank`. Ordered best first: `misfit` outweighs `conversions`.
#[derive(Default, PartialEq, Eq, PartialOrd, Ord)]
struct OverloadRank {
    /// A method called through a value that it does not take, as in
    /// `rc.get(&rc)`. One that takes the value comes first.
    ignores_receiver: bool,
    misfit: bool,
    conversions: usize,
}

/// What a call site needs to know about its callee's parameter list.
struct CalleeShape<'s> {
    signature: Option<&'s FunctionSig>,
    declared: usize,
    variadic: bool,
    slice_variadic: bool,
    internal: bool,
}

impl<'s> CalleeShape<'s> {
    /// The signature decides; a function without one is taken as declared.
    fn new(signature: Option<&'s FunctionSig>, function: Option<FunctionValue<'_>>) -> Self {
        let declared_type = function.map(|function| function.get_type());
        Self {
            signature,
            declared: signature.map_or_else(
                || declared_type.map_or(0, |ty| ty.get_param_types().len()),
                |sig| sig.params.len(),
            ),
            variadic: signature.map_or_else(|| declared_type.is_some_and(|ty| ty.is_var_arg()), |sig| sig.is_variadic),
            slice_variadic: signature.is_some_and(|sig| sig.is_slice_variadic),
            internal: signature
                .is_some_and(|sig| LlvmIrGenerator::internal_abi(sig.linkage.as_ref())),
        }
    }
}

/// Whether a function drops its by-value parameters, as every Silver function
/// does, also one linked from another module. Foreign functions never do.
fn callee_drops_parameters(signature: &FunctionSig) -> bool {
    matches!(signature.linkage, None | Some(ast::ExternLinkage::Silver))
}

pub(super) fn is_address_type(ty: &ast::Type) -> bool {
    matches!(
        ty.kind.as_ref(),
        ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_)
    )
}

fn is_reference_type(ty: &ast::Type) -> bool {
    matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_))
}

/// The result of a `kind` call, which only a statement may leave void.
fn call_result<'ctx>(
    value: Option<BasicValueEnum<'ctx>>,
    allow_void: bool,
    kind: &str,
    span: &Span,
) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
    if value.is_none() && !allow_void {
        return Err(CodegenError::with_span(
            format!("void {kind} call cannot be used as a value"),
            *span,
        ));
    }
    Ok(value)
}

/// The signature of a callable `ty`: a function type or a pointer to one.
fn function_type_of(ty: &ast::Type) -> Option<ast::FunctionType> {
    let ty = match ty.kind.as_ref() {
        ast::TypeKind::Pointer(pointer) => &pointer.inner,
        _ => ty,
    };
    match ty.kind.as_ref() {
        ast::TypeKind::Function(function) => Some(function.clone()),
        _ => None,
    }
}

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
        if expr.ty.numeric_cast.borrow().is_some() || expr.ty.checked_math.borrow().is_some() {
            let value = self.emit_expression_value(expr)?;
            return self.drop_discarded_value(expr, marker, Some(value));
        }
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
                let value = self.emit_recorded_method_call(
                    &expr.methods, receiver, method, arguments, true, &expr.span,
                )?;
                self.drop_discarded_value(expr, marker, value)
            }
            ast::ExpressionKind::Block(block) => self.generate_block(block),
            ast::ExpressionKind::Match { expression, arms } => {
                self.emit_match_statement(expression, &expr.methods, arms)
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
            self.store_value(slot, value)?;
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
                    return self
                        .signature_for_name(name)
                        .and_then(|sig| sig.return_type);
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

        let carried =
            Self::function_has_reference_abi(&func_type.parameters, Some(&func_type.return_type));
        let mut args = Vec::with_capacity(arguments.len());
        for (index, argument) in arguments.iter().enumerate() {
            let parameter = func_type.parameters.get(index);
            let mut value = if parameter.is_some_and(is_reference_type) {
                self.emit_reference_argument(argument, parameter)?
            } else {
                self.emit_value_with_target(argument, parameter)?
            };
            if index < declared_param_count {
                // As in a direct call, the callee drops an owned argument.
                if !parameter.is_some_and(is_reference_type)
                    && self.argument_moves_to_callee(argument, parameter)
                {
                    self.clear_drop_flag_of(argument)?;
                }
                value =
                    self.convert_argument(value, argument, &func_type.parameters[index], None)?;
            }
            args.push(if carried {
                Operand::Value(value)
            } else {
                self.internal_argument(value)?
            });
        }

        if carried {
            let values = args
                .into_iter()
                .map(|arg| {
                    self.operand_value(arg, "arg")
                        .map_err(|e| CodegenError::new(e.to_string()))
                })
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

        call_result(value, allow_void, "function", span)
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
                    .and_then(|(_, ty)| function_type_of(&ty))
            } else {
                self.resolve_receiver_type(function_expr)
                    .and_then(|ty| function_type_of(&ty))
            };

        if let Some(func_type) = is_indirect {
            let fn_ptr = self.emit_expression_value(function_expr)?;
            return self
                .emit_indirect_call_expression(fn_ptr, &func_type, arguments, allow_void, span);
        }

        // A callable-bound value (`f(x)` or `(self.f)(x)` with `F{U(T)}`)
        // whose instance is a lambda calls that lambda's `__call` (#217).
        if !matches!(function_expr.kind.as_ref(), ast::ExpressionKind::Identifier(identifier)
                if self.lookup_storage(&identifier.name).is_none())
            && let Some(ty) = self.resolve_receiver_type(function_expr)
            && let ast::TypeKind::Named(named) = ty.kind.as_ref()
            && named.path.len() == 1
            && named.path[0]
                .name
                .starts_with(crate::semantic::LAMBDA_TYPE_PREFIX)
        {
            let method = ast::Identifier {
                name: "__call".to_string(),
                span: *span,
            };
            return self.emit_method_call_expression(
                function_expr,
                &method,
                arguments,
                allow_void,
                span,
            );
        }

        let (fn_name, explicit_generics) = match function_expr.kind.as_ref() {
            ast::ExpressionKind::Identifier(identifier) => (identifier.name.clone(), None),
            ast::ExpressionKind::TypeName(ty)
                if let ast::TypeKind::Named(named) = ty.kind.as_ref()
                    && named.path.len() == 1 =>
            {
                (named.path[0].name.clone(), named.generics.clone())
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

        let llvm_name = match explicit_generics {
            Some(generics) if !generics.is_empty() => {
                let type_args: Vec<Type> = generics.iter().map(Type::from_ast).collect();
                let arg_keys = type_args
                    .iter()
                    .map(|ty| crate::mangling::sanitize_type_key(&ty.canonical_key()))
                    .collect::<Vec<_>>();
                let base_prefix = format!("{fn_name}__{}_{}__", arg_keys.len(), arg_keys.join("_"));
                let param_prefix = format!("{base_prefix}{}_", arguments.len());
                let mangled = self
                    .function_name_to_symbol
                    .keys()
                    .filter(|name| name.starts_with(&param_prefix))
                    .min_by_key(|name| name.len())
                    .cloned()
                    .unwrap_or_else(|| {
                        crate::semantic::monomorph::mangle_name(&fn_name, &type_args)
                    });
                self.linked_symbol(mangled)
            }
            Some(_) => self.linked_symbol(fn_name.clone()),
            None => self.resolve_free_function_symbol(&fn_name, arguments, function_expr.span)?,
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
        let shape = CalleeShape::new(signature.as_ref(), Some(function));
        let fixed_count = if shape.slice_variadic {
            shape.declared.saturating_sub(1)
        } else {
            arguments.len()
        };
        let mut args = Vec::with_capacity(arguments.len());
        for (index, argument) in arguments.iter().take(fixed_count).enumerate() {
            args.push(self.lower_argument(argument, index, &shape, false)?);
        }
        if let Some(signature) = signature.as_ref().filter(|_| shape.slice_variadic) {
            let slice_val = self.emit_variadic_slice_pack(
                &signature.params[fixed_count],
                &arguments[fixed_count..],
                function_expr.span,
            )?;
            args.push(Operand::Value(slice_val));
        }

        let (call, value) = self.build_resolved_call(function, &shape, args, "calltmp")?;
        let is_noreturn = self.noreturn_functions.contains(&fn_name)
            || self
                .noreturn_functions
                .contains(function.get_name().to_str().unwrap_or(""));
        if is_noreturn {
            call.add_attribute(AttributeLoc::Function, self.enum_attribute("noreturn"));
            self.builder.build_unreachable()?;
        }
        call_result(value, allow_void, "function", span)
    }

    fn linked_symbol(&self, name: String) -> String {
        self.imported_function_links
            .get(&name)
            .cloned()
            .unwrap_or(name)
    }

    /// Converts `value` to parameter type `parameter`, preferring a user-defined
    /// cast method (a struct argument that `cast i32`s into an i32 parameter),
    /// then coerces it to the ABI of `callee`, whose parameter `index` it is.
    pub(super) fn convert_argument(
        &mut self,
        value: BasicValueEnum<'ctx>,
        argument: &ast::Expression,
        parameter: &ast::Type,
        callee: Option<(&FunctionSig, usize)>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let value = if self.is_cast_to_parameter(argument, parameter) {
            self.apply_user_cast(value, argument, parameter, &argument.span)?
        } else {
            self.cast_expr_to_ast_type(value, Some(argument), parameter, &argument.span)?
        };
        let value = self.sanitize_escaping_value(value, parameter, argument.span)?;
        let Some((signature, index)) = callee else { return Ok(value) };
        let Some(linkage) = &signature.linkage else { return Ok(value) };
        let slots =
            self.argument_slots(Some(linkage), &signature.params, signature.return_type.as_ref())?;
        self.coerce_value_to_abi(value, parameter, linkage, slots[index])
    }

    /// Whether a user-defined cast converts `argument` to type `parameter`. A
    /// cast of a type to itself runs only where it is written.
    pub(super) fn is_cast_to_parameter(&mut self, argument: &ast::Expression, parameter: &ast::Type) -> bool {
        self.user_cast(argument, parameter).is_some()
            && self
                .resolve_argument_type(argument)
                .is_none_or(|ty| Self::cast_method_name(&ty) != Self::cast_method_name(parameter))
    }

    /// Keeps a temporary `argument` that a user-defined cast only borrows until
    /// the end of the scope, which drops it. A place keeps its own owner.
    pub(crate) fn own_cast_temporary(
        &mut self,
        value: BasicValueEnum<'ctx>,
        argument: &ast::Expression,
    ) -> CodegenResult<()> {
        use ast::ExpressionKind::{FieldAccess, Identifier, Index, Unary};
        if matches!(
            argument.kind.as_ref(),
            Identifier(_)
                | FieldAccess { .. }
                | Index { .. }
                | Unary { operator: ast::UnaryOperator::Dereference, .. }
        ) {
            return Ok(());
        }
        let Some(ty) = self.resolve_argument_type(argument) else {
            return Ok(());
        };
        if !is_address_type(&ty) && self.type_needs_drop_glue(&ty, &mut Vec::new())? {
            self.spill_owned_value(value, &ty, argument.span)?;
        }
        Ok(())
    }

    /// Lowers the argument for parameter `index` of a direct call. With
    /// `auto_borrow`, as in method calls, a value passed to a pointer
    /// parameter passes its address.
    fn lower_argument(
        &mut self,
        argument: &ast::Expression,
        index: usize,
        shape: &CalleeShape<'_>,
        auto_borrow: bool,
    ) -> CodegenResult<Operand<'ctx>> {
        let parameter = shape.signature.and_then(|sig| sig.params.get(index));
        let promoted = index >= shape.declared && shape.variadic;
        let source_type = if promoted {
            self.resolve_argument_type(argument)
        } else {
            None
        };
        let semantic_reference = parameter.is_some_and(is_reference_type);
        let by_address = auto_borrow && parameter.is_some_and(is_address_type);
        let mut value = if semantic_reference {
            self.emit_reference_argument(argument, parameter)?
        } else if by_address
            && self.resolve_argument_type(argument).is_some_and(|ty| {
                !is_address_type(&ty)
                    && !matches!(
                        ty.kind.as_ref(),
                        ast::TypeKind::Primitive(ast::PrimitiveType::Str)
                    )
            })
        {
            self.argument_address(argument)?
        } else {
            self.emit_value_with_target(argument, parameter)?
        };
        if index < shape.declared {
            if let Some(signature) = shape.signature {
                // By-value argument of a Drop type: the callee's parameter
                // destructor runs on exit, transferring ownership. Clear the
                // caller's flag to avoid a double free.
                let borrowed = if auto_borrow {
                    by_address
                } else {
                    semantic_reference
                };
                if callee_drops_parameters(signature)
                    && !borrowed
                    && self.argument_moves_to_callee(argument, signature.params.get(index))
                {
                    self.clear_drop_flag_of(argument)?;
                }
                value = self.convert_argument(
                    value,
                    argument,
                    &signature.params[index],
                    Some((signature, index)),
                )?;
            }
        } else if shape.variadic {
            value = self.apply_variadic_default_promotion(
                value,
                source_type.as_ref(),
                &argument.span,
                shape.signature.and_then(|sig| sig.linkage.as_ref()),
            )?;
        }
        if shape.internal {
            self.internal_argument(value)
        } else {
            Ok(Operand::Value(value))
        }
    }

    /// The address of `argument`, spilled to a temporary if it has no place.
    fn argument_address(
        &mut self,
        argument: &ast::Expression,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if let Ok((ptr, _)) = self.resolve_lvalue_ptr(argument) {
            return Ok(ptr.as_basic_value_enum());
        }
        let value = self.emit_expression_value(argument)?;
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for argument spill"))?;
        let temp = self.create_entry_alloca(function, "arg.ref.tmp", value.get_type())?;
        self.store_value(temp, value)?;
        Ok(temp.as_basic_value_enum())
    }

    /// Emits the call of a resolved function with lowered `args`, by the
    /// internal or the foreign convention.
    fn build_resolved_call(
        &mut self,
        function: FunctionValue<'ctx>,
        shape: &CalleeShape<'_>,
        args: Vec<Operand<'ctx>>,
        name: &str,
    ) -> CodegenResult<(CallSiteValue<'ctx>, Option<BasicValueEnum<'ctx>>)> {
        match shape.signature {
            Some(sig) if shape.internal => self.build_internal_call(
                Callee::Direct(function),
                &sig.params,
                sig.return_type.as_ref(),
                &args,
                name,
            ),
            _ => {
                let args = args
                    .into_iter()
                    .map(|arg| {
                        self.operand_value(arg, "arg")
                            .map(Into::into)
                            .map_err(|e| CodegenError::new(e.to_string()))
                    })
                    .collect::<CodegenResult<Vec<BasicMetadataValueEnum<'ctx>>>>()?;
                self.build_foreign_call(function, shape.signature, args, name)
            }
        }
    }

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
        if matches!(self.get_drop_function_name(ty), Ok(Some(_))) {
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
        let Some(fields) = self
            .struct_fields
            .get(&named_key)
            .or_else(|| self.struct_fields.get(base_name))
            .cloned()
        else {
            return Ok(false);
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
        if matches!(self.get_drop_function_name(ty), Ok(Some(_))) {
            // Has its own Drop impl: the body manages the payload.
            return Ok(false);
        }
        let substitutions = self.type_arguments(enum_name, &named);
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

    /// Whether a by-value `argument` for parameter `param` passes ownership
    /// to the callee, which drops it. A `Slice` parameter only views a `Vec`
    /// or array argument, which keeps its owner, and so does an argument that a
    /// user-defined cast borrows to make the parameter's value.
    fn argument_moves_to_callee(
        &mut self,
        argument: &ast::Expression,
        param: Option<&ast::Type>,
    ) -> bool {
        if param.is_some_and(|param| match param.kind.as_ref() {
            ast::TypeKind::Slice(_) => true,
            ast::TypeKind::Named(named) => named.path.last().is_some_and(|seg| seg.name == "Slice"),
            _ => false,
        }) || param.is_some_and(|param| self.is_cast_to_parameter(argument, param))
        {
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

    /// Marks a named binding, and its fields, as no longer owned here.
    pub(crate) fn clear_binding_flags(&mut self, name: &str) -> CodegenResult<()> {
        if let Some(flag) = self.lookup_variable(name).and_then(|var| var.drop_flag) {
            self.builder
                .build_store(flag, self.context.bool_type().const_int(0, false))?;
        }
        self.clear_field_flags(name)
    }

    /// Clear the tracked drop flag of `expr` when it names a local or
    /// parameter: ownership of the value is being transferred to a by-value
    /// callee that will run the destructor on its copy.
    pub(crate) fn clear_drop_flag_of(&mut self, expr: &ast::Expression) -> CodegenResult<()> {
        if self.release_indexed_owner(expr)? {
            return Ok(());
        }
        if let ast::ExpressionKind::Identifier(ident) = expr.kind.as_ref() {
            self.clear_binding_flags(&ident.name)?;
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
                arg_val = self.convert_argument(arg_val, arg, elem_ast_ty, None)?;
                let idx_val = i64_ty.const_int(i as u64, false);
                let elem_ptr = unsafe {
                    self.builder.build_gep(
                        arr_llvm_ty,
                        arr_alloca,
                        &[i64_ty.const_zero(), idx_val],
                        "var.elem.ptr",
                    )?
                };
                self.store_value(elem_ptr, arg_val)?;
                if self.param_type_drops_on_exit(elem_ast_ty).unwrap_or(false) {
                    self.clear_drop_flag_of(arg)?;
                }
            }
            let zero = i64_ty.const_zero();
            unsafe {
                self.builder
                    .build_gep(arr_llvm_ty, arr_alloca, &[zero, zero], "var.data.ptr")?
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
        let names = ["var.slice.ptr", "var.slice.len"];
        self.build_pair(slice_struct_ty, data_ptr, len_val, names)
    }

    /// How well typed `arguments` fit `signature`, by the checker's rules: the
    /// number of arguments that convert, so 0 is an exact match and the lowest
    /// rank is the overload the checker chose. A call the checker accepted never
    /// uses a signature marked `misfit`. An unknown signature fits, so that
    /// arity alone decides. Parameters before `skip` (a method receiver) take no
    /// argument.
    fn overload_rank(
        &self,
        signature: Option<&FunctionSig>,
        arguments: &[ast::Expression],
        argument_types: &[Option<Type>],
        skip: usize,
    ) -> OverloadRank {
        use crate::semantic::typeck::TypeChecker;
        let mut rank = OverloadRank::default();
        let Some(sig) = signature else {
            return rank;
        };
        // A typed variadic `u8... xs` packs its trailing arguments into a
        // slice of u8, so they are checked against the element type.
        let fixed = if sig.is_slice_variadic {
            sig.params.len().saturating_sub(1)
        } else {
            sig.params.len()
        };
        let rest_element = sig
            .params
            .last()
            .filter(|_| sig.is_slice_variadic)
            .and_then(|rest| match rest.kind.as_ref() {
                ast::TypeKind::Slice(slice) => Some(slice.element_type.as_ref()),
                _ => None,
            });
        for (index, (argument, found)) in arguments.iter().zip(argument_types).enumerate() {
            let position = skip + index;
            let param = if position < fixed {
                sig.params.get(position)
            } else {
                rest_element
            };
            let Some(param) = param.map(Type::from_ast) else {
                continue;
            };
            // A widened scalar and an incompatible array otherwise tie at one conversion.
            rank.misfit |= matches!(
                (&param, found),
                (Type::Array { .. }, Some(Type::Primitive(_)))
            ) || TypeChecker::initializer_misfit(&param, argument)
                || found.as_ref().is_some_and(|found| self.only_one_is_a_number(found, &param));
            if let Type::Primitive(to) = &param {
                rank.misfit |= match found {
                    Some(Type::Primitive(from)) => {
                        !TypeChecker::scalar_argument_fits(Some(argument), from, to)
                            .unwrap_or(from == to)
                    }
                    _ => {
                        TypeChecker::is_context_typed_literal(argument)
                            && TypeChecker::const_literal_misfit(argument, to).is_some()
                    }
                };
            }
            let exact = found.as_ref().is_some_and(|found| {
                *found == param
                    || matches!(&param, Type::Reference { is_mutable: false, inner } if **inner == *found)
            });
            rank.conversions += usize::from(!exact);
        }
        rank
    }

    /// Whether a number would have to become a struct, or a struct a number,
    /// without a cast for it.
    fn only_one_is_a_number(&self, found: &Type, param: &Type) -> bool {
        let (found, param) = (found.referent(), param.referent());
        match (found, param) {
            (Type::Primitive(_), Type::Named { .. }) | (Type::Named { .. }, Type::Primitive(_)) => {
                let (found, param) = (found.to_ast(), param.to_ast());
                self.defines_operators(if matches!(found.kind.as_ref(), ast::TypeKind::Primitive(_)) { &param } else { &found })
                    && self.user_cast_between(&found, &param).is_none()
            }
            _ => false,
        }
    }

    /// Argument types come from a side-effect-free resolver, so casts
    /// (`(i64)x`) take part in overload selection as their target type. It
    /// calls every integer literal an `i32`, so those are typed by value.
    fn overload_argument_types(&mut self, arguments: &[ast::Expression]) -> Vec<Option<Type>> {
        use crate::semantic::typeck::TypeChecker;
        arguments
            .iter()
            .map(
                |argument| match TypeChecker::integer_literal_type(argument) {
                    Some(natural) => Some(Type::Primitive(natural)),
                    None => self
                        .resolve_argument_type(argument)
                        .as_ref()
                        .map(Type::from_ast),
                },
            )
            .collect()
    }

    fn is_symbol_accessible(&self, llvm_name: &str, usage_file: u32) -> bool {
        self.private_symbols
            .get(llvm_name)
            .is_none_or(|scope| scope.is_accessible_from(usage_file))
    }

    /// Resolve the LLVM symbol for a direct call to a (non-generic) free
    /// function. Single-signature names resolve through the plain-name
    /// fallback (extern, #[link_name], imported, and un-overloaded functions
    /// alike); overloaded names pick the candidate of matching arity with the
    /// lowest `overload_rank`, mirroring method-call resolution.
    pub(crate) fn resolve_free_function_symbol(
        &mut self,
        name: &str,
        arguments: &[ast::Expression],
        call_span: Span,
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
        let argument_types = self.overload_argument_types(arguments);
        let mut best_public: Option<(OverloadRank, &String)> = None;
        let mut best_private: Option<(OverloadRank, &String)> = None;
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
            let (variadic, slice_variadic) = signature.as_ref().map_or((false, false), |sig| {
                (sig.is_variadic, sig.is_slice_variadic)
            });
            if !variadic && !slice_variadic && declared != arguments.len() {
                continue;
            }
            if slice_variadic && arguments.len() < declared.saturating_sub(1) {
                continue;
            }
            let rank = self.overload_rank(signature.as_ref(), arguments, &argument_types, 0);
            let best = if self.is_symbol_accessible(candidate, call_span.file) {
                &mut best_public
            } else {
                &mut best_private
            };
            if best.as_ref().is_none_or(|(known, _)| rank < *known) {
                *best = Some((rank, candidate));
            }
        }
        let best = best_public.or(best_private);
        Ok(best.map_or_else(|| name.to_string(), |(_, candidate)| candidate.clone()))
    }

    /// Whether a method receiver names a type (a static call) rather than
    /// a value.
    fn receiver_names_type(&mut self, receiver: &ast::Expression) -> bool {
        match receiver.kind.as_ref() {
            ast::ExpressionKind::TypeName(_) => true,
            // `Duration.from_nanos`: the checker records the type name itself.
            // That is not a value. A value binding of the same name still wins.
            ast::ExpressionKind::Identifier(identifier) => {
                match self.lookup_value_type(&identifier.name) {
                    Some(_) => false,
                    None => match self.resolve_receiver_type(receiver) {
                        Some(ty) => matches!(
                            ty.kind.as_ref(),
                            ast::TypeKind::Named(named)
                                if named.path.last().is_some_and(|name| name.name == identifier.name)
                        ),
                        None => true,
                    },
                }
            }
            _ => false,
        }
    }

    /// The method overload a call `receiver.method(arguments)` resolves to,
    /// declaring it in the module if needed, or `None` when no candidate
    /// is known.
    pub(crate) fn select_method_overload(
        &mut self,
        receiver: &ast::Expression,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
        callee: CalledMethod,
    ) -> CodegenResult<Option<(String, FunctionValue<'ctx>)>> {
        let (owners, receiver_type) = self.receiver_owner(receiver);
        let of_trait = match callee {
            CalledMethod::Named(of_trait) => of_trait,
            CalledMethod::Checked(_) => None,
        };
        let generic = match (callee, receiver_type) {
            (CalledMethod::Named(of_trait), Some(ty)) => self.generic_methods(&ty, &method.name, of_trait),
            _ => Vec::new(),
        };
        self.select_method_overload_among(&owners, generic, of_trait, receiver, method, arguments)
    }

    /// `select_method_overload` for a receiver whose owner candidates and
    /// methods of generic impls are already known, so callers that resolved them do not resolve the
    /// receiver again.
    pub(crate) fn select_method_overload_among(
        &mut self,
        owners: &[String],
        mut generic: Vec<GenericMethod>,
        of_trait: Option<&str>,
        receiver: &ast::Expression,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
    ) -> CodegenResult<Option<(String, FunctionValue<'ctx>)>> {
        let mut candidates = Vec::new();
        for owner_name in owners {
            candidates.extend(self.plain_method_candidates(owner_name, &method.name, of_trait));
            if let Some(trait_name) = of_trait {
                let trait_key = (owner_name.clone(), method.name.clone(), trait_name.to_string());
                if let Some(links) = self.imported_trait_symbols.get(&trait_key) {
                    for link in links {
                        if !candidates.contains(link) {
                            candidates.push(link.clone());
                        }
                    }
                }
            } else {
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
        }
        // A method that nothing asked for yet is instantiated if the call
        // takes it, not a declared overload that fits less well.
        for method in &generic {
            if !candidates.contains(&method.symbol) {
                candidates.push(method.symbol.clone());
            }
        }
        candidates.push(method.name.clone());

        // Overload resolution: filter candidates by arity (instance methods
        // declare `args + 1` params, static/by-value-receiver methods `args`),
        // then take the lowest `overload_rank`, the first one on a tie.
        // A type receiver must select the static form (params == args); a
        // value receiver the instance form (params == args + 1). Arity alone
        // is ambiguous when a static method happens to take args + 1
        // parameters (e.g. the HttpRequest.new overloads) — that would pick
        // the instance form and emit the type name as a receiver value. An
        // identifier that fails type resolution is a type name (mirrors
        // receiver_owner_candidates); imported/unknown types stay static.
        let receiver_is_type = self.receiver_names_type(receiver);
        let argument_types = self.overload_argument_types(arguments);
        let mut best_public: Option<(OverloadRank, (String, Option<FunctionValue<'ctx>>))> = None;
        let mut best_private: Option<(OverloadRank, (String, Option<FunctionValue<'ctx>>))> = None;
        for name in &candidates {
            // The bare name can be an unrelated function, such as C `send`.
            if (best_public.is_some() || best_private.is_some()) && *name == method.name {
                continue;
            }
            let mut signature = self.signature_for_name(name);
            let function = if let Some(function) = self.module.get_function(name) {
                Some(function)
            } else if let Some(method) = generic.iter().find(|method| method.symbol == *name) {
                let GenericMethod { parameters, return_type, is_variadic, .. } = method;
                signature = Some(Self::declared_signature(parameters, return_type.as_ref(), *is_variadic));
                None
            } else if let Some(sig) = &signature {
                let fn_ty = self.lower_function_type(
                    &sig.params,
                    sig.return_type.as_ref(),
                    sig.is_variadic,
                    None,
                )?;
                let function = self.module.add_function(name, fn_ty, None);
                self.apply_function_linkage(function, &ast::Visibility::Public, &[]);
                Some(function)
            } else {
                continue;
            };
            let CalleeShape {
                declared,
                variadic,
                slice_variadic,
                ..
            } = CalleeShape::new(signature.as_ref(), function);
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
            let ignores_receiver = !receiver_is_type
                && !variadic
                && !arity_matches
                && !slice_variadic
                && declared == arguments.len()
                && *name != method.name;
            if variadic || arity_matches || ignores_receiver {
                let offset = if receiver_is_type || ignores_receiver { 0 } else { 1 };
                let rank = OverloadRank {
                    ignores_receiver,
                    ..self.overload_rank(signature.as_ref(), arguments, &argument_types, offset)
                };
                let best = if self.is_symbol_accessible(name, method.span.file) {
                    &mut best_public
                } else {
                    &mut best_private
                };
                if best.as_ref().is_none_or(|(known, _)| rank < *known) {
                    *best = Some((rank, (name.clone(), function)));
                }
            }
        }
        let best = best_public
            .filter(|(rank, _)| !rank.misfit)
            .or_else(|| best_private.filter(|(rank, _)| !rank.misfit));
        let Some((_, (name, function))) = best else {
            return Ok(None);
        };
        if let Some(function) = function {
            return Ok(Some((name, function)));
        }
        if let Some(index) = generic.iter().position(|method| method.symbol == name) {
            self.instantiate_generic_method(generic.swap_remove(index))?;
        }
        Ok(self.module.get_function(&name).map(|function| (name, function)))
    }

    pub(crate) fn emit_method_call_expression(
        &mut self,
        receiver: &ast::Expression,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
        allow_void: bool,
        span: &Span,
    ) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
        self.emit_method_call_with_values(CalledMethod::Named(None), receiver, method, arguments, allow_void, span, None)
    }

    /// Calls what type checking recorded in `methods` for `method`.
    pub(crate) fn emit_recorded_method_call(
        &mut self,
        methods: &ast::MethodSlot,
        receiver: &ast::Expression,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
        allow_void: bool,
        span: &Span,
    ) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
        self.emit_method_call_with_values(CalledMethod::Checked(methods), receiver, method, arguments, allow_void, span, None)
    }

    /// An array value such as `(flag ? a : b)` lowers to the address of the
    /// moved array. Loads the array itself, so the receiver that takes it
    /// owns its elements.
    pub(crate) fn load_moved_array(
        &mut self,
        value: &mut BasicValueEnum<'ctx>,
        ty: Option<&ast::Type>,
    ) -> CodegenResult<()> {
        let Some(ty) = ty.filter(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Array(_))) else {
            return Ok(());
        };
        if !value.is_pointer_value() {
            return Ok(());
        }
        let array_ty = self.lower_basic_type(ty)?;
        *value = self.load_value(array_ty, value.into_pointer_value(), "array.value")?;
        Ok(())
    }

    /// The receiver a `&self` method takes for the place holding it.
    fn receiver_address(
        &mut self,
        place: super::reference::ResolvedPlace<'ctx>,
        semantic_reference: bool,
        receiver: &ast::Expression,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if semantic_reference {
            let volatile = self.lvalue_is_volatile(receiver);
            self.reference_to_place(place, receiver.span, volatile)
        } else {
            Ok(place.ptr.as_basic_value_enum())
        }
    }

    /// Wraps a pointer-valued receiver as the reference the parameter expects.
    fn receiver_reference(
        &mut self,
        value: BasicValueEnum<'ctx>,
        semantic_reference: bool,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if semantic_reference && value.is_pointer_value() {
            let state = self.initialized_reference_state();
            self.build_reference(value.into_pointer_value(), state)
        } else {
            Ok(value)
        }
    }

    /// Follows one level of the receiver for a method that takes it by less
    /// indirection, loading it when the parameter type is known.
    fn deref_receiver_value(
        &mut self,
        value: BasicValueEnum<'ctx>,
        receiver_ty: Option<&ast::Type>,
        expected: Option<BasicTypeEnum<'ctx>>,
        span: Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let pointer = if receiver_ty.is_some_and(is_reference_type) {
            self.reference_data(value, span)?
        } else if let BasicValueEnum::PointerValue(pointer) = value {
            pointer
        } else {
            return Err(CodegenError::with_span(
                "pointer receiver did not lower to a pointer",
                span,
            ));
        };
        match expected {
            Some(expected) => Ok(self.load_value(expected, pointer, "method.recv.load")?),
            None => Ok(value),
        }
    }

    /// The method that a call means, by the checker's record or by its name.
    pub(crate) fn called_method(
        &mut self,
        receiver: &ast::Expression,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
        callee: CalledMethod,
    ) -> CodegenResult<Option<(String, FunctionValue<'ctx>)>> {
        let recorded = match callee {
            CalledMethod::Checked(methods) => methods.get(&method.name).map(|callee| callee.choice),
            CalledMethod::Named(_) => None,
        };
        match recorded {
            Some(ast::MethodChoice::Declared(chosen)) => self.chosen_method(&chosen).map(Some),
            _ => self.select_method_overload(receiver, method, arguments, callee),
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
    pub(crate) fn emit_method_call_with_values(
        &mut self,
        callee: CalledMethod,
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
            && !Self::owner_name_candidates_from_type(&receiver_ty)
                .iter()
                .any(|owner| {
                    // An array method, local or imported, hides the Slice method
                    // of its name, as in type checking.
                    self.method_overload_signatures
                        .contains_key(&(owner.clone(), method.name.clone()))
                        || self
                            .imported_function_links
                            .contains_key(&format!("{owner}::{}", method.name))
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
                methods: Default::default(),
            };
            view.ty.set(
                Type::Slice {
                    element: Box::new(element.clone()),
                }
                .to_ast(),
            );
            return self
                .emit_method_call_with_values(callee, &view, method, arguments, allow_void, span, None);
        }
        let callee = match callee {
            // The slice operations are built in for the checker.
            CalledMethod::Checked(methods)
                if matches!(method.name.as_str(), "__index_get" | "__slice_get")
                    && methods.get(&method.name).is_none()
                    && self.resolve_receiver_type(receiver).is_some_and(|ty| {
                        matches!(Type::from_ast(&ty).strip_refs(), Type::Slice { .. })
                    }) =>
            {
                CalledMethod::Named(None)
            }
            _ => callee,
        };
        let (call_name, function) = self
            .called_method(receiver, method, arguments, callee)?
            .ok_or_else(|| CodegenError::with_span(format!("unknown method `{}`", method.name), method.span))?;
        let signature = self.signature_for_name(&call_name);
        let shape = CalleeShape::new(signature.as_ref(), Some(function));

        let inferred_param_count = function.get_type().get_param_types().len();
        let inject_receiver = if shape.slice_variadic {
            !self.receiver_names_type(receiver)
        } else {
            signature
                .as_ref()
                .map(|sig| sig.params.len() == arguments.len() + 1)
                .unwrap_or(inferred_param_count == arguments.len() + 1)
        };

        let mut args = Vec::with_capacity(arguments.len() + usize::from(inject_receiver));
        // A spilled receiver temporary, emptied by an explicit `drop()`.
        let mut receiver_temporary = None;
        // The storage and owner state of a receiver that is not a local's own
        // place, such as `items[i]` or `*reference`.
        let mut receiver_place = None;
        // A place that a raw pointer reaches has no owner state to consult.
        let mut raw_receiver = None;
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
            let self_param = signature.as_ref().and_then(|sig| sig.params.first());
            let semantic_reference = self_param.is_some_and(is_reference_type);
            let receiver_ty = self.resolve_receiver_type(receiver);
            let recv_depth = receiver_ty.as_ref().map_or(0, indirection_depth);
            let receiver_is_pointer = recv_depth > 0;

            let expects_ref = self_param.map(is_address_type).unwrap_or_else(|| {
                function
                    .get_type()
                    .get_param_types()
                    .first()
                    .is_some_and(|param| param.is_pointer_type())
            });
            let first_depth =
                self_param.map_or_else(|| usize::from(expects_ref), indirection_depth);
            // Compare pointer/reference depth so `impl S* { f(&self) }`
            // (depth 2) borrows `p` (depth 1) instead of wrapping `p` itself,
            // while `impl S { f(&self) }` (depth 1) still auto-borrows `*p`.
            let borrow_receiver = first_depth > recv_depth;
            let deref_receiver = first_depth < recv_depth;
            let expected_receiver_llvm_ty = match self_param {
                Some(param) if deref_receiver => Some(self.lower_basic_type(param)?),
                _ => None,
            };
            let callee_drops = signature.as_ref().is_none_or(callee_drops_parameters);

            let receiver_arg = if let Some((place, value)) = prepared {
                if borrow_receiver {
                    let recv = self.receiver_address(place, semantic_reference, receiver)?;
                    if semantic_reference && method.name != "drop" {
                        self.sanitize_escaping_reference(recv, receiver.span)?
                    } else {
                        recv
                    }
                } else if deref_receiver {
                    self.deref_receiver_value(
                        value,
                        receiver_ty.as_ref(),
                        expected_receiver_llvm_ty,
                        receiver.span,
                    )?
                } else if expects_ref {
                    self.receiver_reference(value, semantic_reference)?
                } else {
                    if signature.is_some()
                        && callee_drops
                        && receiver_ty
                            .as_ref()
                            .is_some_and(|ty| self.param_type_drops_on_exit(ty).unwrap_or(false))
                    {
                        self.clear_drop_flag_of(receiver)?;
                    }
                    value
                }
            } else if deref_receiver {
                let value = self.emit_expression_value(receiver)?;
                let borrowed_state = match receiver_ty.as_ref().map(|ty| ty.kind.as_ref()) {
                    Some(ast::TypeKind::Reference(reference)) => Some((
                        self.reference_data(value, receiver.span)?,
                        self.reference_state(value, receiver.span)?,
                        (*reference.inner).clone(),
                    )),
                    Some(ast::TypeKind::Pointer(pointer)) => {
                        if let (
                            ast::ExpressionKind::Identifier(ident),
                            BasicValueEnum::PointerValue(data),
                        ) = (receiver.kind.as_ref(), value)
                            && let Some((slot, _)) = self.lookup_storage(&ident.name)
                            && let Some(state) = self.borrowed_binding_states.get(&slot).copied()
                        {
                            Some((data, state, (*pointer.inner).clone()))
                        } else {
                            None
                        }
                    }
                    _ => None,
                };
                let derefed = self.deref_receiver_value(
                    value,
                    receiver_ty.as_ref(),
                    expected_receiver_llvm_ty,
                    receiver.span,
                )?;
                if callee_drops
                    && let Some((data, state, ty)) = borrowed_state
                {
                    self.move_borrowed_place(data, &ty, state, receiver.span)?;
                }
                derefed
            } else if borrow_receiver {
                if let Ok(place) = self.resolve_lvalue_place(receiver) {
                    if place.raw {
                        raw_receiver = Some((place.ptr, place.ty.clone()));
                    } else {
                        receiver_place =
                            place.state.map(|state| (place.ptr, state, place.ty.clone()));
                    }
                    let recv = self.receiver_address(place, semantic_reference, receiver)?;
                    if semantic_reference && method.name != "drop" {
                        self.sanitize_escaping_reference(recv, receiver.span)?
                    } else {
                        recv
                    }
                } else {
                    let mut value = self.emit_expression_value(receiver)?;
                    let function_ctx = self
                        .current_fn
                        .ok_or_else(|| CodegenError::new("no active function for method call"))?;
                    // The temporary owns an array receiver, whether moved
                    // from a place or returned by value, and drops its
                    // elements through its owner state, also for `*self`.
                    self.load_moved_array(&mut value, receiver_ty.as_ref())?;
                    // Any other owning temporary is dropped with its fields at
                    // the end of the scope, so a chain of calls frees each step.
                    let owned = match &receiver_ty {
                        Some(ty) => {
                            !receiver_is_pointer && self.type_needs_drop_glue(ty, &mut Vec::new())?
                        }
                        None => false,
                    };
                    let temp = self.create_entry_alloca(
                        function_ctx,
                        "method.recv.tmp",
                        value.get_type(),
                    )?;
                    self.store_value(temp, value)?;

                    if semantic_reference || owned {
                        let ty = receiver_ty.as_ref().ok_or_else(|| {
                            CodegenError::with_span(
                                crate::diagnostics::messages::reference_state_unavailable(),
                                receiver.span,
                            )
                        })?;
                        let name = format!("method.recv.owner.{}", self.temp_counter);
                        self.temp_counter += 1;
                        let identifier = ast::Identifier {
                            name,
                            span: receiver.span,
                        };
                        self.register_temporary_owner(&identifier, ty, temp)?;
                    }
                    receiver_temporary = Some(temp);
                    if semantic_reference {
                        let state = self
                            .owner_node_for_storage(temp)
                            .unwrap_or_else(|| self.initialized_reference_state());
                        self.build_reference(temp, state)?
                    } else {
                        temp.as_basic_value_enum()
                    }
                }
            } else if method.name == "drop"
                && let Some(ast::TypeKind::Reference(reference)) =
                    receiver_ty.as_ref().map(|ty| ty.kind.as_ref())
            {
                let value = self.emit_expression_value(receiver)?;
                let data = self.reference_data(value, receiver.span)?;
                let state = self.reference_state(value, receiver.span)?;
                receiver_place = Some((data, state, (*reference.inner).clone()));
                self.receiver_reference(value, semantic_reference)?
            } else if expects_ref {
                let value = self.emit_expression_value(receiver)?;
                if let (Some(ast::TypeKind::Pointer(pointer)), BasicValueEnum::PointerValue(data)) =
                    (receiver_ty.as_ref().map(|ty| ty.kind.as_ref()), value)
                {
                    if method.name == "drop"
                        && let ast::ExpressionKind::Identifier(ident) = receiver.kind.as_ref()
                        && let Some((slot, _)) = self.lookup_storage(&ident.name)
                        && let Some(state) = self.borrowed_binding_states.get(&slot).copied()
                    {
                        receiver_place = Some((data, state, (*pointer.inner).clone()));
                    } else {
                        raw_receiver = Some((data, (*pointer.inner).clone()));
                    }
                }
                let recv = self.receiver_reference(value, semantic_reference)?;
                if semantic_reference && method.name != "drop" {
                    self.sanitize_escaping_reference(recv, receiver.span)?
                } else {
                    recv
                }
            } else {
                let receiver_drops = receiver_ty
                    .as_ref()
                    .or(self_param)
                    .is_some_and(|ty| self.param_type_drops_on_exit(ty).unwrap_or(false));
                let is_array = receiver_ty
                    .as_ref()
                    .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Array(_)));
                let is_custom_index = matches!(
                    receiver.kind.as_ref(),
                    ast::ExpressionKind::Index { object, .. }
                        if !self
                            .indexed_type(object)
                            .is_some_and(|ty| Self::has_builtin_place_index(&ty))
                );
                if receiver_drops
                    && callee_drops
                    && !is_custom_index
                    && self.owner_place(receiver)?.is_none()
                    && matches!(
                        receiver.kind.as_ref(),
                        ast::ExpressionKind::FieldAccess { .. }
                            | ast::ExpressionKind::Unary {
                                operator: ast::UnaryOperator::Dereference,
                                ..
                            }
                            | ast::ExpressionKind::Index { .. }
                    )
                    && let Ok(place) = self.resolve_lvalue_place(receiver)
                {
                    let value_type = self.lower_basic_type(&place.ty)?;
                    let mut loaded = self.load_place(receiver, value_type, place.ptr, "recv.move")?;
                    if is_array {
                        self.load_moved_array(&mut loaded, receiver_ty.as_ref())?;
                    }
                    let value = match self_param {
                        Some(target) if !is_array => {
                            self.cast_expr_to_ast_type(loaded, Some(receiver), target, &receiver.span)?
                        }
                        _ => loaded,
                    };
                    if let Some(state) = place.state.filter(|_| !place.raw) {
                        self.move_borrowed_place(place.ptr, &place.ty, state, receiver.span)?;
                    } else {
                        self.clear_drop_flag_of(receiver)?;
                    }
                    value
                } else {
                    // An array receiver passes by value, not as a decayed pointer.
                    let value = if is_array {
                        let mut value = self.emit_expression_value(receiver)?;
                        self.load_moved_array(&mut value, receiver_ty.as_ref())?;
                        value
                    } else {
                        self.emit_value_with_target(receiver, self_param)?
                    };
                    // By-value receiver of a Drop type: the callee's parameter
                    // destructor runs on function exit, so ownership transfers
                    // to the callee. Clear the caller's drop flag, otherwise
                    // both the callee's copy and the original free the same
                    // resources (double free).
                    if receiver_drops && callee_drops {
                        self.clear_drop_flag_of(receiver)?;
                    }
                    value
                }
            };

            let first = signature
                .as_ref()
                .and_then(|sig| Some((sig.params.first()?, sig)));
            let receiver_arg = match first {
                Some((parameter, sig)) => {
                    self.convert_argument(receiver_arg, receiver, parameter, Some((sig, 0)))?
                }
                None => receiver_arg,
            };
            args.push(if shape.internal {
                self.internal_argument(receiver_arg)?
            } else {
                Operand::Value(receiver_arg)
            });
        }

        let offset = usize::from(inject_receiver);
        let fixed_count = if shape.slice_variadic {
            shape.declared.saturating_sub(offset + 1)
        } else {
            arguments.len()
        };
        for (index, argument) in arguments.iter().take(fixed_count).enumerate() {
            args.push(self.lower_argument(argument, index + offset, &shape, true)?);
        }
        if let Some(signature) = signature.as_ref().filter(|_| shape.slice_variadic) {
            let slice_val = self.emit_variadic_slice_pack(
                &signature.params[fixed_count + offset],
                &arguments[fixed_count..],
                method.span,
            )?;
            args.push(Operand::Value(slice_val));
        }

        let name = format!("call.{call_name}");
        let (_, value) = self.build_resolved_call(function, &shape, args, &name)?;
        // After an explicit drop() the scope exit must not drop the value again.
        if method.name == "drop" {
            if let Some((data, state, ty)) = &receiver_place {
                self.finish_borrowed_drop(*data, ty, *state, receiver.span)?;
            } else if let Some((data, ty)) = &raw_receiver {
                self.emit_field_drop_glue(ty, *data)?;
            } else {
                let owner = match receiver_temporary {
                    Some(temp) => self
                        .owner_states
                        .get(&temp)
                        .map(|owner| (owner.clone(), 0)),
                    None => self.owner_place(receiver)?,
                };
                if let Some((owner, node)) = owner {
                    self.drop_remaining_fields(&owner, node)?;
                }
                self.clear_drop_flag_of(receiver)?;
            }
        }

        call_result(value, allow_void, "method", span)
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
                    built(
                        self.builder.build_float_ext(
                            float_value,
                            self.context.f64_type(),
                            "vararg.fpext",
                        ),
                        "failed variadic float promotion",
                        *span,
                    )
                } else {
                    Ok(value)
                }
            }
            BasicValueEnum::IntValue(int_value) => {
                let signed = match source_type.kind.as_ref() {
                    ast::TypeKind::Primitive(ast::PrimitiveType::I8 | ast::PrimitiveType::I16) => {
                        true
                    }
                    ast::TypeKind::Primitive(
                        ast::PrimitiveType::Bool | ast::PrimitiveType::U8 | ast::PrimitiveType::U16,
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
                    built(promoted, "failed variadic integer promotion", *span)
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
    /// The element type is encoded in the name suffix (`_i8` to `_f64`), since Silver emits opaque LLVM pointers and the pointee type is not
    /// recoverable from the pointer value. The ordering argument must be an
    /// integer literal: LLVM requires a constant ordering in the instruction.
    fn try_emit_atomic_intrinsic(
        &mut self,
        name: &str,
        arguments: &[ast::Expression],
        allow_void: bool,
        span: &Span,
    ) -> CodegenResult<Option<Option<BasicValueEnum<'ctx>>>> {
        use ast::PrimitiveType as P;
        let Some((op, element)) = crate::intrinsics::atomic_intrinsic(name) else {
            return Ok(None);
        };
        let element_ty = element.clone().map(|primitive| ast::Type {
            kind: Box::new(ast::TypeKind::Primitive(primitive)),
            span: *span,
        });

        // Arity and types are checked by typeck. A value operand converts to
        // the type that the suffix names, as an ordinary argument would.
        let operands = match op {
            "store" | "exchange" | "fetch_add" | "fetch_sub" | "fetch_min" | "fetch_max" => 1..2,
            "cmpxchg" => 1..3,
            _ => 0..0,
        };
        let mut values: Vec<BasicValueEnum<'ctx>> = Vec::with_capacity(arguments.len());
        for (index, argument) in arguments.iter().enumerate() {
            values.push(match &element_ty {
                Some(ty) if operands.contains(&index) => self.emit_expression_value_for_expected(argument, ty)?,
                // An ordering must be a constant, so a named one folds here. A
                // load of it would reference a global of another module.
                _ if let ast::ExpressionKind::Identifier(constant) = argument.kind.as_ref()
                    && let Some(order) = self.global_const_values.get(&constant.name) =>
                {
                    self.context.i32_type().const_int(*order as u64, false).as_basic_value_enum()
                }
                _ => self.emit_expression_value(argument)?,
            });
        }

        if op != "fence"
            && arguments
                .first()
                .and_then(|arg| self.resolve_argument_type(arg))
                .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)))
        {
            values[0] = self
                .reference_data(values[0], arguments[0].span)?
                .as_basic_value_enum();
        }

        // `order` (and the two cmpxchg orders) must be compile-time constants.
        // Accept an integer literal or a reference to an immutable global
        // constant that holds a single integer literal (e.g. `seq_cst`).
        let order_of = |idx: usize| -> CodegenResult<AtomicOrdering> {
            let Some(value) = values[idx].into_int_value().get_zero_extended_constant() else {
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

        match op {
            "load" => {
                let addr = values[0].into_pointer_value();
                let ordering = order_of(1)?;
                let loaded = self.lower_basic_type(&element_ty.expect("load names its element"))?;
                let value = self.builder.build_load(loaded, addr, "atomic.load")?;
                value
                    .as_instruction_value()
                    .expect("load produces an instruction")
                    .set_atomic_ordering(ordering)?;
                Ok(Some(Some(value)))
            }
            "store" => {
                if !allow_void {
                    return void_err();
                }
                let addr = values[0].into_pointer_value();
                let ordering = order_of(2)?;
                self.builder
                    .build_store(addr, values[1])?
                    .set_atomic_ordering(ordering)?;
                Ok(Some(None))
            }
            "exchange" | "fetch_add" | "fetch_sub" | "fetch_min" | "fetch_max" => {
                let addr = values[0].into_pointer_value();
                let ordering = order_of(2)?;
                let is_float = matches!(element, Some(P::F32 | P::F64));
                let is_unsigned = matches!(element, Some(P::U32 | P::U64));
                let rmw = match op {
                    "exchange" => AtomicRMWBinOp::Xchg,
                    "fetch_add" if is_float => AtomicRMWBinOp::FAdd,
                    "fetch_add" => AtomicRMWBinOp::Add,
                    "fetch_sub" => AtomicRMWBinOp::Sub,
                    // Unlike `fmin` and `fmax`, these propagate NaN and order
                    // the zeros, so no result depends on the update order.
                    "fetch_min" if is_float => AtomicRMWBinOp::FMinimum,
                    "fetch_min" if is_unsigned => AtomicRMWBinOp::UMin,
                    "fetch_min" => AtomicRMWBinOp::Min,
                    "fetch_max" if is_float => AtomicRMWBinOp::FMaximum,
                    "fetch_max" if is_unsigned => AtomicRMWBinOp::UMax,
                    "fetch_max" => AtomicRMWBinOp::Max,
                    _ => unreachable!(),
                };
                let result = match values[1] {
                    // inkwell only builds integer `atomicrmw` instructions.
                    // SAFETY: the builder is positioned, and `addr` and `value`
                    // are live values of its function.
                    BasicValueEnum::FloatValue(value) => unsafe {
                        BasicValueEnum::new(llvm_sys::core::LLVMBuildAtomicRMW(
                            self.builder.as_mut_ptr(),
                            rmw.into(),
                            addr.as_value_ref(),
                            value.as_value_ref(),
                            ordering.into(),
                            0,
                        ))
                    },
                    value => {
                        self.builder.build_atomicrmw(rmw, addr, value.into_int_value(), ordering)?.as_basic_value_enum()
                    }
                };
                Ok(Some(Some(result)))
            }
            "cmpxchg" => {
                let addr = values[0].into_pointer_value();
                let expected = values[1].into_int_value();
                let desired = values[2].into_int_value();
                let success = order_of(3)?;
                let failure = order_of(4)?;
                let pair = self
                    .builder
                    .build_cmpxchg(addr, expected, desired, success, failure)?;
                // cmpxchg yields `{T old, i1 success}` on this LLVM; the flag
                // is a real extractvalue (operand access would return the address).
                let flag = self.extract_field(pair, 1, "cmpxchg.ok")?;
                Ok(Some(Some(flag)))
            }
            "fence" => {
                if !allow_void {
                    return void_err();
                }
                let ordering = order_of(0)?;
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
                self.builder.build_fence(ordering, false, "")?;
                Ok(Some(None))
            }
            _ => unreachable!("atomic op table covers load/store/exchange/fetch/cmpxchg/fence"),
        }
    }
}
