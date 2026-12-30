use inkwell::AddressSpace;
use inkwell::types::StructType;
use inkwell::values::{
    BasicMetadataValueEnum, BasicValue, BasicValueEnum, FunctionValue, IntValue, PointerValue,
};

use super::LlvmIrGenerator;
use super::aggregate::Operand;
use super::function_abi::PassMode;
use crate::codegen::{CodegenError, CodegenResult};
use crate::lexer::Span;
use crate::parser::ast;
use crate::types::Type;

pub(crate) struct ResolvedPlace<'ctx> {
    pub(crate) ptr: PointerValue<'ctx>,
    pub(crate) ty: ast::Type,
    pub(crate) state: Option<PointerValue<'ctx>>,
    pub(crate) raw: bool,
}

// Real owner nodes are aligned allocations. This capability denotes an already
// initialized value whose storage is managed outside a local owner tree.
const INITIALIZED_CAPABILITY: u64 = 1;

impl<'ctx> LlvmIrGenerator<'ctx> {
    pub(crate) fn require_initialized_c_reference(
        &mut self,
        value: BasicValueEnum<'ctx>,
        span: Span,
    ) -> CodegenResult<()> {
        let node = self.reference_state(value, span)?;
        if node == self.initialized_reference_state() {
            return Ok(());
        }
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("C reference outside function"))?;
        let tracked = self
            .context
            .append_basic_block(function, "c.reference.tracked");
        let initialized = self
            .context
            .append_basic_block(function, "c.reference.initialized");
        let invalid = self
            .context
            .append_basic_block(function, "c.reference.uninitialized");
        let foreign = self.builder.build_int_compare(
            inkwell::IntPredicate::EQ,
            node,
            self.initialized_reference_state(),
            "c.reference.foreign",
        )?;
        self.builder
            .build_conditional_branch(foreign, initialized, tracked)?;
        self.builder.position_at_end(tracked);
        let state =
            self.builder
                .build_struct_gep(self.owner_node_type(), node, 3, "c.reference.state")?;
        let state = self
            .builder
            .build_load(self.context.i8_type(), state, "c.reference.state.value")?
            .into_int_value();
        let full = self.builder.build_int_compare(
            inkwell::IntPredicate::EQ,
            state,
            self.context
                .i8_type()
                .const_int(super::owner_state::INIT, false),
            "c.reference.full",
        )?;
        self.builder
            .build_conditional_branch(full, initialized, invalid)?;
        self.builder.position_at_end(invalid);
        let trap = self.module.get_function("llvm.trap").unwrap_or_else(|| {
            self.module.add_function(
                "llvm.trap",
                self.context.void_type().fn_type(&[], false),
                None,
            )
        });
        self.builder.build_call(trap, &[], "")?;
        self.builder.build_unreachable()?;
        self.builder.position_at_end(initialized);
        Ok(())
    }

    pub(crate) fn has_builtin_place_index(ty: &ast::Type) -> bool {
        match ty.kind.as_ref() {
            ast::TypeKind::Pointer(_) | ast::TypeKind::Array(_) | ast::TypeKind::Tuple(_) => true,
            ast::TypeKind::Reference(reference) => Self::has_builtin_place_index(&reference.inner),
            _ => false,
        }
    }

    pub(crate) fn load_reference_value(
        &mut self,
        mut value: BasicValueEnum<'ctx>,
        mut ty: ast::Type,
        span: Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        while let ast::TypeKind::Reference(reference) = ty.kind.as_ref() {
            let data = self.reference_data(value, span)?;
            let llvm_type = self.lower_basic_type(&reference.inner)?;
            value = self.load_value(llvm_type, data, "reference.value")?;
            ty = (*reference.inner).clone();
        }
        Ok(value)
    }

    pub(crate) fn dereference_reference_place(
        &mut self,
        mut place: ResolvedPlace<'ctx>,
        span: Span,
    ) -> CodegenResult<ResolvedPlace<'ctx>> {
        while let ast::TypeKind::Reference(reference) = place.ty.kind.as_ref() {
            let value = self.load_value(self.reference_type(), place.ptr, "reference.place")?;
            place = ResolvedPlace {
                ptr: self.reference_data(value, span)?,
                state: Some(self.reference_state(value, span)?),
                ty: (*reference.inner).clone(),
                raw: false,
            };
        }
        Ok(place)
    }

    pub(crate) fn imported_reference_function_value(
        &mut self,
        function: FunctionValue<'ctx>,
        source_name: &str,
        signature: &super::FunctionSig,
    ) -> CodegenResult<FunctionValue<'ctx>> {
        if !matches!(signature.linkage, Some(ast::ExternLinkage::C))
            || !Self::function_has_reference_abi(&signature.params, signature.return_type.as_ref())
        {
            return Ok(function);
        }
        let name = format!("__silver_c_reference_adapter.{source_name}");
        if let Some(adapter) = self.module.get_function(&name) {
            return Ok(adapter);
        }
        let ty = self.lower_function_type(
            &signature.params,
            signature.return_type.as_ref(),
            false,
            None,
        )?;
        let adapter = self
            .module
            .add_function(&name, ty, Some(inkwell::module::Linkage::Internal));
        let saved_block = self.builder.get_insert_block();
        let saved_function = self.current_fn.replace(adapter);
        let block = self.context.append_basic_block(adapter, "entry");
        self.builder.position_at_end(block);
        let result = (|| {
            let param_types = signature
                .params
                .iter()
                .map(|ty| self.lower_basic_type(ty))
                .collect::<CodegenResult<Vec<_>>>()?;
            let result_type = self.lower_result_type(signature.return_type.as_ref())?;
            let returns_in_memory =
                result_type.is_some_and(|ty| PassMode::of(ty).returns_in_memory());
            let params = self.internal_params(adapter, &param_types, returns_in_memory)?;
            let mut arguments = Vec::with_capacity(signature.params.len());
            let slots = self.argument_slots(
                signature.linkage.as_ref(),
                &signature.params,
                signature.return_type.as_ref(),
            )?;
            for ((param, parameter), slot) in params.into_iter().zip(&signature.params).zip(slots) {
                let value = self.operand_value(param, "arg")?;
                arguments.push(BasicMetadataValueEnum::from(self.coerce_value_to_abi(
                    value,
                    parameter,
                    &ast::ExternLinkage::C,
                    slot,
                )?));
            }
            let (_, value) = self.build_foreign_call(function, Some(signature), arguments, "")?;
            if let (Some(value), Some(result_type)) = (value, result_type) {
                let value = self.internal_return_value(result_type, Operand::Value(value))?;
                self.builder
                    .build_return(value.as_ref().map(|value| value as &dyn BasicValue))?;
            } else {
                self.builder.build_return(None)?;
            }
            Ok(adapter)
        })();
        self.current_fn = saved_function;
        if let Some(block) = saved_block {
            self.builder.position_at_end(block);
        } else {
            self.builder.clear_insertion_position();
        }
        result
    }

    pub(crate) fn reference_to_place(
        &mut self,
        place: ResolvedPlace<'ctx>,
        span: Span,
        volatile: bool,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if matches!(place.ty.kind.as_ref(), ast::TypeKind::Reference(_)) {
            if volatile {
                return self.emit_volatile_load(
                    self.reference_type().into(),
                    place.ptr,
                    "reborrow",
                );
            }
            return self
                .load_value(self.reference_type(), place.ptr, "reborrow")
                .map_err(|e| CodegenError::with_span(e.to_string(), span));
        }
        let state = match place.state {
            Some(state) => state,
            // A raw-pointee borrow requires an initialized object. Raw writes
            // remain separate and never acquire this capability implicitly.
            None if place.raw => self.initialized_reference_state(),
            None if !self.type_needs_drop_glue(&place.ty, &mut Vec::new())? => {
                self.initialized_reference_state()
            }
            None => {
                return Err(CodegenError::with_span(
                    crate::diagnostics::messages::reference_state_unavailable(),
                    span,
                ));
            }
        };
        self.build_reference(place.ptr, state)
    }

    /// Borrows the place that holds reference `value`, where a generic's `&T`
    /// with a reference `T` is the `target`. `&r` of a reference `r` has the
    /// type of `r`, so it lends that place too. None for any other value.
    pub(crate) fn borrow_reference_slot(
        &mut self,
        value: &ast::Expression,
        target: &ast::Type,
    ) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
        let ast::TypeKind::Reference(target) = target.kind.as_ref() else {
            return Ok(None);
        };
        if !matches!(target.inner.kind.as_ref(), ast::TypeKind::Reference(_)) {
            return Ok(None);
        }
        let Some(ty) = self.resolve_argument_type(value) else {
            return Ok(None);
        };
        if reference_depth(&ty) != reference_depth(&target.inner) {
            return Ok(None);
        }
        let place = match value.kind.as_ref() {
            ast::ExpressionKind::Reference { expression, .. } => expression,
            _ => value,
        };
        let slot = match place.kind.as_ref() {
            ast::ExpressionKind::Identifier(_)
            | ast::ExpressionKind::FieldAccess { .. }
            | ast::ExpressionKind::Index { .. }
            | ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, .. } => {
                self.resolve_lvalue_place(place)?
            }
            _ => self.spill_owned_temporary(place, ty)?,
        };
        self.build_reference(slot.ptr, self.initialized_reference_state()).map(Some)
    }

    /// Whether an argument of type `source` lends what it converts to: an array
    /// or a `str` as a slice, or a literal in the type of the parameter. A `Vec`
    /// or a `String` starts with the fields of a slice, so it lends itself.
    fn lends_converted_value(source: &ast::Type, target: &ast::Type) -> bool {
        let target = Type::from_ast(target);
        match Type::from_ast(source) {
            // As a `&T`, an array of `T` lends its first element.
            Type::Array { element, .. } => {
                *element != target && matches!(target, Type::Slice { .. } | Type::Pointer { .. })
            }
            source @ Type::Primitive(_) => source != target,
            Type::Reference { inner, .. } | Type::Pointer { inner, .. } => {
                matches!(target, Type::Slice { .. })
                    && match inner.as_ref() {
                        Type::Array { element, .. } => element.as_ref() != &target,
                        Type::Primitive(ast::PrimitiveType::Str) => true,
                        _ => false,
                    }
            }
            _ => false,
        }
    }

    /// Whether a user-defined cast makes the value that `argument` lends.
    fn lends_cast(&mut self, argument: &ast::Expression, source: &ast::Type, target: &ast::Type) -> bool {
        !matches!(source.kind.as_ref(), ast::TypeKind::Reference(_) | ast::TypeKind::Pointer(_))
            && self.is_cast_to_parameter(argument, target)
    }

    pub(crate) fn emit_reference_argument(
        &mut self,
        argument: &ast::Expression,
        parameter: Option<&ast::Type>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if let Some(value) = parameter.map(|ty| self.borrow_reference_slot(argument, ty)).transpose()?.flatten() {
            return Ok(value);
        }
        let ty = self.resolve_argument_type(argument).ok_or_else(|| {
            CodegenError::with_span(
                crate::diagnostics::messages::reference_state_unavailable(),
                argument.span,
            )
        })?;
        if let Some(ast::TypeKind::Reference(target)) = parameter.map(|ty| ty.kind.as_ref())
            && (Self::lends_converted_value(&ty, &target.inner) || self.lends_cast(argument, &ty, &target.inner))
        {
            let value = self.emit_value_with_target(argument, Some(&target.inner))?;
            let value = self.convert_argument(value, argument, &target.inner, None)?;
            let (ptr, state) = self.spill_owned_value(value, &target.inner, argument.span)?;
            let place = ResolvedPlace { ptr, ty: (*target.inner).clone(), state, raw: false };
            return self.reference_to_place(place, argument.span, false);
        }
        if matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)) {
            return self.emit_expression_value(argument);
        }
        if matches!(ty.kind.as_ref(), ast::TypeKind::Pointer(_)) {
            let data = self.emit_expression_value(argument)?.into_pointer_value();
            return self.build_reference(data, self.initialized_reference_state());
        }
        let place = match self.resolve_lvalue_place(argument) {
            Ok(place) => place,
            Err(_) => self.spill_owned_temporary(argument, ty)?,
        };
        let volatile = self.lvalue_is_volatile(argument);
        self.reference_to_place(place, argument.span, volatile)
    }

    /// Evaluates `expression` into an owned temporary that drops when the
    /// enclosing block exits, so a borrow of a call result stays valid for
    /// the rest of the statement.
    pub(crate) fn spill_owned_temporary(
        &mut self,
        expression: &ast::Expression,
        ty: ast::Type,
    ) -> CodegenResult<ResolvedPlace<'ctx>> {
        let value = self.emit_expression_value(expression)?;
        let (temp, state) = self.spill_owned_value(value, &ty, expression.span)?;
        Ok(ResolvedPlace {
            ptr: temp,
            ty,
            state,
            raw: false,
        })
    }

    /// Stores `value` into an entry alloca and registers block-exit cleanup,
    /// returning `(slot, root_owner_node)` when `ty` needs drop glue.
    pub(crate) fn spill_owned_value(
        &mut self,
        value: BasicValueEnum<'ctx>,
        ty: &ast::Type,
        span: Span,
    ) -> CodegenResult<(PointerValue<'ctx>, Option<PointerValue<'ctx>>)> {
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("reference argument outside a function"))?;
        let temp = self.create_entry_alloca(function, "argument.owner", value.get_type())?;
        self.store_value(temp, value)?;
        let name = format!("argument.owner.{}", self.temp_counter);
        self.temp_counter += 1;
        self.register_temporary_owner(&ast::Identifier { name, span }, ty, temp)?;
        Ok((temp, self.owner_node_for_storage(temp)))
    }

    pub(crate) fn reference_state(
        &self,
        value: BasicValueEnum<'ctx>,
        span: Span,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let BasicValueEnum::StructValue(reference) = value else {
            return Err(CodegenError::with_span(
                crate::diagnostics::messages::reference_carrier_expected(),
                span,
            ));
        };
        let state = self.extract_field(reference, 1, "reference.node")?;
        match state {
            BasicValueEnum::PointerValue(state) => Ok(state),
            _ => Err(CodegenError::with_span(
                crate::diagnostics::messages::reference_carrier_expected(),
                span,
            )),
        }
    }

    pub(crate) fn reference_range_node(
        &self,
        state: PointerValue<'ctx>,
        index: IntValue<'ctx>,
    ) -> CodegenResult<PointerValue<'ctx>> {
        if state == self.initialized_reference_state() {
            return Ok(state);
        }
        let external = self.builder.build_int_compare(
            inkwell::IntPredicate::EQ,
            state,
            self.initialized_reference_state(),
            "reference.range.external",
        )?;
        // Initialized external ranges have no node array. Do not attach
        // inbounds to the unused arithmetic on their capability token.
        let node = unsafe {
            self.builder.build_gep(
                self.owner_node_type(),
                state,
                &[index],
                "reference.range.node",
            )
        }?;
        self.builder
            .build_select(external, state, node, "reference.range.state")
            .map(|v| v.into_pointer_value())
            .map_err(|e| CodegenError::new(e.to_string()))
    }

    pub(crate) fn reference_type(&self) -> StructType<'ctx> {
        let pointer = self.context.ptr_type(AddressSpace::default());
        self.context
            .struct_type(&[pointer.into(), pointer.into()], false)
    }

    pub(crate) fn initialized_reference_state(&self) -> PointerValue<'ctx> {
        self.context
            .i64_type()
            .const_int(INITIALIZED_CAPABILITY, false)
            .const_to_pointer(self.context.ptr_type(AddressSpace::default()))
    }

    pub(crate) fn build_reference(
        &self,
        data: PointerValue<'ctx>,
        state: PointerValue<'ctx>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let value = self.builder.build_insert_value(
            self.reference_type().get_undef(),
            data,
            0,
            "reference.data",
        )?;
        self.builder
            .build_insert_value(value, state, 1, "reference.state")
            .map(|v| v.as_basic_value_enum())
            .map_err(|e| CodegenError::new(e.to_string()))
    }

    pub(crate) fn reference_data(
        &self,
        value: BasicValueEnum<'ctx>,
        span: Span,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let BasicValueEnum::StructValue(reference) = value else {
            return Err(CodegenError::with_span(
                crate::diagnostics::messages::reference_carrier_expected(),
                span,
            ));
        };
        let data = self.extract_field(reference, 0, "reference.address")?;
        match data {
            BasicValueEnum::PointerValue(data) => Ok(data),
            _ => Err(CodegenError::with_span(
                crate::diagnostics::messages::reference_carrier_expected(),
                span,
            )),
        }
    }
}

/// How many references `ty` is made of: 2 for a `&T` whose `T` is a `&U`.
fn reference_depth(ty: &ast::Type) -> usize {
    match ty.kind.as_ref() {
        ast::TypeKind::Reference(reference) => 1 + reference_depth(&reference.inner),
        _ => 0,
    }
}
