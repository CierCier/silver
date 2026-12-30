use rustc_hash::FxHashMap as HashMap;

use inkwell::AddressSpace;
use inkwell::IntPredicate;
use inkwell::basic_block::BasicBlock;
use inkwell::module::Linkage;
use inkwell::types::StringRadix;
use inkwell::types::{BasicMetadataTypeEnum, BasicType, BasicTypeEnum};
use inkwell::values::{
    BasicMetadataValueEnum, BasicValue, BasicValueEnum, FloatValue, FunctionValue, IntValue,
    PointerValue,
};

use crate::codegen::llvm_ir::{CalledMethod, LlvmIrGenerator};
use crate::codegen::llvm_ir::entry::synthetic;
use crate::codegen::{CodegenError, CodegenResult};
use crate::const_fold::{ConstEnv, ConstIntShape, ConstOperand, fold_const_int};
use crate::diagnostics::messages as msg;
use crate::lexer::Span;
use crate::parser::ast;
use crate::types::Type;

impl<'ctx> LlvmIrGenerator<'ctx> {
    /// Evaluates a match scrutinee once. When an arm moves payloads out of a
    /// place, the value is loaded from that place, which is also returned
    /// (address, type and owner state) so the arm releases the slots it read
    /// instead of evaluating the place, and any index call in it, again.
    /// Non-place owning scrutinees are spilled into a temporary whose root
    /// owner node is returned so non-moving paths still drop them cleanly.
    #[allow(clippy::type_complexity)]
    pub(crate) fn emit_match_scrutinee(
        &mut self,
        expression: &ast::Expression,
        arms: &[ast::MatchArm],
    ) -> CodegenResult<(
        BasicValueEnum<'ctx>,
        Option<(PointerValue<'ctx>, ast::Type, Option<PointerValue<'ctx>>)>,
        Option<PointerValue<'ctx>>,
    )> {
        let moves = arms.iter().any(|arm| {
            matches!(&arm.pattern.kind, ast::PatternKind::Enum { data: Some(data), .. }
                if Self::match_payload_bindings(data, 0).1)
        });
        // A field of a call result is read through a spilled, owned
        // temporary, exactly as a plain read would: resolving its place
        // evaluates the call once, and keeping that place lets the arm
        // release the field so the temporary does not drop it again.
        // A `Slice<u8>` / `String` scrutinee compared against string patterns
        // is read in place by each arm's `__eq(&self, str)` call.
        let str_eq = arms.iter().any(|arm| {
            matches!(
                &arm.pattern.kind,
                ast::PatternKind::Literal(ast::Literal::String(_))
            )
        }) && self.resolve_argument_type(expression).is_some_and(|ty| {
            matches!(
                ty.kind.as_ref(),
                ast::TypeKind::Slice(_) | ast::TypeKind::Named(_)
            )
        });
        let needs_place = moves || str_eq;
        let rvalue_field = needs_place && Self::is_rvalue_field_place(expression);
        let place = if rvalue_field {
            Some(self.resolve_lvalue_place(expression)?)
        } else if needs_place && Self::is_named_place(expression) {
            self.resolve_lvalue_place(expression).ok()
        } else {
            None
        };
        if let Some(place) = place {
            let llvm_ty = self.lower_basic_type(&place.ty)?;
            let value = self.load_place(expression, llvm_ty, place.ptr, "match.scrutinee")?;
            return Ok((value, Some((place.ptr, place.ty, place.state)), None));
        }
        let value = self.emit_expression_value(expression)?;
        let scrutinee_ty = self.require_expr_type(expression)?;
        // A dereference reads storage its referent still owns.
        let dereference = matches!(
            expression.kind.as_ref(),
            ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::Dereference,
                ..
            }
        );
        if str_eq {
            let owned =
                !dereference && self.type_needs_drop_glue(&scrutinee_ty, &mut Vec::new())?;
            let (ptr, state) = if owned {
                self.spill_owned_value(value, &scrutinee_ty, expression.span)?
            } else {
                let function = self.insertion_function()?;
                let ptr =
                    self.create_entry_alloca(function, "match.scrut.str", value.get_type())?;
                self.store_value(ptr, value)?;
                (ptr, None)
            };
            return Ok((value, Some((ptr, scrutinee_ty, state)), None));
        }
        let temp_state = if !dereference
            && !Self::is_named_place(expression)
            && !Self::is_rvalue_field_place(expression)
            && self.type_needs_drop_glue(&scrutinee_ty, &mut Vec::new())?
        {
            self.spill_owned_value(value, &scrutinee_ty, expression.span)?
                .1
        } else {
            None
        };
        Ok((value, None, temp_state))
    }

    /// Tests `scrutinee == "text"` through the scrutinee type's
    /// `__eq(&self, str)`, reading the place `emit_match_scrutinee` kept so
    /// the scrutinee expression is evaluated once for all arms.
    pub(crate) fn emit_match_str_eq(
        &mut self,
        expression: &ast::Expression,
        comparison: &ast::MethodSlot,
        scrutinee: BasicValueEnum<'ctx>,
        scrutinee_addr: &Option<(PointerValue<'ctx>, ast::Type, Option<PointerValue<'ctx>>)>,
        text: &str,
        span: Span,
    ) -> CodegenResult<IntValue<'ctx>> {
        let Some((ptr, ty, state)) = scrutinee_addr else {
            return Err(CodegenError::with_span(
                "string pattern has no scrutinee place",
                span,
            ));
        };
        let place = super::reference::ResolvedPlace {
            ptr: *ptr,
            ty: ty.clone(),
            state: *state,
            raw: state.is_none(),
        };
        let literal = synthetic(
            ast::ExpressionKind::Literal(ast::Literal::String(text.to_string())),
            span,
        );
        let method = ast::Identifier {
            name: "__eq".to_string(),
            span,
        };
        match self.emit_method_call_with_values(
            CalledMethod::Checked(comparison),
            expression,
            &method,
            std::slice::from_ref(&literal),
            false,
            &span,
            Some((place, scrutinee)),
        )? {
            Some(BasicValueEnum::IntValue(cond)) => Ok(cond),
            _ => Err(CodegenError::with_span(
                "string pattern `__eq` must return bool",
                span,
            )),
        }
    }

    pub(crate) fn release_match_scrutinee_ownership(
        &mut self,
        expression: &ast::Expression,
        arm_moves_payloads: bool,
        scrutinee_addr: &Option<(PointerValue<'ctx>, ast::Type, Option<PointerValue<'ctx>>)>,
        scrutinee_temp: Option<PointerValue<'ctx>>,
    ) -> CodegenResult<()> {
        if !arm_moves_payloads {
            return Ok(());
        }
        if let Some((ptr, ty, state)) = scrutinee_addr {
            if self.owner_place(expression)?.is_some() {
                if let ast::ExpressionKind::Identifier(ident) = expression.kind.as_ref() {
                    self.clear_binding_flags(&ident.name)?;
                } else if let Some((root_name, path)) = self.lvalue_root_and_path(expression) {
                    self.clear_field_flags_for_path(&root_name, &path)?;
                }
            } else if let Some(state) = state {
                // A borrowed, `*self`, or computed-index place releases its owner node.
                self.move_borrowed_place(*ptr, ty, *state, expression.span)?;
            } else if let ast::ExpressionKind::Identifier(ident) = expression.kind.as_ref() {
                self.clear_binding_flags(&ident.name)?;
            } else if let Some((root_name, path)) = self.lvalue_root_and_path(expression) {
                // A field enum's owner must not drop the payloads the arm now owns.
                self.clear_field_flags_for_path(&root_name, &path)?;
            }
        } else if let Some(temp_state) = scrutinee_temp {
            self.emit_owner_transition(temp_state, false)?;
        }
        Ok(())
    }

    fn constant_tuple_index(index: &ast::Expression) -> CodegenResult<i128> {
        match index.kind.as_ref() {
            ast::ExpressionKind::Literal(ast::Literal::Integer(n)) => Ok(*n),
            _ => Err(CodegenError::with_span(
                "tuple index must be a constant integer literal",
                index.span,
            )),
        }
    }

    /// A field path whose root is a call result, such as
    /// `make_holder().twin`.
    fn is_rvalue_field_place(expression: &ast::Expression) -> bool {
        match expression.kind.as_ref() {
            ast::ExpressionKind::FieldAccess { object, .. } => match object.kind.as_ref() {
                ast::ExpressionKind::Call { .. } | ast::ExpressionKind::MethodCall { .. } => true,
                _ => Self::is_rvalue_field_place(object),
            },
            _ => false,
        }
    }

    /// A place rooted at a named variable, so resolving its address
    /// evaluates nothing but its index operands.
    fn is_named_place(expression: &ast::Expression) -> bool {
        match expression.kind.as_ref() {
            ast::ExpressionKind::Identifier(_) => true,
            ast::ExpressionKind::FieldAccess { object, .. }
            | ast::ExpressionKind::Index { object, .. } => Self::is_named_place(object),
            ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::Dereference,
                operand,
            } => Self::is_named_place(operand),
            _ => false,
        }
    }

    /// The bindings of an enum arm's payload pattern, one per payload as
    /// `(name, is_move)`, and whether any is `move`. A `move` element releases
    /// the whole scrutinee's drop state, so then the arm owns every other
    /// payload too: an unnamed one gets a hidden binding that drops it. The
    /// hidden name has a space, so no source identifier can refer to it.
    pub(crate) fn match_payload_bindings(
        data_pattern: &ast::Pattern,
        payload_count: usize,
    ) -> (Vec<Option<(ast::Identifier, bool)>>, bool) {
        let element = |pattern: &ast::Pattern| match &pattern.kind {
            ast::PatternKind::Identifier(binding) => Some((binding.clone(), false)),
            ast::PatternKind::Move(binding) => Some((binding.clone(), true)),
            _ => None,
        };
        let mut bindings: Vec<Option<(ast::Identifier, bool)>> = match &data_pattern.kind {
            ast::PatternKind::Identifier(_) | ast::PatternKind::Move(_) => {
                vec![element(data_pattern)]
            }
            ast::PatternKind::Tuple(items) => items.iter().map(element).collect(),
            _ => Vec::new(),
        };
        let any_move = bindings.iter().flatten().any(|(_, is_move)| *is_move);
        if any_move {
            bindings.resize(payload_count.max(bindings.len()), None);
            for (i, slot) in bindings.iter_mut().enumerate() {
                if slot.is_none() {
                    *slot = Some((
                        ast::Identifier {
                            name: format!("unmoved payload {i}"),
                            span: data_pattern.span,
                        },
                        false,
                    ));
                }
            }
        }
        (bindings, any_move)
    }
    pub(crate) fn create_entry_alloca(
        &self,
        function: FunctionValue<'ctx>,
        name: &str,
        ty: BasicTypeEnum<'ctx>,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let builder = self.context.create_builder();
        let entry = function
            .get_first_basic_block()
            .ok_or_else(|| CodegenError::new("function has no entry block"))?;
        if let Some(first_instr) = entry.get_first_instruction() {
            builder.position_before(&first_instr);
        } else {
            builder.position_at_end(entry);
        }
        builder
            .build_alloca(ty, name)
            .map_err(|e| CodegenError::new(format!("failed to allocate local `{name}`: {e}")))
    }

    /// An entry-block drop flag that starts false on every path. A temporary
    /// built on only some paths, such as in the right operand of `&&`, sets it
    /// where it is built; block-exit cleanup then reads a defined value.
    pub(crate) fn create_entry_drop_flag(
        &self,
        function: FunctionValue<'ctx>,
        name: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let bool_type = self.context.bool_type();
        let flag = self.create_entry_alloca(function, name, bool_type.as_basic_type_enum())?;
        let builder = self.context.create_builder();
        match flag
            .as_instruction_value()
            .and_then(|alloca| alloca.get_next_instruction())
        {
            Some(next) => builder.position_before(&next),
            None => builder.position_at_end(
                flag.as_instruction_value()
                    .and_then(|alloca| alloca.get_parent())
                    .ok_or_else(|| CodegenError::new("drop flag has no entry block"))?,
            ),
        }
        builder.build_store(flag, bool_type.const_zero())?;
        Ok(flag)
    }

    pub(crate) fn intern_string_literal(
        &mut self,
        value: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        Ok(self.intern_const_string_global(value))
    }

    pub(crate) fn const_cast_value_to_basic_type(
        &self,
        value: BasicValueEnum<'ctx>,
        target: BasicTypeEnum<'ctx>,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if value.get_type() == target {
            return Ok(value);
        }

        let missing = |kind: &str| {
            CodegenError::with_span(
                format!("expected {kind} constant in global initializer"),
                *span,
            )
        };
        let int = |value: IntValue<'ctx>| {
            value
                .get_sign_extended_constant()
                .or_else(|| value.get_zero_extended_constant().map(|v| v as i64))
                .ok_or_else(|| missing("integer"))
        };
        let float = |value: FloatValue<'ctx>| {
            value
                .get_constant()
                .map(|(value, _)| value)
                .ok_or_else(|| missing("float"))
        };
        match (value, target) {
            (BasicValueEnum::IntValue(value), BasicTypeEnum::IntType(int_ty)) => Ok(int_ty
                .const_int(int(value)? as u64, true)
                .as_basic_value_enum()),
            (BasicValueEnum::IntValue(value), BasicTypeEnum::FloatType(float_ty)) => Ok(float_ty
                .const_float(int(value)? as f64)
                .as_basic_value_enum()),
            (BasicValueEnum::FloatValue(value), BasicTypeEnum::IntType(int_ty)) => Ok(int_ty
                .const_int(float(value)? as i64 as u64, true)
                .as_basic_value_enum()),
            (BasicValueEnum::IntValue(value), BasicTypeEnum::PointerType(ptr_ty)) => {
                // Integer-to-pointer constant cast, valid in global initializers
                // (e.g. a MMIO/video buffer base like `(volatile u8*)0xB8000`).
                if int(value)? == 0 {
                    Ok(ptr_ty.const_null().as_basic_value_enum())
                } else {
                    Ok(value.const_to_pointer(ptr_ty).as_basic_value_enum())
                }
            }
            (BasicValueEnum::FloatValue(value), BasicTypeEnum::FloatType(float_ty)) => {
                Ok(float_ty.const_float(float(value)?).as_basic_value_enum())
            }
            (source, _) => Err(CodegenError::with_span(
                format!(
                    "unsupported constant cast from `{}` to `{}`",
                    source.get_type().print_to_string(),
                    target.print_to_string()
                ),
                *span,
            )),
        }
    }

    /// Total element count of a (possibly nested) fixed-size array type.
    fn array_total_len(ty: &ast::Type) -> i64 {
        match ty.kind.as_ref() {
            ast::TypeKind::Array(arr) => arr.size * Self::array_total_len(&arr.element_type),
            _ => 1,
        }
    }

    /// The innermost (scalar) element type of a possibly nested array type.
    fn innermost_element_type(ty: &ast::Type) -> &ast::Type {
        match ty.kind.as_ref() {
            ast::TypeKind::Array(arr) => Self::innermost_element_type(&arr.element_type),
            _ => ty,
        }
    }

    /// Flat index vector for position `k` in a row-major shape `[s0, s1, ..]`
    /// (C layout: `grid[2][3]`, flat 5 → indices [1, 2]).
    fn flat_index_vector(k: usize, shape: &[i64]) -> Vec<u64> {
        let mut idx = vec![0u64; shape.len()];
        let mut rem = k as u64;
        for d in (0..shape.len()).rev() {
            let s = shape[d] as u64;
            idx[d] = rem % s;
            rem /= s;
        }
        idx
    }

    /// Dimension sizes of a (possibly nested) array type, outermost first.
    fn array_shape(ty: &ast::Type) -> Vec<i64> {
        match ty.kind.as_ref() {
            ast::TypeKind::Array(arr) => {
                let mut shape = vec![arr.size];
                shape.extend(Self::array_shape(&arr.element_type));
                shape
            }
            _ => Vec::new(),
        }
    }

    /// `const_array` requires `ArrayValue` elements and ours are
    /// `BasicValueEnum`s, so this builds the constant directly. Every element
    /// must have type `element`.
    fn const_array(
        element: BasicTypeEnum<'ctx>,
        values: &[BasicValueEnum<'ctx>],
    ) -> BasicValueEnum<'ctx> {
        unsafe {
            inkwell::values::ArrayValue::new_const_array(&element, values).as_basic_value_enum()
        }
    }

    /// Build a constant nested-array value from a flat iterator of element
    /// constants (C-style `{1,2,3,4,5,6}` for `[2][3]`), outermost-first.
    fn build_const_array_flat(
        &mut self,
        ty: &ast::Type,
        values: &mut impl Iterator<Item = BasicValueEnum<'ctx>>,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        match ty.kind.as_ref() {
            ast::TypeKind::Array(arr) => {
                let elem_llvm_ty = self.lower_basic_type(&arr.element_type)?;
                let mut elems = Vec::with_capacity(arr.size as usize);
                for _ in 0..arr.size {
                    elems.push(self.build_const_array_flat(&arr.element_type, values, span)?);
                }
                Ok(Self::const_array(elem_llvm_ty, &elems))
            }
            _ => values.next().ok_or_else(|| {
                CodegenError::with_span("array initializer has too few elements", *span)
            }),
        }
    }

    /// The element each item of a designated array initializer fills: its
    /// index, or for a positional item the one after the last filled.
    fn designated_elements(
        items: &[ast::InitializerItem],
        size: i64,
    ) -> CodegenResult<Vec<(usize, &ast::Expression)>> {
        let mut next = 0;
        items
            .iter()
            .map(|item| {
                let (value, span) = match item {
                    ast::InitializerItem::Positional(value) => (value, value.span),
                    ast::InitializerItem::Index { index, value } => {
                        let Some(at) =
                            crate::semantic::typeck::TypeChecker::literal_integer_value(index)
                        else {
                            return Err(CodegenError::with_span(
                                msg::array_designator_not_constant(),
                                index.span,
                            ));
                        };
                        next = at;
                        (value, index.span)
                    }
                    ast::InitializerItem::Field { value, .. } => {
                        return Err(CodegenError::with_span(
                            "field designator in an array initializer",
                            value.span,
                        ));
                    }
                };
                if !(0..i128::from(size)).contains(&next) {
                    return Err(CodegenError::with_span(
                        msg::array_designator_out_of_bounds(next, i128::from(size)),
                        span,
                    ));
                }
                let index = next as usize;
                next += 1;
                Ok((index, value))
            })
            .collect()
    }

    pub(crate) fn declared_struct_fields(
        &self,
        struct_name: &str,
        span: Span,
    ) -> CodegenResult<Vec<(String, ast::Type)>> {
        self.struct_fields.get(struct_name).cloned().ok_or_else(|| {
            CodegenError::with_span(
                format!("missing field metadata for struct `{struct_name}`"),
                span,
            )
        })
    }

    /// The values of a `{ name: value }` initializer by field name. `mixed`
    /// reports an item without a name.
    fn named_initializer_fields<'a>(
        items: &'a [ast::InitializerItem],
        mixed: &str,
        span: &Span,
    ) -> CodegenResult<HashMap<String, &'a ast::Expression>> {
        let mut by_name = HashMap::default();
        for item in items {
            let ast::InitializerItem::Field { name, value } = item else {
                return Err(CodegenError::with_span(mixed, *span));
            };
            if by_name.insert(name.name.clone(), value).is_some() {
                return Err(CodegenError::with_span(
                    format!("duplicate field `{}` in initializer", name.name),
                    name.span,
                ));
            }
        }
        Ok(by_name)
    }

    pub(crate) fn emit_const_initializer_value(
        &mut self,
        items: &[ast::InitializerItem],
        target_type: &ast::Type,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        match target_type.kind.as_ref() {
            ast::TypeKind::Named(named) => {
                let struct_name = Self::named_type_key(named);
                let struct_ty = self.ensure_named_struct_type(named)?;
                let declared_fields = self.declared_struct_fields(&struct_name, *span)?;
                let named_mode = items
                    .iter()
                    .any(|item| matches!(item, ast::InitializerItem::Field { .. }));
                let mut values = Vec::with_capacity(declared_fields.len());

                if named_mode {
                    let by_name = Self::named_initializer_fields(
                        items,
                        "cannot mix positional items with named struct initializer",
                        span,
                    )?;

                    for (field_name, field_ty) in declared_fields {
                        let Some(value_expr) = by_name.get(&field_name) else {
                            return Err(CodegenError::with_span(
                                format!("missing field `{field_name}` in initializer"),
                                *span,
                            ));
                        };
                        values.push(self.emit_const_value_for_type(value_expr, &field_ty)?);
                    }
                } else {
                    if items.len() != declared_fields.len() {
                        return Err(CodegenError::with_span(
                            "positional struct initializer field count mismatch",
                            *span,
                        ));
                    }
                    for (item, (_, field_ty)) in items.iter().zip(declared_fields.iter()) {
                        let ast::InitializerItem::Positional(expr) = item else {
                            return Err(CodegenError::with_span(
                                "struct positional initializer only supports positional items",
                                *span,
                            ));
                        };
                        values.push(self.emit_const_value_for_type(expr, field_ty)?);
                    }
                }

                // The field that `set_struct_layout` adds for `#[align]`.
                let added = struct_ty.get_field_types_iter().skip(values.len());
                values.extend(added.map(|ty| ty.const_zero()).collect::<Vec<_>>());
                Ok(struct_ty.const_named_struct(&values).as_basic_value_enum())
            }
            ast::TypeKind::Array(array) => {
                let element_llvm_ty = self.lower_basic_type(&array.element_type)?;
                let n = array.size as usize;
                let positional = items
                    .iter()
                    .all(|item| matches!(item, ast::InitializerItem::Positional(_)));
                if positional {
                    // C-style flat initializer for multi-dimensional arrays:
                    // `i32 table[2][3] = {1,2,3,4,5,6}` lays values out across
                    // the nested shape in row-major order (partial lists are
                    // zero-padded). Nested `{{1,2},{3,4}}` lists are handled by
                    // the per-element recursion below.
                    let full_array_ty = || ast::Type {
                        kind: Box::new(ast::TypeKind::Array(array.clone())),
                        span: *span,
                    };
                    let flat_total = Self::array_total_len(&full_array_ty());
                    if matches!(array.element_type.kind.as_ref(), ast::TypeKind::Array(_))
                        && items.len() as i64 != n as i64
                        && (items.len() as i64) <= flat_total
                    {
                        let base_elem = Self::innermost_element_type(&full_array_ty()).clone();
                        let mut values = Vec::with_capacity(flat_total as usize);
                        for item in items {
                            let ast::InitializerItem::Positional(expr) = item else {
                                unreachable!("checked all-positional above")
                            };
                            values.push(self.emit_const_value_for_type(expr, &base_elem)?);
                        }
                        let base_llvm_ty = self.lower_basic_type(&base_elem)?;
                        while (values.len() as i64) < flat_total {
                            values.push(base_llvm_ty.const_zero().as_basic_value_enum());
                        }
                        return self.build_const_array_flat(
                            &full_array_ty(),
                            &mut values.into_iter(),
                            span,
                        );
                    }
                    if items.len() != n {
                        return Err(CodegenError::with_span(
                            format!(
                                "array initializer has {} elements but array size is {}",
                                items.len(),
                                array.size
                            ),
                            *span,
                        ));
                    }
                    let mut values = Vec::with_capacity(n);
                    for item in items {
                        let ast::InitializerItem::Positional(expr) = item else {
                            unreachable!("checked all-positional above")
                        };
                        values.push(self.emit_const_value_for_type(expr, &array.element_type)?);
                    }
                    Ok(Self::const_array(element_llvm_ty, &values))
                } else {
                    // Designated initializer: zero-fill, then overwrite.
                    let mut values = vec![element_llvm_ty.const_zero(); n];
                    for (index, value) in Self::designated_elements(items, array.size)? {
                        values[index] =
                            self.emit_const_value_for_type(value, &array.element_type)?;
                    }
                    Ok(Self::const_array(element_llvm_ty, &values))
                }
            }
            ast::TypeKind::Tuple(types) => {
                if items.len() != types.len() {
                    return Err(CodegenError::with_span(
                        "tuple initializer arity mismatch",
                        *span,
                    ));
                }
                let mut values = Vec::with_capacity(types.len());
                for (item, ty) in items.iter().zip(types.iter()) {
                    let ast::InitializerItem::Positional(expr) = item else {
                        return Err(CodegenError::with_span(
                            "tuple initializer only supports positional items",
                            *span,
                        ));
                    };
                    values.push(self.emit_const_value_for_type(expr, ty)?);
                }
                Ok(self
                    .context
                    .const_struct(&values, false)
                    .as_basic_value_enum())
            }
            _ => Err(CodegenError::with_span(
                "initializer is not supported for this global type",
                target_type.span,
            )),
        }
    }

    pub(crate) fn emit_const_value_for_type(
        &mut self,
        expr: &ast::Expression,
        target_type: &ast::Type,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let target = self.lower_basic_type(target_type)?;
        // Integer unary operators and casts fold in their operand's own type
        // (`~A` on a u8 `A` complements eight bits) before the conversion to
        // the declared type; other operands keep the paths below.
        if target.is_int_type()
            && matches!(
                expr.kind.as_ref(),
                ast::ExpressionKind::Unary { .. }
                    | ast::ExpressionKind::Cast { .. }
                    | ast::ExpressionKind::Call { .. }
                    | ast::ExpressionKind::MethodCall { .. }
                    | ast::ExpressionKind::FieldAccess { .. }
            )
            && let Some(shape) = self.const_int_shape(target_type)
            && let Some(value) = fold_const_int(self, expr, shape)
        {
            return Ok(Self::const_int_with_shape(
                target.into_int_type(),
                value,
                shape,
            ));
        }
        if let ast::ExpressionKind::FieldAccess { object, field } = expr.kind.as_ref()
            && let Some(bound) = self.emit_numeric_bound_access(object, &field.name, expr)
        {
            return self.const_cast_value_to_basic_type(bound, target, &expr.span);
        }
        let value = match expr.kind.as_ref() {
            ast::ExpressionKind::Literal(ast::Literal::Integer(value)) => {
                // Emit at the target width; const_int_from_string preserves the
                // full i128 value (const_int truncates through u64).
                match target {
                    BasicTypeEnum::IntType(int_ty) => int_ty
                        .const_int_from_string(&value.to_string(), StringRadix::Decimal)
                        .unwrap_or_else(|| int_ty.const_zero())
                        .as_basic_value_enum(),
                    BasicTypeEnum::FloatType(float_ty) => {
                        // The lexer stores values in [2^127, 2^128) as negative i128 bits.
                        // Decimal digits from `u128::to_string` are always a valid LLVM float literal.
                        let magnitude = (*value as u128).to_string();
                        unsafe { float_ty.const_float_from_string(&magnitude) }
                            .as_basic_value_enum()
                    }
                    _ => self
                        .context
                        .i64_type()
                        .const_int(*value as u64, true)
                        .as_basic_value_enum(),
                }
            }
            ast::ExpressionKind::Literal(ast::Literal::Float(value)) => match target {
                BasicTypeEnum::FloatType(float_ty) => {
                    float_ty.const_float(*value).as_basic_value_enum()
                }
                _ => self
                    .context
                    .f64_type()
                    .const_float(*value)
                    .as_basic_value_enum(),
            },
            ast::ExpressionKind::Literal(ast::Literal::Bool(value)) => self
                .context
                .bool_type()
                .const_int(u64::from(*value), false)
                .as_basic_value_enum(),
            ast::ExpressionKind::Literal(ast::Literal::Char(value)) => self
                .context
                .i32_type()
                .const_int((*value) as u64, false)
                .as_basic_value_enum(),
            ast::ExpressionKind::Literal(ast::Literal::String(value)) => {
                self.intern_const_string_global(value).as_basic_value_enum()
            }
            ast::ExpressionKind::Literal(ast::Literal::Null) => match target {
                BasicTypeEnum::PointerType(ptr_ty) => ptr_ty.const_null().as_basic_value_enum(),
                BasicTypeEnum::StructType(struct_ty)
                    if matches!(target_type.kind.as_ref(), ast::TypeKind::Function(_)) =>
                {
                    struct_ty.const_zero().as_basic_value_enum()
                }
                _ => {
                    return Err(CodegenError::with_span(
                        "`null` requires a pointer, function pointer, or `str` type",
                        expr.span,
                    ));
                }
            },
            ast::ExpressionKind::Unary { operator, operand } => {
                if matches!(operator, ast::UnaryOperator::Minus)
                    && let BasicTypeEnum::FloatType(float_ty) = target
                    && let ast::ExpressionKind::Literal(ast::Literal::Integer(value)) =
                        operand.kind.as_ref()
                {
                    let text = format!("-{}", *value as u128);
                    // Leading '-' plus decimal digits is always a valid LLVM float literal.
                    return Ok(unsafe { float_ty.const_float_from_string(&text) }
                        .as_basic_value_enum());
                }
                let inner = self.emit_const_value_for_type(operand, target_type)?;
                match (operator, inner) {
                    (ast::UnaryOperator::Plus, value) => value,
                    (ast::UnaryOperator::Minus, BasicValueEnum::IntValue(int_value)) => {
                        int_value.const_neg().as_basic_value_enum()
                    }
                    (ast::UnaryOperator::Minus, BasicValueEnum::FloatValue(float_value)) => {
                        let negated = -float_value
                            .get_constant()
                            .map(|(value, _)| value)
                            .ok_or_else(|| {
                                CodegenError::with_span(
                                    "expected float constant in global initializer",
                                    expr.span,
                                )
                            })?;
                        float_value
                            .get_type()
                            .const_float(negated)
                            .as_basic_value_enum()
                    }
                    (ast::UnaryOperator::Not, BasicValueEnum::IntValue(int_value))
                    | (ast::UnaryOperator::BitwiseNot, BasicValueEnum::IntValue(int_value)) => {
                        int_value.const_not().as_basic_value_enum()
                    }
                    _ => {
                        return Err(CodegenError::with_span(
                            "unsupported constant unary operator in global initializer",
                            expr.span,
                        ));
                    }
                }
            }
            ast::ExpressionKind::Call { arguments, .. }
                if matches!(
                    expr.ty.numeric_cast.borrow().as_deref(),
                    Some(ast::NumericCast::Direct)
                ) =>
            {
                let arg = &arguments[0];
                let dest_ty = expr.ty.get().unwrap();
                let arg_ty = self
                    .recorded_expr_type(arg)
                    .unwrap_or_else(|| dest_ty.clone());
                let dest_llvm = self.lower_basic_type(&dest_ty)?;
                if let BasicTypeEnum::FloatType(ft) = dest_llvm
                    && let Some(shape) = self.const_int_shape(&arg_ty)
                    && let Some(val) = fold_const_int(self, arg, shape)
                {
                    let decimal = if shape.unsigned {
                        ((val as u128) & shape.mask()).to_string()
                    } else {
                        shape.wrap(val).to_string()
                    };
                    // Decimal integer strings are always valid LLVM float literals.
                    unsafe { ft.const_float_from_string(&decimal) }.as_basic_value_enum()
                } else {
                    let inner = self.emit_const_value_for_type(arg, &arg_ty)?;
                    self.const_cast_value_to_basic_type(inner, dest_llvm, &expr.span)?
                }
            }
            ast::ExpressionKind::Cast {
                expression,
                target_type: cast_target,
            } => {
                let source_ty = self
                    .recorded_expr_type(expression)
                    .unwrap_or_else(|| (**cast_target).clone());
                let cast_llvm = self.lower_basic_type(cast_target)?;
                if let BasicTypeEnum::FloatType(ft) = cast_llvm
                    && let Some(shape) = self.const_int_shape(&source_ty)
                    && let Some(val) = fold_const_int(self, expression, shape)
                {
                    let decimal = if shape.unsigned {
                        ((val as u128) & shape.mask()).to_string()
                    } else {
                        shape.wrap(val).to_string()
                    };
                    // Decimal integer strings are always valid LLVM float literals.
                    unsafe { ft.const_float_from_string(&decimal) }.as_basic_value_enum()
                } else if let BasicTypeEnum::IntType(int_ty) = cast_llvm
                    && let Some(src_shape) = self.const_int_shape(&source_ty)
                    && let Some(dst_shape) = self.const_int_shape(cast_target)
                    && let Some(val) = fold_const_int(self, expression, src_shape)
                {
                    let extended = if src_shape.unsigned {
                        ((val as u128) & src_shape.mask()) as i128
                    } else {
                        src_shape.wrap(val)
                    };
                    Self::const_int_with_shape(int_ty, extended, dst_shape)
                } else {
                    let inner = self.emit_const_value_for_type(expression, &source_ty)?;
                    self.const_cast_value_for_ast_type(inner, cast_target, cast_llvm, &expr.span)?
                }
            }
            ast::ExpressionKind::Initializer { items } => {
                return self.emit_const_initializer_value(items, target_type, &expr.span);
            }
            ast::ExpressionKind::Identifier(id) if target.is_float_type() => {
                let global = self
                    .module
                    .get_global(&id.name)
                    .filter(|g| g.is_constant())
                    .and_then(|g| g.get_initializer())
                    .ok_or_else(|| {
                        CodegenError::with_span(
                            "global initializer must be a compile-time constant expression",
                            expr.span,
                        )
                    })?;
                let ft = target.into_float_type();
                match global {
                    BasicValueEnum::FloatValue(fv) if fv.get_type() == ft => {
                        fv.as_basic_value_enum()
                    }
                    BasicValueEnum::FloatValue(fv) => {
                        self.const_cast_value_to_basic_type(fv.as_basic_value_enum(), target, &expr.span)?
                    }
                    BasicValueEnum::IntValue(_) => {
                        let ty = self.global_variables.get(&id.name).cloned();
                        let shape = ty.as_ref().and_then(|t| self.const_int_shape(t));
                        let folded = shape.and_then(|s| Some((fold_const_int(self, expr, s)?, s)));
                        let (val, shape) = folded.ok_or_else(|| {
                            CodegenError::with_span(
                                "global initializer must be a compile-time constant expression",
                                expr.span,
                            )
                        })?;
                        let decimal = if shape.unsigned {
                            ((val as u128) & shape.mask()).to_string()
                        } else {
                            shape.wrap(val).to_string()
                        };
                        unsafe { ft.const_float_from_string(&decimal) }.as_basic_value_enum()
                    }
                    _ => {
                        return Err(CodegenError::with_span(
                            "global initializer must be a compile-time constant expression",
                            expr.span,
                        ));
                    }
                }
            }
            ast::ExpressionKind::MacroCall { name, args } if name.name == "size" => {
                self.size_codegen(expr, args)?
            }
            ast::ExpressionKind::MacroCall { name, args } if name.name == "align" => {
                self.align_codegen(expr, args)?
            }
            ast::ExpressionKind::FieldAccess { object, field }
                if target.is_int_type() =>
            {
                let variant = match object.kind.as_ref() {
                    ast::ExpressionKind::Identifier(enum_id) => self
                        .enum_variants
                        .get(&enum_id.name)
                        .and_then(|variants| variants.get(&field.name))
                        .copied(),
                    _ => None,
                };
                if let Some(discriminant) = variant
                    && let Some(shape) = self.const_int_shape(target_type)
                {
                    Self::const_int_with_shape(target.into_int_type(), discriminant, shape)
                } else {
                    let value = self
                        .const_int_shape(target_type)
                        .and_then(|shape| Some((fold_const_int(self, expr, shape)?, shape)));
                    let (value, shape) = value.ok_or_else(|| {
                        CodegenError::with_span(
                            "global initializer must be a compile-time constant expression",
                            expr.span,
                        )
                    })?;
                    Self::const_int_with_shape(target.into_int_type(), value, shape)
                }
            }
            ast::ExpressionKind::Binary { .. } | ast::ExpressionKind::Identifier(_)
                if target.is_int_type() =>
            {
                let value = self
                    .const_int_shape(target_type)
                    .and_then(|shape| Some((fold_const_int(self, expr, shape)?, shape)));
                let (value, shape) = value.ok_or_else(|| {
                    CodegenError::with_span(
                        "global initializer must be a compile-time constant expression",
                        expr.span,
                    )
                })?;
                Self::const_int_with_shape(target.into_int_type(), value, shape)
            }
            _ => {
                return Err(CodegenError::with_span(
                    "global initializer must be a compile-time constant expression",
                    expr.span,
                ));
            }
        };

        self.const_cast_value_for_ast_type(value, target_type, target, &expr.span)
    }

    fn const_cast_value_for_ast_type(
        &self,
        value: BasicValueEnum<'ctx>,
        target_type: &ast::Type,
        target: BasicTypeEnum<'ctx>,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if let (BasicValueEnum::FloatValue(fv), BasicTypeEnum::IntType(int_ty)) = (value, target) {
            let (n, _) = fv.get_constant().ok_or_else(|| {
                CodegenError::with_span("expected float constant in global initializer", *span)
            })?;
            let bits = int_ty.get_bit_width();
            if bits == 1 {
                return Ok(int_ty
                    .const_int(u64::from(n != 0.0), false)
                    .as_basic_value_enum());
            }
            let unsigned = super::operators::type_is_unsigned(target_type);
            let shape = ConstIntShape { bits, unsigned };
            let saturated = if n.is_nan() {
                0
            } else if unsigned {
                if n <= 0.0 {
                    0
                } else if n >= 2f64.powi(bits as i32) {
                    shape.wrap(u128::MAX as i128)
                } else {
                    shape.wrap((n.trunc() as u128) as i128)
                }
            } else {
                let limit = 2f64.powi((bits - 1) as i32);
                let min_val = if bits == 128 {
                    i128::MIN
                } else {
                    -(1i128 << (bits - 1))
                };
                let max_val = if bits == 128 {
                    i128::MAX
                } else {
                    (1i128 << (bits - 1)) - 1
                };
                if n >= limit {
                    max_val
                } else if n <= -limit {
                    min_val
                } else {
                    n.trunc() as i128
                }
            };
            return Ok(Self::const_int_with_shape(int_ty, saturated, shape));
        }
        self.const_cast_value_to_basic_type(value, target, span)
    }

    /// Shape of integer or bool type `ty`, resolving aliases through the
    /// lowered type (signed unless the type is an unsigned primitive).
    fn const_int_shape(&mut self, ty: &ast::Type) -> Option<ConstIntShape> {
        ConstIntShape::primitive(ty).or_else(|| match self.lower_basic_type(ty) {
            Ok(BasicTypeEnum::IntType(int_ty)) => Some(ConstIntShape {
                bits: int_ty.get_bit_width(),
                unsigned: false,
            }),
            _ => None,
        })
    }

    fn const_int_with_shape(
        int_ty: inkwell::types::IntType<'ctx>,
        value: i128,
        shape: ConstIntShape,
    ) -> BasicValueEnum<'ctx> {
        // Emit the bit pattern so negative values need no sign handling.
        let bits = (shape.wrap(value) as u128) & shape.mask();
        int_ty
            .const_int_from_string(&bits.to_string(), StringRadix::Decimal)
            .unwrap_or_else(|| int_ty.const_zero())
            .as_basic_value_enum()
    }

    /// Emits `T.min` or `T.max` for a numeric primitive type (or type alias to
    /// one). Returns `None` for any other field access.
    fn emit_numeric_bound_access(
        &self,
        object: &ast::Expression,
        field_name: &str,
        expr: &ast::Expression,
    ) -> Option<BasicValueEnum<'ctx>> {
        let is_max = match field_name {
            "min" => false,
            "max" => true,
            _ => return None,
        };
        let is_type_object = match object.kind.as_ref() {
            ast::ExpressionKind::TypeName(_) => true,
            ast::ExpressionKind::Identifier(id) => {
                self.lookup_variable(&id.name).is_none()
                    && !self.global_variables.contains_key(&id.name)
            }
            _ => false,
        };
        if !is_type_object {
            return None;
        }
        let prim = match expr.ty.get().as_ref().map(|ty| ty.kind.as_ref()) {
            Some(ast::TypeKind::Primitive(p)) => p.clone(),
            _ => match object.kind.as_ref() {
                ast::ExpressionKind::TypeName(ty) => match ty.kind.as_ref() {
                    ast::TypeKind::Primitive(p) => p.clone(),
                    _ => return None,
                },
                _ => return None,
            },
        };
        use ast::PrimitiveType as P;
        let value = match prim {
            P::I8 => self.context.i8_type().const_int(if is_max { i8::MAX as u64 } else { i8::MIN as u8 as u64 }, false).as_basic_value_enum(),
            P::I16 => self.context.i16_type().const_int(if is_max { i16::MAX as u64 } else { i16::MIN as u16 as u64 }, false).as_basic_value_enum(),
            P::I32 => self.context.i32_type().const_int(if is_max { i32::MAX as u64 } else { i32::MIN as u32 as u64 }, false).as_basic_value_enum(),
            P::I64 => self.context.i64_type().const_int(if is_max { i64::MAX as u64 } else { i64::MIN as u64 }, false).as_basic_value_enum(),
            P::I128 => {
                let words = if is_max { [u64::MAX, i64::MAX as u64] } else { [0, 1u64 << 63] };
                self.context.i128_type().const_int_arbitrary_precision(&words).as_basic_value_enum()
            }
            P::U8 => self.context.i8_type().const_int(if is_max { u64::from(u8::MAX) } else { 0 }, false).as_basic_value_enum(),
            P::U16 => self.context.i16_type().const_int(if is_max { u64::from(u16::MAX) } else { 0 }, false).as_basic_value_enum(),
            P::U32 => self.context.i32_type().const_int(if is_max { u64::from(u32::MAX) } else { 0 }, false).as_basic_value_enum(),
            P::U64 => self.context.i64_type().const_int(if is_max { u64::MAX } else { 0 }, false).as_basic_value_enum(),
            P::U128 => {
                let words = if is_max { [u64::MAX, u64::MAX] } else { [0, 0] };
                self.context.i128_type().const_int_arbitrary_precision(&words).as_basic_value_enum()
            }
            P::F32 => self.context.f32_type().const_float(if is_max { f64::from(f32::MAX) } else { f64::from(f32::MIN) }).as_basic_value_enum(),
            P::F64 => self.context.f64_type().const_float(if is_max { f64::MAX } else { f64::MIN }).as_basic_value_enum(),
            P::F80 => {
                let literal = if is_max { "0x1.fffffffffffffffep+16383" } else { "-0x1.fffffffffffffffep+16383" };
                unsafe { self.context.x86_f80_type().const_float_from_string(literal) }.as_basic_value_enum()
            }
            _ => return None,
        };
        Some(value)
    }

    pub(crate) fn generate_global_variable_item(
        &mut self,
        item: &ast::GlobalVariableItem,
        visibility: &ast::Visibility,
        attributes: &[ast::Attribute],
    ) -> CodegenResult<()> {
        let llvm_ty = self.lower_basic_type(&item.var_type)?;
        let global = self
            .module
            .get_global(&item.name.name)
            .unwrap_or_else(|| self.module.add_global(llvm_ty, None, &item.name.name));
        let internal = Self::is_private(visibility) || item.is_static;
        let owns_definition = self.inline_global_owner.as_ref().is_none_or(|owner| {
            crate::lexer::source_file(item.name.span.file).is_none_or(|source| {
                let source_path = std::path::Path::new(&source.path);
                match (
                    std::fs::canonicalize(source_path),
                    std::fs::canonicalize(owner),
                ) {
                    (Ok(source), Ok(owner)) => source == owner,
                    _ => source_path == owner,
                }
            })
        });
        let kept = attributes.iter().any(|attr| attr.name.name == "volatile");
        // Another object defines a constant that this module does not own. Its
        // value is still visible here, for the optimizer and for device code,
        // which cannot link to a host object.
        let copies_value =
            !owns_definition && !item.is_mutable && !item.is_volatile && !kept && item.initializer.is_some();
        global.set_linkage(if copies_value {
            Linkage::AvailableExternally
        } else if owns_definition && internal {
            Linkage::Internal
        } else {
            Linkage::External
        });
        global.set_constant(!item.is_mutable);
        if owns_definition || copies_value {
            let initializer = if let Some(init) = &item.initializer {
                self.emit_const_value_for_type(init, &item.var_type)?
            } else {
                llvm_ty.const_zero()
            };
            global.set_initializer(&initializer);
        }
        if item.is_volatile {
            self.volatile_globals.insert(item.name.name.clone());
        }
        if kept {
            // #[volatile] — never dead-strip this global: listed in
            // @llvm.used so globaldce keeps it even when internal and
            // unreferenced.
            self.keep_items.push(item.name.name.clone());
        }
        self.global_variables
            .insert(item.name.name.clone(), item.var_type.clone());
        if !item.is_mutable && !item.is_volatile {
            // Record an immutable constant that holds a single integer literal
            // so `__atomic_*` ops can name a constant (e.g. `seq_cst`) and have
            // it folded to a compile-time value, since LLVM atomic instructions
            // require a compile-time ordering.
            if let Some(ast::ExpressionKind::Literal(ast::Literal::Integer(value))) =
                item.initializer.as_ref().map(|init| init.kind.as_ref())
            {
                self.global_const_values
                    .insert(item.name.name.clone(), *value);
            }
        }
        self.symbol_table
            .intern(format!("codegen::global::{}", item.name.name));
        Ok(())
    }

    /// The monomorph name of `named`, registering that generic enum
    /// instantiation if codegen has not seen it yet.
    pub(super) fn register_named_enum_monomorph(
        &mut self,
        named: &ast::NamedType,
        base: &str,
    ) -> String {
        let monomorph = Self::monomorph_owner_name_from_named(named);
        if monomorph != base
            && !self.enum_variants.contains_key(&monomorph)
            && (self.enum_variants.contains_key(base)
                || self.enum_variant_payload_types.contains_key(base))
            && let Some(params) = self.struct_generics.get(base).cloned()
            && let Some(args) = &named.generics
            && params.len() == args.len()
        {
            let mapping = params
                .into_iter()
                .zip(args.iter().cloned())
                .collect::<HashMap<_, _>>();
            let _ = self.register_monomorphized_enum(base, &monomorph, &mapping);
        }
        monomorph
    }

    /// True if the lvalue's root identifier names a volatile variable or global.
    /// `FieldAccess` chains (volatile struct variables, e.g. MMIO register
    /// blocks) and `Index` expressions (volatile arrays) are walked to the
    /// root, so element reads/writes/compound-ops/incdec of a volatile array
    /// are all volatile. Accessing through a `volatile T*` pointee (via
    /// `p[i]`, `p.field`, or `*p`) is also volatile, which is how volatile
    /// buffers reached by pointer — function parameters, struct fields, or
    /// globals holding a framebuffer address — get volatile semantics.
    /// Accesses that codegen through method calls (__index_get/__index_set,
    /// value receivers, for-in caches) are NOT volatile; only loads/stores of
    /// the variable's own storage or through a volatile pointee are guaranteed
    /// volatile.
    pub(crate) fn lvalue_is_volatile(&mut self, expr: &ast::Expression) -> bool {
        // Volatile pointee: any step of the lvalue chain that dereferences or
        // indexes a `volatile T*` makes the whole access volatile.
        let mut root = expr;
        loop {
            match root.kind.as_ref() {
                ast::ExpressionKind::FieldAccess { object, .. }
                | ast::ExpressionKind::Index { object, .. } => {
                    if self.pointee_is_volatile(object) {
                        return true;
                    }
                    root = object;
                }
                ast::ExpressionKind::Unary {
                    operator: ast::UnaryOperator::Dereference,
                    operand,
                } => {
                    if self.pointee_is_volatile(operand) {
                        return true;
                    }
                    root = operand;
                }
                _ => break,
            }
        }
        // Declaration-level volatility of the root variable/global.
        let ast::ExpressionKind::Identifier(ident) = root.kind.as_ref() else {
            return false;
        };
        if let Some(info) = self.lookup_variable(&ident.name) {
            return info.is_volatile;
        }
        self.volatile_globals.contains(&ident.name)
    }

    /// True if `expr`'s type is a `volatile T*` (pointee volatile).
    fn pointee_is_volatile(&mut self, expr: &ast::Expression) -> bool {
        self.resolve_receiver_type(expr).is_some_and(
            |ty| matches!(ty.kind.as_ref(), ast::TypeKind::Pointer(p) if p.is_volatile),
        )
    }

    /// build_load + as_instruction_value() + set_volatile(true).
    pub(crate) fn emit_volatile_load(
        &self,
        llvm_ty: BasicTypeEnum<'ctx>,
        ptr: PointerValue<'ctx>,
        name: &str,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let value = self.builder.build_load(llvm_ty, ptr, name)?;
        if let Some(instr) = value.as_instruction_value() {
            instr.set_volatile(true)?;
        }
        Ok(value)
    }

    /// build_store + set_volatile(true).
    pub(crate) fn emit_volatile_store(
        &self,
        ptr: PointerValue<'ctx>,
        value: BasicValueEnum<'ctx>,
    ) -> CodegenResult<()> {
        self.builder.build_store(ptr, value)?.set_volatile(true)?;
        Ok(())
    }

    /// Loads from the place `expr` names, keeping its volatility.
    pub(super) fn load_place(
        &mut self,
        expr: &ast::Expression,
        ty: BasicTypeEnum<'ctx>,
        ptr: PointerValue<'ctx>,
        name: &str,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if self.lvalue_is_volatile(expr) {
            self.emit_volatile_load(ty, ptr, name)
        } else {
            Ok(self.load_value(ty, ptr, name)?)
        }
    }

    fn load_lvalue(
        &mut self,
        expr: &ast::Expression,
        ptr: PointerValue<'ctx>,
        ty: &ast::Type,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let llvm_ty = self.lower_basic_type(ty)?;
        self.load_place(expr, llvm_ty, ptr, "lvalue.load")
    }

    pub(crate) fn emit_expression_value(
        &mut self,
        expr: &ast::Expression,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.set_debug_location(&expr.span);
        if let Some(cast) = expr.ty.numeric_cast.borrow().as_deref() {
            return self.emit_numeric_cast(expr, cast);
        }
        if let Some(op) = *expr.ty.checked_math.borrow() {
            return self.emit_checked_math(expr, op);
        }
        match expr.kind.as_ref() {
            ast::ExpressionKind::Literal(ast::Literal::Integer(value)) => {
                // The lexer stores values in [2^127, 2^128) as negative i128 bits.
                if *value < 0
                    && let Some(ty) = self.recorded_expr_type(expr)
                    && let BasicTypeEnum::FloatType(float_ty) = self.lower_basic_type(&ty)?
                {
                    let magnitude = (*value as u128).to_string();
                    // Decimal digits from `u128::to_string` are always a valid LLVM float literal.
                    return Ok(unsafe { float_ty.const_float_from_string(&magnitude) }.as_basic_value_enum());
                }
                let is_u128 = *value < 0
                    && self.recorded_integer_type(expr).is_some_and(|ty| {
                        matches!(ty.kind.as_ref(), ast::TypeKind::Primitive(ast::PrimitiveType::U128))
                    });
                if !is_u128 && *value >= i64::MIN as i128 && *value <= i64::MAX as i128 {
                    Ok(self
                        .context
                        .i64_type()
                        .const_int(*value as u64, true)
                        .as_basic_value_enum())
                } else {
                    // Values beyond i64 need their full width preserved:
                    // const_int truncates through u64. Emit as i128 and let
                    // the enclosing cast/let narrow to the expected type.
                    self.context
                        .i128_type()
                        .const_int_from_string(&value.to_string(), StringRadix::Decimal)
                        .map(|v| v.as_basic_value_enum())
                        .ok_or_else(|| {
                            CodegenError::with_span("invalid integer literal", expr.span)
                        })
                }
            }
            ast::ExpressionKind::Literal(ast::Literal::Float(value)) => Ok(self
                .context
                .f64_type()
                .const_float(*value)
                .as_basic_value_enum()),
            ast::ExpressionKind::Literal(ast::Literal::Bool(value)) => Ok(self
                .context
                .bool_type()
                .const_int(u64::from(*value), false)
                .as_basic_value_enum()),
            ast::ExpressionKind::Literal(ast::Literal::Char(value)) => Ok(self
                .context
                .i32_type()
                .const_int((*value) as u64, false)
                .as_basic_value_enum()),
            ast::ExpressionKind::Literal(ast::Literal::String(value)) => self
                .intern_string_literal(value)
                .map(|ptr| ptr.as_basic_value_enum()),
            ast::ExpressionKind::Literal(ast::Literal::Null) => {
                if let Some(ty) = self.recorded_expr_type(expr).or_else(|| expr.ty.get())
                    && let ast::TypeKind::Function(function) = ty.kind.as_ref()
                    && Self::function_has_reference_abi(
                        &function.parameters,
                        Some(&function.return_type),
                    )
                {
                    return Ok(self.callable_type().const_zero().as_basic_value_enum());
                }
                Ok(self
                    .context
                    .ptr_type(AddressSpace::default())
                    .const_null()
                    .as_basic_value_enum())
            }
            ast::ExpressionKind::Identifier(identifier) => {
                if let Some((ptr, ty)) = self.lookup_storage(&identifier.name) {
                    // Array-to-pointer decay: emit pointer to first element,
                    // not a load of the whole array value.
                    if matches!(ty.kind.as_ref(), ast::TypeKind::Array(_)) {
                        let array_llvm_ty = self.lower_basic_type(&ty)?;
                        let zero = self.context.i32_type().const_zero();
                        let element_ptr = unsafe {
                            self.builder.build_in_bounds_gep(
                                array_llvm_ty,
                                ptr,
                                &[zero, zero],
                                format!("{}.ptr", identifier.name).as_str(),
                            )
                        }?;
                        return Ok(element_ptr.as_basic_value_enum());
                    }
                    let llvm_ty = self.lower_basic_type(&ty)?;
                    if self.lvalue_is_volatile(expr) {
                        return self.emit_volatile_load(llvm_ty, ptr, &identifier.name);
                    }
                    return self
                        .load_value(llvm_ty, ptr, &identifier.name)
                        .map_err(|e| {
                            CodegenError::with_span(
                                format!("failed to load variable `{}`: {e}", identifier.name),
                                identifier.span,
                            )
                        });
                }
                let name = &identifier.name;
                let llvm_name = self.effective_function_symbol(name);
                let func = self.module.get_function(llvm_name);
                if let Some(f) = func {
                    let signature = self
                        .signature_for_name(name)
                        .or_else(|| self.signature_for_name(llvm_name));
                    if let Some(signature) = signature {
                        return self.named_callable_value(f, name, &signature);
                    }
                    return Ok(f.as_global_value().as_pointer_value().as_basic_value_enum());
                }
                Err(CodegenError::with_span(
                    format!("unknown variable `{}`", identifier.name),
                    identifier.span,
                ))
            }
            ast::ExpressionKind::FieldAccess { object, field } => {
                if let Some(bound) = self.emit_numeric_bound_access(object, &field.name, expr) {
                    return Ok(bound);
                }
                if let Some(value) = self.load_indexed_owner(expr)? {
                    return Ok(value);
                }
                let object_ty = self
                    .resolve_receiver_type(object)
                    .or_else(|| self.resolve_argument_type(object));
                if let Some(object_ty) = object_ty {
                    let mut string_ty = &object_ty;
                    loop {
                        match string_ty.kind.as_ref() {
                            ast::TypeKind::Pointer(pointer) => {
                                string_ty = &pointer.inner;
                            }
                            ast::TypeKind::Reference(reference) => {
                                string_ty = &reference.inner;
                            }
                            _ => break,
                        }
                    }
                    if matches!(
                        string_ty.kind.as_ref(),
                        ast::TypeKind::Primitive(ast::PrimitiveType::Str)
                    ) {
                        let mut value_ty = object_ty;
                        let mut value = self.emit_expression_value(object)?;
                        loop {
                            match value_ty.kind.as_ref() {
                                ast::TypeKind::Pointer(pointer) => {
                                    let llvm_ty = self.lower_basic_type(&value_ty)?;
                                    value = self.builder.build_load(
                                        llvm_ty,
                                        value.into_pointer_value(),
                                        "str.ptr.load",
                                    )?;
                                    value_ty = *pointer.inner.clone();
                                }
                                ast::TypeKind::Reference(reference) => {
                                    let llvm_ty = self.lower_basic_type(&reference.inner)?;
                                    let data = self.reference_data(value, object.span)?;
                                    value = self.load_value(llvm_ty, data, "str.ref.load")?;
                                    value_ty = *reference.inner.clone();
                                }
                                _ => break,
                            }
                        }

                        match field.name.as_str() {
                            // `str` is already represented as its data pointer.
                            "data" => return Ok(value),
                            "len" => {
                                let length =
                                    self.emit_strlen(value.into_pointer_value(), field.span)?;
                                return Ok(length);
                            }
                            _ => {}
                        }
                    }
                }
                // Unit-variant construction without parens: `OptInt.None` or
                // `Optional.None` (the latter has a TypeName object because
                // `Optional` lexes as a dedicated type token).
                let enum_name = match object.kind.as_ref() {
                    ast::ExpressionKind::Identifier(owner)
                        if self
                            .enum_member_constant(&owner.name, &field.name)
                            .is_some() =>
                    {
                        Some(owner.name.clone())
                    }
                    ast::ExpressionKind::TypeName(ty) => {
                        let named_opt = match ty.kind.as_ref() {
                            ast::TypeKind::Named(named) => Some(named.clone()),
                            ast::TypeKind::Optional(inner) => Some(ast::NamedType {
                                path: vec![ast::Identifier {
                                    name: "Optional".to_string(),
                                    span: ty.span,
                                }],
                                generics: Some(vec![*inner.clone()]),
                            }),
                            _ => None,
                        };
                        if let Some(named) = named_opt
                            && named.path.len() == 1
                            && self
                                .enum_member_constant(&named.path[0].name, &field.name)
                                .is_some()
                        {
                            let base = &named.path[0].name;
                            let monomorph = self.register_named_enum_monomorph(&named, base);
                            if self.enum_payload_layouts.contains_key(&monomorph)
                                || self.enum_variants.contains_key(&monomorph)
                            {
                                Some(monomorph)
                            } else {
                                Some(named.path[0].name.clone())
                            }
                        } else {
                            None
                        }
                    }
                    _ => None,
                };
                if let Some(owner_name) = enum_name {
                    let owner = ast::Identifier {
                        name: owner_name,
                        span: object.span,
                    };
                    if let Some(_struct_ty) = self.enum_payload_layouts.get(&owner.name) {
                        return self.emit_enum_construction_impl(&owner, field, &[], &expr.span);
                    }
                    if let Some(value) = self.enum_member_constant(&owner.name, &field.name) {
                        return Ok(value);
                    }
                }
                let (ptr, ty) = self.resolve_lvalue_ptr(expr)?;
                self.load_lvalue(expr, ptr, &ty)
            }
            ast::ExpressionKind::Binary {
                left,
                operator,
                right,
            } => self.emit_binary_expression(left, operator, right, expr),
            ast::ExpressionKind::Unary { operator, operand } => {
                self.emit_unary_expression(operator, operand, expr)
            }
            ast::ExpressionKind::Postfix { operator, operand } => {
                self.emit_postfix_expression(operator, operand, expr)
            }
            ast::ExpressionKind::Call {
                function,
                arguments,
            } => {
                let value = self.emit_call_expression(function, arguments, false, &expr.span)?;
                value.ok_or_else(|| {
                    CodegenError::with_span(
                        "void function call cannot be used as a value",
                        expr.span,
                    )
                })
            }
            ast::ExpressionKind::MethodCall {
                receiver,
                method,
                arguments,
            } => {
                // Check if this is an enum variant construction: either a bare
                // type-name receiver (`Optional.Some(...)`, `Box2<i32>.Full(...)`)
                // or an identifier naming an enum (`OptInt.Some(42)`).
                let enum_receiver = match receiver.kind.as_ref() {
                    ast::ExpressionKind::Identifier(receiver_ident) => {
                        if self.enum_variants.contains_key(&receiver_ident.name)
                            && self
                                .enum_variants
                                .get(&receiver_ident.name)
                                .is_some_and(|variants| variants.contains_key(&method.name))
                        {
                            Some(receiver_ident.name.clone())
                        } else {
                            None
                        }
                    }
                    ast::ExpressionKind::TypeName(ty) => {
                        if let Some(named) = Self::extract_named_type_owned(ty) {
                            let base = Self::named_type_name(&named);
                            let monomorph = self.register_named_enum_monomorph(&named, &base);
                            let is_variant = |candidate: &str| {
                                self.enum_variants
                                    .get(candidate)
                                    .is_some_and(|variants| variants.contains_key(&method.name))
                            };
                            if is_variant(&monomorph) {
                                Some(monomorph)
                            } else if is_variant(&base) {
                                Some(base)
                            } else {
                                None
                            }
                        } else {
                            None
                        }
                    }
                    _ => None,
                };
                if let Some(enum_name) = enum_receiver {
                    let receiver_ident = ast::Identifier {
                        name: enum_name,
                        span: receiver.span,
                    };
                    return self.emit_enum_construction_impl(
                        &receiver_ident,
                        method,
                        arguments,
                        &expr.span,
                    );
                }
                let value = self.emit_recorded_method_call(
                    &expr.methods, receiver, method, arguments, false, &expr.span,
                )?;
                value.ok_or_else(|| {
                    CodegenError::with_span("void method call cannot be used as a value", expr.span)
                })
            }
            ast::ExpressionKind::Cast {
                expression,
                target_type,
            } => {
                let source = self.emit_expression_value(expression)?;
                if self.user_cast(expression, target_type).is_none() {
                    return self.cast_expr_to_ast_type(source, Some(expression), target_type, &expr.span);
                }
                self.apply_user_cast(source, expression, target_type, &expr.span)
            }
            ast::ExpressionKind::If {
                condition,
                then_branch,
                else_branch,
            } => {
                let Some(else_branch) = else_branch.as_ref() else {
                    return Err(CodegenError::with_span(
                        "if expression requires an else branch",
                        expr.span,
                    ));
                };
                let result = self.recorded_expr_type(expr);
                self.emit_if_expression_value(
                    condition,
                    then_branch,
                    else_branch,
                    result.as_ref(),
                    &expr.span,
                )
            }
            ast::ExpressionKind::Ternary {
                condition,
                then_expr,
                else_expr,
            } => {
                // Reuse the value-if machinery: wrap each branch in a
                // single-expression block, then phi-merge the results.
                let then_block = expression_block(then_expr);
                let else_block = expression_block(else_expr);
                let result = self.recorded_expr_type(expr);
                self.emit_if_expression_value(
                    condition,
                    &then_block,
                    &else_block,
                    result.as_ref(),
                    &expr.span,
                )
            }
            ast::ExpressionKind::UnwrapOr { value, fallback } => {
                let result = self.recorded_expr_type(expr);
                let val_ty = self.resolve_receiver_type(value);
                let is_pointer = val_ty
                    .as_ref()
                    .map(|t| matches!(t.kind.as_ref(), ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_)))
                    .unwrap_or(false);
                if is_pointer {
                    self.emit_pointer_fallback(value, fallback, &expr.span)
                } else {
                    let is_result = if let Some(ty) = &val_ty {
                        if let ast::TypeKind::Named(named) = ty.kind.as_ref() {
                            named.path.last().map(|s| s.name.as_str()) == Some("Result")
                                || named.path.last().map(|s| s.name.as_str()) == Some("SysResult")
                        } else {
                            false
                        }
                    } else {
                        false
                    };

                    // `value ?? fallback` matches the success variant and moves its payload out.
                    let ident = |name: &str, span| ast::Identifier {
                        name: name.to_string(),
                        span,
                    };
                    let (enum_name, success, failure) = if is_result {
                        ("Result", "Ok", "Err")
                    } else {
                        ("Optional", "Some", "None")
                    };
                    let arm = |variant, data: Option<ast::PatternKind>, body, span| ast::MatchArm {
                        pattern: ast::Pattern {
                            kind: ast::PatternKind::Enum {
                                path: vec![ident(enum_name, value.span)],
                                variant: ident(variant, value.span),
                                data: data.map(|kind| {
                                    Box::new(ast::Pattern {
                                        kind,
                                        span: value.span,
                                    })
                                }),
                            },
                            span,
                        },
                        guard: None,
                        body,
                        span,
                    };
                    let binding = ident("__unwrap_val", value.span);
                    let unwrapped =
                        synthetic(ast::ExpressionKind::Identifier(binding.clone()), value.span);
                    let moved = Some(ast::PatternKind::Move(binding));
                    let ignored = is_result.then_some(ast::PatternKind::Wildcard);
                    let arms = [
                        arm(success, moved, unwrapped, value.span),
                        arm(failure, ignored, (**fallback).clone(), fallback.span),
                    ];
                    self.emit_match_expression_value(value, &value.methods, &arms, result.as_ref(), &expr.span)
                }
            }
            ast::ExpressionKind::Match { expression, arms } => {
                let result = self.recorded_expr_type(expr);
                self.emit_match_expression_value(expression, &expr.methods, arms, result.as_ref(), &expr.span)
            }
            ast::ExpressionKind::StructLiteral { path, fields } => {
                self.emit_struct_literal_value(path, fields, &expr.span)
            }
            ast::ExpressionKind::Array(items) => self.emit_array_literal_value(items, &expr.span),
            ast::ExpressionKind::Tuple(items) => self.emit_tuple_literal_value(items),
            ast::ExpressionKind::Initializer { .. } => Err(CodegenError::with_span(
                "initializer expression requires a target type context",
                expr.span,
            )),
            ast::ExpressionKind::Index { object, index } => {
                if let Some(value) = self.load_indexed_owner(expr)? {
                    return Ok(value);
                }
                // For pointer types, use resolve_lvalue_ptr (load the pointer, GEP)
                let object_ty = self.indexed_type(object);
                if let Some(ty) = &object_ty
                    && Self::has_builtin_place_index(ty)
                {
                    if let Ok((ptr, ty)) = self.resolve_lvalue_ptr(expr) {
                        return self.load_lvalue(expr, ptr, &ty);
                    } else if matches!(ty.kind.as_ref(), ast::TypeKind::Tuple(_)) {
                        let tuple_val = self.emit_expression_value(object)?;
                        let BasicValueEnum::StructValue(struct_val) = tuple_val else {
                            return Err(CodegenError::with_span(
                                "expected struct value for tuple indexing",
                                object.span,
                            ));
                        };
                        let idx = Self::constant_tuple_index(index)?;
                        return self
                            .extract_field(struct_val, idx as u32, "tuple.extract")
                            .map_err(|e| {
                                CodegenError::with_span(
                                    format!("failed to extract tuple element: {e}"),
                                    expr.span,
                                )
                            });
                    }
                }
                // `&str` sugar parses as a builtin byte slice, so index the
                // slice data pointer directly. Other element types keep the
                // `__index_get` path so a byte load never reads their bytes.
                if let Some(ty) = &object_ty
                    && let ast::TypeKind::Slice(slice) = ty.kind.as_ref()
                    && matches!(
                        slice.element_type.kind.as_ref(),
                        ast::TypeKind::Primitive(ast::PrimitiveType::U8)
                    )
                {
                    let slice_value = self.emit_expression_value(object)?;
                    let BasicValueEnum::StructValue(slice_value) = slice_value else {
                        return Err(CodegenError::with_span(
                            "expected struct value for slice indexing",
                            object.span,
                        ));
                    };
                    let data = self.extract_field(slice_value, 0, "slice.data")?;
                    return self.emit_byte_index(data, index, ["slice.index", "slice.byte"]);
                }
                // str is a byte pointer: s[i] loads the i-th byte. A borrowed
                // str addresses the stored pointer, so load it before indexing.
                if let Some(ty) = &object_ty {
                    let mut str_ty = (*ty).clone();
                    let mut borrowed = false;
                    while let ast::TypeKind::Reference(reference) = str_ty.kind.as_ref() {
                        borrowed = true;
                        str_ty = (*reference.inner).clone();
                    }
                    if matches!(
                        str_ty.kind.as_ref(),
                        ast::TypeKind::Primitive(ast::PrimitiveType::Str)
                    ) {
                        let mut base = self.emit_expression_value(object)?;
                        if borrowed {
                            let data = self.reference_data(base, object.span)?;
                            base = self
                                .builder
                                .build_load(
                                    self.context.ptr_type(AddressSpace::default()),
                                    data,
                                    "str.reference",
                                )
                                .map(|v| v.as_basic_value_enum())?;
                        }
                        return self.emit_byte_index(base, index, ["str.index", "str.byte"]);
                    }
                }
                // For non-pointer types (struct, slice), use the trait path (__index_get)
                let method_ident = ast::Identifier {
                    name: "__index_get".to_string(),
                    span: expr.span,
                };
                let result = self.emit_recorded_method_call(
                    &expr.methods,
                    object,
                    &method_ident,
                    &[*index.clone()],
                    false,
                    &expr.span,
                )?;
                result
                    .ok_or_else(|| CodegenError::with_span("__index_get returned void", expr.span))
            }
            ast::ExpressionKind::Slice {
                object,
                start,
                end,
                step: _,
            } => {
                let object_ty = self.resolve_receiver_type(object);
                let i64_ty = self.context.i64_type();

                // Check if the object is a fixed-size Array, str, or Slice
                if let Some(ty) = &object_ty {
                    let mut actual_kind = ty.kind.as_ref();
                    while let ast::TypeKind::Pointer(p) = actual_kind {
                        actual_kind = p.inner.kind.as_ref();
                    }
                    while let ast::TypeKind::Reference(r) = actual_kind {
                        actual_kind = r.inner.kind.as_ref();
                    }

                    // A homogeneous tuple is laid out like an array of its
                    // element type, so it is viewed the same way.
                    let sequence_ty = ast::Type {
                        kind: Box::new(actual_kind.clone()),
                        span: expr.span,
                    };
                    if let Some((element_type, len)) = Type::sequence_view(&sequence_ty) {
                        // A user `__index_get` returns its element by value,
                        // so the view needs a temporary to point into.
                        let place = match self.resolve_lvalue_place(object) {
                            Ok(place) => place,
                            Err(_) => self.spill_owned_temporary(object, ty.clone())?,
                        };
                        let place = self.dereference_reference_place(place, object.span)?;
                        let base_ptr = place.ptr;
                        let elem_ty = self.lower_basic_type(&element_type)?;
                        let len_val = i64_ty.const_int(len as u64, false);
                        return self.emit_slice_construct(
                            base_ptr,
                            elem_ty,
                            &element_type,
                            len_val,
                            start.as_deref(),
                            end.as_deref(),
                            expr.span,
                        );
                    }

                    if matches!(
                        actual_kind,
                        ast::TypeKind::Primitive(ast::PrimitiveType::Str)
                    ) {
                        let base_val = self.emit_expression_value(object)?;
                        let base_val =
                            self.load_reference_value(base_val, ty.clone(), object.span)?;
                        let base_ptr = base_val.into_pointer_value();
                        let elem_ty = self.context.i8_type().as_basic_type_enum();
                        let len_val = self.emit_strlen(base_ptr, expr.span)?.into_int_value();
                        let elem_ast_ty = ast::Type {
                            kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::U8)),
                            span: expr.span,
                        };
                        return self.emit_slice_construct(
                            base_ptr,
                            elem_ty,
                            &elem_ast_ty,
                            len_val,
                            start.as_deref(),
                            end.as_deref(),
                            expr.span,
                        );
                    }

                    if let ast::TypeKind::Slice(slice) = actual_kind {
                        let slice_val = self.emit_expression_value(object)?;
                        let slice_val =
                            self.load_reference_value(slice_val, ty.clone(), object.span)?;
                        let slice_struct = slice_val.into_struct_value();
                        let base_ptr = self
                            .extract_field(slice_struct, 0, "slice.ptr")?
                            .into_pointer_value();
                        let len_val = self
                            .extract_field(slice_struct, 1, "slice.len")?
                            .into_int_value();
                        let elem_ty = self.lower_basic_type(&slice.element_type)?;
                        return self.emit_slice_construct(
                            base_ptr,
                            elem_ty,
                            &slice.element_type,
                            len_val,
                            start.as_deref(),
                            end.as_deref(),
                            expr.span,
                        );
                    }
                }

                // Generic / Struct / Slice method call path (__slice_get)
                let bound = |bound: &Option<Box<ast::Expression>>, default: i128| match bound {
                    Some(bound) => (**bound).clone(),
                    None => synthetic(
                        ast::ExpressionKind::Literal(ast::Literal::Integer(default)),
                        expr.span,
                    ),
                };
                let start_arg = bound(start, 0);
                let end_arg = bound(end, i64::MAX as i128);

                let method_ident = ast::Identifier {
                    name: "__slice_get".to_string(),
                    span: expr.span,
                };
                let result = self.emit_recorded_method_call(
                    &expr.methods,
                    object,
                    &method_ident,
                    &[start_arg, end_arg],
                    false,
                    &expr.span,
                )?;
                result
                    .ok_or_else(|| CodegenError::with_span("__slice_get returned void", expr.span))
            }
            ast::ExpressionKind::Reference { expression, .. } => {
                let place = if matches!(
                    expression.kind.as_ref(),
                    ast::ExpressionKind::Call { .. } | ast::ExpressionKind::MethodCall { .. }
                ) {
                    let ty = self.resolve_argument_type(expression).ok_or_else(|| {
                        CodegenError::with_span(
                            crate::diagnostics::messages::reference_state_unavailable(),
                            expression.span,
                        )
                    })?;
                    self.spill_owned_temporary(expression, ty)?
                } else {
                    self.resolve_lvalue_place(expression)?
                };
                if super::symbols::refers_to_reference(expr) {
                    return self.build_reference(place.ptr, self.initialized_reference_state());
                }
                // Taking the reference slot's address would change the
                // referent. Reborrows preserve the stored address and node.
                let volatile = self.lvalue_is_volatile(expression);
                self.reference_to_place(place, expr.span, volatile)
            }
            ast::ExpressionKind::MacroCall { name, args } => {
                if let Some(result) =
                    crate::builtin_macros::handle_codegen(&name.name, self, expr, args)
                {
                    return result;
                }
                Err(CodegenError::with_span(
                    crate::diagnostics::messages::unknown_builtin_macro(&name.name, ""),
                    expr.span,
                ))
            }
            ast::ExpressionKind::ForIn { .. } => Err(CodegenError::with_span(
                "for-in loop cannot be used as a value expression",
                expr.span,
            )),
            ast::ExpressionKind::Move(inner) => {
                if self.owner_place(inner)?.is_none() {
                    let place = self.resolve_lvalue_place(inner)?;
                    let value_type = self.lower_basic_type(&place.ty)?;
                    let value = self.load_place(inner, value_type, place.ptr, "move.value")?;
                    if let Some(state) = place.state {
                        self.move_borrowed_place(place.ptr, &place.ty, state, inner.span)?;
                    }
                    // Match payload bindings can still carry a legacy drop flag.
                    self.clear_drop_flag_of(inner)?;
                    return Ok(value);
                }
                let mut value = self.emit_expression_value(inner)?;
                let ty = self.resolve_argument_type(inner);
                self.load_moved_array(&mut value, ty.as_ref())?;
                if let ast::ExpressionKind::Identifier(ident) = inner.kind.as_ref() {
                    self.clear_binding_flags(&ident.name)?;
                } else if let Some((root_name, path)) = self.lvalue_root_and_path(inner) {
                    self.clear_field_flags_for_path(&root_name, &path)?;
                }
                Ok(value)
            }
            ast::ExpressionKind::Comptime(inner) => self.emit_expression_value(inner),
            ast::ExpressionKind::Launch(_) => self.emit_launch_expression(expr),
            ast::ExpressionKind::Wait(_) => self.emit_wait_expression(expr),
            ast::ExpressionKind::Asm {
                code,
                inputs,
                clobbers,
            } => self.emit_asm_expression(code, inputs, clobbers, &expr.span),
            ast::ExpressionKind::EnumVariant {
                path,
                variant,
                fields,
            } => {
                let enum_name = if path.len() == 1 {
                    &path[0].name
                } else {
                    return Err(CodegenError::with_span(
                        "enum type path must be a single name".to_string(),
                        expr.span,
                    ));
                };
                // Try payload enum layout first
                if let Some(struct_ty) = self.enum_payload_layouts.get(enum_name).cloned() {
                    let ptr = self.emit_tagged_enum(struct_ty, enum_name, &variant.name)?;
                    // Store payload values into data field
                    if !fields.is_empty() {
                        let data_ptr =
                            self.builder
                                .build_struct_gep(struct_ty, ptr, 1, "enum.data")?;
                        let payload_types_opt = self
                            .enum_variant_payload_types
                            .get(enum_name)
                            .and_then(|m| m.get(&variant.name))
                            .cloned();
                        if let Some(payload_types) = payload_types_opt {
                            let offsets = self.enum_payload_field_offsets(&payload_types)?;
                            for ((field, payload_type), offset) in
                                fields.iter().zip(&payload_types).zip(offsets)
                            {
                                let target = self.lower_basic_type(payload_type)?;
                                let field_ptr = self.enum_payload_field_ptr(data_ptr, offset)?;
                                let value = self.emit_expression_value(field)?;
                                let value = self.sanitize_escaping_value(value, payload_type, field.span)?;
                                self.store_enum_payload(field_ptr, value, target, field.span)?;
                            }
                        }
                    }
                    self.load_stable_value(struct_ty.as_basic_type_enum(), ptr, enum_name)
                        .map_err(|e| CodegenError::new(format!("failed to load enum: {e}")))
                } else {
                    // Unit variant — fall back to integer constant
                    if let Some(val) = self.enum_member_constant(enum_name, &variant.name) {
                        Ok(val)
                    } else {
                        Err(CodegenError::with_span(
                            format!("unknown enum variant '{}::{}'", enum_name, variant.name),
                            expr.span,
                        ))
                    }
                }
            }
            ast::ExpressionKind::Block(block) => self.emit_block_value(block),
            _ => Err(CodegenError::with_span(
                format!(
                    "expression kind is not supported in LLVM IR codegen yet: {:?}",
                    expr.kind
                ),
                expr.span,
            )),
        }
    }

    fn emit_strlen(
        &mut self,
        data: PointerValue<'ctx>,
        span: Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let pointer_ty = self.context.ptr_type(AddressSpace::default());
        let strlen_ty = self.context.i64_type().fn_type(&[pointer_ty.into()], false);
        let strlen_fn = self
            .module
            .get_function("strlen")
            .unwrap_or_else(|| self.module.add_function("strlen", strlen_ty, None));
        self.builder
            .build_call(strlen_fn, &[data.into()], "str.len")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::with_span("strlen returned void", span))
    }

    /// Loads byte `index` of the buffer at `data`, naming the address and load `names`.
    fn emit_byte_index(
        &mut self,
        data: BasicValueEnum<'ctx>,
        index: &ast::Expression,
        [address, load]: [&str; 2],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let value = self.emit_expression_value(index)?.into_int_value();
        let index = self.pointer_offset(index, value)?;
        let byte_ty = self.context.i8_type();
        let ptr = unsafe {
            self.builder
                .build_gep(byte_ty, data.into_pointer_value(), &[index], address)?
        };
        Ok(self.builder.build_load(byte_ty, ptr, load)?)
    }

    fn cast_slice_bound_to_i64(
        &mut self,
        expr: &ast::Expression,
        value: IntValue<'ctx>,
        span: Span,
        name: &str,
    ) -> CodegenResult<IntValue<'ctx>> {
        let i64_ty = self.context.i64_type();
        let source_ty = value.get_type();
        let width = source_ty.get_bit_width();
        let is_unsigned = self.expression_is_unsigned(expr);

        if width < 64 {
            return if is_unsigned {
                self.builder
                    .build_int_z_extend_or_bit_cast(value, i64_ty, name)
            } else {
                self.builder
                    .build_int_s_extend_or_bit_cast(value, i64_ty, name)
            }
            .map_err(|e| CodegenError::with_span(e.to_string(), span));
        }

        if width == 64 {
            if !is_unsigned {
                return Ok(value);
            }
            let max_i64 = i64_ty.const_int(i64::MAX as u64, false);
            let above = self.builder.build_int_compare(
                IntPredicate::UGT,
                value,
                max_i64,
                "slice.bound.above_i64",
            )?;
            return self
                .builder
                .build_select(above, max_i64, value, name)
                .map(|value| value.into_int_value())
                .map_err(|e| CodegenError::with_span(e.to_string(), span));
        }

        let max_i64 = source_ty.const_int(i64::MAX as u64, false);
        let high_predicate = if is_unsigned {
            IntPredicate::UGT
        } else {
            IntPredicate::SGT
        };
        let above = self.builder.build_int_compare(
            high_predicate,
            value,
            max_i64,
            "slice.bound.above_i64",
        )?;
        let mut clamped = self
            .builder
            .build_select(above, max_i64, value, "slice.bound.clamp_high")
            .map(|value| value.into_int_value())?;
        if !is_unsigned {
            let min_i64 = source_ty.const_int(0x8000_0000_0000_0000, true);
            let below = self.builder.build_int_compare(
                IntPredicate::SLT,
                clamped,
                min_i64,
                "slice.bound.below_i64",
            )?;
            clamped = self
                .builder
                .build_select(below, min_i64, clamped, "slice.bound.clamp_low")
                .map(|value| value.into_int_value())?;
        }
        self.builder
            .build_int_truncate(clamped, i64_ty, name)
            .map_err(|e| CodegenError::with_span(e.to_string(), span))
    }

    /// Counts a negative `bound` from the end, then clamps it to `0..=len`.
    fn clamp_slice_bound(
        &self,
        bound: IntValue<'ctx>,
        len: IntValue<'ctx>,
        [is_neg, adj, eff, lt_zero, clamp_low, gt_len, last]: [&str; 7],
    ) -> CodegenResult<IntValue<'ctx>> {
        let zero = self.context.i64_type().const_zero();
        let compare = |predicate, left, right, name| {
            self.builder.build_int_compare(predicate, left, right, name)
        };
        let select = |condition, then, other, name| {
            self.builder
                .build_select::<IntValue<'ctx>, _>(condition, then, other, name)
                .map(|value| value.into_int_value())
        };
        let negative = compare(IntPredicate::SLT, bound, zero, is_neg)?;
        let adjusted = self.builder.build_int_add(bound, len, adj)?;
        let effective = select(negative, adjusted, bound, eff)?;
        let below = compare(IntPredicate::SLT, effective, zero, lt_zero)?;
        let low = select(below, zero, effective, clamp_low)?;
        let above = compare(IntPredicate::SGT, low, len, gt_len)?;
        Ok(select(above, len, low, last)?)
    }

    fn emit_slice_construct(
        &mut self,
        base_ptr: PointerValue<'ctx>,
        elem_ty: BasicTypeEnum<'ctx>,
        elem_ast_ty: &ast::Type,
        len_val: IntValue<'ctx>,
        start: Option<&ast::Expression>,
        end: Option<&ast::Expression>,
        span: Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let i64_ty = self.context.i64_type();
        let i64_zero = i64_ty.const_zero();

        let start_val = if let Some(s) = start {
            let v = self.emit_expression_value(s)?.into_int_value();
            self.cast_slice_bound_to_i64(s, v, span, "slice.start.cast")?
        } else {
            i64_zero
        };

        let end_val = if let Some(e) = end {
            let v = self.emit_expression_value(e)?.into_int_value();
            self.cast_slice_bound_to_i64(e, v, span, "slice.end.cast")?
        } else {
            len_val
        };

        // Python-style clamping:
        let final_start = self.clamp_slice_bound(
            start_val,
            len_val,
            [
                "start.is_neg",
                "start.adj",
                "start.eff",
                "start.lt_zero",
                "start.clamp_low",
                "start.gt_len",
                "start.final",
            ],
        )?;
        let final_end = self.clamp_slice_bound(
            end_val,
            len_val,
            [
                "end.is_neg",
                "end.adj",
                "end.eff",
                "end.lt_zero",
                "end.clamp_low",
                "end.gt_len",
                "end.final",
            ],
        )?;

        let raw_len = self
            .builder
            .build_int_sub(final_end, final_start, "slice.raw_len")?;
        let len_is_neg = self.builder.build_int_compare(
            IntPredicate::SLT,
            raw_len,
            i64_zero,
            "slice.len_neg",
        )?;
        let final_len = self
            .builder
            .build_select(len_is_neg, i64_zero, raw_len, "slice.len")?
            .into_int_value();

        let elem_ptr = unsafe {
            self.builder
                .build_gep(elem_ty, base_ptr, &[final_start], "slice.ptr")?
        };

        let slice_named = ast::NamedType {
            path: vec![ast::Identifier {
                name: "Slice".to_string(),
                span,
            }],
            generics: Some(vec![elem_ast_ty.clone()]),
        };
        let slice_struct_ty = self.ensure_named_struct_type(&slice_named)?;
        let undef_struct = slice_struct_ty.get_undef();
        let s1 = self
            .builder
            .build_insert_value(undef_struct, elem_ptr, 0, "slice.s1")?;
        let s2 = self
            .builder
            .build_insert_value(s1, final_len, 1, "slice.s2")?;
        Ok(s2.as_basic_value_enum())
    }

    pub(crate) fn emit_enum_construction_impl(
        &mut self,
        enum_ident: &ast::Identifier,
        variant: &ast::Identifier,
        arguments: &[ast::Expression],
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let enum_name = &enum_ident.name;
        if let Some(struct_ty) = self.enum_payload_layouts.get(enum_name).copied() {
            let ptr = self.emit_tagged_enum(struct_ty, enum_name, &variant.name)?;
            if !arguments.is_empty() {
                let data_ptr = self
                    .builder
                    .build_struct_gep(struct_ty, ptr, 1, "enum.data")?;
                let payload_types_opt = self
                    .enum_variant_payload_types
                    .get(enum_name)
                    .and_then(|m| m.get(&variant.name))
                    .cloned();
                if let Some(payload_types) = payload_types_opt {
                    let offsets = self.enum_payload_field_offsets(&payload_types)?;
                    for ((arg, payload_type), offset) in
                        arguments.iter().zip(&payload_types).zip(offsets)
                    {
                        let target = self.lower_basic_type(payload_type)?;
                        let field_ptr = self.enum_payload_field_ptr(data_ptr, offset)?;
                        let value = self.emit_value_with_target(arg, Some(payload_type))?;
                        let value = self.sanitize_escaping_value(value, payload_type, arg.span)?;
                        if self.type_needs_drop_glue(payload_type, &mut Vec::new())? {
                            self.clear_drop_flag_of(arg)?;
                        }
                        self.store_enum_payload(field_ptr, value, target, arg.span)?;
                    }
                } else if arguments.len() == 1 {
                    let val = self.emit_expression_value(&arguments[0])?;
                    self.clear_drop_flag_of(&arguments[0])?;
                    let val_ptr = self.builder.build_pointer_cast(
                        data_ptr,
                        self.context.ptr_type(AddressSpace::default()),
                        "enum.val.cast",
                    )?;
                    self.store_value(val_ptr, val)?;
                }
            }
            self.load_stable_value(struct_ty.as_basic_type_enum(), ptr, enum_name)
                .map_err(|e| CodegenError::new(format!("failed to load enum: {e}")))
        } else {
            if let Some(val) = self.enum_member_constant(enum_name, &variant.name) {
                Ok(val)
            } else {
                Err(CodegenError::with_span(
                    format!("unknown enum variant '{}::{}'", enum_name, variant.name),
                    *span,
                ))
            }
        }
    }

    /// A zeroed stack slot for an enum with payloads, holding `variant`'s tag.
    fn emit_tagged_enum(
        &mut self,
        struct_ty: inkwell::types::StructType<'ctx>,
        enum_name: &str,
        variant: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let function = self.insertion_function()?;
        let ptr = self.create_entry_alloca(function, enum_name, struct_ty.into())?;
        self.store_value(ptr, struct_ty.const_zero())?;
        if let Some(tag_value) = self
            .enum_variants
            .get(enum_name)
            .and_then(|variants| variants.get(variant))
        {
            let tag = self.context.i16_type().const_int(*tag_value as u64, false);
            let tag_ptr = self
                .builder
                .build_struct_gep(struct_ty, ptr, 0, "enum.tag")?;
            self.builder.build_store(tag_ptr, tag)?;
        }
        Ok(ptr)
    }

    fn enum_payload_field_ptr(
        &self,
        data: PointerValue<'ctx>,
        offset: u64,
    ) -> CodegenResult<PointerValue<'ctx>> {
        if offset == 0 {
            return Ok(data);
        }
        let offset = self.context.i32_type().const_int(offset, false);
        Ok(unsafe {
            self.builder
                .build_gep(self.context.i8_type(), data, &[offset], "enum.field.gep")?
        })
    }

    fn store_enum_payload(
        &mut self,
        field_ptr: PointerValue<'ctx>,
        mut value: BasicValueEnum<'ctx>,
        target: BasicTypeEnum<'ctx>,
        span: Span,
    ) -> CodegenResult<()> {
        if value.get_type() != target && !value.is_struct_value() && !target.is_struct_type() {
            value = self.cast_value_to_basic_type(value, target, &span)?;
        }
        let value_ptr = self.builder.build_pointer_cast(
            field_ptr,
            self.context.ptr_type(AddressSpace::default()),
            "enum.val.cast",
        )?;
        Ok(self.store_value(value_ptr, value)?)
    }

    /// True when the asm blob invokes the `syscall` instruction (word match so
    /// register names like "nosyscall" don't trigger it).
    fn normalized_asm_contains_syscall(code: &str) -> bool {
        let lower = code.to_ascii_lowercase();
        lower
            .split(|c: char| !c.is_ascii_alphanumeric())
            .any(|word| word == "syscall")
    }

    pub(crate) fn emit_asm_expression(
        &mut self,
        code: &str,
        inputs: &[ast::Expression],
        clobbers: &[String],
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        // asm() is lowered with a fixed register model shaped like the Linux
        // syscall convention of the target architecture:
        //   x86_64:  inputs {rax},{rdi},{rsi},{rdx},{r10},{r8},{r9}; result {rax};
        //            rcx/r11 always clobbered.
        //   aarch64: inputs {x8},{x0},{x1},{x2},{x3},{x4},{x5}; result {x0}.
        // The first input is the syscall number on both. On Windows the
        // x86_64 model works for ordinary blobs (memcpy-style SIMD, cpuid, rbp
        // reads): rdi/rsi are nonvolatile on
        // Win64, so they are implicitly added as clobbers — LLVM then spills
        // and restores any live values around the asm. User-mode `syscall`
        // has no stable contract on Windows (WoW64 breaks it) and is rejected.
        let triple = self
            .module
            .get_triple()
            .as_str()
            .to_str()
            .unwrap_or("")
            .to_string();
        let is_windows = crate::codegen::abi::target_is_windows(Some(&triple));
        // WebAssembly has no registers, no x86 instruction set, and the fixed
        // register model below cannot be expressed — mirror the asm()-on-
        // windows `syscall` policy and reject every asm() at compile time
        // rather than letting LLVM crash or silently mis-lower the blob.
        if crate::codegen::abi::target_is_wasm(Some(&triple)) {
            return Err(CodegenError::with_span(
                "inline asm() is not supported on WebAssembly targets: wasm has no registers or x86 instructions — use the std.sys.wasi imports or @wasm_memory_size/@wasm_memory_grow builtins instead",
                *span,
            ));
        }
        if is_windows && Self::normalized_asm_contains_syscall(code) {
            return Err(CodegenError::with_span(
                "inline asm(): the `syscall` instruction is not available to user mode on Windows targets (no stable syscall contract; WoW64 breaks it) — use the std.sys.os API instead (docs/windows-port.md)",
                *span,
            ));
        }
        let arch = triple.split('-').next().unwrap_or_default();
        let (result_reg, input_regs, fixed_clobbers): (&str, [&str; 7], &str) = match arch {
            "x86_64" | "amd64" => (
                "{rax}",
                ["{rax}", "{rdi}", "{rsi}", "{rdx}", "{r10}", "{r8}", "{r9}"],
                ",~{rcx},~{r11}",
            ),
            "aarch64" | "arm64" => (
                "{x0}",
                ["{x8}", "{x0}", "{x1}", "{x2}", "{x3}", "{x4}", "{x5}"],
                "",
            ),
            _ => {
                return Err(CodegenError::with_span(
                    crate::diagnostics::messages::asm_unsupported_arch(&triple),
                    *span,
                ));
            }
        };
        // One syscall-number register plus six argument registers.
        if inputs.len() > input_regs.len() {
            return Err(CodegenError::with_span(
                format!(
                    "inline asm with {} input(s) unsupported: the asm register model has 1 result register ({result_reg}) and {} input registers at most",
                    inputs.len(),
                    input_regs.len()
                ),
                *span,
            ));
        }

        let i64_ty = self.context.i64_type();

        // 1. Evaluate and cast all input expressions to i64
        let mut args: Vec<BasicMetadataValueEnum<'ctx>> = Vec::with_capacity(inputs.len());
        for input in inputs {
            let value = self.emit_expression_value(input)?;
            let i64_ty_ast = ast::Type {
                kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::I64)),
                span: *span,
            };
            let i64_val = self.cast_expr_to_ast_type(value, Some(input), &i64_ty_ast, span)?;
            args.push(BasicMetadataValueEnum::from(i64_val));
        }

        // 2. Build the constraint string: the result register, the inputs in
        // order, the architecture's fixed clobbers, then any caller-supplied
        // clobbers (e.g. "rbx", "rdx" for `cpuid`).
        let mut constraints = format!("={result_reg}");
        for reg in input_regs.iter().take(inputs.len()) {
            constraints.push(',');
            constraints.push_str(reg);
        }
        constraints.push_str(fixed_clobbers);
        if is_windows {
            // Win64 nonvolatiles among the fixed input registers: the blob is
            // free to destroy them; listing them as clobbers makes LLVM spill
            // and restore live values (they must be preserved per the ABI).
            constraints.push_str(",~{rdi},~{rsi}");
        }
        for clobber in clobbers {
            let name = clobber.trim();
            if name.is_empty() {
                continue;
            }
            let name = name.strip_prefix('%').unwrap_or(name);
            let named = format!("~{{{name}}}");
            if !constraints.contains(&named) {
                constraints.push(',');
                constraints.push_str(&named);
            }
        }

        // 3. Build LLVM function type: i64(i64, i64, ...)
        let param_types: Vec<BasicMetadataTypeEnum<'ctx>> = (0..inputs.len())
            .map(|_| BasicMetadataTypeEnum::from(i64_ty.as_basic_type_enum()))
            .collect();
        let fn_type = i64_ty.fn_type(&param_types, false);

        // 4. Create inline asm pointer with normalized lines
        let normalized_code: String = if code.contains('\n') {
            code.lines()
                .map(|l| l.trim())
                .filter(|l| !l.is_empty())
                .collect::<Vec<_>>()
                .join("\n\t")
        } else {
            code.to_string()
        };

        let asm_fn = self.context.create_inline_asm(
            fn_type,
            normalized_code,
            constraints,
            true,  // sideeffects: syscall has side effects
            false, // alignstack: false (syscall ABI doesn't require aligned stack)
            None,  // dialect: ATT (default)
            false, // can_throw: false (syscalls don't throw C++ exceptions)
        );

        // 5. Call the inline asm via indirect call
        let call = self
            .builder
            .build_indirect_call(fn_type, asm_fn, &args, "asm_result")?;

        // 6. Extract the i64 return value
        call.try_as_basic_value().basic().ok_or_else(|| {
            CodegenError::with_span("inline asm returned void, expected i64".to_string(), *span)
        })
    }

    pub(crate) fn emit_struct_literal_value(
        &mut self,
        path: &[ast::Identifier],
        fields: &[ast::FieldInit],
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let struct_name = Self::path_name(path);
        let struct_ty = *self.struct_types.get(&struct_name).ok_or_else(|| {
            CodegenError::with_span(format!("unknown struct type `{struct_name}`"), *span)
        })?;

        if struct_ty.is_opaque() {
            return Err(CodegenError::with_span(
                format!("struct `{struct_name}` is not fully defined yet"),
                *span,
            ));
        }

        let declared_fields = self.declared_struct_fields(&struct_name, *span)?;

        let mut provided_by_name: HashMap<String, &ast::FieldInit> = HashMap::default();
        for field in fields {
            if provided_by_name
                .insert(field.name.name.clone(), field)
                .is_some()
            {
                return Err(CodegenError::with_span(
                    format!("duplicate field `{}` in struct literal", field.name.name),
                    field.name.span,
                ));
            }
        }

        for field in fields {
            if !declared_fields
                .iter()
                .any(|(name, _)| name == &field.name.name)
            {
                return Err(CodegenError::with_span(
                    format!("unknown field `{}` on `{struct_name}`", field.name.name),
                    field.name.span,
                ));
            }
        }

        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for struct literal"))?;
        let temp =
            self.create_entry_alloca(function, "struct.lit.tmp", struct_ty.as_basic_type_enum())?;
        for (index, (field_name, _field_ty)) in declared_fields.iter().enumerate() {
            let Some(field_init) = provided_by_name.get(field_name) else {
                return Err(CodegenError::with_span(
                    format!("missing field `{field_name}` in struct literal"),
                    *span,
                ));
            };
            let field_value = self.emit_expression_value(&field_init.value)?;
            self.transfer_owner_value(&field_init.value)?;
            let llvm_field_ty =
                struct_ty
                    .get_field_type_at_index(index as u32)
                    .ok_or_else(|| {
                        CodegenError::with_span(
                            format!("missing LLVM field type for `{field_name}`"),
                            field_init.name.span,
                        )
                    })?;
            let field_value =
                self.cast_value_to_basic_type(field_value, llvm_field_ty, &field_init.value.span)?;
            let field_ptr =
                self.builder
                    .build_struct_gep(struct_ty, temp, index as u32, "struct.lit.ptr")?;
            self.store_value(field_ptr, field_value)?;
        }
        self.load_value(struct_ty.as_basic_type_enum(), temp, "struct.lit.value")
            .map_err(|e| {
                CodegenError::with_span(format!("failed to load struct literal: {e}"), *span)
            })
    }

    pub(crate) fn emit_array_literal_value(
        &mut self,
        items: &[ast::Expression],
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if items.is_empty() {
            return Err(CodegenError::with_span(
                "array literal cannot be empty without type context",
                *span,
            ));
        }

        let first = self.emit_expression_value(&items[0])?;
        self.transfer_owner_value(&items[0])?;
        let element_ty = first.get_type();
        let mut values = vec![first];
        for item in &items[1..] {
            let value = self.emit_expression_value(item)?;
            self.transfer_owner_value(item)?;
            if value.get_type() != element_ty {
                return Err(CodegenError::with_span(
                    "array literal elements must have the same type",
                    item.span,
                ));
            }
            values.push(value);
        }

        // Emit as a Slice<T> struct: { T* data; i64 len; }
        let n = values.len() as u32;

        // Allocate a stack buffer for the elements
        let array_llvm_ty = element_ty.array_type(n);
        let alloca = self.builder.build_alloca(array_llvm_ty, "arr.lit.buf")?;

        // Store each element
        for (index, value) in values.iter().enumerate() {
            let indices = [
                self.context.i32_type().const_zero(),
                self.context.i32_type().const_int(index as u64, false),
            ];
            let ptr = unsafe {
                self.builder
                    .build_in_bounds_gep(array_llvm_ty, alloca, &indices, "arr.lit.ptr")
            }?;
            self.store_value(ptr, *value)?;
        }

        // Build the Slice struct value
        let ptr_ty = self.context.ptr_type(AddressSpace::default());
        let i64_ty = self.context.i64_type();
        let slice_ty = self.context.struct_type(
            &[ptr_ty.as_basic_type_enum(), i64_ty.as_basic_type_enum()],
            false,
        );
        let mut slice = slice_ty.get_undef();

        // Field 0: data pointer
        let data_ptr = alloca.as_basic_value_enum();
        slice = self
            .builder
            .build_insert_value(slice, data_ptr, 0, "slice.data")?
            .into_struct_value();

        // Field 1: length
        let len = i64_ty.const_int(values.len() as u64, false);
        slice = self
            .builder
            .build_insert_value(slice, len.as_basic_value_enum(), 1, "slice.len")?
            .into_struct_value();

        Ok(slice.as_basic_value_enum())
    }

    pub(crate) fn emit_tuple_literal_value(
        &mut self,
        items: &[ast::Expression],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let mut values = Vec::with_capacity(items.len());
        let mut field_types = Vec::with_capacity(items.len());
        for item in items {
            let mut value = self.emit_expression_value(item)?;
            // A named array decays to a pointer; the tuple holds the array.
            let item_ty = self.resolve_argument_type(item);
            self.load_moved_array(&mut value, item_ty.as_ref())?;
            // Literals are emitted wide; the tuple has their checked types.
            if let Some(ty) = item
                .ty
                .get()
                .filter(|_| value.is_int_value() || value.is_float_value())
            {
                value = self.convert_arm(value, Some(item), Some(&ty))?;
            }
            self.transfer_owner_value(item)?;
            field_types.push(value.get_type());
            values.push(value);
        }

        let tuple_ty = self.context.struct_type(&field_types, false);
        let mut aggregate = tuple_ty.get_undef();
        for (index, value) in values.iter().enumerate() {
            aggregate = self
                .builder
                .build_insert_value(aggregate, *value, index as u32, "tuple.lit.ins")?
                .into_struct_value();
        }

        Ok(aggregate.as_basic_value_enum())
    }

    /// Builds a tuple of `types` from one element expression each.
    fn emit_typed_tuple<'a>(
        &mut self,
        types: &[ast::Type],
        elements: impl Iterator<Item = CodegenResult<&'a ast::Expression>>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let field_types = self.lower_basic_types(types)?;
        let mut aggregate = self.context.struct_type(&field_types, false).get_undef();
        for (index, element) in elements.enumerate() {
            let element = element?;
            let value = self.emit_initializer_element(element, &types[index])?;
            let value = self.cast_value_to_basic_type(value, field_types[index], &element.span)?;
            aggregate = self
                .builder
                .build_insert_value(aggregate, value, index as u32, "init.tuple.ins")?
                .into_struct_value();
        }
        Ok(aggregate.as_basic_value_enum())
    }

    fn lower_basic_types(
        &mut self,
        types: &[ast::Type],
    ) -> CodegenResult<Vec<BasicTypeEnum<'ctx>>> {
        types.iter().map(|ty| self.lower_basic_type(ty)).collect()
    }

    /// Emits one initializer element. An element taken from an owned place
    /// moves out of it before the next element runs, matching the order in
    /// which the move checker records the transfer.
    fn emit_initializer_element(
        &mut self,
        element: &ast::Expression,
        element_type: &ast::Type,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let value = self.emit_expression_value_for_expected(element, element_type)?;
        self.transfer_owner_value(element)?;
        Ok(value)
    }

    /// Builds `{ ... }` for `target_type`.
    pub(crate) fn emit_typed_initializer_value(
        &mut self,
        items: &[ast::InitializerItem],
        target_type: &ast::Type,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        match target_type.kind.as_ref() {
            ast::TypeKind::Named(named) => {
                let struct_name = Self::named_type_key(named);
                let struct_ty = self.ensure_named_struct_type(named)?;
                let declared_fields = self.declared_struct_fields(&struct_name, *span)?;

                let function = self.current_fn.ok_or_else(|| {
                    CodegenError::new("no active function for struct initializer")
                })?;
                let temp = self.create_entry_alloca(
                    function,
                    "init.struct.tmp",
                    struct_ty.as_basic_type_enum(),
                )?;
                let named_mode = items
                    .iter()
                    .any(|item| matches!(item, ast::InitializerItem::Field { .. }));

                if named_mode {
                    let by_name = Self::named_initializer_fields(
                        items,
                        "cannot mix positional/indexed items with named struct initializer",
                        span,
                    )?;

                    for (index, (field_name, field_ty)) in declared_fields.iter().enumerate() {
                        let Some(value_expr) = by_name.get(field_name) else {
                            return Err(CodegenError::with_span(
                                format!("missing field `{field_name}` in initializer"),
                                *span,
                            ));
                        };
                        let value = self.emit_initializer_element(value_expr, field_ty)?;
                        let llvm_field_ty = struct_ty
                            .get_field_type_at_index(index as u32)
                            .ok_or_else(|| {
                                CodegenError::with_span(
                                    format!("missing LLVM field type for `{field_name}`"),
                                    value_expr.span,
                                )
                            })?;
                        let value =
                            self.cast_value_to_basic_type(value, llvm_field_ty, &value_expr.span)?;
                        let field_ptr = self.builder.build_struct_gep(
                            struct_ty,
                            temp,
                            index as u32,
                            "init.struct.ptr",
                        )?;
                        self.store_value(field_ptr, value)?;
                    }
                } else if items.is_empty() {
                    // `{}` zeroes every field.
                    self.store_value(temp, struct_ty.const_zero())
                        .map_err(|e| {
                            CodegenError::with_span(format!("failed to zero struct: {e}"), *span)
                        })?;
                } else {
                    if items.len() != declared_fields.len() {
                        return Err(CodegenError::with_span(
                            "positional struct initializer field count mismatch",
                            *span,
                        ));
                    }
                    for (index, item) in items.iter().enumerate() {
                        let ast::InitializerItem::Positional(expr) = item else {
                            return Err(CodegenError::with_span(
                                "struct positional initializer only supports positional items",
                                *span,
                            ));
                        };
                        let (_, field_ty) = declared_fields.get(index).ok_or_else(|| {
                            CodegenError::with_span(
                                format!("missing field metadata at index {index}"),
                                expr.span,
                            )
                        })?;
                        let value = self.emit_initializer_element(expr, field_ty)?;
                        let llvm_field_ty = struct_ty
                            .get_field_type_at_index(index as u32)
                            .ok_or_else(|| {
                                CodegenError::with_span(
                                    format!("missing LLVM field type at index {index}"),
                                    expr.span,
                                )
                            })?;
                        let value =
                            self.cast_value_to_basic_type(value, llvm_field_ty, &expr.span)?;
                        let field_ptr = self.builder.build_struct_gep(
                            struct_ty,
                            temp,
                            index as u32,
                            "init.struct.ptr",
                        )?;
                        self.store_value(field_ptr, value)?;
                    }
                }
                self.load_value(struct_ty.as_basic_type_enum(), temp, "init.struct.value")
                    .map_err(|e| {
                        CodegenError::with_span(
                            format!("failed to load struct initializer: {e}"),
                            *span,
                        )
                    })
            }
            ast::TypeKind::Tuple(types) => {
                if items.len() != types.len() {
                    return Err(CodegenError::with_span(
                        "tuple initializer arity mismatch",
                        *span,
                    ));
                }
                let elements = items.iter().map(|item| match item {
                    ast::InitializerItem::Positional(expr) => Ok(expr),
                    _ => Err(CodegenError::with_span(
                        "tuple initializer only supports positional items",
                        *span,
                    )),
                });
                self.emit_typed_tuple(types, elements)
            }
            ast::TypeKind::Array(array) => {
                let element_llvm_ty = self.lower_basic_type(&array.element_type)?;
                let array_llvm_ty = element_llvm_ty.array_type(array.size as u32);
                let function = self
                    .current_fn
                    .ok_or_else(|| CodegenError::new("no active function for array initializer"))?;
                let temp = self.create_entry_alloca(
                    function,
                    "init.arr.tmp",
                    array_llvm_ty.as_basic_type_enum(),
                )?;

                // Zero-initialize the temp, then overwrite specified positions
                self.store_value(temp, array_llvm_ty.const_zero())?;

                let positional = items
                    .iter()
                    .all(|item| matches!(item, ast::InitializerItem::Positional(_)));

                if positional {
                    // C-style flat initializer for multi-dimensional arrays:
                    // `{1,2,3,4,5,6}` for `[2][3]` lays values out across the
                    // nested shape in row-major order; the temp is zero-filled
                    // first, so partial lists zero-pad automatically.
                    let full_array_ty = || ast::Type {
                        kind: Box::new(ast::TypeKind::Array(array.clone())),
                        span: *span,
                    };
                    let flat_total = Self::array_total_len(&full_array_ty());
                    let flat = matches!(array.element_type.kind.as_ref(), ast::TypeKind::Array(_))
                        && items.len() as i64 != array.size
                        && (items.len() as i64) <= flat_total;
                    if !flat && (items.len() as i64) > array.size {
                        return Err(CodegenError::with_span(
                            format!(
                                "array initializer has {} elements but array size is {}",
                                items.len(),
                                array.size
                            ),
                            *span,
                        ));
                    }
                    let (shape, item_ty, item_llvm_ty) = if flat {
                        let base = Self::innermost_element_type(&full_array_ty()).clone();
                        let base_llvm_ty = self.lower_basic_type(&base)?;
                        (Self::array_shape(&full_array_ty()), base, base_llvm_ty)
                    } else {
                        let item_ty = (*array.element_type).clone();
                        (vec![array.size], item_ty, element_llvm_ty)
                    };
                    for (i, item) in items.iter().enumerate() {
                        let ast::InitializerItem::Positional(expr) = item else {
                            unreachable!("checked all-positional above")
                        };
                        let value = self.emit_initializer_element(expr, &item_ty)?;
                        let value =
                            self.cast_value_to_basic_type(value, item_llvm_ty, &expr.span)?;
                        let mut indices = vec![self.context.i32_type().const_zero()];
                        indices.extend(
                            Self::flat_index_vector(i, &shape)
                                .into_iter()
                                .map(|idx| self.context.i32_type().const_int(idx, false)),
                        );
                        let ptr = unsafe {
                            self.builder.build_in_bounds_gep(
                                array_llvm_ty,
                                temp,
                                &indices,
                                "arr.init.ptr",
                            )
                        }?;
                        self.store_value(ptr, value)?;
                    }
                } else {
                    for (index, value) in Self::designated_elements(items, array.size)? {
                        let element = self.emit_initializer_element(value, &array.element_type)?;
                        let element =
                            self.cast_value_to_basic_type(element, element_llvm_ty, &value.span)?;
                        let i64_ty = self.context.i64_type();
                        let ptr = unsafe {
                            self.builder.build_in_bounds_gep(
                                array_llvm_ty,
                                temp,
                                &[i64_ty.const_zero(), i64_ty.const_int(index as u64, false)],
                                "arr.init.ptr",
                            )
                        }
                        .map_err(|e| {
                            CodegenError::with_span(
                                format!("GEP array initializer: {e}"),
                                value.span,
                            )
                        })?;
                        self.store_value(ptr, element).map_err(|e| {
                            CodegenError::with_span(
                                format!("store array initializer: {e}"),
                                value.span,
                            )
                        })?;
                    }
                }

                self.builder
                    .build_load(array_llvm_ty.as_basic_type_enum(), temp, "init.arr.val")
                    .map_err(|e| {
                        CodegenError::with_span(
                            format!("failed to load array initializer: {e}"),
                            *span,
                        )
                    })
            }
            _ => Err(CodegenError::with_span(
                "initializer is not supported for this target type",
                target_type.span,
            )),
        }
    }

    /// Lowers `expr` where the surrounding construct supplies `target`, such
    /// as a return type or a parameter type. A brace initializer has no type
    /// of its own, so it takes `target`; every other expression lowers as
    /// usual and is left for the caller to cast.
    pub(crate) fn emit_value_with_target(
        &mut self,
        expr: &ast::Expression,
        target: Option<&ast::Type>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if let Some(value) = target.map(|ty| self.borrow_reference_slot(expr, ty)).transpose()?.flatten() {
            return Ok(value);
        }
        match (expr.kind.as_ref(), target) {
            (ast::ExpressionKind::Identifier(id), Some(t))
                if matches!(*t.kind, ast::TypeKind::Array(_))
                    && let Some((ptr, actual)) = self.lookup_storage(&id.name)
                    && Type::from_ast(&actual) == Type::from_ast(t) =>
            {
                let llvm_ty = self.lower_basic_type(t)?;
                self.load_place(expr, llvm_ty, ptr, &id.name)
            }
            (ast::ExpressionKind::Initializer { items }, Some(target)) => {
                self.emit_typed_initializer_value(items, target, &expr.span)
            }
            _ => self.emit_expression_value(expr),
        }
    }

    pub(crate) fn emit_expression_value_for_expected(
        &mut self,
        expr: &ast::Expression,
        expected_type: &ast::Type,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if let ast::ExpressionKind::Initializer { items } = expr.kind.as_ref() {
            self.emit_typed_initializer_value(items, expected_type, &expr.span)
        } else if let ast::ExpressionKind::Tuple(items) = expr.kind.as_ref()
            && let ast::TypeKind::Tuple(types) = expected_type.kind.as_ref()
        {
            if items.len() != types.len() {
                return Err(CodegenError::with_span(
                    "tuple initializer arity mismatch",
                    expr.span,
                ));
            }
            self.emit_typed_tuple(types, items.iter().map(Ok))
        } else {
            let val = self.emit_value_with_target(expr, Some(expected_type))?;
            self.cast_expr_to_ast_type(val, Some(expr), expected_type, &expr.span)
        }
    }

    /// Lowers a block in value position.
    ///
    /// All statements except the last are emitted for side effects. The final
    /// statement must be an expression and becomes the block's result value.
    /// A block that diverges (`return`, `break`, `continue`) yields no value:
    /// the caller sees a terminated insertion block and skips the result, so
    /// a placeholder is returned.
    pub(crate) fn emit_block_value(
        &mut self,
        block: &ast::Block,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        if block.statements.is_empty() {
            return Err(CodegenError::with_span(
                "value-producing block cannot be empty",
                block.span,
            ));
        }

        let has_debug_scope = if let Some(debug) = &mut self.debug {
            let (line, col, _, _) = debug.span_to_line_col(&block.span);
            debug.push_lexical_block(&block.span, line, col)
        } else {
            false
        };

        self.push_scope();
        let diverged = |this: &Self| {
            this.builder
                .get_insert_block()
                .and_then(|bb| bb.get_terminator())
                .is_some()
        };
        let mut value = None;
        for (index, statement) in block.statements.iter().enumerate() {
            let is_last = index + 1 == block.statements.len();
            match &statement.kind {
                ast::StatementKind::Expression(expr) if is_last => {
                    let yielded = self.emit_expression_value(expr)?;
                    if !diverged(self) {
                        self.clear_yielded_value_flags(expr)?;
                        // Locals and temporaries of this block drop here,
                        // except the yielded value; popping the scope alone
                        // would leak them.
                        self.emit_defers(1)?;
                        value = Some(yielded);
                    }
                }
                _ => {
                    self.generate_statement(statement)?;
                    if is_last && !diverged(self) {
                        self.pop_scope();
                        if has_debug_scope && let Some(debug) = &mut self.debug {
                            debug.pop_lexical_block();
                        }
                        return Err(CodegenError::with_span(
                            "value-producing block must end with an expression",
                            statement.span,
                        ));
                    }
                }
            }
            if diverged(self) {
                break;
            }
        }
        self.pop_scope();

        if has_debug_scope && let Some(debug) = &mut self.debug {
            debug.pop_lexical_block();
        }

        // Control already left through the terminator; nothing reads this.
        Ok(value.unwrap_or_else(|| self.context.i8_type().get_undef().as_basic_value_enum()))
    }

    /// Releases one element of a yielded aggregate. A name the checker
    /// recorded as moved there already left when the aggregate was built,
    /// so a later element that reinitializes it keeps its new value.
    fn clear_yielded_element(&mut self, element: &ast::Expression) -> CodegenResult<()> {
        // A place whose move was already recorded while the aggregate was
        // built has left its owner; a later element may have refilled it,
        // and clearing it again would leak the replacement.
        if matches!(
            element.kind.as_ref(),
            ast::ExpressionKind::Identifier(_)
                | ast::ExpressionKind::FieldAccess { .. }
                | ast::ExpressionKind::Index { .. }
        ) && self.records_move(element)
        {
            return Ok(());
        }
        self.clear_yielded_value_flags(element)
    }

    fn clear_yielded_value_flags(&mut self, expression: &ast::Expression) -> CodegenResult<()> {
        if let ast::ExpressionKind::Identifier(ident) = expression.kind.as_ref() {
            self.clear_binding_flags(&ident.name)?;
        } else {
            match expression.kind.as_ref() {
                ast::ExpressionKind::Tuple(items)
                | ast::ExpressionKind::EnumVariant { fields: items, .. } => {
                    for item in items {
                        self.clear_yielded_element(item)?;
                    }
                }
                ast::ExpressionKind::StructLiteral { fields, .. } => {
                    for field in fields {
                        self.clear_yielded_element(&field.value)?;
                    }
                }
                ast::ExpressionKind::Initializer { items } => {
                    for item in items {
                        let (ast::InitializerItem::Positional(value)
                        | ast::InitializerItem::Field { value, .. }
                        | ast::InitializerItem::Index { value, .. }) = item;
                        self.clear_yielded_element(value)?;
                    }
                }
                // A yielded field or element leaves its owner before the
                // block's cleanup runs, so the owner does not drop it. A
                // Copy value is only read: its owner stays whole and still
                // runs its own Drop.
                ast::ExpressionKind::FieldAccess { .. } | ast::ExpressionKind::Index { .. } => {
                    let yielded_ty =
                        self.lvalue_root_and_path(expression)
                            .and_then(|(root, path)| {
                                let var = self.lookup_variable(&root)?;
                                self.field_type_at_path(&var.ty, &path).ok()
                            });
                    let owned = match yielded_ty {
                        Some(ty) => self.type_needs_drop_glue(&ty, &mut Vec::new())?,
                        None => true,
                    };
                    if owned {
                        self.transition_owner_expr(expression, false)?;
                        self.clear_drop_flag_of(expression)?;
                    }
                }
                _ => {}
            }
        }
        Ok(())
    }

    /// Converts the number that `arm` yields to `result`, the checker's type for
    /// the whole expression, as an assignment would. Other values, and arms that
    /// already left the expression, stay as they are.
    fn convert_arm(
        &mut self,
        mut value: BasicValueEnum<'ctx>,
        arm: Option<&ast::Expression>,
        result: Option<&ast::Type>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let (Some(arm), Some(result)) = (arm, result) else {
            return Ok(value);
        };
        let left = self
            .builder
            .get_insert_block()
            .is_some_and(|bb| bb.get_terminator().is_some());
        if !left {
            // A named array decays to a pointer, but the join holds the array itself.
            self.load_moved_array(&mut value, Some(result))?;
        }
        let is_number = |ty: BasicTypeEnum| ty.is_int_type() || ty.is_float_type();
        if left
            || !matches!(result.kind.as_ref(), ast::TypeKind::Primitive(p) if *p != ast::PrimitiveType::Void)
            || !is_number(value.get_type())
            || !is_number(self.lower_basic_type(result)?)
        {
            return Ok(value);
        }
        self.cast_expr_to_ast_type(value, Some(arm), result, &arm.span)
    }

    /// Gives every arm one LLVM type, where the checker recorded none to convert to.
    fn coerce_phi_incoming(
        &self,
        incoming: &mut [(BasicValueEnum<'ctx>, BasicBlock<'ctx>)],
        span: &Span,
        err_msg: &str,
    ) -> CodegenResult<BasicTypeEnum<'ctx>> {
        // `&x` is a reference until it joins a raw pointer, as in `flag ? &v : null`.
        let raw = incoming.iter().map(|(value, _)| value.get_type()).find(|ty| ty.is_pointer_type());
        let phi_ty = raw.unwrap_or_else(|| incoming[0].0.get_type());

        for (value, bb) in incoming.iter_mut() {
            if value.get_type() == phi_ty {
                continue;
            }
            if raw.is_some() && value.get_type() == self.reference_type().as_basic_type_enum() {
                let branch = bb
                    .get_terminator()
                    .ok_or_else(|| CodegenError::new("expression arm has no branch"))?;
                self.builder.position_before(&branch);
                *value = self.reference_data(*value, *span)?.as_basic_value_enum();
                continue;
            }
            if phi_ty.is_int_type() && value.get_type().is_int_type() {
                let target_ty = phi_ty.into_int_type();
                let int_val = value.into_int_value();
                // The arm already branched to the join; cast before it.
                let branch = bb
                    .get_terminator()
                    .ok_or_else(|| CodegenError::new("expression arm has no branch"))?;
                self.builder.position_before(&branch);
                let casted = if int_val.get_type().get_bit_width() > target_ty.get_bit_width() {
                    self.builder
                        .build_int_truncate(int_val, target_ty, "phi.trunc")?
                } else {
                    self.builder
                        .build_int_s_extend(int_val, target_ty, "phi.sext")?
                };
                *value = casted.as_basic_value_enum();
            } else {
                return Err(CodegenError::with_span(err_msg, *span));
            }
        }
        Ok(phi_ty)
    }

    fn build_value_phi(
        &self,
        ty: BasicTypeEnum<'ctx>,
        incoming: &[(BasicValueEnum<'ctx>, BasicBlock<'ctx>)],
        name: &str,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let phi = self.builder.build_phi(ty, name)?;
        for (value, block) in incoming {
            phi.add_incoming(&[(value as &dyn BasicValue<'ctx>, *block)]);
        }
        Ok(phi.as_basic_value())
    }

    /// Lowers `if` as an expression using a PHI merge.
    ///
    /// CFG shape:
    /// - `if.expr.then`
    /// - `if.expr.else`
    /// - `if.expr.cont` (contains the PHI)
    pub(crate) fn emit_if_expression_value(
        &mut self,
        condition: &ast::Expression,
        then_branch: &ast::Block,
        else_branch: &ast::Block,
        result: Option<&ast::Type>,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let function = self
            .current_fn
            .ok_or_else(|| CodegenError::new("no active function for if expression"))?;

        let then_bb = self.context.append_basic_block(function, "if.expr.then");
        let else_bb = self.context.append_basic_block(function, "if.expr.else");
        let cont_bb = self.context.append_basic_block(function, "if.expr.cont");

        let cond_value = self.emit_expression_value(condition)?;
        let cond_bool = self.emit_as_bool(&cond_value, &condition.span)?;
        self.builder
            .build_conditional_branch(cond_bool, then_bb, else_bb)?;

        let mut incoming: Vec<(BasicValueEnum<'ctx>, BasicBlock<'ctx>)> = Vec::new();

        for (block, branch, name) in [
            (then_bb, then_branch, "then"),
            (else_bb, else_branch, "else"),
        ] {
            self.builder.position_at_end(block);
            let value = self.emit_block_value(branch)?;
            let value = self.convert_arm(value, block_tail(branch), result)?;
            let end = self
                .builder
                .get_insert_block()
                .ok_or_else(|| CodegenError::new(format!("missing {name} insertion block")))?;
            if end.get_terminator().is_none() {
                self.builder.build_unconditional_branch(cont_bb)?;
                incoming.push((value, end));
            }
        }

        if incoming.is_empty() {
            // Both branches diverged: leave `cont_bb` terminated with
            // `unreachable` so an enclosing `emit_block_value` / match arm
            // sees a terminated insertion block and skips this arm in the PHI.
            self.builder.position_at_end(cont_bb);
            self.builder.build_unreachable()?;
            return Ok(self.context.i8_type().get_undef().as_basic_value_enum());
        }

        let phi_ty = self.coerce_phi_incoming(
            &mut incoming,
            span,
            "if expression branches produce different types",
        )?;

        self.builder.position_at_end(cont_bb);
        self.build_value_phi(phi_ty, &incoming, "if.expr")
    }

    /// `pointer ? fallback`: the pointer, evaluated once, unless it is null.
    fn emit_pointer_fallback(
        &mut self,
        value: &ast::Expression,
        fallback: &ast::Expression,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let mut pointer = self.emit_expression_value(value)?;
        if !pointer.is_pointer_value() {
            pointer = self.reference_data(pointer, value.span)?.into();
        }
        let pointer = pointer.into_pointer_value();
        let present_bb = self.insertion_block()?;
        let function = self.insertion_function()?;
        let fallback_bb = self.context.append_basic_block(function, "ptr.fallback");
        let cont_bb = self.context.append_basic_block(function, "ptr.fallback.cont");
        let absent = self.builder.build_is_null(pointer, "ptr.absent")?;
        self.builder
            .build_conditional_branch(absent, fallback_bb, cont_bb)?;

        self.builder.position_at_end(fallback_bb);
        let other = self.emit_expression_value(fallback)?;
        let mut incoming = vec![(pointer.as_basic_value_enum(), present_bb)];
        let end = self.insertion_block()?;
        if end.get_terminator().is_none() {
            self.builder.build_unconditional_branch(cont_bb)?;
            incoming.push((other, end));
        }
        let ty = self.coerce_phi_incoming(&mut incoming, span, "pointer fallback has a different type")?;
        self.builder.position_at_end(cont_bb);
        self.build_value_phi(ty, &incoming, "ptr.fallback")
    }

    /// Lowers `match` as an expression using chained condition blocks and PHI merge.
    ///
    /// Each arm gets an `arm` and `next` block. Value-producing paths branch to
    /// `match.expr.end`, where a PHI joins all incoming arm values.
    pub(crate) fn emit_match_expression_value(
        &mut self,
        expression: &ast::Expression,
        comparison: &ast::MethodSlot,
        arms: &[ast::MatchArm],
        result: Option<&ast::Type>,
        span: &Span,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let mut incoming: Vec<(BasicValueEnum<'ctx>, BasicBlock<'ctx>)> = Vec::new();
        let (end_bb, unmatched_bb) =
            self.emit_match_arms(expression, comparison, arms, "match.expr", |generator, arm, end_bb| {
                let mut value = generator.emit_expression_value(&arm.body)?;
                if generator.insertion_block()?.get_terminator().is_some() {
                    return Ok(());
                }
                generator.clear_yielded_value_flags(&arm.body)?;
                value = generator.convert_arm(value, Some(&arm.body), result)?;
                // Arms may differ in integer width; the first one decides.
                // `coerce_phi_incoming` joins references with raw pointers.
                if let Some((first, _)) = incoming.first()
                    && value.get_type() != first.get_type()
                    && !(value.is_pointer_value() || first.is_pointer_value())
                {
                    let target = first.get_type();
                    value = generator.cast_value_to_basic_type(value, target, &arm.body.span)?;
                }
                generator.emit_defers(1)?;
                let arm_end = generator.insertion_block()?;
                generator.builder.build_unconditional_branch(end_bb)?;
                incoming.push((value, arm_end));
                Ok(())
            })?;
        // The type checker proved the arms exhaustive.
        self.builder.position_at_end(unmatched_bb);
        if unmatched_bb.get_terminator().is_none() {
            self.builder.build_unreachable()?;
        }

        if incoming.is_empty() {
            return Err(CodegenError::with_span(
                "match expression has no value-producing path",
                *span,
            ));
        }

        let phi_ty = self.coerce_phi_incoming(
            &mut incoming,
            span,
            "match expression arms produce different types",
        )?;

        self.builder.position_at_end(end_bb);
        self.build_value_phi(phi_ty, &incoming, "match.expr")
    }

    /// Resolves an assignable expression to a pointer + AST type pair.
    ///
    /// This is the shared lvalue path used by assignment, compound-assignment,
    /// and inc/dec so all of them support identifiers, struct fields, and
    /// array indexes consistently.
    pub(crate) fn resolve_lvalue_ptr(
        &mut self,
        expr: &ast::Expression,
    ) -> CodegenResult<(PointerValue<'ctx>, ast::Type)> {
        let place = self.resolve_lvalue_place(expr)?;
        Ok((place.ptr, place.ty))
    }

    /// The data address and owner state of the reference stored at `slot`.
    fn load_reference_receiver(
        &mut self,
        ty: &ast::Type,
        slot: PointerValue<'ctx>,
        span: Span,
    ) -> CodegenResult<(PointerValue<'ctx>, PointerValue<'ctx>)> {
        let llvm_ty = self.lower_basic_type(ty)?;
        let loaded = self.load_value(llvm_ty, slot, "field.ref.load")?;
        let data = self.reference_data(loaded, span)?;
        Ok((data, self.reference_state(loaded, span)?))
    }

    fn load_pointer_receiver(
        &mut self,
        ty: &ast::Type,
        slot: PointerValue<'ctx>,
        span: Span,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let llvm_ty = self.lower_basic_type(ty)?;
        match self.builder.build_load(llvm_ty, slot, "field.ptr.load")? {
            BasicValueEnum::PointerValue(pointer) => Ok(pointer),
            _ => Err(CodegenError::with_span(
                "pointer receiver did not lower to a pointer",
                span,
            )),
        }
    }

    /// The type of `object` as an index sees it: type checking has `&x` as a raw
    /// pointer.
    pub(crate) fn indexed_type(&mut self, object: &ast::Expression) -> Option<ast::Type> {
        match object.kind.as_ref() {
            ast::ExpressionKind::Reference { .. } => object.ty.get(),
            _ => self.resolve_receiver_type(object),
        }
    }

    /// Stores the pointer or reference that `object` computes, as in `(p + 1)[2]`,
    /// where an index finds it. `None` for a place, which holds one already.
    fn computed_pointer(
        &mut self,
        object: &ast::Expression,
    ) -> CodegenResult<Option<super::reference::ResolvedPlace<'ctx>>> {
        use ast::ExpressionKind as E;
        let dereference = ast::UnaryOperator::Dereference;
        if matches!(object.kind.as_ref(), E::Identifier(_) | E::FieldAccess { .. } | E::Index { .. })
            || matches!(object.kind.as_ref(), E::Unary { operator, .. } if *operator == dereference)
        {
            return Ok(None);
        }
        let Some(ty) = self.indexed_type(object) else { return Ok(None) };
        if !super::call::is_address_type(&ty) || !Self::has_builtin_place_index(&ty) {
            return Ok(None);
        }
        let mut value = self.emit_expression_value(object)?;
        if value.is_struct_value() && matches!(ty.kind.as_ref(), ast::TypeKind::Pointer(_)) {
            value = self.reference_data(value, object.span)?.into();
        }
        let function = self.current_fn.ok_or_else(|| CodegenError::new("no active function for pointer index"))?;
        let ptr = self.create_entry_alloca(function, "ptr.idx.base", value.get_type())?;
        self.store_value(ptr, value)?;
        Ok(Some(super::reference::ResolvedPlace { ptr, ty, state: None, raw: true }))
    }

    pub(crate) fn resolve_lvalue_place(
        &mut self,
        expr: &ast::Expression,
    ) -> CodegenResult<super::reference::ResolvedPlace<'ctx>> {
        use super::reference::ResolvedPlace;
        match expr.kind.as_ref() {
            ast::ExpressionKind::Identifier(identifier) => {
                if let Some((ptr, ty)) = self.lookup_storage(&identifier.name) {
                    let mut state = self
                        .owner_node_for_expression(expr)?
                        .or_else(|| self.owner_node_for_storage(ptr));
                    if state.is_none()
                        && self.lookup_variable(&identifier.name).is_none()
                        && self.global_variables.contains_key(&identifier.name)
                    {
                        state = Some(self.initialized_reference_state());
                    }
                    return Ok(ResolvedPlace {
                        ptr,
                        ty,
                        state,
                        raw: false,
                    });
                }
                let name = &identifier.name;
                let llvm_name = self.effective_function_symbol(name);
                let func = self.module.get_function(llvm_name);
                if let Some(f) = func {
                    let sig = self.signature_for_name(llvm_name);
                    let return_type = sig
                        .as_ref()
                        .and_then(|s| s.return_type.clone())
                        .unwrap_or_else(|| ast::Type {
                            kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::Void)),
                            span: identifier.span,
                        });
                    let parameters = sig.as_ref().map(|s| s.params.clone()).unwrap_or_default();
                    let fn_ty = ast::Type {
                        kind: Box::new(ast::TypeKind::Function(ast::FunctionType {
                            parameters,
                            return_type: Box::new(return_type),
                        })),
                        span: identifier.span,
                    };
                    return Ok(ResolvedPlace {
                        ptr: f.as_global_value().as_pointer_value(),
                        ty: fn_ty,
                        state: None,
                        raw: false,
                    });
                }
                Err(CodegenError::with_span(
                    format!("unknown variable `{}`", identifier.name),
                    identifier.span,
                ))
            }
            ast::ExpressionKind::FieldAccess { object, field } => {
                let (mut object_ptr, mut object_ty, mut object_state, mut object_raw) =
                    match self.resolve_lvalue_place(object) {
                        Ok(res) => (res.ptr, res.ty, res.state, res.raw),
                        Err(_) => {
                            let value = self.emit_expression_value(object)?;
                            let ty = self
                                .resolve_receiver_type(object)
                                .or_else(|| self.resolve_argument_type(object))
                                .ok_or_else(|| {
                                    CodegenError::with_span(
                                        "cannot determine type of rvalue for field access",
                                        object.span,
                                    )
                                })?;
                            let function_ctx = self.current_fn.ok_or_else(|| {
                                CodegenError::new("no active function for rvalue field access")
                            })?;
                            let temp = self.create_entry_alloca(
                                function_ctx,
                                "field.rvalue.tmp",
                                value.get_type(),
                            )?;
                            self.store_value(temp, value)?;
                            let name = format!("field.rvalue.tmp.{}", self.temp_counter);
                            self.temp_counter += 1;
                            if self.register_temporary_owner(
                                &ast::Identifier {
                                    name,
                                    span: object.span,
                                },
                                &ty,
                                temp,
                            )? {
                                self.rvalue_temporaries.insert(object.span.into(), temp);
                            }
                            let state = self.owner_node_for_storage(temp);
                            (temp, ty, state, false)
                        }
                    };
                // `.` reads through each reference of a `&T` whose `T` is one.
                while let ast::TypeKind::Reference(reference) = object_ty.kind.as_ref()
                    && matches!(
                        reference.inner.kind.as_ref(),
                        ast::TypeKind::Reference(_) | ast::TypeKind::Pointer(_)
                    )
                {
                    let value = self.load_value(self.reference_type(), object_ptr, "reference.field")?;
                    object_ptr = self.reference_data(value, object.span)?;
                    object_ty = (*reference.inner).clone();
                }
                // Fast path for builtin Slice<T> pseudo-fields `data` and `len`.
                // Handles Slice value, &Slice, and Slice* uniformly.
                let slice_field = match object_ty.kind.as_ref() {
                    ast::TypeKind::Slice(slice) => Some((object_ptr, slice.element_type.clone())),
                    ast::TypeKind::Reference(reference) => {
                        if let ast::TypeKind::Slice(slice) = reference.inner.kind.as_ref() {
                            let (struct_ptr, state) =
                                self.load_reference_receiver(&object_ty, object_ptr, object.span)?;
                            object_state = Some(state);
                            object_raw = false;
                            Some((struct_ptr, slice.element_type.clone()))
                        } else {
                            None
                        }
                    }
                    ast::TypeKind::Pointer(pointer) => {
                        if let ast::TypeKind::Slice(slice) = pointer.inner.kind.as_ref() {
                            let struct_ptr =
                                self.load_pointer_receiver(&object_ty, object_ptr, object.span)?;
                            Some((struct_ptr, slice.element_type.clone()))
                        } else {
                            None
                        }
                    }
                    _ => None,
                };
                if let Some((slice_ptr, elem_ty)) = slice_field {
                    let (field_index, field_ty) = match field.name.as_str() {
                        "data" => (
                            0u32,
                            ast::Type {
                                kind: Box::new(ast::TypeKind::Pointer(ast::PointerType {
                                    is_mutable: true,
                                    is_volatile: false,
                                    inner: elem_ty.clone(),
                                })),
                                span: field.span,
                            },
                        ),
                        "len" => (
                            1u32,
                            ast::Type {
                                kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::I64)),
                                span: field.span,
                            },
                        ),
                        _ => {
                            return Err(CodegenError::with_span(
                                format!("unknown field `{}` on `Slice`", field.name),
                                field.span,
                            ));
                        }
                    };
                    let slice_llvm_ty = self.lower_basic_type(&object_ty)?;
                    // For reference/pointer cases object_ty is not Slice itself; lower the inner Slice type for GEP.
                    let gep_ty = if matches!(object_ty.kind.as_ref(), ast::TypeKind::Slice(_)) {
                        slice_llvm_ty
                    } else {
                        let inner_slice_ty = ast::Type {
                            kind: Box::new(ast::TypeKind::Slice(Box::new(ast::SliceType {
                                element_type: elem_ty.clone(),
                            }))),
                            span: object.span,
                        };
                        self.lower_basic_type(&inner_slice_ty)?
                    };
                    let struct_ty = gep_ty.into_struct_type();
                    let field_ptr = self.builder.build_struct_gep(
                        struct_ty,
                        slice_ptr,
                        field_index,
                        &field.name,
                    )?;
                    return Ok(ResolvedPlace {
                        ptr: field_ptr,
                        ty: field_ty,
                        state: None,
                        raw: object_raw,
                    });
                }
                let (struct_ptr, named) = match object_ty.kind.as_ref() {
                    ast::TypeKind::Named(named) => (object_ptr, named),
                    ast::TypeKind::Reference(reference) => {
                        let ast::TypeKind::Named(named) = reference.inner.kind.as_ref() else {
                            return Err(CodegenError::with_span(
                                "field access on reference requires a struct pointee",
                                object.span,
                            ));
                        };
                        let (struct_ptr, state) =
                            self.load_reference_receiver(&object_ty, object_ptr, object.span)?;
                        object_state = Some(state);
                        object_raw = false;
                        (struct_ptr, named)
                    }
                    ast::TypeKind::Pointer(pointer) => {
                        object_state = match object.kind.as_ref() {
                            ast::ExpressionKind::Identifier(ident) => self
                                .lookup_storage(&ident.name)
                                .and_then(|(slot, _)| self.borrowed_binding_states.get(&slot).copied()),
                            _ => None,
                        };
                        object_raw = object_state.is_none();
                        let ast::TypeKind::Named(named) = pointer.inner.kind.as_ref() else {
                            return Err(CodegenError::with_span(
                                "field access on pointer requires a struct pointee",
                                object.span,
                            ));
                        };
                        let struct_ptr =
                            self.load_pointer_receiver(&object_ty, object_ptr, object.span)?;
                        (struct_ptr, named)
                    }
                    _ => {
                        return Err(CodegenError::with_span(
                            "field access currently supports only struct values/references/pointers",
                            object.span,
                        ));
                    }
                };

                let _ = self.ensure_named_struct_type(named)?;
                let owner_name = Self::named_type_key(named);
                let fields = self.struct_fields.get(&owner_name).ok_or_else(|| {
                    CodegenError::with_span(
                        format!("unknown struct type `{owner_name}`"),
                        object.span,
                    )
                })?;
                let Some((field_index, (_, field_ty))) = fields
                    .iter()
                    .enumerate()
                    .find(|(_, (name, _))| name == &field.name)
                else {
                    return Err(CodegenError::with_span(
                        format!("unknown field `{}` on `{owner_name}`", field.name),
                        field.span,
                    ));
                };

                let struct_ty = *self.struct_types.get(&owner_name).ok_or_else(|| {
                    CodegenError::with_span(
                        format!("missing LLVM struct type for `{owner_name}`"),
                        object.span,
                    )
                })?;

                let field_ptr = if self.union_types.contains(&owner_name) {
                    struct_ptr
                } else {
                    self.builder.build_struct_gep(
                        struct_ty,
                        struct_ptr,
                        field_index as u32,
                        &field.name,
                    )?
                };

                let field_ty = field_ty.clone();
                let state = object_state
                    .map(|node| {
                        self.project_reference_state(
                            node,
                            self.context.i32_type().const_int(field_index as u64, false),
                        )
                    })
                    .transpose()?;
                Ok(ResolvedPlace {
                    ptr: field_ptr,
                    ty: field_ty,
                    state,
                    raw: object_raw,
                })
            }
            ast::ExpressionKind::Unary {
                operator: ast::UnaryOperator::Dereference,
                operand,
            } => {
                let operand_ty = self.resolve_argument_type(operand).ok_or_else(|| {
                    CodegenError::with_span(
                        "cannot determine dereference operand type",
                        operand.span,
                    )
                })?;
                let loaded_ptr = self.emit_expression_value(operand)?;
                let ptr = if matches!(operand_ty.kind.as_ref(), ast::TypeKind::Reference(_)) {
                    self.reference_data(loaded_ptr, operand.span)?
                } else if let BasicValueEnum::PointerValue(ptr) = loaded_ptr {
                    ptr
                } else {
                    return Err(CodegenError::with_span(
                        "dereference operand must be a pointer or reference value",
                        expr.span,
                    ));
                };
                let inner_ty = match operand_ty.kind.as_ref() {
                    ast::TypeKind::Pointer(pointer) => *pointer.inner.clone(),
                    ast::TypeKind::Reference(reference) => *reference.inner.clone(),
                    _ => {
                        return Err(CodegenError::with_span(
                            "dereference requires pointer or reference type",
                            expr.span,
                        ));
                    }
                };
                let state = if matches!(operand_ty.kind.as_ref(), ast::TypeKind::Reference(_)) {
                    Some(self.reference_state(loaded_ptr, operand.span)?)
                } else if let ast::ExpressionKind::Identifier(ident) = operand.kind.as_ref() {
                    self.lookup_storage(&ident.name)
                        .and_then(|(slot, _)| self.borrowed_binding_states.get(&slot).copied())
                } else {
                    None
                };
                Ok(ResolvedPlace {
                    ptr,
                    ty: inner_ty,
                    state,
                    raw: state.is_none(),
                })
            }
            ast::ExpressionKind::Index { object, index } => {
                let object_place = match self.computed_pointer(object)? {
                    Some(place) => place,
                    None => self.resolve_lvalue_place(object)?,
                };
                let object_place = self.dereference_reference_place(object_place, object.span)?;
                let (object_ptr, object_ty, object_state) =
                    (object_place.ptr, object_place.ty, object_place.state);
                match object_ty.kind.as_ref() {
                    ast::TypeKind::Slice(_slice) => Err(CodegenError::with_span(
                        "indexing Slice through resolve_lvalue_ptr is not supported — use the trait path (__index_get)",
                        object.span,
                    )),
                    ast::TypeKind::Pointer(pointer) => {
                        let ptr_llvm_ty = self.lower_basic_type(&object_ty)?;
                        let loaded =
                            self.builder
                                .build_load(ptr_llvm_ty, object_ptr, "ptr.idx.load")?;
                        let BasicValueEnum::PointerValue(base_ptr) = loaded else {
                            return Err(CodegenError::with_span(
                                "pointer indexing requires a pointer value",
                                object.span,
                            ));
                        };
                        let index_value = self.emit_expression_value(index)?;
                        let BasicValueEnum::IntValue(index_int) = index_value else {
                            return Err(CodegenError::with_span(
                                "pointer index must be an integer",
                                index.span,
                            ));
                        };
                        let index_i64 = self.pointer_offset(index, index_int)?;
                        let element_llvm_ty = self.lower_basic_type(&pointer.inner)?;
                        let element_ptr = unsafe {
                            self.builder.build_in_bounds_gep(
                                element_llvm_ty,
                                base_ptr,
                                &[index_i64],
                                "ptr.idx.ptr",
                            )
                        }?;
                        Ok(ResolvedPlace {
                            ptr: element_ptr,
                            ty: (*pointer.inner).clone(),
                            state: None,
                            raw: true,
                        })
                    }
                    ast::TypeKind::Array(array) => {
                        let index_value = self.emit_expression_value(index)?;
                        let BasicValueEnum::IntValue(index_int) = index_value else {
                            return Err(CodegenError::with_span(
                                "array index must be an integer",
                                index.span,
                            ));
                        };
                        let i64_ty = self.context.i64_type();
                        // Clamp wide indices before narrowing so they cannot alias valid elements.
                        let index_i64 = self.cast_slice_bound_to_i64(
                            index,
                            index_int,
                            index.span,
                            "array.index",
                        )?;
                        let valid = self.builder.build_int_compare(
                            IntPredicate::ULT,
                            index_i64,
                            i64_ty.const_int(array.size as u64, false),
                            "array.index.valid",
                        )?;
                        let function = self
                            .builder
                            .get_insert_block()
                            .and_then(|b| b.get_parent())
                            .ok_or_else(|| {
                                CodegenError::with_span("array access outside function", index.span)
                            })?;
                        let ready = self
                            .context
                            .append_basic_block(function, "array.index.ready");
                        let failed = self
                            .context
                            .append_basic_block(function, "array.index.failed");
                        self.builder
                            .build_conditional_branch(valid, ready, failed)?;
                        self.builder.position_at_end(failed);
                        let abort = self.module.get_function("abort").unwrap_or_else(|| {
                            self.module.add_function(
                                "abort",
                                self.context.void_type().fn_type(&[], false),
                                None,
                            )
                        });
                        self.builder.build_call(abort, &[], "")?;
                        self.builder.build_unreachable()?;
                        self.builder.position_at_end(ready);
                        let array_llvm_ty = self.lower_basic_type(&object_ty)?;
                        let zero = i64_ty.const_zero();
                        let element_ptr = unsafe {
                            self.builder.build_in_bounds_gep(
                                array_llvm_ty,
                                object_ptr,
                                &[zero, index_i64],
                                "arr.idx.ptr",
                            )
                        }?;
                        let state = object_state
                            .filter(|_| self.ownership.layouts.tracks_elements(array))
                            .map(|node| self.project_reference_state(node, index_i64))
                            .transpose()?;
                        Ok(ResolvedPlace {
                            ptr: element_ptr,
                            ty: (*array.element_type).clone(),
                            state,
                            raw: object_place.raw,
                        })
                    }
                    ast::TypeKind::Tuple(types) => {
                        let idx = Self::constant_tuple_index(index)?;
                        if idx < 0 || idx as usize >= types.len() {
                            return Err(CodegenError::with_span(
                                format!(
                                    "tuple index out of bounds: index is {}, but tuple has {} elements",
                                    idx,
                                    types.len()
                                ),
                                index.span,
                            ));
                        }
                        let field_llvm_types = self.lower_basic_types(types)?;
                        let tuple_llvm_ty = self.context.struct_type(&field_llvm_types, false);
                        let element_ptr = self.builder.build_struct_gep(
                            tuple_llvm_ty,
                            object_ptr,
                            idx as u32,
                            &format!("tuple.gep.{idx}"),
                        )?;
                        let state = object_state
                            .map(|node| {
                                self.project_reference_state(
                                    node,
                                    self.context.i32_type().const_int(idx as u64, false),
                                )
                            })
                            .transpose()?;
                        Ok(ResolvedPlace {
                            ptr: element_ptr,
                            ty: types[idx as usize].clone(),
                            state,
                            raw: object_place.raw,
                        })
                    }
                    _ => Err(CodegenError::with_span(
                        "index access currently supports only array, pointer, and tuple values",
                        object.span,
                    )),
                }
            }
            _ => Err(CodegenError::with_span(
                "expression is not assignable",
                expr.span,
            )),
        }
    }
}

impl ConstEnv for LlvmIrGenerator<'_> {
    fn shape(&mut self, ty: &ast::Type) -> Option<ConstIntShape> {
        self.const_int_shape(ty)
    }

    /// A constant of this program, folded once, or an imported constant
    /// whose module recorded its value. A local of the same name shadows it.
    fn reference(&mut self, name: &str) -> Option<ConstOperand> {
        if self.variables.iter().any(|scope| scope.contains_key(name)) {
            return None;
        }
        let Some((ty, init)) = self.const_global_initializers.get(name).cloned() else {
            let value = *self.global_const_values.get(name)?;
            let shape = self
                .extern_globals
                .get(name)
                .and_then(ConstIntShape::primitive);
            return Some(ConstOperand { value, shape });
        };
        let shape = self.const_int_shape(&ty)?;
        if let Some(value) = self.const_int_cache.get(name) {
            return Some(ConstOperand::typed(*value, shape));
        }
        if self.const_eval_stack.iter().any(|active| active == name) {
            return None;
        }
        self.const_eval_stack.push(name.to_string());
        let value = fold_const_int(self, &init, shape);
        self.const_eval_stack.pop();
        let value = value?;
        self.const_int_cache.insert(name.to_string(), value);
        Some(ConstOperand::typed(value, shape))
    }
}

/// A block that yields `expression`.
fn expression_block(expression: &ast::Expression) -> ast::Block {
    ast::Block {
        statements: vec![ast::Statement {
            kind: ast::StatementKind::Expression(expression.clone()),
            span: expression.span,
        }],
        span: expression.span,
    }
}

/// The expression whose value `block` yields.
fn block_tail(block: &ast::Block) -> Option<&ast::Expression> {
    match &block.statements.last()?.kind {
        ast::StatementKind::Expression(expression) => Some(expression),
        _ => None,
    }
}
