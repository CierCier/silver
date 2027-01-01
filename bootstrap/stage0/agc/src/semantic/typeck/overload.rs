//! Overload resolution: one argument matcher and one ranking for free
//! functions and methods.

use super::calls::{argument_description, signature_text};
use super::*;
use crate::semantic::methods::{MethodInstance, method_declaration};

/// A candidate that fits the call: its rank, the type arguments it binds, and
/// itself.
struct Fit<S> {
    rank: (bool, usize),
    mapping: HashMap<String, Type>,
    signature: S,
}

/// The candidates of one call, and the first whose bounds alone ruled it out.
struct Fits<S> {
    fits: Vec<Fit<S>>,
    unmet: Option<(Vec<TypeBoundPredicate>, HashMap<String, Type>)>,
}

impl<S> Fits<S> {
    fn new() -> Self {
        Self { fits: Vec::new(), unmet: None }
    }
}

/// The declaration that a call chose.
struct Callee<'a> {
    name: &'a str,
    is_method: bool,
    type_params: &'a [String],
    bounds: &'a [TypeBoundPredicate],
    return_type: &'a Type,
}

/// How one call's arguments are matched against a candidate's parameters.
struct Arguments<'a> {
    types: &'a [Type],
    expressions: Option<&'a [ast::Expression]>,
    /// Methods lend a value to a `&T` parameter.
    lends: bool,
}

/// Where a method is called.
#[derive(Clone, Copy)]
pub(super) struct MethodSite<'a> {
    pub span: Span,
    /// Takes the chosen method, unless this only asks whether there is one.
    pub methods: Option<&'a ast::MethodSlot>,
    /// Those of the method's own type parameters, if they are decided already.
    pub type_arguments: &'a [(String, Type)],
    /// The trait that a bound or `Trait.method(...)` names, whose method this has to be.
    pub of_trait: Option<&'a str>,
    /// Explicit generic arguments on `of_trait` (`Convert<i64>.convert(...)`).
    pub of_trait_args: Option<&'a [Type]>,
}

impl<'a> MethodSite<'a> {
    /// `expr` calls the method. Errors point at `span`.
    pub fn of(expr: &'a ast::Expression, span: Span) -> Self {
        Self {
            span,
            methods: Some(&expr.methods),
            type_arguments: &[],
            of_trait: None,
            of_trait_args: None,
        }
    }

    pub fn probe(span: Span) -> Self {
        Self { span, methods: None, type_arguments: &[], of_trait: None, of_trait_args: None }
    }
}

impl MethodSig {
    fn is_instance(&self) -> bool {
        !matches!(self.source_method.method_kind, ast::MethodKind::Static)
    }

    fn is_of_trait(&self, name: &str) -> bool {
        let of_trait =
            self.source_impl.trait_ref.as_ref().and_then(|trait_ref| trait_ref.path.last());
        of_trait.is_some_and(|of_trait| of_trait.name == name)
    }

    fn matches_trait(
        &self,
        name: &str,
        expected_args: Option<&[Type]>,
        mapping: &HashMap<String, Type>,
    ) -> bool {
        let Some(trait_ref) = &self.source_impl.trait_ref else {
            return false;
        };
        if !trait_ref.path.last().is_some_and(|seg| seg.name == name) {
            return false;
        }
        let Some(expected_args) = expected_args.filter(|args| !args.is_empty()) else {
            return true;
        };
        let actual: Vec<Type> = trait_ref
            .generics
            .iter()
            .flatten()
            .map(|ty| Type::from_ast(ty).substitute(mapping))
            .collect();
        actual == expected_args
    }

    /// The method as an error lists it: `Named.name(&A)` if a trait has it.
    fn text(&self, name: &str) -> String {
        let of_trait =
            self.source_impl.trait_ref.as_ref().and_then(|trait_ref| trait_ref.path.last());
        let of_trait = of_trait.map(|of_trait| format!("{}.", of_trait.name)).unwrap_or_default();
        format!("{of_trait}{}", signature_text(name, &self.params))
    }

    fn has_variadic_parameter(&self) -> bool {
        self.source_method.parameters.iter().any(|p| p.is_variadic)
    }
}

impl TypeChecker {
    /// The score of passing an argument of type `found` as `param`, if it can.
    fn conversion_score(
        &self,
        param: &Type,
        found: &Type,
        expression: Option<&ast::Expression>,
        lends: bool,
    ) -> Option<usize> {
        if *found == Type::Null {
            return param.is_nullable().then_some(0);
        }
        if self.is_assignable(param, found) {
            let borrowed =
                lends && matches!(param, Type::Reference { inner, .. } if inner.as_ref() == found);
            return Some(usize::from(param != found && !borrowed));
        }
        if lends
            && let Type::Reference { is_mutable: false, inner } = param
            && (inner.as_ref() == found
                || (Self::lends_same_numbers(found, inner) && self.is_assignable(inner, found)))
        {
            return Some(usize::from(inner.as_ref() != found));
        }
        self.is_argument_castable(expression, found, param).then_some(1)
    }

    /// Matches argument `index` against `param`, binding what it infers.
    fn argument_score(
        &self,
        param: &Type,
        index: usize,
        arguments: &Arguments,
        type_params: &[String],
        mapping: &mut HashMap<String, Type>,
    ) -> Option<usize> {
        let found = &arguments.types[index];
        let expression = arguments.expressions.and_then(|expressions| expressions.get(index));
        // An integer literal cannot narrow into a parameter type it overflows
        // (`foo(300)` cannot call `foo(u8)`).
        if let Some(value) = expression.and_then(Self::literal_integer_value)
            && let Type::Primitive(prim) = &param.substitute(mapping)
            && Self::integer_prim_range(prim).is_some()
            && !Self::integer_value_fits(value, prim)
        {
            return None;
        }
        let mut inferred = mapping.clone();
        if *found == Type::Null {
            if self.infer_type_params(param, found, type_params, &mut inferred) {
                let substituted = param.substitute(&inferred);
                let open_param = substituted
                    .bare_name()
                    .is_some_and(|name| type_params.iter().any(|p| p == name));
                if substituted.is_nullable() || open_param {
                    *mapping = inferred;
                    return Some(0);
                }
            }
            return None;
        }
        let is_inferred = self.infer_type_params(param, found, type_params, &mut inferred);
        // A literal that only a `u128` holds has no type to infer `T` from.
        if inferred.len() > mapping.len() && expression.is_some_and(Self::needs_u128) {
            return None;
        }
        if is_inferred
            && let Some(score) = self.conversion_score(
                &param.substitute(&inferred),
                found,
                expression,
                arguments.lends,
            )
        {
            *mapping = inferred;
            return Some(score);
        }
        // Concrete types that inference cannot relate, e.g. f32 and f64.
        self.conversion_score(&param.substitute(mapping), found, expression, arguments.lends)
    }

    /// Matches every argument. With `variadic`, the last parameter takes all
    /// the trailing ones.
    fn arguments_score(
        &self,
        params: &[Type],
        variadic: bool,
        arguments: &Arguments,
        type_params: &[String],
        mapping: &mut HashMap<String, Type>,
    ) -> Option<usize> {
        let count = if variadic {
            if arguments.types.len() < params.len().saturating_sub(1) {
                return None;
            }
            arguments.types.len()
        } else {
            params.len().min(arguments.types.len())
        };
        let mut score = 0;
        for index in 0..count {
            let param = if variadic && index + 1 >= params.len() {
                params.last()?
            } else {
                params.get(index)?
            };
            score += self.argument_score(param, index, arguments, type_params, mapping)?;
        }
        // Re-check any `null` argument whose parameter type was an open type
        // parameter when scored, once later arguments have bound `mapping`.
        for index in 0..count {
            if arguments.types[index] != Type::Null {
                continue;
            }
            let param = if variadic && index + 1 >= params.len() {
                params.last()?
            } else {
                params.get(index)?
            };
            let substituted = param.substitute(mapping);
            let open_param =
                substituted.bare_name().is_some_and(|name| type_params.iter().any(|p| p == name));
            if !substituted.is_nullable() && !open_param {
                return None;
            }
        }
        Some(score)
    }

    /// Keeps a candidate whose arguments fit, unless its bounds fail.
    #[allow(clippy::too_many_arguments)]
    fn admit<S>(
        &mut self,
        fits: &mut Fits<S>,
        bounds: &[TypeBoundPredicate],
        type_params: &[String],
        mut mapping: HashMap<String, Type>,
        rank: (bool, usize),
        signature: S,
        span: Span,
    ) {
        if !self.infer_assoc_bindings(bounds, type_params, &mut mapping) {
            return;
        }
        // A parameter that is still open can become any type, but a bound that
        // no type for it meets rules the candidate out already. The rest is
        // checked once the parameter is bound.
        let mut known = mapping.clone();
        for param in type_params {
            known.entry(param.clone()).or_insert(Type::Unknown);
        }
        if !self.bounds_hold_quietly(bounds, &known, span) {
            fits.unmet.get_or_insert_with(|| (bounds.to_vec(), known));
            return;
        }
        fits.fits.push(Fit { rank, mapping, signature });
    }

    /// The single best-ranked candidate; reports a tie.
    fn best_fit<S>(
        &mut self,
        name: &str,
        mut fits: Vec<Fit<S>>,
        text: impl Fn(&S) -> String,
        span: Span,
    ) -> Option<Fit<S>> {
        fits.sort_by_key(|fit| fit.rank);
        let best = fits.first()?.rank;
        fits.retain(|fit| fit.rank == best);
        if fits.len() > 1 {
            let candidates: Vec<String> = fits.iter().map(|fit| text(&fit.signature)).collect();
            self.error(msg::ambiguous_overload(name, &candidates), span);
            return None;
        }
        fits.pop()
    }

    /// Binds what the arguments leave open from the type the context expects,
    /// and makes sure that every type parameter of the chosen candidate is bound
    /// and that its bounds hold. A parameter that stayed open would keep its own
    /// name, which the caller could take for a parameter of its own.
    fn complete_bindings(
        &mut self,
        callee: &Callee,
        expected: Option<&Type>,
        mapping: &mut HashMap<String, Type>,
        span: Span,
    ) -> bool {
        let Callee { name, is_method, type_params, bounds, return_type } = *callee;
        let was_open = type_params.iter().any(|param| !mapping.contains_key(param));
        if was_open && let Some(expected) = expected {
            let mut inferred = mapping.clone();
            if self.infer_type_params(return_type, expected, type_params, &mut inferred) {
                inferred.retain(|param, ty| mapping.contains_key(param) || !ty.contains_unknown());
                *mapping = inferred;
            }
            // A bound can tell more, now that the type it is about is known.
            if !self.infer_assoc_bindings(bounds, type_params, mapping) {
                self.error(msg::expected_type_breaks_bound(name, expected), span);
                return false;
            }
        }
        let open: Vec<&str> = type_params
            .iter()
            .filter(|param| mapping.get(*param).is_none_or(Type::contains_unknown))
            .map(String::as_str)
            .collect();
        if !open.is_empty() {
            // An argument that has an error of its own has no type to bind.
            let is_reported =
                !self.errors.is_empty() && open.iter().all(|param| mapping.contains_key(*param));
            if !is_reported {
                let in_result = open
                    .iter()
                    .all(|param| return_type.any(&|part| part.bare_name() == Some(*param)));
                self.error(
                    msg::uninferred_type_arguments(name, &open, !is_method, in_result),
                    span,
                );
            }
            return false;
        }
        !was_open || self.bounds_satisfied(bounds, mapping, Some(name), span)
    }

    /// Records the declaration a call resolved to, and what it borrows.
    pub(super) fn record_callable(
        &mut self,
        span: Span,
        declaration: Span,
        is_method: bool,
        (params, declared_return, type_params): (&[Type], &Type, &[String]),
        mapping: &HashMap<String, Type>,
        return_type: &Type,
    ) {
        let site = (span.file, span.start, span.end, span.expansion);
        // The method that a loop, an index or a slice calls on the result of a
        // function call has that call's place.
        if is_method
            && self.resolved_callables.get(&site).is_some_and(|call| !call.identity.is_method)
        {
            return;
        }
        let carriers = self.lambda_carrier_parameters(params, mapping, return_type);
        self.resolved_callables.insert(
            site,
            ResolvedCallable {
                identity: CallableIdentity::from_decl_span(declaration, is_method),
                returns_reference: matches!(return_type, Type::Reference { .. })
                    || carriers.is_some(),
                returns_mutable: matches!(return_type, Type::Reference { is_mutable: true, .. })
                    || carriers.as_ref().is_some_and(|(mutable, _)| *mutable),
                reference_parameters: carriers
                    .map(|(_, indices)| indices)
                    .unwrap_or_else(|| reference_parameter_indices(params, false)),
                mutable_parameters: reference_parameter_indices(params, true),
                parameters: params.to_vec(),
                return_type: declared_return.clone(),
                argument_types: params.iter().map(|param| param.substitute(mapping)).collect(),
                type_arguments: type_params.iter().map(|param| mapping[param].clone()).collect(),
                type_parameters: self.current_type_params.clone(),
            },
        );
    }

    /// Settles the arguments once the call's parameters are known: the types of
    /// literals, the pointers inside tuple literals, and captures of lambda state.
    /// Trailing variadic arguments all take the variadic element type.
    fn settle_arguments(
        &mut self,
        arguments: &[ast::Expression],
        params: &[Type],
        variadic: Option<&Type>,
    ) {
        for (argument, param) in arguments.iter().zip(params) {
            if matches!(argument.kind.as_ref(), ast::ExpressionKind::Tuple(_)) {
                self.reject_stored_pointer(argument, param);
            }
        }
        record_contextual_literal_types(arguments, params, variadic);
        for (index, argument) in arguments.iter().enumerate() {
            let param = params.get(index).or(variadic);
            if let Some(param) = param {
                self.reject_pointer_argument(argument, param);
                self.check_initializer_argument_visibility(argument, param);
            }
            self.validate_null_argument(argument, param);
        }
        if self.lambdas.frames.is_empty() {
            return;
        }
        for (index, argument) in arguments.iter().enumerate() {
            let Some(param) = params.get(index).or(variadic) else {
                break;
            };
            self.capture_argument(argument, param);
        }
    }

    /// Ensures every `null` passed in a call argument received a valid
    /// nullable parameter type (rejecting untyped C variadic `null` or a
    /// generic parameter resolved to a non-nullable / reference type).
    fn validate_null_argument(&mut self, argument: &ast::Expression, param: Option<&Type>) {
        match argument.kind.as_ref() {
            ast::ExpressionKind::Literal(ast::Literal::Null) => match param {
                Some(ty) if ty.is_nullable() => {}
                Some(ty @ Type::Reference { .. }) => {
                    self.error(msg::null_for_reference(ty), argument.span)
                }
                Some(Type::Unknown) => {}
                Some(other) => self.error(msg::null_for_non_pointer(other), argument.span),
                None => self.error(msg::AMBIGUOUS_NULL, argument.span),
            },
            ast::ExpressionKind::Tuple(items) => {
                let elem_tys = match param {
                    Some(Type::Tuple(tys)) => tys.as_slice(),
                    _ => &[],
                };
                for (index, item) in items.iter().enumerate() {
                    self.validate_null_argument(item, elem_tys.get(index));
                }
            }
            _ => {}
        }
    }

    /// Resolves `ident` to the best matching overload and returns the call's
    /// return type together with the (already type-checked) argument types,
    /// so callers can run the Send gate on `launch` arguments.
    pub(super) fn resolve_overload_with_explicit(
        &mut self,
        function_expr: &ast::Expression,
        ident: &ast::Identifier,
        explicit_types: &[Type],
        expected: Option<&Type>,
        arguments: &[ast::Expression],
        span: Span,
    ) -> (Type, Vec<Type>) {
        let is_lambda =
            |arg: &ast::Expression| matches!(arg.kind.as_ref(), ast::ExpressionKind::Lambda { .. });
        let needs_context =
            |arg: &ast::Expression| is_lambda(arg) || Self::needs_expected_type(arg);
        // A lambda or bare enum constructor takes the parameter type every
        // candidate of this arity agrees on.
        let contextual: Vec<Vec<Type>> = if arguments.iter().any(needs_context) {
            self.functions
                .get(&ident.name)
                .into_iter()
                .flatten()
                .filter_map(|symbol| self.function_symbols.get(symbol))
                .filter(|signature| {
                    signature.is_accessible_from(&self.sources, span.file)
                        && signature.params.len() == arguments.len()
                })
                .filter_map(|signature| {
                    if explicit_types.is_empty() && signature.type_params.is_empty() {
                        Some(signature.params.clone())
                    } else if !explicit_types.is_empty()
                        && explicit_types.len() == signature.type_params.len()
                    {
                        let mapping: HashMap<String, Type> = signature
                            .type_params
                            .iter()
                            .cloned()
                            .zip(explicit_types.iter().cloned())
                            .collect();
                        Some(signature.params.iter().map(|p| p.substitute(&mapping)).collect())
                    } else {
                        None
                    }
                })
                .collect()
        } else {
            Vec::new()
        };
        let arg_types: Vec<Type> = arguments
            .iter()
            .enumerate()
            .map(|(index, arg)| {
                if needs_context(arg)
                    && let Some(first) = contextual.first().and_then(|params| params.get(index))
                    && contextual.iter().all(|params| params.get(index) == Some(first))
                {
                    let expected_arg = if is_lambda(arg) {
                        first
                    } else {
                        Self::expected_argument_value_type(first)
                    };
                    self.check_expr(arg, Some(expected_arg))
                } else {
                    self.check_expr_with_literal_naturals(arg)
                }
            })
            .collect();

        let Some(candidate_ids) = self.functions.get(&ident.name).cloned() else {
            let suggestion = self.function_suggestion(&ident.name);
            self.unknown_name(
                msg::unknown_function(&ident.name, suggestion.as_deref()),
                span,
                &ident.name,
                suggestion,
            );
            return (Type::Unknown, arg_types);
        };
        let call = Arguments { types: &arg_types, expressions: Some(arguments), lends: false };
        let mut found = Fits::new();
        let mut private_found = Fits::new();
        for candidate_id in &candidate_ids {
            let Some(candidate) = self.function_symbols.get(candidate_id).cloned() else {
                continue;
            };
            if !explicit_types.is_empty() && explicit_types.len() != candidate.type_params.len() {
                continue;
            }
            let mut mapping: HashMap<String, Type> =
                candidate.type_params.iter().cloned().zip(explicit_types.iter().cloned()).collect();
            let variadic = candidate.source.parameters.iter().any(|p| p.is_variadic);
            let wrong_arity = !variadic
                && if candidate.is_variadic {
                    candidate.params.len() > arguments.len()
                } else {
                    candidate.params.len() != arguments.len()
                };
            if wrong_arity {
                continue;
            }
            let Some(mut score) = self.arguments_score(
                &candidate.params,
                variadic,
                &call,
                &candidate.type_params,
                &mut mapping,
            ) else {
                continue;
            };
            // Borrowing a literal's temporary ranks behind taking it.
            if !variadic {
                score += candidate
                    .params
                    .iter()
                    .zip(arguments)
                    .filter(|(param, arg)| {
                        matches!(param, Type::Reference { .. })
                            && Self::integer_literal_type(arg).is_some()
                    })
                    .count();
            }
            let rank = Self::initializer_rank(&candidate.params, arguments, variadic, score);
            let (bounds, type_params) = (candidate.bounds.clone(), candidate.type_params.clone());
            let target = if candidate.is_accessible_from(&self.sources, span.file) {
                &mut found
            } else {
                &mut private_found
            };
            self.admit(target, &bounds, &type_params, mapping, rank, candidate, span);
        }

        if found.fits.is_empty() {
            if !private_found.fits.is_empty() {
                self.error(msg::private_item("function", &ident.name), span);
            } else if let Some((bounds, mapping)) = found.unmet {
                self.bounds_satisfied(&bounds, &mapping, Some(&ident.name), span);
            } else {
                self.report_no_function(&ident.name, &candidate_ids, arguments, &arg_types, span);
            }
            return (Type::Unknown, arg_types);
        }
        let Some(fit) = self.best_fit(
            &ident.name,
            found.fits,
            |candidate| signature_text(&ident.name, &candidate.params),
            span,
        ) else {
            return (Type::Unknown, arg_types);
        };
        let (candidate, mut mapping) = (fit.signature, fit.mapping);
        let callee = Callee {
            name: &ident.name,
            is_method: false,
            type_params: &candidate.type_params,
            bounds: &candidate.bounds,
            return_type: &candidate.return_type,
        };
        if !self.complete_bindings(&callee, expected, &mut mapping, span) {
            return (Type::Unknown, arg_types);
        }
        let return_type = candidate.return_type.substitute(&mapping);
        let declared = (&candidate.params[..], &candidate.return_type, &candidate.type_params[..]);
        self.record_callable(
            span,
            candidate.source.name.span,
            false,
            declared,
            &mapping,
            &return_type,
        );
        self.record_function_monomorph(&candidate, &mapping, span);
        let params: Vec<Type> =
            candidate.params.iter().map(|param| param.substitute(&mapping)).collect();
        let callee =
            Type::Function { params: params.clone(), return_type: Box::new(return_type.clone()) };
        if !candidate.type_params.is_empty() {
            let arguments =
                candidate.type_params.iter().map(|param| mapping[param].to_ast()).collect();
            // The rewrite reads the callee's type back from the tree.
            let key = Type::from_ast(&callee.to_ast()).canonical_key();
            self.call_type_arguments.entry(site_key(span)).or_default().insert(key, arguments);
        }
        set_expression_type(function_expr, callee);
        let variadic = candidate
            .source
            .parameters
            .iter()
            .any(|p| p.is_variadic)
            .then(|| params.last())
            .flatten();
        self.settle_arguments(arguments, &params, variadic);
        (return_type, arg_types)
    }

    fn report_no_function(
        &mut self,
        name: &str,
        candidate_ids: &[SymbolId],
        arguments: &[ast::Expression],
        arg_types: &[Type],
        span: Span,
    ) {
        let candidates: Vec<String> = candidate_ids
            .iter()
            .filter_map(|id| self.function_symbols.get(id))
            .map(|candidate| signature_text(name, &candidate.params))
            .collect();
        // With one plain candidate of the right arity, say which argument does
        // not convert and how to fix it (#214).
        let only = match candidate_ids {
            [only] => self.function_symbols.get(only),
            _ => None,
        };
        let hint = only
            .filter(|c| c.type_params.is_empty() && c.params.len() == arg_types.len())
            .map(|c| self.argument_rejection_hint(arguments, arg_types, &c.params, 0))
            .unwrap_or_default();
        let message =
            msg::no_matching_overload(name, &argument_description(arg_types), &candidates, "");
        self.error(format!("{message}{hint}"), span);
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn resolve_method_overload(
        &mut self,
        receiver_ty: &Type,
        method: &ast::Identifier,
        arguments: &[ast::Expression],
        style: MethodCallStyle,
        expected: Option<&Type>,
        chain: Option<&ChainExpectation>,
        site: MethodSite,
    ) -> Type {
        let span = site.span;
        // An array method hides a Slice method of the same name, as an
        // inherent method does; other sequence calls borrow receiver[:].
        // Codegen applies the same name rule.
        let direct =
            self.methods.contains_key(&(self.method_key(receiver_ty), method.name.clone()));
        let slice_view = receiver_ty
            .strip_refs()
            .sequence_element()
            .filter(|_| !direct)
            .map(|element| Type::Slice { element: Box::new(element.clone()) });
        let written_ty = receiver_ty;
        let receiver_ty = slice_view.as_ref().unwrap_or(receiver_ty);
        // A lambda with untyped parameters takes them from the method's
        // function-type parameter once the receiver fixes its types
        // (`v.iter().filter((x) => ...)` types `x` as `&i64`), and its return
        // type from what the chain expects (`map`'s `Out`, #210).
        let mut checked_lambdas: Vec<Option<Type>> = vec![None; arguments.len()];
        if !self.is_current_type_param(receiver_ty) {
            for (index, argument) in arguments.iter().enumerate() {
                if let ast::ExpressionKind::Lambda { parameters, .. } = argument.kind.as_ref()
                    && (parameters.iter().any(|p| p.type_annotation.is_none()) || chain.is_some())
                    && let Some((expected_fn, from_bound)) = self.lambda_argument_expectation(
                        receiver_ty,
                        &method.name,
                        index,
                        arguments.len(),
                        style,
                        chain,
                    )
                {
                    if from_bound {
                        self.allow_capturing_argument(argument.span);
                    }
                    checked_lambdas[index] = Some(self.check_expr(argument, Some(&expected_fn)));
                }
            }
        }
        let arg_types: Vec<Type> = arguments
            .iter()
            .enumerate()
            .map(|(index, arg)| {
                if let Some(ty) = checked_lambdas[index].take() {
                    ty
                } else if !self.is_current_type_param(receiver_ty)
                    && Self::needs_expected_type(arg)
                    && let Some(expected_arg) = self.method_argument_expectation(
                        receiver_ty,
                        &method.name,
                        index,
                        arguments.len(),
                        style,
                        chain,
                    )
                {
                    let expected_arg = Self::expected_argument_value_type(&expected_arg);
                    self.check_expr(arg, Some(expected_arg))
                } else {
                    self.check_expr_with_literal_naturals(arg)
                }
            })
            .collect();

        // A type parameter can share its name with a concrete type in scope
        // (`ChainIter<A, ..>` beside a user `struct A`); its methods are only
        // known at instantiation, so never resolve against the concrete type.
        let errors_before = self.errors.len();
        let resolved = if self.is_current_type_param(receiver_ty) {
            None
        } else {
            self.resolve_method_overload_types(
                receiver_ty,
                &method.name,
                &arg_types,
                Some(arguments),
                style,
                expected,
                site,
            )
        };
        if let Some(ty) = resolved {
            return ty;
        }
        // A tie already explains the failure. Reporting no match contradicts it.
        if self.errors.len() != errors_before {
            return Type::Unknown;
        }
        // A type parameter's methods come only from its declared bounds
        // (#179): typed from the trait, or an error.
        let bound = self.bounded_receiver_name(receiver_ty);
        if bound.is_some() || self.is_bare_type_param(receiver_ty) {
            let (ty, chosen) = match bound {
                Some(param) => self.resolve_bound_method(
                    receiver_ty,
                    &param,
                    method,
                    arguments,
                    &arg_types,
                    style,
                    span,
                ),
                None => (expected.cloned().unwrap_or(Type::Unknown), None),
            };
            self.require_method(receiver_ty, &method.name, arg_types, chosen, style, site);
            return ty;
        }
        if let Some(problem) = self.missing_slice_view(written_ty, Some(&method.name)) {
            self.error(problem, span);
            return Type::Unknown;
        }
        // Only a `&mut self` method fits: the receiver is what's wrong.
        if let Type::Reference { is_mutable: false, inner } = receiver_ty {
            let mutable = Type::Reference { is_mutable: true, inner: inner.clone() };
            if self
                .resolve_method_overload_types(
                    &mutable,
                    &method.name,
                    &arg_types,
                    Some(arguments),
                    style,
                    expected,
                    MethodSite::probe(span),
                )
                .is_some()
            {
                self.error(msg::CANNOT_WRITE_THROUGH_SHARED, span);
                return Type::Unknown;
            }
        }
        self.report_no_method(receiver_ty, &method.name, &arg_types, span);
        Type::Unknown
    }

    fn report_no_method(&mut self, receiver_ty: &Type, name: &str, arg_types: &[Type], span: Span) {
        let owner = self.method_key(receiver_ty);
        if let Some((Type::Function { params, .. }, _)) =
            self.callable_signature(receiver_ty.strip_refs()).filter(|_| name == "__call")
        {
            let given = argument_description(arg_types);
            self.error(msg::lambda_call_mismatch(&signature_text("", &params), &given), span);
            return;
        }
        let candidates: Vec<String> = self
            .methods
            .get(&(owner.clone(), name.to_string()))
            .into_iter()
            .flatten()
            .filter_map(|id| self.method_symbols.get(id))
            .map(|candidate| signature_text(name, &candidate.params))
            .collect();
        if candidates.is_empty() {
            let known: Vec<&str> = self
                .methods
                .keys()
                .filter(|(ty, _)| *ty == owner)
                .map(|(_, method)| method.as_str())
                .collect();
            let suggestion = crate::diagnostics::find_best_match(name, known);
            let message =
                msg::unknown_method(name, receiver_ty.strip_refs(), suggestion.as_deref());
            self.unknown_name(message, span, name, suggestion);
        } else {
            self.error(
                msg::no_matching_overload(name, &argument_description(arg_types), &candidates, ""),
                span,
            );
        }
    }

    /// Why an array or tuple has no Slice methods, or cannot be iterated when
    /// `method` is `None`.
    pub(super) fn missing_slice_view(&self, ty: &Type, method: Option<&str>) -> Option<String> {
        let sequence = ty.strip_refs();
        if !matches!(sequence, Type::Array { .. } | Type::Tuple(_))
            || self.methods.contains_key(&(
                self.method_key(sequence),
                method.unwrap_or("into_iter").to_string(),
            ))
        {
            return None;
        }
        let Some(element) = sequence.sequence_element() else {
            return Some(msg::mixed_sequence(sequence, method));
        };
        let view = self.method_key(&Type::Slice { element: Box::new(element.clone()) });
        (!self.methods.keys().any(|(owner, name)| *owner == view && name == "iter"))
            .then(|| msg::slice_view_needs_import(sequence, method))
    }

    /// The type a method's owner pattern is matched against.
    fn owner_target<'a>(candidate: &MethodSig, receiver_ty: &'a Type) -> &'a Type {
        match &candidate.owner {
            Type::Reference { .. } | Type::Pointer { .. } => receiver_ty,
            _ => Self::method_owner_type(receiver_ty),
        }
    }

    /// The `name` methods callable on `receiver_ty` with `arg_count` fixed
    /// arguments, each with the type arguments the receiver binds.
    fn methods_of_arity<'a>(
        &'a self,
        receiver_ty: &'a Type,
        name: &str,
        arg_count: usize,
        style: MethodCallStyle,
    ) -> Option<impl Iterator<Item = (&'a MethodSig, HashMap<String, Type>)>> {
        let ids = self.methods.get(&(self.method_key(receiver_ty), name.to_string()))?;
        Some(ids.iter().filter_map(move |id| {
            let candidate = self.method_symbols.get(id)?;
            let is_instance = candidate.is_instance();
            if is_instance != (style == MethodCallStyle::Instance)
                || candidate.params.len() != arg_count + usize::from(is_instance)
                || candidate.has_variadic_parameter()
            {
                return None;
            }
            let mut mapping = HashMap::default();
            let target = Self::owner_target(candidate, receiver_ty);
            self.infer_type_params(&candidate.owner, target, &candidate.type_params, &mut mapping)
                .then_some((candidate, mapping))
        }))
    }

    /// Whether `expr` contains a bare enum constructor (`Some`, `None`, `Ok`,
    /// `Err`) or an unspecialized `Optional.None` / `Result.Ok(...)` /
    /// `Result.Err(...)` that needs the parameter's type to resolve, or a
    /// range of literals, which take their type from a `Range<T>` parameter.
    pub(super) fn needs_expected_type(expr: &ast::Expression) -> bool {
        use ast::ExpressionKind as E;
        let tail = |block: &ast::Block| match block.statements.last().map(|s| &s.kind) {
            Some(ast::StatementKind::Expression(value)) => Self::needs_expected_type(value),
            _ => false,
        };
        match expr.kind.as_ref() {
            E::Identifier(ident) => ident.name == "None",
            E::Binary { left, operator, right } if operator.is_range() => {
                Self::is_context_typed_literal(left) && Self::is_context_typed_literal(right)
            }
            E::Call { function, .. } => matches!(
                function.kind.as_ref(),
                E::Identifier(ident) if matches!(ident.name.as_str(), "Some" | "Ok" | "Err")
            ),
            E::MethodCall { receiver, .. } => matches!(
                receiver.kind.as_ref(),
                E::Identifier(ident) if matches!(ident.name.as_str(), "Optional" | "Result")
            ),
            E::FieldAccess { object, .. } => matches!(
                object.kind.as_ref(),
                E::Identifier(ident) if matches!(ident.name.as_str(), "Optional" | "Result")
            ),
            E::Move(inner) | E::Comptime(inner) => Self::needs_expected_type(inner),
            E::Ternary { then_expr, else_expr, .. } => {
                Self::needs_expected_type(then_expr) || Self::needs_expected_type(else_expr)
            }
            E::If { then_branch, else_branch, .. } => {
                tail(then_branch) || else_branch.as_ref().is_some_and(tail)
            }
            E::Block(block) => tail(block),
            E::Match { arms, .. } => arms.iter().any(|arm| Self::needs_expected_type(&arm.body)),
            E::Tuple(items) => items.iter().any(Self::needs_expected_type),
            _ => false,
        }
    }

    /// An immutable `&T` parameter lends a `T`, so a bare constructor passed
    /// for it constructs `T`.
    pub(super) fn expected_argument_value_type(param: &Type) -> &Type {
        match param {
            Type::Reference { is_mutable: false, inner } => inner.as_ref(),
            other => other,
        }
    }

    /// The parameter type that argument `index` of `receiver_ty.name(...)`
    /// expects, with the receiver's type parameters bound, when every
    /// candidate with `arg_count` arguments agrees on it and it mentions no
    /// unbound method type parameter.
    fn method_argument_expectation(
        &self,
        receiver_ty: &Type,
        name: &str,
        index: usize,
        arg_count: usize,
        style: MethodCallStyle,
        chain: Option<&ChainExpectation>,
    ) -> Option<Type> {
        let offset = usize::from(style == MethodCallStyle::Instance);
        let mut found: Option<Type> = None;
        for (candidate, mut mapping) in
            self.methods_of_arity(receiver_ty, name, arg_count, style)?
        {
            if let Some(chain) = chain {
                self.solve_from_chain(candidate, receiver_ty, chain, &mut mapping);
            }
            let param = self
                .substitute_self_type(&candidate.params[offset + index], receiver_ty)
                .substitute(&mapping);
            let unbound: HashMap<String, Type> = candidate
                .type_params
                .iter()
                .filter(|param| !mapping.contains_key(*param))
                .map(|param| (param.clone(), Type::Unknown))
                .collect();
            if param.substitute(&unbound) != param {
                return None;
            }
            match &found {
                Some(previous) if *previous != param => return None,
                _ => found = Some(param),
            }
        }
        found
    }

    /// The function type that argument `index` of `receiver_ty.name(...)`
    /// expects, with the receiver's type parameters bound, when every
    /// candidate with `arg_count` arguments agrees on it. A return type that
    /// names a method type parameter (`map`'s `Out`) is left unknown for the
    /// lambda's body to decide. None when no candidate fits or a parameter
    /// type still names an unbound type parameter.
    fn lambda_argument_expectation(
        &self,
        receiver_ty: &Type,
        name: &str,
        index: usize,
        arg_count: usize,
        style: MethodCallStyle,
        chain: Option<&ChainExpectation>,
    ) -> Option<(Type, bool)> {
        let offset = usize::from(style == MethodCallStyle::Instance);
        let mut found: Option<(Type, bool)> = None;
        for (candidate, mut mapping) in
            self.methods_of_arity(receiver_ty, name, arg_count, style)?
        {
            if let Some(chain) = chain {
                self.solve_from_chain(candidate, receiver_ty, chain, &mut mapping);
            }
            let param = self.substitute_self_type(&candidate.params[offset + index], receiver_ty);
            // A parameter typed by a callable-bound type parameter
            // (`F f` with `F{Out(Item)}`) expects its bound's signature (#217).
            let is_type_param = param
                .bare_name()
                .is_some_and(|name| candidate.type_params.iter().any(|p| p == name));
            let bound_signature = is_type_param
                .then(|| {
                    candidate
                        .bounds
                        .iter()
                        .filter(|predicate| predicate.bounded == param)
                        .flat_map(|predicate| predicate.bounds.iter())
                        .find_map(|bound| crate::traits::callable_bound_signature(&bound.trait_ref))
                        .map(Type::from_ast)
                })
                .flatten();
            let from_bound = bound_signature.is_some();
            let param = bound_signature.unwrap_or(param);
            let Type::Function { params, return_type } = param.substitute(&mapping) else {
                continue;
            };
            let unbound: HashMap<String, Type> = candidate
                .type_params
                .iter()
                .filter(|param| !mapping.contains_key(*param))
                .map(|param| (param.clone(), Type::Unknown))
                .collect();
            let mentions_unbound = |ty: &Type| ty.substitute(&unbound) != *ty;
            if params.iter().any(mentions_unbound) {
                continue;
            }
            let return_type =
                if mentions_unbound(&return_type) { Type::Unknown } else { *return_type };
            let expected =
                (Type::Function { params, return_type: Box::new(return_type) }, from_bound);
            match &found {
                Some(previous) if *previous != expected => return None,
                _ => found = Some(expected),
            }
        }
        found
    }

    /// Binds `candidate`'s own type parameters that the receiver leaves open
    /// (`map`'s `Out`) from what the chain expects: each open parameter
    /// becomes a placeholder, the chained calls' declared result types are
    /// applied to it, and the result is matched against the expected type.
    /// A parameter that cannot be solved stays open for the arguments to
    /// decide; nothing is guessed.
    fn solve_from_chain(
        &self,
        candidate: &MethodSig,
        receiver_ty: &Type,
        chain: &ChainExpectation,
        mapping: &mut HashMap<String, Type>,
    ) {
        let open: Vec<&String> =
            candidate.type_params.iter().filter(|param| !mapping.contains_key(*param)).collect();
        if open.is_empty() {
            return;
        }
        let mut placeholders: Vec<String> = Vec::new();
        let mut with_placeholders = mapping.clone();
        for param in &open {
            let placeholder = format!("?{param}");
            with_placeholders.insert(
                (*param).clone(),
                Type::Named { path: vec![placeholder.clone()], generics: Vec::new() },
            );
            placeholders.push(placeholder);
        }
        let returned = self.substitute_self_type(&candidate.return_type, receiver_ty);
        let mut result = returned.substitute(&with_placeholders);
        for (depth, (name, arg_count, style)) in chain.calls.iter().enumerate() {
            let Some(next) = self.chained_result_type(
                &result,
                name,
                *arg_count,
                *style,
                depth,
                &mut placeholders,
            ) else {
                return;
            };
            result = next;
        }
        let mut solved = HashMap::default();
        if !self.infer_type_params(&result, &chain.expected, &placeholders, &mut solved) {
            return;
        }
        for param in open {
            if let Some(ty) = solved.get(&format!("?{param}"))
                && !ty.contains_unknown()
            {
                mapping.insert(param.clone(), ty.clone());
            }
        }
    }

    /// The declared result type of `receiver_ty.name(..)` with `arg_count`
    /// arguments, when every such candidate agrees on it. The candidate's own
    /// open type parameters become placeholders (pushed to `placeholders`)
    /// that match anything.
    fn chained_result_type(
        &self,
        receiver_ty: &Type,
        name: &str,
        arg_count: usize,
        style: MethodCallStyle,
        depth: usize,
        placeholders: &mut Vec<String>,
    ) -> Option<Type> {
        let mut found: Option<Type> = None;
        for (candidate, mut mapping) in
            self.methods_of_arity(receiver_ty, name, arg_count, style)?
        {
            for param in &candidate.type_params {
                if !mapping.contains_key(param) {
                    let placeholder = format!("?{depth}{param}");
                    mapping.insert(
                        param.clone(),
                        Type::Named { path: vec![placeholder.clone()], generics: Vec::new() },
                    );
                    if !placeholders.contains(&placeholder) {
                        placeholders.push(placeholder);
                    }
                }
            }
            let result =
                self.substitute_self_type(&candidate.return_type, receiver_ty).substitute(&mapping);
            match &found {
                Some(previous) if *previous != result => return None,
                _ => found = Some(result),
            }
        }
        found
    }

    /// The type arguments the receiver and the expected type bind for
    /// `candidate`, or `None` when the receiver is not its owner.
    fn bind_owner(
        &self,
        candidate: &MethodSig,
        target: &Type,
        expected: Option<&Type>,
    ) -> Option<HashMap<String, Type>> {
        let mut mapping = HashMap::default();
        if !self.infer_type_params(&candidate.owner, target, &candidate.type_params, &mut mapping) {
            // A receiver with fewer generics than the owner pattern leaves the
            // rest for the arguments to decide.
            let owner_params = self.owner_type_param_names(&candidate.owner);
            if owner_params.is_empty()
                || !self.infer_type_params(&candidate.owner, target, &owner_params, &mut mapping)
            {
                return None;
            }
        }
        // A bare generic receiver (`Result.ok(x)`) leaves the owner's type
        // params unmapped. Fill them from the expected type when it names the
        // same generic with concrete args, so `Result<i32, Error> r =
        // Result.ok(x);` infers E from the LHS.
        if mapping.len() < candidate.type_params.len()
            && let Some(Type::Named { path: expected_path, generics: expected_args }) = expected
            && let Type::Named { path, generics } = &candidate.owner
            && path == expected_path
            && generics.len() == expected_args.len()
        {
            for (param, argument) in generics.iter().zip(expected_args) {
                if let Type::Named { path, .. } = param
                    && let [name] = path.as_slice()
                    && candidate.type_params.contains(name)
                {
                    mapping.entry(name.clone()).or_insert_with(|| argument.clone());
                }
            }
        }
        Some(mapping)
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn resolve_method_overload_types(
        &mut self,
        receiver_ty: &Type,
        name: &str,
        arg_types: &[Type],
        arg_exprs: Option<&[ast::Expression]>,
        style: MethodCallStyle,
        expected: Option<&Type>,
        site: MethodSite,
    ) -> Option<Type> {
        let span = site.span;
        let key = (self.method_key(receiver_ty), name.to_string());
        let candidate_ids = self.methods.get(&key).cloned()?;
        let instance = style == MethodCallStyle::Instance;
        let call = Arguments { types: arg_types, expressions: arg_exprs, lends: false };
        let mut found = Fits::new();
        let mut private_found = Fits::new();
        for candidate_id in candidate_ids {
            let Some(candidate) = self.method_symbols.get(&candidate_id).cloned() else {
                continue;
            };
            if candidate.is_instance() != instance {
                continue;
            }
            let target = Self::owner_target(&candidate, receiver_ty);
            let Some(mut mapping) = self.bind_owner(&candidate, target, expected) else {
                continue;
            };
            // An impl can list the trait's names in another order. A copied
            // default can have others, in the trait's order.
            let own: Vec<_> =
                Self::type_param_names(candidate.source_method.generics.as_ref()).collect();
            for (index, (name, argument)) in site.type_arguments.iter().enumerate() {
                let param = if own.contains(name) { Some(name) } else { own.get(index) };
                mapping.extend(param.map(|param| (param.clone(), argument.clone())));
            }
            let variadic = candidate.has_variadic_parameter();
            let takes_receiver =
                instance && (variadic || candidate.params.len() == arg_types.len() + 1);
            if !variadic && !takes_receiver && candidate.params.len() != arg_types.len() {
                continue;
            }
            let mut score = 0;
            if takes_receiver {
                let receiver_param = self.substitute_self_type(&candidate.params[0], receiver_ty);
                let (pattern, actual) = Self::receiver_inference(
                    &receiver_param,
                    &candidate.owner,
                    receiver_ty,
                    target,
                );
                if !self.infer_type_params(pattern, actual, &candidate.type_params, &mut mapping)
                    || !self.receiver_compatible(
                        &receiver_param.substitute(&mapping),
                        receiver_ty,
                        &mut score,
                    )
                {
                    continue;
                }
            }
            let skip = usize::from(takes_receiver);
            let params: Vec<Type> = candidate.params[skip..]
                .iter()
                .map(|param| self.substitute_self_type(param, receiver_ty))
                .collect();
            let arguments = Arguments { lends: !variadic, ..call };
            let Some(argument_score) = self.arguments_score(
                &params,
                variadic,
                &arguments,
                &candidate.type_params,
                &mut mapping,
            ) else {
                continue;
            };
            let rank = Self::initializer_rank(
                &candidate.params[skip..],
                arg_exprs.unwrap_or_default(),
                variadic,
                score + argument_score,
            );
            let (bounds, type_params) = (candidate.bounds.clone(), candidate.type_params.clone());
            let accessible =
                !matches!(candidate.source_method.visibility, ast::Visibility::Private)
                    || !self
                        .sources
                        .outside_file(candidate.source_method.name.span.file, site.span.file);
            let fits_target = if accessible { &mut found } else { &mut private_found };
            self.admit(fits_target, &bounds, &type_params, mapping, rank, candidate, span);
        }

        if found.fits.is_empty() {
            if let Some(private_fit) = private_found.fits.first() {
                self.error(
                    msg::private_member("method", &private_fit.signature.owner, name),
                    site.span,
                );
                return Some(Type::Unknown);
            }
            if let Some((bounds, mapping)) = found.unmet {
                self.bounds_satisfied(&bounds, &mapping, Some(name), span);
            }
            return None;
        }
        // A call through a trait bound resolves to that trait's method (`trait.same-name`).
        if let Some(of_trait) = site.of_trait {
            found.fits.retain(|fit| {
                fit.signature.matches_trait(of_trait, site.of_trait_args, &fit.mapping)
            });
            if found.fits.is_empty() {
                if let Some((bounds, mapping)) = found.unmet {
                    self.bounds_satisfied(&bounds, &mapping, Some(name), span);
                }
                return None;
            }
        }
        let fit = self.best_fit(name, found.fits, |candidate| candidate.text(name), span)?;
        let (candidate, mut mapping) = (fit.signature, fit.mapping);
        let callee = Callee {
            name,
            is_method: true,
            type_params: &candidate.type_params,
            bounds: &candidate.bounds,
            return_type: &candidate.return_type,
        };
        if !self.complete_bindings(&callee, expected, &mut mapping, span) {
            return Some(Type::Unknown);
        }
        let return_type = candidate.return_type.substitute(&mapping);
        let declared = (&candidate.params[..], &candidate.return_type, &candidate.type_params[..]);
        self.record_callable(
            span,
            candidate.source_method.name.span,
            true,
            declared,
            &mapping,
            &return_type,
        );
        if instance {
            // A body checked once per instantiation may select a by-value
            // overload in only some of them; any one makes the call a move.
            *self
                .consuming_method_calls
                .entry(((span.file, span.start, span.end, span.expansion), name.to_string()))
                .or_default() |=
                candidate.source_method.method_kind == ast::MethodKind::InstanceValue;
        }
        self.record_method_monomorph(&candidate, &mapping, span);
        if let Some(methods) = site.methods
            && (!candidate.type_params.is_empty() || candidate.source_impl.trait_ref.is_some())
        {
            let instance = MethodInstance::new(
                &candidate.source_impl,
                &candidate.source_method,
                mapping.clone(),
            );
            methods.set(ast::MethodCallee {
                name: name.to_string(),
                choice: ast::MethodChoice::Declared(ast::DeclaredMethod {
                    declaration: method_declaration(
                        &candidate.source_impl,
                        &candidate.source_method,
                    ),
                    type_arguments: candidate
                        .type_params
                        .iter()
                        .map(|param| mapping[param].clone())
                        .collect(),
                    signature: instance.signature(),
                }),
            });
        }
        // The parameters after the receiver, as this call binds them.
        let params: Vec<Type> = candidate
            .params
            .iter()
            .map(|param| self.substitute_self_type(param, receiver_ty).substitute(&mapping))
            .collect();
        let (receiver, params) = params.split_at(usize::from(instance).min(params.len()));
        let variadic = candidate.has_variadic_parameter().then(|| params.last()).flatten();
        if !self.lambdas.frames.is_empty()
            && let [receiver] = receiver
        {
            self.capture_method_receiver(span, receiver);
        }
        if let Some(arguments) = arg_exprs {
            self.settle_arguments(arguments, params, variadic);
        }
        Some(return_type)
    }

    /// Resolves `Trait.method(receiver_arg, rest...)` on a concrete receiver
    /// argument type, matching all arguments against the trait impl's full
    /// parameter list `[self, rest...]`.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn resolve_trait_qualified_method(
        &mut self,
        arg0_ty: &Type,
        trait_name: &str,
        trait_args: &[Type],
        method: &ast::Identifier,
        arguments: &[ast::Expression],
        expected: Option<&Type>,
        site: MethodSite,
    ) -> Type {
        let span = site.span;
        let name = method.name.as_str();
        let mut arg_types = Vec::with_capacity(arguments.len());
        arg_types.push(arg0_ty.clone());
        for arg in &arguments[1..] {
            arg_types.push(self.check_expr_with_literal_naturals(arg));
        }
        let key = (self.method_key(arg0_ty), name.to_string());
        let candidate_ids = self.methods.get(&key).cloned().unwrap_or_default();
        let call = Arguments { types: &arg_types, expressions: Some(arguments), lends: false };
        let mut found = Fits::new();
        let mut private_found = Fits::new();
        let expected_trait_args = (!trait_args.is_empty()).then_some(trait_args);
        for candidate_id in candidate_ids {
            let Some(candidate) = self.method_symbols.get(&candidate_id).cloned() else {
                continue;
            };
            if !candidate.is_instance() || !candidate.is_of_trait(trait_name) {
                continue;
            }
            let target = Self::owner_target(&candidate, arg0_ty);
            let Some(mut mapping) = self.bind_owner(&candidate, target, expected) else {
                continue;
            };
            // Bind any impl type parameters appearing in `impl<...> Trait<...> for Owner`.
            if let Some(expected_args) = expected_trait_args
                && let Some(trait_ref) = &candidate.source_impl.trait_ref
            {
                let declared_args: Vec<Type> =
                    trait_ref.generics.iter().flatten().map(Type::from_ast).collect();
                if declared_args.len() != expected_args.len() {
                    continue;
                }
                let mut ok = true;
                for (pattern, actual) in declared_args.iter().zip(expected_args) {
                    if !self.infer_type_params(
                        pattern,
                        actual,
                        &candidate.type_params,
                        &mut mapping,
                    ) {
                        ok = false;
                        break;
                    }
                }
                if !ok {
                    continue;
                }
            }
            let variadic = candidate.has_variadic_parameter();
            if !variadic && candidate.params.len() != arg_types.len() {
                continue;
            }
            let params: Vec<Type> = candidate
                .params
                .iter()
                .map(|param| self.substitute_self_type(param, arg0_ty))
                .collect();
            let args_view = Arguments { lends: !variadic, ..call };
            let Some(score) = self.arguments_score(
                &params,
                variadic,
                &args_view,
                &candidate.type_params,
                &mut mapping,
            ) else {
                continue;
            };
            if !candidate.matches_trait(trait_name, expected_trait_args, &mapping) {
                continue;
            }
            let rank = Self::initializer_rank(&candidate.params, arguments, variadic, score);
            let (bounds, type_params) = (candidate.bounds.clone(), candidate.type_params.clone());
            let accessible =
                !matches!(candidate.source_method.visibility, ast::Visibility::Private)
                    || !self
                        .sources
                        .outside_file(candidate.source_method.name.span.file, span.file);
            let fits_target = if accessible { &mut found } else { &mut private_found };
            self.admit(fits_target, &bounds, &type_params, mapping, rank, candidate, span);
        }
        if found.fits.is_empty() {
            if let Some(private_fit) = private_found.fits.first() {
                self.error(msg::private_member("method", &private_fit.signature.owner, name), span);
                return Type::Unknown;
            }
            if let Some((bounds, mapping)) = found.unmet {
                self.bounds_satisfied(&bounds, &mapping, Some(name), span);
                return Type::Unknown;
            }
            let trait_declares = self
                .bound_trait_sigs
                .get(trait_name)
                .is_some_and(|sig| sig.methods.contains_key(name));
            let owner_ty = arg0_ty.strip_refs();
            if !trait_declares {
                self.error(msg::trait_has_no_method(trait_name, name), span);
            } else if !self.has_trait_impl(trait_name, owner_ty, trait_args, 0) {
                self.error(msg::type_does_not_implement_trait(owner_ty, trait_name), span);
            } else {
                self.error(
                    format!(
                        "no matching overload for '{trait_name}.{name}' with argument types ({})",
                        arg_types.iter().map(ToString::to_string).collect::<Vec<_>>().join(", ")
                    ),
                    span,
                );
            }
            return Type::Unknown;
        }
        let Some(fit) = self.best_fit(name, found.fits, |candidate| candidate.text(name), span)
        else {
            return Type::Unknown;
        };
        let (candidate, mut mapping) = (fit.signature, fit.mapping);
        let callee = Callee {
            name,
            is_method: true,
            type_params: &candidate.type_params,
            bounds: &candidate.bounds,
            return_type: &candidate.return_type,
        };
        if !self.complete_bindings(&callee, expected, &mut mapping, span) {
            return Type::Unknown;
        }
        let return_type = candidate.return_type.substitute(&mapping);
        let declared = (&candidate.params[..], &candidate.return_type, &candidate.type_params[..]);
        self.record_callable(
            span,
            candidate.source_method.name.span,
            true,
            declared,
            &mapping,
            &return_type,
        );
        self.record_method_monomorph(&candidate, &mapping, span);
        if let Some(methods) = site.methods {
            let instance = MethodInstance::new(
                &candidate.source_impl,
                &candidate.source_method,
                mapping.clone(),
            );
            methods.set(ast::MethodCallee {
                name: name.to_string(),
                choice: ast::MethodChoice::Declared(ast::DeclaredMethod {
                    declaration: method_declaration(
                        &candidate.source_impl,
                        &candidate.source_method,
                    ),
                    type_arguments: candidate
                        .type_params
                        .iter()
                        .map(|param| mapping[param].clone())
                        .collect(),
                    signature: instance.signature(),
                }),
            });
        }
        let all_params: Vec<Type> = candidate
            .params
            .iter()
            .map(|param| self.substitute_self_type(param, arg0_ty).substitute(&mapping))
            .collect();
        let variadic = candidate.has_variadic_parameter().then(|| all_params.last()).flatten();
        self.settle_arguments(arguments, &all_params, variadic);
        return_type
    }
}
