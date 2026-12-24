//! Stage0 `#[kernel]` validation, invocation-ownership enforcement, strict
//! full-overwrite analysis, and dispatcher lowering.
//!
//! Runs right before `const_generics::lower` (both on root/unit ASTs and on
//! imported `.agm` templates), so any `<const i64 D>` parameters on a kernel
//! specialize naturally through the existing const-generic resolver.

use std::sync::atomic::{AtomicUsize, Ordering};

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use crate::attributes;
use crate::lexer::Span;
use crate::parser::ast::*;
use crate::parser::visit::{
    Visit, VisitMut, walk_block_mut, walk_expression, walk_expression_mut, walk_local, walk_local_mut, walk_statement,
};
use crate::semantic::const_generics::flow::{assignment, pattern_names};
use crate::semantic::typeck::TypeError;

static SYNTHETIC_SPAN_SEQ: AtomicUsize = AtomicUsize::new(1);

/// Lowered functions that hold a kernel's original body.
pub(crate) const KERNEL_BODY_PREFIXES: [&str; 2] = ["__kernel_body_", "__kernel_value_"];

// Parameter names may not start with `__agk_`, so these never collide.
const DEVICE_NAME: &str = "__agk_dev";
const LAUNCH_NAME: &str = "__agk_launch";
const RESULT_NAME: &str = "__agk_result";

#[derive(Clone)]
enum KernelParamKind {
    Input { elem: Type, rank: Type },
    Output { elem: Type, rank: Type, full_overwrite: bool },
    Uniform { ty: Type },
}

#[derive(Clone)]
struct KernelParam {
    name: Identifier,
    orig_type: Type,
    kind: KernelParamKind,
    span: Span,
}

struct KernelSpec {
    name: Identifier,
    generics: Option<Generics>,
    rank: Type,
    grid_param: Identifier,
    params: Vec<KernelParam>,
    /// Element type of a kernel that returns its element.
    returns: Option<Type>,
    visibility: Visibility,
    attributes: Vec<Attribute>,
    body: Block,
    span: Span,
}

/// Lowers every `#[kernel]` item in `program` into its body helper, argument
/// pack struct, device entry wrapper, and the host functions `<name>` and
/// `try_<name>`.
pub fn lower(program: &mut Program) -> Result<(), TypeError> {
    let mut out = Vec::with_capacity(program.items.len());
    let mut names = HashSet::default();
    for item in std::mem::take(&mut program.items) {
        let Some(attr) = attributes::kernel_attribute(&item.attributes).cloned() else {
            out.push(item);
            continue;
        };
        if !attr.args.is_empty() {
            return Err(err(attr.span, "#[kernel] takes no arguments"));
        }
        let ItemKind::Function(func) = item.kind else {
            return Err(err(
                attr.span,
                "#[kernel] can only be applied to top-level functions",
            ));
        };
        let name = &func.name;
        if !names.insert(name.name.clone()) {
            return Err(err(
                name.span,
                format!("#[kernel] '{0}' is already defined; kernels cannot be overloaded", name.name),
            ));
        }
        let spec = validate_kernel(func, item.visibility, item.attributes, item.span)?;
        emit_kernel(spec, &mut out);
    }
    program.items = out;
    Ok(())
}

fn err(span: Span, message: impl Into<String>) -> TypeError {
    TypeError {
        message: message.into(),
        span,
    }
}

/// Fresh synthetic span with unique `(start, end)` and `file = 0` so stage0's
/// span-keyed resolution tables never collide across generated expressions or
/// const-generic specializations.
fn syn_span(base: Span) -> Span {
    let id = SYNTHETIC_SPAN_SEQ.fetch_add(2, Ordering::Relaxed);
    Span {
        start: id,
        end: id + 1,
        file: 0,
        start_line: base.start_line,
        start_col: base.start_col,
        end_line: base.end_line,
        end_col: base.end_col,
        expansion: 0,
    }
}

fn validate_kernel(
    mut func: FunctionItem,
    visibility: Visibility,
    mut attrs: Vec<Attribute>,
    span: Span,
) -> Result<KernelSpec, TypeError> {
    if func.is_variadic {
        return Err(err(func.name.span, "#[kernel] functions cannot be variadic"));
    }
    if let Some(g) = &func.generics {
        let has_type = g
            .params
            .iter()
            .any(|p| matches!(p, GenericParam::Type(_)));
        let has_const = g
            .params
            .iter()
            .any(|p| matches!(p, GenericParam::Const { .. }));
        if has_type && !has_const {
            return Err(err(
                func.name.span,
                "#[kernel] with type parameters requires a const rank parameter (e.g. <T{Copy}, const i64 D>) in stage0",
            ));
        }
    }
    let returns = func
        .return_type
        .take()
        .filter(|ret| !matches!(ret.kind.as_ref(), TypeKind::Primitive(PrimitiveType::Void)));
    if func.parameters.is_empty() {
        return Err(err(
            func.name.span,
            "#[kernel] first parameter must be Kernel<D>",
        ));
    }
    let first = &func.parameters[0];
    let Some(rank) = match_named_generics(&first.param_type, "Kernel", 1) else {
        return Err(err(
            first.param_type.span,
            "#[kernel] first parameter must be Kernel<D>",
        ));
    };
    let rank = rank[0].clone();
    let rank_key = type_structural_key(&rank);
    let grid_param = first.name.clone();
    let first_type = first.param_type.clone();
    if grid_param.name.starts_with("__agk_") {
        return Err(err(
            grid_param.span,
            "#[kernel] parameter names starting with '__agk_' are reserved by the compiler",
        ));
    }

    let mut params = Vec::with_capacity(func.parameters.len() - 1);
    let mut output_names: Vec<String> = Vec::new();
    let mut input_names: HashSet<String> = HashSet::default();
    let mut output_set: HashSet<String> = HashSet::default();

    for param in func.parameters.into_iter().skip(1) {
        if param.name.name.starts_with("__agk_") {
            return Err(err(
                param.name.span,
                "#[kernel] parameter names starting with '__agk_' are reserved by the compiler",
            ));
        }
        if let Some(args) = match_named_generics(&param.param_type, "Input", 2) {
            let elem = args[0].clone();
            let rank = args[1].clone();
            input_names.insert(param.name.name.clone());
            params.push(KernelParam {
                name: param.name,
                orig_type: param.param_type,
                kind: KernelParamKind::Input { elem, rank },
                span: param.span,
            });
        } else if let Some(args) = match_named_generics(&param.param_type, "Output", 2) {
            let elem = args[0].clone();
            let rank = args[1].clone();
            if type_structural_key(&rank) != rank_key {
                return Err(err(
                    param.param_type.span,
                    "#[kernel] Output rank must match Kernel<D>",
                ));
            }
            output_names.push(param.name.name.clone());
            output_set.insert(param.name.name.clone());
            params.push(KernelParam {
                name: param.name,
                orig_type: param.param_type,
                kind: KernelParamKind::Output {
                    elem,
                    rank,
                    full_overwrite: false,
                },
                span: param.span,
            });
        } else {
            if match_named_generics(&param.param_type, "Tensor", 2).is_some() {
                return Err(err(
                    param.param_type.span,
                    "#[kernel] parameters take Input<T, D> to read a tensor or Output<T, D> to write one; pass the Tensor when calling the kernel",
                ));
            }
            validate_uniform_type(&param.param_type)?;
            params.push(KernelParam {
                name: param.name,
                orig_type: param.param_type.clone(),
                kind: KernelParamKind::Uniform {
                    ty: param.param_type,
                },
                span: param.span,
            });
        }
    }

    let has_grid_input = params.iter().any(|p| {
        matches!(&p.kind, KernelParamKind::Input { rank, .. } if type_structural_key(rank) == rank_key)
    });
    match &returns {
        None if output_names.is_empty() => {
            return Err(err(
                func.name.span,
                "#[kernel] must return its element, as in 'f32 name(...)', or write to an Output<T, D> parameter",
            ));
        }
        Some(ret) if !output_names.is_empty() => {
            return Err(err(
                ret.span,
                "#[kernel] either returns its element or writes to Output<T, D> parameters, not both",
            ));
        }
        Some(ret) if !has_grid_input => {
            return Err(err(
                ret.span,
                "#[kernel] that returns its element takes its grid from an Input<T, D> of rank D; without one, return void and write to an Output<T, D>",
            ));
        }
        Some(ret) => {
            if ["Tensor", "Input", "Output"]
                .iter()
                .any(|name| match_named_generics(ret, name, 2).is_some())
            {
                return Err(err(
                    ret.span,
                    "#[kernel] returns one element, as in 'f32 name(...)'; calling the kernel gives the Tensor",
                ));
            }
            validate_uniform_type(ret)?
        }
        None => {}
    }

    rewrite_index_sugar(&mut func.body, &grid_param.name, &input_names, &output_set, false)?;

    // Validate invocation-owned writes and raw-access restrictions, and collect
    // which outputs are read or escaped anywhere in the body.
    let mut body_check = BodyCheck {
        grid_param: &grid_param.name,
        inputs: &input_names,
        outputs: &output_set,
        output_reads_or_escapes: HashSet::default(),
        error: None,
    };
    body_check.block(&func.body);
    if let Some(error) = body_check.error {
        return Err(error);
    }

    // Strict full-overwrite proof: only an unconditional top-level
    // `out.set(k, expr);` before any statement that can return early, with no
    // `out.get(...)` anywhere in the body, qualifies.
    let unconditional_sets = collect_unconditional_sets(&func.body, &grid_param.name, &output_set);
    for p in &mut params {
        if let KernelParamKind::Output { full_overwrite, .. } = &mut p.kind {
            *full_overwrite = unconditional_sets.contains(&p.name.name)
                && !body_check.output_reads_or_escapes.contains(&p.name.name);
        }
    }

    // A helper can still change the body's `k` or a view's shape through a
    // borrow that only type checking sees, so outputs are reached through
    // copies that the body cannot name.
    rewrite_index_sugar(&mut func.body, &grid_param.name, &input_names, &output_set, true)?;
    let outputs = params
        .iter()
        .filter(|p| matches!(p.kind, KernelParamKind::Output { .. }))
        .map(|p| (&p.name.name, &p.orig_type));
    let copies: Vec<Statement> = std::iter::once((&grid_param.name, &first_type))
        .chain(outputs)
        .map(|(name, ty)| {
            let_stmt(&owned_name(name), ty.clone(), Some(id_expr(name, span)), span)
        })
        .collect();
    if copies.len() > 1 {
        func.body.statements.splice(0..0, copies);
    }

    attrs.retain(|a| a.name.name != "kernel");

    Ok(KernelSpec {
        name: func.name,
        generics: func.generics,
        rank,
        grid_param,
        params,
        returns,
        visibility,
        attributes: attrs,
        body: func.body,
        span,
    })
}

fn validate_uniform_type(ty: &Type) -> Result<(), TypeError> {
    match ty.kind.as_ref() {
        TypeKind::Pointer(_)
        | TypeKind::Reference(_)
        | TypeKind::Slice(_)
        | TypeKind::Function(_) => Err(err(
            ty.span,
            "#[kernel] parameters cannot be pointers, references, slices, or functions; use Input<T, D> or Output<T, D>",
        )),
        TypeKind::Array(a) => validate_uniform_type(&a.element_type),
        TypeKind::Tuple(items) => {
            for item in items {
                validate_uniform_type(item)?;
            }
            Ok(())
        }
        TypeKind::Optional(inner) => validate_uniform_type(inner),
        _ => Ok(()),
    }
}

fn match_named_generics<'a>(ty: &'a Type, expected: &str, arity: usize) -> Option<&'a [Type]> {
    let TypeKind::Named(named) = ty.kind.as_ref() else {
        return None;
    };
    if named.path.len() != 1 || named.path[0].name != expected {
        return None;
    }
    let args = named.generics.as_deref()?;
    if args.len() != arity {
        return None;
    }
    Some(args)
}

fn type_structural_key(ty: &Type) -> String {
    match ty.kind.as_ref() {
        TypeKind::Primitive(p) => format!("P:{p:?}"),
        TypeKind::Named(n) => {
            let path = n
                .path
                .iter()
                .map(|s| s.name.as_str())
                .collect::<Vec<_>>()
                .join("::");
            match &n.generics {
                Some(args) => {
                    let inner = args
                        .iter()
                        .map(type_structural_key)
                        .collect::<Vec<_>>()
                        .join(",");
                    format!("N:{path}<{inner}>")
                }
                None => format!("N:{path}"),
            }
        }
        TypeKind::Value(e) => expr_structural_key(e),
        other => format!("{other:?}"),
    }
}

fn expr_structural_key(expr: &Expression) -> String {
    match expr.kind.as_ref() {
        ExpressionKind::Literal(lit) => format!("L:{lit:?}"),
        ExpressionKind::Identifier(id) => format!("N:{}", id.name),
        ExpressionKind::Binary {
            left,
            operator,
            right,
        } => format!(
            "B:({}{:?}{})",
            expr_structural_key(left),
            operator,
            expr_structural_key(right)
        ),
        ExpressionKind::Unary { operator, operand } => {
            format!("U:({:?}{})", operator, expr_structural_key(operand))
        }
        other => format!("E:{other:?}"),
    }
}

/// Rewrites `view[idx]` sugar into the `Input`/`Output` accessor calls it
/// stands for. Runs before `BodyCheck`, so ownership checks and the
/// full-overwrite proof see one form only.
struct IndexSugar<'a> {
    grid_param: &'a str,
    inputs: &'a HashSet<String>,
    outputs: &'a HashSet<String>,
    /// Local bindings in scope, innermost last. An index on a shadowed view
    /// name stays as written.
    locals: Vec<String>,
    /// Second pass, after `BodyCheck`: point every `out.set(k, ..)` and
    /// `out.get(k)` at the copies made on entry to the body.
    owned_writes: bool,
    /// The first rejected write.
    error: Option<TypeError>,
}

/// The copy of `Kernel` or `Output` parameter `name` that writes go through.
fn owned_name(name: &str) -> String {
    // A dot cannot occur in a source identifier, even in a shadowing local.
    format!("__agk_own.{name}")
}

impl IndexSugar<'_> {
    /// The view parameter `object` names, unless a local binding shadows it.
    fn view_name<'e>(&self, object: &'e Expression) -> Option<&'e Identifier> {
        match object.kind.as_ref() {
            ExpressionKind::Identifier(id)
                if (self.inputs.contains(&id.name) || self.outputs.contains(&id.name))
                    && !self.locals.contains(&id.name) =>
            {
                Some(id)
            }
            _ => None,
        }
    }

    /// Whether this is `src[k]`. `Input.get` takes a coordinate, unlike
    /// `Output.get`, and stage0 cannot overload it for brace initializers.
    fn is_input_at_invocation(&self, view: &Expression, index: &Expression) -> bool {
        matches!(view.kind.as_ref(), ExpressionKind::Identifier(id) if self.inputs.contains(&id.name))
            && matches!(index.kind.as_ref(), ExpressionKind::Identifier(id) if id.name == self.grid_param)
    }

    /// The `Input` parameter whose element `place` names (`src[i]`, `src[i].x`).
    fn input_element<'e>(&self, mut place: &'e Expression) -> Option<&'e Identifier> {
        loop {
            place = match place.kind.as_ref() {
                ExpressionKind::Index { object, .. } => {
                    if let Some(id) = self.view_name(object) {
                        return self.inputs.contains(&id.name).then_some(id);
                    }
                    object
                }
                ExpressionKind::FieldAccess { object, .. } => object,
                _ => return None,
            };
        }
    }

    fn reject_input_write(&mut self, place: &Expression) {
        if let Some(id) = self.input_element(place) {
            let message = format!("#[kernel] cannot write to read-only Input parameter '{}'", id.name);
            self.error.get_or_insert(err(place.span, message));
        }
    }

    fn bind_pattern(&mut self, pattern: &Pattern) {
        let mut names = Vec::new();
        pattern_names(pattern, &mut names);
        self.locals.extend(names.into_iter().map(|name| name.name.clone()));
    }

    /// Walks an expression used as a place (written, borrowed, sliced, or a
    /// method receiver, which borrows implicitly). An index on a view stays an
    /// `Index` so `BodyCheck` rejects it: `get` would turn the place into a
    /// temporary copy and lose writes to it.
    fn place(&mut self, place: &mut Expression) {
        match place.kind.as_mut() {
            ExpressionKind::FieldAccess { object, .. } => self.place(object),
            ExpressionKind::Index { object, index } => {
                self.place(object);
                self.expression(index);
            }
            _ => self.expression(place),
        }
    }

    fn assignment(&mut self, expr: &mut Expression) {
        let span = expr.span;
        let ExpressionKind::Binary {
            left,
            operator,
            right,
        } = expr.kind.as_mut()
        else {
            return;
        };
        self.reject_input_write(left);
        let Some(applied) = assignment(operator) else {
            return;
        };
        let left_span = left.span;
        let (view, index) = match left.kind.as_mut() {
            ExpressionKind::Index { object, index } if self.view_name(object).is_some() => {
                (object, index)
            }
            _ => {
                self.place(left);
                return self.expression(right);
            }
        };
        self.expression(index);
        self.expression(right);
        let (view, index, right) = (take_expr(view), take_expr(index), take_expr(right));
        let value = match applied {
            BinaryOperator::Assign => right,
            operator => {
                // `BodyCheck` only accepts `k` here, so repeating the index
                // cannot repeat a side effect.
                let read = accessor_call(
                    respan_identifier(view.clone()),
                    "get",
                    vec![respan_identifier(index.clone())],
                    left_span,
                );
                let operator_span = gap_span(left_span, right.span, span);
                self::expr(
                    ExpressionKind::Binary {
                        left: Box::new(read),
                        operator,
                        right: Box::new(right),
                    },
                    operator_span,
                )
            }
        };
        *expr = accessor_call(view, "set", vec![index, value], span);
    }
}

impl VisitMut for IndexSugar<'_> {
    fn block(&mut self, block: &mut Block) {
        let scope = self.locals.len();
        walk_block_mut(self, block);
        self.locals.truncate(scope);
    }

    fn local(&mut self, local: &mut LetStatement) {
        walk_local_mut(self, local);
        self.bind_pattern(&local.pattern);
    }

    fn expression(&mut self, expr: &mut Expression) {
        let span = expr.span;
        match expr.kind.as_mut() {
            ExpressionKind::Binary { operator, .. } if assignment(operator).is_some() => self.assignment(expr),
            ExpressionKind::Index { object, index } => {
                self.expression(index);
                if self.view_name(object).is_none() {
                    return self.expression(object);
                }
                let (view, mut index) = (take_expr(object), take_expr(index));
                if self.is_input_at_invocation(&view, &index) {
                    index = field_access(index, "position", span);
                }
                *expr = accessor_call(view, "get", vec![index], span);
            }
            ExpressionKind::Unary { operator: UnaryOperator::Increment | UnaryOperator::Decrement, operand }
            | ExpressionKind::Postfix { operand, .. } => {
                self.reject_input_write(operand);
                self.place(operand);
            }
            ExpressionKind::Reference { expression, .. } => self.place(expression),
            ExpressionKind::Slice { object, start, end, step } => {
                self.place(object);
                [start, end, step].into_iter().flatten().for_each(|bound| self.expression(bound));
            }
            ExpressionKind::MethodCall { receiver, method, arguments } => {
                self.place(receiver);
                arguments.iter_mut().for_each(|argument| self.expression(argument));
                if self.owned_writes
                    && matches!(method.name.as_str(), "set" | "get")
                    && let ExpressionKind::Identifier(view) = receiver.kind.as_mut()
                    && self.outputs.contains(&view.name)
                    && let Some(ExpressionKind::Identifier(k)) = arguments.first_mut().map(|a| a.kind.as_mut())
                {
                    view.name = owned_name(&view.name);
                    k.name = owned_name(&k.name);
                }
            }
            ExpressionKind::For { .. } => {
                let scope = self.locals.len();
                walk_expression_mut(self, expr);
                self.locals.truncate(scope);
            }
            ExpressionKind::ForIn { binding, iterable, body, .. } => {
                self.expression(iterable);
                self.locals.push(binding.name.clone());
                self.block(body);
                self.locals.pop();
            }
            ExpressionKind::Match { expression, arms } => {
                self.expression(expression);
                for arm in arms {
                    let scope = self.locals.len();
                    self.bind_pattern(&arm.pattern);
                    arm.guard.iter_mut().for_each(|guard| self.expression(guard));
                    self.expression(&mut arm.body);
                    self.locals.truncate(scope);
                }
            }
            // `BodyCheck` rejects every lambda, so its body stays as written.
            ExpressionKind::Lambda { .. } => {}
            _ => walk_expression_mut(self, expr),
        }
    }
}

/// Rewrites `[]` on views into `get`/`set` calls, or with `owned_writes`
/// redirects output accesses through their private copies.
fn rewrite_index_sugar(
    body: &mut Block,
    grid_param: &str,
    inputs: &HashSet<String>,
    outputs: &HashSet<String>,
    owned_writes: bool,
) -> Result<(), TypeError> {
    let mut sugar = IndexSugar { grid_param, inputs, outputs, locals: Vec::new(), owned_writes, error: None };
    sugar.block(body);
    sugar.error.map_or(Ok(()), Err)
}

/// Moves `slot` out, leaving a placeholder in a node about to be replaced.
fn take_expr(slot: &mut Expression) -> Expression {
    std::mem::replace(
        slot,
        expr(ExpressionKind::Tuple(Vec::new()), Span::default()),
    )
}

/// A view accessor call that keeps the source span of the sugar it replaces.
fn accessor_call(
    view: Expression,
    method: &str,
    arguments: Vec<Expression>,
    span: Span,
) -> Expression {
    expr(
        ExpressionKind::MethodCall {
            receiver: Box::new(view),
            method: ident(method, span),
            arguments,
        },
        span,
    )
}

/// Gives a duplicated identifier its own span, because later passes key
/// resolution results by span.
fn respan_identifier(mut e: Expression) -> Expression {
    if let ExpressionKind::Identifier(id) = e.kind.as_mut() {
        e.span = syn_span(e.span);
        id.span = e.span;
    }
    e
}

/// The source between two operands, which holds only the operator. No other
/// expression has this span, and diagnostics still point at the right file.
fn gap_span(left: Span, right: Span, whole: Span) -> Span {
    if left.file != right.file || left.expansion != right.expansion || left.end >= right.start {
        return syn_span(whole);
    }
    Span {
        start: left.end,
        end: right.start,
        start_line: left.end_line,
        start_col: left.end_col,
        end_line: right.start_line,
        end_col: right.start_col,
        ..left
    }
}

struct BodyCheck<'a> {
    grid_param: &'a str,
    inputs: &'a HashSet<String>,
    outputs: &'a HashSet<String>,
    output_reads_or_escapes: HashSet<String>,
    /// The first violation in the body.
    error: Option<TypeError>,
}

/// The methods of the invocation parameter.
const INVOCATION_METHODS: [&str; 20] = [
    "index", "count", "axis", "row", "col", "depth", "axis_f32", "axis_f64", "row_f32", "col_f32", "depth_f32",
    "row_f64", "col_f64", "depth_f64", "norm_f32", "norm_f64", "u", "v", "u_f64", "v_f64",
];

impl BodyCheck<'_> {
    fn is_protected_name(&self, name: &str) -> bool {
        name == self.grid_param || self.inputs.contains(name) || self.outputs.contains(name)
    }

    /// The protected parameter that `place` is, or is a projection of.
    fn protected_root<'e>(&self, place: &'e Expression) -> Option<&'e str> {
        root_identifier_name(place).filter(|root| self.is_protected_name(root))
    }

    fn check_shadow(&self, name: &Identifier) -> Result<(), TypeError> {
        if !self.is_protected_name(&name.name) {
            return Ok(());
        }
        let message = format!(
            "#[kernel] local binding '{}' cannot shadow kernel invocation or view parameter",
            name.name
        );
        Err(err(name.span, message))
    }

    fn check_pattern_shadow(&self, pattern: &Pattern) -> Result<(), TypeError> {
        let mut names = Vec::new();
        pattern_names(pattern, &mut names);
        names.into_iter().try_for_each(|name| self.check_shadow(name))
    }

    /// Checks a method call on a parameter or a projection of one and returns
    /// how many leading arguments it has consumed, or `None` for any other
    /// receiver.
    fn method_call(
        &mut self,
        receiver: &Expression,
        method: &Identifier,
        arguments: &[Expression],
    ) -> Result<Option<usize>, TypeError> {
        let name = method.name.as_str();
        let ExpressionKind::Identifier(id) = receiver.kind.as_ref() else {
            // Reject method calls on projections of protected roots (such as
            // `k.position.as_slice()` or `o.shape.as_slice()`), which can
            // construct a borrowed slice backed by the original storage.
            return match self.protected_root(receiver) {
                Some(root) => {
                    let message = format!("#[kernel] cannot call method '.{name}' on projection of parameter '{root}'");
                    Err(err(method.span, message))
                }
                None => Ok(None),
            };
        };
        let unsupported = |kind: &str| {
            let message = format!("#[kernel] unsupported method '.{name}' on {kind} '{}'", id.name);
            Err(err(method.span, message))
        };
        if id.name == self.grid_param {
            if !INVOCATION_METHODS.contains(&name) {
                return unsupported("invocation parameter");
            }
        } else if self.inputs.contains(&id.name) {
            if !matches!(name, "get" | "at" | "contains" | "len" | "dim" | "ndim") {
                return unsupported("Input");
            }
        } else if self.outputs.contains(&id.name) {
            match name {
                "set" | "get" => {
                    let (arity, usage, verb) = match name {
                        "set" => (2, "Output.set expects (k, value)", "write"),
                        _ => (1, "Output.get expects (k)", "read"),
                    };
                    if arguments.len() != arity {
                        return Err(err(method.span, usage));
                    }
                    let is_own_k = matches!(
                        arguments[0].kind.as_ref(),
                        ExpressionKind::Identifier(arg) if arg.name == self.grid_param
                    );
                    if !is_own_k {
                        let message = format!(
                            "#[kernel] Output.{name} must {verb} through invocation parameter '{}'",
                            self.grid_param
                        );
                        return Err(err(arguments[0].span, message));
                    }
                    if name == "get" {
                        self.output_reads_or_escapes.insert(id.name.clone());
                    }
                    return Ok(Some(1));
                }
                "len" | "dim" | "ndim" => {}
                _ => return unsupported("Output"),
            }
        } else {
            return Ok(None);
        }
        Ok(Some(0))
    }

    fn check_expr(&mut self, expr: &Expression) -> Result<(), TypeError> {
        let modified = match expr.kind.as_ref() {
            ExpressionKind::Binary { left, operator, .. } if assignment(operator).is_some() => Some(left),
            ExpressionKind::Unary { operator: UnaryOperator::Increment | UnaryOperator::Decrement, operand }
            | ExpressionKind::Postfix { operand, .. } => Some(operand),
            _ => None,
        };
        if let Some(target) = modified
            && let Some(root) = self.protected_root(target)
        {
            return Err(err(target.span, format!("#[kernel] parameter '{root}' cannot be modified")));
        }
        match expr.kind.as_ref() {
            ExpressionKind::Identifier(id) if self.outputs.contains(&id.name) => {
                let message = format!(
                    "#[kernel] Output '{0}' can only be used with [{1}], .set({1}, value), .get({1}), .len(), .dim(axis), .ndim(), or .shape",
                    id.name, self.grid_param
                );
                return Err(err(id.span, message));
            }
            ExpressionKind::Identifier(id) if self.inputs.contains(&id.name) => {
                let message = format!(
                    "#[kernel] Input '{}' can only be used with [pos], .get(pos), .contains(pos), .len(), .dim(axis), .ndim(), or .shape",
                    id.name
                );
                return Err(err(id.span, message));
            }
            ExpressionKind::FieldAccess { object, field } => {
                if let ExpressionKind::Identifier(id) = object.kind.as_ref() {
                    let kind = if self.outputs.contains(&id.name) {
                        Some("Output")
                    } else {
                        self.inputs.contains(&id.name).then_some("Input")
                    };
                    if let Some(kind) = kind {
                        if field.name == "shape" {
                            return Ok(());
                        }
                        let access = if kind == "Input" && field.name == "data" { "raw " } else { "" };
                        let message =
                            format!("#[kernel] cannot access {access}'.{}' on {kind} '{}'", field.name, id.name);
                        return Err(err(field.span, message));
                    }
                }
            }
            ExpressionKind::MethodCall { receiver, method, arguments } => {
                if let Some(consumed) = self.method_call(receiver, method, arguments)? {
                    arguments[consumed..].iter().for_each(|argument| self.expression(argument));
                    return Ok(());
                }
            }
            ExpressionKind::Reference { expression, .. } => {
                if let Some(root) = self.protected_root(expression) {
                    let message = format!("#[kernel] cannot take address of or borrow parameter '{root}'");
                    return Err(err(expression.span, message));
                }
            }
            ExpressionKind::Slice { object, .. } => {
                if let Some(root) = self.protected_root(object) {
                    return Err(err(object.span, format!("#[kernel] cannot slice protected parameter '{root}'")));
                }
            }
            ExpressionKind::ForIn { binding, .. } => self.check_shadow(binding)?,
            ExpressionKind::Match { expression, arms } => {
                self.expression(expression);
                for arm in arms {
                    self.check_pattern_shadow(&arm.pattern)?;
                    arm.guard.iter().for_each(|guard| self.expression(guard));
                    self.expression(&arm.body);
                }
                return Ok(());
            }
            ExpressionKind::Lambda { .. } => {
                return Err(err(expr.span, "#[kernel] bodies cannot contain lambdas"));
            }
            _ => {}
        }
        walk_expression(self, expr);
        Ok(())
    }
}

impl<'e> Visit<'e> for BodyCheck<'_> {
    fn local(&mut self, local: &'e LetStatement) {
        if let Err(error) = self.check_pattern_shadow(&local.pattern) {
            self.error.get_or_insert(error);
        }
        walk_local(self, local);
    }

    fn expression(&mut self, expr: &'e Expression) {
        if self.error.is_none()
            && let Err(error) = self.check_expr(expr)
        {
            // A violation found below `expr` came first.
            self.error.get_or_insert(error);
        }
    }
}

fn root_identifier_name(mut expr: &Expression) -> Option<&str> {
    loop {
        match expr.kind.as_ref() {
            ExpressionKind::Identifier(id) => return Some(id.name.as_str()),
            ExpressionKind::FieldAccess { object, .. }
            | ExpressionKind::Index { object, .. } => expr = object,
            _ => return None,
        }
    }
}

/// Returns the names of `Output` parameters that are proven to receive an
/// unconditional top-level `out.set(k, expr);` before any possible early return.
fn collect_unconditional_sets(
    block: &Block,
    grid_param: &str,
    outputs: &HashSet<String>,
) -> HashSet<String> {
    let mut written = HashSet::default();
    for stmt in &block.statements {
        if let StatementKind::Expression(expr) = &stmt.kind
            && let ExpressionKind::MethodCall {
                receiver,
                method,
                arguments,
            } = expr.kind.as_ref()
            && method.name == "set"
            && arguments.len() == 2
            && let ExpressionKind::Identifier(id) = receiver.kind.as_ref()
            && outputs.contains(&id.name)
            && matches!(arguments[0].kind.as_ref(), ExpressionKind::Identifier(k) if k.name == grid_param)
            && {
                let mut value = MayReturn::default();
                value.expression(&arguments[1]);
                !value.0
            }
        {
            written.insert(id.name.clone());
        }
        let mut leaves = MayReturn::default();
        leaves.statement(stmt);
        if leaves.0 {
            break;
        }
    }
    written
}

/// Whether control may leave the function from here. Macros, inline asm and
/// lambdas are assumed to.
#[derive(Default)]
struct MayReturn(bool);

impl<'e> Visit<'e> for MayReturn {
    fn statement(&mut self, statement: &'e Statement) {
        match statement.kind {
            StatementKind::Return(_) => self.0 = true,
            _ => walk_statement(self, statement),
        }
    }

    fn expression(&mut self, expr: &'e Expression) {
        match expr.kind.as_ref() {
            ExpressionKind::MacroCall { .. } | ExpressionKind::Asm { .. } | ExpressionKind::Lambda { .. } => {
                self.0 = true;
            }
            _ => walk_expression(self, expr),
        }
    }
}

fn generic_arg_types(generics: &Option<Generics>, base: Span) -> Option<Vec<Type>> {
    let g = generics.as_ref()?;
    let args: Vec<Type> = g
        .params
        .iter()
        .filter_map(|p| match p {
            GenericParam::Type(t) => Some(named_type(&t.name.name, None, syn_span(base))),
            GenericParam::Const { name, .. } => Some(named_type(&name.name, None, syn_span(base))),
            GenericParam::Lifetime(_) => None,
        })
        .collect();
    if args.is_empty() { None } else { Some(args) }
}

fn ident(name: impl Into<String>, span: Span) -> Identifier {
    Identifier {
        name: name.into(),
        span,
    }
}

fn expr(kind: ExpressionKind, span: Span) -> Expression {
    Expression {
        kind: Box::new(kind),
        span,
        ty: TypeSlot::default(),
    }
}

fn id_expr(name: &str, base: Span) -> Expression {
    let s = syn_span(base);
    expr(ExpressionKind::Identifier(ident(name, s)), s)
}

fn int_expr(val: i128, base: Span) -> Expression {
    let s = syn_span(base);
    expr(ExpressionKind::Literal(Literal::Integer(val)), s)
}

fn bool_expr(val: bool, base: Span) -> Expression {
    let s = syn_span(base);
    expr(ExpressionKind::Literal(Literal::Bool(val)), s)
}

fn prim_type(p: PrimitiveType, span: Span) -> Type {
    Type {
        kind: Box::new(TypeKind::Primitive(p)),
        span,
    }
}

fn named_type(name: &str, generics: Option<Vec<Type>>, span: Span) -> Type {
    Type {
        kind: Box::new(TypeKind::Named(NamedType {
            path: vec![ident(name, span)],
            generics,
        })),
        span,
    }
}

fn ptr_type(inner: Type, span: Span) -> Type {
    Type {
        kind: Box::new(TypeKind::Pointer(PointerType {
            is_mutable: true,
            is_volatile: false,
            inner: Box::new(inner),
        })),
        span,
    }
}

fn ref_type(inner: Type, is_mutable: bool, span: Span) -> Type {
    Type {
        kind: Box::new(TypeKind::Reference(ReferenceType {
            is_mutable,
            lifetime: None,
            inner: Box::new(inner),
        })),
        span,
    }
}

fn array_type(elem: Type, size: i64, span: Span) -> Type {
    Type {
        kind: Box::new(TypeKind::Array(Box::new(ArrayType {
            element_type: Box::new(elem),
            size,
            span,
        }))),
        span,
    }
}

fn method_call(receiver: Expression, method: &str, arguments: Vec<Expression>, base: Span) -> Expression {
    let s = syn_span(base);
    expr(
        ExpressionKind::MethodCall {
            receiver: Box::new(receiver),
            method: ident(method, s),
            arguments,
        },
        s,
    )
}

fn field_access(object: Expression, field: &str, base: Span) -> Expression {
    let s = syn_span(base);
    expr(
        ExpressionKind::FieldAccess {
            object: Box::new(object),
            field: ident(field, s),
        },
        s,
    )
}

fn index_expr(object: Expression, index: Expression, base: Span) -> Expression {
    let s = syn_span(base);
    expr(
        ExpressionKind::Index {
            object: Box::new(object),
            index: Box::new(index),
        },
        s,
    )
}

fn cast_expr(expression: Expression, target_type: Type, base: Span) -> Expression {
    let s = syn_span(base);
    expr(
        ExpressionKind::Cast {
            expression: Box::new(expression),
            target_type: Box::new(target_type),
        },
        s,
    )
}

fn addr_of(expression: Expression, base: Span) -> Expression {
    let s = syn_span(base);
    expr(
        ExpressionKind::Reference {
            is_mutable: false,
            expression: Box::new(expression),
        },
        s,
    )
}

fn assign_stmt(left: Expression, right: Expression, base: Span) -> Statement {
    let s = syn_span(base);
    Statement {
        kind: StatementKind::Expression(expr(
            ExpressionKind::Binary {
                left: Box::new(left),
                operator: BinaryOperator::Assign,
                right: Box::new(right),
            },
            s,
        )),
        span: s,
    }
}

fn let_stmt(name: &str, ty: Type, initializer: Option<Expression>, base: Span) -> Statement {
    let s = syn_span(base);
    Statement {
        kind: StatementKind::Let(LetStatement {
            pattern: Pattern {
                kind: PatternKind::Identifier(ident(name, s)),
                span: s,
            },
            type_annotation: Some(ty),
            initializer,
            is_mutable: true,
            is_static: false,
            is_volatile: false,
        }),
        span: s,
    }
}

fn return_stmt(value: Expression, base: Span) -> Statement {
    let s = syn_span(base);
    Statement {
        kind: StatementKind::Return(Some(value)),
        span: s,
    }
}

fn fn_call(name: &str, generic_args: Option<Vec<Type>>, arguments: Vec<Expression>, base: Span) -> Expression {
    let s = syn_span(base);
    let callee = match generic_args {
        Some(args) => expr(
            ExpressionKind::TypeName(named_type(name, Some(args), syn_span(base))),
            syn_span(base),
        ),
        None => id_expr(name, base),
    };
    expr(
        ExpressionKind::Call {
            function: Box::new(callee),
            arguments,
        },
        s,
    )
}

fn block(statements: Vec<Statement>, base: Span) -> Block {
    Block {
        statements,
        span: syn_span(base),
    }
}

fn expr_stmt(e: Expression, base: Span) -> Statement {
    Statement {
        kind: StatementKind::Expression(e),
        span: syn_span(base),
    }
}

fn if_stmt(condition: Expression, then: Vec<Statement>, base: Span) -> Statement {
    let kind = ExpressionKind::If {
        condition: Box::new(condition),
        then_branch: block(then, base),
        else_branch: None,
    };
    expr_stmt(expr(kind, syn_span(base)), base)
}

fn param(name: &Identifier, param_type: Type, base: Span) -> Parameter {
    Parameter {
        name: name.clone(),
        param_type,
        is_mutable: true,
        is_variadic: false,
        span: syn_span(base),
    }
}

fn result_type(ok: Type, base: Span) -> Type {
    let error = named_type("KernelError", None, syn_span(base));
    named_type("Result", Some(vec![ok, error]), syn_span(base))
}

fn tensor_type(elem: &Type, rank: &Type, base: Span) -> Type {
    named_type("Tensor", Some(vec![elem.clone(), rank.clone()]), syn_span(base))
}

/// `result_ty.<variant>(value)`
fn result_value(result_ty: Type, variant: &str, value: Expression, base: Span) -> Expression {
    let ty = expr(ExpressionKind::TypeName(result_ty), syn_span(base));
    method_call(ty, variant, vec![value], base)
}

/// Returns `KernelError.ShapeMismatch` when tensors `a` and `b` differ in shape.
fn shape_check(a: &str, b: &str, rank: &Type, result_ty: Type, base: Span) -> Statement {
    let equal = fn_call(
        "kernel_shapes_equal",
        Some(vec![rank.clone()]),
        vec![
            method_call(id_expr(a, base), "shape", vec![], base),
            method_call(id_expr(b, base), "shape", vec![], base),
        ],
        base,
    );
    let differ = ExpressionKind::Unary {
        operator: UnaryOperator::Not,
        operand: Box::new(equal),
    };
    let mismatch = field_access(id_expr("KernelError", base), "ShapeMismatch", base);
    let fail = return_stmt(result_value(result_ty, "Err", mismatch, base), base);
    if_stmt(expr(differ, syn_span(base)), vec![fail], base)
}

/// Emits the items of one kernel. `<name>` reports a failed launch and aborts;
/// `try_<name>` returns the error.
fn emit_kernel(mut spec: KernelSpec, out: &mut Vec<Item>) {
    let try_name = ident(format!("try_{}", spec.name.name), spec.name.span);
    let Some(elem) = spec.returns.take() else {
        out.push(emit_loud_wrapper(&spec, &try_name, None));
        let span = source_span(spec.span);
        out.extend(emit_kernel_items(spec, try_name, span));
        return;
    };
    out.push(emit_loud_wrapper(&spec, &try_name, Some(&elem)));
    let run_name = ident(format!("__kernel_run_{}", spec.name.name), spec.name.span);
    out.push(emit_value_dispatcher(&spec, try_name, &run_name, &elem));
    out.push(lower_returned_element(&mut spec, elem));
    let span = syn_span(spec.span);
    out.extend(emit_kernel_items(spec, run_name, span));
}

/// Turns a kernel that returns its element into one that writes it to an added
/// `Output`, and returns the function that keeps the original body.
fn lower_returned_element(spec: &mut KernelSpec, elem: Type) -> Item {
    let base = spec.span;
    let value_name = format!("__kernel_value_{}", spec.name.name);
    let kernel_ty = named_type("Kernel", Some(vec![spec.rank.clone()]), syn_span(base));
    let mut parameters = vec![param(&spec.grid_param, kernel_ty, base)];
    let mut arguments = vec![id_expr(&spec.grid_param.name, base)];
    for p in &spec.params {
        parameters.push(param(&p.name, p.orig_type.clone(), base));
        arguments.push(id_expr(&p.name.name, base));
    }
    let value = fn_call(
        &value_name,
        generic_arg_types(&spec.generics, base),
        arguments,
        base,
    );
    let store = method_call(
        id_expr(RESULT_NAME, base),
        "set",
        vec![id_expr(&spec.grid_param.name, base), value],
        base,
    );
    let body = std::mem::replace(&mut spec.body, block(vec![expr_stmt(store, base)], base));
    let view = vec![elem.clone(), spec.rank.clone()];
    spec.params.push(KernelParam {
        name: ident(RESULT_NAME, syn_span(base)),
        orig_type: named_type("Output", Some(view), syn_span(base)),
        kind: KernelParamKind::Output {
            elem: elem.clone(),
            rank: spec.rank.clone(),
            full_overwrite: true,
        },
        span: syn_span(base),
    });
    Item {
        kind: ItemKind::Function(FunctionItem {
            name: ident(value_name, spec.name.span),
            generics: spec.generics.clone(),
            is_variadic: false,
            parameters,
            return_type: Some(elem),
            body,
        }),
        span: syn_span(base),
        visibility: spec.visibility.clone(),
        attributes: inlined(&spec.attributes),
    }
}

/// `attributes` plus `#[inline(always)]`: a kernel body runs once per element,
/// so a call there would dominate small kernels.
fn inlined(attributes: &[Attribute]) -> Vec<Attribute> {
    let span = Span::default();
    let mut all = attributes.to_vec();
    all.push(Attribute {
        name: ident("inline", span),
        args: vec![AttributeArg::Identifier(ident("always", span))],
        span,
    });
    all
}

/// Host parameters of a dispatcher and the arguments that forward them.
fn dispatch_params(spec: &KernelSpec) -> (Vec<Parameter>, Vec<Expression>) {
    let base = spec.span;
    let device = ident(DEVICE_NAME, syn_span(base));
    let device_ty = named_type("Device", None, syn_span(base));
    let mut parameters = vec![param(&device, ref_type(device_ty, false, syn_span(base)), base)];
    let mut arguments = vec![id_expr(DEVICE_NAME, base)];
    for p in &spec.params {
        let ty = match &p.kind {
            KernelParamKind::Input { elem, rank } => {
                ref_type(tensor_type(elem, rank, base), false, syn_span(base))
            }
            KernelParamKind::Output { elem, rank, .. } => {
                ref_type(tensor_type(elem, rank, base), true, syn_span(base))
            }
            KernelParamKind::Uniform { ty } => ty.clone(),
        };
        parameters.push(param(&p.name, ty, base));
        arguments.push(id_expr(&p.name.name, base));
    }
    (parameters, arguments)
}

/// `try_<name>` of a kernel that returns its element: allocates the result over
/// the shape shared by every input of the grid's rank, then runs the kernel.
fn emit_value_dispatcher(
    spec: &KernelSpec,
    name: Identifier,
    run_name: &Identifier,
    elem: &Type,
) -> Item {
    let base = spec.span;
    let tensor_ty = || tensor_type(elem, &spec.rank, base);
    let result_ty = || result_type(tensor_ty(), base);
    let rank_key = type_structural_key(&spec.rank);
    let grid_inputs: Vec<&str> = spec
        .params
        .iter()
        .filter(|p| {
            matches!(&p.kind, KernelParamKind::Input { rank, .. } if type_structural_key(rank) == rank_key)
        })
        .map(|p| p.name.name.as_str())
        .collect();
    let first = grid_inputs[0];
    let mut stmts: Vec<Statement> = grid_inputs[1..]
        .iter()
        .map(|other| shape_check(first, other, &spec.rank, result_ty(), base))
        .collect();

    let shape = method_call(id_expr(first, base), "shape", vec![], base);
    let new_tensor = method_call(
        expr(ExpressionKind::TypeName(tensor_ty()), syn_span(base)),
        "new",
        vec![shape],
        base,
    );
    stmts.push(let_stmt(RESULT_NAME, tensor_ty(), Some(new_tensor), base));

    let (parameters, mut arguments) = dispatch_params(spec);
    let out_ref = ExpressionKind::Reference {
        is_mutable: true,
        expression: Box::new(id_expr(RESULT_NAME, base)),
    };
    arguments.push(expr(out_ref, syn_span(base)));
    let run = fn_call(
        &run_name.name,
        generic_arg_types(&spec.generics, base),
        arguments,
        base,
    );
    let run_ty = result_type(prim_type(PrimitiveType::I64, syn_span(base)), base);
    stmts.push(let_stmt(LAUNCH_NAME, run_ty, Some(run), base));
    let launch = |method| method_call(id_expr(LAUNCH_NAME, base), method, vec![], base);
    let error = result_value(result_ty(), "Err", launch("unwrap_err"), base);
    stmts.push(if_stmt(launch("is_err"), vec![return_stmt(error, base)], base));
    let moved = expr(
        ExpressionKind::Move(Box::new(id_expr(RESULT_NAME, base))),
        syn_span(base),
    );
    stmts.push(return_stmt(result_value(result_ty(), "Ok", moved, base), base));

    Item {
        kind: ItemKind::Function(FunctionItem {
            name,
            generics: spec.generics.clone(),
            is_variadic: false,
            parameters,
            return_type: Some(result_ty()),
            body: block(stmts, base),
        }),
        span: source_span(base),
        visibility: spec.visibility.clone(),
        attributes: spec.attributes.clone(),
    }
}

/// Span at the start of the kernel in its own file, which `syn_span` leaves
/// out. It exports `try_<name>` from that file's module, and the empty range
/// leaves `<name>` as the only item that publishes the `#[kernel]` source. A
/// backtrace names the file for the CPU worker.
fn source_span(base: Span) -> Span {
    Span {
        end: base.start,
        ..base
    }
}

/// `<name>`: calls `try_<name>`, and on failure prints the kernel, the error and
/// each tensor's shape before aborting.
fn emit_loud_wrapper(spec: &KernelSpec, try_name: &Identifier, elem: Option<&Type>) -> Item {
    let base = spec.span;
    let ok_ty = match elem {
        Some(elem) => tensor_type(elem, &spec.rank, base),
        None => prim_type(PrimitiveType::I64, syn_span(base)),
    };
    let (parameters, arguments) = dispatch_params(spec);
    let call = fn_call(
        &try_name.name,
        generic_arg_types(&spec.generics, base),
        arguments,
        base,
    );
    let launch = |method| method_call(id_expr(LAUNCH_NAME, base), method, vec![], base);
    let text = |s: &str| expr(ExpressionKind::Literal(Literal::String(s.to_string())), syn_span(base));

    let mut report = vec![expr_stmt(
        fn_call(
            "kernel_report_failure",
            None,
            vec![text(&spec.name.name), launch("unwrap_err")],
            base,
        ),
        base,
    )];
    for p in &spec.params {
        let role = match &p.kind {
            KernelParamKind::Input { .. } => "Input",
            KernelParamKind::Output { .. } => "Output",
            KernelParamKind::Uniform { .. } => continue,
        };
        let describe = method_call(
            id_expr(&p.name.name, base),
            "kernel_report_shape",
            vec![text(role), text(&p.name.name)],
            base,
        );
        report.push(expr_stmt(describe, base));
    }
    report.push(expr_stmt(fn_call("abort", None, vec![], base), base));

    let mut stmts = vec![
        let_stmt(LAUNCH_NAME, result_type(ok_ty.clone(), base), Some(call), base),
        if_stmt(launch("is_err"), report, base),
    ];
    if elem.is_some() {
        stmts.push(return_stmt(launch("unwrap"), base));
    }
    let return_type = match elem {
        Some(_) => ok_ty,
        None => prim_type(PrimitiveType::Void, syn_span(base)),
    };
    Item {
        kind: ItemKind::Function(FunctionItem {
            name: spec.name.clone(),
            generics: spec.generics.clone(),
            is_variadic: false,
            parameters,
            return_type: Some(return_type),
            body: block(stmts, base),
        }),
        span: base,
        visibility: spec.visibility.clone(),
        attributes: spec.attributes.clone(),
    }
}

/// Emits the body helper, argument struct, device entry, and the dispatcher
/// `Result<i64, KernelError> <dispatcher>(&Device, ...)`.
fn emit_kernel_items(
    spec: KernelSpec,
    dispatcher: Identifier,
    dispatcher_span: Span,
) -> Vec<Item> {
    let base = spec.span;
    let (disp_params, _) = dispatch_params(&spec);
    let body_name = format!("__kernel_body_{}", spec.name.name);
    let args_name = format!("__kernel_args_{}", spec.name.name);
    let entry_name = format!("__kernel_entry_{}", spec.name.name);

    let g_args = generic_arg_types(&spec.generics, base);
    let kernel_ty = || named_type("Kernel", Some(vec![spec.rank.clone()]), syn_span(base));
    let args_ty = || named_type(&args_name, g_args.clone(), syn_span(base));
    let result_i64_ty = || result_type(prim_type(PrimitiveType::I64, syn_span(base)), base);
    let void_ptr_ty = || ptr_type(prim_type(PrimitiveType::Void, syn_span(base)), syn_span(base));
    let void_ptr_ptr_ty = || ptr_type(void_ptr_ty(), syn_span(base));

    // 1. Original kernel body helper: `__kernel_body_<name>`.
    let mut body_params = Vec::with_capacity(spec.params.len() + 1);
    body_params.push(Parameter {
        name: spec.grid_param.clone(),
        param_type: kernel_ty(),
        is_mutable: true,
        is_variadic: false,
        span: syn_span(base),
    });
    for p in &spec.params {
        body_params.push(Parameter {
            name: p.name.clone(),
            param_type: p.orig_type.clone(),
            is_mutable: true,
            is_variadic: false,
            span: p.span,
        });
    }
    let body_item = Item {
        kind: ItemKind::Function(FunctionItem {
            name: ident(&body_name, spec.name.span),
            generics: spec.generics.clone(),
            is_variadic: false,
            parameters: body_params,
            return_type: Some(prim_type(PrimitiveType::Void, syn_span(base))),
            body: spec.body,
        }),
        span: syn_span(base),
        visibility: spec.visibility.clone(),
        attributes: inlined(&spec.attributes),
    };

    let param_field_name = |idx: usize, kind: &KernelParamKind| -> String {
        match kind {
            KernelParamKind::Input { .. } => format!("__agk_in_{idx}"),
            KernelParamKind::Output { .. } => format!("__agk_out_{idx}"),
            KernelParamKind::Uniform { .. } => format!("__agk_u_{idx}"),
        }
    };

    // 2. Argument block struct: `struct __kernel_args_<name>`.
    // Fields use `__agk_in_`, `__agk_out_`, and `__agk_u_` names so user
    // parameters can never collide and typeck knows each parameter's exact kind.
    let mut fields = Vec::with_capacity(spec.params.len() + 1);
    fields.push(Field {
        name: ident("__agk_grid", syn_span(base)),
        field_type: kernel_ty(),
        visibility: Visibility::Public,
        tags: HashMap::default(),
        span: syn_span(base),
    });
    for (idx, p) in spec.params.iter().enumerate() {
        fields.push(Field {
            name: ident(param_field_name(idx, &p.kind), syn_span(base)),
            field_type: p.orig_type.clone(),
            visibility: Visibility::Public,
            tags: HashMap::default(),
            span: p.span,
        });
    }
    let args_item = Item {
        kind: ItemKind::Struct(StructItem {
            name: ident(&args_name, syn_span(base)),
            generics: spec.generics.clone(),
            fields,
        }),
        span: syn_span(base),
        visibility: spec.visibility.clone(),
        attributes: Vec::new(),
    };

    // 3. Device entry wrapper: `void __kernel_entry_<name>(__kernel_args_<name> __agk_a, i64 __agk_i)`.
    let mut entry_call_args = Vec::with_capacity(spec.params.len() + 1);
    entry_call_args.push(method_call(
        field_access(id_expr("__agk_a", base), "__agk_grid", base),
        "at",
        vec![id_expr("__agk_i", base)],
        base,
    ));
    for (idx, p) in spec.params.iter().enumerate() {
        let fname = param_field_name(idx, &p.kind);
        entry_call_args.push(field_access(id_expr("__agk_a", base), &fname, base));
    }
    let entry_stmt = Statement {
        kind: StatementKind::Expression(fn_call(&body_name, g_args.clone(), entry_call_args, base)),
        span: syn_span(base),
    };
    let entry_item = Item {
        kind: ItemKind::Function(FunctionItem {
            name: ident(&entry_name, syn_span(base)),
            generics: spec.generics.clone(),
            is_variadic: false,
            parameters: vec![
                Parameter {
                    name: ident("__agk_a", syn_span(base)),
                    param_type: args_ty(),
                    is_mutable: true,
                    is_variadic: false,
                    span: syn_span(base),
                },
                Parameter {
                    name: ident("__agk_i", syn_span(base)),
                    param_type: prim_type(PrimitiveType::I64, syn_span(base)),
                    is_mutable: true,
                    is_variadic: false,
                    span: syn_span(base),
                },
            ],
            return_type: Some(prim_type(PrimitiveType::Void, syn_span(base))),
            body: Block {
                statements: vec![entry_stmt],
                span: syn_span(base),
            },
        }),
        span: syn_span(base),
        visibility: spec.visibility.clone(),
        attributes: Vec::new(),
    };

    // 4. Host/GPU dispatcher: `Result<i64, KernelError> <name>(&Device __agk_dev, ...)`.
    let mut buffer_params: Vec<(usize, &KernelParam)> = Vec::new();
    let mut output_params: Vec<(usize, &KernelParam)> = Vec::new();
    for (idx, p) in spec.params.iter().enumerate() {
        if !matches!(p.kind, KernelParamKind::Uniform { .. }) {
            buffer_params.push((idx, p));
        }
        if matches!(p.kind, KernelParamKind::Output { .. }) {
            output_params.push((idx, p));
        }
    }

    let mut stmts: Vec<Statement> = Vec::new();
    let out0_name = output_params[0].1.name.name.as_str();

    // Enforce `Copy` on every uniform parameter (rejects owning types like
    // `String` or `Vec<T>` that would be copied and dropped per invocation).
    for p in &spec.params {
        if matches!(p.kind, KernelParamKind::Uniform { .. }) {
            let check_call = fn_call(
                "kernel_assert_copy",
                None,
                vec![addr_of(id_expr(&p.name.name, base), base)],
                base,
            );
            stmts.push(Statement {
                kind: StatementKind::Expression(expr(
                    ExpressionKind::If {
                        condition: Box::new(bool_expr(false, base)),
                        then_branch: Block {
                            statements: vec![Statement {
                                kind: StatementKind::Expression(check_call),
                                span: syn_span(base),
                            }],
                            span: syn_span(base),
                        },
                        else_branch: None,
                    },
                    syn_span(base),
                )),
                span: syn_span(base),
            });
        }
    }

    // Shape-match checks across all outputs BEFORE any empty-grid early return.
    for (_, out_p) in output_params.iter().skip(1) {
        stmts.push(shape_check(out0_name, &out_p.name.name, &spec.rank, result_i64_ty(), base));
    }

    // Kernel<D> __agk_grid = Kernel<D>.grid(out0.shape());
    let grid_init = method_call(
        expr(ExpressionKind::TypeName(kernel_ty()), syn_span(base)),
        "grid",
        vec![method_call(id_expr(out0_name, base), "shape", vec![], base)],
        base,
    );
    stmts.push(let_stmt("__agk_grid", kernel_ty(), Some(grid_init), base));

    // i64 __agk_count = __agk_grid.count();
    let count_init = method_call(id_expr("__agk_grid", base), "count", vec![], base);
    stmts.push(let_stmt(
        "__agk_count",
        prim_type(PrimitiveType::I64, syn_span(base)),
        Some(count_init),
        base,
    ));

    // ---- CPU branch ----
    let mut cpu_stmts: Vec<Statement> = Vec::new();
    let buf_count = buffer_params.len() as i64;
    cpu_stmts.push(let_stmt(
        "__agk_cbufs",
        array_type(named_type("KernelBuffer", None, syn_span(base)), buf_count, syn_span(base)),
        None,
        base,
    ));
    for (buf_idx, (_, p)) in buffer_params.iter().enumerate() {
        let (is_out, full_ov) = match &p.kind {
            KernelParamKind::Output { full_overwrite, .. } => (true, *full_overwrite),
            _ => (false, false),
        };
        let slot_i = || index_expr(id_expr("__agk_cbufs", base), int_expr(buf_idx as i128, base), base);
        cpu_stmts.push(assign_stmt(
            field_access(slot_i(), "buf", base),
            method_call(id_expr(&p.name.name, base), "kernel_buf", vec![], base),
            base,
        ));
        cpu_stmts.push(assign_stmt(
            field_access(slot_i(), "slot", base),
            cast_expr(int_expr(0, base), void_ptr_ptr_ty(), base),
            base,
        ));
        cpu_stmts.push(assign_stmt(
            field_access(slot_i(), "output", base),
            bool_expr(is_out, base),
            base,
        ));
        cpu_stmts.push(assign_stmt(
            field_access(slot_i(), "full_overwrite", base),
            bool_expr(full_ov, base),
            base,
        ));
    }
    // Preflight aliasing check before touching any host buffer.
    let alias_call = fn_call(
        "kernel_check_aliasing",
        None,
        vec![
            addr_of(index_expr(id_expr("__agk_cbufs", base), int_expr(0, base), base), base),
            int_expr(buf_count as i128, base),
        ],
        base,
    );
    cpu_stmts.push(let_stmt("__agk_alias", result_i64_ty(), Some(alias_call), base));
    cpu_stmts.push(Statement {
        kind: StatementKind::Expression(expr(
            ExpressionKind::If {
                condition: Box::new(method_call(id_expr("__agk_alias", base), "is_err", vec![], base)),
                then_branch: Block {
                    statements: vec![return_stmt(id_expr("__agk_alias", base), base)],
                    span: syn_span(base),
                },
                else_branch: None,
            },
            syn_span(base),
        )),
        span: syn_span(base),
    });

    // Empty grid succeeds after shape + aliasing validation.
    let zero_cond = expr(
        ExpressionKind::Binary {
            left: Box::new(id_expr("__agk_count", base)),
            operator: BinaryOperator::Equal,
            right: Box::new(int_expr(0, base)),
        },
        syn_span(base),
    );
    cpu_stmts.push(Statement {
        kind: StatementKind::Expression(expr(
            ExpressionKind::If {
                condition: Box::new(zero_cond),
                then_branch: Block {
                    statements: vec![return_stmt(
                        method_call(
                            expr(ExpressionKind::TypeName(result_i64_ty()), syn_span(base)),
                            "Ok",
                            vec![id_expr("__agk_count", base)],
                            base,
                        ),
                        base,
                    )],
                    span: syn_span(base),
                },
                else_branch: None,
            },
            syn_span(base),
        )),
        span: syn_span(base),
    });

    // Prepare CPU views in two passes so every fallible sync (inputs and
    // non-full-overwrite outputs) succeeds BEFORE any full-overwrite output
    // transitions to HostDirty and drops its DeviceDirty authority.
    cpu_stmts.push(let_stmt("__agk_args", args_ty(), None, base));
    cpu_stmts.push(assign_stmt(
        field_access(id_expr("__agk_args", base), "__agk_grid", base),
        id_expr("__agk_grid", base),
        base,
    ));
    let emit_cpu_param_prep = |idx: usize, p: &KernelParam, cpu_stmts: &mut Vec<Statement>| {
        let fname = param_field_name(idx, &p.kind);
        match &p.kind {
            KernelParamKind::Input { .. } => {
                let r_name = format!("__agk_r_{idx}");
                let r_ty = named_type(
                    "Result",
                    Some(vec![
                        p.orig_type.clone(),
                        named_type("KernelError", None, syn_span(base)),
                    ]),
                    syn_span(base),
                );
                cpu_stmts.push(let_stmt(
                    &r_name,
                    r_ty,
                    Some(method_call(id_expr(&p.name.name, base), "cpu_input", vec![], base)),
                    base,
                ));
                cpu_stmts.push(Statement {
                    kind: StatementKind::Expression(expr(
                        ExpressionKind::If {
                            condition: Box::new(method_call(id_expr(&r_name, base), "is_err", vec![], base)),
                            then_branch: Block {
                                statements: vec![return_stmt(
                                    method_call(
                                        expr(ExpressionKind::TypeName(result_i64_ty()), syn_span(base)),
                                        "Err",
                                        vec![method_call(id_expr(&r_name, base), "unwrap_err", vec![], base)],
                                        base,
                                    ),
                                    base,
                                )],
                                span: syn_span(base),
                            },
                            else_branch: None,
                        },
                        syn_span(base),
                    )),
                    span: syn_span(base),
                });
                cpu_stmts.push(assign_stmt(
                    field_access(id_expr("__agk_args", base), &fname, base),
                    method_call(id_expr(&r_name, base), "unwrap", vec![], base),
                    base,
                ));
            }
            KernelParamKind::Output { full_overwrite, .. } => {
                let r_name = format!("__agk_r_{idx}");
                let r_ty = named_type(
                    "Result",
                    Some(vec![
                        p.orig_type.clone(),
                        named_type("KernelError", None, syn_span(base)),
                    ]),
                    syn_span(base),
                );
                cpu_stmts.push(let_stmt(
                    &r_name,
                    r_ty,
                    Some(method_call(
                        id_expr(&p.name.name, base),
                        "cpu_output",
                        vec![bool_expr(*full_overwrite, base)],
                        base,
                    )),
                    base,
                ));
                cpu_stmts.push(Statement {
                    kind: StatementKind::Expression(expr(
                        ExpressionKind::If {
                            condition: Box::new(method_call(id_expr(&r_name, base), "is_err", vec![], base)),
                            then_branch: Block {
                                statements: vec![return_stmt(
                                    method_call(
                                        expr(ExpressionKind::TypeName(result_i64_ty()), syn_span(base)),
                                        "Err",
                                        vec![method_call(id_expr(&r_name, base), "unwrap_err", vec![], base)],
                                        base,
                                    ),
                                    base,
                                )],
                                span: syn_span(base),
                            },
                            else_branch: None,
                        },
                        syn_span(base),
                    )),
                    span: syn_span(base),
                });
                cpu_stmts.push(assign_stmt(
                    field_access(id_expr("__agk_args", base), &fname, base),
                    method_call(id_expr(&r_name, base), "unwrap", vec![], base),
                    base,
                ));
            }
            KernelParamKind::Uniform { .. } => {
                cpu_stmts.push(assign_stmt(
                    field_access(id_expr("__agk_args", base), &fname, base),
                    id_expr(&p.name.name, base),
                    base,
                ));
            }
        }
    };
    // Pass 1: inputs, partial outputs, and uniforms.
    for (idx, p) in spec.params.iter().enumerate() {
        if !matches!(p.kind, KernelParamKind::Output { full_overwrite: true, .. }) {
            emit_cpu_param_prep(idx, p, &mut cpu_stmts);
        }
    }
    // Pass 2: full-overwrite outputs (cannot fail a download; safe to commit now).
    for (idx, p) in spec.params.iter().enumerate() {
        if matches!(p.kind, KernelParamKind::Output { full_overwrite: true, .. }) {
            emit_cpu_param_prep(idx, p, &mut cpu_stmts);
        }
    }

    // Non-capturing worker lambda for `kernel_cpu_parallel`. It locates its
    // first element once and steps from there, which avoids a division per axis
    // for every element.
    let mut loop_body_args = Vec::with_capacity(spec.params.len() + 1);
    loop_body_args.push(id_expr("__agk_k", base));
    for (idx, p) in spec.params.iter().enumerate() {
        let fname = param_field_name(idx, &p.kind);
        loop_body_args.push(field_access(id_expr("__agk_a", base), &fname, base));
    }
    let loop_stmt = Statement {
        kind: StatementKind::Expression(expr(
            ExpressionKind::For {
                init: LetStatement {
                    pattern: Pattern {
                        kind: PatternKind::Identifier(ident("__agk_i", syn_span(base))),
                        span: syn_span(base),
                    },
                    type_annotation: Some(prim_type(PrimitiveType::I64, syn_span(base))),
                    initializer: Some(id_expr("__agk_start", base)),
                    is_mutable: true,
                    is_static: false,
                    is_volatile: false,
                },
                condition: Box::new(expr(
                    ExpressionKind::Binary {
                        left: Box::new(id_expr("__agk_i", base)),
                        operator: BinaryOperator::Less,
                        right: Box::new(id_expr("__agk_end", base)),
                    },
                    syn_span(base),
                )),
                increment: Box::new(expr(
                    ExpressionKind::Binary {
                        left: Box::new(id_expr("__agk_i", base)),
                        operator: BinaryOperator::AddAssign,
                        right: Box::new(int_expr(1, base)),
                    },
                    syn_span(base),
                )),
                body: block(
                    vec![
                        expr_stmt(fn_call(&body_name, g_args.clone(), loop_body_args, base), base),
                        expr_stmt(
                            method_call(id_expr("__agk_k", base), "advance", vec![], base),
                            base,
                        ),
                    ],
                    base,
                ),
            },
            syn_span(base),
        )),
        span: syn_span(base),
    };
    let worker_lambda = expr(
        ExpressionKind::Lambda {
            parameters: vec![
                LambdaParameter {
                    name: ident("__agk_raw", syn_span(base)),
                    type_annotation: Some(void_ptr_ty()),
                    mode: LambdaParameterMode::Value,
                    span: syn_span(base),
                },
                LambdaParameter {
                    name: ident("__agk_start", syn_span(base)),
                    type_annotation: Some(prim_type(PrimitiveType::I64, syn_span(base))),
                    mode: LambdaParameterMode::Value,
                    span: syn_span(base),
                },
                LambdaParameter {
                    name: ident("__agk_end", syn_span(base)),
                    type_annotation: Some(prim_type(PrimitiveType::I64, syn_span(base))),
                    mode: LambdaParameterMode::Value,
                    span: syn_span(base),
                },
            ],
            body: Block {
                statements: vec![
                    let_stmt(
                        "__agk_a",
                        ptr_type(args_ty(), syn_span(base)),
                        Some(cast_expr(
                            id_expr("__agk_raw", base),
                            ptr_type(args_ty(), syn_span(base)),
                            base,
                        )),
                        base,
                    ),
                    let_stmt(
                        "__agk_k",
                        kernel_ty(),
                        Some(method_call(
                            field_access(id_expr("__agk_a", base), "__agk_grid", base),
                            "at",
                            vec![id_expr("__agk_start", base)],
                            base,
                        )),
                        base,
                    ),
                    loop_stmt,
                ],
                span: syn_span(base),
            },
        },
        source_span(base),
    );
    cpu_stmts.push(Statement {
        kind: StatementKind::Expression(fn_call(
            "kernel_cpu_parallel",
            None,
            vec![
                id_expr("__agk_count", base),
                method_call(id_expr(DEVICE_NAME, base), "cpu_thread_count", vec![], base),
                cast_expr(addr_of(id_expr("__agk_args", base), base), void_ptr_ty(), base),
                worker_lambda,
            ],
            base,
        )),
        span: syn_span(base),
    });
    cpu_stmts.push(return_stmt(
        method_call(
            expr(ExpressionKind::TypeName(result_i64_ty()), syn_span(base)),
            "Ok",
            vec![id_expr("__agk_count", base)],
            base,
        ),
        base,
    ));

    // ---- GPU branch ----
    let mut gpu_stmts: Vec<Statement> = Vec::new();
    gpu_stmts.push(let_stmt("__agk_args", args_ty(), None, base));
    gpu_stmts.push(assign_stmt(
        field_access(id_expr("__agk_args", base), "__agk_grid", base),
        id_expr("__agk_grid", base),
        base,
    ));
    for (idx, p) in spec.params.iter().enumerate() {
        let fname = param_field_name(idx, &p.kind);
        let rhs = match &p.kind {
            KernelParamKind::Input { .. } => {
                method_call(id_expr(&p.name.name, base), "device_input", vec![], base)
            }
            KernelParamKind::Output { .. } => {
                method_call(id_expr(&p.name.name, base), "device_output", vec![], base)
            }
            KernelParamKind::Uniform { .. } => id_expr(&p.name.name, base),
        };
        gpu_stmts.push(assign_stmt(
            field_access(id_expr("__agk_args", base), &fname, base),
            rhs,
            base,
        ));
    }

    gpu_stmts.push(let_stmt(
        "__agk_bufs",
        array_type(named_type("KernelBuffer", None, syn_span(base)), buf_count, syn_span(base)),
        None,
        base,
    ));
    for (buf_idx, (param_idx, p)) in buffer_params.iter().enumerate() {
        let fname = param_field_name(*param_idx, &p.kind);
        let (is_out, full_ov) = match &p.kind {
            KernelParamKind::Output { full_overwrite, .. } => (true, *full_overwrite),
            _ => (false, false),
        };
        let slot_i = || index_expr(id_expr("__agk_bufs", base), int_expr(buf_idx as i128, base), base);
        gpu_stmts.push(assign_stmt(
            field_access(slot_i(), "buf", base),
            method_call(id_expr(&p.name.name, base), "kernel_buf", vec![], base),
            base,
        ));
        let data_field = field_access(
            field_access(id_expr("__agk_args", base), &fname, base),
            "data",
            base,
        );
        gpu_stmts.push(assign_stmt(
            field_access(slot_i(), "slot", base),
            cast_expr(addr_of(data_field, base), void_ptr_ptr_ty(), base),
            base,
        ));
        gpu_stmts.push(assign_stmt(
            field_access(slot_i(), "output", base),
            bool_expr(is_out, base),
            base,
        ));
        gpu_stmts.push(assign_stmt(
            field_access(slot_i(), "full_overwrite", base),
            bool_expr(full_ov, base),
            base,
        ));
    }

    gpu_stmts.push(let_stmt(
        "__agk_job",
        named_type("KernelLaunch", None, syn_span(base)),
        None,
        base,
    ));
    let mod_macro = expr(
        ExpressionKind::MacroCall {
            name: ident("kernel_module", syn_span(base)),
            args: vec![],
        },
        syn_span(base),
    );
    let entry_macro = expr(
        ExpressionKind::MacroCall {
            name: ident("kernel_entry", syn_span(base)),
            args: vec![MacroArg::Expression(fn_call(
                &entry_name,
                g_args.clone(),
                vec![id_expr("__agk_args", base), int_expr(0, base)],
                base,
            ))],
        },
        syn_span(base),
    );
    let size_macro = expr(
        ExpressionKind::MacroCall {
            name: ident("size", syn_span(base)),
            args: vec![MacroArg::Expression(expr(
                ExpressionKind::TypeName(args_ty()),
                syn_span(base),
            ))],
        },
        syn_span(base),
    );
    gpu_stmts.push(assign_stmt(
        field_access(id_expr("__agk_job", base), "module", base),
        mod_macro,
        base,
    ));
    gpu_stmts.push(assign_stmt(
        field_access(id_expr("__agk_job", base), "entry", base),
        entry_macro,
        base,
    ));
    gpu_stmts.push(assign_stmt(
        field_access(id_expr("__agk_job", base), "args", base),
        cast_expr(addr_of(id_expr("__agk_args", base), base), void_ptr_ty(), base),
        base,
    ));
    gpu_stmts.push(assign_stmt(
        field_access(id_expr("__agk_job", base), "args_bytes", base),
        size_macro,
        base,
    ));
    gpu_stmts.push(assign_stmt(
        field_access(id_expr("__agk_job", base), "count", base),
        id_expr("__agk_count", base),
        base,
    ));
    gpu_stmts.push(assign_stmt(
        field_access(id_expr("__agk_job", base), "buffers", base),
        addr_of(index_expr(id_expr("__agk_bufs", base), int_expr(0, base), base), base),
        base,
    ));
    gpu_stmts.push(assign_stmt(
        field_access(id_expr("__agk_job", base), "buffer_count", base),
        int_expr(buf_count as i128, base),
        base,
    ));
    gpu_stmts.push(return_stmt(
        method_call(
            id_expr(DEVICE_NAME, base),
            "run_static",
            vec![addr_of(id_expr("__agk_job", base), base)],
            base,
        ),
        base,
    ));

    stmts.push(Statement {
        kind: StatementKind::Expression(expr(
            ExpressionKind::If {
                condition: Box::new(method_call(id_expr(DEVICE_NAME, base), "is_cpu", vec![], base)),
                then_branch: Block {
                    statements: cpu_stmts,
                    span: syn_span(base),
                },
                else_branch: Some(Block {
                    statements: gpu_stmts,
                    span: syn_span(base),
                }),
            },
            syn_span(base),
        )),
        span: syn_span(base),
    });

    let dispatcher_item = Item {
        kind: ItemKind::Function(FunctionItem {
            name: dispatcher,
            generics: spec.generics,
            is_variadic: false,
            parameters: disp_params,
            return_type: Some(result_i64_ty()),
            body: Block {
                statements: stmts,
                span: syn_span(base),
            },
        }),
        span: dispatcher_span,
        visibility: spec.visibility,
        attributes: spec.attributes,
    };

    vec![body_item, args_item, entry_item, dispatcher_item]
}
