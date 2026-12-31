//! Stage0 `#[kernel]` validation, invocation-ownership enforcement, strict
//! full-overwrite analysis, and dispatcher lowering.
//!
//! Runs right before `const_generics::lower` (both on root/unit ASTs and on
//! imported `.agm` templates), so any `<const i64 D>` parameters on a kernel
//! specialize naturally through the existing const-generic resolver.

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use crate::attributes;
use crate::lexer::Span;
use crate::parser::ast::*;
use crate::parser::visit::{
    Visit, VisitMut, walk_block_mut, walk_expression, walk_expression_mut, walk_local,
    walk_local_mut, walk_statement,
};
use crate::semantic::const_generics::flow::{assignment, pattern_names};
use crate::semantic::typeck::TypeError;
use crate::source_map::SourceMap;

/// Lowered functions that hold a kernel's original body.
pub(crate) const KERNEL_BODY_PREFIXES: [&str; 2] = ["__kernel_body_", "__kernel_value_"];

// Parameter names may not start with `__agk_`, so these never collide.
const DEVICE_NAME: &str = "__agk_dev";
const LAUNCH_NAME: &str = "__agk_launch";
const RESULT_NAME: &str = "__agk_result";

#[derive(Clone)]
enum KernelParamKind {
    Input {
        elem: Type,
        rank: Type,
    },
    Output {
        elem: Type,
        rank: Type,
        full_overwrite: bool,
    },
    /// `op` is the position in `ACCUM_UPDATES` of the one update it takes.
    Accum {
        elem: Type,
        rank: Type,
        op: usize,
    },
    Uniform {
        ty: Type,
    },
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

fn is_std_kernel_file(sources: &SourceMap, file: u32) -> bool {
    sources.file(file).is_some_and(|sf| {
        let normalized = sf.path.replace('\\', "/");
        normalized == "std/kernel.ag"
            || normalized.ends_with("/std/kernel.ag")
            || normalized.contains("std/kernel.ag#const")
    })
}

/// Lowers every `#[kernel]` item in `program` into its body helper, argument
/// pack struct, device entry wrapper, and the host functions `<name>` and
/// `try_<name>`.
pub fn lower(program: &mut Program, sources: &SourceMap) -> Result<(), TypeError> {
    let items = std::mem::take(&mut program.items);
    // Collect non-kernel top-level function names and local type definitions
    // that shadow `std.kernel.{Kernel, Input, Output, Accum}` per file so lowering
    // catches collisions with clear diagnostics before emitting `try_<name>`.
    let mut ordinary_fns: HashSet<(u32, String)> = HashSet::default();
    let mut local_view_shadows: HashMap<(u32, String), Span> = HashMap::default();
    for item in &items {
        if attributes::kernel_attribute(&item.attributes).is_some() {
            continue;
        }
        let file = item.span.file;
        match &item.kind {
            ItemKind::Function(f) => {
                ordinary_fns.insert((file, f.name.name.clone()));
            }
            ItemKind::ExternFunction(f) => {
                ordinary_fns.insert((file, f.name.name.clone()));
            }
            ItemKind::ExternBlock(b) => {
                for f in &b.functions {
                    ordinary_fns.insert((file, f.name.name.clone()));
                }
            }
            ItemKind::Struct(s)
                if !is_std_kernel_file(sources, file)
                    && matches!(s.name.name.as_str(), "Kernel" | "Input" | "Output" | "Accum") =>
            {
                local_view_shadows.insert((file, s.name.name.clone()), s.name.span);
            }
            ItemKind::Enum(e)
                if !is_std_kernel_file(sources, file)
                    && matches!(e.name.name.as_str(), "Kernel" | "Input" | "Output" | "Accum") =>
            {
                local_view_shadows.insert((file, e.name.name.clone()), e.name.span);
            }
            ItemKind::TypeAlias(a)
                if !is_std_kernel_file(sources, file)
                    && matches!(a.name.name.as_str(), "Kernel" | "Input" | "Output" | "Accum") =>
            {
                local_view_shadows.insert((file, a.name.name.clone()), a.name.span);
            }
            _ => {}
        }
    }

    let mut out = Vec::with_capacity(items.len());
    let mut kernel_names: HashSet<(u32, String)> = HashSet::default();
    let mut generated_try_names: HashMap<(u32, String), String> = HashMap::default();
    for item in items {
        let Some(attr) = attributes::kernel_attribute(&item.attributes).cloned() else {
            out.push(item);
            continue;
        };
        if !attr.args.is_empty() {
            return Err(err(attr.span, "#[kernel] takes no arguments"));
        }
        let ItemKind::Function(func) = item.kind else {
            return Err(err(attr.span, "#[kernel] can only be applied to top-level functions"));
        };
        let file = func.name.span.file;
        let name = &func.name;
        let try_name = format!("try_{}", name.name);
        if !kernel_names.insert((file, name.name.clone())) {
            return Err(err(
                name.span,
                format!(
                    "#[kernel] '{0}' is already defined; kernels cannot be overloaded",
                    name.name
                ),
            ));
        }
        if let Some(owner) = generated_try_names.get(&(file, name.name.clone())) {
            return Err(err(
                name.span,
                format!(
                    "#[kernel] '{}' conflicts with '{}' generated for #[kernel] '{}'",
                    name.name, name.name, owner
                ),
            ));
        }
        if kernel_names.contains(&(file, try_name.clone())) {
            return Err(err(
                name.span,
                format!(
                    "#[kernel] '{}' generates '{}', which conflicts with #[kernel] '{}'",
                    name.name, try_name, try_name
                ),
            ));
        }
        if ordinary_fns.contains(&(file, name.name.clone())) {
            return Err(err(
                name.span,
                format!(
                    "#[kernel] '{0}' conflicts with another function named '{0}'; kernels cannot be overloaded",
                    name.name
                ),
            ));
        }
        if ordinary_fns.contains(&(file, try_name.clone())) {
            return Err(err(
                name.span,
                format!(
                    "#[kernel] '{}' generates '{}', which conflicts with existing function '{}'",
                    name.name, try_name, try_name
                ),
            ));
        }
        for view in ["Kernel", "Input", "Output", "Accum"] {
            if local_view_shadows.contains_key(&(file, view.to_string())) {
                return Err(err(
                    name.span,
                    format!(
                        "#[kernel] '{}' cannot use local type '{}' in place of std.kernel.{}",
                        name.name, view, view
                    ),
                ));
            }
        }
        generated_try_names.insert((file, try_name), name.name.clone());
        let spec = validate_kernel(sources, func, item.visibility, item.attributes, item.span)?;
        emit_kernel(sources, spec, &mut out);
    }
    program.items = out;
    Ok(())
}

fn err(span: Span, message: impl Into<String>) -> TypeError {
    TypeError { code: None, message: message.into(), span }
}

/// Fresh synthetic span with unique `(start, end)` and `file = 0` so stage0's
/// span-keyed resolution tables never collide across generated expressions or
/// const-generic specializations.
fn syn_span(sources: &SourceMap, base: Span) -> Span {
    let id = sources.expansions().next_synthetic_offset();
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
    sources: &SourceMap,
    mut func: FunctionItem,
    visibility: Visibility,
    mut attrs: Vec<Attribute>,
    span: Span,
) -> Result<KernelSpec, TypeError> {
    if func.is_variadic {
        return Err(err(func.name.span, "#[kernel] functions cannot be variadic"));
    }
    let returns = func
        .return_type
        .take()
        .filter(|ret| !matches!(ret.kind.as_ref(), TypeKind::Primitive(PrimitiveType::Void)));
    if func.parameters.is_empty() {
        return Err(err(func.name.span, "#[kernel] first parameter must be Kernel<D>"));
    }
    let first = &func.parameters[0];
    let Some(rank) = match_named_generics(&first.param_type, "Kernel", 1) else {
        return Err(err(first.param_type.span, "#[kernel] first parameter must be Kernel<D>"));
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
    let mut accum_names: HashSet<String> = HashSet::default();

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
                kind: KernelParamKind::Output { elem, rank, full_overwrite: false },
                span: param.span,
            });
        } else if let Some(args) = match_named_generics(&param.param_type, "Accum", 2) {
            let elem = args[0].clone();
            let rank = args[1].clone();
            // A name may be a type parameter, which `Accumulate` checks later.
            let supported = match elem.kind.as_ref() {
                TypeKind::Primitive(p) => {
                    use PrimitiveType as P;
                    matches!(p, P::I32 | P::I64 | P::U32 | P::U64 | P::F32 | P::F64)
                }
                TypeKind::Named(_) | TypeKind::Generic(_) => true,
                _ => false,
            };
            if !supported {
                return Err(err(
                    elem.span,
                    "#[kernel] Accum elements must be i32, i64, u32, u64, f32 or f64",
                ));
            }
            accum_names.insert(param.name.name.clone());
            params.push(KernelParam {
                name: param.name,
                orig_type: param.param_type,
                kind: KernelParamKind::Accum { elem, rank, op: 0 },
                span: param.span,
            });
        } else {
            if match_named_generics(&param.param_type, "Tensor", 2).is_some() {
                return Err(err(
                    param.param_type.span,
                    "#[kernel] parameters take Input<T, D> to read a tensor, Output<T, D> to write one or Accum<T, D> to accumulate into one; pass the Tensor when calling the kernel",
                ));
            }
            validate_uniform_type(&param.param_type)?;
            params.push(KernelParam {
                name: param.name,
                orig_type: param.param_type.clone(),
                kind: KernelParamKind::Uniform { ty: param.param_type },
                span: param.span,
            });
        }
    }

    let has_grid_input = params.iter().any(|p| {
        matches!(&p.kind, KernelParamKind::Input { rank, .. } if type_structural_key(rank) == rank_key)
    });
    match &returns {
        None if output_names.is_empty() && !accum_names.is_empty() => {
            if !has_grid_input {
                return Err(err(
                    func.name.span,
                    "#[kernel] without an Output<T, D> takes its grid from an Input<T, D> of rank D, and has none",
                ));
            }
        }
        None if output_names.is_empty() => {
            return Err(err(
                func.name.span,
                "#[kernel] must return its element, as in 'f32 name(...)', or write to an Output<T, D> or Accum<T, D> parameter",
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
            if ["Tensor", "Input", "Output", "Accum"]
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

    let views = Views {
        grid_param: &grid_param.name,
        inputs: &input_names,
        outputs: &output_set,
        accums: &accum_names,
    };
    rewrite_index_sugar(sources, &mut func.body, views, false)?;

    // Validate invocation-owned writes and raw-access restrictions, and collect
    // which outputs are read or escaped anywhere in the body.
    let mut body_check = BodyCheck {
        views,
        output_reads_or_escapes: HashSet::default(),
        accum_ops: HashMap::default(),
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
        if let KernelParamKind::Accum { op, .. } = &mut p.kind {
            *op = body_check.accum_ops.get(&p.name.name).copied().unwrap_or(0);
        }
        if let KernelParamKind::Output { full_overwrite, .. } = &mut p.kind {
            *full_overwrite = unconditional_sets.contains(&p.name.name)
                && !body_check.output_reads_or_escapes.contains(&p.name.name);
        }
    }

    // A helper can still change the body's `k` or a view's shape through a
    // borrow that only type checking sees, so outputs and accumulators
    // are reached through copies that the body cannot name.
    rewrite_index_sugar(sources, &mut func.body, views, true)?;
    let outputs = params
        .iter()
        .filter(|p| {
            matches!(p.kind, KernelParamKind::Output { .. } | KernelParamKind::Accum { .. })
        })
        .map(|p| (&p.name.name, &p.orig_type));
    let copies: Vec<Statement> = std::iter::once((&grid_param.name, &first_type))
        .chain(outputs)
        .map(|(name, ty)| {
            let_stmt(
                sources,
                &owned_name(name),
                ty.clone(),
                Some(id_expr(sources, name, span)),
                span,
            )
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
            let path = n.path.iter().map(|s| s.name.as_str()).collect::<Vec<_>>().join("::");
            match &n.generics {
                Some(args) => {
                    let inner = args.iter().map(type_structural_key).collect::<Vec<_>>().join(",");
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
        ExpressionKind::Binary { left, operator, right } => {
            format!("B:({}{:?}{})", expr_structural_key(left), operator, expr_structural_key(right))
        }
        ExpressionKind::Unary { operator, operand } => {
            format!("U:({:?}{})", operator, expr_structural_key(operand))
        }
        other => format!("E:{other:?}"),
    }
}

/// The names of a kernel's invocation and view parameters.
#[derive(Clone, Copy)]
struct Views<'a> {
    grid_param: &'a str,
    inputs: &'a HashSet<String>,
    outputs: &'a HashSet<String>,
    accums: &'a HashSet<String>,
}

/// The updates an `Accum` offers. `std.kernel` numbers them in this order, as
/// `KERNEL_ACCUM_ADD` to `KERNEL_ACCUM_MAX`.
const ACCUM_UPDATES: [&str; 3] = ["add", "min", "max"];

/// Rewrites `view[idx]` sugar into the `Input`/`Output` accessor calls it
/// stands for. Runs before `BodyCheck`, so ownership checks and the
/// full-overwrite proof see one form only.
struct IndexSugar<'a> {
    sources: &'a SourceMap,
    views: Views<'a>,
    /// Local bindings in scope, innermost last. An index on a shadowed view
    /// name stays as written.
    locals: Vec<String>,
    /// Second pass, after `BodyCheck`: point every `out.set(k, ..)`,
    /// `out.get(k)` and accumulator update at the copies made on entry to the
    /// body.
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
                if (self.views.inputs.contains(&id.name)
                    || self.views.outputs.contains(&id.name))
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
        matches!(view.kind.as_ref(), ExpressionKind::Identifier(id) if self.views.inputs.contains(&id.name))
            && matches!(index.kind.as_ref(), ExpressionKind::Identifier(id) if id.name == self.views.grid_param)
    }

    /// The `Input` parameter whose element `place` names (`src[i]`, `src[i].x`).
    fn input_element<'e>(&self, mut place: &'e Expression) -> Option<&'e Identifier> {
        loop {
            place = match place.kind.as_ref() {
                ExpressionKind::Index { object, .. } => {
                    if let Some(id) = self.view_name(object) {
                        return self.views.inputs.contains(&id.name).then_some(id);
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
            let message =
                format!("#[kernel] cannot write to read-only Input parameter '{}'", id.name);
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
        let ExpressionKind::Binary { left, operator, right } = expr.kind.as_mut() else {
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
                    respan_identifier(self.sources, view.clone()),
                    "get",
                    vec![respan_identifier(self.sources, index.clone())],
                    left_span,
                );
                let operator_span = gap_span(self.sources, left_span, right.span, span);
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
            ExpressionKind::Binary { operator, .. } if assignment(operator).is_some() => {
                self.assignment(expr)
            }
            ExpressionKind::Index { object, index } => {
                self.expression(index);
                if self.view_name(object).is_none() {
                    return self.expression(object);
                }
                let (view, mut index) = (take_expr(object), take_expr(index));
                if self.is_input_at_invocation(&view, &index) {
                    index = field_access(self.sources, index, "position", span);
                }
                *expr = accessor_call(view, "get", vec![index], span);
            }
            ExpressionKind::Unary {
                operator: UnaryOperator::Increment | UnaryOperator::Decrement,
                operand,
            }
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
                    && let ExpressionKind::Identifier(view) = receiver.kind.as_mut()
                {
                    let name = method.name.as_str();
                    if self.views.accums.contains(&view.name) && ACCUM_UPDATES.contains(&name) {
                        view.name = owned_name(&view.name);
                    } else if self.views.outputs.contains(&view.name)
                        && matches!(name, "set" | "get")
                        && let Some(ExpressionKind::Identifier(k)) =
                            arguments.first_mut().map(|a| a.kind.as_mut())
                    {
                        view.name = owned_name(&view.name);
                        k.name = owned_name(&k.name);
                    }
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
                    if let PatternKind::Range { start, end, .. } = &mut arm.pattern.kind {
                        self.expression(start);
                        self.expression(end);
                    }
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
    sources: &SourceMap,
    body: &mut Block,
    views: Views,
    owned_writes: bool,
) -> Result<(), TypeError> {
    let mut sugar = IndexSugar { sources, views, locals: Vec::new(), owned_writes, error: None };
    sugar.block(body);
    sugar.error.map_or(Ok(()), Err)
}

/// Moves `slot` out, leaving a placeholder in a node about to be replaced.
fn take_expr(slot: &mut Expression) -> Expression {
    std::mem::replace(slot, expr(ExpressionKind::Tuple(Vec::new()), Span::default()))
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
fn respan_identifier(sources: &SourceMap, mut e: Expression) -> Expression {
    if let ExpressionKind::Identifier(id) = e.kind.as_mut() {
        e.span = syn_span(sources, e.span);
        id.span = e.span;
    }
    e
}

/// The source between two operands, which holds only the operator. No other
/// expression has this span, and diagnostics still point at the right file.
fn gap_span(sources: &SourceMap, left: Span, right: Span, whole: Span) -> Span {
    if left.file != right.file || left.expansion != right.expansion || left.end >= right.start {
        return syn_span(sources, whole);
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
    views: Views<'a>,
    output_reads_or_escapes: HashSet<String>,
    /// The update each accumulator takes, as a position in `ACCUM_UPDATES`.
    accum_ops: HashMap<String, usize>,
    /// The first violation in the body.
    error: Option<TypeError>,
}

fn accum_usage(name: &str) -> String {
    format!(
        "#[kernel] Accum '{name}' can only be used with .add(pos, value), .min(pos, value), .max(pos, value), .len(), .dim(axis), .ndim(), or .shape"
    )
}

/// The methods of the invocation parameter.
const INVOCATION_METHODS: [&str; 20] = [
    "index",
    "count",
    "axis",
    "row",
    "col",
    "depth",
    "axis_f32",
    "axis_f64",
    "row_f32",
    "col_f32",
    "depth_f32",
    "row_f64",
    "col_f64",
    "depth_f64",
    "norm_f32",
    "norm_f64",
    "u",
    "v",
    "u_f64",
    "v_f64",
];

impl BodyCheck<'_> {
    fn is_protected_name(&self, name: &str) -> bool {
        name == self.views.grid_param
            || self.views.inputs.contains(name)
            || self.views.outputs.contains(name)
            || self.views.accums.contains(name)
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
                    let message = format!(
                        "#[kernel] cannot call method '.{name}' on projection of parameter '{root}'"
                    );
                    Err(err(method.span, message))
                }
                None => Ok(None),
            };
        };
        let unsupported = |kind: &str| {
            let message = format!("#[kernel] unsupported method '.{name}' on {kind} '{}'", id.name);
            Err(err(method.span, message))
        };
        if id.name == self.views.grid_param {
            if !INVOCATION_METHODS.contains(&name) {
                return unsupported("invocation parameter");
            }
        } else if self.views.inputs.contains(&id.name) {
            if !matches!(name, "get" | "at" | "contains" | "len" | "dim" | "ndim") {
                return unsupported("Input");
            }
        } else if self.views.accums.contains(&id.name) {
            if let Some(op) = ACCUM_UPDATES.iter().position(|update| *update == name) {
                if arguments.len() != 2 {
                    return Err(err(
                        method.span,
                        format!("Accum.{name} expects (position, value)"),
                    ));
                }
                // The result of mixed updates would depend on their order.
                let first = *self.accum_ops.entry(id.name.clone()).or_insert(op);
                if first != op {
                    let message = format!(
                        "#[kernel] Accum '{}' takes one kind of update, and already uses .{}; use a second Accum for .{name}",
                        id.name, ACCUM_UPDATES[first]
                    );
                    return Err(err(method.span, message));
                }
            } else if !matches!(name, "len" | "dim" | "ndim") {
                return unsupported("Accum");
            }
        } else if self.views.outputs.contains(&id.name) {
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
                        ExpressionKind::Identifier(arg) if arg.name == self.views.grid_param
                    );
                    if !is_own_k {
                        let message = format!(
                            "#[kernel] Output.{name} must {verb} through invocation parameter '{}'",
                            self.views.grid_param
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
            ExpressionKind::Binary { left, operator, .. } if assignment(operator).is_some() => {
                Some(left)
            }
            ExpressionKind::Unary {
                operator: UnaryOperator::Increment | UnaryOperator::Decrement,
                operand,
            }
            | ExpressionKind::Postfix { operand, .. } => Some(operand),
            _ => None,
        };
        if let Some(target) = modified
            && let Some(root) = self.protected_root(target)
        {
            if self.views.accums.contains(root) {
                return Err(err(target.span, accum_usage(root)));
            }
            return Err(err(
                target.span,
                format!("#[kernel] parameter '{root}' cannot be modified"),
            ));
        }
        match expr.kind.as_ref() {
            ExpressionKind::Identifier(id) if self.views.accums.contains(&id.name) => {
                return Err(err(id.span, accum_usage(&id.name)));
            }
            ExpressionKind::Identifier(id) if self.views.outputs.contains(&id.name) => {
                let message = format!(
                    "#[kernel] Output '{0}' can only be used with [{1}], .set({1}, value), .get({1}), .len(), .dim(axis), .ndim(), or .shape",
                    id.name, self.views.grid_param
                );
                return Err(err(id.span, message));
            }
            ExpressionKind::Identifier(id) if self.views.inputs.contains(&id.name) => {
                let message = format!(
                    "#[kernel] Input '{}' can only be used with [pos], .get(pos), .contains(pos), .len(), .dim(axis), .ndim(), or .shape",
                    id.name
                );
                return Err(err(id.span, message));
            }
            ExpressionKind::FieldAccess { object, field } => {
                if let ExpressionKind::Identifier(id) = object.kind.as_ref() {
                    let kind = if self.views.outputs.contains(&id.name) {
                        Some("Output")
                    } else if self.views.accums.contains(&id.name) {
                        Some("Accum")
                    } else {
                        self.views.inputs.contains(&id.name).then_some("Input")
                    };
                    if let Some(kind) = kind {
                        if field.name == "shape" {
                            return Ok(());
                        }
                        let access =
                            if kind == "Input" && field.name == "data" { "raw " } else { "" };
                        let message = format!(
                            "#[kernel] cannot access {access}'.{}' on {kind} '{}'",
                            field.name, id.name
                        );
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
                    let message =
                        format!("#[kernel] cannot take address of or borrow parameter '{root}'");
                    return Err(err(expression.span, message));
                }
            }
            ExpressionKind::Slice { object, .. } => {
                if let Some(root) = self.protected_root(object) {
                    return Err(err(
                        object.span,
                        format!("#[kernel] cannot slice protected parameter '{root}'"),
                    ));
                }
            }
            ExpressionKind::ForIn { binding, .. } => self.check_shadow(binding)?,
            ExpressionKind::Match { expression, arms } => {
                self.expression(expression);
                for arm in arms {
                    if let PatternKind::Range { start, end, .. } = &arm.pattern.kind {
                        self.expression(start);
                        self.expression(end);
                    }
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
            ExpressionKind::FieldAccess { object, .. } | ExpressionKind::Index { object, .. } => {
                expr = object
            }
            _ => return None,
        }
    }
}

/// Definite-write abstract state for one `Output` parameter across a statement
/// or expression.
#[derive(Clone, Copy)]
struct WriteFlow {
    /// True if every normal (non-returning) exit from this construct has
    /// definitely written the output at `k`.
    written: bool,
    /// True if control can reach the end of this construct without returning.
    falls_through: bool,
    /// True if any early return (or opaque macro/asm/lambda) may exit the
    /// kernel while the output is still unwritten.
    returned_unwritten: bool,
}

/// Returns the names of `Output` parameters proven to be written via
/// `out.set(k, expr)` on every execution path through `block` without returning
/// early while unwritten. Handles straight-line code, nested blocks,
/// exhaustive `if`/`else`, early returns after a write, and `match` arms.
fn collect_unconditional_sets(
    block: &Block,
    grid_param: &str,
    outputs: &HashSet<String>,
) -> HashSet<String> {
    let mut written = HashSet::default();
    for output in outputs {
        let flow = block_write_flow(block, grid_param, output, false);
        if !flow.returned_unwritten && (!flow.falls_through || flow.written) {
            written.insert(output.clone());
        }
    }
    written
}

fn expr_may_return(expr: &Expression) -> bool {
    let mut leaves = MayReturn::default();
    leaves.expression(expr);
    leaves.0
}

fn stmt_may_return(stmt: &Statement) -> bool {
    let mut leaves = MayReturn::default();
    leaves.statement(stmt);
    leaves.0
}

fn block_write_flow(block: &Block, grid_param: &str, output: &str, mut written: bool) -> WriteFlow {
    let mut returned_unwritten = false;
    for stmt in &block.statements {
        let step = stmt_write_flow(stmt, grid_param, output, written);
        returned_unwritten |= step.returned_unwritten;
        if !step.falls_through {
            return WriteFlow { written: step.written, falls_through: false, returned_unwritten };
        }
        written = step.written;
    }
    WriteFlow { written, falls_through: true, returned_unwritten }
}

fn stmt_write_flow(stmt: &Statement, grid_param: &str, output: &str, written: bool) -> WriteFlow {
    match &stmt.kind {
        StatementKind::Return(val) => {
            let _ = val;
            WriteFlow { written, falls_through: false, returned_unwritten: !written }
        }
        StatementKind::Expression(expr) => expr_write_flow(expr, grid_param, output, written),
        // Loops, declarations, defer, etc. are not assumed to write `output`,
        // but any nested early return before a write must still be recorded.
        _ => WriteFlow {
            written,
            falls_through: true,
            returned_unwritten: !written && stmt_may_return(stmt),
        },
    }
}

fn expr_write_flow(expr: &Expression, grid_param: &str, output: &str, written: bool) -> WriteFlow {
    match expr.kind.as_ref() {
        ExpressionKind::MethodCall { receiver, method, arguments }
            if method.name == "set"
                && arguments.len() == 2
                && matches!(receiver.kind.as_ref(), ExpressionKind::Identifier(id) if id.name == output)
                && matches!(arguments[0].kind.as_ref(), ExpressionKind::Identifier(k) if k.name == grid_param) =>
        {
            WriteFlow {
                written: true,
                falls_through: true,
                returned_unwritten: !written && expr_may_return(&arguments[1]),
            }
        }
        ExpressionKind::Block(block) => block_write_flow(block, grid_param, output, written),
        ExpressionKind::If { condition, then_branch, else_branch } => {
            let cond_ret = !written && expr_may_return(condition);
            let then_flow = block_write_flow(then_branch, grid_param, output, written);
            let else_flow = match else_branch {
                Some(b) => block_write_flow(b, grid_param, output, written),
                None => WriteFlow { written, falls_through: true, returned_unwritten: false },
            };
            let falls_through = then_flow.falls_through || else_flow.falls_through;
            let both_written = (!then_flow.falls_through || then_flow.written)
                && (!else_flow.falls_through || else_flow.written);
            WriteFlow {
                written: falls_through && both_written,
                falls_through,
                returned_unwritten: cond_ret
                    || then_flow.returned_unwritten
                    || else_flow.returned_unwritten,
            }
        }
        ExpressionKind::Match { expression, arms } if !arms.is_empty() => {
            let mut returned_unwritten = !written && expr_may_return(expression);
            let mut falls_through = false;
            let mut all_written = true;
            for arm in arms {
                if let PatternKind::Range { start, end, .. } = &arm.pattern.kind {
                    returned_unwritten |=
                        !written && (expr_may_return(start) || expr_may_return(end));
                }
                if let Some(guard) = &arm.guard {
                    returned_unwritten |= !written && expr_may_return(guard);
                }
                let arm_flow = expr_write_flow(&arm.body, grid_param, output, written);
                returned_unwritten |= arm_flow.returned_unwritten;
                if arm_flow.falls_through {
                    falls_through = true;
                    all_written &= arm_flow.written;
                }
            }
            WriteFlow { written: falls_through && all_written, falls_through, returned_unwritten }
        }
        _ => WriteFlow {
            written,
            falls_through: true,
            returned_unwritten: !written && expr_may_return(expr),
        },
    }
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
            ExpressionKind::MacroCall { .. }
            | ExpressionKind::Asm { .. }
            | ExpressionKind::Lambda { .. } => {
                self.0 = true;
            }
            _ => walk_expression(self, expr),
        }
    }
}

fn generic_arg_types(
    sources: &SourceMap,
    generics: &Option<Generics>,
    base: Span,
) -> Option<Vec<Type>> {
    let g = generics.as_ref()?;
    let args: Vec<Type> = g
        .params
        .iter()
        .filter_map(|p| match p {
            GenericParam::Type(t) => Some(named_type(&t.name.name, None, syn_span(sources, base))),
            GenericParam::Const { name, .. } => {
                Some(named_type(&name.name, None, syn_span(sources, base)))
            }
            GenericParam::Lifetime(_) => None,
        })
        .collect();
    if args.is_empty() { None } else { Some(args) }
}

fn ident(name: impl Into<String>, span: Span) -> Identifier {
    Identifier { name: name.into(), span }
}

fn expr(kind: ExpressionKind, span: Span) -> Expression {
    Expression { kind: Box::new(kind), span, ty: TypeSlot::default(), methods: Default::default() }
}

fn id_expr(sources: &SourceMap, name: &str, base: Span) -> Expression {
    let s = syn_span(sources, base);
    expr(ExpressionKind::Identifier(ident(name, s)), s)
}

fn int_expr(sources: &SourceMap, val: i128, base: Span) -> Expression {
    let s = syn_span(sources, base);
    expr(ExpressionKind::Literal(Literal::Integer(val)), s)
}

fn bool_expr(sources: &SourceMap, val: bool, base: Span) -> Expression {
    let s = syn_span(sources, base);
    expr(ExpressionKind::Literal(Literal::Bool(val)), s)
}

fn prim_type(p: PrimitiveType, span: Span) -> Type {
    Type { kind: Box::new(TypeKind::Primitive(p)), span }
}

fn named_type(name: &str, generics: Option<Vec<Type>>, span: Span) -> Type {
    Type {
        kind: Box::new(TypeKind::Named(NamedType { path: vec![ident(name, span)], generics })),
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

fn method_call(
    sources: &SourceMap,
    receiver: Expression,
    method: &str,
    arguments: Vec<Expression>,
    base: Span,
) -> Expression {
    let s = syn_span(sources, base);
    expr(
        ExpressionKind::MethodCall {
            receiver: Box::new(receiver),
            method: ident(method, s),
            arguments,
        },
        s,
    )
}

fn field_access(sources: &SourceMap, object: Expression, field: &str, base: Span) -> Expression {
    let s = syn_span(sources, base);
    expr(ExpressionKind::FieldAccess { object: Box::new(object), field: ident(field, s) }, s)
}

fn index_expr(
    sources: &SourceMap,
    object: Expression,
    index: Expression,
    base: Span,
) -> Expression {
    let s = syn_span(sources, base);
    expr(ExpressionKind::Index { object: Box::new(object), index: Box::new(index) }, s)
}

fn cast_expr(
    sources: &SourceMap,
    expression: Expression,
    target_type: Type,
    base: Span,
) -> Expression {
    let s = syn_span(sources, base);
    expr(
        ExpressionKind::Cast {
            expression: Box::new(expression),
            target_type: Box::new(target_type),
        },
        s,
    )
}

fn addr_of(sources: &SourceMap, expression: Expression, base: Span) -> Expression {
    let s = syn_span(sources, base);
    expr(ExpressionKind::Reference { is_mutable: false, expression: Box::new(expression) }, s)
}

fn binary(
    sources: &SourceMap,
    left: Expression,
    operator: BinaryOperator,
    right: Expression,
    base: Span,
) -> Expression {
    let kind = ExpressionKind::Binary { left: Box::new(left), operator, right: Box::new(right) };
    expr(kind, syn_span(sources, base))
}

fn assign_stmt(sources: &SourceMap, left: Expression, right: Expression, base: Span) -> Statement {
    let value = binary(sources, left, BinaryOperator::Assign, right, base);
    Statement { span: value.span, kind: StatementKind::Expression(value) }
}

fn let_binding(
    sources: &SourceMap,
    name: &str,
    ty: Type,
    initializer: Option<Expression>,
    base: Span,
) -> LetStatement {
    let s = syn_span(sources, base);
    LetStatement {
        pattern: Pattern { kind: PatternKind::Identifier(ident(name, s)), span: s },
        type_annotation: Some(ty),
        initializer,
        is_mutable: true,
        is_static: false,
        is_volatile: false,
    }
}

fn let_stmt(
    sources: &SourceMap,
    name: &str,
    ty: Type,
    initializer: Option<Expression>,
    base: Span,
) -> Statement {
    let binding = let_binding(sources, name, ty, initializer, base);
    Statement { span: binding.pattern.span, kind: StatementKind::Let(binding) }
}

fn return_stmt(sources: &SourceMap, value: Expression, base: Span) -> Statement {
    let s = syn_span(sources, base);
    Statement { kind: StatementKind::Return(Some(value)), span: s }
}

fn fn_call(
    sources: &SourceMap,
    name: &str,
    generic_args: Option<Vec<Type>>,
    arguments: Vec<Expression>,
    base: Span,
) -> Expression {
    let s = syn_span(sources, base);
    let callee = match generic_args {
        Some(args) => expr(
            ExpressionKind::TypeName(named_type(name, Some(args), syn_span(sources, base))),
            syn_span(sources, base),
        ),
        None => id_expr(sources, name, base),
    };
    expr(ExpressionKind::Call { function: Box::new(callee), arguments }, s)
}

fn block(sources: &SourceMap, statements: Vec<Statement>, base: Span) -> Block {
    Block { statements, span: syn_span(sources, base) }
}

fn expr_stmt(sources: &SourceMap, e: Expression, base: Span) -> Statement {
    Statement { kind: StatementKind::Expression(e), span: syn_span(sources, base) }
}

fn if_stmt(
    sources: &SourceMap,
    condition: Expression,
    then: Vec<Statement>,
    base: Span,
) -> Statement {
    let kind = ExpressionKind::If {
        condition: Box::new(condition),
        then_branch: block(sources, then, base),
        else_branch: None,
    };
    expr_stmt(sources, expr(kind, syn_span(sources, base)), base)
}

fn param(sources: &SourceMap, name: &Identifier, param_type: Type, base: Span) -> Parameter {
    Parameter {
        name: name.clone(),
        param_type,
        is_mutable: true,
        is_variadic: false,
        span: syn_span(sources, base),
    }
}

fn result_type(sources: &SourceMap, ok: Type, base: Span) -> Type {
    let error = named_type("KernelError", None, syn_span(sources, base));
    named_type("Result", Some(vec![ok, error]), syn_span(sources, base))
}

fn tensor_type(sources: &SourceMap, elem: &Type, rank: &Type, base: Span) -> Type {
    named_type("Tensor", Some(vec![elem.clone(), rank.clone()]), syn_span(sources, base))
}

/// `result_ty.<variant>(value)`
fn result_value(
    sources: &SourceMap,
    result_ty: Type,
    variant: &str,
    value: Expression,
    base: Span,
) -> Expression {
    let ty = expr(ExpressionKind::TypeName(result_ty), syn_span(sources, base));
    method_call(sources, ty, variant, vec![value], base)
}

/// Returns `KernelError.ShapeMismatch` when tensors `a` and `b` differ in shape.
fn shape_check(
    sources: &SourceMap,
    a: &str,
    b: &str,
    rank: &Type,
    result_ty: Type,
    base: Span,
) -> Statement {
    let equal = fn_call(
        sources,
        "kernel_shapes_equal",
        Some(vec![rank.clone()]),
        vec![
            method_call(sources, id_expr(sources, a, base), "shape", vec![], base),
            method_call(sources, id_expr(sources, b, base), "shape", vec![], base),
        ],
        base,
    );
    let differ = ExpressionKind::Unary { operator: UnaryOperator::Not, operand: Box::new(equal) };
    let mismatch =
        field_access(sources, id_expr(sources, "KernelError", base), "ShapeMismatch", base);
    let fail = return_stmt(sources, result_value(sources, result_ty, "Err", mismatch, base), base);
    if_stmt(sources, expr(differ, syn_span(sources, base)), vec![fail], base)
}

/// Emits the items of one kernel. `<name>` reports a failed launch and aborts;
/// `try_<name>` returns the error.
fn emit_kernel(sources: &SourceMap, mut spec: KernelSpec, out: &mut Vec<Item>) {
    let try_name = ident(format!("try_{}", spec.name.name), spec.name.span);
    let Some(elem) = spec.returns.take() else {
        out.push(emit_loud_wrapper(sources, &spec, &try_name, None));
        let span = source_span(spec.span);
        out.extend(emit_kernel_items(sources, spec, try_name, span));
        return;
    };
    out.push(emit_loud_wrapper(sources, &spec, &try_name, Some(&elem)));
    let run_name = ident(format!("__kernel_run_{}", spec.name.name), spec.name.span);
    out.push(emit_value_dispatcher(sources, &spec, try_name, &run_name, &elem));
    out.push(lower_returned_element(sources, &mut spec, elem));
    let span = syn_span(sources, spec.span);
    out.extend(emit_kernel_items(sources, spec, run_name, span));
}

/// Turns a kernel that returns its element into one that writes it to an added
/// `Output`, and returns the function that keeps the original body.
fn lower_returned_element(sources: &SourceMap, spec: &mut KernelSpec, elem: Type) -> Item {
    let base = spec.span;
    let value_name = format!("__kernel_value_{}", spec.name.name);
    let kernel_ty = named_type("Kernel", Some(vec![spec.rank.clone()]), syn_span(sources, base));
    let mut parameters = vec![param(sources, &spec.grid_param, kernel_ty, base)];
    let mut arguments = vec![id_expr(sources, &spec.grid_param.name, base)];
    for p in &spec.params {
        parameters.push(param(sources, &p.name, p.orig_type.clone(), base));
        arguments.push(id_expr(sources, &p.name.name, base));
    }
    let value = fn_call(
        sources,
        &value_name,
        generic_arg_types(sources, &spec.generics, base),
        arguments,
        base,
    );
    let store = method_call(
        sources,
        id_expr(sources, RESULT_NAME, base),
        "set",
        vec![id_expr(sources, &spec.grid_param.name, base), value],
        base,
    );
    let body = std::mem::replace(
        &mut spec.body,
        block(sources, vec![expr_stmt(sources, store, base)], base),
    );
    let view = vec![elem.clone(), spec.rank.clone()];
    spec.params.push(KernelParam {
        name: ident(RESULT_NAME, syn_span(sources, base)),
        orig_type: named_type("Output", Some(view), syn_span(sources, base)),
        kind: KernelParamKind::Output {
            elem: elem.clone(),
            rank: spec.rank.clone(),
            full_overwrite: true,
        },
        span: syn_span(sources, base),
    });
    spec.function(
        ident(value_name, spec.name.span),
        parameters,
        elem,
        body,
        syn_span(sources, base),
        inlined(&spec.attributes),
    )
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

impl KernelSpec {
    /// A function emitted for this kernel, which shares its generics and
    /// visibility.
    fn function(
        &self,
        name: Identifier,
        parameters: Vec<Parameter>,
        return_type: Type,
        body: Block,
        span: Span,
        attributes: Vec<Attribute>,
    ) -> Item {
        Item {
            kind: ItemKind::Function(FunctionItem {
                name,
                generics: self.generics.clone(),
                is_variadic: false,
                parameters,
                return_type: Some(return_type),
                body,
            }),
            span,
            visibility: self.visibility.clone(),
            attributes,
        }
    }
}

/// Host parameters of a dispatcher and the arguments that forward them.
fn dispatch_params(sources: &SourceMap, spec: &KernelSpec) -> (Vec<Parameter>, Vec<Expression>) {
    let base = spec.span;
    let device = ident(DEVICE_NAME, syn_span(sources, base));
    let device_ty = named_type("Device", None, syn_span(sources, base));
    let mut parameters =
        vec![param(sources, &device, ref_type(device_ty, false, syn_span(sources, base)), base)];
    let mut arguments = vec![id_expr(sources, DEVICE_NAME, base)];
    for p in &spec.params {
        let ty = match &p.kind {
            KernelParamKind::Input { elem, rank } => {
                ref_type(tensor_type(sources, elem, rank, base), false, syn_span(sources, base))
            }
            KernelParamKind::Output { elem, rank, .. }
            | KernelParamKind::Accum { elem, rank, .. } => {
                ref_type(tensor_type(sources, elem, rank, base), true, syn_span(sources, base))
            }
            KernelParamKind::Uniform { ty } => ty.clone(),
        };
        parameters.push(param(sources, &p.name, ty, base));
        arguments.push(id_expr(sources, &p.name.name, base));
    }
    (parameters, arguments)
}

/// The inputs of the grid's rank, which define the grid of a kernel without an
/// `Output` parameter.
fn grid_inputs(spec: &KernelSpec) -> Vec<&str> {
    let rank_key = type_structural_key(&spec.rank);
    spec.params
        .iter()
        .filter(|p| {
            matches!(&p.kind, KernelParamKind::Input { rank, .. } if type_structural_key(rank) == rank_key)
        })
        .map(|p| p.name.name.as_str())
        .collect()
}

/// `try_<name>` of a kernel that returns its element: allocates the result over
/// the shape shared by every input of the grid's rank, then runs the kernel.
fn emit_value_dispatcher(
    sources: &SourceMap,
    spec: &KernelSpec,
    name: Identifier,
    run_name: &Identifier,
    elem: &Type,
) -> Item {
    let base = spec.span;
    let tensor_ty = || tensor_type(sources, elem, &spec.rank, base);
    let result_ty = || result_type(sources, tensor_ty(), base);
    let grid_inputs = grid_inputs(spec);
    let first = grid_inputs[0];
    let mut stmts: Vec<Statement> = grid_inputs[1..]
        .iter()
        .map(|other| shape_check(sources, first, other, &spec.rank, result_ty(), base))
        .collect();

    let shape = method_call(sources, id_expr(sources, first, base), "shape", vec![], base);
    let new_tensor = method_call(
        sources,
        expr(ExpressionKind::TypeName(tensor_ty()), syn_span(sources, base)),
        "new",
        vec![shape],
        base,
    );
    stmts.push(let_stmt(sources, RESULT_NAME, tensor_ty(), Some(new_tensor), base));

    let (parameters, mut arguments) = dispatch_params(sources, spec);
    let out_ref = ExpressionKind::Reference {
        is_mutable: true,
        expression: Box::new(id_expr(sources, RESULT_NAME, base)),
    };
    arguments.push(expr(out_ref, syn_span(sources, base)));
    let run = fn_call(
        sources,
        &run_name.name,
        generic_arg_types(sources, &spec.generics, base),
        arguments,
        base,
    );
    let run_ty = result_type(sources, prim_type(PrimitiveType::I64, syn_span(sources, base)), base);
    stmts.push(let_stmt(sources, LAUNCH_NAME, run_ty, Some(run), base));
    let launch =
        |method| method_call(sources, id_expr(sources, LAUNCH_NAME, base), method, vec![], base);
    let error = result_value(sources, result_ty(), "Err", launch("unwrap_err"), base);
    stmts.push(if_stmt(sources, launch("is_err"), vec![return_stmt(sources, error, base)], base));
    let moved = expr(
        ExpressionKind::Move(Box::new(id_expr(sources, RESULT_NAME, base))),
        syn_span(sources, base),
    );
    stmts.push(return_stmt(sources, result_value(sources, result_ty(), "Ok", moved, base), base));

    let body = block(sources, stmts, base);
    spec.function(name, parameters, result_ty(), body, source_span(base), spec.attributes.clone())
}

/// Span at the start of the kernel in its own file, which `syn_span` leaves
/// out. It exports `try_<name>` from that file's module, and the empty range
/// leaves `<name>` as the only item that publishes the `#[kernel]` source. A
/// backtrace names the file for the CPU worker.
fn source_span(base: Span) -> Span {
    Span { end: base.start, ..base }
}

/// `<name>`: calls `try_<name>`, and on failure prints the kernel, the error and
/// each tensor's shape before aborting.
fn emit_loud_wrapper(
    sources: &SourceMap,
    spec: &KernelSpec,
    try_name: &Identifier,
    elem: Option<&Type>,
) -> Item {
    let base = spec.span;
    let ok_ty = match elem {
        Some(elem) => tensor_type(sources, elem, &spec.rank, base),
        None => prim_type(PrimitiveType::I64, syn_span(sources, base)),
    };
    let (parameters, arguments) = dispatch_params(sources, spec);
    let call = fn_call(
        sources,
        &try_name.name,
        generic_arg_types(sources, &spec.generics, base),
        arguments,
        base,
    );
    let launch =
        |method| method_call(sources, id_expr(sources, LAUNCH_NAME, base), method, vec![], base);
    let text = |s: &str| {
        expr(ExpressionKind::Literal(Literal::String(s.to_string())), syn_span(sources, base))
    };

    let mut report = vec![expr_stmt(
        sources,
        fn_call(
            sources,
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
            KernelParamKind::Accum { .. } => "Accum",
            KernelParamKind::Uniform { .. } => continue,
        };
        let describe = method_call(
            sources,
            id_expr(sources, &p.name.name, base),
            "kernel_report_shape",
            vec![text(role), text(&p.name.name)],
            base,
        );
        report.push(expr_stmt(sources, describe, base));
    }
    report.push(expr_stmt(sources, fn_call(sources, "abort", None, vec![], base), base));

    let mut stmts = vec![
        let_stmt(sources, LAUNCH_NAME, result_type(sources, ok_ty.clone(), base), Some(call), base),
        if_stmt(sources, launch("is_err"), report, base),
    ];
    if elem.is_some() {
        stmts.push(return_stmt(sources, launch("unwrap"), base));
    }
    let return_type = match elem {
        Some(_) => ok_ty,
        None => prim_type(PrimitiveType::Void, syn_span(sources, base)),
    };
    let body = block(sources, stmts, base);
    spec.function(spec.name.clone(), parameters, return_type, body, base, spec.attributes.clone())
}

/// Emits the body helper, argument struct, device entry, and the dispatcher
/// `Result<i64, KernelError> <dispatcher>(&Device, ...)`.
fn emit_kernel_items(
    sources: &SourceMap,
    mut spec: KernelSpec,
    dispatcher: Identifier,
    dispatcher_span: Span,
) -> Vec<Item> {
    let base = spec.span;
    let (disp_params, _) = dispatch_params(sources, &spec);
    let body_name = format!("__kernel_body_{}", spec.name.name);
    let args_name = format!("__kernel_args_{}", spec.name.name);
    let entry_name = format!("__kernel_entry_{}", spec.name.name);

    let g_args = generic_arg_types(sources, &spec.generics, base);
    let kernel_ty = || named_type("Kernel", Some(vec![spec.rank.clone()]), syn_span(sources, base));
    let args_ty = || named_type(&args_name, g_args.clone(), syn_span(sources, base));
    let result_i64_ty =
        || result_type(sources, prim_type(PrimitiveType::I64, syn_span(sources, base)), base);
    let void_ptr_ty = || {
        ptr_type(prim_type(PrimitiveType::Void, syn_span(sources, base)), syn_span(sources, base))
    };
    let void_ptr_ptr_ty = || ptr_type(void_ptr_ty(), syn_span(sources, base));

    let kernel_body = std::mem::replace(&mut spec.body, block(sources, Vec::new(), base));
    // 1. Original kernel body helper: `__kernel_body_<name>`.
    let mut body_params = vec![param(sources, &spec.grid_param, kernel_ty(), base)];
    for p in &spec.params {
        let parameter = param(sources, &p.name, p.orig_type.clone(), base);
        body_params.push(Parameter { span: p.span, ..parameter });
    }
    let body_item = spec.function(
        ident(&body_name, spec.name.span),
        body_params,
        prim_type(PrimitiveType::Void, syn_span(sources, base)),
        kernel_body,
        syn_span(sources, base),
        inlined(&spec.attributes),
    );

    let param_field_name = |idx: usize, kind: &KernelParamKind| -> String {
        match kind {
            KernelParamKind::Input { .. } => format!("__agk_in_{idx}"),
            KernelParamKind::Output { .. } => format!("__agk_out_{idx}"),
            KernelParamKind::Accum { .. } => format!("__agk_acc_{idx}"),
            KernelParamKind::Uniform { .. } => format!("__agk_u_{idx}"),
        }
    };

    // 2. Argument block struct: `struct __kernel_args_<name>`.
    // Fields use `__agk_in_`, `__agk_out_`, `__agk_acc_`, and `__agk_u_` names so user
    // parameters can never collide and typeck knows each parameter's exact kind.
    let field = |name: String, field_type: Type, span: Span| Field {
        name: ident(name, syn_span(sources, base)),
        field_type,
        visibility: Visibility::Public,
        tags: HashMap::default(),
        span,
    };
    let mut fields = vec![field("__agk_grid".to_string(), kernel_ty(), syn_span(sources, base))];
    for (idx, p) in spec.params.iter().enumerate() {
        fields.push(field(param_field_name(idx, &p.kind), p.orig_type.clone(), p.span));
    }
    let args_item = Item {
        kind: ItemKind::Struct(StructItem {
            name: ident(&args_name, syn_span(sources, base)),
            generics: spec.generics.clone(),
            fields,
        }),
        span: syn_span(sources, base),
        visibility: spec.visibility.clone(),
        attributes: Vec::new(),
    };

    // 3. Device entry wrapper: `void __kernel_entry_<name>(__kernel_args_<name> __agk_a, i64 __agk_i)`.
    let mut entry_call_args = Vec::with_capacity(spec.params.len() + 1);
    entry_call_args.push(method_call(
        sources,
        field_access(sources, id_expr(sources, "__agk_a", base), "__agk_grid", base),
        "at",
        vec![id_expr(sources, "__agk_i", base)],
        base,
    ));
    for (idx, p) in spec.params.iter().enumerate() {
        let fname = param_field_name(idx, &p.kind);
        let mut view = field_access(sources, id_expr(sources, "__agk_a", base), &fname, base);
        if matches!(p.kind, KernelParamKind::Accum { .. }) {
            view = method_call(sources, view, "device_lane", vec![], base);
        }
        entry_call_args.push(view);
    }
    let entry_call = fn_call(sources, &body_name, g_args.clone(), entry_call_args, base);
    let entry_params = vec![
        param(sources, &ident("__agk_a", syn_span(sources, base)), args_ty(), base),
        param(
            sources,
            &ident("__agk_i", syn_span(sources, base)),
            prim_type(PrimitiveType::I64, syn_span(sources, base)),
            base,
        ),
    ];
    let entry_item = spec.function(
        ident(&entry_name, syn_span(sources, base)),
        entry_params,
        prim_type(PrimitiveType::Void, syn_span(sources, base)),
        block(sources, vec![expr_stmt(sources, entry_call, base)], base),
        syn_span(sources, base),
        Vec::new(),
    );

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
    // Outputs define the grid; without one, the inputs of its rank do.
    let grid_tensors: Vec<&str> = if output_params.is_empty() {
        grid_inputs(&spec)
    } else {
        output_params.iter().map(|(_, p)| p.name.name.as_str()).collect()
    };

    // Enforce `Copy` on every uniform parameter (rejects owning types like
    // `String` or `Vec<T>` that would be copied and dropped per invocation).
    for p in &spec.params {
        if matches!(p.kind, KernelParamKind::Uniform { .. }) {
            let check_call = fn_call(
                sources,
                "kernel_assert_copy",
                None,
                vec![addr_of(sources, id_expr(sources, &p.name.name, base), base)],
                base,
            );
            stmts.push(if_stmt(
                sources,
                bool_expr(sources, false, base),
                vec![expr_stmt(sources, check_call, base)],
                base,
            ));
        }
    }

    // Shape-match checks across the grid's tensors BEFORE any empty-grid early
    // return.
    for other in &grid_tensors[1..] {
        stmts.push(shape_check(sources, grid_tensors[0], other, &spec.rank, result_i64_ty(), base));
    }

    // Kernel<D> __agk_grid = Kernel<D>.grid(<first grid tensor>.shape());
    let grid_init = method_call(
        sources,
        expr(ExpressionKind::TypeName(kernel_ty()), syn_span(sources, base)),
        "grid",
        vec![method_call(sources, id_expr(sources, grid_tensors[0], base), "shape", vec![], base)],
        base,
    );
    stmts.push(let_stmt(sources, "__agk_grid", kernel_ty(), Some(grid_init), base));

    // i64 __agk_count = __agk_grid.count();
    let count_init =
        method_call(sources, id_expr(sources, "__agk_grid", base), "count", vec![], base);
    stmts.push(let_stmt(
        sources,
        "__agk_count",
        prim_type(PrimitiveType::I64, syn_span(sources, base)),
        Some(count_init),
        base,
    ));

    // One entry of the buffer table that the launch and the aliasing check read.
    let fill_slot = |stmts: &mut Vec<Statement>,
                     table: &str,
                     index: usize,
                     p: &KernelParam,
                     slot| {
        let (is_out, full_ov) = match &p.kind {
            KernelParamKind::Output { full_overwrite, .. } => (true, *full_overwrite),
            KernelParamKind::Accum { .. } => (true, false),
            _ => (false, false),
        };
        let buffer =
            method_call(sources, id_expr(sources, &p.name.name, base), "kernel_buf", vec![], base);
        for (field, value) in [
            ("buf", buffer),
            ("slot", slot),
            ("output", bool_expr(sources, is_out, base)),
            ("full_overwrite", bool_expr(sources, full_ov, base)),
        ] {
            let entry = index_expr(
                sources,
                id_expr(sources, table, base),
                int_expr(sources, index as i128, base),
                base,
            );
            stmts.push(assign_stmt(
                sources,
                field_access(sources, entry, field, base),
                value,
                base,
            ));
        }
    };

    // ---- CPU branch ----
    let mut cpu_stmts: Vec<Statement> = Vec::new();
    let buf_count = buffer_params.len() as i64;
    cpu_stmts.push(let_stmt(
        sources,
        "__agk_cbufs",
        array_type(
            named_type("KernelBuffer", None, syn_span(sources, base)),
            buf_count,
            syn_span(sources, base),
        ),
        None,
        base,
    ));
    for (buf_idx, (_, p)) in buffer_params.iter().enumerate() {
        let slot = cast_expr(sources, int_expr(sources, 0, base), void_ptr_ptr_ty(), base);
        fill_slot(&mut cpu_stmts, "__agk_cbufs", buf_idx, p, slot);
    }
    // Preflight aliasing check before touching any host buffer.
    let alias_call = fn_call(
        sources,
        "kernel_check_aliasing",
        None,
        vec![
            addr_of(
                sources,
                index_expr(
                    sources,
                    id_expr(sources, "__agk_cbufs", base),
                    int_expr(sources, 0, base),
                    base,
                ),
                base,
            ),
            int_expr(sources, buf_count as i128, base),
        ],
        base,
    );
    cpu_stmts.push(let_stmt(sources, "__agk_alias", result_i64_ty(), Some(alias_call), base));
    let alias_failed =
        method_call(sources, id_expr(sources, "__agk_alias", base), "is_err", vec![], base);
    let alias_return = return_stmt(sources, id_expr(sources, "__agk_alias", base), base);
    cpu_stmts.push(if_stmt(sources, alias_failed, vec![alias_return], base));

    let done = || {
        let ty = expr(ExpressionKind::TypeName(result_i64_ty()), syn_span(sources, base));
        return_stmt(
            sources,
            method_call(sources, ty, "Ok", vec![id_expr(sources, "__agk_count", base)], base),
            base,
        )
    };
    // Empty grid succeeds after shape + aliasing validation.
    let count = id_expr(sources, "__agk_count", base);
    let empty = binary(sources, count, BinaryOperator::Equal, int_expr(sources, 0, base), base);
    cpu_stmts.push(if_stmt(sources, empty, vec![done()], base));

    // Prepare CPU views in two passes so every fallible sync (inputs and
    // non-full-overwrite outputs) succeeds BEFORE any full-overwrite output
    // transitions to HostDirty and drops its DeviceDirty authority.
    cpu_stmts.push(let_stmt(sources, "__agk_args", args_ty(), None, base));
    cpu_stmts.push(assign_stmt(
        sources,
        field_access(sources, id_expr(sources, "__agk_args", base), "__agk_grid", base),
        id_expr(sources, "__agk_grid", base),
        base,
    ));
    let emit_cpu_param_prep = |idx: usize, p: &KernelParam, cpu_stmts: &mut Vec<Statement>| {
        let fname = param_field_name(idx, &p.kind);
        let (view, view_args) = match &p.kind {
            KernelParamKind::Input { .. } => ("cpu_input", vec![]),
            KernelParamKind::Output { full_overwrite, .. } => {
                ("cpu_output", vec![bool_expr(sources, *full_overwrite, base)])
            }
            KernelParamKind::Accum { .. } => ("cpu_accum", vec![]),
            KernelParamKind::Uniform { .. } => {
                cpu_stmts.push(assign_stmt(
                    sources,
                    field_access(sources, id_expr(sources, "__agk_args", base), &fname, base),
                    id_expr(sources, &p.name.name, base),
                    base,
                ));
                return;
            }
        };
        let r_name = format!("__agk_r_{idx}");
        let error_ty = named_type("KernelError", None, syn_span(sources, base));
        let r_ty = named_type(
            "Result",
            Some(vec![p.orig_type.clone(), error_ty]),
            syn_span(sources, base),
        );
        let view =
            method_call(sources, id_expr(sources, &p.name.name, base), view, view_args, base);
        cpu_stmts.push(let_stmt(sources, &r_name, r_ty, Some(view), base));
        let result =
            |method| method_call(sources, id_expr(sources, &r_name, base), method, vec![], base);
        let is_err = result("is_err");
        let failed_ty = expr(ExpressionKind::TypeName(result_i64_ty()), syn_span(sources, base));
        let failed = method_call(sources, failed_ty, "Err", vec![result("unwrap_err")], base);
        cpu_stmts.push(if_stmt(sources, is_err, vec![return_stmt(sources, failed, base)], base));
        cpu_stmts.push(assign_stmt(
            sources,
            field_access(sources, id_expr(sources, "__agk_args", base), &fname, base),
            result("unwrap"),
            base,
        ));
    };
    // Pass 1: inputs, partial outputs, accumulators, and uniforms.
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
    // Accumulators go through a view of the worker's own, merged afterwards.
    let mut worker_views: Vec<Statement> = Vec::new();
    let mut merges: Vec<Statement> = Vec::new();
    let mut loop_body_args = Vec::with_capacity(spec.params.len() + 1);
    loop_body_args.push(id_expr(sources, "__agk_k", base));
    for (idx, p) in spec.params.iter().enumerate() {
        let fname = param_field_name(idx, &p.kind);
        let view = || field_access(sources, id_expr(sources, "__agk_a", base), &fname, base);
        let KernelParamKind::Accum { op, .. } = &p.kind else {
            loop_body_args.push(view());
            continue;
        };
        let local = format!("__agk_view_{idx}");
        let op = || int_expr(sources, *op as i128, base);
        let bound = |name: &str| id_expr(sources, name, base);
        let invocations = binary(
            sources,
            bound("__agk_end"),
            BinaryOperator::Subtract,
            bound("__agk_start"),
            base,
        );
        let grid = field_access(sources, bound("__agk_a"), "__agk_grid", base);
        let count = method_call(sources, grid, "count", vec![], base);
        let own = method_call(sources, view(), "worker_view", vec![invocations, count, op()], base);
        worker_views.push(let_stmt(sources, &local, p.orig_type.clone(), Some(own), base));
        let merge = method_call(
            sources,
            view(),
            "merge_worker",
            vec![id_expr(sources, &local, base), op()],
            base,
        );
        merges.push(expr_stmt(sources, merge, base));
        loop_body_args.push(id_expr(sources, &local, base));
    }
    let index = || id_expr(sources, "__agk_i", base);
    let i64_ty = || prim_type(PrimitiveType::I64, syn_span(sources, base));
    let init = let_binding(
        sources,
        "__agk_i",
        i64_ty(),
        Some(id_expr(sources, "__agk_start", base)),
        base,
    );
    let condition =
        binary(sources, index(), BinaryOperator::Less, id_expr(sources, "__agk_end", base), base);
    let increment =
        binary(sources, index(), BinaryOperator::AddAssign, int_expr(sources, 1, base), base);
    let call = fn_call(sources, &body_name, g_args.clone(), loop_body_args, base);
    let advance = method_call(sources, id_expr(sources, "__agk_k", base), "advance", vec![], base);
    let loop_kind = ExpressionKind::For {
        init: Box::new(init),
        condition: Box::new(condition),
        increment: Box::new(increment),
        body: block(
            sources,
            vec![expr_stmt(sources, call, base), expr_stmt(sources, advance, base)],
            base,
        ),
    };
    let loop_stmt = expr_stmt(sources, expr(loop_kind, syn_span(sources, base)), base);
    let lambda_param = |name: &str, ty: Type| LambdaParameter {
        name: ident(name, syn_span(sources, base)),
        type_annotation: Some(ty),
        mode: LambdaParameterMode::Value,
        span: syn_span(sources, base),
    };
    let worker_lambda = expr(
        ExpressionKind::Lambda {
            parameters: vec![
                lambda_param("__agk_raw", void_ptr_ty()),
                lambda_param("__agk_start", i64_ty()),
                lambda_param("__agk_end", i64_ty()),
            ],
            body: Block {
                statements: [
                    vec![
                        let_stmt(
                            sources,
                            "__agk_a",
                            ptr_type(args_ty(), syn_span(sources, base)),
                            Some(cast_expr(
                                sources,
                                id_expr(sources, "__agk_raw", base),
                                ptr_type(args_ty(), syn_span(sources, base)),
                                base,
                            )),
                            base,
                        ),
                        let_stmt(
                            sources,
                            "__agk_k",
                            kernel_ty(),
                            Some(method_call(
                                sources,
                                field_access(
                                    sources,
                                    id_expr(sources, "__agk_a", base),
                                    "__agk_grid",
                                    base,
                                ),
                                "at",
                                vec![id_expr(sources, "__agk_start", base)],
                                base,
                            )),
                            base,
                        ),
                    ],
                    worker_views,
                    vec![loop_stmt],
                    merges,
                ]
                .concat(),
                span: syn_span(sources, base),
            },
        },
        source_span(base),
    );
    let thread_count =
        method_call(sources, id_expr(sources, DEVICE_NAME, base), "cpu_thread_count", vec![], base);
    let parallel = fn_call(
        sources,
        "kernel_cpu_parallel",
        None,
        vec![
            id_expr(sources, "__agk_count", base),
            thread_count,
            cast_expr(
                sources,
                addr_of(sources, id_expr(sources, "__agk_args", base), base),
                void_ptr_ty(),
                base,
            ),
            worker_lambda,
        ],
        base,
    );
    cpu_stmts.push(expr_stmt(sources, parallel, base));
    cpu_stmts.push(done());

    // ---- GPU branch ----
    let mut gpu_stmts: Vec<Statement> = Vec::new();
    gpu_stmts.push(let_stmt(sources, "__agk_args", args_ty(), None, base));
    gpu_stmts.push(assign_stmt(
        sources,
        field_access(sources, id_expr(sources, "__agk_args", base), "__agk_grid", base),
        id_expr(sources, "__agk_grid", base),
        base,
    ));
    for (idx, p) in spec.params.iter().enumerate() {
        let fname = param_field_name(idx, &p.kind);
        let rhs = match &p.kind {
            KernelParamKind::Input { .. } => method_call(
                sources,
                id_expr(sources, &p.name.name, base),
                "device_input",
                vec![],
                base,
            ),
            KernelParamKind::Output { .. } => method_call(
                sources,
                id_expr(sources, &p.name.name, base),
                "device_output",
                vec![],
                base,
            ),
            KernelParamKind::Accum { .. } => method_call(
                sources,
                id_expr(sources, &p.name.name, base),
                "device_accum",
                vec![],
                base,
            ),
            KernelParamKind::Uniform { .. } => id_expr(sources, &p.name.name, base),
        };
        gpu_stmts.push(assign_stmt(
            sources,
            field_access(sources, id_expr(sources, "__agk_args", base), &fname, base),
            rhs,
            base,
        ));
    }

    gpu_stmts.push(let_stmt(
        sources,
        "__agk_bufs",
        array_type(
            named_type("KernelBuffer", None, syn_span(sources, base)),
            buf_count,
            syn_span(sources, base),
        ),
        None,
        base,
    ));
    for (buf_idx, (param_idx, p)) in buffer_params.iter().enumerate() {
        let fname = param_field_name(*param_idx, &p.kind);
        let data = field_access(
            sources,
            field_access(sources, id_expr(sources, "__agk_args", base), &fname, base),
            "data",
            base,
        );
        let slot = cast_expr(sources, addr_of(sources, data, base), void_ptr_ptr_ty(), base);
        fill_slot(&mut gpu_stmts, "__agk_bufs", buf_idx, p, slot);
    }

    gpu_stmts.push(let_stmt(
        sources,
        "__agk_job",
        named_type("KernelLaunch", None, syn_span(sources, base)),
        None,
        base,
    ));
    let builtin = |name: &str, args: Vec<MacroArg>| {
        let name = ident(name, syn_span(sources, base));
        expr(ExpressionKind::MacroCall { name, args }, syn_span(sources, base))
    };
    let call_args = vec![id_expr(sources, "__agk_args", base), int_expr(sources, 0, base)];
    let entry_call = fn_call(sources, &entry_name, g_args.clone(), call_args, base);
    let args_type = expr(ExpressionKind::TypeName(args_ty()), syn_span(sources, base));
    let job_fields = [
        ("module", builtin("kernel_module", vec![])),
        ("entry", builtin("kernel_entry", vec![MacroArg::Expression(entry_call)])),
        (
            "args",
            cast_expr(
                sources,
                addr_of(sources, id_expr(sources, "__agk_args", base), base),
                void_ptr_ty(),
                base,
            ),
        ),
        ("args_bytes", builtin("size", vec![MacroArg::Expression(args_type)])),
        ("count", id_expr(sources, "__agk_count", base)),
        (
            "buffers",
            addr_of(
                sources,
                index_expr(
                    sources,
                    id_expr(sources, "__agk_bufs", base),
                    int_expr(sources, 0, base),
                    base,
                ),
                base,
            ),
        ),
        ("buffer_count", int_expr(sources, buf_count as i128, base)),
    ];
    for (field, value) in job_fields {
        let target = field_access(sources, id_expr(sources, "__agk_job", base), field, base);
        gpu_stmts.push(assign_stmt(sources, target, value, base));
    }
    gpu_stmts.push(return_stmt(
        sources,
        method_call(
            sources,
            id_expr(sources, DEVICE_NAME, base),
            "run_static",
            vec![addr_of(sources, id_expr(sources, "__agk_job", base), base)],
            base,
        ),
        base,
    ));

    let branch = ExpressionKind::If {
        condition: Box::new(method_call(
            sources,
            id_expr(sources, DEVICE_NAME, base),
            "is_cpu",
            vec![],
            base,
        )),
        then_branch: block(sources, cpu_stmts, base),
        else_branch: Some(block(sources, gpu_stmts, base)),
    };
    stmts.push(expr_stmt(sources, expr(branch, syn_span(sources, base)), base));

    let dispatcher_item = spec.function(
        dispatcher,
        disp_params,
        result_i64_ty(),
        block(sources, stmts, base),
        dispatcher_span,
        spec.attributes.clone(),
    );

    vec![body_item, args_item, entry_item, dispatcher_item]
}
