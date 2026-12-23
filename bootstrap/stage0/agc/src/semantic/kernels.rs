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
use crate::semantic::const_generics::flow::assignment;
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

    IndexSugar {
        grid_param: &grid_param.name,
        inputs: &input_names,
        outputs: &output_set,
        locals: Vec::new(),
        owned_writes: false,
    }
    .block(&mut func.body)?;

    // Validate invocation-owned writes and raw-access restrictions, and collect
    // which outputs are read or escaped anywhere in the body.
    let mut body_check = BodyCheck {
        grid_param: &grid_param.name,
        inputs: &input_names,
        outputs: &output_set,
        output_reads_or_escapes: HashSet::default(),
    };
    body_check.check_block(&func.body)?;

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
    IndexSugar {
        grid_param: &grid_param.name,
        inputs: &input_names,
        outputs: &output_set,
        locals: Vec::new(),
        owned_writes: true,
    }
    .block(&mut func.body)?;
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

    fn reject_input_write(&self, place: &Expression) -> Result<(), TypeError> {
        match self.input_element(place) {
            Some(id) => Err(err(
                place.span,
                format!(
                    "#[kernel] cannot write to read-only Input parameter '{}'",
                    id.name
                ),
            )),
            None => Ok(()),
        }
    }

    fn bind_pattern(&mut self, pattern: &Pattern) {
        match &pattern.kind {
            PatternKind::Identifier(id) | PatternKind::Move(id) => {
                self.locals.push(id.name.clone());
            }
            PatternKind::Tuple(items) => {
                for p in items {
                    self.bind_pattern(p);
                }
            }
            PatternKind::Struct { fields, .. } => {
                for f in fields {
                    match &f.pattern {
                        Some(p) => self.bind_pattern(p),
                        None => self.locals.push(f.name.name.clone()),
                    }
                }
            }
            PatternKind::Enum { data, .. } => {
                if let Some(p) = data {
                    self.bind_pattern(p);
                }
            }
            PatternKind::Literal(_) | PatternKind::Wildcard | PatternKind::Range { .. } => {}
        }
    }

    fn block(&mut self, block: &mut Block) -> Result<(), TypeError> {
        let scope = self.locals.len();
        for stmt in &mut block.statements {
            self.stmt(stmt)?;
        }
        self.locals.truncate(scope);
        Ok(())
    }

    fn stmt(&mut self, stmt: &mut Statement) -> Result<(), TypeError> {
        match &mut stmt.kind {
            StatementKind::Block(b) => self.block(b),
            StatementKind::Expression(e) => self.expr(e),
            StatementKind::Let(l) => self.let_binding(l),
            StatementKind::Return(e) | StatementKind::Break(e) => self.exprs(e),
            StatementKind::Continue => Ok(()),
            StatementKind::Defer(inner) => self.stmt(inner),
        }
    }

    fn let_binding(&mut self, l: &mut LetStatement) -> Result<(), TypeError> {
        self.exprs(&mut l.initializer)?;
        self.bind_pattern(&l.pattern);
        Ok(())
    }

    fn exprs<'e>(
        &mut self,
        exprs: impl IntoIterator<Item = &'e mut Expression>,
    ) -> Result<(), TypeError> {
        exprs.into_iter().try_for_each(|e| self.expr(e))
    }

    /// Walks an expression used as a place (written, borrowed, sliced, or a
    /// method receiver, which borrows implicitly). An index on a view stays an
    /// `Index` so `BodyCheck` rejects it: `get` would turn the place into a
    /// temporary copy and lose writes to it.
    fn place(&mut self, place: &mut Expression) -> Result<(), TypeError> {
        match place.kind.as_mut() {
            ExpressionKind::FieldAccess { object, .. } => self.place(object),
            ExpressionKind::Index { object, index } => {
                self.place(object)?;
                self.expr(index)
            }
            _ => self.expr(place),
        }
    }

    fn assignment(&mut self, expr: &mut Expression) -> Result<(), TypeError> {
        let span = expr.span;
        let ExpressionKind::Binary {
            left,
            operator,
            right,
        } = expr.kind.as_mut()
        else {
            return Ok(());
        };
        self.reject_input_write(left)?;
        let Some(applied) = assignment(operator) else {
            return Ok(());
        };
        let left_span = left.span;
        let (view, index) = match left.kind.as_mut() {
            ExpressionKind::Index { object, index } if self.view_name(object).is_some() => {
                (object, index)
            }
            _ => {
                self.place(left)?;
                return self.expr(right);
            }
        };
        self.expr(index)?;
        self.expr(right)?;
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
        Ok(())
    }

    fn expr(&mut self, expr: &mut Expression) -> Result<(), TypeError> {
        let span = expr.span;
        match expr.kind.as_mut() {
            ExpressionKind::Binary { operator, .. } if assignment(operator).is_some() => {
                self.assignment(expr)
            }
            ExpressionKind::Binary { left, right, .. } => {
                self.expr(left)?;
                self.expr(right)
            }
            ExpressionKind::Index { object, index } => {
                self.expr(index)?;
                if self.view_name(object).is_none() {
                    return self.expr(object);
                }
                let (view, mut index) = (take_expr(object), take_expr(index));
                if self.is_input_at_invocation(&view, &index) {
                    index = field_access(index, "position", span);
                }
                *expr = accessor_call(view, "get", vec![index], span);
                Ok(())
            }
            ExpressionKind::Unary {
                operator: UnaryOperator::Increment | UnaryOperator::Decrement,
                operand,
            }
            | ExpressionKind::Postfix { operand, .. } => {
                self.reject_input_write(operand)?;
                self.place(operand)
            }
            ExpressionKind::Reference { expression, .. } => self.place(expression),
            ExpressionKind::Slice {
                object,
                start,
                end,
                step,
            } => {
                self.place(object)?;
                self.exprs([start, end, step].into_iter().flatten().map(Box::as_mut))
            }
            ExpressionKind::Unary {
                operand: expression,
                ..
            }
            | ExpressionKind::Cast { expression, .. }
            | ExpressionKind::FieldAccess {
                object: expression, ..
            }
            | ExpressionKind::Move(expression)
            | ExpressionKind::Comptime(expression)
            | ExpressionKind::Launch(expression)
            | ExpressionKind::Wait(expression) => self.expr(expression),
            ExpressionKind::Call {
                function,
                arguments,
            } => {
                self.expr(function)?;
                self.exprs(arguments)
            }
            ExpressionKind::MethodCall {
                receiver,
                method,
                arguments,
            } => {
                self.place(receiver)?;
                self.exprs(arguments.iter_mut())?;
                if self.owned_writes
                    && matches!(method.name.as_str(), "set" | "get")
                    && let ExpressionKind::Identifier(view) = receiver.kind.as_mut()
                    && self.outputs.contains(&view.name)
                    && let Some(ExpressionKind::Identifier(k)) =
                        arguments.first_mut().map(|a| a.kind.as_mut())
                {
                    view.name = owned_name(&view.name);
                    k.name = owned_name(&k.name);
                }
                Ok(())
            }
            ExpressionKind::If {
                condition,
                then_branch,
                else_branch,
            } => {
                self.expr(condition)?;
                self.block(then_branch)?;
                match else_branch {
                    Some(b) => self.block(b),
                    None => Ok(()),
                }
            }
            ExpressionKind::Ternary {
                condition,
                then_expr,
                else_expr,
            } => {
                self.expr(condition)?;
                self.expr(then_expr)?;
                self.expr(else_expr)
            }
            ExpressionKind::UnwrapOr { value, fallback } => {
                self.expr(value)?;
                self.expr(fallback)
            }
            ExpressionKind::While { condition, body } => {
                self.expr(condition)?;
                self.block(body)
            }
            ExpressionKind::For {
                init,
                condition,
                increment,
                body,
            } => {
                let scope = self.locals.len();
                self.let_binding(init)?;
                self.expr(condition)?;
                self.expr(increment)?;
                self.block(body)?;
                self.locals.truncate(scope);
                Ok(())
            }
            ExpressionKind::ForIn {
                binding,
                iterable,
                body,
                ..
            } => {
                self.expr(iterable)?;
                self.locals.push(binding.name.clone());
                self.block(body)?;
                self.locals.pop();
                Ok(())
            }
            ExpressionKind::Match { expression, arms } => {
                self.expr(expression)?;
                for arm in arms {
                    let scope = self.locals.len();
                    self.bind_pattern(&arm.pattern);
                    self.exprs(&mut arm.guard)?;
                    self.expr(&mut arm.body)?;
                    self.locals.truncate(scope);
                }
                Ok(())
            }
            ExpressionKind::Block(b) => self.block(b),
            ExpressionKind::Array(items)
            | ExpressionKind::Tuple(items)
            | ExpressionKind::EnumVariant { fields: items, .. }
            | ExpressionKind::Asm { inputs: items, .. } => self.exprs(items),
            ExpressionKind::StructLiteral { fields, .. } => {
                self.exprs(fields.iter_mut().map(|f| &mut f.value))
            }
            ExpressionKind::Initializer { items } => {
                for item in items {
                    match item {
                        InitializerItem::Positional(value)
                        | InitializerItem::Field { value, .. } => self.expr(value)?,
                        InitializerItem::Index { index, value } => {
                            self.expr(index)?;
                            self.expr(value)?;
                        }
                    }
                }
                Ok(())
            }
            ExpressionKind::MacroCall { args, .. } => {
                for arg in args {
                    match arg {
                        MacroArg::Expression(e) => self.expr(e)?,
                        MacroArg::Statement(s) => self.stmt(s)?,
                        MacroArg::Type(_)
                        | MacroArg::Pattern(_)
                        | MacroArg::Item(_)
                        | MacroArg::Literal(_)
                        | MacroArg::Identifier(_) => {}
                    }
                }
                Ok(())
            }
            // `BodyCheck` rejects every lambda, so its body stays as written.
            ExpressionKind::Lambda { .. }
            | ExpressionKind::Literal(_)
            | ExpressionKind::Identifier(_)
            | ExpressionKind::TypeName(_) => Ok(()),
        }
    }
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
}

impl<'a> BodyCheck<'a> {
    fn check_block(&mut self, block: &Block) -> Result<(), TypeError> {
        for stmt in &block.statements {
            self.check_stmt(stmt)?;
        }
        Ok(())
    }

    fn is_protected_name(&self, name: &str) -> bool {
        name == self.grid_param || self.inputs.contains(name) || self.outputs.contains(name)
    }

    fn check_pattern_shadow(&self, pattern: &Pattern) -> Result<(), TypeError> {
        match &pattern.kind {
            PatternKind::Identifier(id) | PatternKind::Move(id) => {
                if self.is_protected_name(&id.name) {
                    return Err(err(
                        id.span,
                        format!(
                            "#[kernel] local binding '{}' cannot shadow kernel invocation or view parameter",
                            id.name
                        ),
                    ));
                }
                Ok(())
            }
            PatternKind::Tuple(items) => {
                for p in items {
                    self.check_pattern_shadow(p)?;
                }
                Ok(())
            }
            PatternKind::Struct { fields, .. } => {
                for f in fields {
                    if let Some(p) = &f.pattern {
                        self.check_pattern_shadow(p)?;
                    } else if self.is_protected_name(&f.name.name) {
                        return Err(err(
                            f.name.span,
                            format!(
                                "#[kernel] local binding '{}' cannot shadow kernel invocation or view parameter",
                                f.name.name
                            ),
                        ));
                    }
                }
                Ok(())
            }
            PatternKind::Enum { data, .. } => {
                if let Some(p) = data {
                    self.check_pattern_shadow(p)?;
                }
                Ok(())
            }
            PatternKind::Literal(_) | PatternKind::Wildcard | PatternKind::Range { .. } => Ok(()),
        }
    }

    fn check_stmt(&mut self, stmt: &Statement) -> Result<(), TypeError> {
        match &stmt.kind {
            StatementKind::Block(b) => self.check_block(b),
            StatementKind::Expression(e) => self.check_expr(e),
            StatementKind::Let(l) => {
                self.check_pattern_shadow(&l.pattern)?;
                if let Some(init) = &l.initializer {
                    self.check_expr(init)?;
                }
                Ok(())
            }
            StatementKind::Return(Some(e)) | StatementKind::Break(Some(e)) => self.check_expr(e),
            StatementKind::Return(None)
            | StatementKind::Break(None)
            | StatementKind::Continue => Ok(()),
            StatementKind::Defer(inner) => self.check_stmt(inner),
        }
    }

    fn check_expr(&mut self, expr: &Expression) -> Result<(), TypeError> {
        match expr.kind.as_ref() {
            ExpressionKind::Identifier(id) if self.outputs.contains(&id.name) => Err(err(
                id.span,
                format!(
                    "#[kernel] Output '{0}' can only be used with [{1}], .set({1}, value), .get({1}), .len(), .dim(axis), .ndim(), or .shape",
                    id.name, self.grid_param
                ),
            )),
            ExpressionKind::Identifier(id) if self.inputs.contains(&id.name) => Err(err(
                id.span,
                format!(
                    "#[kernel] Input '{}' can only be used with [pos], .get(pos), .contains(pos), .len(), .dim(axis), .ndim(), or .shape",
                    id.name
                ),
            )),
            ExpressionKind::FieldAccess { object, field } => {
                if let ExpressionKind::Identifier(id) = object.kind.as_ref() {
                    if self.outputs.contains(&id.name) {
                        if field.name == "shape" {
                            return Ok(());
                        }
                        return Err(err(
                            field.span,
                            format!(
                                "#[kernel] cannot access '.{}' on Output '{}'",
                                field.name, id.name
                            ),
                        ));
                    }
                    if self.inputs.contains(&id.name) {
                        if field.name == "shape" {
                            return Ok(());
                        }
                        if field.name == "data" {
                            return Err(err(
                                field.span,
                                format!("#[kernel] cannot access raw '.data' on Input '{}'", id.name),
                            ));
                        }
                        return Err(err(
                            field.span,
                            format!(
                                "#[kernel] cannot access '.{}' on Input '{}'",
                                field.name, id.name
                            ),
                        ));
                    }
                }
                self.check_expr(object)
            }
            ExpressionKind::MethodCall {
                receiver,
                method,
                arguments,
            } => {
                if let ExpressionKind::Identifier(id) = receiver.kind.as_ref()
                    && id.name == self.grid_param
                {
                    match method.name.as_str() {
                        "index" | "count" | "axis" | "row" | "col" | "depth" | "axis_f32"
                        | "axis_f64" | "row_f32" | "col_f32" | "depth_f32" | "row_f64"
                        | "col_f64" | "depth_f64" | "norm_f32" | "norm_f64" | "u" | "v"
                        | "u_f64" | "v_f64" => {
                            for a in arguments {
                                self.check_expr(a)?;
                            }
                            return Ok(());
                        }
                        other => {
                            return Err(err(
                                method.span,
                                format!(
                                    "#[kernel] unsupported method '.{other}' on invocation parameter '{}'",
                                    id.name
                                ),
                            ));
                        }
                    }
                }
                if let ExpressionKind::Identifier(id) = receiver.kind.as_ref()
                    && self.inputs.contains(&id.name)
                {
                    match method.name.as_str() {
                        "get" | "at" | "contains" | "len" | "dim" | "ndim" => {
                            for a in arguments {
                                self.check_expr(a)?;
                            }
                            return Ok(());
                        }
                        other => {
                            return Err(err(
                                method.span,
                                format!(
                                    "#[kernel] unsupported method '.{other}' on Input '{}'",
                                    id.name
                                ),
                            ));
                        }
                    }
                }
                if let ExpressionKind::Identifier(id) = receiver.kind.as_ref()
                    && self.outputs.contains(&id.name)
                {
                    match method.name.as_str() {
                        "set" => {
                            if arguments.len() != 2 {
                                return Err(err(
                                    method.span,
                                    "Output.set expects (k, value)",
                                ));
                            }
                            let is_own_k = matches!(
                                arguments[0].kind.as_ref(),
                                ExpressionKind::Identifier(arg) if arg.name == self.grid_param
                            );
                            if !is_own_k {
                                return Err(err(
                                    arguments[0].span,
                                    format!(
                                        "#[kernel] Output.set must write through invocation parameter '{}'",
                                        self.grid_param
                                    ),
                                ));
                            }
                            return self.check_expr(&arguments[1]);
                        }
                        "get" => {
                            if arguments.len() != 1 {
                                return Err(err(method.span, "Output.get expects (k)"));
                            }
                            let is_own_k = matches!(
                                arguments[0].kind.as_ref(),
                                ExpressionKind::Identifier(arg) if arg.name == self.grid_param
                            );
                            if !is_own_k {
                                return Err(err(
                                    arguments[0].span,
                                    format!(
                                        "#[kernel] Output.get must read through invocation parameter '{}'",
                                        self.grid_param
                                    ),
                                ));
                            }
                            self.output_reads_or_escapes.insert(id.name.clone());
                            return Ok(());
                        }
                        "len" | "dim" | "ndim" => {
                            for a in arguments {
                                self.check_expr(a)?;
                            }
                            return Ok(());
                        }
                        other => {
                            return Err(err(
                                method.span,
                                format!(
                                    "#[kernel] unsupported method '.{other}' on Output '{}'",
                                    id.name
                                ),
                            ));
                        }
                    }
                }
                // Reject method calls on projections of protected roots (such
                // as `k.position.as_slice()` or `o.shape.as_slice()`), which
                // can construct a borrowed slice backed by the original storage.
                if !matches!(receiver.kind.as_ref(), ExpressionKind::Identifier(_))
                    && let Some(root) = root_identifier_name(receiver)
                    && self.is_protected_name(root)
                {
                    return Err(err(
                        method.span,
                        format!(
                            "#[kernel] cannot call method '.{}' on projection of parameter '{root}'",
                            method.name
                        ),
                    ));
                }
                self.check_expr(receiver)?;
                for a in arguments {
                    self.check_expr(a)?;
                }
                Ok(())
            }
            ExpressionKind::Binary {
                left,
                operator,
                right,
            } => {
                if assignment(operator).is_some()
                    && let Some(root) = root_identifier_name(left)
                    && self.is_protected_name(root)
                {
                    return Err(err(
                        left.span,
                        format!("#[kernel] parameter '{root}' cannot be modified"),
                    ));
                }
                self.check_expr(left)?;
                self.check_expr(right)
            }
            ExpressionKind::Reference { expression, .. } => {
                if let Some(root) = root_identifier_name(expression)
                    && self.is_protected_name(root)
                {
                    return Err(err(
                        expression.span,
                        format!("#[kernel] cannot take address of or borrow parameter '{root}'"),
                    ));
                }
                self.check_expr(expression)
            }
            ExpressionKind::Unary {
                operator: UnaryOperator::Increment | UnaryOperator::Decrement,
                operand,
            }
            | ExpressionKind::Postfix { operand, .. } => {
                if let Some(root) = root_identifier_name(operand)
                    && self.is_protected_name(root)
                {
                    return Err(err(
                        operand.span,
                        format!("#[kernel] parameter '{root}' cannot be modified"),
                    ));
                }
                self.check_expr(operand)
            }
            ExpressionKind::Unary {
                operand: expression,
                ..
            }
            | ExpressionKind::Cast { expression, .. }
            | ExpressionKind::Move(expression)
            | ExpressionKind::Comptime(expression)
            | ExpressionKind::Launch(expression)
            | ExpressionKind::Wait(expression) => self.check_expr(expression),
            ExpressionKind::Call {
                function,
                arguments,
            } => {
                self.check_expr(function)?;
                for a in arguments {
                    self.check_expr(a)?;
                }
                Ok(())
            }
            ExpressionKind::Index { object, index } => {
                self.check_expr(object)?;
                self.check_expr(index)
            }
            ExpressionKind::Slice {
                object,
                start,
                end,
                step,
            } => {
                if let Some(root) = root_identifier_name(object)
                    && self.is_protected_name(root)
                {
                    return Err(err(
                        object.span,
                        format!("#[kernel] cannot slice protected parameter '{root}'"),
                    ));
                }
                self.check_expr(object)?;
                if let Some(e) = start {
                    self.check_expr(e)?;
                }
                if let Some(e) = end {
                    self.check_expr(e)?;
                }
                if let Some(e) = step {
                    self.check_expr(e)?;
                }
                Ok(())
            }
            ExpressionKind::If {
                condition,
                then_branch,
                else_branch,
            } => {
                self.check_expr(condition)?;
                self.check_block(then_branch)?;
                if let Some(e) = else_branch {
                    self.check_block(e)?;
                }
                Ok(())
            }
            ExpressionKind::Ternary {
                condition,
                then_expr,
                else_expr,
            } => {
                self.check_expr(condition)?;
                self.check_expr(then_expr)?;
                self.check_expr(else_expr)
            }
            ExpressionKind::UnwrapOr { value, fallback } => {
                self.check_expr(value)?;
                self.check_expr(fallback)
            }
            ExpressionKind::While { condition, body } => {
                self.check_expr(condition)?;
                self.check_block(body)
            }
            ExpressionKind::For {
                init,
                condition,
                increment,
                body,
            } => {
                self.check_pattern_shadow(&init.pattern)?;
                if let Some(e) = &init.initializer {
                    self.check_expr(e)?;
                }
                self.check_expr(condition)?;
                self.check_expr(increment)?;
                self.check_block(body)
            }
            ExpressionKind::ForIn {
                binding,
                iterable,
                body,
                ..
            } => {
                if self.is_protected_name(&binding.name) {
                    return Err(err(
                        binding.span,
                        format!(
                            "#[kernel] local binding '{}' cannot shadow kernel invocation or view parameter",
                            binding.name
                        ),
                    ));
                }
                self.check_expr(iterable)?;
                self.check_block(body)
            }
            ExpressionKind::Match { expression, arms } => {
                self.check_expr(expression)?;
                for arm in arms {
                    self.check_pattern_shadow(&arm.pattern)?;
                    if let Some(g) = &arm.guard {
                        self.check_expr(g)?;
                    }
                    self.check_expr(&arm.body)?;
                }
                Ok(())
            }
            ExpressionKind::Block(b) => self.check_block(b),
            ExpressionKind::Array(items) | ExpressionKind::Tuple(items) => {
                for item in items {
                    self.check_expr(item)?;
                }
                Ok(())
            }
            ExpressionKind::StructLiteral { fields, .. } => {
                for f in fields {
                    self.check_expr(&f.value)?;
                }
                Ok(())
            }
            ExpressionKind::Initializer { items } => {
                for item in items {
                    match item {
                        InitializerItem::Positional(e)
                        | InitializerItem::Field { value: e, .. } => self.check_expr(e)?,
                        InitializerItem::Index { index, value } => {
                            self.check_expr(index)?;
                            self.check_expr(value)?;
                        }
                    }
                }
                Ok(())
            }
            ExpressionKind::EnumVariant { fields, .. } => {
                for f in fields {
                    self.check_expr(f)?;
                }
                Ok(())
            }
            ExpressionKind::MacroCall { args, .. } => {
                for arg in args {
                    match arg {
                        MacroArg::Expression(e) => self.check_expr(e)?,
                        MacroArg::Statement(s) => self.check_stmt(s)?,
                        _ => {}
                    }
                }
                Ok(())
            }
            ExpressionKind::Lambda { .. } => Err(err(
                expr.span,
                "#[kernel] bodies cannot contain lambdas",
            )),
            ExpressionKind::Asm { inputs, .. } => {
                for e in inputs {
                    self.check_expr(e)?;
                }
                Ok(())
            }
            ExpressionKind::Literal(_)
            | ExpressionKind::Identifier(_)
            | ExpressionKind::TypeName(_) => Ok(()),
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
            && !expr_may_return(&arguments[1])
        {
            written.insert(id.name.clone());
        }
        if stmt_may_return(stmt) {
            break;
        }
    }
    written
}

fn stmt_may_return(stmt: &Statement) -> bool {
    match &stmt.kind {
        StatementKind::Return(_) => true,
        StatementKind::Block(b) => b.statements.iter().any(stmt_may_return),
        StatementKind::Expression(e) => expr_may_return(e),
        StatementKind::Let(l) => l.initializer.as_ref().is_some_and(expr_may_return),
        StatementKind::Break(e) => e.as_ref().is_some_and(expr_may_return),
        StatementKind::Continue => false,
        StatementKind::Defer(inner) => stmt_may_return(inner),
    }
}

fn expr_may_return(expr: &Expression) -> bool {
    match expr.kind.as_ref() {
        ExpressionKind::If {
            condition,
            then_branch,
            else_branch,
        } => {
            expr_may_return(condition)
                || then_branch.statements.iter().any(stmt_may_return)
                || else_branch
                    .as_ref()
                    .is_some_and(|b| b.statements.iter().any(stmt_may_return))
        }
        ExpressionKind::While { condition, body } => {
            expr_may_return(condition) || body.statements.iter().any(stmt_may_return)
        }
        ExpressionKind::For {
            init,
            condition,
            increment,
            body,
        } => {
            init.initializer.as_ref().is_some_and(expr_may_return)
                || expr_may_return(condition)
                || expr_may_return(increment)
                || body.statements.iter().any(stmt_may_return)
        }
        ExpressionKind::ForIn { iterable, body, .. } => {
            expr_may_return(iterable) || body.statements.iter().any(stmt_may_return)
        }
        ExpressionKind::Match { expression, arms } => {
            expr_may_return(expression)
                || arms.iter().any(|arm| {
                    arm.guard.as_ref().is_some_and(expr_may_return) || expr_may_return(&arm.body)
                })
        }
        ExpressionKind::Block(b) => b.statements.iter().any(stmt_may_return),
        ExpressionKind::Ternary {
            condition,
            then_expr,
            else_expr,
        } => expr_may_return(condition) || expr_may_return(then_expr) || expr_may_return(else_expr),
        ExpressionKind::Binary { left, right, .. } => {
            expr_may_return(left) || expr_may_return(right)
        }
        ExpressionKind::Unary { operand, .. } | ExpressionKind::Postfix { operand, .. } => {
            expr_may_return(operand)
        }
        ExpressionKind::Call {
            function,
            arguments,
        } => expr_may_return(function) || arguments.iter().any(expr_may_return),
        ExpressionKind::MethodCall {
            receiver,
            arguments,
            ..
        } => expr_may_return(receiver) || arguments.iter().any(expr_may_return),
        ExpressionKind::FieldAccess { object, .. } => expr_may_return(object),
        ExpressionKind::Index { object, index } => {
            expr_may_return(object) || expr_may_return(index)
        }
        ExpressionKind::Slice {
            object,
            start,
            end,
            step,
        } => {
            expr_may_return(object)
                || start.as_deref().is_some_and(expr_may_return)
                || end.as_deref().is_some_and(expr_may_return)
                || step.as_deref().is_some_and(expr_may_return)
        }
        ExpressionKind::Cast { expression, .. }
        | ExpressionKind::Move(expression)
        | ExpressionKind::Reference { expression, .. }
        | ExpressionKind::Comptime(expression)
        | ExpressionKind::Launch(expression)
        | ExpressionKind::Wait(expression) => expr_may_return(expression),
        ExpressionKind::UnwrapOr { value, fallback } => {
            expr_may_return(value) || expr_may_return(fallback)
        }
        ExpressionKind::Array(items) | ExpressionKind::Tuple(items) => {
            items.iter().any(expr_may_return)
        }
        ExpressionKind::StructLiteral { fields, .. } => {
            fields.iter().any(|f| expr_may_return(&f.value))
        }
        ExpressionKind::Initializer { items } => items.iter().any(|item| match item {
            InitializerItem::Positional(e) | InitializerItem::Field { value: e, .. } => {
                expr_may_return(e)
            }
            InitializerItem::Index { index, value } => {
                expr_may_return(index) || expr_may_return(value)
            }
        }),
        ExpressionKind::EnumVariant { fields, .. } => fields.iter().any(expr_may_return),
        // Conservatively treat macros, inline asm, and lambdas as potentially
        // returning or altering control flow.
        ExpressionKind::MacroCall { .. }
        | ExpressionKind::Asm { .. }
        | ExpressionKind::Lambda { .. } => true,
        ExpressionKind::Literal(_)
        | ExpressionKind::Identifier(_)
        | ExpressionKind::TypeName(_) => false,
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
