//! Match generic patterns and intern specializations by normalized argument.
use super::*;

/// Returns the const-rank argument index for `std.kernel`'s rank-indexed types
/// (`Kernel<D>`, `Tensor<T, D>`, `Input<T, D>`, `Output<T, D>`,
/// `Accum<T, D>`).
fn kernel_rank_arg_index(name: &str, file: u32) -> Option<usize> {
    let idx = match name {
        "Kernel" => 0,
        "Tensor" | "Input" | "Output" | "Accum" => 1,
        _ => return None,
    };
    let source = crate::lexer::source_file(file)?;
    let path = source.path.split('#').next().unwrap_or(&source.path).replace('\\', "/");
    (path == "std/kernel.ag" || path.ends_with("/std/kernel.ag")).then_some(idx)
}

pub(super) fn owner(t: &Type) -> String {
    match t.kind.as_ref() {
        K::Named(n) if n.path.len() == 1 => n.path[0].name.clone(),
        K::Array(_) => "Array".into(),
        K::Reference(r) => owner(&r.inner),
        _ => key(t),
    }
}

/// Whether `t` names a type parameter that stage0 has not bound yet.
pub(super) fn names_open(t: &Type, env: &Env) -> bool {
    match t.kind.as_ref() {
        // A local of the same name shadows the outer parameter, as in `T[N]`.
        K::Named(n) if n.path.len() == 1 && n.generics.is_none() => {
            let name = &n.path[0].name;
            env.open.contains(name)
                && !env.types.contains_key(name)
                && !env.locals.contains_key(name)
        }
        K::Named(n) => n.generics.iter().flatten().any(|x| names_open(x, env)),
        K::Generic(g) => g.args.iter().any(|x| names_open(x, env)),
        K::Pointer(p) => names_open(&p.inner, env),
        K::Reference(r) => names_open(&r.inner, env),
        K::Array(a) => names_open(&a.element_type, env),
        K::Slice(a) => names_open(&a.element_type, env),
        K::Optional(a) => names_open(a, env),
        K::Tuple(ts) => ts.iter().any(|x| names_open(x, env)),
        K::Function(f) => {
            f.parameters.iter().any(|x| names_open(x, env)) || names_open(&f.return_type, env)
        }
        K::Primitive(_) | K::Value(_) => false,
    }
}

pub(super) fn parameter(p: &G) -> &str {
    match p {
        G::Type(t) => &t.name.name,
        G::Const { name, .. } => &name.name,
        G::Lifetime(l) => &l.name.name,
    }
}
fn binding(env: &Env, p: &G) -> Option<Arg> {
    let n = parameter(p);
    match p {
        G::Type(_) => env.types.get(n).cloned().map(Arg::Type),
        G::Const { .. } => env.values.get(n).cloned().map(Arg::Value),
        _ => None,
    }
}
// The parser preserves ambiguous names, tuples and indexed names as types.
fn value_expr(t: &Type) -> Result<Expression> {
    let s = t.span;
    let e = match t.kind.as_ref() {
        K::Value(e) => return Ok(*e.clone()),
        K::Reference(r) => E::Reference {
            is_mutable: r.is_mutable,
            expression: Box::new(value_expr(&r.inner)?),
        },
        K::Named(_) if bare(t) == Some("_") => return fail(s, msg::HOLE),
        K::Named(n) if bare(t).is_some() => E::Identifier(n.path[0].clone()),
        K::Tuple(items) => E::Tuple(items.iter().map(value_expr).collect::<Result<_>>()?),
        // `tile_width()` and `extent<3>(N)` parse as function types.
        // `i64(N)` has the same ambiguity when N is a value parameter.
        K::Function(f) if matches!(*f.return_type.kind, K::Primitive(_)) => E::Call {
            function: Box::new(expr(
                E::Identifier(Identifier {
                    name: Resolved::from_ast(&f.return_type).to_string(),
                    span: s,
                }),
                s,
            )),
            arguments: f.parameters.iter().map(value_expr).collect::<Result<_>>()?,
        },
        K::Function(f) if matches!(*f.return_type.kind, K::Named(_)) => E::Call {
            function: Box::new(match bare(&f.return_type) {
                Some(_) => value_expr(&f.return_type)?,
                None => expr(E::TypeName(*f.return_type.clone()), s),
            }),
            arguments: f.parameters.iter().map(value_expr).collect::<Result<_>>()?,
        },
        K::Array(a) => E::Index {
            object: Box::new(value_expr(&a.element_type)?),
            index: Box::new(expr(E::Literal(Literal::Integer(a.size.into())), s)),
        },
        K::Named(n) if n.path.first().is_some_and(|i| i.name == "Array") => {
            let Some([a, i]) = n.generics.as_deref() else {
                return fail(s, msg::VALUE);
            };
            E::Index {
                object: Box::new(value_expr(a)?),
                index: Box::new(value_expr(i)?),
            }
        }
        _ => return fail(s, msg::VALUE),
    };
    Ok(expr(e, s))
}

/// The spelling-independent shape of a dependent bound such as `N * 2`, with
/// each generic parameter named by its position.
fn shape(e: &Expression, ps: &[G]) -> Option<String> {
    Some(match e.kind.as_ref() {
        E::Identifier(id) => match ps.iter().position(|p| parameter(p) == id.name) {
            Some(i) => format!("$arg{i}"),
            None => id.name.clone(),
        },
        E::Literal(v) => format!("{v:?}"),
        E::Binary {
            left,
            operator,
            right,
        } => format!("({} {operator:?} {})", shape(left, ps)?, shape(right, ps)?),
        E::Unary { operator, operand } => format!("({operator:?} {})", shape(operand, ps)?),
        E::Ternary {
            condition,
            then_expr,
            else_expr,
        } => format!(
            "({} ? {} : {})",
            shape(condition, ps)?,
            shape(then_expr, ps)?,
            shape(else_expr, ps)?
        ),
        E::Call {
            function,
            arguments,
        } => format!(
            "{}({})",
            shape(function, ps)?,
            arguments
                .iter()
                .map(|a| shape(a, ps))
                .collect::<Option<Vec<_>>>()?
                .join(", ")
        ),
        E::FieldAccess { object, field } => format!("{}.{}", shape(object, ps)?, field.name),
        _ => return None,
    })
}

pub(super) fn signature(f: &FunctionItem) -> Vec<String> {
    // A declarator bound such as T[N] carries an expression, while Array<T,N>
    // keeps a bare name. Compare both in the same argument namespace.
    fn normalize(t: &mut Type, ps: &[G]) {
        match t.kind.as_mut() {
            K::Reference(r) => normalize(&mut r.inner, ps),
            K::Named(n) => {
                for x in n.generics.iter_mut().flatten() {
                    normalize(x, ps)
                }
            }
            K::Value(e) => match e.kind.as_ref() {
                E::Identifier(id) => *t = named(&id.name, t.span),
                E::Literal(v) => *t = named(&format!("$literal{v:?}"), t.span),
                _ => {
                    if let Some(k) = shape(e, ps) {
                        *t = named(&format!("$expr{k}"), t.span)
                    }
                }
            },
            _ => {}
        }
    }
    let ps = params(&f.generics);
    let subst = Map::from_iter(ps.iter().enumerate().map(|(i, p)| {
        (
            parameter(p).to_string(),
            Resolved::Named {
                path: vec![format!("$arg{i}")],
                generics: vec![],
            },
        )
    }));
    f.parameters
        .iter()
        .map(|a| {
            let mut t = a.param_type.clone();
            normalize(&mut t, &ps);
            Resolved::from_ast(&t).substitute(&subst).canonical_key()
        })
        .collect()
}
/// How many nested struct instances publish their fields as soon as they
/// are named; this bounds the recursion, not what can be specialized.
const EAGER_FIELD_DEPTH: usize = 8;

pub(super) struct Mark {
    obligations: usize,
    conditions: usize,
    pending: usize,
    added: usize,
    nested_fields: usize,
}

impl Engine {
    fn bind(&self, env: &mut Env, p: &G, arg: Arg, s: Span) -> Result<()> {
        let n = parameter(p);
        if let Some(prev) = binding(env, p) {
            if prev.key() != arg.key() {
                return fail(s, msg::mismatch(n, &prev.display(), &arg.display()));
            }
            return Ok(());
        }
        match (p, arg) {
            (G::Type(_), Arg::Type(t)) => {
                env.types.insert(n.into(), t);
            }
            (G::Const { ty, .. }, Arg::Value(v)) => {
                let expected = bare(ty).and_then(|n| env.types.get(n)).unwrap_or(ty);
                // `i32[(2 + 2)]` names the same type as `i32[4]`.
                let expected = self.concrete_arrays(expected, env, 0)?;
                if key(&expected) != key(&v.ty) {
                    return fail(s, msg::CONVERSION);
                }
                env.values.insert(n.into(), v);
                env.constants.insert(n.into());
            }
            (_, Arg::Type(_)) => return fail(s, msg::VALUE),
            _ => return fail(s, msg::TYPE),
        }
        Ok(())
    }
    pub(super) fn application_pattern(&self, t: &Type) -> bool {
        let K::Named(n) = t.kind.as_ref() else {
            return false;
        };
        n.path.len() == 1
            && (self.const_data_names.contains(&n.path[0].name)
                || self
                    .shapes
                    .get(&n.path[0].name)
                    .is_some_and(|ps| ps.iter().any(|p| matches!(p, G::Const { .. }))))
    }
    pub(super) fn expand_parameters(
        &self,
        parameters: &mut [Parameter],
        generics: &mut Option<Generics>,
    ) -> Result<()> {
        let mut anon = 0;
        for a in parameters {
            let t = &mut a.param_type;
            let kind = match t.kind.as_mut() {
                K::Reference(r) => r.inner.kind.as_mut(),
                kind => kind,
            };
            let K::Named(n) = kind else {
                continue;
            };
            if n.path.len() != 1 {
                continue;
            }
            let name = &n.path[0].name;
            let Some(ps) = self.shapes.get(name) else {
                continue;
            };
            let supplied = n.generics.as_ref().map_or(0, Vec::len);
            if !ps.iter().any(|p| matches!(p, G::Const { .. }))
                && !n.generics.iter().flatten().any(|x| bare(x) == Some("_"))
            {
                continue;
            }
            let args = n.generics.get_or_insert_with(Vec::new);
            if args.len() > ps.len() {
                return fail(t.span, msg::arity(name, ps.len(), args.len()));
            }
            for (i, p) in ps.iter().enumerate() {
                if args.get(i).is_some_and(|x| bare(x) != Some("_")) {
                    continue;
                }
                if i >= supplied && !matches!(p, G::Const { .. }) {
                    return fail(t.span, msg::arity(name, ps.len(), supplied));
                }
                let span = args.get(i).map_or(t.span, |x| x.span);
                let id = Identifier {
                    name: format!("$infer{anon}"),
                    span,
                };
                anon += 1;
                let mut param = p.clone();
                match &mut param {
                    G::Type(tp) => tp.name = id.clone(),
                    G::Const { name, .. } => *name = id.clone(),
                    G::Lifetime(_) => continue,
                }
                generics
                    .get_or_insert_with(|| Generics {
                        params: vec![],
                        where_clause: None,
                        span,
                    })
                    .params
                    .push(param);
                let pattern = named(&id.name, span);
                if i == args.len() {
                    args.push(pattern)
                } else {
                    args[i] = pattern
                }
            }
        }
        Ok(())
    }
    fn argument(&mut self, t: &Type, p: &G, env: &Env, bindings: &Env) -> Result<Arg> {
        if bare(t) == Some("_") {
            return fail(t.span, msg::HOLE);
        }
        if let G::Const { ty, .. } = p {
            let mut e = value_expr(t)?;
            // The argument disappears before the ordinary unused-binding pass.
            crate::parser::visit::expression(&mut e, &mut |x| {
                if let E::Identifier(id) = x.kind.as_ref()
                    && let Some(at) = env.declarations.get(&id.name)
                {
                    self.read((at.file, at.start));
                }
            });
            let mut expected = ty.clone();
            self.resolve(&mut expected, bindings)?;
            let v = self
                .eval(&e, Some(&expected), env)
                .map_err(|err| error(t.span, msg::evaluation(&err.message)))?;
            if let eval::Data::Fields(fields) = &v.data
                && let Some(def) = self.fields.get(&key(&v.ty))
                && fields.len() != def.len()
            {
                return fail(t.span, msg::AGGREGATE);
            }
            Ok(Arg::Value(v))
        } else {
            let mut concrete = t.clone();
            self.resolve(&mut concrete, env)?;
            Ok(Arg::Type(concrete))
        }
    }
    pub(super) fn resolve(&mut self, t: &mut Type, env: &Env) -> Result<()> {
        let s = t.span;
        if let Some(name) = bare(t) {
            if name == "_" {
                return fail(s, msg::HOLE);
            }
            if let Some(sub) = env.types.get(name) {
                *t = sub.clone();
                t.span = s;
                return Ok(());
            }
            if env.open.contains(name) {
                return Ok(());
            }
            if env.constants.contains(name) {
                return fail(s, msg::TYPE);
            }
        }
        // An import names an instance by its symbol alone.
        if let Some(instance) = bare(t).and_then(|name| self.instances.get(name))
            && self.application_pattern(instance)
        {
            *t = instance.clone();
            t.span = s;
        }
        let dependent = self.application_pattern(t);
        match t.kind.as_mut() {
            K::Named(n) if dependent => {
                let name = n.path[0].name.clone();
                let ps = self.shapes[&name].clone();
                let args = n.generics.as_deref().unwrap_or_default();
                if args.iter().any(|a| names_open(a, env)) {
                    return fail(s, msg::OUTER);
                }
                if ps.len() != args.len() {
                    return fail(s, msg::arity(&name, ps.len(), args.len()));
                }
                let mut actual = vec![];
                let mut scope = Env::default();
                for (p, a) in ps.iter().zip(args) {
                    let arg = self.argument(a, p, env, &scope)?;
                    self.bind(&mut scope, p, arg.clone(), a.span)?;
                    actual.push(arg);
                }
                if name == "Array" {
                    let (Arg::Type(element), Arg::Value(length)) = (&actual[0], &actual[1]) else {
                        return fail(s, msg::LENGTH);
                    };
                    let size = length
                        .as_int()
                        .and_then(|n| i64::try_from(n).ok())
                        .ok_or_else(|| error(s, msg::LENGTH))?;
                    *t.kind = K::Array(Box::new(ArrayType {
                        element_type: Box::new(element.clone()),
                        size,
                        span: s,
                    }));
                } else {
                    let declaration = &self.data[&name];
                    if declaration.visibility == Visibility::Private
                        && crate::lexer::outside_file(declaration.span.file, s.file)
                    {
                        return fail(s, messages::private_item("type", &name));
                    }
                    let kernel_rank = kernel_rank_arg_index(&name, self.data[&name].span.file);
                    // The element type is before the rank.
                    let kernel_element = kernel_rank.and_then(|rank| Some(args[rank.checked_sub(1)?].span));
                    if let Some(rank_idx) = kernel_rank
                        && let Some(Arg::Value(rank_val)) = actual.get(rank_idx)
                        && let Some(rank) = rank_val.as_int()
                        && rank < 1
                    {
                        return fail(args[rank_idx].span, msg::kernel_rank(&name, rank));
                    }
                    let args = actual.iter().map(Arg::key).collect::<Vec<_>>();
                    let instance = format!(
                        "{name}{INSTANCE_MARK}{}",
                        crate::mangling::signature_hash(&format!("{args:?}"))
                    );
                    *t = named(&instance, s);
                    if self.applications.contains_key(&instance) {
                        if let Some(bounds) = self.conditional_bounds.get(&instance) {
                            self.lowered.obligations.push(Obligation {
                                span: s,
                                kernel_element,
                                ..Obligation::clone(bounds)
                            });
                            if !self.conditioned
                                && let Some(bounds) = self.conditional_bounds.remove(&instance)
                            {
                                self.added.push(Added::Unconditioned(instance.clone(), bounds));
                            }
                        }
                    } else {
                        self.added.push(Added::Application(instance.clone()));
                        let application = Application {
                            name: name.clone(),
                            args: actual,
                        };
                        name_instance(&instance, application.spelling());
                        self.applications.insert(instance.clone(), application);
                        let mut item = self.data[&name].clone();
                        let generics = match &mut item.kind {
                            ItemKind::Struct(d) => {
                                d.name.name = instance.clone();
                                d.generics.take()
                            }
                            ItemKind::Enum(d) => {
                                d.name.name = instance.clone();
                                d.generics.take()
                            }
                            _ => unreachable!(),
                        };
                        if let Some(mut bounds) = self.bound_obligation(&generics, &scope, s) {
                            // Kernel data is `Copy`, so a type with elements has a bound.
                            bounds.kernel_element = kernel_element;
                            if self.conditioned {
                                self.conditional_bounds.insert(instance.clone(), Box::new(bounds.clone()));
                            }
                            self.lowered.obligations.push(bounds);
                        }
                        item.visibility = Visibility::Private;
                        item.attributes.push(super::super::monomorph::monomorph_instance_attr());
                        // Publish concrete fields now: a later call in the
                        // same body can infer from `&a.data`.
                        let fields = match &item.kind {
                            ItemKind::Struct(d) => Some(d.fields.clone()),
                            _ => None,
                        };
                        let instance = bare(t).unwrap_or_default().to_owned();
                        self.pending.push((item, scope.clone()));
                        // A field can name a deeper instance (`Node<N + 1>*`);
                        // past a few levels the queue publishes it, under its
                        // own convergence limit.
                        if let Some(mut fields) = fields
                            && self.nested_fields < EAGER_FIELD_DEPTH
                        {
                            self.nested_fields += 1;
                            for f in &mut fields {
                                self.resolve(&mut f.field_type, &scope)?;
                            }
                            self.nested_fields -= 1;
                            self.fields.insert(instance, fields);
                        }
                        self.impls_for(t)?;
                    }
                }
            }
            K::Named(n) => {
                for x in n.generics.iter_mut().flatten() {
                    self.resolve(x, env)?
                }
            }
            K::Generic(g) => {
                for x in &mut g.args {
                    self.resolve(x, env)?
                }
            }
            K::Pointer(p) => self.resolve(&mut p.inner, env)?,
            K::Reference(r) => self.resolve(&mut r.inner, env)?,
            K::Array(a) => self.resolve(&mut a.element_type, env)?,
            K::Slice(a) => self.resolve(&mut a.element_type, env)?,
            K::Optional(a) => self.resolve(a, env)?,
            K::Tuple(ts) => {
                for x in ts {
                    self.resolve(x, env)?
                }
            }
            K::Function(f) => {
                for x in &mut f.parameters {
                    self.resolve(x, env)?
                }
                self.resolve(&mut f.return_type, env)?
            }
            K::Primitive(_) => {}
            K::Value(_) => return fail(s, msg::TYPE),
        }
        if let K::Array(a) = t.kind.as_ref() {
            // LLVM lowering currently uses an unsigned 32-bit element count.
            if u32::try_from(a.size).is_err() || a.size as usize > self.max_size {
                return fail(s, msg::LENGTH);
            }
            if let Some(bytes) = self.layout(&a.element_type)
                && bytes
                    .checked_mul(a.size as usize)
                    .is_none_or(|n| n > self.max_size)
            {
                return fail(s, msg::LAYOUT);
            }
            self.impls_for(t)?;
        }
        Ok(())
    }

    fn application(&self, t: &Type) -> Option<Application> {
        match t.kind.as_ref() {
            K::Array(a) => Some(Application {
                name: "Array".into(),
                args: vec![
                    Arg::Type(*a.element_type.clone()),
                    Arg::Value(Value::integer(a.size.into(), t.span)),
                ],
            }),
            K::Named(n) if n.path.len() == 1 => {
                let name = &n.path[0].name;
                if let Some(app) = self.applications.get(name) {
                    return Some(app.clone());
                }
                Some(Application {
                    name: name.clone(),
                    args: n
                        .generics
                        .iter()
                        .flatten()
                        .cloned()
                        .map(Arg::Type)
                        .collect(),
                })
            }
            _ => None,
        }
    }
    fn infer(
        &self,
        pattern: &Type,
        actual: &Type,
        ps: &[G],
        env: &mut Env,
        span: Span,
    ) -> Result<()> {
        if let Some(p) = ps.iter().find(|p| Some(parameter(p)) == bare(pattern)) {
            return self.bind(env, p, Arg::Type(actual.clone()), span);
        }
        match (pattern.kind.as_ref(), actual.kind.as_ref()) {
            (K::Reference(a), K::Reference(b)) => self.infer(&a.inner, &b.inner, ps, env, span)?,
            (K::Pointer(a), K::Pointer(b)) => self.infer(&a.inner, &b.inner, ps, env, span)?,
            (K::Array(a), K::Array(b)) if a.size == b.size => {
                self.infer(&a.element_type, &b.element_type, ps, env, span)?
            }
            (K::Tuple(a), K::Tuple(b)) if a.len() == b.len() => {
                for (x, y) in a.iter().zip(b) {
                    self.infer(x, y, ps, env, span)?
                }
            }
            (K::Named(n), _) if n.path.len() == 1 && n.generics.is_some() => {
                let app = self
                    .application(actual)
                    .ok_or_else(|| error(span, msg::POSITION))?;
                let args = n.generics.as_ref().unwrap();
                if n.path[0].name != app.name || args.len() != app.args.len() {
                    return fail(span, msg::POSITION);
                }
                for (a, b) in args.iter().zip(app.args) {
                    match b {
                        Arg::Type(t) => self.infer(a, &t, ps, env, span)?,
                        Arg::Value(v) => {
                            let e = value_expr(a)?;
                            if let E::Identifier(id) = e.kind.as_ref()
                                && let Some(p) = ps.iter().find(|p| parameter(p) == id.name)
                            {
                                self.bind(env, p, Arg::Value(v), span)?;
                            } else if let Ok(required) = self.eval(&e, Some(&v.ty), env)
                                && required.key() != v.key()
                            {
                                return fail(
                                    span,
                                    msg::mismatch(
                                        &app.name,
                                        &Arg::Value(required).display(),
                                        &Arg::Value(v).display(),
                                    ),
                                );
                            }
                        }
                    }
                }
            }
            _ => {}
        }
        Ok(())
    }

    fn impls_for(&mut self, t: &Type) -> Result<()> {
        if self.implementations.is_empty() {
            return Ok(());
        }
        let k = key(t);
        if !self.emit(format!("impl:{k}")) {
            return Ok(());
        }
        for mut item in self.implementations.clone() {
            let ItemKind::Impl(d) = &mut item.kind else {
                unreachable!()
            };
            let ps = params(&d.generics);
            let mut scope = Env::default();
            if self
                .infer(&d.self_type, t, &ps, &mut scope, t.span)
                .is_err()
                || ps.iter().any(|p| binding(&scope, p).is_none())
            {
                continue;
            }
            let mut target = d.self_type.clone();
            self.resolve(&mut target, &scope)?;
            if key(&target) != k {
                continue;
            }
            // The bounds no longer fit a declaration without parameters, so
            // they make this specialization conditional when traits are checked.
            // A bound such as `T{Pairs<Self>}` reads the owner as `Self`.
            let mut bounded = scope.clone();
            bounded.types.insert("Self".into(), target.clone());
            if let Some(obligation) = self.bound_obligation(&d.generics, &bounded, target.span) {
                self.lowered.conditions.push(Condition {
                    owner: Resolved::from_ast(&target),
                    obligation,
                    error: None,
                    obligations: vec![],
                });
            }
            d.self_type = target;
            d.generics = None;
            d.implicit_type_params.clear();
            for member in &mut d.items {
                if let ImplItemKind::Function(f) = member {
                    f.attributes
                        .push(super::super::monomorph::monomorph_instance_attr())
                }
            }
            scope.expansion = self.next_expansion();
            self.pending.push((item, scope));
        }
        Ok(())
    }

    /// Specialization state a rejected candidate must not leave behind.
    pub(super) fn mark(&self) -> Mark {
        Mark {
            obligations: self.lowered.obligations.len(),
            conditions: self.lowered.conditions.len(),
            pending: self.pending.len(),
            added: self.added.len(),
            nested_fields: self.nested_fields,
        }
    }
    pub(super) fn rollback(&mut self, mark: Mark) {
        self.lowered.obligations.truncate(mark.obligations);
        self.lowered.conditions.truncate(mark.conditions);
        self.pending.truncate(mark.pending);
        self.nested_fields = mark.nested_fields;
        // Newest first, so an application added and then reused in the rolled-back
        // span ends up removed.
        for added in self.added.drain(mark.added..).rev() {
            match added {
                Added::Application(name) => {
                    self.applications.remove(&name);
                    self.conditional_bounds.remove(&name);
                }
                Added::Symbol(name) => {
                    self.emitted.remove(&name);
                }
                Added::Read(at) => {
                    self.lowered.reads.remove(&at);
                }
                Added::Unconditioned(name, bounds) => {
                    self.conditional_bounds.insert(name, bounds);
                }
            }
        }
    }
    /// Record a specialization; false when it already exists.
    fn emit(&mut self, symbol: String) -> bool {
        let new = self.emitted.insert(symbol.clone());
        if new {
            self.added.push(Added::Symbol(symbol));
        }
        new
    }
    /// Mark a binding as read for the unused-binding lint.
    pub(super) fn read(&mut self, at: (u32, usize)) {
        if self.lowered.reads.insert(at) {
            self.added.push(Added::Read(at));
        }
    }

    #[expect(
        clippy::too_many_arguments,
        reason = "one candidate, the call it is tried for and both scopes"
    )]
    fn candidate(
        &mut self,
        f: &mut FunctionItem,
        count: usize,
        explicit: &[Type],
        actual: &[Actual],
        caller: &Env,
        mut env: Env,
        s: Span,
    ) -> Result<(Env, Vec<String>)> {
        let ps = params(&f.generics);
        if f.parameters.len() != actual.len() {
            return fail(s, msg::ARG_COUNT);
        }
        if !explicit.is_empty() && explicit.len() != count {
            return fail(s, msg::arity(&f.name.name, count, explicit.len()));
        }
        for (p, x) in ps.iter().zip(explicit) {
            let v = self.argument(x, p, caller, &env)?;
            self.bind(&mut env, p, v, x.span)?;
        }
        for literals in [false, true] {
            for (a, x) in f.parameters.iter().zip(actual) {
                if let Some(t) = &x.ty
                    && x.literal == literals
                {
                    if let Some(name) = bare(&a.param_type)
                        && (literals || !explicit.is_empty())
                        && env.types.contains_key(name)
                        && matches!(*t.kind, K::Primitive(_))
                    {
                        // The ordinary checker applies contextual literal conversion.
                        continue;
                    }
                    self.infer(&a.param_type, t, &ps, &mut env, x.span)?
                }
            }
        }
        // A positional initializer has a length even before its elements
        // receive their contextual type. Respect an already bound size.
        for (a, x) in f.parameters.iter().zip(actual) {
            if let Some(len) = x.positional_len
                && let K::Named(n) = a.param_type.kind.as_ref()
                && n.path.len() == 1 && n.path[0].name == "Array"
                && let Some(size) = n.generics.as_ref().and_then(|args| args.get(1))
                && let E::Identifier(id) = value_expr(size)?.kind.as_ref()
                && let Some(p) = ps.iter().find(|p| parameter(p) == id.name)
                && binding(&env, p).is_none()
            {
                self.bind(&mut env, p, Arg::Value(Value::integer(len as i128, x.span)), x.span)?;
            }
        }
        let mut keys = vec![];
        for p in &ps {
            let arg = binding(&env, p).ok_or_else(|| error(s, msg::unknown(&f.name.name)))?;
            keys.push(arg.key());
        }
        for (a, x) in f.parameters.iter_mut().zip(actual) {
            self.resolve(&mut a.param_type, &env)?;
            if let Some(t) = &x.ty {
                let want = key(&a.param_type);
                let got = key(t);
                if want != got
                    && !matches!(
                        (&*a.param_type.kind, &*t.kind),
                        (K::Primitive(_), K::Primitive(_))
                    )
                {
                    return fail(x.span, msg::mismatch(&f.name.name, &want, &got));
                }
            }
        }
        if let Some(t) = &mut f.return_type {
            self.resolve(t, &env)?
        }
        Ok((env, keys))
    }

    /// `declared`, the type of an ordinary function or field, spelled like the
    /// type of any other expression: `Tensor<f32, 1>` as its specialized
    /// struct. One that names a type parameter stays as declared.
    pub(super) fn settled(&mut self, declared: Type, env: &Env) -> Type {
        let output = self.unalias(&declared);
        self.try_resolve(output, env).unwrap_or(declared)
    }

    /// `t` resolved, or `None` with everything that resolving it added undone.
    fn try_resolve(&mut self, mut t: Type, env: &Env) -> Option<Type> {
        let mark = self.mark();
        if self.resolve(&mut t, env).is_err() {
            self.rollback(mark);
            return None;
        }
        Some(t)
    }

    /// The type that every overload of ordinary function `name` returns.
    fn ordinary_return(&mut self, name: &str, env: &Env) -> Option<Type> {
        let mut common: Option<Type> = None;
        for declared in self.returns.get(name)?.clone() {
            let settled = self.settled(declared?, env);
            if common.as_ref().is_some_and(|t| key(t) != key(&settled)) {
                return None;
            }
            common = Some(settled);
        }
        common
    }

    /// Return type of method `name`, which has no const parameters of its own.
    fn declared_return(&mut self, receiver: &Type, name: &str) -> Option<Type> {
        let owner_name = owner(receiver);
        let Some(application) = self.applications.get(&owner_name) else {
            let mut env = Env::default();
            env.types.insert("Self".into(), receiver.clone());
            return self.ordinary_return(&format!("{owner_name}::{name}"), &env);
        };
        let base = application.name.clone();
        let mut found = None;
        for item in &self.implementations {
            let ItemKind::Impl(d) = &item.kind else {
                continue;
            };
            if d.trait_ref.is_some() || owner(&d.self_type) != base {
                continue;
            }
            for member in &d.items {
                let ImplItemKind::Function(f) = member else {
                    continue;
                };
                if f.name.name != name {
                    continue;
                }
                let mut scope = Env::default();
                let ps = params(&d.generics);
                if self
                    .infer(&d.self_type, receiver, &ps, &mut scope, receiver.span)
                    .is_err()
                {
                    continue;
                }
                // Overloads may return different types, so leave them open.
                if found.is_some() || f.generics.is_some() {
                    return None;
                }
                found = Some((f.return_type.clone()?, scope));
            }
        }
        let (output, mut scope) = found?;
        scope.types.insert("Self".into(), receiver.clone());
        self.try_resolve(output, &scope)
    }

    pub(super) fn method(
        &mut self,
        t: &Type,
        name: &mut Identifier,
        actual: &[Actual],
        env: &Env,
    ) -> Result<Option<Type>> {
        let receiver = if let K::Reference(r) = t.kind.as_ref() {
            r.inner.as_ref()
        } else {
            t
        };
        let base = self
            .applications
            .get(&owner(receiver))
            .map(|app| app.name.clone())
            .unwrap_or_else(|| owner(receiver));
        let Some(cases) = self.methods.get(&(base, name.name.clone())).cloned() else {
            return Ok(self.declared_return(receiver, &name.name));
        };
        let mut selected = None;
        let mut last = None;
        for mut item in cases {
            let ItemKind::Impl(d) = &mut item.kind else {
                unreachable!()
            };
            let ImplItemKind::Function(m) = &mut d.items[0] else {
                unreachable!()
            };
            let mut generics = m.generics.clone().unwrap();
            generics.params.extend(params(&d.generics));
            let mut f = FunctionItem {
                name: m.name.clone(),
                generics: Some(generics),
                is_variadic: m.is_variadic,
                parameters: m.parameters.clone(),
                return_type: m.return_type.clone(),
                body: Block {
                    statements: vec![],
                    span: m.span,
                },
            };
            let mut args = vec![];
            if m.method_kind != MethodKind::Static {
                let mut ty = receiver.clone();
                if let K::Reference(r) = f.parameters[0].param_type.kind.as_ref() {
                    ty = super::ty(
                        K::Reference(ReferenceType {
                            inner: Box::new(ty),
                            ..r.clone()
                        }),
                        t.span,
                    );
                }
                args.push(Actual {
                    ty: Some(ty),
                    positional_len: None,
                    span: t.span,
                    literal: false,
                });
            }
            args.extend_from_slice(actual);
            // The receiver binds the impl's parameters, also for a static call.
            let mut seed = Env::default();
            let owner_params = params(&d.generics);
            let inferred = self.infer(&d.self_type, receiver, &owner_params, &mut seed, t.span);
            // Every array shares the base `Array`, and `infer` passes shapes
            // it does not compare, so the owner must spell the receiver once
            // its parameters are bound: `impl<T> Array<T, 2>` does not own
            // `Array<i32, 3>`.
            let mut owner = d.self_type.clone();
            let mark = self.mark();
            let same = inferred.is_ok()
                && self.resolve(&mut owner, &seed).is_ok()
                && key(&owner) == key(receiver);
            self.rollback(mark);
            if !same {
                continue;
            }
            let mark = self.mark();
            match self.candidate(&mut f, 0, &[], &args, env, seed, name.span) {
                Ok((mut scope, keys)) => {
                    if selected.is_some() {
                        return fail(name.span, messages::ambiguous_overload(&name.name, &[]));
                    }
                    self.require_bounds(&f.generics, &scope, name.span);
                    // Overloads of one owner can infer the same keys.
                    let signature = f
                        .parameters
                        .iter()
                        .map(|a| key(&a.param_type))
                        .collect::<Vec<_>>();
                    let symbol = format!(
                        "{}{INSTANCE_MARK}{}",
                        name.name,
                        crate::mangling::signature_hash(&format!(
                            "{}:{keys:?}:{signature:?}",
                            key(receiver)
                        ))
                    );
                    m.name.name = symbol.clone();
                    m.parameters = f.parameters;
                    m.generics = None;
                    m.return_type = f.return_type.clone();
                    m.attributes
                        .push(super::super::monomorph::monomorph_instance_attr());
                    d.self_type = receiver.clone();
                    d.generics = None;
                    d.implicit_type_params.clear();
                    scope.types.insert("Self".into(), receiver.clone());
                    selected = Some((symbol, item, scope, f.return_type));
                }
                Err(err) => {
                    self.rollback(mark);
                    last = Some(err)
                }
            }
        }
        let Some((symbol, item, scope, ret)) = selected else {
            // No impl of this receiver declares the method.
            return last.map_or(Ok(None), Err);
        };
        name_instance(&symbol, name.name.clone());
        name.name = symbol.clone();
        self.enqueue(symbol, item, scope);
        Ok(ret)
    }

    pub(super) fn call(
        &mut self,
        func: &mut Expression,
        actual: &[Actual],
        env: &Env,
    ) -> Result<Option<Type>> {
        let (name, explicit) = match func.kind.as_ref() {
            // A local binding hides every global function of its name.
            E::Identifier(id) if env.locals.contains_key(&id.name) => return Ok(None),
            E::Identifier(id) => (id.name.clone(), vec![]),
            E::TypeName(t) => match t.kind.as_ref() {
                K::Named(n) if n.path.len() == 1 => (
                    n.path[0].name.clone(),
                    n.generics.clone().unwrap_or_default(),
                ),
                _ => return Ok(None),
            },
            _ => return Ok(None),
        };
        let Some(cases) = self.functions.get(&name) else {
            if let E::TypeName(t) = func.kind.as_mut() {
                self.resolve(t, env)?
            }
            return Ok(self.ordinary_return(&name, &Env::default()));
        };
        let candidates = cases
            .iter()
            .map(|c| (c.item.clone(), c.explicit))
            .collect::<Vec<_>>();
        let mut selected = None;
        let mut last = None;
        for (mut item, count) in candidates {
            let ItemKind::Function(f) = &mut item.kind else {
                unreachable!()
            };
            let mark = self.mark();
            match self.candidate(f, count, &explicit, actual, env, Env::default(), func.span) {
                Ok((scope, keys)) => {
                    if selected.is_some() {
                        return fail(func.span, messages::ambiguous_overload(&name, &[]));
                    }
                    selected = Some((item, scope, keys));
                }
                Err(e) => {
                    self.rollback(mark);
                    last = Some(e)
                }
            }
        }
        let Some((mut item, scope, keys)) = selected else {
            // An ordinary overload of the name may still accept the call.
            if explicit.is_empty() && self.ordinary_functions.contains(&name) {
                return Ok(None);
            }
            return Err(last.unwrap());
        };
        if item.visibility == Visibility::Private && crate::lexer::outside_file(item.span.file, func.span.file) {
            return fail(func.span, messages::private_item("function", &name));
        }
        let ItemKind::Function(f) = &mut item.kind else {
            unreachable!()
        };
        let args = f
            .parameters
            .iter()
            .map(|a| key(&a.param_type))
            .collect::<Vec<_>>();
        let ret = f.return_type.as_ref().map(key);
        let symbol = crate::mangling::generic_instance_symbol(
            &name,
            &keys,
            &args,
            ret.as_deref(),
            f.is_variadic,
        );
        name_instance(&symbol, name);
        f.name.name = symbol.clone();
        self.require_bounds(&f.generics, &scope, func.span);
        f.generics = None;
        let output = f.return_type.clone();
        *func = expr(
            E::Identifier(Identifier {
                name: symbol.clone(),
                span: func.span,
            }),
            func.span,
        );
        item.visibility = Visibility::Private;
        item.attributes
            .push(super::super::monomorph::monomorph_instance_attr());
        self.enqueue(symbol, item, scope);
        Ok(output)
    }

    /// Queues the specialized `item` for lowering, once per `symbol`.
    fn enqueue(&mut self, symbol: String, item: Item, mut scope: Env) {
        if self.emit(symbol) {
            scope.expansion = self.next_expansion();
            self.pending.push((item, scope));
        }
    }
}
