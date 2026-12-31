//! Point-of-use constant propagation over structured Silver control flow.
use super::*;
use ast::{BinaryOperator as B, StatementKind as S};

fn root(e: &Expression) -> Option<&str> {
    match e.kind.as_ref() {
        E::Identifier(id) => Some(&id.name),
        E::Index { object, .. } | E::FieldAccess { object, .. } => root(object),
        _ => None,
    }
}
/// The operator an assignment applies to its target, `Assign` for `=`.
pub(in crate::semantic) fn assignment(op: &B) -> Option<B> {
    if *op == B::Assign { Some(B::Assign) } else { op.compound_base() }
}
/// The root local a node may write: an assignment, increment, mutable
/// borrow or method receiver.
fn written(e: &Expression) -> Option<&str> {
    root(match e.kind.as_ref() {
        E::Binary { left, operator, .. } if assignment(operator).is_some() => left,
        E::Reference { is_mutable: true, expression } => expression,
        E::MethodCall { receiver, .. } => receiver,
        _ => return None,
    })
}
/// Every root local that code which runs later or repeatedly may write.
fn writes<'a>(
    blocks: impl IntoIterator<Item = &'a Block>,
    exprs: impl IntoIterator<Item = &'a Expression>,
) -> Set<String> {
    let mut names = Set::default();
    let mut note = |e: &mut Expression| {
        if let Some(n) = written(e) {
            names.insert(n.to_owned());
        }
    };
    for b in blocks {
        crate::parser::visit::expressions_in_block(&mut b.clone(), &mut note);
    }
    for e in exprs {
        crate::parser::visit::expression(&mut e.clone(), &mut note);
    }
    names
}
pub(in crate::semantic) fn pattern_names<'a>(p: &'a Pattern, out: &mut Vec<&'a Identifier>) {
    match &p.kind {
        PatternKind::Identifier(id) | PatternKind::Move(id) => out.push(id),
        PatternKind::Tuple(items) => items.iter().for_each(|x| pattern_names(x, out)),
        PatternKind::Struct { fields, .. } => {
            for f in fields {
                match &f.pattern {
                    Some(x) => pattern_names(x, out),
                    None => out.push(&f.name),
                }
            }
        }
        PatternKind::Enum { data: Some(x), .. } => pattern_names(x, out),
        _ => {}
    }
}

/// The outer entry a binding hides, restored when its scope ends.
pub(super) type Saved =
    Vec<(String, Option<Option<Type>>, Option<Value>, bool, Option<Span>, bool)>;

/// Makes `map` hold `entry` under `name`, or nothing.
fn put<V>(map: &mut Map<String, V>, name: &str, entry: Option<V>) {
    match entry {
        Some(entry) => map.insert(name.to_owned(), entry),
        None => map.remove(name),
    };
}
fn mark(set: &mut Set<String>, name: &str, present: bool) {
    if present {
        set.insert(name.to_owned());
    } else {
        set.remove(name);
    }
}

impl Env {
    pub(super) fn save<'a>(&self, names: impl IntoIterator<Item = &'a Identifier>) -> Saved {
        names
            .into_iter()
            .map(|id| {
                let n = &id.name;
                (
                    n.clone(),
                    self.locals.get(n).cloned(),
                    self.values.get(n).cloned(),
                    self.constants.contains(n),
                    self.declarations.get(n).copied(),
                    self.escaped.contains(n),
                )
            })
            .collect()
    }
    pub(super) fn restore(&mut self, saved: Saved) {
        for (n, local, value, constant, declaration, escaped) in saved.into_iter().rev() {
            put(&mut self.declarations, &n, declaration);
            put(&mut self.locals, &n, local);
            put(&mut self.values, &n, value);
            mark(&mut self.escaped, &n, escaped);
            mark(&mut self.constants, &n, constant);
        }
    }
    /// Bind a local, hiding every fact about an outer entity of that name.
    pub(super) fn bind(&mut self, id: &Identifier, ty: Option<Type>, value: Option<Value>) {
        let n = &id.name;
        self.locals.insert(n.clone(), ty);
        self.declarations.insert(n.clone(), id.span);
        self.escaped.remove(n);
        self.constants.remove(n);
        put(&mut self.values, n, value);
    }
    /// Drop facts about locals that other code may write, and about every
    /// local reachable through an escaped address.
    fn forget(&mut self, names: &Set<String>) {
        self.invalidate_aliases();
        for n in names {
            if !self.constants.contains(n) {
                self.values.remove(n);
            }
        }
    }
    fn merge(&mut self, a: Self, b: Self) {
        if a.diverges {
            *self = b;
            return;
        }
        if b.diverges {
            *self = a;
            return;
        }
        self.escaped.extend(a.escaped);
        self.escaped.extend(b.escaped);
        self.values = a
            .values
            .into_iter()
            .filter(|(k, v)| b.values.get(k).is_some_and(|w| w.key() == v.key()))
            .collect();
    }
    fn invalidate(&mut self, place: &Expression) -> Result<()> {
        if let Some(n) = root(place) {
            if self.constants.contains(n) {
                return fail(place.span, msg::WRITE);
            }
            self.values.remove(n);
        } else {
            self.invalidate_aliases()
        }
        Ok(())
    }
    fn invalidate_aliases(&mut self) {
        self.values.retain(|n, _| !self.escaped.contains(n));
    }
}

impl Engine {
    /// Gives a node of the specialization `tag` an expansion id of its own.
    /// Nodes copied by different macro calls stay apart, and tagging a node
    /// again changes nothing.
    pub(super) fn tag(&mut self, span: &mut Span, tag: u32) {
        let old = span.expansion;
        if tag == 0 || old == tag || self.retagged.contains(&(tag, old)) {
            return;
        }
        span.expansion = if old == 0 {
            tag
        } else if let Some(id) = self.retags.get(&(tag, old)) {
            *id
        } else {
            let id = self.next_expansion();
            self.retags.insert((tag, old), id);
            self.retagged.insert((tag, id));
            id
        };
    }

    /// An expansion id that no macro call or specialization has.
    pub(super) fn next_expansion(&mut self) -> u32 {
        self.generation += 1;
        u32::MAX - self.generation
    }

    fn tag_pattern(&mut self, pattern: &mut Pattern, tag: u32) {
        self.tag(&mut pattern.span, tag);
        match &mut pattern.kind {
            PatternKind::Identifier(id) | PatternKind::Move(id) => {
                self.tag(&mut id.span, tag);
            }
            PatternKind::Tuple(items) => {
                for item in items {
                    self.tag_pattern(item, tag);
                }
            }
            PatternKind::Struct { fields, .. } => {
                for field in fields {
                    self.tag(&mut field.name.span, tag);
                    if let Some(p) = &mut field.pattern {
                        self.tag_pattern(p, tag);
                    }
                }
            }
            PatternKind::Enum { data, .. } => {
                if let Some(p) = data {
                    self.tag_pattern(p, tag);
                }
            }
            PatternKind::Literal(_)
            | PatternKind::Wildcard
            | PatternKind::NegativeInteger(_)
            | PatternKind::Nan
            | PatternKind::Inf { .. }
            | PatternKind::Range { .. } => {}
        }
    }

    // Aggregate expressions need a typed initializer and addressable storage
    // for field access, indexing, borrows and ordinary cleanup.
    pub(super) fn body(&mut self, b: &mut Block, env: &mut Env) -> Result<()> {
        let mut declarations = vec![];
        let mut names = env.constants.iter().collect::<Vec<_>>();
        names.sort();
        for name in names {
            let Some(value) = env.values.get(name) else {
                continue;
            };
            if !matches!(value.ty.kind.as_ref(), K::Array(_) | K::Named(_)) || name.starts_with('$')
            {
                continue;
            }
            if !matches!(value.data, eval::Data::Fields(_)) {
                continue;
            }
            let mut span = b.span;
            self.tag(&mut span, env.expansion);
            // Generated storage is not a source binding the linter may report.
            self.read((span.file, span.start));
            let pattern = Pattern {
                kind: PatternKind::Identifier(Identifier { name: name.clone(), span }),
                span,
            };
            declarations.push(Statement {
                span,
                kind: S::Let(LetStatement {
                    pattern,
                    type_annotation: Some(value.ty.clone()),
                    initializer: Some(value.expr(span)),
                    is_mutable: false,
                    is_static: false,
                    is_volatile: false,
                }),
            });
        }
        self.block(b, env)?;
        b.statements.splice(0..0, declarations);
        Ok(())
    }

    pub(super) fn block(&mut self, b: &mut Block, env: &mut Env) -> Result<()> {
        self.tag(&mut b.span, env.expansion);
        let mut restore = vec![];
        let mut deferred = vec![];
        for st in &mut b.statements {
            self.tag(&mut st.span, env.expansion);
            match &mut st.kind {
                S::Let(l) => restore.extend(self.declare(l, env)?),
                S::Defer(_) => {
                    self.statement(st, env)?;
                    deferred.push(st.clone());
                }
                _ => self.statement(st, env)?,
            }
        }
        env.restore(restore);
        if !deferred.is_empty() {
            // Deferred statements run at scope exit, after every use above.
            let body = Block { statements: deferred, span: b.span };
            env.forget(&writes([&body], []));
        }
        Ok(())
    }
    fn statement(&mut self, st: &mut Statement, env: &mut Env) -> Result<()> {
        self.tag(&mut st.span, env.expansion);
        match &mut st.kind {
            S::Let(l) => {
                self.declare(l, env)?;
            }
            S::Block(b) => self.block(b, env)?,
            S::Expression(x) => {
                self.expression(x, env)?;
            }
            S::Return(x) => {
                if let Some(e) = x {
                    self.expression(e, env)?;
                }
                env.diverges = true;
            }
            S::Break | S::Continue => env.diverges = true,
            S::Defer(st) => {
                let mut later = env.clone();
                later.values.retain(|n, _| later.constants.contains(n));
                self.statement(st, &mut later)?;
                env.escaped.extend(later.escaped);
            }
        }
        Ok(())
    }
    /// Analyze the initializer before hiding outer entries, because it still
    /// names them.
    fn declare(&mut self, l: &mut LetStatement, env: &mut Env) -> Result<Saved> {
        self.tag_pattern(&mut l.pattern, env.expansion);
        if let Some(t) = &mut l.type_annotation {
            self.resolve(t, env)?
        }
        let inferred =
            if let Some(x) = &mut l.initializer { self.expression(x, env)? } else { None };
        let mut names = vec![];
        pattern_names(&l.pattern, &mut names);
        let saved = env.save(names.iter().copied());
        if let PatternKind::Identifier(id) = &l.pattern.kind {
            let value = if l.is_volatile || l.is_static {
                None
            } else {
                l.initializer
                    .as_ref()
                    .and_then(|x| self.eval(x, l.type_annotation.as_ref(), env).ok())
            };
            let t = l
                .type_annotation
                .clone()
                .or(inferred)
                .or_else(|| value.as_ref().map(|v| v.ty.clone()));
            env.bind(id, t, value);
            if l.is_volatile || l.is_static {
                env.escaped.insert(id.name.clone());
            }
        } else {
            for id in names {
                env.bind(id, None, None);
            }
        }
        Ok(saved)
    }
    fn write(&mut self, left: &Expression, op: B, right: &Expression, env: &mut Env) -> Result<()> {
        let Some(name) = root(left) else {
            env.invalidate_aliases();
            return Ok(());
        };
        if env.constants.contains(name) {
            return fail(left.span, msg::WRITE);
        }
        let combined;
        let value = if op == B::Assign {
            right
        } else {
            combined = expr(
                E::Binary {
                    left: Box::new(left.clone()),
                    operator: op,
                    right: Box::new(right.clone()),
                },
                left.span,
            );
            &combined
        };
        match left.kind.as_ref() {
            E::Identifier(_) if env.locals.contains_key(name) && !env.escaped.contains(name) => {
                let t = env.locals.get(name).and_then(Option::as_ref);
                if let Ok(v) = self.eval(value, t, env) {
                    env.values.insert(name.into(), v);
                    return Ok(());
                }
            }
            E::FieldAccess { object, field } if matches!(*object.kind, E::Identifier(_)) => {
                if let Some(mut old) = env.values.get(name).cloned()
                    && let eval::Data::Fields(fields) = &mut old.data
                    && let Some((_, slot)) = fields.iter_mut().find(|(n, _)| *n == field.name)
                {
                    // An unknown field drops out so later reads of it are rejected.
                    if let Ok(v) = self.eval(value, Some(&slot.ty), env) {
                        *slot = v;
                    } else {
                        fields.retain(|(n, _)| *n != field.name);
                    }
                    env.values.insert(name.into(), old);
                    return Ok(());
                }
            }
            _ => {}
        }
        env.invalidate(left)
    }

    pub(super) fn expression(&mut self, x: &mut Expression, env: &mut Env) -> Result<Option<Type>> {
        self.tag(&mut x.span, env.expansion);
        if let Some(seen) = &mut self.captured_writes
            && let Some(n) = written(x)
        {
            seen.push((n.to_owned(), env.declarations.get(n).copied()));
        }
        let s = x.span;
        match x.kind.as_mut() {
            E::Identifier(id) => {
                self.tag(&mut id.span, env.expansion);
                if env.constants.contains(&id.name)
                    && let Some(v) = env.values.get(&id.name)
                {
                    if !matches!(v.data, eval::Data::Fields(_)) || matches!(*v.ty.kind, K::Tuple(_))
                    {
                        *x = v.expr(s);
                    }
                    return Ok(Some(v.ty.clone()));
                }
                if !env.locals.contains_key(&id.name)
                    && let Some(bound) = env.types.get(&id.name)
                {
                    let mut concrete = bound.clone();
                    concrete.span = s;
                    *x.kind = E::TypeName(concrete.clone());
                    return Ok(Some(concrete));
                }
                return Ok(env.locals.get(&id.name).cloned().unwrap_or_else(|| {
                    self.globals.get(&id.name).map(|g| g.item.var_type.clone())
                }));
            }
            E::Literal(_) => return Ok(self.eval(x, None, env).ok().map(|v| v.ty)),
            E::TypeName(t) => {
                self.resolve(t, env)?;
                return Ok(Some(t.clone()));
            }
            E::Reference { expression, is_mutable } => {
                if *is_mutable {
                    env.invalidate(expression)?;
                    if let Some(name) = root(expression) {
                        env.escaped.insert(name.into());
                    }
                }
                let value = self.expression(expression, env)?;
                return Ok(value.map(|inner| {
                    ty(
                        K::Reference(ReferenceType {
                            inner: Box::new(inner),
                            is_mutable: *is_mutable,
                        }),
                        s,
                    )
                }));
            }
            E::Cast { expression, target_type } => {
                self.expression(expression, env)?;
                self.resolve(target_type, env)?;
                return Ok(Some(*target_type.clone()));
            }
            E::Call { function, arguments } => {
                // `T(value)` in an instance is a cast to what `T` stands for.
                if let E::Identifier(id) = function.kind.as_mut()
                    && !env.locals.contains_key(&id.name)
                    && let Some(bound) = env.types.get(&id.name).cloned()
                    && let [operand] = arguments.as_mut_slice()
                {
                    if let K::Primitive(_) = bound.kind.as_ref() {
                        id.name = Resolved::from_ast(&bound).to_string();
                    } else {
                        let from = self.expression(operand, env)?;
                        let resolved = from.as_ref().map(Resolved::from_ast);
                        if resolved == Some(Resolved::from_ast(&bound)) {
                            *x = arguments.remove(0);
                            return Ok(from);
                        }
                        // The type checker knows the operand, and picks the cast.
                        *function.kind = E::TypeName(bound.clone());
                        *x.ty.numeric_cast.borrow_mut() =
                            Some(Box::new(ast::NumericCast::Identity));
                        let total = from.is_some_and(|from| {
                            self.fallible_casts.get(&resolve::owner(&from)) == Some(&false)
                        });
                        return Ok(total.then_some(bound));
                    }
                }
                if !matches!(*function.kind, E::Identifier(_) | E::TypeName(_))
                    || matches!(function.kind.as_ref(), E::Identifier(id) if env.constants.contains(&id.name))
                {
                    self.expression(function, env)?;
                }
                let mut actual = vec![];
                let previous = env.escaped.clone();
                for a in arguments {
                    let t = self.expression(a, env)?;
                    actual.push(Actual::new(a, t));
                }
                let ret = self.call(function, &actual, env)?;
                env.invalidate_aliases();
                // An unresolved generic return can carry a pointer to an argument.
                if ret.as_ref().is_some_and(|t| matches!(*t.kind, K::Primitive(_))) {
                    env.escaped = previous;
                }
                return Ok(ret);
            }
            E::MethodCall { receiver, arguments, method } => {
                let receiver_ty = self.expression(receiver, env)?;
                let mut actual = vec![];
                for a in arguments {
                    let t = self.expression(a, env)?;
                    actual.push(Actual::new(a, t));
                }
                let output = match receiver_ty {
                    Some(t) => self.method(&t, method, &actual, env)?,
                    None => None,
                };
                if let Some(name) = root(receiver)
                    && !env.constants.contains(name)
                {
                    env.values.remove(name);
                }
                env.invalidate_aliases();
                return Ok(output);
            }
            E::Binary { left, operator, right } => {
                if let Some(op) = assignment(operator) {
                    if let Some(n) = root(left)
                        && env.constants.contains(n)
                    {
                        return fail(left.span, msg::WRITE);
                    }
                    self.expression(left, env)?;
                    self.expression(right, env)?;
                    self.write(left, op, right, env)?;
                } else {
                    self.expression(left, env)?;
                    if matches!(operator, B::LogicalAnd | B::LogicalOr) {
                        let before = env.clone();
                        self.expression(right, env)?;
                        env.merge(before, env.clone());
                    } else {
                        self.expression(right, env)?;
                    }
                }
            }
            E::Unary { operand, .. } => {
                self.expression(operand, env)?;
            }
            E::FieldAccess { object, field } => {
                if let Some(t) = self.expression(object, env)? {
                    let k = Resolved::from_ast(&t).strip_refs().canonical_key();
                    let declared = self
                        .fields
                        .get(&k)
                        .and_then(|fs| fs.iter().find(|f| f.name.name == field.name))
                        .map(|f| f.field_type.clone());
                    return Ok(declared.map(|t| self.settled(t, &Env::default())));
                }
            }
            E::Index { object, index } => {
                let container = self.expression(object, env)?;
                self.expression(index, env)?;
                if let Some(t) = container
                    && let K::Array(a) = t.kind.as_ref()
                {
                    return Ok(Some(*a.element_type.clone()));
                }
            }
            E::Slice { object, start, end } => {
                self.expression(object, env)?;
                for e in [start, end].into_iter().flatten() {
                    self.expression(e, env)?;
                }
            }

            E::If { condition, then_branch, else_branch } => {
                self.expression(condition, env)?;
                let known = self.eval(condition, None, env).ok().and_then(|v| v.boolean());
                let (mut a, mut b) = (env.clone(), env.clone());
                self.block(then_branch, &mut a)?;
                if let Some(block) = else_branch {
                    self.block(block, &mut b)?
                }
                match known {
                    Some(true) => *env = a,
                    Some(false) => *env = b,
                    None => env.merge(a, b),
                }
            }
            E::Ternary { condition, then_expr, else_expr } => {
                self.expression(condition, env)?;
                let (mut a, mut b) = (env.clone(), env.clone());
                self.expression(then_expr, &mut a)?;
                self.expression(else_expr, &mut b)?;
                env.merge(a, b);
            }
            E::UnwrapOr { value, fallback } => {
                self.expression(value, env)?;
                let mut other = env.clone();
                self.expression(fallback, &mut other)?;
                env.merge(env.clone(), other);
            }
            E::Block(b) => self.block(b, env)?,
            // A loop keeps only facts that no repeated part can change. The
            // condition's own writes hold on entry to the body; the body's
            // writes are dropped again on exit, since a break can leave them.
            E::While { condition, body } => {
                let repeated = writes([&*body], [&**condition]);
                env.forget(&repeated);
                self.expression(condition, env)?;
                let mut inner = env.clone();
                self.block(body, &mut inner)?;
                env.escaped.extend(inner.escaped);
                env.forget(&writes([&*body], []));
            }
            E::For { init, condition, increment, body } => {
                // The initializer runs once, and its outer effects persist.
                let saved = self.declare(init, env)?;
                env.forget(&writes([&*body], [&**condition, &**increment]));
                self.expression(condition, env)?;
                let mut inner = env.clone();
                self.block(body, &mut inner)?;
                env.escaped.extend(inner.escaped);
                // The increment follows both fallthrough and continue.
                let after_body = writes([&*body], [&**increment]);
                let mut step = env.clone();
                step.forget(&after_body);
                self.expression(increment, &mut step)?;
                env.escaped.extend(step.escaped);
                env.forget(&after_body);
                env.restore(saved);
            }
            E::ForIn { binding, iterable, body, .. } => {
                self.tag(&mut binding.span, env.expansion);
                self.expression(iterable, env)?;
                env.forget(&writes([&*body], []));
                let mut local = env.clone();
                local.bind(binding, None, None);
                self.block(body, &mut local)?;
                env.escaped.extend(local.escaped);
            }
            E::Match { expression, arms } => {
                self.expression(expression, env)?;
                let mut prior = env.clone();
                let mut merged = None;
                for arm in arms {
                    self.tag_pattern(&mut arm.pattern, env.expansion);
                    let mut branch = prior.clone();
                    if let PatternKind::Range { start, end, .. } = &mut arm.pattern.kind {
                        self.expression(start, &mut branch)?;
                        self.expression(end, &mut branch)?;
                        prior.escaped.extend(branch.escaped.clone());
                        prior.forget(&writes([], [start.as_ref(), end.as_ref()]));
                    }
                    let mut names = vec![];
                    pattern_names(&arm.pattern, &mut names);
                    let saved = branch.save(names.iter().copied());
                    for id in names {
                        branch.bind(id, None, None);
                    }
                    if let Some(g) = &mut arm.guard {
                        self.expression(g, &mut branch)?;
                        // A guard that fails has still run, so later arms
                        // see its writes.
                        prior.forget(&writes([], [&*g]));
                    }
                    self.expression(&mut arm.body, &mut branch)?;
                    branch.restore(saved);
                    if let Some(prev) = merged {
                        env.merge(prev, branch);
                        merged = Some(env.clone())
                    } else {
                        merged = Some(branch)
                    }
                }
                if let Some(join) = merged {
                    *env = join
                }
            }
            E::Lambda { parameters, body } => {
                let mut scope = env.clone();
                scope.values.retain(|n, _| scope.constants.contains(n));
                // Inside the body, any outer local of a written name may
                // change through another call.
                scope.escaped.extend(
                    writes([&*body], []).into_iter().filter(|n| env.locals.contains_key(n)),
                );
                for p in parameters {
                    if let Some(t) = &mut p.type_annotation {
                        self.resolve(t, &scope)?
                    }
                    scope.bind(&p.name, p.type_annotation.clone(), None);
                }
                let enclosing = self.captured_writes.replace(vec![]);
                let analyzed = self.block(body, &mut scope);
                let seen =
                    std::mem::replace(&mut self.captured_writes, enclosing).unwrap_or_default();
                analyzed?;
                // Any later call may run the body, so a captured local it
                // writes behaves like a local whose address escaped. A write
                // that resolved to the lambda's own binding is not a capture.
                for (n, declaration) in &seen {
                    if env.locals.contains_key(n) && env.declarations.get(n) == declaration.as_ref()
                    {
                        env.values.remove(n);
                        env.escaped.insert(n.clone());
                    }
                }
                if let Some(outer) = &mut self.captured_writes {
                    outer.extend(seen);
                }
            }
            E::Initializer { items } => {
                for i in items {
                    match i {
                        InitializerItem::Positional(value)
                        | InitializerItem::Field { value, .. } => {
                            self.expression(value, env)?;
                        }
                        InitializerItem::Index { index, value } => {
                            self.expression(index, env)?;
                            self.expression(value, env)?;
                        }
                    }
                }
            }
            E::Tuple(items)
            | E::Array(items)
            | E::EnumVariant { fields: items, .. }
            | E::Asm { inputs: items, .. } => {
                for x in items {
                    self.expression(x, env)?;
                }
            }
            E::StructLiteral { fields, .. } => {
                for f in fields {
                    self.expression(&mut f.value, env)?;
                }
            }
            E::Comptime(e) | E::Move(e) | E::Wait(e) | E::Launch(e) => {
                return self.expression(e, env);
            }
            E::MacroCall { args, .. } => {
                for a in args {
                    match a {
                        MacroArg::Expression(e) => {
                            self.expression(e, env)?;
                        }
                        MacroArg::Type(t) => self.resolve(t, env)?,
                        _ => {}
                    }
                }
            }
        }
        Ok(None)
    }
}
