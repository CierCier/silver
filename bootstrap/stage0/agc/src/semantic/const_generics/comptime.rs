//! Evaluate explicit `comptime` expressions after checking their operands.
//! Unlike inference of a generic argument, this never propagates mutable locals.

use super::*;
use crate::diagnostics::Diagnostic;
use crate::parser::visit::{VisitMut, walk_block_mut, walk_expression_mut, walk_local_mut};

pub(crate) fn fold_comptime(
    program: &mut Program,
    imports: &[ModuleArtifact],
    pointer_size: usize,
    reads: &mut Set<(u32, usize)>,
) -> Vec<Diagnostic> {
    let mut engine = Engine::new(pointer_size);
    for module in imports {
        engine.register_exports(module);
    }
    engine.register_shapes(&program.items);
    let mut folder = Folder {
        engine,
        env: Env::default(),
        saved: vec![],
        errors: vec![],
        reads,
    };
    for item in &mut program.items {
        if !matches!(item.kind, ItemKind::Macro(_)) {
            folder.item(item);
        }
    }
    folder.errors
}

struct Folder<'a> {
    engine: Engine,
    env: Env,
    saved: flow::Saved,
    errors: Vec<Diagnostic>,
    reads: &'a mut Set<(u32, usize)>,
}

impl Folder<'_> {
    fn scoped(&mut self, visit: impl FnOnce(&mut Self)) {
        let outer = self.saved.len();
        visit(self);
        self.env.restore(self.saved.split_off(outer));
    }

    fn bind(&mut self, id: &Identifier, ty: Option<Type>, value: Option<Value>) {
        self.saved.extend(self.env.save([id]));
        self.env.bind(id, ty, value);
    }

    fn bind_pattern(&mut self, pattern: &Pattern) {
        let mut names = vec![];
        flow::pattern_names(pattern, &mut names);
        for id in names {
            self.bind(id, None, None);
        }
    }

    fn fold(&self, e: &mut Expression) -> bool {
        if let Ok(value) = self.engine.eval(e, e.ty.get().as_ref(), &self.env) {
            *e = value.expression(e.span, true);
            return true;
        }
        // Some target layouts are only available to LLVM, after substitution.
        // Keep those queries and built-in operations on them, never a load or call.
        let primitive = |x: &Expression| {
            x.ty.get()
                .is_some_and(|ty| matches!(*ty.kind, K::Primitive(_)))
        };
        match e.kind.as_mut() {
            E::MacroCall { name, .. } => matches!(name.name.as_str(), "size" | "align"),
            E::Literal(_) => true,
            E::Unary {
                operator:
                    UnaryOperator::Plus
                    | UnaryOperator::Minus
                    | UnaryOperator::Not
                    | UnaryOperator::BitwiseNot,
                operand,
            } if primitive(operand) => self.fold(operand),
            E::Binary {
                left,
                operator,
                right,
            } if !operator.is_assignment()
                && !operator.is_range()
                && primitive(left)
                && primitive(right) =>
            {
                self.fold(left) && self.fold(right)
            }
            E::Cast {
                expression,
                target_type,
            } if primitive(expression) && matches!(*target_type.kind, K::Primitive(_)) => {
                self.fold(expression)
            }
            E::Call { arguments, .. } | E::MethodCall { arguments, .. }
                if matches!(
                    e.ty.numeric_cast.borrow().as_deref(),
                    Some(NumericCast::Direct)
                ) =>
            {
                arguments.first_mut().is_some_and(|arg| self.fold(arg))
            }
            _ => false,
        }
    }
}

impl VisitMut for Folder<'_> {
    fn function(
        &mut self,
        _: Option<&Generics>,
        parameters: &mut [Parameter],
        _: Option<&mut Type>,
        body: Option<&mut Block>,
    ) {
        self.scoped(|f| {
            for param in parameters {
                f.bind(&param.name, Some(param.param_type.clone()), None);
            }
            if let Some(body) = body {
                f.block(body);
            }
        });
    }

    fn block(&mut self, block: &mut Block) {
        self.scoped(|f| walk_block_mut(f, block));
    }

    fn local(&mut self, local: &mut LetStatement) {
        walk_local_mut(self, local);
        let PatternKind::Identifier(name) = &local.pattern.kind else {
            return self.bind_pattern(&local.pattern);
        };
        let ty = local
            .type_annotation
            .clone()
            .or_else(|| local.initializer.as_ref().and_then(|init| init.ty.get()));
        let value = local
            .initializer
            .as_ref()
            .filter(|_| !local.is_mutable && !local.is_volatile)
            .and_then(|init| self.engine.eval(init, ty.as_ref(), &self.env).ok());
        self.bind(name, ty, value);
    }

    fn expression(&mut self, e: &mut Expression) {
        match e.kind.as_mut() {
            E::Comptime(inner) => {
                let before = self.errors.len();
                self.expression(inner);
                if self.errors.len() != before {
                    return;
                }
                crate::parser::visit::expression(inner, &mut |x| {
                    if let E::Identifier(id) = x.kind.as_ref()
                        && let Some(at) = self.env.declarations.get(&id.name)
                    {
                        self.reads.insert((at.file, at.start));
                    }
                });
                if self.fold(inner) {
                    *e = (**inner).clone();
                } else {
                    self.errors
                        .push(Diagnostic::error(e.span, messages::COMPTIME_REQUIRED));
                }
            }
            E::For { .. } => self.scoped(|f| walk_expression_mut(f, e)),
            E::ForIn {
                iterable,
                binding,
                body,
                ..
            } => {
                self.expression(iterable);
                self.scoped(|f| {
                    f.bind(binding, None, None);
                    f.block(body);
                });
            }
            E::Lambda { parameters, body } => self.scoped(|f| {
                for p in parameters {
                    f.bind(&p.name, p.type_annotation.clone(), None);
                }
                f.block(body);
            }),
            E::Match { expression, arms } => {
                self.expression(expression);
                for arm in arms {
                    arm.pattern.bounds_mut().for_each(|bound| self.expression(bound));
                    self.scoped(|f| {
                        f.bind_pattern(&arm.pattern);
                        if let Some(guard) = &mut arm.guard {
                            f.expression(guard);
                        }
                        f.expression(&mut arm.body);
                    });
                }
            }
            _ => walk_expression_mut(self, e),
        }
    }
}
