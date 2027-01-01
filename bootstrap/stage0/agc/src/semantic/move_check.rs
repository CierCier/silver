//! Definite-initialization and move checking.
//! `Place` preserves field-level ownership; `TypeProperties`
//! distinguishes implicit Copy from ownership-transferring Move.
use crate::diagnostics::{DiagnosticCode, messages as msg};
use crate::lexer::Span;
use crate::module_artifact::{ExportKind, ModuleArtifact};
use crate::parser::ast;
use crate::parser::visit::{Visit, VisitMut, walk_expression, walk_local, walk_type_mut};
use crate::semantic::move_path::InitState;
use crate::semantic::place::{Place, Projection};
use crate::semantic::typeck::{
    CallSiteKey, MethodCallKey, ResolvedCallable, operator_method_name, unary_operator_method_name,
};
use rustc_hash::{FxHashMap, FxHashSet};

/// One move-check diagnostic; same shape as `typeck::TypeError` with optional
/// secondary note pointing to the earlier move origin.
#[derive(Debug, Clone)]
pub struct MoveError {
    pub code: Option<DiagnosticCode>,
    pub message: String,
    pub span: Span,
    pub note_span: Option<Span>,
    pub note_message: Option<String>,
}

/// Why a value, or a part of it, is empty.
#[derive(Debug, Clone, Copy, PartialEq)]
struct Emptied {
    span: Span,
    reason: &'static str,
    /// Empty on only some of the paths that reach here.
    maybe: bool,
}

/// A part written after its variable was declared without a value.
#[derive(Debug, Clone, PartialEq)]
struct Written {
    place: Place,
    /// Written on only some of the paths that reach here.
    maybe: bool,
    /// Written through a computed index, which stands for the whole array. A
    /// loop that fills an array may run no pass, so this counts on every path.
    computed: bool,
}

/// Per-variable moved-ness of the whole value and of its parts.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct VarState {
    whole: Option<Emptied>,
    /// `whole` is empty because it was declared without a value, not moved.
    /// Its storage is zeroed, so a write to any part of it, or a `&mut`
    /// borrow, makes the value usable.
    unassigned: bool,
    /// Moved-out parts of a live value.
    parts: Vec<(Place, Emptied)>,
    /// A part of it was written after it was declared without a value. Its
    /// other parts keep the zero value of declared storage, so it counts as
    /// assigned even where another path left it untouched.
    zero_filled: bool,
    /// The parts written since then. Arrays of owned elements and types
    /// without a zero value are not zero-filled: every path must write them.
    written: Vec<Written>,
}

impl VarState {
    /// Marks a local declared without a value: empty until it is written.
    fn mark_unassigned(&mut self, span: Span) {
        self.mark_moved(span, msg::NOTE_DECLARED_WITHOUT_VALUE);
        self.unassigned = true;
    }

    /// A write to `place`, directly or through a borrow. An element at a
    /// computed index may be any of them.
    fn assign_part(&mut self, place: &Place) {
        let part = !place.projections.is_empty();
        if self.is_unassigned() || !part {
            if !self.is_unassigned() && !self.zero_filled {
                return;
            }
            *self = VarState { zero_filled: part, ..VarState::default() };
        }
        if !self.zero_filled {
            return;
        }
        let computed = place.projections.iter().any(Projection::is_computed);
        let place = place.before_computed_index();
        match self.written.iter_mut().find(|w| w.place == place && w.computed == computed) {
            Some(written) => written.maybe = false,
            None => self.written.push(Written { place, maybe: false, computed }),
        }
    }

    /// The parts that count as written on every path.
    fn surely_written(&self) -> impl Iterator<Item = &Place> {
        self.written.iter().filter(|w| !w.maybe || w.computed).map(|w| &w.place)
    }

    /// Whether every path that reaches here wrote all of `place`.
    fn wrote(&self, place: &Place) -> bool {
        self.whole.is_none()
            && (!self.zero_filled || self.surely_written().any(|w| w.is_prefix_of(place)))
    }

    /// Whether the value is empty only because it was declared without one.
    fn is_unassigned(&self) -> bool {
        self.whole.is_some() && self.unassigned
    }

    fn mark_moved(&mut self, span: Span, reason: &'static str) {
        *self =
            VarState { whole: Some(Emptied { span, reason, maybe: false }), ..VarState::default() };
    }

    /// Moves out `place`: the whole variable, or the part it names.
    fn empty(&mut self, place: &Place, span: Span, reason: &'static str) {
        if place.projections.is_empty() {
            self.mark_moved(span, reason);
        } else {
            self.mark_place_moved(place, span, reason);
        }
    }

    fn mark_place_moved(&mut self, place: &Place, span: Span, reason: &'static str) {
        if self.whole.is_some() || self.parts.iter().any(|(p, _)| p.is_prefix_of(place)) {
            return;
        }
        self.parts.retain(|(p, _)| !place.is_prefix_of(p));
        let emptied = Emptied { span, reason, maybe: false };
        self.parts.push((place.clone(), emptied));
    }

    /// A write restores `place`, but not the rest of a moved part around it,
    /// nor another element that a computed index may not name. The caller
    /// checks that each index variable in `place` still picks one element.
    fn reinitialize(&mut self, place: &Place) {
        self.parts.retain(|(p, _)| {
            p.local != place.local || !p.projections.starts_with(&place.projections)
        });
    }

    /// The moved part that a use of `place` would read: one holding it, or
    /// else one inside it.
    fn moved_part(&self, place: &Place) -> Option<&(Place, Emptied)> {
        self.parts
            .iter()
            .find(|(p, _)| p.is_prefix_of(place))
            .or_else(|| self.parts.iter().find(|(p, _)| place.is_prefix_of(p)))
    }

    /// The variable `name` got a new value, so an element that it picked
    /// before can no longer be named.
    fn forget_index(&mut self, name: &str) {
        for projection in self.parts.iter_mut().flat_map(|(place, _)| &mut place.projections) {
            if matches!(projection, Projection::Index(Some(index)) if index == name) {
                *projection = Projection::Index(None);
            }
        }
    }

    /// Whether `place` still holds only the zero value of declared storage.
    fn never_wrote(&self, place: &Place) -> bool {
        self.zero_filled && !self.written.iter().any(|w| w.place.overlaps(place))
    }

    fn merge_with(&mut self, other: &VarState) {
        // A path that wrote part of a value declared without one leaves its
        // other parts zeroed, and so does a path that never touched it.
        if self.is_unassigned() && other.whole.is_none() && other.zero_filled {
            *self = other.clone();
            self.written.iter_mut().for_each(|written| written.maybe = true);
            return;
        }
        if other.is_unassigned() && self.whole.is_none() && self.zero_filled {
            self.written.iter_mut().for_each(|written| written.maybe = true);
            return;
        }
        // A part moved on one path is only possibly moved, unless the other
        // path never wrote it.
        if other.whole.is_none() && self.whole.is_none() {
            for (place, emptied) in &mut self.parts {
                emptied.maybe |=
                    !other.parts.iter().any(|(p, _)| p == place) && !other.never_wrote(place);
            }
        }
        for (place, theirs) in &other.parts {
            let maybe = theirs.maybe || (self.whole.is_none() && !self.never_wrote(place));
            match self.parts.iter_mut().find(|(p, _)| p == place) {
                Some((_, mine)) => mine.maybe |= theirs.maybe,
                None => self.parts.push((place.clone(), Emptied { maybe, ..*theirs })),
            }
        }
        let mut written = self.written.clone();
        for mine in &mut written {
            mine.maybe |= !other.wrote(&mine.place);
        }
        for theirs in &other.written {
            if !written.iter().any(|w| w.place == theirs.place && w.computed == theirs.computed) {
                written.push(Written {
                    maybe: theirs.maybe || !self.wrote(&theirs.place),
                    ..theirs.clone()
                });
            }
        }
        self.written = written;
        self.zero_filled |= other.zero_filled;
        match (self.whole, other.whole) {
            (Some(mine), Some(theirs)) => {
                let maybe = mine.maybe || theirs.maybe;
                // Declared without a value only if no empty path was a move, so
                // the join does not depend on the order of its paths.
                let kept = if self.unassigned && !other.unassigned { theirs } else { mine };
                self.unassigned &= other.unassigned;
                self.whole = Some(Emptied { maybe, ..kept });
            }
            (Some(mine), None) => {
                self.whole = Some(Emptied { maybe: true, ..mine });
            }
            (None, Some(theirs)) => {
                self.whole = Some(Emptied { maybe: true, ..theirs });
                self.unassigned = other.unassigned;
            }
            (None, None) => {}
        }
    }
}

/// The diagnostic for a use of `var` while all of it is empty: moved, or never
/// assigned on some path.
fn use_of_empty_value(var: &VarState, emptied: Emptied, name: &str) -> String {
    match (var.unassigned, emptied.maybe) {
        (false, false) => msg::use_of_moved_value(name),
        (false, true) => msg::use_of_possibly_moved_value(name),
        (true, false) => msg::use_of_uninitialized_value(name),
        (true, true) => msg::use_of_possibly_uninitialized_value(name),
    }
}

/// The root variable of a field access and the path of fields below it.
fn expr_root_and_path(expr: &ast::Expression) -> Option<(String, String)> {
    let mut path = Vec::new();
    let mut curr = expr;
    loop {
        match curr.kind.as_ref() {
            ast::ExpressionKind::Identifier(ident) => {
                path.reverse();
                return Some((ident.name.clone(), path.join(".")));
            }
            ast::ExpressionKind::FieldAccess { object, field } => {
                path.push(field.name.clone());
                curr = object;
            }
            _ => return None,
        }
    }
}

/// Whether the place `expr` lies behind a reference: `Some(true)` if every
/// reference on the way to it is a `&mut`, `None` if there is none.
fn borrowed_exclusively(expr: &ast::Expression) -> Option<bool> {
    let (base, indexed) = match expr.kind.as_ref() {
        ast::ExpressionKind::FieldAccess { object, .. } => (object, false),
        ast::ExpressionKind::Index { object, .. } => (object, true),
        ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, operand } => {
            (operand, false)
        }
        _ => return None,
    };
    let outer = borrowed_exclusively(base);
    let ty = base.ty.get()?;
    let (place, borrowed) = match ty.kind.as_ref() {
        ast::TypeKind::Reference(reference) => {
            (reference.inner.as_ref(), Some(reference.is_mutable && outer.unwrap_or(true)))
        }
        _ => (&ty, outer),
    };
    match place.kind.as_ref() {
        ast::TypeKind::Pointer(_) => None,
        // A container has its own rule, `reject_container_element_move`.
        ast::TypeKind::Named(_) if indexed => None,
        _ => borrowed,
    }
}

fn place_from_root_and_path(root: &str, path: &str) -> Place {
    let fields: Vec<&str> = path.split('.').filter(|field| !field.is_empty()).collect();
    Place::from_slice(root, &fields)
}

/// Builds `Place` from expr (`Identifier`/`FieldAccess`/`Index`/`*p`). A
/// computed index is opaque: it may name any element. `*r` and `r.x` name
/// places by the reference `r`, whose state is that of the value it refers to.
fn place_from_expr(expr: &ast::Expression) -> Option<Place> {
    match expr.kind.as_ref() {
        ast::ExpressionKind::Identifier(ident) => Some(Place::new(ident.name.clone())),
        ast::ExpressionKind::FieldAccess { object, field } => {
            let mut base = place_from_expr(object)?;
            base.push_projection(Projection::Field(field.name.clone()));
            Some(base)
        }
        ast::ExpressionKind::Index { object, index } => {
            let mut base = place_from_expr(object)?;
            base.push_projection(match index.kind.as_ref() {
                ast::ExpressionKind::Literal(ast::Literal::Integer(value)) => {
                    usize::try_from(*value)
                        .map_or(Projection::Index(None), Projection::ArrayElement)
                }
                ast::ExpressionKind::Identifier(index) => {
                    Projection::Index(Some(index.name.clone()))
                }
                _ => Projection::Index(None),
            });
            Some(base)
        }
        ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, operand } => {
            place_from_expr(operand)
        }
        _ => None,
    }
}

/// Moved-ness lattice per live variable: tracks status, move site and reason.
type State = FxHashMap<String, VarState>;

/// The parts of a loop that run more than once.
struct LoopParts<'a> {
    /// Runs at the head of every pass.
    condition: Option<&'a ast::Expression>,
    /// What a `for x in` loop binds, with its type.
    item: Option<(&'a ast::Identifier, Option<&'a ast::Type>)>,
    body: &'a ast::Block,
    /// Runs on the paths that reach the next pass: the end of the body and
    /// each `continue`.
    step: Option<&'a ast::Expression>,
}

/// The states that leave an enclosing loop through `break`, and that return
/// to its head through `continue`. `depth` is the scope depth outside the
/// loop body, so an exit runs the defers of the deeper scopes.
#[derive(Default)]
struct LoopFrame {
    depth: usize,
    breaks: Option<State>,
    continues: Option<State>,
}

/// Runs `VarState::forget_index` on every variable.
fn forget_index(state: &mut State, name: &str) {
    state.values_mut().for_each(|var| var.forget_index(name));
}

/// Propagates a write to `name` into outer variables saved in `scopes`,
/// stopping at an inner declaration that shadows `name`.
fn forget_index_in_scopes(scopes: &mut [Vec<ScopeEntry>], name: &str) {
    for scope in scopes.iter_mut().rev() {
        for entry in scope.iter_mut().rev() {
            if entry.0 == name {
                return;
            }
            if let Some(var) = &mut entry.1 {
                var.forget_index(name);
            }
        }
    }
}

/// Joins `other` into `into`: a variable moved on either path is moved.
fn join_state(into: &mut Option<State>, other: &State) {
    match into {
        None => *into = Some(other.clone()),
        Some(into) => {
            join_changed(into, other);
        }
    }
}

/// Joins `other` into `into`'s variables; returns whether any of them changed.
fn join_changed(into: &mut State, other: &State) -> bool {
    let mut changed = false;
    for (name, var) in into.iter_mut() {
        if let Some(theirs) = other.get(name) {
            let before = var.clone();
            var.merge_with(theirs);
            changed |= before != *var;
        }
    }
    changed
}

/// Upper bound on loop passes; the moved-ness lattice is short, so a loop's
/// head state stops changing well before this.
const MAX_LOOP_PASSES: usize = 8;

/// Scope entry: (name, previous state, previous type, previous owner,
/// previous locked type, previously a borrowed payload) so shadowing restores.
type ScopeEntry = (
    String,
    Option<VarState>,
    Option<ast::Type>,
    Option<super::init_plan::OwnerLocalId>,
    Option<ast::Type>,
    bool,
);
/// Facts for move classification.
#[derive(Clone, Debug, Default)]
pub(super) struct Facts {
    opaque_owners: FxHashSet<String>,
    /// Base type names that implement `Drop`.
    drop_owners: FxHashSet<String>,
    /// The types of global variables, by name.
    globals: FxHashMap<String, ast::Type>,
    /// The names of the `const` globals.
    constants: FxHashSet<String>,
    /// For each type with a `clone` method, the positions of the type
    /// arguments that must have one too, for each impl that declares it.
    clones: FxHashMap<String, Vec<Vec<usize>>>,
    /// By-value (`InstanceValue`) overloads of each (owner, method): the
    /// fewest explicit arguments it takes and whether it takes more, through a
    /// bare `...` or a typed rest parameter. A borrowing overload of another
    /// arity must not make its calls consume.
    value_receivers: FxHashMap<(String, String), Vec<(usize, bool)>>,
    /// Whether the overload typeck selected at a method call takes its
    /// receiver by value; it overrides `value_receivers` for that call.
    consuming_calls: FxHashMap<MethodCallKey, bool>,
    /// The callee typeck resolved at each call site, keyed by the call's
    /// span; it tells which arguments bind shared reference parameters.
    resolved_callables: FxHashMap<CallSiteKey, ResolvedCallable>,
    /// The container and element type of each `container[i]` that typeck
    /// resolved through `__index_get`, keyed by the index's span.
    indexed_elements: FxHashMap<CallSiteKey, (ast::Type, ast::Type)>,
    /// The type typeck gave each rvalue whose field is read, keyed by the
    /// rvalue's span: `make()` in `make().leaf`.
    field_rvalue_types: FxHashMap<CallSiteKey, ast::Type>,
    /// The type typeck gave each match scrutinee, keyed by its span. It
    /// types a scrutinee with no root local, such as a call's result.
    scrutinee_types: FxHashMap<super::typeck::ScrutineeKey, ast::Type>,
    /// (function/method name, param index) pairs with a value (non-view) param.
    value_args: FxHashSet<(String, usize)>,
    /// (owner, method, explicit argument index) pairs with value parameters.
    value_method_args: FxHashSet<(String, String, usize)>,
    /// Struct field names and types for known struct types.
    pub(super) struct_fields: FxHashMap<String, StructInfo>,
    /// Payload types of each tuple variant, by (enum, variant).
    pub(super) variant_payloads: FxHashMap<(String, String), Vec<ast::Type>>,
    /// The payload types of each enum's variant whose tag is 0, which zeroed
    /// storage holds.
    zero_variants: FxHashMap<String, Option<Vec<ast::Type>>>,
}

#[derive(Clone, Debug)]
pub(super) struct StructInfo {
    pub(super) generic_params: Vec<String>,
    pub(super) fields: Vec<(String, ast::Type)>,
}

impl Facts {
    pub(super) fn build(program: &ast::Program, imported_modules: &[ModuleArtifact]) -> Facts {
        let mut facts = Facts::default();
        for module in imported_modules {
            facts.add_module(module);
        }
        for item in &program.items {
            facts.add_item(item);
        }
        facts
    }

    fn add_item(&mut self, item: &ast::Item) {
        match &item.kind {
            ast::ItemKind::Struct(strct) => {
                let fields = strct
                    .fields
                    .iter()
                    .map(|f| (f.name.name.clone(), f.field_type.clone()))
                    .collect();
                self.add_fields(&strct.name.name, type_parameters(strct.generics.as_ref()), fields);
            }
            ast::ItemKind::Enum(enumeration) => {
                let name = &enumeration.name.name;
                self.opaque_owners.insert(name.clone());
                let mut next = 0;
                let zero = enumeration.variants.iter().find(|variant| {
                    let value = variant.discriminant.unwrap_or(next);
                    next = value.saturating_add(1);
                    value == 0
                });
                let payload = zero.map(|variant| match &variant.data {
                    ast::EnumVariantData::Unit => Vec::new(),
                    ast::EnumVariantData::Tuple(types) => types.clone(),
                    ast::EnumVariantData::Struct(named) => {
                        named.iter().map(|f| f.field_type.clone()).collect()
                    }
                });
                self.zero_variants.insert(name.clone(), payload);
                let mut fields = Vec::new();
                for variant in &enumeration.variants {
                    match &variant.data {
                        ast::EnumVariantData::Unit => {}
                        ast::EnumVariantData::Tuple(types) => {
                            self.variant_payloads
                                .insert((name.clone(), variant.name.name.clone()), types.clone());
                            fields.extend(
                                types.iter().enumerate().map(|(i, ty)| (i.to_string(), ty.clone())),
                            );
                        }
                        ast::EnumVariantData::Struct(named) => {
                            fields.extend(
                                named.iter().map(|f| (f.name.name.clone(), f.field_type.clone())),
                            );
                        }
                    }
                }
                self.add_fields(name, type_parameters(enumeration.generics.as_ref()), fields);
            }
            ast::ItemKind::Impl(imp) => {
                let owner = Self::owner_key(&imp.self_type);
                if imp
                    .trait_ref
                    .as_ref()
                    .is_some_and(|t| t.path.last().is_some_and(|seg| seg.name == "Drop"))
                {
                    self.drop_owners.insert(owner.clone());
                }
                if imp.items.iter().any(|item| {
                    matches!(item, ast::ImplItemKind::Function(func)
                        if func.name.name == "clone" && func.method_kind != ast::MethodKind::Static)
                }) {
                    self.clones
                        .entry(Self::clone_key(&imp.self_type))
                        .or_default()
                        .push(cloned_arguments(imp));
                }
                for member in &imp.items {
                    if let ast::ImplItemKind::Function(func) = member {
                        if func.method_kind == ast::MethodKind::InstanceValue {
                            // A typed rest parameter takes zero or more
                            // arguments; a bare `...` adds no parameter.
                            let rest =
                                func.parameters.last().is_some_and(|param| param.is_variadic);
                            let fewest =
                                func.parameters.len().saturating_sub(1 + usize::from(rest));
                            self.value_receivers
                                .entry((owner.clone(), func.name.name.clone()))
                                .or_default()
                                .push((fewest, rest || func.is_variadic));
                        }
                        let first_arg = usize::from(func.method_kind != ast::MethodKind::Static);
                        for (i, param) in func.parameters.iter().enumerate().skip(first_arg) {
                            if !Self::is_view_type(&param.param_type) {
                                let argument_index = i - first_arg;
                                self.value_args.insert((func.name.name.clone(), argument_index));
                                self.value_method_args.insert((
                                    owner.clone(),
                                    func.name.name.clone(),
                                    argument_index,
                                ));
                            }
                        }
                    }
                }
            }
            ast::ItemKind::GlobalVariable(global) => {
                self.globals.insert(global.name.name.clone(), global.var_type.clone());
                if !global.is_mutable {
                    self.constants.insert(global.name.name.clone());
                }
            }
            ast::ItemKind::Function(func) => {
                for (i, param) in func.parameters.iter().enumerate() {
                    if !Self::is_view_type(&param.param_type) {
                        self.value_args.insert((func.name.name.clone(), i));
                    }
                }
            }
            _ => {}
        }
    }

    fn add_fields(
        &mut self,
        name: &str,
        generic_params: Vec<String>,
        fields: Vec<(String, ast::Type)>,
    ) {
        self.struct_fields.insert(name.to_string(), StructInfo { generic_params, fields });
    }

    fn add_module(&mut self, module: &ModuleArtifact) {
        let parse = |key: &str| crate::module_artifact::ast_type_from_canonical_key(key).ok();
        let base_name = |owner: &str| owner.split('<').next().unwrap_or(owner).to_string();
        for export in module.link_exports() {
            match export.kind {
                ExportKind::Struct => {
                    let fields = export
                        .fields
                        .iter()
                        .filter_map(|field| {
                            parse(&field.type_key).map(|ty| (field.name.clone(), ty))
                        })
                        .collect();
                    self.add_fields(&export.name, export.type_params.clone(), fields);
                }
                ExportKind::Enum => {
                    self.opaque_owners.insert(export.name.clone());
                    let zero = export.enum_variants.iter().find(|variant| variant.value == 0);
                    let payload = zero.map(|variant| {
                        let named = variant.payload_fields.iter().map(|field| &field.type_key);
                        variant
                            .payload_types
                            .iter()
                            .chain(named)
                            .filter_map(|key| parse(key))
                            .collect()
                    });
                    self.zero_variants.insert(export.name.clone(), payload);
                    let mut fields = Vec::new();
                    for variant in &export.enum_variants {
                        let payloads: Option<Vec<ast::Type>> =
                            variant.payload_types.iter().map(|key| parse(key)).collect();
                        if let Some(payloads) = payloads.filter(|payloads| !payloads.is_empty()) {
                            self.variant_payloads
                                .insert((export.name.clone(), variant.name.clone()), payloads);
                        }
                        fields.extend(
                            variant
                                .payload_types
                                .iter()
                                .enumerate()
                                .filter_map(|(i, key)| parse(key).map(|ty| (i.to_string(), ty))),
                        );
                        fields.extend(variant.payload_fields.iter().filter_map(|field| {
                            parse(&field.type_key).map(|ty| (field.name.clone(), ty))
                        }));
                    }
                    self.add_fields(&export.name, export.type_params.clone(), fields);
                }
                ExportKind::Constant => {
                    self.constants.insert(export.name.clone());
                }
                ExportKind::Global => {
                    if let Some(ty) = parse(&export.signature) {
                        self.globals.insert(export.name.clone(), ty);
                    }
                }
                ExportKind::Function => {
                    let method = export.name.split_once("::");
                    if export.impl_trait.as_deref() == Some("Drop")
                        && let Some((owner, _)) = method
                    {
                        self.drop_owners.insert(base_name(owner));
                    }
                    let Ok(ty) = crate::types::Type::from_canonical_key(&export.signature) else {
                        continue;
                    };
                    let ast::TypeKind::Function(function) = ty.to_ast().kind.as_ref().clone()
                    else {
                        continue;
                    };
                    if let Some((owner, method)) = method
                        && !crate::mangling::is_cast_method(method)
                    {
                        let owner = base_name(owner);
                        if method == "clone" {
                            self.clones.entry(owner.clone()).or_default().push(Vec::new());
                        }
                        if function
                            .parameters
                            .first()
                            .is_some_and(|receiver| !Self::is_view_type(receiver))
                        {
                            self.value_receivers
                                .entry((owner.clone(), method.to_string()))
                                .or_default()
                                .push((function.parameters.len() - 1, export.is_variadic));
                        }
                        for (i, param) in function.parameters.iter().enumerate().skip(1) {
                            if !Self::is_view_type(param) {
                                self.value_args.insert((method.to_string(), i - 1));
                                self.value_method_args.insert((
                                    owner.clone(),
                                    method.to_string(),
                                    i - 1,
                                ));
                            }
                        }
                    } else {
                        for (i, param) in function.parameters.iter().enumerate() {
                            if !Self::is_view_type(param) {
                                self.value_args.insert((export.name.clone(), i));
                            }
                        }
                    }
                }
                _ => {}
            }
        }

        // Generic impl exports are represented by source templates because a
        // method signature alone cannot identify their generic owner.
        module.template_items().iter().for_each(|item| self.add_item(item));
    }

    /// Pointer/reference types are views and are never consumed by value.
    /// A parameter of a view type borrows its argument. A `Slice` parameter
    /// views a `Vec` or array argument, which keeps its owner.
    fn is_view_type(ty: &ast::Type) -> bool {
        match ty.kind.as_ref() {
            ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_) | ast::TypeKind::Slice(_) => {
                true
            }
            ast::TypeKind::Named(named) => named.path.last().is_some_and(|seg| seg.name == "Slice"),
            _ => false,
        }
    }

    /// Base type name for matching impl owners (generics stripped).
    fn owner_key(ty: &ast::Type) -> String {
        match ty.kind.as_ref() {
            ast::TypeKind::Named(named) => {
                named.path.last().map(|seg| seg.name.clone()).unwrap_or_default()
            }
            _ => String::new(),
        }
    }

    /// Names the type `ty` in `clones`.
    fn clone_key(ty: &ast::Type) -> String {
        match ty.kind.as_ref() {
            ast::TypeKind::Primitive(_) => crate::types::Type::from_ast(ty).to_string(),
            _ => Self::owner_key(ty),
        }
    }

    /// Whether `x.clone()` works for an `x` of type `ty`.
    fn has_clone(&self, ty: &ast::Type) -> bool {
        let arguments = match ty.kind.as_ref() {
            ast::TypeKind::Named(named) => named.generics.as_deref().unwrap_or_default(),
            _ => &[],
        };
        self.clones.get(&Self::clone_key(ty)).is_some_and(|impls| {
            impls.iter().any(|needed| {
                needed.iter().all(|&index| {
                    arguments.get(index).is_none_or(|argument| self.has_clone(argument))
                })
            })
        })
    }

    /// Whether zero bytes are a value of `ty`. No reference is null, and an enum
    /// needs a variant for them. A struct in `enclosing` contains itself and has
    /// no size.
    fn has_zero_value(&self, ty: &ast::Type, enclosing: &mut Vec<String>) -> bool {
        match ty.kind.as_ref() {
            ast::TypeKind::Reference(_) => false,
            ast::TypeKind::Array(array) => {
                array.size == 0 || self.has_zero_value(&array.element_type, enclosing)
            }
            ast::TypeKind::Tuple(types) => {
                types.iter().all(|ty| self.has_zero_value(ty, enclosing))
            }
            ast::TypeKind::Named(_) => {
                let owner = Self::owner_key(ty);
                let zero = self.zero_variants.get(&owner);
                let Some(info) =
                    self.struct_fields.get(&owner).filter(|_| !enclosing.contains(&owner))
                else {
                    return true;
                };
                let stored: Vec<&ast::Type> = match zero {
                    None => info.fields.iter().map(|(_, field)| field).collect(),
                    Some(None) => return false,
                    Some(Some(payload)) => payload.iter().collect(),
                };
                let substitutions = MoveChecker::generic_substitutions(ty, info);
                enclosing.push(owner);
                let zero = stored.into_iter().all(|ty| {
                    self.has_zero_value(
                        &MoveChecker::substitute_type(ty, &substitutions),
                        enclosing,
                    )
                });
                enclosing.pop();
                zero
            }
            _ => true,
        }
    }

    /// Whether a value of type `ty` has to be moved (`own.copy`): it owns something, or
    /// it holds a `&mut`. A `&mut` by itself is borrowed again instead.
    pub(super) fn is_tracked(&self, ty: &ast::Type) -> bool {
        self.owns(ty)
            || self.has_part(ty, &|part| self.is_tracked(part) || is_mutable_reference(part))
    }

    /// Whether `ty` is a `Drop` type or a `Task`, or has one in it.
    fn owns(&self, ty: &ast::Type) -> bool {
        let is_task = matches!(ty.kind.as_ref(), ast::TypeKind::Named(named)
            if named.path.len() == 1 && named.path[0].name == "Task");
        is_task
            || self.drop_owners.contains(&Facts::owner_key(ty))
            || self.has_part(ty, &|part| self.owns(part))
    }

    /// Whether `matches` holds for an element, a field or a payload of `ty`.
    fn has_part(&self, ty: &ast::Type, matches: &dyn Fn(&ast::Type) -> bool) -> bool {
        match ty.kind.as_ref() {
            ast::TypeKind::Array(array) => matches(&array.element_type),
            ast::TypeKind::Tuple(types) => types.iter().any(matches),
            ast::TypeKind::Named(_) => {
                self.struct_fields.get(&Facts::owner_key(ty)).is_some_and(|info| {
                    let substitutions = MoveChecker::generic_substitutions(ty, info);
                    info.fields.iter().any(|(_, field)| {
                        matches(&MoveChecker::substitute_type(field, &substitutions))
                    })
                })
            }
            _ => false,
        }
    }
}

fn is_mutable_reference(ty: &ast::Type) -> bool {
    matches!(ty.kind.as_ref(), ast::TypeKind::Reference(reference) if reference.is_mutable)
}

/// The positions of the arguments of `imp`'s type that a `Clone` bound covers.
fn cloned_arguments(imp: &ast::ImplItem) -> Vec<usize> {
    let ast::TypeKind::Named(named) = imp.self_type.kind.as_ref() else {
        return Vec::new();
    };
    let bounded = |name: &str| {
        imp.generics.iter().flat_map(|generics| &generics.params).any(|param| {
            matches!(param, ast::GenericParam::Type(param) if param.name.name == name
            && param.bounds.iter().any(|bound| {
                bound.trait_ref.path.last().is_some_and(|segment| segment.name == "Clone")
            }))
        })
    };
    let arguments = named.generics.as_deref().unwrap_or_default();
    let positions = arguments.iter().enumerate();
    positions
        .filter(|(_, argument)| bounded(&Facts::owner_key(argument)))
        .map(|(index, _)| index)
        .collect()
}

/// The names of the type parameters among `generics`.
fn type_parameters(generics: Option<&ast::Generics>) -> Vec<String> {
    let params = generics.map(|generics| generics.params.as_slice()).unwrap_or_default();
    params
        .iter()
        .filter_map(|param| match param {
            ast::GenericParam::Type(param) => Some(param.name.name.clone()),
            ast::GenericParam::Const { .. } => None,
        })
        .collect()
}

pub(super) fn is_noreturn_call(expr: &ast::Expression) -> bool {
    if let ast::ExpressionKind::Call { function, .. } = expr.kind.as_ref()
        && let ast::ExpressionKind::Identifier(id) = function.kind.as_ref()
    {
        return matches!(
            id.name.as_str(),
            "abort"
                | "silver_rt_abort"
                | "exit"
                | "sys_exit"
                | "sys_exit_group"
                | "__optional_abort"
                | "__result_abort"
                | "__silver_assert_failed"
        );
    }
    false
}

/// Whether `expr` calls a function that never returns. A local or parameter
/// of that name, such as a callback, shadows it.
fn never_returns(expr: &ast::Expression, locals: &FxHashMap<String, ast::Type>) -> bool {
    is_noreturn_call(expr)
        && !matches!(expr.kind.as_ref(), ast::ExpressionKind::Call { function, .. }
            if matches!(function.kind.as_ref(), ast::ExpressionKind::Identifier(id)
                if locals.contains_key(&id.name)))
}

/// True if control never falls through `stmt` (return / break / continue).
fn statement_terminates(stmt: &ast::Statement, locals: &FxHashMap<String, ast::Type>) -> bool {
    match &stmt.kind {
        ast::StatementKind::Return(_)
        | ast::StatementKind::Break
        | ast::StatementKind::Continue => true,
        ast::StatementKind::Block(block) => block_terminates(block, locals),
        ast::StatementKind::Expression(expr) => expression_terminates(expr, locals),
        _ => false,
    }
}

fn block_terminates(block: &ast::Block, locals: &FxHashMap<String, ast::Type>) -> bool {
    block.statements.iter().any(|statement| statement_terminates(statement, locals))
}

fn expression_terminates(expr: &ast::Expression, locals: &FxHashMap<String, ast::Type>) -> bool {
    match expr.kind.as_ref() {
        ast::ExpressionKind::Block(block) => block_terminates(block, locals),
        ast::ExpressionKind::If { then_branch, else_branch, .. } => {
            block_terminates(then_branch, locals)
                && else_branch.as_ref().is_some_and(|branch| block_terminates(branch, locals))
        }
        ast::ExpressionKind::Match { arms, .. } => {
            arms.iter().all(|arm| expression_terminates(&arm.body, locals))
        }
        // Loops may exit through their condition, so post-loop code is
        // reachable even when the body returns.
        _ => never_returns(expr, locals),
    }
}

/// Replaces a struct's type parameters in one of its field types. Slice,
/// function and applied generic types are left as written.
struct Substitute<'a>(&'a FxHashMap<String, ast::Type>);

impl VisitMut for Substitute<'_> {
    fn ty(&mut self, ty: &mut ast::Type) {
        let parameter = match ty.kind.as_ref() {
            ast::TypeKind::Named(named)
                if named.path.len() == 1 && named.generics.iter().all(Vec::is_empty) =>
            {
                Some(&named.path[0].name)
            }
            ast::TypeKind::Generic(generic) if generic.args.is_empty() => Some(&generic.name.name),
            ast::TypeKind::Generic(_) | ast::TypeKind::Slice(_) | ast::TypeKind::Function(_) => {
                return;
            }
            _ => None,
        };
        match parameter.and_then(|name| self.0.get(name)) {
            Some(argument) => *ty = argument.clone(),
            None => walk_type_mut(self, ty),
        }
    }
}

pub struct MoveReport {
    pub errors: Vec<MoveError>,
    pub init_plan: super::init_plan::ProgramInitPlan,
}

/// `consuming_calls` is typeck's receiver mode per method call; a call typeck
/// did not record falls back to the declared methods' arities.
/// `indexed_elements` is typeck's element type for each user-defined index.
/// `field_rvalue_types` is typeck's type for each rvalue whose field is read.
/// `scrutinee_types` is typeck's type for each match scrutinee.
pub fn analyze_program_with_imports(
    program: &ast::Program,
    imported_modules: &[ModuleArtifact],
    consuming_calls: &FxHashMap<MethodCallKey, bool>,
    indexed_elements: &FxHashMap<CallSiteKey, (ast::Type, ast::Type)>,
    field_rvalue_types: &FxHashMap<CallSiteKey, ast::Type>,
    scrutinee_types: &FxHashMap<super::typeck::ScrutineeKey, ast::Type>,
    resolved_callables: &FxHashMap<CallSiteKey, ResolvedCallable>,
) -> MoveReport {
    let mut facts = Facts::build(program, imported_modules);
    facts.consuming_calls = consuming_calls.clone();
    facts.resolved_callables = resolved_callables.clone();
    facts.indexed_elements = indexed_elements.clone();
    facts.field_rvalue_types = field_rvalue_types.clone();
    facts.scrutinee_types = scrutinee_types.clone();
    let mut checker = MoveChecker {
        layouts: OwnerLayouts(facts.clone()),
        facts,
        errors: Vec::new(),
        functions: FxHashMap::default(),
        current_plan: super::init_plan::FunctionInitPlan::default(),
        current_function: None,
        owner_bindings: FxHashMap::default(),
        locked_bindings: FxHashMap::default(),
        borrowed_payloads: FxHashSet::default(),
        cast_operand: None,
        destroys_enum: false,
        unstable_indexes: FxHashSet::default(),
        captured_moves: CapturedMoves::default(),
        loops: Vec::new(),
        defers: Vec::new(),
        bare_moves: FxHashMap::default(),
    };
    for item in &program.items {
        checker.errors.extend(super::assigned_value::AssignedValues::check(&checker.facts, item));
        match &item.kind {
            ast::ItemKind::GlobalVariable(global) => match &global.initializer {
                Some(initializer) => checker.check_constant(initializer, &global.var_type),
                None if checker.facts.has_zero_value(&global.var_type, &mut Vec::new()) => {}
                None => {
                    let ty = crate::types::Type::from_ast(&global.var_type);
                    checker
                        .error(msg::needs_an_initializer(&global.name.name, &ty), global.name.span);
                }
            },
            ast::ItemKind::Function(func) => {
                checker.check_function(&func.parameters, func.return_type.as_ref(), &func.body);
            }
            ast::ItemKind::Impl(imp) => {
                checker.destroys_enum = imp
                    .trait_ref
                    .as_ref()
                    .is_some_and(|t| t.path.last().is_some_and(|segment| segment.name == "Drop"));
                for member in &imp.items {
                    match member {
                        ast::ImplItemKind::Function(func) => {
                            checker.check_function(
                                &func.parameters,
                                func.return_type.as_ref(),
                                &func.body,
                            );
                        }
                        ast::ImplItemKind::Cast(cast) => {
                            let operand = cast
                                .parameters
                                .first()
                                .filter(|operand| !Facts::is_view_type(&operand.param_type));
                            checker.cast_operand = operand.map(|operand| operand.name.name.clone());
                            checker.check_function(
                                &cast.parameters,
                                Some(&cast.target_type),
                                &cast.body,
                            );
                            checker.cast_operand = None;
                            checker.borrowed_payloads.clear();
                        }
                        ast::ImplItemKind::AssociatedType(_) => {}
                    }
                }
            }
            _ => {}
        }
    }
    MoveReport {
        errors: checker.errors,
        init_plan: super::init_plan::ProgramInitPlan {
            functions: checker.functions,
            layouts: checker.layouts,
        },
    }
}

struct MoveChecker {
    facts: Facts,
    errors: Vec<MoveError>,
    layouts: OwnerLayouts,
    functions: FxHashMap<super::init_plan::FunctionId, super::init_plan::FunctionInitPlan>,
    current_plan: super::init_plan::FunctionInitPlan,
    /// The function being checked, to read its own `scrutinee_types`.
    current_function: Option<super::init_plan::FunctionId>,
    owner_bindings: FxHashMap<String, super::init_plan::OwnerLocalId>,
    /// Owning payload bindings of a match on a lock block's value, with their
    /// types: the Mutex still owns what they name.
    locked_bindings: FxHashMap<String, ast::Type>,
    /// Payload bindings of the enclosing match arms that borrow their
    /// payload: the matched enum still owns it.
    borrowed_payloads: FxHashSet<String>,
    /// The parameter of the user-defined cast being checked. The value stays
    /// with its owner, so it is in `borrowed_payloads` too.
    cast_operand: Option<String>,
    /// The body may be the `drop` of an enum, which destroys the payload itself.
    destroys_enum: bool,
    /// Variables of the function being checked that can change where no
    /// assignment shows it. See `UnstableIndexes`.
    unstable_indexes: FxHashSet<String>,
    captured_moves: CapturedMoves,
    /// Enclosing loops of the statement being checked, innermost last.
    loops: Vec<LoopFrame>,
    /// Registered `defer` statements with the scope depth that owns them.
    defers: Vec<(usize, ast::Statement)>,
    /// Values handed over without `move`, by where, with their error's index.
    /// A later use of the emptied place changes the fix the error suggests.
    bare_moves: FxHashMap<Span, BareMove>,
}

/// What an item of an initializer fills.
enum Part<'a> {
    Field(&'a str),
    Position(usize),
}

struct BareMove {
    error: usize,
    name: String,
    ty: Option<ast::Type>,
}

/// Layout completion belongs to the semantic ownership boundary. All required
/// fields participate, including Copy scalars read by a parent's destructor.
#[derive(Clone, Debug, Default)]
pub(crate) struct OwnerLayouts(Facts);

impl OwnerLayouts {
    /// Whether an array's elements get their own owner nodes. An array whose
    /// elements own nothing is one initialization unit: its elements can never
    /// be moved out, and per-element nodes would make every declaration and
    /// transition linear in the array length. Its elements carry no owner
    /// state, so only whole-array writes and moves change the array's state.
    pub(crate) fn tracks_elements(&self, array: &ast::ArrayType) -> bool {
        self.0.is_tracked(&array.element_type)
    }

    pub(crate) fn analyze_body(
        &self,
        parameters: &[ast::Parameter],
        return_type: Option<&ast::Type>,
        body: &ast::Block,
    ) -> Result<super::init_plan::FunctionInitPlan, String> {
        let mut checker = MoveChecker {
            facts: self.0.clone(),
            errors: Vec::new(),
            layouts: self.clone(),
            functions: FxHashMap::default(),
            current_plan: Default::default(),
            owner_bindings: FxHashMap::default(),
            locked_bindings: FxHashMap::default(),
            borrowed_payloads: FxHashSet::default(),
            cast_operand: None,
            // An instance of a generic body does not say what it implements.
            destroys_enum: true,
            unstable_indexes: FxHashSet::default(),
            captured_moves: CapturedMoves::default(),
            loops: Vec::new(),
            defers: Vec::new(),
            bare_moves: FxHashMap::default(),
            current_function: None,
        };
        checker.errors = super::assigned_value::AssignedValues::check_body(&self.0, body);
        checker.check_function(parameters, return_type, body);
        if let Some(error) = checker.errors.first() {
            return Err(error.message.clone());
        }
        Ok(checker
            .functions
            .remove(&super::init_plan::FunctionId::for_body(parameters, return_type, body))
            .expect("analyzed function plan"))
    }
    pub(crate) fn owner(
        &self,
        id: super::init_plan::OwnerLocalId,
        ty: &ast::Type,
        initialized: bool,
    ) -> Result<super::init_plan::OwnerLocalPlan, super::init_plan::InitPlanError> {
        use super::init_plan::MAX_OWNER_NODES as MAX_NODES;
        use super::init_plan::{InitNodePlan, InitPlanError, LayoutProjection, OwnerLocalPlan};
        let state = if initialized { InitState::Initialized } else { InitState::Uninitialized };
        let mut nodes = vec![InitNodePlan {
            place: Place::new(&id.name),
            ty: ty.clone(),
            parent: None,
            first_child: 0,
            child_count: 0,
            initial_state: state,
            projection: None,
        }];
        let mut index = 0;
        while index < nodes.len() {
            let node_ty = nodes[index].ty.clone();
            let mut parent = nodes[index].parent;
            while let Some(p) = parent {
                if crate::types::Type::from_ast(&nodes[p].ty).canonical_key()
                    == crate::types::Type::from_ast(&node_ty).canonical_key()
                {
                    return Err(InitPlanError::RecursiveLayout);
                }
                parent = nodes[p].parent;
            }
            let children: Vec<(Projection, LayoutProjection, ast::Type)> = match node_ty
                .kind
                .as_ref()
            {
                ast::TypeKind::Tuple(types) => types
                    .iter()
                    .enumerate()
                    .map(|(i, t)| {
                        (Projection::TupleField(i), LayoutProjection::Field(i as u32), t.clone())
                    })
                    .collect(),
                ast::TypeKind::Array(array) if self.tracks_elements(array) => {
                    if array.size as usize > MAX_NODES {
                        return Err(InitPlanError::TooManyNodes);
                    }
                    (0..array.size)
                        .map(|i| {
                            (
                                Projection::ArrayElement(i as usize),
                                LayoutProjection::Element(i as u32),
                                (*array.element_type).clone(),
                            )
                        })
                        .collect()
                }
                ast::TypeKind::Named(_)
                    if !self.0.opaque_owners.contains(&Facts::owner_key(&node_ty)) =>
                {
                    self.0
                        .struct_fields
                        .get(&Facts::owner_key(&node_ty))
                        .map(|info| {
                            let substitutions = MoveChecker::generic_substitutions(&node_ty, info);
                            info.fields
                                .iter()
                                .enumerate()
                                .map(|(i, (name, t))| {
                                    (
                                        Projection::Field(name.clone()),
                                        LayoutProjection::Field(i as u32),
                                        MoveChecker::substitute_type(t, &substitutions),
                                    )
                                })
                                .collect()
                        })
                        .unwrap_or_default()
                }
                _ => Vec::new(),
            };
            if nodes.len().checked_add(children.len()).is_none_or(|n| n > MAX_NODES) {
                return Err(InitPlanError::TooManyNodes);
            }
            nodes[index].first_child = nodes.len();
            nodes[index].child_count = children.len() as u32;
            for (projection, layout, child_ty) in children {
                let mut place = nodes[index].place.clone();
                place.push_projection(projection);
                nodes.push(InitNodePlan {
                    place,
                    ty: child_ty,
                    parent: Some(index),
                    first_child: 0,
                    child_count: 0,
                    initial_state: state,
                    projection: Some(layout),
                });
            }
            index += 1;
        }
        let plan =
            OwnerLocalPlan { id, ty: ty.clone(), nodes, initialized_at_declaration: initialized };
        plan.validate()?;
        Ok(plan)
    }
}

impl MoveChecker {
    fn reject_partial_move_from_drop_ancestor(
        &mut self,
        root_name: &str,
        path: &str,
        span: Span,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> bool {
        let Some((place, owner)) = self.partial_move_from_drop_ancestor(root_name, path, var_types)
        else {
            return false;
        };
        self.errors.push(MoveError {
            code: None,
            message: msg::cannot_move_field_out_of_drop_type(&place, &owner),
            span,
            note_span: None,
            note_message: None,
        });
        true
    }

    /// True when the method call at `call` selects a by-value overload, so it
    /// consumes `receiver`. Without typeck's choice, any by-value overload
    /// that accepts `argument_count` arguments counts.
    fn consuming_receiver(
        &self,
        call: Span,
        receiver: &ast::Expression,
        method: &str,
        argument_count: usize,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> bool {
        // A method defined on a raw pointer (such as `impl D* { i32 read(self) }`)
        // copies the pointer itself rather than consuming the pointee.
        if self
            .parameter_type(call, 0, receiver, None)
            .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Pointer(_)))
        {
            return false;
        }
        let key = ((call.file, call.start, call.end, call.expansion), method.to_string());
        if let Some(&consumes) = self.facts.consuming_calls.get(&key) {
            return consumes;
        }
        let Some(ty) = self.receiver_type(receiver, var_types) else {
            return false;
        };
        self.facts.value_receivers.get(&(Facts::owner_key(&ty), method.to_string())).is_some_and(
            |overloads| {
                overloads.iter().any(|&(fewest, more)| {
                    argument_count == fewest || (more && argument_count > fewest)
                })
            },
        )
    }

    /// Whether `expr`, an operator, calls a `method` that takes its first operand
    /// by value.
    fn consumes_operand(&self, expr: &ast::Expression, method: Option<&str>) -> bool {
        let span = expr.span;
        method.is_some_and(|method| {
            let key = ((span.file, span.start, span.end, span.expansion), method.to_string());
            self.facts.consuming_calls.get(&key).copied().unwrap_or(false)
        })
    }

    /// Moves an operand that the method of an operator takes by value.
    fn consume_operand(
        &mut self,
        operand: &ast::Expression,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        self.reject_reference_move(operand, false);
        self.reject_global_move(operand, state, var_types);
        self.move_value_argument(
            operand,
            msg::NOTE_VALUE_CONSUMED_BY_METHOD,
            state,
            scopes,
            var_types,
        );
    }

    fn is_value_call_argument(
        &self,
        function: &ast::Expression,
        function_name: Option<&str>,
        index: usize,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> bool {
        if let ast::ExpressionKind::Identifier(ident) = function.kind.as_ref()
            && let Some(ty) = var_types.get(&ident.name)
        {
            let function_type = match ty.kind.as_ref() {
                ast::TypeKind::Function(function) => Some(function),
                ast::TypeKind::Pointer(pointer) => match pointer.inner.kind.as_ref() {
                    ast::TypeKind::Function(function) => Some(function),
                    _ => None,
                },
                _ => None,
            };
            return function_type
                .and_then(|function| function.parameters.get(index))
                .is_some_and(|parameter| !Facts::is_view_type(parameter));
        }
        function_name.is_some_and(|name| self.facts.value_args.contains(&(name.to_string(), index)))
    }

    /// Whether storing `value` in a `target` converts it, as in
    /// `Slice<i64> view = items`.
    /// A conversion reads its operand, which keeps its owner.
    fn is_converted(&self, value: &ast::Expression, target: Option<&ast::Type>) -> bool {
        let (Some(source), Some(target)) = (value.ty.get(), target) else {
            return false;
        };
        self.facts.is_tracked(&source) && !self.facts.is_tracked(target)
    }

    /// Whether `call`, to `name`, builds that variant of an enum and so takes
    /// its payload `index` by value.
    fn takes_payload(&self, call: &ast::Expression, name: &str, index: usize) -> bool {
        let span = call.span;
        // A constructor resolves to no callable, unlike a function or method.
        if self.facts.resolved_callables.contains_key(&(
            span.file,
            span.start,
            span.end,
            span.expansion,
        )) {
            return false;
        }
        call.ty.get().is_some_and(|ty| {
            self.payload_types(&ty, name).is_some_and(|payloads| index < payloads.len())
        })
    }

    /// The payload types of `variant`, a tuple variant of the enum type `ty`.
    fn payload_types(&self, ty: &ast::Type, variant: &str) -> Option<Vec<ast::Type>> {
        let owner = Facts::owner_key(ty);
        let payloads = self.facts.variant_payloads.get(&(owner.clone(), variant.to_string()))?;
        let info = self.facts.struct_fields.get(&owner);
        let substitutions =
            info.map(|info| Self::generic_substitutions(ty, info)).unwrap_or_default();
        Some(
            payloads.iter().map(|payload| Self::substitute_type(payload, &substitutions)).collect(),
        )
    }

    fn method_has_value_argument(
        &self,
        receiver: &ast::Expression,
        method: &str,
        index: usize,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> bool {
        let owner = self.named_type(receiver, var_types).or_else(|| {
            let ty = self.receiver_type(receiver, var_types).or_else(|| receiver.ty.get())?;
            Some(Facts::owner_key(Self::strip_view(&ty)))
        });
        owner.is_some_and(|owner| {
            self.facts.value_method_args.contains(&(owner, method.to_string(), index))
        })
    }

    /// The type that `receiver` names, as in `Sink.make(value)`: such a call
    /// has no receiver argument.
    fn named_type(
        &self,
        receiver: &ast::Expression,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> Option<String> {
        match receiver.kind.as_ref() {
            ast::ExpressionKind::TypeName(ty) => Some(Facts::owner_key(ty)),
            // Typeck gives a type's name that type.
            ast::ExpressionKind::Identifier(name)
                if self.receiver_type(receiver, var_types).is_none()
                    && receiver.ty.get().is_none_or(|ty| Facts::owner_key(&ty) == name.name) =>
            {
                Some(name.name.clone())
            }
            _ => None,
        }
    }

    /// The type `ty` refers or points to, or `ty` itself.
    fn strip_view(ty: &ast::Type) -> &ast::Type {
        match ty.kind.as_ref() {
            ast::TypeKind::Reference(reference) => Self::strip_view(&reference.inner),
            ast::TypeKind::Pointer(pointer) => Self::strip_view(&pointer.inner),
            _ => ty,
        }
    }

    fn receiver_type(
        &self,
        receiver: &ast::Expression,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> Option<ast::Type> {
        // A lock block's value is `(*__lock_N__name)`, which has no root
        // local of its own, and a payload bound from it has a type only in
        // `locked_bindings`.
        self.locked_place(receiver, var_types).map(|(_, ty)| ty).or_else(|| {
            match receiver.kind.as_ref() {
                ast::ExpressionKind::Index { object, index } => {
                    let container = self.receiver_type(object, var_types);
                    self.indexed_element(receiver, container.as_ref())
                        .or_else(|| index_element_type(&container?, index))
                }
                // A field reached through an index (`boxes[0].inner.items`)
                // has no root local path.
                ast::ExpressionKind::FieldAccess { object, field }
                    if expr_root_and_path(receiver).is_none() =>
                {
                    self.field_type(self.receiver_type(object, var_types)?, &field.name)
                }
                _ => {
                    let (root, path) = expr_root_and_path(receiver)?;
                    self.get_field_type(&root, &path, var_types)
                }
            }
        })
    }

    /// The element type typeck resolved for `container[i]` through
    /// `__index_get`. A monomorph shares its generic body's span, so the type
    /// arguments of the recorded container are mapped onto `container`'s:
    /// `Wrap<T>` recorded for `Crate<T>` reads as `Wrap<Text>` in `Crate<Text>`.
    fn indexed_element(
        &self,
        index: &ast::Expression,
        container: Option<&ast::Type>,
    ) -> Option<ast::Type> {
        let span = index.span;
        let (recorded, element) =
            self.facts.indexed_elements.get(&(span.file, span.start, span.end, span.expansion))?;
        let mut substitutions = FxHashMap::default();
        if let Some(container) = container {
            bind_type_arguments(recorded, container, &mut substitutions);
        }
        Some(Self::substitute_type(element, &substitutions))
    }

    /// Checks a value stored into a new place (`T u = t`, `u = t`, a struct
    /// literal field). A tracked source place is moved, and the transfer is
    /// recorded so codegen clears the source's drop state.
    fn transfer_value(
        &mut self,
        value: &ast::Expression,
        target: Option<&ast::Type>,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        if let Some(target) = target {
            self.assign_through_view(value, target, state, var_types);
        }
        if self.is_converted(value, target) {
            self.check_expr(value, state, scopes, var_types);
            return;
        }
        self.reject_reference_move(value, false);
        self.transfer_place(value, state, scopes, var_types, true);
    }

    /// Moves the tracked place `value` reads. A conditional moves the arm it
    /// takes; codegen moves that arm's value itself, so no owner transfer is
    /// recorded for it.
    fn transfer_place(
        &mut self,
        value: &ast::Expression,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
        record: bool,
    ) {
        if let ast::ExpressionKind::Ternary { condition, then_expr, else_expr } =
            value.kind.as_ref()
        {
            let mut other = self.check_condition(condition, state, scopes, var_types);
            self.transfer_place(then_expr, state, scopes, var_types, false);
            self.transfer_place(else_expr, &mut other, scopes, var_types, false);
            join_changed(state, &other);
            return;
        }
        self.reject_locked_move(value, var_types);
        self.reject_borrowed_payload_consume(value, var_types);
        if self.reject_container_element_move(value, var_types)
            || self.reject_rvalue_drop_field_move(value)
        {
            self.check_expr(value, state, scopes, var_types);
            return;
        }
        let Some((root, path)) = expr_root_and_path(value).filter(|(root, path)| {
            state.contains_key(root) && self.is_path_tracked(root, path, var_types)
        }) else {
            self.check_expr(value, state, scopes, var_types);
            self.reject_bare_untracked(value, state, var_types);
            return;
        };
        // The ordinary read check runs first so an earlier move is reported.
        self.check_expr(value, state, scopes, var_types);
        if !path.is_empty()
            && self.reject_partial_move_from_drop_ancestor(&root, &path, value.span, var_types)
        {
            return;
        }
        self.reject_bare_move(value, var_types);
        if record {
            self.record_transfer(value);
        }
        if let Some(var) = state.get_mut(&root) {
            var.empty(
                &place_from_root_and_path(&root, &path),
                value.span,
                msg::NOTE_VALUE_MOVED_HERE,
            );
        }
    }

    /// Rejects taking an owned element, or an owned field of one, out of
    /// `container[i]` when the container is a heap collection: it still owns
    /// and later drops that element. Arrays, slices and tuples are places the
    /// checker tracks.
    fn reject_container_element_move(
        &mut self,
        value: &ast::Expression,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> bool {
        let mut fields = Vec::new();
        let mut element = value;
        while let ast::ExpressionKind::FieldAccess { object, field } = element.kind.as_ref() {
            fields.push(field.name.as_str());
            element = object;
        }
        let ast::ExpressionKind::Index { object, index } = element.kind.as_ref() else {
            return false;
        };
        let Some(mut container) = self.receiver_type(object, var_types).or_else(|| object.ty.get())
        else {
            return false;
        };
        // Indexing a reference reaches the container, while indexing a raw
        // pointer reaches the values it points to.
        while let ast::TypeKind::Reference(reference) = container.kind.as_ref() {
            container = reference.inner.as_ref().clone();
        }
        if !matches!(container.kind.as_ref(), ast::TypeKind::Named(_)) {
            return false;
        }
        fields.reverse();
        let path = fields.join(".");
        // The type typeck resolved for the index (an `__index_get` result may
        // differ from the type argument); the type argument only as a fallback.
        let owned = self
            .indexed_element(element, Some(&container))
            .or_else(|| index_element_type(&container, index))
            .and_then(|element| self.field_type(element, &path))
            .is_some_and(|moved| self.facts.is_tracked(&moved));
        if !owned {
            return false;
        }
        let name = crate::types::Type::from_ast(&container).to_string();
        self.error(msg::cannot_move_out_of_indexed_element(&name), value.span);
        true
    }

    /// Rejects taking an owned value out of a reference: the bytes would be
    /// copied while the referenced owner keeps the value, and both would drop
    /// it. An `explicit` move through `&mut` is allowed, since it empties the
    /// owner. Raw pointers are not checked.
    fn reject_reference_move(&mut self, value: &ast::Expression, explicit: bool) {
        // Either result of a conditional is the value taken.
        if let ast::ExpressionKind::Ternary { then_expr, else_expr, .. } = value.kind.as_ref() {
            self.reject_reference_move(then_expr, explicit);
            self.reject_reference_move(else_expr, explicit);
            return;
        }
        let Some(ty) = value.ty.get().filter(|ty| self.facts.is_tracked(ty)) else {
            return;
        };
        let Some(exclusive) = borrowed_exclusively(value) else {
            return;
        };
        if !(explicit && exclusive) {
            let name = crate::types::Type::from_ast(&ty).to_string();
            self.error(msg::cannot_move_out_of_reference(&name, exclusive), value.span);
        }
    }

    /// Rejects moving a non-Copy field out of a temporary when the
    /// temporary's type, or a field type on the way to the moved field,
    /// implements Drop: `take(make_guard().leaf)`. That destructor still
    /// needs the whole value. The temporary's type comes from typeck.
    fn reject_rvalue_drop_field_move(&mut self, value: &ast::Expression) -> bool {
        let mut fields = Vec::new();
        let mut rvalue = value;
        while let ast::ExpressionKind::FieldAccess { object, field } = rvalue.kind.as_ref() {
            fields.push(field.name.as_str());
            rvalue = object;
        }
        if fields.is_empty() {
            return false;
        }
        let span = rvalue.span;
        let Some(rvalue_ty) = self
            .facts
            .field_rvalue_types
            .get(&(span.file, span.start, span.end, span.expansion))
            .cloned()
        else {
            return false;
        };
        fields.reverse();
        // The outermost owner on the way to the moved field that implements
        // Drop is named, as codegen names it.
        let mut owner_ty = rvalue_ty;
        let mut drop_owner = None;
        for segment in &fields {
            let ast::TypeKind::Named(named) = owner_ty.kind.as_ref() else {
                return false;
            };
            if drop_owner.is_none() && self.facts.drop_owners.contains(&Facts::owner_key(&owner_ty))
            {
                drop_owner = Some(
                    named
                        .path
                        .iter()
                        .map(|segment| segment.name.as_str())
                        .collect::<Vec<_>>()
                        .join("::"),
                );
            }
            let Some(next) = self.field_type(owner_ty, segment) else {
                return false;
            };
            owner_ty = next;
        }
        let Some(owner) = drop_owner else {
            return false;
        };
        if !self.facts.is_tracked(&owner_ty) {
            return false;
        }
        self.error(msg::cannot_move_field_out_of_drop_type(&fields.join("."), &owner), value.span);
        true
    }

    /// `reject_rvalue_drop_field_move` for a value that may be a conditional:
    /// each arm that can run is checked, so `b ? seal().leaf : fresh()` is
    /// rejected as `seal().leaf` is.
    fn reject_rvalue_drop_field_move_in(&mut self, value: &ast::Expression) -> bool {
        if let ast::ExpressionKind::Ternary { then_expr, else_expr, .. } = value.kind.as_ref() {
            let then_rejected = self.reject_rvalue_drop_field_move_in(then_expr);
            let else_rejected = self.reject_rvalue_drop_field_move_in(else_expr);
            return then_rejected || else_rejected;
        }
        self.reject_rvalue_drop_field_move(value)
    }

    /// A borrow passed to a call lives until the call returns, so it must
    /// still be valid after every argument has been evaluated:
    /// `f(&t, move t)` and `f(&v[next()], move v)` are rejected. A computed
    /// index is not evaluated again; its plain owner is checked instead.
    fn recheck_borrowed_arguments(
        &mut self,
        arguments: &[ast::Expression],
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        for argument in arguments {
            let ast::ExpressionKind::Reference { expression, .. } = argument.kind.as_ref() else {
                if is_plain_place(argument) && self.is_indirect(argument, var_types) {
                    self.check_expr(argument, state, scopes, var_types);
                }
                continue;
            };
            if is_plain_place(expression) {
                self.check_expr(argument, state, scopes, var_types);
            } else if let Some(owner) = plain_prefix(expression) {
                self.check_expr(owner, state, scopes, var_types);
            }
        }
    }

    /// Rejects handing over the value of the place `value` without `move`
    /// (`own.move`): only a value that copies is taken without a word. The
    /// error suggests `move` until a later use of the place changes it.
    fn reject_bare_move(
        &mut self,
        value: &ast::Expression,
        var_types: &FxHashMap<String, ast::Type>,
    ) {
        if self.bare_moves.contains_key(&value.span) {
            return;
        }
        // The parser takes a `[a, b]` payload apart through a local of its own.
        let Some((root, path)) = expr_root_and_path(value)
            .filter(|(root, _)| !root.starts_with(crate::parser::HIDDEN_PREFIX))
        else {
            return;
        };
        let name = place_from_root_and_path(&root, &path).to_string();
        let ty = match path.is_empty() {
            true => var_types.get(&root).cloned(),
            false => self.get_field_type(&root, &path, var_types),
        };
        let message = self.needs_move(&name, ty.as_ref());
        self.bare_moves.insert(value.span, BareMove { error: self.errors.len(), name, ty });
        self.errors.push(MoveError {
            code: Some(DiagnosticCode::BareMove),
            message,
            span: value.span,
            note_span: None,
            note_message: None,
        });
    }

    fn needs_move(&self, name: &str, ty: Option<&ast::Type>) -> String {
        match ty {
            Some(ty) if !self.facts.owns(ty) => msg::mutable_reference_needs_move(name),
            _ => msg::owned_value_needs_move(name),
        }
    }

    /// `reject_bare_move` for a place that is not a local or a field of one: an
    /// element, a global, a loop's binding, or what a pointer points to.
    fn reject_bare_untracked(
        &mut self,
        value: &ast::Expression,
        state: &mut State,
        var_types: &FxHashMap<String, ast::Type>,
    ) {
        let Some(place) = place_from_expr(value) else {
            return;
        };
        // `Event.Idle` builds a value.
        if !var_types.contains_key(&place.local)
            && self.facts.zero_variants.contains_key(&place.local)
        {
            return;
        }
        let Some(ty) = value.ty.get().filter(|ty| self.facts.is_tracked(ty)) else {
            return;
        };
        // A move out of a container, a lock or a reference has its own error.
        if self.bare_moves.contains_key(&value.span)
            || self.errors.iter().any(|error| error.span == value.span)
        {
            return;
        }
        let dereference = ast::UnaryOperator::Dereference;
        let name = match value.kind.as_ref() {
            ast::ExpressionKind::Unary { operator, .. } if *operator == dereference => {
                format!("*{place}")
            }
            _ => place.to_string(),
        };
        let global = self.is_global(&place, var_types);
        let message = match global {
            true => msg::global_cannot_be_moved(&name),
            false => self.needs_move(&name, Some(&ty)),
        };
        self.bare_moves
            .insert(value.span, BareMove { error: self.errors.len(), name, ty: Some(ty) });
        self.errors.push(MoveError {
            code: (!global).then_some(DiagnosticCode::BareMove),
            message,
            span: value.span,
            note_span: None,
            note_message: None,
        });
        if let Some(var) = state.get_mut(&place.local) {
            var.mark_place_moved(&place, value.span, msg::NOTE_VALUE_MOVED_HERE);
        }
    }

    /// Rejects taking the value of a global, with a written `move` or as a
    /// receiver: the rest of the program still reads it.
    fn reject_global_move(
        &mut self,
        receiver: &ast::Expression,
        state: &mut State,
        var_types: &FxHashMap<String, ast::Type>,
    ) {
        if place_from_expr(receiver).is_some_and(|place| self.is_global(&place, var_types)) {
            self.reject_bare_untracked(receiver, state, var_types);
        }
    }

    /// Whether `place` is a global variable that owns its value, or a part of one.
    fn is_global(&self, place: &Place, var_types: &FxHashMap<String, ast::Type>) -> bool {
        !var_types.contains_key(&place.local)
            && self.facts.globals.get(&place.local).is_some_and(|ty| self.facts.is_tracked(ty))
    }

    /// Makes the error for the bare move at `moved` suggest a fix that keeps
    /// the place usable, because it is used again at `used`.
    fn reuse_after_bare_move(&mut self, moved: Span, used: Span) {
        let Some(BareMove { error, name, ty }) = self.bare_moves.get(&moved) else {
            return;
        };
        let error = &mut self.errors[*error];
        if error.note_span.is_some() {
            return;
        }
        let (code, message) = match ty {
            Some(ty) if !self.facts.owns(ty) => {
                (DiagnosticCode::NeedsBorrow, msg::mutable_reference_needs_borrow(name))
            }
            Some(ty) if !self.facts.has_clone(ty) => {
                let ty = crate::types::Type::from_ast(ty).to_string();
                let is_lambda = ty.starts_with(super::LAMBDA_TYPE_PREFIX);
                let ty = if is_lambda { "a lambda".to_string() } else { format!("'{ty}'") };
                (DiagnosticCode::NeedsBorrow, msg::owned_value_needs_borrow(name, &ty))
            }
            _ => (DiagnosticCode::NeedsClone, msg::owned_value_needs_clone(name)),
        };
        error.code = Some(code);
        error.message = message;
        error.note_span = Some(used);
        error.note_message = Some(msg::NOTE_VALUE_USED_AGAIN.to_string());
    }

    fn move_value_argument(
        &mut self,
        argument: &ast::Expression,
        reason: &'static str,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        // `x.method()`, `x.drop()`, and `x ? other` take `x` without a written `move`.
        let receiver =
            reason == msg::NOTE_VALUE_CONSUMED_BY_METHOD || reason == msg::NOTE_VALUE_DROPPED;
        // A conditional or a match passes the value of the path that ran.
        if matches!(
            argument.kind.as_ref(),
            ast::ExpressionKind::Ternary { .. } | ast::ExpressionKind::Match { .. }
        ) {
            self.transfer_place(argument, state, scopes, var_types, false);
            return;
        }
        self.reject_locked_move(argument, var_types);
        self.reject_borrowed_payload_consume(argument, var_types);
        if self.reject_container_element_move(argument, var_types)
            || self.reject_rvalue_drop_field_move(argument)
        {
            self.check_expr(argument, state, scopes, var_types);
            return;
        }
        if let Some((root, path)) = expr_root_and_path(argument)
            && state.contains_key(&root)
            && self.is_path_tracked(&root, &path, var_types)
        {
            self.check_expr(argument, state, scopes, var_types);
            if !path.is_empty()
                && self.reject_partial_move_from_drop_ancestor(
                    &root,
                    &path,
                    argument.span,
                    var_types,
                )
            {
                return;
            }
            if !receiver {
                self.reject_bare_move(argument, var_types);
            }
            if let Some(var) = state.get_mut(&root) {
                var.empty(&place_from_root_and_path(&root, &path), argument.span, reason);
            }
        } else {
            self.check_expr(argument, state, scopes, var_types);
            if receiver {
                self.empty_lent_receiver(argument, reason, state, var_types);
            } else {
                self.reject_bare_untracked(argument, state, var_types);
            }
        }
    }

    /// Reports a use of `place` when it, or a part of it, holds no value.
    /// Index operands are not evaluated.
    fn require(
        &mut self,
        place: &Place,
        span: Span,
        state: &State,
        var_types: &FxHashMap<String, ast::Type>,
    ) {
        let Some(var) = state.get(&place.local) else {
            return;
        };
        if let Some(emptied) = var.whole {
            let lent = !var.unassigned
                && var_types
                    .get(&place.local)
                    .is_some_and(|ty| self.lends_owned_value(&place.local, ty));
            let name = if lent { format!("*{}", place.local) } else { place.local.clone() };
            let message = use_of_empty_value(var, emptied, &name);
            // The first use without a value says it all.
            if var.unassigned
                && self
                    .errors
                    .iter()
                    .any(|error| error.note_span == Some(emptied.span) && error.message == message)
            {
                return;
            }
            self.error_with_note(message, span, Some(emptied.span), emptied.reason);
            return;
        }
        // A computed index reads whichever element it picks.
        let used = place.before_computed_index();
        if let Some((part, emptied)) = var.moved_part(place) {
            let name = used.to_string();
            let message = if part.projections.iter().any(Projection::is_computed) {
                let holder = part.before_computed_index().to_string();
                msg::use_after_computed_move(&name, &part.to_string(), &holder, emptied.maybe)
            } else if part.projections.len() <= used.projections.len()
                && part.projections[..] == used.projections[..part.projections.len()]
            {
                if emptied.maybe {
                    msg::use_of_possibly_moved_value(&name)
                } else {
                    msg::use_of_moved_value(&name)
                }
            } else {
                msg::use_of_partially_moved_value(&name, &part.to_string(), emptied.maybe)
            };
            self.error_with_note(message, span, Some(emptied.span), emptied.reason);
            return;
        }
        if !var.zero_filled {
            return;
        }
        let Some(root) = var_types.get(&place.local) else {
            return;
        };
        let written: Vec<Place> = var.surely_written().cloned().collect();
        if let Some((gap, elements)) = self.unwritten(&written, &used, root) {
            let name = used.to_string();
            let message = if gap == used && !elements {
                if var.never_wrote(&gap) {
                    msg::use_of_uninitialized_value(&name)
                } else {
                    msg::use_of_possibly_uninitialized_value(&name)
                }
            } else {
                let elements = if elements { "[...]" } else { "" };
                msg::use_before_initialized(&name, &format!("{gap}{elements}"))
            };
            self.error(message, span);
        }
    }

    /// The first part of `place` that holds no value: it belongs to an array of
    /// owned elements, which is not zero-filled, or zero is not a value of its
    /// type. With the gap, whether it stands for the array's unwritten elements. `root` is the type of the
    /// local and `written` what every path assigned in it.
    fn unwritten(
        &self,
        written: &[Place],
        place: &Place,
        root: &ast::Type,
    ) -> Option<(Place, bool)> {
        let touched = |part: &Place| written.iter().any(|w| w.overlaps(part));
        // An element on the way to `place` must itself have been written.
        let mut ty = root.clone();
        let mut prefix = Place::new(&place.local);
        for projection in &place.projections {
            let owned_element = matches!(ty.kind.as_ref(), ast::TypeKind::Array(array)
                if self.facts.is_tracked(&array.element_type));
            prefix.push_projection(projection.clone());
            if owned_element && !touched(&prefix) {
                return Some((prefix, false));
            }
            ty = self.part_type(&ty, projection)?;
        }
        self.unwritten_inside(written, place, &ty)
    }

    fn unwritten_inside(
        &self,
        written: &[Place],
        place: &Place,
        ty: &ast::Type,
    ) -> Option<(Place, bool)> {
        if (self.facts.has_zero_value(ty, &mut Vec::new())
            && !self.holds_owned_array(ty, &mut Vec::new()))
            || written.iter().any(|w| w.is_prefix_of(place))
        {
            return None;
        }
        if !written.iter().any(|w| w.overlaps(place)) {
            return Some((place.clone(), false));
        }
        let parts: Vec<(Projection, ast::Type)> = match ty.kind.as_ref() {
            ast::TypeKind::Array(array) => {
                let elements = || {
                    (0..array.size as usize).map(|i| {
                        let mut element = place.clone();
                        element.push_projection(Projection::ArrayElement(i));
                        element
                    })
                };
                if elements().any(|element| !written.iter().any(|w| w.overlaps(&element))) {
                    return Some((place.clone(), true));
                }
                return elements().find_map(|element| {
                    self.unwritten_inside(written, &element, &array.element_type)
                });
            }
            ast::TypeKind::Tuple(types) => types
                .iter()
                .cloned()
                .enumerate()
                .map(|(i, ty)| (Projection::ArrayElement(i), ty))
                .collect(),
            _ => {
                let owner = Facts::owner_key(ty);
                // An enum is written as a whole.
                let info = self
                    .facts
                    .struct_fields
                    .get(&owner)
                    .filter(|_| !self.facts.zero_variants.contains_key(&owner))?;
                let substitutions = Self::generic_substitutions(ty, info);
                info.fields
                    .iter()
                    .map(|(name, field)| {
                        let field = Self::substitute_type(field, &substitutions);
                        (Projection::Field(name.clone()), field)
                    })
                    .collect()
            }
        };
        parts.into_iter().find_map(|(projection, ty)| {
            let mut part = place.clone();
            part.push_projection(projection);
            self.unwritten_inside(written, &part, &ty)
        })
    }

    /// Whether a value of `ty` holds an array of owned elements, at any depth.
    /// A struct in `enclosing` contains itself and has no size.
    fn holds_owned_array(&self, ty: &ast::Type, enclosing: &mut Vec<String>) -> bool {
        match ty.kind.as_ref() {
            ast::TypeKind::Array(array) => self.facts.is_tracked(&array.element_type),
            ast::TypeKind::Tuple(types) => {
                types.iter().any(|ty| self.holds_owned_array(ty, enclosing))
            }
            ast::TypeKind::Named(_) => {
                let owner = Facts::owner_key(ty);
                let Some(info) = self.facts.struct_fields.get(&owner) else {
                    return false;
                };
                if enclosing.contains(&owner) {
                    return false;
                }
                enclosing.push(owner);
                let substitutions = Self::generic_substitutions(ty, info);
                let holds = info.fields.iter().any(|(_, field)| {
                    self.holds_owned_array(&Self::substitute_type(field, &substitutions), enclosing)
                });
                enclosing.pop();
                holds
            }
            _ => false,
        }
    }

    fn part_type(&self, ty: &ast::Type, projection: &Projection) -> Option<ast::Type> {
        match (projection, ty.kind.as_ref()) {
            (Projection::Field(name), _) => self.field_type(ty.clone(), name),
            (Projection::ArrayElement(i), ast::TypeKind::Tuple(types)) => types.get(*i).cloned(),
            (_, ast::TypeKind::Array(array)) => Some((*array.element_type).clone()),
            _ => None,
        }
    }

    /// Records a write to `target`, which may pick elements as an index.
    fn write_index(
        &self,
        target: &ast::Expression,
        state: &mut State,
        scopes: &mut [Vec<ScopeEntry>],
    ) {
        if let ast::ExpressionKind::Identifier(name) = target.kind.as_ref() {
            forget_index(state, &name.name);
            forget_index_in_scopes(scopes, &name.name);
        }
    }

    /// Whether `place` is the same element each time it is evaluated, until
    /// `write_index` sees a write to one of its index variables.
    fn names_one_element(&self, place: &Place, var_types: &FxHashMap<String, ast::Type>) -> bool {
        place.projections.iter().all(|projection| match projection {
            Projection::Index(Some(name)) => {
                !self.unstable_indexes.contains(name)
                    && match var_types.get(name) {
                        Some(ty) => matches!(ty.kind.as_ref(), ast::TypeKind::Primitive(_)),
                        None => self.facts.constants.contains(name),
                    }
            }
            projection => !projection.is_computed(),
        })
    }

    /// A compound store to a field of a value its right side moved leaves
    /// that field live and the value's other owned fields moved.
    fn store_into_moved(
        &mut self,
        target: &ast::Expression,
        state: &mut State,
        var_types: &FxHashMap<String, ast::Type>,
    ) {
        let Some(place) = place_from_expr(target) else {
            return;
        };
        let (Some(Projection::Field(stored)), Some(var)) =
            (place.projections.first(), state.get_mut(&place.local))
        else {
            return;
        };
        let Some(info) = var_types
            .get(&place.local)
            .and_then(|ty| self.facts.struct_fields.get(&Facts::owner_key(ty)))
        else {
            return;
        };
        if let Some(emptied) = var.whole {
            *var = VarState::default();
            for (name, _) in
                info.fields.iter().filter(|(name, ty)| name != stored && self.facts.is_tracked(ty))
            {
                var.mark_place_moved(
                    &Place::new(&place.local).field(name),
                    emptied.span,
                    emptied.reason,
                );
            }
        }
    }

    /// Check expressions evaluated to compute indexed/dereferenced places.
    fn check_place_operands(
        &mut self,
        expr: &ast::Expression,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        self.record_place(expr);
        match expr.kind.as_ref() {
            ast::ExpressionKind::FieldAccess { object, .. } => {
                self.check_place_operands(object, state, scopes, var_types);
            }
            ast::ExpressionKind::Index { object, index } => {
                self.check_place_operands(object, state, scopes, var_types);
                self.check_expr(index, state, scopes, var_types);
            }
            ast::ExpressionKind::Slice { object, start, end } => {
                self.check_place_operands(object, state, scopes, var_types);
                for bound in [start, end].into_iter().flatten() {
                    self.check_expr(bound, state, scopes, var_types);
                }
            }
            ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, operand } => {
                self.check_place_operands(operand, state, scopes, var_types)
            }
            _ => {}
        }
    }

    fn check_function(
        &mut self,
        parameters: &[ast::Parameter],
        return_type: Option<&ast::Type>,
        body: &ast::Block,
    ) {
        let id = super::init_plan::FunctionId::for_body(parameters, return_type, body);
        self.current_function = Some(id.clone());
        self.current_plan = super::init_plan::FunctionInitPlan::default();
        self.unstable_indexes = UnstableIndexes::find(&self.facts, body);
        self.captured_moves = CapturedMoves::find(body);
        let mut state = State::default();
        let mut scopes: Vec<Vec<ScopeEntry>> = Vec::new();
        let mut var_types: FxHashMap<String, ast::Type> = FxHashMap::default();
        scopes.push(Vec::new());
        for param in parameters {
            self.record_owner(&param.name, &param.param_type, true);
            self.declare(
                &param.name,
                Some(&param.param_type),
                &mut state,
                &mut scopes,
                &mut var_types,
            );
        }
        self.borrowed_payloads.extend(self.cast_operand.clone());
        self.check_block(body, &mut state, &mut scopes, &mut var_types);
        if !block_terminates(body, &var_types) {
            self.require_refilled(0, &state, &scopes, &var_types);
        }
        self.functions.insert(id, std::mem::take(&mut self.current_plan));
    }

    fn record_owner(&mut self, name: &ast::Identifier, ty: &ast::Type, initialized: bool) {
        if !self.facts.is_tracked(ty) {
            return;
        }
        let id = super::init_plan::OwnerLocalId {
            declaration: name.span.into(),
            name: name.name.clone(),
        };
        match self.layouts.owner(id, ty, initialized) {
            Ok(owner) => self.current_plan.owners.push(owner),
            Err(error) => self.error(msg::owner_init_plan_error(&format!("{error:?}")), name.span),
        }
    }

    fn record_place(&mut self, expr: &ast::Expression) {
        let Some(place) = place_from_expr(expr) else {
            return;
        };
        let Some(id) = self.owner_bindings.get(&place.local) else {
            return;
        };
        let Some(owner) = self.current_plan.owner(id) else {
            return;
        };
        if let Some(node) = owner.resolve_expression(expr) {
            self.current_plan.places.insert(
                expr.span.into(),
                super::init_plan::ResolvedOwnerPlace { owner: id.clone(), node },
            );
        }
    }

    fn record_transfer(&mut self, expr: &ast::Expression) {
        self.record_place(expr);
        if let Some(resolved) = self.current_plan.places.get(&expr.span.into())
            && let Some(owner) = self.current_plan.owner(&resolved.owner)
        {
            let place = owner.nodes[resolved.node].place.clone();
            self.current_plan.transitions.push(super::init_plan::OwnerTransition {
                site: expr.span.into(),
                place,
                state: InitState::Uninitialized,
            });
        }
    }

    fn get_field_type(
        &self,
        root_name: &str,
        path: &str,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> Option<ast::Type> {
        self.field_type(var_types.get(root_name)?.clone(), path)
    }

    /// The type of dotted field `path` inside a value of type `curr_ty`.
    fn field_type(&self, mut curr_ty: ast::Type, path: &str) -> Option<ast::Type> {
        if path.is_empty() {
            return Some(curr_ty);
        }
        for segment in path.split('.') {
            if let ast::TypeKind::Slice(elem) = curr_ty.kind.as_ref() {
                if segment == "len" {
                    curr_ty = ast::Type {
                        kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::I64)),
                        span: curr_ty.span,
                    };
                    continue;
                } else if segment == "data" {
                    curr_ty = ast::Type {
                        kind: Box::new(ast::TypeKind::Pointer(ast::PointerType {
                            is_mutable: true,
                            is_volatile: false,
                            inner: elem.element_type.clone(),
                        })),
                        span: curr_ty.span,
                    };
                    continue;
                }
            } else if let ast::TypeKind::Primitive(ast::PrimitiveType::Str) = curr_ty.kind.as_ref()
            {
                if segment == "len" {
                    curr_ty = ast::Type {
                        kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::I64)),
                        span: curr_ty.span,
                    };
                    continue;
                } else if segment == "data" {
                    curr_ty = ast::Type {
                        kind: Box::new(ast::TypeKind::Pointer(ast::PointerType {
                            is_mutable: false,
                            is_volatile: false,
                            inner: Box::new(ast::Type {
                                kind: Box::new(ast::TypeKind::Primitive(ast::PrimitiveType::U8)),
                                span: curr_ty.span,
                            }),
                        })),
                        span: curr_ty.span,
                    };
                    continue;
                }
            }
            let owner = Facts::owner_key(&curr_ty);
            let info = self.facts.struct_fields.get(&owner)?;
            let (_, field_ty) = info.fields.iter().find(|(name, _)| name == segment)?;
            let substitutions = Self::generic_substitutions(&curr_ty, info);
            curr_ty = Self::substitute_type(field_ty, &substitutions);
        }
        Some(curr_ty)
    }

    /// The type of the value that `part` of an initializer for a `ty` stores.
    fn stored_type(&self, ty: &ast::Type, part: Part) -> Option<ast::Type> {
        match (ty.kind.as_ref(), part) {
            (ast::TypeKind::Array(array), _) => Some((*array.element_type).clone()),
            (ast::TypeKind::Tuple(types), Part::Position(position)) => types.get(position).cloned(),
            (_, Part::Field(name)) => self.field_type(ty.clone(), name),
            (_, Part::Position(position)) => {
                let info = self.facts.struct_fields.get(&Facts::owner_key(ty))?;
                let (name, _) = info.fields.get(position)?;
                self.field_type(ty.clone(), name)
            }
        }
    }

    fn generic_substitutions(ty: &ast::Type, info: &StructInfo) -> FxHashMap<String, ast::Type> {
        let args = match ty.kind.as_ref() {
            ast::TypeKind::Named(named) => named.generics.as_deref().unwrap_or_default(),
            _ => &[],
        };
        info.generic_params.iter().cloned().zip(args.iter().cloned()).collect()
    }

    fn substitute_type(ty: &ast::Type, substitutions: &FxHashMap<String, ast::Type>) -> ast::Type {
        let mut ty = ty.clone();
        Substitute(substitutions).ty(&mut ty);
        ty
    }

    /// A place inside a `lock` block, `(*__lock_N__name)` or an owning payload
    /// binding of a match on it, with fields and indexes: the user's spelling
    /// (`name.field[...]`) and its type.
    fn locked_place(
        &self,
        expr: &ast::Expression,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> Option<(String, ast::Type)> {
        let mut steps = Vec::new();
        let mut place = expr;
        loop {
            match place.kind.as_ref() {
                ast::ExpressionKind::FieldAccess { object, field } => {
                    steps.push(Ok(field.name.as_str()));
                    place = object;
                }
                ast::ExpressionKind::Index { object, index } => {
                    steps.push(Err(index.as_ref()));
                    place = object;
                }
                _ => break,
            }
        }
        let (mut spelling, mut ty) = match place.kind.as_ref() {
            ast::ExpressionKind::Identifier(binding) => {
                (binding.name.clone(), self.locked_bindings.get(&binding.name)?.clone())
            }
            ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, operand } => {
                let ast::ExpressionKind::Identifier(pointer) = operand.kind.as_ref() else {
                    return None;
                };
                let name = crate::sync_sugar::locked_name(&pointer.name)?;
                let Some(ast::TypeKind::Pointer(pointer_type)) =
                    var_types.get(&pointer.name).map(|ty| ty.kind.as_ref())
                else {
                    return None;
                };
                (name.to_string(), pointer_type.inner.as_ref().clone())
            }
            _ => return None,
        };
        for step in steps.into_iter().rev() {
            ty = match step {
                Ok(field) => {
                    spelling = format!("{spelling}.{field}");
                    self.field_type(ty, field)?
                }
                Err(index) => {
                    spelling.push_str("[...]");
                    index_element_type(&ty, index)?
                }
            };
        }
        Some((spelling, ty))
    }

    /// Rejects moving a `lock` block's value, or an owned field or element of
    /// it, out of the block. The value is `(*__lock_N__name)`, a place inside
    /// the Mutex (see sync_sugar), and the Mutex would still own and drop it.
    /// An aggregate or a match consumes each value it is built from.
    fn reject_locked_move(
        &mut self,
        expr: &ast::Expression,
        var_types: &FxHashMap<String, ast::Type>,
    ) {
        match expr.kind.as_ref() {
            ast::ExpressionKind::Array(items)
            | ast::ExpressionKind::Tuple(items)
            | ast::ExpressionKind::EnumVariant { fields: items, .. } => {
                for item in items {
                    self.reject_locked_move(item, var_types);
                }
                return;
            }
            ast::ExpressionKind::StructLiteral { fields, .. } => {
                for field in fields {
                    self.reject_locked_move(&field.value, var_types);
                }
                return;
            }
            ast::ExpressionKind::Initializer { items } => {
                for item in items {
                    let (ast::InitializerItem::Positional(value)
                    | ast::InitializerItem::Field { value, .. }
                    | ast::InitializerItem::Index { value, .. }) = item;
                    self.reject_locked_move(value, var_types);
                }
                return;
            }
            // Either result of a conditional is the value taken.
            ast::ExpressionKind::Ternary { then_expr, else_expr, .. } => {
                self.reject_locked_move(then_expr, var_types);
                self.reject_locked_move(else_expr, var_types);
                return;
            }
            // Each arm's own locked payloads were checked with the arm, so
            // its bindings only shadow outer locked names here.
            ast::ExpressionKind::Match { arms, .. } => {
                for arm in arms {
                    let saved = self.bind_locked_payloads(&arm.pattern, None);
                    self.reject_locked_move(&arm.body, var_types);
                    self.locked_bindings = saved;
                }
                return;
            }
            _ => {}
        }
        if let Some((place, ty)) = self.locked_place(expr, var_types)
            && self.facts.is_tracked(&ty)
        {
            self.error(msg::move_out_of_lock(&place), expr.span);
        }
    }

    /// A non-Copy field cannot be detached from any enclosing value whose own
    /// destructor must observe the complete value.
    fn partial_move_from_drop_ancestor(
        &self,
        root_name: &str,
        path: &str,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> Option<(String, String)> {
        let target = self.get_field_type(root_name, path, var_types)?;
        if !self.facts.is_tracked(&target) {
            return None;
        }
        let mut owner_ty = var_types.get(root_name)?.clone();
        let mut owner_path = root_name.to_string();
        for segment in path.split('.').filter(|segment| !segment.is_empty()) {
            let owner = Facts::owner_key(&owner_ty);
            if self.facts.drop_owners.contains(&owner) {
                return Some((format!("{root_name}.{path}"), owner_path));
            }
            let info = self.facts.struct_fields.get(&owner)?;
            let (_, field_ty) = info.fields.iter().find(|(name, _)| name == segment)?;
            owner_ty =
                Self::substitute_type(field_ty, &Self::generic_substitutions(&owner_ty, info));
            owner_path.push('.');
            owner_path.push_str(segment);
        }
        None
    }

    fn is_path_tracked(
        &self,
        root_name: &str,
        path: &str,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> bool {
        self.get_field_type(root_name, path, var_types).is_some_and(|ty| self.facts.is_tracked(&ty))
    }

    /// The state of the variable `name` if it owns its value. A variable whose
    /// type copies has a state too while it may lack a value, but it is never
    /// moved from.
    fn owned_state<'s>(
        &self,
        name: &str,
        state: &'s mut State,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> Option<&'s mut VarState> {
        state.get_mut(name).filter(|_| self.is_path_tracked(name, "", var_types))
    }

    fn declare(
        &mut self,
        identifier: &ast::Identifier,
        ty: Option<&ast::Type>,
        state: &mut State,
        scopes: &mut [Vec<ScopeEntry>],
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        let name = &identifier.name;
        forget_index(state, name);
        let old_borrowed = self.borrowed_payloads.remove(name);
        let old_locked = self.locked_bindings.remove(name);
        if let Some(ty) = ty {
            let old_owner = self.owner_bindings.remove(name);
            let id = super::init_plan::OwnerLocalId {
                declaration: identifier.span.into(),
                name: name.clone(),
            };
            if self.current_plan.owner(&id).is_some() || self.lends_owned_value(name, ty) {
                self.owner_bindings.insert(name.clone(), id);
            }
            let old_state = state.get(name).cloned();
            let old_type = var_types.get(name).cloned();
            if self.facts.is_tracked(ty) {
                let var = VarState::default();
                state.insert(name.clone(), var);
            } else {
                // An untracked binding shadows any outer state of the same
                // name, such as a moved-from scrutinee; the scope restores it.
                state.remove(name);
                if self.lends_owned_value(name, ty) || self.captured_moves.names.contains(name) {
                    state.insert(name.clone(), VarState::default());
                }
            }
            var_types.insert(name.clone(), ty.clone());
            scopes.last_mut().expect("scope stack is non-empty").push((
                name.clone(),
                old_state,
                old_type,
                old_owner,
                old_locked,
                old_borrowed,
            ));
        } else {
            // An untyped local shadows the outer name until its scope ends.
            scopes.last_mut().expect("scope stack is non-empty").push((
                name.clone(),
                state.remove(name),
                var_types.remove(name),
                self.owner_bindings.get(name).cloned(),
                old_locked,
                old_borrowed,
            ));
        }
    }

    /// Whether the variable `name` lends a value that the function can take out:
    /// a `&mut` reference, or the `self` of a `*self` method. The owner still
    /// uses the value, so the function has to put one back.
    fn lends_owned_value(&self, name: &str, ty: &ast::Type) -> bool {
        let value = match ty.kind.as_ref() {
            ast::TypeKind::Reference(reference) if reference.is_mutable => &reference.inner,
            ast::TypeKind::Pointer(pointer) if name == "self" => &pointer.inner,
            _ => return false,
        };
        let destroyed = name == "self"
            && self.destroys_enum
            && self.facts.zero_variants.contains_key(&Facts::owner_key(value));
        !destroyed && self.facts.is_tracked(value)
    }

    /// Reports each value that this path took out of a reference and did not
    /// replace, among the variables declared in the scopes below `depth`.
    fn require_refilled(
        &mut self,
        depth: usize,
        state: &State,
        scopes: &[Vec<ScopeEntry>],
        var_types: &FxHashMap<String, ast::Type>,
    ) {
        let mut visible = FxHashMap::default();
        for scope in scopes.iter().skip(depth).rev() {
            for (name, old_state, old_type, ..) in scope.iter().rev() {
                let (var, ty) = visible
                    .remove(name)
                    .unwrap_or_else(|| (state.get(name).cloned(), var_types.get(name).cloned()));
                if let (Some(var), Some(ty)) = (var, ty) {
                    self.require_value_back(name, &var, &ty);
                }
                visible.insert(name.clone(), (old_state.clone(), old_type.clone()));
            }
        }
    }

    fn require_value_back(&mut self, name: &str, var: &VarState, ty: &ast::Type) {
        if !self.lends_owned_value(name, ty) || var.is_unassigned() {
            return;
        }
        let whole = var.whole.map(|emptied| (format!("*{name}"), emptied));
        let parts = var.parts.iter().map(|(part, emptied)| (part.to_string(), *emptied));
        for (place, emptied) in whole.into_iter().chain(parts) {
            if emptied.reason == msg::NOTE_REFERENCE_CAPTURED {
                continue;
            }
            let message = if emptied.reason == msg::NOTE_VALUE_DROPPED {
                msg::reference_left_dropped(&place)
            } else {
                msg::reference_left_empty(&place)
            };
            self.error(message, emptied.span);
        }
    }

    fn mark_tracked_borrow(&mut self, name: &str) {
        if let Some(id) = self.owner_bindings.get(name) {
            self.current_plan.tracked_borrows.insert(id.clone());
        }
    }

    /// Records that the value of the place `expr` was taken. If the place lies
    /// behind a reference, that has to be a variable, whose state then shows
    /// whether a value was put back. Returns false for any other place.
    fn empty_referent(
        &mut self,
        expr: &ast::Expression,
        note: &'static str,
        state: &mut State,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> bool {
        let Some(base) = self.indirection(expr, var_types) else {
            return false;
        };
        if !expr.ty.get().is_none_or(|ty| self.facts.is_tracked(&ty)) {
            return false;
        }
        if let ast::ExpressionKind::Identifier(name) = base.kind.as_ref()
            && var_types.get(&name.name).is_some_and(|ty| self.lends_owned_value(&name.name, ty))
        {
            self.mark_tracked_borrow(&name.name);
            if let (Some(place), Some(var)) = (place_from_expr(expr), state.get_mut(&name.name)) {
                var.empty(&place, expr.span, note);
            }
            return true;
        }
        let reference = !matches!(base.kind.as_ref(), ast::ExpressionKind::Identifier(_))
            && self.place_type(base, var_types).is_some_and(
                |ty| matches!(ty.kind.as_ref(), ast::TypeKind::Reference(reference) if reference.is_mutable),
            );
        if reference {
            self.error(msg::MOVE_THROUGH_UNNAMED_REFERENCE, expr.span);
        }
        reference
    }

    /// Empties a place behind a mutable reference or `*self` when consumed by
    /// `.drop()`, a by-value method such as `.unwrap()`, or `?`.
    fn empty_lent_receiver(
        &mut self,
        receiver: &ast::Expression,
        reason: &'static str,
        state: &mut State,
        var_types: &FxHashMap<String, ast::Type>,
    ) {
        let base = self.indirection(receiver, var_types).unwrap_or(receiver);
        let Some(ty) = self.place_type(base, var_types) else {
            return;
        };
        let lent = matches!(base.kind.as_ref(), ast::ExpressionKind::Identifier(name)
            if self.lends_owned_value(&name.name, &ty));
        if !lent && !matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_)) {
            return;
        }
        match receiver.kind.as_ref() {
            ast::ExpressionKind::Identifier(name) if lent => {
                self.mark_tracked_borrow(&name.name);
                if let Some(var) = state.get_mut(&name.name) {
                    var.mark_moved(receiver.span, reason);
                }
            }
            _ => {
                self.empty_referent(receiver, reason, state, var_types);
            }
        }
    }

    fn declare_pattern(
        &mut self,
        pattern: &ast::Pattern,
        ty: Option<&ast::Type>,
        state: &mut State,
        scopes: &mut [Vec<ScopeEntry>],
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        match &pattern.kind {
            ast::PatternKind::Identifier(ident) => {
                self.declare(ident, ty, state, scopes, var_types);
            }
            ast::PatternKind::Tuple(items) => {
                let elem_annotations = match ty.and_then(|a| match a.kind.as_ref() {
                    ast::TypeKind::Tuple(types) => Some(types),
                    _ => None,
                }) {
                    Some(types) => types.iter().map(Some).collect::<Vec<_>>(),
                    None => vec![None; items.len()],
                };
                for (item, elem_annot) in items.iter().zip(elem_annotations.iter()) {
                    self.declare_pattern(item, *elem_annot, state, scopes, var_types);
                }
            }
            _ => {}
        }
    }

    fn pop_scope(
        &mut self,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        if let Some(scope) = scopes.pop() {
            for (name, old_state, old_type, old_owner, old_locked, old_borrowed) in
                scope.into_iter().rev()
            {
                forget_index(state, &name);
                self.owner_bindings.remove(&name);
                self.locked_bindings.remove(&name);
                self.borrowed_payloads.remove(&name);
                if old_borrowed {
                    self.borrowed_payloads.insert(name.clone());
                }
                if let Some(locked) = old_locked {
                    self.locked_bindings.insert(name.clone(), locked);
                }
                if let Some(owner) = old_owner {
                    self.owner_bindings.insert(name.clone(), owner);
                }
                match old_state {
                    Some(v) => {
                        state.insert(name.clone(), v);
                    }
                    None => {
                        state.remove(&name);
                        var_types.remove(&name);
                    }
                }
                if let Some(t) = old_type {
                    var_types.insert(name, t);
                }
            }
        }
    }

    fn error(&mut self, message: impl Into<String>, span: Span) {
        self.push_error(MoveError {
            code: None,
            message: message.into(),
            span,
            note_span: None,
            note_message: None,
        });
    }

    /// Records `error` once: loop passes and defers walked at several exits
    /// revisit the same code.
    fn push_error(&mut self, error: MoveError) {
        if !self.errors.iter().any(|seen| seen.span == error.span && seen.message == error.message)
        {
            self.errors.push(error);
        }
    }

    fn error_with_note(
        &mut self,
        message: impl Into<String>,
        span: Span,
        note_span: Option<Span>,
        note_message: impl Into<String>,
    ) {
        if let Some(moved) = note_span
            && self.bare_moves.contains_key(&moved)
        {
            self.reuse_after_bare_move(moved, span);
            return;
        }
        self.push_error(MoveError {
            code: None,
            message: message.into(),
            span,
            note_span,
            note_message: Some(note_message.into()),
        });
    }

    // ------------------------------------------------------------------
    // Statements
    // ------------------------------------------------------------------

    fn check_block(
        &mut self,
        block: &ast::Block,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        self.check_block_yielding(block, false, state, scopes, var_types);
    }

    /// Checks `block`; when it `yields`, its trailing expression is the
    /// block's value and moves out before the block's defers run, so a defer
    /// cannot consume what the block hands out.
    fn check_block_yielding(
        &mut self,
        block: &ast::Block,
        yields: bool,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        scopes.push(Vec::new());
        let depth = scopes.len();
        // Statements after one that never falls through cannot run.
        for (position, stmt) in block.statements.iter().enumerate() {
            match &stmt.kind {
                ast::StatementKind::Expression(value)
                    if yields && position + 1 == block.statements.len() =>
                {
                    self.transfer_value(value, None, state, scopes, var_types);
                }
                _ => self.check_statement(stmt, state, scopes, var_types),
            }
            if statement_terminates(stmt, var_types) {
                break;
            }
        }
        let first =
            self.defers.iter().position(|(owner, _)| *owner >= depth).unwrap_or(self.defers.len());
        let pending = self.defers.split_off(first);
        // A terminating block already ran its defers at the exit.
        if !block_terminates(block, var_types) {
            for (_, deferred) in pending.iter().rev() {
                self.check_statement(deferred, state, scopes, var_types);
            }
            self.require_refilled(depth - 1, state, scopes, var_types);
        }
        self.pop_scope(state, scopes, var_types);
    }

    /// Checks the defers that an exit to scope depth `depth` runs, innermost
    /// first, against the exiting path's state.
    fn check_exit_defers(
        &mut self,
        depth: usize,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        let pending: Vec<(usize, ast::Statement)> =
            self.defers.iter().rev().filter(|(owner, _)| *owner > depth).cloned().collect();
        for (owner, deferred) in &pending {
            self.check_defer_where_written(*owner, deferred, state, scopes, var_types);
        }
    }

    /// Checks `deferred`, registered when `owner` scopes were open, against
    /// the bindings visible there: a binding that a later scope shadows is
    /// read from, and moved in, that scope's saved entry.
    fn check_defer_where_written(
        &mut self,
        owner: usize,
        deferred: &ast::Statement,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        let mut view = state.clone();
        let mut view_types = var_types.clone();
        let mut shadowed = FxHashSet::default();
        let saved_owners = self.owner_bindings.clone();
        let saved_locked = self.locked_bindings.clone();
        let saved_borrowed = self.borrowed_payloads.clone();
        for scope in scopes.iter().skip(owner).rev() {
            for (name, old_state, old_type, old_owner, old_locked, old_borrowed) in
                scope.iter().rev()
            {
                shadowed.insert(name.clone());
                self.owner_bindings.remove(name);
                if let Some(old) = old_owner {
                    self.owner_bindings.insert(name.clone(), old.clone());
                }
                self.locked_bindings.remove(name);
                if let Some(old) = old_locked {
                    self.locked_bindings.insert(name.clone(), old.clone());
                }
                self.borrowed_payloads.remove(name);
                if *old_borrowed {
                    self.borrowed_payloads.insert(name.clone());
                }
                match old_state {
                    Some(old) => {
                        view.insert(name.clone(), old.clone());
                    }
                    None => {
                        view.remove(name);
                    }
                }
                match old_type {
                    Some(old) => {
                        view_types.insert(name.clone(), old.clone());
                    }
                    None => {
                        view_types.remove(name);
                    }
                }
            }
        }
        // An index names another variable inside the defer than outside it.
        shadowed.iter().for_each(|name| forget_index(&mut view, name));
        self.check_statement(deferred, &mut view, scopes, &mut view_types);
        shadowed.iter().for_each(|name| forget_index(&mut view, name));
        self.owner_bindings = saved_owners;
        self.locked_bindings = saved_locked;
        self.borrowed_payloads = saved_borrowed;
        for (name, var) in view {
            if !shadowed.contains(&name) {
                state.insert(name, var);
                continue;
            }
            // The outermost later scope saved the binding the defer sees.
            if let Some(entry) = scopes
                .iter_mut()
                .skip(owner)
                .flat_map(|scope| scope.iter_mut())
                .find(|entry| entry.0 == name)
                && entry.1.is_some()
            {
                entry.1 = Some(var);
            }
        }
    }

    fn check_statement(
        &mut self,
        stmt: &ast::Statement,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        match &stmt.kind {
            ast::StatementKind::Block(block) => {
                self.check_block(block, state, scopes, var_types);
            }
            ast::StatementKind::Let(let_stmt) => {
                self.check_let(let_stmt, state, scopes, var_types);
            }
            ast::StatementKind::Expression(expr) => {
                self.check_expr(expr, state, scopes, var_types);
            }
            ast::StatementKind::Return(value) => {
                if let Some(expr) = value {
                    self.check_return_value(expr, state, scopes, var_types);
                }
                self.check_exit_defers(0, state, scopes, var_types);
                self.require_refilled(0, state, scopes, var_types);
            }
            ast::StatementKind::Break => {
                self.leave_loop(true, state, scopes, var_types);
            }
            ast::StatementKind::Continue => {
                self.leave_loop(false, state, scopes, var_types);
            }
            ast::StatementKind::Defer(inner) => {
                // A deferred statement runs at each exit of its scope and is
                // checked there, against the state that exit carries.
                self.defers.push((scopes.len(), (**inner).clone()));
            }
        }
    }

    fn check_let(
        &mut self,
        binding: &ast::LetStatement,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        let name = match &binding.pattern.kind {
            ast::PatternKind::Identifier(name) => Some(name),
            _ => None,
        };
        if let Some(name) = name
            && let Some(ty) = &binding.type_annotation
        {
            self.record_owner(name, ty, binding.initializer.is_some());
        }
        if let Some(init) = &binding.initializer {
            self.transfer_value(init, binding.type_annotation.as_ref(), state, scopes, var_types);
        }
        self.declare_pattern(
            &binding.pattern,
            binding.type_annotation.as_ref(),
            state,
            scopes,
            var_types,
        );
        if binding.initializer.is_none()
            && let Some(name) = name
            && let Some(ty) = &binding.type_annotation
        {
            // A `static` starts as zero bytes, and keeps what an earlier call stored.
            if binding.is_static && !self.facts.has_zero_value(ty, &mut Vec::new()) {
                self.error(
                    msg::needs_an_initializer(&name.name, &crate::types::Type::from_ast(ty)),
                    name.span,
                );
            } else if !binding.is_static || self.facts.is_tracked(ty) {
                state.entry(name.name.clone()).or_default().mark_unassigned(name.span);
            }
        }
    }

    /// Checks a returned value: returning a bare local or an owned field
    /// moves it.
    fn check_return_value(
        &mut self,
        expr: &ast::Expression,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        // Returning a tracked local or field moves it out; the source is
        // dead afterwards. A heap container keeps its elements.
        self.reject_locked_move(expr, var_types);
        self.reject_borrowed_payload_consume(expr, var_types);
        self.reject_reference_move(expr, false);
        if self.reject_container_element_move(expr, var_types) {
            return;
        }
        if self.reject_rvalue_drop_field_move(expr) {
            self.check_expr(expr, state, scopes, var_types);
            return;
        }
        // A conditional returns the arm that ran.
        if matches!(expr.kind.as_ref(), ast::ExpressionKind::Ternary { .. }) {
            self.reject_rvalue_drop_field_move_in(expr);
            self.transfer_place(expr, state, scopes, var_types, false);
            return;
        }
        match expr.kind.as_ref() {
            ast::ExpressionKind::Identifier(ident) => {
                self.check_expr(expr, state, scopes, var_types);
                if let Some(var) = self.owned_state(&ident.name, state, var_types) {
                    var.mark_moved(expr.span, msg::NOTE_VALUE_MOVED_BY_RETURN);
                } else {
                    self.reject_bare_untracked(expr, state, var_types);
                }
            }
            _ => {
                if let Some((root_name, path)) = expr_root_and_path(expr)
                    && !path.is_empty()
                    && state.contains_key(&root_name)
                    && self.is_path_tracked(&root_name, &path, var_types)
                {
                    self.check_expr(expr, state, scopes, var_types);
                    if self.reject_partial_move_from_drop_ancestor(
                        &root_name, &path, expr.span, var_types,
                    ) {
                        return;
                    }
                    if let Some(var) = state.get_mut(&root_name) {
                        self.record_transfer(expr);
                        var.mark_place_moved(
                            &place_from_root_and_path(&root_name, &path),
                            expr.span,
                            msg::NOTE_VALUE_MOVED_BY_RETURN,
                        );
                    }
                } else {
                    self.check_expr(expr, state, scopes, var_types);
                    // An element of a local array or tuple leaves with the
                    // function too; nothing else outlives the function's end.
                    // A part that copies leaves its owner whole.
                    let place = place_from_expr(expr).filter(|place| {
                        place.projections.iter().any(Projection::is_element)
                            && expr.ty.get().is_none_or(|ty| self.facts.is_tracked(&ty))
                    });
                    if let Some(place) = place
                        && let Some(var) = self.owned_state(&place.local, state, var_types)
                    {
                        var.mark_place_moved(&place, expr.span, msg::NOTE_VALUE_MOVED_BY_RETURN);
                        self.record_transfer(expr);
                    } else {
                        self.reject_bare_untracked(expr, state, var_types);
                    }
                }
            }
        }
    }

    /// Checks a loop until its head state stops changing, then leaves `state`
    /// as the state after the loop, which exits when the condition fails
    /// (never for a literal `true`) and at each `break`.
    fn check_loop(
        &mut self,
        parts: LoopParts,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        let LoopParts { condition, item, body, step } = parts;
        let endless = condition.is_some_and(|condition| {
            matches!(
                condition.kind.as_ref(),
                ast::ExpressionKind::Literal(ast::Literal::Bool(true))
            )
        });
        if let Some(condition) = condition
            && matches!(
                condition.kind.as_ref(),
                ast::ExpressionKind::Literal(ast::Literal::Bool(false))
            )
        {
            self.check_expr(condition, state, scopes, var_types);
            return;
        }
        let mut head = state.clone();
        let mut exit: Option<State> = None;
        for _ in 0..MAX_LOOP_PASSES {
            let mut pass = head.clone();
            let mut pass_scopes = scopes.clone();
            let unmet = match condition {
                Some(condition) => {
                    self.check_condition(condition, &mut pass, &mut pass_scopes, var_types)
                }
                None => pass.clone(),
            };
            if !endless {
                join_state(&mut exit, &unmet);
            }
            self.loops.push(LoopFrame { depth: pass_scopes.len(), ..LoopFrame::default() });
            // Each turn's item is a new local.
            pass_scopes.push(Vec::new());
            if let Some((binding, ty)) = item {
                self.declare(binding, ty, &mut pass, &mut pass_scopes, var_types);
            }
            self.check_block(body, &mut pass, &mut pass_scopes, var_types);
            self.pop_scope(&mut pass, &mut pass_scopes, var_types);
            let frame = self.loops.pop().expect("loop frame");
            if let Some(breaks) = &frame.breaks {
                join_state(&mut exit, breaks);
            }
            let mut next = frame.continues;
            if !block_terminates(body, var_types) {
                join_state(&mut next, &pass);
            }
            let Some(mut next) = next else {
                break;
            };
            if let Some(step) = step {
                self.check_expr(step, &mut next, &mut pass_scopes, var_types);
            }
            if !join_changed(&mut head, &next) {
                break;
            }
        }
        // With no exit path the code after the loop is unreachable; keep the
        // head state for it.
        let after = exit.unwrap_or(head);
        for (name, var) in state.iter_mut() {
            if let Some(exit_var) = after.get(name) {
                *var = exit_var.clone();
            }
        }
    }

    /// Records a `break` (`is_break`) or `continue` path in the innermost
    /// loop after running the defers of the scopes it leaves.
    fn leave_loop(
        &mut self,
        is_break: bool,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        let Some(depth) = self.loops.last().map(|frame| frame.depth) else {
            return;
        };
        self.check_exit_defers(depth, state, scopes, var_types);
        self.require_refilled(depth, state, scopes, var_types);
        // The exit sees the bindings that scopes inside the loop shadowed.
        let mut exit = state.clone();
        for scope in scopes.iter().skip(depth).rev() {
            for (name, old_state, ..) in scope.iter().rev() {
                forget_index(&mut exit, name);
                match old_state {
                    Some(old) => {
                        exit.insert(name.clone(), old.clone());
                    }
                    None => {
                        exit.remove(name);
                    }
                }
            }
        }
        let frame = self.loops.last_mut().expect("loop frame");
        join_state(if is_break { &mut frame.breaks } else { &mut frame.continues }, &exit);
    }

    // ------------------------------------------------------------------
    // Expressions (per-path control flow)
    // ------------------------------------------------------------------

    fn check_expr(
        &mut self,
        expr: &ast::Expression,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        self.record_place(expr);
        match expr.kind.as_ref() {
            ast::ExpressionKind::Identifier(ident) => {
                self.require(&Place::new(&ident.name), ident.span, state, var_types);
            }
            ast::ExpressionKind::Move(inner) => {
                self.move_out(inner, msg::NOTE_VALUE_EXPLICITLY_MOVED, state, scopes, var_types);
            }
            ast::ExpressionKind::MethodCall { receiver, method, arguments } => {
                let is_static = self.named_type(receiver, var_types).is_some();
                let is_consuming = !is_static
                    && (method.name == "drop"
                        || self.consuming_receiver(
                            expr.span,
                            receiver,
                            &method.name,
                            arguments.len(),
                            var_types,
                        ));
                if is_consuming {
                    let reason = if method.name == "drop" {
                        msg::NOTE_VALUE_DROPPED
                    } else {
                        msg::NOTE_VALUE_CONSUMED_BY_METHOD
                    };
                    // `drop` called by hand empties the place it names.
                    if method.name != "drop" {
                        self.reject_reference_move(receiver, false);
                        self.reject_global_move(receiver, state, var_types);
                    }
                    self.move_value_argument(receiver, reason, state, scopes, var_types);
                } else {
                    // A receiver that is a reference or pointer is read.
                    if !is_static
                        && !self.binds_shared_reference(expr.span, 0)
                        && !self.is_indirect(receiver, var_types)
                    {
                        self.assign_through(receiver, state, var_types);
                    }
                    self.check_expr(receiver, state, scopes, var_types);
                }
                let first = usize::from(!is_static);
                for (i, arg) in arguments.iter().enumerate() {
                    self.assign_through_argument(expr.span, first + i, arg, state, var_types);
                    let target = self.parameter_type(expr.span, first + i, arg, None);
                    let by_value = target.as_ref().map_or_else(
                        || self.method_has_value_argument(receiver, &method.name, i, var_types),
                        |target| !Facts::is_view_type(target),
                    ) || self.takes_payload(expr, &method.name, i);
                    self.check_argument(arg, target.as_ref(), by_value, state, scopes, var_types);
                }
                // A borrowed receiver place must outlive the arguments too.
                // A computed index such as `slot(t)` in `items[slot(t)]`
                // already ran once, so only that place's state is read again.
                if !is_consuming && let Some(place) = place_from_expr(receiver) {
                    if is_plain_place(receiver) {
                        self.check_expr(receiver, state, scopes, var_types);
                    } else {
                        self.require(&place, receiver.span, state, var_types);
                    }
                }
                self.recheck_borrowed_arguments(arguments, state, scopes, var_types);
            }
            ast::ExpressionKind::Call { arguments, .. }
                if matches!(
                    expr.ty.numeric_cast.borrow().as_deref(),
                    Some(ast::NumericCast::Identity)
                ) =>
            {
                self.check_argument(
                    &arguments[0],
                    expr.ty.get().as_ref(),
                    true,
                    state,
                    scopes,
                    var_types,
                );
            }
            ast::ExpressionKind::Call { function, arguments } => {
                let fn_name = match function.kind.as_ref() {
                    ast::ExpressionKind::Identifier(ident) => Some(ident.name.clone()),
                    _ => None,
                };
                for (i, arg) in arguments.iter().enumerate() {
                    self.assign_through_argument(expr.span, i, arg, state, var_types);
                    let target = self.parameter_type(expr.span, i, arg, function.ty.get());
                    // Functions and overloads share names, so the resolved one decides.
                    let by_value = target.as_ref().map_or_else(
                        || self.is_value_call_argument(function, fn_name.as_deref(), i, var_types),
                        |target| !Facts::is_view_type(target),
                    ) || fn_name.as_deref().is_some_and(|name| {
                        !var_types.contains_key(name) && self.takes_payload(expr, name, i)
                    });
                    self.check_argument(arg, target.as_ref(), by_value, state, scopes, var_types);
                }
                self.recheck_borrowed_arguments(arguments, state, scopes, var_types);
                self.check_expr(function, state, scopes, var_types);
            }
            ast::ExpressionKind::Launch(inner) => {
                // Every launch argument is moved into the child thread.
                match inner.kind.as_ref() {
                    ast::ExpressionKind::Call { function, arguments } => {
                        for (i, arg) in arguments.iter().enumerate() {
                            self.assign_through_argument(inner.span, i, arg, state, var_types);
                            self.reject_reference_move(arg, false);
                            let reason = msg::NOTE_VALUE_MOVED_INTO_LAUNCH;
                            self.move_value_argument(arg, reason, state, scopes, var_types);
                        }
                        self.check_expr(function, state, scopes, var_types);
                    }
                    _ => self.check_expr(inner, state, scopes, var_types),
                }
            }
            ast::ExpressionKind::Wait(inner) => {
                // `wait t` consumes the Task handle: a second `wait t` is a
                // use of a moved value.
                if let Some(place) = place_from_expr(inner) {
                    if self.is_global(&place, var_types) {
                        self.error(msg::global_task_cannot_be_waited_for(&place), inner.span);
                        return;
                    }
                    self.move_out(inner, msg::NOTE_TASK_HANDLE_CONSUMED, state, scopes, var_types);
                } else {
                    self.check_expr(inner, state, scopes, var_types);
                }
            }
            ast::ExpressionKind::FieldAccess { object, .. } => {
                if let Some(place) = place_from_expr(expr) {
                    self.check_place_operands(expr, state, scopes, var_types);
                    self.require(&place, expr.span, state, var_types);
                } else {
                    self.check_expr(object, state, scopes, var_types);
                }
            }
            ast::ExpressionKind::Index { object, index } => {
                if let Some(place) = place_from_expr(expr) {
                    self.check_place_operands(expr, state, scopes, var_types);
                    self.require(&place, expr.span, state, var_types);
                } else {
                    self.check_expr(object, state, scopes, var_types);
                    self.check_expr(index, state, scopes, var_types);
                }
            }
            ast::ExpressionKind::Slice { object, start, end } => {
                if self.is_array(object, var_types) {
                    self.assign_through(object, state, var_types);
                }
                self.check_expr(object, state, scopes, var_types);
                for bound in [start, end].into_iter().flatten() {
                    self.check_expr(bound, state, scopes, var_types);
                }
            }
            ast::ExpressionKind::Reference { expression, is_mutable } => {
                if *is_mutable {
                    self.assign_through(expression, state, var_types);
                }
                self.check_expr(expression, state, scopes, var_types);
            }
            ast::ExpressionKind::Binary { left, operator, right } => {
                if *operator == ast::BinaryOperator::Assign {
                    // Evaluate RHS first (in case it uses or moves resources).
                    self.transfer_value(right, left.ty.get().as_ref(), state, scopes, var_types);
                    self.write_index(left, state, scopes);
                    self.check_place_operands(left, state, scopes, var_types);
                    if let ast::ExpressionKind::Identifier(name) = left.kind.as_ref()
                        && let (Some(var), Some(ty)) =
                            (state.get(&name.name), var_types.get(&name.name))
                    {
                        // It refers to another value from here on.
                        self.require_value_back(&name.name, &var.clone(), ty);
                    }
                    if let Some(base) =
                        self.indirection(left, var_types).filter(|base| is_plain_place(base))
                    {
                        let lends = matches!(base.kind.as_ref(), ast::ExpressionKind::Identifier(name)
                            if var_types.get(&name.name).is_some_and(|ty| self.lends_owned_value(&name.name, ty))
                                && state.get(&name.name).is_some_and(|var| !var.unassigned));
                        if !lends {
                            self.check_expr(base, state, scopes, var_types);
                            return;
                        }
                        if let ast::ExpressionKind::Identifier(name) = base.kind.as_ref()
                            && name.name == "self"
                            && var_types.get("self").is_some_and(|ty| {
                                matches!(ty.kind.as_ref(), ast::TypeKind::Pointer(_))
                            })
                            && left.ty.get().is_none_or(|ty| self.facts.is_tracked(&ty))
                        {
                            self.mark_tracked_borrow(&name.name);
                        }
                    }

                    match place_from_expr(left) {
                        Some(place) if place.projections.is_empty() => {
                            if let Some(var) = state.get_mut(&place.local) {
                                *var = VarState::default();
                            }
                        }
                        Some(place) => {
                            // A computed index may leave out some elements,
                            // which matters if zero is not a value of theirs.
                            let fills = !place.projections.iter().any(Projection::is_computed)
                                || self.place_type(left, var_types).is_none_or(|ty| {
                                    self.facts.has_zero_value(&ty, &mut Vec::new())
                                });
                            if let Some(var) = state
                                .get_mut(&place.local)
                                .filter(|var| fills || !var.unassigned && !var.zero_filled)
                            {
                                var.assign_part(&place);
                                match var.whole {
                                    Some(emptied) => {
                                        let message =
                                            use_of_empty_value(var, emptied, &place.local);
                                        self.error_with_note(
                                            message,
                                            left.span,
                                            Some(emptied.span),
                                            emptied.reason,
                                        );
                                    }
                                    None if self.names_one_element(&place, var_types) => {
                                        var.reinitialize(&place)
                                    }
                                    None => {}
                                }
                            }
                        }
                        None => self.check_expr(left, state, scopes, var_types),
                    }
                } else if matches!(
                    operator,
                    ast::BinaryOperator::LogicalAnd | ast::BinaryOperator::LogicalOr
                ) {
                    let unmet = self.check_condition(expr, state, scopes, var_types);
                    join_changed(state, &unmet);
                } else {
                    // A compound assignment gives its target a value back.
                    if operator.is_compound_assignment()
                        || !self.consumes_operand(expr, operator_method_name(operator))
                    {
                        self.check_expr(left, state, scopes, var_types);
                    } else {
                        self.consume_operand(left, state, scopes, var_types);
                    }
                    // The method can take the right operand too.
                    let target = self.parameter_type(expr.span, 1, right, None);
                    if target.is_some_and(|target| {
                        !Facts::is_view_type(&target) && !self.is_converted(right, Some(&target))
                    }) {
                        self.consume_operand(right, state, scopes, var_types);
                    } else {
                        self.check_expr(right, state, scopes, var_types);
                    }
                    if operator.is_compound_assignment() {
                        if let Some(base) =
                            self.indirection(left, var_types).filter(|base| is_plain_place(base))
                            && let ast::ExpressionKind::Identifier(name) = base.kind.as_ref()
                            && name.name == "self"
                            && var_types.get("self").is_some_and(|ty| {
                                matches!(ty.kind.as_ref(), ast::TypeKind::Pointer(_))
                                    && self.lends_owned_value(&name.name, ty)
                            })
                            && left.ty.get().is_none_or(|ty| self.facts.is_tracked(&ty))
                        {
                            self.mark_tracked_borrow(&name.name);
                        }
                        self.write_index(left, state, scopes);
                        self.store_into_moved(left, state, var_types);
                    }
                }
            }
            ast::ExpressionKind::Unary { operand, operator }
                if self.consumes_operand(expr, unary_operator_method_name(operator)) =>
            {
                self.consume_operand(operand, state, scopes, var_types);
            }
            ast::ExpressionKind::Unary { operand, .. } => {
                self.check_expr(operand, state, scopes, var_types);
            }
            ast::ExpressionKind::Comptime(operand) => {
                self.check_expr(operand, state, scopes, var_types);
            }
            ast::ExpressionKind::Cast { expression, target_type } => {
                self.assign_through_view(expression, target_type, state, var_types);
                self.check_expr(expression, state, scopes, var_types);
            }
            // The result of a conditional is a new value, so it takes the arm
            // that runs even where it is only read.
            ast::ExpressionKind::Ternary { .. } => {
                self.reject_reference_move(expr, false);
                self.transfer_place(expr, state, scopes, var_types, false);
            }
            // `value ? fallback` consumes an owned value; codegen releases it.
            // The fallback runs, and moves into the result, only when the
            // value is absent.
            ast::ExpressionKind::UnwrapOr { value, fallback } => {
                self.reject_reference_move(value, false);
                self.reject_global_move(value, state, var_types);
                self.reject_reference_move(fallback, false);
                self.move_value_argument(
                    value,
                    msg::NOTE_VALUE_CONSUMED_BY_METHOD,
                    state,
                    scopes,
                    var_types,
                );
                let mut absent = state.clone();
                self.transfer_place(fallback, &mut absent, scopes, var_types, false);
                join_changed(state, &absent);
            }
            ast::ExpressionKind::If { condition, then_branch, else_branch } => {
                let unmet = self.check_condition(condition, state, scopes, var_types);
                // Branches that never fall through (return / break / continue)
                // do not contribute their end-state to the merge.

                let mut then_state = state.clone();
                let mut then_scopes = scopes.clone();
                self.check_block(then_branch, &mut then_state, &mut then_scopes, var_types);
                let mut else_state = unmet;
                let mut else_scopes = scopes.clone();
                if let Some(else_branch) = else_branch {
                    self.check_block(else_branch, &mut else_state, &mut else_scopes, var_types);
                }
                let then_terminates = block_terminates(then_branch, var_types);
                let else_terminates =
                    else_branch.as_ref().is_some_and(|branch| block_terminates(branch, var_types));
                // Join the fall-through paths only, as a match does: a
                // variable moved on any of them is unusable afterwards, and
                // one both branches assign is usable.
                let mut merged = None;
                if !then_terminates {
                    Self::join_exit(&mut merged, state, &then_state);
                }
                if !else_terminates {
                    Self::join_exit(&mut merged, state, &else_state);
                }
                if let Some(merged) = merged {
                    *state = merged;
                }
            }
            ast::ExpressionKind::While { condition, body } => {
                let parts = LoopParts { condition: Some(condition), item: None, body, step: None };
                self.check_loop(parts, state, scopes, var_types);
            }
            ast::ExpressionKind::ForIn { binding, iterable, body, item_type, .. } => {
                self.check_expr(iterable, state, scopes, var_types);
                // The loop binding is a fresh per-iteration variable; the
                // original iterable is only borrowed (a copy feeds iteration).
                // A range has the type of its bounds.
                let range = matches!(iterable.kind.as_ref(), ast::ExpressionKind::Binary { operator, .. } if operator.is_range());
                let ty =
                    item_type.as_deref().cloned().or_else(|| iterable.ty.get().filter(|_| range));
                let item = Some((binding, ty.as_ref()));
                let parts = LoopParts { condition: None, item, body, step: None };
                self.check_loop(parts, state, scopes, var_types);
            }
            ast::ExpressionKind::For { init, condition, increment, body } => {
                // The header declares into the loop's own scope, which ends
                // with the loop and restores what the header shadowed.
                scopes.push(Vec::new());
                // The header is a `let`, and codegen emits it as one.
                self.check_let(init, state, scopes, var_types);
                let parts = LoopParts {
                    condition: Some(condition),
                    item: None,
                    body,
                    step: Some(increment),
                };
                self.check_loop(parts, state, scopes, var_types);
                self.pop_scope(state, scopes, var_types);
            }
            ast::ExpressionKind::Match { expression, arms } => {
                self.check_expr(expression, state, scopes, var_types);
                let locked = self.locked_place(expression, var_types).map(|(_, ty)| ty);
                let scrutinee = self.receiver_type(expression, var_types).or_else(|| {
                    // A returned value, or a field of one, has no root local.
                    let span = expression.span;
                    let function = self.current_function.clone()?;
                    self.facts
                        .scrutinee_types
                        .get(&((span.file, span.start, span.end, span.expansion), function))
                        .cloned()
                });
                // Each arm is an independent path from the pre-match state;
                // arms that never fall through do not contribute.
                let mut merged: Option<State> = None;
                // A heap container keeps owning its elements, so an arm cannot
                // move payloads out of one, as `move v[i]` cannot.
                // Arms after an unguarded catch-all never run.
                let reachable = arms
                    .iter()
                    .position(|arm| {
                        arm.guard.is_none() && !Self::pattern_is_refutable(&arm.pattern)
                    })
                    .map_or(arms.len(), |end| end + 1);
                let moves =
                    arms[..reachable].iter().any(|arm| Self::pattern_has_move(&arm.pattern));
                let container_move =
                    moves && self.reject_container_element_move(expression, var_types);
                if moves && !container_move {
                    self.reject_borrowed_scrutinee_move(expression);
                    self.reject_reference_move(expression, true);
                    self.reject_global_move(expression, state, var_types);
                    // A field whose holder has its own destructor stays whole.
                    if let Some((root, path)) = expr_root_and_path(expression)
                        && !path.is_empty()
                    {
                        self.reject_partial_move_from_drop_ancestor(
                            &root,
                            &path,
                            expression.span,
                            var_types,
                        );
                    }
                }
                // An arm after an unguarded catch-all never runs; codegen
                // emits none, so it neither checks nor joins.
                let mut caught = false;
                let mut guarded = false;
                for arm in arms {
                    if caught {
                        break;
                    }
                    let has_move = Self::pattern_has_move(&arm.pattern);
                    caught = arm.guard.is_none() && !Self::pattern_is_refutable(&arm.pattern);
                    if arm.guard.is_some() && has_move {
                        self.error(
                            "cannot move out of payload in a match arm with a guard".to_string(),
                            arm.pattern.span,
                        );
                    }
                    // Range pattern bounds run before the arm matches, so
                    // later arms see their effects too.
                    for bound in arm.pattern.bounds() {
                        self.check_expr(bound, state, scopes, var_types);
                    }
                    // The guard sees the arm's locked payloads too.
                    let saved = self.bind_locked_payloads(&arm.pattern, locked.as_ref());
                    // A guard runs only after its pattern matched, so a
                    // refutable arm misses with or without the guard's effects.
                    let missed = (arm.guard.is_some() && Self::pattern_is_refutable(&arm.pattern))
                        .then(|| state.clone());
                    if let Some(guard) = &arm.guard {
                        self.check_expr(guard, state, scopes, var_types);
                    }
                    let mut arm_state = state.clone();
                    // An earlier guard may have consumed the scrutinee, and
                    // this arm reads its payloads again.
                    // Only a place can be consumed by a guard. The scrutinee was
                    // evaluated once, above, so its call or index operands are
                    // not walked again.
                    if guarded
                        && has_move
                        && let Some(owner) = plain_prefix(expression)
                    {
                        self.check_expr(owner, &mut arm_state, &mut scopes.clone(), var_types);
                    }
                    guarded |= arm.guard.is_some();
                    let mut arm_scopes = scopes.clone();
                    if let Some(missed) = &missed {
                        join_changed(state, missed);
                    }
                    // An arm that moves a payload takes the scrutinee's
                    // payloads, so the scrutinee is moved-from after it until
                    // reinitialized. Codegen releases it, so no transfer is
                    // recorded.
                    let indexed = place_from_expr(expression)
                        .filter(|place| place.projections.iter().any(Projection::is_element));
                    if has_move && !container_move {
                        let note = msg::NOTE_VALUE_MOVED_HERE;
                        if self.empty_referent(expression, note, &mut arm_state, var_types) {
                        } else if let Some(place) = indexed {
                            // An element place is index-insensitive, like `move v[i]`.
                            if let Some(var) =
                                self.owned_state(&place.local, &mut arm_state, var_types)
                            {
                                let note = msg::NOTE_VALUE_MOVED_HERE;
                                var.mark_place_moved(&place, expression.span, note);
                            }
                        } else if let Some((root, path)) = expr_root_and_path(expression)
                            && let Some(var) = self.owned_state(&root, &mut arm_state, var_types)
                        {
                            let place = place_from_root_and_path(&root, &path);
                            var.empty(&place, expression.span, msg::NOTE_VALUE_MOVED_HERE);
                        }
                    }
                    // A `move` binding owns its payload within the arm.
                    arm_scopes.push(Vec::new());
                    // Saved before any binding shadows an outer borrowed name.
                    let saved_borrowed = self.borrowed_payloads.clone();
                    let owned = self.move_payload_bindings(&arm.pattern, scrutinee.as_ref());
                    for (binding, ty) in &owned {
                        self.record_owner(binding, ty, true);
                        self.declare(binding, Some(ty), &mut arm_state, &mut arm_scopes, var_types);
                    }
                    if let ast::PatternKind::Identifier(binding) = &arm.pattern.kind {
                        let ty = scrutinee.as_ref();
                        let borrowed = ty.is_some_and(|ty| self.facts.is_tracked(ty));
                        let name = &binding.name;
                        self.shadow_in_arm(
                            name,
                            ty,
                            borrowed,
                            &mut arm_state,
                            &mut arm_scopes,
                            var_types,
                        );
                    }
                    // A borrowed payload binding owns nothing, but it still
                    // hides an outer local of its name until the arm ends,
                    // and keeps its payload type for nested matches.
                    let typed = self.payload_bindings(&arm.pattern, scrutinee.as_ref(), true);
                    for binding in Self::payload_binding_names(&arm.pattern) {
                        if owned.iter().any(|(o, _)| o.name == binding.name) {
                            continue;
                        }
                        let name = &binding.name;
                        let ty = typed.iter().find(|(t, _)| t.name == *name).map(|(_, ty)| ty);
                        self.shadow_in_arm(
                            name,
                            ty,
                            true,
                            &mut arm_state,
                            &mut arm_scopes,
                            var_types,
                        );
                    }
                    // The arm's result is consumed even when the match is a
                    // statement: codegen moves it out, as it does a block's
                    // result, and it cannot hold the arm's locked payloads.
                    self.reject_reference_move(&arm.body, false);
                    self.transfer_place(
                        &arm.body,
                        &mut arm_state,
                        &mut arm_scopes,
                        var_types,
                        false,
                    );
                    self.pop_scope(&mut arm_state, &mut arm_scopes, var_types);
                    self.reject_locked_move(&arm.body, var_types);
                    self.locked_bindings = saved;
                    self.borrowed_payloads = saved_borrowed;
                    if !expression_terminates(&arm.body, var_types) {
                        // Join every fall-through arm, as an if/else does:
                        // two arms at the same level can still move
                        // different fields.
                        Self::join_exit(&mut merged, state, &arm_state);
                    }
                }
                // The type checker proved that some arm matches. With no reachable exit the code after the match is dead.
                if let Some(merged) = merged {
                    *state = merged;
                }
            }
            ast::ExpressionKind::Block(block) => {
                self.check_block_yielding(block, true, state, scopes, var_types);
            }
            ast::ExpressionKind::Lambda { parameters, body, .. } => {
                // A lambda body has its own exits: its `return` does not run
                // the enclosing defers, and it cannot leave enclosing loops.
                let defers = std::mem::take(&mut self.defers);
                let loops = std::mem::take(&mut self.loops);
                // Nothing says that the body runs, so what it assigns still
                // counts as unassigned after it.
                let unassigned: Vec<(String, VarState)> = state
                    .iter()
                    .filter(|(_, var)| var.is_unassigned() || var.zero_filled)
                    .map(|(name, var)| (name.clone(), var.clone()))
                    .collect();
                scopes.push(Vec::new());
                for parameter in parameters {
                    self.declare(
                        &parameter.name,
                        parameter.type_annotation.as_ref(),
                        state,
                        scopes,
                        var_types,
                    );
                }
                self.check_block(body, state, scopes, var_types);
                if !block_terminates(body, var_types) {
                    self.require_refilled(0, state, scopes, var_types);
                }
                self.pop_scope(state, scopes, var_types);
                state.extend(unassigned);
                self.defers = defers;
                self.loops = loops;
            }
            ast::ExpressionKind::Initializer { items } => {
                let ty = expr.ty.get();
                if let Some(ty) = &ty {
                    self.reject_missing_elements(expr.span, items, ty);
                }
                for (position, item) in items.iter().enumerate() {
                    let (value, part) = match item {
                        ast::InitializerItem::Positional(value) => {
                            (value, Part::Position(position))
                        }
                        ast::InitializerItem::Field { name, value } => {
                            (value, Part::Field(&name.name))
                        }
                        ast::InitializerItem::Index { index, value } => {
                            self.check_expr(index, state, scopes, var_types);
                            (value, Part::Position(position))
                        }
                    };
                    let target = ty.as_ref().and_then(|ty| self.stored_type(ty, part));
                    self.transfer_value(value, target.as_ref(), state, scopes, var_types);
                }
            }
            ast::ExpressionKind::Array(items) | ast::ExpressionKind::Tuple(items) => {
                let ty = expr.ty.get();
                for (position, item) in items.iter().enumerate() {
                    let target =
                        ty.as_ref().and_then(|ty| self.stored_type(ty, Part::Position(position)));
                    self.transfer_value(item, target.as_ref(), state, scopes, var_types);
                }
            }
            ast::ExpressionKind::StructLiteral { fields, .. } => {
                let ty = expr.ty.get();
                for field in fields {
                    let target = ty
                        .as_ref()
                        .and_then(|ty| self.stored_type(ty, Part::Field(&field.name.name)));
                    self.transfer_value(&field.value, target.as_ref(), state, scopes, var_types);
                }
            }
            ast::ExpressionKind::EnumVariant { fields: values, .. }
            | ast::ExpressionKind::Asm { inputs: values, .. } => {
                for value in values {
                    self.reject_reference_move(value, false);
                    self.check_expr(value, state, scopes, var_types);
                }
            }
            ast::ExpressionKind::MacroCall { name, args } => {
                // `@size` and `@align` inspect only their operand's static type
                // and never evaluate it, so nothing inside is read or moved.
                if matches!(name.name.as_str(), "size" | "align") {
                    return;
                }
                if matches!(name.name.as_str(), "memcpy" | "memmove" | "memset")
                    && let Some(ast::MacroArg::Expression(target)) = args.first()
                    && let ast::ExpressionKind::Reference { expression, .. } = target.kind.as_ref()
                {
                    self.assign_through(expression, state, var_types);
                }
                for arg in args {
                    if let ast::MacroArg::Expression(expr) = arg {
                        self.check_expr(expr, state, scopes, var_types);
                    }
                }
            }
            ast::ExpressionKind::Literal(_) | ast::ExpressionKind::TypeName(_) => {}
        }
    }

    /// Rejects an initializer whose missing elements or fields would be zero
    /// when their type has no zero value.
    fn reject_missing_elements(
        &mut self,
        span: Span,
        items: &[ast::InitializerItem],
        ty: &ast::Type,
    ) {
        let complete = match ty.kind.as_ref() {
            ast::TypeKind::Array(array) => {
                let mut next = 0;
                let mut filled = FxHashSet::default();
                for item in items {
                    if let ast::InitializerItem::Index { index, .. } = item {
                        let Some(index) = super::typeck::TypeChecker::literal_integer_value(index)
                        else {
                            continue;
                        };
                        next = index;
                    }
                    filled.insert(next);
                    next += 1;
                }
                filled.len() as u64 >= array.size as u64
            }
            // Codegen reports a struct with only some of its fields.
            _ => !items.is_empty(),
        };
        if !complete && !self.facts.has_zero_value(ty, &mut Vec::new()) {
            self.error(msg::initializer_leaves_no_value(&crate::types::Type::from_ast(ty)), span);
        }
    }

    /// Checks the initializer of a global of type `ty`, at every depth. A
    /// constant takes no value from a variable, so nothing else can go wrong.
    fn check_constant(&mut self, constant: &ast::Expression, ty: &ast::Type) {
        let ast::ExpressionKind::Initializer { items } = constant.kind.as_ref() else {
            return;
        };
        self.reject_missing_elements(constant.span, items, ty);
        for (position, item) in items.iter().enumerate() {
            let (value, part) = match item {
                ast::InitializerItem::Positional(value)
                | ast::InitializerItem::Index { value, .. } => (value, Part::Position(position)),
                ast::InitializerItem::Field { name, value } => (value, Part::Field(&name.name)),
            };
            if let Some(ty) = self.stored_type(ty, part) {
                self.check_constant(value, &ty);
            }
        }
    }

    /// Checks `condition` and leaves `state` as it is where the condition holds.
    /// Returns the state where it does not: the right operand of `&&` ran only
    /// if the left one held.
    fn check_condition(
        &mut self,
        condition: &ast::Expression,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) -> State {
        match condition.kind.as_ref() {
            ast::ExpressionKind::Binary {
                left,
                operator: ast::BinaryOperator::LogicalAnd,
                right,
            } => {
                let mut unmet = self.check_condition(left, state, scopes, var_types);
                let right = self.check_condition(right, state, scopes, var_types);
                join_changed(&mut unmet, &right);
                unmet
            }
            ast::ExpressionKind::Binary {
                left,
                operator: ast::BinaryOperator::LogicalOr,
                right,
            } => {
                let mut unmet = self.check_condition(left, state, scopes, var_types);
                let failed = self.check_condition(right, &mut unmet, scopes, var_types);
                join_changed(state, &unmet);
                failed
            }
            ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Not, operand } => {
                let mut met = self.check_condition(operand, state, scopes, var_types);
                std::mem::swap(state, &mut met);
                met
            }
            _ => {
                self.check_expr(condition, state, scopes, var_types);
                state.clone()
            }
        }
    }

    /// Takes the value out of the place `inner`, as `move` and `wait` do.
    fn move_out(
        &mut self,
        inner: &ast::Expression,
        note: &'static str,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        if self.captured_moves.places.contains(&inner.span)
            && let ast::ExpressionKind::Identifier(name) = inner.kind.as_ref()
            && let Some(ty) = var_types.get(&name.name)
            && matches!(ty.kind.as_ref(), ast::TypeKind::Reference(_))
        {
            // The lambda takes the reference, not what it refers to.
            self.check_expr(inner, state, scopes, var_types);
            if let Some(var) = state.get_mut(&name.name) {
                var.mark_moved(inner.span, msg::NOTE_REFERENCE_CAPTURED);
            }
            return;
        }
        self.reject_locked_move(inner, var_types);
        self.reject_borrowed_payload_consume(inner, var_types);
        self.reject_reference_move(inner, true);
        self.reject_global_move(inner, state, var_types);
        if self.reject_container_element_move(inner, var_types)
            || self.reject_rvalue_drop_field_move(inner)
        {
            self.check_expr(inner, state, scopes, var_types);
            return;
        }
        if self.indirection(inner, var_types).is_some() {
            self.check_expr(inner, state, scopes, var_types);
            if self.empty_referent(inner, note, state, var_types) {
                return;
            }
        }
        self.check_place_operands(inner, state, scopes, var_types);
        if let Some(place) = place_from_expr(inner)
            && place.projections.iter().any(Projection::is_element)
        {
            self.require(&place, inner.span, state, var_types);
            match self.owned_state(&place.local, state, var_types) {
                Some(var) => var.mark_place_moved(&place, inner.span, note),
                None => self.check_expr(inner, state, scopes, var_types),
            }
            return;
        }
        let Some((root_name, path)) = expr_root_and_path(inner)
            .filter(|(root, path)| self.is_path_tracked(root, path, var_types))
        else {
            self.check_expr(inner, state, scopes, var_types);
            if self.captured_moves.places.contains(&inner.span)
                && let ast::ExpressionKind::Identifier(name) = inner.kind.as_ref()
                && let Some(var) = state.get_mut(&name.name)
            {
                var.mark_moved(inner.span, note);
            }
            return;
        };
        if path.is_empty() {
            if let Some(var) = state.get(&root_name) {
                if var.whole.is_none()
                    && let Some((_, emptied)) = var.parts.first().cloned()
                {
                    self.error_with_note(
                        msg::cannot_move_partially_moved_value(&root_name),
                        inner.span,
                        Some(emptied.span),
                        emptied.reason,
                    );
                } else {
                    self.require(&Place::new(&root_name), inner.span, state, var_types);
                }
            }
            if let Some(var) = state.get_mut(&root_name) {
                var.mark_moved(inner.span, note);
            }
        } else {
            if self.reject_partial_move_from_drop_ancestor(&root_name, &path, inner.span, var_types)
            {
                return;
            }
            let place = place_from_root_and_path(&root_name, &path);
            self.require(&place, inner.span, state, var_types);
            if let Some(var) = state.get_mut(&root_name) {
                var.mark_place_moved(&place, inner.span, note);
            }
        }
    }

    /// The parameter type of argument `index` of the call at `call`, where a
    /// method's receiver is argument 0. `callee` is the type of a called value.
    fn parameter_type(
        &self,
        call: Span,
        index: usize,
        argument: &ast::Expression,
        callee: Option<ast::Type>,
    ) -> Option<ast::Type> {
        if let Some(ast::TypeKind::Function(function)) = callee.map(|ty| *ty.kind) {
            return function.parameters.get(index).cloned();
        }
        let site = (call.file, call.start, call.end, call.expansion);
        let call = self.facts.resolved_callables.get(&site)?;
        let parameter = call.argument_types.get(index)?.to_ast();
        let Some(argument) = argument.ty.get().filter(|_| !call.type_parameters.is_empty()) else {
            return Some(parameter);
        };
        // The instances of a generic body share its calls, which name the type
        // parameters of the body. The argument has the types of this instance.
        let mut substitutions = FxHashMap::default();
        bind_type_arguments(&parameter, &argument, &mut substitutions);
        substitutions.retain(|name, _| call.type_parameters.contains(name));
        Some(Self::substitute_type(&parameter, &substitutions))
    }

    /// Checks a call argument, moving it when the parameter takes it by value.
    /// An argument that is converted to `target` is only read.
    fn check_argument(
        &mut self,
        arg: &ast::Expression,
        target: Option<&ast::Type>,
        by_value: bool,
        state: &mut State,
        scopes: &mut Vec<Vec<ScopeEntry>>,
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        if let Some(target) = target {
            self.assign_through_view(arg, target, state, var_types);
        }
        if by_value {
            if self.is_converted(arg, target) {
                self.check_expr(arg, state, scopes, var_types);
                return;
            }
            self.reject_reference_move(arg, false);
            let note = msg::NOTE_VALUE_MOVED_INTO_PARAM;
            self.move_value_argument(arg, note, state, scopes, var_types);
        } else {
            self.check_expr(arg, state, scopes, var_types);
        }
    }

    /// Hides any outer local of `name` behind a match arm's binding of type
    /// `ty`, which owns nothing, until the arm's scope is popped. `borrowed`
    /// marks a value the scrutinee keeps owning.
    fn shadow_in_arm(
        &mut self,
        name: &str,
        ty: Option<&ast::Type>,
        borrowed: bool,
        state: &mut State,
        scopes: &mut [Vec<ScopeEntry>],
        var_types: &mut FxHashMap<String, ast::Type>,
    ) {
        forget_index(state, name);
        let old_state = state.remove(name);
        let old_type = var_types.remove(name);
        let old_owner = self.owner_bindings.remove(name);
        let old_borrowed = self.borrowed_payloads.remove(name);
        if let Some(ty) = ty {
            var_types.insert(name.to_string(), ty.clone());
        }
        if borrowed {
            self.borrowed_payloads.insert(name.to_string());
        }
        scopes.last_mut().expect("arm scope is pushed").push((
            name.to_string(),
            old_state,
            old_type,
            old_owner,
            None,
            old_borrowed,
        ));
    }

    /// Updates `locked_bindings` for one arm of a match on `locked`, the type
    /// of a lock block's value or None: its owning payload bindings name
    /// storage the Mutex owns, and any binding shadows an outer one. Returns
    /// the previous bindings to restore after the arm.
    fn bind_locked_payloads(
        &mut self,
        pattern: &ast::Pattern,
        locked: Option<&ast::Type>,
    ) -> FxHashMap<String, ast::Type> {
        let saved = self.locked_bindings.clone();
        let bindings: Vec<Option<&ast::Identifier>> = match &pattern.kind {
            ast::PatternKind::Identifier(binding) | ast::PatternKind::Move(binding) => {
                self.locked_bindings.remove(&binding.name);
                return saved;
            }
            ast::PatternKind::Enum { data: Some(data), .. } => match &data.kind {
                ast::PatternKind::Tuple(items) => items
                    .iter()
                    .map(|item| match &item.kind {
                        ast::PatternKind::Identifier(binding) | ast::PatternKind::Move(binding) => {
                            Some(binding)
                        }
                        _ => None,
                    })
                    .collect(),
                ast::PatternKind::Identifier(binding) | ast::PatternKind::Move(binding) => {
                    vec![Some(binding)]
                }
                _ => return saved,
            },
            _ => return saved,
        };
        let ast::PatternKind::Enum { variant, .. } = &pattern.kind else {
            return saved;
        };
        let owner = locked.map(Facts::owner_key);
        let payloads = owner
            .as_ref()
            .and_then(|owner| {
                self.facts.variant_payloads.get(&(owner.clone(), variant.name.clone()))
            })
            .cloned()
            .unwrap_or_default();
        let substitutions =
            match (locked, owner.as_ref().and_then(|owner| self.facts.struct_fields.get(owner))) {
                (Some(ty), Some(info)) => Self::generic_substitutions(ty, info),
                _ => FxHashMap::default(),
            };
        for (index, binding) in bindings.into_iter().enumerate() {
            let Some(binding) = binding else { continue };
            self.locked_bindings.remove(&binding.name);
            if let Some(payload) = payloads.get(index) {
                let ty = Self::substitute_type(payload, &substitutions);
                if self.facts.is_tracked(&ty) {
                    self.locked_bindings.insert(binding.name.clone(), ty);
                }
            }
        }
        saved
    }

    /// A pattern that can fail to match: anything but a binding or `_`.
    fn pattern_is_refutable(pattern: &ast::Pattern) -> bool {
        !matches!(pattern.kind, ast::PatternKind::Identifier(_) | ast::PatternKind::Wildcard)
    }

    /// The `move` payload bindings of `pattern` on a `scrutinee` value, with
    /// the payload type each takes.
    fn move_payload_bindings(
        &self,
        pattern: &ast::Pattern,
        scrutinee: Option<&ast::Type>,
    ) -> Vec<(ast::Identifier, ast::Type)> {
        self.payload_bindings(pattern, scrutinee, false)
    }

    /// The payload bindings of `pattern` with their payload types: the owned
    /// ones, or with `all` every named one, borrowed bindings included.
    fn payload_bindings(
        &self,
        pattern: &ast::Pattern,
        scrutinee: Option<&ast::Type>,
        all: bool,
    ) -> Vec<(ast::Identifier, ast::Type)> {
        let ast::PatternKind::Enum { variant, data: Some(data), .. } = &pattern.kind else {
            return Vec::new();
        };
        let bindings: Vec<Option<&ast::Identifier>> = match &data.kind {
            // One `move` element gives the arm every payload, so a named
            // sibling is owned too and its transfers must be tracked.
            ast::PatternKind::Tuple(items) if all || items.iter().any(Self::pattern_has_move) => {
                items
                    .iter()
                    .map(|item| match &item.kind {
                        ast::PatternKind::Identifier(binding) | ast::PatternKind::Move(binding) => {
                            Some(binding)
                        }
                        _ => None,
                    })
                    .collect()
            }
            ast::PatternKind::Move(binding) => vec![Some(binding)],
            ast::PatternKind::Identifier(binding) if all => vec![Some(binding)],
            _ => return Vec::new(),
        };
        let Some(scrutinee) = scrutinee else {
            return Vec::new();
        };
        let Some(payloads) = self.payload_types(scrutinee, &variant.name) else {
            return Vec::new();
        };
        bindings
            .into_iter()
            .zip(payloads)
            .filter_map(|(binding, payload)| Some((binding?.clone(), payload)))
            .collect()
    }

    fn reject_borrowed_move(&mut self, name: &str, span: Span) {
        let message = match &self.cast_operand {
            Some(operand) if operand == name => msg::cannot_move_out_of_cast_operand(name),
            _ => msg::cannot_move_out_of_borrowed_payload(name),
        };
        self.error(message, span);
    }

    /// Rejects an arm that moves payloads out of an enclosing arm's borrowed
    /// payload binding: the outer enum still owns them and drops them.
    fn reject_borrowed_scrutinee_move(&mut self, expression: &ast::Expression) {
        if let Some(place) = place_from_expr(expression)
            && self.borrowed_payloads.contains(&place.local)
        {
            self.reject_borrowed_move(&place.local, expression.span);
        }
    }

    /// Rejects moving a non-Copy value out of an enclosing arm's borrowed
    /// payload binding (either implicitly or with `move`).
    fn reject_borrowed_payload_consume(
        &mut self,
        expression: &ast::Expression,
        var_types: &FxHashMap<String, ast::Type>,
    ) {
        match expression.kind.as_ref() {
            ast::ExpressionKind::EnumVariant { fields, .. } => {
                for field in fields {
                    self.reject_borrowed_payload_consume(field, var_types);
                }
                return;
            }
            // Either result of a conditional is the value taken.
            ast::ExpressionKind::Ternary { then_expr, else_expr, .. } => {
                self.reject_borrowed_payload_consume(then_expr, var_types);
                self.reject_borrowed_payload_consume(else_expr, var_types);
                return;
            }
            _ => {}
        }
        // An element reached through an index, such as `w.items[0]`, has no
        // root path, so find its root binding through the projections.
        let mut base = expression;
        let mut indexed = false;
        loop {
            match base.kind.as_ref() {
                ast::ExpressionKind::FieldAccess { object, .. } => base = object,
                ast::ExpressionKind::Index { object, .. } => {
                    indexed = true;
                    base = object;
                }
                _ => break,
            }
        }
        if indexed
            && let ast::ExpressionKind::Identifier(root) = base.kind.as_ref()
            && self.borrowed_payloads.contains(&root.name)
            && self
                .receiver_type(expression, var_types)
                .is_some_and(|ty| self.facts.is_tracked(&ty))
        {
            self.reject_borrowed_move(&root.name, expression.span);
            return;
        }
        // A locked payload is reported as a move out of its lock.
        if let Some((root, path)) = expr_root_and_path(expression)
            && !self.locked_bindings.contains_key(&root)
            && self.borrowed_payloads.contains(&root)
            && var_types.get(&root).is_some_and(|ty| self.facts.is_tracked(ty))
            && self.is_path_tracked(&root, &path, var_types)
        {
            self.reject_borrowed_move(&root, expression.span);
        }
    }

    /// The identifiers an enum arm binds to its payloads.
    fn payload_binding_names(pattern: &ast::Pattern) -> Vec<&ast::Identifier> {
        let ast::PatternKind::Enum { data: Some(data), .. } = &pattern.kind else {
            return Vec::new();
        };
        let items: Vec<&ast::Pattern> = match &data.kind {
            ast::PatternKind::Tuple(items) => items.iter().collect(),
            _ => vec![data.as_ref()],
        };
        items
            .into_iter()
            .filter_map(|item| match &item.kind {
                ast::PatternKind::Identifier(binding) | ast::PatternKind::Move(binding) => {
                    Some(binding)
                }
                _ => None,
            })
            .collect()
    }

    /// Joins one reachable exit of a match into `merged`, the first exit
    /// seeding it, over the names of the pre-match `state`.
    fn join_exit(merged: &mut Option<State>, state: &State, exit: &State) {
        match merged {
            None => {
                let mut seeded = state.clone();
                for (name, var) in seeded.iter_mut() {
                    *var = exit.get(name).cloned().unwrap_or_default();
                }
                *merged = Some(seeded);
            }
            Some(merged) => {
                for (name, var) in merged.iter_mut() {
                    let exit_var = exit.get(name).cloned().unwrap_or_default();
                    var.merge_with(&exit_var);
                }
            }
        }
    }

    /// Whether argument `index` of the call at `call` binds a `&T`
    /// parameter. A method's receiver is argument 0. An unresolved call
    /// counts as writing through every borrow.
    fn binds_shared_reference(&self, call: Span, index: usize) -> bool {
        let site = (call.file, call.start, call.end, call.expansion);
        self.facts.resolved_callables.get(&site).is_some_and(|resolved| {
            resolved.reference_parameters.contains(&index)
                && !resolved.mutable_parameters.contains(&index)
        })
    }

    /// Marks a place passed as `&place` to a parameter the callee can write
    /// through, such as `T*` or `&mut T`, as assigned. It runs as that
    /// argument is reached, so an earlier argument's read is still checked.
    fn assign_through_argument(
        &self,
        call: Span,
        index: usize,
        argument: &ast::Expression,
        state: &mut State,
        var_types: &FxHashMap<String, ast::Type>,
    ) {
        if let ast::ExpressionKind::Reference { expression, is_mutable: false } =
            argument.kind.as_ref()
            && !self.binds_shared_reference(call, index)
        {
            self.assign_through(expression, state, var_types);
        }
    }

    /// Marks a place as assigned if turning `value` into a `target` makes a view
    /// that can write to it: the address of `x` in `(u8*)&x` and `T* p = &x`,
    /// or an array that becomes a pointer or a slice.
    fn assign_through_view(
        &self,
        value: &ast::Expression,
        target: &ast::Type,
        state: &mut State,
        var_types: &FxHashMap<String, ast::Type>,
    ) {
        let place = match value.kind.as_ref() {
            ast::ExpressionKind::Reference { expression, is_mutable: false } => expression,
            _ if self.is_array(value, var_types) => value,
            _ => return,
        };
        match target.kind.as_ref() {
            // What a raw pointer does is the program's responsibility.
            ast::TypeKind::Pointer(pointer) if pointer.is_mutable => {
                self.write_through(place, state, var_types)
            }
            // System calls take an address as an integer.
            ast::TypeKind::Primitive(_) if !std::ptr::eq(place, value) => {
                self.write_through(place, state, var_types)
            }
            ast::TypeKind::Slice(_) | ast::TypeKind::Named(_) if Facts::is_view_type(target) => {
                self.assign_through(place, state, var_types);
            }
            _ => {}
        }
    }

    fn is_array(&self, expr: &ast::Expression, var_types: &FxHashMap<String, ast::Type>) -> bool {
        self.place_type(expr, var_types)
            .is_some_and(|ty| matches!(ty.kind.as_ref(), ast::TypeKind::Array(_)))
    }

    /// Makes the local under the place `expr` usable when it was declared
    /// without a value, because `expr` is written through a borrow. What
    /// borrows it may read it first, so a type without a zero value stays
    /// unassigned.
    fn assign_through(
        &self,
        expr: &ast::Expression,
        state: &mut State,
        var_types: &FxHashMap<String, ast::Type>,
    ) {
        if self
            .place_type(expr, var_types)
            .is_none_or(|ty| self.facts.has_zero_value(&ty, &mut Vec::new()))
        {
            self.write_through(expr, state, var_types);
        }
    }

    fn write_through(
        &self,
        expr: &ast::Expression,
        state: &mut State,
        var_types: &FxHashMap<String, ast::Type>,
    ) {
        if self.indirection(expr, var_types).is_none()
            && let Some(place) = place_from_expr(expr)
            && let Some(var) = state.get_mut(&place.local)
        {
            var.assign_part(&place);
        }
    }

    fn place_type(
        &self,
        expr: &ast::Expression,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> Option<ast::Type> {
        self.receiver_type(expr, var_types).or_else(|| expr.ty.get())
    }

    fn is_indirect(
        &self,
        expr: &ast::Expression,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> bool {
        self.place_type(expr, var_types).is_some_and(|ty| {
            matches!(ty.kind.as_ref(), ast::TypeKind::Pointer(_) | ast::TypeKind::Reference(_))
        })
    }

    /// The reference, pointer or view through which the place `expr` is
    /// reached: `p` in `*p`, `p.x` and `p[i].x`. Writing to `expr` reads it.
    fn indirection<'e>(
        &self,
        expr: &'e ast::Expression,
        var_types: &FxHashMap<String, ast::Type>,
    ) -> Option<&'e ast::Expression> {
        let (base, indexed) = match expr.kind.as_ref() {
            ast::ExpressionKind::FieldAccess { object, .. } => (object, false),
            ast::ExpressionKind::Index { object, .. } => (object, true),
            ast::ExpressionKind::Unary { operator: ast::UnaryOperator::Dereference, operand } => {
                (operand, false)
            }
            _ => return None,
        };
        let view = self.is_indirect(base, var_types)
            || indexed
                && self.place_type(base, var_types).is_some_and(|ty| {
                    matches!(ty.kind.as_ref(), ast::TypeKind::Slice(_) | ast::TypeKind::Named(_))
                });
        if view { Some(base) } else { self.indirection(base, var_types) }
    }

    fn pattern_has_move(pattern: &ast::Pattern) -> bool {
        match &pattern.kind {
            ast::PatternKind::Move(_) => true,
            ast::PatternKind::Enum { data, .. } => {
                data.as_ref().is_some_and(|p| Self::pattern_has_move(p))
            }
            ast::PatternKind::Tuple(items) => items.iter().any(Self::pattern_has_move),
            _ => false,
        }
    }
}

/// The variables that the lambdas of a body capture with `move`. Such a variable is
/// empty afterwards, also if its type copies.
#[derive(Default)]
struct CapturedMoves {
    names: FxHashSet<String>,
    /// Where each one is written in a capture list.
    places: FxHashSet<Span>,
}

impl CapturedMoves {
    fn find(body: &ast::Block) -> Self {
        let mut found = Self::default();
        found.block(body);
        found
    }
}

impl<'ast> Visit<'ast> for CapturedMoves {
    fn expression(&mut self, expr: &'ast ast::Expression) {
        if let ast::ExpressionKind::StructLiteral { path, fields } = expr.kind.as_ref()
            && path.last().is_some_and(|name| name.name.starts_with(super::LAMBDA_TYPE_PREFIX))
        {
            for field in fields {
                if let ast::ExpressionKind::Move(value) = field.value.kind.as_ref()
                    && let ast::ExpressionKind::Identifier(name) = value.kind.as_ref()
                {
                    self.names.insert(name.name.clone());
                    self.places.insert(value.span);
                }
            }
        }
        walk_expression(self, expr);
    }
}

/// Finds the variables that can change without an assignment in the order that
/// the checker walks: something borrows them, a closure writes them, or another
/// call shares them. Shadowed variables of one name count as one.
struct UnstableIndexes<'a> {
    facts: &'a Facts,
    names: FxHashSet<String>,
    in_closure: bool,
}

impl UnstableIndexes<'_> {
    fn find(facts: &Facts, body: &ast::Block) -> FxHashSet<String> {
        let mut finder = UnstableIndexes { facts, names: FxHashSet::default(), in_closure: false };
        finder.block(body);
        finder.names
    }

    fn add(&mut self, expr: &ast::Expression) {
        if let ast::ExpressionKind::Identifier(name) = expr.kind.as_ref() {
            self.names.insert(name.name.clone());
        }
    }
}

impl<'ast> Visit<'ast> for UnstableIndexes<'_> {
    fn local(&mut self, local: &'ast ast::LetStatement) {
        if local.is_static
            && let ast::PatternKind::Identifier(name) = &local.pattern.kind
        {
            self.names.insert(name.name.clone());
        }
        walk_local(self, local);
    }

    fn expression(&mut self, expr: &'ast ast::Expression) {
        let span = expr.span;
        let site = (span.file, span.start, span.end, span.expansion);
        match expr.kind.as_ref() {
            ast::ExpressionKind::Reference { expression, .. } => self.add(expression),
            ast::ExpressionKind::MethodCall { receiver, method, .. } => {
                let reads = self.facts.consuming_calls.get(&(site, method.name.clone()))
                    == Some(&true)
                    || self.facts.resolved_callables.get(&site).is_some_and(|call| {
                        call.reference_parameters.contains(&0)
                            && !call.mutable_parameters.contains(&0)
                    });
                if !reads {
                    self.add(receiver);
                }
            }
            ast::ExpressionKind::Binary { left, operator, .. }
                if self.in_closure && operator.is_assignment() =>
            {
                self.add(left);
            }
            ast::ExpressionKind::Lambda { .. } => {
                let outer = std::mem::replace(&mut self.in_closure, true);
                walk_expression(self, expr);
                self.in_closure = outer;
                return;
            }
            _ => {}
        }
        walk_expression(self, expr);
    }
}

/// The longest plain place that `expr` projects from: `v` in `v[next()]`.
fn plain_prefix(expr: &ast::Expression) -> Option<&ast::Expression> {
    if is_plain_place(expr) {
        return Some(expr);
    }
    match expr.kind.as_ref() {
        ast::ExpressionKind::FieldAccess { object, .. }
        | ast::ExpressionKind::Index { object, .. } => plain_prefix(object),
        _ => None,
    }
}

/// A place whose re-evaluation has no effects: a local, its fields, and
/// elements at a literal or local index. A borrow of such a place can be
/// checked again without repeating a move its operands made.
fn is_plain_place(expr: &ast::Expression) -> bool {
    match expr.kind.as_ref() {
        ast::ExpressionKind::Identifier(_) => true,
        ast::ExpressionKind::FieldAccess { object, .. } => is_plain_place(object),
        ast::ExpressionKind::Index { object, index } => {
            is_plain_place(object)
                && matches!(
                    index.kind.as_ref(),
                    ast::ExpressionKind::Literal(_) | ast::ExpressionKind::Identifier(_)
                )
        }
        _ => false,
    }
}

/// The element type of indexing `ty`: an array's or slice's element, or the
/// one type argument of a container such as `Vec<T>`.
/// The type `ty[index]` yields; a tuple field needs a constant index.
/// Binds each bare type name in `pattern` (`Crate<T*>`, `Crate<[T, i64]>`) to
/// the matching part of `actual` (`Crate<Text*>`, so `T` is `Text`). A
/// reference or pointer on
/// one side only is looked through, since typeck may record a borrowed
/// container.
fn bind_type_arguments(
    pattern: &ast::Type,
    actual: &ast::Type,
    bindings: &mut FxHashMap<String, ast::Type>,
) {
    use ast::TypeKind::{Array, Generic, Named, Pointer, Reference, Slice, Tuple};
    match (pattern.kind.as_ref(), actual.kind.as_ref()) {
        (Reference(pattern), Reference(actual)) => {
            bind_type_arguments(&pattern.inner, &actual.inner, bindings);
        }
        (Pointer(pattern), Pointer(actual)) => {
            bind_type_arguments(&pattern.inner, &actual.inner, bindings);
        }
        (Named(named), _)
            if named.path.len() == 1 && named.generics.as_ref().is_none_or(Vec::is_empty) =>
        {
            bindings.insert(named.path[0].name.clone(), actual.clone());
        }
        (Generic(generic), _) if generic.args.is_empty() => {
            bindings.insert(generic.name.name.clone(), actual.clone());
        }
        (Named(pattern), Named(actual)) => {
            let parameters = pattern.generics.as_deref().unwrap_or_default();
            let arguments = actual.generics.as_deref().unwrap_or_default();
            for (parameter, argument) in parameters.iter().zip(arguments) {
                bind_type_arguments(parameter, argument, bindings);
            }
        }
        (Tuple(parameters), Tuple(arguments)) => {
            for (parameter, argument) in parameters.iter().zip(arguments) {
                bind_type_arguments(parameter, argument, bindings);
            }
        }
        (Array(pattern), Array(actual)) => {
            bind_type_arguments(&pattern.element_type, &actual.element_type, bindings);
        }
        (Slice(pattern), Slice(actual)) => {
            bind_type_arguments(&pattern.element_type, &actual.element_type, bindings);
        }
        (Reference(pattern), _) => bind_type_arguments(&pattern.inner, actual, bindings),
        (Pointer(pattern), _) => bind_type_arguments(&pattern.inner, actual, bindings),
        (_, Reference(actual)) => bind_type_arguments(pattern, &actual.inner, bindings),
        (_, Pointer(actual)) => bind_type_arguments(pattern, &actual.inner, bindings),
        _ => {}
    }
}

fn index_element_type(ty: &ast::Type, index: &ast::Expression) -> Option<ast::Type> {
    match ty.kind.as_ref() {
        ast::TypeKind::Tuple(fields) => match index.kind.as_ref() {
            ast::ExpressionKind::Literal(ast::Literal::Integer(position)) => {
                fields.get(usize::try_from(*position).ok()?).cloned()
            }
            _ => None,
        },
        ast::TypeKind::Array(array) => Some(array.element_type.as_ref().clone()),
        ast::TypeKind::Slice(slice) => Some(slice.element_type.as_ref().clone()),
        ast::TypeKind::Named(named) => match named.generics.as_deref() {
            Some([element]) => Some(element.clone()),
            _ => None,
        },
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use crate::{
        lexer, parser::parse_tokens, semantic::typeck::TypeChecker,
        symbol_table::CompilerSymbolTable,
    };

    /// Stand-ins for std.sync's Mutex and Guard, which `shared` and `lock`
    /// lower to, and an owned payload type with borrowing `inspect` and
    /// `peek` overloads beside consuming ones.
    const PRELUDE: &str = "trait Drop { void drop(*self); }\n\
        struct Text { i64 len; }\n\
        impl Drop for Text { void drop(*self) {} }\n\
        impl Text {\n\
          void consume(self) {}\n\
          i64 inspect(&self) { return self.len; }\n\
          i64 inspect(self, i64 tag) { return tag; }\n\
          i64 inspect(&self, Sink sink) { return sink.n; }\n\
          i64 peek(&self) { return self.len; }\n\
          void peek(self, i64 tag, ...) {}\n\
          void absorb(self, i64... rest) {}\n\
        }\n\
        void eat(Text text) {}\n\
        void mixed(&Text seen, Text text) {}\n\
        Text fresh() { Text text; text.len = 0; return text; }\n\
        struct Mutex<T> { T value; }\n\
        impl<T> Mutex<T> {\n\
          Mutex<T> new(T value) { Mutex<T> m; m.value = move value; return m; }\n\
          Guard<T> lock(&self) { Mutex<T>* owner = Ptr<Mutex<T>>(self); Guard<T> g; g.owner = owner; return g; }\n\
        }\n\
        struct Guard<T> { Mutex<T>* owner; }\n\
        impl<T> Guard<T> { T* get_ptr(&self) { return &self.owner.value; } }\n\
        enum Bin { Full(Text); Empty; }\n\
        struct Sink { i64 n; }\n\
        impl Sink { void take(&self, Text text) {} }\n\
        struct Slot<T> { T value; }\n\
        impl<T{Copy}> Slot<T> { T get(&self) { return self.value; } }\n\
        struct Shelf { Text items[2]; }\n\
        Shelf shelf() { Shelf s; s.items[0] = fresh(); s.items[1] = fresh(); return s; }\n\
        i64 pick() { return 0; }\n\
        void keep(&Text seen, Shelf shelf) {}\n\
        trait IndexedAccess { type Item; Item __index_get(*self, i64 index); \
          void __index_set(*self, i64 index, Item value); }\n\
        struct Bag<T> { T* data; }\n\
        struct Card { Text text; i64 n; }\n\
        struct Other { Text n; }\n\
        struct Inner { Bag<Text> items; }\n\
        struct Outer { Inner inner; }\n\
        struct Count<T> { i64* data; }\n\
        impl<T> IndexedAccess for Count<T> {\n\
          type Item = i64;\n\
          i64 __index_get(*self, i64 index) { return self.data[index]; }\n\
          void __index_set(*self, i64 index, i64 value) { self.data[index] = value; }\n\
        }\n\
        struct Wrap<T> { Text keep; T inner; }\n\
        struct Crate<T> { Wrap<T>* data; }\n\
        impl<T> IndexedAccess for Crate<T> {\n\
          type Item = Wrap<T>;\n\
          Wrap<T> __index_get(*self, i64 index) { return move self.data[index]; }\n\
          void __index_set(*self, i64 index, Wrap<T> value) { self.data[index] = move value; }\n\
        }\n\
        void sink<U>(U value) {}\n\
        struct Deck<T> { Card* data; }\n\
        impl<T> IndexedAccess for Deck<T> {\n\
          type Item = Card;\n\
          Card __index_get(*self, i64 index) { return move self.data[index]; }\n\
          void __index_set(*self, i64 index, Card value) { self.data[index] = move value; }\n\
        }\n\
        impl<T> IndexedAccess for Bag<T> {\n\
          type Item = T;\n\
          T __index_get(*self, i64 index) { return move self.data[index]; }\n\
          void __index_set(*self, i64 index, T value) { self.data[index] = move value; }\n\
        }\n";

    /// Messages from the type checker and from the move checker, kept apart
    /// because each reports some moves out of a lock.
    #[derive(Debug)]
    struct Errors {
        types: Vec<String>,
        moves: Vec<String>,
    }

    fn errors_in(body: &str) -> Errors {
        errors_with_items("", body)
    }

    /// Like `errors_in`, with top-level `items` declared before `demo`. As in
    /// the driver, generic instances are appended before move checking.
    fn errors_with_items(items: &str, body: &str) -> Errors {
        let source = format!("{PRELUDE}{items}i64 demo() {{\n{body}\nreturn 0;\n}}\n");
        let tokens = lexer::lex(&source).expect("probe should lex");
        let mut program = parse_tokens(tokens).expect("probe should parse");
        TypeChecker::resolve_type_aliases_in_program(&mut program);
        let mut checker = TypeChecker::new();
        let mut symbols = CompilerSymbolTable::new();
        let (types, mut monomorphs) = checker.check_program_with_table(&program, &mut symbols);
        let rewrites = checker.take_rewrites();
        program.items.iter_mut().for_each(|item| rewrites.write_type_arguments(item));
        let inferred_lets = checker.take_inferred_lets();
        crate::semantic::typeck::populate_inferred_let_types(&mut program, &inferred_lets);
        crate::semantic::monomorph::refresh_monomorph_bodies(&mut monomorphs, &program);
        let items = crate::semantic::monomorph::append_monomorphs(
            &mut program,
            &monomorphs,
            &[],
            &Default::default(),
            &mut checker,
        )
        .unwrap_or_else(|errors| panic!("{}", errors[0].message));
        let instances = crate::parser::ast::Program {
            attributes: Vec::new(),
            items,
            comments: Vec::new(),
            span: program.span,
        };
        let _ = checker.check_program_with_table(&instances, &mut symbols);
        let moves = super::analyze_program_with_imports(
            &program,
            &[],
            checker.consuming_method_calls(),
            checker.indexed_elements(),
            checker.field_rvalue_types(),
            checker.scrutinee_types(),
            checker.resolved_callables(),
        )
        .errors;
        Errors {
            types: types.into_iter().map(|error| error.message).collect(),
            moves: moves.into_iter().map(|error| error.message).collect(),
        }
    }

    /// Errors for `arms`, the arms of a match on a locked `Bin`.
    fn locked_match_errors(arms: &str) -> Errors {
        errors_in(&format!(
            "Text text = fresh(); Bin initial = Bin.Full(move text);\n\
             shared Bin state = move initial;\n\
             lock state as value {{ match value {{ {arms} }}; }}"
        ))
    }

    /// A heap container keeps owning an element read by index; only Copy
    /// elements leave by indexing.
    #[test]
    fn an_owned_element_cannot_leave_a_container_by_index() {
        for (container, misuse) in [
            ("Bag<Text>", "Bag<Text> bag; Text t = move bag[0];"),
            ("Bag<Text>", "Bag<Text> bag; eat(move bag[0]);"),
            ("Bag<Text>", "Bag<Text> bag; Text t = bag[pick()];"),
            ("Bag<Card>", "Bag<Card> bag; Text t = move bag[0].text;"),
            ("Bag<Card>", "Bag<Card> bag; eat(move bag[0].text);"),
            ("Bag<Card>", "Bag<Bag<Card>> bags; eat(move bags[0][0].text);"),
            ("Deck<i64>", "Deck<i64> deck; eat(move deck[0].text);"),
            ("Bag<Text>", "Bag<Outer> boxes; eat(move boxes[0].inner.items[0]);"),
        ] {
            let rejected = super::msg::cannot_move_out_of_indexed_element(container);
            let errors = errors_in(misuse);
            assert!(errors.moves.contains(&rejected), "{misuse}: {errors:?}");
        }
        for control in [
            "Bag<i64> bag = {}; i64 n = bag[0];",
            "Bag<Text> bag = {}; i64 n = bag[0].inspect();",
            "Bag<Card> bag = {}; i64 n = bag[0].n;",
            "Bag<Card> bag = {}; i64 n = bag[0].text.inspect();",
            "Bag<Bag<Card>> bags = {}; i64 n = bags[0][0].n;",
            "Deck<i64> deck = {}; i64 n = deck[0].n;",
            // `Item` is Card, whose `n` is i64, though Other's `n` is owned.
            "Deck<Other> deck = {}; i64 n = deck[0].n;",
            "Count<Text> counts = {}; i64 n = counts[0];",
            "Bag<Outer> boxes = {}; i64 n = boxes[0].inner.items[0].inspect();",
        ] {
            let errors = errors_in(control);
            assert!(errors.types.is_empty() && errors.moves.is_empty(), "{control}: {errors:?}");
        }
    }

    /// An instance of a generic body shares the body's index spans; its
    /// element type follows its own container, so `Crate<Text>`'s owned
    /// `inner` cannot leave by index although `Crate<T>`'s may be Copy.
    #[test]
    fn an_element_move_is_checked_against_every_instantiation() {
        let pull = "void pull<T>(Crate<T> crate) { sink(crate[0].inner); }\n\
                    struct Rack<T> { T* data; }\n\
                    impl<T> IndexedAccess for Rack<T*> {\n\
                      type Item = T;\n\
                      T __index_get(*self, i64 index) { return *(self.data[index]); }\n\
                      void __index_set(*self, i64 index, T value) {}\n\
                    }\n\
                    void unrack<T>(Rack<T*> rack) { sink(rack[0]); }\n\
                    void pair<T>(Crate<[T, i64]> crate) { sink(crate[0].inner); }\n";
        for (body, container, owned) in [
            ("Crate<i64> copies; pull(copies);", "Crate<Text>", false),
            (
                "Crate<i64> copies; Crate<Text> texts; pull(copies); pull(texts);",
                "Crate<Text>",
                true,
            ),
            // The parameter sits under a pointer in the impl's container.
            ("Rack<i64*> copies; unrack(copies);", "Rack<Text*>", false),
            ("Rack<Text*> texts; unrack(texts);", "Rack<Text*>", true),
            // The parameter sits inside a tuple argument.
            ("Crate<[i64, i64]> copies; pair(copies);", "Crate<[Text, i64]>", false),
            ("Crate<[Text, i64]> texts; pair(texts);", "Crate<[Text, i64]>", true),
        ] {
            let rejected = super::msg::cannot_move_out_of_indexed_element(container);
            let errors = errors_with_items(pull, body);
            assert!(errors.types.is_empty(), "{body}: {errors:?}");
            assert_eq!(errors.moves.contains(&rejected), owned, "{body}: {errors:?}");
        }
    }

    #[test]
    fn a_locked_payload_cannot_leave_its_lock() {
        let moved = crate::diagnostics::messages::move_out_of_lock("payload");
        for arms in [
            "Full(payload): eat(move payload), Empty: {}",
            "Full(payload): payload.consume(), Empty: {}",
            "Full(payload): payload.inspect(1), Empty: 0",
            "Full(payload): { { i64 payload = 0; } eat(move payload); }, Empty: {}",
            // A statement-position match's arm result is consumed.
            "Full(payload): payload, Empty: fresh()",
            "Full(payload): [payload, 0], Empty: [fresh(), 0]",
            "Full(payload): { Text out = true ? payload : fresh(); }, Empty: {}",
            "Full(payload): { for (Text item = move payload; false; ) {} }, Empty: {}",
            // The loop header's binding ends with the loop.
            "Full(payload): { for (i64 payload = 0; payload < 1; payload += 1) {} eat(move payload); }, \
             Empty: {}",
        ] {
            let errors = locked_match_errors(arms);
            assert!(errors.moves.contains(&moved), "{arms}: {errors:?}");
        }
    }

    #[test]
    fn a_locked_field_or_element_cannot_leave_its_lock() {
        let cases = [
            ("pair[...]", "Text out = pair[0];"),
            ("payload", "match pair[0] { Full(move payload): {}, Empty: {} };"),
        ];
        for (place, body) in cases {
            let errors = errors_in(&format!(
                "[Bin, i64] init = [Bin.Full(fresh()), 1];\n\
                 Mutex<[Bin, i64]> state = Mutex<[Bin, i64]>.new(move init);\n\
                 lock state as pair {{ {body} }}"
            ));
            let moved = crate::diagnostics::messages::move_out_of_lock(place);
            assert!(
                errors.types.contains(&moved) || errors.moves.contains(&moved),
                "{body}: {errors:?}"
            );
        }
        let errors = errors_in(
            "Sink k; shared Sink sinks = move k; shared Text state = fresh();\n\
             lock sinks as sink { lock state as text { sink.take(text); } }",
        );
        let moved = crate::diagnostics::messages::move_out_of_lock("text");
        assert!(errors.moves.contains(&moved), "{errors:?}");
    }

    #[test]
    fn a_returned_enum_types_its_payload_bindings() {
        // A scrutinee with no root local, a call or a field of one, still
        // gives its arm's bindings owners, so passing one on moves it.
        let items = "enum Twin { Both(Text, Text); Neither; }\n\
                     struct Holder { Twin twin; }\n\
                     Twin make_twin() { return Twin.Both(fresh(), fresh()); }\n\
                     Holder make_holder() { Holder h; h.twin = make_twin(); return move h; }\n";
        for scrutinee in ["make_twin()", "make_holder().twin"] {
            let twice = format!(
                "match {scrutinee} {{ Both(move a, b): {{ Text kept = move b; Text again = move b; }}, Neither: {{}} }};"
            );
            let errors = errors_with_items(items, &twice);
            assert!(errors.types.is_empty(), "{twice}: {errors:?}");
            assert!(
                errors.moves.contains(&crate::diagnostics::messages::use_of_moved_value("b")),
                "{twice}: {errors:?}"
            );
        }
    }

    #[test]
    fn a_generic_instance_types_its_scrutinee_bindings() {
        // Each instance of a generic function sees its own concrete
        // scrutinee type, so an owning payload binding moves on first use.
        let items = "enum Twin<T> { Both(T, T); Neither; }\n\
                     void eat<T>(T x) {}\n\
                     Twin<T> pair<T>(T a, T b) { return Twin<T>.Both(move a, move b); }\n\
                     void run<T>(T a, T b) {\n\
                         match pair<T>(move a, move b) { Both(move x, y): { eat<T>(move y); eat<T>(move y); }, Neither: {} };\n\
                     }\n";
        let errors = errors_with_items(items, "run<Text>(fresh(), fresh());");
        assert!(errors.types.is_empty(), "{errors:?}");
        assert!(
            errors.moves.contains(&crate::diagnostics::messages::use_of_moved_value("y")),
            "{errors:?}"
        );
    }

    #[test]
    fn a_bare_owned_value_suggests_the_fix_that_fits() {
        use crate::diagnostics::messages as msg;
        let items = "trait Clone { Self clone(&self); }\n\
                     impl Clone for Text { Text clone(&self) { return fresh(); } }\n\
                     struct Pair { Text left; i64 right; }\nvoid keep_pair(Pair p) {}\n";
        let needs_move = |name| vec![msg::owned_value_needs_move(name)];
        let needs_clone = |name| vec![msg::owned_value_needs_clone(name)];
        for (body, expected) in [
            ("Text t = fresh(); Text u = t;", needs_move("t")),
            ("Text t = fresh(); eat(t); i64 n = t.inspect();", needs_clone("t")),
            ("Text t = fresh(); eat(t); t = fresh(); i64 n = t.inspect();", needs_move("t")),
            ("Text t = fresh(); bool f = true; while (f) { eat(t); }", needs_clone("t")),
            ("Text t = fresh(); bool f = true; while (f) { eat(t); break; }", needs_move("t")),
            (
                "Text t = fresh(); bool f = true; if (f) { eat(t); } else { t.inspect(); }",
                needs_move("t"),
            ),
            // Another field stays usable, so only a use of this one counts.
            (
                "Pair p = { .left = fresh(), .right = 1 }; eat(p.left); i64 n = p.right;",
                needs_move("p.left"),
            ),
            (
                "Pair p = { .left = fresh(), .right = 1 }; eat(p.left); eat(move p.left);",
                needs_clone("p.left"),
            ),
            // Each bare use is told about once, with its own fix.
            (
                "Text t = fresh(); eat(t); eat(t);",
                vec![msg::owned_value_needs_clone("t"), msg::owned_value_needs_move("t")],
            ),
            (
                "Pair p = { .left = fresh(), .right = 1 }; keep_pair(p); i64 n = p.right;",
                vec![msg::owned_value_needs_borrow("p", "'Pair'")],
            ),
        ] {
            let errors = errors_with_items(items, body);
            assert!(errors.types.is_empty(), "{body}: {errors:?}");
            assert_eq!(errors.moves, expected, "{body}");
        }
    }

    #[test]
    fn a_locked_payload_can_be_borrowed_and_shadowed() {
        for arms in [
            "Full(payload): payload.inspect(), Empty: 0",
            "Full(payload): { i64 seen = match 0 { payload: payload }; }, Empty: {}",
            "Full(payload): { i64 payload = 1; i64 seen = payload; }, Empty: {}",
        ] {
            let errors = locked_match_errors(arms);
            assert!(errors.types.is_empty() && errors.moves.is_empty(), "{arms}: {errors:?}");
        }
    }

    #[test]
    fn a_value_declared_without_one_must_be_assigned_on_every_path() {
        let uninit = crate::diagnostics::messages::use_of_uninitialized_value("t");
        let maybe = crate::diagnostics::messages::use_of_possibly_uninitialized_value("t");
        let items = "void fill(Text* out) {}\nvoid refill(&mut Text out) {}\n\
                     void fill_after(i64 n, Text* out) {}\n\
                     bool init(Text* out) { return true; }\n";
        for (body, expected) in [
            ("Text t; eat(move t);", &uninit),
            ("Text t; i64 n = t.inspect();", &uninit),
            ("Text t; fill_after(t.len, &t);", &uninit),
            (
                "Text t; bool f = true; if (f) {} else { t = fresh(); eat(move t); } t.len = 3; eat(move t);",
                &crate::diagnostics::messages::use_of_moved_value("t"),
            ),
            (
                "Text t; bool f = true; if (f) { t = fresh(); eat(move t); } else {} t.len = 3; eat(move t);",
                &crate::diagnostics::messages::use_of_moved_value("t"),
            ),
            ("Text t; bool f = true; if (f) { t = fresh(); } eat(move t);", &maybe),
            ("Text t; bool f = true; while (f) { t = fresh(); f = false; } eat(move t);", &maybe),
            ("Text t; bool f = true; bool ok = f ? init(&t) : false; eat(move t);", &maybe),
            ("Text t; bool f = true; bool ok = f && init(&t); eat(move t);", &maybe),
            ("Text t; bool f = true; bool ok = f || init(&t); eat(move t);", &maybe),
            ("bool f = true; for (Text t; f; ) { eat(move t); break; }", &uninit),
        ] {
            let errors = errors_with_items(items, body);
            assert!(errors.moves.contains(expected), "{body}: {errors:?}");
        }
        // Writing a field zero-fills the rest, on whichever path it runs; a
        // pointer or `&mut` argument may initialize the value.
        for body in [
            "Text t; bool f = true; if (f) { t = fresh(); } else { t = fresh(); } eat(move t);",
            "Text t; bool f = true; if (f) { t = fresh(); } else { return 0; } eat(move t);",
            "Text t; t.len = 3; eat(move t);",
            "Text t; bool f = true; if (f) { t.len = 3; } eat(move t);",
            "Text t; fill(&t); eat(move t);",
            "Text t; refill(&mut t); eat(move t);",
            "Text t; fill_after(0, &t); eat(move t);",
            "Text t; bool f = true; bool ok = f ? init(&t) : init(&t); eat(move t);",
            "Text t; bool ok = init(&t) && true; eat(move t);",
            "Text t = fresh(); eat(move t); bool f = true; \
             if (f) { t = fresh(); } else { t = fresh(); } eat(move t);",
        ] {
            let errors = errors_with_items(items, body);
            assert!(errors.moves.is_empty(), "{body}: {errors:?}");
        }
    }

    #[test]
    fn a_borrowing_overload_keeps_its_receiver() {
        let errors =
            errors_in("Text text = fresh(); i64 a = text.inspect(); i64 b = text.inspect();");
        assert!(errors.types.is_empty() && errors.moves.is_empty(), "{errors:?}");
        // A bare `...` adds no parameter, so `peek()` fits only the borrow.
        let errors = errors_in("Text text = fresh(); i64 a = text.peek(); i64 b = text.peek();");
        assert!(errors.types.is_empty() && errors.moves.is_empty(), "{errors:?}");
        // Typeck's choice decides between overloads of one arity.
        let errors = errors_in(
            "Text text = fresh(); Sink k = {}; i64 a = text.inspect(k); i64 b = text.inspect(k);",
        );
        assert!(errors.types.is_empty() && errors.moves.is_empty(), "{errors:?}");
        for consumed in
            ["text.inspect(1);", "text.peek(1);", "text.absorb();", "text.absorb(1, 2);"]
        {
            let errors =
                errors_in(&format!("Text text = fresh(); {consumed} i64 b = text.inspect();"));
            assert!(errors.types.is_empty(), "{consumed}: {errors:?}");
            assert!(
                errors.moves.iter().any(|message| message.contains("moved value 'text'")),
                "{consumed}: {errors:?}"
            );
        }
    }

    #[test]
    fn moves_follow_transfers_and_every_loop_exit() {
        for misuse in [
            "Text t = fresh(); Text u = move t; i64 n = t.inspect();",
            "Text t = fresh(); Text u = fresh(); u = move t; i64 n = t.inspect();",
            "Text t = fresh(); Mutex<Text> m = { .value = move t }; i64 n = t.inspect();",
            "Text t = fresh(); while (true) { eat(move t); }",
            "Text t = fresh(); while (true) { eat(move t); break; } i64 n = t.inspect();",
            "Text t = fresh(); i64 i = 0; while (i < 2) { i += 1; if (i == 1) { eat(move t); continue; } } \
             i64 n = t.inspect();",
            "Text t = fresh(); { defer eat(move t); } i64 n = t.inspect();",
            "Text t = fresh(); defer t.inspect(); eat(move t);",
            "Text t = fresh(); mixed(&t, move t);",
        ] {
            let errors = errors_in(misuse);
            assert!(
                errors.moves.iter().any(|message| message.contains("moved value 't'")),
                "{misuse}: {errors:?}"
            );
        }
        for control in [
            "Text t = fresh(); Text u = move t; t = fresh(); i64 n = t.inspect();",
            "Text t = fresh(); i64 i = 0; while (i < 2) { eat(move t); t = fresh(); i += 1; } \
             i64 n = t.inspect();",
            "Text t = fresh(); while (true) { eat(move t); break; }",
            "Text t = fresh(); { defer t.inspect(); } eat(move t);",
            "Text t = fresh(); Text u = fresh(); mixed(&t, move u); eat(move t);",
        ] {
            let errors = errors_in(control);
            assert!(errors.types.is_empty() && errors.moves.is_empty(), "{control}: {errors:?}");
        }
    }

    #[test]
    fn move_bindings_of_a_multi_payload_variant_are_owned() {
        let items = "enum Twin { Both(Text, Text); Neither; }\n";
        let control = "Twin w = Twin.Both(fresh(), fresh()); \
                       match w { Both(move a, b): { eat(move a); i64 n = b.inspect(); }, Neither: {} };";
        let errors = errors_with_items(items, control);
        assert!(errors.types.is_empty() && errors.moves.is_empty(), "{control}: {errors:?}");
        let misuse = "Twin w = Twin.Both(fresh(), fresh()); \
                      match w { Both(a, move b): { eat(move b); i64 n = b.inspect(); }, Neither: {} };";
        let errors = errors_with_items(items, misuse);
        assert!(errors.types.is_empty(), "{misuse}: {errors:?}");
        assert!(errors.moves.iter().any(|error| error.contains("'b'")), "{misuse}: {errors:?}");
        // The arm takes the scrutinee's payloads, so the scrutinee is
        // moved-from afterwards, while a Copy payload that reuses its name
        // stays readable inside the arm.
        let reuse = "Twin w = Twin.Both(fresh(), fresh()); \
                     match w { Both(move a, b): { eat(move a); eat(move b); }, Neither: {} }; \
                     match w { Both(a, b): {}, Neither: {} };";
        let errors = errors_with_items(items, reuse);
        assert!(errors.moves.iter().any(|error| error.contains("'w'")), "{reuse}: {errors:?}");
        // A later arm's field move still reaches the join when an earlier
        // arm already moved another field of the same root.
        let items = "enum Twin { Both(Text, Text); Neither; }\n\
                     struct Holder { Twin twin; Text other; }\n";
        let joined = "Holder h; h.twin = Twin.Both(fresh(), fresh()); h.other = fresh(); \
                      match h.twin { Both(move a, b): { eat(move a); eat(move b); }, \
                      Neither: { eat(move h.other); } }; eat(move h.other);";
        let errors = errors_with_items(items, joined);
        assert!(errors.types.is_empty(), "{joined}: {errors:?}");
        assert!(
            errors
                .moves
                .contains(&crate::diagnostics::messages::use_of_possibly_moved_value("h.other")),
            "{joined}: {errors:?}"
        );
        let items = "enum Mixed { Both(i64, Text); Neither; }\n";
        let shadow = "Mixed w = Mixed.Both(4, fresh()); \
                      match w { Both(w, move leaf): { i64 n = w; eat(move leaf); }, Neither: {} };";
        let errors = errors_with_items(items, shadow);
        assert!(errors.types.is_empty() && errors.moves.is_empty(), "{shadow}: {errors:?}");
        // A borrowed payload binding hides a moved-from local of its name,
        // and an exhaustive match that reinitializes it in every arm leaves
        // it live.
        for control in [
            "Mixed w = Mixed.Both(4, fresh()); \
             match w { Both(n, move leaf): { eat(move leaf); }, Neither: {} }; \
             Mixed m = Mixed.Both(5, fresh()); \
             match m { Both(w, leaf): { i64 n = w; }, Neither: {} };",
            "Mixed w = Mixed.Both(4, fresh()); \
             match w { Both(n, move leaf): { eat(move leaf); }, Neither: {} }; \
             Mixed m = Mixed.Neither; \
             match m { Both(n, leaf): { w = Mixed.Neither; }, Neither: { w = Mixed.Neither; } }; \
             match w { Both(n, leaf): {}, Neither: {} };",
        ] {
            let errors = errors_with_items(items, control);
            assert!(errors.types.is_empty() && errors.moves.is_empty(), "{control}: {errors:?}");
        }
        for (misuse, expected) in [
            // An arm that leaves `w` moved.
            (
                "Mixed w = Mixed.Both(4, fresh()); \
             match w { Both(n, move leaf): { eat(move leaf); }, Neither: {} }; \
             Mixed m = Mixed.Neither; \
             match m { Both(n, leaf): { w = Mixed.Neither; }, Neither: {} }; \
             match w { Both(n, leaf): {}, Neither: {} };",
                crate::diagnostics::messages::use_of_possibly_moved_value("w"),
            ),
            // A payload move from an array element moves the element.
            (
                "Mixed items[2]; items[0] = Mixed.Both(4, fresh()); \
             match items[0] { Both(n, move leaf): { eat(move leaf); }, Neither: {} }; \
             match items[0] { Both(n, leaf): {}, Neither: {} };",
                crate::diagnostics::messages::use_of_possibly_moved_value("items[0]"),
            ),
        ] {
            let errors = errors_with_items(items, misuse);
            assert!(errors.types.is_empty(), "{misuse}: {errors:?}");
            assert!(errors.moves.contains(&expected), "{misuse}: {errors:?}");
        }
        // One arm moving a whole field outweighs another moving part of it.
        let items = "enum Twin { Both(Text, Text); Neither; }\n\
                     struct Nest { i64 id; Twin twin; }\n\
                     struct Holder { Nest inner; }\n";
        let partial = "Holder h; h.inner.twin = Twin.Both(fresh(), fresh()); bool f = true; \
                       if (f) { match h.inner.twin { Both(move a, b): { eat(move a); eat(move b); }, \
                       Neither: {} }; } else { Nest gone = move h.inner; } i64 n = h.inner.id;";
        let errors = errors_with_items(items, partial);
        assert!(errors.types.is_empty(), "{partial}: {errors:?}");
        assert!(
            errors
                .moves
                .contains(&crate::diagnostics::messages::use_of_possibly_moved_value("h.inner.id")),
            "{partial}: {errors:?}"
        );
        // A borrowed payload stays owned by the matched enum, so a nested arm
        // cannot move its payloads; one bound with `move` can.
        let items = "enum Twin { Both(Text, Text); Neither; }\n\
                     enum Parcel { Held(Twin); Empty; }\n";
        let nested = "Twin w = Twin.Neither; Parcel c = Parcel.Held(Twin.Both(fresh(), fresh())); \
                      match c { Held(w): { match w { Both(move a, b): { Text kept = move a; eat(move a); }, \
                      Neither: {} }; }, Empty: {} };";
        let errors = errors_with_items(items, nested);
        assert!(
            errors
                .moves
                .contains(&crate::diagnostics::messages::cannot_move_out_of_borrowed_payload("w")),
            "{nested}: {errors:?}"
        );
        let owned = "Parcel c = Parcel.Held(Twin.Both(fresh(), fresh())); \
                     match c { Held(move w): { match w { Both(move a, b): { eat(move a); eat(move b); }, \
                     Neither: {} }; }, Empty: {} };";
        let errors = errors_with_items(items, owned);
        assert!(errors.types.is_empty() && errors.moves.is_empty(), "{owned}: {errors:?}");
        // A heap container keeps its elements.
        let items = "enum Twin { Both(Text, Text); Neither; }\n";
        let container = "Bag<Twin> bag; \
                         match bag[0] { Both(move a, b): { eat(move a); }, Neither: {} };";
        let errors = errors_with_items(items, container);
        assert!(errors.types.is_empty(), "{container}: {errors:?}");
        assert!(
            errors.moves.contains(
                &crate::diagnostics::messages::cannot_move_out_of_indexed_element("Bag<Twin>")
            ),
            "{container}: {errors:?}"
        );
        // A guard that consumes the scrutinee leaves nothing for a later arm
        // to take, and a field of a holder with a destructor stays whole.
        let items = "enum Twin { Both(Text, Text); Neither; }\n\
                     struct Kept { Twin twin; }\n\
                     impl Drop for Kept { void drop(*self) {} }\n\
                     bool used(Twin t) { return false; }\n";
        for (misuse, expected) in [
            (
                "Twin w = Twin.Both(fresh(), fresh()); \
                 match w { Both(a, b), used(move w): {}, Both(move a, b): { eat(move a); eat(move b); }, \
                 Neither: {} };",
                "'w'",
            ),
            (
                "Kept k; k.twin = Twin.Both(fresh(), fresh()); \
                 match k.twin { Both(move a, b): { eat(move a); eat(move b); }, Neither: {} };",
                "implements Drop",
            ),
        ] {
            let errors = errors_with_items(items, misuse);
            assert!(errors.types.is_empty(), "{misuse}: {errors:?}");
            assert!(
                errors.moves.iter().any(|error| error.contains(expected)),
                "{misuse}: {errors:?}"
            );
        }
        // An arm after an unguarded catch-all never runs.
        let unreachable = "Twin w = Twin.Both(fresh(), fresh()); \
                           match w { _: {}, Both(move a, b): { eat(move a); eat(move b); } }; \
                           match w { Both(a, b): {}, Neither: {} };";
        let errors = errors_with_items(items, unreachable);
        assert!(errors.types.is_empty() && errors.moves.is_empty(), "{unreachable}: {errors:?}");
        let unreachable = "Kept k; k.twin = Twin.Both(fresh(), fresh()); \
                           match k.twin { _: {}, Both(move a, b): { eat(move a); eat(move b); } };";
        let errors = errors_with_items(items, unreachable);
        assert!(errors.types.is_empty() && errors.moves.is_empty(), "{unreachable}: {errors:?}");
        // A value scrutinee runs once, so a later move arm after a guard
        // does not consume its operands again.
        let items = "enum Twin { Both(Text, Text); Neither; }\n\
                     Twin pass(Twin t) { return t; }\n\
                     bool ok() { return true; }\n";
        let once = "Twin w = Twin.Both(fresh(), fresh()); \
                    match pass(move w) { Both(a, b), ok(): {}, Both(move a, b): { eat(move a); eat(move b); }, \
                    Neither: {} };";
        let errors = errors_with_items(items, once);
        assert!(errors.types.is_empty() && errors.moves.is_empty(), "{once}: {errors:?}");
        let items = "enum Twin { Both(Text, Text); Neither; }\n\
                     i64 index(Text t) { return 0; }\n";
        let once = "Twin items[2]; items[0] = Twin.Both(fresh(), fresh()); items[1] = Twin.Neither; Text probe = fresh(); \
                    match items[index(move probe)] { Neither, false: {}, \
                    Both(move a, b): { eat(move a); eat(move b); }, Neither: {} };";
        let errors = errors_with_items(items, once);
        assert!(errors.types.is_empty() && errors.moves.is_empty(), "{once}: {errors:?}");
        // A nested block's shadow ends with the block, so the borrowed
        // payload binding is borrowed again after it.
        let items = "enum Twin { Both(Text, Text); Neither; }\n\
                     enum Parcel { Held(Twin); Empty; }\n";
        let shadowed = "Parcel c = Parcel.Held(Twin.Both(fresh(), fresh())); \
                        match c { Held(w): { if (true) { Twin w = Twin.Neither; } \
                        match w { Both(move a, b): { eat(move a); eat(move b); }, Neither: {} }; }, \
                        Empty: {} };";
        let errors = errors_with_items(items, shadowed);
        assert!(
            errors
                .moves
                .contains(&crate::diagnostics::messages::cannot_move_out_of_borrowed_payload("w")),
            "{shadowed}: {errors:?}"
        );
        // So does an inner arm's owned binding of the same name.
        let shadowed = "Parcel c = Parcel.Held(Twin.Both(fresh(), fresh())); \
                        Parcel q = Parcel.Held(Twin.Neither); \
                        match c { Held(w): { match q { Held(move w): {}, Empty: {} }; \
                        match w { Both(move a, b): { eat(move a); eat(move b); }, Neither: {} }; }, \
                        Empty: {} };";
        let errors = errors_with_items(items, shadowed);
        assert!(
            errors
                .moves
                .contains(&crate::diagnostics::messages::cannot_move_out_of_borrowed_payload("w")),
            "{shadowed}: {errors:?}"
        );
        // Implicit and explicit non-Copy moves out of a borrowed payload fail.
        for misuse in [
            "Parcel c = Parcel.Held(Twin.Neither); \
             match c { Held(w): { Twin taken = w; }, Empty: {} };",
            "Parcel c = Parcel.Held(Twin.Neither); \
             match c { Held(w): { Twin taken = move w; }, Empty: {} };",
            "Parcel c = Parcel.Held(Twin.Neither); \
             Twin out = match c { Held(w): w, Empty: Twin.Neither };",
            "Parcel c = Parcel.Held(Twin.Neither); \
             match c { Held(w): { match w { Both(move w, b): { eat(move w); eat(move b); }, Neither: {} }; }, Empty: {} };",
            "Parcel c = Parcel.Held(Twin.Neither); \
             match c { Held(w): { eat(move w); }, Empty: {} };",
        ] {
            let errors = errors_with_items(items, misuse);
            assert!(
                errors.moves.contains(
                    &crate::diagnostics::messages::cannot_move_out_of_borrowed_payload("w")
                ),
                "{misuse}: {errors:?}"
            );
        }
        // Returning either result of a conditional takes it.
        let returning = format!(
            "{items}Twin give(Parcel c, bool f) {{ \
             match c {{ Held(w): {{ return f ? w : Twin.Neither; }}, Empty: {{}} }}; \
             return Twin.Neither; }}\n"
        );
        let errors = errors_with_items(&returning, "");
        assert!(
            errors
                .moves
                .contains(&crate::diagnostics::messages::cannot_move_out_of_borrowed_payload("w")),
            "{returning}: {errors:?}"
        );
        // An element reached through an index stays owned by the payload,
        // unless the arm takes the payload or the element is Copy.
        let shelf = "struct Rack { Text items[2]; i64 counts[2]; }\n\
                     enum Stock { Held(Rack); Empty; }\n";
        let stocked = "Rack s; s.items[0] = fresh(); s.items[1] = fresh(); \
                       s.counts[0] = 1; s.counts[1] = 2; Stock c = Stock.Held(move s); ";
        for misuse in [
            "match c { Held(w): { eat(move w.items[0]); }, Empty: {} };",
            "match c { Held(w): { Text x = move w.items[1]; }, Empty: {} };",
        ] {
            let body = format!("{stocked}{misuse}");
            let errors = errors_with_items(shelf, &body);
            assert!(errors.types.is_empty(), "{body}: {errors:?}");
            assert!(
                errors.moves.contains(
                    &crate::diagnostics::messages::cannot_move_out_of_borrowed_payload("w")
                ),
                "{body}: {errors:?}"
            );
        }
        for accepted in [
            "match c { Held(move w): { eat(move w.items[0]); }, Empty: {} };",
            "match c { Held(w): { i64 n = w.counts[1]; }, Empty: {} };",
        ] {
            let body = format!("{stocked}{accepted}");
            let errors = errors_with_items(shelf, &body);
            assert!(errors.types.is_empty() && errors.moves.is_empty(), "{body}: {errors:?}");
        }
    }

    #[test]
    fn moves_follow_conditionals_headers_defers_and_payload_bindings() {
        for (misuse, name) in [
            (
                "Text t = fresh(); bool f = true; Text u = f ? move t : fresh(); i64 n = t.inspect();",
                "t",
            ),
            ("Text t = fresh(); for (Text u = move t; false; ) {} i64 n = t.inspect();", "t"),
            (
                "Text t = fresh(); while (true) { eat(move t); { Text t = fresh(); break; } } i64 n = t.inspect();",
                "t",
            ),
            (
                "Text t = fresh(); defer t.inspect(); eat(move t); { Text t = fresh(); return 0; }",
                "t",
            ),
            (
                "Bin b = Bin.Full(fresh()); \
                 match b { Full(move p): { eat(move p); i64 n = p.inspect(); }, Empty: {} };",
                "p",
            ),
            // A value block hands out its result before its defers run.
            (
                "Bin b = Bin.Empty; \
                 Text out = match b { Full(x): { Text leaf = fresh(); defer eat(move leaf); move leaf; }, \
                 Empty: fresh() };",
                "leaf",
            ),
            (
                "Text t = fresh(); Bin b = Bin.Empty; \
                 Text out = match b { Full(x): { move t; }, Empty: fresh() }; i64 n = t.inspect();",
                "t",
            ),
            // A match arm and a conditional argument pass the taken value on.
            (
                "Text t = fresh(); Bin b = Bin.Empty; \
                 Text out = match b { Full(x): move t, Empty: fresh() }; i64 n = t.inspect();",
                "t",
            ),
            (
                "Text t = fresh(); bool f = true; eat(f ? move t : fresh()); i64 n = t.inspect();",
                "t",
            ),
            (
                "Text t = fresh(); Optional<Text> none = Optional<Text>.None; Text u = none ? move t; \
                 i64 n = t.inspect();",
                "t",
            ),
            (
                "Text t = fresh(); Bin b = Bin.Empty; eat(match b { Full(x): move t, Empty: fresh() }); \
                 i64 n = t.inspect();",
                "t",
            ),
        ] {
            let errors = errors_in(misuse);
            assert!(
                errors
                    .moves
                    .iter()
                    .any(|message| message.contains(&format!("moved value '{name}'"))),
                "{misuse}: {errors:?}"
            );
        }
        // The computed index is not evaluated twice, but its owner is checked.
        let errors = errors_in("Shelf s = shelf(); keep(&s.items[pick()], move s);");
        assert!(
            errors.moves.iter().any(|message| message.contains("moved value 's")),
            "{errors:?}"
        );
        for control in [
            "Shelf s = shelf(); Shelf other = shelf(); keep(&s.items[pick()], move other);",
            "Text t = fresh(); while (false) { eat(move t); } i64 n = t.inspect();",
            "Text t = fresh(); { eat(move t); return 0; } i64 n = t.inspect();",
            "Text t = fresh(); bool f = true; Text u = f ? fresh() : fresh(); i64 n = t.inspect();",
            "Text t = fresh(); bool f = true; eat(f ? move t : fresh());",
            "Text t = fresh(); Optional<Text> none = Optional<Text>.None; Text u = none ? move t;",
            "Text t = fresh(); Bin b = Bin.Empty; eat(match b { Full(x): move t, Empty: fresh() });",
            "Bin b = Bin.Empty; \
             Text out = match b { Full(x): { Text leaf = fresh(); defer leaf.inspect(); fresh(); }, \
             Empty: fresh() };",
        ] {
            let errors = errors_in(control);
            assert!(errors.moves.is_empty(), "{control}: {errors:?}");
        }
    }

    /// A copying accessor behind `T: Copy` serves Copy payloads only, since a
    /// copy of an owned payload would be dropped twice.
    #[test]
    fn a_copy_bound_rejects_owned_payloads() {
        let errors = errors_in("Slot<i64> n; n.value = 1; i64 v = n.get();");
        assert!(errors.types.is_empty() && errors.moves.is_empty(), "{errors:?}");
        let errors = errors_in("Slot<Text> t; t.value = fresh(); Text v = t.get();");
        let rejected = crate::diagnostics::messages::bound_requires_copy(&"Text");
        assert!(errors.types.iter().any(|message| message.contains(&rejected)), "{errors:?}");
    }

    /// A field cannot leave a temporary whose type implements Drop, as it
    /// cannot leave a named local of that type: the destructor still needs
    /// the whole value. `agc check` runs no codegen, so the move checker
    /// reports it (#80).
    #[test]
    fn an_owned_field_cannot_leave_a_drop_typed_temporary() {
        let items = "struct Seal { Text leaf; Text other; i64 n; Plain plain; }\n\
            impl Drop for Seal { void drop(*self) {} }\n\
            struct Plain { Text leaf; i64 n; }\n\
            struct Holder { Seal seal; }\n\
            Seal seal() { Seal s; s.n = 0; return s; }\n\
            Plain plain() { Plain p; p.n = 0; return p; }\n\
            Holder holder() { Holder h; h.seal = seal(); return h; }\n";
        for (place, owner, misuse) in [
            ("leaf", "Seal", "eat(seal().leaf);"),
            ("leaf", "Seal", "Text t = seal().leaf;"),
            ("leaf", "Seal", "Text t = move seal().leaf;"),
            ("leaf", "Seal", "Text t = fresh(); t = seal().leaf;"),
            ("leaf", "Seal", "seal().leaf.consume();"),
            ("plain.leaf", "Seal", "eat(seal().plain.leaf);"),
            ("seal.leaf", "Seal", "eat(holder().seal.leaf);"),
            ("leaf", "Seal", "bool f = true; eat(f ? seal().leaf : fresh());"),
            ("leaf", "Seal", "bool f = true; Seal a; Seal b; eat((f ? a : b).leaf);"),
            ("leaf", "Seal", "Plain p = plain(); p.leaf = seal().leaf;"),
            ("leaf", "Seal", "launch eat(seal().leaf);"),
            ("leaf", "Seal", "bool f = true; launch eat(f ? fresh() : seal().leaf);"),
        ] {
            // The items alone are accepted, so each error comes from the
            // misuse under test.
            let rejected = super::msg::cannot_move_field_out_of_drop_type(place, owner);
            let errors = errors_with_items(items, misuse);
            assert!(errors.moves.contains(&rejected), "{misuse}: {errors:?}");
        }
        let errors = errors_with_items(items, "");
        assert!(errors.types.is_empty() && errors.moves.is_empty(), "items: {errors:?}");
        let rejected = super::msg::cannot_move_field_out_of_drop_type("leaf", "Seal");
        for returned in [
            "Text leaf_of_seal() { return seal().leaf; }\n",
            "Text leaf_of_seal(bool b) { return b ? seal().leaf : fresh(); }\n",
            "Text leaf_of_seal(bool b) { return b ? fresh() : seal().leaf; }\n",
        ] {
            let errors = errors_with_items(&format!("{items}{returned}"), "");
            assert!(errors.moves.contains(&rejected), "{returned}: {errors:?}");
        }
        for control in [
            "i64 n = seal().n;",
            "i64 n = seal().leaf.inspect();",
            "i64 n = seal().plain.n;",
            "eat(plain().leaf);",
            "Text t = plain().leaf;",
            "eat(fresh());",
            "launch eat(plain().leaf);",
            "bool f = true; eat(f ? plain().leaf : fresh());",
        ] {
            let errors = errors_with_items(
                "struct Seal { Text leaf; i64 n; Plain plain; }\n\
                 impl Drop for Seal { void drop(*self) {} }\n\
                 struct Plain { Text leaf; i64 n; }\n\
                 Seal seal() { Seal s; s.n = 0; return s; }\n\
                 Plain plain() { Plain p; p.n = 0; return p; }\n",
                control,
            );
            assert!(errors.types.is_empty() && errors.moves.is_empty(), "{control}: {errors:?}");
        }
    }
}
