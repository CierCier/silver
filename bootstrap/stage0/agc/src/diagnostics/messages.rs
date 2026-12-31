//! Centralized catalog of compiler diagnostic messages, warnings, notes, and error strings.
//!
//! All user-facing compiler strings are defined here in one location, making them
//! easy to audit, edit, customize, and translate (i18n/l10n).

use crate::semantic::monomorph::GrowthLimit;
use crate::semantic::unsafety::UnsafeReason;
use std::fmt::Display;

/// Forms Silver no longer accepts. Each message names the replacement (`C4` in
/// docs/spec/changing-silver.md).
pub mod retired {
    pub const LIFETIME: &str = "lifetime names were removed: write `&T`, not `&'a T`, and no `'a` in `<...>` or `where`; a returned reference borrows from every reference argument (`borrow.result`)";

    pub const STATIC_ITEM: &str = "a top-level declaration is hidden from other modules with `private`, not `static`; `static` is for locals that keep their value between calls";
    pub const POINTER_BINDING: &str = "a `for` loop binds its items by name: write `for x in &v` to borrow them, not `for *x in v`";
    /// `0X1F`: a radix prefix is lowercase.
    pub fn uppercase_radix(prefix: char) -> String {
        let lower = prefix.to_ascii_lowercase();
        format!("a radix prefix is lowercase: write `0{lower}`, not `0{prefix}`")
    }

    pub const MOVE_PARAMETER: &str = "a lambda parameter takes its argument by value as written: `(T x) =>`, not `(move T x) =>`; the caller writes `move`";
    pub const STR_VIEW: &str =
        "`&str` is not a type: write `[u8]` for a view of the bytes, or `str`";
    pub const SLICE_STEP: &str = "a slice takes a start and an end, `a[start:end]`, and no step: use `.iter().step_by(n)` to skip elements";
    pub const BREAK_VALUE: &str = "a loop yields no value, so `break` takes none: assign the value to a variable declared before the loop, then `break;`";
    pub const INCREMENT: &str = "`++` was removed: write `x += 1`";
    pub const DECREMENT: &str = "`--` was removed: write `x -= 1`";

    pub const SERIALISE: &str = "the attribute is spelled `#[serialize]`, not `#[serialise]`";

    /// `#[volatile]` or `#[export]` on an item, which `#[used]` keeps.
    pub fn keep_attribute(name: &str) -> String {
        format!(
            "an item that nothing references is kept with `#[used]`, not `#[{name}]`; the `volatile` qualifier is for memory accesses"
        )
    }

    /// `#[serialize(yaml)]`: a format that generates nothing.
    pub fn serialize_format(format: &str) -> String {
        format!(
            "`#[serialize]` generates JSON only: remove `{format}`, and write `#[serialize]` or `#[serialize(json)]`"
        )
    }

    /// `T a = 1, b;` with `ty` as written.
    pub fn declarator_list(ty: &str) -> String {
        format!(
            "a declaration names one variable: write `{ty} a = 1; {ty} b;`, not `{ty} a = 1, b;`"
        )
    }

    /// `let a, b = ...`, with `names` as written.
    pub fn let_list(names: &str) -> String {
        format!(
            "`let` destructures with brackets: write `let [{names}] = ...`, not `let {names} = ...`"
        )
    }

    /// `#[cfg(a, b)]`, with `keys` as written.
    pub fn cfg_attribute(keys: &[String]) -> String {
        let keys = if keys.is_empty() { vec!["key".to_string()] } else { keys.to_vec() };
        let condition: Vec<String> = keys.iter().map(|key| format!("@cfg({key})")).collect();
        format!(
            "conditional compilation is written `if ({}) {{ ... }}` around the items, not `#[cfg({})]`",
            condition.join(" && "),
            keys.join(", ")
        )
    }

    /// `f<T>(T x) where T{A}`: `bound` is the predicate as written.
    pub fn own_parameter_where(name: &str, bound: &str) -> String {
        format!(
            "`{name}` is a parameter of this list, so its bound goes there: write `<{bound}>`, not `where {bound}`; `where` bounds other names, such as associated types"
        )
    }
}

pub mod const_generics {
    pub const UNKNOWN: &str = "value is unknown at this use";
    pub const UNSUPPORTED: &str = "expression cannot be evaluated at compile time";
    pub const RANGE: &str = "integer overflow during compile-time evaluation";
    pub const ZERO: &str = "integer division or remainder by zero";
    pub const CONVERSION: &str = "value does not match the declared const parameter type";
    pub const CYCLE: &str = "cyclic or excessively nested constant expression";
    pub const INDEX: &str = "constant index out of bounds";
    pub const AGGREGATE: &str = "expected a complete constant aggregate";
    pub const ARG_COUNT: &str = "wrong number of arguments to const generic function";
    pub const POSITION: &str = "cannot determine this argument's static type for const inference";
    pub const DUPLICATE: &str = "duplicate generic signature after inference";
    pub const VALUE: &str = "expected a compile-time value in this generic argument";
    pub const TYPE: &str = "expected a type in this generic argument";
    pub const HOLE: &str = "a generic argument may be skipped only on a function parameter";
    pub const LENGTH: &str =
        "array length must be a nonnegative integer representable on the target";
    pub const LAYOUT: &str = "array size exceeds the target layout limit";
    pub const IMPORT: &str = "invalid const generic declaration in module interface";
    pub const WRITE: &str = "cannot modify a const generic parameter";
    pub const OUTER: &str = "a const template argument cannot name an outer type parameter in stage0; give this declaration a const parameter and pass it through";
    pub fn arity(name: &str, expected: usize, found: usize) -> String {
        format!("'{name}' expects {expected} generic arguments, found {found}")
    }
    pub fn unknown(name: &str) -> String {
        format!("cannot infer generic argument for '{name}' from the argument types")
    }
    pub fn mismatch(name: &str, expected: &str, found: &str) -> String {
        format!("conflicting generic arguments for '{name}': expected {expected}, found {found}")
    }
    pub fn private_dependency(name: &str) -> String {
        format!(
            "this public template uses private template '{name}', which a module interface does not carry; make '{name}' public"
        )
    }
    pub fn evaluation(reason: &str) -> String {
        format!("generic argument must be known at compile time: {reason}")
    }
    pub fn kernel_rank(name: &str, rank: i128) -> String {
        format!("'{name}' rank must be at least 1, found {rank}")
    }
    pub fn kernel_internal_macro(name: &str) -> String {
        format!("@{name} is compiler-internal and cannot be called directly")
    }
}

/// `escape_debug` keeps a combining mark or an invisible character readable.
pub fn non_ascii_character(found: char) -> String {
    format!(
        "unexpected character '{}'; names use only ASCII letters, digits and `_`",
        found.escape_debug()
    )
}

pub fn kernel_element(element: impl Display, reason: &str) -> String {
    format!("tensor elements must be pointer-free `Copy` data, but `{element}` is not: {reason}")
}

pub fn kernel_uniform(reason: &str) -> String {
    format!("#[kernel] invalid uniform type: {reason}")
}

pub fn reference_carrier_expected() -> &'static str {
    "internal reference requires a data pointer and initialization-state capability"
}

pub fn asm_unsupported_arch(target: &str) -> String {
    format!(
        "inline asm() has no register model for target `{target}`; supported architectures are x86_64 and aarch64"
    )
}

pub fn c_struct_abi_unsupported(target: &str) -> String {
    format!("passing a struct by value across a C boundary is not supported for target `{target}`")
}

pub fn c_abi_conversion_failed(error: impl Display) -> String {
    format!("failed to convert a value to or from its C ABI form: {error}")
}

pub fn memory_intrinsic_pointer_expected(intrinsic: &str) -> String {
    format!("@{intrinsic} expects pointer or reference operands")
}

pub fn reference_state_unavailable() -> &'static str {
    "cannot borrow owned storage without its initialization-state capability"
}

pub fn reference_move_requires_owner_state() -> &'static str {
    "cannot move an owned value through a reference without mutable owner initialization state"
}

pub fn char_pattern_outside_byte(ch: char) -> String {
    format!(
        "char pattern U+{:04X} can never match a u8 scrutinee; a byte converts only to U+0000..U+00FF",
        u32::from(ch)
    )
}

pub fn lambda_parameter_needs_type(name: &str) -> String {
    format!("cannot infer lambda parameter '{name}'; add a type or provide a function-type context")
}

pub fn lambda_reference_pattern_needs_copy(name: &str, ty: &impl std::fmt::Display) -> String {
    format!(
        "`(&{name})` copies the value it reads, but `{ty}` is not Copy; write `({name})` to take the argument"
    )
}

pub const CAPTURING_LAMBDA_NOT_FUNCTION_POINTER: &str =
    "a capturing lambda cannot be stored in a function pointer; use an inferred binding";
pub const LAMBDA_PARAMETER_NAME_EXPECTED: &str = "expected lambda parameter name";
pub const LAMBDA_PARAMETER_INVALID_TYPE: &str = "invalid lambda parameter type";
pub const LAMBDA_BODY_UNTERMINATED: &str = "unterminated lambda body";
pub const LAMBDA_IN_GENERIC_SCOPE: &str =
    "lambdas in generic functions or impls are not supported yet";

pub fn clear_moved_value_drop_flag(error: impl std::fmt::Display) -> String {
    format!("clear moved value drop flag: {error}")
}

// =========================================================================
// General & Suggestions
// =========================================================================

pub fn did_you_mean(suggestion: &str) -> String {
    format!(", did you mean '{suggestion}'?")
}

pub fn cache_dependency_key_failed(dependency: &str, module: &str) -> String {
    format!("failed to compute cache key for dependency `{dependency}` of `{module}`")
}

// =========================================================================
// Semantic & Analyzer Messages
// =========================================================================

pub fn unknown_type(name: &str, suggestion: &str) -> String {
    format!("unknown type '{name}'{suggestion}")
}

pub fn unknown_trait(name: &str, suggestion: &str) -> String {
    format!("unknown trait '{name}'{suggestion}")
}

pub fn not_a_trait(name: &str) -> String {
    format!("'{name}' is not a trait")
}

pub fn duplicate_symbol(name: &str) -> String {
    format!("duplicate symbol '{name}'")
}

/// `kind` is `struct` or `enum`.
pub fn type_contains_itself(kind: &str, name: &str) -> String {
    format!("{kind} '{name}' contains itself by value; use a pointer")
}

/// Ownership tracks destructors by struct or enum name only.
pub fn drop_needs_named_type(owner: &str) -> String {
    format!("Drop can only be implemented for a struct or enum, not '{owner}'")
}

pub const DROP_SIGNATURE: &str = "Drop requires 'void drop(*self)' or 'void drop(&mut self)'";

pub const INHERENT_DROP_NOT_TRAIT_IMPL: &str =
    "inherent method 'drop' is not a Drop trait impl; consider 'impl Drop<T> for T' instead";

pub fn duplicate_variable(name: &str) -> String {
    format!("duplicate variable '{name}'")
}
// =========================================================================
// Type Checker Messages
// =========================================================================

pub fn unknown_identifier(name: &str, suggestion: &str) -> String {
    format!("unknown identifier '{name}'{suggestion}")
}

pub fn unknown_function(name: &str, suggestion: &str) -> String {
    format!("unknown function '{name}'{suggestion}")
}

pub fn private_item(kind: &str, name: &str) -> String {
    format!("{kind} '{name}' is private to its declaring file")
}

pub fn private_member(kind: &str, owner: &impl Display, name: &str) -> String {
    format!("{kind} '{name}' on '{owner}' is private to its declaring file")
}

pub fn unknown_field(field: &str, ty: &impl Display, suggestion: &str) -> String {
    format!("unknown field '{field}' on type {ty}{suggestion}")
}

pub const MIXED_STRUCT_INITIALIZER: &str =
    "cannot mix positional/indexed items with named struct initializer";

pub fn too_many_initializer_entries(ty: &impl Display) -> String {
    format!("too many initializer entries for {ty}")
}

pub fn array_designator_not_constant() -> &'static str {
    "array initializer index must be a constant integer"
}

pub fn array_designator_out_of_bounds(index: i128, count: i128) -> String {
    format!("array initializer index {index} is out of bounds for {count} elements")
}

pub const GLOBAL_INITIALIZER_NOT_CONSTANT: &str =
    "global initializer must be a compile-time constant expression";

pub fn unknown_method(method: &str, ty: &impl Display, suggestion: &str) -> String {
    format!("unknown method '{method}' on type {ty}{suggestion}")
}

pub fn unknown_enum(name: &str, suggestion: &str) -> String {
    format!("unknown enum '{name}'{suggestion}")
}

pub fn unknown_enum_type(name: &str, suggestion: &str) -> String {
    format!("unknown enum type '{name}'{suggestion}")
}

pub fn unknown_builtin_macro(name: &str, suggestion: &str) -> String {
    format!("unknown builtin macro '@{name}'{suggestion}")
}

pub fn type_mismatch(expected: &impl Display, found: &impl Display) -> String {
    format!("type mismatch: expected {expected}, found {found}")
}

/// A raw `pointer`, spelled `place` if it is a simple one, where a `target` goes.
/// `is_argument` says that the target is the type of a parameter.
pub fn raw_pointer_as_reference(
    target: &impl Display,
    is_mutable: bool,
    pointer: &impl Display,
    place: Option<&str>,
    is_argument: bool,
) -> String {
    let borrow = if is_mutable { "&mut *" } else { "&*" };
    let written =
        place.map_or_else(|| format!("{borrow}(pointer)"), |place| format!("{borrow}{place}"));
    let change = if is_argument { "the parameter or the argument" } else { "one of the two types" };
    format!(
        "type mismatch: expected the reference {target}, found the raw pointer {pointer}; \
         write '{written}' if it points to a live value, or change {change}"
    )
}

pub fn reference_as_raw_pointer(
    target: &impl Display,
    inner: &impl Display,
    is_const: bool,
    is_volatile: bool,
    reference: &impl Display,
    place: Option<&str>,
    is_argument: bool,
) -> String {
    let target_ptr = match (is_const, is_volatile) {
        (true, true) => format!("Ptr<const volatile {inner}>"),
        (true, false) => format!("Ptr<const {inner}>"),
        (false, true) => format!("Ptr<volatile {inner}>"),
        (false, false) => format!("Ptr<{inner}>"),
    };
    let written = place.map_or_else(
        || format!("{target_ptr}(reference)"),
        |place| format!("{target_ptr}({place})"),
    );
    let change = if is_argument { "the parameter or the argument" } else { "one of the two types" };
    format!(
        "type mismatch: expected the raw pointer {target}, found the reference {reference}; \
         write '{written}' to convert it, or change {change}"
    )
}

pub fn return_type_mismatch(expected: &impl Display, found: &impl Display) -> String {
    format!("return type mismatch: expected {expected}, found {found}")
}

pub fn return_type_mismatch_unit(expected: &impl Display) -> String {
    format!("return type mismatch: expected {expected}, found void")
}

pub const VOID_FUNC_CANNOT_RETURN_VALUE: &str = "void function cannot return a value";
pub const RETURN_NOT_ALLOWED_IN_DEFER: &str =
    "return statement is not allowed inside a defer block";

pub fn loop_control_in_defer(keyword: &str) -> String {
    format!("{keyword} statement is not allowed inside a defer block")
}

pub fn loop_control_outside_loop(keyword: &str) -> String {
    format!("{keyword} used outside of a loop")
}

pub fn non_exhaustive_match(ty: &str, missing: &[&str]) -> String {
    let missing = missing.iter().map(|name| format!("'{name}'")).collect::<Vec<_>>().join(", ");
    format!(
        "non-exhaustive match on '{ty}': no arm covers {missing}; add the missing arms or a '_' arm"
    )
}

/// For a type with too many values to list.
pub fn match_needs_catch_all(ty: &impl Display) -> String {
    format!("non-exhaustive match on '{ty}': the arms do not cover every value; add a '_' arm")
}

/// `value` is the code point, negated for `-'c'`.
pub fn char_literal_does_not_fit(literal: char, value: i128, ty: &impl Display) -> String {
    if value < 0 {
        format!("character literal -'{literal}' (value {value}) does not fit in type {ty}")
    } else {
        format!("character literal '{literal}' (code point {value}) does not fit in type {ty}")
    }
}

pub const IGNORED_RESULT: &str =
    "ignored Result: handle the failure or use `let _ = ...;` to discard it explicitly";
pub const NON_EXHAUSTIVE_STRING_MATCH: &str =
    "non-exhaustive match on string patterns: add a '_' arm";

pub fn string_pattern_needs_eq(ty: &impl Display) -> String {
    format!(
        "string literal pattern cannot match type {ty}: it has no applicable `bool __eq(&self, str)` method"
    )
}

pub fn no_matching_overload(
    method: &str,
    arg_desc: &str,
    candidates: &[String],
    suggestion: &str,
) -> String {
    let mut msg = format!("no matching overload for '{method}', given {arg_desc}");
    if !candidates.is_empty() {
        msg.push_str(", expected one of: ");
        msg.push_str(&candidates.join(", "));
    } else if !suggestion.is_empty() {
        msg.push_str(suggestion);
    }
    msg
}

pub fn ambiguous_overload(name: &str, candidates: &[String]) -> String {
    let mut msg = format!("ambiguous overload for '{name}'");
    if candidates.len() > 1 {
        msg.push_str(", candidates: ");
        msg.push_str(&candidates.join(", "));
    }
    msg
}

pub fn ambiguous_cast(from: &str, to: &str, candidates: &[String]) -> String {
    format!("ambiguous cast from `{from}` to `{to}`, candidates: {}", candidates.join(", "))
}

pub fn not_callable(name: &str) -> String {
    format!("'{name}' is not callable")
}

pub fn type_not_callable(name: &str) -> String {
    format!("type '{name}' is not callable: no function with that name")
}

pub fn expr_not_callable(ty: &impl Display) -> String {
    format!("expression is not callable (type {ty})")
}

pub fn variant_arg_count_mismatch(variant: &str, expected: usize, got: usize) -> String {
    format!("variant '{variant}' expects {expected} arguments, got {got}")
}

pub fn enum_variant_field_count_mismatch(
    variant: &str,
    enum_name: &str,
    expected: usize,
    got: usize,
) -> String {
    format!("enum variant '{variant}' of '{enum_name}' expects {expected} fields, got {got}")
}

pub const ENUM_MEMBERS_TYPE_SCOPED: &str =
    "enum members must be accessed through the enum type name";

pub fn numeric_bound_on_value(field: &str, ty: impl Display) -> String {
    format!("'{field}' is accessed on the numeric type, not a value; write '{ty}.{field}'")
}

pub fn numeric_bound_needs_trait(param: &str, field: &str) -> String {
    format!(
        "'{param}.{field}' requires '{param}' to be bounded by Numeric, Integer, or SignedInteger"
    )
}

pub fn generic_requests_did_not_converge(generations: usize) -> String {
    format!(
        "generic instantiation did not converge after {generations} rounds; \
         a generic call keeps requesting a deeper type"
    )
}

/// `first` are the first instances of the chain.
pub fn generic_recursion_grows(first: &[String], limit: GrowthLimit) -> String {
    format!(
        "generic recursion keeps needing larger types: {} (gave up at the limit of {limit}); \
         every instance is compiled, even if a run would stop earlier, \
         so pass the same type on or use a loop",
        growth_chain(first)
    )
}

/// `first` are the first instances of the chain.
pub fn generic_type_grows(first: &[String], limit: GrowthLimit) -> String {
    format!(
        "generic type keeps needing larger types for its fields: {} (gave up at the limit of {limit}); \
         every instance needs a layout, also behind a pointer, so use the same type arguments in the fields",
        growth_chain(first)
    )
}

fn growth_chain(first: &[String]) -> String {
    let names: Vec<String> = first.iter().map(|name| shortened(name)).collect();
    format!("{} -> ...", names.join(" -> "))
}

/// `name` with its middle left out if it is long.
fn shortened(name: &str) -> String {
    const LONGEST: usize = 80;
    let letters: Vec<char> = name.chars().collect();
    if letters.len() <= LONGEST {
        return name.to_string();
    }
    let part = |letters: &[char]| letters.iter().collect::<String>();
    format!("{}...{}", part(&letters[..LONGEST / 2]), part(&letters[letters.len() - LONGEST / 2..]))
}

/// `written` tells whether the call can spell out its type arguments, and
/// `in_result` whether the result's type would decide all of `params`.
pub fn uninferred_type_arguments(
    callee: &str,
    params: &[&str],
    written: bool,
    in_result: bool,
) -> String {
    let names = params.iter().map(|name| format!("`{name}`")).collect::<Vec<_>>().join(", ");
    let fix = match (written, in_result) {
        (true, true) => format!(
            "write the type arguments, as in `{callee}<i32>(...)`, or give the result a type"
        ),
        (true, false) => format!("write the type arguments, as in `{callee}<i32>(...)`"),
        (false, true) => String::from("give the result a type"),
        (false, false) => String::from(
            "a method call cannot write type arguments, so a parameter has to use them",
        ),
    };
    format!(
        "cannot infer type parameter {names} of `{callee}`: no argument and no expected type decides it; {fix}"
    )
}

pub fn expected_type_breaks_bound(callee: &str, expected: &impl Display) -> String {
    format!(
        "the result of `{callee}` cannot be {expected}: a bound of its type parameters rules it out"
    )
}

pub fn missing_generic_instance(callee: &str) -> String {
    format!(
        "compiler bug: no instance of `{callee}` was made for the type arguments of this call; please report it"
    )
}

pub fn wrong_generic_instance(checked: &str, instance: &str) -> String {
    format!(
        "compiler bug: this call was checked as `{checked}` but would run the generic instance `{instance}`; \
         please report it"
    )
}

pub const INFERRED_LET_NEEDS_INITIALIZER: &str =
    "inferred 'let' binding needs an initializer; annotate the type ('T x;') or add '= expr'";

// =========================================================================
// Move & Escape Checker Messages
// =========================================================================

pub fn bound_requires_copy(ty: &impl std::fmt::Display) -> String {
    format!(
        "'{ty}' is not Copy, so a copy of a borrowed one would be dropped twice; borrow it with a reference method such as get_ref"
    )
}

pub fn cannot_move_out_of_indexed_element(container: &str) -> String {
    format!(
        "cannot move an element out of '{container}' by indexing: the container still owns it; use take, pop, swap_remove, or a reference"
    )
}

pub fn cannot_move_out_of_reference(ty: &str, exclusive: bool) -> String {
    let (kind, instead) = if exclusive {
        (
            "a '&mut'",
            "write 'move' to take it and leave that place empty, clone it, or pass the reference on",
        )
    } else {
        ("a shared", "clone it or pass the reference on")
    };
    format!(
        "cannot take a '{ty}' out of {kind} reference: its owner would drop it a second time; {instead}"
    )
}

pub fn use_of_moved_value(name: &str) -> String {
    format!("use of moved value '{name}'")
}

pub fn use_of_possibly_moved_value(name: &str) -> String {
    format!("use of possibly moved value '{name}'")
}

pub fn use_of_partially_moved_value(name: &str, part: &str, maybe: bool) -> String {
    let moved = if maybe { "may have been moved" } else { "was moved" };
    format!("use of partially moved value '{name}': '{part}' {moved}")
}

/// `part` was moved by a computed index, so `name` may be or hold that element
/// of `holder`.
pub fn use_after_computed_move(name: &str, part: &str, holder: &str, maybe: bool) -> String {
    let used = use_of_partially_moved_value(name, part, maybe);
    format!(
        "{used}, and only the same unchanged index, or all of '{holder}', can give it a value again"
    )
}

pub fn cannot_move_partially_moved_value(name: &str) -> String {
    format!("cannot move already partially moved value '{name}'")
}

pub fn use_before_initialized(name: &str, part: &str) -> String {
    format!("use of '{name}' before '{part}' is initialized")
}

/// `name` is a global or a `static`, which nothing assigns before it is read.
pub fn needs_an_initializer(name: &str, ty: &impl Display) -> String {
    format!(
        "'{name}' needs an initializer: without one it is all zero bytes, which '{ty}' has no value for"
    )
}

pub fn reference_left_empty(place: &str) -> String {
    format!(
        "'{place}' is taken out of a reference, and some path leaves it empty while its owner still uses it; assign '{place}' again on every path, or take the value itself as a parameter"
    )
}

pub fn reference_left_dropped(place: &str) -> String {
    format!(
        "'{place}' is dropped by hand, and its owner drops it again; remove this call, or assign '{place}' again on every path"
    )
}

pub const MOVE_THROUGH_UNNAMED_REFERENCE: &str = "cannot take a value out of a reference that no variable holds, because nothing could put one back; store the reference in a variable first";

pub fn global_task_cannot_be_waited_for(place: &impl Display) -> String {
    format!(
        "`wait` takes the task out of '{place}', but a global keeps its value; keep the task in a local, or in a `Vec` and wait for `pop()`"
    )
}

pub fn initializer_leaves_no_value(ty: &impl Display) -> String {
    format!(
        "this initializer leaves out part of a '{ty}': the rest would be zero bytes, which it has no value for"
    )
}

pub fn use_of_uninitialized_value(name: &str) -> String {
    format!("use of uninitialized value '{name}'")
}

pub fn use_of_possibly_uninitialized_value(name: &str) -> String {
    format!("use of possibly uninitialized value '{name}'")
}

/// `own.move-hint`: the fix depends on whether the place is used again.
pub fn owned_value_needs_move(name: &str) -> String {
    format!(
        "'{name}' owns its value, which is not copied implicitly; write `move {name}` to hand it over"
    )
}

pub const ASSIGNED_VALUE_USED: &str = "the value of this assignment belongs to the place on its left, so it cannot be used as well; assign in a statement of its own";

pub fn global_cannot_be_moved(name: &str) -> String {
    format!(
        "'{name}' owns its value, which is not copied implicitly, and a global keeps its value; \
         write `{name}.clone()`, or borrow it with `&{name}`"
    )
}

pub fn owned_value_needs_clone(name: &str) -> String {
    format!(
        "'{name}' owns its value, which is not copied implicitly, and '{name}' is used again; \
         write `{name}.clone()` to keep it"
    )
}

pub fn owned_value_needs_borrow(name: &str, ty: &impl Display) -> String {
    format!(
        "'{name}' owns its value, which is not copied implicitly, and '{name}' is used again, \
         but '{ty}' has no `clone`; borrow it with `&{name}`, or move it at its last use"
    )
}

pub const NOTE_VALUE_USED_AGAIN: &str = "used again here";
pub const NOTE_DECLARED_WITHOUT_VALUE: &str = "declared here without a value";
pub const NOTE_VALUE_EXPLICITLY_MOVED: &str = "value explicitly moved here";
pub const NOTE_VALUE_MOVED_BY_RETURN: &str = "value moved by return";
pub const NOTE_VALUE_CONSUMED_BY_METHOD: &str = "value consumed by by-value method call";
pub const NOTE_VALUE_DROPPED: &str = "value dropped here";
pub const NOTE_VALUE_MOVED_INTO_PARAM: &str = "value moved into by-value parameter";
pub const NOTE_VALUE_MOVED_INTO_LAUNCH: &str = "value moved into thread launch";

pub fn scoped_launch_must_be_bound(name: &str) -> String {
    format!(
        "a launch that borrows '{name}' must be bound to a local Task, pushed into a local \
         collection, or waited directly (`Task<T> t = launch f(&{name});`, \
         `tasks.push(launch f(&{name}));` or `wait launch f(&{name})`)"
    )
}

pub const LOCK_EXPECTED_AS: &str = "expected `lock <place> as <name> { ... }`";
pub const LOCK_NEEDS_NAME: &str = "name the locked value: `lock <place> as <name> { ... }`";

pub fn lock_nesting_too_deep(limit: usize) -> String {
    format!("lock blocks are nested more than {limit} deep")
}

pub const LOCK_NEVER_CLOSED: &str = "this lock block is never closed";

pub fn lock_already_held(place: &str) -> String {
    format!(
        "`{place}` is already locked by an enclosing lock block; locking it again would deadlock"
    )
}

pub fn lock_name_redeclared(name: &str) -> String {
    format!(
        "`{name}` names the locked value inside `lock {name} {{ ... }}`; declare a different name"
    )
}

/// `place` is quoted source text such as "`total`", or "this value".
pub fn lock_needs_shared(place: &str, ty: &impl Display) -> String {
    format!("{place} is `{ty}`, not shared: declare it `shared {ty}` to lock it")
}

pub fn shared_value_outside_lock(name: &str) -> String {
    format!(
        "`{name}` is shared between threads: read or change it inside \
         `lock {name} {{ ... }}`"
    )
}

pub fn task_collection_misused(holder: &str, name: &str) -> String {
    format!(
        "`{holder}` holds tasks that borrow `{name}`: use it only through push, len, \
         is_empty, clear and drop, or `wait` on pop, take, swap_remove or get"
    )
}

pub const SCOPED_LAUNCH_ARGUMENT_NOT_A_PLACE: &str =
    "a borrowed launch argument must be `&place`, `&mut place`, or a reference variable";
pub const LAUNCH_MUTABLE_ARGUMENT_NEEDS_MUT: &str =
    "a launch argument for a `&mut` parameter must be `&mut place` or a `&mut` reference variable";

pub fn launch_borrows_without_reference(name: &str) -> String {
    format!(
        "launch passes `{name}` to a reference parameter without `&`: declare it `shared`, \
         or move it into the task through a by-value parameter"
    )
}

pub fn task_collection_mutable_borrow(name: &str) -> String {
    format!(
        "a launch pushed into a collection can only borrow with `&`: its tasks may run \
         at once, so `&mut {name}` would be shared{}",
        thread_share_help(name)
    )
}

/// Appended to a borrow conflict with a launched task: the two ways to let
/// several threads change `name`, for the user to choose between.
pub fn thread_share_help(name: &str) -> String {
    format!(
        " (help: to change `{name}` from several threads, declare it `shared` and change it \
         inside `lock {name} {{ ... }}`, or use an atomic such as `AtomicI64` for a counter; \
         then pass `&{name}` to each task)"
    )
}

pub fn task_collection_declared_too_early(name: &str, holder: &str) -> String {
    format!(
        "a launch that borrows '{name}' can only be pushed into a local collection \
         declared after '{name}', so the collection joins its tasks first; `{holder}` is not"
    )
}

pub fn task_cannot_leave_scope(name: &str) -> String {
    format!("task borrows `{name}` and cannot leave the scope it was launched in")
}

pub const NOTE_TASK_LAUNCHED_HERE: &str = "task launched here";

pub fn cannot_drop_task_borrowed(name: &str) -> String {
    format!("cannot drop '{name}' because it is borrowed by a launched task")
}

pub fn task_collection_does_not_join(name: &str, holder: &str) -> String {
    format!(
        "a launch that borrows '{name}' can only be pushed into a local `Vec<Task<T>>`, \
         whose drop joins its tasks; `{holder}` is not one"
    )
}

pub fn cannot_drop_locked_owner(name: &str) -> String {
    format!("cannot drop '{name}' inside a lock block on it: the lock guard points into it")
}

pub const NOTE_LOCKED_HERE: &str = "locked here";
pub const NOTE_TASK_BORROW_HERE: &str = "borrowed by a task launched here";
pub const LAUNCH_REFERENCE_NEEDS_REFERENCE_PARAMETER: &str = "a reference crosses a thread boundary only through a `&T` or `&mut T` parameter of the launched function";
pub const NOTE_TASK_HANDLE_CONSUMED: &str = "task handle consumed by wait";

/// Generic "value moved here" note — canonical phrase for move site.
/// Alias for `note_value_explicitly_moved` without the "explicitly" qualifier,
/// used by polished diagnostics that show overlapping `Place` paths via
/// `Place::is_prefix_of` / `Place::overlaps`.
pub const NOTE_VALUE_MOVED_HERE: &str = "value moved here";

pub fn cast_operand_mismatch(owner: &impl Display) -> String {
    format!("a cast takes one operand of its impl's type, by value: write `({owner} self)`")
}

pub fn cannot_write_cast_operand(name: &str) -> String {
    format!("cannot change '{name}': a cast borrows its operand, which its owner still uses")
}

pub fn cannot_move_out_of_cast_operand(name: &str) -> String {
    format!(
        "cannot move out of '{name}': a cast borrows its operand, which its owner still drops; clone it"
    )
}

pub fn cannot_move_out_of_borrowed_payload(name: &str) -> String {
    // A `[a, b]` pattern binds the tuple payload to a hidden name.
    if name.starts_with(crate::parser::HIDDEN_PREFIX) {
        return "cannot move the elements of a tuple payload out of the matched enum: it still owns them; write `move [a, b]` to take them".to_string();
    }
    format!(
        "cannot move payloads out of '{name}': it borrows a payload the matched enum still owns; bind it with 'move {name}' to take it"
    )
}

pub fn cannot_move_field_out_of_drop_type(place: &str, owner: &str) -> String {
    format!("cannot move '{place}' out of '{owner}' because it implements Drop")
}

pub fn cannot_borrow_as_mutable_while_shared(name: &str) -> String {
    format!("cannot borrow '{name}' as mutable because it is already borrowed as shared")
}

pub fn cannot_borrow_as_mutable_more_than_once(name: &str) -> String {
    format!("cannot borrow '{name}' as mutable more than once at a time")
}

pub fn cannot_borrow_as_shared_while_mutable(name: &str) -> String {
    format!("cannot borrow '{name}' as shared because it is already borrowed as mutable")
}

pub fn cannot_assign_to_borrowed(name: &str) -> String {
    format!("cannot assign to '{name}' because it is borrowed")
}

pub fn move_out_of_lock(name: &str) -> String {
    format!(
        "cannot move '{name}' out of its lock block: the shared value still owns it; clone it instead"
    )
}

pub fn cannot_move_out_of_borrowed(name: &str) -> String {
    format!("cannot move out of '{name}' because it is borrowed")
}

pub fn cannot_use_mutably_borrowed(name: &str) -> String {
    format!("cannot use '{name}' because it was mutably borrowed")
}

pub fn note_previous_borrow_here(kind: &str) -> String {
    format!("previous {kind} borrow occurs here")
}

pub const RETURNED_REFERENCE_ESCAPES: &str = "returned reference does not outlive the function (it borrows a local value; return a reference to a global or a reference parameter instead)";
pub const REFERENCE_ESCAPES_SCOPE: &str = "reference to a block-local value escapes its scope";

// =========================================================================
// Linter & Warning Messages
// =========================================================================

pub fn unused_variable(name: &str) -> String {
    format!("unused variable '{name}' (help: prefix with _ to ignore: '_{name}')")
}

pub fn unused_parameter(name: &str) -> String {
    format!("unused parameter '{name}' (help: prefix with _ to ignore: '_{name}')")
}

pub const UNREACHABLE_STATEMENT: &str = "unreachable statement";

// =========================================================================
// Builtin Macro Messages
// =========================================================================

pub fn macro_requires_min_args(name: &str, min: usize) -> String {
    format!("`@{name}` requires at least {min} argument(s)")
}

pub fn macro_arity(name: &str, fixed: usize, variadic: bool, got: usize) -> String {
    let qualifier = if variadic { "at least " } else { "" };
    format!("macro '@{name}' expects {qualifier}{fixed} argument(s), got {got}")
}

pub fn macro_return_not_final(name: &str) -> String {
    format!(
        "macro '@{name}' must return a value on every path, from its end or an `if`; it cannot return from a loop"
    )
}

pub const MACRO_VARIADIC_LOOP_EXIT: &str = "`break` and `continue` do not work in a loop over variadic arguments, because the loop is unrolled";

pub fn macro_variadic_must_be_last(name: &str) -> String {
    format!("macro '@{name}' requires its variadic parameter to be last")
}

pub fn macro_expected_format_args(name: &str, expected: usize, got: usize) -> String {
    format!("`@{name}` expected {expected} format argument(s), got {got}")
}

pub fn implicit_guard_missing(symbol: &str, left: &impl Display, right: &impl Display) -> String {
    format!(
        "generic call requires '{left} {symbol} {right}', but no overload exists for that operator"
    )
}
pub fn instance_operator_result(
    symbol: &str,
    left: &impl Display,
    result: &impl Display,
    checked: &impl Display,
) -> String {
    format!(
        "generic call uses '{symbol}' on '{left}', which returns '{result}', but the generic body takes the result \
         as '{checked}'"
    )
}
pub fn implicit_guard_origin(symbol: &str) -> String {
    format!("operator requirement for '{symbol}' originates here")
}

pub fn implicit_method_guard_origin(name: &str) -> String {
    format!("method requirement for '{name}' originates here")
}
pub fn implicit_method_guard_missing(
    name: &str,
    receiver: &impl Display,
    args: &[String],
) -> String {
    format!(
        "generic call requires method '{name}' on '{receiver}' with arguments ({})",
        args.join(", ")
    )
}
pub fn invalid_cast(from: &impl Display, to: &impl Display) -> String {
    format!("invalid cast: {from} -> {to}")
}
pub fn unchecked_domain_cast(from: &impl Display, to: &impl Display) -> String {
    format!(
        "unchecked cast from {from} to {to} is not allowed; use '{to}(value)' for a checked conversion"
    )
}
pub const MOVE_OPERAND_PLACE: &str =
    "move operand must be a place (identifier, field, index, or dereference)";
pub fn unknown_task_method(method: &str) -> String {
    format!("Task has no method '{method}'; its only method is started()")
}
pub fn wait_requires_task(ty: &impl Display) -> String {
    format!("'wait' requires a Task, got {ty}")
}
pub const TYPE_EXPRESSION_NOT_CALLABLE: &str = "type expression is not callable";
pub const SIZE_EXACTLY_ONE: &str = "@size expects exactly one argument";
pub const SIZE_EXPRESSION: &str = "@size requires an expression argument";
pub const ALIGN_EXACTLY_ONE: &str = "@align expects exactly one argument";
pub const ALIGN_EXPRESSION: &str = "@align requires an expression argument";
pub const HASH_EXACTLY_ONE: &str = "@hash expects exactly one argument";
pub const HASH_EXPRESSION: &str = "@hash requires an expression argument";
pub const JSON_EXPRESSION: &str = "@json requires an expression value";
pub const JSON_PREFIX_TYPE: &str = "@json prefix must have type str";
pub const JSON_PREFIX_STRING: &str = "@json prefix must be a string expression";
pub const FROM_JSON_TARGET: &str = "@from_json requires a target type";
pub const FROM_JSON_NAMED_TARGET: &str = "@from_json requires a named target type";
pub const FROM_JSON_INPUT: &str = "@from_json requires an input expression";
pub const FROM_JSON_INPUT_TYPE: &str = "@from_json input must have type str";
pub fn duplicate_binding(name: &str) -> String {
    format!("duplicate binding for '{name}'")
}
pub fn cannot_assign_const(name: &str) -> String {
    format!("cannot assign to const variable '{name}'")
}
pub fn cannot_assign_const_field(name: &str) -> String {
    format!("cannot assign to field of const variable '{name}'")
}
pub const TARGET_FEATURE_EXACTLY_ONE: &str = "#[target_feature] expects exactly one argument";
pub const TARGET_FEATURE_STRING_LITERAL: &str = "#[target_feature] requires a string literal";
pub fn unknown_target_feature(name: &str) -> String {
    format!(
        "unknown target feature '{name}': expected one of sse41, sse42, popcnt, fma, avx, avx2, avx512f"
    )
}
pub const JSON_ARG_COUNT: &str = "@json expects a value and optional string prefix";
pub const FROM_JSON_ARG_COUNT: &str = "@from_json expects a target type and input string";
pub fn enum_discriminant_overflow(name: &str) -> String {
    format!("enum variant '{name}' overflows automatic discriminant resolution")
}

pub fn enum_tag_out_of_range(name: &str, signed: bool) -> String {
    let range = if signed { "-32768..32767" } else { "0..65535" };
    format!("payload enum '{name}' discriminants exceed the supported 16-bit tag range {range}")
}

pub fn enum_discriminant_literal_out_of_range() -> String {
    "enum discriminant literal is outside the supported signed 128-bit range".to_string()
}

pub fn enum_payload_duplicate_discriminant(name: &str, value: i128) -> String {
    format!("payload enum variant '{name}' has duplicate discriminant {value}")
}

pub fn pattern_of_another_enum(named: &str, scrutinee: &impl Display) -> String {
    format!("this pattern is of enum '{named}', but the value is a '{scrutinee}'")
}

pub const ONE_VARIANT_TAG: &str = "a variant has at most one tag";

pub fn invalid_variant_tag(tag: &str) -> String {
    format!("invalid variant tag \"{tag}\"; expected \"display:text\"")
}

pub fn display_tags_and_impl(name: &str) -> String {
    format!("enum '{name}' has both `display` tags and its own `impl Display`; keep one of them")
}

pub fn display_tag_placeholders(variant: &str, placeholders: usize, payloads: usize) -> String {
    format!(
        "the `display` text of variant '{variant}' has {placeholders} `{{}}` for {payloads} payload value{}; \
         write one for each",
        if payloads == 1 { "" } else { "s" }
    )
}

pub fn format_string_must_be_literal() -> &'static str {
    "format string must be a literal"
}

// =========================================================================
// Attributes, Config & Parser Messages
// =========================================================================

pub const WHERE_CLAUSE_REQUIRES_PREDICATE: &str = "where clause requires at least one predicate";
pub const WHERE_BEFORE_IMPL_TYPE: &str =
    "an impl's `where` clause follows its type: `impl<T> Named for Box<T> where T{Named} { ... }`";
pub const EMPTY_GENERIC_PARAM_LIST: &str = "generic parameter list cannot be empty";
pub const EMPTY_TRAIT_GENERIC_ARGS: &str = "trait generic argument list cannot be empty";
pub const EXPECTED_GENERIC_PARAM_SEPARATOR: &str = "expected ',' or '>' after generic parameter";
pub const SELF_GENERIC_PARAM_NOT_ALLOWED: &str =
    "'Self' is reserved and cannot be used as a generic parameter name";
pub const TRAIT_SELF_PARAM_IMPLICIT: &str =
    "type parameter 'Self' is implicit in trait declarations; remove it from the parameter list";

/// `impl Box<T>` without `<T>`: an impl declares its type parameters.
pub fn undeclared_impl_parameter(name: &str, names: &[&str], written: &str) -> String {
    format!(
        "`{name}` is not a type; an impl declares its type parameters after `impl`: `impl<{}> {written}`",
        names.join(", ")
    )
}

pub fn duplicate_generic_parameter(name: &str) -> String {
    format!("duplicate generic parameter '{name}'")
}

pub fn hidden_generic_parameter(name: &str, method: &str, owner: &str) -> String {
    format!(
        "generic parameter '{name}' of `{method}` hides the one of its {owner}; rename one of them"
    )
}

pub const INLINE_ONLY_ALWAYS: &str = "#[inline] takes no argument or `always`";
pub const LINK_NAME_EXPECTS_ONE: &str = "#[link_name] expects exactly one argument";

pub fn assignment_type_mismatch(expected: &impl Display, found: &impl Display) -> String {
    format!("assignment type mismatch: {expected} = {found}")
}

pub const MEMCPY_EXPECTS_THREE: &str = "@memcpy expects exactly 3 arguments (dst, src, len)";
pub const MEMSET_EXPECTS_THREE: &str = "@memset expects exactly 3 arguments (dst, value, len)";
pub const MEMMOVE_EXPECTS_THREE: &str = "@memmove expects exactly 3 arguments (dst, src, len)";
pub const TEST_TAKES_NO_ARGUMENTS: &str = "#[test] attribute takes no arguments";
pub const COMPTIME_REQUIRED: &str = "cannot evaluate this expression at compile time";

pub const MAIN_SIGNATURE: &str = "the entry point must be defined as `i32 main()`";

pub fn imported_main_signature(module: &str) -> String {
    format!("in module `{module}`, {MAIN_SIGNATURE}")
}

pub fn test_fn_must_take_no_parameters(name: &str) -> String {
    format!("test function `{name}` must take no parameters")
}

pub fn test_fn_must_return_void(name: &str) -> String {
    format!("test function `{name}` must return void")
}

pub fn bitwise_operator_requires_integers(left: &impl Display, right: &impl Display) -> String {
    format!("bitwise operator requires integer operands, got {left} and {right}")
}

pub fn bitwise_assignment_requires_integers(left: &impl Display, right: &impl Display) -> String {
    format!("bitwise assignment requires integer types, found {left} and {right}")
}

pub const FILE_EXPECTS_ZERO: &str = "@file() takes 0 arguments";
pub const LINE_EXPECTS_ZERO: &str = "@line() takes 0 arguments";
pub const COLUMN_EXPECTS_ZERO: &str = "@column() takes 0 arguments";
pub const DBG_EXPECTS_ONE: &str = "@dbg expects exactly 1 argument";
pub const WASM_F80_UNSUPPORTED: &str =
    "`f80` is not supported on WebAssembly targets: wasm has no 80-bit float type (use `f64`)";
pub const C_CALLBACK_UNSUPPORTED: &str = "unsupported C callback signature: use ABI-compatible scalars (not bool, narrow/128-bit integers, or f80), or pointers to aggregates";
pub const C_FUNCTION_VALUE_UNSUPPORTED: &str = "cannot use this C function as a value: variadic, aggregate, enum, bool, narrow/128-bit integer, and f80 signatures require ABI-aware function pointers";
pub fn owner_init_plan_error(detail: &str) -> String {
    format!("invalid owner initialization layout: {detail}")
}

/// A method called on a type parameter that none of its bounds declares.
pub fn method_not_in_bounds(
    param: &str,
    method: &str,
    bounds: &[String],
    providers: &[String],
) -> String {
    let declared = if bounds.is_empty() {
        format!("`{param}` has no bounds")
    } else {
        format!("the bounds of `{param}` ({{{}}}) do not declare it", bounds.join(", "))
    };
    let hint = match providers {
        [] => String::new(),
        [one] => format!("; add a bound such as `{param}{{{one}}}`"),
        many => format!("; add a bound that declares it, one of: {}", many.join(", ")),
    };
    format!("cannot call method `{method}` on type parameter `{param}`: {declared}{hint}")
}

/// `Source<i64>`.
pub fn bound_text(trait_name: &str, args: &[impl Display]) -> String {
    if args.is_empty() {
        return trait_name.to_string();
    }
    let args: Vec<String> = args.iter().map(ToString::to_string).collect();
    format!("{trait_name}<{}>", args.join(", "))
}

/// Which declaration asks for a bound, as the end of a message about it.
pub fn required_bound(callee: Option<&str>, param: &impl Display) -> String {
    callee.map_or_else(String::new, |callee| format!(", which `{callee}` requires of `{param}`"))
}

pub fn unmet_bound(ty: &impl Display, required: &str, through: &str, reason: &str) -> String {
    format!("`{ty}` does not implement `{required}`{through}{reason}")
}

pub fn parameter_lacks_bound(param: &str, required: &str, reason: &str) -> String {
    format!(
        "`{param}` does not implement `{required}`{reason}; add it to the bound set of `{param}`"
    )
}

pub fn packed_holds_aligned(name: &str, field: &impl Display) -> String {
    format!(
        "packed struct '{name}' cannot hold {field}: a packed field can be at any address, which breaks its `#[align]`; hold a pointer to it"
    )
}

pub fn aligned_struct_undefined(name: &str) -> String {
    format!("a field type of the aligned struct '{name}' is not fully defined")
}

pub fn no_type_of_alignment(align: u32) -> String {
    format!("the target has no type with an alignment of {align} bytes")
}

pub fn packed_field_view(ty: &impl Display) -> String {
    format!(
        "cannot view packed field {ty}: its elements may be unaligned; copy it to a local first"
    )
}

pub fn packed_field_method(method: &str, ty: &impl Display) -> String {
    format!(
        "cannot call '{method}' on packed field {ty}: its elements may be unaligned; copy it to a local first"
    )
}

/// What needs the Slice view: a method, or iterating.
fn slice_view_use(ty: &impl Display, method: Option<&str>) -> String {
    match method {
        Some(method) => format!("method '{method}' on {ty}"),
        None => format!("iterating {ty}"),
    }
}

pub fn slice_view_needs_import(ty: &impl Display, method: Option<&str>) -> String {
    format!("{} uses its Slice view: add `import std.slice;`", slice_view_use(ty, method))
}

pub fn mixed_sequence(ty: &impl Display, method: Option<&str>) -> String {
    format!(
        "{} needs a Slice view: only an array or a tuple whose elements share one type has Slice methods",
        slice_view_use(ty, method)
    )
}

pub fn missing_super_trait(missing: &str, child: &str) -> String {
    format!("missing super trait '{missing}' for trait '{child}'")
}

pub fn missing_operator(method: &str, ty: &impl Display) -> String {
    format!("missing operator overload '{method}' for {ty}")
}

/// More than one bound declares the method called on a type parameter.
pub fn bound_method_ambiguous(param: &str, method: &str, traits: &[String]) -> String {
    let example = traits
        .first()
        .map(|name| format!("; disambiguate with `{name}.{method}(...)`"))
        .unwrap_or_default();
    format!(
        "method `{method}` on `{param}` is ambiguous: it is declared by bounds {}{example}",
        traits.join(", ")
    )
}

pub fn trait_method_requires_receiver(trait_name: &str, method: &str) -> String {
    format!("trait method '{trait_name}.{method}' requires a receiver as its first argument")
}

pub fn static_trait_method_needs_type(trait_name: &str, method: &str) -> String {
    format!(
        "cannot call static trait method '{trait_name}.{method}' without a target type; call 'Type.{method}(...)' instead"
    )
}

pub fn trait_has_no_method(trait_name: &str, method: &str) -> String {
    format!("trait '{trait_name}' has no method '{method}'")
}

pub fn type_does_not_implement_trait(ty: &impl Display, trait_name: &str) -> String {
    format!("type '{ty}' does not implement trait '{trait_name}'")
}

pub fn type_param_missing_bound(param: &str, trait_name: &str) -> String {
    format!("type parameter '{param}' does not have bound '{trait_name}'")
}

/// A bound method called with the wrong number of arguments.
pub fn bound_method_arity(method: &str, trait_name: &str, expected: usize, found: usize) -> String {
    format!("`{trait_name}.{method}` takes {expected} argument(s), found {found}")
}

/// A bound method argument whose type does not match the trait signature.
pub fn bound_method_argument(
    method: &str,
    trait_name: &str,
    expected: &str,
    found: &str,
) -> String {
    format!("argument to `{trait_name}.{method}` expects {expected}, found {found}")
}

/// A bound method call whose own type parameter no argument determines.
pub fn bound_method_uninferred(method: &str, trait_name: &str, param: &str) -> String {
    format!(
        "cannot infer type parameter `{param}` of `{trait_name}.{method}`: no argument determines it"
    )
}

/// `T{A, B` without its closing brace.
pub fn bound_set_unterminated(param: &str) -> String {
    format!("unterminated trait bound set for '{param}'")
}

/// A bound set entry that names no trait (`T{, A}`).
pub fn bound_set_expected_trait(param: &str) -> String {
    format!("expected a trait in the bound set of '{param}'")
}

/// `T{}`.
pub fn bound_set_empty(param: &str) -> String {
    format!("the bound set of '{param}' is empty")
}

/// The retired `T: Trait` spelling in a generic parameter list.
pub fn bound_set_colon_form(param: &str) -> String {
    format!(
        "trait bounds are written as a set: `{param}{{Trait}}` or `{param}{{A, B}}`, not `{param}: Trait`"
    )
}

/// The retired `where T: Trait` spelling.
pub fn where_bound_set_colon_form() -> String {
    "where-clause bounds are written as a set: `where T{Trait}`, not `where T: Trait`".to_string()
}

/// A where-clause type with no bound set after it.
pub fn where_bound_set_missing() -> String {
    "expected a bound set `{Trait}` after the where-clause type".to_string()
}

/// `where T{A` without its closing brace.
pub fn where_bound_set_unterminated() -> String {
    "unterminated where-clause bound set".to_string()
}

/// Two traits in a where-clause bound set without a comma between them.
pub fn where_bound_set_separator() -> String {
    "expected ',' or '}' in where-clause bound set".to_string()
}

// Implicit conversions (#214).

pub fn mixed_numeric_operands(left: impl Display, right: impl Display) -> String {
    format!(
        "mixed numeric operands {left} and {right}: neither converts to the other without loss, \
         convert one explicitly with a `(T)value` cast"
    )
}

pub fn lossy_conversion_note(from: impl Display, to: impl Display, reason: &str) -> String {
    format!(
        "; implicit conversion from {from} to {to} is not allowed because {reason}, write `({to})value`"
    )
}

pub fn checked_conversion_note(from: impl Display, to: impl Display, reason: &str) -> String {
    format!(
        "; implicit conversion from {from} to {to} is not allowed because {reason}, use `{to}(value)` (which returns a `Result`)"
    )
}

pub fn enum_integer_conversion_note(to: impl Display, to_is_enum: bool) -> String {
    if to_is_enum {
        format!(
            "; enums and integers convert only explicitly, use `{to}(value)` (which returns a `Result`)"
        )
    } else {
        format!("; enums and integers convert only explicitly, write `({to})value`")
    }
}

pub fn integer_literal_not_exact(negated: bool, magnitude: u128, ty: impl Display) -> String {
    let sign = if negated { "-" } else { "" };
    format!("integer literal {sign}{magnitude} is not exactly representable in {ty}")
}

pub fn constant_does_not_fit(value: i128, ty: impl Display) -> String {
    format!("constant expression evaluates to {value}, which does not fit in type {ty}")
}

pub fn pattern_does_not_fit(value: &str, ty: impl Display) -> String {
    format!("integer pattern {value} does not fit the scrutinee type {ty}")
}

pub const PAYLOAD_PATTERN: &str =
    "a payload pattern must be a name, `_` or `[...]`; bind the payload and compare it in a guard";

pub fn float_pattern_on_non_float(pattern: &str, ty: impl Display) -> String {
    format!("'{pattern}' pattern is only valid when matching on 'f32' or 'f64', found '{ty}'")
}

pub fn float_pattern_overflows(ty: impl Display) -> String {
    format!(
        "floating-point pattern literal overflows '{ty}'; use 'inf' or '-inf' to match infinity"
    )
}

pub fn range_pattern_non_ordered_scrutinee(ty: impl Display) -> String {
    format!("range pattern requires an integer or char scrutinee, found '{ty}'")
}

pub fn range_pattern_bound_mismatch(found: impl Display, expected: impl Display) -> String {
    format!("range pattern bound type '{found}' does not match scrutinee type '{expected}'")
}

pub const RANGE_PATTERN_MIXED_CHAR: &str =
    "range pattern bounds cannot mix char and integer values";

pub fn empty_range_pattern(lo: &str, hi: &str, inclusive: bool) -> String {
    if !inclusive && lo == hi {
        format!("empty range pattern `{lo}..{hi}` matches nothing; use `{lo}..={hi}` or `{lo}`")
    } else if inclusive {
        format!(
            "empty range pattern `{lo}..={hi}`: start is greater than end; swap the bounds to `{hi}..={lo}`"
        )
    } else {
        format!(
            "empty range pattern `{lo}..{hi}`: start is greater than end; swap the bounds to `{hi}..{lo}`"
        )
    }
}

pub fn integer_literal_does_not_fit(negated: bool, magnitude: u128, ty: impl Display) -> String {
    let sign = if negated { "-" } else { "" };
    format!("integer literal {sign}{magnitude} does not fit in type {ty}")
}

pub fn argument_value_does_not_fit(position: usize, value: i128, ty: impl Display) -> String {
    format!("; argument {position} is {value}, which does not fit in type {ty}")
}

/// A number passed for a `&T` parameter of another number type.
pub fn borrowed_argument_type(
    position: usize,
    param: impl Display,
    found: impl Display,
    inner: impl Display,
    is_mutable: bool,
) -> String {
    let convert = if is_mutable {
        String::new()
    } else {
        format!("; convert it first, as in `{inner}(value)`")
    };
    format!(
        "; argument {position}: {param} borrows a value of type {inner}, and this one has type {found}{convert}"
    )
}

/// `note` is a `lossy_conversion_note`, which starts with "; ".
pub fn argument_conversion_hint(position: usize, note: &str) -> String {
    format!("; argument {position}: {}", note.trim_start_matches("; "))
}

pub fn constant_overflows(ty: impl Display) -> String {
    format!("constant expression overflows: its value does not fit in type {ty}")
}

/// `value / -1`, where `value` is the lowest of its type.
pub fn quotient_overflows(value: i128, ty: impl Display) -> String {
    format!("integer overflow: the result of dividing {value} by -1 does not fit in type {ty}")
}

/// A shift by a negative count or by the width of the type or more.
pub fn shift_count_out_of_range(count: impl Display, ty: impl Display, bits: u32) -> String {
    format!("shift count {count} is out of range for type {ty} (expected 0..{bits})")
}

pub fn range_bounds_mismatch(requirement: &str, left: impl Display, right: impl Display) -> String {
    format!("range bounds must be {requirement}, got {left} and {right}")
}

/// A range value in a program whose own type hides the one of `std.range`.
pub fn range_type_missing(name: &str) -> String {
    format!(
        "a range value is a `{name}` of `std.range`, which this program does not import or replaces with a type of its own"
    )
}

/// `for i in 5..1`: `start`, `operator` and `end` are the source text.
pub fn reversed_range(start: &str, operator: &str, end: &str) -> String {
    format!(
        "range `{start}{operator}{end}` is empty: its start is greater than its end; to count down, use `({end}{operator}{start}).reverse()`"
    )
}

pub fn constant_too_many_branches(ty: impl Display) -> String {
    format!(
        "constant expression has too many `?:` branches to range-check against type {ty}; split it into parts stored in separate variables"
    )
}

/// A call-once lambda (one that moves a capture out) passed where a callable
/// bound asks for repeated calls (#217).
pub fn callable_bound_call_once(bound: &impl std::fmt::Display) -> String {
    format!(
        "this lambda can be called only once because it moves a capture out; a callable bound `{bound}` may call it many times"
    )
}

/// A callable whose signature differs from its callable bound (#217).
pub fn callable_bound_mismatch(
    bound: &impl std::fmt::Display,
    found: &impl std::fmt::Display,
) -> String {
    format!("callable of type `{found}` does not match the callable bound `{bound}`")
}

/// A value that is not callable passed for a callable bound (#217).
pub fn callable_bound_not_callable(
    bound: &impl std::fmt::Display,
    found: &impl std::fmt::Display,
) -> String {
    format!("`{found}` is not callable; the callable bound `{bound}` takes a function or a lambda")
}

pub fn unresolved_import(module: &str) -> String {
    format!("import `{module}` could not be resolved")
}

/// `error` is why the interface at `path` cannot be read.
pub fn invalid_module_interface(path: impl std::fmt::Display, error: &str) -> String {
    format!("cannot import `{path}`: {error}; rebuild the module with this compiler")
}

/// `text` is the source of a declaration that a module interface publishes.
pub fn invalid_published_declaration(text: &str, reason: &str) -> String {
    let start = text.lines().next().unwrap_or_default().trim();
    format!("invalid module interface: published declaration `{start}` cannot be read: {reason}")
}

/// The note says what is wrong.
pub fn invalid_published_use(module: &str) -> String {
    format!(
        "cannot import `{module}`: a declaration that it publishes is invalid; rebuild the module"
    )
}

pub fn published_syntax_error(line: u32, column: u32, error: &str) -> String {
    format!("{error} (line {line}, column {column} of the declaration)")
}

pub fn published_declaration_count(found: usize) -> String {
    format!("expected one declaration, found {found}")
}

pub fn invalid_copied_default(template: usize) -> String {
    format!(
        "invalid module interface: published declaration {template} copies a default method that its trait does not have"
    )
}

pub fn invalid_template_fact(fact: &str) -> String {
    format!(
        "invalid module interface: it records a decision about a published declaration that cannot be read: {fact}"
    )
}

pub fn untyped_expression(kind: &str) -> String {
    format!("internal compiler error: no resolved type for this {kind}")
}

/// A view stored in a global, a static or a caller's storage outlives the
/// local it points into.
pub fn view_escapes_local(name: &str) -> String {
    format!("a view of '{name}' is stored where it outlives it")
}

pub const VIEW_OF_TEMPORARY_ESCAPES: &str = "a view of a temporary is stored where it outlives it";
pub const VIEW_OF_PARAMETER_KEPT: &str = "a view borrowed from a parameter cannot be kept in a global or static: it may not outlive the call";

pub const LAMBDA_KEEPS_PARAMETER: &str =
    "this lambda keeps a view that it is lent only for one call: store a copy of the value instead";

pub fn view_outlives_owner(name: &str) -> String {
    format!("this view of '{name}' is used after '{name}' was moved, dropped or went out of scope")
}

pub const NOTE_BORROWED_HERE: &str = "the view was taken here";

pub fn destructor_reads_expired_view(name: &str) -> String {
    format!("this borrow ends before the destructor of '{name}', which may read it, runs")
}

pub const VIEW_OUTLIVES_TEMPORARY: &str =
    "this view of a temporary is used after the block holding the temporary ended";
pub const CANNOT_WRITE_THROUGH_SHARED: &str =
    "cannot write through a shared reference or a view of one; borrow it with `&mut` instead";

pub fn cannot_write_const_through_view(name: &str) -> String {
    format!("cannot mutate const variable '{name}' through a mutable borrow or a view")
}

pub fn cannot_mutate_const_receiver(method: &str, name: &str) -> String {
    format!("cannot call '{method}' on const variable '{name}': it takes `&mut self`")
}

pub fn unsafe_deref(ty: &impl Display) -> String {
    format!("unsafe operation: dereferences raw pointer `{ty}`")
}

pub fn unsafe_field(field: &str, ty: &impl Display) -> String {
    format!("unsafe operation: accesses field `{field}` through raw pointer `{ty}`")
}

pub fn unsafe_index(ty: &impl Display) -> String {
    format!("unsafe operation: indexes raw pointer `{ty}` without a bounds check")
}

pub fn unsafe_slice(ty: &impl Display) -> String {
    format!("unsafe operation: slices raw pointer `{ty}` without a bounds check")
}

pub fn unsafe_pointer_arithmetic(ty: &impl Display) -> String {
    format!("unsafe operation: pointer arithmetic on `{ty}`")
}

pub fn unsafe_int_to_pointer(ty: &impl Display) -> String {
    format!("unsafe operation: casts an integer to pointer `{ty}`")
}

pub fn unsafe_pointer_cast(from: &impl Display, to: &impl Display) -> String {
    format!("unsafe operation: reinterprets `{from}` as `{to}`")
}

pub fn unsafe_function_cast(from: &impl Display, to: &impl Display) -> String {
    format!("unsafe operation: casts `{from}` to `{to}` through a function type")
}

pub fn unsafe_memory_builtin(name: &str) -> String {
    format!("unsafe operation: `@{name}` writes raw memory")
}

pub const UNSAFE_DROP_IN_PLACE: &str =
    "unsafe operation: `@drop_in_place` drops values through a raw pointer";
pub const UNSAFE_ASM: &str = "unsafe operation: inline `@asm`";

pub fn unsafe_extern_call(name: &str) -> String {
    format!("unsafe operation: calls C function `{name}`")
}

pub fn unsafe_call(name: &str, reason: UnsafeReason) -> String {
    let why = match reason {
        UnsafeReason::PointerArgument => "whose unsafe operations use its raw pointer arguments",
        UnsafeReason::ForgedReturn => "which returns a raw pointer it forged",
    };
    format!("unsafe operation: calls `{name}`, {why}")
}

pub fn note_unsafe_scope(function: &str) -> String {
    format!("inferred unsafe scope: this block in `{function}`")
}

pub fn sanitizer_bounds(index: i128, length: i64) -> String {
    format!("sanitizer[bounds]: index {index} is out of bounds for fixed array of length {length}")
}

pub fn sanitizer_bounds_note(length: i64) -> String {
    format!(
        "review: out-of-bounds indexing corrupts adjacent stack/global memory; fix: keep index within 0..{length} or use `Slice<T>` / `Vec<T>` for bounds-checked access"
    )
}

pub const SANITIZER_NULL_LITERAL: &str =
    "sanitizer[null-deref]: dereferencing a literal null pointer";
pub const SANITIZER_NULL_LITERAL_NOTE: &str = "review: dereferencing `null` traps immediately with SEGV; fix: check `ptr != null` before dereferencing or use `Optional<T>`";

pub fn sanitizer_null(name: &str) -> String {
    format!("sanitizer[null-deref]: dereferencing null raw pointer '{name}'")
}

pub fn sanitizer_null_note(name: &str) -> String {
    format!(
        "review: '{name}' is null here and will trap with SEGV; fix: guard with `if ({name} != null)` or assign a valid allocation first"
    )
}

pub fn sanitizer_use_after_free(name: &str) -> String {
    format!("sanitizer[use-after-free]: use of raw pointer '{name}' after it was freed")
}

pub fn sanitizer_use_after_free_note(name: &str) -> String {
    format!(
        "previously freed here; fix: stop using '{name}' after `free({name})`, set `{name} = null;`, or manage ownership with `Box<T>` / `Vec<T>`"
    )
}

pub fn sanitizer_double_free(name: &str) -> String {
    format!("sanitizer[double-free]: double free of raw pointer '{name}'")
}

pub fn sanitizer_double_free_note(name: &str) -> String {
    format!(
        "first freed here; fix: remove the duplicate `free({name})`, set `{name} = null;` after freeing, or use `Box<T>` / `defer free({name})`"
    )
}

pub fn sanitizer_leak(name: &str) -> String {
    format!("sanitizer[leak]: heap allocation '{name}' is never freed or returned")
}

pub fn sanitizer_leak_note(name: &str) -> String {
    format!(
        "review: memory allocated here leaks when '{name}' leaves scope; fix: add `defer free({name});` or wrap in `Box<T>`"
    )
}

pub fn sanitizer_overwrite(name: &str) -> String {
    format!("sanitizer[leak]: heap allocation '{name}' is overwritten before being freed")
}

pub fn sanitizer_overwrite_note(name: &str) -> String {
    format!(
        "review: previous allocation at this site leaks when '{name}' is reassigned; fix: call `free({name})` before overwriting or use `Box<T>`"
    )
}

pub fn sanitizer_stack_escape(pointer: Option<&str>, target: Option<&str>) -> String {
    let prefix = "sanitizer[stack-escape]: returning raw pointer";
    match (pointer, target) {
        (Some(pointer), Some(target)) => {
            format!("{prefix} '{pointer}' pointing to stack local '{target}'")
        }
        (Some(pointer), None) => format!("{prefix} '{pointer}' pointing to a stack local"),
        (None, Some(target)) => format!("{prefix} to stack local '{target}'"),
        (None, None) => format!("{prefix} to a stack local"),
    }
}

pub fn sanitizer_stack_escape_note(target: Option<&str>) -> String {
    let what = match target {
        Some(target) => format!("local '{target}' is"),
        None => "pointer targets a local variable".to_string(),
    };
    format!(
        "{what} destroyed when this function returns; fix: return the value directly or heap-allocate with `Box<T>.new(...)`"
    )
}

pub const AMBIGUOUS_NULL: &str =
    "cannot infer type for `null`; specify a raw pointer, function pointer, or `str` type";

pub fn null_for_reference(expected: &impl Display) -> String {
    format!("cannot use `null` for reference type `{expected}`; references are never null")
}

pub fn null_for_non_pointer(expected: &impl Display) -> String {
    format!(
        "cannot use `null` with type `{expected}`; `null` requires a raw pointer, function pointer, or `str`"
    )
}

pub fn pointer_cast_arity(found: usize) -> String {
    format!("pointer cast expects 1 argument, found {found}")
}

pub fn ptr_arity(found: usize) -> String {
    format!("`Ptr` expects 1 pointee type argument, found {found}")
}

pub const PTR_IS_BUILT_IN: &str = "`Ptr` is a built-in type and cannot be declared";
pub const PTR_NEEDS_TYPE_ARG: &str = "`Ptr` requires a pointee type argument, as in `Ptr<T>`";

pub fn numeric_cast_arity(to: &impl Display) -> String {
    format!("conversion to {to} requires exactly one argument")
}
pub const STR_NUMBER: &str = "str cannot own formatted digits; use String(n)";
pub const LOW_BITS_WIDTH: &str =
    "low_bits requires a wider integer; use same_bits for equal widths";
pub const SAME_BITS_WIDTH: &str =
    "same_bits requires an equal-width integer; use low_bits for a wider source";
pub const GENERIC_CAST: &str =
    "a cast involving a type parameter requires a literal or the same type";

pub const FLOAT_LITERAL_RANGE: &str = "floating-point literal does not fit in f32";
pub const MISSING_CAST_TYPE: &str = "numeric cast has no recorded type";
pub const MISSING_PARSE_RESULT: &str = "numeric parser did not return a result";
pub const GENERIC_LITERAL_TARGET: &str =
    "a generic literal cast must give its target type directly";

pub const MISSING_CHECKED_MATH_TYPE: &str = "checked arithmetic call has no recorded type";
pub const INVALID_MATH_ERROR: &str = "`MathError` must define unit variants `Overflow`, `Underflow`, and `DivisionByZero` for checked arithmetic";

pub fn checked_math_non_integer(method: &str, receiver: &impl Display) -> String {
    format!("`{method}` is only defined on integer types, not `{receiver}`")
}

pub fn checked_math_unsigned_abs(receiver: &impl Display) -> String {
    format!("`checked_abs` is only defined on signed integer types, not `{receiver}`")
}

pub fn checked_math_arity(method: &str, expected: usize, found: usize) -> String {
    format!("`{method}` expects {expected} argument(s), found {found}")
}

pub fn checked_math_operand_mismatch(
    method: &str,
    expected: &impl Display,
    found: &impl Display,
) -> String {
    format!("`{method}` expects `{expected}`, found `{found}`")
}

pub fn checked_math_shift_count(method: &str, found: &impl Display) -> String {
    format!("`{method}` takes a `u32` shift count, found `{found}`")
}

pub fn built_in_method_conflict(method: &str, ty: &impl Display) -> String {
    format!("`{method}` is a built-in method of `{ty}`; give this method another name")
}
