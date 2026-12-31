//! Collision-safe symbol mangling.
//!
//! Every function-shaped symbol carries a suffix that is a pure function of
//! its COMPLETE signature: name, concrete type arguments, concrete parameter
//! types, return type, and variadic-ness. The readable prefix keeps symbols
//! debuggable; the FNV-1a-64 hash of the canonical signature makes identical
//! symbols imply identical functions (2^-64 collision odds); and explicit
//! arity counts make the common re-segmentation ambiguities (e.g. two type
//! args + one param vs one type arg + two params) impossible structurally.
//!
//! The hash inputs are the PRE-sanitization canonical type keys of concrete
//! types, so lossy sanitization (e.g. `ptr_i32` from either `i32*` or a type
//! named `ptr_i32`) cannot alias two distinct functions.

use crate::types::Type;

/// FNV-1a 64-bit (also used for module source hashing).
pub fn fnv1a64(bytes: &[u8]) -> u64 {
    let mut hash = 0xcbf29ce484222325u64;
    for b in bytes {
        hash ^= u64::from(*b);
        hash = hash.wrapping_mul(0x100000001b3);
    }
    hash
}

/// 16 lowercase hex digits: the collision suffix for one symbol.
pub fn signature_hash(key: &str) -> String {
    format!("{:016x}", fnv1a64(key.as_bytes()))
}

/// Owner token for methods on a fixed array type. Sanitizing alone maps
/// `i32[2]` and `i32*[2]` to one name, so the canonical key's hash keeps
/// distinct array types apart.
pub fn array_owner(key: &str) -> String {
    format!("{}_{}", sanitize(key), signature_hash(key))
}

/// Starts the method name of a user-defined cast, which no source name can.
const CAST_PREFIX: &str = "cast.";

/// The method name a user-defined cast to `target` is known by.
pub fn cast_method(target: &Type) -> String {
    let target = match target {
        Type::Primitive(_) => target.canonical_key(),
        // A generic instance goes by its arguments or by its mangled name.
        Type::Named { path, generics } => type_instance(&path.join("::"), generics),
        _ => array_owner(&target.canonical_key()),
    };
    format!("{CAST_PREFIX}{target}")
}

pub fn is_cast_method(name: &str) -> bool {
    name.starts_with(CAST_PREFIX)
}

/// `keys`, the canonical keys of type arguments, as part of a name. The readable
/// part drops punctuation, so `[i64, [str, i64]]` and `[i64, str, i64]` read the
/// same there: the hash of the exact keys tells them apart.
fn type_arguments(keys: &[String]) -> String {
    let hash = signature_hash(&keys.join(","));
    format!("{}_{hash}", sanitize_type_keys(keys))
}

/// The name of the instance of the generic type `base` for `args`:
/// `Optional__i32_{hash}`. Without arguments it is `base`.
pub fn type_instance(base: &str, args: &[Type]) -> String {
    if args.is_empty() {
        return base.to_string();
    }
    format!("{base}__{}", type_arguments(&canonical_keys(args)))
}

/// How the symbol of every instance of the generic function `name` starts that
/// has `args` and takes `arity` parameters.
pub fn generic_instance_prefix(name: &str, args: &[Type], arity: usize) -> String {
    instance_prefix(name, &canonical_keys(args), arity)
}

fn instance_prefix(name: &str, args: &[String], arity: usize) -> String {
    format!("{name}__{}_{}__{arity}_", args.len(), type_arguments(args))
}

fn canonical_keys(types: &[Type]) -> Vec<String> {
    types.iter().map(Type::canonical_key).collect()
}

/// The readable part of a name: characters other than letters and digits collapse
/// to a single underscore, and `*`/`&` become `ptr_`/`ref_`.
fn sanitize_type_keys(keys: &[String]) -> String {
    let readable = |key: &String| sanitize(&key.replace('*', "ptr_").replace('&', "ref_"));
    keys.iter().map(readable).collect::<Vec<_>>().join("_")
}

fn sanitize(value: &str) -> String {
    let mut out = String::new();
    let mut last_underscore = false;
    for ch in value.chars() {
        let is_ok = ch.is_ascii_alphanumeric();
        if is_ok {
            out.push(ch);
            last_underscore = false;
        } else if !last_underscore {
            out.push('_');
            last_underscore = true;
        }
    }
    if out.is_empty() { "_".to_string() } else { out }
}

fn ret_key(ret: Option<&str>) -> &str {
    ret.unwrap_or("()")
}

fn variadic_marker(variadic: bool) -> &'static str {
    if variadic { "..." } else { "" }
}

/// Canonical hash key for a (non-generic) free function.
pub fn free_function_key(
    name: &str,
    params: &[String],
    ret: Option<&str>,
    variadic: bool,
) -> String {
    format!("{name}({}{}) -> {}", params.join(","), variadic_marker(variadic), ret_key(ret))
}

/// Canonical hash key for a generic function instance (concrete type args).
pub fn generic_function_key(
    name: &str,
    args: &[String],
    params: &[String],
    ret: Option<&str>,
    variadic: bool,
) -> String {
    format!(
        "{name}<{}>({}{}) -> {}",
        args.join(","),
        params.join(","),
        variadic_marker(variadic),
        ret_key(ret)
    )
}

/// Canonical hash key for an impl method (owner is the mangled owner name).
pub fn method_key(
    owner: &str,
    method: &str,
    params: &[String],
    ret: Option<&str>,
    variadic: bool,
) -> String {
    format!(
        "{owner}::{method}({}{}) -> {}",
        params.join(","),
        variadic_marker(variadic),
        ret_key(ret)
    )
}

/// Symbol for a generic function instance:
/// `{name}__{K}_{args}__{P}_{params}__{hash}` (K/P = arity counts).
pub fn generic_instance_symbol(
    name: &str,
    args: &[String],
    params: &[String],
    ret: Option<&str>,
    variadic: bool,
) -> String {
    let hash = signature_hash(&generic_function_key(name, args, params, ret, variadic));
    format!("{}{}__{hash}", instance_prefix(name, args, params.len()), sanitize_type_keys(params))
}

/// Symbol for an overloaded non-generic free function: `{name}__{hash}`.
/// (Single-signature names keep the plain `{name}` symbol.)
pub fn overloaded_free_function_symbol(
    name: &str,
    params: &[String],
    ret: Option<&str>,
    variadic: bool,
) -> String {
    format!("{name}__{}", signature_hash(&free_function_key(name, params, ret, variadic)))
}

/// Symbol for an impl method: `{owner}__{method}__{hash}`. Every method is
/// hashed (the previous per-(owner,method) signature index could not
/// distinguish different (owner, method) pairs that concatenate to the same
/// string, e.g. `Foo.bar__baz` vs `Foo__bar.baz`). An instance of a method with
/// type parameters hashes its `declaration` too: `f(&self, T)` and
/// `f(&self, i64)` have one signature where `T` is `i64`.
pub fn method_symbol(
    owner: &str,
    method: &str,
    params: &[String],
    ret: Option<&str>,
    variadic: bool,
    declaration: Option<&str>,
) -> String {
    let mut key = method_key(owner, method, params, ret, variadic);
    if let Some(declaration) = declaration {
        key.push_str(" of ");
        key.push_str(declaration);
    }
    format!("{owner}__{method}__{}", signature_hash(&key))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn types(signature: &str) -> Vec<Type> {
        crate::types::parse_canonical_function_signature(signature).expect("a signature").0
    }

    #[test]
    fn types_that_read_the_same_have_their_own_instance_names() {
        let lists = [
            "fn((i64,(str,i64))) -> !unit",
            "fn((i64,str,i64)) -> !unit",
            "fn(((i64,str),i64)) -> !unit",
            "fn(*mut i64) -> !unit",
            "fn(ptr_mut_i64) -> !unit",
            "fn(&i64) -> !unit",
            "fn(ref_i64) -> !unit",
            "fn(a_b,c) -> !unit",
            "fn(a,b_c) -> !unit",
            "fn(Pair<a,b>) -> !unit",
            "fn(Pair_a_b_) -> !unit",
        ]
        .map(types);
        let names: Vec<_> = lists.iter().map(|args| type_instance("Optional", args)).collect();
        let prefixes: Vec<_> =
            lists.iter().map(|args| generic_instance_prefix("same", args, 1)).collect();
        for (position, name) in names.iter().enumerate() {
            assert!(!names[..position].contains(name), "{name}");
            assert!(!prefixes[..position].contains(&prefixes[position]), "{name}");
        }
        // A program can declare `Optional__i32` itself.
        assert_ne!(type_instance("Optional", &types("fn(i32) -> !unit")), "Optional__i32");
        assert_eq!(type_instance("Plain", &[]), "Plain");
    }

    #[test]
    fn a_generic_instance_starts_with_its_prefix() {
        let args = types("fn((i64,(str,i64))) -> !unit");
        let key = [args[0].canonical_key()];
        let symbol = generic_instance_symbol("same", &key, &key, Some(&key[0]), false);
        assert!(symbol.starts_with(&generic_instance_prefix("same", &args, 1)), "{symbol}");
        assert!(!symbol.starts_with(&generic_instance_prefix("same", &args, 2)), "{symbol}");
    }
}
