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

/// Sanitize a canonical type key into a mangled-name-safe token:
/// non-alphanumeric characters collapse to a single underscore, and
/// `*`/`&` become `ptr_`/`ref_`.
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
        Type::Named { path, generics } => crate::semantic::monomorph::mangle_name(&path.join("::"), generics),
        _ => array_owner(&target.canonical_key()),
    };
    format!("{CAST_PREFIX}{target}")
}

pub fn is_cast_method(name: &str) -> bool {
    name.starts_with(CAST_PREFIX)
}

pub fn sanitize_type_key(value: &str) -> String {
    sanitize(&value.replace('*', "ptr_").replace('&', "ref_"))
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

/// The libSystem functions that `std/sys/os_macos.ag` calls, sorted.
const LIBSYSTEM_NAMES: &[&str] = &[
    "_NSGetExecutablePath",
    "__error",
    "__getdirentries64",
    "_exit",
    "accept",
    "bind",
    "chdir",
    "clock_gettime",
    "close",
    "connect",
    "dup",
    "dup2",
    "execve",
    "faccessat",
    "fcntl",
    "fork",
    "fstat",
    "fstatat",
    "fsync",
    "ftruncate",
    "getcwd",
    "getentropy",
    "getpeername",
    "getpid",
    "getppid",
    "getsockname",
    "getsockopt",
    "ioctl",
    "isatty",
    "kevent",
    "kill",
    "kqueue",
    "listen",
    "lseek",
    "mach_vm_region",
    "mkdirat",
    "mmap",
    "mprotect",
    "munmap",
    "nanosleep",
    "openat",
    "os_sync_wait_on_address",
    "os_sync_wait_on_address_with_timeout",
    "os_sync_wake_by_address_all",
    "os_sync_wake_by_address_any",
    "pipe",
    "poll",
    "pread",
    "preadv",
    "proc_pidfdinfo",
    "pthread_attr_destroy",
    "pthread_attr_init",
    "pthread_attr_setstacksize",
    "pthread_create",
    "pthread_exit",
    "pthread_join",
    "pthread_sigmask",
    "pthread_threadid_np",
    "pwrite",
    "pwritev",
    "read",
    "readlinkat",
    "readv",
    "realpath",
    "recvfrom",
    "renameat",
    "sched_yield",
    "sendto",
    "setpgid",
    "setsid",
    "setsockopt",
    "shutdown",
    "sigaction",
    "socket",
    "socketpair",
    "sysctlbyname",
    "task_info",
    "unlinkat",
    "wait4",
    "write",
    "writev",
];

pub fn is_libsystem_name(name: &str) -> bool {
    LIBSYSTEM_NAMES.binary_search(&name).is_ok()
}

/// Ends the symbol of a function that would otherwise take a libSystem name.
const LIBSYSTEM_CLASH_SUFFIX: &str = ".silver";

/// The symbol of a free function with one signature: its name. On macOS a
/// program's own `read` would replace the libSystem function std calls, so
/// those names get a suffix. The rule looks at nothing but the name and the
/// target, so every module agrees on the symbol.
pub fn plain_free_function_symbol(name: &str, is_macos: bool) -> String {
    if is_macos && is_libsystem_name(name) {
        format!("{name}{LIBSYSTEM_CLASH_SUFFIX}")
    } else {
        name.to_string()
    }
}

/// The source name behind a symbol of [`plain_free_function_symbol`].
pub fn plain_free_function_name(symbol: &str) -> &str {
    symbol
        .strip_suffix(LIBSYSTEM_CLASH_SUFFIX)
        .unwrap_or(symbol)
}

/// Canonical hash key for a (non-generic) free function.
pub fn free_function_key(
    name: &str,
    params: &[String],
    ret: Option<&str>,
    variadic: bool,
) -> String {
    format!(
        "{name}({}{}) -> {}",
        params.join(","),
        variadic_marker(variadic),
        ret_key(ret)
    )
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
    let args_part = args
        .iter()
        .map(|arg| sanitize_type_key(arg))
        .collect::<Vec<_>>()
        .join("_");
    let params_part = params
        .iter()
        .map(|param| sanitize_type_key(param))
        .collect::<Vec<_>>()
        .join("_");
    let hash = signature_hash(&generic_function_key(name, args, params, ret, variadic));
    format!(
        "{name}__{}_{}__{}_{}__{}",
        args.len(),
        args_part,
        params.len(),
        params_part,
        hash
    )
}

/// Symbol for an overloaded non-generic free function: `{name}__{hash}`.
/// (Single-signature names keep the plain `{name}` symbol.)
pub fn overloaded_free_function_symbol(
    name: &str,
    params: &[String],
    ret: Option<&str>,
    variadic: bool,
) -> String {
    format!(
        "{name}__{}",
        signature_hash(&free_function_key(name, params, ret, variadic))
    )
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

    #[test]
    fn libsystem_names_are_those_the_macos_seam_binds() {
        let seam = include_str!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../../std/sys/os_macos.ag"
        ));
        let mut bound: Vec<&str> = seam
            .split("#[link_name(\"")
            .skip(1)
            .filter_map(|rest| rest.split_once('"').map(|(name, _)| name))
            .collect();
        bound.sort_unstable();
        bound.dedup();
        assert_eq!(bound, LIBSYSTEM_NAMES);
    }

    #[test]
    fn only_macos_renames_libsystem_names() {
        assert_eq!(plain_free_function_symbol("read", true), "read.silver");
        assert_eq!(plain_free_function_symbol("read", false), "read");
        assert_eq!(plain_free_function_symbol("reader", true), "reader");
        assert_eq!(plain_free_function_name("read.silver"), "read");
    }
}
