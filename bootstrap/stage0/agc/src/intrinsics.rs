//! Compiler-recognized intrinsic function names.
//!
//! These are not real functions: they never enter the symbol table, never get
//! LLVM function declarations, and never reach the linker. Each stage that
//! inspects call sites (semantic analyzer, type checker, codegen) recognizes
//! them by name and handles them specially.
//!
//! Atomic intrinsics lower to LLVM atomic instructions (`load atomic`,
//! `store atomic`, `atomicrmw`, `cmpxchg`, `fence`). The element type is
//! encoded in the name suffix because Silver emits opaque LLVM pointers, so
//! the pointee type is not recoverable from a pointer value at codegen time.

use crate::parser::ast::PrimitiveType;

/// The operation of an `__atomic_*` intrinsic, and the element type its suffix
/// names (none for `fence`). Returns `None` for any other name.
pub fn atomic_intrinsic(name: &str) -> Option<(&str, Option<PrimitiveType>)> {
    use PrimitiveType as P;
    let body = name.strip_prefix("__atomic_")?;
    if body == "fence" {
        return Some((body, None));
    }
    let (op, suffix) = body.rsplit_once('_')?;
    let element = match suffix {
        "i8" => P::I8,
        "i32" => P::I32,
        "i64" => P::I64,
        "u32" => P::U32,
        "u64" => P::U64,
        "f32" => P::F32,
        "f64" => P::F64,
        _ => return None,
    };
    let supported = match op {
        "load" | "store" | "exchange" | "fetch_sub" | "cmpxchg" => {
            matches!(element, P::I8 | P::I32 | P::I64)
        }
        "fetch_add" => true,
        "fetch_min" | "fetch_max" => element != P::I8,
        _ => false,
    };
    supported.then_some((op, Some(element)))
}

/// Returns true when `name` is a recognized `__atomic_*` intrinsic.
pub fn is_atomic_intrinsic_name(name: &str) -> bool {
    atomic_intrinsic(name).is_some()
}
