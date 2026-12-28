/// Prefix of every lambda's generated type name. A named type with it is a
/// lambda, called through its `__call` method.
pub const LAMBDA_TYPE_PREFIX: &str = "__silver_lambda_";

mod assigned_value;
pub mod analyzer;
pub mod borrow_check;
pub mod cfg_hook;
pub mod comptime_cast_hook;
pub mod const_generics;
pub mod constant_division;
pub mod enum_display;
pub mod linter;
pub mod macro_expand;
mod macro_fold;
pub mod methods;
pub mod monomorph;
pub mod init_plan;
pub mod kernels;
pub mod move_check;
pub mod move_path;
pub mod place;
pub mod sanitizer_check;
pub mod scoped_launch;
pub mod send_check;
pub mod serialize;
pub mod typeck;
pub mod type_audit;
pub mod type_properties;
pub mod trait_defaults;
pub mod tree_shake;
pub mod unsafety;
