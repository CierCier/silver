use inkwell::builder::BuilderError;
use inkwell::values::InstructionValueError;

use crate::lexer::Span;

pub mod abi;
pub(crate) mod bt_tables;
pub mod dwarf_bt;
pub mod llvm_ir;

pub type CodegenResult<T> = Result<T, CodegenError>;

#[derive(Debug, Clone)]
pub struct CodegenError {
    pub message: String,
    pub span: Option<Span>,
}

impl CodegenError {
    pub fn new(message: impl Into<String>) -> Self {
        Self {
            message: message.into(),
            span: None,
        }
    }

    pub fn with_span(message: impl Into<String>, span: Span) -> Self {
        Self {
            message: message.into(),
            span: Some(span),
        }
    }
}

/// A rejected builder call is a bug in the generator, not in the program.
impl From<BuilderError> for CodegenError {
    fn from(error: BuilderError) -> Self {
        Self::new(error.to_string())
    }
}

impl From<InstructionValueError> for CodegenError {
    fn from(error: InstructionValueError) -> Self {
        Self::new(error.to_string())
    }
}
