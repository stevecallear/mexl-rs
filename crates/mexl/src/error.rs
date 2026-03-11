use thiserror::Error;

/// Represents errors that can occur in the Mexl library.
#[derive(Error, Debug, PartialEq)]
pub enum MexlError {
    #[error("Parser error: {0}")]
    Parse(String),
    #[error("Compiler error: {0}")]
    Compile(String),
    #[error("Runtime error: {0}")]
    Runtime(String),
}
