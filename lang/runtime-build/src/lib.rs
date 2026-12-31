//! Runtime sources and the commands that turn them into linkable artifacts.
//!
//! The CLI and its build script share this crate. The build script prelinks a launcher
//! for the compiler's own target; the CLI compiles the artifacts that were not prelinked.
//! Keep dependencies light, because Cargo builds this crate for both.

mod compile;
mod platform;
mod sources;
mod tool;

pub use compile::{RUNTIME_CODEGEN, RuntimeCompiler, RuntimeCrates, WASM_TARGET};
pub use platform::Platform;
pub use sources::{RuntimeFile, RuntimeSources};
pub use tool::{NativeTool, ToolError};

use thiserror::Error;

/// Failure to stage or compile runtime sources.
#[derive(Debug, Error)]
pub enum RuntimeBuildError {
    #[error("cannot read the runtime directory: {0}")]
    ReadSources(#[source] std::io::Error),
    #[error("cannot write runtime build files: {0}")]
    Write(#[source] std::io::Error),
    #[error(transparent)]
    Tool(#[from] ToolError),
}
