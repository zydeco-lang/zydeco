use std::{
    fmt::{Display, Formatter},
    process::{Command, ExitStatus},
};
use thiserror::Error;

#[derive(Clone, Copy, Debug)]
pub enum NativeTool {
    Archive,
    Rustc,
    Linker,
}

/// An external tool that could not start or did not succeed.
#[derive(Debug, Error)]
pub enum ToolError {
    #[error("cannot start {tool}: {source}")]
    Start {
        tool: NativeTool,
        #[source]
        source: std::io::Error,
    },
    #[error("{tool} exited with {status}:\n{stderr}")]
    Failed { tool: NativeTool, status: ExitStatus, stderr: String },
}

impl NativeTool {
    pub fn run(self, command: &mut Command) -> Result<(), ToolError> {
        self.output(command).map(|_| ())
    }

    /// Return the standard output of a successful run.
    pub fn output(self, command: &mut Command) -> Result<String, ToolError> {
        let output = command.output().map_err(|source| ToolError::Start { tool: self, source })?;
        if output.status.success() {
            Ok(String::from_utf8_lossy(&output.stdout).into_owned())
        } else {
            Err(ToolError::Failed {
                tool: self,
                status: output.status,
                stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
            })
        }
    }
}

impl Display for NativeTool {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(match self {
            | Self::Archive => "ar",
            | Self::Rustc => "rustc",
            | Self::Linker => "cc",
        })
    }
}
