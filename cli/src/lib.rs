#![allow(clippy::style)]
#![allow(clippy::useless_format)]

pub mod cli;
pub mod compile;
pub mod diagnostics;
pub mod execution;
pub mod format;
pub mod native;
pub mod library;
pub mod unit;
pub use zydeco_runtime_build::{NativeTool, Platform, RuntimeSources, ToolError};
pub use zydeco_stackir::{
    SpsFragment,
    low::representation::RepresentationStrategy,
    passes::{SpsInspection, SpsPass, SpsPlan, SpsPlanError, SpsSelection},
};

pub use crate::{
    cli::{
        BuildTarget, Cli, Commands, ExecutionOptions, ExecutionTarget, RepresentationChoice,
        SourceSelection, SpsFragmentChoice, SpsOptions, TargetArchitecture, TargetOs, TestTarget,
    },
    compile::{BackendProgram, CommandCompiler, CompileError, NativeArtifact, TestInteraction},
    diagnostics::DiagnosticRenderer,
    execution::{ExecutionError, ExecutionRunner, PreparedExecution},
    format::{SourceFormatError, SourceFormatOutcome, SourceFormatter},
    native::{BuildLifetime, BuildOptions, Executable, NativeError, WasmArtifact},
};

impl From<SpsFragmentChoice> for SpsFragment {
    fn from(choice: SpsFragmentChoice) -> Self {
        match choice {
            | SpsFragmentChoice::Duplicating => Self::Duplicating,
            | SpsFragmentChoice::BranchJoin => Self::BranchJoin,
            | SpsFragmentChoice::Full => Self::Full,
        }
    }
}

impl TryFrom<SpsOptions> for SpsSelection {
    type Error = SpsPlanError;

    fn try_from(options: SpsOptions) -> Result<Self, SpsPlanError> {
        let plan = options.sps_passes.as_deref().map(str::parse).transpose()?;
        Ok(Self {
            fragment: options.sps_fragment.map(Into::into).unwrap_or_default(),
            plan: plan.unwrap_or_default(),
        })
    }
}

impl From<RepresentationChoice> for RepresentationStrategy {
    fn from(choice: RepresentationChoice) -> Self {
        match choice {
            | RepresentationChoice::Boxed => Self::Boxed,
            | RepresentationChoice::Direct => Self::Direct,
            | RepresentationChoice::Local => Self::Local,
            | RepresentationChoice::Shared => Self::Shared,
        }
    }
}
