#![doc = include_str!("README.md")]

pub use zydeco_ir as ir;

/// Syntax shared by SPS and SPSLow.
pub mod syntax;
/// Structural traversal shared by the phases.
pub mod traverse;
/// Bound- and free-variable summaries shared by the phases.
pub mod variables;
/// Printing shared by the phases.
pub mod fmt;
/// Partial source value and stack protocols, independent of physical frame extent.
pub mod protocol;
/// Shared builders and definition-name lookup for Stack IR.
pub mod arena;
/// Builtin definitions for externs in stack IR.
pub mod builtin;
pub use builtin::*;

/// SPS fragments and their stack placement rules.
pub mod fragment;
pub use fragment::{PlacementError, SpsFragment};

mod pipeline;
pub use pipeline::SpsLowPipeline;

/// Built-in SPS pass selection and typed inspection hooks.
pub mod passes;

/// Following nodes through a pass by numbering their sites.
pub mod history;

/// What passes say about their decisions.
pub mod remark;

/// First-order stack-passing IR with blocks, jumps, and explicit packages.
pub mod low;
pub use low::{SpsLowConverter, SpsLowProgram, SpsLowValidationError};

/// Lexical stack-passing IR with closures and continuations.
pub mod high;

pub use high::{
    arena::*,
    check::{FragmentError, FragmentErrors, FragmentProgram},
    lower::{Lowerer, RootLowerer},
};
