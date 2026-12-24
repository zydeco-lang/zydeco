//! Direct Call-by-Value (CBV) -> ANF with multi-argument local join points -> Cranelift baseline
//! compiler (`zydeco-cbv-anf`), sharing Zydeco's front end and runtime for Pipeline A vs Pipeline B
//! comparisons.

pub mod anf;
pub mod closure;
pub mod emit;
pub mod extract;
pub mod harness;
pub mod optimize;
pub mod syntax;

pub use anf::{
    AnfAtom, AnfBody, AnfJoinId, AnfParam, AnfProgram, AnfRhs, AnfSwitchArm, AnfValidationError,
    AnfVarId,
};
pub use closure::{
    ClAtom, ClBody, ClCallee, ClFnId, ClFunc, ClJoinId, ClParam, ClRhs, ClSwitchArm, ClVarId,
    ClosureProgram,
};
pub use emit::{AnfEmitError, AnfStaticMetrics, emit_object};
pub use extract::ExtractError;
pub use harness::{ExecutionOutcome, HarnessError, HarnessRunner, RuntimeMetrics};
pub use optimize::{AnfOptPlan, MAX_COMMUTE_ARMS, MAX_INLINE_COST};
pub use syntax::{
    BridgeError, CbvBuilder, CbvCmpOp, CbvCtorDecl, CbvDataDecl, CbvDataId, CbvExpr, CbvMatchArm,
    CbvParam, CbvPrimOp, CbvType, CbvVarId, TypedCbvProgram,
};
