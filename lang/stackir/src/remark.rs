//! What passes say about their decisions.
//!
//! A pass can note why it changed a node, or why it left one alone that it tried to change. The
//! note names the site of the node, which outlives the rewrite and which whoever set the sites can
//! read. `Display` gives one sentence for a reader who sees that node.

use crate::ir;
use derive_more::{Display, From};
use serde::Serialize;

/// One decision about the node at one site.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Remark {
    pub site: ir::TermId,
    pub decision: Decision,
}

#[derive(Clone, Copy, Debug, Display, Eq, From, Hash, PartialEq)]
pub enum Decision {
    Applied(Rule),
    Missed(Obstacle),
}

/// Why a pass changed a node.
#[derive(Clone, Copy, Debug, Display, Eq, Hash, PartialEq, Serialize)]
#[serde(rename_all = "kebab-case")]
pub enum Rule {
    #[display("Nothing uses this value any more.")]
    UnusedValue,
    #[display("This name only stands for something else, which replaces it.")]
    NameReplaced,
    #[display("This closure only runs another one.")]
    ForwardingClosure,
    #[display("This continuation only returns what it gets, so it is left out.")]
    ForwardingContinuation,
    #[display("Calls the external function directly.")]
    ExternalCalled,
    #[display("Replaced by what the operation does.")]
    BuiltinExpanded,
    #[display("The thunk is known, so its body runs right here.")]
    KnownThunkForced,
    #[display("Used once, so it moves to its use.")]
    ClosureMoved,
    #[display("Small enough to copy to its use.")]
    ClosureCopied,
    #[display("Called once, so it moves to its call.")]
    ProcedureMoved,
    #[display("Small enough to copy to its call.")]
    ProcedureCopied,
    #[display("What this calls runs right here, but stays for copies of this call.")]
    KeptForCopies,
    #[display("The continuation is known, so the value goes straight to it.")]
    ReturnForwarded,
    #[display("The argument is known here.")]
    ArgumentPopped,
    #[display("The destructor is known, so only its branch stays.")]
    DestructorSelected,
    #[display("The outcome is known here, so only one branch stays.")]
    BranchSelected,
    #[display("Nothing calls this procedure any more.")]
    UncalledProcedure,
    #[display("Nothing needs a name for this any more.")]
    UnusedBinding,
    #[display("It is only ever called, so it needs no closure.")]
    Localized,
    #[display("Its arguments come in two steps, so one procedure takes them all at once.")]
    Uncurried,
    #[display("Each branch goes straight on to what follows.")]
    BranchesJoined,
    #[display("This procedure only runs the loop inside it, so it becomes that loop.")]
    LoopUnwrapped,
    #[display("Its procedures use nothing of the closure, so they move out of it.")]
    ProceduresHoisted,
    #[display("The loop gets a copy that knows this argument.")]
    LoopSpecialized,
    #[display("What follows the loop moves into a copy of it.")]
    ContinuationMoved,
}

/// Why a pass left a node alone that it tried to change.
#[derive(Clone, Copy, Debug, Display, Eq, Hash, PartialEq, Serialize)]
#[serde(rename_all = "kebab-case")]
pub enum Obstacle {
    #[display("Copied code is nested too deeply here to copy more.")]
    InlineDepth,
    #[display(
        "It is large, loops, calls the host, or holds a string, so it is not copied to its uses."
    )]
    TooLarge,
    #[display("It uses a host function or a string, which are not copied.")]
    CapturesHostOrString,
    #[display("Something uses it as a value, so it stays a closure.")]
    UsedAsValue,
    #[display("Its calls would have to pass too many variables.")]
    TooManyCaptures,
    #[display("This call has no continuation of its own.")]
    NoContinuation,
    #[display("It is no simple loop with arguments and a result, so nothing moves into it.")]
    NotTailRecursive,
    #[display("Each of its calls would need a copy of the loop.")]
    SeveralCalls,
}
