//! Stack placement in the three SPS fragments.
//!
//! Full compilation names each pushed frame. Contracting straight-line stack lets
//! gives branch-join SPS if each split keeps a guard, and duplicating SPS if none do.

use crate::{syntax::*, traverse::Edge};
use std::fmt;

/// The stack lets retained by lowering and preserved through closure conversion.
#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub enum SpsFragment {
    /// Name each frame as it is pushed. Consumers receive the ambient stack.
    Full,
    /// Name the whole waiting stack once at each branch.
    #[default]
    BranchJoin,
    /// Eliminate all stack lets by copying the waiting stack into each arm.
    Duplicating,
}

impl SpsFragment {
    pub const ALL: &'static [Self] = &[Self::Full, Self::BranchJoin, Self::Duplicating];

    pub fn name(self) -> &'static str {
        match self {
            | Self::Full => "full",
            | Self::BranchJoin => "br",
            | Self::Duplicating => "dup",
        }
    }

    pub fn description(self) -> &'static str {
        match self {
            | Self::Full => "name each pushed frame with a stack let",
            | Self::BranchJoin => "share the waiting stack across all arms of a split",
            | Self::Duplicating => "copy the waiting stack into each arm without stack lets",
        }
    }

    /// Check the same placement rules before and after closure conversion.
    pub(crate) fn check<P: Phase>(
        self, computation: &Computation<P>, edge: Edge<P>, nodes: &P::Nodes,
    ) -> Option<PlacementError> {
        match (self, computation) {
            | (Self::Full, Computation::LetStack(Let { bindee, .. })) => {
                match Stack::<P>::shape(nodes, *bindee) {
                    | FrameShape::Frame => None,
                    | FrameShape::Ambient => Some(PlacementError::IdentityStackLet),
                    | FrameShape::Compound => Some(PlacementError::CompoundStackLet),
                }
            }
            | (Self::Full, consumer) => {
                let stack = consumer.consumed_stack()?;
                (!matches!(nodes.stacks()[&stack], Stack::Var(_)))
                    .then_some(PlacementError::NonAmbientConsumer)
            }
            | (Self::BranchJoin, Computation::LetStack(Let { tail, .. })) => {
                (!nodes.compus()[tail].is_branch()).then_some(PlacementError::NonBranchStackLet)
            }
            | (Self::BranchJoin, branch) => (branch.is_branch()
                && !matches!(edge, Edge::StackLetTail(_)))
            .then_some(PlacementError::UnguardedBranch),
            | (Self::Duplicating, Computation::LetStack(_)) => {
                Some(PlacementError::UnexpectedStackLet)
            }
            | (Self::Duplicating, _) => None,
        }
    }
}

impl fmt::Display for SpsFragment {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.name())
    }
}

/// A violation of the selected fragment's stack placement rule.
#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
pub enum PlacementError {
    #[error("the branch is not immediately guarded by a stack let-binding")]
    UnguardedBranch,
    #[error("the stack let-binding does not immediately guard a branch")]
    NonBranchStackLet,
    #[error("the duplicating fragment admits no stack let-bindings")]
    UnexpectedStackLet,
    #[error("a full SPS stack let cannot bind the ambient stack")]
    IdentityStackLet,
    #[error("a full SPS stack let must bind exactly one frame")]
    CompoundStackLet,
    #[error("a full SPS consumer must receive the ambient stack")]
    NonAmbientConsumer,
}

/// How much of a stack the placement rules observe.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum FrameShape {
    /// The ambient stack `•` itself.
    Ambient,
    /// One frame: a continuation, or an argument or tag pushed onto `•`.
    Frame,
    /// Several frames.
    Compound,
}

/// How a phase's own computation forms consume their stack.
pub trait StackConsumer<P: Phase> {
    /// The stack this computation consumes, when it is a consumer.
    fn consumed_stack(&self) -> Option<P::StackId>;
}

/// The frame shapes of a phase's own stack forms.
pub trait StackShape<P: Phase> {
    fn shape(&self, nodes: &P::Nodes) -> FrameShape;
}

impl<P: Phase> Stack<P> {
    /// How much of the stack `id` the placement rules observe.
    pub(crate) fn shape(nodes: &P::Nodes, id: P::StackId) -> FrameShape {
        let ambient = |id: &P::StackId| matches!(nodes.stacks()[id], Stack::Var(_));
        match &nodes.stacks()[&id] {
            | Stack::Var(_) => FrameShape::Ambient,
            | Stack::Arg(Cons(_, rest)) | Stack::Tag(Cons(_, rest)) if ambient(rest) => {
                FrameShape::Frame
            }
            | Stack::Arg(_) | Stack::Tag(_) => FrameShape::Compound,
            | Stack::Ext(form) => form.shape(nodes),
        }
    }
}

impl<P: Phase> StackConsumer<P> for Computation<P> {
    fn consumed_stack(&self) -> Option<P::StackId> {
        match self {
            | Self::Hole(SHole(stack))
            | Self::ExternCall(ExternCall { stack, .. })
            | Self::LetArg(Let { bindee: stack, .. })
            | Self::CoCase(SCoMatch { scrut: stack, .. }) => Some(*stack),
            | Self::Ext(form) => form.consumed_stack(),
            | _ => None,
        }
    }
}
