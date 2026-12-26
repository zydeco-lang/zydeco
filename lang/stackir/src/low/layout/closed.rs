//! A leading `LetArg` always accounts for one logical argument. Its representation
//! determines how many direct parameters that argument occupies.

use super::{CallLayout, SlotKind};
use crate::low::syntax::{CompuId, StackId, VPatId, ValueId};
use zydeco_syntax::scalar::ScalarType;

/// Representation of one logical closed-label argument. Only native direct
/// parameters may carry raw scalars or the separate fields of a product.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ValueRep {
    Word,
    RawScalar(ScalarType),
    /// One word per outer field. The native verifier requires a positive arity.
    FlattenedTuple {
        arity: usize,
    },
}

impl ValueRep {
    pub fn slots(self) -> impl ExactSizeIterator<Item = SlotKind> {
        let (kind, width) = match self {
            | Self::Word => (SlotKind::GcWord, 1),
            | Self::RawScalar(ty) => (SlotKind::RawScalar(ty), 1),
            | Self::FlattenedTuple { arity } => (SlotKind::GcWord, arity),
        };
        std::iter::repeat_n(kind, width)
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct ClosedParameter {
    pub pattern: VPatId,
    pub rep: ValueRep,
}

/// Transport for a resolved closed label. The target owns selection and validation.
/// The stack-only path preserves the body and stack even for a known tuple argument.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ClosedLabelTransport<'a> {
    StackOnly,
    NativePrefix { params: &'a [ClosedParameter], inner_body: CompuId },
}

impl<'a> ClosedLabelTransport<'a> {
    pub fn parameters(self) -> &'a [ClosedParameter] {
        match self {
            | Self::StackOnly => &[],
            | Self::NativePrefix { params, .. } => params,
        }
    }

    pub fn body(self, original: CompuId) -> CompuId {
        match self {
            | Self::StackOnly => original,
            | Self::NativePrefix { inner_body, .. } => inner_body,
        }
    }

    pub fn slots(self) -> impl Iterator<Item = SlotKind> + 'a {
        self.parameters().iter().flat_map(|p| p.rep.slots())
    }

    /// Pair the available syntactic arguments with their groups and return the untouched
    /// suffix. The verifier checks for short prefixes on every edge before publication.
    pub fn arguments(
        self, layout: &CallLayout<'_>, stack: StackId,
    ) -> (impl ExactSizeIterator<Item = (ValueRep, ValueId)> + 'a, StackId) {
        let params = self.parameters();
        let (values, rest) = layout.peel_args(stack, params.len());
        (params.iter().map(|p| p.rep).zip(values), rest)
    }
}
