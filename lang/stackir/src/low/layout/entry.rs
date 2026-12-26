//! Physical block data in pop order. A jump supplies the prefix. Only a continuation
//! has saved environment words below it, after the opening has consumed the code.

use super::{CallLayout, LayoutError};
use crate::low::syntax::*;
use zydeco_syntax::{RuntimeWord, WordError, scalar::ScalarType};

/// Storage class at a call boundary, independent of machine width.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SlotKind {
    GcWord,
    RawScalar(ScalarType),
}

/// The physical role also identifies the original binding, even for a split result.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum EntrySlot {
    Result(VPatId),
    EncodedCtorTag(VPatId),
    Payload(VPatId),
    Environment(VPatId),
    Capture { environment: VPatId, index: usize, pattern: VPatId },
}

impl EntrySlot {
    pub fn kind(self) -> SlotKind {
        SlotKind::GcWord
    }

    /// Check a proposed source at a scanned block-data boundary.
    pub fn check_kind(self, actual: SlotKind) -> Result<(), LayoutError> {
        let expected = self.kind();
        if actual != expected {
            return Err(LayoutError::SlotKind { slot: self, expected, actual });
        }
        Ok(())
    }

    pub fn binding(self) -> Option<(EntryRole, VPatId)> {
        match self {
            | Self::EncodedCtorTag(_) => None,
            | Self::Result(p) | Self::Payload(p) => Some((EntryRole::Result, p)),
            | Self::Environment(p) | Self::Capture { pattern: p, .. } => {
                Some((EntryRole::Environment, p))
            }
        }
    }
}

/// Only the index of a selected constructor can supply a tag. Use the immediate
/// encoding here, independently of the header format of a heap constructor.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct ConstructorIndex(usize);

impl ConstructorIndex {
    pub fn index(self) -> usize {
        self.0
    }

    pub fn encode(self) -> Result<u64, WordError> {
        RuntimeWord::index(self.0)
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum JumpSlot {
    EncodedCtorTag(ConstructorIndex),
    Value(ValueId),
}

impl JumpSlot {
    pub fn kind(self) -> SlotKind {
        SlotKind::GcWord
    }
}

/// The one value evaluated by a jump, with its optional immediate tag.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct JumpAbi {
    tag: Option<ConstructorIndex>,
    value: ValueId,
}

impl JumpAbi {
    pub fn value(self) -> ValueId {
        self.value
    }

    pub fn slots(self) -> impl Iterator<Item = JumpSlot> {
        Prefix { tag: self.tag.map(JumpSlot::EncodedCtorTag), word: JumpSlot::Value(self.value) }
            .slots()
    }
}

/// Both sides of a transfer use this order. The word is mandatory even for a unit payload.
#[derive(Clone, Copy)]
struct Prefix<T> {
    tag: Option<T>,
    word: T,
}

impl<T> Prefix<T> {
    fn slots(self) -> impl Iterator<Item = T> {
        self.tag.into_iter().chain([self.word])
    }
}

/// Borrow the checked capture row of this block. `Some(&[])` omits a unit
/// environment while retaining its identity. A closure always consumes one word.
#[derive(Clone, Copy)]
pub struct EntryAbi<'a> {
    result: Option<Prefix<EntrySlot>>,
    environment: VPatId,
    fields: Option<&'a [(ValueId, VPatId)]>,
}

impl<'a> EntryAbi<'a> {
    pub fn kind(self) -> EntryKind {
        if self.result.is_some() { EntryKind::Continuation } else { EntryKind::Closure }
    }

    pub fn environment(self) -> VPatId {
        self.environment
    }

    pub fn is_split(self) -> bool {
        self.result.is_some_and(|prefix| prefix.tag.is_some())
    }

    pub fn slots(self) -> impl Iterator<Item = EntrySlot> + 'a {
        let environment = self.environment;
        let ordinary = self.fields.is_none().then_some(EntrySlot::Environment(environment));
        let captures =
            self.fields.into_iter().flatten().enumerate().map(move |(index, &(_, pattern))| {
                EntrySlot::Capture { environment, index, pattern }
            });
        self.result.into_iter().flat_map(Prefix::slots).chain(ordinary).chain(captures)
    }

    pub fn bindings(self) -> impl Iterator<Item = (EntryRole, VPatId)> + 'a {
        self.slots().filter_map(EntrySlot::binding)
    }
}

impl CallLayout<'_> {
    /// Use the original block entry from this layout’s frozen arena.
    pub fn entry_abi(&self, entry: EntryParameters) -> EntryAbi<'_> {
        let environment = entry.environment();
        let EntryParameters::Continuation { result, .. } = entry else {
            return EntryAbi { result: None, environment, fields: None };
        };
        let prefix = if self.returns.entries.contains(result) {
            Prefix {
                tag: Some(EntrySlot::EncodedCtorTag(result)),
                word: EntrySlot::Payload(result),
            }
        } else {
            Prefix { tag: None, word: EntrySlot::Result(result) }
        };
        let captures = &self.unboxing.captures;
        let fields = captures.consumers.get(&environment).map(|&i| &*captures.rows[i].fields);
        EntryAbi { result: Some(prefix), environment, fields }
    }

    /// Supply only the jump argument. A saved environment belongs to its receiver.
    pub fn jump_abi(&self, argument: EntryArgument) -> JumpAbi {
        if let EntryArgument::Continuation { result } = argument
            && self.returns.producers.contains(result)
            && let Value::Ctor(Ctor(ref tag, payload)) = self.arena.values[result]
        {
            JumpAbi { tag: Some(ConstructorIndex(tag.idx)), value: payload }
        } else {
            JumpAbi { tag: None, value: argument.word().1 }
        }
    }
}
