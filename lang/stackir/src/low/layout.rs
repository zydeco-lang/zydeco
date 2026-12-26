//! Word transport shared by the native and Wasm emitters. Logical SPSLow entries retain the
//! original environment word. Only a matched package and entry may change its physical width.

use super::{
    LocalUnboxing, RepresentationPolicy, SpsLowProgram,
    representation::{UnboxingOpportunity, UnboxingReason},
    syntax::*,
};
use rustc_hash::FxHashMap;

mod closed;
mod entry;
mod returns;
#[cfg(test)]
mod tests;

pub use closed::{ClosedLabelTransport, ClosedParameter, ValueRep};
pub use entry::{ConstructorIndex, EntryAbi, EntrySlot, JumpAbi, JumpSlot, SlotKind};
use returns::ConstructorReturns;

/// A single word of the explicit stack prefix, in consumption order.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum StackWord {
    Value(ValueId),
    Tag(DtorIdx),
}

#[derive(Clone, Debug, Eq, PartialEq, thiserror::Error)]
pub enum LayoutError {
    #[error("entry slot {slot:?} expected {expected:?}, found {actual:?}")]
    SlotKind { slot: EntrySlot, expected: SlotKind, actual: SlotKind },
    #[error(
        "inconsistent continuation layout for package {package:?} and environment pattern {pattern:?}"
    )]
    Capture { package: StackId, pattern: VPatId },
    #[error("unexpected capture producer {value:?} for row {row}")]
    CaptureProducer { value: ValueId, row: usize },
    #[error("unexpected capture consumer {pattern:?} for row {row}")]
    CaptureConsumer { pattern: VPatId, row: usize },
    #[error("inconsistent constructor return producer {0:?}")]
    ConstructorProducer(ValueId),
    #[error("inconsistent constructor return entry {0:?}")]
    ConstructorEntry(VPatId),
    #[error("inconsistent constructor return match {0:?}")]
    ConstructorMatch(ValueId),
    #[error("constructor return {producer:?} expected target {expected:?}, found {actual:?}")]
    ConstructorDirectTarget { producer: ValueId, expected: Option<DefId>, actual: Option<DefId> },
}

/// Both endpoints refer to this same ordered sequence. An empty row omits the unit word,
/// whereas an absent row transports the ordinary environment unchanged.
#[derive(Debug, Eq, PartialEq)]
struct CaptureLayout {
    package: StackId,
    code: ValueId,
    value: ValueId,
    pattern: VPatId,
    fields: Box<[(ValueId, VPatId)]>,
}

/// Borrow the original fields so a rejected opportunity needs no allocation.
struct Candidate<'a> {
    code: ValueId,
    label: DefId,
    value: ValueId,
    pattern: VPatId,
    values: &'a [ValueId],
    patterns: &'a [VPatId],
}

impl<'a> Candidate<'a> {
    fn at(arena: &'a SpsLowInnerArena, package: StackId) -> Option<Self> {
        let Stack::Ext(StackExt::ContinuationPackage(ContinuationPackage { code, residual })) =
            arena.stacks[package]
        else {
            return None;
        };
        let Value::Ext(ValueExt::Block(Block {
            label,
            entry: EntryParameters::Continuation { environment: pattern, .. },
            ..
        })) = arena.values[code]
        else {
            return None;
        };
        let Stack::Arg(Cons(value, _)) = arena.stacks[residual] else { return None };
        let (values, patterns): (&[_], &[_]) = match (&arena.values[value], &arena.vpats[pattern]) {
            | (Value::Triv(_), ValuePattern::Triv(_)) => (&[], &[]),
            | (Value::VCons(v), ValuePattern::VCons(p))
                if v.arity() == p.arity() && v.arity() >= 2 =>
            {
                (&v.items, &p.items)
            }
            | _ => return None,
        };
        Some(Self { code, label, value, pattern, values, patterns })
    }

    fn fields(&self) -> impl Iterator<Item = (ValueId, VPatId)> + '_ {
        self.values.iter().copied().zip(self.patterns.iter().copied())
    }
}

/// Use sparse indexes because a program with many values may have very few continuations.
#[derive(Debug, Default, Eq, PartialEq)]
pub(super) struct CaptureLayouts {
    rows: Vec<CaptureLayout>,
    producers: FxHashMap<ValueId, usize>,
    consumers: FxHashMap<VPatId, usize>,
}

impl CaptureLayouts {
    pub(super) fn select(
        &mut self, arena: &SpsLowInnerArena, package: StackId, self_references: &IdBitSet<DefId>,
        policy: &(impl RepresentationPolicy + ?Sized),
    ) {
        let Some(site) = Candidate::at(arena, package) else { return };
        // A self jump can supply an independent environment to the same block.
        if self_references.contains(site.label)
            || !policy.unbox(UnboxingOpportunity {
                reason: UnboxingReason::DirectProduct,
                fields: site.values.len(),
            })
        {
            return;
        }
        let index = self.rows.len();
        self.producers.insert(site.value, index);
        self.consumers.insert(site.pattern, index);
        self.rows.push(CaptureLayout {
            package,
            code: site.code,
            value: site.value,
            pattern: site.pattern,
            fields: site.fields().collect(),
        });
    }

    pub(super) fn expands(&self, value: ValueId) -> bool {
        self.producers.contains_key(&value)
    }

    /// Check both directions before either emitter observes a row. Duplicate keys leave the
    /// original row without its inverse. Recheck the literal block against the use facts
    /// because a self-jump can supply a different environment even when both indexes agree.
    fn check(
        &self, arena: &SpsLowInnerArena, self_references: &IdBitSet<DefId>,
    ) -> Result<(), LayoutError> {
        for (index, row) in self.rows.iter().enumerate() {
            if self.producers.get(&row.value) != Some(&index)
                || self.consumers.get(&row.pattern) != Some(&index)
                || !Candidate::at(arena, row.package).is_some_and(|site| {
                    !self_references.contains(site.label)
                        && site.code == row.code
                        && site.value == row.value
                        && site.pattern == row.pattern
                        && site.fields().eq(row.fields.iter().copied())
                })
            {
                return Err(LayoutError::Capture { package: row.package, pattern: row.pattern });
            }
        }
        // Every row has its exact keys. Only a larger index can redirect an unrelated word.
        if self.producers.len() > self.rows.len() {
            for (&value, &row) in &self.producers {
                if self.rows.get(row).map(|r| r.value) != Some(value) {
                    return Err(LayoutError::CaptureProducer { value, row });
                }
            }
        }
        if self.consumers.len() > self.rows.len() {
            for (&pattern, &row) in &self.consumers {
                if self.rows.get(row).map(|r| r.pattern) != Some(pattern) {
                    return Err(LayoutError::CaptureConsumer { pattern, row });
                }
            }
        }
        Ok(())
    }
}

/// A representation choice bound to the frozen program that justified it.
pub struct CallLayout<'p> {
    arena: &'p SpsLowInnerArena,
    unboxing: LocalUnboxing,
    returns: ConstructorReturns,
}

impl<'p> CallLayout<'p> {
    pub fn new(
        program: &'p SpsLowProgram, policy: &(impl RepresentationPolicy + ?Sized),
    ) -> Result<Self, LayoutError> {
        let arena = &program.arena().inner;
        let (unboxing, self_references) = LocalUnboxing::select(program, policy);
        unboxing.captures.check(arena, &self_references)?;
        let returns = ConstructorReturns::select(program, policy).verify()?;
        Ok(Self { arena, unboxing, returns })
    }

    /// The one literal receiver proven for this constructor occurrence. Opening the
    /// continuation still consumes its code word and restores the residual stack.
    pub fn direct_return(&self, argument: EntryArgument) -> Option<DefId> {
        let EntryArgument::Continuation { result } = argument else { return None };
        self.returns.direct.get(&result).copied()
    }

    pub fn constructor_match(&self, scrut: ValueId) -> bool {
        self.returns.matches.contains(scrut)
    }

    pub fn unboxing(&self) -> &LocalUnboxing {
        &self.unboxing
    }

    pub fn into_unboxing(self) -> LocalUnboxing {
        self.unboxing
    }

    /// Visit only the explicit prefix. The ambient suffix is opaque, including when the
    /// caller has already taken the continuation code and starts at the residual itself.
    pub fn stack(&self, mut id: StackId) -> impl Iterator<Item = StackWord> + '_ {
        let captures = &self.unboxing.captures;
        let mut fields = [].iter();
        std::iter::from_fn(move || {
            loop {
                if let Some(&(value, _)) = fields.next() {
                    return Some(StackWord::Value(value));
                }
                match &self.arena.stacks[id] {
                    | Stack::Var(_) => return None,
                    | Stack::Arg(Cons(value, rest)) => {
                        id = *rest;
                        if let Some(&index) = captures.producers.get(value) {
                            fields = captures.rows[index].fields.iter();
                        } else {
                            return Some(StackWord::Value(*value));
                        }
                    }
                    | Stack::Tag(Cons(tag, rest)) => {
                        id = *rest;
                        return Some(StackWord::Tag(tag.clone()));
                    }
                    | Stack::Ext(StackExt::ContinuationPackage(package)) => {
                        id = package.residual;
                        return Some(StackWord::Value(package.code));
                    }
                }
            }
        })
    }

    /// A peeled label argument must come from an ordinary syntactic `Arg`, never a field
    /// of a flattened environment. Return the untouched suffix for the caller to emit.
    pub fn peel_args(&self, mut id: StackId, limit: usize) -> (Vec<ValueId>, StackId) {
        let mut args = Vec::new();
        while args.len() < limit
            && let Stack::Arg(Cons(value, rest)) = self.arena.stacks[id]
            && !self.unboxing.captures.expands(value)
        {
            args.push(value);
            id = rest;
        }
        (args, id)
    }
}
