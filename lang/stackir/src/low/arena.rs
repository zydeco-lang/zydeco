//! Owning arenas and constructors for first-order SPS.

use super::syntax::*;
use derive_more::{AsMut, AsRef};
use zydeco_derive::{AsMutSelf, AsRefSelf};

/// Generated definition names and typed-source provenance for first-order SPS.
pub type SpsLowAdminArena = crate::arena::AdminArena<SpsLow>;

#[derive(Debug, Default, AsRef, AsMut, AsRefSelf, AsMutSelf)]
pub struct SpsLowInnerArena {
    pub protocols: std::sync::Arc<crate::protocol::ProtocolGraph>,
    pub value_protocols: SecondaryMap<ValueId, crate::protocol::ValueProtocol>,
    pub pattern_protocols: SecondaryMap<VPatId, crate::protocol::ValueProtocol>,
    pub entry_protocols: SecondaryMap<ValueId, super::entry::EntryProtocol>,
    pub case_protocols: SecondaryMap<CompuId, crate::protocol::StackProtocol>,
    /// The stack that each label's body expects, which every jump to the label supplies.
    pub label_protocols: SecondaryMap<DefId, crate::protocol::StackProtocol>,
    pub vpats: DenseArena<VPatId, ValuePattern>,
    pub values: DenseArena<ValueId, Value>,
    pub stacks: DenseArena<StackId, Stack>,
    pub compus: DenseArena<CompuId, Computation>,
}

impl SpsLowInnerArena {
    /// A unit environment and a literal closure entry need no per-invocation state.
    /// The normal boxed pair can live outside the managed heap. A variable in either
    /// position may depend on the current activation, even if it names a known label.
    pub fn static_closure_label(&self, id: ValueId) -> Option<DefId> {
        let Value::Ext(ValueExt::ClosurePackage(ClosurePackage { environment, code })) =
            self.values[id]
        else {
            return None;
        };
        if !matches!(self.values[environment], Value::Triv(_)) {
            return None;
        }
        match self.values[code] {
            | Value::Ext(ValueExt::Block(Block {
                label,
                entry: EntryParameters::Closure { .. },
                ..
            })) => Some(label),
            | _ => None,
        }
    }

    /// Return the constructor tag index when `id` constructs a nullary value `Ctor(tag, Triv)`.
    pub fn nullary_ctor_tag(&self, id: ValueId) -> Option<usize> {
        match &self.values[id] {
            | Value::Ctor(Ctor(tag, body)) if matches!(self.values[*body], Value::Triv(_)) => {
                Some(tag.idx)
            }
            | _ => None,
        }
    }
}

impl Nodes for SpsLowInnerArena {
    type Phase = SpsLow;
    fn vpats(&self) -> &DenseArena<VPatId, ValuePattern> {
        &self.vpats
    }
    fn values(&self) -> &DenseArena<ValueId, Value> {
        &self.values
    }
    fn stacks(&self) -> &DenseArena<StackId, Stack> {
        &self.stacks
    }
    fn compus(&self) -> &DenseArena<CompuId, Computation> {
        &self.compus
    }
    fn vpats_mut(&mut self) -> &mut DenseArena<VPatId, ValuePattern> {
        &mut self.vpats
    }
    fn values_mut(&mut self) -> &mut DenseArena<ValueId, Value> {
        &mut self.values
    }
    fn stacks_mut(&mut self) -> &mut DenseArena<StackId, Stack> {
        &mut self.stacks
    }
    fn compus_mut(&mut self) -> &mut DenseArena<CompuId, Computation> {
        &mut self.compus
    }
}

#[derive(Debug, Default, AsRef, AsMut, AsRefSelf, AsMutSelf)]
pub struct SpsLowArena {
    #[as_ref]
    #[as_mut]
    pub admin: SpsLowAdminArena,
    #[as_ref]
    #[as_mut]
    pub inner: SpsLowInnerArena,
}

crate::arena::phase_constructors!(SpsLow, SpsLowArena);

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_literal_unit_closures_have_static_storage() {
        let mut arena = SpsLowArena::default();
        let label = arena.admin.fresh_def();
        let pattern = Triv.build(&mut arena, None);
        let entry = EntryParameters::Closure { environment: pattern };
        let stack = StackVar.build(&mut arena, None);
        let body = SHole(stack).build(&mut arena, None);
        let code = Block { label, entry, body }.build(&mut arena, None);
        let unit = Triv.build(&mut arena, None);
        let fixed = ClosurePackage { environment: unit, code }.build(&mut arena, None);
        assert_eq!(arena.inner.static_closure_label(fixed), Some(label));
        assert_eq!(arena.inner.static_closure_label(unit), None);

        let capture = arena.admin.fresh_def().build(&mut arena, None);
        let captured = ClosurePackage { environment: capture, code }.build(&mut arena, None);
        assert_eq!(arena.inner.static_closure_label(captured), None);
        let variable = label.build(&mut arena, None);
        let indirect = ClosurePackage { environment: unit, code: variable }.build(&mut arena, None);
        assert_eq!(arena.inner.static_closure_label(indirect), None);
    }
}
