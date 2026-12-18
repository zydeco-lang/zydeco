//! Deep copies of SPS subtrees into fresh nodes of the same arena.
//!
//! The duplicating fragment compiles every arm of a branch against its own copy of the consumer stack,
//! and lexical ownership requires each copy to own its nodes. A copy keeps definition identities,
//! which stay lexically scoped because copies land in disjoint arms, and carries each node's source
//! site, protocol evidence, and builtin provenance.

use super::{syntax::*, traverse::EntityId};
use std::collections::HashMap;
use zydeco_foundation::fold::{Explicit, Folder, Step};

impl SpsArena {
    /// Copy a stack, including the continuations and closures it contains, into fresh nodes.
    pub(crate) fn copy_stack(&mut self, stack: StackId) -> StackId {
        let EntityId::Stack(copy) = Explicit::run(&mut SubtreeCopy { arena: self }, stack.into())
        else {
            unreachable!("a copied stack is a stack")
        };
        copy
    }

    /// Deep-copy a computation into fresh nodes, freshening every bound `DefId` inside it and
    /// applying `subst` to free definitions.
    pub(crate) fn freshen_compu(
        &mut self, compu: CompuId, subst: &HashMap<DefId, DefId>,
    ) -> CompuId {
        let EntityId::Computation(copy) =
            Explicit::run(&mut FreshenCopy::new(self, subst), compu.into())
        else {
            unreachable!("a freshened computation is a computation")
        };
        copy
    }

    /// Deep-copy a value into fresh nodes, freshening every bound `DefId` inside it and applying
    /// `subst` to free definitions.
    pub(crate) fn freshen_value(
        &mut self, value: ValueId, subst: &HashMap<DefId, DefId>,
    ) -> ValueId {
        let EntityId::Value(copy) = Explicit::run(&mut FreshenCopy::new(self, subst), value.into())
        else {
            unreachable!("a freshened value is a value")
        };
        copy
    }

    /// Deep-copy a stack into fresh nodes, freshening every bound `DefId` inside it and applying
    /// `subst` to free definitions.
    pub(crate) fn freshen_stack(
        &mut self, stack: StackId, subst: &HashMap<DefId, DefId>,
    ) -> StackId {
        let EntityId::Stack(copy) = Explicit::run(&mut FreshenCopy::new(self, subst), stack.into())
        else {
            unreachable!("a freshened stack is a stack")
        };
        copy
    }

    /// Deep-copy a pattern into fresh nodes, allocating fresh `DefId`s for every bound variable
    /// and recording `(old, new)` pairs in `renamings`.
    pub(crate) fn freshen_pattern(
        &mut self, pat: VPatId, renamings: &mut HashMap<DefId, DefId>,
    ) -> VPatId {
        let mut copier = FreshenCopy { arena: self, subst: Vec::new() };
        let EntityId::Pattern(copy) = Explicit::run(&mut copier, pat.into()) else {
            unreachable!("a freshened pattern is a pattern")
        };
        for (old, new) in copier.subst {
            renamings.insert(old, new);
        }
        copy
    }
}

struct SubtreeCopy<'a> {
    arena: &'a mut SpsArena,
}

/// One owned layer of a node under copy, with the position of its next child.
struct CopyFrame {
    source: EntityId,
    layer: Layer,
    position: usize,
}

enum Layer {
    Pattern(ValuePattern),
    Value(Value),
    Stack(Stack),
    Computation(Computation),
}

/// A child slot of an owned layer, read before its subtree is copied and overwritten after.
enum Slot<'a> {
    Pattern(&'a mut VPatId),
    Value(&'a mut ValueId),
    Stack(&'a mut StackId),
    Computation(&'a mut CompuId),
}

impl Slot<'_> {
    fn source(&self) -> EntityId {
        match self {
            | Self::Pattern(id) => (**id).into(),
            | Self::Value(id) => (**id).into(),
            | Self::Stack(id) => (**id).into(),
            | Self::Computation(id) => (**id).into(),
        }
    }

    fn fill(self, copy: EntityId) {
        match (self, copy) {
            | (Self::Pattern(slot), EntityId::Pattern(id)) => *slot = id,
            | (Self::Value(slot), EntityId::Value(id)) => *slot = id,
            | (Self::Stack(slot), EntityId::Stack(id)) => *slot = id,
            | (Self::Computation(slot), EntityId::Computation(id)) => *slot = id,
            | _ => unreachable!("a copied child keeps its sort"),
        }
    }
}

impl Layer {
    /// The child at `position`, in the order the shared traversal enumerates children.
    fn slot(&mut self, position: usize) -> Option<Slot<'_>> {
        use Slot as S;
        match self {
            | Self::Pattern(pattern) => match pattern {
                | ValuePattern::Hole(_) | ValuePattern::Var(_) | ValuePattern::Triv(_) => None,
                | ValuePattern::Ctor(Ctor(_, body)) => (position == 0).then_some(S::Pattern(body)),
                | ValuePattern::Alias(Alias(ConsN(head, tail))) => {
                    if position == head.len() {
                        Some(S::Pattern(tail))
                    } else {
                        head.get_mut(position).map(S::Pattern)
                    }
                }
                | ValuePattern::VCons(VCons { items, .. }) => {
                    items.get_mut(position).map(S::Pattern)
                }
            },
            | Self::Value(value) => match value {
                | Value::Hole(_) | Value::Var(_) | Value::Triv(_) | Value::Literal(_) => None,
                | Value::Ext(ValueExt::Closure(Closure { body, .. })) => {
                    (position == 0).then_some(S::Computation(body))
                }
                | Value::Ctor(Ctor(_, body)) => (position == 0).then_some(S::Value(body)),
                | Value::VCons(VCons { items, .. }) => items.get_mut(position).map(S::Value),
                | Value::Primitive(Primitive { operands, .. }) => {
                    operands.get_mut(position).map(S::Value)
                }
                | Value::AddrOffset(AddrOffset { base, displacement }) => match position {
                    | 0 => Some(S::Value(base)),
                    | 1 => Some(S::Value(displacement)),
                    | _ => None,
                },
            },
            | Self::Stack(stack) => match stack {
                | Stack::Var(_) => None,
                | Stack::Ext(StackExt::Kont(Kont { binder, body })) => match position {
                    | 0 => Some(S::Pattern(binder)),
                    | 1 => Some(S::Computation(body)),
                    | _ => None,
                },
                | Stack::Arg(Cons(value, rest)) => match position {
                    | 0 => Some(S::Value(value)),
                    | 1 => Some(S::Stack(rest)),
                    | _ => None,
                },
                | Stack::Tag(Cons(_, rest)) => (position == 0).then_some(S::Stack(rest)),
            },
            | Self::Computation(computation) => Self::computation_slot(computation, position),
        }
    }

    fn computation_slot(computation: &mut Computation, position: usize) -> Option<Slot<'_>> {
        use Slot as S;
        match computation {
            | Computation::Memory(MemoryStep::Load { address, result, next, .. }) => match position
            {
                | 0 => Some(S::Value(address)),
                | 1 => Some(S::Pattern(result)),
                | 2 => Some(S::Computation(next)),
                | _ => None,
            },
            | Computation::Memory(MemoryStep::Store { address, value, next, .. }) => match position
            {
                | 0 => Some(S::Value(address)),
                | 1 => Some(S::Value(value)),
                | 2 => Some(S::Computation(next)),
                | _ => None,
            },
            | Computation::Hole(SHole(stack))
            | Computation::ExternCall(ExternCall { stack, .. }) => {
                (position == 0).then_some(S::Stack(stack))
            }
            | Computation::Ext(CompuExt::Force(SForce { thunk, stack })) => match position {
                | 0 => Some(S::Value(thunk)),
                | 1 => Some(S::Stack(stack)),
                | _ => None,
            },
            | Computation::Ext(CompuExt::Ret(SReturn { stack, value })) => match position {
                | 0 => Some(S::Stack(stack)),
                | 1 => Some(S::Value(value)),
                | _ => None,
            },
            | Computation::Ext(CompuExt::Fix(SFix { stack, body, .. })) => match position {
                | 0 => Some(S::Stack(stack)),
                | 1 => Some(S::Computation(body)),
                | _ => None,
            },
            | Computation::ProductMatch(SProductMatch { scrut, binder, body }) => match position {
                | 0 => Some(S::Value(scrut)),
                | 1 => Some(S::Pattern(binder)),
                | 2 => Some(S::Computation(body)),
                | _ => None,
            },
            | Computation::Compare(CompareBranch { operands, when_true, when_false, .. }) => {
                match position {
                    | 0 | 1 => Some(S::Value(&mut operands[position])),
                    | 2 => Some(S::Computation(when_true)),
                    | 3 => Some(S::Computation(when_false)),
                    | _ => None,
                }
            }
            | Computation::CoprodMatch(SCoprodMatch { scrut, arms }) => match position {
                | 0 => Some(S::Value(scrut)),
                | position => arms.get_mut((position - 1) / 2).map(|Matcher { binder, tail }| {
                    if position % 2 == 1 { S::Pattern(binder) } else { S::Computation(tail) }
                }),
            },
            | Computation::LetValue(Let { binder, bindee, tail }) => match position {
                | 0 => Some(S::Value(bindee)),
                | 1 => Some(S::Pattern(binder)),
                | 2 => Some(S::Computation(tail)),
                | _ => None,
            },
            | Computation::LetArg(Let { binder: Cons(binder, _), bindee, tail }) => {
                match position {
                    | 0 => Some(S::Stack(bindee)),
                    | 1 => Some(S::Pattern(binder)),
                    | 2 => Some(S::Computation(tail)),
                    | _ => None,
                }
            }
            | Computation::LetStack(Let { bindee, tail, .. }) => match position {
                | 0 => Some(S::Stack(bindee)),
                | 1 => Some(S::Computation(tail)),
                | _ => None,
            },
            | Computation::Ext(CompuExt::LetProc(LetProc { body, tail, .. })) => match position {
                | 0 => Some(S::Computation(body)),
                | 1 => Some(S::Computation(tail)),
                | _ => None,
            },
            | Computation::Ext(CompuExt::CallProc(CallProc { stack, .. })) => {
                (position == 0).then_some(S::Stack(stack))
            }
            | Computation::CoCase(SCoMatch { scrut, arms }) => match position {
                | 0 => Some(S::Stack(scrut)),
                | position => arms.get_mut(position - 1).map(|arm| S::Computation(&mut arm.tail)),
            },
        }
    }
}

impl Folder for SubtreeCopy<'_> {
    type Input = EntityId;
    type Output = EntityId;
    type Frame = CopyFrame;

    fn enter(&mut self, source: EntityId) -> Step<Self> {
        let inner = &self.arena.inner;
        let layer = match source {
            | EntityId::Pattern(id) => Layer::Pattern(inner.vpats[&id].clone()),
            | EntityId::Value(id) => Layer::Value(inner.values[&id].clone()),
            | EntityId::Stack(id) => Layer::Stack(inner.stacks[&id].clone()),
            | EntityId::Computation(id) => Layer::Computation(inner.compus[&id].clone()),
        };
        self.advance(CopyFrame { source, layer, position: 0 })
    }

    fn resume(&mut self, mut frame: CopyFrame, child: EntityId) -> Step<Self> {
        frame.layer.slot(frame.position).expect("a suspended layer has a child slot").fill(child);
        frame.position += 1;
        self.advance(frame)
    }
}

impl SubtreeCopy<'_> {
    fn advance(&mut self, mut frame: CopyFrame) -> Step<Self> {
        if let Some(slot) = frame.layer.slot(frame.position) {
            let input = slot.source();
            return Step::Call { input, frame };
        }
        Step::Return(self.build(frame.source, frame.layer))
    }

    /// Allocate the copied layer at its source site, then carry the source node's evidence.
    fn build(&mut self, source: EntityId, layer: Layer) -> EntityId {
        let arena = &mut *self.arena;
        match (source, layer) {
            | (EntityId::Pattern(source), Layer::Pattern(pattern)) => {
                let site = arena.admin.pattern_site(source);
                let copy = pattern.build(arena, site);
                if let Some(protocol) = arena.inner.pattern_protocols.get(source).cloned() {
                    arena.inner.pattern_protocols.insert_new(copy, protocol);
                }
                copy.into()
            }
            | (EntityId::Value(source), Layer::Value(value)) => {
                let site = arena.admin.term_site(source);
                let copy = value.build(arena, site);
                if let Some(protocol) = arena.inner.value_protocols.get(source).cloned() {
                    arena.inner.value_protocols.insert_new(copy, protocol);
                }
                if let Some(&role) = arena.inner.builtin_functions.get(source) {
                    arena.inner.builtin_functions.insert_new(copy, role);
                }
                copy.into()
            }
            | (EntityId::Stack(source), Layer::Stack(stack)) => {
                let site = arena.admin.term_site(source);
                stack.build(arena, site).into()
            }
            | (EntityId::Computation(source), Layer::Computation(computation)) => {
                let site = arena.admin.term_site(source);
                let copy = computation.build(arena, site);
                if let Some(protocol) = arena.inner.compu_protocols.get(source).cloned() {
                    arena.inner.compu_protocols.insert_new(copy, protocol);
                }
                copy.into()
            }
            | _ => unreachable!("a layer keeps the sort of its source"),
        }
    }
}

struct FreshenCopy<'a> {
    arena: &'a mut SpsArena,
    subst: Vec<(DefId, DefId)>,
}

struct FreshenFrame {
    source: EntityId,
    layer: Layer,
    position: usize,
    saved_depth: usize,
    pending_def: Option<(DefId, DefId)>,
}

impl<'a> FreshenCopy<'a> {
    fn new(arena: &'a mut SpsArena, initial: &HashMap<DefId, DefId>) -> Self {
        Self { arena, subst: initial.iter().map(|(&k, &v)| (k, v)).collect() }
    }

    fn lookup(&self, def: DefId) -> DefId {
        self.subst.iter().rev().find_map(|&(old, new)| (old == def).then_some(new)).unwrap_or(def)
    }

    fn alloc_like(&mut self, def: DefId) -> DefId {
        let name = self.arena.admin.def_name(&def);
        self.arena.admin.alloc_def(name)
    }

    fn advance(&mut self, mut frame: FreshenFrame) -> Step<Self> {
        if let Some(slot) = frame.layer.slot(frame.position) {
            let input = slot.source();
            return Step::Call { input, frame };
        }
        if !matches!(frame.layer, Layer::Pattern(_)) {
            self.subst.truncate(frame.saved_depth);
        }
        Step::Return(SubtreeCopy { arena: self.arena }.build(frame.source, frame.layer))
    }
}

impl Folder for FreshenCopy<'_> {
    type Input = EntityId;
    type Output = EntityId;
    type Frame = FreshenFrame;

    fn enter(&mut self, source: EntityId) -> Step<Self> {
        let saved_depth = self.subst.len();
        let mut pending_def = None;
        let layer = match source {
            | EntityId::Pattern(id) => match self.arena.inner.vpats[&id].clone() {
                | ValuePattern::Var(def) => {
                    let fresh = self.alloc_like(def);
                    self.subst.push((def, fresh));
                    Layer::Pattern(ValuePattern::Var(fresh))
                }
                | other => Layer::Pattern(other),
            },
            | EntityId::Value(id) => match self.arena.inner.values[&id].clone() {
                | Value::Var(def) => Layer::Value(Value::Var(self.lookup(def))),
                | other => Layer::Value(other),
            },
            | EntityId::Stack(id) => Layer::Stack(self.arena.inner.stacks[&id].clone()),
            | EntityId::Computation(id) => match self.arena.inner.compus[&id].clone() {
                | Computation::Ext(CompuExt::CallProc(CallProc { procedure, stack })) => {
                    Layer::Computation(CallProc { procedure: self.lookup(procedure), stack }.into())
                }
                | Computation::Ext(CompuExt::LetProc(mut let_proc)) => {
                    let old = let_proc.procedure;
                    let fresh = self.alloc_like(old);
                    let_proc.procedure = fresh;
                    if let_proc.recursive {
                        self.subst.push((old, fresh));
                    } else {
                        pending_def = Some((old, fresh));
                    }
                    Layer::Computation(let_proc.into())
                }
                | Computation::Ext(CompuExt::Fix(mut fix)) => {
                    let old = fix.param;
                    let fresh = self.alloc_like(old);
                    fix.param = fresh;
                    pending_def = Some((old, fresh));
                    Layer::Computation(fix.into())
                }
                | other => Layer::Computation(other),
            },
        };
        self.advance(FreshenFrame { source, layer, position: 0, saved_depth, pending_def })
    }

    fn resume(&mut self, mut frame: FreshenFrame, child: EntityId) -> Step<Self> {
        let finished_pos = frame.position;
        frame.layer.slot(finished_pos).expect("a suspended layer has a child slot").fill(child);
        match &frame.layer {
            | Layer::Computation(Computation::Ext(CompuExt::LetProc(LetProc {
                recursive: false,
                ..
            })))
            | Layer::Computation(Computation::Ext(CompuExt::Fix(_)))
                if finished_pos == 0 =>
            {
                if let Some((old, fresh)) = frame.pending_def.take() {
                    self.subst.push((old, fresh));
                }
            }
            | Layer::Computation(Computation::CoprodMatch(_))
                if finished_pos > 0 && finished_pos.is_multiple_of(2) =>
            {
                self.subst.truncate(frame.saved_depth);
            }
            | _ => {}
        }
        frame.position += 1;
        self.advance(frame)
    }
}

#[cfg(test)]
mod tests;
