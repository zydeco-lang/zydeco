//! Select a two-word return only for a closed set of producers and matching continuations.
//! The source protocol stays unary. No closure or label in the set may have an unknown caller.

use super::*;
use crate::low::traverse::{Edge, Node, Occurrence, Traversal, Visitor};
use zydeco_abi::{
    BuiltinComputationClassifier as C, BuiltinOperationAbi, BuiltinValueClassifier as V,
    HostCallMode,
};

#[derive(Default)]
pub(super) struct ConstructorReturns {
    pub(super) producers: IdBitSet<ValueId>,
    pub(super) direct: FxHashMap<ValueId, DefId>,
    pub(super) entries: IdBitSet<VPatId>,
    pub(super) matches: IdBitSet<ValueId>,
}

/// Facts about the reachable tree only. An ambiguous binder cannot prove single use.
#[derive(Default)]
struct Uses {
    bindings: FxHashMap<DefId, usize>,
    reads: FxHashMap<DefId, usize>,
    values: FxHashMap<VPatId, ValueId>,
    patterns: FxHashMap<DefId, VPatId>,
    calls: FxHashMap<DefId, Vec<StackId>>,
    candidates: Vec<CompuId>,
}

impl Visitor<SpsLow> for Uses {
    fn enter(&mut self, node: Node<'_>, _: Edge, _: Occurrence) {
        match node {
            | Node::Pattern(id, ValuePattern::Var(def)) => {
                *self.bindings.entry(*def).or_default() += 1;
                self.patterns.insert(*def, id);
            }
            | Node::Value(_, Value::Var(def)) => *self.reads.entry(*def).or_default() += 1,
            | Node::Value(_, Value::Ext(ValueExt::Block(block))) => {
                *self.bindings.entry(block.label).or_default() += 1;
            }
            | Node::Computation(id, compu) => match compu {
                | Computation::LetValue(binding) => {
                    self.values.insert(binding.binder, binding.bindee);
                }
                | Computation::Ext(CompuExt::JumpLabel(call)) => {
                    self.calls.entry(call.label).or_default().push(call.stack);
                }
                | Computation::Ext(CompuExt::LetLabel(label)) if !label.recursive => {
                    self.candidates.push(id)
                }
                | Computation::ExternCall(ExternCall {
                    function: ExternalFunction::Host(op),
                    ..
                }) if op.call_mode() == HostCallMode::Control => self.candidates.push(id),
                | _ => {}
            },
            | _ => {}
        }
    }
}

struct Analysis<'a> {
    arena: &'a SpsLowInnerArena,
    uses: Uses,
}

/// Accumulate decisions privately until every exit and every call site agrees.
#[derive(Default)]
struct Group {
    returns: Vec<ValueId>,
    entries: Vec<(VPatId, DefId)>,
    matches: Vec<ValueId>,
}

impl ConstructorReturns {
    pub(super) fn select(
        program: &SpsLowProgram, policy: &(impl RepresentationPolicy + ?Sized),
    ) -> Self {
        let arena = &program.arena().inner;
        let mut uses = Uses::default();
        Traversal { arena }.run(program.root().into(), &mut uses);
        let analysis = Analysis { arena, uses };
        let mut plan = Self::default();
        for &id in &analysis.uses.candidates {
            let Some(group) = analysis.group(id) else { continue };
            if !policy
                .unbox(UnboxingOpportunity { reason: UnboxingReason::ConstructorReturn, fields: 2 })
            {
                continue;
            }
            for result in group.returns {
                plan.producers.insert(result);
                // Distinct call sites still need their own continuations even when
                // their match arms have the same shape.
                if let [(_, label)] = group.entries.as_slice()
                    && analysis.unique(*label)
                {
                    plan.direct.insert(result, *label);
                }
            }
            for (result, _) in group.entries {
                plan.entries.insert(result);
            }
            for scrut in group.matches {
                plan.matches.insert(scrut);
            }
        }
        plan
    }
}

impl Analysis<'_> {
    fn group(&self, id: CompuId) -> Option<Group> {
        let mut group = Group::default();
        match &self.arena.compus[id] {
            | Computation::ExternCall(call) => {
                let package = self.callbacks(call, &mut group)?;
                self.consumer(package, &mut group)?;
            }
            | Computation::Ext(CompuExt::LetLabel(label)) => {
                let calls = self.uses.calls.get(&label.label)?;
                let arity = self.wrapper(label.body, &mut group)?;
                for &stack in calls {
                    let mut suffix = stack;
                    for _ in 0..arity {
                        let Stack::Arg(Cons(_, rest)) = self.arena.stacks[suffix] else {
                            return None;
                        };
                        suffix = rest;
                    }
                    self.consumer(suffix, &mut group)?;
                }
            }
            | _ => return None,
        }
        // Unit-only sums already use immediate tags.
        group.returns.iter().any(|&id| self.arena.nullary_ctor_tag(id).is_none()).then_some(group)
    }

    fn ambient(&self, stack: StackId) -> bool {
        matches!(self.arena.stacks[stack], Stack::Var(_))
    }

    /// Track the exact number of consumed arguments down each branch. Accept direct
    /// early returns alongside callbacks, but never follow a nested continuation.
    fn wrapper(&self, body: CompuId, group: &mut Group) -> Option<usize> {
        let mut work = vec![(body, 0)];
        let mut arity = None;
        let mut branch = false;
        while let Some((id, depth)) = work.pop() {
            match &self.arena.compus[id] {
                | Computation::LetArg(binding) if self.ambient(binding.bindee) => {
                    work.push((binding.tail, depth + 1))
                }
                | Computation::LetStack(binding) if self.ambient(binding.bindee) => {
                    work.push((binding.tail, depth))
                }
                | Computation::LetValue(binding) => work.push((binding.tail, depth)),
                | Computation::Compare(test) => {
                    work.push((test.when_true, depth));
                    work.push((test.when_false, depth));
                }
                | Computation::ExternCall(call) if self.ambient(self.callbacks(call, group)?) => {
                    branch = true;
                    if *arity.get_or_insert(depth) != depth {
                        return None;
                    }
                }
                | Computation::Ext(CompuExt::OpenContinuation(_)) => {
                    group.returns.push(self.returned(id)?);
                    if *arity.get_or_insert(depth) != depth {
                        return None;
                    }
                }
                | _ => return None,
            }
        }
        branch.then_some(arity?)
    }

    /// Derive callback positions and argument counts from `forall R. ... -> Thk (... -> R) -> R`.
    /// An OS effect, foreign call, or ordinary returning import has no such proof.
    fn callbacks(&self, call: &ExternCall, group: &mut Group) -> Option<StackId> {
        let ExternalFunction::Host(op) = call.function else { return None };
        let abi = match op {
            | HostOp::Intrinsic(op) => BuiltinOperationAbi::for_intrinsic(op),
            | HostOp::Builtin(op) => BuiltinOperationAbi::for_role(op),
        };
        let V::Thunk(body) = abi.into_classifier() else { return None };
        let C::ForallCType(body) = &*body else { return None };
        let mut cursor = &**body;
        let mut stack = call.stack;
        let before = group.returns.len();
        while let C::Arrow(param, tail) = cursor {
            let Stack::Arg(Cons(arg, rest)) = self.arena.stacks[stack] else { return None };
            if let V::Thunk(callback) = param {
                let mut result = &**callback;
                let mut arity = 0;
                while let C::Arrow(V::Atom(_), next) = result {
                    result = next;
                    arity += 1;
                }
                if !matches!(result, C::Bound(0)) {
                    return None;
                }
                group.returns.push(self.callback(arg, arity)?);
            }
            stack = rest;
            cursor = tail;
        }
        (matches!(cursor, C::Bound(0)) && group.returns.len() > before).then_some(stack)
    }

    fn callback(&self, arg: ValueId, arity: usize) -> Option<ValueId> {
        let package = match self.arena.values[arg] {
            | Value::Var(def) if self.unique(def) && self.reads(def) == 1 => {
                *self.uses.values.get(self.uses.patterns.get(&def)?)?
            }
            | _ => arg,
        };
        let Value::Ext(ValueExt::ClosurePackage(ClosurePackage { code, .. })) =
            self.arena.values[package]
        else {
            return None;
        };
        let Value::Ext(ValueExt::Block(Block {
            label,
            entry: EntryParameters::Closure { .. },
            mut body,
        })) = self.arena.values[code]
        else {
            return None;
        };
        if self.reads(label) != 0 {
            return None;
        }
        for _ in 0..arity {
            let Computation::LetArg(ref binding) = self.arena.compus[body] else { return None };
            if !self.ambient(binding.bindee) {
                return None;
            }
            body = binding.tail;
        }
        self.returned(body)
    }

    fn returned(&self, id: CompuId) -> Option<ValueId> {
        let arena = self.arena;
        let Computation::Ext(CompuExt::OpenContinuation(OpenContinuation { package, code, body })) =
            arena.compus[id]
        else {
            return None;
        };
        let Computation::Ext(CompuExt::Jump(Jump {
            target,
            argument: EntryArgument::Continuation { result },
            stack,
        })) = arena.compus[body]
        else {
            return None;
        };
        let ValuePattern::Var(def) = arena.vpats[code] else { return None };
        let Value::Ctor(Ctor(_, payload)) = arena.values[result] else { return None };
        (self.ambient(package)
            && self.ambient(stack)
            && self.unique(def)
            && self.reads(def) == 1
            && matches!(arena.values[target], Value::Var(t) if t == def)
            && matches!(arena.values[payload], Value::Triv(_) | Value::Var(_)))
        .then_some(result)
    }

    fn unique(&self, def: DefId) -> bool {
        self.uses.bindings.get(&def) == Some(&1)
    }

    fn reads(&self, def: DefId) -> usize {
        self.uses.reads.get(&def).copied().unwrap_or_default()
    }

    fn skip_stacks(&self, mut body: CompuId) -> CompuId {
        while let Computation::LetStack(ref binding) = self.arena.compus[body] {
            body = binding.tail;
        }
        body
    }

    /// Stack bindings before a case remain in place. Any capture of the original result,
    /// including in such a saved stack, fails the exact read count below.
    fn consumer(&self, stack: StackId, group: &mut Group) -> Option<()> {
        let arena = self.arena;
        let Stack::Ext(StackExt::ContinuationPackage(ContinuationPackage { code, .. })) =
            arena.stacks[stack]
        else {
            return None;
        };
        let Value::Ext(ValueExt::Block(Block {
            label,
            entry: EntryParameters::Continuation { result, .. },
            body,
        })) = arena.values[code]
        else {
            return None;
        };
        let ValuePattern::Var(def) = arena.vpats[result] else { return None };
        if !self.unique(def) || self.reads(label) != 0 {
            return None;
        }
        let Computation::CoprodMatch(SCoprodMatch { scrut, ref arms }) =
            arena.compus[self.skip_stacks(body)]
        else {
            return None;
        };
        let is_result = |id: ValueId| matches!(arena.values[id], Value::Var(v) if v == def);
        if !is_result(scrut) || arms.is_empty() {
            return None;
        }
        let before = group.matches.len();
        group.entries.push((result, label));
        group.matches.push(scrut);
        for arm in arms {
            if !matches!(arena.vpats[arm.binder], ValuePattern::Ctor(_)) {
                return None;
            }
            // An impossible arm can re-match the same value with no alternatives. Keep
            // its original failure at that program point without decoding a heap pointer.
            if let Computation::CoprodMatch(ref fail) = arena.compus[self.skip_stacks(arm.tail)]
                && fail.arms.is_empty()
                && is_result(fail.scrut)
            {
                group.matches.push(fail.scrut);
            }
        }
        (self.reads(def) == group.matches.len() - before).then_some(())
    }
}
