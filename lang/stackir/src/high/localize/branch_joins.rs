//! Branch-guarded continuation localization and Case-of-Join factoring.
//!
//! Turns a local continuation guarding a `Compare` or `CoprodMatch` (`let • = (kont p -> M) in B`)
//! into second-class `LetProc` join points so closure conversion lowers them to local labels rather
//! than heap-allocated continuation packages.
//!
//! Two rewrites apply in post-order (inner branches first) under `BranchJoin` and `Full`:
//! - **Case-of-Join**: when `M` immediately matches constructors on `p` and at least one arm of `B`
//!   returns a known constructor directly, each directly hit arm is factored into a `LetProc`
//!   (0-arg when the payload binder binds no variables), letting direct arms jump straight to their
//!   target without allocating the constructor or running the intermediate `CoprodMatch`.
//! - **Plain branch join**: when every ambient `•` use in `B` is a pure `Ret(•, v)` leaf, `M`
//!   becomes one local `LetProc` receiving `p` (or 0-arg when `p` binds nothing and every `v` is
//!   discardable), and each return becomes a direct `CallProc`.

use super::{
    super::{
        syntax::*,
        traverse::EntityId,
        variables::{Variables, Vars as _},
    },
    MAX_CROSS_CLOSURE_CAPTURES,
};
use crate::{protocol::StackProtocol, scheme::SpsScheme};
use rustc_hash::{FxHashMap, FxHashSet};
use zydeco_foundation::fold::{Explicit, Folder, Step};

const MAX_PREFIX_STEPS: usize = 16;

pub(super) fn localize_branch_joins(
    arena: &mut SpsArena, root: CompuId, scheme: SpsScheme,
) -> CompuId {
    if scheme == SpsScheme::Duplicating {
        return root;
    }
    let EntityId::Computation(new_root) = Explicit::run(
        &mut BranchJoinFolder { arena, scheme, nullary_ctors: FxHashMap::default() },
        root.into(),
    ) else {
        unreachable!("root remains a computation")
    };
    new_root
}

struct BranchJoinFolder<'a> {
    arena: &'a mut SpsArena,
    scheme: SpsScheme,
    nullary_ctors: FxHashMap<DefId, CtorIdx>,
}

enum BjNode {
    Value(ValueId, Value),
    Stack(StackId, Stack),
    Computation(CompuId, Computation),
}

struct BjFrame {
    node: BjNode,
    position: usize,
    saved_ctor: Option<(DefId, Option<CtorIdx>)>,
}

impl Folder for BranchJoinFolder<'_> {
    type Input = EntityId;
    type Output = EntityId;
    type Frame = BjFrame;

    fn enter(&mut self, input: EntityId) -> Step<Self> {
        let node = match input {
            | EntityId::Pattern(id) => return Step::Return(id.into()),
            | EntityId::Value(id) => BjNode::Value(id, self.arena.inner.values[&id].clone()),
            | EntityId::Stack(id) => BjNode::Stack(id, self.arena.inner.stacks[&id].clone()),
            | EntityId::Computation(id) => {
                BjNode::Computation(id, self.arena.inner.compus[&id].clone())
            }
        };
        self.advance(BjFrame { node, position: 0, saved_ctor: None })
    }

    fn resume(&mut self, mut frame: BjFrame, child: EntityId) -> Step<Self> {
        frame.node.set_child(frame.position, child);
        frame.position += 1;
        self.advance(frame)
    }
}

impl BranchJoinFolder<'_> {
    fn advance(&mut self, mut frame: BjFrame) -> Step<Self> {
        // Track `let x = +C(()) in tail` while visiting `tail` (child position 1) so nullary
        // constructors lifted by static elaboration (such as `std`'s `bool/true` and `bool/false`)
        // still match direct constructor leaves in Case-of-Join.
        if frame.position == 1
            && frame.saved_ctor.is_none()
            && let BjNode::Computation(_, Computation::LetValue(Let { binder, bindee, .. })) =
                &frame.node
            && let ValuePattern::Var(def) = self.arena.inner.vpats[binder]
            && let Value::Ctor(Ctor(ctor, payload)) = &self.arena.inner.values[bindee]
            && matches!(self.arena.inner.values[payload], Value::Triv(_))
        {
            let previous = self.nullary_ctors.insert(def, ctor.clone());
            frame.saved_ctor = Some((def, previous));
        }

        if let Some(child) = frame.node.child(frame.position) {
            return Step::Call { input: child, frame };
        }

        if let Some((def, previous)) = frame.saved_ctor.take() {
            match previous {
                | Some(ctor) => {
                    self.nullary_ctors.insert(def, ctor);
                }
                | None => {
                    self.nullary_ctors.remove(&def);
                }
            }
        }
        Step::Return(self.finish(frame.node))
    }

    fn finish(&mut self, node: BjNode) -> EntityId {
        match node {
            | BjNode::Value(id, value) => {
                self.arena.inner.values.replace_existing(id, value);
                id.into()
            }
            | BjNode::Stack(id, stack) => {
                self.arena.inner.stacks.replace_existing(id, stack);
                id.into()
            }
            | BjNode::Computation(id, compu) => self.finish_compu(id, compu).into(),
        }
    }

    fn finish_compu(&mut self, id: CompuId, compu: Computation) -> CompuId {
        if let Computation::LetStack(Let { binder: StackVar, bindee, tail }) = compu {
            if let Stack::Ext(StackExt::Kont(Kont { binder: kont_pat, body: kont_body })) =
                self.arena.inner.stacks[&bindee]
                && matches!(
                    self.arena.inner.compus[&tail],
                    Computation::Compare(_) | Computation::CoprodMatch(_)
                )
            {
                if let Some(rewritten) = self.try_case_of_join(id, kont_pat, kont_body, tail) {
                    return rewritten;
                }
                if let Some(rewritten) = self.try_plain_join(id, kont_pat, kont_body, tail) {
                    return rewritten;
                }
            }
            self.arena
                .inner
                .compus
                .replace_existing(id, Let { binder: StackVar, bindee, tail }.into());
            return id;
        }
        self.arena.inner.compus.replace_existing(id, compu);
        id
    }

    fn try_case_of_join(
        &mut self, let_stack_id: CompuId, kont_pat: VPatId, kont_body: CompuId, branch: CompuId,
    ) -> Option<CompuId> {
        let kont_arms = match_case_of_join(&self.arena.inner, kont_pat, kont_body)?;
        let branch_arms = branch_arm_tails(&self.arena.inner, branch)?;

        let mut direct_leaves: Vec<Option<(DirectCtorLeaf, usize)>> =
            Vec::with_capacity(branch_arms.len());
        let mut hit_arm = vec![false; kont_arms.len()];
        let mut direct_count = 0usize;
        let mut non_direct_arms = Vec::new();

        for (arm_index, &arm_tail) in branch_arms.iter().enumerate() {
            if let Some(leaf) =
                match_direct_ctor_return(&self.arena.inner, &self.nullary_ctors, arm_tail)
                && let Some(idx) = kont_arms.iter().position(|arm| arm.ctor.idx == leaf.ctor_idx)
                && kont_arms[idx].accepts_leaf(&self.arena.inner, &leaf)
            {
                hit_arm[idx] = true;
                direct_leaves.push(Some((leaf, idx)));
                direct_count += 1;
            } else {
                direct_leaves.push(None);
                if arm_uses_ambient(&self.arena.inner, arm_tail) {
                    non_direct_arms.push((arm_index, arm_tail));
                }
            }
        }
        if direct_count == 0 || non_direct_arms.len() > 1 {
            return None;
        }

        // If a non-direct arm remains, verify we can install the dispatch continuation exclusively
        // inside that arm without altering the ambient stack seen by direct arms, and ensure any
        // factored arm called across that continuation barrier stays within the capture budget.
        let non_direct_placement = if let Some(&(arm_index, arm_tail)) = non_direct_arms.first() {
            let placement = classify_non_direct_arm(&self.arena.inner, self.scheme, arm_tail)?;
            if !matches!(placement, NonDirectPlacement::SingleDirectReturn(_, _)) {
                for (idx, kont_arm) in kont_arms.iter().enumerate() {
                    if hit_arm[idx]
                        && free_capture_count(&self.arena.inner, kont_arm)
                            > MAX_CROSS_CLOSURE_CAPTURES
                    {
                        return None;
                    }
                }
            }
            Some((arm_index, arm_tail, placement))
        } else {
            None
        };

        let site = self.arena.admin.term_site(let_stack_id);
        let mut arm_procs: Vec<Option<(DefId, CompuId, bool, Option<StackProtocol>)>> =
            Vec::with_capacity(kont_arms.len());
        for (idx, kont_arm) in kont_arms.iter().enumerate() {
            if !hit_arm[idx] {
                arm_procs.push(None);
                continue;
            }
            let proc_def = self.arena.admin.alloc_def(VarName::new("join_arm"));
            let body = if kont_arm.zero_arg {
                kont_arm.tail
            } else {
                let s = StackVar.build(self.arena, site);
                Let { binder: Cons(kont_arm.pay_pat, StackVar), bindee: s, tail: kont_arm.tail }
                    .build(self.arena, site)
            };
            let proto =
                if kont_arm.zero_arg {
                    None
                } else {
                    self.arena.inner.pattern_protocols.get(kont_arm.pay_pat).cloned().map(|p| {
                        StackProtocol::Argument(Box::new(p), Box::new(StackProtocol::Unknown))
                    })
                };
            arm_procs.push(Some((proc_def, body, kont_arm.zero_arg, proto)));
        }

        for direct in direct_leaves.into_iter().flatten() {
            let (leaf, idx) = direct;
            let (proc_def, _, zero_arg, _) = arm_procs[idx].as_ref().expect("hit arm factored");
            let arg = if *zero_arg { None } else { Some(leaf.payload.expect("payload checked")) };
            let call = build_call_proc(self.arena, self.scheme, *proc_def, arg, site);
            self.arena.inner.compus.replace_existing(leaf.ret_compu, call);
        }

        if let Some((arm_index, arm_tail, placement)) = non_direct_placement {
            match placement {
                | NonDirectPlacement::SingleDirectReturn(ret_compu, scrut) => {
                    let dispatch = build_dispatch_match(
                        self.arena,
                        self.scheme,
                        scrut,
                        &kont_arms,
                        &arm_procs,
                        site,
                    );
                    self.arena.inner.compus.replace_existing(ret_compu, dispatch);
                }
                | NonDirectPlacement::SingleBareConsumer => {
                    let dispatch_kont =
                        build_dispatch_kont(self.arena, self.scheme, &kont_arms, &arm_procs, site);
                    replace_single_bare_ambient(self.arena, arm_tail, dispatch_kont);
                }
                | NonDirectPlacement::LeadingAmbientGuard => {
                    let dispatch_kont =
                        build_dispatch_kont(self.arena, self.scheme, &kont_arms, &arm_procs, site);
                    let Computation::LetStack(Let { tail: inner, .. }) =
                        self.arena.inner.compus[&arm_tail]
                    else {
                        unreachable!("classified as leading ambient guard")
                    };
                    self.arena.inner.compus.replace_existing(
                        arm_tail,
                        Let { binder: StackVar, bindee: dispatch_kont, tail: inner }.into(),
                    );
                }
                | NonDirectPlacement::FullWrap => {
                    let dispatch_kont =
                        build_dispatch_kont(self.arena, self.scheme, &kont_arms, &arm_procs, site);
                    let wrapped = Let { binder: StackVar, bindee: dispatch_kont, tail: arm_tail }
                        .build(self.arena, site);
                    set_branch_arm_tail(&mut self.arena.inner, branch, arm_index, wrapped);
                }
            }
        }

        let mut wrapped = guard_branch(self.arena, self.scheme, branch, site);
        for entry in arm_procs.into_iter().rev().flatten() {
            let (proc_def, body, _, proto) = entry;
            let let_proc = LetProc {
                procedure: proc_def,
                recursive: false,
                stack: StackVar,
                body,
                tail: wrapped,
            }
            .build(self.arena, site);
            if let Some(protocol) = proto {
                self.arena.inner.compu_protocols.insert_new(let_proc, protocol);
            }
            wrapped = let_proc;
        }
        Some(wrapped)
    }

    fn try_plain_join(
        &mut self, let_stack_id: CompuId, kont_pat: VPatId, kont_body: CompuId, branch: CompuId,
    ) -> Option<CompuId> {
        let returns = collect_pure_ambient_returns(&self.arena.inner, branch)?;
        let site = self.arena.admin.term_site(let_stack_id);
        if returns.is_empty() {
            return Some(guard_branch(self.arena, self.scheme, branch, site));
        }

        let zero_arg = kont_pat.vars(&self.arena.inner).0.is_empty()
            && returns.iter().all(|&(_, value)| is_discardable(&self.arena.inner, value));
        let join_def = self.arena.admin.alloc_def(VarName::new("join"));
        let join_body = if zero_arg {
            kont_body
        } else {
            let s = StackVar.build(self.arena, site);
            Let { binder: Cons(kont_pat, StackVar), bindee: s, tail: kont_body }
                .build(self.arena, site)
        };
        let proto = if zero_arg {
            None
        } else {
            self.arena
                .inner
                .pattern_protocols
                .get(kont_pat)
                .cloned()
                .map(|p| StackProtocol::Argument(Box::new(p), Box::new(StackProtocol::Unknown)))
        };

        for (ret_compu, ret_value) in returns {
            let arg = if zero_arg { None } else { Some(ret_value) };
            let call = build_call_proc(self.arena, self.scheme, join_def, arg, site);
            self.arena.inner.compus.replace_existing(ret_compu, call);
        }

        let guarded = guard_branch(self.arena, self.scheme, branch, site);
        let let_proc = LetProc {
            procedure: join_def,
            recursive: false,
            stack: StackVar,
            body: join_body,
            tail: guarded,
        }
        .build(self.arena, site);
        if let Some(protocol) = proto {
            self.arena.inner.compu_protocols.insert_new(let_proc, protocol);
        }
        Some(let_proc)
    }
}

struct KontCtorArm {
    ctor: CtorIdx,
    pay_pat: VPatId,
    tail: CompuId,
    zero_arg: bool,
}

impl KontCtorArm {
    fn accepts_leaf(&self, arena: &SpsInnerArena, leaf: &DirectCtorLeaf) -> bool {
        if self.zero_arg {
            leaf.payload.is_none_or(|payload| is_discardable(arena, payload))
        } else {
            leaf.payload.is_some()
        }
    }
}

struct DirectCtorLeaf {
    ret_compu: CompuId,
    ctor_idx: usize,
    payload: Option<ValueId>,
}

enum NonDirectPlacement {
    /// Arm ends in a single direct `Ret(•, value)`: replace it inline with the dispatch match so
    /// no continuation package or continuation barrier is introduced.
    SingleDirectReturn(CompuId, ValueId),
    /// Under `BranchJoin`: arm has exactly one bare `Stack::Var(StackVar)` consumer use.
    SingleBareConsumer,
    /// Under `BranchJoin`: arm is immediately `let • = • in inner_branch`.
    LeadingAmbientGuard,
    /// Under `Full`: wrap arm tail with `let • = dispatch_kont in arm_tail`.
    FullWrap,
}

fn match_case_of_join(
    arena: &SpsInnerArena, binder: VPatId, mut cursor: CompuId,
) -> Option<Vec<KontCtorArm>> {
    let ValuePattern::Var(z) = arena.vpats[&binder] else {
        return None;
    };
    while let Computation::LetStack(Let { bindee, tail, .. }) = arena.compus[&cursor] {
        if !matches!(arena.stacks[&bindee], Stack::Var(StackVar)) {
            return None;
        }
        cursor = tail;
    }
    let Computation::CoprodMatch(SCoprodMatch { scrut, arms }) = &arena.compus[&cursor] else {
        return None;
    };
    if !matches!(arena.values[scrut], Value::Var(v) if v == z) || arms.is_empty() {
        return None;
    }
    let mut seen_tags = FxHashSet::default();
    let mut parsed = Vec::with_capacity(arms.len());
    for arm in arms {
        let ValuePattern::Ctor(Ctor(ctor, pay_pat)) = &arena.vpats[&arm.binder] else {
            return None;
        };
        if !seen_tags.insert(ctor.idx) || mentions_def(arena, arm.tail.into(), z) {
            return None;
        }
        let zero_arg = pay_pat.vars(arena).0.is_empty();
        parsed.push(KontCtorArm {
            ctor: ctor.clone(),
            pay_pat: *pay_pat,
            tail: arm.tail,
            zero_arg,
        });
    }
    Some(parsed)
}

fn match_direct_ctor_return(
    arena: &SpsInnerArena, nullary_ctors: &FxHashMap<DefId, CtorIdx>, mut compu: CompuId,
) -> Option<DirectCtorLeaf> {
    let mut local_nullary: Vec<(DefId, usize)> = Vec::new();
    for _ in 0..MAX_PREFIX_STEPS {
        match arena.compus[&compu] {
            | Computation::LetValue(Let { binder, bindee, tail }) => {
                if let ValuePattern::Var(def) = arena.vpats[&binder]
                    && let Value::Ctor(Ctor(ctor, payload)) = &arena.values[&bindee]
                    && matches!(arena.values[payload], Value::Triv(_))
                {
                    local_nullary.push((def, ctor.idx));
                }
                compu = tail;
            }
            | Computation::ProductMatch(SProductMatch { body: tail, .. })
            | Computation::Memory(
                MemoryStep::Load { next: tail, .. } | MemoryStep::Store { next: tail, .. },
            ) => compu = tail,
            | Computation::Ext(CompuExt::Ret(SReturn { stack, value }))
                if matches!(arena.stacks[&stack], Stack::Var(StackVar)) =>
            {
                match &arena.values[&value] {
                    | Value::Ctor(Ctor(ctor, payload)) => {
                        return Some(DirectCtorLeaf {
                            ret_compu: compu,
                            ctor_idx: ctor.idx,
                            payload: Some(*payload),
                        });
                    }
                    | Value::Var(def) => {
                        let ctor_idx = local_nullary
                            .iter()
                            .rev()
                            .find_map(|&(d, idx)| (d == *def).then_some(idx))
                            .or_else(|| nullary_ctors.get(def).map(|ctor| ctor.idx))?;
                        return Some(DirectCtorLeaf { ret_compu: compu, ctor_idx, payload: None });
                    }
                    | _ => return None,
                }
            }
            | _ => return None,
        }
    }
    None
}

fn branch_arm_tails(arena: &SpsInnerArena, branch: CompuId) -> Option<Vec<CompuId>> {
    match &arena.compus[&branch] {
        | Computation::Compare(CompareBranch { when_true, when_false, .. }) => {
            Some(vec![*when_true, *when_false])
        }
        | Computation::CoprodMatch(SCoprodMatch { arms, .. }) => {
            Some(arms.iter().map(|arm| arm.tail).collect())
        }
        | _ => None,
    }
}

fn set_branch_arm_tail(
    arena: &mut SpsInnerArena, branch: CompuId, arm_index: usize, new_tail: CompuId,
) {
    let mut compu = arena.compus[&branch].clone();
    match &mut compu {
        | Computation::Compare(CompareBranch { when_true, when_false, .. }) => {
            if arm_index == 0 {
                *when_true = new_tail;
            } else {
                *when_false = new_tail;
            }
        }
        | Computation::CoprodMatch(SCoprodMatch { arms, .. }) => {
            arms[arm_index].tail = new_tail;
        }
        | _ => unreachable!("branch is compare or coproduct match"),
    }
    arena.compus.replace_existing(branch, compu);
}

/// Collect every ambient `Ret(•, v)` leaf in `root` if and only if EVERY use of the ambient
/// stack `•` (including implicit capture by a nested `Kont` or non-ambient `LetStack`) is a pure
/// direct `Ret(•, v)`.
fn collect_pure_ambient_returns(
    arena: &SpsInnerArena, root: CompuId,
) -> Option<Vec<(CompuId, ValueId)>> {
    let mut returns = Vec::new();
    let mut work = vec![root];
    while let Some(id) = work.pop() {
        match &arena.compus[&id] {
            | Computation::Ext(CompuExt::Ret(SReturn { stack, value })) => {
                if matches!(arena.stacks[stack], Stack::Var(StackVar)) {
                    returns.push((id, *value));
                } else {
                    return None;
                }
            }
            | Computation::LetValue(Let { tail, .. })
            | Computation::ProductMatch(SProductMatch { body: tail, .. })
            | Computation::Memory(
                MemoryStep::Load { next: tail, .. } | MemoryStep::Store { next: tail, .. },
            )
            | Computation::Ext(CompuExt::LetProc(LetProc { tail, .. })) => work.push(*tail),
            | Computation::LetStack(Let { bindee, tail, .. }) => {
                if matches!(arena.stacks[bindee], Stack::Var(StackVar)) {
                    work.push(*tail);
                } else {
                    return None;
                }
            }
            | Computation::Compare(CompareBranch { when_true, when_false, .. }) => {
                work.push(*when_false);
                work.push(*when_true);
            }
            | Computation::CoprodMatch(SCoprodMatch { arms, .. }) => {
                work.extend(arms.iter().map(|arm| arm.tail));
            }
            | Computation::Hole(_)
            | Computation::ExternCall(_)
            | Computation::Ext(CompuExt::Force(_) | CompuExt::CallProc(_) | CompuExt::Fix(_))
            | Computation::CoCase(_)
            | Computation::LetArg(_) => return None,
        }
    }
    Some(returns)
}

/// Whether `root` contains any reachable stack consumer (or non-ambient `LetStack`) that depends
/// on the ambient stack `•`.
fn arm_uses_ambient(arena: &SpsInnerArena, root: CompuId) -> bool {
    let mut work = vec![root];
    while let Some(id) = work.pop() {
        match &arena.compus[&id] {
            | Computation::LetValue(Let { tail, .. })
            | Computation::ProductMatch(SProductMatch { body: tail, .. })
            | Computation::Memory(
                MemoryStep::Load { next: tail, .. } | MemoryStep::Store { next: tail, .. },
            )
            | Computation::Ext(CompuExt::LetProc(LetProc { tail, .. })) => work.push(*tail),
            | Computation::LetStack(Let { bindee, tail, .. }) => {
                if matches!(arena.stacks[bindee], Stack::Var(StackVar)) {
                    work.push(*tail);
                } else {
                    return true;
                }
            }
            | Computation::Compare(CompareBranch { when_true, when_false, .. }) => {
                work.push(*when_false);
                work.push(*when_true);
            }
            | Computation::CoprodMatch(SCoprodMatch { arms, .. }) => {
                work.extend(arms.iter().map(|arm| arm.tail));
            }
            | Computation::Hole(_)
            | Computation::ExternCall(_)
            | Computation::Ext(
                CompuExt::Force(_) | CompuExt::Ret(_) | CompuExt::CallProc(_) | CompuExt::Fix(_),
            )
            | Computation::CoCase(_)
            | Computation::LetArg(_) => return true,
        }
    }
    false
}

fn classify_non_direct_arm(
    arena: &SpsInnerArena, scheme: SpsScheme, arm_tail: CompuId,
) -> Option<NonDirectPlacement> {
    if let Some((ret_compu, value)) = match_single_direct_return(arena, arm_tail) {
        return Some(NonDirectPlacement::SingleDirectReturn(ret_compu, value));
    }
    if scheme == SpsScheme::Full {
        return Some(NonDirectPlacement::FullWrap);
    }
    if let Computation::LetStack(Let { bindee, .. }) = arena.compus[&arm_tail]
        && matches!(arena.stacks[&bindee], Stack::Var(StackVar))
    {
        return Some(NonDirectPlacement::LeadingAmbientGuard);
    }
    if has_single_bare_consumer_ref(arena, arm_tail) {
        return Some(NonDirectPlacement::SingleBareConsumer);
    }
    None
}

fn match_single_direct_return(
    arena: &SpsInnerArena, mut compu: CompuId,
) -> Option<(CompuId, ValueId)> {
    for _ in 0..MAX_PREFIX_STEPS {
        match arena.compus[&compu] {
            | Computation::LetValue(Let { tail, .. })
            | Computation::ProductMatch(SProductMatch { body: tail, .. })
            | Computation::Memory(
                MemoryStep::Load { next: tail, .. } | MemoryStep::Store { next: tail, .. },
            ) => compu = tail,
            | Computation::Ext(CompuExt::Ret(SReturn { stack, value }))
                if matches!(arena.stacks[&stack], Stack::Var(StackVar)) =>
            {
                return Some((compu, value));
            }
            | _ => return None,
        }
    }
    None
}

/// True iff `root` has exactly one reachable ambient `•` consumer and its stack terminates in a
/// bare `Stack::Var(StackVar)` (never a nested `Kont` or non-ambient `LetStack`).
fn has_single_bare_consumer_ref(arena: &SpsInnerArena, root: CompuId) -> bool {
    let mut bare_refs = 0usize;
    let mut work = vec![root];
    while let Some(id) = work.pop() {
        let stack = match &arena.compus[&id] {
            | Computation::LetValue(Let { tail, .. })
            | Computation::ProductMatch(SProductMatch { body: tail, .. })
            | Computation::Memory(
                MemoryStep::Load { next: tail, .. } | MemoryStep::Store { next: tail, .. },
            )
            | Computation::Ext(CompuExt::LetProc(LetProc { tail, .. })) => {
                work.push(*tail);
                continue;
            }
            | Computation::LetStack(Let { bindee, tail, .. }) => {
                if matches!(arena.stacks[bindee], Stack::Var(StackVar)) {
                    work.push(*tail);
                    continue;
                }
                return false;
            }
            | Computation::Compare(CompareBranch { when_true, when_false, .. }) => {
                work.push(*when_false);
                work.push(*when_true);
                continue;
            }
            | Computation::CoprodMatch(SCoprodMatch { arms, .. }) => {
                work.extend(arms.iter().map(|arm| arm.tail));
                continue;
            }
            | Computation::Hole(SHole(s))
            | Computation::ExternCall(ExternCall { stack: s, .. })
            | Computation::Ext(
                CompuExt::Force(SForce { stack: s, .. })
                | CompuExt::Ret(SReturn { stack: s, .. })
                | CompuExt::CallProc(CallProc { stack: s, .. })
                | CompuExt::Fix(SFix { stack: s, .. }),
            )
            | Computation::CoCase(SCoMatch { scrut: s, .. })
            | Computation::LetArg(Let { bindee: s, .. }) => *s,
        };
        let mut cursor = stack;
        loop {
            match &arena.stacks[&cursor] {
                | Stack::Var(_) => {
                    bare_refs += 1;
                    if bare_refs > 1 {
                        return false;
                    }
                    break;
                }
                | Stack::Arg(Cons(_, rest)) | Stack::Tag(Cons(_, rest)) => cursor = *rest,
                | Stack::Ext(StackExt::Kont(_)) => return false,
            }
        }
    }
    bare_refs == 1
}

fn replace_single_bare_ambient(arena: &mut SpsArena, root: CompuId, replacement: StackId) {
    let mut work = vec![root];
    while let Some(id) = work.pop() {
        let stack = match &arena.inner.compus[&id] {
            | Computation::LetValue(Let { tail, .. })
            | Computation::ProductMatch(SProductMatch { body: tail, .. })
            | Computation::Memory(
                MemoryStep::Load { next: tail, .. } | MemoryStep::Store { next: tail, .. },
            )
            | Computation::Ext(CompuExt::LetProc(LetProc { tail, .. })) => {
                work.push(*tail);
                continue;
            }
            | Computation::LetStack(Let { tail, .. }) => {
                work.push(*tail);
                continue;
            }
            | Computation::Compare(CompareBranch { when_true, when_false, .. }) => {
                work.push(*when_false);
                work.push(*when_true);
                continue;
            }
            | Computation::CoprodMatch(SCoprodMatch { arms, .. }) => {
                work.extend(arms.iter().map(|arm| arm.tail));
                continue;
            }
            | Computation::Hole(SHole(s))
            | Computation::ExternCall(ExternCall { stack: s, .. })
            | Computation::Ext(
                CompuExt::Force(SForce { stack: s, .. })
                | CompuExt::Ret(SReturn { stack: s, .. })
                | CompuExt::CallProc(CallProc { stack: s, .. })
                | CompuExt::Fix(SFix { stack: s, .. }),
            )
            | Computation::CoCase(SCoMatch { scrut: s, .. })
            | Computation::LetArg(Let { bindee: s, .. }) => *s,
        };
        if matches!(arena.inner.stacks[&stack], Stack::Var(StackVar)) {
            let mut compu = arena.inner.compus[&id].clone();
            match &mut compu {
                | Computation::Hole(SHole(s))
                | Computation::ExternCall(ExternCall { stack: s, .. })
                | Computation::Ext(
                    CompuExt::Force(SForce { stack: s, .. })
                    | CompuExt::Ret(SReturn { stack: s, .. })
                    | CompuExt::CallProc(CallProc { stack: s, .. })
                    | CompuExt::Fix(SFix { stack: s, .. }),
                )
                | Computation::CoCase(SCoMatch { scrut: s, .. })
                | Computation::LetArg(Let { bindee: s, .. }) => *s = replacement,
                | _ => unreachable!("consumer carries a stack"),
            }
            arena.inner.compus.replace_existing(id, compu);
            return;
        }
        let mut cursor = stack;
        loop {
            match arena.inner.stacks[&cursor].clone() {
                | Stack::Arg(Cons(v, rest)) => {
                    if matches!(arena.inner.stacks[&rest], Stack::Var(StackVar)) {
                        arena.inner.stacks.replace_existing(cursor, Cons(v, replacement).into());
                        return;
                    }
                    cursor = rest;
                }
                | Stack::Tag(Cons(t, rest)) => {
                    if matches!(arena.inner.stacks[&rest], Stack::Var(StackVar)) {
                        arena.inner.stacks.replace_existing(cursor, Cons(t, replacement).into());
                        return;
                    }
                    cursor = rest;
                }
                | Stack::Var(_) | Stack::Ext(StackExt::Kont(_)) => {
                    unreachable!("expected single bare ambient stack ref")
                }
            }
        }
    }
    unreachable!("expected single bare ambient stack ref")
}

fn free_capture_count(arena: &SpsInnerArena, arm: &KontCtorArm) -> usize {
    let vars = Variables::analyze(arena, arm.tail.into());
    let bound = arm.pay_pat.vars(arena);
    vars.free_variables(arm.tail.into())
        .map(|free| free.iter().filter(|def| !bound.0.contains(def)).count())
        .unwrap_or(usize::MAX)
}

fn build_dispatch_match(
    arena: &mut SpsArena, scheme: SpsScheme, scrut: ValueId, kont_arms: &[KontCtorArm],
    arm_procs: &[Option<(DefId, CompuId, bool, Option<StackProtocol>)>],
    site: Option<crate::ir::TermId>,
) -> Computation {
    let mut arms = Vec::with_capacity(kont_arms.len());
    for (kont_arm, proc_entry) in kont_arms.iter().zip(arm_procs) {
        let (arm_binder, arm_tail) = match proc_entry {
            | Some((proc_def, _, zero_arg, _)) => {
                if *zero_arg {
                    let hole: VPatId = Hole.build(arena, None);
                    let pat: VPatId = Ctor(kont_arm.ctor.clone(), hole).build(arena, None);
                    let call =
                        build_call_proc(arena, scheme, *proc_def, None, site).build(arena, site);
                    (pat, call)
                } else {
                    let pay_def = arena.admin.alloc_def(VarName::new("payload"));
                    let pay_pat: VPatId = pay_def.build(arena, None);
                    if let Some(proto) =
                        arena.inner.pattern_protocols.get(kont_arm.pay_pat).cloned()
                    {
                        arena.inner.pattern_protocols.insert_new(pay_pat, proto);
                    }
                    let pat: VPatId = Ctor(kont_arm.ctor.clone(), pay_pat).build(arena, None);
                    let pay_val: ValueId = pay_def.build(arena, site);
                    let call = build_call_proc(arena, scheme, *proc_def, Some(pay_val), site)
                        .build(arena, site);
                    (pat, call)
                }
            }
            | None => {
                let pat: VPatId = Ctor(kont_arm.ctor.clone(), kont_arm.pay_pat).build(arena, None);
                (pat, kont_arm.tail)
            }
        };
        arms.push(Matcher { binder: arm_binder, tail: arm_tail });
    }
    let matched = SCoprodMatch { scrut, arms };
    if scheme == SpsScheme::BranchJoin {
        let matched = matched.build(arena, site);
        let amb = StackVar.build(arena, site);
        Let { binder: StackVar, bindee: amb, tail: matched }.into()
    } else {
        matched.into()
    }
}

fn build_dispatch_kont(
    arena: &mut SpsArena, scheme: SpsScheme, kont_arms: &[KontCtorArm],
    arm_procs: &[Option<(DefId, CompuId, bool, Option<StackProtocol>)>],
    site: Option<crate::ir::TermId>,
) -> StackId {
    let scrut_def = arena.admin.alloc_def(VarName::new("dispatch"));
    let binder: VPatId = scrut_def.build(arena, None);
    let scrut: ValueId = scrut_def.build(arena, site);
    let body =
        build_dispatch_match(arena, scheme, scrut, kont_arms, arm_procs, site).build(arena, site);
    Kont { binder, body }.build(arena, site)
}

fn guard_branch(
    arena: &mut SpsArena, scheme: SpsScheme, branch: CompuId, site: Option<crate::ir::TermId>,
) -> CompuId {
    if scheme == SpsScheme::BranchJoin {
        let amb = StackVar.build(arena, site);
        Let { binder: StackVar, bindee: amb, tail: branch }.build(arena, site)
    } else {
        branch
    }
}

fn build_call_proc(
    arena: &mut SpsArena, scheme: SpsScheme, procedure: DefId, arg: Option<ValueId>,
    site: Option<crate::ir::TermId>,
) -> Computation {
    let amb = StackVar.build(arena, site);
    match (scheme, arg) {
        | (_, None) => CallProc { procedure, stack: amb }.into(),
        | (SpsScheme::Full, Some(value)) => {
            let pushed = Cons(value, amb).build(arena, site);
            let call_amb = StackVar.build(arena, site);
            let call = CallProc { procedure, stack: call_amb }.build(arena, site);
            Let { binder: StackVar, bindee: pushed, tail: call }.into()
        }
        | (_, Some(value)) => {
            let stack = Cons(value, amb).build(arena, site);
            CallProc { procedure, stack }.into()
        }
    }
}

fn is_discardable(arena: &SpsInnerArena, root: ValueId) -> bool {
    let mut work = vec![root];
    while let Some(id) = work.pop() {
        match &arena.values[&id] {
            | Value::Var(_)
            | Value::Triv(_)
            | Value::Literal(_)
            | Value::Ext(ValueExt::Closure(_)) => {}
            | Value::Ctor(Ctor(_, body)) => work.push(*body),
            | Value::VCons(VCons { items, .. }) => work.extend(items.iter().copied()),
            | Value::Primitive(Primitive { operation, operands }) => {
                if operation.may_trap() {
                    return false;
                }
                work.extend(operands.iter().copied());
            }
            | Value::AddrOffset(AddrOffset { base, displacement }) => {
                work.push(*base);
                work.push(*displacement);
            }
            | Value::Hole(_) => return false,
        }
    }
    true
}

fn mentions_def(arena: &SpsInnerArena, root: EntityId, needle: DefId) -> bool {
    let mut work = vec![root];
    while let Some(id) = work.pop() {
        let node = id.node(arena);
        match node {
            | super::super::traverse::Node::Value(_, Value::Var(def)) if *def == needle => {
                return true;
            }
            | super::super::traverse::Node::Computation(
                _,
                Computation::Ext(CompuExt::CallProc(CallProc { procedure, .. })),
            ) if *procedure == needle => return true,
            | _ => {
                for position in 0.. {
                    let Some((child, _)) = node.child(position) else {
                        break;
                    };
                    work.push(child);
                }
            }
        }
    }
    false
}

impl BjNode {
    fn child(&self, position: usize) -> Option<EntityId> {
        match self {
            | Self::Value(_, value) => match value {
                | Value::Ext(ValueExt::Closure(Closure { body, .. })) => {
                    (position == 0).then_some((*body).into())
                }
                | Value::Ctor(Ctor(_, body)) => (position == 0).then_some((*body).into()),
                | Value::VCons(VCons { items, .. }) => items.get(position).map(|&id| id.into()),
                | Value::Primitive(Primitive { operands, .. }) => {
                    operands.get(position).map(|&id| id.into())
                }
                | Value::AddrOffset(AddrOffset { base, displacement }) => {
                    [(*base).into(), (*displacement).into()].get(position).copied()
                }
                | Value::Hole(_) | Value::Var(_) | Value::Triv(_) | Value::Literal(_) => None,
            },
            | Self::Stack(_, stack) => match stack {
                | Stack::Var(_) => None,
                | Stack::Arg(Cons(v, r)) => [(*v).into(), (*r).into()].get(position).copied(),
                | Stack::Tag(Cons(_, r)) => (position == 0).then_some((*r).into()),
                | Stack::Ext(StackExt::Kont(Kont { body, .. })) => {
                    (position == 0).then_some((*body).into())
                }
            },
            | Self::Computation(_, compu) => match compu {
                | Computation::Hole(SHole(s))
                | Computation::ExternCall(ExternCall { stack: s, .. })
                | Computation::Ext(CompuExt::CallProc(CallProc { stack: s, .. })) => {
                    (position == 0).then_some((*s).into())
                }
                | Computation::Ext(CompuExt::Force(SForce { thunk, stack })) => {
                    [(*thunk).into(), (*stack).into()].get(position).copied()
                }
                | Computation::Ext(CompuExt::Ret(SReturn { stack, value })) => {
                    [(*stack).into(), (*value).into()].get(position).copied()
                }
                | Computation::Ext(CompuExt::Fix(SFix { stack, body, .. })) => {
                    [(*stack).into(), (*body).into()].get(position).copied()
                }
                | Computation::Ext(CompuExt::LetProc(LetProc { body, tail, .. })) => {
                    [(*body).into(), (*tail).into()].get(position).copied()
                }
                | Computation::LetValue(Let { bindee, tail, .. })
                | Computation::ProductMatch(SProductMatch {
                    scrut: bindee, body: tail, ..
                }) => [(*bindee).into(), (*tail).into()].get(position).copied(),
                | Computation::LetArg(Let { bindee, tail, .. })
                | Computation::LetStack(Let { bindee, tail, .. }) => {
                    [(*bindee).into(), (*tail).into()].get(position).copied()
                }
                | Computation::Compare(CompareBranch {
                    operands, when_true, when_false, ..
                }) => [
                    operands[0].into(),
                    operands[1].into(),
                    (*when_true).into(),
                    (*when_false).into(),
                ]
                .get(position)
                .copied(),
                | Computation::CoprodMatch(SCoprodMatch { scrut, arms }) => {
                    if position == 0 {
                        Some((*scrut).into())
                    } else {
                        arms.get(position - 1).map(|arm| arm.tail.into())
                    }
                }
                | Computation::CoCase(SCoMatch { scrut, arms }) => {
                    if position == 0 {
                        Some((*scrut).into())
                    } else {
                        arms.get(position - 1).map(|arm| arm.tail.into())
                    }
                }
                | Computation::Memory(MemoryStep::Load { address, next, .. }) => {
                    [(*address).into(), (*next).into()].get(position).copied()
                }
                | Computation::Memory(MemoryStep::Store { address, value, next, .. }) => {
                    [(*address).into(), (*value).into(), (*next).into()].get(position).copied()
                }
            },
        }
    }

    fn set_child(&mut self, position: usize, child: EntityId) {
        match self {
            | Self::Value(_, value) => set_value_child(value, position, child),
            | Self::Stack(_, stack) => set_stack_child(stack, position, child),
            | Self::Computation(_, compu) => set_compu_child(compu, position, child),
        }
    }
}

fn set_value_child(value: &mut Value, position: usize, child: EntityId) {
    match (value, child) {
        | (Value::Ext(ValueExt::Closure(Closure { body, .. })), EntityId::Computation(c)) => {
            *body = c;
        }
        | (Value::Ctor(Ctor(_, body)), EntityId::Value(v)) => *body = v,
        | (Value::VCons(VCons { items, .. }), EntityId::Value(v)) => items[position] = v,
        | (Value::Primitive(Primitive { operands, .. }), EntityId::Value(v)) => {
            operands[position] = v;
        }
        | (Value::AddrOffset(AddrOffset { base, displacement }), EntityId::Value(v)) => {
            if position == 0 {
                *base = v;
            } else {
                *displacement = v;
            }
        }
        | _ => unreachable!("mismatched value child sort"),
    }
}

fn set_stack_child(stack: &mut Stack, position: usize, child: EntityId) {
    match (stack, child) {
        | (Stack::Arg(Cons(v, _)), EntityId::Value(id)) if position == 0 => *v = id,
        | (Stack::Arg(Cons(_, r)), EntityId::Stack(id)) if position == 1 => *r = id,
        | (Stack::Tag(Cons(_, r)), EntityId::Stack(id)) => *r = id,
        | (Stack::Ext(StackExt::Kont(Kont { body, .. })), EntityId::Computation(c)) => *body = c,
        | _ => unreachable!("mismatched stack child sort"),
    }
}

fn set_compu_child(compu: &mut Computation, position: usize, child: EntityId) {
    match (compu, child) {
        | (
            Computation::Hole(SHole(s))
            | Computation::ExternCall(ExternCall { stack: s, .. })
            | Computation::Ext(CompuExt::CallProc(CallProc { stack: s, .. })),
            EntityId::Stack(id),
        ) => *s = id,
        | (Computation::Ext(CompuExt::Force(SForce { thunk, .. })), EntityId::Value(v))
            if position == 0 =>
        {
            *thunk = v;
        }
        | (Computation::Ext(CompuExt::Force(SForce { stack, .. })), EntityId::Stack(s))
            if position == 1 =>
        {
            *stack = s;
        }
        | (Computation::Ext(CompuExt::Ret(SReturn { stack, .. })), EntityId::Stack(s))
            if position == 0 =>
        {
            *stack = s;
        }
        | (Computation::Ext(CompuExt::Ret(SReturn { value, .. })), EntityId::Value(v))
            if position == 1 =>
        {
            *value = v;
        }
        | (Computation::Ext(CompuExt::Fix(SFix { stack, .. })), EntityId::Stack(s))
            if position == 0 =>
        {
            *stack = s;
        }
        | (Computation::Ext(CompuExt::Fix(SFix { body, .. })), EntityId::Computation(c))
            if position == 1 =>
        {
            *body = c;
        }
        | (Computation::Ext(CompuExt::LetProc(LetProc { body, .. })), EntityId::Computation(c))
            if position == 0 =>
        {
            *body = c;
        }
        | (Computation::Ext(CompuExt::LetProc(LetProc { tail, .. })), EntityId::Computation(c))
            if position == 1 =>
        {
            *tail = c;
        }
        | (
            Computation::LetValue(Let { bindee, .. })
            | Computation::ProductMatch(SProductMatch { scrut: bindee, .. }),
            EntityId::Value(v),
        ) if position == 0 => {
            *bindee = v;
        }
        | (
            Computation::LetValue(Let { tail, .. })
            | Computation::ProductMatch(SProductMatch { body: tail, .. }),
            EntityId::Computation(c),
        ) if position == 1 => {
            *tail = c;
        }
        | (
            Computation::LetArg(Let { bindee, .. }) | Computation::LetStack(Let { bindee, .. }),
            EntityId::Stack(s),
        ) if position == 0 => {
            *bindee = s;
        }
        | (
            Computation::LetArg(Let { tail, .. }) | Computation::LetStack(Let { tail, .. }),
            EntityId::Computation(c),
        ) if position == 1 => {
            *tail = c;
        }
        | (Computation::Compare(CompareBranch { operands, .. }), EntityId::Value(v))
            if position < 2 =>
        {
            operands[position] = v;
        }
        | (Computation::Compare(CompareBranch { when_true, .. }), EntityId::Computation(c))
            if position == 2 =>
        {
            *when_true = c;
        }
        | (Computation::Compare(CompareBranch { when_false, .. }), EntityId::Computation(c))
            if position == 3 =>
        {
            *when_false = c;
        }
        | (Computation::CoprodMatch(SCoprodMatch { scrut, .. }), EntityId::Value(v))
            if position == 0 =>
        {
            *scrut = v;
        }
        | (Computation::CoprodMatch(SCoprodMatch { arms, .. }), EntityId::Computation(c))
            if position >= 1 =>
        {
            arms[position - 1].tail = c;
        }
        | (Computation::CoCase(SCoMatch { scrut, .. }), EntityId::Stack(s)) if position == 0 => {
            *scrut = s;
        }
        | (Computation::CoCase(SCoMatch { arms, .. }), EntityId::Computation(c)) if position >= 1 =>
        {
            arms[position - 1].tail = c;
        }
        | (
            Computation::Memory(
                MemoryStep::Load { address, .. } | MemoryStep::Store { address, .. },
            ),
            EntityId::Value(v),
        ) if position == 0 => {
            *address = v;
        }
        | (Computation::Memory(MemoryStep::Load { next, .. }), EntityId::Computation(c))
            if position == 1 =>
        {
            *next = c;
        }
        | (Computation::Memory(MemoryStep::Store { value, .. }), EntityId::Value(v))
            if position == 1 =>
        {
            *value = v;
        }
        | (Computation::Memory(MemoryStep::Store { next, .. }), EntityId::Computation(c))
            if position == 2 =>
        {
            *next = c;
        }
        | _ => unreachable!("mismatched computation child sort"),
    }
}
