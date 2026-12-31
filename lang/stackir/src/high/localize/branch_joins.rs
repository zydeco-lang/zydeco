//! Branch-guarded continuation localization, Case-of-Join, Force-of-Join, and Projection-of-Join.
//!
//! Turns a local continuation guarding a `Compare` or `CoprodMatch` (`let • = (kont p -> M) in B`)
//! into direct control flow or second-class `LetProc` join points so closure conversion lowers them
//! to local labels rather than heap-allocated continuation packages.
//!
//! Four rewrites apply in post-order (inner branches first) under `BranchJoin` and `Full`:
//! - **Case-of-Join**: when `M` (after any leading `LetProc`s that do not mention `p`) matches
//!   constructors on `p` and at least one arm of `B` returns a known constructor directly, arms
//!   reached by a single direct leaf with no residual dispatch consumer inline directly (binding
//!   non-empty payloads with `LetValue`), while arms reached multiple times or alongside a residual
//!   dispatch consumer factor into a shared `LetProc` (0-arg when the payload binder binds no
//!   variables). Any dead let-bound nullary constructors eliminated by the rewrite are dropped on
//!   the way back out.
//! - **Force-of-Join**: when `M` forces `p` directly (after `let • = •` guards under `BranchJoin`
//!   or single-frame `LetStack` bindings under `Full`) and at least one arm of `B` returns a literal
//!   or tracked closure directly, direct arms inline fresh copies of the closure body (contracting
//!   matching `CoCase` dispatches when every arm targets the pushed destructor tag) and at most one
//!   non-direct arm forces its value locally. Any dead let-bound closures eliminated by the rewrite
//!   are dropped on the way back out.
//! - **Projection-of-Join**: when `p` is a tuple pattern (or a variable immediately unpacked into
//!   one without further uses) and every ambient-using arm of `B` returns a matching `VCons`, `M`
//!   becomes an `n`-argument `LetProc` receiving the tuple elements directly.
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
use crate::{
    SpsFragment,
    protocol::{StackProtocol, ValueProtocol},
    remark::Rule,
};
use rustc_hash::{FxHashMap, FxHashSet};
use std::collections::HashMap;
use zydeco_foundation::fold::{Explicit, Folder, Step};

const MAX_PREFIX_STEPS: usize = 16;
const MAX_TUPLE_ARITY: usize = 16;

pub(super) fn localize_branch_joins(
    arena: &mut SpsArena, root: CompuId, fragment: SpsFragment,
) -> CompuId {
    if fragment == SpsFragment::Duplicating {
        return root;
    }
    let EntityId::Computation(new_root) = Explicit::run(
        &mut BranchJoinFolder {
            arena,
            fragment,
            nullary_ctors: FxHashMap::default(),
            eliminated_nullary_ctors: FxHashSet::default(),
            bound_closures: FxHashMap::default(),
            eliminated_closures: FxHashSet::default(),
            binding_depth: FxHashMap::default(),
        },
        root.into(),
    ) else {
        unreachable!("root remains a computation")
    };
    new_root
}

struct TrackedClosure {
    source_let: CompuId,
    body: CompuId,
    /// Snapshot of `binding_depth` for every free variable (including `CallProc` targets) of
    /// `body` at the closure's binding site.
    free_snapshot: Vec<(DefId, u32)>,
}

struct BranchJoinFolder<'a> {
    arena: &'a mut SpsArena,
    fragment: SpsFragment,
    nullary_ctors: FxHashMap<DefId, CtorIdx>,
    eliminated_nullary_ctors: FxHashSet<DefId>,
    bound_closures: FxHashMap<DefId, TrackedClosure>,
    eliminated_closures: FxHashSet<CompuId>,
    binding_depth: FxHashMap<DefId, u32>,
}

pub(super) enum BjNode {
    Value(ValueId, Value),
    Stack(StackId, Stack),
    Computation(CompuId, Computation),
}

struct BjFrame {
    node: BjNode,
    position: usize,
    saved_ctors: Vec<(DefId, Option<CtorIdx>)>,
    saved_closures: Vec<(DefId, Option<TrackedClosure>)>,
    shadowed_defs: Vec<DefId>,
    arm_shadow_start: Option<(usize, usize, usize)>,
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
        self.advance(BjFrame {
            node,
            position: 0,
            saved_ctors: Vec::new(),
            saved_closures: Vec::new(),
            shadowed_defs: Vec::new(),
            arm_shadow_start: None,
        })
    }

    fn resume(&mut self, mut frame: BjFrame, child: EntityId) -> Step<Self> {
        frame.node.set_child(frame.position, child);
        frame.position += 1;
        self.advance(frame)
    }
}

impl BranchJoinFolder<'_> {
    fn advance(&mut self, mut frame: BjFrame) -> Step<Self> {
        if let Some(child) = frame.node.child(frame.position) {
            self.push_frame_bindings(&mut frame);
            return Step::Call { input: child, frame };
        }
        self.pop_frame_bindings(&mut frame);
        Step::Return(self.finish(frame.node))
    }

    fn snapshot_free_vars(&self, body: CompuId) -> Vec<(DefId, u32)> {
        let vars = Variables::analyze(&self.arena.inner, body.into());
        let Some(free) = vars.free_variables(body.into()) else {
            return Vec::new();
        };
        let mut defs: Vec<DefId> = free.iter().copied().collect();
        defs.sort_unstable();
        defs.dedup();
        defs.into_iter()
            .map(|def| (def, self.binding_depth.get(&def).copied().unwrap_or(0)))
            .collect()
    }

    fn closure_snapshot_valid(&self, tracked: &TrackedClosure) -> bool {
        tracked
            .free_snapshot
            .iter()
            .all(|&(def, depth)| self.binding_depth.get(&def).copied().unwrap_or(0) == depth)
    }

    fn shadow_def(&mut self, frame: &mut BjFrame, def: DefId) {
        let prev_ctor = self.nullary_ctors.remove(&def);
        frame.saved_ctors.push((def, prev_ctor));
        let prev_closure = self.bound_closures.remove(&def);
        frame.saved_closures.push((def, prev_closure));
        *self.binding_depth.entry(def).or_default() += 1;
        frame.shadowed_defs.push(def);
    }

    fn shadow_pattern(&mut self, frame: &mut BjFrame, pat: VPatId) {
        let defs = pat.vars(&self.arena.inner).0;
        for def in defs {
            self.shadow_def(frame, def);
        }
    }

    fn pop_shadows_to(&mut self, frame: &mut BjFrame, marks: (usize, usize, usize)) {
        let (ctor_mark, closure_mark, def_mark) = marks;
        while frame.shadowed_defs.len() > def_mark {
            let def = frame.shadowed_defs.pop().expect("balanced shadow depth");
            let entry = self.binding_depth.get_mut(&def).expect("tracked binding depth");
            *entry -= 1;
            if *entry == 0 {
                self.binding_depth.remove(&def);
            }
        }
        while frame.saved_closures.len() > closure_mark {
            let (def, prev) = frame.saved_closures.pop().expect("balanced closure save");
            match prev {
                | Some(closure) => {
                    self.bound_closures.insert(def, closure);
                }
                | None => {
                    self.bound_closures.remove(&def);
                }
            }
        }
        while frame.saved_ctors.len() > ctor_mark {
            let (def, prev) = frame.saved_ctors.pop().expect("balanced ctor save");
            match prev {
                | Some(ctor) => {
                    self.nullary_ctors.insert(def, ctor);
                }
                | None => {
                    self.nullary_ctors.remove(&def);
                }
            }
        }
    }

    fn pop_frame_bindings(&mut self, frame: &mut BjFrame) {
        frame.arm_shadow_start = None;
        self.pop_shadows_to(frame, (0, 0, 0));
    }

    fn push_frame_bindings(&mut self, frame: &mut BjFrame) {
        let position = frame.position;
        match &frame.node {
            // Track `let x = +C(()) in tail` and `let g = { • -> body } in tail` while visiting
            // `tail`, shadowing both nullary constructors and closures under every binder.
            | BjNode::Computation(id, Computation::LetValue(Let { binder, bindee, .. }))
                if position == 1 =>
            {
                let id = *id;
                let binder = *binder;
                let bindee = *bindee;
                if let ValuePattern::Var(def) = self.arena.inner.vpats[&binder] {
                    let tracked_ctor = match &self.arena.inner.values[&bindee] {
                        | Value::Ctor(Ctor(ctor, payload))
                            if matches!(self.arena.inner.values[payload], Value::Triv(_)) =>
                        {
                            Some(ctor.clone())
                        }
                        | _ => None,
                    };
                    let tracked_closure = match &self.arena.inner.values[&bindee] {
                        | Value::Ext(ValueExt::Closure(Closure { body, .. }))
                            if self.arena.inner.builtin_functions.get(bindee).is_none() =>
                        {
                            let body = *body;
                            let free_snapshot = self.snapshot_free_vars(body);
                            Some(TrackedClosure { source_let: id, body, free_snapshot })
                        }
                        | _ => None,
                    };
                    self.shadow_def(frame, def);
                    if let Some(ctor) = tracked_ctor {
                        self.nullary_ctors.insert(def, ctor);
                    }
                    if let Some(closure) = tracked_closure {
                        self.bound_closures.insert(def, closure);
                    }
                } else {
                    self.shadow_pattern(frame, binder);
                }
            }
            | BjNode::Computation(_, Computation::LetArg(Let { binder: Cons(binder, _), .. }))
                if position == 1 =>
            {
                self.shadow_pattern(frame, *binder)
            }
            | BjNode::Computation(_, Computation::ProductMatch(SProductMatch { binder, .. }))
                if position == 1 =>
            {
                self.shadow_pattern(frame, *binder);
            }
            | BjNode::Computation(_, Computation::Memory(MemoryStep::Load { result, .. }))
                if position == 1 =>
            {
                self.shadow_pattern(frame, *result);
            }
            | BjNode::Computation(_, Computation::Ext(CompuExt::Fix(SFix { param, .. })))
                if position == 1 =>
            {
                self.shadow_def(frame, *param);
            }
            | BjNode::Computation(
                _,
                Computation::Ext(CompuExt::LetProc(LetProc { procedure, recursive, .. })),
            ) if (position == 0 && *recursive) || (position == 1 && !*recursive) => {
                self.shadow_def(frame, *procedure);
            }
            | BjNode::Computation(_, Computation::CoprodMatch(SCoprodMatch { arms, .. }))
                if position >= 1 =>
            {
                let binder = arms[position - 1].binder;
                if let Some(marks) = frame.arm_shadow_start.take() {
                    self.pop_shadows_to(frame, marks);
                }
                let marks = (
                    frame.saved_ctors.len(),
                    frame.saved_closures.len(),
                    frame.shadowed_defs.len(),
                );
                frame.arm_shadow_start = Some(marks);
                self.shadow_pattern(frame, binder);
            }
            | BjNode::Stack(_, Stack::Ext(StackExt::Kont(Kont { binder, .. }))) if position == 0 => {
                self.shadow_pattern(frame, *binder);
            }
            | _ => {}
        }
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
        if let Computation::LetValue(Let { binder, bindee, tail }) = compu {
            let eliminated_ctor = matches!(
                self.arena.inner.vpats[&binder],
                ValuePattern::Var(def) if self.eliminated_nullary_ctors.remove(&def)
            );
            let eliminated_closure = self.eliminated_closures.remove(&id);
            if (eliminated_ctor || eliminated_closure)
                && let ValuePattern::Var(def) = self.arena.inner.vpats[&binder]
                && !mentions_def(&self.arena.inner, tail.into(), def)
            {
                return tail;
            }
            self.arena.inner.compus.replace_existing(id, Let { binder, bindee, tail }.into());
            return id;
        }
        if let Computation::LetStack(Let { binder: StackVar, bindee, tail }) = compu {
            if let Stack::Ext(StackExt::Kont(Kont { binder: kont_pat, body: kont_body })) =
                self.arena.inner.stacks[&bindee]
            {
                let mut leading_tail_procs = Vec::new();
                let mut inner_tail = tail;
                if self.fragment == SpsFragment::Full {
                    while let Computation::Ext(CompuExt::LetProc(LetProc { tail: next, .. })) =
                        self.arena.inner.compus[&inner_tail]
                    {
                        leading_tail_procs.push(inner_tail);
                        inner_tail = next;
                    }
                }
                if matches!(
                    self.arena.inner.compus[&inner_tail],
                    Computation::Compare(_) | Computation::CoprodMatch(_)
                ) && let Some(rewritten) = self
                    .try_case_of_join(id, kont_pat, kont_body, inner_tail)
                    .or_else(|| self.try_force_of_join(id, kont_pat, kont_body, inner_tail))
                    .or_else(|| self.try_projection_of_join(id, kont_pat, kont_body, inner_tail))
                    .or_else(|| self.try_plain_join(id, kont_pat, kont_body, inner_tail))
                {
                    let site = self.arena.admin.term_site(id);
                    self.arena.admin.remark(site, Rule::BranchesJoined);
                    return wrap_let_procs(&mut self.arena.inner, leading_tail_procs, rewritten);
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
        let CaseOfJoin { leading_procs, arms: kont_arms } =
            match_case_of_join(&self.arena.inner, kont_pat, kont_body)?;
        let branch_arms = branch_arm_tails(&self.arena.inner, branch)?;

        let mut direct_leaves: Vec<Option<(usize, DirectCtorLeaf, usize)>> =
            Vec::with_capacity(branch_arms.len());
        let mut direct_hits = vec![0usize; kont_arms.len()];
        let mut direct_count = 0usize;
        let mut non_direct_arms = Vec::new();

        for (arm_index, &arm_tail) in branch_arms.iter().enumerate() {
            if let Some(leaf) =
                match_direct_ctor_return(&self.arena.inner, &self.nullary_ctors, arm_tail)
                && let Some(idx) = kont_arms.iter().position(|arm| arm.ctor.idx == leaf.ctor_idx)
                && kont_arms[idx].accepts_leaf(&self.arena.inner, &leaf)
            {
                direct_hits[idx] += 1;
                direct_leaves.push(Some((arm_index, leaf, idx)));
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
        let non_direct = if let Some(&(arm_index, arm_tail)) = non_direct_arms.first() {
            let placement = classify_non_direct_arm(&self.arena.inner, self.fragment, arm_tail)?;
            if !matches!(placement, NonDirectPlacement::SingleDirectReturn(_, _)) {
                if !leading_procs.is_empty() {
                    return None;
                }
                for (idx, kont_arm) in kont_arms.iter().enumerate() {
                    if direct_hits[idx] > 0
                        && free_capture_count(&self.arena.inner, kont_arm)
                            > MAX_CROSS_CLOSURE_CAPTURES
                    {
                        return None;
                    }
                }
            }
            Some(NonDirectArm { arm_index, arm_tail, placement })
        } else {
            None
        };

        let has_non_direct = non_direct.is_some();
        let site = self.arena.admin.term_site(let_stack_id);
        let mut arm_procs: Vec<Option<FactoredArm>> = Vec::with_capacity(kont_arms.len());
        for (idx, kont_arm) in kont_arms.iter().enumerate() {
            // Arms hit by two or more direct leaves, or by both a direct leaf and a residual
            // dispatch consumer, factor into a shared `LetProc`. Arms hit by exactly one direct
            // leaf with no dispatch consumer inline directly at that leaf.
            let needs_proc = direct_hits[idx] >= 2 || (has_non_direct && direct_hits[idx] >= 1);
            if !needs_proc {
                arm_procs.push(None);
                continue;
            }
            let procedure = self.arena.admin.alloc_def(VarName::new("join_arm"));
            let body = if kont_arm.zero_arg {
                kont_arm.tail
            } else {
                let s = StackVar.build(self.arena, site);
                Let { binder: Cons(kont_arm.pay_pat, StackVar), bindee: s, tail: kont_arm.tail }
                    .build(self.arena, site)
            };
            let protocol =
                if kont_arm.zero_arg {
                    None
                } else {
                    self.arena.inner.pattern_protocols.get(kont_arm.pay_pat).cloned().map(|p| {
                        StackProtocol::Argument(Box::new(p), Box::new(StackProtocol::Unknown))
                    })
                };
            arm_procs.push(Some(FactoredArm {
                procedure,
                body,
                zero_arg: kont_arm.zero_arg,
                protocol,
            }));
        }

        for (arm_index, leaf, idx) in direct_leaves.into_iter().flatten() {
            if let Some(def) = leaf.nullary_source {
                self.eliminated_nullary_ctors.insert(def);
            }
            if let Some(factored) = &arm_procs[idx] {
                let arg = if factored.zero_arg {
                    None
                } else {
                    Some(leaf.payload.expect("payload checked"))
                };
                let site = self.arena.admin.term_site(leaf.ret_compu);
                let call =
                    build_call_proc(self.arena, self.fragment, factored.procedure, arg, site);
                self.arena.inner.compus.replace_existing(leaf.ret_compu, call);
            } else {
                let kont_arm = &kont_arms[idx];
                if kont_arm.zero_arg {
                    replace_direct_leaf_tail(
                        &mut self.arena.inner,
                        branch,
                        arm_index,
                        leaf.parent_compu,
                        kont_arm.tail,
                    );
                } else {
                    let payload = leaf.payload.expect("payload checked");
                    let bind =
                        Let { binder: kont_arm.pay_pat, bindee: payload, tail: kont_arm.tail }
                            .into();
                    self.arena.inner.compus.replace_existing(leaf.ret_compu, bind);
                }
            }
        }

        if let Some(non_direct) = non_direct {
            let sites = JoinSites::new(self.arena, let_stack_id);
            self.install_non_direct_dispatch(
                branch, non_direct, kont_pat, &kont_arms, &arm_procs, sites,
            );
        }

        let mut wrapped = guard_branch(self.arena, self.fragment, branch, site);
        for factored in arm_procs.into_iter().rev().flatten() {
            let let_proc = LetProc {
                procedure: factored.procedure,
                recursive: false,
                stack: StackVar,
                body: factored.body,
                tail: wrapped,
            }
            .build(self.arena, site);
            if let Some(protocol) = factored.protocol {
                self.arena.inner.compu_protocols.insert_new(let_proc, protocol);
            }
            wrapped = let_proc;
        }
        wrapped = wrap_let_procs(&mut self.arena.inner, leading_procs, wrapped);
        Some(wrapped)
    }

    fn install_non_direct_dispatch(
        &mut self, branch: CompuId, non_direct: NonDirectArm, kont_pat: VPatId,
        kont_arms: &[KontCtorArm], arm_procs: &[Option<FactoredArm>], sites: JoinSites,
    ) {
        let NonDirectArm { arm_index, arm_tail, placement } = non_direct;
        match placement {
            | NonDirectPlacement::SingleDirectReturn(ret_compu, scrut) => {
                let dispatch = build_dispatch_match(
                    self.arena,
                    self.fragment,
                    scrut,
                    kont_arms,
                    arm_procs,
                    sites,
                );
                self.arena.inner.compus.replace_existing(ret_compu, dispatch);
                self.arena.admin.set_site(ret_compu, sites.body);
            }
            | NonDirectPlacement::SingleBareConsumer => {
                let dispatch_kont = build_dispatch_kont(
                    self.arena,
                    self.fragment,
                    kont_pat,
                    kont_arms,
                    arm_procs,
                    sites,
                );
                replace_single_bare_ambient(self.arena, arm_tail, dispatch_kont);
            }
            | NonDirectPlacement::LeadingAmbientGuard => {
                let dispatch_kont = build_dispatch_kont(
                    self.arena,
                    self.fragment,
                    kont_pat,
                    kont_arms,
                    arm_procs,
                    sites,
                );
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
                let dispatch_kont = build_dispatch_kont(
                    self.arena,
                    self.fragment,
                    kont_pat,
                    kont_arms,
                    arm_procs,
                    sites,
                );
                let wrapped = Let { binder: StackVar, bindee: dispatch_kont, tail: arm_tail }
                    .build(self.arena, sites.join);
                set_branch_arm_tail(&mut self.arena.inner, branch, arm_index, wrapped);
            }
        }
    }

    fn try_force_of_join(
        &mut self, let_stack_id: CompuId, kont_pat: VPatId, kont_body: CompuId, branch: CompuId,
    ) -> Option<CompuId> {
        let hoisted = match_force_of_join(&self.arena.inner, self.fragment, kont_pat, kont_body)?;
        let branch_arms = branch_arm_tails(&self.arena.inner, branch)?;

        let mut direct_leaves: Vec<(usize, DirectClosureLeaf)> = Vec::new();
        let mut non_direct_arms = Vec::new();
        for (arm_index, &arm_tail) in branch_arms.iter().enumerate() {
            if let Some(leaf) = match_direct_closure_return(self, arm_tail) {
                direct_leaves.push((arm_index, leaf));
            } else if arm_uses_ambient(&self.arena.inner, arm_tail) {
                non_direct_arms.push((arm_index, arm_tail));
            }
        }
        if direct_leaves.is_empty() || non_direct_arms.len() > 1 {
            return None;
        }

        let non_direct = if let Some(&(arm_index, arm_tail)) = non_direct_arms.first() {
            let placement = classify_non_direct_arm(&self.arena.inner, self.fragment, arm_tail)?;
            Some(NonDirectArm { arm_index, arm_tail, placement })
        } else {
            None
        };

        // When every ambient-using arm returns a codata `CoCase` closure and the hoisted stack
        // pushes a destructor tag that all of them implement, contract the tag push and `CoCase`
        // together so CoCase-of-Join finishes even without a subsequent `normalize`.
        let (final_hoisted, contracted_dtor) = if non_direct.is_none() {
            try_cocase_contraction(&self.arena.inner, &hoisted, &direct_leaves)
                .unwrap_or((hoisted, None))
        } else {
            (hoisted, None)
        };

        let site = self.arena.admin.term_site(let_stack_id);
        for (arm_index, leaf) in direct_leaves {
            if let Some(source_let) = leaf.outer_source_let {
                self.eliminated_closures.insert(source_let);
            }
            let target_body = match &contracted_dtor {
                | Some(dtor) => {
                    let Computation::CoCase(SCoMatch { arms, .. }) =
                        &self.arena.inner.compus[&leaf.body]
                    else {
                        unreachable!("checked CoCase arm")
                    };
                    arms.iter()
                        .find(|arm| arm.dtor.0 == *dtor)
                        .expect("checked CoCase destructor")
                        .tail
                }
                | None => leaf.body,
            };
            let copied = self.arena.freshen_compu(target_body, &HashMap::new());
            replace_direct_leaf_tail(
                &mut self.arena.inner,
                branch,
                arm_index,
                leaf.parent_compu,
                copied,
            );
            if let Some(local) = leaf.local_source_let {
                splice_dead_local_closure(&mut self.arena.inner, branch, arm_index, local);
            }
        }

        if let Some(non_direct) = non_direct {
            let sites = JoinSites::new(self.arena, let_stack_id);
            self.install_force_non_direct(branch, non_direct, kont_pat, sites);
        }

        Some(wrap_hoisted_stack(self.arena, final_hoisted, branch, site))
    }

    fn install_force_non_direct(
        &mut self, branch: CompuId, non_direct: NonDirectArm, kont_pat: VPatId, sites: JoinSites,
    ) {
        let NonDirectArm { arm_index, arm_tail, placement } = non_direct;
        match placement {
            | NonDirectPlacement::SingleDirectReturn(ret_compu, thunk) => {
                let stack = StackVar.build(self.arena, sites.stack);
                self.arena.inner.compus.replace_existing(ret_compu, SForce { thunk, stack }.into());
                self.arena.admin.set_site(ret_compu, sites.user);
            }
            | NonDirectPlacement::SingleBareConsumer => {
                let force_kont = build_force_kont(self.arena, kont_pat, sites);
                replace_single_bare_ambient(self.arena, arm_tail, force_kont);
            }
            | NonDirectPlacement::LeadingAmbientGuard => {
                let force_kont = build_force_kont(self.arena, kont_pat, sites);
                let Computation::LetStack(Let { tail: inner, .. }) =
                    self.arena.inner.compus[&arm_tail]
                else {
                    unreachable!("classified as leading ambient guard")
                };
                self.arena.inner.compus.replace_existing(
                    arm_tail,
                    Let { binder: StackVar, bindee: force_kont, tail: inner }.into(),
                );
            }
            | NonDirectPlacement::FullWrap => {
                let force_kont = build_force_kont(self.arena, kont_pat, sites);
                let wrapped = Let { binder: StackVar, bindee: force_kont, tail: arm_tail }
                    .build(self.arena, sites.join);
                set_branch_arm_tail(&mut self.arena.inner, branch, arm_index, wrapped);
            }
        }
    }

    fn try_projection_of_join(
        &mut self, let_stack_id: CompuId, kont_pat: VPatId, kont_body: CompuId, branch: CompuId,
    ) -> Option<CompuId> {
        let ProjectionOfJoin { tuple_pat, pats, inner_body } =
            match_projection_of_join(&self.arena.inner, kont_pat, kont_body)?;
        let arity = pats.len();
        let branch_arms = branch_arm_tails(&self.arena.inner, branch)?;
        let mut returns = Vec::new();
        for &arm_tail in &branch_arms {
            if !arm_uses_ambient(&self.arena.inner, arm_tail) {
                continue;
            }
            returns.push(match_direct_tuple_return(&self.arena.inner, arm_tail, arity)?);
        }

        let site = self.arena.admin.term_site(let_stack_id);
        if returns.is_empty() {
            return Some(guard_branch(self.arena, self.fragment, branch, site));
        }

        let proto = projection_protocol(&mut self.arena.inner, tuple_pat, &pats);
        let join_def = self.arena.admin.alloc_def(VarName::new("join_proj"));
        let mut join_body = inner_body;
        for &pat in pats.iter().rev() {
            let s = StackVar.build(self.arena, site);
            join_body = Let { binder: Cons(pat, StackVar), bindee: s, tail: join_body }
                .build(self.arena, site);
        }

        for (ret_compu, items) in returns {
            let site = self.arena.admin.term_site(ret_compu);
            let call = build_call_proc_args(self.arena, self.fragment, join_def, &items, site);
            self.arena.inner.compus.replace_existing(ret_compu, call);
        }

        let guarded = guard_branch(self.arena, self.fragment, branch, site);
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

    fn try_plain_join(
        &mut self, let_stack_id: CompuId, kont_pat: VPatId, kont_body: CompuId, branch: CompuId,
    ) -> Option<CompuId> {
        let returns = collect_pure_ambient_returns(&self.arena.inner, branch)?;
        let site = self.arena.admin.term_site(let_stack_id);
        if returns.is_empty() {
            return Some(guard_branch(self.arena, self.fragment, branch, site));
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
            let site = self.arena.admin.term_site(ret_compu);
            let arg = if zero_arg { None } else { Some(ret_value) };
            let call = build_call_proc(self.arena, self.fragment, join_def, arg, site);
            self.arena.inner.compus.replace_existing(ret_compu, call);
        }

        let guarded = guard_branch(self.arena, self.fragment, branch, site);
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

struct FactoredArm {
    procedure: DefId,
    body: CompuId,
    zero_arg: bool,
    protocol: Option<StackProtocol>,
}

struct KontCtorArm {
    binder: VPatId,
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

/// The sites of `let • = (kont x -> …) in …` and of what the continuation does with its value,
/// for a branch that gets a continuation of its own.
#[derive(Clone, Copy)]
struct JoinSites {
    join: Option<crate::ir::TermId>,
    kont: Option<crate::ir::TermId>,
    /// What follows the procedures of the continuation: the `case` or call, or a stack let around it.
    body: Option<crate::ir::TermId>,
    /// The `case` or call, the value it takes, and its stack.
    user: Option<crate::ir::TermId>,
    value: Option<crate::ir::TermId>,
    stack: Option<crate::ir::TermId>,
}

impl JoinSites {
    fn new(arena: &SpsArena, join: CompuId) -> Self {
        let SpsArena { admin, inner } = arena;
        let Computation::LetStack(Let { bindee: kont, .. }) = inner.compus[&join] else {
            unreachable!("a join starts at a stack let")
        };
        let Stack::Ext(StackExt::Kont(Kont { body: mut user, .. })) = inner.stacks[&kont] else {
            unreachable!("the stack let of a join names a continuation")
        };
        while let Computation::Ext(CompuExt::LetProc(LetProc { tail, .. })) = inner.compus[&user] {
            user = tail;
        }
        let (body, mut stack) = (user, None);
        while let Computation::LetStack(Let { bindee, tail, .. }) = inner.compus[&user] {
            (user, stack) = (tail, Some(bindee));
        }
        let (value, stack) = match &inner.compus[&user] {
            | Computation::CoprodMatch(SCoprodMatch { scrut, .. }) => (*scrut, stack),
            | Computation::Ext(CompuExt::Force(SForce { thunk, stack })) => (*thunk, Some(*stack)),
            | _ => unreachable!("the continuation takes its value apart or calls it"),
        };
        Self {
            join: admin.term_site(join),
            kont: admin.term_site(kont),
            body: admin.term_site(body),
            user: admin.term_site(user),
            value: admin.term_site(value),
            stack: stack.and_then(|stack| admin.term_site(stack)),
        }
    }
}

struct CaseOfJoin {
    leading_procs: Vec<CompuId>,
    arms: Vec<KontCtorArm>,
}

struct DirectCtorLeaf {
    parent_compu: Option<CompuId>,
    ret_compu: CompuId,
    ctor_idx: usize,
    payload: Option<ValueId>,
    nullary_source: Option<DefId>,
}

struct NonDirectArm {
    arm_index: usize,
    arm_tail: CompuId,
    placement: NonDirectPlacement,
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
) -> Option<CaseOfJoin> {
    let ValuePattern::Var(z) = arena.vpats[&binder] else {
        return None;
    };
    let mut leading_procs = Vec::new();
    while let Computation::Ext(CompuExt::LetProc(LetProc { body, tail, .. })) =
        arena.compus[&cursor]
    {
        if mentions_def(arena, body.into(), z) {
            return None;
        }
        leading_procs.push(cursor);
        cursor = tail;
    }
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
            binder: arm.binder,
            ctor: ctor.clone(),
            pay_pat: *pay_pat,
            tail: arm.tail,
            zero_arg,
        });
    }
    Some(CaseOfJoin { leading_procs, arms: parsed })
}

fn match_direct_ctor_return(
    arena: &SpsInnerArena, nullary_ctors: &FxHashMap<DefId, CtorIdx>, mut compu: CompuId,
) -> Option<DirectCtorLeaf> {
    let mut local_nullary: Vec<(DefId, usize)> = Vec::new();
    let mut parent_compu = None;
    for _ in 0..MAX_PREFIX_STEPS {
        match arena.compus[&compu] {
            | Computation::LetValue(Let { binder, bindee, tail }) => {
                if let ValuePattern::Var(def) = arena.vpats[&binder]
                    && let Value::Ctor(Ctor(ctor, payload)) = &arena.values[&bindee]
                    && matches!(arena.values[payload], Value::Triv(_))
                {
                    local_nullary.push((def, ctor.idx));
                }
                parent_compu = Some(compu);
                compu = tail;
            }
            | Computation::ProductMatch(SProductMatch { body: tail, .. })
            | Computation::Memory(
                MemoryStep::Load { next: tail, .. } | MemoryStep::Store { next: tail, .. },
            ) => {
                parent_compu = Some(compu);
                compu = tail;
            }
            | Computation::Ext(CompuExt::Ret(SReturn { stack, value }))
                if matches!(arena.stacks[&stack], Stack::Var(StackVar)) =>
            {
                match &arena.values[&value] {
                    | Value::Ctor(Ctor(ctor, payload)) => {
                        return Some(DirectCtorLeaf {
                            parent_compu,
                            ret_compu: compu,
                            ctor_idx: ctor.idx,
                            payload: Some(*payload),
                            nullary_source: None,
                        });
                    }
                    | Value::Var(def) => {
                        if let Some(ctor_idx) = local_nullary
                            .iter()
                            .rev()
                            .find_map(|&(d, idx)| (d == *def).then_some(idx))
                        {
                            return Some(DirectCtorLeaf {
                                parent_compu,
                                ret_compu: compu,
                                ctor_idx,
                                payload: None,
                                nullary_source: None,
                            });
                        }
                        let ctor = nullary_ctors.get(def)?;
                        return Some(DirectCtorLeaf {
                            parent_compu,
                            ret_compu: compu,
                            ctor_idx: ctor.idx,
                            payload: None,
                            nullary_source: Some(*def),
                        });
                    }
                    | _ => return None,
                }
            }
            | _ => return None,
        }
    }
    None
}

fn replace_direct_leaf_tail(
    arena: &mut SpsInnerArena, branch: CompuId, arm_index: usize, parent_compu: Option<CompuId>,
    new_tail: CompuId,
) {
    let Some(parent) = parent_compu else {
        set_branch_arm_tail(arena, branch, arm_index, new_tail);
        return;
    };
    let mut compu = arena.compus[&parent].clone();
    match &mut compu {
        | Computation::LetValue(Let { tail, .. })
        | Computation::ProductMatch(SProductMatch { body: tail, .. })
        | Computation::Memory(
            MemoryStep::Load { next: tail, .. } | MemoryStep::Store { next: tail, .. },
        ) => *tail = new_tail,
        | _ => unreachable!("direct leaf parent is straight-line step"),
    }
    arena.compus.replace_existing(parent, compu);
}

fn wrap_let_procs(
    arena: &mut SpsInnerArena, leading_procs: Vec<CompuId>, mut tail: CompuId,
) -> CompuId {
    for lp_id in leading_procs.into_iter().rev() {
        let Computation::Ext(CompuExt::LetProc(mut lp)) = arena.compus[&lp_id].clone() else {
            unreachable!("leading proc must be LetProc")
        };
        lp.tail = tail;
        arena.compus.replace_existing(lp_id, lp.into());
        tail = lp_id;
    }
    tail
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
    arena: &SpsInnerArena, fragment: SpsFragment, arm_tail: CompuId,
) -> Option<NonDirectPlacement> {
    if let Some((ret_compu, value)) = match_single_direct_return(arena, arm_tail) {
        return Some(NonDirectPlacement::SingleDirectReturn(ret_compu, value));
    }
    if fragment == SpsFragment::Full {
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

/// The body of the continuation for another value. Its outermost node gets [`JoinSites::body`].
fn build_dispatch_match(
    arena: &mut SpsArena, fragment: SpsFragment, scrut: ValueId, kont_arms: &[KontCtorArm],
    arm_procs: &[Option<FactoredArm>], sites: JoinSites,
) -> Computation {
    let mut arms = Vec::with_capacity(kont_arms.len());
    for (kont_arm, proc_entry) in kont_arms.iter().zip(arm_procs) {
        let arm_site = arena.admin.pattern_site(kont_arm.binder);
        let pay_site = arena.admin.pattern_site(kont_arm.pay_pat);
        // The call takes the place of what the arm did.
        let site = arena.admin.term_site(kont_arm.tail);
        let (arm_binder, arm_tail) = match proc_entry {
            | Some(factored) => {
                if factored.zero_arg {
                    let hole: VPatId = Hole.build(arena, pay_site);
                    let pat: VPatId = Ctor(kont_arm.ctor.clone(), hole).build(arena, arm_site);
                    let call = build_call_proc(arena, fragment, factored.procedure, None, site)
                        .build(arena, site);
                    (pat, call)
                } else {
                    let pay_def = arena.variable_like(kont_arm.pay_pat, "payload");
                    let pay_pat: VPatId = pay_def.build(arena, pay_site);
                    if let Some(proto) =
                        arena.inner.pattern_protocols.get(kont_arm.pay_pat).cloned()
                    {
                        arena.inner.pattern_protocols.insert_new(pay_pat, proto);
                    }
                    let pat: VPatId = Ctor(kont_arm.ctor.clone(), pay_pat).build(arena, arm_site);
                    let pay_val: ValueId = pay_def.build(arena, site);
                    let call =
                        build_call_proc(arena, fragment, factored.procedure, Some(pay_val), site)
                            .build(arena, site);
                    (pat, call)
                }
            }
            | None => {
                let pat: VPatId =
                    Ctor(kont_arm.ctor.clone(), kont_arm.pay_pat).build(arena, arm_site);
                (pat, kont_arm.tail)
            }
        };
        arms.push(Matcher { binder: arm_binder, tail: arm_tail });
    }
    let matched = SCoprodMatch { scrut, arms };
    if fragment == SpsFragment::BranchJoin {
        let matched = matched.build(arena, sites.user);
        let amb = StackVar.build(arena, sites.stack);
        Let { binder: StackVar, bindee: amb, tail: matched }.into()
    } else {
        matched.into()
    }
}

fn build_dispatch_kont(
    arena: &mut SpsArena, fragment: SpsFragment, kont_pat: VPatId, kont_arms: &[KontCtorArm],
    arm_procs: &[Option<FactoredArm>], sites: JoinSites,
) -> StackId {
    let scrut_def = arena.variable_like(kont_pat, "dispatch");
    let binder: VPatId = scrut_def.build(arena, None);
    let scrut: ValueId = scrut_def.build(arena, sites.value);
    let body = build_dispatch_match(arena, fragment, scrut, kont_arms, arm_procs, sites)
        .build(arena, sites.body);
    Kont { binder, body }.build(arena, sites.kont)
}

fn guard_branch(
    arena: &mut SpsArena, fragment: SpsFragment, branch: CompuId, site: Option<crate::ir::TermId>,
) -> CompuId {
    if fragment == SpsFragment::BranchJoin {
        let amb = StackVar.build(arena, site);
        Let { binder: StackVar, bindee: amb, tail: branch }.build(arena, site)
    } else {
        branch
    }
}

enum HoistedStack {
    Single(StackId),
    FullChain(Vec<CompuId>),
}

struct DirectClosureLeaf {
    parent_compu: Option<CompuId>,
    body: CompuId,
    outer_source_let: Option<CompuId>,
    local_source_let: Option<LocalClosureLet>,
}

struct LocalClosureLet {
    parent_compu: Option<CompuId>,
    let_id: CompuId,
    def: DefId,
}

struct LocalClosureEntry {
    parent_compu: Option<CompuId>,
    let_id: CompuId,
    def: DefId,
    body: CompuId,
}

struct ProjectionOfJoin {
    tuple_pat: VPatId,
    pats: Vec<VPatId>,
    inner_body: CompuId,
}

fn match_force_of_join(
    arena: &SpsInnerArena, fragment: SpsFragment, kont_pat: VPatId, mut cursor: CompuId,
) -> Option<HoistedStack> {
    let ValuePattern::Var(z) = arena.vpats[&kont_pat] else {
        return None;
    };
    if fragment == SpsFragment::BranchJoin {
        while let Computation::LetStack(Let { bindee, tail, .. }) = arena.compus[&cursor] {
            if !matches!(arena.stacks[&bindee], Stack::Var(StackVar)) {
                return None;
            }
            cursor = tail;
        }
        let Computation::Ext(CompuExt::Force(SForce { thunk, stack })) = arena.compus[&cursor]
        else {
            return None;
        };
        if !matches!(arena.values[&thunk], Value::Var(v) if v == z)
            || mentions_def(arena, stack.into(), z)
        {
            return None;
        }
        return Some(HoistedStack::Single(stack));
    }

    let mut stack_lets = Vec::new();
    for _ in 0..=MAX_PREFIX_STEPS {
        match arena.compus[&cursor] {
            | Computation::LetStack(Let { binder: StackVar, bindee, tail }) => {
                if stack_lets.len() == MAX_PREFIX_STEPS
                    || crate::syntax::Stack::<Sps>::shape(arena, bindee)
                        != crate::fragment::FrameShape::Frame
                    || mentions_def(arena, bindee.into(), z)
                {
                    return None;
                }
                stack_lets.push(cursor);
                cursor = tail;
            }
            | Computation::Ext(CompuExt::Force(SForce { thunk, stack })) => {
                if !matches!(arena.values[&thunk], Value::Var(v) if v == z)
                    || !matches!(arena.stacks[&stack], Stack::Var(StackVar))
                {
                    return None;
                }
                return Some(HoistedStack::FullChain(stack_lets));
            }
            | _ => return None,
        }
    }
    None
}

fn match_direct_closure_return(
    folder: &BranchJoinFolder<'_>, mut compu: CompuId,
) -> Option<DirectClosureLeaf> {
    let arena = &folder.arena.inner;
    let mut local_closures: Vec<LocalClosureEntry> = Vec::new();
    let mut prefix_bound: Vec<DefId> = Vec::new();
    let mut parent_compu = None;

    for _ in 0..MAX_PREFIX_STEPS {
        match arena.compus[&compu] {
            | Computation::LetValue(Let { binder, bindee, tail }) => {
                let bound = binder.vars(arena).0;
                if let ValuePattern::Var(def) = arena.vpats[&binder]
                    && let Value::Ext(ValueExt::Closure(Closure { stack: StackVar, body })) =
                        arena.values[&bindee]
                    && arena.builtin_functions.get(bindee).is_none()
                {
                    local_closures.push(LocalClosureEntry {
                        parent_compu,
                        let_id: compu,
                        def,
                        body,
                    });
                }
                prefix_bound.extend(bound);
                parent_compu = Some(compu);
                compu = tail;
            }
            | Computation::ProductMatch(SProductMatch { binder, body: tail, .. }) => {
                prefix_bound.extend(binder.vars(arena).0);
                parent_compu = Some(compu);
                compu = tail;
            }
            | Computation::Memory(MemoryStep::Load { result, next: tail, .. }) => {
                prefix_bound.extend(result.vars(arena).0);
                parent_compu = Some(compu);
                compu = tail;
            }
            | Computation::Memory(MemoryStep::Store { next: tail, .. }) => {
                parent_compu = Some(compu);
                compu = tail;
            }
            | Computation::Ext(CompuExt::Ret(SReturn { stack, value }))
                if matches!(arena.stacks[&stack], Stack::Var(StackVar)) =>
            {
                return resolve_closure_return(
                    folder,
                    parent_compu,
                    compu,
                    value,
                    &local_closures,
                    &prefix_bound,
                );
            }
            | _ => return None,
        }
    }
    None
}

fn resolve_closure_return(
    folder: &BranchJoinFolder<'_>, parent_compu: Option<CompuId>, ret_compu: CompuId,
    value: ValueId, local_closures: &[LocalClosureEntry], prefix_bound: &[DefId],
) -> Option<DirectClosureLeaf> {
    let arena = &folder.arena.inner;
    match arena.values[&value] {
        | Value::Ext(ValueExt::Closure(Closure { stack: StackVar, body }))
            if arena.builtin_functions.get(value).is_none() =>
        {
            Some(DirectClosureLeaf {
                parent_compu,
                body,
                outer_source_let: None,
                local_source_let: None,
            })
        }
        | Value::Var(def) => {
            if prefix_bound.contains(&def) {
                let entry = local_closures.iter().rev().find(|entry| entry.def == def)?;
                if local_entry_shadowed(arena, entry, ret_compu) {
                    return None;
                }
                return Some(DirectClosureLeaf {
                    parent_compu,
                    body: entry.body,
                    outer_source_let: None,
                    local_source_let: Some(LocalClosureLet {
                        parent_compu: entry.parent_compu,
                        let_id: entry.let_id,
                        def: entry.def,
                    }),
                });
            }
            let tracked = folder.bound_closures.get(&def)?;
            if !folder.closure_snapshot_valid(tracked)
                || tracked.free_snapshot.iter().any(|(free, _)| prefix_bound.contains(free))
            {
                return None;
            }
            Some(DirectClosureLeaf {
                parent_compu,
                body: tracked.body,
                outer_source_let: Some(tracked.source_let),
                local_source_let: None,
            })
        }
        | _ => None,
    }
}

fn local_entry_shadowed(
    arena: &SpsInnerArena, entry: &LocalClosureEntry, ret_compu: CompuId,
) -> bool {
    let vars = Variables::analyze(arena, entry.body.into());
    let Some(free) = vars.free_variables(entry.body.into()) else {
        return true;
    };
    let Computation::LetValue(Let { mut tail, .. }) = arena.compus[&entry.let_id] else {
        return true;
    };
    while tail != ret_compu {
        let bound = match arena.compus[&tail] {
            | Computation::LetValue(Let { binder, tail: next, .. }) => {
                tail = next;
                binder.vars(arena).0
            }
            | Computation::ProductMatch(SProductMatch { binder, body: next, .. }) => {
                tail = next;
                binder.vars(arena).0
            }
            | Computation::Memory(MemoryStep::Load { result, next, .. }) => {
                tail = next;
                result.vars(arena).0
            }
            | Computation::Memory(MemoryStep::Store { next, .. }) => {
                tail = next;
                Vec::new()
            }
            | _ => return true,
        };
        if bound.iter().any(|b| free.iter().any(|f| f == b)) {
            return true;
        }
    }
    false
}

fn try_cocase_contraction(
    arena: &SpsInnerArena, hoisted: &HoistedStack, direct_leaves: &[(usize, DirectClosureLeaf)],
) -> Option<(HoistedStack, Option<DtorIdx>)> {
    let (dtor, rest_hoisted) = match hoisted {
        | HoistedStack::Single(stack) => {
            let Stack::Tag(Cons(dtor, rest)) = &arena.stacks[stack] else {
                return None;
            };
            (dtor.clone(), HoistedStack::Single(*rest))
        }
        | HoistedStack::FullChain(lets) => {
            let (&last, prefix) = lets.split_last()?;
            let Computation::LetStack(Let { bindee, .. }) = arena.compus[&last] else {
                return None;
            };
            let Stack::Tag(Cons(dtor, rest)) = &arena.stacks[&bindee] else {
                return None;
            };
            if !matches!(arena.stacks[rest], Stack::Var(StackVar)) {
                return None;
            }
            (dtor.clone(), HoistedStack::FullChain(prefix.to_vec()))
        }
    };
    let all_match = direct_leaves.iter().all(|(_, leaf)| {
        matches!(
            &arena.compus[&leaf.body],
            Computation::CoCase(SCoMatch { scrut, arms })
                if matches!(arena.stacks[scrut], Stack::Var(StackVar))
                    && arms.iter().any(|arm| arm.dtor.0 == dtor)
        )
    });
    all_match.then_some((rest_hoisted, Some(dtor)))
}

fn splice_dead_local_closure(
    arena: &mut SpsInnerArena, branch: CompuId, arm_index: usize, local: LocalClosureLet,
) {
    let Computation::LetValue(Let { tail, .. }) = arena.compus[&local.let_id] else {
        return;
    };
    if !mentions_def(arena, tail.into(), local.def) {
        replace_direct_leaf_tail(arena, branch, arm_index, local.parent_compu, tail);
    }
}

fn wrap_hoisted_stack(
    arena: &mut SpsArena, hoisted: HoistedStack, mut tail: CompuId, site: Option<crate::ir::TermId>,
) -> CompuId {
    match hoisted {
        | HoistedStack::Single(stack) => {
            Let { binder: StackVar, bindee: stack, tail }.build(arena, site)
        }
        | HoistedStack::FullChain(lets) => {
            for let_id in lets.into_iter().rev() {
                let Computation::LetStack(mut ls) = arena.inner.compus[&let_id].clone() else {
                    unreachable!("hoisted full-fragment prefix must be LetStack")
                };
                ls.tail = tail;
                arena.inner.compus.replace_existing(let_id, ls.into());
                tail = let_id;
            }
            tail
        }
    }
}

fn build_force_kont(arena: &mut SpsArena, kont_pat: VPatId, sites: JoinSites) -> StackId {
    let z_fresh = arena.variable_like(kont_pat, "force_fn");
    let binder: VPatId = z_fresh.build(arena, None);
    if let Some(proto) = arena.inner.pattern_protocols.get(kont_pat).cloned() {
        arena.inner.pattern_protocols.insert_new(binder, proto);
    }
    let thunk: ValueId = z_fresh.build(arena, sites.value);
    let stack = StackVar.build(arena, sites.stack);
    let body = SForce { thunk, stack }.build(arena, sites.user);
    Kont { binder, body }.build(arena, sites.kont)
}

fn match_projection_of_join(
    arena: &SpsInnerArena, kont_pat: VPatId, kont_body: CompuId,
) -> Option<ProjectionOfJoin> {
    match &arena.vpats[&kont_pat] {
        | ValuePattern::VCons(VCons { items, .. })
            if (1..=MAX_TUPLE_ARITY).contains(&items.len()) =>
        {
            Some(ProjectionOfJoin {
                tuple_pat: kont_pat,
                pats: items.clone(),
                inner_body: kont_body,
            })
        }
        | ValuePattern::Var(z) => {
            let z = *z;
            match arena.compus[&kont_body] {
                | Computation::ProductMatch(SProductMatch { scrut, binder, body })
                    if matches!(arena.values[&scrut], Value::Var(v) if v == z)
                        && !mentions_def(arena, body.into(), z) =>
                {
                    let ValuePattern::VCons(VCons { items, .. }) = &arena.vpats[&binder] else {
                        return None;
                    };
                    if !(1..=MAX_TUPLE_ARITY).contains(&items.len()) {
                        return None;
                    }
                    let tuple_pat = if arena.pattern_protocols.get(binder).is_some() {
                        binder
                    } else {
                        kont_pat
                    };
                    Some(ProjectionOfJoin { tuple_pat, pats: items.clone(), inner_body: body })
                }
                | Computation::LetValue(Let { binder, bindee, tail })
                    if matches!(arena.values[&bindee], Value::Var(v) if v == z)
                        && !mentions_def(arena, tail.into(), z) =>
                {
                    let ValuePattern::VCons(VCons { items, .. }) = &arena.vpats[&binder] else {
                        return None;
                    };
                    if !(1..=MAX_TUPLE_ARITY).contains(&items.len()) {
                        return None;
                    }
                    let tuple_pat = if arena.pattern_protocols.get(binder).is_some() {
                        binder
                    } else {
                        kont_pat
                    };
                    Some(ProjectionOfJoin { tuple_pat, pats: items.clone(), inner_body: tail })
                }
                | _ => None,
            }
        }
        | _ => None,
    }
}

fn match_direct_tuple_return(
    arena: &SpsInnerArena, mut compu: CompuId, expected_arity: usize,
) -> Option<(CompuId, Vec<ValueId>)> {
    for _ in 0..MAX_PREFIX_STEPS {
        match &arena.compus[&compu] {
            | Computation::LetValue(Let { tail, .. })
            | Computation::ProductMatch(SProductMatch { body: tail, .. })
            | Computation::Memory(
                MemoryStep::Load { next: tail, .. } | MemoryStep::Store { next: tail, .. },
            ) => compu = *tail,
            | Computation::Ext(CompuExt::Ret(SReturn { stack, value }))
                if matches!(arena.stacks[stack], Stack::Var(StackVar)) =>
            {
                let Value::VCons(VCons { items, .. }) = &arena.values[value] else {
                    return None;
                };
                if items.len() != expected_arity {
                    return None;
                }
                return Some((compu, items.clone()));
            }
            | _ => return None,
        }
    }
    None
}

fn projection_protocol(
    arena: &mut SpsInnerArena, tuple_pat: VPatId, pats: &[VPatId],
) -> Option<StackProtocol> {
    let tuple_fields = match arena.pattern_protocols.get(tuple_pat) {
        | Some(ValueProtocol::Product(fields)) if fields.len() == pats.len() => {
            Some(fields.clone())
        }
        | _ => None,
    };
    let mut proto = StackProtocol::Unknown;
    let mut any_known = false;
    for (idx, &pat) in pats.iter().enumerate().rev() {
        let existing = arena
            .pattern_protocols
            .get(pat)
            .cloned()
            .filter(|p| !matches!(p, ValueProtocol::Unknown));
        let field_proto = match (existing, tuple_fields.as_ref().map(|fields| &fields[idx])) {
            | (Some(p), _) => {
                any_known = true;
                p
            }
            | (None, Some(p)) if !matches!(p, ValueProtocol::Unknown) => {
                any_known = true;
                if arena.pattern_protocols.get(pat).is_none() {
                    arena.pattern_protocols.insert_new(pat, p.clone());
                }
                p.clone()
            }
            | _ => ValueProtocol::Unknown,
        };
        proto = StackProtocol::Argument(Box::new(field_proto), Box::new(proto));
    }
    any_known.then_some(proto)
}

fn build_call_proc(
    arena: &mut SpsArena, fragment: SpsFragment, procedure: DefId, arg: Option<ValueId>,
    site: Option<crate::ir::TermId>,
) -> Computation {
    match arg {
        | None => build_call_proc_args(arena, fragment, procedure, &[], site),
        | Some(value) => build_call_proc_args(arena, fragment, procedure, &[value], site),
    }
}

pub(super) fn build_call_proc_args(
    arena: &mut SpsArena, fragment: SpsFragment, procedure: DefId, args: &[ValueId],
    site: Option<crate::ir::TermId>,
) -> Computation {
    if args.is_empty() {
        let amb = StackVar.build(arena, site);
        return CallProc { procedure, stack: amb }.into();
    }
    if fragment == SpsFragment::Full {
        let amb = StackVar.build(arena, site);
        let mut compu: Computation = CallProc { procedure, stack: amb }.into();
        for &value in args {
            let frame_amb = StackVar.build(arena, site);
            let pushed = Cons(value, frame_amb).build(arena, site);
            let tail = compu.build(arena, site);
            compu = Let { binder: StackVar, bindee: pushed, tail }.into();
        }
        return compu;
    }
    let mut stack = StackVar.build(arena, site);
    for &value in args.iter().rev() {
        stack = Cons(value, stack).build(arena, site);
    }
    CallProc { procedure, stack }.into()
}

pub(super) fn is_discardable(arena: &SpsInnerArena, root: ValueId) -> bool {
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

pub(super) fn mentions_def(arena: &SpsInnerArena, root: EntityId, needle: DefId) -> bool {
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
    pub(super) fn child(&self, position: usize) -> Option<EntityId> {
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

    pub(super) fn set_child(&mut self, position: usize, child: EntityId) {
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

#[cfg(test)]
mod m2_tests {
    use super::*;
    use crate::{
        SpsLowConverter,
        high::{
            check::FragmentProgram,
            localize::Localizer,
            traverse::{Edge, Node, Occurrence, Traversal, Visitor},
        },
        low::syntax as low,
    };
    use zydeco_foundation::pass::CompilerPass;

    #[derive(Debug, Default, PartialEq, Eq)]
    struct HighCounts {
        procs: usize,
        calls: usize,
        closures: usize,
        konts: usize,
        cocases: usize,
    }

    impl Visitor<Sps> for HighCounts {
        fn enter(&mut self, node: Node<'_>, _: Edge, occ: Occurrence) {
            if occ != Occurrence::First {
                return;
            }
            match node {
                | Node::Value(_, Value::Ext(ValueExt::Closure(_))) => self.closures += 1,
                | Node::Stack(_, Stack::Ext(StackExt::Kont(_))) => self.konts += 1,
                | Node::Computation(_, Computation::Ext(CompuExt::LetProc(_))) => self.procs += 1,
                | Node::Computation(_, Computation::Ext(CompuExt::CallProc(_))) => self.calls += 1,
                | Node::Computation(_, Computation::CoCase(_)) => self.cocases += 1,
                | _ => {}
            }
        }
    }

    impl HighCounts {
        fn collect(program: &FragmentProgram) -> Self {
            let mut counts = Self::default();
            Traversal { arena: &program.as_program().arena().inner }
                .run(program.as_program().root().into(), &mut counts);
            counts
        }
    }

    struct Fix {
        arena: SpsArena,
    }

    impl Fix {
        fn new() -> Self {
            Self { arena: SpsArena::default() }
        }
        fn def(&mut self, name: &str) -> DefId {
            self.arena.admin.alloc_def(VarName::new(name))
        }
        fn amb(&mut self) -> StackId {
            StackVar.build(&mut self.arena, None)
        }
        fn var(&mut self, def: DefId) -> ValueId {
            def.build(&mut self.arena, None)
        }
        fn int(&mut self, n: i64) -> ValueId {
            Literal::Integer(IntegerLiteral::Int(n)).build(&mut self.arena, None)
        }
        fn ret(&mut self, value: ValueId) -> CompuId {
            let stack = self.amb();
            SReturn { stack, value }.build(&mut self.arena, None)
        }
        fn force(&mut self, thunk: ValueId, stack: StackId) -> CompuId {
            SForce { thunk, stack }.build(&mut self.arena, None)
        }
        fn closure(&mut self, body: CompuId) -> ValueId {
            Closure { stack: StackVar, body }.build(&mut self.arena, None)
        }
        fn bind(&mut self, def: DefId, bindee: ValueId, tail: CompuId) -> CompuId {
            let binder: VPatId = def.build(&mut self.arena, None);
            Let { binder, bindee, tail }.build(&mut self.arena, None)
        }
        fn let_arg(&mut self, def: DefId, tail: CompuId) -> CompuId {
            let binder: VPatId = def.build(&mut self.arena, None);
            let bindee = self.amb();
            Let { binder: Cons(binder, StackVar), bindee, tail }.build(&mut self.arena, None)
        }
        fn cmp(&mut self, lhs: ValueId, rhs: ValueId, wt: CompuId, wf: CompuId) -> CompuId {
            CompareBranch {
                operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
                operands: [lhs, rhs],
                when_true: wt,
                when_false: wf,
            }
            .build(&mut self.arena, None)
        }
        fn add(&mut self, lhs: ValueId, rhs: ValueId) -> ValueId {
            Primitive {
                operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Add),
                operands: [lhs, rhs],
            }
            .build(&mut self.arena, None)
        }
        fn run(self, root: CompuId, fragment: SpsFragment) -> (HighCounts, crate::SpsLowProgram) {
            let prog =
                FragmentProgram::try_new(SpsProgram::new(self.arena, root), fragment).unwrap();
            let opt = Localizer.run(prog).unwrap();
            opt.validate().unwrap();
            let counts = HighCounts::collect(&opt);
            let low = SpsLowConverter.run(opt).unwrap();
            (counts, low)
        }
    }

    #[test]
    fn force_of_join_cocase_contracts_in_branch_join_and_full() {
        let d_fst = DtorIdx { name: DtorName::new(".fst"), idx: 0 };
        let d_snd = DtorIdx { name: DtorName::new(".snd"), idx: 1 };
        for fragment in [SpsFragment::BranchJoin, SpsFragment::Full] {
            let mut f = Fix::new();
            let flag = f.def("flag");
            let obj = f.def("obj");
            let obj_val = f.var(obj);
            let kont_body = if fragment == SpsFragment::Full {
                let amb = f.amb();
                let call = f.force(obj_val, amb);
                let amb2 = f.amb();
                let tag = Cons(d_fst.clone(), amb2).build(&mut f.arena, None);
                Let { binder: StackVar, bindee: tag, tail: call }.build(&mut f.arena, None)
            } else {
                let amb = f.amb();
                let tag = Cons(d_fst.clone(), amb).build(&mut f.arena, None);
                f.force(obj_val, tag)
            };
            let obj_pat: VPatId = obj.build(&mut f.arena, None);
            let kont = Kont { binder: obj_pat, body: kont_body }.build(&mut f.arena, None);
            let mk_codata = |f: &mut Fix, a: i64, b: i64| {
                let va = f.int(a);
                let vb = f.int(b);
                let ta = f.ret(va);
                let tb = f.ret(vb);
                let scrut = f.amb();
                let cc = SCoMatch {
                    scrut,
                    arms: vec![
                        CoMatcher { dtor: Cons(d_fst.clone(), StackVar), tail: ta },
                        CoMatcher { dtor: Cons(d_snd.clone(), StackVar), tail: tb },
                    ],
                }
                .build(&mut f.arena, None);
                let cl = f.closure(cc);
                f.ret(cl)
            };
            let wt = mk_codata(&mut f, 11, 22);
            let wf = mk_codata(&mut f, 33, 44);
            let lhs = f.var(flag);
            let zero = f.int(0);
            let branch = f.cmp(lhs, zero, wt, wf);
            let guarded =
                Let { binder: StackVar, bindee: kont, tail: branch }.build(&mut f.arena, None);
            let root = f.let_arg(flag, guarded);
            let (hc, low) = f.run(root, fragment);
            assert_eq!(hc.closures, 0, "{fragment:?}: {hc:?}");
            assert_eq!(hc.konts, 0, "{fragment:?}: {hc:?}");
            assert_eq!(hc.cocases, 0, "{fragment:?}: {hc:?}");
            assert!(
                !low.arena()
                    .inner
                    .values
                    .iter()
                    .any(|(_, v)| matches!(v, low::Value::Ext(low::ValueExt::ClosurePackage(_))))
            );
        }
    }

    #[test]
    fn force_of_join_handles_hybrid_known_and_dynamic_arms() {
        // Hybrid known tracked closure + dynamic SingleDirectReturn -> 0 closures, 0 konts.
        for fragment in [SpsFragment::BranchJoin, SpsFragment::Full] {
            let mut f = Fix::new();
            let flag = f.def("flag");
            let dyn_fn = f.def("dyn_fn");
            let g = f.def("g");
            let z = f.def("z");
            let arg = f.int(7);
            let z_val = f.var(z);
            let kont_body = if fragment == SpsFragment::Full {
                let amb = f.amb();
                let call = f.force(z_val, amb);
                let amb2 = f.amb();
                let frame = Cons(arg, amb2).build(&mut f.arena, None);
                Let { binder: StackVar, bindee: frame, tail: call }.build(&mut f.arena, None)
            } else {
                let amb = f.amb();
                let stack = Cons(arg, amb).build(&mut f.arena, None);
                f.force(z_val, stack)
            };
            let z_pat: VPatId = z.build(&mut f.arena, None);
            let kont = Kont { binder: z_pat, body: kont_body }.build(&mut f.arena, None);
            let g_ref = f.var(g);
            let wt = f.ret(g_ref);
            let dyn_ref = f.var(dyn_fn);
            let wf = f.ret(dyn_ref);
            let lhs = f.var(flag);
            let zero = f.int(0);
            let branch = f.cmp(lhs, zero, wt, wf);
            let guarded =
                Let { binder: StackVar, bindee: kont, tail: branch }.build(&mut f.arena, None);
            let x = f.def("x");
            let x_val = f.var(x);
            let g_ret = f.ret(x_val);
            let g_body = f.let_arg(x, g_ret);
            let g_clos = f.closure(g_body);
            let with_g = f.bind(g, g_clos, guarded);
            let with_dyn = f.let_arg(dyn_fn, with_g);
            let root = f.let_arg(flag, with_dyn);
            let (hc, low) = f.run(root, fragment);
            assert_eq!(hc.closures, 0, "{fragment:?}: {hc:?}");
            assert_eq!(hc.konts, 0, "{fragment:?}: {hc:?}");
            assert!(
                !low.arena()
                    .inner
                    .values
                    .iter()
                    .any(|(_, v)| matches!(v, low::Value::Ext(low::ValueExt::ClosurePackage(_))))
            );
        }

        // Known literal closure + non-direct bare consumer / FullWrap -> 0 closures, 1 local kont.
        for fragment in [SpsFragment::BranchJoin, SpsFragment::Full] {
            let mut f = Fix::new();
            let flag = f.def("flag");
            let unk = f.def("unk");
            let z = f.def("z");
            let z_val = f.var(z);
            let arg = f.int(5);
            let kont_body = if fragment == SpsFragment::Full {
                let amb = f.amb();
                let call = f.force(z_val, amb);
                let amb2 = f.amb();
                let frame = Cons(arg, amb2).build(&mut f.arena, None);
                Let { binder: StackVar, bindee: frame, tail: call }.build(&mut f.arena, None)
            } else {
                let amb = f.amb();
                let stack = Cons(arg, amb).build(&mut f.arena, None);
                f.force(z_val, stack)
            };
            let z_pat: VPatId = z.build(&mut f.arena, None);
            let kont = Kont { binder: z_pat, body: kont_body }.build(&mut f.arena, None);
            let x = f.def("x");
            let x_val = f.var(x);
            let x_ret = f.ret(x_val);
            let clos_body = f.let_arg(x, x_ret);
            let clos = f.closure(clos_body);
            let wt = f.ret(clos);
            let unk_val = f.var(unk);
            let amb = f.amb();
            let wf = f.force(unk_val, amb);
            let lhs = f.var(flag);
            let zero = f.int(0);
            let branch = f.cmp(lhs, zero, wt, wf);
            let guarded =
                Let { binder: StackVar, bindee: kont, tail: branch }.build(&mut f.arena, None);
            let with_unk = f.let_arg(unk, guarded);
            let root = f.let_arg(flag, with_unk);
            let (hc, _) = f.run(root, fragment);
            assert_eq!(hc.closures, 0, "{fragment:?}: {hc:?}");
            assert_eq!(hc.konts, 1, "{fragment:?}: {hc:?}");
        }
    }

    #[test]
    fn force_of_join_declines_shadowed_free_var_and_two_non_direct_arms() {
        // Shadowed free variable prevents copying tracked closure `g`.
        let mut f = Fix::new();
        let flag = f.def("flag");
        let fallback = f.def("fallback");
        let c = f.def("c");
        let g = f.def("g");
        let z = f.def("z");
        let z_val = f.var(z);
        let amb = f.amb();
        let kont_body = f.force(z_val, amb);
        let z_pat: VPatId = z.build(&mut f.arena, None);
        let kont = Kont { binder: z_pat, body: kont_body }.build(&mut f.arena, None);
        let g_ref = f.var(g);
        let wt = f.ret(g_ref);
        let dynamic = f.var(fallback);
        let wf = f.ret(dynamic);
        let lhs = f.var(flag);
        let zero = f.int(0);
        let branch = f.cmp(lhs, zero, wt, wf);
        let guarded =
            Let { binder: StackVar, bindee: kont, tail: branch }.build(&mut f.arena, None);
        let ninety_nine = f.int(99);
        let inner_c = f.bind(c, ninety_nine, guarded);
        let c_ref = f.var(c);
        let g_body = f.ret(c_ref);
        let g_clos = f.closure(g_body);
        let with_g = f.bind(g, g_clos, inner_c);
        let ten = f.int(10);
        let with_c = f.bind(c, ten, with_g);
        let with_fallback = f.let_arg(fallback, with_c);
        let root = f.let_arg(flag, with_fallback);
        let (hc, low) = f.run(root, SpsFragment::BranchJoin);
        low.validate().unwrap();
        assert_eq!(hc.closures, 1, "shadowed free var must block copying g: {hc:?}");

        // Two non-direct arms decline Force-of-Join.
        let c_a = CtorIdx { name: CtorName::new("+A"), idx: 0 };
        let c_b = CtorIdx { name: CtorName::new("+B"), idx: 1 };
        let c_c = CtorIdx { name: CtorName::new("+C"), idx: 2 };
        let mut f = Fix::new();
        let scrut = f.def("scrut");
        let unk = f.def("unk");
        let z = f.def("z");
        let z_val = f.var(z);
        let amb = f.amb();
        let kont_body = f.force(z_val, amb);
        let z_pat: VPatId = z.build(&mut f.arena, None);
        let kont = Kont { binder: z_pat, body: kont_body }.build(&mut f.arena, None);
        let one = f.int(1);
        let known_body = f.ret(one);
        let known_clos = f.closure(known_body);
        let known = f.ret(known_clos);
        let u1 = f.var(unk);
        let a1 = f.amb();
        let nd1 = f.force(u1, a1);
        let u2 = f.var(unk);
        let a2 = f.amb();
        let nd2 = f.force(u2, a2);
        let mk_pat = |f: &mut Fix, c: CtorIdx| -> VPatId {
            let h: VPatId = Hole.build(&mut f.arena, None);
            Ctor(c, h).build(&mut f.arena, None)
        };
        let p_a = mk_pat(&mut f, c_a);
        let p_b = mk_pat(&mut f, c_b);
        let p_c = mk_pat(&mut f, c_c);
        let scrut_v = f.var(scrut);
        let branch = SCoprodMatch {
            scrut: scrut_v,
            arms: vec![
                Matcher { binder: p_a, tail: known },
                Matcher { binder: p_b, tail: nd1 },
                Matcher { binder: p_c, tail: nd2 },
            ],
        }
        .build(&mut f.arena, None);
        let guarded =
            Let { binder: StackVar, bindee: kont, tail: branch }.build(&mut f.arena, None);
        let with_unk = f.let_arg(unk, guarded);
        let root = f.let_arg(scrut, with_unk);
        let (hc, _) = f.run(root, SpsFragment::BranchJoin);
        assert_eq!(hc.closures, 1, "two non-direct arms must decline: {hc:?}");
        assert_eq!(hc.konts, 1, "{hc:?}");
    }

    #[test]
    fn force_of_join_inlines_and_drops_local_prefix_closure() {
        let mut f = Fix::new();
        let flag = f.def("flag");
        let dyn_fn = f.def("dyn_fn");
        let g = f.def("g");
        let z = f.def("z");
        let zv = f.var(z);
        let amb = f.amb();
        let kont_body = f.force(zv, amb);
        let zp: VPatId = z.build(&mut f.arena, None);
        let kont = Kont { binder: zp, body: kont_body }.build(&mut f.arena, None);
        let one = f.int(1);
        let gr = f.ret(one);
        let gc = f.closure(gr);
        let gv = f.var(g);
        let gr_ret = f.ret(gv);
        let wt = f.bind(g, gc, gr_ret);
        let dv = f.var(dyn_fn);
        let wf = f.ret(dv);
        let lhs = f.var(flag);
        let zero = f.int(0);
        let branch = f.cmp(lhs, zero, wt, wf);
        let guarded =
            Let { binder: StackVar, bindee: kont, tail: branch }.build(&mut f.arena, None);
        let with_dyn = f.let_arg(dyn_fn, guarded);
        let root = f.let_arg(flag, with_dyn);
        let (hc, _) = f.run(root, SpsFragment::BranchJoin);
        assert_eq!(hc.closures, 0, "local closure must inline and splice out: {hc:?}");
        assert_eq!(hc.konts, 0, "{hc:?}");
    }

    #[test]
    fn projection_of_join_patterns_protocols_and_declined_cases() {
        #[derive(Clone, Copy)]
        enum Kind {
            Direct,
            ProductMatch,
            LetValue,
        }
        let int_proto = ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int));
        for fragment in [SpsFragment::BranchJoin, SpsFragment::Full] {
            for kind in [Kind::Direct, Kind::ProductMatch, Kind::LetValue] {
                let mut f = Fix::new();
                let flag = f.def("flag");
                let a = f.def("a");
                let b = f.def("b");
                let av = f.var(a);
                let bv = f.var(b);
                let sum = f.add(av, bv);
                let inner = f.ret(sum);
                let ap: VPatId = a.build(&mut f.arena, None);
                let bp: VPatId = b.build(&mut f.arena, None);
                f.arena.inner.pattern_protocols.insert_new(ap, int_proto.clone());
                f.arena.inner.pattern_protocols.insert_new(bp, int_proto.clone());
                let pair_pat: VPatId = VCons::new(vec![ap, bp]).build(&mut f.arena, None);
                let (kont_pat, kont_body) = match kind {
                    | Kind::Direct => (pair_pat, inner),
                    | Kind::ProductMatch => {
                        let z = f.def("z");
                        let zp: VPatId = z.build(&mut f.arena, None);
                        let zv = f.var(z);
                        let pm = SProductMatch { scrut: zv, binder: pair_pat, body: inner }
                            .build(&mut f.arena, None);
                        (zp, pm)
                    }
                    | Kind::LetValue => {
                        let z = f.def("z");
                        let zp: VPatId = z.build(&mut f.arena, None);
                        let zv = f.var(z);
                        let lv = Let { binder: pair_pat, bindee: zv, tail: inner }
                            .build(&mut f.arena, None);
                        (zp, lv)
                    }
                };
                let kont = Kont { binder: kont_pat, body: kont_body }.build(&mut f.arena, None);
                let v1 = f.int(1);
                let v2 = f.int(2);
                let p1 = VCons::new(vec![v1, v2]).build(&mut f.arena, None);
                let v3 = f.int(3);
                let v4 = f.int(4);
                let p2 = VCons::new(vec![v3, v4]).build(&mut f.arena, None);
                let wt = f.ret(p1);
                let wf = f.ret(p2);
                let lhs = f.var(flag);
                let zero = f.int(0);
                let branch = f.cmp(lhs, zero, wt, wf);
                let guarded =
                    Let { binder: StackVar, bindee: kont, tail: branch }.build(&mut f.arena, None);
                let root = f.let_arg(flag, guarded);
                let prog =
                    FragmentProgram::try_new(SpsProgram::new(f.arena, root), fragment).unwrap();
                let opt = Localizer.run(prog).unwrap();
                opt.validate().unwrap();
                let hc = HighCounts::collect(&opt);
                assert_eq!(hc.procs, 1, "{fragment:?}: {hc:?}");
                assert_eq!(hc.calls, 2, "{fragment:?}: {hc:?}");
                assert_eq!(hc.konts, 0, "{fragment:?}: {hc:?}");
                assert!(opt.as_program().arena().inner.compu_protocols.iter().any(|(_, p)| {
                    matches!(
                        p,
                        StackProtocol::Argument(f1, rest)
                            if **f1 == int_proto
                                && matches!(
                                    rest.as_ref(),
                                    StackProtocol::Argument(f2, tail)
                                        if **f2 == int_proto && **tail == StackProtocol::Unknown
                                )
                    )
                }));
                let low = SpsLowConverter.run(opt).unwrap();
                assert!(
                    !low.arena()
                        .inner
                        .values
                        .iter()
                        .any(|(_, v)| matches!(v, low::Value::VCons(_))),
                    "{fragment:?}: tuple must be eliminated"
                );
            }
        }

        // Negative: mismatched tuple arity declines projection.
        let mut f = Fix::new();
        let flag = f.def("flag");
        let a = f.def("a");
        let b = f.def("b");
        let av = f.var(a);
        let inner = f.ret(av);
        let ap: VPatId = a.build(&mut f.arena, None);
        let bp: VPatId = b.build(&mut f.arena, None);
        let pair_pat: VPatId = VCons::new(vec![ap, bp]).build(&mut f.arena, None);
        let kont = Kont { binder: pair_pat, body: inner }.build(&mut f.arena, None);
        let v1 = f.int(1);
        let v2 = f.int(2);
        let p1 = VCons::new(vec![v1, v2]).build(&mut f.arena, None);
        let v3 = f.int(3);
        let v4 = f.int(4);
        let v5 = f.int(5);
        let p2 = VCons::new(vec![v3, v4, v5]).build(&mut f.arena, None);
        let wt = f.ret(p1);
        let wf = f.ret(p2);
        let lhs = f.var(flag);
        let zero = f.int(0);
        let branch = f.cmp(lhs, zero, wt, wf);
        let guarded =
            Let { binder: StackVar, bindee: kont, tail: branch }.build(&mut f.arena, None);
        let root = f.let_arg(flag, guarded);
        let (_, low) = f.run(root, SpsFragment::BranchJoin);
        assert!(low.arena().inner.values.iter().any(|(_, v)| matches!(v, low::Value::VCons(_))));

        // Negative: residual use of `z` declines projection.
        let mut f = Fix::new();
        let flag = f.def("flag");
        let z = f.def("z");
        let a = f.def("a");
        let b = f.def("b");
        let z_ret = f.var(z);
        let inner = f.ret(z_ret);
        let ap: VPatId = a.build(&mut f.arena, None);
        let bp: VPatId = b.build(&mut f.arena, None);
        let pair_pat: VPatId = VCons::new(vec![ap, bp]).build(&mut f.arena, None);
        let z_scrut = f.var(z);
        let pm = SProductMatch { scrut: z_scrut, binder: pair_pat, body: inner }
            .build(&mut f.arena, None);
        let zp: VPatId = z.build(&mut f.arena, None);
        let kont = Kont { binder: zp, body: pm }.build(&mut f.arena, None);
        let v1 = f.int(1);
        let v2 = f.int(2);
        let p1 = VCons::new(vec![v1, v2]).build(&mut f.arena, None);
        let v3 = f.int(3);
        let v4 = f.int(4);
        let p2 = VCons::new(vec![v3, v4]).build(&mut f.arena, None);
        let wt = f.ret(p1);
        let wf = f.ret(p2);
        let lhs = f.var(flag);
        let zero = f.int(0);
        let branch = f.cmp(lhs, zero, wt, wf);
        let guarded =
            Let { binder: StackVar, bindee: kont, tail: branch }.build(&mut f.arena, None);
        let root = f.let_arg(flag, guarded);
        let (_, low) = f.run(root, SpsFragment::BranchJoin);
        assert!(low.arena().inner.values.iter().any(|(_, v)| matches!(v, low::Value::VCons(_))));
    }
}
