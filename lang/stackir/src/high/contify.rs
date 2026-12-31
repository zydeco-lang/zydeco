//! Tail-recursive procedure contification and Case-of-Join factoring for high Stack IR.
//!
//! Turns trailing continuations on tail-recursive procedures (`p ! args :: (kont x -> M)`) into
//! second-class `LetProc` join points so closure conversion lowers them to intra-function local
//! labels rather than heap- or stack-allocated continuation frames.
//!
//! When `M` immediately matches a constructor on `x` (Case-of-Join), each constructor arm becomes
//! its own join procedure (0-arg when the payload binder binds no variables), letting direct
//! constructor-returning arms jump straight to their target without allocating the constructor or
//! running the intermediate `CoprodMatch`.

use super::{
    check::FragmentProgram,
    syntax::*,
    traverse::{EntityId, Traversal},
    variables::{Variables, Vars as _},
};
use crate::{
    SpsFragment,
    protocol::StackProtocol,
    remark::{Obstacle, Rule},
};
use std::{
    collections::{HashMap, HashSet},
    convert::Infallible,
};
use zydeco_foundation::{
    fold::{Explicit, Folder, Step},
    pass::CompilerPass,
};

const MAX_CONTIFIED_CLONES: usize = 8;
const MAX_CLONE_COMPU_NODES: usize = 24;

/// Turn trailing continuations on tail-recursive procedures into second-class join procedures.
pub struct Contifier;

impl CompilerPass<FragmentProgram> for Contifier {
    type Output = FragmentProgram;
    type Error = Infallible;

    fn run(&mut self, program: FragmentProgram) -> Result<Self::Output, Self::Error> {
        let fragment = program.fragment();
        if fragment == SpsFragment::Full {
            return Ok(program);
        }
        let (mut arena, mut root) = program.into_program().into_parts();
        root = contify_recursive_procs(&mut arena, root);
        Ok(FragmentProgram::from_pass(SpsProgram::new(arena, root), fragment))
    }
}

// ============================================================================
// Shared AST Inspection Helpers
// ============================================================================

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
            | super::traverse::Node::Value(_, Value::Var(d)) if *d == needle => return true,
            | super::traverse::Node::Computation(
                _,
                Computation::Ext(CompuExt::CallProc(CallProc { procedure, .. })),
            ) if *procedure == needle => return true,
            | _ => {
                for pos in 0.. {
                    let Some((child, _)) = node.child(pos) else { break };
                    work.push(child);
                }
            }
        }
    }
    false
}

struct CaseOfJoin<'a> {
    leading_procs: Vec<CompuId>,
    arms: &'a [Matcher<VPatId, CompuId>],
}

fn match_case_of_join<'a>(
    arena: &'a SpsInnerArena, binder: VPatId, body: CompuId,
) -> Option<CaseOfJoin<'a>> {
    let ValuePattern::Var(z) = arena.vpats[&binder] else {
        return None;
    };
    let mut leading_procs = Vec::new();
    let mut cursor = body;
    while let Computation::Ext(CompuExt::LetProc(LetProc {
        recursive: false,
        body: lp_body,
        tail: lp_tail,
        ..
    })) = arena.compus[&cursor]
    {
        if mentions_def(arena, lp_body.into(), z) {
            return None;
        }
        leading_procs.push(cursor);
        cursor = lp_tail;
    }
    if let Computation::LetStack(Let { bindee, tail, .. }) = arena.compus[&cursor] {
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
    let mut seen_tags = HashSet::new();
    for arm in arms {
        let ValuePattern::Ctor(Ctor(ctor, _)) = &arena.vpats[&arm.binder] else {
            return None;
        };
        if !seen_tags.insert(ctor.idx) || mentions_def(arena, arm.tail.into(), z) {
            return None;
        }
    }
    Some(CaseOfJoin { leading_procs, arms })
}

// ============================================================================
// Tail-Recursive LetProc Called With Trailing Kont
// ============================================================================

#[derive(Clone)]
enum CallPrefix {
    Plain(usize),
    CoCase(HashMap<usize, usize>),
}

#[derive(Clone)]
struct TailRecProc {
    binding: CompuId,
    procedure: DefId,
    prefix: CallPrefix,
    body: CompuId,
    external_calls: usize,
}

fn peel_let_arg_arity(arena: &SpsInnerArena, mut body: CompuId) -> (usize, CompuId) {
    let mut arity = 0usize;
    while arity < 16
        && let Computation::LetArg(Let { binder: Cons(_, StackVar), bindee, tail }) =
            arena.compus[&body]
        && matches!(arena.stacks[&bindee], Stack::Var(StackVar))
    {
        arity += 1;
        body = tail;
    }
    (arity, body)
}

/// The frames of a call that belong to `prefix`, the first outermost, and the stack below them.
fn match_prefix_stack(
    arena: &SpsInnerArena, stack: StackId, prefix: &CallPrefix,
) -> Option<(Vec<StackId>, StackId)> {
    let (mut frames, arity, mut cur) = match prefix {
        | CallPrefix::Plain(k) => (Vec::with_capacity(*k), *k, stack),
        | CallPrefix::CoCase(map) => {
            let Stack::Tag(Cons(dtor, rest)) = &arena.stacks[&stack] else {
                return None;
            };
            (vec![stack], *map.get(&dtor.idx)?, *rest)
        }
    };
    for _ in 0..arity {
        let Stack::Arg(Cons(_, rest)) = arena.stacks[&cur] else {
            return None;
        };
        frames.push(cur);
        cur = rest;
    }
    Some((frames, cur))
}

fn reachable_proc_calls(arena: &SpsInnerArena, root: CompuId) -> Vec<CallProc> {
    let mut calls = Vec::new();
    let mut work: Vec<EntityId> = vec![root.into()];
    while let Some(entity) = work.pop() {
        if let EntityId::Computation(cid) = entity
            && let Computation::Ext(CompuExt::CallProc(call)) = &arena.compus[&cid]
        {
            calls.push(call.clone());
        }
        let node = entity.node(arena);
        for pos in 0.. {
            let Some((child, _)) = node.child(pos) else { break };
            work.push(child);
        }
    }
    calls
}

fn count_reachable_proc_calls(arena: &SpsInnerArena, root: CompuId) -> HashMap<DefId, usize> {
    let mut total_calls: HashMap<DefId, usize> = HashMap::new();
    for call in reachable_proc_calls(arena, root) {
        *total_calls.entry(call.procedure).or_default() += 1;
    }
    total_calls
}

fn contify_recursive_procs(arena: &mut SpsArena, root: CompuId) -> CompuId {
    let candidates = collect_tail_rec_candidates(arena, root);
    if candidates.is_empty() {
        return root;
    }
    let mut folder = RecContifyFolder {
        arena,
        candidates,
        active_proc_bodies: HashSet::new(),
        clones_remaining: MAX_CONTIFIED_CLONES,
    };
    let EntityId::Computation(new_root) = Explicit::run(&mut folder, root.into()) else {
        unreachable!("root remains a computation")
    };
    new_root
}

fn collect_tail_rec_candidates(
    SpsArena { admin, inner: arena }: &mut SpsArena, root: CompuId,
) -> HashMap<DefId, TailRecProc> {
    let mut variables = Variables::default();
    Traversal { arena }.run(root.into(), &mut variables);

    let total_calls = count_reachable_proc_calls(arena, root);

    let mut out = HashMap::new();
    let mut seen = HashSet::new();
    for (id, compu) in arena.compus.iter() {
        let Computation::Ext(CompuExt::LetProc(LetProc { procedure, recursive, body, .. })) =
            *compu
        else {
            continue;
        };
        if variables.free_variables(id.into()).is_none() {
            continue;
        }
        // Duplicated arms can reuse a DefId. A proof for one binding cannot justify
        // rewriting calls to another binding with a different set of exits.
        if !seen.insert(procedure) {
            out.remove(&procedure);
            continue;
        }
        if !recursive {
            continue;
        }
        let Some(exits) = TailRecBody::analyze(arena, procedure, body) else {
            admin.remark(admin.term_site(id), Obstacle::NotTailRecursive);
            continue;
        };
        let external_calls =
            total_calls.get(&procedure).copied().unwrap_or(0).saturating_sub(exits.self_calls);
        let small_closed_loop = exits.compu_count <= MAX_CLONE_COMPU_NODES
            && variables
                .free_variables(body.into())
                .is_some_and(|free| free.iter().all(|&def| def == procedure));
        if external_calls == 1 || ((2..=4).contains(&external_calls) && small_closed_loop) {
            out.insert(
                procedure,
                TailRecProc { binding: id, procedure, prefix: exits.prefix, body, external_calls },
            );
        } else if external_calls > 1 {
            admin.remark(admin.term_site(id), Obstacle::SeveralCalls);
        }
    }
    out
}

/// Every returning path must reach a direct return that the join rewrite can redirect.
/// A nested `Kont` saves the ambient stack, so even a call or return ending in `Kont`
/// can still resume the caller. Follow only tail transfers to this loop or its checked helpers.
struct TailRecBody {
    prefix: CallPrefix,
    self_calls: usize,
    compu_count: usize,
    returns: Vec<(CompuId, ValueId)>,
    /// The codata case and nested procedures, whose protocols end in the return of this body.
    protocol_nodes: Vec<CompuId>,
}

impl TailRecBody {
    fn analyze(arena: &SpsInnerArena, procedure: DefId, body: CompuId) -> Option<Self> {
        let (arity, core) = peel_let_arg_arity(arena, body);
        let mut protocol_nodes = Vec::new();
        let (prefix, mut work) = if arity > 0 {
            (CallPrefix::Plain(arity), vec![core])
        } else if let Computation::CoCase(SCoMatch { scrut, arms }) = &arena.compus[&core]
            && matches!(arena.stacks[scrut], Stack::Var(StackVar))
            && !arms.is_empty()
        {
            let mut arm_map = HashMap::with_capacity(arms.len());
            let mut roots = Vec::with_capacity(arms.len());
            for CoMatcher { dtor: Cons(dtor, StackVar), tail } in arms {
                let (arm_arity, arm_core) = peel_let_arg_arity(arena, *tail);
                if arm_map.insert(dtor.idx, arm_arity).is_some() {
                    return None;
                }
                roots.push(arm_core);
            }
            protocol_nodes.push(core);
            (CallPrefix::CoCase(arm_map), roots)
        } else {
            return None;
        };

        let mut self_calls = 0usize;
        let mut compu_count = 0usize;
        let mut returns = Vec::new();
        let mut inner_procs: HashMap<DefId, (usize, usize)> = HashMap::new();

        while let Some(cid) = work.pop() {
            compu_count += 1;
            match &arena.compus[&cid] {
                | Computation::Ext(CompuExt::LetProc(LetProc {
                    procedure: inner_p,
                    body: inner_body,
                    tail: inner_tail,
                    ..
                })) => {
                    if *inner_p == procedure || inner_procs.contains_key(inner_p) {
                        return None;
                    }
                    let (inner_arity, inner_core) = peel_let_arg_arity(arena, *inner_body);
                    inner_procs.insert(*inner_p, (inner_arity, 0));
                    protocol_nodes.push(cid);
                    work.push(*inner_tail);
                    work.push(inner_core);
                }
                | Computation::Ext(CompuExt::CallProc(CallProc { procedure: target, stack })) => {
                    if *target == procedure {
                        let (_, tail_stack) = match_prefix_stack(arena, *stack, &prefix)?;
                        if !matches!(arena.stacks[&tail_stack], Stack::Var(StackVar)) {
                            return None;
                        }
                        self_calls += 1;
                    } else if let Some((inner_arity, seen)) = inner_procs.get_mut(target) {
                        let mut cur = *stack;
                        for _ in 0..*inner_arity {
                            let Stack::Arg(Cons(_, rest)) = arena.stacks[&cur] else {
                                return None;
                            };
                            cur = rest;
                        }
                        if !matches!(arena.stacks[&cur], Stack::Var(StackVar)) {
                            return None;
                        }
                        *seen += 1;
                    } else {
                        return None;
                    }
                }
                | Computation::Ext(CompuExt::Ret(SReturn { stack, value }))
                    if matches!(arena.stacks[stack], Stack::Var(StackVar)) =>
                {
                    returns.push((cid, *value));
                }
                | Computation::LetValue(Let { tail, .. })
                | Computation::ProductMatch(SProductMatch { body: tail, .. })
                | Computation::Memory(
                    MemoryStep::Load { next: tail, .. } | MemoryStep::Store { next: tail, .. },
                ) => work.push(*tail),
                | Computation::LetStack(Let { bindee, tail, .. })
                    if matches!(arena.stacks[bindee], Stack::Var(StackVar)) =>
                {
                    work.push(*tail);
                }
                | Computation::Compare(CompareBranch { when_true, when_false, .. }) => {
                    work.push(*when_false);
                    work.push(*when_true);
                }
                | Computation::CoprodMatch(SCoprodMatch { arms, .. }) => {
                    work.extend(arms.iter().map(|arm| arm.tail));
                }
                | _ => return None,
            }
        }

        if returns.is_empty() {
            return None;
        }

        // Ensure `procedure` and any inner helper procedures do not also appear inside closures/konts.
        let calls = count_reachable_proc_calls(arena, body);
        if calls.get(&procedure).copied().unwrap_or(0) != self_calls
            || inner_procs
                .iter()
                .any(|(helper, &(_, seen))| calls.get(helper).copied().unwrap_or(0) != seen)
        {
            return None;
        }
        Some(Self { prefix, self_calls, compu_count, returns, protocol_nodes })
    }
}

enum RecNode {
    Value(ValueId, Value),
    Stack(StackId, Stack),
    Computation(CompuId, Computation),
}

struct RecContifyFolder<'a> {
    arena: &'a mut SpsArena,
    candidates: HashMap<DefId, TailRecProc>,
    active_proc_bodies: HashSet<DefId>,
    clones_remaining: usize,
}

struct RecFrame {
    node: RecNode,
    position: usize,
    pop_proc_body: Option<DefId>,
}

impl Folder for RecContifyFolder<'_> {
    type Input = EntityId;
    type Output = EntityId;
    type Frame = RecFrame;

    fn enter(&mut self, input: EntityId) -> Step<Self> {
        let node = match input {
            | EntityId::Pattern(id) => return Step::Return(id.into()),
            | EntityId::Value(id) => RecNode::Value(id, self.arena.inner.values[&id].clone()),
            | EntityId::Stack(id) => RecNode::Stack(id, self.arena.inner.stacks[&id].clone()),
            | EntityId::Computation(id) => {
                RecNode::Computation(id, self.arena.inner.compus[&id].clone())
            }
        };
        let pop_proc_body = match &node {
            | RecNode::Computation(
                _,
                Computation::Ext(CompuExt::LetProc(LetProc { procedure, recursive: true, .. })),
            ) => {
                self.active_proc_bodies.insert(*procedure);
                Some(*procedure)
            }
            | _ => None,
        };
        self.advance(RecFrame { node, position: 0, pop_proc_body })
    }

    fn resume(&mut self, mut frame: RecFrame, child: EntityId) -> Step<Self> {
        rec_set_child(&mut frame.node, frame.position, child);
        if frame.position == 0
            && let Some(p) = frame.pop_proc_body.take()
        {
            self.active_proc_bodies.remove(&p);
        }
        frame.position += 1;
        self.advance(frame)
    }
}

impl RecContifyFolder<'_> {
    fn advance(&mut self, mut frame: RecFrame) -> Step<Self> {
        if let Some(child) = rec_child(&frame.node, frame.position) {
            return Step::Call { input: child, frame };
        }
        if let Some(p) = frame.pop_proc_body.take() {
            self.active_proc_bodies.remove(&p);
        }
        Step::Return(self.finish(frame.node))
    }

    fn finish(&mut self, node: RecNode) -> EntityId {
        match node {
            | RecNode::Value(id, val) => {
                self.arena.inner.values.replace_existing(id, val);
                id.into()
            }
            | RecNode::Stack(id, st) => {
                self.arena.inner.stacks.replace_existing(id, st);
                id.into()
            }
            | RecNode::Computation(id, compu) => self.finish_compu(id, compu).into(),
        }
    }

    fn finish_compu(&mut self, id: CompuId, compu: Computation) -> CompuId {
        if let Computation::Ext(CompuExt::CallProc(CallProc { procedure, stack })) = compu {
            if !self.active_proc_bodies.contains(&procedure)
                && let Some(cand) = self.candidates.get(&procedure).cloned()
                && let Some(rewritten) = self.try_contify_call(&cand, stack, id)
            {
                return rewritten;
            }
            self.arena.inner.compus.replace_existing(id, CallProc { procedure, stack }.into());
            return id;
        }
        self.arena.inner.compus.replace_existing(id, compu);
        id
    }

    fn try_contify_call(
        &mut self, cand: &TailRecProc, stack: StackId, call: CompuId,
    ) -> Option<CompuId> {
        let site = self.arena.admin.term_site(call);
        let (frames, cur) = match_prefix_stack(&self.arena.inner, stack, &cand.prefix)?;
        let Stack::Ext(StackExt::Kont(Kont { binder: kont_pat, body: kont_body })) =
            self.arena.inner.stacks[&cur]
        else {
            self.arena.admin.remark(site, Obstacle::NoContinuation);
            return None;
        };
        if cand.external_calls > 1 && self.clones_remaining == 0 {
            return None;
        }

        let base_name = self.arena.admin.def_name(&cand.procedure);
        let p_local = self
            .arena
            .admin
            .alloc_renamed(cand.procedure, VarName::new(format!("{}_local", base_name.as_str())));

        // Nested bodies have already been visited. Check the fresh copy with the same
        // exit rules as the candidate and use exactly those returns for both rewrites.
        let cloned_body =
            self.arena.freshen_compu(cand.body, &HashMap::from([(cand.procedure, p_local)]));
        if let Stack::Tag(Cons(entry, _)) = &self.arena.inner.stacks[&stack] {
            let entry = entry.idx;
            self.keep_reached_arms(p_local, cloned_body, entry);
        }
        let exits = TailRecBody::analyze(&self.arena.inner, p_local, cloned_body)?;
        self.arena.admin.remark(site, Rule::ContinuationMoved);
        if cand.external_calls > 1 {
            self.clones_remaining -= 1;
        }

        // The copy runs on the stack below the continuation and passes its results to the join,
        // so its protocols can no longer end in a return.
        for id in exits.protocol_nodes {
            if let Some(protocol) = self.arena.inner.compu_protocols.get_mut(id) {
                *protocol = std::mem::take(protocol).with_unknown_rest();
            }
        }

        let continuation_site = self.arena.admin.term_site(cur);
        let ambient = StackVar.build(self.arena, continuation_site);
        let call_stack = frames.into_iter().rev().fold(ambient, |rest, frame| {
            let site = self.arena.admin.term_site(frame);
            match self.arena.inner.stacks[&frame].clone() {
                | Stack::Arg(Cons(value, _)) => Cons(value, rest).build(self.arena, site),
                | Stack::Tag(Cons(dtor, _)) => Cons(dtor, rest).build(self.arena, site),
                | Stack::Var(_) | Stack::Ext(_) => {
                    unreachable!("a prefix consists of a destructor and arguments")
                }
            }
        });
        let entry_call = CallProc { procedure: p_local, stack: call_stack }.build(self.arena, site);
        let local_lp = LetProc {
            procedure: p_local,
            recursive: true,
            stack: StackVar,
            body: cloned_body,
            tail: entry_call,
        }
        .build(self.arena, self.arena.admin.term_site(cand.binding));

        if let Some(wrapped) =
            self.try_contify_case_of_join(local_lp, &exits.returns, kont_pat, kont_body, site)
        {
            return Some(wrapped);
        }

        let zero_arg = kont_pat.vars(&self.arena.inner).0.is_empty()
            && exits.returns.iter().all(|&(_, value)| is_discardable(&self.arena.inner, value));
        let join_proc = self.arena.admin.alloc_def(VarName::new("join"));
        let join_proto = if zero_arg {
            None
        } else {
            self.arena
                .inner
                .pattern_protocols
                .get(kont_pat)
                .cloned()
                .map(|p| StackProtocol::Argument(Box::new(p), Box::new(StackProtocol::Unknown)))
        };
        let join_body = if zero_arg {
            kont_body
        } else {
            let s = StackVar.build(self.arena, site);
            Let { binder: Cons(kont_pat, StackVar), bindee: s, tail: kont_body }
                .build(self.arena, site)
        };
        for (ret_id, val) in exits.returns {
            let site = self.arena.admin.term_site(ret_id);
            let s = StackVar.build(self.arena, site);
            let call_stack = if zero_arg { s } else { Cons(val, s).build(self.arena, site) };
            self.arena.inner.compus.replace_existing(
                ret_id,
                CallProc { procedure: join_proc, stack: call_stack }.into(),
            );
        }
        let wrapped = LetProc {
            procedure: join_proc,
            recursive: false,
            stack: StackVar,
            body: join_body,
            tail: local_lp,
        }
        .build(self.arena, site);
        if let Some(proto) = join_proto {
            self.arena.inner.compu_protocols.insert_new(wrapped, proto);
        }
        Some(wrapped)
    }

    /// Keep only the arms of a copied loop that a call of `entry` reaches, directly or through the
    /// loop. The others may return another type than the continuation of that call takes.
    fn keep_reached_arms(&mut self, procedure: DefId, body: CompuId, entry: usize) {
        let arena = &mut self.arena.inner;
        let Computation::CoCase(SCoMatch { scrut, mut arms }) = arena.compus[&body].clone() else {
            unreachable!("only a codata case takes a destructor")
        };
        let mut reached = HashSet::from([entry]);
        let mut work = vec![entry];
        while let Some(idx) = work.pop() {
            for arm in arms.iter().filter(|arm| arm.dtor.0.idx == idx) {
                for call in reachable_proc_calls(arena, arm.tail) {
                    if call.procedure == procedure
                        && let Stack::Tag(Cons(dtor, _)) = &arena.stacks[&call.stack]
                        && reached.insert(dtor.idx)
                    {
                        work.push(dtor.idx);
                    }
                }
            }
        }
        arms.retain(|arm| reached.contains(&arm.dtor.0.idx));
        arena.compus.replace_existing(body, SCoMatch { scrut, arms }.into());
    }

    fn try_contify_case_of_join(
        &mut self, mut wrapped: CompuId, returns: &[(CompuId, ValueId)], kont_pat: VPatId,
        kont_body: CompuId, site: Option<crate::ir::TermId>,
    ) -> Option<CompuId> {
        let coj = match_case_of_join(&self.arena.inner, kont_pat, kont_body)?;
        let leading_procs = coj.leading_procs;
        let kont_arms: Vec<(CtorIdx, VPatId, CompuId, bool)> = coj
            .arms
            .iter()
            .map(|arm| {
                let ValuePattern::Ctor(Ctor(ctor, pay_pat)) =
                    self.arena.inner.vpats[&arm.binder].clone()
                else {
                    unreachable!()
                };
                let zero_arg = pay_pat.vars(&self.arena.inner).0.is_empty();
                (ctor, pay_pat, arm.tail, zero_arg)
            })
            .collect();
        let payload_ok = returns.iter().all(|&(_, val)| {
            let Value::Ctor(Ctor(c, pay)) = &self.arena.inner.values[&val] else {
                return false;
            };
            let Some(idx) = kont_arms.iter().position(|(kc, _, _, _)| kc.idx == c.idx) else {
                return false;
            };
            !kont_arms[idx].3 || is_discardable(&self.arena.inner, *pay)
        });
        if !payload_ok {
            return None;
        }
        let mut arm_procs = Vec::with_capacity(kont_arms.len());
        for (_, pay_pat, arm_tail, zero_arg) in &kont_arms {
            let proc_def = self.arena.admin.alloc_def(VarName::new("join_arm"));
            let body = if *zero_arg {
                *arm_tail
            } else {
                let s = StackVar.build(self.arena, site);
                Let { binder: Cons(*pay_pat, StackVar), bindee: s, tail: *arm_tail }
                    .build(self.arena, site)
            };
            let proto =
                if *zero_arg {
                    None
                } else {
                    self.arena.inner.pattern_protocols.get(*pay_pat).cloned().map(|p| {
                        StackProtocol::Argument(Box::new(p), Box::new(StackProtocol::Unknown))
                    })
                };
            arm_procs.push((proc_def, body, *zero_arg, proto));
        }
        for &(ret_id, val) in returns {
            let Value::Ctor(Ctor(c, pay)) = self.arena.inner.values[&val].clone() else {
                unreachable!()
            };
            let idx = kont_arms.iter().position(|(kc, _, _, _)| kc.idx == c.idx).unwrap();
            let (proc_def, _, zero_arg, _) = &arm_procs[idx];
            let site = self.arena.admin.term_site(ret_id);
            let s = StackVar.build(self.arena, site);
            let call_stack = if *zero_arg { s } else { Cons(pay, s).build(self.arena, site) };
            self.arena.inner.compus.replace_existing(
                ret_id,
                CallProc { procedure: *proc_def, stack: call_stack }.into(),
            );
        }
        for (proc_def, body, _, proto) in arm_procs.into_iter().rev() {
            wrapped = LetProc {
                procedure: proc_def,
                recursive: false,
                stack: StackVar,
                body,
                tail: wrapped,
            }
            .build(self.arena, site);
            if let Some(proto) = proto {
                self.arena.inner.compu_protocols.insert_new(wrapped, proto);
            }
        }
        for lp_id in leading_procs.into_iter().rev() {
            let Computation::Ext(CompuExt::LetProc(mut lp)) =
                self.arena.inner.compus[&lp_id].clone()
            else {
                unreachable!()
            };
            lp.tail = wrapped;
            self.arena.inner.compus.replace_existing(lp_id, lp.into());
            wrapped = lp_id;
        }
        Some(wrapped)
    }
}

fn rec_child(node: &RecNode, position: usize) -> Option<EntityId> {
    match node {
        | RecNode::Value(_, val) => match val {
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
        | RecNode::Stack(_, st) => match st {
            | Stack::Var(_) => None,
            | Stack::Arg(Cons(v, r)) => [(*v).into(), (*r).into()].get(position).copied(),
            | Stack::Tag(Cons(_, r)) => (position == 0).then_some((*r).into()),
            | Stack::Ext(StackExt::Kont(Kont { body, .. })) => {
                (position == 0).then_some((*body).into())
            }
        },
        | RecNode::Computation(_, c) => match c {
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
            | Computation::ProductMatch(SProductMatch { scrut, body, .. }) => {
                [(*scrut).into(), (*body).into()].get(position).copied()
            }
            | Computation::Compare(CompareBranch { operands, when_true, when_false, .. }) => {
                [operands[0].into(), operands[1].into(), (*when_true).into(), (*when_false).into()]
                    .get(position)
                    .copied()
            }
            | Computation::CoprodMatch(SCoprodMatch { scrut, arms }) => {
                if position == 0 {
                    Some((*scrut).into())
                } else {
                    arms.get(position - 1).map(|arm| arm.tail.into())
                }
            }
            | Computation::LetValue(Let { bindee, tail, .. }) => {
                [(*bindee).into(), (*tail).into()].get(position).copied()
            }
            | Computation::LetArg(Let { bindee, tail, .. })
            | Computation::LetStack(Let { bindee, tail, .. }) => {
                [(*bindee).into(), (*tail).into()].get(position).copied()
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

fn rec_set_child(node: &mut RecNode, position: usize, child: EntityId) {
    match node {
        | RecNode::Value(_, val) => match (val, child) {
            | (Value::Ext(ValueExt::Closure(Closure { body, .. })), EntityId::Computation(c)) => {
                *body = c
            }
            | (Value::Ctor(Ctor(_, body)), EntityId::Value(v)) => *body = v,
            | (Value::VCons(VCons { items, .. }), EntityId::Value(v)) => items[position] = v,
            | (Value::Primitive(Primitive { operands, .. }), EntityId::Value(v)) => {
                operands[position] = v
            }
            | (Value::AddrOffset(AddrOffset { base, displacement }), EntityId::Value(v)) => {
                if position == 0 {
                    *base = v;
                } else {
                    *displacement = v;
                }
            }
            | _ => unreachable!("mismatched rec value child"),
        },
        | RecNode::Stack(_, st) => match (st, child) {
            | (Stack::Arg(Cons(v, _)), EntityId::Value(id)) if position == 0 => *v = id,
            | (Stack::Arg(Cons(_, r)) | Stack::Tag(Cons(_, r)), EntityId::Stack(id)) => *r = id,
            | (Stack::Ext(StackExt::Kont(Kont { body, .. })), EntityId::Computation(c)) => {
                *body = c
            }
            | _ => unreachable!("mismatched rec stack child"),
        },
        | RecNode::Computation(_, c) => rec_set_compu_child(c, position, child),
    }
}

fn rec_set_compu_child(c: &mut Computation, position: usize, child: EntityId) {
    match (c, child) {
        | (
            Computation::Hole(SHole(s))
            | Computation::ExternCall(ExternCall { stack: s, .. })
            | Computation::Ext(CompuExt::CallProc(CallProc { stack: s, .. })),
            EntityId::Stack(id),
        ) => *s = id,
        | (Computation::Ext(CompuExt::Force(SForce { thunk, .. })), EntityId::Value(v))
            if position == 0 =>
        {
            *thunk = v
        }
        | (Computation::Ext(CompuExt::Force(SForce { stack, .. })), EntityId::Stack(s))
            if position == 1 =>
        {
            *stack = s
        }
        | (Computation::Ext(CompuExt::Ret(SReturn { stack, .. })), EntityId::Stack(s))
            if position == 0 =>
        {
            *stack = s
        }
        | (Computation::Ext(CompuExt::Ret(SReturn { value, .. })), EntityId::Value(v))
            if position == 1 =>
        {
            *value = v
        }
        | (Computation::Ext(CompuExt::Fix(SFix { stack, .. })), EntityId::Stack(s))
            if position == 0 =>
        {
            *stack = s
        }
        | (Computation::Ext(CompuExt::Fix(SFix { body, .. })), EntityId::Computation(id))
            if position == 1 =>
        {
            *body = id
        }
        | (
            Computation::Ext(CompuExt::LetProc(LetProc { body, tail, .. })),
            EntityId::Computation(id),
        ) => {
            if position == 0 {
                *body = id;
            } else {
                *tail = id;
            }
        }
        | (Computation::ProductMatch(SProductMatch { scrut, .. }), EntityId::Value(v))
            if position == 0 =>
        {
            *scrut = v
        }
        | (Computation::ProductMatch(SProductMatch { body, .. }), EntityId::Computation(id))
            if position == 1 =>
        {
            *body = id
        }
        | (Computation::Compare(CompareBranch { operands, .. }), EntityId::Value(v))
            if position < 2 =>
        {
            operands[position] = v
        }
        | (
            Computation::Compare(CompareBranch { when_true, when_false, .. }),
            EntityId::Computation(id),
        ) => {
            if position == 2 {
                *when_true = id;
            } else {
                *when_false = id;
            }
        }
        | (Computation::CoprodMatch(SCoprodMatch { scrut, .. }), EntityId::Value(v))
            if position == 0 =>
        {
            *scrut = v
        }
        | (Computation::CoprodMatch(SCoprodMatch { arms, .. }), EntityId::Computation(id)) => {
            arms[position - 1].tail = id
        }
        | (Computation::LetValue(Let { bindee, .. }), EntityId::Value(v)) if position == 0 => {
            *bindee = v
        }
        | (Computation::LetValue(Let { tail, .. }), EntityId::Computation(id)) if position == 1 => {
            *tail = id
        }
        | (
            Computation::LetArg(Let { bindee, .. }) | Computation::LetStack(Let { bindee, .. }),
            EntityId::Stack(s),
        ) if position == 0 => *bindee = s,
        | (
            Computation::LetArg(Let { tail, .. }) | Computation::LetStack(Let { tail, .. }),
            EntityId::Computation(id),
        ) if position == 1 => *tail = id,
        | (Computation::CoCase(SCoMatch { scrut, .. }), EntityId::Stack(s)) if position == 0 => {
            *scrut = s
        }
        | (Computation::CoCase(SCoMatch { arms, .. }), EntityId::Computation(id)) => {
            arms[position - 1].tail = id
        }
        | (Computation::Memory(MemoryStep::Load { address, .. }), EntityId::Value(v))
            if position == 0 =>
        {
            *address = v
        }
        | (Computation::Memory(MemoryStep::Load { next, .. }), EntityId::Computation(id))
            if position == 1 =>
        {
            *next = id
        }
        | (Computation::Memory(MemoryStep::Store { address, value, .. }), EntityId::Value(v)) => {
            if position == 0 {
                *address = v;
            } else {
                *value = v;
            }
        }
        | (Computation::Memory(MemoryStep::Store { next, .. }), EntityId::Computation(id))
            if position == 2 =>
        {
            *next = id
        }
        | _ => unreachable!("mismatched bj compu child"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::high::normalize::Normalizer;

    #[test]
    fn a_return_to_a_nested_continuation_keeps_the_callers_stack() {
        let mut arena = SpsArena::default();
        let step = arena.admin.fresh_def();
        let done = DtorIdx { idx: 0, name: DtorName::new(".done") };
        let nested = DtorIdx { idx: 1, name: DtorName::new(".nested") };
        let again = DtorIdx { idx: 2, name: DtorName::new(".again") };
        let direct = |arena: &mut SpsArena| {
            let stack = StackVar.build(arena, None);
            let value = Triv.build(arena, None);
            SReturn { stack, value }.build(arena, None)
        };
        let kont = |arena: &mut SpsArena| {
            let binder = Triv.build(arena, None);
            let body = direct(arena);
            Kont { binder, body }.build(arena, None)
        };
        let stack = kont(&mut arena);
        let value = Triv.build(&mut arena, None);
        let indirect = SReturn { stack, value }.build(&mut arena, None);
        let ambient = StackVar.build(&mut arena, None);
        let stack = Cons(done.clone(), ambient).build(&mut arena, None);
        let recur = CallProc { procedure: step, stack }.build(&mut arena, None);
        let scrut = StackVar.build(&mut arena, None);
        let body = SCoMatch {
            scrut,
            arms: vec![
                CoMatcher { dtor: Cons(done, StackVar), tail: direct(&mut arena) },
                CoMatcher { dtor: Cons(nested.clone(), StackVar), tail: indirect },
                CoMatcher { dtor: Cons(again, StackVar), tail: recur },
            ],
        }
        .build(&mut arena, None);
        let caller = kont(&mut arena);
        let stack = Cons(nested, caller).build(&mut arena, None);
        let tail = CallProc { procedure: step, stack }.build(&mut arena, None);
        let root = LetProc { procedure: step, recursive: true, stack: StackVar, body, tail }
            .build(&mut arena, None);
        let program =
            FragmentProgram::try_new(SpsProgram::new(arena, root), SpsFragment::BranchJoin)
                .unwrap();
        let out = Contifier.run_infallible(program).into_program();
        let inner = &out.arena().inner;
        let Computation::Ext(CompuExt::LetProc(proc)) = &inner.compus[&out.root()] else {
            panic!("expected the original recursive binding");
        };
        assert!(
            matches!(&inner.compus[&proc.tail], Computation::Ext(CompuExt::CallProc(call))
                if call.procedure == step && call.stack == stack),
            "the caller must still supply its continuation"
        );
    }

    #[test]
    fn copied_bindings_cannot_share_a_proof_about_their_exits() {
        let mut arena = SpsArena::default();
        let procedure = arena.admin.fresh_def();
        // Two dup arms can share a DefId while only one has a direct return.
        let mut arm = |direct: bool| {
            let ambient = StackVar.build(&mut arena, None);
            let unit = Triv.build(&mut arena, None);
            let ret = SReturn { stack: ambient, value: unit }.build(&mut arena, None);
            let exit = if direct {
                ret
            } else {
                let binder = Triv.build(&mut arena, None);
                let stack = Kont { binder, body: ret }.build(&mut arena, None);
                let value = Triv.build(&mut arena, None);
                SReturn { stack, value }.build(&mut arena, None)
            };
            let pat: VPatId = Triv.build(&mut arena, None);
            let bindee = StackVar.build(&mut arena, None);
            let body =
                Let { binder: Cons(pat, StackVar), bindee, tail: exit }.build(&mut arena, None);
            let ambient = StackVar.build(&mut arena, None);
            let unit: ValueId = Triv.build(&mut arena, None);
            let stack = Cons(unit, ambient).build(&mut arena, None);
            let tail = CallProc { procedure, stack }.build(&mut arena, None);
            LetProc { procedure, recursive: true, stack: StackVar, body, tail }
                .build(&mut arena, None)
        };
        let when_true = arm(true);
        let when_false = arm(false);
        let operands =
            [0, 1].map(|n| Literal::Integer(IntegerLiteral::Int(n)).build(&mut arena, None));
        let root = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
            operands,
            when_true,
            when_false,
        }
        .build(&mut arena, None);
        // The second binding matters only when it is reachable.
        assert!(collect_tail_rec_candidates(&mut arena, when_true).contains_key(&procedure));
        assert!(!collect_tail_rec_candidates(&mut arena, root).contains_key(&procedure));
    }

    #[test]
    fn tail_rec_with_nested_helper_and_cocase_prefix_contify_their_trailing_kont() {
        // Case 1: Plain tail-rec proc containing a nested helper LetProc that calls back to it.
        {
            let mut arena = SpsArena::default();
            let step = arena.admin.alloc_def(VarName::new("step"));
            let helper = arena.admin.alloc_def(VarName::new("helper"));
            let x = arena.admin.alloc_def(VarName::new("x"));
            let hx = arena.admin.alloc_def(VarName::new("hx"));
            let res = arena.admin.alloc_def(VarName::new("res"));

            // helper(hx) = call step ! arg(hx) :: •
            let h_s0 = StackVar.build(&mut arena, None);
            let h_arg: ValueId = hx.build(&mut arena, None);
            let h_call_s = Cons(h_arg, h_s0).build(&mut arena, None);
            let h_call = CallProc { procedure: step, stack: h_call_s }.build(&mut arena, None);
            let hx_pat: VPatId = hx.build(&mut arena, None);
            let h_s1 = StackVar.build(&mut arena, None);
            let h_body = Let { binder: Cons(hx_pat, StackVar), bindee: h_s1, tail: h_call }
                .build(&mut arena, None);

            // step(x) = letproc helper = ... in compare int/eq(x, 0) | true -> ret x | false -> call helper ! arg(x) :: •
            let r_s = StackVar.build(&mut arena, None);
            let x_ret: ValueId = x.build(&mut arena, None);
            let when_true = SReturn { stack: r_s, value: x_ret }.build(&mut arena, None);
            let c_s = StackVar.build(&mut arena, None);
            let x_arg: ValueId = x.build(&mut arena, None);
            let c_st = Cons(x_arg, c_s).build(&mut arena, None);
            let when_false = CallProc { procedure: helper, stack: c_st }.build(&mut arena, None);
            let x_cmp: ValueId = x.build(&mut arena, None);
            let zero: ValueId = Literal::Integer(IntegerLiteral::Int(0)).build(&mut arena, None);
            let cmp = CompareBranch {
                operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
                operands: [x_cmp, zero],
                when_true,
                when_false,
            }
            .build(&mut arena, None);
            let cmp_s = StackVar.build(&mut arena, None);
            let cmp_guarded =
                Let { binder: StackVar, bindee: cmp_s, tail: cmp }.build(&mut arena, None);
            let with_helper = LetProc {
                procedure: helper,
                recursive: false,
                stack: StackVar,
                body: h_body,
                tail: cmp_guarded,
            }
            .build(&mut arena, None);
            let x_pat: VPatId = x.build(&mut arena, None);
            let s_in = StackVar.build(&mut arena, None);
            let step_body = Let { binder: Cons(x_pat, StackVar), bindee: s_in, tail: with_helper }
                .build(&mut arena, None);

            // A non-forwarding continuation cannot disappear by normalization alone.
            let k_s = StackVar.build(&mut arena, None);
            let res_u = Literal::Integer(IntegerLiteral::Int(2)).build(&mut arena, None);
            let k_body = SReturn { stack: k_s, value: res_u }.build(&mut arena, None);
            let res_pat: VPatId = res.build(&mut arena, None);
            let kont = Kont { binder: res_pat, body: k_body }.build(&mut arena, None);
            let five: ValueId = Literal::Integer(IntegerLiteral::Int(5)).build(&mut arena, None);
            let call_s = Cons(five, kont).build(&mut arena, None);
            let call = CallProc { procedure: step, stack: call_s }.build(&mut arena, None);
            let root = LetProc {
                procedure: step,
                recursive: true,
                stack: StackVar,
                body: step_body,
                tail: call,
            }
            .build(&mut arena, None);

            let program =
                FragmentProgram::try_new(SpsProgram::new(arena, root), SpsFragment::BranchJoin)
                    .unwrap();
            let out = Normalizer.run_infallible(Contifier.run_infallible(program));
            let inner = &out.as_program().arena().inner;
            assert!(
                !inner.stacks.iter().any(|(_, s)| matches!(s, Stack::Ext(StackExt::Kont(_)))),
                "tail-rec proc with nested helper LetProc must eliminate trailing Kont"
            );
        }

        // Case 2: CoCase-headed tail-rec proc called with `tag(.go) :: arg(5) :: kont`.
        {
            let mut arena = SpsArena::default();
            let stepper = arena.admin.alloc_def(VarName::new("stepper"));
            let x = arena.admin.alloc_def(VarName::new("x"));
            let res = arena.admin.alloc_def(VarName::new("res"));
            let dtor = DtorIdx { idx: 0, name: DtorName::new(".go") };

            let r_s = StackVar.build(&mut arena, None);
            let x_ret: ValueId = x.build(&mut arena, None);
            let when_true = SReturn { stack: r_s, value: x_ret }.build(&mut arena, None);
            let rec_s0 = StackVar.build(&mut arena, None);
            let x_arg: ValueId = x.build(&mut arena, None);
            let rec_s1 = Cons(x_arg, rec_s0).build(&mut arena, None);
            let rec_s2 = Cons(dtor.clone(), rec_s1).build(&mut arena, None);
            let when_false = CallProc { procedure: stepper, stack: rec_s2 }.build(&mut arena, None);
            let x_cmp: ValueId = x.build(&mut arena, None);
            let zero: ValueId = Literal::Integer(IntegerLiteral::Int(0)).build(&mut arena, None);
            let cmp = CompareBranch {
                operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
                operands: [x_cmp, zero],
                when_true,
                when_false,
            }
            .build(&mut arena, None);
            let cmp_s = StackVar.build(&mut arena, None);
            let cmp_guarded =
                Let { binder: StackVar, bindee: cmp_s, tail: cmp }.build(&mut arena, None);
            let x_pat: VPatId = x.build(&mut arena, None);
            let arm_s = StackVar.build(&mut arena, None);
            let arm_body = Let { binder: Cons(x_pat, StackVar), bindee: arm_s, tail: cmp_guarded }
                .build(&mut arena, None);
            let scrut = StackVar.build(&mut arena, None);
            let cocase = SCoMatch {
                scrut,
                arms: vec![CoMatcher { dtor: Cons(dtor.clone(), StackVar), tail: arm_body }],
            }
            .build(&mut arena, None);

            let k_s = StackVar.build(&mut arena, None);
            let res_u = Literal::Integer(IntegerLiteral::Int(2)).build(&mut arena, None);
            let k_body = SReturn { stack: k_s, value: res_u }.build(&mut arena, None);
            let res_pat: VPatId = res.build(&mut arena, None);
            let kont = Kont { binder: res_pat, body: k_body }.build(&mut arena, None);
            let five: ValueId = Literal::Integer(IntegerLiteral::Int(5)).build(&mut arena, None);
            let s1 = Cons(five, kont).build(&mut arena, None);
            let s2 = Cons(dtor, s1).build(&mut arena, None);
            let call = CallProc { procedure: stepper, stack: s2 }.build(&mut arena, None);
            let root = LetProc {
                procedure: stepper,
                recursive: true,
                stack: StackVar,
                body: cocase,
                tail: call,
            }
            .build(&mut arena, None);

            let program =
                FragmentProgram::try_new(SpsProgram::new(arena, root), SpsFragment::BranchJoin)
                    .unwrap();
            let out = Normalizer.run_infallible(Contifier.run_infallible(program));
            let inner = &out.as_program().arena().inner;
            assert!(
                !inner.stacks.iter().any(|(_, s)| matches!(s, Stack::Ext(StackExt::Kont(_)))),
                "CoCase-headed tail-rec proc must eliminate trailing Kont"
            );
        }
    }
}
