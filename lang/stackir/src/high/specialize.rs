//! Coinductive call-pattern and stream wrapper specialization for high Stack IR.
//!
//! Stage S1 unwraps trivial forwarding procedure wrappers (`letproc p = letproc rec q = ... in q ! •`)
//! and hoists value-closed `LetProc` chains out of closure wrappers (`let s = { • -> letproc ... }`).
//!
//! Stage S2 iteratively specializes recursive consumer procedures over call-pattern stream
//! wrappers (`{ • -> q ! arg(...) :: • }`) whose `CoCase` arms yield constructor values or
//! self-pull, fusing multi-stage pull-`codata` pipelines into a single local register loop.

use super::{check::FragmentProgram, syntax::*, traverse::EntityId};
use crate::{SpsFragment, remark::Rule};
use std::{
    collections::{HashMap, HashSet},
    convert::Infallible,
};
use zydeco_foundation::{
    fold::{Explicit, Folder, Step},
    pass::CompilerPass,
};

const MAX_SPECIALIZATIONS: usize = 24;
const MAX_SPEC_PARAMS: usize = 16;

/// Specialize recursive stream and call-pattern wrappers.
pub struct Specializer;

impl CompilerPass<FragmentProgram> for Specializer {
    type Output = FragmentProgram;
    type Error = Infallible;

    fn run(&mut self, program: FragmentProgram) -> Result<Self::Output, Self::Error> {
        let fragment = program.fragment();
        if fragment == SpsFragment::Full {
            return Ok(program);
        }
        let (mut arena, mut root) = program.into_program().into_parts();
        root = stage_s1_unwrap_and_hoist(&mut arena, root);
        for _ in 0..MAX_SPECIALIZATIONS {
            let Some(opportunity) = find_opportunity(&arena.inner, root) else {
                break;
            };
            root = apply_specialization(&mut arena, root, opportunity);
        }
        Ok(FragmentProgram::from_pass(SpsProgram::new(arena, root), fragment))
    }
}

// ============================================================================
// Stage S1: Unwrap forwarding LetProcs & hoist LetProcs out of Closure wrappers
// ============================================================================

fn stage_s1_unwrap_and_hoist(arena: &mut SpsArena, root: CompuId) -> CompuId {
    let EntityId::Computation(new_root) = Explicit::run(&mut StageS1Folder { arena }, root.into())
    else {
        unreachable!("root remains a computation")
    };
    new_root
}

struct StageS1Folder<'a> {
    arena: &'a mut SpsArena,
}

enum S1Node {
    Value(ValueId, Value),
    Stack(StackId, Stack),
    Computation(CompuId, Computation),
}

struct S1Frame {
    node: S1Node,
    position: usize,
}

impl S1Node {
    fn child(&mut self, position: usize) -> Option<EntityId> {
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
            | Self::Computation(_, compu) => compu_child(compu, position),
        }
    }

    fn set_child(&mut self, position: usize, child: EntityId) {
        match self {
            | Self::Value(_, value) => match (value, child) {
                | (
                    Value::Ext(ValueExt::Closure(Closure { body, .. })),
                    EntityId::Computation(c),
                ) => *body = c,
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
                | _ => unreachable!("mismatched child sort"),
            },
            | Self::Stack(_, stack) => match (stack, child) {
                | (Stack::Arg(Cons(v, _)), EntityId::Value(id)) if position == 0 => *v = id,
                | (Stack::Arg(Cons(_, r)), EntityId::Stack(id)) if position == 1 => *r = id,
                | (Stack::Tag(Cons(_, r)), EntityId::Stack(id)) => *r = id,
                | (Stack::Ext(StackExt::Kont(Kont { body, .. })), EntityId::Computation(c)) => {
                    *body = c
                }
                | _ => unreachable!("mismatched child sort"),
            },
            | Self::Computation(_, compu) => set_compu_child(compu, position, child),
        }
    }
}

fn compu_child(compu: &Computation, position: usize) -> Option<EntityId> {
    match compu {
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
        | (Computation::Ext(CompuExt::Fix(SFix { body, .. })), EntityId::Computation(c))
            if position == 1 =>
        {
            *body = c
        }
        | (
            Computation::Ext(CompuExt::LetProc(LetProc { body, tail, .. })),
            EntityId::Computation(c),
        ) => {
            if position == 0 {
                *body = c;
            } else {
                *tail = c;
            }
        }
        | (Computation::ProductMatch(SProductMatch { scrut, .. }), EntityId::Value(v))
            if position == 0 =>
        {
            *scrut = v
        }
        | (Computation::ProductMatch(SProductMatch { body, .. }), EntityId::Computation(c))
            if position == 1 =>
        {
            *body = c
        }
        | (Computation::Compare(CompareBranch { operands, .. }), EntityId::Value(v))
            if position < 2 =>
        {
            operands[position] = v
        }
        | (
            Computation::Compare(CompareBranch { when_true, when_false, .. }),
            EntityId::Computation(c),
        ) => {
            if position == 2 {
                *when_true = c;
            } else {
                *when_false = c;
            }
        }
        | (Computation::CoprodMatch(SCoprodMatch { scrut, .. }), EntityId::Value(v))
            if position == 0 =>
        {
            *scrut = v
        }
        | (Computation::CoprodMatch(SCoprodMatch { arms, .. }), EntityId::Computation(c)) => {
            arms[position - 1].tail = c
        }
        | (Computation::LetValue(Let { bindee, .. }), EntityId::Value(v)) if position == 0 => {
            *bindee = v
        }
        | (Computation::LetValue(Let { tail, .. }), EntityId::Computation(c)) if position == 1 => {
            *tail = c
        }
        | (
            Computation::LetArg(Let { bindee, .. }) | Computation::LetStack(Let { bindee, .. }),
            EntityId::Stack(s),
        ) if position == 0 => *bindee = s,
        | (
            Computation::LetArg(Let { tail, .. }) | Computation::LetStack(Let { tail, .. }),
            EntityId::Computation(c),
        ) if position == 1 => *tail = c,
        | (Computation::CoCase(SCoMatch { scrut, .. }), EntityId::Stack(s)) if position == 0 => {
            *scrut = s
        }
        | (Computation::CoCase(SCoMatch { arms, .. }), EntityId::Computation(c)) => {
            arms[position - 1].tail = c
        }
        | (Computation::Memory(MemoryStep::Load { address, .. }), EntityId::Value(v))
            if position == 0 =>
        {
            *address = v
        }
        | (Computation::Memory(MemoryStep::Load { next, .. }), EntityId::Computation(c))
            if position == 1 =>
        {
            *next = c
        }
        | (Computation::Memory(MemoryStep::Store { address, value, .. }), EntityId::Value(v)) => {
            if position == 0 {
                *address = v;
            } else {
                *value = v;
            }
        }
        | (Computation::Memory(MemoryStep::Store { next, .. }), EntityId::Computation(c))
            if position == 2 =>
        {
            *next = c
        }
        | _ => unreachable!("mismatched computation child sort"),
    }
}

impl Folder for StageS1Folder<'_> {
    type Input = EntityId;
    type Output = EntityId;
    type Frame = S1Frame;

    fn enter(&mut self, input: EntityId) -> Step<Self> {
        let node = match input {
            | EntityId::Pattern(id) => return Step::Return(id.into()),
            | EntityId::Value(id) => S1Node::Value(id, self.arena.inner.values[&id].clone()),
            | EntityId::Stack(id) => S1Node::Stack(id, self.arena.inner.stacks[&id].clone()),
            | EntityId::Computation(id) => {
                S1Node::Computation(id, self.arena.inner.compus[&id].clone())
            }
        };
        self.advance(S1Frame { node, position: 0 })
    }

    fn resume(&mut self, mut frame: S1Frame, child: EntityId) -> Step<Self> {
        frame.node.set_child(frame.position, child);
        frame.position += 1;
        self.advance(frame)
    }
}

impl StageS1Folder<'_> {
    fn advance(&mut self, mut frame: S1Frame) -> Step<Self> {
        if let Some(child) = frame.node.child(frame.position) {
            return Step::Call { input: child, frame };
        }
        Step::Return(self.finish(frame.node))
    }

    fn finish(&mut self, node: S1Node) -> EntityId {
        match node {
            | S1Node::Value(id, value) => {
                self.arena.inner.values.replace_existing(id, value);
                id.into()
            }
            | S1Node::Stack(id, stack) => {
                self.arena.inner.stacks.replace_existing(id, stack);
                id.into()
            }
            | S1Node::Computation(id, compu) => self.finish_compu(id, compu).into(),
        }
    }

    fn finish_compu(&mut self, id: CompuId, compu: Computation) -> CompuId {
        let site = self.arena.admin.term_site(id);
        match compu {
            // S1a: unwrap `letproc outer • = (letproc rec inner • = B in inner ! •) in tail`
            | Computation::Ext(CompuExt::LetProc(LetProc {
                procedure: outer,
                recursive: false,
                stack: StackVar,
                body,
                tail,
            })) => {
                if let Computation::Ext(CompuExt::LetProc(LetProc {
                    procedure: inner,
                    recursive: true,
                    body: inner_body,
                    tail: inner_tail,
                    ..
                })) = self.arena.inner.compus[&body]
                    && let Computation::Ext(CompuExt::CallProc(CallProc {
                        procedure: called,
                        stack,
                    })) = self.arena.inner.compus[&inner_tail]
                    && called == inner
                    && matches!(self.arena.inner.stacks[&stack], Stack::Var(StackVar))
                {
                    self.arena.admin.remark(site, Rule::LoopUnwrapped);
                    let preserve_inner_name =
                        self.arena.admin.def_name(&outer).as_str().starts_with("__")
                            && !self.arena.admin.def_name(&inner).as_str().starts_with("__");
                    let (procedure, new_body) = if preserve_inner_name {
                        replace_proc_calls(&mut self.arena.inner, tail, outer, inner);
                        (inner, inner_body)
                    } else {
                        let mut subst = HashMap::new();
                        subst.insert(inner, outer);
                        (outer, self.arena.freshen_compu(inner_body, &subst))
                    };
                    self.arena.inner.compus.replace_existing(
                        id,
                        LetProc {
                            procedure,
                            recursive: true,
                            stack: StackVar,
                            body: new_body,
                            tail,
                        }
                        .into(),
                    );
                    return id;
                }
                self.arena.inner.compus.replace_existing(
                    id,
                    LetProc { procedure: outer, recursive: false, stack: StackVar, body, tail }
                        .into(),
                );
                id
            }
            // S1b: hoist LetProc chains out of `let s = { • -> letproc ... in C } in tail`
            | Computation::LetValue(Let { binder, bindee, tail })
                if matches!(self.arena.inner.vpats[&binder], ValuePattern::Var(_)) =>
            {
                if let Value::Ext(ValueExt::Closure(Closure { stack: StackVar, body })) =
                    self.arena.inner.values[&bindee]
                {
                    let mut hoisted = Vec::new();
                    let mut cursor = body;
                    while let Computation::Ext(CompuExt::LetProc(lp)) =
                        &self.arena.inner.compus[&cursor]
                    {
                        hoisted.push((cursor, lp.procedure, lp.recursive, lp.body));
                        cursor = lp.tail;
                    }
                    if !hoisted.is_empty() {
                        self.arena.admin.remark(site, Rule::ProceduresHoisted);
                        self.arena.inner.values.replace_existing(
                            bindee,
                            Closure { stack: StackVar, body: cursor }.into(),
                        );
                        self.arena
                            .inner
                            .compus
                            .replace_existing(id, Let { binder, bindee, tail }.into());
                        let mut wrapped = id;
                        for (lp_id, procedure, recursive, lp_body) in hoisted.into_iter().rev() {
                            self.arena.inner.compus.replace_existing(
                                lp_id,
                                LetProc {
                                    procedure,
                                    recursive,
                                    stack: StackVar,
                                    body: lp_body,
                                    tail: wrapped,
                                }
                                .into(),
                            );
                            wrapped = lp_id;
                        }
                        return wrapped;
                    }
                }
                self.arena.inner.compus.replace_existing(id, Let { binder, bindee, tail }.into());
                id
            }
            | other => {
                self.arena.inner.compus.replace_existing(id, other);
                id
            }
        }
    }
}

fn replace_proc_calls(arena: &mut SpsInnerArena, root: CompuId, from: DefId, to: DefId) {
    let mut work: Vec<EntityId> = vec![root.into()];
    let mut hits = Vec::new();
    while let Some(entity) = work.pop() {
        if let EntityId::Computation(cid) = entity {
            match arena.compus[&cid] {
                | Computation::Ext(CompuExt::CallProc(CallProc { procedure, stack })) => {
                    if procedure == from {
                        hits.push((cid, stack));
                    }
                    work.push(stack.into());
                    continue;
                }
                | Computation::Ext(CompuExt::LetProc(LetProc {
                    procedure,
                    recursive,
                    body,
                    tail,
                    ..
                })) if procedure == from => {
                    if !recursive {
                        work.push(body.into());
                    }
                    let _ = tail;
                    continue;
                }
                | _ => {}
            }
        }
        let node = entity.node(arena);
        for position in 0.. {
            let Some((child, _)) = node.child(position) else {
                break;
            };
            work.push(child);
        }
    }
    for (cid, stack) in hits {
        arena.compus.replace_existing(cid, CallProc { procedure: to, stack }.into());
    }
}

// ============================================================================
// Stage S2: Stream / Call-Pattern Wrapper Analysis & Specialization
// ============================================================================

#[derive(Clone)]
struct ProducerReturn {
    tag: CtorIdx,
    /// `None` for nullary / unit payload; `Some((val, tail_args))` for a 2-tuple yield whose
    /// second element is `{ • -> q ! arg(tail_args...) :: • }`.
    yield_pair: Option<(ValueId, Vec<ValueId>)>,
}

#[derive(Clone)]
struct ProducerArm {
    dtor: DtorIdx,
    body: CompuId,
    returns: Vec<ProducerReturn>,
    has_self_pull: bool,
}

#[derive(Clone)]
struct ProcEntry {
    letproc_id: CompuId,
    procedure: DefId,
    params: Vec<DefId>,
    /// The argument lets that bind the parameters.
    param_lets: Vec<CompuId>,
    core: CompuId,
    scope_depth: usize,
    producer_arms: HashMap<usize, ProducerArm>,
}

#[derive(Clone)]
struct WrapperFact {
    proc: DefId,
    args: Vec<ValueId>,
}

struct Opportunity {
    call_compu: CompuId,
    consumer: ProcEntry,
    slot: usize,
    producer: ProcEntry,
    wrapper_args: Vec<ValueId>,
    call_args: Vec<ValueId>,
    rest_stack: StackId,
}

fn peel_var_params(
    arena: &SpsInnerArena, mut body: CompuId,
) -> (Vec<DefId>, Vec<CompuId>, CompuId) {
    let mut params = Vec::new();
    let mut lets = Vec::new();
    while params.len() < MAX_SPEC_PARAMS
        && let Computation::LetArg(Let { binder: Cons(pat, StackVar), bindee, tail }) =
            arena.compus[&body]
        && matches!(arena.stacks[&bindee], Stack::Var(StackVar))
        && let ValuePattern::Var(def) = arena.vpats[&pat]
    {
        params.push(def);
        lets.push(body);
        body = tail;
    }
    (params, lets, body)
}

impl SpsArena {
    /// Bind copied parameters around `core`, each the way its argument let binds the original.
    fn bind_params(&mut self, params: Vec<(DefId, CompuId)>, core: CompuId) -> CompuId {
        params.into_iter().rev().fold(core, |tail, (param, original)| {
            let Computation::LetArg(Let { binder: Cons(pattern, StackVar), bindee, .. }) =
                self.inner.compus[&original]
            else {
                unreachable!("an argument let binds each parameter")
            };
            let binder: VPatId = param.build(self, self.admin.pattern_site(pattern));
            let bindee = StackVar.build(self, self.admin.term_site(bindee));
            Let { binder: Cons(binder, StackVar), bindee, tail }
                .build(self, self.admin.term_site(original))
        })
    }

    /// The sites of the first `count` argument frames of a stack.
    fn frame_sites(&self, stack: StackId, count: usize) -> Vec<Option<crate::ir::TermId>> {
        std::iter::successors(Some(stack), |frame| match self.inner.stacks[frame] {
            | Stack::Arg(Cons(_, rest)) => Some(rest),
            | Stack::Var(_) | Stack::Tag(_) | Stack::Ext(_) => None,
        })
        .take(count)
        .map(|frame| self.admin.term_site(frame))
        .collect()
    }
}

fn peel_stack_args(
    arena: &SpsInnerArena, mut stack: StackId, count: usize,
) -> Option<(Vec<ValueId>, StackId)> {
    let mut args = Vec::with_capacity(count);
    for _ in 0..count {
        let Stack::Arg(Cons(val, rest)) = arena.stacks[&stack] else {
            return None;
        };
        args.push(val);
        stack = rest;
    }
    Some((args, stack))
}

fn is_simple_discardable(arena: &SpsInnerArena, val: ValueId) -> bool {
    matches!(arena.values[&val], Value::Var(_) | Value::Literal(_) | Value::Triv(_))
}

fn match_closure_wrapper(
    arena: &SpsInnerArena, val: ValueId, expected_proc: Option<DefId>,
    expected_arity: Option<usize>,
) -> Option<WrapperFact> {
    let Value::Ext(ValueExt::Closure(Closure { stack: StackVar, body })) = arena.values[&val]
    else {
        return None;
    };
    let Computation::Ext(CompuExt::CallProc(CallProc { procedure, stack })) = arena.compus[&body]
    else {
        return None;
    };
    if expected_proc.is_some_and(|p| p != procedure) {
        return None;
    }
    let mut args = Vec::new();
    let mut cur = stack;
    while let Stack::Arg(Cons(arg, rest)) = arena.stacks[&cur] {
        if !is_simple_discardable(arena, arg) {
            return None;
        }
        args.push(arg);
        cur = rest;
    }
    if !matches!(arena.stacks[&cur], Stack::Var(StackVar)) {
        return None;
    }
    if expected_arity.is_some_and(|n| args.len() != n) || args.is_empty() {
        return None;
    }
    Some(WrapperFact { proc: procedure, args })
}

fn analyze_producer_arms(
    arena: &SpsInnerArena, proc_def: DefId, arity: usize, core: CompuId,
) -> HashMap<usize, ProducerArm> {
    let mut out = HashMap::new();
    let Computation::CoCase(SCoMatch { scrut, arms }) = &arena.compus[&core] else {
        return out;
    };
    if !matches!(arena.stacks[scrut], Stack::Var(StackVar)) {
        return out;
    }
    for CoMatcher { dtor: Cons(dtor, StackVar), tail } in arms {
        if out.contains_key(&dtor.idx) {
            continue;
        }
        if let Some(arm) = validate_producer_arm(arena, proc_def, arity, dtor, *tail) {
            out.insert(dtor.idx, arm);
        }
    }
    out
}

fn validate_producer_arm(
    arena: &SpsInnerArena, proc_def: DefId, arity: usize, dtor: &DtorIdx, body: CompuId,
) -> Option<ProducerArm> {
    let mut returns = Vec::new();
    let mut has_self_pull = false;
    let mut nested_procs: HashMap<DefId, usize> = HashMap::new();
    let mut work = vec![body];

    while let Some(id) = work.pop() {
        match &arena.compus[&id] {
            | Computation::Hole(_) => {}
            | Computation::LetValue(Let { tail, .. })
            | Computation::ProductMatch(SProductMatch { body: tail, .. })
            | Computation::Memory(
                MemoryStep::Load { next: tail, .. } | MemoryStep::Store { next: tail, .. },
            ) => work.push(*tail),
            | Computation::LetStack(Let { bindee, tail, .. }) => {
                if !matches!(arena.stacks[bindee], Stack::Var(StackVar)) {
                    return None;
                }
                work.push(*tail);
            }
            | Computation::Compare(CompareBranch { when_true, when_false, .. }) => {
                work.push(*when_false);
                work.push(*when_true);
            }
            | Computation::CoprodMatch(SCoprodMatch { arms, .. }) => {
                work.extend(arms.iter().map(|arm| arm.tail));
            }
            | Computation::Ext(CompuExt::LetProc(LetProc {
                procedure,
                body: inner_body,
                tail: inner_tail,
                ..
            })) => {
                let (inner_params, _, inner_core) = peel_var_params(arena, *inner_body);
                nested_procs.insert(*procedure, inner_params.len());
                work.push(*inner_tail);
                work.push(inner_core);
            }
            | Computation::Ext(CompuExt::CallProc(CallProc { procedure, stack })) => {
                if *procedure == proc_def {
                    let (_, after_args) = peel_stack_args(arena, *stack, arity)?;
                    let Stack::Tag(Cons(tag, after_tag)) = &arena.stacks[&after_args] else {
                        return None;
                    };
                    if tag != dtor || !matches!(arena.stacks[after_tag], Stack::Var(StackVar)) {
                        return None;
                    }
                    has_self_pull = true;
                } else if let Some(&inner_arity) = nested_procs.get(procedure) {
                    let (_, after_args) = peel_stack_args(arena, *stack, inner_arity)?;
                    if !matches!(arena.stacks[&after_args], Stack::Var(StackVar)) {
                        return None;
                    }
                } else {
                    return None;
                }
            }
            | Computation::Ext(CompuExt::Ret(SReturn { stack, value })) => {
                if !matches!(arena.stacks[stack], Stack::Var(StackVar)) {
                    return None;
                }
                let Value::Ctor(Ctor(tag, payload)) = &arena.values[value] else {
                    return None;
                };
                let yield_pair = match &arena.values[payload] {
                    | Value::Triv(_) => None,
                    | Value::VCons(VCons { items }) if items.len() == 2 => {
                        let wrap =
                            match_closure_wrapper(arena, items[1], Some(proc_def), Some(arity))?;
                        Some((items[0], wrap.args))
                    }
                    | _ => return None,
                };
                returns.push(ProducerReturn { tag: tag.clone(), yield_pair });
            }
            | _ => return None,
        }
    }

    if returns.is_empty() {
        return None;
    }
    Some(ProducerArm { dtor: dtor.clone(), body, returns, has_self_pull })
}

struct PullSiteInfo {
    dtor_idx: usize,
    consumer_arms: Vec<Matcher<VPatId, CompuId>>,
    rest_defs: Vec<DefId>,
}

fn match_pull_site(
    arena: &SpsInnerArena, id: CompuId, target_var: DefId, producer: &ProcEntry,
) -> Option<PullSiteInfo> {
    let Computation::Ext(CompuExt::Force(SForce { thunk, stack })) = arena.compus[&id] else {
        return None;
    };
    if !matches!(arena.values[&thunk], Value::Var(v) if v == target_var) {
        return None;
    }
    let Stack::Tag(Cons(dtor, kont_stack)) = &arena.stacks[&stack] else {
        return None;
    };
    let prod_arm = producer.producer_arms.get(&dtor.idx)?;
    let Stack::Ext(StackExt::Kont(Kont { binder, body })) = arena.stacks[kont_stack] else {
        return None;
    };
    let ValuePattern::Var(step_def) = arena.vpats[&binder] else {
        return None;
    };
    let mut case_compu = body;
    if let Computation::LetStack(Let { bindee, tail, .. }) = arena.compus[&case_compu] {
        if !matches!(arena.stacks[&bindee], Stack::Var(StackVar)) {
            return None;
        }
        case_compu = tail;
    }
    let Computation::CoprodMatch(SCoprodMatch { scrut, arms }) = &arena.compus[&case_compu] else {
        return None;
    };
    if !matches!(arena.values[scrut], Value::Var(v) if v == step_def) {
        return None;
    }
    let mut rest_defs = Vec::new();
    for ret in &prod_arm.returns {
        let arm = arms.iter().find(|arm| match &arena.vpats[&arm.binder] {
            | ValuePattern::Ctor(Ctor(t, _)) => *t == ret.tag,
            | _ => false,
        })?;
        if mentions_def(arena, arm.tail.into(), step_def) {
            return None;
        }
        let ValuePattern::Ctor(Ctor(_, pat_body)) = arena.vpats[&arm.binder] else {
            return None;
        };
        match &ret.yield_pair {
            | None => {
                if !matches!(arena.vpats[&pat_body], ValuePattern::Triv(_) | ValuePattern::Hole(_))
                {
                    return None;
                }
            }
            | Some(_) => {
                let ValuePattern::VCons(VCons { items }) = &arena.vpats[&pat_body] else {
                    return None;
                };
                if items.len() != 2 {
                    return None;
                }
                let ValuePattern::Var(rest_def) = arena.vpats[&items[1]] else {
                    return None;
                };
                if !rest_defs.contains(&rest_def) {
                    rest_defs.push(rest_def);
                }
            }
        }
    }
    Some(PullSiteInfo { dtor_idx: dtor.idx, consumer_arms: arms.clone(), rest_defs })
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

fn validate_consumer(
    arena: &SpsInnerArena, consumer: &ProcEntry, slot: usize, producer: &ProcEntry,
) -> bool {
    if consumer.params.len() + producer.params.len() - 1 > MAX_SPEC_PARAMS {
        return false;
    }
    let w_k = consumer.params[slot];
    let mut rest_defs: HashSet<DefId> = HashSet::new();
    let mut allowed_var_values: HashSet<ValueId> = HashSet::new();
    let mut found_pull = false;

    // First walk: locate pull sites of w_k and validate every recursive CallProc to consumer.
    let mut work: Vec<EntityId> = vec![consumer.core.into()];
    while let Some(entity) = work.pop() {
        if let EntityId::Computation(cid) = entity {
            if let Some(info) = match_pull_site(arena, cid, w_k, producer) {
                found_pull = true;
                let Computation::Ext(CompuExt::Force(SForce { thunk, .. })) = arena.compus[&cid]
                else {
                    unreachable!()
                };
                allowed_var_values.insert(thunk);
                for r in info.rest_defs {
                    rest_defs.insert(r);
                }
                for arm in info.consumer_arms {
                    work.push(arm.tail.into());
                }
                continue;
            }
            if let Computation::Ext(CompuExt::CallProc(CallProc { procedure, stack })) =
                arena.compus[&cid]
                && procedure == consumer.procedure
            {
                let Some((args, rest_stack)) = peel_stack_args(arena, stack, consumer.params.len())
                else {
                    return false;
                };
                let slot_val = args[slot];
                let Value::Var(slot_def) = arena.values[&slot_val] else {
                    return false;
                };
                if slot_def != w_k && !rest_defs.contains(&slot_def) {
                    return false;
                }
                allowed_var_values.insert(slot_val);
                for (idx, arg) in args.into_iter().enumerate() {
                    if idx != slot {
                        work.push(arg.into());
                    }
                }
                work.push(rest_stack.into());
                continue;
            }
        }
        let node = entity.node(arena);
        for pos in 0.. {
            let Some((child, _)) = node.child(pos) else { break };
            work.push(child);
        }
    }

    if !found_pull {
        return false;
    }

    // Second walk: confirm w_k and every rest_def ONLY appear at validated pull/recursive sites.
    let mut check: Vec<EntityId> = vec![consumer.core.into()];
    while let Some(entity) = check.pop() {
        if let EntityId::Value(vid) = entity
            && let Value::Var(d) = arena.values[&vid]
            && (d == w_k || rest_defs.contains(&d))
            && !allowed_var_values.contains(&vid)
        {
            return false;
        }
        let node = entity.node(arena);
        for pos in 0.. {
            let Some((child, _)) = node.child(pos) else { break };
            check.push(child);
        }
    }
    true
}

fn find_opportunity(arena: &SpsInnerArena, root: CompuId) -> Option<Opportunity> {
    enum StepItem {
        Enter(CompuId),
        PopProc(DefId),
        PopWrapper(DefId),
    }

    let mut procs: HashMap<DefId, ProcEntry> = HashMap::new();
    let mut wrappers: HashMap<DefId, WrapperFact> = HashMap::new();
    let mut proc_depth = 0usize;
    let mut work = vec![StepItem::Enter(root)];

    while let Some(item) = work.pop() {
        match item {
            | StepItem::PopProc(def) => {
                procs.remove(&def);
                proc_depth -= 1;
            }
            | StepItem::PopWrapper(def) => {
                wrappers.remove(&def);
            }
            | StepItem::Enter(id) => match &arena.compus[&id] {
                | Computation::Ext(CompuExt::LetProc(LetProc {
                    procedure,
                    recursive,
                    body,
                    tail,
                    ..
                })) => {
                    if *recursive {
                        let (params, param_lets, core) = peel_var_params(arena, *body);
                        if !params.is_empty() {
                            let producer_arms =
                                analyze_producer_arms(arena, *procedure, params.len(), core);
                            let entry = ProcEntry {
                                letproc_id: id,
                                procedure: *procedure,
                                params,
                                param_lets,
                                core,
                                scope_depth: proc_depth,
                                producer_arms,
                            };
                            procs.insert(*procedure, entry);
                            proc_depth += 1;
                            work.push(StepItem::PopProc(*procedure));
                            work.push(StepItem::Enter(*tail));
                            // Do not search inside `body` for self-specializations; only inspect
                            // calls in `tail` (where both producer and consumer are in scope).
                            continue;
                        }
                    }
                    work.push(StepItem::Enter(*tail));
                    work.push(StepItem::Enter(*body));
                }
                | Computation::LetValue(Let { binder, bindee, tail }) => {
                    let mut pushed_wrapper = None;
                    if let ValuePattern::Var(var_def) = arena.vpats[binder]
                        && let Some(fact) = match_closure_wrapper(arena, *bindee, None, None)
                        && let Some(target_proc) = procs.get(&fact.proc)
                        && fact.args.len() == target_proc.params.len()
                    {
                        wrappers.insert(var_def, fact);
                        pushed_wrapper = Some(var_def);
                    }
                    if let Some(w) = pushed_wrapper {
                        work.push(StepItem::PopWrapper(w));
                    }
                    work.push(StepItem::Enter(*tail));
                    // Also enter Closure bodies so `let s_next = { • -> p ! arg(s_prev) :: • }`
                    // is found!
                    if let Value::Ext(ValueExt::Closure(Closure { body, .. })) =
                        arena.values[bindee]
                    {
                        work.push(StepItem::Enter(body));
                    }
                }
                | Computation::Ext(CompuExt::CallProc(CallProc { procedure, stack })) => {
                    if let Some(consumer) = procs.get(procedure)
                        && let Some((call_args, rest_stack)) =
                            peel_stack_args(arena, *stack, consumer.params.len())
                    {
                        for (slot, &arg_val) in call_args.iter().enumerate() {
                            let fact = match arena.values[&arg_val] {
                                | Value::Var(v) => wrappers.get(&v).cloned(),
                                | _ => match_closure_wrapper(arena, arg_val, None, None),
                            };
                            let Some(fact) = fact else { continue };
                            let Some(producer) = procs.get(&fact.proc) else { continue };
                            if producer.procedure == consumer.procedure
                                || producer.scope_depth >= consumer.scope_depth
                                || producer.producer_arms.is_empty()
                                || fact.args.len() != producer.params.len()
                            {
                                continue;
                            }
                            if validate_consumer(arena, consumer, slot, producer) {
                                return Some(Opportunity {
                                    call_compu: id,
                                    consumer: consumer.clone(),
                                    slot,
                                    producer: producer.clone(),
                                    wrapper_args: fact.args,
                                    call_args,
                                    rest_stack,
                                });
                            }
                        }
                    }
                    push_stack_bodies(arena, *stack, |c| work.push(StepItem::Enter(c)));
                }
                | Computation::ProductMatch(SProductMatch { body, .. })
                | Computation::Memory(
                    MemoryStep::Load { next: body, .. } | MemoryStep::Store { next: body, .. },
                ) => work.push(StepItem::Enter(*body)),
                | Computation::LetArg(Let { bindee, tail, .. })
                | Computation::LetStack(Let { bindee, tail, .. }) => {
                    work.push(StepItem::Enter(*tail));
                    push_stack_bodies(arena, *bindee, |c| work.push(StepItem::Enter(c)));
                }
                | Computation::Compare(CompareBranch { when_true, when_false, .. }) => {
                    work.push(StepItem::Enter(*when_false));
                    work.push(StepItem::Enter(*when_true));
                }
                | Computation::CoprodMatch(SCoprodMatch { arms, .. }) => {
                    for arm in arms.iter().rev() {
                        work.push(StepItem::Enter(arm.tail));
                    }
                }
                | Computation::CoCase(SCoMatch { scrut, arms }) => {
                    for arm in arms.iter().rev() {
                        work.push(StepItem::Enter(arm.tail));
                    }
                    push_stack_bodies(arena, *scrut, |c| work.push(StepItem::Enter(c)));
                }
                | Computation::Ext(CompuExt::Fix(SFix { stack, body, .. })) => {
                    work.push(StepItem::Enter(*body));
                    push_stack_bodies(arena, *stack, |c| work.push(StepItem::Enter(c)));
                }
                | Computation::Hole(SHole(stack))
                | Computation::ExternCall(ExternCall { stack, .. })
                | Computation::Ext(
                    CompuExt::Force(SForce { stack, .. }) | CompuExt::Ret(SReturn { stack, .. }),
                ) => push_stack_bodies(arena, *stack, |c| work.push(StepItem::Enter(c))),
            },
        }
    }
    None
}

fn push_stack_bodies<F: FnMut(CompuId)>(arena: &SpsInnerArena, mut stack: StackId, mut emit: F) {
    loop {
        match &arena.stacks[&stack] {
            | Stack::Var(_) => break,
            | Stack::Arg(Cons(val, rest)) => {
                if let Value::Ext(ValueExt::Closure(Closure { body, .. })) = arena.values[val] {
                    emit(body);
                }
                stack = *rest;
            }
            | Stack::Tag(Cons(_, rest)) => stack = *rest,
            | Stack::Ext(StackExt::Kont(Kont { body, .. })) => {
                emit(*body);
                break;
            }
        }
    }
}

// ============================================================================
// Specialization Builder (resumable Explicit rewriter)
// ============================================================================

fn apply_specialization(arena: &mut SpsArena, root: CompuId, opp: Opportunity) -> CompuId {
    let site = arena.admin.term_site(opp.call_compu);
    arena.admin.remark(site, Rule::LoopSpecialized);
    let consumer_site = arena.admin.term_site(opp.consumer.letproc_id);
    let consumer = opp.consumer.procedure;
    let base_name = arena.admin.def_name(&consumer);
    let p_spec =
        arena.admin.alloc_renamed(consumer, VarName::new(format!("{}_spec", base_name.as_str())));

    let mut new_params =
        Vec::with_capacity(opp.consumer.params.len() + opp.producer.params.len() - 1);
    let mut subst = HashMap::new();
    let mut expanded_q_vars = Vec::with_capacity(opp.producer.params.len());

    for (idx, (&w, &w_let)) in opp.consumer.params.iter().zip(&opp.consumer.param_lets).enumerate()
    {
        if idx == opp.slot {
            for (&u, &u_let) in opp.producer.params.iter().zip(&opp.producer.param_lets) {
                let u_fresh = arena.admin.alloc_like(u);
                new_params.push((u_fresh, u_let));
                expanded_q_vars.push(u_fresh);
            }
        } else {
            let w_fresh = arena.admin.alloc_like(w);
            new_params.push((w_fresh, w_let));
            subst.insert(w, w_fresh);
        }
    }

    let q_template_vals: Vec<ValueId> =
        expanded_q_vars.iter().map(|&def| Value::Var(def).build(arena, site)).collect();
    let mut wrapper_vars: HashMap<DefId, Vec<ValueId>> = HashMap::new();
    wrapper_vars.insert(opp.consumer.params[opp.slot], q_template_vals);

    let spec_core = build_specialized_compu(
        arena,
        &opp.consumer,
        opp.slot,
        &opp.producer,
        p_spec,
        opp.consumer.core,
        &subst,
        &wrapper_vars,
    );

    let spec_body = arena.bind_params(new_params, spec_core);

    // Rewrite the triggering CallProc in place to call `p_spec` with spliced wrapper args.
    let Computation::Ext(CompuExt::CallProc(CallProc { stack: call_stack, .. })) =
        arena.inner.compus[&opp.call_compu]
    else {
        unreachable!("an opportunity is a procedure call")
    };
    let sites = arena.frame_sites(call_stack, opp.call_args.len());
    let mut new_stack = opp.rest_stack;
    for (idx, (&arg, site)) in opp.call_args.iter().zip(sites).enumerate().rev() {
        if idx == opp.slot {
            for &w_arg in opp.wrapper_args.iter().rev() {
                let copied = arena.freshen_value(w_arg, &HashMap::new());
                new_stack = Cons(copied, new_stack).build(arena, site);
            }
        } else {
            new_stack = Cons(arg, new_stack).build(arena, site);
        }
    }
    arena
        .inner
        .compus
        .replace_existing(opp.call_compu, CallProc { procedure: p_spec, stack: new_stack }.into());

    // Insert `letproc rec p_spec = spec_body in <old_tail>` directly under `consumer`'s LetProc.
    let Computation::Ext(CompuExt::LetProc(mut consumer_lp)) =
        arena.inner.compus[&opp.consumer.letproc_id].clone()
    else {
        unreachable!("consumer LetProc exists")
    };
    let spec_lp = LetProc {
        procedure: p_spec,
        recursive: true,
        stack: StackVar,
        body: spec_body,
        tail: consumer_lp.tail,
    }
    .build(arena, consumer_site);
    consumer_lp.tail = spec_lp;
    arena.inner.compus.replace_existing(opp.consumer.letproc_id, consumer_lp.into());

    root
}

/// Build a specialized copy of consumer computation `source`, replacing pulls of `w_k` with
/// fused producer arm executions and rewriting recursive calls to `consumer.procedure` into
/// calls to `p_spec` with expanded wrapper arguments.
#[allow(clippy::too_many_arguments)]
fn build_specialized_compu(
    arena: &mut SpsArena, consumer: &ProcEntry, slot: usize, producer: &ProcEntry, p_spec: DefId,
    source: CompuId, subst: &HashMap<DefId, DefId>, wrapper_vars: &HashMap<DefId, Vec<ValueId>>,
) -> CompuId {
    let mut rewriter = SpecRewriter {
        arena,
        consumer,
        slot,
        producer,
        p_spec,
        subst: subst.iter().map(|(&k, &v)| (k, v)).collect(),
        wrapper_vars: wrapper_vars.clone(),
    };
    let EntityId::Computation(res) = Explicit::run(&mut rewriter, source.into()) else {
        unreachable!("rewritten computation stays a computation")
    };
    res
}

struct SpecRewriter<'a> {
    arena: &'a mut SpsArena,
    consumer: &'a ProcEntry,
    slot: usize,
    producer: &'a ProcEntry,
    p_spec: DefId,
    subst: Vec<(DefId, DefId)>,
    wrapper_vars: HashMap<DefId, Vec<ValueId>>,
}

struct SpecFrame {
    source: EntityId,
    layer: SpecLayer,
    position: usize,
    saved_depth: usize,
    pending_def: Option<(DefId, DefId)>,
}

enum SpecLayer {
    Pattern(ValuePattern),
    Value(Value),
    Stack(Stack),
    Computation(Computation),
}

impl SpecRewriter<'_> {
    fn lookup(&self, def: DefId) -> DefId {
        self.subst.iter().rev().find_map(|&(o, n)| (o == def).then_some(n)).unwrap_or(def)
    }

    fn current_subst_map(&self) -> HashMap<DefId, DefId> {
        let mut map = HashMap::with_capacity(self.subst.len());
        for &(old, new) in &self.subst {
            map.insert(old, new);
        }
        map
    }

    fn emit_pull(&mut self, info: PullSiteInfo, site: Option<crate::ir::TermId>) -> CompuId {
        let prod_arm = self.producer.producer_arms[&info.dtor_idx].clone();
        let w_k = self.consumer.params[self.slot];
        let cur_args = self.wrapper_vars[&w_k].clone();
        let outer_subst = self.current_subst_map();
        if prod_arm.has_self_pull {
            let admin = &mut self.arena.admin;
            let q_pull = admin.alloc_renamed(self.producer.procedure, VarName::new("pull"));
            let mut pull_params = Vec::with_capacity(self.producer.params.len());
            let mut prod_subst = outer_subst.clone();
            for (&u, &u_let) in self.producer.params.iter().zip(&self.producer.param_lets) {
                let fresh = self.arena.admin.alloc_like(u);
                pull_params.push((fresh, u_let));
                prod_subst.insert(u, fresh);
            }
            let fused_core = fuse_producer_arm(
                self.arena,
                self.consumer,
                self.slot,
                self.producer,
                self.p_spec,
                &prod_arm,
                Some(q_pull),
                &info.consumer_arms,
                &prod_subst,
                &outer_subst,
                &self.wrapper_vars,
            );
            let pull_body = self.arena.bind_params(pull_params, fused_core);
            let mut call_stack = StackVar.build(self.arena, site);
            for &arg in cur_args.iter().rev() {
                let copied = self.arena.freshen_value(arg, &HashMap::new());
                call_stack = Cons(copied, call_stack).build(self.arena, site);
            }
            let call = CallProc { procedure: q_pull, stack: call_stack }.build(self.arena, site);
            LetProc {
                procedure: q_pull,
                recursive: true,
                stack: StackVar,
                body: pull_body,
                tail: call,
            }
            .build(self.arena, self.arena.admin.term_site(self.producer.letproc_id))
        } else {
            let mut prod_subst = outer_subst.clone();
            let mut param_lets = Vec::new();
            for (&u, &arg) in self.producer.params.iter().zip(&cur_args) {
                if let Value::Var(v) = self.arena.inner.values[&arg] {
                    prod_subst.insert(u, v);
                } else {
                    let fresh = self.arena.admin.alloc_like(u);
                    prod_subst.insert(u, fresh);
                    param_lets.push((fresh, arg));
                }
            }
            let mut fused = fuse_producer_arm(
                self.arena,
                self.consumer,
                self.slot,
                self.producer,
                self.p_spec,
                &prod_arm,
                None,
                &info.consumer_arms,
                &prod_subst,
                &outer_subst,
                &self.wrapper_vars,
            );
            for (fresh, arg) in param_lets.into_iter().rev() {
                let copied = self.arena.freshen_value(arg, &HashMap::new());
                let binder: VPatId = fresh.build(self.arena, None);
                fused = Let { binder, bindee: copied, tail: fused }.build(self.arena, site);
            }
            fused
        }
    }

    fn emit_recursive_call(&mut self, stack: StackId, site: Option<crate::ir::TermId>) -> CompuId {
        let (args, rest_stack) =
            peel_stack_args(&self.arena.inner, stack, self.consumer.params.len())
                .expect("validated recursive call has consumer arity");
        let Value::Var(slot_def) = self.arena.inner.values[&args[self.slot]] else {
            unreachable!("validated recursive slot is a wrapper variable")
        };
        let expanded = self.wrapper_vars[&slot_def].clone();
        let subst_map = self.current_subst_map();
        let sites = self.arena.frame_sites(stack, args.len());
        let mut rebuilt = self.arena.freshen_stack(rest_stack, &subst_map);
        for (idx, (&arg, site)) in args.iter().zip(sites).enumerate().rev() {
            if idx == self.slot {
                for &exp_val in expanded.iter().rev() {
                    let copied = self.arena.freshen_value(exp_val, &HashMap::new());
                    rebuilt = Cons(copied, rebuilt).build(self.arena, site);
                }
            } else {
                let copied = self.arena.freshen_value(arg, &subst_map);
                rebuilt = Cons(copied, rebuilt).build(self.arena, site);
            }
        }
        CallProc { procedure: self.p_spec, stack: rebuilt }.build(self.arena, site)
    }

    fn advance(&mut self, frame: SpecFrame) -> Step<Self> {
        if let Some(child) = spec_layer_child(&frame.layer, frame.position) {
            return Step::Call { input: child, frame };
        }
        if !matches!(frame.layer, SpecLayer::Pattern(_)) {
            self.subst.truncate(frame.saved_depth);
        }
        Step::Return(self.build(frame.source, frame.layer))
    }

    fn build(&mut self, source: EntityId, layer: SpecLayer) -> EntityId {
        let arena = &mut *self.arena;
        match (source, layer) {
            | (EntityId::Pattern(src), SpecLayer::Pattern(pat)) => {
                let site = arena.admin.pattern_site(src);
                let out = pat.build(arena, site);
                if let Some(p) = arena.inner.pattern_protocols.get(src).cloned() {
                    arena.inner.pattern_protocols.insert_new(out, p);
                }
                out.into()
            }
            | (EntityId::Value(src), SpecLayer::Value(val)) => {
                let site = arena.admin.term_site(src);
                let out = val.build(arena, site);
                if let Some(p) = arena.inner.value_protocols.get(src).cloned() {
                    arena.inner.value_protocols.insert_new(out, p);
                }
                if let Some(&role) = arena.inner.builtin_functions.get(src) {
                    arena.inner.builtin_functions.insert_new(out, role);
                }
                out.into()
            }
            | (EntityId::Stack(src), SpecLayer::Stack(stack)) => {
                let site = arena.admin.term_site(src);
                stack.build(arena, site).into()
            }
            | (EntityId::Computation(src), SpecLayer::Computation(compu)) => {
                let site = arena.admin.term_site(src);
                compu.build(arena, site).into()
            }
            | _ => unreachable!("mismatched spec layer sort"),
        }
    }
}

impl Folder for SpecRewriter<'_> {
    type Input = EntityId;
    type Output = EntityId;
    type Frame = SpecFrame;

    fn enter(&mut self, source: EntityId) -> Step<Self> {
        let saved_depth = self.subst.len();
        let mut pending_def = None;
        let layer = match source {
            | EntityId::Pattern(id) => match self.arena.inner.vpats[&id].clone() {
                | ValuePattern::Var(def) => {
                    let fresh = self.arena.admin.alloc_like(def);
                    self.subst.push((def, fresh));
                    SpecLayer::Pattern(ValuePattern::Var(fresh))
                }
                | other => SpecLayer::Pattern(other),
            },
            | EntityId::Value(id) => match self.arena.inner.values[&id].clone() {
                | Value::Var(def) => SpecLayer::Value(Value::Var(self.lookup(def))),
                | other => SpecLayer::Value(other),
            },
            | EntityId::Stack(id) => SpecLayer::Stack(self.arena.inner.stacks[&id].clone()),
            | EntityId::Computation(id) => {
                let w_k = self.consumer.params[self.slot];
                if let Some(info) = match_pull_site(&self.arena.inner, id, w_k, self.producer) {
                    let out = self.emit_pull(info, self.arena.admin.term_site(id));
                    return Step::Return(out.into());
                }
                match self.arena.inner.compus[&id].clone() {
                    | Computation::Ext(CompuExt::CallProc(CallProc { procedure, stack }))
                        if procedure == self.consumer.procedure =>
                    {
                        let out = self.emit_recursive_call(stack, self.arena.admin.term_site(id));
                        return Step::Return(out.into());
                    }
                    | Computation::Ext(CompuExt::CallProc(CallProc { procedure, stack })) => {
                        SpecLayer::Computation(
                            CallProc { procedure: self.lookup(procedure), stack }.into(),
                        )
                    }
                    | Computation::Ext(CompuExt::LetProc(mut lp)) => {
                        let old = lp.procedure;
                        let fresh = self.arena.admin.alloc_like(old);
                        lp.procedure = fresh;
                        if lp.recursive {
                            self.subst.push((old, fresh));
                        } else {
                            pending_def = Some((old, fresh));
                        }
                        SpecLayer::Computation(lp.into())
                    }
                    | Computation::Ext(CompuExt::Fix(mut fix)) => {
                        let old = fix.param;
                        let fresh = self.arena.admin.alloc_like(old);
                        fix.param = fresh;
                        pending_def = Some((old, fresh));
                        SpecLayer::Computation(fix.into())
                    }
                    | other => SpecLayer::Computation(other),
                }
            }
        };
        self.advance(SpecFrame { source, layer, position: 0, saved_depth, pending_def })
    }

    fn resume(&mut self, mut frame: SpecFrame, child: EntityId) -> Step<Self> {
        let finished_pos = frame.position;
        set_spec_layer_child(&mut frame.layer, finished_pos, child);
        match &frame.layer {
            | SpecLayer::Computation(Computation::Ext(CompuExt::LetProc(LetProc {
                recursive: false,
                ..
            })))
            | SpecLayer::Computation(Computation::Ext(CompuExt::Fix(_)))
                if finished_pos == 0 =>
            {
                if let Some((old, fresh)) = frame.pending_def.take() {
                    self.subst.push((old, fresh));
                }
            }
            | SpecLayer::Computation(Computation::CoprodMatch(_))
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

/// Fuse a validated producer arm body with the consumer's `CoprodMatch` arms.
/// Every ambient `SReturn(Ctor)` leaf is replaced by the matching consumer arm, and every
/// self-pull `q ! args :: tag(dtor) :: •` is rewritten to `q_pull ! args :: •`.
#[allow(clippy::too_many_arguments)]
fn fuse_producer_arm(
    arena: &mut SpsArena, consumer: &ProcEntry, slot: usize, producer: &ProcEntry, p_spec: DefId,
    prod_arm: &ProducerArm, q_pull: Option<DefId>, consumer_arms: &[Matcher<VPatId, CompuId>],
    prod_subst: &HashMap<DefId, DefId>, consumer_subst: &HashMap<DefId, DefId>,
    wrapper_vars: &HashMap<DefId, Vec<ValueId>>,
) -> CompuId {
    let mut fuser = ArmFuser {
        arena,
        consumer,
        slot,
        producer,
        p_spec,
        dtor: &prod_arm.dtor,
        q_pull,
        consumer_arms,
        subst: prod_subst.iter().map(|(&k, &v)| (k, v)).collect(),
        consumer_subst,
        wrapper_vars,
        ambient_depth: 0,
    };
    let EntityId::Computation(res) = Explicit::run(&mut fuser, prod_arm.body.into()) else {
        unreachable!("fused arm stays a computation")
    };
    res
}

struct ArmFuser<'a> {
    arena: &'a mut SpsArena,
    consumer: &'a ProcEntry,
    slot: usize,
    producer: &'a ProcEntry,
    p_spec: DefId,
    dtor: &'a DtorIdx,
    q_pull: Option<DefId>,
    consumer_arms: &'a [Matcher<VPatId, CompuId>],
    subst: Vec<(DefId, DefId)>,
    consumer_subst: &'a HashMap<DefId, DefId>,
    wrapper_vars: &'a HashMap<DefId, Vec<ValueId>>,
    /// Zero when currently in the producer arm's ambient-`•` tail context; incremented inside
    /// `Closure` / `Kont` so inner returns are copied verbatim rather than fused.
    ambient_depth: usize,
}

struct FuseFrame {
    source: EntityId,
    layer: SpecLayer,
    position: usize,
    saved_depth: usize,
    saved_ambient: usize,
    pending_def: Option<(DefId, DefId)>,
}

impl ArmFuser<'_> {
    fn lookup(&self, def: DefId) -> DefId {
        self.subst.iter().rev().find_map(|&(o, n)| (o == def).then_some(n)).unwrap_or(def)
    }

    fn current_subst_map(&self) -> HashMap<DefId, DefId> {
        let mut map = HashMap::with_capacity(self.subst.len());
        for &(old, new) in &self.subst {
            map.insert(old, new);
        }
        map
    }

    fn fuse_return(&mut self, value: ValueId, site: Option<crate::ir::TermId>) -> CompuId {
        let Value::Ctor(Ctor(tag, payload)) = self.arena.inner.values[&value].clone() else {
            unreachable!("validated producer return is a constructor")
        };
        let arm = self
            .consumer_arms
            .iter()
            .find(|arm| match &self.arena.inner.vpats[&arm.binder] {
                | ValuePattern::Ctor(Ctor(t, _)) => *t == tag,
                | _ => false,
            })
            .expect("validated consumer handles every producer constructor");
        let ValuePattern::Ctor(Ctor(_, pat_body)) = self.arena.inner.vpats[&arm.binder] else {
            unreachable!()
        };
        match self.arena.inner.values[&payload].clone() {
            | Value::Triv(_) => build_specialized_compu(
                self.arena,
                self.consumer,
                self.slot,
                self.producer,
                self.p_spec,
                arm.tail,
                self.consumer_subst,
                self.wrapper_vars,
            ),
            | Value::VCons(VCons { items, .. }) => {
                let ValuePattern::VCons(VCons { items: pat_items, .. }) =
                    self.arena.inner.vpats[&pat_body].clone()
                else {
                    unreachable!("validated consumer matches 2-tuple yield")
                };
                let ValuePattern::Var(rest_def) = self.arena.inner.vpats[&pat_items[1]] else {
                    unreachable!()
                };
                let wrap = match_closure_wrapper(
                    &self.arena.inner,
                    items[1],
                    Some(self.producer.procedure),
                    Some(self.producer.params.len()),
                )
                .expect("validated yield tail is a producer wrapper");

                let prod_map = self.current_subst_map();
                let elem_val = self.arena.freshen_value(items[0], &prod_map);
                let next_args: Vec<ValueId> =
                    wrap.args.into_iter().map(|a| self.arena.freshen_value(a, &prod_map)).collect();

                let mut next_consumer_subst = self.consumer_subst.clone();
                let x_pat = self.arena.freshen_pattern(pat_items[0], &mut next_consumer_subst);
                let mut next_wrappers = self.wrapper_vars.clone();
                next_wrappers.insert(rest_def, next_args);

                let tail = build_specialized_compu(
                    self.arena,
                    self.consumer,
                    self.slot,
                    self.producer,
                    self.p_spec,
                    arm.tail,
                    &next_consumer_subst,
                    &next_wrappers,
                );
                Let { binder: x_pat, bindee: elem_val, tail }.build(self.arena, site)
            }
            | _ => unreachable!("validated producer payload is Triv or 2-tuple"),
        }
    }

    fn advance(&mut self, frame: FuseFrame) -> Step<Self> {
        if let Some(child) = spec_layer_child(&frame.layer, frame.position) {
            return Step::Call { input: child, frame };
        }
        if !matches!(frame.layer, SpecLayer::Pattern(_)) {
            self.subst.truncate(frame.saved_depth);
        }
        self.ambient_depth = frame.saved_ambient;
        Step::Return(self.build(frame.source, frame.layer))
    }

    fn build(&mut self, source: EntityId, layer: SpecLayer) -> EntityId {
        let arena = &mut *self.arena;
        match (source, layer) {
            | (EntityId::Pattern(src), SpecLayer::Pattern(pat)) => {
                let site = arena.admin.pattern_site(src);
                let out = pat.build(arena, site);
                if let Some(p) = arena.inner.pattern_protocols.get(src).cloned() {
                    arena.inner.pattern_protocols.insert_new(out, p);
                }
                out.into()
            }
            | (EntityId::Value(src), SpecLayer::Value(val)) => {
                let site = arena.admin.term_site(src);
                let out = val.build(arena, site);
                if let Some(p) = arena.inner.value_protocols.get(src).cloned() {
                    arena.inner.value_protocols.insert_new(out, p);
                }
                if let Some(&role) = arena.inner.builtin_functions.get(src) {
                    arena.inner.builtin_functions.insert_new(out, role);
                }
                out.into()
            }
            | (EntityId::Stack(src), SpecLayer::Stack(stack)) => {
                let site = arena.admin.term_site(src);
                stack.build(arena, site).into()
            }
            | (EntityId::Computation(src), SpecLayer::Computation(compu)) => {
                let site = arena.admin.term_site(src);
                compu.build(arena, site).into()
            }
            | _ => unreachable!("mismatched fuse layer sort"),
        }
    }
}

impl Folder for ArmFuser<'_> {
    type Input = EntityId;
    type Output = EntityId;
    type Frame = FuseFrame;

    fn enter(&mut self, source: EntityId) -> Step<Self> {
        let saved_depth = self.subst.len();
        let saved_ambient = self.ambient_depth;
        let mut pending_def = None;
        let layer = match source {
            | EntityId::Pattern(id) => match self.arena.inner.vpats[&id].clone() {
                | ValuePattern::Var(def) => {
                    let fresh = self.arena.admin.alloc_like(def);
                    self.subst.push((def, fresh));
                    SpecLayer::Pattern(ValuePattern::Var(fresh))
                }
                | other => SpecLayer::Pattern(other),
            },
            | EntityId::Value(id) => match self.arena.inner.values[&id].clone() {
                | Value::Var(def) => SpecLayer::Value(Value::Var(self.lookup(def))),
                | val @ Value::Ext(ValueExt::Closure(_)) => {
                    self.ambient_depth += 1;
                    SpecLayer::Value(val)
                }
                | other => SpecLayer::Value(other),
            },
            | EntityId::Stack(id) => match self.arena.inner.stacks[&id].clone() {
                | st @ Stack::Ext(StackExt::Kont(_)) => {
                    self.ambient_depth += 1;
                    SpecLayer::Stack(st)
                }
                | other => SpecLayer::Stack(other),
            },
            | EntityId::Computation(id) => match self.arena.inner.compus[&id].clone() {
                | Computation::Ext(CompuExt::Ret(SReturn { stack, value }))
                    if self.ambient_depth == 0
                        && matches!(self.arena.inner.stacks[&stack], Stack::Var(StackVar)) =>
                {
                    let out = self.fuse_return(value, self.arena.admin.term_site(id));
                    return Step::Return(out.into());
                }
                | Computation::Ext(CompuExt::CallProc(CallProc { procedure, stack }))
                    if self.ambient_depth == 0 && procedure == self.producer.procedure =>
                {
                    let q_pull = self.q_pull.expect("self-pulling arm binds q_pull");
                    let (args, after_args) =
                        peel_stack_args(&self.arena.inner, stack, self.producer.params.len())
                            .expect("validated self-pull has producer arity");
                    let Stack::Tag(Cons(tag, after_tag)) = &self.arena.inner.stacks[&after_args]
                    else {
                        unreachable!("validated self-pull ends with dtor tag")
                    };
                    debug_assert_eq!(tag, self.dtor);
                    debug_assert!(matches!(
                        self.arena.inner.stacks[after_tag],
                        Stack::Var(StackVar)
                    ));
                    let ambient_site = self.arena.admin.term_site(*after_tag);
                    let subst_map = self.current_subst_map();
                    let sites = self.arena.frame_sites(stack, args.len());
                    let mut new_stack = StackVar.build(self.arena, ambient_site);
                    for (&arg, site) in args.iter().zip(sites).rev() {
                        let copied = self.arena.freshen_value(arg, &subst_map);
                        new_stack = Cons(copied, new_stack).build(self.arena, site);
                    }
                    let call = CallProc { procedure: q_pull, stack: new_stack }
                        .build(self.arena, self.arena.admin.term_site(id));
                    return Step::Return(call.into());
                }
                | Computation::Ext(CompuExt::CallProc(CallProc { procedure, stack })) => {
                    SpecLayer::Computation(
                        CallProc { procedure: self.lookup(procedure), stack }.into(),
                    )
                }
                | Computation::Ext(CompuExt::LetProc(mut lp)) => {
                    let old = lp.procedure;
                    let fresh = self.arena.admin.alloc_like(old);
                    lp.procedure = fresh;
                    if lp.recursive {
                        self.subst.push((old, fresh));
                    } else {
                        pending_def = Some((old, fresh));
                    }
                    SpecLayer::Computation(lp.into())
                }
                | Computation::Ext(CompuExt::Fix(mut fix)) => {
                    let old = fix.param;
                    let fresh = self.arena.admin.alloc_like(old);
                    fix.param = fresh;
                    pending_def = Some((old, fresh));
                    self.ambient_depth += 1;
                    SpecLayer::Computation(fix.into())
                }
                | other => SpecLayer::Computation(other),
            },
        };
        self.advance(FuseFrame {
            source,
            layer,
            position: 0,
            saved_depth,
            saved_ambient,
            pending_def,
        })
    }

    fn resume(&mut self, mut frame: FuseFrame, child: EntityId) -> Step<Self> {
        let finished_pos = frame.position;
        set_spec_layer_child(&mut frame.layer, finished_pos, child);
        match &frame.layer {
            | SpecLayer::Computation(Computation::Ext(CompuExt::LetProc(LetProc {
                recursive: false,
                ..
            })))
            | SpecLayer::Computation(Computation::Ext(CompuExt::Fix(_)))
                if finished_pos == 0 =>
            {
                if let Some((old, fresh)) = frame.pending_def.take() {
                    self.subst.push((old, fresh));
                }
            }
            | SpecLayer::Computation(Computation::CoprodMatch(_))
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

fn spec_layer_child(layer: &SpecLayer, position: usize) -> Option<EntityId> {
    use EntityId as E;
    match layer {
        | SpecLayer::Pattern(pat) => match pat {
            | ValuePattern::Hole(_) | ValuePattern::Var(_) | ValuePattern::Triv(_) => None,
            | ValuePattern::Ctor(Ctor(_, b)) => (position == 0).then_some(E::Pattern(*b)),
            | ValuePattern::Alias(Alias(ConsN(head, tail))) => {
                if position == head.len() { Some(*tail) } else { head.get(position).copied() }
                    .map(E::Pattern)
            }
            | ValuePattern::VCons(VCons { items, .. }) => {
                items.get(position).map(|&id| E::Pattern(id))
            }
        },
        | SpecLayer::Value(val) => match val {
            | Value::Hole(_) | Value::Var(_) | Value::Triv(_) | Value::Literal(_) => None,
            | Value::Ext(ValueExt::Closure(Closure { body, .. })) => {
                (position == 0).then_some(E::Computation(*body))
            }
            | Value::Ctor(Ctor(_, b)) => (position == 0).then_some(E::Value(*b)),
            | Value::VCons(VCons { items, .. }) => items.get(position).map(|&id| E::Value(id)),
            | Value::Primitive(Primitive { operands, .. }) => {
                operands.get(position).map(|&id| E::Value(id))
            }
            | Value::AddrOffset(AddrOffset { base, displacement }) => {
                [E::Value(*base), E::Value(*displacement)].get(position).copied()
            }
        },
        | SpecLayer::Stack(st) => match st {
            | Stack::Var(_) => None,
            | Stack::Ext(StackExt::Kont(Kont { binder, body })) => {
                [E::Pattern(*binder), E::Computation(*body)].get(position).copied()
            }
            | Stack::Arg(Cons(v, r)) => [E::Value(*v), E::Stack(*r)].get(position).copied(),
            | Stack::Tag(Cons(_, r)) => (position == 0).then_some(E::Stack(*r)),
        },
        | SpecLayer::Computation(c) => match c {
            | Computation::Memory(MemoryStep::Load { address, result, next, .. }) => {
                [E::Value(*address), E::Pattern(*result), E::Computation(*next)]
                    .get(position)
                    .copied()
            }
            | Computation::Memory(MemoryStep::Store { address, value, next, .. }) => {
                [E::Value(*address), E::Value(*value), E::Computation(*next)].get(position).copied()
            }
            | Computation::Hole(SHole(s))
            | Computation::ExternCall(ExternCall { stack: s, .. })
            | Computation::Ext(CompuExt::CallProc(CallProc { stack: s, .. })) => {
                (position == 0).then_some(E::Stack(*s))
            }
            | Computation::Ext(CompuExt::Force(SForce { thunk, stack })) => {
                [E::Value(*thunk), E::Stack(*stack)].get(position).copied()
            }
            | Computation::Ext(CompuExt::Ret(SReturn { stack, value })) => {
                [E::Stack(*stack), E::Value(*value)].get(position).copied()
            }
            | Computation::Ext(CompuExt::Fix(SFix { stack, body, .. })) => {
                [E::Stack(*stack), E::Computation(*body)].get(position).copied()
            }
            | Computation::ProductMatch(SProductMatch { scrut, binder, body }) => {
                [E::Value(*scrut), E::Pattern(*binder), E::Computation(*body)]
                    .get(position)
                    .copied()
            }
            | Computation::Compare(CompareBranch { operands, when_true, when_false, .. }) => [
                E::Value(operands[0]),
                E::Value(operands[1]),
                E::Computation(*when_true),
                E::Computation(*when_false),
            ]
            .get(position)
            .copied(),
            | Computation::CoprodMatch(SCoprodMatch { scrut, arms }) => {
                if position == 0 {
                    Some(E::Value(*scrut))
                } else {
                    arms.get((position - 1) / 2).map(|arm| {
                        if position % 2 == 1 {
                            E::Pattern(arm.binder)
                        } else {
                            E::Computation(arm.tail)
                        }
                    })
                }
            }
            | Computation::LetValue(Let { bindee, binder, tail }) => {
                [E::Value(*bindee), E::Pattern(*binder), E::Computation(*tail)]
                    .get(position)
                    .copied()
            }
            | Computation::LetArg(Let { bindee, binder: Cons(b, _), tail }) => {
                [E::Stack(*bindee), E::Pattern(*b), E::Computation(*tail)].get(position).copied()
            }
            | Computation::LetStack(Let { bindee, tail, .. }) => {
                [E::Stack(*bindee), E::Computation(*tail)].get(position).copied()
            }
            | Computation::Ext(CompuExt::LetProc(LetProc { body, tail, .. })) => {
                [E::Computation(*body), E::Computation(*tail)].get(position).copied()
            }
            | Computation::CoCase(SCoMatch { scrut, arms }) => {
                if position == 0 {
                    Some(E::Stack(*scrut))
                } else {
                    arms.get(position - 1).map(|arm| E::Computation(arm.tail))
                }
            }
        },
    }
}

fn set_spec_layer_child(layer: &mut SpecLayer, position: usize, child: EntityId) {
    match (layer, child) {
        | (SpecLayer::Pattern(pat), EntityId::Pattern(p)) => match pat {
            | ValuePattern::Ctor(Ctor(_, b)) => *b = p,
            | ValuePattern::Alias(Alias(ConsN(head, tail))) => {
                if position == head.len() {
                    *tail = p;
                } else {
                    head[position] = p;
                }
            }
            | ValuePattern::VCons(VCons { items, .. }) => items[position] = p,
            | _ => unreachable!(),
        },
        | (
            SpecLayer::Value(Value::Ext(ValueExt::Closure(Closure { body, .. }))),
            EntityId::Computation(c),
        ) => *body = c,
        | (SpecLayer::Value(val), EntityId::Value(v)) => match val {
            | Value::Ctor(Ctor(_, b)) => *b = v,
            | Value::VCons(VCons { items, .. }) => items[position] = v,
            | Value::Primitive(Primitive { operands, .. }) => operands[position] = v,
            | Value::AddrOffset(AddrOffset { base, displacement }) => {
                if position == 0 {
                    *base = v;
                } else {
                    *displacement = v;
                }
            }
            | _ => unreachable!(),
        },
        | (
            SpecLayer::Stack(Stack::Ext(StackExt::Kont(Kont { binder, .. }))),
            EntityId::Pattern(p),
        ) if position == 0 => *binder = p,
        | (
            SpecLayer::Stack(Stack::Ext(StackExt::Kont(Kont { body, .. }))),
            EntityId::Computation(c),
        ) if position == 1 => *body = c,
        | (SpecLayer::Stack(Stack::Arg(Cons(v, _))), EntityId::Value(id)) if position == 0 => {
            *v = id
        }
        | (
            SpecLayer::Stack(Stack::Arg(Cons(_, r)) | Stack::Tag(Cons(_, r))),
            EntityId::Stack(id),
        ) => *r = id,
        | (SpecLayer::Computation(c), child) => set_spec_compu_child(c, position, child),
        | _ => unreachable!("mismatched spec layer child"),
    }
}

fn set_spec_compu_child(compu: &mut Computation, position: usize, child: EntityId) {
    match (compu, child) {
        | (Computation::Memory(MemoryStep::Load { address, .. }), EntityId::Value(v))
            if position == 0 =>
        {
            *address = v
        }
        | (Computation::Memory(MemoryStep::Load { result, .. }), EntityId::Pattern(p))
            if position == 1 =>
        {
            *result = p
        }
        | (Computation::Memory(MemoryStep::Load { next, .. }), EntityId::Computation(c))
            if position == 2 =>
        {
            *next = c
        }
        | (Computation::Memory(MemoryStep::Store { address, value, .. }), EntityId::Value(v)) => {
            if position == 0 {
                *address = v;
            } else {
                *value = v;
            }
        }
        | (Computation::Memory(MemoryStep::Store { next, .. }), EntityId::Computation(c))
            if position == 2 =>
        {
            *next = c
        }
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
        | (Computation::Ext(CompuExt::Fix(SFix { body, .. })), EntityId::Computation(c))
            if position == 1 =>
        {
            *body = c
        }
        | (Computation::ProductMatch(SProductMatch { scrut, .. }), EntityId::Value(v))
            if position == 0 =>
        {
            *scrut = v
        }
        | (Computation::ProductMatch(SProductMatch { binder, .. }), EntityId::Pattern(p))
            if position == 1 =>
        {
            *binder = p
        }
        | (Computation::ProductMatch(SProductMatch { body, .. }), EntityId::Computation(c))
            if position == 2 =>
        {
            *body = c
        }
        | (Computation::Compare(CompareBranch { operands, .. }), EntityId::Value(v))
            if position < 2 =>
        {
            operands[position] = v
        }
        | (
            Computation::Compare(CompareBranch { when_true, when_false, .. }),
            EntityId::Computation(c),
        ) => {
            if position == 2 {
                *when_true = c;
            } else {
                *when_false = c;
            }
        }
        | (Computation::CoprodMatch(SCoprodMatch { scrut, .. }), EntityId::Value(v))
            if position == 0 =>
        {
            *scrut = v
        }
        | (Computation::CoprodMatch(SCoprodMatch { arms, .. }), EntityId::Pattern(p)) => {
            arms[(position - 1) / 2].binder = p
        }
        | (Computation::CoprodMatch(SCoprodMatch { arms, .. }), EntityId::Computation(c)) => {
            arms[(position - 1) / 2].tail = c
        }
        | (Computation::LetValue(Let { bindee, .. }), EntityId::Value(v)) if position == 0 => {
            *bindee = v
        }
        | (Computation::LetValue(Let { binder, .. }), EntityId::Pattern(p)) if position == 1 => {
            *binder = p
        }
        | (Computation::LetValue(Let { tail, .. }), EntityId::Computation(c)) if position == 2 => {
            *tail = c
        }
        | (Computation::LetArg(Let { bindee, .. }), EntityId::Stack(s)) if position == 0 => {
            *bindee = s
        }
        | (Computation::LetArg(Let { binder: Cons(b, _), .. }), EntityId::Pattern(p))
            if position == 1 =>
        {
            *b = p
        }
        | (Computation::LetArg(Let { tail, .. }), EntityId::Computation(c)) if position == 2 => {
            *tail = c
        }
        | (Computation::LetStack(Let { bindee, .. }), EntityId::Stack(s)) if position == 0 => {
            *bindee = s
        }
        | (Computation::LetStack(Let { tail, .. }), EntityId::Computation(c)) if position == 1 => {
            *tail = c
        }
        | (
            Computation::Ext(CompuExt::LetProc(LetProc { body, tail, .. })),
            EntityId::Computation(c),
        ) => {
            if position == 0 {
                *body = c;
            } else {
                *tail = c;
            }
        }
        | (Computation::CoCase(SCoMatch { scrut, .. }), EntityId::Stack(s)) if position == 0 => {
            *scrut = s
        }
        | (Computation::CoCase(SCoMatch { arms, .. }), EntityId::Computation(c)) => {
            arms[position - 1].tail = c
        }
        | _ => unreachable!("mismatched spec compu child"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::high::normalize::Normalizer;

    fn build_stream_pipeline(escape_stream: bool) -> FragmentProgram {
        let mut arena = SpsArena::default();
        let next_dtor = DtorIdx { idx: 0, name: DtorName::new(".next") };
        let done_tag = CtorIdx { idx: 0, name: CtorName::new("+Done") };
        let yield_tag = CtorIdx { idx: 1, name: CtorName::new("+Yield") };

        // range(cur, limit): if cur > limit -> +Done(()) else +Yield((cur, { range(cur+1, limit) }))
        let range = arena.admin.alloc_def(VarName::new("range"));
        let cur = arena.admin.alloc_def(VarName::new("cur"));
        let limit = arena.admin.alloc_def(VarName::new("limit"));
        let next_cur = arena.admin.alloc_def(VarName::new("next_cur"));

        let done_s = StackVar.build(&mut arena, None);
        let done_u: ValueId = Triv.build(&mut arena, None);
        let done_v: ValueId = Ctor(done_tag.clone(), done_u).build(&mut arena, None);
        let when_true = SReturn { stack: done_s, value: done_v }.build(&mut arena, None);

        let r_s0 = StackVar.build(&mut arena, None);
        let r_lim: ValueId = limit.build(&mut arena, None);
        let r_s1 = Cons(r_lim, r_s0).build(&mut arena, None);
        let r_nc: ValueId = next_cur.build(&mut arena, None);
        let r_s2 = Cons(r_nc, r_s1).build(&mut arena, None);
        let r_call = CallProc { procedure: range, stack: r_s2 }.build(&mut arena, None);
        let r_clos: ValueId = Closure { stack: StackVar, body: r_call }.build(&mut arena, None);
        let r_cur: ValueId = cur.build(&mut arena, None);
        let y_pair: ValueId = VCons::new(vec![r_cur, r_clos]).build(&mut arena, None);
        let y_val: ValueId = Ctor(yield_tag.clone(), y_pair).build(&mut arena, None);
        let y_s = StackVar.build(&mut arena, None);
        let y_ret = SReturn { stack: y_s, value: y_val }.build(&mut arena, None);

        let cur_u: ValueId = cur.build(&mut arena, None);
        let one: ValueId = Literal::Integer(IntegerLiteral::Int(1)).build(&mut arena, None);
        let add_v: ValueId = Primitive {
            operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Add),
            operands: [cur_u, one],
        }
        .build(&mut arena, None);
        let nc_pat: VPatId = next_cur.build(&mut arena, None);
        let when_false = Let { binder: nc_pat, bindee: add_v, tail: y_ret }.build(&mut arena, None);

        let cmp_l: ValueId = cur.build(&mut arena, None);
        let cmp_r: ValueId = limit.build(&mut arena, None);
        let cmp = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Gt),
            operands: [cmp_l, cmp_r],
            when_true,
            when_false,
        }
        .build(&mut arena, None);
        let gs = StackVar.build(&mut arena, None);
        let guarded = Let { binder: StackVar, bindee: gs, tail: cmp }.build(&mut arena, None);
        let co_s = StackVar.build(&mut arena, None);
        let cocase = SCoMatch {
            scrut: co_s,
            arms: vec![CoMatcher { dtor: Cons(next_dtor.clone(), StackVar), tail: guarded }],
        }
        .build(&mut arena, None);
        let lim_p: VPatId = limit.build(&mut arena, None);
        let ls = StackVar.build(&mut arena, None);
        let l1 =
            Let { binder: Cons(lim_p, StackVar), bindee: ls, tail: cocase }.build(&mut arena, None);
        let cur_p: VPatId = cur.build(&mut arena, None);
        let cs = StackVar.build(&mut arena, None);
        let range_body =
            Let { binder: Cons(cur_p, StackVar), bindee: cs, tail: l1 }.build(&mut arena, None);

        // s0 = { • -> letproc rec range = ... in range ! 1 :: 10 :: • }
        let s0_def = arena.admin.alloc_def(VarName::new("s0"));
        let init_s0 = StackVar.build(&mut arena, None);
        let ten: ValueId = Literal::Integer(IntegerLiteral::Int(10)).build(&mut arena, None);
        let init_s1 = Cons(ten, init_s0).build(&mut arena, None);
        let one2: ValueId = Literal::Integer(IntegerLiteral::Int(1)).build(&mut arena, None);
        let init_s2 = Cons(one2, init_s1).build(&mut arena, None);
        let init_call = CallProc { procedure: range, stack: init_s2 }.build(&mut arena, None);
        let s0_body = LetProc {
            procedure: range,
            recursive: true,
            stack: StackVar,
            body: range_body,
            tail: init_call,
        }
        .build(&mut arena, None);
        let s0_clos: ValueId = Closure { stack: StackVar, body: s0_body }.build(&mut arena, None);

        // fold(src, acc)
        let fold = arena.admin.alloc_def(VarName::new("fold"));
        let src = arena.admin.alloc_def(VarName::new("src"));
        let acc = arena.admin.alloc_def(VarName::new("acc"));
        let step = arena.admin.alloc_def(VarName::new("step"));
        let v_def = arena.admin.alloc_def(VarName::new("v"));
        let rest_def = arena.admin.alloc_def(VarName::new("rest"));
        let next_acc = arena.admin.alloc_def(VarName::new("next_acc"));

        let d_s = StackVar.build(&mut arena, None);
        let d_val: ValueId =
            if escape_stream { src.build(&mut arena, None) } else { acc.build(&mut arena, None) };
        let d_tail = SReturn { stack: d_s, value: d_val }.build(&mut arena, None);
        let d_triv: VPatId = Triv.build(&mut arena, None);
        let d_pat: VPatId = Ctor(done_tag, d_triv).build(&mut arena, None);

        let f_s0 = StackVar.build(&mut arena, None);
        let f_na: ValueId = next_acc.build(&mut arena, None);
        let f_s1 = Cons(f_na, f_s0).build(&mut arena, None);
        let f_rest: ValueId = rest_def.build(&mut arena, None);
        let f_s2 = Cons(f_rest, f_s1).build(&mut arena, None);
        let f_call = CallProc { procedure: fold, stack: f_s2 }.build(&mut arena, None);
        let acc_u: ValueId = acc.build(&mut arena, None);
        let v_u: ValueId = v_def.build(&mut arena, None);
        let sum_v: ValueId = Primitive {
            operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Add),
            operands: [acc_u, v_u],
        }
        .build(&mut arena, None);
        let na_pat: VPatId = next_acc.build(&mut arena, None);
        let y_tail = Let { binder: na_pat, bindee: sum_v, tail: f_call }.build(&mut arena, None);
        let v_pat: VPatId = v_def.build(&mut arena, None);
        let r_pat: VPatId = rest_def.build(&mut arena, None);
        let yr_pat: VPatId = VCons::new(vec![v_pat, r_pat]).build(&mut arena, None);
        let y_pat: VPatId = Ctor(yield_tag, yr_pat).build(&mut arena, None);

        let scrut_step: ValueId = step.build(&mut arena, None);
        let k_case = SCoprodMatch {
            scrut: scrut_step,
            arms: vec![
                Matcher { binder: d_pat, tail: d_tail },
                Matcher { binder: y_pat, tail: y_tail },
            ],
        }
        .build(&mut arena, None);
        let kg_s = StackVar.build(&mut arena, None);
        let k_body = Let { binder: StackVar, bindee: kg_s, tail: k_case }.build(&mut arena, None);
        let step_p: VPatId = step.build(&mut arena, None);
        let kont = Kont { binder: step_p, body: k_body }.build(&mut arena, None);
        let tag_s = Cons(next_dtor, kont).build(&mut arena, None);
        let src_u: ValueId = src.build(&mut arena, None);
        let pull = SForce { thunk: src_u, stack: tag_s }.build(&mut arena, None);

        let acc_p: VPatId = acc.build(&mut arena, None);
        let fa1_s = StackVar.build(&mut arena, None);
        let fa1 = Let { binder: Cons(acc_p, StackVar), bindee: fa1_s, tail: pull }
            .build(&mut arena, None);
        let src_p: VPatId = src.build(&mut arena, None);
        let fa0_s = StackVar.build(&mut arena, None);
        let fold_body =
            Let { binder: Cons(src_p, StackVar), bindee: fa0_s, tail: fa1 }.build(&mut arena, None);

        let call_s0 = StackVar.build(&mut arena, None);
        let zero: ValueId = Literal::Integer(IntegerLiteral::Int(0)).build(&mut arena, None);
        let call_s1 = Cons(zero, call_s0).build(&mut arena, None);
        let s0_u: ValueId = s0_def.build(&mut arena, None);
        let call_s2 = Cons(s0_u, call_s1).build(&mut arena, None);
        let top_call = CallProc { procedure: fold, stack: call_s2 }.build(&mut arena, None);
        let let_fold = LetProc {
            procedure: fold,
            recursive: true,
            stack: StackVar,
            body: fold_body,
            tail: top_call,
        }
        .build(&mut arena, None);
        let s0_pat: VPatId = s0_def.build(&mut arena, None);
        let root = Let { binder: s0_pat, bindee: s0_clos, tail: let_fold }.build(&mut arena, None);

        FragmentProgram::try_new(SpsProgram::new(arena, root), SpsFragment::BranchJoin).unwrap()
    }

    #[test]
    fn specializes_stream_consumer_and_leaves_escaping_stream_untouched() {
        let fused =
            Normalizer.run_infallible(Specializer.run_infallible(build_stream_pipeline(false)));
        let inner = &fused.as_program().arena().inner;
        assert!(
            !inner.values.iter().any(|(_, v)| matches!(v, Value::Ext(ValueExt::Closure(_)))),
            "fused range+fold must eliminate all stream closures"
        );
        assert!(
            !inner.stacks.iter().any(|(_, s)| matches!(s, Stack::Ext(StackExt::Kont(_)))),
            "fused range+fold must eliminate pull continuations"
        );
        assert!(
            !inner.compus.iter().any(|(_, c)| matches!(c, Computation::CoprodMatch(_))),
            "fused range+fold must eliminate Step dispatch"
        );

        let escaped =
            Normalizer.run_infallible(Specializer.run_infallible(build_stream_pipeline(true)));
        let inner_esc = &escaped.as_program().arena().inner;
        assert!(
            inner_esc.values.iter().any(|(_, v)| matches!(v, Value::Ext(ValueExt::Closure(_)))),
            "escaping stream parameter must not be specialized"
        );
    }

    #[test]
    fn a_copied_parameter_stems_from_the_let_of_the_original() {
        /// The variable of every argument let, by the number of the let.
        fn parameters(program: &FragmentProgram) -> Vec<(usize, DefId)> {
            let arena = program.as_program().arena();
            let parameter = |(id, compu): (CompuId, &Computation)| {
                let Computation::LetArg(Let { binder: Cons(pattern, _), .. }) = compu else {
                    return None;
                };
                let ValuePattern::Var(variable) = arena.inner.vpats[pattern] else { return None };
                Some((arena.admin.number(id.into())?, variable))
            };
            arena.inner.compus.iter().filter_map(parameter).collect()
        }
        let program = build_stream_pipeline(false).numbered().program;
        let before: HashMap<_, _> = parameters(&program).into_iter().collect();
        let program = Specializer.run_infallible(program);
        let after = parameters(&program);
        assert!(after.len() > before.len());
        let renamed = &program.as_program().arena().admin.renamed;
        for (number, variable) in after {
            let mut names =
                std::iter::successors(Some(variable), |name| renamed.get(name).copied());
            assert!(names.any(|name| name == before[&number]), "{variable:?} from {number}");
        }
    }
}
