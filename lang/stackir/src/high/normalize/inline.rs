//! Bounded cost and free-variable analysis for multi-use inlining of small closures and comatches.

use super::super::{syntax::*, traverse::EntityId, variables::Vars as _};

/// Conservative per-body cost limit for duplicating a non-recursive closure or selected comatch
/// arm across multiple force sites.
pub(super) const MAX_INLINE_COST: usize = 12;

/// Expanded per-body cost limit for higher-order CPS combinators that force a `LetArg`-bound
/// continuation or callback parameter (e.g. `elements/at`, checked typed views), where inlining
/// beta-reduces caller closures and folds constant layout parameters.
pub(super) const MAX_CPS_INLINE_COST: usize = 44;

/// Maximum nesting depth of multi-use inlining to prevent chained exponential expansion while
/// allowing linear monadic `do`-chains to inline through their `.bind` and `.return` steps.
pub(super) const MAX_INLINE_DEPTH: usize = 8;

/// Summary of an inlinable small body, computed in `O(limit)` time without native recursion.
pub(super) struct SmallBodySummary {
    pub cost: usize,
    pub free: Vec<DefId>,
}

enum WorkItem {
    Enter(EntityId),
    BindDef(DefId),
    BindPattern(VPatId),
    PopBound(usize),
}

/// Select the multi-use inlining cost budget for `body`, granting [`MAX_CPS_INLINE_COST`] when
/// `body` accepts leading `LetArg` value parameters and directly forces at least one of them.
pub(super) fn inline_cost_limit(arena: &SpsInnerArena, mut body: CompuId) -> usize {
    let mut params = Vec::new();
    while let Computation::LetArg(Let { binder: Cons(pat, StackVar), bindee, tail }) =
        arena.compus[&body]
        && matches!(arena.stacks[&bindee], Stack::Var(StackVar))
    {
        if let ValuePattern::Var(def) = arena.vpats[&pat] {
            params.push(def);
        }
        body = tail;
    }
    if !params.is_empty() && forces_any_param(arena, body, &params) {
        MAX_CPS_INLINE_COST
    } else {
        MAX_INLINE_COST
    }
}

fn forces_any_param(arena: &SpsInnerArena, root: CompuId, params: &[DefId]) -> bool {
    let mut work = vec![root];
    let mut steps = 0usize;
    while let Some(id) = work.pop() {
        steps += 1;
        if steps > MAX_CPS_INLINE_COST * 4 {
            return false;
        }
        match &arena.compus[&id] {
            | Computation::Ext(CompuExt::Force(SForce { thunk, .. })) => {
                if let Value::Var(def) = arena.values[thunk]
                    && params.contains(&def)
                {
                    return true;
                }
            }
            | Computation::LetValue(Let { tail, .. })
            | Computation::ProductMatch(SProductMatch { body: tail, .. })
            | Computation::LetArg(Let { tail, .. })
            | Computation::LetStack(Let { tail, .. })
            | Computation::Memory(
                MemoryStep::Load { next: tail, .. } | MemoryStep::Store { next: tail, .. },
            ) => work.push(*tail),
            | Computation::Compare(CompareBranch { when_true, when_false, .. }) => {
                work.push(*when_false);
                work.push(*when_true);
            }
            | Computation::CoprodMatch(SCoprodMatch { arms, .. }) => {
                work.extend(arms.iter().map(|arm| arm.tail));
            }
            | Computation::CoCase(SCoMatch { arms, .. }) => {
                work.extend(arms.iter().map(|arm| arm.tail));
            }
            | Computation::Ext(CompuExt::LetProc(LetProc {
                recursive: false, body, tail, ..
            })) => {
                work.push(*tail);
                work.push(*body);
            }
            | Computation::Hole(_)
            | Computation::ExternCall(_)
            | Computation::Ext(
                CompuExt::Ret(_)
                | CompuExt::Fix(_)
                | CompuExt::LetProc(LetProc { recursive: true, .. })
                | CompuExt::CallProc(_),
            ) => {}
        }
    }
    false
}

/// Whether a non-recursive procedure body is a bounded higher-order CPS combinator (accepts
/// leading `LetArg` parameters and forces at least one) eligible for multi-use inlining.
pub(super) fn is_small_cps_procedure(arena: &SpsInnerArena, body: CompuId) -> bool {
    let limit = inline_cost_limit(arena, body);
    limit == MAX_CPS_INLINE_COST && analyze_small_body(arena, body, limit).is_some()
}

/// Whether a closure body is eligible for multi-use inlining: either a small non-recursive body,
/// or a comatch over the ambient stack with at least one small non-recursive arm.
pub(super) fn is_small_closure(arena: &SpsInnerArena, body: CompuId) -> bool {
    match &arena.compus[&body] {
        | Computation::CoCase(SCoMatch { scrut, arms })
            if matches!(arena.stacks[scrut], Stack::Var(StackVar)) =>
        {
            arms.iter().any(|arm| {
                let limit = inline_cost_limit(arena, arm.tail);
                analyze_small_body(arena, arm.tail, limit).is_some()
            })
        }
        | _ => {
            let limit = inline_cost_limit(arena, body);
            analyze_small_body(arena, body, limit).is_some()
        }
    }
}

/// Measure cost and free definitions of `root` independently of stack placement. Return `None` as soon as
/// recursion (`SFix` or recursive `LetProc`) is encountered or `cost` exceeds `limit`.
pub(super) fn analyze_small_body(
    arena: &SpsInnerArena, root: CompuId, limit: usize,
) -> Option<SmallBodySummary> {
    let mut work = vec![WorkItem::Enter(EntityId::Computation(root))];
    let mut bound: Vec<DefId> = Vec::new();
    let mut free: Vec<DefId> = Vec::new();
    let mut cost = 0usize;

    let mut charge = |delta: usize| -> bool {
        cost = cost.saturating_add(delta);
        cost <= limit
    };

    while let Some(item) = work.pop() {
        match item {
            | WorkItem::BindDef(def) => bound.push(def),
            | WorkItem::BindPattern(pat) => bound.extend(pat.vars(arena)),
            | WorkItem::PopBound(depth) => bound.truncate(depth),
            | WorkItem::Enter(EntityId::Pattern(_)) => {}
            | WorkItem::Enter(EntityId::Value(id)) => match &arena.values[&id] {
                | Value::Var(def) => {
                    if !bound.contains(def) && !free.contains(def) {
                        free.push(*def);
                    }
                }
                | Value::Hole(_) | Value::Triv(_) => {}
                | Value::Literal(Literal::String(_)) => return None,
                | Value::Literal(_) => {}
                | Value::Ctor(Ctor(_, body)) => work.push(WorkItem::Enter((*body).into())),
                | Value::VCons(VCons { items, .. }) => {
                    work.extend(items.iter().rev().map(|&v| WorkItem::Enter(v.into())));
                }
                | Value::Primitive(Primitive { operands, .. }) => {
                    work.push(WorkItem::Enter(operands[1].into()));
                    work.push(WorkItem::Enter(operands[0].into()));
                }
                | Value::AddrOffset(AddrOffset { base, displacement }) => {
                    work.push(WorkItem::Enter((*displacement).into()));
                    work.push(WorkItem::Enter((*base).into()));
                }
                | Value::Ext(ValueExt::Closure(Closure { body, .. })) => {
                    if arena.builtin_functions.get(id).is_none() {
                        if !charge(1) {
                            return None;
                        }
                        work.push(WorkItem::Enter((*body).into()));
                    }
                }
            },
            | WorkItem::Enter(EntityId::Stack(id)) => match &arena.stacks[&id] {
                | Stack::Var(_) => {}
                | Stack::Arg(Cons(value, rest)) => {
                    work.push(WorkItem::Enter((*rest).into()));
                    work.push(WorkItem::Enter((*value).into()));
                }
                | Stack::Tag(Cons(_, rest)) => work.push(WorkItem::Enter((*rest).into())),
                | Stack::Ext(StackExt::Kont(Kont { binder, body })) => {
                    if !charge(1) {
                        return None;
                    }
                    let depth = bound.len();
                    work.push(WorkItem::PopBound(depth));
                    work.push(WorkItem::Enter((*body).into()));
                    work.push(WorkItem::BindPattern(*binder));
                }
            },
            | WorkItem::Enter(EntityId::Computation(id)) => {
                if !visit_compu(arena, id, &bound, &mut free, &mut work, &mut charge) {
                    return None;
                }
            }
        }
    }

    Some(SmallBodySummary { cost, free })
}

fn visit_compu(
    arena: &SpsInnerArena, id: CompuId, bound: &[DefId], free: &mut Vec<DefId>,
    work: &mut Vec<WorkItem>, charge: &mut impl FnMut(usize) -> bool,
) -> bool {
    let depth = bound.len();
    match &arena.compus[&id] {
        | Computation::Ext(CompuExt::Fix(_))
        | Computation::Ext(CompuExt::LetProc(LetProc { recursive: true, .. }))
        | Computation::ExternCall(_) => return false,
        | Computation::Hole(SHole(stack)) => {
            if !charge(1) {
                return false;
            }
            work.push(WorkItem::Enter((*stack).into()));
        }
        | Computation::Ext(CompuExt::Ret(SReturn { stack, value })) => {
            if !charge(1) {
                return false;
            }
            work.push(WorkItem::Enter((*value).into()));
            work.push(WorkItem::Enter((*stack).into()));
        }
        | Computation::Ext(CompuExt::Force(SForce { thunk, stack })) => {
            if arena.builtin_functions.get(*thunk).is_some() {
                if !charge(1) {
                    return false;
                }
                work.push(WorkItem::Enter((*stack).into()));
            } else {
                if !charge(2) {
                    return false;
                }
                work.push(WorkItem::Enter((*stack).into()));
                work.push(WorkItem::Enter((*thunk).into()));
            }
        }
        | Computation::Ext(CompuExt::LetProc(LetProc {
            procedure,
            recursive: false,
            body,
            tail,
            ..
        })) => {
            if !charge(1) {
                return false;
            }
            work.push(WorkItem::PopBound(depth));
            work.push(WorkItem::Enter((*tail).into()));
            work.push(WorkItem::BindDef(*procedure));
            work.push(WorkItem::Enter((*body).into()));
        }
        | Computation::Ext(CompuExt::CallProc(CallProc { procedure, stack })) => {
            if !charge(2) {
                return false;
            }
            if !bound.contains(procedure) && !free.contains(procedure) {
                free.push(*procedure);
            }
            work.push(WorkItem::Enter((*stack).into()));
        }
        | Computation::LetValue(Let { binder, bindee, tail })
        | Computation::ProductMatch(SProductMatch { scrut: bindee, binder, body: tail }) => {
            if !charge(1) {
                return false;
            }
            work.push(WorkItem::PopBound(depth));
            work.push(WorkItem::Enter((*tail).into()));
            work.push(WorkItem::BindPattern(*binder));
            work.push(WorkItem::Enter((*bindee).into()));
        }
        | Computation::LetArg(Let { binder: Cons(binder, _), bindee, tail }) => {
            if !charge(1) {
                return false;
            }
            work.push(WorkItem::PopBound(depth));
            work.push(WorkItem::Enter((*tail).into()));
            work.push(WorkItem::BindPattern(*binder));
            work.push(WorkItem::Enter((*bindee).into()));
        }
        | Computation::LetStack(Let { bindee, tail, .. }) => {
            // Naming a frame or guarding a branch costs nothing in any fragment.
            work.push(WorkItem::Enter((*tail).into()));
            work.push(WorkItem::Enter((*bindee).into()));
        }
        | Computation::Memory(MemoryStep::Load { address, result, next, .. }) => {
            if !charge(1) {
                return false;
            }
            work.push(WorkItem::PopBound(depth));
            work.push(WorkItem::Enter((*next).into()));
            work.push(WorkItem::BindPattern(*result));
            work.push(WorkItem::Enter((*address).into()));
        }
        | Computation::Memory(MemoryStep::Store { address, value, next, .. }) => {
            if !charge(1) {
                return false;
            }
            work.push(WorkItem::Enter((*next).into()));
            work.push(WorkItem::Enter((*value).into()));
            work.push(WorkItem::Enter((*address).into()));
        }
        | Computation::Compare(CompareBranch { operands, when_true, when_false, .. }) => {
            if !charge(2) {
                return false;
            }
            work.push(WorkItem::Enter((*when_false).into()));
            work.push(WorkItem::Enter((*when_true).into()));
            work.push(WorkItem::Enter(operands[1].into()));
            work.push(WorkItem::Enter(operands[0].into()));
        }
        | Computation::CoprodMatch(SCoprodMatch { scrut, arms }) => {
            if !charge(1 + arms.len()) {
                return false;
            }
            for arm in arms.iter().rev() {
                work.push(WorkItem::PopBound(depth));
                work.push(WorkItem::Enter(arm.tail.into()));
                work.push(WorkItem::BindPattern(arm.binder));
            }
            work.push(WorkItem::Enter((*scrut).into()));
        }
        | Computation::CoCase(SCoMatch { scrut, arms }) => {
            if !charge(1 + arms.len()) {
                return false;
            }
            for arm in arms.iter().rev() {
                work.push(WorkItem::Enter(arm.tail.into()));
            }
            work.push(WorkItem::Enter((*scrut).into()));
        }
    }
    true
}
