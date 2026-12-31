//! Polarity-directed arity raising for pure curried closures and recursive fixed points.
//!
//! When a value-bound closure `{ <peel k> -> • @ { <peel m> -> inner_body } }` returns its inner
//! lambda immediately after peeling `k` leading `LetArg`s (with no intervening effects), we factor
//! the uncurried body into a second-class `letproc f_worker` taking all `k + m` arguments at once
//! and leave a tiny curried forwarding wrapper for any partial or escaping uses.
//!
//! Under `BranchJoin` and `Duplicating`, saturated calls `f ! a_1..a_k :: (kont g -> g ! b_1..b_m
//! :: S)` jump straight to `f_worker` without allocating the intermediate closure. The same rewrite
//! applies to recursive `SFix` definitions whose every self-call is saturated and non-escaping.
//! Effectful curried functions (with work between the two parameter groups) stay untouched.

use super::{
    super::{syntax::*, traverse::EntityId, variables::Vars as _},
    branch_joins::{BjNode, build_call_proc_args, is_discardable, mentions_def},
};
use crate::{
    SpsFragment,
    protocol::{StackProtocol, ValueProtocol},
    remark::Rule,
};
use zydeco_foundation::fold::{Explicit, Folder, Step};

const MAX_UNCURRY_ARITY: usize = 16;

pub(super) fn uncurry(arena: &mut SpsArena, root: CompuId, fragment: SpsFragment) -> CompuId {
    let EntityId::Computation(new_root) =
        Explicit::run(&mut UncurryFolder { arena, fragment }, root.into())
    else {
        unreachable!("root remains a computation")
    };
    new_root
}

struct UncurryFolder<'a> {
    arena: &'a mut SpsArena,
    fragment: SpsFragment,
}

struct UcFrame {
    node: BjNode,
    position: usize,
}

impl Folder for UncurryFolder<'_> {
    type Input = EntityId;
    type Output = EntityId;
    type Frame = UcFrame;

    fn enter(&mut self, input: EntityId) -> Step<Self> {
        let node = match input {
            | EntityId::Pattern(id) => return Step::Return(id.into()),
            | EntityId::Value(id) => BjNode::Value(id, self.arena.inner.values[&id].clone()),
            | EntityId::Stack(id) => BjNode::Stack(id, self.arena.inner.stacks[&id].clone()),
            | EntityId::Computation(id) => {
                BjNode::Computation(id, self.arena.inner.compus[&id].clone())
            }
        };
        self.advance(UcFrame { node, position: 0 })
    }

    fn resume(&mut self, mut frame: UcFrame, child: EntityId) -> Step<Self> {
        frame.node.set_child(frame.position, child);
        frame.position += 1;
        self.advance(frame)
    }
}

impl UncurryFolder<'_> {
    fn advance(&mut self, frame: UcFrame) -> Step<Self> {
        if let Some(child) = frame.node.child(frame.position) {
            return Step::Call { input: child, frame };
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
        match compu {
            | Computation::LetValue(let_val) => {
                self.arena.inner.compus.replace_existing(id, let_val.clone().into());
                self.try_uncurry_let(id, let_val).unwrap_or(id)
            }
            | Computation::Ext(CompuExt::Fix(fix)) => {
                self.arena.inner.compus.replace_existing(id, fix.clone().into());
                self.try_uncurry_fix(id, fix).unwrap_or(id)
            }
            | other => {
                self.arena.inner.compus.replace_existing(id, other);
                id
            }
        }
    }

    fn try_uncurry_let(&mut self, let_id: CompuId, let_val: LetValue) -> Option<CompuId> {
        let ValuePattern::Var(f_def) = self.arena.inner.vpats[&let_val.binder] else {
            return None;
        };
        if self.arena.inner.builtin_functions.get(let_val.bindee).is_some()
            || !mentions_def(&self.arena.inner, let_val.tail.into(), f_def)
        {
            return None;
        }
        let Value::Ext(ValueExt::Closure(Closure { stack: StackVar, body: outer_body })) =
            self.arena.inner.values[&let_val.bindee]
        else {
            return None;
        };

        let shape = match_curried_shape(&self.arena.inner, outer_body)?;
        let k = shape.outer_args.len();
        let m = shape.inner_args.len();
        let site = self.arena.admin.term_site(let_id);
        self.arena.admin.remark(site, Rule::Uncurried);
        let f_name = self.arena.admin.def_name(&f_def);
        let worker_def = self
            .arena
            .admin
            .alloc_renamed(f_def, VarName::new(format!("{}_worker", f_name.as_str())));

        let outer_proto = match self.arena.inner.value_protocols.get(let_val.bindee) {
            | Some(ValueProtocol::Thunk(stack)) => Some((**stack).clone()),
            | _ => None,
        };
        let inner_proto = match self.arena.inner.value_protocols.get(shape.inner_closure) {
            | Some(ValueProtocol::Thunk(stack)) => Some((**stack).clone()),
            | _ => None,
        };
        let (worker_proto, wrapper_inner_proto) = derive_protocols(
            &self.arena.inner,
            &shape.outer_args,
            &shape.inner_args,
            outer_proto.as_ref(),
            inner_proto.as_ref(),
        );

        let wrapper_arg_pats =
            collect_arg_pats(&self.arena.inner, &shape.outer_args, &shape.inner_args);
        let wrapper = build_forwarding_wrapper(
            self.arena,
            self.fragment,
            worker_def,
            &wrapper_arg_pats,
            k,
            outer_proto,
            wrapper_inner_proto,
            site,
        );
        let worker_body =
            chain_let_args(&mut self.arena.inner, &shape.outer_args, &shape.inner_args);

        let tail = if self.fragment != SpsFragment::Full {
            let calls = find_saturated_calls(&self.arena.inner, let_val.tail, f_def, k, m, false)
                .unwrap_or_default();
            for call in calls {
                rewrite_saturated_call(&mut self.arena.inner, call, worker_def);
            }
            if mentions_def(&self.arena.inner, let_val.tail.into(), f_def) {
                Let { binder: let_val.binder, bindee: wrapper, tail: let_val.tail }
                    .build(self.arena, site)
            } else {
                let_val.tail
            }
        } else {
            Let { binder: let_val.binder, bindee: wrapper, tail: let_val.tail }
                .build(self.arena, site)
        };

        let let_proc = LetProc {
            procedure: worker_def,
            recursive: false,
            stack: StackVar,
            body: worker_body,
            tail,
        }
        .build(self.arena, site);
        if let Some(proto) = worker_proto {
            self.arena.inner.compu_protocols.insert_new(let_proc, proto);
        }
        Some(let_proc)
    }

    fn try_uncurry_fix(&mut self, fix_id: CompuId, fix: SFix) -> Option<CompuId> {
        if self.fragment == SpsFragment::Full {
            return None;
        }
        let shape = match_curried_shape(&self.arena.inner, fix.body)?;
        let k = shape.outer_args.len();
        let m = shape.inner_args.len();
        let calls =
            find_saturated_calls(&self.arena.inner, shape.inner_body, fix.param, k, m, true)?;

        let site = self.arena.admin.term_site(fix_id);
        self.arena.admin.remark(site, Rule::Uncurried);
        let f_name = self.arena.admin.def_name(&fix.param);
        let worker_def = self
            .arena
            .admin
            .alloc_renamed(fix.param, VarName::new(format!("{}_worker", f_name.as_str())));

        let outer_proto = self.arena.inner.compu_protocols.get(fix_id).cloned();
        let inner_proto = match self.arena.inner.value_protocols.get(shape.inner_closure) {
            | Some(ValueProtocol::Thunk(stack)) => Some((**stack).clone()),
            | _ => None,
        };
        let (worker_proto, wrapper_inner_proto) = derive_protocols(
            &self.arena.inner,
            &shape.outer_args,
            &shape.inner_args,
            outer_proto.as_ref(),
            inner_proto.as_ref(),
        );

        let wrapper_arg_pats =
            collect_arg_pats(&self.arena.inner, &shape.outer_args, &shape.inner_args);
        let recursive = !calls.is_empty();
        for call in calls {
            rewrite_saturated_call(&mut self.arena.inner, call, worker_def);
        }

        let wrapper = build_forwarding_wrapper(
            self.arena,
            self.fragment,
            worker_def,
            &wrapper_arg_pats,
            k,
            outer_proto,
            wrapper_inner_proto,
            site,
        );
        let worker_body =
            chain_let_args(&mut self.arena.inner, &shape.outer_args, &shape.inner_args);

        let tail = if let Some(sat_init) = match_saturated_stack(&self.arena.inner, fix.stack, k, m)
        {
            let stack = rebuild_saturated_stack(&mut self.arena.inner, sat_init);
            CallProc { procedure: worker_def, stack }.build(self.arena, site)
        } else {
            let wrap_def = self.arena.admin.alloc_like(fix.param);
            let wrap_pat: VPatId = wrap_def.build(self.arena, None);
            if let Some(proto) = self.arena.inner.value_protocols.get(wrapper).cloned() {
                self.arena.inner.pattern_protocols.insert_new(wrap_pat, proto);
            }
            let wrap_val: ValueId = wrap_def.build(self.arena, site);
            let force = SForce { thunk: wrap_val, stack: fix.stack }.build(self.arena, site);
            Let { binder: wrap_pat, bindee: wrapper, tail: force }.build(self.arena, site)
        };

        let let_proc =
            LetProc { procedure: worker_def, recursive, stack: StackVar, body: worker_body, tail }
                .build(self.arena, site);
        if let Some(proto) = worker_proto {
            self.arena.inner.compu_protocols.insert_new(let_proc, proto);
        }
        Some(let_proc)
    }
}

struct CurriedShape {
    outer_args: Vec<CompuId>,
    inner_closure: ValueId,
    inner_args: Vec<CompuId>,
    inner_body: CompuId,
}

fn match_curried_shape(arena: &SpsInnerArena, outer_body: CompuId) -> Option<CurriedShape> {
    let (outer_args, outer_tail) = peel_let_args(arena, outer_body, MAX_UNCURRY_ARITY);
    if outer_args.is_empty() {
        return None;
    }
    let Computation::Ext(CompuExt::Ret(SReturn { stack, value: inner_closure })) =
        arena.compus[&outer_tail]
    else {
        return None;
    };
    if !matches!(arena.stacks[&stack], Stack::Var(StackVar))
        || arena.builtin_functions.get(inner_closure).is_some()
    {
        return None;
    }
    let Value::Ext(ValueExt::Closure(Closure { stack: StackVar, body: inner_entry })) =
        arena.values[&inner_closure]
    else {
        return None;
    };
    let (inner_args, inner_body) =
        peel_let_args(arena, inner_entry, MAX_UNCURRY_ARITY - outer_args.len());
    if inner_args.is_empty()
        || is_direct_forwarding_call(arena, &outer_args, &inner_args, inner_body)
    {
        return None;
    }
    Some(CurriedShape { outer_args, inner_closure, inner_args, inner_body })
}

fn peel_let_args(
    arena: &SpsInnerArena, mut cursor: CompuId, max: usize,
) -> (Vec<CompuId>, CompuId) {
    let mut args = Vec::new();
    while args.len() < max
        && let Computation::LetArg(Let { binder: Cons(_, StackVar), bindee, tail }) =
            arena.compus[&cursor]
        && matches!(arena.stacks[&bindee], Stack::Var(StackVar))
    {
        args.push(cursor);
        cursor = tail;
    }
    (args, cursor)
}

fn is_direct_forwarding_call(
    arena: &SpsInnerArena, outer_args: &[CompuId], inner_args: &[CompuId], inner_body: CompuId,
) -> bool {
    let mut expected = Vec::with_capacity(outer_args.len() + inner_args.len());
    for &arg_id in outer_args.iter().chain(inner_args) {
        let Computation::LetArg(Let { binder: Cons(pat, StackVar), .. }) = arena.compus[&arg_id]
        else {
            return false;
        };
        let ValuePattern::Var(def) = arena.vpats[&pat] else {
            return false;
        };
        expected.push(def);
    }

    let mut cursor = inner_body;
    let mut full_defs = Vec::new();
    while let Computation::LetStack(Let { binder: StackVar, bindee, tail }) = arena.compus[&cursor]
    {
        let Stack::Arg(Cons(val, rest)) = arena.stacks[&bindee] else {
            return false;
        };
        if !matches!(arena.stacks[&rest], Stack::Var(StackVar)) {
            return false;
        }
        let Value::Var(def) = arena.values[&val] else {
            return false;
        };
        full_defs.push(def);
        cursor = tail;
    }
    let Computation::Ext(CompuExt::CallProc(CallProc { mut stack, .. })) = arena.compus[&cursor]
    else {
        return false;
    };
    if !full_defs.is_empty() {
        full_defs.reverse();
        return matches!(arena.stacks[&stack], Stack::Var(StackVar)) && full_defs == expected;
    }
    for &def in &expected {
        let Stack::Arg(Cons(val, rest)) = arena.stacks[&stack] else {
            return false;
        };
        if !matches!(arena.values[&val], Value::Var(v) if v == def) {
            return false;
        }
        stack = rest;
    }
    matches!(arena.stacks[&stack], Stack::Var(StackVar))
}

fn collect_arg_pats(
    arena: &SpsInnerArena, outer_args: &[CompuId], inner_args: &[CompuId],
) -> Vec<VPatId> {
    outer_args
        .iter()
        .chain(inner_args)
        .map(|&arg_id| {
            let Computation::LetArg(Let { binder: Cons(pat, StackVar), .. }) =
                arena.compus[&arg_id]
            else {
                unreachable!("peeled node is LetArg")
            };
            pat
        })
        .collect()
}

fn chain_let_args(
    arena: &mut SpsInnerArena, outer_args: &[CompuId], inner_args: &[CompuId],
) -> CompuId {
    let last_outer = *outer_args.last().expect("outer_args is non-empty");
    let first_inner = inner_args[0];
    let Computation::LetArg(mut let_arg) = arena.compus[&last_outer].clone() else {
        unreachable!("peeled node is LetArg")
    };
    let_arg.tail = first_inner;
    arena.compus.replace_existing(last_outer, let_arg.into());
    outer_args[0]
}

#[allow(clippy::too_many_arguments)]
fn build_forwarding_wrapper(
    arena: &mut SpsArena, fragment: SpsFragment, worker_def: DefId, arg_pats: &[VPatId],
    outer_len: usize, outer_proto: Option<StackProtocol>, inner_proto: Option<StackProtocol>,
    site: Option<crate::ir::TermId>,
) -> ValueId {
    let mut fresh_defs = Vec::with_capacity(arg_pats.len());
    let mut fresh_pats = Vec::with_capacity(arg_pats.len());
    for &orig_pat in arg_pats {
        let fresh = match arena.inner.vpats[&orig_pat] {
            | ValuePattern::Var(def) => arena.admin.alloc_like(def),
            | _ => arena.admin.alloc_def(VarName::new("arg")),
        };
        let pat: VPatId = fresh.build(arena, None);
        if let Some(proto) = arena.inner.pattern_protocols.get(orig_pat).cloned() {
            arena.inner.pattern_protocols.insert_new(pat, proto);
        }
        fresh_defs.push(fresh);
        fresh_pats.push(pat);
    }

    let args: Vec<ValueId> = fresh_defs.iter().map(|&def| def.build(arena, site)).collect();
    let mut inner_body =
        build_call_proc_args(arena, fragment, worker_def, &args, site).build(arena, site);
    for &pat in fresh_pats[outer_len..].iter().rev() {
        let s = StackVar.build(arena, site);
        inner_body =
            Let { binder: Cons(pat, StackVar), bindee: s, tail: inner_body }.build(arena, site);
    }
    let inner_closure = Closure { stack: StackVar, body: inner_body }.build(arena, site);
    if let Some(proto) = inner_proto {
        arena
            .inner
            .value_protocols
            .insert_new(inner_closure, ValueProtocol::Thunk(Box::new(proto)));
    }

    let ret_stack = StackVar.build(arena, site);
    let mut outer_body = SReturn { stack: ret_stack, value: inner_closure }.build(arena, site);
    for &pat in fresh_pats[..outer_len].iter().rev() {
        let s = StackVar.build(arena, site);
        outer_body =
            Let { binder: Cons(pat, StackVar), bindee: s, tail: outer_body }.build(arena, site);
    }
    let outer_closure = Closure { stack: StackVar, body: outer_body }.build(arena, site);
    if let Some(proto) = outer_proto {
        arena
            .inner
            .value_protocols
            .insert_new(outer_closure, ValueProtocol::Thunk(Box::new(proto)));
    }
    outer_closure
}

fn derive_protocols(
    arena: &SpsInnerArena, outer_args: &[CompuId], inner_args: &[CompuId],
    outer_proto: Option<&StackProtocol>, inner_proto: Option<&StackProtocol>,
) -> (Option<StackProtocol>, Option<StackProtocol>) {
    let mut outer_val_protos = Vec::with_capacity(outer_args.len());
    let mut cursor = outer_proto.map(StackProtocol::runtime_head);
    let mut extracted_inner = None;
    for &arg_id in outer_args {
        let pat_proto = arg_pattern_protocol(arena, arg_id);
        let (head, next) = match cursor {
            | Some(StackProtocol::Argument(val, rest)) => {
                (Some((**val).clone()), Some(rest.runtime_head()))
            }
            | _ => (None, None),
        };
        outer_val_protos.push(merge_opt_value_proto(pat_proto, head));
        cursor = next;
    }
    if let Some(StackProtocol::Continuation(val)) = cursor
        && let ValueProtocol::Thunk(stack) = val.as_ref()
    {
        extracted_inner = Some((**stack).clone());
    }

    let chosen_inner = inner_proto.cloned().or(extracted_inner);
    let mut inner_val_protos = Vec::with_capacity(inner_args.len());
    let mut inner_cursor = chosen_inner.as_ref().map(StackProtocol::runtime_head);
    for &arg_id in inner_args {
        let pat_proto = arg_pattern_protocol(arena, arg_id);
        let (head, next) = match inner_cursor {
            | Some(StackProtocol::Argument(val, rest)) => {
                (Some((**val).clone()), Some(rest.runtime_head()))
            }
            | _ => (None, None),
        };
        inner_val_protos.push(merge_opt_value_proto(pat_proto, head));
        inner_cursor = next;
    }
    let tail_proto = inner_cursor.cloned().unwrap_or(StackProtocol::Unknown);

    let any_known = !matches!(tail_proto, StackProtocol::Unknown)
        || outer_val_protos
            .iter()
            .chain(&inner_val_protos)
            .any(|p| !matches!(p, ValueProtocol::Unknown));
    let worker_proto = any_known.then(|| {
        outer_val_protos
            .into_iter()
            .chain(inner_val_protos)
            .rev()
            .fold(tail_proto, |rest, val| StackProtocol::Argument(Box::new(val), Box::new(rest)))
    });
    (worker_proto, chosen_inner)
}

fn arg_pattern_protocol(arena: &SpsInnerArena, arg_id: CompuId) -> Option<ValueProtocol> {
    let Computation::LetArg(Let { binder: Cons(pat, StackVar), .. }) = arena.compus[&arg_id] else {
        unreachable!("peeled node is LetArg")
    };
    arena.pattern_protocols.get(pat).cloned()
}

fn merge_opt_value_proto(
    first: Option<ValueProtocol>, second: Option<ValueProtocol>,
) -> ValueProtocol {
    match (first, second) {
        | (Some(a), Some(b)) => a.with_evidence(&b),
        | (Some(a), None) | (None, Some(a)) => a,
        | (None, None) => ValueProtocol::Unknown,
    }
}

struct SaturatedStack {
    /// Spine `Arg` node IDs for `a_1..a_k`, in outer-to-inner order.
    outer_arg_nodes: Vec<StackId>,
    /// Spine `Arg` node IDs for `b_1..b_m`, in outer-to-inner order.
    inner_arg_nodes: Vec<StackId>,
    /// Values `a_1..a_k` followed by `b_1..b_m`, checked for trap ordering.
    outer_values: Vec<ValueId>,
    inner_values: Vec<ValueId>,
    tail_stack: StackId,
}

struct SaturatedCall {
    call_id: CompuId,
    sat: SaturatedStack,
}

fn match_saturated_stack(
    arena: &SpsInnerArena, mut stack: StackId, k: usize, m: usize,
) -> Option<SaturatedStack> {
    let mut outer_arg_nodes = Vec::with_capacity(k);
    let mut outer_values = Vec::with_capacity(k);
    for _ in 0..k {
        let Stack::Arg(Cons(val, rest)) = arena.stacks[&stack] else {
            return None;
        };
        outer_arg_nodes.push(stack);
        outer_values.push(val);
        stack = rest;
    }
    let Stack::Ext(StackExt::Kont(Kont { binder, body })) = arena.stacks[&stack] else {
        return None;
    };
    let ValuePattern::Var(g) = arena.vpats[&binder] else {
        return None;
    };
    let Computation::Ext(CompuExt::Force(SForce { thunk, stack: mut inner_stack })) =
        arena.compus[&body]
    else {
        return None;
    };
    if !matches!(arena.values[&thunk], Value::Var(v) if v == g) {
        return None;
    }
    let mut inner_arg_nodes = Vec::with_capacity(m);
    let mut inner_values = Vec::with_capacity(m);
    for _ in 0..m {
        let Stack::Arg(Cons(val, rest)) = arena.stacks[&inner_stack] else {
            return None;
        };
        if mentions_def(arena, val.into(), g) {
            return None;
        }
        inner_arg_nodes.push(inner_stack);
        inner_values.push(val);
        inner_stack = rest;
    }
    if mentions_def(arena, inner_stack.into(), g) {
        return None;
    }
    // Preserve trapping-evaluation ordering: `outer_values` evaluate before `kont g` runs
    // `inner_values`, whereas the combined SPS argument spine constructs `inner_values` first.
    if outer_values.iter().any(|&v| !is_discardable(arena, v))
        && inner_values.iter().any(|&v| !is_discardable(arena, v))
    {
        return None;
    }
    Some(SaturatedStack {
        outer_arg_nodes,
        inner_arg_nodes,
        outer_values,
        inner_values,
        tail_stack: inner_stack,
    })
}

enum ScanWork {
    Visit(EntityId),
    Shadow(bool),
}

fn find_saturated_calls(
    arena: &SpsInnerArena, root: CompuId, target: DefId, k: usize, m: usize, strict: bool,
) -> Option<Vec<SaturatedCall>> {
    let mut calls = Vec::new();
    let mut shadow_depth = 0usize;
    let mut work = vec![ScanWork::Visit(root.into())];

    while let Some(item) = work.pop() {
        match item {
            | ScanWork::Shadow(push) => {
                if push {
                    shadow_depth += 1;
                } else {
                    shadow_depth -= 1;
                }
            }
            | ScanWork::Visit(entity) => {
                if shadow_depth > 0 {
                    continue;
                }
                match entity {
                    | EntityId::Value(vid) => {
                        if let Value::Var(def) = arena.values[&vid] {
                            if def == target && strict {
                                return None;
                            }
                            continue;
                        }
                        push_children(arena, entity, &mut work);
                    }
                    | EntityId::Computation(cid) => match &arena.compus[&cid] {
                        | Computation::Ext(CompuExt::Force(SForce { thunk, stack })) if matches!(arena.values[thunk], Value::Var(def) if def == target) => {
                            if let Some(sat) = match_saturated_stack(arena, *stack, k, m) {
                                for &v in sat.outer_values.iter().chain(&sat.inner_values) {
                                    work.push(ScanWork::Visit(v.into()));
                                }
                                work.push(ScanWork::Visit(sat.tail_stack.into()));
                                calls.push(SaturatedCall { call_id: cid, sat });
                            } else if strict {
                                return None;
                            } else {
                                push_children(arena, entity, &mut work);
                            }
                        }
                        | Computation::Ext(CompuExt::CallProc(CallProc { procedure, .. }))
                            if *procedure == target && strict =>
                        {
                            return None;
                        }
                        | _ => push_scoped_compu_children(arena, cid, target, &mut work),
                    },
                    | EntityId::Stack(sid) => {
                        if let Stack::Ext(StackExt::Kont(Kont { binder, body })) =
                            arena.stacks[&sid]
                        {
                            push_scoped_child(arena, body.into(), binder, target, &mut work);
                        } else {
                            push_children(arena, entity, &mut work);
                        }
                    }
                    | EntityId::Pattern(_) => {}
                }
            }
        }
    }
    Some(calls)
}

fn push_scoped_compu_children(
    arena: &SpsInnerArena, cid: CompuId, target: DefId, work: &mut Vec<ScanWork>,
) {
    match &arena.compus[&cid] {
        | Computation::LetValue(Let { binder, bindee, tail }) => {
            push_scoped_child(arena, (*tail).into(), *binder, target, work);
            work.push(ScanWork::Visit((*bindee).into()));
        }
        | Computation::LetArg(Let { binder: Cons(binder, _), bindee, tail }) => {
            push_scoped_child(arena, (*tail).into(), *binder, target, work);
            work.push(ScanWork::Visit((*bindee).into()));
        }
        | Computation::ProductMatch(SProductMatch { scrut, binder, body }) => {
            push_scoped_child(arena, (*body).into(), *binder, target, work);
            work.push(ScanWork::Visit((*scrut).into()));
        }
        | Computation::Memory(MemoryStep::Load { address, result, next, .. }) => {
            push_scoped_child(arena, (*next).into(), *result, target, work);
            work.push(ScanWork::Visit((*address).into()));
        }
        | Computation::CoprodMatch(SCoprodMatch { scrut, arms }) => {
            for arm in arms.iter().rev() {
                push_scoped_child(arena, arm.tail.into(), arm.binder, target, work);
            }
            work.push(ScanWork::Visit((*scrut).into()));
        }
        | Computation::Ext(CompuExt::Fix(SFix { param, stack, body })) => {
            push_def_scoped_child((*body).into(), *param == target, work);
            work.push(ScanWork::Visit((*stack).into()));
        }
        | Computation::Ext(CompuExt::LetProc(LetProc {
            procedure, recursive, body, tail, ..
        })) => {
            let shadows = *procedure == target;
            push_def_scoped_child((*tail).into(), shadows, work);
            push_def_scoped_child((*body).into(), *recursive && shadows, work);
        }
        | _ => push_children(arena, cid.into(), work),
    }
}

fn push_children(arena: &SpsInnerArena, entity: EntityId, work: &mut Vec<ScanWork>) {
    let node = entity.node(arena);
    let mut children = Vec::new();
    for pos in 0.. {
        let Some((child, _)) = node.child(pos) else { break };
        children.push(child);
    }
    for child in children.into_iter().rev() {
        work.push(ScanWork::Visit(child));
    }
}

fn push_scoped_child(
    arena: &SpsInnerArena, child: EntityId, binder: VPatId, target: DefId, work: &mut Vec<ScanWork>,
) {
    let shadows = binder.vars(arena).0.contains(&target);
    push_def_scoped_child(child, shadows, work);
}

fn push_def_scoped_child(child: EntityId, shadows: bool, work: &mut Vec<ScanWork>) {
    if shadows {
        work.push(ScanWork::Shadow(false));
        work.push(ScanWork::Visit(child));
        work.push(ScanWork::Shadow(true));
    } else {
        work.push(ScanWork::Visit(child));
    }
}

fn rebuild_saturated_stack(arena: &mut SpsInnerArena, sat: SaturatedStack) -> StackId {
    let inner_last = *sat.inner_arg_nodes.last().expect("inner_arg_nodes is non-empty");
    let Stack::Arg(Cons(v, _)) = arena.stacks[&inner_last] else {
        unreachable!("matched Arg node")
    };
    arena.stacks.replace_existing(inner_last, Cons(v, sat.tail_stack).into());
    for pair in sat.inner_arg_nodes.windows(2).rev() {
        let Stack::Arg(Cons(v, _)) = arena.stacks[&pair[0]] else {
            unreachable!("matched Arg node")
        };
        arena.stacks.replace_existing(pair[0], Cons(v, pair[1]).into());
    }
    let inner_first = sat.inner_arg_nodes[0];
    let outer_last = *sat.outer_arg_nodes.last().expect("outer_arg_nodes is non-empty");
    let Stack::Arg(Cons(v, _)) = arena.stacks[&outer_last] else {
        unreachable!("matched Arg node")
    };
    arena.stacks.replace_existing(outer_last, Cons(v, inner_first).into());
    for pair in sat.outer_arg_nodes.windows(2).rev() {
        let Stack::Arg(Cons(v, _)) = arena.stacks[&pair[0]] else {
            unreachable!("matched Arg node")
        };
        arena.stacks.replace_existing(pair[0], Cons(v, pair[1]).into());
    }
    sat.outer_arg_nodes[0]
}

fn rewrite_saturated_call(arena: &mut SpsInnerArena, call: SaturatedCall, worker_def: DefId) {
    let stack = rebuild_saturated_stack(arena, call.sat);
    arena.compus.replace_existing(call.call_id, CallProc { procedure: worker_def, stack }.into());
}

#[cfg(test)]
mod tests {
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
    struct Counts {
        procs: usize,
        recursive_procs: usize,
        calls: usize,
        fixes: usize,
        konts: usize,
        closures: usize,
    }

    impl Counts {
        fn collect(program: &FragmentProgram) -> Self {
            let mut counts = Self::default();
            Traversal { arena: &program.as_program().arena().inner }
                .run(program.as_program().root().into(), &mut counts);
            counts
        }
    }

    impl Visitor<Sps> for Counts {
        fn enter(&mut self, node: Node<'_>, _: Edge, occ: Occurrence) {
            if occ != Occurrence::First {
                return;
            }
            match node {
                | Node::Value(_, Value::Ext(ValueExt::Closure(_))) => self.closures += 1,
                | Node::Stack(_, Stack::Ext(StackExt::Kont(_))) => self.konts += 1,
                | Node::Computation(_, Computation::Ext(CompuExt::LetProc(lp))) => {
                    self.procs += 1;
                    if lp.recursive {
                        self.recursive_procs += 1;
                    }
                }
                | Node::Computation(_, Computation::Ext(CompuExt::CallProc(_))) => self.calls += 1,
                | Node::Computation(_, Computation::Ext(CompuExt::Fix(_))) => self.fixes += 1,
                | _ => {}
            }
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
        fn let_arg_typed(&mut self, def: DefId, proto: ValueProtocol, tail: CompuId) -> CompuId {
            let binder: VPatId = def.build(&mut self.arena, None);
            self.arena.inner.pattern_protocols.insert_new(binder, proto);
            let bindee = self.amb();
            Let { binder: Cons(binder, StackVar), bindee, tail }.build(&mut self.arena, None)
        }
        fn push_args(&mut self, args: &[ValueId], tail: StackId) -> StackId {
            args.iter().rev().fold(tail, |rest, &v| Cons(v, rest).build(&mut self.arena, None))
        }
        fn add(&mut self, lhs: ValueId, rhs: ValueId) -> ValueId {
            Primitive {
                operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Add),
                operands: [lhs, rhs],
            }
            .build(&mut self.arena, None)
        }
        fn sub(&mut self, lhs: ValueId, rhs: ValueId) -> ValueId {
            Primitive {
                operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Sub),
                operands: [lhs, rhs],
            }
            .build(&mut self.arena, None)
        }
        fn div(&mut self, lhs: ValueId, rhs: ValueId) -> ValueId {
            Primitive {
                operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Div),
                operands: [lhs, rhs],
            }
            .build(&mut self.arena, None)
        }
    }

    #[test]
    fn non_recursive_curried_let_raises_arity_and_is_idempotent_across_fragments() {
        let int_proto = ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int));
        for fragment in SpsFragment::ALL {
            let mut f = Fix::new();
            let fn_def = f.def("add");
            let x = f.def("x");
            let y = f.def("y");
            let xv = f.var(x);
            let yv = f.var(y);
            let sum = f.add(xv, yv);
            let ret_sum = f.ret(sum);
            let inner_body = f.let_arg_typed(y, int_proto.clone(), ret_sum);
            let inner_clos = f.closure(inner_body);
            let ret_inner = f.ret(inner_clos);
            let outer_body = f.let_arg_typed(x, int_proto.clone(), ret_inner);
            let outer_clos = f.closure(outer_body);
            f.arena.inner.value_protocols.insert_new(
                outer_clos,
                ValueProtocol::Thunk(Box::new(StackProtocol::Argument(
                    Box::new(int_proto.clone()),
                    Box::new(StackProtocol::Continuation(Box::new(ValueProtocol::Thunk(
                        Box::new(StackProtocol::Argument(
                            Box::new(int_proto.clone()),
                            Box::new(StackProtocol::Unknown),
                        )),
                    )))),
                ))),
            );
            let tail = if *fragment == SpsFragment::Full {
                let fv = f.var(fn_def);
                let amb = f.amb();
                let va = f.int(1);
                let fa = Cons(va, amb).build(&mut f.arena, None);
                let amb_f = f.amb();
                let call = f.force(fv, amb_f);
                Let { binder: StackVar, bindee: fa, tail: call }.build(&mut f.arena, None)
            } else {
                let mk_sat = |f: &mut Fix, a: i64, b: i64, rest: StackId| {
                    let g = f.def("g");
                    let gv = f.var(g);
                    let vb = f.int(b);
                    let s_in = f.push_args(&[vb], rest);
                    let f_in = f.force(gv, s_in);
                    let gp: VPatId = g.build(&mut f.arena, None);
                    let k = Kont { binder: gp, body: f_in }.build(&mut f.arena, None);
                    let fv = f.var(fn_def);
                    let va = f.int(a);
                    let s_out = f.push_args(&[va], k);
                    f.force(fv, s_out)
                };
                let r1 = f.def("r1");
                let r2 = f.def("r2");
                let r1v = f.var(r1);
                let r2v = f.var(r2);
                let fsum = f.add(r1v, r2v);
                let fret = f.ret(fsum);
                let r2p: VPatId = r2.build(&mut f.arena, None);
                let k2 = Kont { binder: r2p, body: fret }.build(&mut f.arena, None);
                let second = mk_sat(&mut f, 3, 4, k2);
                let r1p: VPatId = r1.build(&mut f.arena, None);
                let k1 = Kont { binder: r1p, body: second }.build(&mut f.arena, None);
                mk_sat(&mut f, 1, 2, k1)
            };
            let root = f.bind(fn_def, outer_clos, tail);
            let prog = FragmentProgram::try_new(SpsProgram::new(f.arena, root), *fragment).unwrap();
            let pass1 = Localizer.run(prog).unwrap();
            pass1.validate().unwrap();
            let c1 = Counts::collect(&pass1);
            assert!(c1.procs >= 1, "{fragment:?}: {c1:?}");
            if *fragment != SpsFragment::Full {
                assert_eq!(c1.closures, 0, "{fragment:?}: {c1:?}");
                assert_eq!(c1.calls, 2, "{fragment:?}: {c1:?}");
            }
            // Idempotence check: second Localizer run must not introduce another worker.
            let pass2 = Localizer.run(pass1).unwrap();
            pass2.validate().unwrap();
            assert_eq!(Counts::collect(&pass2), c1, "{fragment:?}: Localizer must be idempotent");
            let low = SpsLowConverter.run(pass2).unwrap();
            if *fragment != SpsFragment::Full {
                assert!(
                    !low.arena().inner.values.iter().any(|(_, v)| matches!(
                        v,
                        low::Value::Ext(low::ValueExt::ClosurePackage(_))
                    )),
                    "{fragment:?}: expected 0 closure packages"
                );
            }
        }
    }

    #[test]
    fn recursive_curried_fix_raises_arity_and_eliminates_closures() {
        let int_proto = ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int));
        for fragment in [SpsFragment::BranchJoin, SpsFragment::Duplicating] {
            let mut f = Fix::new();
            let f_def = f.def("countdown");
            let n = f.def("n");
            let acc = f.def("acc");
            let nv = f.var(n);
            let zero = f.int(0);
            let acc_v = f.var(acc);
            let base = f.ret(acc_v);
            let ns = f.var(n);
            let one1 = f.int(1);
            let n_next = f.sub(ns, one1);
            let aa = f.var(acc);
            let one2 = f.int(1);
            let acc_next = f.add(aa, one2);
            let g = f.def("g");
            let gv = f.var(g);
            let amb = f.amb();
            let s_in = f.push_args(&[acc_next], amb);
            let f_in = f.force(gv, s_in);
            let gp: VPatId = g.build(&mut f.arena, None);
            let kg = Kont { binder: gp, body: f_in }.build(&mut f.arena, None);
            let fv = f.var(f_def);
            let s_out = f.push_args(&[n_next], kg);
            let rec_call = f.force(fv, s_out);
            let cmp = CompareBranch {
                operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
                operands: [nv, zero],
                when_true: base,
                when_false: rec_call,
            }
            .build(&mut f.arena, None);
            let inner_tail = if fragment == SpsFragment::BranchJoin {
                let amb = f.amb();
                Let { binder: StackVar, bindee: amb, tail: cmp }.build(&mut f.arena, None)
            } else {
                cmp
            };
            let inner_body = f.let_arg_typed(acc, int_proto.clone(), inner_tail);
            let inner_clos = f.closure(inner_body);
            let ret_inner = f.ret(inner_clos);
            let outer_body = f.let_arg_typed(n, int_proto.clone(), ret_inner);

            let ig = f.def("ig");
            let igv = f.var(ig);
            let iamb = f.amb();
            let iz = f.int(0);
            let is_in = f.push_args(&[iz], iamb);
            let if_in = f.force(igv, is_in);
            let igp: VPatId = ig.build(&mut f.arena, None);
            let ikg = Kont { binder: igp, body: if_in }.build(&mut f.arena, None);
            let five = f.int(5);
            let init = f.push_args(&[five], ikg);
            let root =
                SFix { param: f_def, stack: init, body: outer_body }.build(&mut f.arena, None);
            let prog = FragmentProgram::try_new(SpsProgram::new(f.arena, root), fragment).unwrap();
            let opt = Localizer.run(prog).unwrap();
            opt.validate().unwrap();
            let c = Counts::collect(&opt);
            assert_eq!(c.fixes, 0, "{fragment:?}: {c:?}");
            assert_eq!(c.recursive_procs, 1, "{fragment:?}: {c:?}");
            assert_eq!(c.calls, 2, "{fragment:?}: {c:?}");
            assert_eq!(c.closures, 0, "{fragment:?}: {c:?}");
            assert_eq!(c.konts, 0, "{fragment:?}: {c:?}");
            let low = SpsLowConverter.run(opt).unwrap();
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
    fn mixed_partial_and_saturated_calls_keep_wrapper_and_flatten_saturated_call() {
        let mut f = Fix::new();
        let fn_def = f.def("mix");
        let x = f.def("x");
        let y = f.def("y");
        let xv = f.var(x);
        let yv = f.var(y);
        let sum = f.add(xv, yv);
        let r = f.ret(sum);
        let int_proto = ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int));
        let inner_body = f.let_arg_typed(y, int_proto.clone(), r);
        let inner_clos = f.closure(inner_body);
        let ret_inner = f.ret(inner_clos);
        let outer_body = f.let_arg_typed(x, int_proto, ret_inner);
        let outer_clos = f.closure(outer_body);

        // Partial call `mix 1` escaped into `ret`, alongside saturated call `mix 2 3`.
        let partial_var = f.def("partial");
        let pv = f.var(partial_var);
        let ret_p = f.ret(pv);
        let pp: VPatId = partial_var.build(&mut f.arena, None);
        let kp = Kont { binder: pp, body: ret_p }.build(&mut f.arena, None);
        let g = f.def("g");
        let gv = f.var(g);
        let three = f.int(3);
        let s_in = f.push_args(&[three], kp);
        let f_in = f.force(gv, s_in);
        let gp: VPatId = g.build(&mut f.arena, None);
        let kg = Kont { binder: gp, body: f_in }.build(&mut f.arena, None);
        let fv1 = f.var(fn_def);
        let two = f.int(2);
        let s_out = f.push_args(&[two], kg);
        let sat = f.force(fv1, s_out);
        let _ = sat;
        let fv_p = f.var(fn_def);
        let one = f.int(1);
        let amb = f.amb();
        let s_part = f.push_args(&[one], amb);
        let part_call = f.force(fv_p, s_part);
        let r1 = f.def("r1");
        let r1p: VPatId = r1.build(&mut f.arena, None);
        let kp2 = Kont { binder: r1p, body: part_call }.build(&mut f.arena, None);
        let g2 = f.def("g2");
        let g2v = f.var(g2);
        let three2 = f.int(3);
        let s_in2 = f.push_args(&[three2], kp2);
        let f_in2 = f.force(g2v, s_in2);
        let g2p: VPatId = g2.build(&mut f.arena, None);
        let kg2 = Kont { binder: g2p, body: f_in2 }.build(&mut f.arena, None);
        let fv2 = f.var(fn_def);
        let two2 = f.int(2);
        let s_out2 = f.push_args(&[two2], kg2);
        let tail = f.force(fv2, s_out2);
        let root = f.bind(fn_def, outer_clos, tail);
        let prog =
            FragmentProgram::try_new(SpsProgram::new(f.arena, root), SpsFragment::BranchJoin)
                .unwrap();
        let opt = Localizer.run(prog).unwrap();
        opt.validate().unwrap();
        let c = Counts::collect(&opt);
        assert!(c.procs >= 1, "worker must exist: {c:?}");
        assert!(c.calls >= 1, "saturated call jumps straight to worker: {c:?}");
        SpsLowConverter.run(opt).unwrap();
    }

    #[test]
    fn effectful_curried_escaping_fix_and_trapping_args_stay_untouched() {
        // 1. Effectful curried function (MemoryStep::Store between LetArg(x) and Ret(Closure)).
        let mut f = Fix::new();
        let fn_def = f.def("eff");
        let addr = f.def("addr");
        let x = f.def("x");
        let y = f.def("y");
        let yv = f.var(y);
        let ret_y = f.ret(yv);
        let int_proto = ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int));
        let inner_body = f.let_arg_typed(y, int_proto.clone(), ret_y);
        let inner_clos = f.closure(inner_body);
        let ret_inner = f.ret(inner_clos);
        let av = f.var(addr);
        let xv = f.var(x);
        let store = MemoryStep::Store {
            scalar: memory::MemoryScalar::Integer(IntegerType::Int),
            address: av,
            value: xv,
            next: ret_inner,
        }
        .build(&mut f.arena, None);
        let outer_body = f.let_arg_typed(x, int_proto.clone(), store);
        let outer_clos = f.closure(outer_body);
        let fn_v = f.var(fn_def);
        let ret_fn = f.ret(fn_v);
        let bound = f.bind(fn_def, outer_clos, ret_fn);
        let root = f.let_arg_typed(addr, ValueProtocol::Address, bound);
        let prog =
            FragmentProgram::try_new(SpsProgram::new(f.arena, root), SpsFragment::BranchJoin)
                .unwrap();
        let opt = Localizer.run(prog).unwrap();
        opt.validate().unwrap();
        assert_eq!(Counts::collect(&opt).procs, 0, "effectful curried fn must stay untouched");

        // 2. Escaping curried SFix.
        let mut f = Fix::new();
        let f_def = f.def("esc");
        let x = f.def("x");
        let y = f.def("y");
        let fv = f.var(f_def);
        let ret_f = f.ret(fv);
        let inner_body = f.let_arg_typed(y, int_proto.clone(), ret_f);
        let inner_clos = f.closure(inner_body);
        let ret_inner = f.ret(inner_clos);
        let outer_body = f.let_arg_typed(x, int_proto.clone(), ret_inner);
        let init = f.amb();
        let root = SFix { param: f_def, stack: init, body: outer_body }.build(&mut f.arena, None);
        let prog =
            FragmentProgram::try_new(SpsProgram::new(f.arena, root), SpsFragment::BranchJoin)
                .unwrap();
        let opt = Localizer.run(prog).unwrap();
        opt.validate().unwrap();
        assert_eq!(Counts::collect(&opt).fixes, 1, "escaping SFix must stay untouched");

        // 3. Trapping outer AND inner args must keep sequencing kont.
        let mut f = Fix::new();
        let fn_def = f.def("pair_fn");
        let x = f.def("x");
        let y = f.def("y");
        let yv = f.var(y);
        let ret_y = f.ret(yv);
        let inner_body = f.let_arg_typed(y, int_proto.clone(), ret_y);
        let inner_clos = f.closure(inner_body);
        let ret_inner = f.ret(inner_clos);
        let outer_body = f.let_arg_typed(x, int_proto, ret_inner);
        let outer_clos = f.closure(outer_body);
        let g = f.def("g");
        let gv = f.var(g);
        let a = f.int(2);
        let b = f.int(0);
        let trap_inner = f.div(a, b);
        let amb = f.amb();
        let s_in = f.push_args(&[trap_inner], amb);
        let f_in = f.force(gv, s_in);
        let gp: VPatId = g.build(&mut f.arena, None);
        let kg = Kont { binder: gp, body: f_in }.build(&mut f.arena, None);
        let c = f.int(1);
        let d = f.int(0);
        let trap_outer = f.div(c, d);
        let fv = f.var(fn_def);
        let s_out = f.push_args(&[trap_outer], kg);
        let call = f.force(fv, s_out);
        let root = f.bind(fn_def, outer_clos, call);
        let prog =
            FragmentProgram::try_new(SpsProgram::new(f.arena, root), SpsFragment::BranchJoin)
                .unwrap();
        let opt = Localizer.run(prog).unwrap();
        opt.validate().unwrap();
        assert!(Counts::collect(&opt).konts >= 1, "trapping args must keep sequencing kont");
    }
}
