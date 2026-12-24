//! Competitive prior-art CBV/ANF optimizer preserving effects and join-point invariants.

use crate::anf::{
    AnfAtom, AnfBody, AnfJoinId, AnfParam, AnfProgram, AnfRhs, AnfSwitchArm, AnfValidationError,
    AnfVarId,
};
use crate::syntax::{CbvCmpOp, CbvPrimOp, CbvType};
use std::collections::{HashMap, HashSet};
use zydeco_machine::word::RuntimeWord;

/// Maximum AST-node cost for bounded non-recursive small-function inlining.
pub const MAX_INLINE_COST: usize = 12;

/// Maximum jump sites allowed when commuting Single-Call-of-Join into direct closure arms.
pub const MAX_COMMUTE_ARMS: usize = 4;

const MAX_OPT_ITERS: usize = 16;

/// Optimization plan for Pipeline A.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum AnfOptPlan {
    None,
    #[default]
    Default,
}

impl AnfProgram {
    /// Optimize this ANF program according to `plan` and re-run [`AnfProgram::validate`].
    pub fn optimize(mut self, plan: AnfOptPlan) -> Result<Self, AnfValidationError> {
        if plan == AnfOptPlan::Default {
            for _ in 0..MAX_OPT_ITERS {
                let mut changed = false;
                changed |= self.run_simplify_pass();
                changed |= self.run_commute_pass();
                changed |= self.run_inline_and_contify_pass();
                changed |= self.run_dce_pass();
                if !changed {
                    break;
                }
            }
        }
        self.validate()?;
        Ok(self)
    }

    fn run_simplify_pass(&mut self) -> bool {
        let counts = UsageCounts::collect(&self.body);
        let mut state = SimplifyState {
            next_var: &mut self.next_var,
            next_join: &mut self.next_join,
            copies: HashMap::new(),
            tuples: HashMap::new(),
            ctors: HashMap::new(),
            ints: HashMap::new(),
            join_aliases: HashMap::new(),
            changed: false,
        };
        let body = std::mem::replace(&mut self.body, AnfBody::Return(AnfAtom::Unit));
        self.body = state.simplify_body(body, &counts);
        state.changed
    }

    fn run_commute_pass(&mut self) -> bool {
        let mut state = CommuteState {
            datas: &self.datas,
            next_var: &mut self.next_var,
            next_join: &mut self.next_join,
            closures: HashMap::new(),
            ctors: HashMap::new(),
            ints: HashMap::new(),
            changed: false,
        };
        let body = std::mem::replace(&mut self.body, AnfBody::Return(AnfAtom::Unit));
        self.body = state.commute_body(body);
        state.changed
    }

    fn run_inline_and_contify_pass(&mut self) -> bool {
        let counts = UsageCounts::collect(&self.body);
        let mut state = InlineState {
            next_var: &mut self.next_var,
            next_join: &mut self.next_join,
            counts: &counts,
            closures: HashMap::new(),
            single_joins: HashMap::new(),
            changed: false,
        };
        let body = std::mem::replace(&mut self.body, AnfBody::Return(AnfAtom::Unit));
        self.body = state.rewrite_body(body);
        state.changed
    }

    fn run_dce_pass(&mut self) -> bool {
        let counts = UsageCounts::collect(&self.body);
        let mut changed = false;
        let body = std::mem::replace(&mut self.body, AnfBody::Return(AnfAtom::Unit));
        self.body = dce_body(body, &counts, &mut changed);
        changed
    }
}

/* ---------------------------------- Usage --------------------------------- */

#[derive(Default)]
struct UsageCounts {
    vars: HashMap<AnfVarId, usize>,
    escapes: HashSet<AnfVarId>,
    joins: HashMap<AnfJoinId, usize>,
    /// Uses of a join strictly outside its own defining `body`.
    join_tail_uses: HashMap<AnfJoinId, usize>,
}

impl UsageCounts {
    fn collect(body: &AnfBody) -> Self {
        let mut counts = Self::default();
        let mut inside_joins = HashSet::new();
        counts.visit_body(body, &mut inside_joins);
        counts
    }

    fn use_atom(&mut self, atom: &AnfAtom, escapes: bool) {
        if let AnfAtom::Var(v) = atom {
            *self.vars.entry(*v).or_insert(0) += 1;
            if escapes {
                self.escapes.insert(*v);
            }
        }
    }

    fn visit_body(&mut self, body: &AnfBody, inside_joins: &mut HashSet<AnfJoinId>) {
        zydeco_foundation::stack::maybe_grow(|| match body {
            | AnfBody::Let { rhs, tail, .. } => {
                self.visit_rhs(rhs);
                self.visit_body(tail, inside_joins);
            }
            | AnfBody::LetJoin { join, body, tail, .. } => {
                inside_joins.insert(*join);
                self.visit_body(body, inside_joins);
                inside_joins.remove(join);
                self.visit_body(tail, inside_joins);
            }
            | AnfBody::Jump { join, args } => {
                *self.joins.entry(*join).or_insert(0) += 1;
                if !inside_joins.contains(join) {
                    *self.join_tail_uses.entry(*join).or_insert(0) += 1;
                }
                for arg in args {
                    self.use_atom(arg, true);
                }
            }
            | AnfBody::TailCall { callee, args } => {
                self.use_atom(callee, false);
                for arg in args {
                    self.use_atom(arg, true);
                }
            }
            | AnfBody::Return(atom) => self.use_atom(atom, true),
            | AnfBody::IfCmp { lhs, rhs, then_branch, else_branch, .. } => {
                self.use_atom(lhs, true);
                self.use_atom(rhs, true);
                self.visit_body(then_branch, inside_joins);
                self.visit_body(else_branch, inside_joins);
            }
            | AnfBody::Switch { scrut, arms, .. } => {
                self.use_atom(scrut, true);
                for arm in arms {
                    self.visit_body(&arm.body, inside_joins);
                }
            }
        });
    }

    fn visit_rhs(&mut self, rhs: &AnfRhs) {
        match rhs {
            | AnfRhs::Atom(atom) => self.use_atom(atom, true),
            | AnfRhs::Prim { args, .. } => {
                for arg in args {
                    self.use_atom(arg, true);
                }
            }
            | AnfRhs::Tuple(elems) => {
                for elem in elems {
                    self.use_atom(elem, true);
                }
            }
            | AnfRhs::Proj { tuple, .. } => self.use_atom(tuple, true),
            | AnfRhs::Ctor { payload, .. } => self.use_atom(payload, true),
            | AnfRhs::Closure { body, .. } | AnfRhs::RecClosure { body, .. } => {
                let mut inner_joins = HashSet::new();
                self.visit_body(body, &mut inner_joins);
            }
            | AnfRhs::Call { callee, args } => {
                self.use_atom(callee, false);
                for arg in args {
                    self.use_atom(arg, true);
                }
            }
        }
    }

    fn var_uses(&self, v: AnfVarId) -> usize {
        self.vars.get(&v).copied().unwrap_or(0)
    }

    fn join_uses(&self, j: AnfJoinId) -> usize {
        self.joins.get(&j).copied().unwrap_or(0)
    }

    fn join_tail_uses(&self, j: AnfJoinId) -> usize {
        self.join_tail_uses.get(&j).copied().unwrap_or(0)
    }
}

fn body_cost(body: &AnfBody) -> usize {
    match body {
        | AnfBody::Let { rhs, tail, .. } => {
            let rhs_cost = match rhs {
                | AnfRhs::Closure { body, .. } | AnfRhs::RecClosure { body, .. } => {
                    1 + body_cost(body)
                }
                | AnfRhs::Atom(_) => 0,
                | _ => 1,
            };
            rhs_cost + body_cost(tail)
        }
        | AnfBody::LetJoin { body, tail, .. } => 1 + body_cost(body) + body_cost(tail),
        | AnfBody::Jump { .. } | AnfBody::TailCall { .. } | AnfBody::Return(_) => 1,
        | AnfBody::IfCmp { then_branch, else_branch, .. } => {
            1 + body_cost(then_branch) + body_cost(else_branch)
        }
        | AnfBody::Switch { arms, .. } => {
            1 + arms.iter().map(|a| body_cost(&a.body)).sum::<usize>()
        }
    }
}

fn is_pure_rhs(rhs: &AnfRhs) -> bool {
    match rhs {
        | AnfRhs::Prim { op, .. } => op.is_pure(),
        | AnfRhs::Call { .. } => false,
        | AnfRhs::Atom(_)
        | AnfRhs::Tuple(_)
        | AnfRhs::Proj { .. }
        | AnfRhs::Ctor { .. }
        | AnfRhs::Closure { .. }
        | AnfRhs::RecClosure { .. } => true,
    }
}

fn body_mentions_var(body: &AnfBody, target: AnfVarId) -> bool {
    match body {
        | AnfBody::Let { rhs, tail, .. } => {
            rhs_mentions_var(rhs, target) || body_mentions_var(tail, target)
        }
        | AnfBody::LetJoin { body, tail, .. } => {
            body_mentions_var(body, target) || body_mentions_var(tail, target)
        }
        | AnfBody::Jump { args, .. } => args.contains(&AnfAtom::Var(target)),
        | AnfBody::TailCall { callee, args } => {
            *callee == AnfAtom::Var(target) || args.contains(&AnfAtom::Var(target))
        }
        | AnfBody::Return(a) => *a == AnfAtom::Var(target),
        | AnfBody::IfCmp { lhs, rhs, then_branch, else_branch, .. } => {
            *lhs == AnfAtom::Var(target)
                || *rhs == AnfAtom::Var(target)
                || body_mentions_var(then_branch, target)
                || body_mentions_var(else_branch, target)
        }
        | AnfBody::Switch { scrut, arms, .. } => {
            *scrut == AnfAtom::Var(target)
                || arms.iter().any(|a| body_mentions_var(&a.body, target))
        }
    }
}

fn rhs_mentions_var(rhs: &AnfRhs, target: AnfVarId) -> bool {
    match rhs {
        | AnfRhs::Atom(a) | AnfRhs::Proj { tuple: a, .. } | AnfRhs::Ctor { payload: a, .. } => {
            *a == AnfAtom::Var(target)
        }
        | AnfRhs::Prim { args, .. } | AnfRhs::Tuple(args) => args.contains(&AnfAtom::Var(target)),
        | AnfRhs::Call { callee, args } => {
            *callee == AnfAtom::Var(target) || args.contains(&AnfAtom::Var(target))
        }
        | AnfRhs::Closure { body, .. } | AnfRhs::RecClosure { body, .. } => {
            body_mentions_var(body, target)
        }
    }
}

fn fold_prim(op: CbvPrimOp, args: &[AnfAtom]) -> Option<AnfAtom> {
    let [AnfAtom::Int(a), AnfAtom::Int(b)] = args else { return None };
    let val = match op {
        | CbvPrimOp::Add => RuntimeWord::wrap_signed(a.wrapping_add(*b)),
        | CbvPrimOp::Sub => RuntimeWord::wrap_signed(a.wrapping_sub(*b)),
        | CbvPrimOp::Mul => RuntimeWord::wrap_signed(a.wrapping_mul(*b)),
        | CbvPrimOp::Div => {
            if *b == 0 || (*a == RuntimeWord::SIGNED_MIN && *b == -1) {
                return None;
            }
            RuntimeWord::wrap_signed(a / b)
        }
        | CbvPrimOp::Mod => {
            if *b == 0 {
                return None;
            }
            RuntimeWord::wrap_signed(a % b)
        }
        | CbvPrimOp::Eq => i64::from(a == b),
        | CbvPrimOp::Ne => i64::from(a != b),
        | CbvPrimOp::Lt => i64::from(a < b),
        | CbvPrimOp::Le => i64::from(a <= b),
        | CbvPrimOp::Gt => i64::from(a > b),
        | CbvPrimOp::Ge => i64::from(a >= b),
        | CbvPrimOp::WriteInt => return None,
    };
    Some(AnfAtom::Int(val))
}

/* --------------------- Pass 1: Copy, Const, Eta, Fold --------------------- */

struct SimplifyState<'a> {
    next_var: &'a mut u32,
    next_join: &'a mut u32,
    copies: HashMap<AnfVarId, AnfAtom>,
    tuples: HashMap<AnfVarId, Vec<AnfAtom>>,
    ctors: HashMap<AnfVarId, (usize, AnfAtom)>,
    ints: HashMap<AnfVarId, i64>,
    join_aliases: HashMap<AnfJoinId, AnfJoinId>,
    changed: bool,
}

impl SimplifyState<'_> {
    fn resolve_atom(&self, atom: AnfAtom) -> AnfAtom {
        let mut cur = atom;
        for _ in 0..64 {
            match cur {
                | AnfAtom::Var(v) => {
                    if let Some(next) = self.copies.get(&v) {
                        cur = next.clone();
                        continue;
                    }
                    return cur;
                }
                | other => return other,
            }
        }
        cur
    }

    fn resolve_join(&self, mut join: AnfJoinId) -> AnfJoinId {
        for _ in 0..64 {
            if let Some(&next) = self.join_aliases.get(&join) {
                join = next;
            } else {
                break;
            }
        }
        join
    }

    fn resolve_int(&self, atom: &AnfAtom) -> Option<i64> {
        match atom {
            | AnfAtom::Int(n) => Some(*n),
            | AnfAtom::Var(v) => self.ints.get(v).copied(),
            | _ => None,
        }
    }

    fn eta_reduce_closure(&mut self, params: &[AnfParam], body: &AnfBody) -> Option<AnfAtom> {
        let AnfBody::TailCall { callee, args } = body else { return None };
        let callee = self.resolve_atom(callee.clone());
        if let AnfAtom::Var(g) = callee
            && params.iter().all(|p| p.var != g)
            && args.len() == params.len()
            && params
                .iter()
                .zip(args)
                .all(|(p, a)| self.resolve_atom(a.clone()) == AnfAtom::Var(p.var))
        {
            self.changed = true;
            return Some(AnfAtom::Var(g));
        }
        None
    }

    fn simplify_body(&mut self, body: AnfBody, counts: &UsageCounts) -> AnfBody {
        zydeco_foundation::stack::maybe_grow(|| match body {
            | AnfBody::Let { binder, ty, rhs, tail } => {
                let rhs = self.simplify_rhs(rhs, counts);
                if let AnfRhs::Atom(atom) = rhs {
                    self.copies.insert(binder, atom);
                    self.changed = true;
                    return self.simplify_body(*tail, counts);
                }
                match &rhs {
                    | AnfRhs::Tuple(elems) => {
                        self.tuples.insert(binder, elems.clone());
                    }
                    | AnfRhs::Ctor { ctor_idx, payload, .. } => {
                        self.ctors.insert(binder, (*ctor_idx, payload.clone()));
                    }
                    | AnfRhs::Atom(AnfAtom::Int(n)) => {
                        self.ints.insert(binder, *n);
                    }
                    | _ => {}
                }
                let tail = self.simplify_body(*tail, counts);
                self.tuples.remove(&binder);
                self.ctors.remove(&binder);
                self.ints.remove(&binder);
                AnfBody::Let { binder, ty, rhs, tail: Box::new(tail) }
            }
            | AnfBody::LetJoin { join, recursive, params, body, tail } => {
                let body = self.simplify_body(*body, counts);
                if !recursive
                    && let AnfBody::Jump { join: target, args } = &body
                    && *target != join
                    && args.len() == params.len()
                    && params.iter().zip(args).all(|(p, a)| *a == AnfAtom::Var(p.var))
                {
                    let resolved = self.resolve_join(*target);
                    self.join_aliases.insert(join, resolved);
                    self.changed = true;
                    return self.simplify_body(*tail, counts);
                }
                let tail = self.simplify_body(*tail, counts);
                AnfBody::LetJoin {
                    join,
                    recursive,
                    params,
                    body: Box::new(body),
                    tail: Box::new(tail),
                }
            }
            | AnfBody::Jump { join, args } => {
                let resolved = self.resolve_join(join);
                if resolved != join {
                    self.changed = true;
                }
                let args = args.into_iter().map(|a| self.resolve_atom(a)).collect();
                AnfBody::Jump { join: resolved, args }
            }
            | AnfBody::TailCall { callee, args } => AnfBody::TailCall {
                callee: self.resolve_atom(callee),
                args: args.into_iter().map(|a| self.resolve_atom(a)).collect(),
            },
            | AnfBody::Return(atom) => AnfBody::Return(self.resolve_atom(atom)),
            | AnfBody::IfCmp { op, lhs, rhs, then_branch, else_branch } => {
                let lhs = self.resolve_atom(lhs);
                let rhs = self.resolve_atom(rhs);
                if let (Some(a), Some(b)) = (self.resolve_int(&lhs), self.resolve_int(&rhs)) {
                    self.changed = true;
                    let chosen = if op.eval(a, b) { *then_branch } else { *else_branch };
                    return self.simplify_body(chosen, counts);
                }
                if let (AnfAtom::Var(x), AnfAtom::Var(y)) = (&lhs, &rhs)
                    && x == y
                {
                    self.changed = true;
                    let taken = matches!(op, CbvCmpOp::Eq | CbvCmpOp::Le | CbvCmpOp::Ge);
                    let chosen = if taken { *then_branch } else { *else_branch };
                    return self.simplify_body(chosen, counts);
                }
                let then_branch = self.simplify_body(*then_branch, counts);
                let else_branch = self.simplify_body(*else_branch, counts);
                AnfBody::IfCmp {
                    op,
                    lhs,
                    rhs,
                    then_branch: Box::new(then_branch),
                    else_branch: Box::new(else_branch),
                }
            }
            | AnfBody::Switch { scrut, data, arms } => {
                let scrut = self.resolve_atom(scrut);
                if let AnfAtom::Var(v) = &scrut
                    && let Some((ctor_idx, payload)) = self.ctors.get(v).cloned()
                    && let Some(pos) = arms.iter().position(|a| a.ctor_idx == ctor_idx)
                {
                    self.changed = true;
                    let chosen = arms.into_iter().nth(pos).expect("found arm");
                    self.copies.insert(chosen.binder, payload);
                    return self.simplify_body(chosen.body, counts);
                }
                let arms = arms
                    .into_iter()
                    .map(|arm| AnfSwitchArm {
                        ctor_idx: arm.ctor_idx,
                        binder: arm.binder,
                        body: self.simplify_body(arm.body, counts),
                    })
                    .collect();
                AnfBody::Switch { scrut, data, arms }
            }
        })
    }

    fn simplify_rhs(&mut self, rhs: AnfRhs, counts: &UsageCounts) -> AnfRhs {
        match rhs {
            | AnfRhs::Atom(a) => AnfRhs::Atom(self.resolve_atom(a)),
            | AnfRhs::Prim { op, args } => {
                let args: Vec<_> = args.into_iter().map(|a| self.resolve_atom(a)).collect();
                if let Some(folded) = fold_prim(op, &args) {
                    self.changed = true;
                    AnfRhs::Atom(folded)
                } else {
                    AnfRhs::Prim { op, args }
                }
            }
            | AnfRhs::Tuple(elems) => {
                AnfRhs::Tuple(elems.into_iter().map(|a| self.resolve_atom(a)).collect())
            }
            | AnfRhs::Proj { tuple, index } => {
                let tuple = self.resolve_atom(tuple);
                if let AnfAtom::Var(v) = &tuple
                    && let Some(elems) = self.tuples.get(v)
                    && let Some(elem) = elems.get(index)
                {
                    self.changed = true;
                    return AnfRhs::Atom(self.resolve_atom(elem.clone()));
                }
                AnfRhs::Proj { tuple, index }
            }
            | AnfRhs::Ctor { data, ctor_idx, payload } => {
                AnfRhs::Ctor { data, ctor_idx, payload: self.resolve_atom(payload) }
            }
            | AnfRhs::Closure { params, ret_ty, body } => {
                let body = self.simplify_body(*body, counts);
                if let Some(eta) = self.eta_reduce_closure(&params, &body) {
                    return AnfRhs::Atom(eta);
                }
                let _ = (&mut self.next_var, &mut self.next_join);
                AnfRhs::Closure { params, ret_ty, body: Box::new(body) }
            }
            | AnfRhs::RecClosure { self_var, params, ret_ty, body } => {
                let body = self.simplify_body(*body, counts);
                AnfRhs::RecClosure { self_var, params, ret_ty, body: Box::new(body) }
            }
            | AnfRhs::Call { callee, args } => AnfRhs::Call {
                callee: self.resolve_atom(callee),
                args: args.into_iter().map(|a| self.resolve_atom(a)).collect(),
            },
        }
    }
}

/* --------- Pass 2: Case-of-Join & Single-Call-of-Join Commuting ---------- */

struct CommuteState<'a> {
    datas: &'a [crate::syntax::CbvDataDecl],
    next_var: &'a mut u32,
    next_join: &'a mut u32,
    closures: HashMap<AnfVarId, usize>, // var -> param arity
    ctors: HashMap<AnfVarId, (usize, AnfAtom)>,
    ints: HashMap<AnfVarId, i64>,
    changed: bool,
}

impl CommuteState<'_> {
    fn fresh_join(&mut self) -> AnfJoinId {
        let id = AnfJoinId(*self.next_join);
        *self.next_join += 1;
        id
    }

    fn commute_body(&mut self, body: AnfBody) -> AnfBody {
        zydeco_foundation::stack::maybe_grow(|| match body {
            | AnfBody::Let { binder, ty, rhs, tail } => {
                let rhs = match rhs {
                    | AnfRhs::Closure { params, ret_ty, body } => {
                        let body = self.commute_body(*body);
                        self.closures.insert(binder, params.len());
                        AnfRhs::Closure { params, ret_ty, body: Box::new(body) }
                    }
                    | AnfRhs::RecClosure { self_var, params, ret_ty, body } => {
                        let body = self.commute_body(*body);
                        self.closures.insert(binder, params.len());
                        AnfRhs::RecClosure { self_var, params, ret_ty, body: Box::new(body) }
                    }
                    | AnfRhs::Ctor { data, ctor_idx, payload } => {
                        self.ctors.insert(binder, (ctor_idx, payload.clone()));
                        AnfRhs::Ctor { data, ctor_idx, payload }
                    }
                    | AnfRhs::Atom(AnfAtom::Int(n)) => {
                        self.ints.insert(binder, n);
                        AnfRhs::Atom(AnfAtom::Int(n))
                    }
                    | other => other,
                };
                let tail = self.commute_body(*tail);
                AnfBody::Let { binder, ty, rhs, tail: Box::new(tail) }
            }
            | AnfBody::LetJoin { join, recursive, params, body, tail } => {
                let body = self.commute_body(*body);
                let tail = self.commute_body(*tail);
                if !recursive {
                    if let Some(rewritten) =
                        self.try_commute_single_call(join, &params, &body, &tail)
                    {
                        self.changed = true;
                        return rewritten;
                    }
                    if let Some(rewritten) = self.try_case_of_join(join, &params, &body, &tail) {
                        self.changed = true;
                        return rewritten;
                    }
                }
                AnfBody::LetJoin {
                    join,
                    recursive,
                    params,
                    body: Box::new(body),
                    tail: Box::new(tail),
                }
            }
            | AnfBody::IfCmp { op, lhs, rhs, then_branch, else_branch } => AnfBody::IfCmp {
                op,
                lhs,
                rhs,
                then_branch: Box::new(self.commute_body(*then_branch)),
                else_branch: Box::new(self.commute_body(*else_branch)),
            },
            | AnfBody::Switch { scrut, data, arms } => AnfBody::Switch {
                scrut,
                data,
                arms: arms
                    .into_iter()
                    .map(|arm| AnfSwitchArm {
                        ctor_idx: arm.ctor_idx,
                        binder: arm.binder,
                        body: self.commute_body(arm.body),
                    })
                    .collect(),
            },
            | other => other,
        })
    }

    /// Bounded Single-Call-of-Join commuting:
    /// `letjoin j(.., f, ..) = let y = call f(args) in rest` (or `tailcall f(args)`),
    /// when `f` does not escape into `args` or `rest` and every jump to `j` passes a direct
    /// closure (`<= MAX_COMMUTE_ARMS` jumps), push `call _(args)` into each arm and join on
    /// `j_ret(y, other_params...) = rest`.
    fn try_commute_single_call(
        &mut self, join: AnfJoinId, params: &[AnfParam], body: &AnfBody, tail: &AnfBody,
    ) -> Option<AnfBody> {
        let (call_var, callee_var, call_args, cont_body) = match body {
            | AnfBody::Let {
                binder,
                ty,
                rhs: AnfRhs::Call { callee: AnfAtom::Var(f), args },
                tail: rest,
            } => (Some((*binder, ty.clone())), *f, args.clone(), Some((**rest).clone())),
            | AnfBody::TailCall { callee: AnfAtom::Var(f), args } => (None, *f, args.clone(), None),
            | _ => return None,
        };
        let slot = params.iter().position(|p| p.var == callee_var)?;
        if call_args.contains(&AnfAtom::Var(callee_var)) {
            return None;
        }
        if let Some(rest) = &cont_body
            && body_mentions_var(rest, callee_var)
        {
            return None;
        }
        let mut jump_count = 0usize;
        let mut all_direct = true;
        check_join_jumps_direct(
            tail,
            join,
            slot,
            &self.closures,
            call_args.len(),
            &mut jump_count,
            &mut all_direct,
        );
        if !all_direct || jump_count == 0 || jump_count > MAX_COMMUTE_ARMS {
            return None;
        }

        let other_params: Vec<AnfParam> = params
            .iter()
            .enumerate()
            .filter_map(|(idx, p)| (idx != slot).then_some(p.clone()))
            .collect();

        if let (Some((ret_binder, ret_ty)), Some(rest)) = (call_var, cont_body) {
            let j_ret = self.fresh_join();
            let mut ret_params = Vec::with_capacity(1 + other_params.len());
            ret_params.push(AnfParam { var: ret_binder, ty: ret_ty.clone() });
            ret_params.extend(other_params.iter().cloned());
            let mut new_tail = tail.clone();
            rewrite_commuted_jumps(
                &mut new_tail,
                join,
                slot,
                &other_params,
                &call_args,
                Some((j_ret, &ret_ty)),
                self.next_var,
            );
            Some(AnfBody::LetJoin {
                join: j_ret,
                recursive: false,
                params: ret_params,
                body: Box::new(rest),
                tail: Box::new(new_tail),
            })
        } else {
            let mut new_tail = tail.clone();
            rewrite_commuted_jumps(
                &mut new_tail,
                join,
                slot,
                &other_params,
                &call_args,
                None,
                self.next_var,
            );
            Some(new_tail)
        }
    }

    /// Maurer et al. Case-of-Join: push a `Switch` or `IfCmp` head of a join into jump sites
    /// that supply known constructors or integer constants, sharing arm bodies via fresh joins.
    fn try_case_of_join(
        &mut self, join: AnfJoinId, params: &[AnfParam], body: &AnfBody, tail: &AnfBody,
    ) -> Option<AnfBody> {
        match body {
            | AnfBody::Switch { scrut: AnfAtom::Var(s), data, arms } => {
                let slot = params.iter().position(|p| p.var == *s)?;
                let decl = self.datas.get(data.0 as usize)?;
                let mut jump_count = 0usize;
                let mut all_known = true;
                check_join_jumps_ctor(
                    tail,
                    join,
                    slot,
                    &self.ctors,
                    &mut jump_count,
                    &mut all_known,
                );
                if !all_known || jump_count == 0 {
                    return None;
                }
                let other_params: Vec<AnfParam> = params
                    .iter()
                    .enumerate()
                    .filter_map(|(idx, p)| (idx != slot).then_some(p.clone()))
                    .collect();
                let mut arm_joins: HashMap<usize, AnfJoinId> = HashMap::new();
                for arm in arms {
                    arm_joins.insert(arm.ctor_idx, self.fresh_join());
                }
                let mut new_tail = tail.clone();
                rewrite_case_of_join_ctor(&mut new_tail, join, slot, &self.ctors, &arm_joins);
                let mut out = new_tail;
                for arm in arms.iter().rev() {
                    let arm_j = arm_joins[&arm.ctor_idx];
                    let payload_ty = decl.ctors.get(arm.ctor_idx)?.payload.clone();
                    let mut arm_params = Vec::with_capacity(1 + other_params.len());
                    arm_params.push(AnfParam { var: arm.binder, ty: payload_ty });
                    arm_params.extend(other_params.iter().cloned());
                    out = AnfBody::LetJoin {
                        join: arm_j,
                        recursive: false,
                        params: arm_params,
                        body: Box::new(arm.body.clone()),
                        tail: Box::new(out),
                    };
                }
                Some(out)
            }
            | AnfBody::IfCmp { op, lhs, rhs, then_branch, else_branch } => {
                let (slot, const_val, lhs_is_param) = match (lhs, rhs) {
                    | (AnfAtom::Var(v), AnfAtom::Int(k)) => {
                        (params.iter().position(|p| p.var == *v)?, *k, true)
                    }
                    | (AnfAtom::Int(k), AnfAtom::Var(v)) => {
                        (params.iter().position(|p| p.var == *v)?, *k, false)
                    }
                    | _ => return None,
                };
                let mut jump_count = 0usize;
                let mut all_known = true;
                check_join_jumps_int(tail, join, slot, &self.ints, &mut jump_count, &mut all_known);
                if !all_known || jump_count == 0 {
                    return None;
                }
                let other_params: Vec<AnfParam> = params
                    .iter()
                    .enumerate()
                    .filter_map(|(idx, p)| (idx != slot).then_some(p.clone()))
                    .collect();
                let j_then = self.fresh_join();
                let j_else = self.fresh_join();
                let mut new_tail = tail.clone();
                rewrite_if_of_join(
                    &mut new_tail,
                    join,
                    slot,
                    *op,
                    const_val,
                    lhs_is_param,
                    &self.ints,
                    j_then,
                    j_else,
                );
                let inner = AnfBody::LetJoin {
                    join: j_else,
                    recursive: false,
                    params: other_params.clone(),
                    body: else_branch.clone(),
                    tail: Box::new(new_tail),
                };
                Some(AnfBody::LetJoin {
                    join: j_then,
                    recursive: false,
                    params: other_params,
                    body: then_branch.clone(),
                    tail: Box::new(inner),
                })
            }
            | _ => None,
        }
    }
}

fn check_join_jumps_direct(
    body: &AnfBody, join: AnfJoinId, slot: usize, outer_closures: &HashMap<AnfVarId, usize>,
    call_arity: usize, count: &mut usize, all_ok: &mut bool,
) {
    let mut local_closures = outer_closures.clone();
    check_join_jumps_direct_rec(body, join, slot, &mut local_closures, call_arity, count, all_ok);
}

fn check_join_jumps_direct_rec(
    body: &AnfBody, join: AnfJoinId, slot: usize, closures: &mut HashMap<AnfVarId, usize>,
    call_arity: usize, count: &mut usize, all_ok: &mut bool,
) {
    if !*all_ok {
        return;
    }
    match body {
        | AnfBody::Let { binder, rhs, tail, .. } => {
            let added = match rhs {
                | AnfRhs::Closure { params, .. } | AnfRhs::RecClosure { params, .. } => {
                    closures.insert(*binder, params.len());
                    true
                }
                | _ => false,
            };
            check_join_jumps_direct_rec(tail, join, slot, closures, call_arity, count, all_ok);
            if added {
                closures.remove(binder);
            }
        }
        | AnfBody::LetJoin { body, tail, .. } => {
            check_join_jumps_direct_rec(body, join, slot, closures, call_arity, count, all_ok);
            check_join_jumps_direct_rec(tail, join, slot, closures, call_arity, count, all_ok);
        }
        | AnfBody::Jump { join: target, args } if *target == join => {
            *count += 1;
            if let Some(AnfAtom::Var(f)) = args.get(slot)
                && closures.get(f).copied() == Some(call_arity)
            {
                // Valid direct closure argument.
            } else {
                *all_ok = false;
            }
        }
        | AnfBody::IfCmp { then_branch, else_branch, .. } => {
            check_join_jumps_direct_rec(
                then_branch,
                join,
                slot,
                closures,
                call_arity,
                count,
                all_ok,
            );
            check_join_jumps_direct_rec(
                else_branch,
                join,
                slot,
                closures,
                call_arity,
                count,
                all_ok,
            );
        }
        | AnfBody::Switch { arms, .. } => {
            for arm in arms {
                check_join_jumps_direct_rec(
                    &arm.body, join, slot, closures, call_arity, count, all_ok,
                );
            }
        }
        | _ => {}
    }
}

fn rewrite_commuted_jumps(
    body: &mut AnfBody, join: AnfJoinId, slot: usize, other_params: &[AnfParam],
    call_args: &[AnfAtom], ret_join: Option<(AnfJoinId, &CbvType)>, next_var: &mut u32,
) {
    match body {
        | AnfBody::Let { tail, .. } => {
            rewrite_commuted_jumps(tail, join, slot, other_params, call_args, ret_join, next_var);
        }
        | AnfBody::LetJoin { body: jbody, tail, .. } => {
            rewrite_commuted_jumps(jbody, join, slot, other_params, call_args, ret_join, next_var);
            rewrite_commuted_jumps(tail, join, slot, other_params, call_args, ret_join, next_var);
        }
        | AnfBody::IfCmp { then_branch, else_branch, .. } => {
            rewrite_commuted_jumps(
                then_branch,
                join,
                slot,
                other_params,
                call_args,
                ret_join,
                next_var,
            );
            rewrite_commuted_jumps(
                else_branch,
                join,
                slot,
                other_params,
                call_args,
                ret_join,
                next_var,
            );
        }
        | AnfBody::Switch { arms, .. } => {
            for arm in arms {
                rewrite_commuted_jumps(
                    &mut arm.body,
                    join,
                    slot,
                    other_params,
                    call_args,
                    ret_join,
                    next_var,
                );
            }
        }
        | AnfBody::Jump { join: target, args } if *target == join => {
            let callee = args[slot].clone();
            let other_args: Vec<AnfAtom> = args
                .iter()
                .enumerate()
                .filter_map(|(i, a)| (i != slot).then_some(a.clone()))
                .collect();
            let subst: HashMap<AnfVarId, AnfAtom> =
                other_params.iter().zip(&other_args).map(|(p, a)| (p.var, a.clone())).collect();
            let new_call_args: Vec<AnfAtom> =
                call_args.iter().map(|a| subst_atom(a, &subst)).collect();
            *body = if let Some((j_ret, ret_ty)) = ret_join {
                let tmp = AnfVarId(*next_var);
                *next_var += 1;
                let mut ret_args = Vec::with_capacity(1 + other_args.len());
                ret_args.push(AnfAtom::Var(tmp));
                ret_args.extend(other_args);
                AnfBody::Let {
                    binder: tmp,
                    ty: ret_ty.clone(),
                    rhs: AnfRhs::Call { callee, args: new_call_args },
                    tail: Box::new(AnfBody::Jump { join: j_ret, args: ret_args }),
                }
            } else {
                AnfBody::TailCall { callee, args: new_call_args }
            };
        }
        | _ => {}
    }
}

fn check_join_jumps_ctor(
    body: &AnfBody, join: AnfJoinId, slot: usize,
    outer_ctors: &HashMap<AnfVarId, (usize, AnfAtom)>, count: &mut usize, all_ok: &mut bool,
) {
    let mut ctors = outer_ctors.clone();
    check_join_jumps_ctor_rec(body, join, slot, &mut ctors, count, all_ok);
}

fn check_join_jumps_ctor_rec(
    body: &AnfBody, join: AnfJoinId, slot: usize, ctors: &mut HashMap<AnfVarId, (usize, AnfAtom)>,
    count: &mut usize, all_ok: &mut bool,
) {
    if !*all_ok {
        return;
    }
    match body {
        | AnfBody::Let { binder, rhs, tail, .. } => {
            let added = if let AnfRhs::Ctor { ctor_idx, payload, .. } = rhs {
                ctors.insert(*binder, (*ctor_idx, payload.clone()));
                true
            } else {
                false
            };
            check_join_jumps_ctor_rec(tail, join, slot, ctors, count, all_ok);
            if added {
                ctors.remove(binder);
            }
        }
        | AnfBody::LetJoin { body, tail, .. } => {
            check_join_jumps_ctor_rec(body, join, slot, ctors, count, all_ok);
            check_join_jumps_ctor_rec(tail, join, slot, ctors, count, all_ok);
        }
        | AnfBody::Jump { join: target, args } if *target == join => {
            *count += 1;
            if let Some(AnfAtom::Var(v)) = args.get(slot)
                && ctors.contains_key(v)
            {
            } else {
                *all_ok = false;
            }
        }
        | AnfBody::IfCmp { then_branch, else_branch, .. } => {
            check_join_jumps_ctor_rec(then_branch, join, slot, ctors, count, all_ok);
            check_join_jumps_ctor_rec(else_branch, join, slot, ctors, count, all_ok);
        }
        | AnfBody::Switch { arms, .. } => {
            for arm in arms {
                check_join_jumps_ctor_rec(&arm.body, join, slot, ctors, count, all_ok);
            }
        }
        | _ => {}
    }
}

fn rewrite_case_of_join_ctor(
    body: &mut AnfBody, join: AnfJoinId, slot: usize,
    outer_ctors: &HashMap<AnfVarId, (usize, AnfAtom)>, arm_joins: &HashMap<usize, AnfJoinId>,
) {
    let mut ctors = outer_ctors.clone();
    rewrite_case_of_join_ctor_rec(body, join, slot, &mut ctors, arm_joins);
}

fn rewrite_case_of_join_ctor_rec(
    body: &mut AnfBody, join: AnfJoinId, slot: usize,
    ctors: &mut HashMap<AnfVarId, (usize, AnfAtom)>, arm_joins: &HashMap<usize, AnfJoinId>,
) {
    match body {
        | AnfBody::Let { binder, rhs, tail, .. } => {
            let added = if let AnfRhs::Ctor { ctor_idx, payload, .. } = rhs {
                ctors.insert(*binder, (*ctor_idx, payload.clone()));
                true
            } else {
                false
            };
            rewrite_case_of_join_ctor_rec(tail, join, slot, ctors, arm_joins);
            if added {
                ctors.remove(binder);
            }
        }
        | AnfBody::LetJoin { body: jbody, tail, .. } => {
            rewrite_case_of_join_ctor_rec(jbody, join, slot, ctors, arm_joins);
            rewrite_case_of_join_ctor_rec(tail, join, slot, ctors, arm_joins);
        }
        | AnfBody::IfCmp { then_branch, else_branch, .. } => {
            rewrite_case_of_join_ctor_rec(then_branch, join, slot, ctors, arm_joins);
            rewrite_case_of_join_ctor_rec(else_branch, join, slot, ctors, arm_joins);
        }
        | AnfBody::Switch { arms, .. } => {
            for arm in arms {
                rewrite_case_of_join_ctor_rec(&mut arm.body, join, slot, ctors, arm_joins);
            }
        }
        | AnfBody::Jump { join: target, args } if *target == join => {
            if let AnfAtom::Var(v) = &args[slot]
                && let Some((ctor_idx, payload)) = ctors.get(v)
                && let Some(&arm_j) = arm_joins.get(ctor_idx)
            {
                *target = arm_j;
                args[slot] = payload.clone();
            }
        }
        | _ => {}
    }
}

fn check_join_jumps_int(
    body: &AnfBody, join: AnfJoinId, slot: usize, outer_ints: &HashMap<AnfVarId, i64>,
    count: &mut usize, all_ok: &mut bool,
) {
    let mut ints = outer_ints.clone();
    check_join_jumps_int_rec(body, join, slot, &mut ints, count, all_ok);
}

fn check_join_jumps_int_rec(
    body: &AnfBody, join: AnfJoinId, slot: usize, ints: &mut HashMap<AnfVarId, i64>,
    count: &mut usize, all_ok: &mut bool,
) {
    if !*all_ok {
        return;
    }
    match body {
        | AnfBody::Let { binder, rhs, tail, .. } => {
            let added = if let AnfRhs::Atom(AnfAtom::Int(n)) = rhs {
                ints.insert(*binder, *n);
                true
            } else {
                false
            };
            check_join_jumps_int_rec(tail, join, slot, ints, count, all_ok);
            if added {
                ints.remove(binder);
            }
        }
        | AnfBody::LetJoin { body, tail, .. } => {
            check_join_jumps_int_rec(body, join, slot, ints, count, all_ok);
            check_join_jumps_int_rec(tail, join, slot, ints, count, all_ok);
        }
        | AnfBody::Jump { join: target, args } if *target == join => {
            *count += 1;
            match args.get(slot) {
                | Some(AnfAtom::Int(_)) => {}
                | Some(AnfAtom::Var(v)) if ints.contains_key(v) => {}
                | _ => *all_ok = false,
            }
        }
        | AnfBody::IfCmp { then_branch, else_branch, .. } => {
            check_join_jumps_int_rec(then_branch, join, slot, ints, count, all_ok);
            check_join_jumps_int_rec(else_branch, join, slot, ints, count, all_ok);
        }
        | AnfBody::Switch { arms, .. } => {
            for arm in arms {
                check_join_jumps_int_rec(&arm.body, join, slot, ints, count, all_ok);
            }
        }
        | _ => {}
    }
}

#[allow(clippy::too_many_arguments)]
fn rewrite_if_of_join(
    body: &mut AnfBody, join: AnfJoinId, slot: usize, op: CbvCmpOp, const_val: i64,
    lhs_is_param: bool, ints: &HashMap<AnfVarId, i64>, j_then: AnfJoinId, j_else: AnfJoinId,
) {
    match body {
        | AnfBody::Let { tail, .. } => {
            rewrite_if_of_join(tail, join, slot, op, const_val, lhs_is_param, ints, j_then, j_else);
        }
        | AnfBody::LetJoin { body: jbody, tail, .. } => {
            rewrite_if_of_join(
                jbody,
                join,
                slot,
                op,
                const_val,
                lhs_is_param,
                ints,
                j_then,
                j_else,
            );
            rewrite_if_of_join(tail, join, slot, op, const_val, lhs_is_param, ints, j_then, j_else);
        }
        | AnfBody::IfCmp { then_branch, else_branch, .. } => {
            rewrite_if_of_join(
                then_branch,
                join,
                slot,
                op,
                const_val,
                lhs_is_param,
                ints,
                j_then,
                j_else,
            );
            rewrite_if_of_join(
                else_branch,
                join,
                slot,
                op,
                const_val,
                lhs_is_param,
                ints,
                j_then,
                j_else,
            );
        }
        | AnfBody::Switch { arms, .. } => {
            for arm in arms {
                rewrite_if_of_join(
                    &mut arm.body,
                    join,
                    slot,
                    op,
                    const_val,
                    lhs_is_param,
                    ints,
                    j_then,
                    j_else,
                );
            }
        }
        | AnfBody::Jump { join: target, args } if *target == join => {
            let val = match &args[slot] {
                | AnfAtom::Int(n) => *n,
                | AnfAtom::Var(v) => ints[v],
                | _ => unreachable!("verified int arg"),
            };
            let cond = if lhs_is_param { op.eval(val, const_val) } else { op.eval(const_val, val) };
            *target = if cond { j_then } else { j_else };
            args.remove(slot);
        }
        | _ => {}
    }
}

/* ----------- Pass 3: Single-Use Join/Closure Inline & Contify ------------ */

struct ClosureDef {
    params: Vec<AnfParam>,
    body: AnfBody,
}

struct InlineState<'a> {
    next_var: &'a mut u32,
    next_join: &'a mut u32,
    counts: &'a UsageCounts,
    closures: HashMap<AnfVarId, ClosureDef>,
    single_joins: HashMap<AnfJoinId, (Vec<AnfParam>, AnfBody)>,
    changed: bool,
}

impl InlineState<'_> {
    fn fresh_var(&mut self) -> AnfVarId {
        let id = AnfVarId(*self.next_var);
        *self.next_var += 1;
        id
    }

    fn fresh_join(&mut self) -> AnfJoinId {
        let id = AnfJoinId(*self.next_join);
        *self.next_join += 1;
        id
    }

    fn rewrite_body(&mut self, body: AnfBody) -> AnfBody {
        zydeco_foundation::stack::maybe_grow(|| match body {
            | AnfBody::Let { binder, ty, rhs, tail } => {
                // Non-escaping tail-recursive closure contification.
                if let AnfRhs::RecClosure { self_var, params, ret_ty, body: rec_body } = rhs {
                    if let Some(contified) =
                        self.try_contify(binder, self_var, &params, &ret_ty, &rec_body, &tail)
                    {
                        self.changed = true;
                        return contified;
                    }
                    let rec_body = self.rewrite_body(*rec_body);
                    let tail = self.rewrite_body(*tail);
                    return AnfBody::Let {
                        binder,
                        ty,
                        rhs: AnfRhs::RecClosure {
                            self_var,
                            params,
                            ret_ty,
                            body: Box::new(rec_body),
                        },
                        tail: Box::new(tail),
                    };
                }

                // Bounded small-function or single-use closure inlining for non-tail calls.
                if let AnfRhs::Call { callee: AnfAtom::Var(f), ref args } = rhs
                    && let Some(def) = self.closures.get(&f)
                    && def.params.len() == args.len()
                    && (self.counts.var_uses(f) == 1 || body_cost(&def.body) <= MAX_INLINE_COST)
                {
                    self.changed = true;
                    let params = def.params.clone();
                    let fn_body = def.body.clone();
                    let inlined = self.clone_and_subst(&fn_body, &params, args);
                    return self.wire_nontail_return(binder, ty, inlined, *tail);
                }

                let rhs = if let AnfRhs::Closure { params, ret_ty, body: c_body } = rhs {
                    let c_body = self.rewrite_body(*c_body);
                    self.closures.insert(
                        binder,
                        ClosureDef { params: params.clone(), body: c_body.clone() },
                    );
                    AnfRhs::Closure { params, ret_ty, body: Box::new(c_body) }
                } else {
                    rhs
                };
                let tail = self.rewrite_body(*tail);
                self.closures.remove(&binder);
                AnfBody::Let { binder, ty, rhs, tail: Box::new(tail) }
            }
            | AnfBody::LetJoin { join, recursive, params, body, tail } => {
                let body = self.rewrite_body(*body);
                if !recursive && self.counts.join_uses(join) == 1 {
                    self.single_joins.insert(join, (params.clone(), body.clone()));
                    let before = self.changed;
                    let new_tail = self.rewrite_body(*tail);
                    let consumed = !self.single_joins.contains_key(&join);
                    if consumed {
                        return new_tail;
                    }
                    self.single_joins.remove(&join);
                    self.changed = before;
                    return AnfBody::LetJoin {
                        join,
                        recursive,
                        params,
                        body: Box::new(body),
                        tail: Box::new(new_tail),
                    };
                }
                let tail = self.rewrite_body(*tail);
                AnfBody::LetJoin {
                    join,
                    recursive,
                    params,
                    body: Box::new(body),
                    tail: Box::new(tail),
                }
            }
            | AnfBody::Jump { join, args } => {
                if let Some((params, jbody)) = self.single_joins.remove(&join)
                    && params.len() == args.len()
                {
                    self.changed = true;
                    return self.clone_and_subst(&jbody, &params, &args);
                }
                AnfBody::Jump { join, args }
            }
            | AnfBody::TailCall { callee: AnfAtom::Var(f), args } => {
                if let Some(def) = self.closures.get(&f)
                    && def.params.len() == args.len()
                    && (self.counts.var_uses(f) == 1 || body_cost(&def.body) <= MAX_INLINE_COST)
                {
                    self.changed = true;
                    let params = def.params.clone();
                    let fn_body = def.body.clone();
                    return self.clone_and_subst(&fn_body, &params, &args);
                }
                AnfBody::TailCall { callee: AnfAtom::Var(f), args }
            }
            | AnfBody::IfCmp { op, lhs, rhs, then_branch, else_branch } => AnfBody::IfCmp {
                op,
                lhs,
                rhs,
                then_branch: Box::new(self.rewrite_body(*then_branch)),
                else_branch: Box::new(self.rewrite_body(*else_branch)),
            },
            | AnfBody::Switch { scrut, data, arms } => AnfBody::Switch {
                scrut,
                data,
                arms: arms
                    .into_iter()
                    .map(|arm| AnfSwitchArm {
                        ctor_idx: arm.ctor_idx,
                        binder: arm.binder,
                        body: self.rewrite_body(arm.body),
                    })
                    .collect(),
            },
            | other => other,
        })
    }

    fn try_contify(
        &mut self, f: AnfVarId, self_var: AnfVarId, params: &[AnfParam], ret_ty: &CbvType,
        rec_body: &AnfBody, tail: &AnfBody,
    ) -> Option<AnfBody> {
        if !all_uses_are_direct_tail_calls(rec_body, self_var, params.len()) {
            return None;
        }
        // Case 1: every use of `f` in `tail` is a direct tail call (outside closures).
        if all_uses_are_direct_tail_calls(tail, f, params.len()) {
            let j = self.fresh_join();
            let mut new_body = rec_body.clone();
            rewrite_tailcalls_to_join(&mut new_body, self_var, j);
            let mut new_tail = tail.clone();
            rewrite_tailcalls_to_join(&mut new_tail, f, j);
            return Some(AnfBody::LetJoin {
                join: j,
                recursive: true,
                params: params.to_vec(),
                body: Box::new(new_body),
                tail: Box::new(new_tail),
            });
        }
        // Case 2: single non-tail `let r = call f(args) in after` at the root of `tail`
        // (with no other uses of `f` in `after`).
        if let AnfBody::Let {
            binder: r,
            ty: r_ty,
            rhs: AnfRhs::Call { callee: AnfAtom::Var(c), args },
            tail: after,
        } = tail
            && *c == f
            && args.len() == params.len()
            && !body_mentions_var(after, f)
            && *r_ty == *ret_ty
        {
            let j_loop = self.fresh_join();
            let j_ret = self.fresh_join();
            let mut new_body = rec_body.clone();
            rewrite_tailcalls_to_join(&mut new_body, self_var, j_loop);
            let wired_body = self.rewrite_returns_to_join(new_body, j_ret, ret_ty);
            let loop_join = AnfBody::LetJoin {
                join: j_loop,
                recursive: true,
                params: params.to_vec(),
                body: Box::new(wired_body),
                tail: Box::new(AnfBody::Jump { join: j_loop, args: args.clone() }),
            };
            return Some(AnfBody::LetJoin {
                join: j_ret,
                recursive: false,
                params: vec![AnfParam { var: *r, ty: ret_ty.clone() }],
                body: after.clone(),
                tail: Box::new(loop_join),
            });
        }
        None
    }

    fn wire_nontail_return(
        &mut self, binder: AnfVarId, ty: CbvType, inlined: AnfBody, tail: AnfBody,
    ) -> AnfBody {
        if let AnfBody::Return(atom) = inlined {
            return AnfBody::Let { binder, ty, rhs: AnfRhs::Atom(atom), tail: Box::new(tail) };
        }
        let j_ret = self.fresh_join();
        let wired = self.rewrite_returns_to_join(inlined, j_ret, &ty);
        AnfBody::LetJoin {
            join: j_ret,
            recursive: false,
            params: vec![AnfParam { var: binder, ty }],
            body: Box::new(tail),
            tail: Box::new(wired),
        }
    }

    fn rewrite_returns_to_join(
        &mut self, body: AnfBody, j_ret: AnfJoinId, ret_ty: &CbvType,
    ) -> AnfBody {
        match body {
            | AnfBody::Return(atom) => AnfBody::Jump { join: j_ret, args: vec![atom] },
            | AnfBody::TailCall { callee, args } => {
                let tmp = self.fresh_var();
                AnfBody::Let {
                    binder: tmp,
                    ty: ret_ty.clone(),
                    rhs: AnfRhs::Call { callee, args },
                    tail: Box::new(AnfBody::Jump { join: j_ret, args: vec![AnfAtom::Var(tmp)] }),
                }
            }
            | AnfBody::Let { binder, ty, rhs, tail } => AnfBody::Let {
                binder,
                ty,
                rhs,
                tail: Box::new(self.rewrite_returns_to_join(*tail, j_ret, ret_ty)),
            },
            | AnfBody::LetJoin { join, recursive, params, body: jbody, tail } => AnfBody::LetJoin {
                join,
                recursive,
                params,
                body: Box::new(self.rewrite_returns_to_join(*jbody, j_ret, ret_ty)),
                tail: Box::new(self.rewrite_returns_to_join(*tail, j_ret, ret_ty)),
            },
            | AnfBody::IfCmp { op, lhs, rhs, then_branch, else_branch } => AnfBody::IfCmp {
                op,
                lhs,
                rhs,
                then_branch: Box::new(self.rewrite_returns_to_join(*then_branch, j_ret, ret_ty)),
                else_branch: Box::new(self.rewrite_returns_to_join(*else_branch, j_ret, ret_ty)),
            },
            | AnfBody::Switch { scrut, data, arms } => AnfBody::Switch {
                scrut,
                data,
                arms: arms
                    .into_iter()
                    .map(|arm| AnfSwitchArm {
                        ctor_idx: arm.ctor_idx,
                        binder: arm.binder,
                        body: self.rewrite_returns_to_join(arm.body, j_ret, ret_ty),
                    })
                    .collect(),
            },
            | jump @ AnfBody::Jump { .. } => jump,
        }
    }

    fn clone_and_subst(
        &mut self, body: &AnfBody, params: &[AnfParam], args: &[AnfAtom],
    ) -> AnfBody {
        let mut var_subst: HashMap<AnfVarId, AnfAtom> =
            params.iter().zip(args).map(|(p, a)| (p.var, a.clone())).collect();
        let mut join_subst: HashMap<AnfJoinId, AnfJoinId> = HashMap::new();
        self.freshen_body(body, &mut var_subst, &mut join_subst)
    }

    fn freshen_body(
        &mut self, body: &AnfBody, vs: &mut HashMap<AnfVarId, AnfAtom>,
        js: &mut HashMap<AnfJoinId, AnfJoinId>,
    ) -> AnfBody {
        match body {
            | AnfBody::Let { binder, ty, rhs, tail } => {
                let rhs = self.freshen_rhs(rhs, vs, js);
                let new_b = self.fresh_var();
                let prev = vs.insert(*binder, AnfAtom::Var(new_b));
                let tail = self.freshen_body(tail, vs, js);
                restore_map(vs, *binder, prev);
                AnfBody::Let { binder: new_b, ty: ty.clone(), rhs, tail: Box::new(tail) }
            }
            | AnfBody::LetJoin { join, recursive, params, body: jbody, tail } => {
                let new_j = self.fresh_join();
                let mut new_params = Vec::with_capacity(params.len());
                let mut saved_p = Vec::with_capacity(params.len());
                for p in params {
                    let nv = self.fresh_var();
                    saved_p.push((p.var, vs.insert(p.var, AnfAtom::Var(nv))));
                    new_params.push(AnfParam { var: nv, ty: p.ty.clone() });
                }
                let prev_j = if *recursive { js.insert(*join, new_j) } else { None };
                let jbody = self.freshen_body(jbody, vs, js);
                for (old, prev) in saved_p.into_iter().rev() {
                    restore_map(vs, old, prev);
                }
                let prev_j = if *recursive { prev_j } else { js.insert(*join, new_j) };
                let tail = self.freshen_body(tail, vs, js);
                restore_map(js, *join, prev_j);
                AnfBody::LetJoin {
                    join: new_j,
                    recursive: *recursive,
                    params: new_params,
                    body: Box::new(jbody),
                    tail: Box::new(tail),
                }
            }
            | AnfBody::Jump { join, args } => AnfBody::Jump {
                join: js.get(join).copied().unwrap_or(*join),
                args: args.iter().map(|a| subst_atom(a, vs)).collect(),
            },
            | AnfBody::TailCall { callee, args } => AnfBody::TailCall {
                callee: subst_atom(callee, vs),
                args: args.iter().map(|a| subst_atom(a, vs)).collect(),
            },
            | AnfBody::Return(a) => AnfBody::Return(subst_atom(a, vs)),
            | AnfBody::IfCmp { op, lhs, rhs, then_branch, else_branch } => AnfBody::IfCmp {
                op: *op,
                lhs: subst_atom(lhs, vs),
                rhs: subst_atom(rhs, vs),
                then_branch: Box::new(self.freshen_body(then_branch, vs, js)),
                else_branch: Box::new(self.freshen_body(else_branch, vs, js)),
            },
            | AnfBody::Switch { scrut, data, arms } => {
                let scrut = subst_atom(scrut, vs);
                let arms = arms
                    .iter()
                    .map(|arm| {
                        let nb = self.fresh_var();
                        let prev = vs.insert(arm.binder, AnfAtom::Var(nb));
                        let b = self.freshen_body(&arm.body, vs, js);
                        restore_map(vs, arm.binder, prev);
                        AnfSwitchArm { ctor_idx: arm.ctor_idx, binder: nb, body: b }
                    })
                    .collect();
                AnfBody::Switch { scrut, data: *data, arms }
            }
        }
    }

    fn freshen_rhs(
        &mut self, rhs: &AnfRhs, vs: &mut HashMap<AnfVarId, AnfAtom>,
        _js: &mut HashMap<AnfJoinId, AnfJoinId>,
    ) -> AnfRhs {
        match rhs {
            | AnfRhs::Atom(a) => AnfRhs::Atom(subst_atom(a, vs)),
            | AnfRhs::Prim { op, args } => {
                AnfRhs::Prim { op: *op, args: args.iter().map(|a| subst_atom(a, vs)).collect() }
            }
            | AnfRhs::Tuple(elems) => {
                AnfRhs::Tuple(elems.iter().map(|a| subst_atom(a, vs)).collect())
            }
            | AnfRhs::Proj { tuple, index } => {
                AnfRhs::Proj { tuple: subst_atom(tuple, vs), index: *index }
            }
            | AnfRhs::Ctor { data, ctor_idx, payload } => {
                AnfRhs::Ctor { data: *data, ctor_idx: *ctor_idx, payload: subst_atom(payload, vs) }
            }
            | AnfRhs::Call { callee, args } => AnfRhs::Call {
                callee: subst_atom(callee, vs),
                args: args.iter().map(|a| subst_atom(a, vs)).collect(),
            },
            | AnfRhs::Closure { params, ret_ty, body } => {
                let mut new_params = Vec::with_capacity(params.len());
                let mut saved = Vec::with_capacity(params.len());
                for p in params {
                    let nv = self.fresh_var();
                    saved.push((p.var, vs.insert(p.var, AnfAtom::Var(nv))));
                    new_params.push(AnfParam { var: nv, ty: p.ty.clone() });
                }
                let mut inner_js = HashMap::new();
                let new_body = self.freshen_body(body, vs, &mut inner_js);
                for (old, prev) in saved.into_iter().rev() {
                    restore_map(vs, old, prev);
                }
                AnfRhs::Closure {
                    params: new_params,
                    ret_ty: ret_ty.clone(),
                    body: Box::new(new_body),
                }
            }
            | AnfRhs::RecClosure { self_var, params, ret_ty, body } => {
                let new_self = self.fresh_var();
                let prev_self = vs.insert(*self_var, AnfAtom::Var(new_self));
                let mut new_params = Vec::with_capacity(params.len());
                let mut saved = Vec::with_capacity(params.len());
                for p in params {
                    let nv = self.fresh_var();
                    saved.push((p.var, vs.insert(p.var, AnfAtom::Var(nv))));
                    new_params.push(AnfParam { var: nv, ty: p.ty.clone() });
                }
                let mut inner_js = HashMap::new();
                let new_body = self.freshen_body(body, vs, &mut inner_js);
                for (old, prev) in saved.into_iter().rev() {
                    restore_map(vs, old, prev);
                }
                restore_map(vs, *self_var, prev_self);
                AnfRhs::RecClosure {
                    self_var: new_self,
                    params: new_params,
                    ret_ty: ret_ty.clone(),
                    body: Box::new(new_body),
                }
            }
        }
    }
}

fn all_uses_are_direct_tail_calls(body: &AnfBody, target: AnfVarId, arity: usize) -> bool {
    match body {
        | AnfBody::Let { rhs, tail, .. } => {
            !rhs_mentions_var(rhs, target) && all_uses_are_direct_tail_calls(tail, target, arity)
        }
        | AnfBody::LetJoin { body, tail, .. } => {
            all_uses_are_direct_tail_calls(body, target, arity)
                && all_uses_are_direct_tail_calls(tail, target, arity)
        }
        | AnfBody::Jump { args, .. } => args.iter().all(|a| *a != AnfAtom::Var(target)),
        | AnfBody::TailCall { callee, args } => {
            if args.contains(&AnfAtom::Var(target)) {
                return false;
            }
            if *callee == AnfAtom::Var(target) { args.len() == arity } else { true }
        }
        | AnfBody::Return(a) => *a != AnfAtom::Var(target),
        | AnfBody::IfCmp { lhs, rhs, then_branch, else_branch, .. } => {
            *lhs != AnfAtom::Var(target)
                && *rhs != AnfAtom::Var(target)
                && all_uses_are_direct_tail_calls(then_branch, target, arity)
                && all_uses_are_direct_tail_calls(else_branch, target, arity)
        }
        | AnfBody::Switch { scrut, arms, .. } => {
            *scrut != AnfAtom::Var(target)
                && arms.iter().all(|a| all_uses_are_direct_tail_calls(&a.body, target, arity))
        }
    }
}

fn rewrite_tailcalls_to_join(body: &mut AnfBody, target: AnfVarId, join: AnfJoinId) {
    match body {
        | AnfBody::Let { tail, .. } => rewrite_tailcalls_to_join(tail, target, join),
        | AnfBody::LetJoin { body: jbody, tail, .. } => {
            rewrite_tailcalls_to_join(jbody, target, join);
            rewrite_tailcalls_to_join(tail, target, join);
        }
        | AnfBody::TailCall { callee, args } if *callee == AnfAtom::Var(target) => {
            let moved_args = std::mem::take(args);
            *body = AnfBody::Jump { join, args: moved_args };
        }
        | AnfBody::IfCmp { then_branch, else_branch, .. } => {
            rewrite_tailcalls_to_join(then_branch, target, join);
            rewrite_tailcalls_to_join(else_branch, target, join);
        }
        | AnfBody::Switch { arms, .. } => {
            for arm in arms {
                rewrite_tailcalls_to_join(&mut arm.body, target, join);
            }
        }
        | _ => {}
    }
}

/* --------------------- Pass 4: Dead Code Elimination ---------------------- */

fn dce_body(body: AnfBody, counts: &UsageCounts, changed: &mut bool) -> AnfBody {
    zydeco_foundation::stack::maybe_grow(|| match body {
        | AnfBody::Let { binder, ty, rhs, tail } => {
            if counts.var_uses(binder) == 0 && is_pure_rhs(&rhs) {
                *changed = true;
                return dce_body(*tail, counts, changed);
            }
            let rhs = match rhs {
                | AnfRhs::Closure { params, ret_ty, body: c_body } => AnfRhs::Closure {
                    params,
                    ret_ty,
                    body: Box::new(dce_body(*c_body, counts, changed)),
                },
                | AnfRhs::RecClosure { self_var, params, ret_ty, body: c_body } => {
                    AnfRhs::RecClosure {
                        self_var,
                        params,
                        ret_ty,
                        body: Box::new(dce_body(*c_body, counts, changed)),
                    }
                }
                | other => other,
            };
            AnfBody::Let { binder, ty, rhs, tail: Box::new(dce_body(*tail, counts, changed)) }
        }
        | AnfBody::LetJoin { join, recursive, params, body, tail } => {
            if counts.join_tail_uses(join) == 0 {
                *changed = true;
                return dce_body(*tail, counts, changed);
            }
            AnfBody::LetJoin {
                join,
                recursive,
                params,
                body: Box::new(dce_body(*body, counts, changed)),
                tail: Box::new(dce_body(*tail, counts, changed)),
            }
        }
        | AnfBody::IfCmp { op, lhs, rhs, then_branch, else_branch } => AnfBody::IfCmp {
            op,
            lhs,
            rhs,
            then_branch: Box::new(dce_body(*then_branch, counts, changed)),
            else_branch: Box::new(dce_body(*else_branch, counts, changed)),
        },
        | AnfBody::Switch { scrut, data, arms } => AnfBody::Switch {
            scrut,
            data,
            arms: arms
                .into_iter()
                .map(|arm| AnfSwitchArm {
                    ctor_idx: arm.ctor_idx,
                    binder: arm.binder,
                    body: dce_body(arm.body, counts, changed),
                })
                .collect(),
        },
        | other => other,
    })
}

fn subst_atom(atom: &AnfAtom, subst: &HashMap<AnfVarId, AnfAtom>) -> AnfAtom {
    match atom {
        | AnfAtom::Var(v) => subst.get(v).cloned().unwrap_or(AnfAtom::Var(*v)),
        | other => other.clone(),
    }
}

fn restore_map<K: Eq + std::hash::Hash, V>(map: &mut HashMap<K, V>, key: K, prev: Option<V>) {
    match prev {
        | Some(old) => {
            map.insert(key, old);
        }
        | None => {
            map.remove(&key);
        }
    }
}
