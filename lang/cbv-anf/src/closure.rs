//! First-order closure conversion matching `zydeco-machine` layouts.
//!
//! - 0 captures: static `.data` closure record (`environment = UNIT_WORD`).
//! - 1 capture: direct word stored in `Closure.environment`.
//! - >= 2 captures: flat `ALLOC_KIND_SCANNED` tuple pointed to by `Closure.environment`.

use crate::anf::{AnfAtom, AnfBody, AnfJoinId, AnfProgram, AnfRhs, AnfVarId};
use crate::syntax::{CbvCmpOp, CbvDataDecl, CbvDataId, CbvPrimOp, CbvType};
use std::collections::{BTreeSet, HashMap, HashSet};

/// Globally unique variable identifier in the closure-converted IR.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ClVarId(pub u32);

/// Globally unique local join-point identifier in the closure-converted IR.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ClJoinId(pub u32);

/// Identifier for a top-level lifted function (`ClFnId(0)` is program entry).
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ClFnId(pub u32);

/// Typed parameter for lifted functions and local join points.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ClParam {
    pub var: ClVarId,
    pub ty: CbvType,
}

/// Atomic value operand.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ClAtom {
    Var(ClVarId),
    Unit,
    Int(i64),
    String(String),
}

/// Direct vs indirect callee resolution.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ClCallee {
    Direct { func: ClFnId, env: ClAtom },
    Indirect { closure: ClAtom },
}

/// Right-hand sides in closure-converted ANF.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ClRhs {
    Atom(ClAtom),
    Prim { op: CbvPrimOp, args: Vec<ClAtom> },
    Tuple(Vec<ClAtom>),
    Proj { tuple: ClAtom, index: usize },
    Ctor { data: CbvDataId, ctor_idx: usize, payload: ClAtom },
    MakeClosure { func: ClFnId, captures: Vec<ClVarId> },
    MakeSelfClosure { func: ClFnId, env_var: ClVarId },
    Call { callee: ClCallee, args: Vec<ClAtom> },
}

/// One arm of [`ClBody::Switch`].
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ClSwitchArm {
    pub ctor_idx: usize,
    pub binder: ClVarId,
    pub body: ClBody,
}

/// Computation body inside a lifted function.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ClBody {
    Let {
        id: u32,
        binder: ClVarId,
        ty: CbvType,
        rhs: ClRhs,
        tail: Box<ClBody>,
    },
    LetJoin {
        join: ClJoinId,
        recursive: bool,
        params: Vec<ClParam>,
        body: Box<ClBody>,
        tail: Box<ClBody>,
    },
    Jump {
        join: ClJoinId,
        args: Vec<ClAtom>,
    },
    TailCall {
        callee: ClCallee,
        args: Vec<ClAtom>,
    },
    Return(ClAtom),
    IfCmp {
        op: CbvCmpOp,
        lhs: ClAtom,
        rhs: ClAtom,
        then_branch: Box<ClBody>,
        else_branch: Box<ClBody>,
    },
    Switch {
        scrut: ClAtom,
        data: CbvDataId,
        arms: Vec<ClSwitchArm>,
    },
}

/// One first-order lifted function compiled via `CallConv::Tail`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ClFunc {
    pub id: ClFnId,
    pub params: Vec<ClParam>,
    pub ret_ty: CbvType,
    pub env_var: Option<ClVarId>,
    pub env_ty: Option<CbvType>,
    pub body: ClBody,
}

/// Complete first-order closure-converted program.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ClosureProgram {
    pub datas: Vec<CbvDataDecl>,
    pub funcs: Vec<ClFunc>,
    pub result_ty: CbvType,
}

impl ClosureProgram {
    /// Convert an [`AnfProgram`] into top-level first-order functions.
    ///
    /// When `direct_closure_calls` is enabled (`AnfOptPlan::Default`), calls to statically
    /// known closure bindings become direct calls and non-escaping closures omit their 2-word
    /// closure wrapper.
    pub fn from_anf(anf: &AnfProgram, direct_closure_calls: bool) -> Self {
        let var_tys = collect_var_types(&anf.body);
        let escaping = collect_escaping_vars(&anf.body);
        let mut conv = Converter {
            var_tys,
            escaping,
            direct_closure_calls,
            funcs: Vec::new(),
            next_var: 0,
            next_join: 0,
            next_let: 0,
        };
        let entry_id = conv.reserve_func();
        let mut env = ScopeEnv::default();
        let body = conv.convert_body(&anf.body, &mut env);
        conv.funcs[entry_id.0 as usize] = ClFunc {
            id: entry_id,
            params: Vec::new(),
            ret_ty: anf.result_ty.clone(),
            env_var: None,
            env_ty: None,
            body,
        };
        Self { datas: anf.datas.clone(), funcs: conv.funcs, result_ty: anf.result_ty.clone() }
    }
}

#[derive(Clone)]
enum VarBinding {
    Local(ClVarId),
    /// Known non-escaping or directly-callable closure binding.
    DirectClosure {
        func: ClFnId,
        env: ClAtom,
        /// `Some(cl_var)` if a closure object was also materialized for escaping uses.
        boxed: Option<ClVarId>,
    },
    /// `self_var` inside a recursive function body.
    SelfRec {
        func: ClFnId,
        env_var: Option<ClVarId>,
    },
}

#[derive(Clone, Default)]
struct ScopeEnv {
    vars: HashMap<AnfVarId, VarBinding>,
    joins: HashMap<AnfJoinId, ClJoinId>,
}

struct Converter {
    var_tys: HashMap<AnfVarId, CbvType>,
    escaping: HashSet<AnfVarId>,
    direct_closure_calls: bool,
    funcs: Vec<ClFunc>,
    next_var: u32,
    next_join: u32,
    next_let: u32,
}

impl Converter {
    fn fresh_var(&mut self) -> ClVarId {
        let id = ClVarId(self.next_var);
        self.next_var += 1;
        id
    }

    fn fresh_join(&mut self) -> ClJoinId {
        let id = ClJoinId(self.next_join);
        self.next_join += 1;
        id
    }

    fn fresh_let_id(&mut self) -> u32 {
        let id = self.next_let;
        self.next_let += 1;
        id
    }

    fn reserve_func(&mut self) -> ClFnId {
        let id = ClFnId(self.funcs.len() as u32);
        self.funcs.push(ClFunc {
            id,
            params: Vec::new(),
            ret_ty: CbvType::Unit,
            env_var: None,
            env_ty: None,
            body: ClBody::Return(ClAtom::Unit),
        });
        id
    }

    fn convert_atom_value(
        &mut self, atom: &AnfAtom, env: &ScopeEnv, prefix: &mut Vec<(u32, ClVarId, CbvType, ClRhs)>,
    ) -> ClAtom {
        match atom {
            | AnfAtom::Unit => ClAtom::Unit,
            | AnfAtom::Int(n) => ClAtom::Int(*n),
            | AnfAtom::String(s) => ClAtom::String(s.clone()),
            | AnfAtom::Var(v) => match env.vars.get(v).expect("validated ANF var in scope") {
                | VarBinding::Local(cv) => ClAtom::Var(*cv),
                | VarBinding::DirectClosure { boxed: Some(cv), .. } => ClAtom::Var(*cv),
                | VarBinding::DirectClosure { func, env: ClAtom::Unit, boxed: None } => {
                    let tmp = self.fresh_var();
                    prefix.push((
                        self.fresh_let_id(),
                        tmp,
                        self.var_tys.get(v).cloned().unwrap_or(CbvType::Unit),
                        ClRhs::MakeClosure { func: *func, captures: Vec::new() },
                    ));
                    ClAtom::Var(tmp)
                }
                | VarBinding::DirectClosure { boxed: None, .. } => {
                    unreachable!("escaping multi-capture closure must be boxed")
                }
                | VarBinding::SelfRec { func, env_var: None } => {
                    let tmp = self.fresh_var();
                    prefix.push((
                        self.fresh_let_id(),
                        tmp,
                        self.var_tys.get(v).cloned().unwrap_or(CbvType::Unit),
                        ClRhs::MakeClosure { func: *func, captures: Vec::new() },
                    ));
                    ClAtom::Var(tmp)
                }
                | VarBinding::SelfRec { func, env_var: Some(ev) } => {
                    let tmp = self.fresh_var();
                    prefix.push((
                        self.fresh_let_id(),
                        tmp,
                        self.var_tys.get(v).cloned().unwrap_or(CbvType::Unit),
                        ClRhs::MakeSelfClosure { func: *func, env_var: *ev },
                    ));
                    ClAtom::Var(tmp)
                }
            },
        }
    }

    fn convert_callee(
        &mut self, callee: &AnfAtom, env: &ScopeEnv,
        prefix: &mut Vec<(u32, ClVarId, CbvType, ClRhs)>,
    ) -> ClCallee {
        if let AnfAtom::Var(v) = callee {
            match env.vars.get(v).expect("validated ANF callee in scope") {
                | VarBinding::SelfRec { func, env_var } => {
                    let env_atom = env_var.map_or(ClAtom::Unit, ClAtom::Var);
                    return ClCallee::Direct { func: *func, env: env_atom };
                }
                | VarBinding::DirectClosure { func, env: env_atom, .. }
                    if self.direct_closure_calls =>
                {
                    return ClCallee::Direct { func: *func, env: env_atom.clone() };
                }
                | VarBinding::DirectClosure { boxed: Some(cv), .. } => {
                    return ClCallee::Indirect { closure: ClAtom::Var(*cv) };
                }
                | VarBinding::Local(cv) => {
                    return ClCallee::Indirect { closure: ClAtom::Var(*cv) };
                }
                | _ => {}
            }
        }
        let atom = self.convert_atom_value(callee, env, prefix);
        ClCallee::Indirect { closure: atom }
    }

    fn wrap_prefix(mut body: ClBody, prefix: Vec<(u32, ClVarId, CbvType, ClRhs)>) -> ClBody {
        for (id, binder, ty, rhs) in prefix.into_iter().rev() {
            body = ClBody::Let { id, binder, ty, rhs, tail: Box::new(body) };
        }
        body
    }

    fn convert_closure(
        &mut self, self_var: Option<AnfVarId>, params: &[crate::anf::AnfParam], ret_ty: &CbvType,
        body: &AnfBody, outer_env: &ScopeEnv,
        outer_prefix: &mut Vec<(u32, ClVarId, CbvType, ClRhs)>,
    ) -> (ClFnId, Vec<AnfVarId>, Vec<ClVarId>) {
        let mut bound: HashSet<AnfVarId> = params.iter().map(|p| p.var).collect();
        if let Some(sv) = self_var {
            bound.insert(sv);
        }
        let mut free_set = BTreeSet::new();
        collect_free_vars(body, &bound, &mut free_set);
        let free_vars: Vec<AnfVarId> = free_set.into_iter().collect();

        // Any outer variable captured by this closure must be materialized as a `ClVarId`.
        let mut capture_cl_vars = Vec::with_capacity(free_vars.len());
        let mut capture_tys = Vec::with_capacity(free_vars.len());
        for &fv in &free_vars {
            let cap_ty = self.var_tys.get(&fv).cloned().unwrap_or(CbvType::Unit);
            let cv = match outer_env.vars.get(&fv).expect("free var in scope") {
                | VarBinding::Local(cv) => *cv,
                | VarBinding::DirectClosure { boxed: Some(cv), .. } => *cv,
                | VarBinding::DirectClosure { func, env: ClAtom::Unit, boxed: None } => {
                    let tmp = self.fresh_var();
                    outer_prefix.push((
                        self.fresh_let_id(),
                        tmp,
                        cap_ty.clone(),
                        ClRhs::MakeClosure { func: *func, captures: Vec::new() },
                    ));
                    tmp
                }
                | VarBinding::SelfRec { func, env_var: None } => {
                    let tmp = self.fresh_var();
                    outer_prefix.push((
                        self.fresh_let_id(),
                        tmp,
                        cap_ty.clone(),
                        ClRhs::MakeClosure { func: *func, captures: Vec::new() },
                    ));
                    tmp
                }
                | VarBinding::SelfRec { func, env_var: Some(ev) } => {
                    let tmp = self.fresh_var();
                    outer_prefix.push((
                        self.fresh_let_id(),
                        tmp,
                        cap_ty.clone(),
                        ClRhs::MakeSelfClosure { func: *func, env_var: *ev },
                    ));
                    tmp
                }
                | VarBinding::DirectClosure { boxed: None, .. } => {
                    unreachable!("captured non-static closure must be boxed")
                }
            };
            capture_cl_vars.push(cv);
            capture_tys.push(cap_ty);
        }

        let fn_id = self.reserve_func();
        let mut inner_env = ScopeEnv::default();
        let mut unpack_prefix = Vec::new();
        let (env_var, env_ty) = match free_vars.len() {
            | 0 => (None, None),
            | 1 => {
                let ev = self.fresh_var();
                inner_env.vars.insert(free_vars[0], VarBinding::Local(ev));
                (Some(ev), Some(capture_tys[0].clone()))
            }
            | _ => {
                let ev = self.fresh_var();
                for (idx, (&fv, cap_ty)) in free_vars.iter().zip(&capture_tys).enumerate() {
                    let local = self.fresh_var();
                    unpack_prefix.push((
                        self.fresh_let_id(),
                        local,
                        cap_ty.clone(),
                        ClRhs::Proj { tuple: ClAtom::Var(ev), index: idx },
                    ));
                    inner_env.vars.insert(fv, VarBinding::Local(local));
                }
                (Some(ev), Some(CbvType::Tuple(capture_tys)))
            }
        };

        if let Some(sv) = self_var {
            inner_env.vars.insert(sv, VarBinding::SelfRec { func: fn_id, env_var });
        }

        let mut cl_params = Vec::with_capacity(params.len());
        for p in params {
            let pv = self.fresh_var();
            inner_env.vars.insert(p.var, VarBinding::Local(pv));
            cl_params.push(ClParam { var: pv, ty: p.ty.clone() });
        }
        let converted = self.convert_body(body, &mut inner_env);
        let full_body = Self::wrap_prefix(converted, unpack_prefix);
        self.funcs[fn_id.0 as usize] = ClFunc {
            id: fn_id,
            params: cl_params,
            ret_ty: ret_ty.clone(),
            env_var,
            env_ty,
            body: full_body,
        };
        (fn_id, free_vars, capture_cl_vars)
    }

    fn convert_body(&mut self, body: &AnfBody, env: &mut ScopeEnv) -> ClBody {
        zydeco_foundation::stack::maybe_grow(|| match body {
            | AnfBody::Let { binder, ty, rhs, tail } => {
                if let AnfRhs::Closure { params, ret_ty, body: c_body } = rhs {
                    return self
                        .convert_let_closure(*binder, None, ty, params, ret_ty, c_body, tail, env);
                }
                if let AnfRhs::RecClosure { self_var, params, ret_ty, body: c_body } = rhs {
                    return self.convert_let_closure(
                        *binder,
                        Some(*self_var),
                        ty,
                        params,
                        ret_ty,
                        c_body,
                        tail,
                        env,
                    );
                }
                let mut prefix = Vec::new();
                let cl_rhs = match rhs {
                    | AnfRhs::Atom(a) => ClRhs::Atom(self.convert_atom_value(a, env, &mut prefix)),
                    | AnfRhs::Prim { op, args } => ClRhs::Prim {
                        op: *op,
                        args: args
                            .iter()
                            .map(|a| self.convert_atom_value(a, env, &mut prefix))
                            .collect(),
                    },
                    | AnfRhs::Tuple(elems) => ClRhs::Tuple(
                        elems
                            .iter()
                            .map(|a| self.convert_atom_value(a, env, &mut prefix))
                            .collect(),
                    ),
                    | AnfRhs::Proj { tuple, index } => ClRhs::Proj {
                        tuple: self.convert_atom_value(tuple, env, &mut prefix),
                        index: *index,
                    },
                    | AnfRhs::Ctor { data, ctor_idx, payload } => ClRhs::Ctor {
                        data: *data,
                        ctor_idx: *ctor_idx,
                        payload: self.convert_atom_value(payload, env, &mut prefix),
                    },
                    | AnfRhs::Call { callee, args } => {
                        let cl_callee = self.convert_callee(callee, env, &mut prefix);
                        let cl_args = args
                            .iter()
                            .map(|a| self.convert_atom_value(a, env, &mut prefix))
                            .collect();
                        ClRhs::Call { callee: cl_callee, args: cl_args }
                    }
                    | AnfRhs::Closure { .. } | AnfRhs::RecClosure { .. } => unreachable!(),
                };
                let cl_binder = self.fresh_var();
                let id = self.fresh_let_id();
                let prev = env.vars.insert(*binder, VarBinding::Local(cl_binder));
                let cl_tail = self.convert_body(tail, env);
                restore(&mut env.vars, *binder, prev);
                Self::wrap_prefix(
                    ClBody::Let {
                        id,
                        binder: cl_binder,
                        ty: ty.clone(),
                        rhs: cl_rhs,
                        tail: Box::new(cl_tail),
                    },
                    prefix,
                )
            }
            | AnfBody::LetJoin { join, recursive, params, body: jbody, tail } => {
                let cl_join = self.fresh_join();
                let mut cl_params = Vec::with_capacity(params.len());
                let mut saved_vars = Vec::with_capacity(params.len());
                for p in params {
                    let pv = self.fresh_var();
                    saved_vars.push((p.var, env.vars.insert(p.var, VarBinding::Local(pv))));
                    cl_params.push(ClParam { var: pv, ty: p.ty.clone() });
                }
                let prev_j = if *recursive { env.joins.insert(*join, cl_join) } else { None };
                let cl_jbody = self.convert_body(jbody, env);
                for (old, prev) in saved_vars.into_iter().rev() {
                    restore(&mut env.vars, old, prev);
                }
                let prev_j = if *recursive { prev_j } else { env.joins.insert(*join, cl_join) };
                let cl_tail = self.convert_body(tail, env);
                restore(&mut env.joins, *join, prev_j);
                ClBody::LetJoin {
                    join: cl_join,
                    recursive: *recursive,
                    params: cl_params,
                    body: Box::new(cl_jbody),
                    tail: Box::new(cl_tail),
                }
            }
            | AnfBody::Jump { join, args } => {
                let mut prefix = Vec::new();
                let cl_args =
                    args.iter().map(|a| self.convert_atom_value(a, env, &mut prefix)).collect();
                let cl_join = env.joins[join];
                Self::wrap_prefix(ClBody::Jump { join: cl_join, args: cl_args }, prefix)
            }
            | AnfBody::TailCall { callee, args } => {
                let mut prefix = Vec::new();
                let cl_callee = self.convert_callee(callee, env, &mut prefix);
                let cl_args =
                    args.iter().map(|a| self.convert_atom_value(a, env, &mut prefix)).collect();
                Self::wrap_prefix(ClBody::TailCall { callee: cl_callee, args: cl_args }, prefix)
            }
            | AnfBody::Return(a) => {
                let mut prefix = Vec::new();
                let cl_a = self.convert_atom_value(a, env, &mut prefix);
                Self::wrap_prefix(ClBody::Return(cl_a), prefix)
            }
            | AnfBody::IfCmp { op, lhs, rhs, then_branch, else_branch } => {
                let mut prefix = Vec::new();
                let cl_lhs = self.convert_atom_value(lhs, env, &mut prefix);
                let cl_rhs = self.convert_atom_value(rhs, env, &mut prefix);
                let cl_then = self.convert_body(then_branch, env);
                let cl_else = self.convert_body(else_branch, env);
                Self::wrap_prefix(
                    ClBody::IfCmp {
                        op: *op,
                        lhs: cl_lhs,
                        rhs: cl_rhs,
                        then_branch: Box::new(cl_then),
                        else_branch: Box::new(cl_else),
                    },
                    prefix,
                )
            }
            | AnfBody::Switch { scrut, data, arms } => {
                let mut prefix = Vec::new();
                let cl_scrut = self.convert_atom_value(scrut, env, &mut prefix);
                let mut cl_arms = Vec::with_capacity(arms.len());
                for arm in arms {
                    let cb = self.fresh_var();
                    let prev = env.vars.insert(arm.binder, VarBinding::Local(cb));
                    let cl_body = self.convert_body(&arm.body, env);
                    restore(&mut env.vars, arm.binder, prev);
                    cl_arms.push(ClSwitchArm { ctor_idx: arm.ctor_idx, binder: cb, body: cl_body });
                }
                Self::wrap_prefix(
                    ClBody::Switch { scrut: cl_scrut, data: *data, arms: cl_arms },
                    prefix,
                )
            }
        })
    }

    #[allow(clippy::too_many_arguments)]
    fn convert_let_closure(
        &mut self, binder: AnfVarId, self_var: Option<AnfVarId>, ty: &CbvType,
        params: &[crate::anf::AnfParam], ret_ty: &CbvType, c_body: &AnfBody, tail: &AnfBody,
        env: &mut ScopeEnv,
    ) -> ClBody {
        let mut outer_prefix = Vec::new();
        let (fn_id, free_vars, captures) =
            self.convert_closure(self_var, params, ret_ty, c_body, env, &mut outer_prefix);
        let escapes = self.escaping.contains(&binder);
        if self.direct_closure_calls && !escapes {
            let (env_atom, env_let) = match captures.as_slice() {
                | [] => (ClAtom::Unit, None),
                | [single] => (ClAtom::Var(*single), None),
                | _ => {
                    let env_var = self.fresh_var();
                    let env_ty = CbvType::Tuple(
                        free_vars
                            .iter()
                            .map(|fv| self.var_tys.get(fv).cloned().unwrap_or(CbvType::Unit))
                            .collect(),
                    );
                    let id = self.fresh_let_id();
                    let elems = captures.iter().map(|&c| ClAtom::Var(c)).collect();
                    (ClAtom::Var(env_var), Some((id, env_var, env_ty, ClRhs::Tuple(elems))))
                }
            };
            let prev = env.vars.insert(
                binder,
                VarBinding::DirectClosure { func: fn_id, env: env_atom, boxed: None },
            );
            let cl_tail = self.convert_body(tail, env);
            restore(&mut env.vars, binder, prev);
            let body = if let Some((id, ev, env_ty, rhs)) = env_let {
                ClBody::Let { id, binder: ev, ty: env_ty, rhs, tail: Box::new(cl_tail) }
            } else {
                cl_tail
            };
            return Self::wrap_prefix(body, outer_prefix);
        }

        let cl_binder = self.fresh_var();
        let id = self.fresh_let_id();
        let binding = if self.direct_closure_calls && captures.len() <= 1 {
            let env_atom = captures.first().map_or(ClAtom::Unit, |&v| ClAtom::Var(v));
            VarBinding::DirectClosure { func: fn_id, env: env_atom, boxed: Some(cl_binder) }
        } else {
            VarBinding::Local(cl_binder)
        };
        let prev = env.vars.insert(binder, binding);
        let cl_tail = self.convert_body(tail, env);
        restore(&mut env.vars, binder, prev);
        Self::wrap_prefix(
            ClBody::Let {
                id,
                binder: cl_binder,
                ty: ty.clone(),
                rhs: ClRhs::MakeClosure { func: fn_id, captures },
                tail: Box::new(cl_tail),
            },
            outer_prefix,
        )
    }
}

fn restore<K: Eq + std::hash::Hash, V>(map: &mut HashMap<K, V>, key: K, prev: Option<V>) {
    match prev {
        | Some(old) => {
            map.insert(key, old);
        }
        | None => {
            map.remove(&key);
        }
    }
}

fn collect_var_types(body: &AnfBody) -> HashMap<AnfVarId, CbvType> {
    let mut tys = HashMap::new();
    collect_var_types_rec(body, &mut tys);
    tys
}

fn collect_var_types_rec(body: &AnfBody, tys: &mut HashMap<AnfVarId, CbvType>) {
    match body {
        | AnfBody::Let { binder, ty, rhs, tail } => {
            tys.insert(*binder, ty.clone());
            match rhs {
                | AnfRhs::Closure { params, body, .. } => {
                    for p in params {
                        tys.insert(p.var, p.ty.clone());
                    }
                    collect_var_types_rec(body, tys);
                }
                | AnfRhs::RecClosure { self_var, params, body, .. } => {
                    tys.insert(*self_var, ty.clone());
                    for p in params {
                        tys.insert(p.var, p.ty.clone());
                    }
                    collect_var_types_rec(body, tys);
                }
                | _ => {}
            }
            collect_var_types_rec(tail, tys);
        }
        | AnfBody::LetJoin { params, body, tail, .. } => {
            for p in params {
                tys.insert(p.var, p.ty.clone());
            }
            collect_var_types_rec(body, tys);
            collect_var_types_rec(tail, tys);
        }
        | AnfBody::IfCmp { then_branch, else_branch, .. } => {
            collect_var_types_rec(then_branch, tys);
            collect_var_types_rec(else_branch, tys);
        }
        | AnfBody::Switch { arms, .. } => {
            for arm in arms {
                collect_var_types_rec(&arm.body, tys);
            }
        }
        | AnfBody::Jump { .. } | AnfBody::TailCall { .. } | AnfBody::Return(_) => {}
    }
}

fn collect_escaping_vars(body: &AnfBody) -> HashSet<AnfVarId> {
    let mut escaping = HashSet::new();
    collect_escaping_rec(body, &mut escaping);
    escaping
}

fn mark_atom_escaping(atom: &AnfAtom, escaping: &mut HashSet<AnfVarId>) {
    if let AnfAtom::Var(v) = atom {
        escaping.insert(*v);
    }
}

fn collect_escaping_rec(body: &AnfBody, escaping: &mut HashSet<AnfVarId>) {
    match body {
        | AnfBody::Let { rhs, tail, .. } => {
            match rhs {
                | AnfRhs::Atom(a)
                | AnfRhs::Proj { tuple: a, .. }
                | AnfRhs::Ctor { payload: a, .. } => {
                    mark_atom_escaping(a, escaping);
                }
                | AnfRhs::Prim { args, .. } | AnfRhs::Tuple(args) => {
                    for a in args {
                        mark_atom_escaping(a, escaping);
                    }
                }
                | AnfRhs::Call { args, .. } => {
                    for a in args {
                        mark_atom_escaping(a, escaping);
                    }
                }
                | AnfRhs::Closure { params, body, .. } => {
                    let bound: HashSet<AnfVarId> = params.iter().map(|p| p.var).collect();
                    let mut free = BTreeSet::new();
                    collect_free_vars(body, &bound, &mut free);
                    escaping.extend(free);
                    collect_escaping_rec(body, escaping);
                }
                | AnfRhs::RecClosure { self_var, params, body, .. } => {
                    let mut bound: HashSet<AnfVarId> = params.iter().map(|p| p.var).collect();
                    bound.insert(*self_var);
                    let mut free = BTreeSet::new();
                    collect_free_vars(body, &bound, &mut free);
                    escaping.extend(free);
                    collect_escaping_rec(body, escaping);
                }
            }
            collect_escaping_rec(tail, escaping);
        }
        | AnfBody::LetJoin { body, tail, .. } => {
            collect_escaping_rec(body, escaping);
            collect_escaping_rec(tail, escaping);
        }
        | AnfBody::Jump { args, .. } => {
            for a in args {
                mark_atom_escaping(a, escaping);
            }
        }
        | AnfBody::TailCall { args, .. } => {
            for a in args {
                mark_atom_escaping(a, escaping);
            }
        }
        | AnfBody::Return(a) => mark_atom_escaping(a, escaping),
        | AnfBody::IfCmp { lhs, rhs, then_branch, else_branch, .. } => {
            mark_atom_escaping(lhs, escaping);
            mark_atom_escaping(rhs, escaping);
            collect_escaping_rec(then_branch, escaping);
            collect_escaping_rec(else_branch, escaping);
        }
        | AnfBody::Switch { scrut, arms, .. } => {
            mark_atom_escaping(scrut, escaping);
            for arm in arms {
                collect_escaping_rec(&arm.body, escaping);
            }
        }
    }
}

fn free_atom(atom: &AnfAtom, bound: &HashSet<AnfVarId>, out: &mut BTreeSet<AnfVarId>) {
    if let AnfAtom::Var(v) = atom
        && !bound.contains(v)
    {
        out.insert(*v);
    }
}

fn collect_free_vars(body: &AnfBody, bound: &HashSet<AnfVarId>, out: &mut BTreeSet<AnfVarId>) {
    match body {
        | AnfBody::Let { binder, rhs, tail, .. } => {
            match rhs {
                | AnfRhs::Atom(a)
                | AnfRhs::Proj { tuple: a, .. }
                | AnfRhs::Ctor { payload: a, .. } => {
                    free_atom(a, bound, out);
                }
                | AnfRhs::Prim { args, .. } | AnfRhs::Tuple(args) => {
                    for a in args {
                        free_atom(a, bound, out);
                    }
                }
                | AnfRhs::Call { callee, args } => {
                    free_atom(callee, bound, out);
                    for a in args {
                        free_atom(a, bound, out);
                    }
                }
                | AnfRhs::Closure { params, body, .. } => {
                    let mut inner = bound.clone();
                    for p in params {
                        inner.insert(p.var);
                    }
                    collect_free_vars(body, &inner, out);
                }
                | AnfRhs::RecClosure { self_var, params, body, .. } => {
                    let mut inner = bound.clone();
                    inner.insert(*self_var);
                    for p in params {
                        inner.insert(p.var);
                    }
                    collect_free_vars(body, &inner, out);
                }
            }
            let mut tail_bound = bound.clone();
            tail_bound.insert(*binder);
            collect_free_vars(tail, &tail_bound, out);
        }
        | AnfBody::LetJoin { params, body, tail, .. } => {
            let mut body_bound = bound.clone();
            for p in params {
                body_bound.insert(p.var);
            }
            collect_free_vars(body, &body_bound, out);
            collect_free_vars(tail, bound, out);
        }
        | AnfBody::Jump { args, .. } => {
            for a in args {
                free_atom(a, bound, out);
            }
        }
        | AnfBody::TailCall { callee, args } => {
            free_atom(callee, bound, out);
            for a in args {
                free_atom(a, bound, out);
            }
        }
        | AnfBody::Return(a) => free_atom(a, bound, out),
        | AnfBody::IfCmp { lhs, rhs, then_branch, else_branch, .. } => {
            free_atom(lhs, bound, out);
            free_atom(rhs, bound, out);
            collect_free_vars(then_branch, bound, out);
            collect_free_vars(else_branch, bound, out);
        }
        | AnfBody::Switch { scrut, arms, .. } => {
            free_atom(scrut, bound, out);
            for arm in arms {
                let mut inner = bound.clone();
                inner.insert(arm.binder);
                collect_free_vars(&arm.body, &inner, out);
            }
        }
    }
}
