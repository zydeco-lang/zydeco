//! A-Normal Form (ANF) with multi-argument local join points, CBV lowering, and validator.

use crate::syntax::{
    CbvCmpOp, CbvDataDecl, CbvDataId, CbvExpr, CbvMatchArm, CbvPrimOp, CbvType, CbvVarId,
    TypedCbvProgram,
};
use std::collections::{HashMap, HashSet, VecDeque};
use thiserror::Error;

/// Globally unique variable identifier in ANF.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct AnfVarId(pub u32);

/// Globally unique local join-point identifier in ANF.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct AnfJoinId(pub u32);

/// Typed parameter shared by closures and join points.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AnfParam {
    pub var: AnfVarId,
    pub ty: CbvType,
}

/// Atomic operands that require no evaluation.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum AnfAtom {
    Var(AnfVarId),
    Unit,
    Int(i64),
    String(String),
}

/// Right-hand sides bound by `AnfBody::Let`.
///
/// Stratifying `AnfRhs` separately from [`AnfBody`] makes non-tail `Jump` expressions
/// structurally unrepresentable (Maurer et al., PLDI 2017).
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum AnfRhs {
    Atom(AnfAtom),
    Prim { op: CbvPrimOp, args: Vec<AnfAtom> },
    Tuple(Vec<AnfAtom>),
    Proj { tuple: AnfAtom, index: usize },
    Ctor { data: CbvDataId, ctor_idx: usize, payload: AnfAtom },
    Closure { params: Vec<AnfParam>, ret_ty: CbvType, body: Box<AnfBody> },
    RecClosure { self_var: AnfVarId, params: Vec<AnfParam>, ret_ty: CbvType, body: Box<AnfBody> },
    Call { callee: AnfAtom, args: Vec<AnfAtom> },
}

/// One constructor arm in [`AnfBody::Switch`].
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AnfSwitchArm {
    pub ctor_idx: usize,
    pub binder: AnfVarId,
    pub body: AnfBody,
}

/// Tail-position ANF computation bodies.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum AnfBody {
    Let {
        binder: AnfVarId,
        ty: CbvType,
        rhs: AnfRhs,
        tail: Box<AnfBody>,
    },
    LetJoin {
        join: AnfJoinId,
        recursive: bool,
        params: Vec<AnfParam>,
        body: Box<AnfBody>,
        tail: Box<AnfBody>,
    },
    Jump {
        join: AnfJoinId,
        args: Vec<AnfAtom>,
    },
    TailCall {
        callee: AnfAtom,
        args: Vec<AnfAtom>,
    },
    Return(AnfAtom),
    IfCmp {
        op: CbvCmpOp,
        lhs: AnfAtom,
        rhs: AnfAtom,
        then_branch: Box<AnfBody>,
        else_branch: Box<AnfBody>,
    },
    Switch {
        scrut: AnfAtom,
        data: CbvDataId,
        arms: Vec<AnfSwitchArm>,
    },
}

/// Validatable ANF program with resolved data declarations and fresh ID counters.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AnfProgram {
    pub datas: Vec<CbvDataDecl>,
    pub body: AnfBody,
    pub result_ty: CbvType,
    pub next_var: u32,
    pub next_join: u32,
}

/// Validation failures for lexical variable scope and Maurer et al. (PLDI 2017) join-point rules.
#[derive(Clone, Debug, PartialEq, Eq, Error)]
pub enum AnfValidationError {
    #[error("unbound variable {0:?}")]
    UnboundVariable(AnfVarId),
    #[error("duplicate variable binding {0:?}")]
    DuplicateVariable(AnfVarId),
    #[error("duplicate join binding {0:?}")]
    DuplicateJoin(AnfJoinId),
    #[error("unbound join point {0:?}")]
    UnboundJoin(AnfJoinId),
    #[error("join point {0:?} jumped to across a closure boundary")]
    CrossClosureJoinJump(AnfJoinId),
    #[error("non-recursive join point {0:?} jumped to inside its own definition")]
    NonRecursiveJoinSelfJump(AnfJoinId),
    #[error("join point {join:?} expected {expected} arguments, found {found}")]
    JoinArityMismatch { join: AnfJoinId, expected: usize, found: usize },
    #[error("primitive `{op:?}` expected {expected} arguments, found {found}")]
    PrimArityMismatch { op: CbvPrimOp, expected: usize, found: usize },
    #[error("unknown data type {0:?}")]
    UnknownData(CbvDataId),
    #[error("unknown constructor index {ctor_idx} on data type {data:?}")]
    UnknownCtor { data: CbvDataId, ctor_idx: usize },
    #[error("lowering error: {0}")]
    Lowering(String),
}

impl AnfProgram {
    /// Allocate a globally fresh variable ID.
    pub fn fresh_var(&mut self) -> AnfVarId {
        let id = AnfVarId(self.next_var);
        self.next_var += 1;
        id
    }

    /// Allocate a globally fresh join ID.
    pub fn fresh_join(&mut self) -> AnfJoinId {
        let id = AnfJoinId(self.next_join);
        self.next_join += 1;
        id
    }

    /// Lower a [`TypedCbvProgram`] into ANF, preserving CBV evaluation order and introducing
    /// local join points for non-tail `Match` and `IfCmp` expressions so continuations are never
    /// duplicated.
    pub fn from_cbv(program: &TypedCbvProgram) -> Result<Self, AnfValidationError> {
        let mut lowerer = AnfLowerer {
            datas: &program.datas,
            next_var: 0,
            next_join: 0,
            var_map: HashMap::new(),
            cbv_tys: HashMap::new(),
        };
        let body = lowerer.lower_expr(&program.body, Cont::Return)?;
        let anf = Self {
            datas: program.datas.clone(),
            body,
            result_ty: program.result_ty.clone(),
            next_var: lowerer.next_var,
            next_join: lowerer.next_join,
        };
        anf.validate()?;
        Ok(anf)
    }

    /// Enforce lexical variable scope and Maurer et al. (PLDI 2017) join-point rules.
    pub fn validate(&self) -> Result<(), AnfValidationError> {
        let mut validator =
            Validator { datas: &self.datas, seen_vars: HashSet::new(), seen_joins: HashSet::new() };
        let vars = HashSet::new();
        let joins = HashMap::new();
        let outer_joins = HashSet::new();
        let nonrec_self = HashSet::new();
        validator.check_body(&self.body, &vars, &joins, &outer_joins, &nonrec_self)
    }
}

struct Validator<'a> {
    datas: &'a [CbvDataDecl],
    seen_vars: HashSet<AnfVarId>,
    seen_joins: HashSet<AnfJoinId>,
}

impl Validator<'_> {
    fn define_var(
        &mut self, var: AnfVarId, vars: &mut HashSet<AnfVarId>,
    ) -> Result<(), AnfValidationError> {
        if !self.seen_vars.insert(var) {
            return Err(AnfValidationError::DuplicateVariable(var));
        }
        vars.insert(var);
        Ok(())
    }

    fn define_join(
        &mut self, join: AnfJoinId, arity: usize, joins: &mut HashMap<AnfJoinId, usize>,
    ) -> Result<(), AnfValidationError> {
        if !self.seen_joins.insert(join) {
            return Err(AnfValidationError::DuplicateJoin(join));
        }
        joins.insert(join, arity);
        Ok(())
    }

    fn check_atom(
        &self, atom: &AnfAtom, vars: &HashSet<AnfVarId>,
    ) -> Result<(), AnfValidationError> {
        if let AnfAtom::Var(v) = atom
            && !vars.contains(v)
        {
            return Err(AnfValidationError::UnboundVariable(*v));
        }
        Ok(())
    }

    fn check_data_ctor(&self, data: CbvDataId, ctor_idx: usize) -> Result<(), AnfValidationError> {
        let decl = self.datas.get(data.0 as usize).ok_or(AnfValidationError::UnknownData(data))?;
        if ctor_idx >= decl.ctors.len() {
            return Err(AnfValidationError::UnknownCtor { data, ctor_idx });
        }
        Ok(())
    }

    fn check_body(
        &mut self, body: &AnfBody, vars: &HashSet<AnfVarId>, joins: &HashMap<AnfJoinId, usize>,
        outer_joins: &HashSet<AnfJoinId>, nonrec_self: &HashSet<AnfJoinId>,
    ) -> Result<(), AnfValidationError> {
        zydeco_foundation::stack::maybe_grow(|| match body {
            | AnfBody::Let { binder, rhs, tail, .. } => {
                self.check_rhs(rhs, vars, joins, outer_joins, nonrec_self)?;
                let mut inner_vars = vars.clone();
                self.define_var(*binder, &mut inner_vars)?;
                self.check_body(tail, &inner_vars, joins, outer_joins, nonrec_self)
            }
            | AnfBody::LetJoin { join, recursive, params, body, tail } => {
                let mut tail_joins = joins.clone();
                self.define_join(*join, params.len(), &mut tail_joins)?;
                let mut body_vars = vars.clone();
                for p in params {
                    self.define_var(p.var, &mut body_vars)?;
                }
                let mut body_joins = joins.clone();
                let mut body_nonrec = nonrec_self.clone();
                if *recursive {
                    body_joins.insert(*join, params.len());
                } else {
                    body_nonrec.insert(*join);
                }
                self.check_body(body, &body_vars, &body_joins, outer_joins, &body_nonrec)?;
                self.check_body(tail, vars, &tail_joins, outer_joins, nonrec_self)
            }
            | AnfBody::Jump { join, args } => {
                if let Some(&expected) = joins.get(join) {
                    if args.len() != expected {
                        return Err(AnfValidationError::JoinArityMismatch {
                            join: *join,
                            expected,
                            found: args.len(),
                        });
                    }
                    for arg in args {
                        self.check_atom(arg, vars)?;
                    }
                    Ok(())
                } else if outer_joins.contains(join) {
                    Err(AnfValidationError::CrossClosureJoinJump(*join))
                } else if nonrec_self.contains(join) {
                    Err(AnfValidationError::NonRecursiveJoinSelfJump(*join))
                } else {
                    Err(AnfValidationError::UnboundJoin(*join))
                }
            }
            | AnfBody::TailCall { callee, args } => {
                self.check_atom(callee, vars)?;
                for arg in args {
                    self.check_atom(arg, vars)?;
                }
                Ok(())
            }
            | AnfBody::Return(atom) => self.check_atom(atom, vars),
            | AnfBody::IfCmp { lhs, rhs, then_branch, else_branch, .. } => {
                self.check_atom(lhs, vars)?;
                self.check_atom(rhs, vars)?;
                self.check_body(then_branch, vars, joins, outer_joins, nonrec_self)?;
                self.check_body(else_branch, vars, joins, outer_joins, nonrec_self)
            }
            | AnfBody::Switch { scrut, data, arms } => {
                self.check_atom(scrut, vars)?;
                let decl = self
                    .datas
                    .get(data.0 as usize)
                    .ok_or(AnfValidationError::UnknownData(*data))?;
                for arm in arms {
                    if arm.ctor_idx >= decl.ctors.len() {
                        return Err(AnfValidationError::UnknownCtor {
                            data: *data,
                            ctor_idx: arm.ctor_idx,
                        });
                    }
                    let mut arm_vars = vars.clone();
                    self.define_var(arm.binder, &mut arm_vars)?;
                    self.check_body(&arm.body, &arm_vars, joins, outer_joins, nonrec_self)?;
                }
                Ok(())
            }
        })
    }

    fn check_rhs(
        &mut self, rhs: &AnfRhs, vars: &HashSet<AnfVarId>, joins: &HashMap<AnfJoinId, usize>,
        outer_joins: &HashSet<AnfJoinId>, nonrec_self: &HashSet<AnfJoinId>,
    ) -> Result<(), AnfValidationError> {
        match rhs {
            | AnfRhs::Atom(atom) => self.check_atom(atom, vars),
            | AnfRhs::Prim { op, args } => {
                if args.len() != op.arity() {
                    return Err(AnfValidationError::PrimArityMismatch {
                        op: *op,
                        expected: op.arity(),
                        found: args.len(),
                    });
                }
                for arg in args {
                    self.check_atom(arg, vars)?;
                }
                Ok(())
            }
            | AnfRhs::Tuple(elems) => {
                for elem in elems {
                    self.check_atom(elem, vars)?;
                }
                Ok(())
            }
            | AnfRhs::Proj { tuple, .. } => self.check_atom(tuple, vars),
            | AnfRhs::Ctor { data, ctor_idx, payload } => {
                self.check_data_ctor(*data, *ctor_idx)?;
                self.check_atom(payload, vars)
            }
            | AnfRhs::Closure { params, body, .. } => {
                let mut closure_vars = vars.clone();
                for p in params {
                    self.define_var(p.var, &mut closure_vars)?;
                }
                let mut crossed = outer_joins.clone();
                crossed.extend(joins.keys().copied());
                crossed.extend(nonrec_self.iter().copied());
                let empty_joins = HashMap::new();
                let empty_nonrec = HashSet::new();
                self.check_body(body, &closure_vars, &empty_joins, &crossed, &empty_nonrec)
            }
            | AnfRhs::RecClosure { self_var, params, body, .. } => {
                let mut closure_vars = vars.clone();
                self.define_var(*self_var, &mut closure_vars)?;
                for p in params {
                    self.define_var(p.var, &mut closure_vars)?;
                }
                let mut crossed = outer_joins.clone();
                crossed.extend(joins.keys().copied());
                crossed.extend(nonrec_self.iter().copied());
                let empty_joins = HashMap::new();
                let empty_nonrec = HashSet::new();
                self.check_body(body, &closure_vars, &empty_joins, &crossed, &empty_nonrec)
            }
            | AnfRhs::Call { callee, args } => {
                self.check_atom(callee, vars)?;
                for arg in args {
                    self.check_atom(arg, vars)?;
                }
                Ok(())
            }
        }
    }
}

/* ------------------------------ CBV Lowering ------------------------------ */

enum ArgsKind {
    Prim(CbvPrimOp),
    Tuple,
    Proj(usize),
    Ctor(CbvDataId, usize),
    CallCallee { args: Vec<CbvExpr> },
    CallArgs { callee: AnfAtom },
    IfCmpLhs { op: CbvCmpOp, rhs: CbvExpr, then_b: CbvExpr, else_b: CbvExpr },
    IfCmpRhs { op: CbvCmpOp, lhs: AnfAtom, then_b: CbvExpr, else_b: CbvExpr },
    MatchScrut { data: CbvDataId, arms: Vec<CbvMatchArm> },
}

enum Cont {
    Return,
    Jump(AnfJoinId),
    LetTail {
        binder: CbvVarId,
        ty: CbvType,
        tail: CbvExpr,
        next: Box<Cont>,
    },
    EvalArgs {
        kind: Box<ArgsKind>,
        done: Vec<AnfAtom>,
        remaining: VecDeque<CbvExpr>,
        result_ty: CbvType,
        next: Box<Cont>,
    },
}

struct AnfLowerer<'a> {
    datas: &'a [CbvDataDecl],
    next_var: u32,
    next_join: u32,
    var_map: HashMap<CbvVarId, AnfVarId>,
    cbv_tys: HashMap<CbvVarId, CbvType>,
}

impl<'a> AnfLowerer<'a> {
    fn fresh_var(&mut self) -> AnfVarId {
        let id = AnfVarId(self.next_var);
        self.next_var += 1;
        id
    }

    fn fresh_join(&mut self) -> AnfJoinId {
        let id = AnfJoinId(self.next_join);
        self.next_join += 1;
        id
    }

    fn infer_ty(&self, expr: &CbvExpr) -> Result<CbvType, AnfValidationError> {
        match expr {
            | CbvExpr::Var(v) => self
                .cbv_tys
                .get(v)
                .cloned()
                .ok_or_else(|| AnfValidationError::Lowering(format!("unbound CBV var {v:?}"))),
            | CbvExpr::Unit => Ok(CbvType::Unit),
            | CbvExpr::IntLit(_) => Ok(CbvType::Int),
            | CbvExpr::StringLit(_) => Ok(CbvType::String),
            | CbvExpr::PrimOp { op, .. } => Ok(op.result_ty()),
            | CbvExpr::Tuple(elems) => {
                if elems.is_empty() {
                    Ok(CbvType::Unit)
                } else {
                    Ok(CbvType::Tuple(
                        elems.iter().map(|e| self.infer_ty(e)).collect::<Result<Vec<_>, _>>()?,
                    ))
                }
            }
            | CbvExpr::Proj { tuple, index } => match self.infer_ty(tuple)? {
                | CbvType::Tuple(elems) => elems.get(*index).cloned().ok_or_else(|| {
                    AnfValidationError::Lowering(format!("proj index {index} out of bounds"))
                }),
                | other => {
                    Err(AnfValidationError::Lowering(format!("proj on non-tuple {other:?}")))
                }
            },
            | CbvExpr::Ctor { data, .. } => Ok(CbvType::Data(*data)),
            | CbvExpr::Lambda { params, ret_ty, .. } => {
                Ok(CbvType::func(params.iter().map(|p| p.ty.clone()).collect(), ret_ty.clone()))
            }
            | CbvExpr::LetRec { name, params, ret_ty, tail, .. } => {
                let mut sub = AnfLowerer {
                    datas: self.datas,
                    next_var: self.next_var,
                    next_join: self.next_join,
                    var_map: HashMap::new(),
                    cbv_tys: self.cbv_tys.clone(),
                };
                sub.cbv_tys.insert(
                    *name,
                    CbvType::func(params.iter().map(|p| p.ty.clone()).collect(), ret_ty.clone()),
                );
                sub.infer_ty(tail)
            }
            | CbvExpr::Call { callee, .. } => match self.infer_ty(callee)? {
                | CbvType::Func { ret, .. } => Ok(*ret),
                | other => Err(AnfValidationError::Lowering(format!("call on non-func {other:?}"))),
            },
            | CbvExpr::Let { binder, ty, tail, .. } => {
                let mut sub = AnfLowerer {
                    datas: self.datas,
                    next_var: self.next_var,
                    next_join: self.next_join,
                    var_map: HashMap::new(),
                    cbv_tys: self.cbv_tys.clone(),
                };
                sub.cbv_tys.insert(*binder, ty.clone());
                sub.infer_ty(tail)
            }
            | CbvExpr::Match { data, arms, .. } => {
                let decl = self
                    .datas
                    .get(data.0 as usize)
                    .ok_or(AnfValidationError::UnknownData(*data))?;
                let first = arms.first().ok_or_else(|| {
                    AnfValidationError::Lowering("empty match expression".to_owned())
                })?;
                let ctor =
                    decl.ctors.get(first.ctor_idx).ok_or(AnfValidationError::UnknownCtor {
                        data: *data,
                        ctor_idx: first.ctor_idx,
                    })?;
                let mut sub = AnfLowerer {
                    datas: self.datas,
                    next_var: self.next_var,
                    next_join: self.next_join,
                    var_map: HashMap::new(),
                    cbv_tys: self.cbv_tys.clone(),
                };
                sub.cbv_tys.insert(first.binder, ctor.payload.clone());
                sub.infer_ty(&first.body)
            }
            | CbvExpr::IfCmp { then_branch, .. } => self.infer_ty(then_branch),
        }
    }

    fn bind_cbv(
        &mut self, var: CbvVarId, ty: CbvType,
    ) -> (AnfVarId, Option<AnfVarId>, Option<CbvType>) {
        let anf_var = self.fresh_var();
        let prev_map = self.var_map.insert(var, anf_var);
        let prev_ty = self.cbv_tys.insert(var, ty);
        (anf_var, prev_map, prev_ty)
    }

    fn restore_cbv(&mut self, var: CbvVarId, prev_map: Option<AnfVarId>, prev_ty: Option<CbvType>) {
        match prev_map {
            | Some(old) => {
                self.var_map.insert(var, old);
            }
            | None => {
                self.var_map.remove(&var);
            }
        }
        match prev_ty {
            | Some(old) => {
                self.cbv_tys.insert(var, old);
            }
            | None => {
                self.cbv_tys.remove(&var);
            }
        }
    }

    fn lower_branch_with_join(
        &mut self, branch_ty: CbvType, cont: Cont,
        build_branch: impl FnOnce(&mut Self, Cont) -> Result<AnfBody, AnfValidationError>,
    ) -> Result<AnfBody, AnfValidationError> {
        match cont {
            | Cont::Return | Cont::Jump(_) => build_branch(self, cont),
            | non_tail => {
                let join = self.fresh_join();
                let param = self.fresh_var();
                let join_body = self.apply_atom(AnfAtom::Var(param), non_tail)?;
                let branch = build_branch(self, Cont::Jump(join))?;
                Ok(AnfBody::LetJoin {
                    join,
                    recursive: false,
                    params: vec![AnfParam { var: param, ty: branch_ty }],
                    body: Box::new(join_body),
                    tail: Box::new(branch),
                })
            }
        }
    }

    fn lower_lambda_rhs(
        &mut self, params: &[crate::syntax::CbvParam], ret_ty: &CbvType, body: &CbvExpr,
    ) -> Result<AnfRhs, AnfValidationError> {
        let mut anf_params = Vec::with_capacity(params.len());
        let mut saved = Vec::with_capacity(params.len());
        for p in params {
            let (var, pm, pt) = self.bind_cbv(p.var, p.ty.clone());
            anf_params.push(AnfParam { var, ty: p.ty.clone() });
            saved.push((p.var, pm, pt));
        }
        let body_anf = self.lower_expr(body, Cont::Return)?;
        for (cv, pm, pt) in saved.into_iter().rev() {
            self.restore_cbv(cv, pm, pt);
        }
        Ok(AnfRhs::Closure { params: anf_params, ret_ty: ret_ty.clone(), body: Box::new(body_anf) })
    }

    fn lower_let_rec(
        &mut self, name: CbvVarId, params: &[crate::syntax::CbvParam], ret_ty: &CbvType,
        body: &CbvExpr, tail: &CbvExpr, cont: Cont,
    ) -> Result<AnfBody, AnfValidationError> {
        let fn_ty = CbvType::func(params.iter().map(|p| p.ty.clone()).collect(), ret_ty.clone());
        let (self_var, pm, pt) = self.bind_cbv(name, fn_ty.clone());
        let mut anf_params = Vec::with_capacity(params.len());
        let mut saved = Vec::with_capacity(params.len());
        for p in params {
            let (v, p_pm, p_pt) = self.bind_cbv(p.var, p.ty.clone());
            anf_params.push(AnfParam { var: v, ty: p.ty.clone() });
            saved.push((p.var, p_pm, p_pt));
        }
        let rec_body = self.lower_expr(body, Cont::Return)?;
        for (cv, p_pm, p_pt) in saved.into_iter().rev() {
            self.restore_cbv(cv, p_pm, p_pt);
        }
        // Keep `Let.binder` distinct from `RecClosure.self_var` so every ANF var ID is unique.
        let outer_var = self.fresh_var();
        self.var_map.insert(name, outer_var);
        let tail_anf = self.lower_expr(tail, cont)?;
        self.restore_cbv(name, pm, pt);
        Ok(AnfBody::Let {
            binder: outer_var,
            ty: fn_ty,
            rhs: AnfRhs::RecClosure {
                self_var,
                params: anf_params,
                ret_ty: ret_ty.clone(),
                body: Box::new(rec_body),
            },
            tail: Box::new(tail_anf),
        })
    }

    fn lower_eval_args(
        &mut self, first: &CbvExpr, kind: ArgsKind, remaining: VecDeque<CbvExpr>,
        result_ty: CbvType, cont: Cont,
    ) -> Result<AnfBody, AnfValidationError> {
        self.lower_expr(
            first,
            Cont::EvalArgs {
                kind: Box::new(kind),
                done: Vec::new(),
                remaining,
                result_ty,
                next: Box::new(cont),
            },
        )
    }

    fn lower_expr(&mut self, expr: &CbvExpr, cont: Cont) -> Result<AnfBody, AnfValidationError> {
        zydeco_foundation::stack::maybe_grow(|| match expr {
            | CbvExpr::Var(v) => {
                let &anf = self
                    .var_map
                    .get(v)
                    .ok_or_else(|| AnfValidationError::Lowering(format!("unbound var {v:?}")))?;
                self.apply_atom(AnfAtom::Var(anf), cont)
            }
            | CbvExpr::Unit => self.apply_atom(AnfAtom::Unit, cont),
            | CbvExpr::IntLit(n) => self.apply_atom(AnfAtom::Int(*n), cont),
            | CbvExpr::StringLit(s) => self.apply_atom(AnfAtom::String(s.clone()), cont),
            | CbvExpr::PrimOp { op, args } => {
                if args.len() != op.arity() {
                    return Err(AnfValidationError::PrimArityMismatch {
                        op: *op,
                        expected: op.arity(),
                        found: args.len(),
                    });
                }
                let mut remaining = VecDeque::from(args.clone());
                let first = remaining.pop_front().expect("all prim ops take >= 1 arg");
                self.lower_eval_args(&first, ArgsKind::Prim(*op), remaining, op.result_ty(), cont)
            }
            | CbvExpr::Tuple(elems) => {
                if elems.is_empty() {
                    return self.apply_atom(AnfAtom::Unit, cont);
                }
                let result_ty = self.infer_ty(expr)?;
                let mut remaining = VecDeque::from(elems.clone());
                let first = remaining.pop_front().expect("checked non-empty");
                self.lower_eval_args(&first, ArgsKind::Tuple, remaining, result_ty, cont)
            }
            | CbvExpr::Proj { tuple, index } => {
                let result_ty = self.infer_ty(expr)?;
                self.lower_eval_args(
                    tuple,
                    ArgsKind::Proj(*index),
                    VecDeque::new(),
                    result_ty,
                    cont,
                )
            }
            | CbvExpr::Ctor { data, ctor_idx, payload } => self.lower_eval_args(
                payload,
                ArgsKind::Ctor(*data, *ctor_idx),
                VecDeque::new(),
                CbvType::Data(*data),
                cont,
            ),
            | CbvExpr::Lambda { params, ret_ty, body } => {
                let fn_ty =
                    CbvType::func(params.iter().map(|p| p.ty.clone()).collect(), ret_ty.clone());
                let rhs = self.lower_lambda_rhs(params, ret_ty, body)?;
                self.apply_rhs(rhs, fn_ty, cont)
            }
            | CbvExpr::LetRec { name, params, ret_ty, body, tail } => {
                self.lower_let_rec(*name, params, ret_ty, body, tail, cont)
            }
            | CbvExpr::Call { callee, args } => {
                let result_ty = self.infer_ty(expr)?;
                self.lower_eval_args(
                    callee,
                    ArgsKind::CallCallee { args: args.clone() },
                    VecDeque::new(),
                    result_ty,
                    cont,
                )
            }
            | CbvExpr::Let { binder, ty, bindee, tail } => {
                if let CbvExpr::Lambda { params, ret_ty, body } = bindee.as_ref() {
                    let rhs = self.lower_lambda_rhs(params, ret_ty, body)?;
                    let (anf_binder, pm, pt) = self.bind_cbv(*binder, ty.clone());
                    let tail_anf = self.lower_expr(tail, cont)?;
                    self.restore_cbv(*binder, pm, pt);
                    return Ok(AnfBody::Let {
                        binder: anf_binder,
                        ty: ty.clone(),
                        rhs,
                        tail: Box::new(tail_anf),
                    });
                }
                self.lower_expr(
                    bindee,
                    Cont::LetTail {
                        binder: *binder,
                        ty: ty.clone(),
                        tail: (**tail).clone(),
                        next: Box::new(cont),
                    },
                )
            }
            | CbvExpr::IfCmp { op, lhs, rhs, then_branch, else_branch } => {
                let result_ty = self.infer_ty(expr)?;
                self.lower_eval_args(
                    lhs,
                    ArgsKind::IfCmpLhs {
                        op: *op,
                        rhs: (**rhs).clone(),
                        then_b: (**then_branch).clone(),
                        else_b: (**else_branch).clone(),
                    },
                    VecDeque::new(),
                    result_ty,
                    cont,
                )
            }
            | CbvExpr::Match { scrut, data, arms } => {
                let result_ty = self.infer_ty(expr)?;
                self.lower_eval_args(
                    scrut,
                    ArgsKind::MatchScrut { data: *data, arms: arms.clone() },
                    VecDeque::new(),
                    result_ty,
                    cont,
                )
            }
        })
    }

    fn apply_rhs(
        &mut self, rhs: AnfRhs, ty: CbvType, cont: Cont,
    ) -> Result<AnfBody, AnfValidationError> {
        match cont {
            | Cont::LetTail { binder, ty: let_ty, tail, next } => {
                let (anf_binder, pm, pt) = self.bind_cbv(binder, let_ty.clone());
                let tail_anf = self.lower_expr(&tail, *next)?;
                self.restore_cbv(binder, pm, pt);
                Ok(AnfBody::Let { binder: anf_binder, ty: let_ty, rhs, tail: Box::new(tail_anf) })
            }
            | other => {
                if let AnfRhs::Call { callee, args } = &rhs
                    && matches!(other, Cont::Return)
                {
                    return Ok(AnfBody::TailCall { callee: callee.clone(), args: args.clone() });
                }
                let tmp = self.fresh_var();
                let tail = self.apply_atom(AnfAtom::Var(tmp), other)?;
                Ok(AnfBody::Let { binder: tmp, ty, rhs, tail: Box::new(tail) })
            }
        }
    }

    fn apply_atom(&mut self, atom: AnfAtom, cont: Cont) -> Result<AnfBody, AnfValidationError> {
        match cont {
            | Cont::Return => Ok(AnfBody::Return(atom)),
            | Cont::Jump(join) => Ok(AnfBody::Jump { join, args: vec![atom] }),
            | Cont::LetTail { binder, ty, tail, next } => {
                let (anf_binder, pm, pt) = self.bind_cbv(binder, ty.clone());
                let tail_anf = self.lower_expr(&tail, *next)?;
                self.restore_cbv(binder, pm, pt);
                Ok(AnfBody::Let {
                    binder: anf_binder,
                    ty,
                    rhs: AnfRhs::Atom(atom),
                    tail: Box::new(tail_anf),
                })
            }
            | Cont::EvalArgs { kind, mut done, mut remaining, result_ty, next } => {
                done.push(atom);
                if let Some(expr) = remaining.pop_front() {
                    return self.lower_expr(
                        &expr,
                        Cont::EvalArgs { kind, done, remaining, result_ty, next },
                    );
                }
                match *kind {
                    | ArgsKind::Prim(op) => {
                        self.apply_rhs(AnfRhs::Prim { op, args: done }, result_ty, *next)
                    }
                    | ArgsKind::Tuple => self.apply_rhs(AnfRhs::Tuple(done), result_ty, *next),
                    | ArgsKind::Proj(index) => {
                        let tuple = done.pop().expect("proj has 1 operand");
                        self.apply_rhs(AnfRhs::Proj { tuple, index }, result_ty, *next)
                    }
                    | ArgsKind::Ctor(data, ctor_idx) => {
                        let payload = done.pop().expect("ctor has 1 operand");
                        self.apply_rhs(AnfRhs::Ctor { data, ctor_idx, payload }, result_ty, *next)
                    }
                    | ArgsKind::CallCallee { args } => {
                        let callee = done.pop().expect("callee evaluated");
                        if args.is_empty() {
                            return self.apply_rhs(
                                AnfRhs::Call { callee, args: Vec::new() },
                                result_ty,
                                *next,
                            );
                        }
                        let mut rem = VecDeque::from(args);
                        let first = rem.pop_front().expect("checked non-empty");
                        self.lower_eval_args(
                            &first,
                            ArgsKind::CallArgs { callee },
                            rem,
                            result_ty,
                            *next,
                        )
                    }
                    | ArgsKind::CallArgs { callee } => {
                        self.apply_rhs(AnfRhs::Call { callee, args: done }, result_ty, *next)
                    }
                    | ArgsKind::IfCmpLhs { op, rhs, then_b, else_b } => {
                        let lhs = done.pop().expect("lhs evaluated");
                        self.lower_eval_args(
                            &rhs,
                            ArgsKind::IfCmpRhs { op, lhs, then_b, else_b },
                            VecDeque::new(),
                            result_ty,
                            *next,
                        )
                    }
                    | ArgsKind::IfCmpRhs { op, lhs, then_b, else_b } => {
                        let rhs = done.pop().expect("rhs evaluated");
                        self.lower_branch_with_join(result_ty, *next, |this, arm_cont| {
                            let then_anf =
                                this.lower_expr(&then_b, clone_branch_cont(&arm_cont))?;
                            let else_anf = this.lower_expr(&else_b, arm_cont)?;
                            Ok(AnfBody::IfCmp {
                                op,
                                lhs,
                                rhs,
                                then_branch: Box::new(then_anf),
                                else_branch: Box::new(else_anf),
                            })
                        })
                    }
                    | ArgsKind::MatchScrut { data, arms } => {
                        let scrut = done.pop().expect("scrut evaluated");
                        let decl = self
                            .datas
                            .get(data.0 as usize)
                            .ok_or(AnfValidationError::UnknownData(data))?;
                        let ctors = decl.ctors.clone();
                        self.lower_branch_with_join(result_ty, *next, |this, arm_cont| {
                            let mut anf_arms = Vec::with_capacity(arms.len());
                            for arm in arms {
                                let ctor = ctors.get(arm.ctor_idx).ok_or(
                                    AnfValidationError::UnknownCtor {
                                        data,
                                        ctor_idx: arm.ctor_idx,
                                    },
                                )?;
                                let (anf_binder, pm, pt) =
                                    this.bind_cbv(arm.binder, ctor.payload.clone());
                                let body =
                                    this.lower_expr(&arm.body, clone_branch_cont(&arm_cont))?;
                                this.restore_cbv(arm.binder, pm, pt);
                                anf_arms.push(AnfSwitchArm {
                                    ctor_idx: arm.ctor_idx,
                                    binder: anf_binder,
                                    body,
                                });
                            }
                            Ok(AnfBody::Switch { scrut, data, arms: anf_arms })
                        })
                    }
                }
            }
        }
    }
}

fn clone_branch_cont(cont: &Cont) -> Cont {
    match cont {
        | Cont::Return => Cont::Return,
        | Cont::Jump(j) => Cont::Jump(*j),
        | _ => unreachable!("branch continuation is always Return or Jump"),
    }
}
