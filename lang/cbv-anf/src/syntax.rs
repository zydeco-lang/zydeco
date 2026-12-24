//! Shared closed, monomorphic typed call-by-value (CBV) AST, builders, and Pipeline B bridge.

use std::collections::{BTreeMap, HashMap};
use std::fmt::Write as _;
use thiserror::Error;

/// Identifier for a CBV variable binding.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct CbvVarId(pub u32);

/// Identifier for a nominal algebraic data type declaration.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct CbvDataId(pub u32);

/// Monomorphic value types in the closed CBV subset.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum CbvType {
    Unit,
    Int,
    String,
    Data(CbvDataId),
    Tuple(Vec<CbvType>),
    /// Grouped telescope (`params.len() > 1`) is distinct from curried arrows (`ret` is `Func`).
    Func {
        params: Vec<CbvType>,
        ret: Box<CbvType>,
    },
}

impl CbvType {
    pub fn unit() -> Self {
        Self::Unit
    }

    pub fn int() -> Self {
        Self::Int
    }

    pub fn string() -> Self {
        Self::String
    }

    pub fn tuple(elems: Vec<CbvType>) -> Self {
        Self::Tuple(elems)
    }

    pub fn func(params: Vec<CbvType>, ret: CbvType) -> Self {
        Self::Func { params, ret: Box::new(ret) }
    }
}

/// One constructor arm in a nominal `data` declaration.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CbvCtorDecl {
    pub name: String,
    pub payload: CbvType,
}

/// Resolved nominal algebraic data type declaration.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CbvDataDecl {
    pub name: String,
    pub ctors: Vec<CbvCtorDecl>,
}

/// Integer comparison operators shared by [`CbvPrimOp`] and [`CbvExpr::IfCmp`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum CbvCmpOp {
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
}

impl CbvCmpOp {
    pub fn eval(self, lhs: i64, rhs: i64) -> bool {
        match self {
            | Self::Eq => lhs == rhs,
            | Self::Ne => lhs != rhs,
            | Self::Lt => lhs < rhs,
            | Self::Le => lhs <= rhs,
            | Self::Gt => lhs > rhs,
            | Self::Ge => lhs >= rhs,
        }
    }

    pub fn negate(self) -> Self {
        match self {
            | Self::Eq => Self::Ne,
            | Self::Ne => Self::Eq,
            | Self::Lt => Self::Ge,
            | Self::Le => Self::Gt,
            | Self::Gt => Self::Le,
            | Self::Ge => Self::Lt,
        }
    }
}

/// Primitive operations in the CBV subset.
///
/// Comparisons yield `Int` (`1` for true, `0` for false) and `WriteInt` yields `Unit`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum CbvPrimOp {
    Add,
    Sub,
    Mul,
    Div,
    Mod,
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
    WriteInt,
}

impl CbvPrimOp {
    pub fn arity(self) -> usize {
        match self {
            | Self::WriteInt => 1,
            | _ => 2,
        }
    }

    pub fn result_ty(self) -> CbvType {
        match self {
            | Self::WriteInt => CbvType::Unit,
            | _ => CbvType::Int,
        }
    }

    pub fn as_cmp(self) -> Option<CbvCmpOp> {
        match self {
            | Self::Eq => Some(CbvCmpOp::Eq),
            | Self::Ne => Some(CbvCmpOp::Ne),
            | Self::Lt => Some(CbvCmpOp::Lt),
            | Self::Le => Some(CbvCmpOp::Le),
            | Self::Gt => Some(CbvCmpOp::Gt),
            | Self::Ge => Some(CbvCmpOp::Ge),
            | _ => None,
        }
    }

    pub fn is_pure(self) -> bool {
        !matches!(self, Self::Div | Self::Mod | Self::WriteInt)
    }
}

/// Typed function parameter.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CbvParam {
    pub var: CbvVarId,
    pub ty: CbvType,
}

/// One constructor arm in a `match` expression.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CbvMatchArm {
    pub ctor_idx: usize,
    pub binder: CbvVarId,
    pub body: CbvExpr,
}

/// Closed, monomorphic CBV expression tree.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CbvExpr {
    Var(CbvVarId),
    Unit,
    IntLit(i64),
    StringLit(String),
    PrimOp {
        op: CbvPrimOp,
        args: Vec<CbvExpr>,
    },
    Tuple(Vec<CbvExpr>),
    Proj {
        tuple: Box<CbvExpr>,
        index: usize,
    },
    Ctor {
        data: CbvDataId,
        ctor_idx: usize,
        payload: Box<CbvExpr>,
    },
    Lambda {
        params: Vec<CbvParam>,
        ret_ty: CbvType,
        body: Box<CbvExpr>,
    },
    LetRec {
        name: CbvVarId,
        params: Vec<CbvParam>,
        ret_ty: CbvType,
        body: Box<CbvExpr>,
        tail: Box<CbvExpr>,
    },
    Call {
        callee: Box<CbvExpr>,
        args: Vec<CbvExpr>,
    },
    Let {
        binder: CbvVarId,
        ty: CbvType,
        bindee: Box<CbvExpr>,
        tail: Box<CbvExpr>,
    },
    Match {
        scrut: Box<CbvExpr>,
        data: CbvDataId,
        arms: Vec<CbvMatchArm>,
    },
    IfCmp {
        op: CbvCmpOp,
        lhs: Box<CbvExpr>,
        rhs: Box<CbvExpr>,
        then_branch: Box<CbvExpr>,
        else_branch: Box<CbvExpr>,
    },
}

/// Complete closed, monomorphic typed CBV program.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TypedCbvProgram {
    pub datas: Vec<CbvDataDecl>,
    pub body: CbvExpr,
    pub result_ty: CbvType,
    pub next_var: u32,
    pub var_names: BTreeMap<CbvVarId, String>,
}

/// Errors produced when bridging a [`TypedCbvProgram`] to Zydeco source.
#[derive(Debug, Error)]
pub enum BridgeError {
    #[error("unbound CBV variable {0:?}")]
    UnboundVar(CbvVarId),
    #[error("unknown data type {0:?}")]
    UnknownData(CbvDataId),
    #[error("unknown constructor index {ctor_idx} on data type `{data}`")]
    UnknownCtor { data: String, ctor_idx: usize },
    #[error("expected tuple type for projection, found {0:?}")]
    NotTuple(CbvType),
    #[error("tuple projection index {index} out of bounds for arity {arity}")]
    ProjOutOfBounds { index: usize, arity: usize },
    #[error("expected function type for call, found {0:?}")]
    NotFunction(CbvType),
    #[error("primitive `{op:?}` expected {expected} arguments, found {found}")]
    PrimArity { op: CbvPrimOp, expected: usize, found: usize },
}

/// Ergonomic programmatic builder for [`TypedCbvProgram`].
#[derive(Clone, Debug, Default)]
pub struct CbvBuilder {
    datas: Vec<CbvDataDecl>,
    next_var: u32,
    var_names: BTreeMap<CbvVarId, String>,
}

impl CbvBuilder {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn fresh_var(&mut self, hint: &str) -> CbvVarId {
        let id = CbvVarId(self.next_var);
        self.next_var += 1;
        let sanitized: String = hint
            .chars()
            .map(|c| if c.is_ascii_alphanumeric() || c == '_' { c } else { '_' })
            .collect();
        let name = if sanitized.is_empty() {
            format!("v{}", id.0)
        } else {
            format!("{sanitized}_{}", id.0)
        };
        self.var_names.insert(id, name);
        id
    }

    pub fn add_data(&mut self, name: impl Into<String>, ctors: Vec<CbvCtorDecl>) -> CbvDataId {
        let id = CbvDataId(self.datas.len() as u32);
        self.datas.push(CbvDataDecl { name: name.into(), ctors });
        id
    }

    pub fn set_data_ctors(&mut self, id: CbvDataId, ctors: Vec<CbvCtorDecl>) {
        self.datas[id.0 as usize].ctors = ctors;
    }

    pub fn param(&mut self, hint: &str, ty: CbvType) -> CbvParam {
        CbvParam { var: self.fresh_var(hint), ty }
    }

    pub fn var(v: CbvVarId) -> CbvExpr {
        CbvExpr::Var(v)
    }

    pub fn unit() -> CbvExpr {
        CbvExpr::Unit
    }

    pub fn int(n: i64) -> CbvExpr {
        CbvExpr::IntLit(n)
    }

    pub fn string(s: impl Into<String>) -> CbvExpr {
        CbvExpr::StringLit(s.into())
    }

    pub fn prim(op: CbvPrimOp, args: Vec<CbvExpr>) -> CbvExpr {
        CbvExpr::PrimOp { op, args }
    }

    pub fn write_int(arg: CbvExpr) -> CbvExpr {
        CbvExpr::PrimOp { op: CbvPrimOp::WriteInt, args: vec![arg] }
    }

    pub fn tuple(elems: Vec<CbvExpr>) -> CbvExpr {
        CbvExpr::Tuple(elems)
    }

    pub fn proj(tuple: CbvExpr, index: usize) -> CbvExpr {
        CbvExpr::Proj { tuple: Box::new(tuple), index }
    }

    pub fn ctor(data: CbvDataId, ctor_idx: usize, payload: CbvExpr) -> CbvExpr {
        CbvExpr::Ctor { data, ctor_idx, payload: Box::new(payload) }
    }

    pub fn lambda(params: Vec<CbvParam>, ret_ty: CbvType, body: CbvExpr) -> CbvExpr {
        CbvExpr::Lambda { params, ret_ty, body: Box::new(body) }
    }

    pub fn let_rec(
        name: CbvVarId, params: Vec<CbvParam>, ret_ty: CbvType, body: CbvExpr, tail: CbvExpr,
    ) -> CbvExpr {
        CbvExpr::LetRec { name, params, ret_ty, body: Box::new(body), tail: Box::new(tail) }
    }

    pub fn call(callee: CbvExpr, args: Vec<CbvExpr>) -> CbvExpr {
        CbvExpr::Call { callee: Box::new(callee), args }
    }

    pub fn let_in(binder: CbvVarId, ty: CbvType, bindee: CbvExpr, tail: CbvExpr) -> CbvExpr {
        CbvExpr::Let { binder, ty, bindee: Box::new(bindee), tail: Box::new(tail) }
    }

    pub fn match_data(data: CbvDataId, scrut: CbvExpr, arms: Vec<CbvMatchArm>) -> CbvExpr {
        CbvExpr::Match { scrut: Box::new(scrut), data, arms }
    }

    pub fn if_cmp(
        op: CbvCmpOp, lhs: CbvExpr, rhs: CbvExpr, then_branch: CbvExpr, else_branch: CbvExpr,
    ) -> CbvExpr {
        CbvExpr::IfCmp {
            op,
            lhs: Box::new(lhs),
            rhs: Box::new(rhs),
            then_branch: Box::new(then_branch),
            else_branch: Box::new(else_branch),
        }
    }

    pub fn finish(self, body: CbvExpr, result_ty: CbvType) -> TypedCbvProgram {
        TypedCbvProgram {
            datas: self.datas,
            body,
            result_ty,
            next_var: self.next_var,
            var_names: self.var_names,
        }
    }
}

impl TypedCbvProgram {
    /// Check whether `expr` anywhere uses `CbvPrimOp::WriteInt`.
    pub fn uses_write_int(&self) -> bool {
        expr_uses_write_int(&self.body)
    }

    /// Translate this typed CBV program into a self-contained Zydeco CBPV source program so
    /// Pipeline B (`CompilerSession` -> `RootLowerer` -> `SpsLowPipeline` -> `zydeco-cranelift`)
    /// and `zydeco-dynamics` execute the exact same semantics.
    ///
    /// Programs without `WriteInt` emit direct-style `Ret` computations so Pipeline B runs at
    /// full strength; programs using `WriteInt` emit CPS over `OS` to preserve exact CBV effect
    /// order across `system/stdio/write_int`.
    pub fn to_zydeco_source(
        &self, primitive_path: &str, builtin_path: &str,
    ) -> Result<String, BridgeError> {
        let mut emitter = ZydecoEmitter {
            program: self,
            cps: self.uses_write_int(),
            next_tmp: 0,
            env: HashMap::new(),
        };
        emitter.emit_program(primitive_path, builtin_path)
    }
}

fn expr_uses_write_int(expr: &CbvExpr) -> bool {
    match expr {
        | CbvExpr::Var(_) | CbvExpr::Unit | CbvExpr::IntLit(_) | CbvExpr::StringLit(_) => false,
        | CbvExpr::PrimOp { op, args } => {
            *op == CbvPrimOp::WriteInt || args.iter().any(expr_uses_write_int)
        }
        | CbvExpr::Tuple(elems) => elems.iter().any(expr_uses_write_int),
        | CbvExpr::Proj { tuple, .. } => expr_uses_write_int(tuple),
        | CbvExpr::Ctor { payload, .. } => expr_uses_write_int(payload),
        | CbvExpr::Lambda { body, .. } => expr_uses_write_int(body),
        | CbvExpr::LetRec { body, tail, .. } => {
            expr_uses_write_int(body) || expr_uses_write_int(tail)
        }
        | CbvExpr::Call { callee, args } => {
            expr_uses_write_int(callee) || args.iter().any(expr_uses_write_int)
        }
        | CbvExpr::Let { bindee, tail, .. } => {
            expr_uses_write_int(bindee) || expr_uses_write_int(tail)
        }
        | CbvExpr::Match { scrut, arms, .. } => {
            expr_uses_write_int(scrut) || arms.iter().any(|arm| expr_uses_write_int(&arm.body))
        }
        | CbvExpr::IfCmp { lhs, rhs, then_branch, else_branch, .. } => {
            expr_uses_write_int(lhs)
                || expr_uses_write_int(rhs)
                || expr_uses_write_int(then_branch)
                || expr_uses_write_int(else_branch)
        }
    }
}

struct ZydecoEmitter<'a> {
    program: &'a TypedCbvProgram,
    cps: bool,
    next_tmp: u32,
    env: HashMap<CbvVarId, CbvType>,
}

impl<'a> ZydecoEmitter<'a> {
    fn fresh_tmp(&mut self, prefix: &str) -> String {
        let id = self.next_tmp;
        self.next_tmp += 1;
        format!("_z_{prefix}_{id}")
    }

    fn var_name(&self, var: CbvVarId) -> String {
        format!("v_{}", var.0)
    }

    fn data_name(&self, data: CbvDataId) -> Result<String, BridgeError> {
        let _ = self.program.datas.get(data.0 as usize).ok_or(BridgeError::UnknownData(data))?;
        Ok(format!("D_{}", data.0))
    }

    fn ctor_name(&self, data: CbvDataId, idx: usize) -> Result<String, BridgeError> {
        let decl = self.program.datas.get(data.0 as usize).ok_or(BridgeError::UnknownData(data))?;
        let ctor = decl
            .ctors
            .get(idx)
            .ok_or_else(|| BridgeError::UnknownCtor { data: decl.name.clone(), ctor_idx: idx })?;
        Ok(format!("C_{}_{}", idx, sanitize_ident(&ctor.name)))
    }

    fn fmt_ty(&self, ty: &CbvType) -> Result<String, BridgeError> {
        Ok(match ty {
            | CbvType::Unit => "Unit".to_owned(),
            | CbvType::Int => "Int".to_owned(),
            | CbvType::String => "String".to_owned(),
            | CbvType::Data(id) => self.data_name(*id)?,
            | CbvType::Tuple(elems) => {
                if elems.is_empty() {
                    "Unit".to_owned()
                } else {
                    let parts =
                        elems.iter().map(|t| self.fmt_ty(t)).collect::<Result<Vec<_>, _>>()?;
                    format!("({})", parts.join(" * "))
                }
            }
            | CbvType::Func { params, ret } => {
                let mut out = String::from("Thk (");
                for p in params {
                    let pt = self.fmt_ty(p)?;
                    let _ = write!(out, "{pt} -> ");
                }
                let rt = self.fmt_ty(ret)?;
                if self.cps {
                    let _ = write!(out, "Thk (({rt}) -> OS) -> OS)");
                } else {
                    let _ = write!(out, "Ret ({rt}))");
                }
                out
            }
        })
    }

    fn emit_program(
        &mut self, primitive_path: &str, builtin_path: &str,
    ) -> Result<String, BridgeError> {
        let mut out = String::new();
        let _ = writeln!(out, "let (/numeric) = @(import({primitive_path:?})) in");
        let _ = writeln!(
            out,
            "param (/OS; /Unit; /Int; /String; /Thk; /Ret; /process; /system) : @(import({builtin_path:?})) in"
        );
        if !self.program.datas.is_empty() {
            out.push_str("begin\n");
            for (idx, decl) in self.program.datas.iter().enumerate() {
                let mut arms = Vec::with_capacity(decl.ctors.len());
                for (c_idx, ctor) in decl.ctors.iter().enumerate() {
                    let c_ty = self.fmt_ty(&ctor.payload)?;
                    arms.push(format!("| +C_{c_idx}_{} : {c_ty}", sanitize_ident(&ctor.name)));
                }
                let _ = writeln!(out, "def D_{idx} : VType = data {} end that", arms.join(" "));
            }
        }
        if self.cps {
            let res_ty = self.fmt_ty(&self.program.result_ty)?;
            let k_name = self.fresh_tmp("root_k");
            let r_name = self.fresh_tmp("res");
            let tail = self.emit_root_epilogue(&r_name);
            let _ = writeln!(
                out,
                "let {k_name} : Thk ({res_ty} -> OS) = {{ fn ({r_name} : {res_ty}) => {tail} }} in"
            );
            let body = self.emit_cps(&self.program.body, &k_name)?;
            out.push_str(&body);
        } else {
            let res_ty = self.fmt_ty(&self.program.result_ty)?;
            let body = self.emit_direct(&self.program.body, Some(&self.program.result_ty))?;
            let r_name = self.fresh_tmp("res");
            let tail = self.emit_root_epilogue(&r_name);
            let _ = writeln!(out, "do ({r_name} : {res_ty}) <- ({body});\n{tail}");
        }
        if !self.program.datas.is_empty() {
            out.push_str("\nend\n");
        }
        Ok(out)
    }

    fn emit_root_epilogue(&mut self, r_name: &str) -> String {
        if self.program.result_ty == CbvType::Int {
            format!(
                "! system/stdio/write_int {r_name} {{ ! system/stdio/write_line \"\" {{ ! process/exit 0 }} }}"
            )
        } else {
            "! process/exit 0".to_owned()
        }
    }

    fn infer_ty(&self, expr: &CbvExpr) -> Result<CbvType, BridgeError> {
        match expr {
            | CbvExpr::Var(v) => self.env.get(v).cloned().ok_or(BridgeError::UnboundVar(*v)),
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
                | CbvType::Tuple(elems) => elems
                    .get(*index)
                    .cloned()
                    .ok_or(BridgeError::ProjOutOfBounds { index: *index, arity: elems.len() }),
                | other => Err(BridgeError::NotTuple(other)),
            },
            | CbvExpr::Ctor { data, .. } => Ok(CbvType::Data(*data)),
            | CbvExpr::Lambda { params, ret_ty, .. } => {
                Ok(CbvType::func(params.iter().map(|p| p.ty.clone()).collect(), ret_ty.clone()))
            }
            | CbvExpr::LetRec { name, params, ret_ty, tail, .. } => {
                let mut cloned = self.env.clone();
                cloned.insert(
                    *name,
                    CbvType::func(params.iter().map(|p| p.ty.clone()).collect(), ret_ty.clone()),
                );
                let sub = ZydecoEmitter {
                    program: self.program,
                    cps: self.cps,
                    next_tmp: self.next_tmp,
                    env: cloned,
                };
                sub.infer_ty(tail)
            }
            | CbvExpr::Call { callee, .. } => match self.infer_ty(callee)? {
                | CbvType::Func { ret, .. } => Ok(*ret),
                | other => Err(BridgeError::NotFunction(other)),
            },
            | CbvExpr::Let { binder, ty, tail, .. } => {
                let mut cloned = self.env.clone();
                cloned.insert(*binder, ty.clone());
                let sub = ZydecoEmitter {
                    program: self.program,
                    cps: self.cps,
                    next_tmp: self.next_tmp,
                    env: cloned,
                };
                sub.infer_ty(tail)
            }
            | CbvExpr::Match { data, arms, .. } => {
                let decl = self
                    .program
                    .datas
                    .get(data.0 as usize)
                    .ok_or(BridgeError::UnknownData(*data))?;
                let first = arms.first().ok_or_else(|| BridgeError::UnknownCtor {
                    data: decl.name.clone(),
                    ctor_idx: 0,
                })?;
                let ctor = decl.ctors.get(first.ctor_idx).ok_or_else(|| {
                    BridgeError::UnknownCtor { data: decl.name.clone(), ctor_idx: first.ctor_idx }
                })?;
                let mut cloned = self.env.clone();
                cloned.insert(first.binder, ctor.payload.clone());
                let sub = ZydecoEmitter {
                    program: self.program,
                    cps: self.cps,
                    next_tmp: self.next_tmp,
                    env: cloned,
                };
                sub.infer_ty(&first.body)
            }
            | CbvExpr::IfCmp { then_branch, .. } => self.infer_ty(then_branch),
        }
    }

    fn emit_tuple_proj(&mut self, tuple_var: &str, arity: usize, index: usize) -> String {
        let mut pats = Vec::with_capacity(arity);
        let picked = self.fresh_tmp("proj");
        for i in 0..arity {
            if i == index {
                pats.push(picked.clone());
            } else {
                pats.push("_".to_owned());
            }
        }
        format!("let ({}) = {tuple_var} in {picked}", pats.join(", "))
    }

    fn emit_prim_direct(&mut self, op: CbvPrimOp, a: &str, b: Option<&str>) -> String {
        match op {
            | CbvPrimOp::Add => format!("! numeric/int/add {a} {}", b.unwrap()),
            | CbvPrimOp::Sub => format!("! numeric/int/sub {a} {}", b.unwrap()),
            | CbvPrimOp::Mul => format!("! numeric/int/mul {a} {}", b.unwrap()),
            | CbvPrimOp::Div => format!("! numeric/int/div {a} {}", b.unwrap()),
            | CbvPrimOp::Mod => format!("! numeric/int/mod {a} {}", b.unwrap()),
            | CbvPrimOp::Eq => {
                format!("! numeric/int/eq (Ret Int) {a} {} {{ ret 1 }} {{ ret 0 }}", b.unwrap())
            }
            | CbvPrimOp::Ne => {
                format!("! numeric/int/eq (Ret Int) {a} {} {{ ret 0 }} {{ ret 1 }}", b.unwrap())
            }
            | CbvPrimOp::Lt => {
                format!("! numeric/int/lt (Ret Int) {a} {} {{ ret 1 }} {{ ret 0 }}", b.unwrap())
            }
            | CbvPrimOp::Le => {
                format!("! numeric/int/gt (Ret Int) {a} {} {{ ret 0 }} {{ ret 1 }}", b.unwrap())
            }
            | CbvPrimOp::Gt => {
                format!("! numeric/int/gt (Ret Int) {a} {} {{ ret 1 }} {{ ret 0 }}", b.unwrap())
            }
            | CbvPrimOp::Ge => {
                format!("! numeric/int/lt (Ret Int) {a} {} {{ ret 0 }} {{ ret 1 }}", b.unwrap())
            }
            | CbvPrimOp::WriteInt => unreachable!("WriteInt uses CPS emitter"),
        }
    }

    fn emit_cmp_branch(
        &self, op: CbvCmpOp, lhs: &str, rhs: &str, ret_ty_str: &str, then_s: &str, else_s: &str,
    ) -> String {
        let (prim, swap) = match op {
            | CbvCmpOp::Eq => ("eq", false),
            | CbvCmpOp::Ne => ("eq", true),
            | CbvCmpOp::Lt => ("lt", false),
            | CbvCmpOp::Le => ("gt", true),
            | CbvCmpOp::Gt => ("gt", false),
            | CbvCmpOp::Ge => ("lt", true),
        };
        let (t, f) = if swap { (else_s, then_s) } else { (then_s, else_s) };
        format!("! numeric/int/{prim} ({ret_ty_str}) {lhs} {rhs} {{ {t} }} {{ {f} }}")
    }

    fn emit_direct_fn(
        &mut self, params: &[crate::syntax::CbvParam], ret_ty: &CbvType, body: &CbvExpr,
    ) -> Result<(String, String, String), BridgeError> {
        let saved = self.env.clone();
        let mut sig_parts = Vec::with_capacity(params.len());
        for p in params {
            self.env.insert(p.var, p.ty.clone());
            sig_parts.push(format!("({} : {})", self.var_name(p.var), self.fmt_ty(&p.ty)?));
        }
        let body_s = self.emit_direct(body, Some(ret_ty))?;
        self.env = saved;
        let rt = self.fmt_ty(ret_ty)?;
        let fn_ty = self.fmt_ty(&CbvType::func(
            params.iter().map(|p| p.ty.clone()).collect(),
            ret_ty.clone(),
        ))?;
        Ok((sig_parts.join(" "), format!("({body_s} : Ret ({rt}))"), fn_ty))
    }

    fn emit_direct_match(
        &mut self, scrut: &CbvExpr, data: crate::syntax::CbvDataId,
        arms: &[crate::syntax::CbvMatchArm], expected: Option<&CbvType>,
    ) -> Result<String, BridgeError> {
        let s_name = self.fresh_tmp("scrut");
        let s_s = self.emit_direct(scrut, Some(&CbvType::Data(data)))?;
        let decl = self.program.datas.get(data.0 as usize).ok_or(BridgeError::UnknownData(data))?;
        let mut arm_parts = Vec::with_capacity(arms.len());
        for arm in arms {
            let ctor = decl.ctors.get(arm.ctor_idx).ok_or_else(|| BridgeError::UnknownCtor {
                data: decl.name.clone(),
                ctor_idx: arm.ctor_idx,
            })?;
            let c_name = self.ctor_name(data, arm.ctor_idx)?;
            let prev = self.env.insert(arm.binder, ctor.payload.clone());
            let body_s = self.emit_direct(&arm.body, expected)?;
            match prev {
                | Some(old) => {
                    self.env.insert(arm.binder, old);
                }
                | None => {
                    self.env.remove(&arm.binder);
                }
            }
            arm_parts.push(format!("| +{c_name}({}) => {body_s}", self.var_name(arm.binder)));
        }
        Ok(format!("do {s_name} <- ({s_s}); match {s_name} {} end", arm_parts.join(" ")))
    }

    fn emit_direct(
        &mut self, expr: &CbvExpr, expected: Option<&CbvType>,
    ) -> Result<String, BridgeError> {
        match expr {
            | CbvExpr::Var(v) => Ok(format!("ret {}", self.var_name(*v))),
            | CbvExpr::Unit => Ok("ret ()".to_owned()),
            | CbvExpr::IntLit(n) => Ok(format!("ret ({n} : Int)")),
            | CbvExpr::StringLit(s) => Ok(format!("ret {s:?}")),
            | CbvExpr::PrimOp { op, args } => {
                if args.len() != op.arity() {
                    return Err(BridgeError::PrimArity {
                        op: *op,
                        expected: op.arity(),
                        found: args.len(),
                    });
                }
                let a_name = self.fresh_tmp("pa");
                let a_s = self.emit_direct(&args[0], Some(&CbvType::Int))?;
                if args.len() == 1 {
                    return Ok(format!(
                        "do {a_name} <- ({a_s}); {}",
                        self.emit_prim_direct(*op, &a_name, None)
                    ));
                }
                let b_name = self.fresh_tmp("pb");
                let b_s = self.emit_direct(&args[1], Some(&CbvType::Int))?;
                Ok(format!(
                    "do {a_name} <- ({a_s}); do {b_name} <- ({b_s}); {}",
                    self.emit_prim_direct(*op, &a_name, Some(&b_name))
                ))
            }
            | CbvExpr::Tuple(elems) => {
                if elems.is_empty() {
                    return Ok("ret ()".to_owned());
                }
                let mut prefix = String::new();
                let mut names = Vec::with_capacity(elems.len());
                for elem in elems {
                    let n = self.fresh_tmp("t");
                    let e_s = self.emit_direct(elem, None)?;
                    let _ = write!(prefix, "do {n} <- ({e_s}); ");
                    names.push(n);
                }
                Ok(format!("{prefix}ret ({})", names.join(", ")))
            }
            | CbvExpr::Proj { tuple, index } => {
                let t_ty = self.infer_ty(tuple)?;
                let CbvType::Tuple(elems) = t_ty else {
                    return Err(BridgeError::NotTuple(t_ty));
                };
                if *index >= elems.len() {
                    return Err(BridgeError::ProjOutOfBounds { index: *index, arity: elems.len() });
                }
                let t_name = self.fresh_tmp("tup");
                let t_s = self.emit_direct(tuple, None)?;
                let proj_body = self.emit_tuple_proj(&t_name, elems.len(), *index);
                Ok(format!("do {t_name} <- ({t_s}); ret ({proj_body})"))
            }
            | CbvExpr::Ctor { data, ctor_idx, payload } => {
                let d_name = self.data_name(*data)?;
                let c_name = self.ctor_name(*data, *ctor_idx)?;
                let p_name = self.fresh_tmp("cp");
                let p_s = self.emit_direct(payload, None)?;
                Ok(format!("do {p_name} <- ({p_s}); ret ((+{c_name} {p_name}) : {d_name})"))
            }
            | CbvExpr::Lambda { params, ret_ty, body } => {
                let (sig, body_s, fn_ty) = self.emit_direct_fn(params, ret_ty, body)?;
                Ok(format!("ret (({{ fn {sig} => {body_s} }}) : {fn_ty})"))
            }
            | CbvExpr::LetRec { name, params, ret_ty, body, tail } => {
                let fn_ty =
                    CbvType::func(params.iter().map(|p| p.ty.clone()).collect(), ret_ty.clone());
                let prev = self.env.insert(*name, fn_ty);
                let (sig, body_s, fn_ty_s) = self.emit_direct_fn(params, ret_ty, body)?;
                let tail_s = self.emit_direct(tail, expected)?;
                match prev {
                    | Some(old) => {
                        self.env.insert(*name, old);
                    }
                    | None => {
                        self.env.remove(name);
                    }
                }
                let n = self.var_name(*name);
                Ok(format!(
                    "let {n} : {fn_ty_s} = {{ fix ({n} : {fn_ty_s}) => fn {sig} => {body_s} }} in {tail_s}"
                ))
            }
            | CbvExpr::Call { callee, args } => {
                let f_name = self.fresh_tmp("fn");
                let f_s = self.emit_direct(callee, None)?;
                let mut prefix = format!("do {f_name} <- ({f_s}); ");
                let mut arg_names = Vec::with_capacity(args.len());
                for arg in args {
                    let a_n = self.fresh_tmp("arg");
                    let a_s = self.emit_direct(arg, None)?;
                    let _ = write!(prefix, "do {a_n} <- ({a_s}); ");
                    arg_names.push(a_n);
                }
                if arg_names.is_empty() {
                    Ok(format!("{prefix}! {f_name}"))
                } else {
                    Ok(format!("{prefix}! {f_name} {}", arg_names.join(" ")))
                }
            }
            | CbvExpr::Let { binder, ty, bindee, tail } => {
                let b_s = self.emit_direct(bindee, Some(ty))?;
                let b_name = self.var_name(*binder);
                let b_ty = self.fmt_ty(ty)?;
                let prev = self.env.insert(*binder, ty.clone());
                let t_s = self.emit_direct(tail, expected)?;
                match prev {
                    | Some(old) => {
                        self.env.insert(*binder, old);
                    }
                    | None => {
                        self.env.remove(binder);
                    }
                }
                Ok(format!("do ({b_name} : {b_ty}) <- ({b_s}); {t_s}"))
            }
            | CbvExpr::Match { scrut, data, arms } => {
                self.emit_direct_match(scrut, *data, arms, expected)
            }
            | CbvExpr::IfCmp { op, lhs, rhs, then_branch, else_branch } => {
                let res_ty = match expected {
                    | Some(t) => t.clone(),
                    | None => self.infer_ty(then_branch)?,
                };
                let ret_ty_s = format!("Ret ({})", self.fmt_ty(&res_ty)?);
                let l_name = self.fresh_tmp("lhs");
                let r_name = self.fresh_tmp("rhs");
                let l_s = self.emit_direct(lhs, Some(&CbvType::Int))?;
                let r_s = self.emit_direct(rhs, Some(&CbvType::Int))?;
                let t_s = self.emit_direct(then_branch, Some(&res_ty))?;
                let e_s = self.emit_direct(else_branch, Some(&res_ty))?;
                Ok(format!(
                    "do {l_name} <- ({l_s}); do {r_name} <- ({r_s}); {}",
                    self.emit_cmp_branch(*op, &l_name, &r_name, &ret_ty_s, &t_s, &e_s)
                ))
            }
        }
    }

    fn emit_cps_fn(
        &mut self, params: &[crate::syntax::CbvParam], ret_ty: &CbvType, body: &CbvExpr,
    ) -> Result<(String, String, String), BridgeError> {
        let saved = self.env.clone();
        let mut sig_parts = Vec::with_capacity(params.len() + 1);
        for p in params {
            self.env.insert(p.var, p.ty.clone());
            sig_parts.push(format!("({} : {})", self.var_name(p.var), self.fmt_ty(&p.ty)?));
        }
        let ret_k = self.fresh_tmp("ret_k");
        let rt = self.fmt_ty(ret_ty)?;
        sig_parts.push(format!("({ret_k} : Thk ({rt} -> OS))"));
        let body_s = self.emit_cps(body, &ret_k)?;
        self.env = saved;
        let fn_ty = self.fmt_ty(&CbvType::func(
            params.iter().map(|p| p.ty.clone()).collect(),
            ret_ty.clone(),
        ))?;
        Ok((sig_parts.join(" "), body_s, fn_ty))
    }

    fn emit_cps_call(
        &mut self, callee: &CbvExpr, args: &[CbvExpr], k: &str,
    ) -> Result<String, BridgeError> {
        let callee_ty = self.infer_ty(callee)?;
        let callee_ty_s = self.fmt_ty(&callee_ty)?;
        let f_name = self.fresh_tmp("fn");
        let mut arg_names = Vec::with_capacity(args.len());
        let mut arg_tys = Vec::with_capacity(args.len());
        for arg in args {
            arg_names.push(self.fresh_tmp("arg"));
            arg_tys.push(self.infer_ty(arg)?);
        }
        let call = if arg_names.is_empty() {
            format!("! {f_name} {k}")
        } else {
            format!("! {f_name} {} {k}", arg_names.join(" "))
        };
        let mut cont = call;
        for i in (0..args.len()).rev() {
            let ki = self.fresh_tmp("karg");
            let a_ty_s = self.fmt_ty(&arg_tys[i])?;
            let body = self.emit_cps(&args[i], &ki)?;
            cont = format!(
                "let {ki} : Thk ({a_ty_s} -> OS) = {{ fn ({} : {a_ty_s}) => {cont} }} in {body}",
                arg_names[i]
            );
        }
        let kf = self.fresh_tmp("kfn");
        let f_body = self.emit_cps(callee, &kf)?;
        Ok(format!(
            "let {kf} : Thk ({callee_ty_s} -> OS) = {{ fn ({f_name} : {callee_ty_s}) => {cont} }} in {f_body}"
        ))
    }

    fn emit_cps_match(
        &mut self, scrut: &CbvExpr, data: crate::syntax::CbvDataId,
        arms: &[crate::syntax::CbvMatchArm], k: &str,
    ) -> Result<String, BridgeError> {
        let d_name = self.data_name(data)?;
        let decl = self.program.datas.get(data.0 as usize).ok_or(BridgeError::UnknownData(data))?;
        let mut arm_parts = Vec::with_capacity(arms.len());
        for arm in arms {
            let ctor = decl.ctors.get(arm.ctor_idx).ok_or_else(|| BridgeError::UnknownCtor {
                data: decl.name.clone(),
                ctor_idx: arm.ctor_idx,
            })?;
            let c_name = self.ctor_name(data, arm.ctor_idx)?;
            let prev = self.env.insert(arm.binder, ctor.payload.clone());
            let body_s = self.emit_cps(&arm.body, k)?;
            match prev {
                | Some(old) => {
                    self.env.insert(arm.binder, old);
                }
                | None => {
                    self.env.remove(&arm.binder);
                }
            }
            arm_parts.push(format!("| +{c_name}({}) => {body_s}", self.var_name(arm.binder)));
        }
        let s_name = self.fresh_tmp("scrut");
        let ks = self.fresh_tmp("kscrut");
        let s_body = self.emit_cps(scrut, &ks)?;
        Ok(format!(
            "let {ks} : Thk ({d_name} -> OS) = {{ fn ({s_name} : {d_name}) => match {s_name} {} end }} in {s_body}",
            arm_parts.join(" ")
        ))
    }

    fn emit_cps(&mut self, expr: &CbvExpr, k: &str) -> Result<String, BridgeError> {
        match expr {
            | CbvExpr::Var(v) => Ok(format!("! {k} {}", self.var_name(*v))),
            | CbvExpr::Unit => Ok(format!("! {k} ()")),
            | CbvExpr::IntLit(n) => Ok(format!("! {k} ({n} : Int)")),
            | CbvExpr::StringLit(s) => Ok(format!("! {k} {s:?}")),
            | CbvExpr::PrimOp { op, args } => {
                if args.len() != op.arity() {
                    return Err(BridgeError::PrimArity {
                        op: *op,
                        expected: op.arity(),
                        found: args.len(),
                    });
                }
                if *op == CbvPrimOp::WriteInt {
                    let a_name = self.fresh_tmp("wa");
                    let ka = self.fresh_tmp("wk");
                    let cont = format!(
                        "{{ fn ({a_name} : Int) => ! system/stdio/write_int {a_name} {{ ! {k} () }} }}"
                    );
                    let inner = self.emit_cps(&args[0], &ka)?;
                    return Ok(format!("let {ka} : Thk (Int -> OS) = {cont} in {inner}"));
                }
                let a_name = self.fresh_tmp("pa");
                let b_name = self.fresh_tmp("pb");
                let res_name = self.fresh_tmp("pr");
                let ka = self.fresh_tmp("ka");
                let kb = self.fresh_tmp("kb");
                let op_expr = self.emit_prim_direct(*op, &a_name, Some(&b_name));
                let inner_b = self.emit_cps(&args[1], &kb)?;
                let inner_a = self.emit_cps(&args[0], &ka)?;
                Ok(format!(
                    "let {ka} : Thk (Int -> OS) = {{ fn ({a_name} : Int) => let {kb} : Thk (Int -> OS) = {{ fn ({b_name} : Int) => do ({res_name} : Int) <- ({op_expr}); ! {k} {res_name} }} in {inner_b} }} in {inner_a}"
                ))
            }
            | CbvExpr::Tuple(elems) => {
                if elems.is_empty() {
                    return Ok(format!("! {k} ()"));
                }
                let mut names = Vec::with_capacity(elems.len());
                let mut tys = Vec::with_capacity(elems.len());
                for e in elems {
                    names.push(self.fresh_tmp("t"));
                    tys.push(self.infer_ty(e)?);
                }
                let mut cont = format!("! {k} ({})", names.join(", "));
                for i in (0..elems.len()).rev() {
                    let ki = self.fresh_tmp("kt");
                    let ty_s = self.fmt_ty(&tys[i])?;
                    let body = self.emit_cps(&elems[i], &ki)?;
                    cont = format!(
                        "let {ki} : Thk ({ty_s} -> OS) = {{ fn ({} : {ty_s}) => {cont} }} in {body}",
                        names[i]
                    );
                }
                Ok(cont)
            }
            | CbvExpr::Proj { tuple, index } => {
                let t_ty = self.infer_ty(tuple)?;
                let CbvType::Tuple(elems) = t_ty.clone() else {
                    return Err(BridgeError::NotTuple(t_ty));
                };
                if *index >= elems.len() {
                    return Err(BridgeError::ProjOutOfBounds { index: *index, arity: elems.len() });
                }
                let t_name = self.fresh_tmp("tup");
                let kt = self.fresh_tmp("kp");
                let t_ty_s = self.fmt_ty(&t_ty)?;
                let proj_expr = self.emit_tuple_proj(&t_name, elems.len(), *index);
                let inner = self.emit_cps(tuple, &kt)?;
                Ok(format!(
                    "let {kt} : Thk ({t_ty_s} -> OS) = {{ fn ({t_name} : {t_ty_s}) => ! {k} ({proj_expr}) }} in {inner}"
                ))
            }
            | CbvExpr::Ctor { data, ctor_idx, payload } => {
                let d_name = self.data_name(*data)?;
                let c_name = self.ctor_name(*data, *ctor_idx)?;
                let p_ty = self.infer_ty(payload)?;
                let p_ty_s = self.fmt_ty(&p_ty)?;
                let p_name = self.fresh_tmp("cp");
                let kp = self.fresh_tmp("kc");
                let inner = self.emit_cps(payload, &kp)?;
                Ok(format!(
                    "let {kp} : Thk ({p_ty_s} -> OS) = {{ fn ({p_name} : {p_ty_s}) => ! {k} ((+{c_name} {p_name}) : {d_name}) }} in {inner}"
                ))
            }
            | CbvExpr::Lambda { params, ret_ty, body } => {
                let (sig, body_s, fn_ty) = self.emit_cps_fn(params, ret_ty, body)?;
                Ok(format!("! {k} (({{ fn {sig} => {body_s} }}) : {fn_ty})"))
            }
            | CbvExpr::LetRec { name, params, ret_ty, body, tail } => {
                let fn_ty =
                    CbvType::func(params.iter().map(|p| p.ty.clone()).collect(), ret_ty.clone());
                let prev = self.env.insert(*name, fn_ty);
                let (sig, body_s, fn_ty_s) = self.emit_cps_fn(params, ret_ty, body)?;
                let tail_s = self.emit_cps(tail, k)?;
                match prev {
                    | Some(old) => {
                        self.env.insert(*name, old);
                    }
                    | None => {
                        self.env.remove(name);
                    }
                }
                let n = self.var_name(*name);
                Ok(format!(
                    "let {n} : {fn_ty_s} = {{ fix ({n} : {fn_ty_s}) => fn {sig} => {body_s} }} in {tail_s}"
                ))
            }
            | CbvExpr::Call { callee, args } => self.emit_cps_call(callee, args, k),
            | CbvExpr::Let { binder, ty, bindee, tail } => {
                let b_name = self.var_name(*binder);
                let b_ty_s = self.fmt_ty(ty)?;
                let prev = self.env.insert(*binder, ty.clone());
                let tail_s = self.emit_cps(tail, k)?;
                match prev {
                    | Some(old) => {
                        self.env.insert(*binder, old);
                    }
                    | None => {
                        self.env.remove(binder);
                    }
                }
                let kl = self.fresh_tmp("klet");
                let bind_s = self.emit_cps(bindee, &kl)?;
                Ok(format!(
                    "let {kl} : Thk ({b_ty_s} -> OS) = {{ fn ({b_name} : {b_ty_s}) => {tail_s} }} in {bind_s}"
                ))
            }
            | CbvExpr::Match { scrut, data, arms } => self.emit_cps_match(scrut, *data, arms, k),
            | CbvExpr::IfCmp { op, lhs, rhs, then_branch, else_branch } => {
                let l_name = self.fresh_tmp("lhs");
                let r_name = self.fresh_tmp("rhs");
                let kl = self.fresh_tmp("klhs");
                let kr = self.fresh_tmp("krhs");
                let t_s = self.emit_cps(then_branch, k)?;
                let e_s = self.emit_cps(else_branch, k)?;
                let branch = self.emit_cmp_branch(*op, &l_name, &r_name, "OS", &t_s, &e_s);
                let rhs_s = self.emit_cps(rhs, &kr)?;
                let lhs_s = self.emit_cps(lhs, &kl)?;
                Ok(format!(
                    "let {kl} : Thk (Int -> OS) = {{ fn ({l_name} : Int) => let {kr} : Thk (Int -> OS) = {{ fn ({r_name} : Int) => {branch} }} in {rhs_s} }} in {lhs_s}"
                ))
            }
        }
    }
}

fn sanitize_ident(name: &str) -> String {
    let out: String =
        name.chars().map(|c| if c.is_ascii_alphanumeric() || c == '_' { c } else { '_' }).collect();
    if out.is_empty() { "ctor".to_owned() } else { out }
}
