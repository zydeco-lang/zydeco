//! Extract [`TypedCbvProgram`] from a Zydeco `@[cbv]` block checked by `CompilerSession`.

use crate::syntax::{
    CbvCtorDecl, CbvDataDecl, CbvDataId, CbvExpr, CbvMatchArm, CbvParam, CbvType, CbvVarId,
    TypedCbvProgram,
};
use std::collections::{BTreeMap, HashMap, HashSet};
use thiserror::Error;
use zydeco_machine::word::RuntimeWord;
use zydeco_session::{AnalysisOutcome, CompilerSession};
use zydeco_statics::ArenaAccess;
use zydeco_statics::arena::StaticsArena;
use zydeco_statics::syntax as ss;
use zydeco_surface::scoped::arena::ScopedArena;
use zydeco_surface::scoped::syntax as su;
use zydeco_syntax::{IntegerLiteral, Literal, PrimitiveType};

/// Errors produced when extracting a [`TypedCbvProgram`] from Zydeco `@[cbv]` source.
#[derive(Debug, Error)]
pub enum ExtractError {
    #[error("failed to write temporary source file: {0}")]
    Io(#[from] std::io::Error),
    #[error("Zydeco analysis failed: {0}")]
    Analysis(String),
    #[error("Zydeco type checking rejected the program: {0}")]
    TypeCheck(String),
    #[error("source contains no `@[cbv]` block")]
    MissingCbvBlock,
    #[error("source contains more than one `@[cbv]` block")]
    MultipleCbvBlocks,
    #[error("missing static annotation on term inside `@[cbv]` block: {0}")]
    MissingAnnotation(String),
    #[error("unsupported type in closed monomorphic CBV subset: {0}")]
    UnsupportedType(String),
    #[error("unsupported syntax in closed monomorphic CBV subset: {0}")]
    UnsupportedForm(String),
    #[error("integer literal {0} exceeds the 63-bit tagged signed range")]
    IntegerRange(i64),
    #[error("unbound variable `{0}` inside `@[cbv]` block")]
    UnboundVariable(String),
    #[error("unknown constructor `{ctor}` on data type `{data}`")]
    UnknownCtor { data: String, ctor: String },
    #[error("partial application is not supported in the baseline CBV IR")]
    PartialApplication,
}

impl TypedCbvProgram {
    /// Parse and check `source` via `CompilerSession`, then extract the single `@[cbv]` block
    /// using `ScopedArena` and `StaticsArena` annotations before `Ret`/`Bind`/`Force` lowering.
    pub fn from_cbv_source(source: &str) -> Result<Self, ExtractError> {
        let dir = tempfile::tempdir()?;
        let path = dir.path().join("cbv_extract.zy");
        std::fs::write(&path, source)?;
        let session = CompilerSession::default();
        let analysis =
            session.analyze(&path).map_err(|err| ExtractError::Analysis(err.to_string()))?;
        if let AnalysisOutcome::Rejected { diagnostics } = analysis.outcome() {
            return Err(ExtractError::TypeCheck(format!("{diagnostics:?}")));
        }
        let scoped = analysis.scoped();
        let statics = session
            .materialize_arena(&analysis)
            .map_err(|err| ExtractError::Analysis(err.to_string()))?;
        let cbv_body = find_single_cbv_block(scoped)?;
        let mut extractor = Extractor::new(scoped, &statics);
        let body = extractor.extract_expr(cbv_body)?;
        let result_ty = extractor.term_type(cbv_body)?;
        Ok(TypedCbvProgram {
            datas: extractor.datas,
            body,
            result_ty,
            next_var: extractor.next_var,
            var_names: extractor.var_names,
        })
    }
}

fn find_single_cbv_block(scoped: &ScopedArena) -> Result<su::TermId, ExtractError> {
    let mut found = Vec::new();
    for (_, term) in scoped.terms.iter() {
        if let su::Term::CbvBlock(su::CbvBlock { body }) = term {
            found.push(*body);
        }
    }
    match found.as_slice() {
        | [] => Err(ExtractError::MissingCbvBlock),
        | [body] => Ok(*body),
        | _ => Err(ExtractError::MultipleCbvBlocks),
    }
}

struct Extractor<'a> {
    scoped: &'a ScopedArena,
    statics: &'a StaticsArena,
    datas: Vec<CbvDataDecl>,
    data_map: HashMap<ss::DataId, CbvDataId>,
    var_map: HashMap<su::DefId, CbvVarId>,
    next_var: u32,
    var_names: BTreeMap<CbvVarId, String>,
}

impl<'a> Extractor<'a> {
    fn new(scoped: &'a ScopedArena, statics: &'a StaticsArena) -> Self {
        Self {
            scoped,
            statics,
            datas: Vec::new(),
            data_map: HashMap::new(),
            var_map: HashMap::new(),
            next_var: 0,
            var_names: BTreeMap::new(),
        }
    }

    fn fresh_var(&mut self, hint: &str) -> CbvVarId {
        let id = CbvVarId(self.next_var);
        self.next_var += 1;
        self.var_names.insert(id, hint.to_owned());
        id
    }

    fn bind_def(&mut self, def: su::DefId) -> (CbvVarId, Option<CbvVarId>) {
        let name = self.scoped.defs[&def].as_str().to_owned();
        let var = self.fresh_var(&name);
        let prev = self.var_map.insert(def, var);
        (var, prev)
    }

    fn restore_def(&mut self, def: su::DefId, prev: Option<CbvVarId>) {
        match prev {
            | Some(old) => {
                self.var_map.insert(def, old);
            }
            | None => {
                self.var_map.remove(&def);
            }
        }
    }

    fn unwrap_transparent(&self, mut id: su::TermId) -> su::TermId {
        loop {
            match &self.scoped.terms[&id] {
                | su::Term::Block(su::Block(inner))
                | su::Term::Residual(su::Residual(inner))
                | su::Term::Ann(su::Ann { tm: inner, .. }) => id = *inner,
                | su::Term::Meta(meta) if matches!(meta.meta, su::ResolvedMeta::Debug(_)) => {
                    id = meta.body;
                }
                | _ => return id,
            }
        }
    }

    fn unwrap_pat_ann(&self, mut pat: su::PatId) -> su::PatId {
        while let su::Pattern::Ann(su::Ann { tm, .. }) = &self.scoped.pats[&pat] {
            pat = *tm;
        }
        pat
    }

    fn term_type(&mut self, term: su::TermId) -> Result<CbvType, ExtractError> {
        let mut cur = term;
        loop {
            if let Some(ann) = self.statics.term_annotation(cur) {
                return match ann {
                    | ss::TermAnnId::Value(_, ty) => self.resolve_type(ty, false),
                    | ss::TermAnnId::Compu(_, ty) => self.resolve_returner(ty),
                    | ss::TermAnnId::Type(_, _) => {
                        Err(ExtractError::UnsupportedForm("type term in value position".to_owned()))
                    }
                    | ss::TermAnnId::Kind(_) => {
                        Err(ExtractError::UnsupportedForm("kind term in value position".to_owned()))
                    }
                    | ss::TermAnnId::Hole(_) => {
                        Err(ExtractError::UnsupportedForm("unsolved hole".to_owned()))
                    }
                };
            }
            match &self.scoped.terms[&cur] {
                | su::Term::Block(su::Block(inner))
                | su::Term::Residual(su::Residual(inner))
                | su::Term::Ann(su::Ann { tm: inner, .. }) => cur = *inner,
                | su::Term::Meta(meta) if matches!(meta.meta, su::ResolvedMeta::Debug(_)) => {
                    cur = meta.body;
                }
                | _ => {
                    return Err(ExtractError::MissingAnnotation(format!(
                        "{term:?}: {:?}",
                        self.scoped.terms[&term]
                    )));
                }
            }
        }
    }

    fn follow_seals(&self, mut ty_id: ss::TypeId) -> Result<ss::Type, ExtractError> {
        let mut seen = HashSet::new();
        loop {
            if !seen.insert(ty_id) {
                return Err(ExtractError::UnsupportedType("cyclic type alias".to_owned()));
            }
            let ty = self
                .statics
                .normalized_at(ty_id)
                .ok_or_else(|| ExtractError::UnsupportedType(format!("{ty_id:?}")))?
                .clone();
            match ty {
                | ss::Type::Abst(abst) => {
                    let Some(&target) = self.statics.seals.get(abst) else {
                        return Err(ExtractError::UnsupportedType(format!("abstract {abst:?}")));
                    };
                    ty_id = target;
                }
                | other => return Ok(other),
            }
        }
    }

    fn resolve_returner(&mut self, ty_id: ss::TypeId) -> Result<CbvType, ExtractError> {
        match self.follow_seals(ty_id)? {
            | ss::Type::App(ss::App(head, arg)) => match self.follow_seals(head)? {
                | ss::Type::Ret(_) => self.resolve_type(arg, false),
                | other => {
                    Err(ExtractError::UnsupportedType(format!("expected Ret, found {other:?}")))
                }
            },
            | other => Err(ExtractError::UnsupportedType(format!("expected Ret, found {other:?}"))),
        }
    }

    fn resolve_type(
        &mut self, ty_id: ss::TypeId, _allow_ret: bool,
    ) -> Result<CbvType, ExtractError> {
        match self.follow_seals(ty_id)? {
            | ss::Type::Unit(_) => Ok(CbvType::Unit),
            | ss::Type::Primitive(ss::PrimitiveTy(PrimitiveType::Integer(
                zydeco_syntax::IntegerType::Int,
            ))) => Ok(CbvType::Int),
            | ss::Type::Primitive(ss::PrimitiveTy(PrimitiveType::String)) => Ok(CbvType::String),
            | ss::Type::Prod(ss::Prod(elems)) => {
                if elems.is_empty() {
                    Ok(CbvType::Unit)
                } else {
                    let resolved = elems
                        .into_iter()
                        .map(|t| self.resolve_type(t, false))
                        .collect::<Result<Vec<_>, _>>()?;
                    Ok(CbvType::Tuple(resolved))
                }
            }
            | ss::Type::Data(data_id) => Ok(CbvType::Data(self.resolve_data(data_id)?)),
            | ss::Type::App(ss::App(head, arg)) => match self.follow_seals(head)? {
                | ss::Type::Thk(_) => self.resolve_func_compu(arg),
                | _ => Err(ExtractError::UnsupportedType(
                    "parameterized/applied types are outside the monomorphic subset".to_owned(),
                )),
            },
            | ss::Type::CoData(_) => Err(ExtractError::UnsupportedType("codata".to_owned())),
            | ss::Type::Forall(_)
            | ss::Type::Exists(_)
            | ss::Type::PackPi(_)
            | ss::Type::ValPi(_) => {
                Err(ExtractError::UnsupportedType("polymorphic or dependent type".to_owned()))
            }
            | other => Err(ExtractError::UnsupportedType(format!("{other:?}"))),
        }
    }

    fn resolve_func_compu(&mut self, mut ty_id: ss::TypeId) -> Result<CbvType, ExtractError> {
        let mut params = Vec::new();
        loop {
            match self.follow_seals(ty_id)? {
                | ss::Type::Arrow(ss::Arrow(dom, cod)) => {
                    params.push(self.resolve_type(dom, false)?);
                    ty_id = cod;
                }
                | ss::Type::App(ss::App(head, arg)) => match self.follow_seals(head)? {
                    | ss::Type::Ret(_) => {
                        if params.is_empty() {
                            return Err(ExtractError::UnsupportedType(
                                "nullary thunk without arrow parameters".to_owned(),
                            ));
                        }
                        let ret = self.resolve_type(arg, false)?;
                        return Ok(CbvType::func(params, ret));
                    }
                    | other => {
                        return Err(ExtractError::UnsupportedType(format!(
                            "non-Ret function codomain: {other:?}"
                        )));
                    }
                },
                | ss::Type::Forall(_) => {
                    return Err(ExtractError::UnsupportedType(
                        "polymorphic function parameter".to_owned(),
                    ));
                }
                | other => {
                    return Err(ExtractError::UnsupportedType(format!(
                        "non-function thunk body: {other:?}"
                    )));
                }
            }
        }
    }

    fn resolve_data(&mut self, data_id: ss::DataId) -> Result<CbvDataId, ExtractError> {
        if let Some(&existing) = self.data_map.get(&data_id) {
            return Ok(existing);
        }
        let cbv_id = CbvDataId(self.datas.len() as u32);
        self.data_map.insert(data_id, cbv_id);
        self.datas.push(CbvDataDecl { name: format!("Data{}", cbv_id.0), ctors: Vec::new() });
        let data = self.statics.datas[&data_id].clone();
        let mut ctors = Vec::with_capacity(data.len());
        for (name, payload_ty) in data.iter() {
            let payload = self.resolve_type(*payload_ty, false)?;
            ctors.push(CbvCtorDecl { name: name.as_str().to_owned(), payload });
        }
        self.datas[cbv_id.0 as usize].ctors = ctors;
        Ok(cbv_id)
    }

    fn is_type_or_kind_binding(&self, binder: su::PatId, bindee: su::TermId) -> bool {
        let head_pat = self.unwrap_pat_ann(binder);
        if let su::Pattern::Var(def) = &self.scoped.pats[&head_pat]
            && matches!(
                self.statics.annotations_var.get(def),
                Some(ss::AnnId::Set | ss::AnnId::Kind(_))
            )
        {
            return true;
        }
        if matches!(
            self.statics.term_annotation(bindee),
            Some(ss::TermAnnId::Kind(_) | ss::TermAnnId::Type(_, _))
        ) {
            return true;
        }
        matches!(
            &self.scoped.terms[&self.unwrap_transparent(bindee)],
            su::Term::Internal(su::Internal::VType | su::Internal::CType)
                | su::Term::Sealed(_)
                | su::Term::Data(_)
        )
    }

    fn is_decl_rec_group(&self, group: &su::RecGroup) -> bool {
        group.definitions.iter().all(|def| self.is_type_or_kind_binding(def.binder, def.bindee))
    }

    fn extract_expr(&mut self, term: su::TermId) -> Result<CbvExpr, ExtractError> {
        let term = self.unwrap_transparent(term);
        match self.scoped.terms[&term].clone() {
            | su::Term::Var(def) => {
                let &var = self.var_map.get(&def).ok_or_else(|| {
                    ExtractError::UnboundVariable(self.scoped.defs[&def].as_str().to_owned())
                })?;
                Ok(CbvExpr::Var(var))
            }
            | su::Term::Triv(_) => Ok(CbvExpr::Unit),
            | su::Term::Lit(lit) => match lit {
                | Literal::Integer(IntegerLiteral::Int(n)) => {
                    if RuntimeWord::signed(n).is_none() {
                        return Err(ExtractError::IntegerRange(n));
                    }
                    Ok(CbvExpr::IntLit(n))
                }
                | Literal::Integer(IntegerLiteral::Unresolved(n)) => {
                    let n = i64::try_from(n).map_err(|_| ExtractError::IntegerRange(i64::MAX))?;
                    if RuntimeWord::signed(n).is_none() {
                        return Err(ExtractError::IntegerRange(n));
                    }
                    Ok(CbvExpr::IntLit(n))
                }
                | Literal::String(s) => Ok(CbvExpr::StringLit(s.as_str().to_owned())),
                | other => Err(ExtractError::UnsupportedForm(format!("literal {other:?}"))),
            },
            | su::Term::Cons(elems) => {
                let items = elems
                    .into_iter()
                    .map(|e| self.extract_expr(e))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(CbvExpr::Tuple(items))
            }
            | su::Term::Ctor(su::Ctor(name, payload)) => {
                let CbvType::Data(data_id) = self.term_type(term)? else {
                    return Err(ExtractError::UnsupportedForm(
                        "constructor without data type".to_owned(),
                    ));
                };
                let ctor_idx = self.lookup_ctor(data_id, name.as_str())?;
                let payload_expr = self.extract_expr(payload)?;
                Ok(CbvExpr::Ctor { data: data_id, ctor_idx, payload: Box::new(payload_expr) })
            }
            | su::Term::Abs(su::Abs(params, body)) => self.extract_lambda(term, &params, body),
            | su::Term::App(su::App(callee, args)) => self.extract_app(callee, &args),
            | su::Term::Let(let_tm) => self.extract_let(*let_tm),
            | su::Term::RecGroup(group) => {
                if self.is_decl_rec_group(&group) {
                    self.extract_expr(group.tail)
                } else {
                    Err(ExtractError::UnsupportedForm(
                        "mutual value recursion is not supported".to_owned(),
                    ))
                }
            }
            | su::Term::Match(match_tm) => self.extract_match(match_tm),
            | su::Term::CoMatchClauses(_) | su::Term::CoMatch(_) => {
                Err(ExtractError::UnsupportedForm("comatch/codata".to_owned()))
            }
            | su::Term::Dtor(_) => Err(ExtractError::UnsupportedForm("destructor".to_owned())),
            | su::Term::Named(_) | su::Term::Proj(_) => {
                Err(ExtractError::UnsupportedForm("named records/projections".to_owned()))
            }
            | su::Term::Pack(_) => {
                Err(ExtractError::UnsupportedForm("existential pack".to_owned()))
            }
            | su::Term::Hole(_) => Err(ExtractError::UnsupportedForm("typed hole".to_owned())),
            | other => Err(ExtractError::UnsupportedForm(format!("{other:?}"))),
        }
    }

    fn lookup_ctor(&self, data: CbvDataId, name: &str) -> Result<usize, ExtractError> {
        let decl = &self.datas[data.0 as usize];
        decl.ctors.iter().position(|c| c.name == name).ok_or_else(|| ExtractError::UnknownCtor {
            data: decl.name.clone(),
            ctor: name.to_owned(),
        })
    }

    fn bind_pattern(
        &mut self, pat: su::PatId, ty: &CbvType,
    ) -> Result<
        (CbvVarId, Vec<(su::DefId, Option<CbvVarId>)>, Vec<(CbvVarId, CbvType, CbvExpr)>),
        ExtractError,
    > {
        let pat = self.unwrap_pat_ann(pat);
        match self.scoped.pats[&pat].clone() {
            | su::Pattern::Var(def) => {
                let (var, prev) = self.bind_def(def);
                Ok((var, vec![(def, prev)], Vec::new()))
            }
            | su::Pattern::Hole(_) | su::Pattern::Triv(_) => {
                Ok((self.fresh_var("_"), Vec::new(), Vec::new()))
            }
            | su::Pattern::Cons(items) => {
                let CbvType::Tuple(elem_tys) = ty else {
                    return Err(ExtractError::UnsupportedForm(
                        "tuple pattern on non-tuple type".to_owned(),
                    ));
                };
                if items.len() != elem_tys.len() {
                    return Err(ExtractError::UnsupportedForm(
                        "tuple pattern arity mismatch".to_owned(),
                    ));
                }
                let root = self.fresh_var("tup");
                let mut saved = Vec::new();
                let mut lets = Vec::new();
                for (idx, (sub_pat, sub_ty)) in items.into_iter().zip(elem_tys).enumerate() {
                    let (sub_var, sub_saved, sub_lets) = self.bind_pattern(sub_pat, sub_ty)?;
                    lets.push((
                        sub_var,
                        sub_ty.clone(),
                        CbvExpr::Proj { tuple: Box::new(CbvExpr::Var(root)), index: idx },
                    ));
                    saved.extend(sub_saved);
                    lets.extend(sub_lets);
                }
                Ok((root, saved, lets))
            }
            | other => Err(ExtractError::UnsupportedForm(format!("pattern {other:?}"))),
        }
    }

    fn wrap_lets(mut body: CbvExpr, lets: Vec<(CbvVarId, CbvType, CbvExpr)>) -> CbvExpr {
        for (binder, ty, bindee) in lets.into_iter().rev() {
            body = CbvExpr::Let { binder, ty, bindee: Box::new(bindee), tail: Box::new(body) };
        }
        body
    }

    fn restore_all(&mut self, saved: Vec<(su::DefId, Option<CbvVarId>)>) {
        for (def, prev) in saved.into_iter().rev() {
            self.restore_def(def, prev);
        }
    }

    fn extract_lambda(
        &mut self, term: su::TermId, params: &[su::PatId], body: su::TermId,
    ) -> Result<CbvExpr, ExtractError> {
        let CbvType::Func { params: param_tys, ret } = self.term_type(term)? else {
            return Err(ExtractError::UnsupportedForm("lambda without function type".to_owned()));
        };
        if params.len() != param_tys.len() {
            return Err(ExtractError::UnsupportedForm(
                "lambda parameter count mismatch".to_owned(),
            ));
        }
        let mut cbv_params = Vec::with_capacity(params.len());
        let mut saved = Vec::new();
        let mut preamble = Vec::new();
        for (&pat, ty) in params.iter().zip(&param_tys) {
            let (var, p_saved, p_lets) = self.bind_pattern(pat, ty)?;
            cbv_params.push(CbvParam { var, ty: ty.clone() });
            saved.extend(p_saved);
            preamble.extend(p_lets);
        }
        let body_expr = Self::wrap_lets(self.extract_expr(body)?, preamble);
        self.restore_all(saved);
        Ok(CbvExpr::Lambda { params: cbv_params, ret_ty: *ret, body: Box::new(body_expr) })
    }

    fn extract_app(
        &mut self, callee: su::TermId, args: &[su::TermId],
    ) -> Result<CbvExpr, ExtractError> {
        let mut cur_ty = self.term_type(callee)?;
        let mut cur_expr = self.extract_expr(callee)?;
        let mut remaining = args;
        while !remaining.is_empty() {
            let CbvType::Func { params, ret } = cur_ty else {
                return Err(ExtractError::UnsupportedForm("calling non-function".to_owned()));
            };
            if remaining.len() < params.len() {
                return Err(ExtractError::PartialApplication);
            }
            let (batch, rest) = remaining.split_at(params.len());
            let arg_exprs =
                batch.iter().map(|&arg| self.extract_expr(arg)).collect::<Result<Vec<_>, _>>()?;
            cur_expr = CbvExpr::Call { callee: Box::new(cur_expr), args: arg_exprs };
            cur_ty = *ret;
            remaining = rest;
        }
        Ok(cur_expr)
    }

    fn extract_let(
        &mut self, let_tm: su::Let<su::PatId, su::TermId, su::TermId>,
    ) -> Result<CbvExpr, ExtractError> {
        if let Some(&header) = self.scoped.binding_headers.get(&let_tm.bindee) {
            return self.extract_let_rec(let_tm.binder, let_tm.bindee, header, let_tm.tail);
        }
        if self.is_type_or_kind_binding(let_tm.binder, let_tm.bindee) {
            return self.extract_expr(let_tm.tail);
        }
        let ty = self.term_type(let_tm.bindee)?;
        let bindee_expr = self.extract_expr(let_tm.bindee)?;
        let (binder, saved, preamble) = self.bind_pattern(let_tm.binder, &ty)?;
        let tail_expr = Self::wrap_lets(self.extract_expr(let_tm.tail)?, preamble);
        self.restore_all(saved);
        Ok(CbvExpr::Let { binder, ty, bindee: Box::new(bindee_expr), tail: Box::new(tail_expr) })
    }

    fn extract_let_rec(
        &mut self, outer_binder: su::PatId, bindee: su::TermId, header: su::BindingHeader,
        tail: su::TermId,
    ) -> Result<CbvExpr, ExtractError> {
        let su::Term::Fix(su::Fix(rec_pat, abs_term)) = self.scoped.terms[&header.body].clone()
        else {
            return Err(ExtractError::UnsupportedForm("fixed binding without `fix`".to_owned()));
        };
        let su::Term::Abs(su::Abs(params, body)) = self.scoped.terms[&abs_term].clone() else {
            return Err(ExtractError::UnsupportedForm(
                "fixed binding without lambda body".to_owned(),
            ));
        };
        let outer_head = self.unwrap_pat_ann(outer_binder);
        let rec_head = self.unwrap_pat_ann(rec_pat);
        let fn_ty = if let Ok(ty) = self.term_type(bindee) {
            ty
        } else if let su::Pattern::Var(def) = &self.scoped.pats[&outer_head]
            && let Some(ss::AnnId::Type(ty)) = self.statics.annotations_var.get(def)
        {
            self.resolve_type(*ty, false)?
        } else if let su::Pattern::Var(def) = &self.scoped.pats[&rec_head]
            && let Some(ss::AnnId::Type(ty)) = self.statics.annotations_var.get(def)
        {
            self.resolve_type(*ty, false)?
        } else {
            return Err(ExtractError::MissingAnnotation(format!(
                "let fix bindee {bindee:?}: {:?}",
                self.scoped.terms[&bindee]
            )));
        };
        let CbvType::Func { params: param_tys, ret } = fn_ty else {
            return Err(ExtractError::UnsupportedForm(
                "fixed binding without function type".to_owned(),
            ));
        };
        if params.len() != param_tys.len() {
            return Err(ExtractError::UnsupportedForm(
                "recursive function parameter count mismatch".to_owned(),
            ));
        }
        let name = match (&self.scoped.pats[&outer_head], &self.scoped.pats[&rec_head]) {
            | (su::Pattern::Var(def), _) | (_, su::Pattern::Var(def)) => {
                self.fresh_var(self.scoped.defs[def].as_str())
            }
            | _ => self.fresh_var("rec"),
        };
        let prev_outer = if let su::Pattern::Var(def) = &self.scoped.pats[&outer_head] {
            Some((*def, self.var_map.insert(*def, name)))
        } else {
            None
        };
        let prev_rec = if let su::Pattern::Var(def) = &self.scoped.pats[&rec_head] {
            Some((*def, self.var_map.insert(*def, name)))
        } else {
            None
        };

        let mut cbv_params = Vec::with_capacity(params.len());
        let mut saved = Vec::new();
        let mut preamble = Vec::new();
        for (&pat, ty) in params.iter().zip(&param_tys) {
            let (var, p_saved, p_lets) = self.bind_pattern(pat, ty)?;
            cbv_params.push(CbvParam { var, ty: ty.clone() });
            saved.extend(p_saved);
            preamble.extend(p_lets);
        }
        let body_expr = Self::wrap_lets(self.extract_expr(body)?, preamble);
        self.restore_all(saved);
        if let Some((def, prev)) = prev_rec {
            self.restore_def(def, prev);
        }
        // Ensure outer binder stays mapped to `name` in `tail` even if `outer_def == rec_def`.
        if let Some((def, _)) = &prev_outer {
            self.var_map.insert(*def, name);
        }
        let tail_expr = self.extract_expr(tail)?;
        if let Some((def, prev)) = prev_outer {
            self.restore_def(def, prev);
        }
        Ok(CbvExpr::LetRec {
            name,
            params: cbv_params,
            ret_ty: *ret,
            body: Box::new(body_expr),
            tail: Box::new(tail_expr),
        })
    }

    fn extract_match(
        &mut self, match_tm: su::Match<su::TermId, su::PatId, su::TermId>,
    ) -> Result<CbvExpr, ExtractError> {
        let CbvType::Data(data_id) = self.term_type(match_tm.scrut)? else {
            return Err(ExtractError::UnsupportedForm("match on non-data type".to_owned()));
        };
        let scrut = self.extract_expr(match_tm.scrut)?;
        let mut arms = Vec::with_capacity(match_tm.arms.len());
        for arm in match_tm.arms {
            let pat = self.unwrap_pat_ann(arm.binder);
            let su::Pattern::Ctor(su::Ctor(name, inner_pat)) = self.scoped.pats[&pat].clone()
            else {
                return Err(ExtractError::UnsupportedForm(
                    "match arm must be a constructor pattern".to_owned(),
                ));
            };
            let ctor_idx = self.lookup_ctor(data_id, name.as_str())?;
            let payload_ty = self.datas[data_id.0 as usize].ctors[ctor_idx].payload.clone();
            let (binder, saved, preamble) = self.bind_pattern(inner_pat, &payload_ty)?;
            let body = Self::wrap_lets(self.extract_expr(arm.tail)?, preamble);
            self.restore_all(saved);
            arms.push(CbvMatchArm { ctor_idx, binder, body });
        }
        Ok(CbvExpr::Match { scrut: Box::new(scrut), data: data_id, arms })
    }
}
