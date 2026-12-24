//! Cranelift native codegen for closure-converted ANF with raw `Int` promotion and GC rooting.

use crate::closure::{
    ClAtom, ClBody, ClCallee, ClFnId, ClFunc, ClJoinId, ClParam, ClRhs, ClVarId, ClosureProgram,
};
use crate::syntax::{CbvCmpOp, CbvPrimOp, CbvType};
use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{
    AbiParam, Block as ClifBlock, BlockArg, FuncRef, GlobalValue, InstBuilder, MemFlagsData,
    SigRef, Signature, StackSlot, StackSlotData, StackSlotKind, TrapCode, Value as ClifValue,
    types,
};
use cranelift_codegen::isa::{self, CallConv, OwnedTargetIsa};
use cranelift_codegen::settings::{self, Configurable};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext, Switch, Variable};
use cranelift_module::{DataDescription, DataId, FuncId, Linkage, Module, default_libcall_names};
use cranelift_object::{ObjectBuilder, ObjectModule};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::str::FromStr;
use target_lexicon::Triple;
use thiserror::Error;
use zydeco_abi::RuntimeFailure;
use zydeco_cranelift::NativeTarget;
use zydeco_machine::clif::{
    ALLOC_KIND_SCANNED, BLOCK_HEADER_BYTES, CLIF_ALLOC_SLOW_SYMBOL, CLIF_ENTRY_SYMBOL,
    CLIF_FAIL_SYMBOL, CLIF_GROW_SPS_SYMBOL, VMCTX_ALLOC_LIMIT, VMCTX_ALLOC_PTR, VMCTX_SPS_LIMIT,
    VMCTX_SPS_SP, encode_block_header,
};
use zydeco_machine::closure::{Closure, ClosureField};
use zydeco_machine::word::{RuntimeWord, WordError};

const UNIT_WORD: u64 = RuntimeWord::TAG;
const WRITE_INT_SYMBOL: &str = "zydeco_clif_write_int";
const WRITE_STR_SYMBOL: &str = "zydeco_clif_write_str";

/// Static IR and emitted-object metrics for Pipeline A comparisons.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct AnfStaticMetrics {
    pub closure_sites: usize,
    pub static_closure_sites: usize,
    pub join_sites: usize,
    pub recursive_join_sites: usize,
    pub call_sites: usize,
    pub direct_calls: usize,
    pub indirect_calls: usize,
    pub tail_calls: usize,
    pub raw_int_bindings: usize,
    pub object_bytes: usize,
}

/// Errors produced while emitting a native object for Pipeline A.
#[derive(Debug, Error)]
pub enum AnfEmitError {
    #[error(transparent)]
    Word(#[from] WordError),
    #[error("Cranelift target setup failed: {0}")]
    Target(String),
    #[error("Cranelift module error: {0}")]
    Module(#[from] Box<cranelift_module::ModuleError>),
    #[error("Cranelift codegen error: {0}")]
    Codegen(#[from] Box<cranelift_codegen::CodegenError>),
}

impl From<cranelift_module::ModuleError> for AnfEmitError {
    fn from(error: cranelift_module::ModuleError) -> Self {
        Self::Module(Box::new(error))
    }
}

impl From<cranelift_codegen::CodegenError> for AnfEmitError {
    fn from(error: cranelift_codegen::CodegenError) -> Self {
        Self::Codegen(Box::new(error))
    }
}

/// Emit a relocatable host `.o` object file and static metrics from a [`ClosureProgram`].
pub fn emit_object(
    program: &ClosureProgram, target: NativeTarget,
) -> Result<(Vec<u8>, AnfStaticMetrics), AnfEmitError> {
    let isa = build_isa(target)?;
    let builder = ObjectBuilder::new(isa, "zydeco_cbv_anf", default_libcall_names())?;
    let mut module = ObjectModule::new(builder);
    let default_cc = module.isa().default_call_conv();

    let mut fn_sigs = Vec::with_capacity(program.funcs.len());
    let mut fn_ids = Vec::with_capacity(program.funcs.len());
    for func in &program.funcs {
        let sig = tail_fn_sig(func.params.len());
        let id = module.declare_function(
            &format!("zydeco_anf_fn_{}", func.id.0),
            Linkage::Local,
            &sig,
        )?;
        fn_sigs.push(sig);
        fn_ids.push(id);
    }

    let alloc_slow = module.declare_function(
        CLIF_ALLOC_SLOW_SYMBOL,
        Linkage::Import,
        &simple_sig(default_cc, &[types::I64; 5], &[types::I64]),
    )?;
    let grow_sps = module.declare_function(
        CLIF_GROW_SPS_SYMBOL,
        Linkage::Import,
        &simple_sig(default_cc, &[types::I64; 3], &[types::I64]),
    )?;
    let fail = module.declare_function(
        CLIF_FAIL_SYMBOL,
        Linkage::Import,
        &simple_sig(default_cc, &[types::I32], &[]),
    )?;
    let write_int = module.declare_function(
        WRITE_INT_SYMBOL,
        Linkage::Import,
        &simple_sig(default_cc, &[types::I64; 3], &[]),
    )?;
    let write_str = if program.result_ty == CbvType::Int {
        Some(module.declare_function(
            WRITE_STR_SYMBOL,
            Linkage::Import,
            &simple_sig(default_cc, &[types::I64; 3], &[]),
        )?)
    } else {
        None
    };

    let mut strings = declare_strings(&mut module, program)?;
    let newline_data = if program.result_ty == CbvType::Int {
        Some(define_string_data(&mut module, "zydeco_anf_newline", "\n")?)
    } else {
        None
    };

    let mut symbols = Symbols {
        fn_ids,
        fn_sigs,
        static_closures: HashMap::new(),
        strings: &mut strings,
        alloc_slow,
        grow_sps,
        fail,
        write_int,
    };

    let mut metrics = AnfStaticMetrics::default();
    let mut fb_ctx = FunctionBuilderContext::new();
    let mut ctx = module.make_context();

    for func in &program.funcs {
        let raw_ints = RawIntPlan::analyze(func);
        metrics.raw_int_bindings += raw_ints.vars.len();
        collect_body_metrics(&func.body, &mut metrics);
        let liveness = Liveness::analyze(func);

        ctx.clear();
        ctx.func.signature = symbols.fn_sigs[func.id.0 as usize].clone();
        emit_func(&mut module, &mut symbols, &mut ctx.func, &mut fb_ctx, func, raw_ints, liveness)?;
        module.define_function(symbols.fn_ids[func.id.0 as usize], &mut ctx)?;
    }

    emit_process_entry(
        &mut module,
        &mut fb_ctx,
        &mut ctx,
        default_cc,
        symbols.fn_ids[0],
        &program.result_ty,
        write_int,
        write_str,
        newline_data,
    )?;

    let object = module
        .finish()
        .emit()
        .map_err(|err| AnfEmitError::Target(format!("object emission failed: {err}")))?;
    metrics.object_bytes = object.len();
    Ok((object, metrics))
}

fn build_isa(target: NativeTarget) -> Result<OwnedTargetIsa, AnfEmitError> {
    let triple =
        Triple::from_str(target.triple()).map_err(|err| AnfEmitError::Target(err.to_string()))?;
    let mut flags = settings::builder();
    flags.set("is_pic", "true").map_err(|err| AnfEmitError::Target(err.to_string()))?;
    flags
        .set("preserve_frame_pointers", "true")
        .map_err(|err| AnfEmitError::Target(err.to_string()))?;
    flags.set("enable_probestack", "false").map_err(|err| AnfEmitError::Target(err.to_string()))?;
    flags.set("opt_level", "speed").map_err(|err| AnfEmitError::Target(err.to_string()))?;
    flags
        .set("enable_verifier", if cfg!(debug_assertions) { "true" } else { "false" })
        .map_err(|err| AnfEmitError::Target(err.to_string()))?;
    let isa_builder = isa::lookup(triple).map_err(|err| AnfEmitError::Target(err.to_string()))?;
    isa_builder
        .finish(settings::Flags::new(flags))
        .map_err(|err| AnfEmitError::Target(err.to_string()))
}

fn simple_sig(call_conv: CallConv, params: &[types::Type], returns: &[types::Type]) -> Signature {
    let mut sig = Signature::new(call_conv);
    for &ty in params {
        sig.params.push(AbiParam::new(ty));
    }
    for &ty in returns {
        sig.returns.push(AbiParam::new(ty));
    }
    sig
}

fn tail_fn_sig(arity: usize) -> Signature {
    let mut sig = Signature::new(CallConv::Tail);
    sig.params.push(AbiParam::new(types::I64)); // vmctx
    sig.params.push(AbiParam::new(types::I64)); // env
    for _ in 0..arity {
        sig.params.push(AbiParam::new(types::I64));
    }
    sig.returns.push(AbiParam::new(types::I64));
    sig
}

fn define_string_data(
    module: &mut ObjectModule, symbol: &str, text: &str,
) -> Result<DataId, AnfEmitError> {
    let raw = text.as_bytes();
    let total = (8 + raw.len()).next_multiple_of(8);
    let mut bytes = Vec::with_capacity(total);
    bytes.extend_from_slice(&(raw.len() as u64).to_le_bytes());
    bytes.extend_from_slice(raw);
    bytes.resize(total, 0);
    let data_id = module.declare_data(symbol, Linkage::Local, false, false)?;
    let mut desc = DataDescription::new();
    desc.define(bytes.into_boxed_slice());
    desc.set_align(8);
    module.define_data(data_id, &desc)?;
    Ok(data_id)
}

fn declare_strings(
    module: &mut ObjectModule, program: &ClosureProgram,
) -> Result<BTreeMap<String, DataId>, AnfEmitError> {
    let mut unique = BTreeMap::new();
    for func in &program.funcs {
        collect_strings_body(&func.body, &mut unique);
    }
    let mut out = BTreeMap::new();
    for (idx, text) in unique.into_keys().enumerate() {
        let id = define_string_data(module, &format!("zydeco_anf_str_{idx}"), &text)?;
        out.insert(text, id);
    }
    Ok(out)
}

fn collect_strings_atom(atom: &ClAtom, out: &mut BTreeMap<String, ()>) {
    if let ClAtom::String(s) = atom {
        out.insert(s.clone(), ());
    }
}

fn collect_strings_body(body: &ClBody, out: &mut BTreeMap<String, ()>) {
    match body {
        | ClBody::Let { rhs, tail, .. } => {
            match rhs {
                | ClRhs::Atom(a)
                | ClRhs::Proj { tuple: a, .. }
                | ClRhs::Ctor { payload: a, .. } => {
                    collect_strings_atom(a, out);
                }
                | ClRhs::Prim { args, .. } | ClRhs::Tuple(args) => {
                    for a in args {
                        collect_strings_atom(a, out);
                    }
                }
                | ClRhs::Call { callee, args } => {
                    collect_strings_callee(callee, out);
                    for a in args {
                        collect_strings_atom(a, out);
                    }
                }
                | ClRhs::MakeClosure { .. } | ClRhs::MakeSelfClosure { .. } => {}
            }
            collect_strings_body(tail, out);
        }
        | ClBody::LetJoin { body, tail, .. } => {
            collect_strings_body(body, out);
            collect_strings_body(tail, out);
        }
        | ClBody::Jump { args, .. } => {
            for a in args {
                collect_strings_atom(a, out);
            }
        }
        | ClBody::TailCall { callee, args } => {
            collect_strings_callee(callee, out);
            for a in args {
                collect_strings_atom(a, out);
            }
        }
        | ClBody::Return(a) => collect_strings_atom(a, out),
        | ClBody::IfCmp { lhs, rhs, then_branch, else_branch, .. } => {
            collect_strings_atom(lhs, out);
            collect_strings_atom(rhs, out);
            collect_strings_body(then_branch, out);
            collect_strings_body(else_branch, out);
        }
        | ClBody::Switch { scrut, arms, .. } => {
            collect_strings_atom(scrut, out);
            for arm in arms {
                collect_strings_body(&arm.body, out);
            }
        }
    }
}

fn collect_strings_callee(callee: &ClCallee, out: &mut BTreeMap<String, ()>) {
    match callee {
        | ClCallee::Direct { env, .. } => collect_strings_atom(env, out),
        | ClCallee::Indirect { closure } => collect_strings_atom(closure, out),
    }
}

fn collect_body_metrics(body: &ClBody, metrics: &mut AnfStaticMetrics) {
    match body {
        | ClBody::Let { rhs, tail, .. } => {
            match rhs {
                | ClRhs::MakeClosure { captures, .. } => {
                    metrics.closure_sites += 1;
                    if captures.is_empty() {
                        metrics.static_closure_sites += 1;
                    }
                }
                | ClRhs::MakeSelfClosure { .. } => {
                    metrics.closure_sites += 1;
                }
                | ClRhs::Call { callee, .. } => {
                    metrics.call_sites += 1;
                    match callee {
                        | ClCallee::Direct { .. } => metrics.direct_calls += 1,
                        | ClCallee::Indirect { .. } => metrics.indirect_calls += 1,
                    }
                }
                | _ => {}
            }
            collect_body_metrics(tail, metrics);
        }
        | ClBody::LetJoin { recursive, body, tail, .. } => {
            metrics.join_sites += 1;
            if *recursive {
                metrics.recursive_join_sites += 1;
            }
            collect_body_metrics(body, metrics);
            collect_body_metrics(tail, metrics);
        }
        | ClBody::TailCall { callee, .. } => {
            metrics.call_sites += 1;
            metrics.tail_calls += 1;
            match callee {
                | ClCallee::Direct { .. } => metrics.direct_calls += 1,
                | ClCallee::Indirect { .. } => metrics.indirect_calls += 1,
            }
        }
        | ClBody::IfCmp { then_branch, else_branch, .. } => {
            collect_body_metrics(then_branch, metrics);
            collect_body_metrics(else_branch, metrics);
        }
        | ClBody::Switch { arms, .. } => {
            for arm in arms {
                collect_body_metrics(&arm.body, metrics);
            }
        }
        | ClBody::Jump { .. } | ClBody::Return(_) => {}
    }
}

struct Symbols<'a> {
    fn_ids: Vec<FuncId>,
    fn_sigs: Vec<Signature>,
    static_closures: HashMap<ClFnId, DataId>,
    strings: &'a mut BTreeMap<String, DataId>,
    alloc_slow: FuncId,
    grow_sps: FuncId,
    fail: FuncId,
    write_int: FuncId,
}

impl Symbols<'_> {
    fn static_closure(
        &mut self, module: &mut ObjectModule, func: ClFnId,
    ) -> Result<DataId, AnfEmitError> {
        if let Some(&id) = self.static_closures.get(&func) {
            return Ok(id);
        }
        let id = module.declare_data(
            &format!("zydeco_anf_closure_{}", func.0),
            Linkage::Local,
            false,
            false,
        )?;
        let record = Closure { environment: UNIT_WORD, code: 0 };
        let mut data = DataDescription::new();
        data.define(record.into_words().map(u64::to_le_bytes).as_flattened().into());
        data.set_align(8);
        let code = module.declare_func_in_data(self.fn_ids[func.0 as usize], &mut data);
        data.write_function_addr(ClosureField::Code.offset() as u32, code);
        module.define_data(id, &data)?;
        self.static_closures.insert(func, id);
        Ok(id)
    }
}

#[allow(clippy::too_many_arguments)]
fn emit_process_entry(
    module: &mut ObjectModule, fb_ctx: &mut FunctionBuilderContext,
    ctx: &mut cranelift_codegen::Context, default_cc: CallConv, entry_fn: FuncId,
    result_ty: &CbvType, write_int: FuncId, write_str: Option<FuncId>,
    newline_data: Option<DataId>,
) -> Result<(), AnfEmitError> {
    let sig = simple_sig(default_cc, &[types::I64], &[]);
    let entry_id = module.declare_function(CLIF_ENTRY_SYMBOL, Linkage::Export, &sig)?;
    ctx.clear();
    ctx.func.signature = sig;
    {
        let mut builder = FunctionBuilder::new(&mut ctx.func, fb_ctx);
        let block = builder.create_block();
        builder.append_block_params_for_function_params(block);
        builder.switch_to_block(block);
        let vmctx = builder.block_params(block)[0];
        let unit = builder.ins().iconst(types::I64, UNIT_WORD as i64);
        let fn_ref = module.declare_func_in_func(entry_fn, builder.func);
        let call = builder.ins().call(fn_ref, &[vmctx, unit]);
        let result = builder.inst_results(call)[0];
        if *result_ty == CbvType::Int {
            let wi_ref = module.declare_func_in_func(write_int, builder.func);
            builder.ins().call(wi_ref, &[vmctx, result, unit]);
            let ws_ref = module.declare_func_in_func(write_str.expect("declared"), builder.func);
            let nl_gv = module.declare_data_in_func(newline_data.expect("declared"), builder.func);
            let nl_ptr = builder.ins().symbol_value(types::I64, nl_gv);
            builder.ins().call(ws_ref, &[vmctx, nl_ptr, unit]);
        }
        builder.ins().return_(&[]);
        builder.seal_all_blocks();
        builder.finalize(module.target_config());
    }
    module.define_function(entry_id, ctx)?;
    Ok(())
}

/* ---------------------------- Raw Int Promotion --------------------------- */

struct RawIntPlan {
    vars: HashSet<ClVarId>,
}

impl RawIntPlan {
    fn analyze(func: &ClFunc) -> Self {
        let mut candidates = HashSet::new();
        let mut join_params: HashMap<ClJoinId, Vec<ClVarId>> = HashMap::new();
        Self::collect_candidates(&func.body, &mut candidates, &mut join_params);

        let mut escaping = HashSet::new();
        Self::collect_escaping(&func.body, &mut escaping);
        for v in escaping {
            candidates.remove(&v);
        }

        // Fixpoint: disqualify vars flowing directly into non-raw bindings or join params.
        loop {
            let mut changed = false;
            Self::propagate_non_raw(&func.body, &mut candidates, &join_params, &mut changed);
            if !changed {
                break;
            }
        }
        Self { vars: candidates }
    }

    fn contains(&self, v: ClVarId) -> bool {
        self.vars.contains(&v)
    }

    fn collect_candidates(
        body: &ClBody, candidates: &mut HashSet<ClVarId>,
        join_params: &mut HashMap<ClJoinId, Vec<ClVarId>>,
    ) {
        match body {
            | ClBody::Let { binder, ty, rhs, tail, .. } => {
                if *ty == CbvType::Int
                    && (matches!(rhs, ClRhs::Atom(ClAtom::Int(_) | ClAtom::Var(_)))
                        || matches!(rhs, ClRhs::Prim { op, .. } if *op != CbvPrimOp::WriteInt))
                {
                    candidates.insert(*binder);
                }
                Self::collect_candidates(tail, candidates, join_params);
            }
            | ClBody::LetJoin { join, params, body, tail, .. } => {
                let mut ids = Vec::with_capacity(params.len());
                for p in params {
                    ids.push(p.var);
                    if p.ty == CbvType::Int {
                        candidates.insert(p.var);
                    }
                }
                join_params.insert(*join, ids);
                Self::collect_candidates(body, candidates, join_params);
                Self::collect_candidates(tail, candidates, join_params);
            }
            | ClBody::IfCmp { then_branch, else_branch, .. } => {
                Self::collect_candidates(then_branch, candidates, join_params);
                Self::collect_candidates(else_branch, candidates, join_params);
            }
            | ClBody::Switch { arms, .. } => {
                for arm in arms {
                    Self::collect_candidates(&arm.body, candidates, join_params);
                }
            }
            | ClBody::Jump { .. } | ClBody::TailCall { .. } | ClBody::Return(_) => {}
        }
    }

    fn mark_escape(atom: &ClAtom, out: &mut HashSet<ClVarId>) {
        if let ClAtom::Var(v) = atom {
            out.insert(*v);
        }
    }

    fn collect_escaping(body: &ClBody, out: &mut HashSet<ClVarId>) {
        match body {
            | ClBody::Let { rhs, tail, .. } => {
                match rhs {
                    | ClRhs::Prim { op: CbvPrimOp::WriteInt, args } => {
                        for a in args {
                            Self::mark_escape(a, out);
                        }
                    }
                    | ClRhs::Tuple(elems) => {
                        for a in elems {
                            Self::mark_escape(a, out);
                        }
                    }
                    | ClRhs::Proj { tuple, .. } => Self::mark_escape(tuple, out),
                    | ClRhs::Ctor { payload, .. } => Self::mark_escape(payload, out),
                    | ClRhs::MakeClosure { captures, .. } => out.extend(captures.iter().copied()),
                    | ClRhs::MakeSelfClosure { env_var, .. } => {
                        out.insert(*env_var);
                    }
                    | ClRhs::Call { callee, args } => {
                        Self::collect_callee_escape(callee, out);
                        for a in args {
                            Self::mark_escape(a, out);
                        }
                    }
                    | ClRhs::Atom(_) | ClRhs::Prim { .. } => {}
                }
                Self::collect_escaping(tail, out);
            }
            | ClBody::LetJoin { body, tail, .. } => {
                Self::collect_escaping(body, out);
                Self::collect_escaping(tail, out);
            }
            | ClBody::TailCall { callee, args } => {
                Self::collect_callee_escape(callee, out);
                for a in args {
                    Self::mark_escape(a, out);
                }
            }
            | ClBody::Return(a) => Self::mark_escape(a, out),
            | ClBody::IfCmp { then_branch, else_branch, .. } => {
                Self::collect_escaping(then_branch, out);
                Self::collect_escaping(else_branch, out);
            }
            | ClBody::Switch { scrut, arms, .. } => {
                Self::mark_escape(scrut, out);
                for arm in arms {
                    Self::collect_escaping(&arm.body, out);
                }
            }
            | ClBody::Jump { .. } => {}
        }
    }

    fn collect_callee_escape(callee: &ClCallee, out: &mut HashSet<ClVarId>) {
        match callee {
            | ClCallee::Direct { env, .. } => Self::mark_escape(env, out),
            | ClCallee::Indirect { closure } => Self::mark_escape(closure, out),
        }
    }

    fn propagate_non_raw(
        body: &ClBody, candidates: &mut HashSet<ClVarId>,
        join_params: &HashMap<ClJoinId, Vec<ClVarId>>, changed: &mut bool,
    ) {
        match body {
            | ClBody::Let { binder, rhs, tail, .. } => {
                if let ClRhs::Atom(ClAtom::Var(src)) = rhs
                    && !candidates.contains(binder)
                    && candidates.remove(src)
                {
                    *changed = true;
                }
                Self::propagate_non_raw(tail, candidates, join_params, changed);
            }
            | ClBody::LetJoin { body, tail, .. } => {
                Self::propagate_non_raw(body, candidates, join_params, changed);
                Self::propagate_non_raw(tail, candidates, join_params, changed);
            }
            | ClBody::Jump { join, args } => {
                if let Some(params) = join_params.get(join) {
                    for (&p, a) in params.iter().zip(args) {
                        if let ClAtom::Var(src) = a
                            && !candidates.contains(&p)
                            && candidates.remove(src)
                        {
                            *changed = true;
                        }
                    }
                }
            }
            | ClBody::IfCmp { then_branch, else_branch, .. } => {
                Self::propagate_non_raw(then_branch, candidates, join_params, changed);
                Self::propagate_non_raw(else_branch, candidates, join_params, changed);
            }
            | ClBody::Switch { arms, .. } => {
                for arm in arms {
                    Self::propagate_non_raw(&arm.body, candidates, join_params, changed);
                }
            }
            | ClBody::TailCall { .. } | ClBody::Return(_) => {}
        }
    }
}

/* -------------------------------- Liveness -------------------------------- */

struct Liveness {
    live_at_let: HashMap<u32, HashSet<ClVarId>>,
}

impl Liveness {
    fn analyze(func: &ClFunc) -> Self {
        let mut join_live_in: HashMap<ClJoinId, HashSet<ClVarId>> = HashMap::new();
        loop {
            let mut changed = false;
            let mut dummy = HashMap::new();
            let _ = Self::compute(&func.body, &mut join_live_in, &mut dummy, false, &mut changed);
            if !changed {
                break;
            }
        }
        let mut live_at_let = HashMap::new();
        let mut changed = false;
        let _ = Self::compute(&func.body, &mut join_live_in, &mut live_at_let, true, &mut changed);
        Self { live_at_let }
    }

    fn atom_use(atom: &ClAtom, out: &mut HashSet<ClVarId>) {
        if let ClAtom::Var(v) = atom {
            out.insert(*v);
        }
    }

    fn callee_use(callee: &ClCallee, out: &mut HashSet<ClVarId>) {
        match callee {
            | ClCallee::Direct { env, .. } => Self::atom_use(env, out),
            | ClCallee::Indirect { closure } => Self::atom_use(closure, out),
        }
    }

    fn compute(
        body: &ClBody, join_live: &mut HashMap<ClJoinId, HashSet<ClVarId>>,
        live_at_let: &mut HashMap<u32, HashSet<ClVarId>>, record: bool, changed: &mut bool,
    ) -> HashSet<ClVarId> {
        match body {
            | ClBody::Return(a) => {
                let mut live = HashSet::new();
                Self::atom_use(a, &mut live);
                live
            }
            | ClBody::TailCall { callee, args } => {
                let mut live = HashSet::new();
                Self::callee_use(callee, &mut live);
                for a in args {
                    Self::atom_use(a, &mut live);
                }
                live
            }
            | ClBody::Jump { join, args } => {
                let mut live = join_live.get(join).cloned().unwrap_or_default();
                for a in args {
                    Self::atom_use(a, &mut live);
                }
                live
            }
            | ClBody::Let { id, binder, rhs, tail, .. } => {
                let mut live = Self::compute(tail, join_live, live_at_let, record, changed);
                live.remove(binder);
                if record {
                    live_at_let.insert(*id, live.clone());
                }
                match rhs {
                    | ClRhs::Atom(a)
                    | ClRhs::Proj { tuple: a, .. }
                    | ClRhs::Ctor { payload: a, .. } => Self::atom_use(a, &mut live),
                    | ClRhs::Prim { args, .. } | ClRhs::Tuple(args) => {
                        for a in args {
                            Self::atom_use(a, &mut live);
                        }
                    }
                    | ClRhs::MakeClosure { captures, .. } => {
                        live.extend(captures.iter().copied());
                    }
                    | ClRhs::MakeSelfClosure { env_var, .. } => {
                        live.insert(*env_var);
                    }
                    | ClRhs::Call { callee, args } => {
                        Self::callee_use(callee, &mut live);
                        for a in args {
                            Self::atom_use(a, &mut live);
                        }
                    }
                }
                live
            }
            | ClBody::IfCmp { lhs, rhs, then_branch, else_branch, .. } => {
                let mut live = Self::compute(then_branch, join_live, live_at_let, record, changed);
                live.extend(Self::compute(else_branch, join_live, live_at_let, record, changed));
                Self::atom_use(lhs, &mut live);
                Self::atom_use(rhs, &mut live);
                live
            }
            | ClBody::Switch { scrut, arms, .. } => {
                let mut live = HashSet::new();
                for arm in arms {
                    let mut arm_live =
                        Self::compute(&arm.body, join_live, live_at_let, record, changed);
                    arm_live.remove(&arm.binder);
                    live.extend(arm_live);
                }
                Self::atom_use(scrut, &mut live);
                live
            }
            | ClBody::LetJoin { join, params, body, tail, .. } => {
                let mut body_live = Self::compute(body, join_live, live_at_let, record, changed);
                for p in params {
                    body_live.remove(&p.var);
                }
                let entry = join_live.entry(*join).or_default();
                let before = entry.len();
                entry.extend(body_live);
                if entry.len() != before {
                    *changed = true;
                }
                Self::compute(tail, join_live, live_at_let, record, changed)
            }
        }
    }
}

/* ---------------------------- Function Emitter ---------------------------- */

struct FnEmitter<'m, 's, 't, 'b> {
    module: &'m mut ObjectModule,
    symbols: &'s mut Symbols<'t>,
    builder: FunctionBuilder<'b>,
    vmctx: ClifValue,
    raw_ints: RawIntPlan,
    liveness: Liveness,
    vars: HashMap<ClVarId, Variable>,
    defined: HashSet<ClVarId>,
    join_blocks: HashMap<ClJoinId, (ClifBlock, Vec<ClParam>)>,
    roots_slot: Option<StackSlot>,
    func_refs: HashMap<FuncId, FuncRef>,
    data_gvs: HashMap<DataId, GlobalValue>,
    sig_refs: HashMap<usize, SigRef>,
}

fn emit_func(
    module: &mut ObjectModule, symbols: &mut Symbols<'_>,
    func_ir: &mut cranelift_codegen::ir::Function, fb_ctx: &mut FunctionBuilderContext,
    func: &ClFunc, raw_ints: RawIntPlan, liveness: Liveness,
) -> Result<(), AnfEmitError> {
    let mut builder = FunctionBuilder::new(func_ir, fb_ctx);
    let entry_block = builder.create_block();
    builder.append_block_params_for_function_params(entry_block);
    builder.switch_to_block(entry_block);
    let params = builder.block_params(entry_block).to_vec();
    let vmctx = params[0];
    let env_val = params[1];

    let mut em = FnEmitter {
        module,
        symbols,
        builder,
        vmctx,
        raw_ints,
        liveness,
        vars: HashMap::new(),
        defined: HashSet::new(),
        join_blocks: HashMap::new(),
        roots_slot: None,
        func_refs: HashMap::new(),
        data_gvs: HashMap::new(),
        sig_refs: HashMap::new(),
    };

    if let Some(ev) = func.env_var {
        em.def_var_i64(ev, env_val);
    }
    for (idx, p) in func.params.iter().enumerate() {
        em.def_var_i64(p.var, params[2 + idx]);
    }
    em.emit_body(&func.body)?;
    let target_config = em.module.target_config();
    em.builder.seal_all_blocks();
    em.builder.finalize(target_config);
    Ok(())
}

impl FnEmitter<'_, '_, '_, '_> {
    fn def_var_i64(&mut self, id: ClVarId, val: ClifValue) {
        let var = *self.vars.entry(id).or_insert_with(|| self.builder.declare_var(types::I64));
        self.builder.def_var(var, val);
        self.defined.insert(id);
    }

    fn use_var_i64(&mut self, id: ClVarId) -> ClifValue {
        let var = self.vars[&id];
        self.builder.use_var(var)
    }

    fn func_ref(&mut self, id: FuncId) -> FuncRef {
        if let Some(&fref) = self.func_refs.get(&id) {
            return fref;
        }
        let fref = self.module.declare_func_in_func(id, self.builder.func);
        self.func_refs.insert(id, fref);
        fref
    }

    fn data_addr(&mut self, id: DataId) -> ClifValue {
        let gv = self
            .data_gvs
            .entry(id)
            .or_insert_with(|| self.module.declare_data_in_func(id, self.builder.func));
        self.builder.ins().symbol_value(types::I64, *gv)
    }

    fn tail_sig_ref(&mut self, arity: usize) -> SigRef {
        if let Some(&sig_ref) = self.sig_refs.get(&arity) {
            return sig_ref;
        }
        let sig = tail_fn_sig(arity);
        let sig_ref = self.builder.import_signature(sig);
        self.sig_refs.insert(arity, sig_ref);
        sig_ref
    }

    fn emit_fail(&mut self, failure: RuntimeFailure) {
        let fail_ref = self.func_ref(self.symbols.fail);
        let code = self.builder.ins().iconst(types::I32, i64::from(failure.code()));
        self.builder.ins().call(fail_ref, &[code]);
        let trap = TrapCode::user(1).expect("valid trap code");
        self.builder.ins().trap(trap);
    }

    fn encode_int(&mut self, raw: ClifValue) -> ClifValue {
        let shifted = self.builder.ins().ishl_imm_u(raw, 1);
        self.builder.ins().bor_imm_u(shifted, 1)
    }

    fn decode_int(&mut self, word: ClifValue) -> ClifValue {
        self.builder.ins().sshr_imm_u(word, 1)
    }

    fn wrap_int63(&mut self, val: ClifValue) -> ClifValue {
        let shifted = self.builder.ins().ishl_imm_u(val, 1);
        self.builder.ins().sshr_imm_u(shifted, 1)
    }

    fn emit_atom_word(&mut self, atom: &ClAtom) -> Result<ClifValue, AnfEmitError> {
        Ok(match atom {
            | ClAtom::Unit => self.builder.ins().iconst(types::I64, UNIT_WORD as i64),
            | ClAtom::Int(n) => {
                let word = RuntimeWord::signed(*n).ok_or(WordError::IntegerRange)?;
                self.builder.ins().iconst(types::I64, word as i64)
            }
            | ClAtom::String(s) => {
                let id = self.symbols.strings[s];
                self.data_addr(id)
            }
            | ClAtom::Var(v) => {
                let val = self.use_var_i64(*v);
                if self.raw_ints.contains(*v) { self.encode_int(val) } else { val }
            }
        })
    }

    fn emit_atom_raw_int(&mut self, atom: &ClAtom) -> Result<ClifValue, AnfEmitError> {
        Ok(match atom {
            | ClAtom::Int(n) => {
                if RuntimeWord::signed(*n).is_none() {
                    return Err(WordError::IntegerRange.into());
                }
                self.builder.ins().iconst(types::I64, *n)
            }
            | ClAtom::Var(v) => {
                let val = self.use_var_i64(*v);
                if self.raw_ints.contains(*v) { val } else { self.decode_int(val) }
            }
            | _ => unreachable!("expected Int atom"),
        })
    }

    fn live_gc_vars(&self, let_id: u32, extra: &[ClVarId]) -> Vec<ClVarId> {
        let mut set: HashSet<ClVarId> = self
            .liveness
            .live_at_let
            .get(&let_id)
            .into_iter()
            .flatten()
            .copied()
            .filter(|v| self.defined.contains(v) && !self.raw_ints.contains(*v))
            .collect();
        for &v in extra {
            if self.defined.contains(&v) && !self.raw_ints.contains(v) {
                set.insert(v);
            }
        }
        let mut out: Vec<ClVarId> = set.into_iter().collect();
        out.sort_unstable();
        out
    }

    fn ensure_roots_slot(&mut self, count: usize) -> StackSlot {
        let needed = u32::try_from(count * 8).expect("GC root frame overflow");
        match self.roots_slot {
            | Some(slot) => {
                if self.builder.func.sized_stack_slots[slot].size < needed {
                    self.builder.func.sized_stack_slots[slot].size = needed;
                }
                slot
            }
            | None => {
                let slot = self.builder.create_sized_stack_slot(StackSlotData::new(
                    StackSlotKind::ExplicitSlot,
                    needed,
                    3,
                ));
                self.roots_slot = Some(slot);
                slot
            }
        }
    }

    fn emit_alloc(&mut self, let_id: u32, size_words: usize, extra_roots: &[ClVarId]) -> ClifValue {
        let total_bytes = (BLOCK_HEADER_BYTES + size_words * 8) as i64;
        let bump_ptr = self.builder.ins().load(
            types::I64,
            MemFlagsData::trusted(),
            self.vmctx,
            VMCTX_ALLOC_PTR,
        );
        let limit = self.builder.ins().load(
            types::I64,
            MemFlagsData::trusted(),
            self.vmctx,
            VMCTX_ALLOC_LIMIT,
        );
        let avail = self.builder.ins().isub(limit, bump_ptr);
        let has_room =
            self.builder.ins().icmp_imm_s(IntCC::UnsignedGreaterThanOrEqual, avail, total_bytes);

        let live_vars = self.live_gc_vars(let_id, extra_roots);
        let fast_block = self.builder.create_block();
        let slow_block = self.builder.create_block();
        let merge_block = self.builder.create_block();
        self.builder.append_block_param(merge_block, types::I64);
        for _ in &live_vars {
            self.builder.append_block_param(merge_block, types::I64);
        }
        self.builder.set_cold_block(slow_block);
        self.builder.ins().brif(has_room, fast_block, &[], slow_block, &[]);

        // Fast path: bump pointer write header and advance.
        self.builder.switch_to_block(fast_block);
        let header = self
            .builder
            .ins()
            .iconst(types::I64, encode_block_header(size_words, ALLOC_KIND_SCANNED) as i64);
        self.builder.ins().store(MemFlagsData::trusted(), header, bump_ptr, 0);
        let next_ptr = self.builder.ins().iadd_imm_s(bump_ptr, total_bytes);
        self.builder.ins().store(MemFlagsData::trusted(), next_ptr, self.vmctx, VMCTX_ALLOC_PTR);
        let payload = self.builder.ins().iadd_imm_s(bump_ptr, BLOCK_HEADER_BYTES as i64);
        let mut fast_args = Vec::with_capacity(1 + live_vars.len());
        fast_args.push(BlockArg::Value(payload));
        for &v in &live_vars {
            fast_args.push(BlockArg::Value(self.use_var_i64(v)));
        }
        self.builder.ins().jump(merge_block, &fast_args);

        // Slow path: spill active-frame live roots to a Cranelift `StackSlot`.
        self.builder.switch_to_block(slow_block);
        let (roots_ptr, roots_len) = if live_vars.is_empty() {
            (self.builder.ins().iconst(types::I64, 0), self.builder.ins().iconst(types::I64, 0))
        } else {
            let slot = self.ensure_roots_slot(live_vars.len());
            let ptr = self.builder.ins().stack_addr(types::I64, slot, 0);
            for (idx, &v) in live_vars.iter().enumerate() {
                let val = self.use_var_i64(v);
                self.builder.ins().store(MemFlagsData::trusted(), val, ptr, (idx * 8) as i32);
            }
            let len = self.builder.ins().iconst(types::I64, live_vars.len() as i64);
            (ptr, len)
        };
        let alloc_ref = self.func_ref(self.symbols.alloc_slow);
        let words_val = self.builder.ins().iconst(types::I64, size_words as i64);
        let kind_val = self.builder.ins().iconst(types::I64, ALLOC_KIND_SCANNED as i64);
        let call = self
            .builder
            .ins()
            .call(alloc_ref, &[self.vmctx, words_val, kind_val, roots_ptr, roots_len]);
        let slow_payload = self.builder.inst_results(call)[0];
        let mut slow_args = Vec::with_capacity(1 + live_vars.len());
        slow_args.push(BlockArg::Value(slow_payload));
        for idx in 0..live_vars.len() {
            let reloaded = self.builder.ins().load(
                types::I64,
                MemFlagsData::trusted(),
                roots_ptr,
                (idx * 8) as i32,
            );
            slow_args.push(BlockArg::Value(reloaded));
        }
        self.builder.ins().jump(merge_block, &slow_args);

        self.builder.switch_to_block(merge_block);
        let merged = self.builder.block_params(merge_block).to_vec();
        for (&v, &val) in live_vars.iter().zip(&merged[1..]) {
            self.def_var_i64(v, val);
        }
        merged[0]
    }

    fn emit_alloc_with_temp(
        &mut self, let_id: u32, size_words: usize, extra_roots: &[ClVarId], temp_word: ClifValue,
    ) -> (ClifValue, ClifValue) {
        let total_bytes = (BLOCK_HEADER_BYTES + size_words * 8) as i64;
        let bump_ptr = self.builder.ins().load(
            types::I64,
            MemFlagsData::trusted(),
            self.vmctx,
            VMCTX_ALLOC_PTR,
        );
        let limit = self.builder.ins().load(
            types::I64,
            MemFlagsData::trusted(),
            self.vmctx,
            VMCTX_ALLOC_LIMIT,
        );
        let avail = self.builder.ins().isub(limit, bump_ptr);
        let has_room =
            self.builder.ins().icmp_imm_s(IntCC::UnsignedGreaterThanOrEqual, avail, total_bytes);

        let live_vars = self.live_gc_vars(let_id, extra_roots);
        let fast_block = self.builder.create_block();
        let slow_block = self.builder.create_block();
        let merge_block = self.builder.create_block();
        self.builder.append_block_param(merge_block, types::I64); // new payload
        self.builder.append_block_param(merge_block, types::I64); // relocated temp
        for _ in &live_vars {
            self.builder.append_block_param(merge_block, types::I64);
        }
        self.builder.set_cold_block(slow_block);
        self.builder.ins().brif(has_room, fast_block, &[], slow_block, &[]);

        self.builder.switch_to_block(fast_block);
        let header = self
            .builder
            .ins()
            .iconst(types::I64, encode_block_header(size_words, ALLOC_KIND_SCANNED) as i64);
        self.builder.ins().store(MemFlagsData::trusted(), header, bump_ptr, 0);
        let next_ptr = self.builder.ins().iadd_imm_s(bump_ptr, total_bytes);
        self.builder.ins().store(MemFlagsData::trusted(), next_ptr, self.vmctx, VMCTX_ALLOC_PTR);
        let payload = self.builder.ins().iadd_imm_s(bump_ptr, BLOCK_HEADER_BYTES as i64);
        let mut fast_args = Vec::with_capacity(2 + live_vars.len());
        fast_args.push(BlockArg::Value(payload));
        fast_args.push(BlockArg::Value(temp_word));
        for &v in &live_vars {
            fast_args.push(BlockArg::Value(self.use_var_i64(v)));
        }
        self.builder.ins().jump(merge_block, &fast_args);

        self.builder.switch_to_block(slow_block);
        let total_roots = 1 + live_vars.len();
        let slot = self.ensure_roots_slot(total_roots);
        let ptr = self.builder.ins().stack_addr(types::I64, slot, 0);
        self.builder.ins().store(MemFlagsData::trusted(), temp_word, ptr, 0);
        for (idx, &v) in live_vars.iter().enumerate() {
            let val = self.use_var_i64(v);
            self.builder.ins().store(MemFlagsData::trusted(), val, ptr, ((idx + 1) * 8) as i32);
        }
        let len = self.builder.ins().iconst(types::I64, total_roots as i64);
        let alloc_ref = self.func_ref(self.symbols.alloc_slow);
        let words_val = self.builder.ins().iconst(types::I64, size_words as i64);
        let kind_val = self.builder.ins().iconst(types::I64, ALLOC_KIND_SCANNED as i64);
        let call = self.builder.ins().call(alloc_ref, &[self.vmctx, words_val, kind_val, ptr, len]);
        let slow_payload = self.builder.inst_results(call)[0];
        let mut slow_args = Vec::with_capacity(2 + live_vars.len());
        slow_args.push(BlockArg::Value(slow_payload));
        for idx in 0..total_roots {
            let reloaded =
                self.builder.ins().load(types::I64, MemFlagsData::trusted(), ptr, (idx * 8) as i32);
            slow_args.push(BlockArg::Value(reloaded));
        }
        self.builder.ins().jump(merge_block, &slow_args);

        self.builder.switch_to_block(merge_block);
        let merged = self.builder.block_params(merge_block).to_vec();
        for (&v, &val) in live_vars.iter().zip(&merged[2..]) {
            self.def_var_i64(v, val);
        }
        (merged[0], merged[1])
    }

    fn push_sps_roots(&mut self, live_vars: &[ClVarId]) {
        if live_vars.is_empty() {
            return;
        }
        let needed_bytes = (live_vars.len() * 8) as i64;
        let sp =
            self.builder.ins().load(types::I64, MemFlagsData::trusted(), self.vmctx, VMCTX_SPS_SP);
        let limit = self.builder.ins().load(
            types::I64,
            MemFlagsData::trusted(),
            self.vmctx,
            VMCTX_SPS_LIMIT,
        );
        let avail = self.builder.ins().isub(limit, sp);
        let has_room =
            self.builder.ins().icmp_imm_s(IntCC::UnsignedGreaterThanOrEqual, avail, needed_bytes);

        let fast_block = self.builder.create_block();
        let slow_block = self.builder.create_block();
        let merge_block = self.builder.create_block();
        self.builder.append_block_param(merge_block, types::I64);
        self.builder.set_cold_block(slow_block);
        self.builder.ins().brif(has_room, fast_block, &[], slow_block, &[]);

        self.builder.switch_to_block(fast_block);
        self.builder.ins().jump(merge_block, &[BlockArg::Value(sp)]);

        self.builder.switch_to_block(slow_block);
        let grow_ref = self.func_ref(self.symbols.grow_sps);
        let needed = self.builder.ins().iconst(types::I64, live_vars.len() as i64);
        let call = self.builder.ins().call(grow_ref, &[self.vmctx, sp, needed]);
        let new_sp = self.builder.inst_results(call)[0];
        self.builder.ins().jump(merge_block, &[BlockArg::Value(new_sp)]);

        self.builder.switch_to_block(merge_block);
        let cur_sp = self.builder.block_params(merge_block)[0];
        for (idx, &v) in live_vars.iter().enumerate() {
            let val = self.use_var_i64(v);
            self.builder.ins().store(MemFlagsData::trusted(), val, cur_sp, (idx * 8) as i32);
        }
        let next_sp = self.builder.ins().iadd_imm_s(cur_sp, needed_bytes);
        self.builder.ins().store(MemFlagsData::trusted(), next_sp, self.vmctx, VMCTX_SPS_SP);
    }

    fn pop_sps_roots(&mut self, live_vars: &[ClVarId]) {
        if live_vars.is_empty() {
            return;
        }
        let sp =
            self.builder.ins().load(types::I64, MemFlagsData::trusted(), self.vmctx, VMCTX_SPS_SP);
        let base_sp = self.builder.ins().iadd_imm_s(sp, -((live_vars.len() * 8) as i64));
        for (idx, &v) in live_vars.iter().enumerate() {
            let reloaded = self.builder.ins().load(
                types::I64,
                MemFlagsData::trusted(),
                base_sp,
                (idx * 8) as i32,
            );
            self.def_var_i64(v, reloaded);
        }
        self.builder.ins().store(MemFlagsData::trusted(), base_sp, self.vmctx, VMCTX_SPS_SP);
    }

    fn emit_prim(
        &mut self, op: CbvPrimOp, args: &[ClAtom], produce_raw: bool,
    ) -> Result<ClifValue, AnfEmitError> {
        if op == CbvPrimOp::WriteInt {
            let word = self.emit_atom_word(&args[0])?;
            let unit = self.builder.ins().iconst(types::I64, UNIT_WORD as i64);
            let wi_ref = self.func_ref(self.symbols.write_int);
            self.builder.ins().call(wi_ref, &[self.vmctx, word, unit]);
            return Ok(unit);
        }
        let lhs = self.emit_atom_raw_int(&args[0])?;
        let rhs = self.emit_atom_raw_int(&args[1])?;
        let raw = match op {
            | CbvPrimOp::Add => {
                let v = self.builder.ins().iadd(lhs, rhs);
                self.wrap_int63(v)
            }
            | CbvPrimOp::Sub => {
                let v = self.builder.ins().isub(lhs, rhs);
                self.wrap_int63(v)
            }
            | CbvPrimOp::Mul => {
                let v = self.builder.ins().imul(lhs, rhs);
                self.wrap_int63(v)
            }
            | CbvPrimOp::Div | CbvPrimOp::Mod => {
                let is_rem = op == CbvPrimOp::Mod;
                let is_zero = self.builder.ins().icmp_imm_s(IntCC::Equal, rhs, 0);
                let fail_zero = self.builder.create_block();
                let ok_zero = self.builder.create_block();
                self.builder.set_cold_block(fail_zero);
                self.builder.ins().brif(is_zero, fail_zero, &[], ok_zero, &[]);
                self.builder.switch_to_block(fail_zero);
                self.emit_fail(if is_rem {
                    RuntimeFailure::IntegerRemainderByZero
                } else {
                    RuntimeFailure::IntegerDivisionByZero
                });
                self.builder.switch_to_block(ok_zero);
                if is_rem {
                    self.builder.ins().srem(lhs, rhs)
                } else {
                    let is_min =
                        self.builder.ins().icmp_imm_s(IntCC::Equal, lhs, RuntimeWord::SIGNED_MIN);
                    let is_neg1 = self.builder.ins().icmp_imm_s(IntCC::Equal, rhs, -1);
                    let overflows = self.builder.ins().band(is_min, is_neg1);
                    let fail_ovf = self.builder.create_block();
                    let ok_ovf = self.builder.create_block();
                    self.builder.set_cold_block(fail_ovf);
                    self.builder.ins().brif(overflows, fail_ovf, &[], ok_ovf, &[]);
                    self.builder.switch_to_block(fail_ovf);
                    self.emit_fail(RuntimeFailure::IntegerRange);
                    self.builder.switch_to_block(ok_ovf);
                    let q = self.builder.ins().sdiv(lhs, rhs);
                    self.wrap_int63(q)
                }
            }
            | _ => {
                let cmp = op.as_cmp().expect("comparison op");
                let cond = self.builder.ins().icmp(cmp_to_cc(cmp), lhs, rhs);
                self.builder.ins().uextend(types::I64, cond)
            }
        };
        Ok(if produce_raw { raw } else { self.encode_int(raw) })
    }

    fn emit_call_args(
        &mut self, callee: &ClCallee, args: &[ClAtom],
    ) -> Result<
        (Option<(FuncRef, Vec<ClifValue>)>, Option<(SigRef, ClifValue, Vec<ClifValue>)>),
        AnfEmitError,
    > {
        match callee {
            | ClCallee::Direct { func, env } => {
                let env_w = self.emit_atom_word(env)?;
                let mut call_args = Vec::with_capacity(2 + args.len());
                call_args.push(self.vmctx);
                call_args.push(env_w);
                for a in args {
                    call_args.push(self.emit_atom_word(a)?);
                }
                let fref = self.func_ref(self.symbols.fn_ids[func.0 as usize]);
                Ok((Some((fref, call_args)), None))
            }
            | ClCallee::Indirect { closure } => {
                let cl_ptr = self.emit_atom_word(closure)?;
                let env_w = self.builder.ins().load(
                    types::I64,
                    MemFlagsData::trusted(),
                    cl_ptr,
                    ClosureField::Environment.offset() as i32,
                );
                let code_w = self.builder.ins().load(
                    types::I64,
                    MemFlagsData::trusted(),
                    cl_ptr,
                    ClosureField::Code.offset() as i32,
                );
                let mut call_args = Vec::with_capacity(2 + args.len());
                call_args.push(self.vmctx);
                call_args.push(env_w);
                for a in args {
                    call_args.push(self.emit_atom_word(a)?);
                }
                let sig_ref = self.tail_sig_ref(args.len());
                Ok((None, Some((sig_ref, code_w, call_args))))
            }
        }
    }

    fn emit_let_rhs(
        &mut self, let_id: u32, binder: ClVarId, rhs: &ClRhs,
    ) -> Result<ClifValue, AnfEmitError> {
        match rhs {
            | ClRhs::Atom(a) => {
                if self.raw_ints.contains(binder) {
                    self.emit_atom_raw_int(a)
                } else {
                    self.emit_atom_word(a)
                }
            }
            | ClRhs::Prim { op, args } => self.emit_prim(*op, args, self.raw_ints.contains(binder)),
            | ClRhs::Tuple(elems) => {
                if elems.is_empty() {
                    return Ok(self.builder.ins().iconst(types::I64, UNIT_WORD as i64));
                }
                let extra: Vec<ClVarId> = elems
                    .iter()
                    .filter_map(|a| if let ClAtom::Var(v) = a { Some(*v) } else { None })
                    .collect();
                let ptr = self.emit_alloc(let_id, elems.len(), &extra);
                for (idx, elem) in elems.iter().enumerate() {
                    let word = self.emit_atom_word(elem)?;
                    self.builder.ins().store(MemFlagsData::trusted(), word, ptr, (idx * 8) as i32);
                }
                Ok(ptr)
            }
            | ClRhs::Proj { tuple, index } => {
                let ptr = self.emit_atom_word(tuple)?;
                let loaded = self.builder.ins().load(
                    types::I64,
                    MemFlagsData::trusted(),
                    ptr,
                    (*index * 8) as i32,
                );
                Ok(loaded)
            }
            | ClRhs::Ctor { ctor_idx, payload, .. } => {
                if matches!(payload, ClAtom::Unit) {
                    let imm = RuntimeWord::index(*ctor_idx)? as i64;
                    return Ok(self.builder.ins().iconst(types::I64, imm));
                }
                let extra: Vec<ClVarId> =
                    if let ClAtom::Var(v) = payload { vec![*v] } else { Vec::new() };
                let ptr = self.emit_alloc(let_id, 2, &extra);
                let tag = self
                    .builder
                    .ins()
                    .iconst(types::I64, RuntimeWord::heap_ctor_tag(*ctor_idx, false)? as i64);
                let word = self.emit_atom_word(payload)?;
                self.builder.ins().store(MemFlagsData::trusted(), tag, ptr, 0);
                self.builder.ins().store(MemFlagsData::trusted(), word, ptr, 8);
                Ok(ptr)
            }
            | ClRhs::MakeClosure { func, captures } => match captures.as_slice() {
                | [] => {
                    let data_id = self.symbols.static_closure(self.module, *func)?;
                    Ok(self.data_addr(data_id))
                }
                | [single] => {
                    let ptr = self.emit_alloc(let_id, Closure::<u64>::WORDS, &[*single]);
                    let env_w = self.emit_atom_word(&ClAtom::Var(*single))?;
                    let fref = self.func_ref(self.symbols.fn_ids[func.0 as usize]);
                    let code_w = self.builder.ins().func_addr(types::I64, fref);
                    self.builder.ins().store(
                        MemFlagsData::trusted(),
                        env_w,
                        ptr,
                        ClosureField::Environment.offset() as i32,
                    );
                    self.builder.ins().store(
                        MemFlagsData::trusted(),
                        code_w,
                        ptr,
                        ClosureField::Code.offset() as i32,
                    );
                    Ok(ptr)
                }
                | many => {
                    let env_ptr = self.emit_alloc(let_id, many.len(), many);
                    for (idx, &cv) in many.iter().enumerate() {
                        let word = self.emit_atom_word(&ClAtom::Var(cv))?;
                        self.builder.ins().store(
                            MemFlagsData::trusted(),
                            word,
                            env_ptr,
                            (idx * 8) as i32,
                        );
                    }
                    let (cl_ptr, reloc_env) =
                        self.emit_alloc_with_temp(let_id, Closure::<u64>::WORDS, &[], env_ptr);
                    let fref = self.func_ref(self.symbols.fn_ids[func.0 as usize]);
                    let code_w = self.builder.ins().func_addr(types::I64, fref);
                    self.builder.ins().store(
                        MemFlagsData::trusted(),
                        reloc_env,
                        cl_ptr,
                        ClosureField::Environment.offset() as i32,
                    );
                    self.builder.ins().store(
                        MemFlagsData::trusted(),
                        code_w,
                        cl_ptr,
                        ClosureField::Code.offset() as i32,
                    );
                    Ok(cl_ptr)
                }
            },
            | ClRhs::MakeSelfClosure { func, env_var } => {
                let ptr = self.emit_alloc(let_id, Closure::<u64>::WORDS, &[*env_var]);
                let env_w = self.emit_atom_word(&ClAtom::Var(*env_var))?;
                let fref = self.func_ref(self.symbols.fn_ids[func.0 as usize]);
                let code_w = self.builder.ins().func_addr(types::I64, fref);
                self.builder.ins().store(
                    MemFlagsData::trusted(),
                    env_w,
                    ptr,
                    ClosureField::Environment.offset() as i32,
                );
                self.builder.ins().store(
                    MemFlagsData::trusted(),
                    code_w,
                    ptr,
                    ClosureField::Code.offset() as i32,
                );
                Ok(ptr)
            }
            | ClRhs::Call { callee, args } => {
                let live_roots = self.live_gc_vars(let_id, &[]);
                self.push_sps_roots(&live_roots);
                let (direct, indirect) = self.emit_call_args(callee, args)?;
                let res = match (direct, indirect) {
                    | (Some((fref, call_args)), None) => {
                        let call = self.builder.ins().call(fref, &call_args);
                        self.builder.inst_results(call)[0]
                    }
                    | (None, Some((sig_ref, code_w, call_args))) => {
                        let call = self.builder.ins().call_indirect(sig_ref, code_w, &call_args);
                        self.builder.inst_results(call)[0]
                    }
                    | _ => unreachable!(),
                };
                self.pop_sps_roots(&live_roots);
                Ok(res)
            }
        }
    }

    fn emit_body(&mut self, body: &ClBody) -> Result<(), AnfEmitError> {
        zydeco_foundation::stack::maybe_grow(|| match body {
            | ClBody::Let { id, binder, rhs, tail, .. } => {
                let val = self.emit_let_rhs(*id, *binder, rhs)?;
                self.def_var_i64(*binder, val);
                self.emit_body(tail)
            }
            | ClBody::LetJoin { join, recursive, params, body: jbody, tail } => {
                let jblock = self.builder.create_block();
                for _ in params {
                    self.builder.append_block_param(jblock, types::I64);
                }
                let saved_defined = self.defined.clone();
                self.join_blocks.insert(*join, (jblock, params.clone()));
                self.emit_body(tail)?;
                if !*recursive {
                    self.join_blocks.remove(join);
                }
                self.defined = saved_defined;
                self.builder.switch_to_block(jblock);
                let block_params = self.builder.block_params(jblock).to_vec();
                for (p, val) in params.iter().zip(block_params) {
                    self.def_var_i64(p.var, val);
                }
                self.emit_body(jbody)?;
                if *recursive {
                    self.join_blocks.remove(join);
                }
                Ok(())
            }
            | ClBody::Jump { join, args } => {
                let (jblock, params) = self.join_blocks[join].clone();
                let mut block_args = Vec::with_capacity(args.len());
                for (p, a) in params.iter().zip(args) {
                    let val = if self.raw_ints.contains(p.var) {
                        self.emit_atom_raw_int(a)?
                    } else {
                        self.emit_atom_word(a)?
                    };
                    block_args.push(BlockArg::Value(val));
                }
                self.builder.ins().jump(jblock, &block_args);
                Ok(())
            }
            | ClBody::TailCall { callee, args } => {
                let (direct, indirect) = self.emit_call_args(callee, args)?;
                match (direct, indirect) {
                    | (Some((fref, call_args)), None) => {
                        self.builder.ins().return_call(fref, &call_args);
                    }
                    | (None, Some((sig_ref, code_w, call_args))) => {
                        self.builder.ins().return_call_indirect(sig_ref, code_w, &call_args);
                    }
                    | _ => unreachable!(),
                }
                Ok(())
            }
            | ClBody::Return(a) => {
                let word = self.emit_atom_word(a)?;
                self.builder.ins().return_(&[word]);
                Ok(())
            }
            | ClBody::IfCmp { op, lhs, rhs, then_branch, else_branch } => {
                let l = self.emit_atom_raw_int(lhs)?;
                let r = self.emit_atom_raw_int(rhs)?;
                let cond = self.builder.ins().icmp(cmp_to_cc(*op), l, r);
                let then_b = self.builder.create_block();
                let else_b = self.builder.create_block();
                self.builder.ins().brif(cond, then_b, &[], else_b, &[]);
                let saved = self.defined.clone();
                self.builder.switch_to_block(then_b);
                self.emit_body(then_branch)?;
                self.defined = saved;
                self.builder.switch_to_block(else_b);
                self.emit_body(else_branch)
            }
            | ClBody::Switch { scrut, arms, .. } => {
                let scrut_w = self.emit_atom_word(scrut)?;
                let (tag, payload) = self.decode_ctor(scrut_w);
                let fail_b = self.builder.create_block();
                self.builder.set_cold_block(fail_b);
                let mut switch = Switch::new();
                let mut arm_blocks = Vec::with_capacity(arms.len());
                let mut seen = HashSet::new();
                for arm in arms {
                    if seen.insert(arm.ctor_idx) {
                        let b = self.builder.create_block();
                        switch.set_entry(arm.ctor_idx as u128, b);
                        arm_blocks.push((b, arm));
                    }
                }
                switch.emit(&mut self.builder, tag, fail_b);

                self.builder.switch_to_block(fail_b);
                self.emit_fail(RuntimeFailure::PatternMatch);

                let saved = self.defined.clone();
                for (b, arm) in arm_blocks {
                    self.defined = saved.clone();
                    self.builder.switch_to_block(b);
                    self.def_var_i64(arm.binder, payload);
                    self.emit_body(&arm.body)?;
                }
                Ok(())
            }
        })
    }

    fn decode_ctor(&mut self, scrut: ClifValue) -> (ClifValue, ClifValue) {
        let low_bit = self.builder.ins().band_imm_s(scrut, 1);
        let is_imm = self.builder.ins().icmp_imm_s(IntCC::NotEqual, low_bit, 0);
        let imm_b = self.builder.create_block();
        let heap_b = self.builder.create_block();
        let merge_b = self.builder.create_block();
        self.builder.append_block_param(merge_b, types::I64);
        self.builder.append_block_param(merge_b, types::I64);
        self.builder.ins().brif(is_imm, imm_b, &[], heap_b, &[]);

        self.builder.switch_to_block(imm_b);
        let imm_tag = self.builder.ins().ushr_imm_u(scrut, 1);
        let unit = self.builder.ins().iconst(types::I64, UNIT_WORD as i64);
        self.builder.ins().jump(merge_b, &[BlockArg::Value(imm_tag), BlockArg::Value(unit)]);

        self.builder.switch_to_block(heap_b);
        let hdr_tag = self.builder.ins().load(types::I64, MemFlagsData::trusted(), scrut, 0);
        let h_tag = self.builder.ins().ushr_imm_u(hdr_tag, 2);
        let h_payload = self.builder.ins().load(types::I64, MemFlagsData::trusted(), scrut, 8);
        self.builder.ins().jump(merge_b, &[BlockArg::Value(h_tag), BlockArg::Value(h_payload)]);

        self.builder.switch_to_block(merge_b);
        let params = self.builder.block_params(merge_b);
        (params[0], params[1])
    }
}

fn cmp_to_cc(cmp: CbvCmpOp) -> IntCC {
    match cmp {
        | CbvCmpOp::Eq => IntCC::Equal,
        | CbvCmpOp::Ne => IntCC::NotEqual,
        | CbvCmpOp::Lt => IntCC::SignedLessThan,
        | CbvCmpOp::Le => IntCC::SignedLessThanOrEqual,
        | CbvCmpOp::Gt => IntCC::SignedGreaterThan,
        | CbvCmpOp::Ge => IntCC::SignedGreaterThanOrEqual,
    }
}
