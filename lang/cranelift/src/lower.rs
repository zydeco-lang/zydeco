use crate::EmitError;
use crate::externs;
use crate::liveness::CaseLiveness;
use crate::module::{DeclaredSymbols, UNIT_WORD};
use crate::plan::{Case, ClosedLabelAbi, ClosedParamAbi, ModulePlan};
use crate::raw_scalars::{
    RawScalarPlan, peel_leading_let_args, peel_local_cocase_arms, raw_clif_type,
};
use crate::scalar;
use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{
    Block as ClifBlock, BlockArg, FuncRef, Function, GlobalValue, InstBuilder, MemFlagsData,
    SigRef, StackSlot, StackSlotData, StackSlotKind, TrapCode, Value as ClifValue, types,
};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext, Switch, Variable};
use cranelift_module::{DataId, FuncId, Module};
use cranelift_object::ObjectModule;
use std::collections::{HashMap, HashSet};
use std::ops::Range;
use zydeco_abi::RuntimeFailure;
use zydeco_machine::clif::{
    ALLOC_KIND_OPAQUE, ALLOC_KIND_SCANNED, BLOCK_HEADER_BYTES, VMCTX_ALLOC_LIMIT, VMCTX_ALLOC_PTR,
    VMCTX_SPS_LIMIT, VMCTX_SPS_SP, encode_block_header,
};
use zydeco_machine::closure::ClosureField;
use zydeco_machine::word::RuntimeWord;
use zydeco_stackir::low::RepresentationStrategy;
use zydeco_stackir::low::layout::StackWord;
use zydeco_stackir::low::syntax::{
    self as sps, CompuId, Computation, DefId, SpsLowArena, Stack, StackId, VPatId, Value, ValueExt,
    ValueId, ValuePattern,
};
use zydeco_syntax::scalar::ScalarType;
use zydeco_syntax::{IntegerType, Literal};

#[derive(Clone, Debug)]
pub(crate) enum EvalValue {
    Word(ClifValue),
    Unboxed(Vec<ClifValue>),
}

#[derive(Clone)]
struct LocalArmTarget {
    block: ClifBlock,
    peeled: Vec<Option<ScalarType>>,
    reached: bool,
}

#[derive(Clone)]
struct LocalLabelTarget {
    block: ClifBlock,
    peeled: Vec<Option<ScalarType>>,
    reached: bool,
    cocase_arms: HashMap<usize, LocalArmTarget>,
}

struct CoCaseArmSpec {
    dtor_idx: usize,
    block: ClifBlock,
    pats: Vec<VPatId>,
    peeled_tys: Vec<Option<ScalarType>>,
    inner_body: CompuId,
}

pub(crate) struct CaseEmitter<'a, 'b> {
    pub(crate) arena: &'a SpsLowArena,
    pub(crate) plan: &'a ModulePlan<'a>,
    pub(crate) symbols: &'a mut DeclaredSymbols,
    pub(crate) module: &'a mut ObjectModule,
    pub(crate) builder: FunctionBuilder<'b>,
    liveness: CaseLiveness,
    pub(crate) raw_scalars: RawScalarPlan,
    pub(crate) vmctx: ClifValue,
    sps_sp: Variable,
    // The immediate tag dominates this case. Only the payload needs a movable binding.
    constructor_tag: Option<ClifValue>,
    current_compu: CompuId,
    def_vars: HashMap<DefId, Vec<Variable>>,
    defined_defs: HashSet<DefId>,
    pub(crate) temp_vars: Vec<Variable>,
    local_labels: HashMap<DefId, LocalLabelTarget>,
    roots_slot: Option<StackSlot>,
    func_refs: HashMap<FuncId, FuncRef>,
    data_gvs: HashMap<DataId, GlobalValue>,
    tail_sig_ref: Option<SigRef>,
}

pub(crate) fn emit_case(
    plan: &ModulePlan<'_>, symbols: &mut DeclaredSymbols, module: &mut ObjectModule,
    func: &mut Function, fb_ctx: &mut FunctionBuilderContext, case: Case,
) -> Result<(), EmitError> {
    let mut builder = FunctionBuilder::new(func, fb_ctx);
    let entry_block = builder.create_block();
    builder.append_block_params_for_function_params(entry_block);
    builder.switch_to_block(entry_block);
    let params: Vec<ClifValue> = builder.block_params(entry_block).to_vec();
    let vmctx = params[0];
    let entry_sp = params[1];
    let sps_sp = builder.declare_var(types::I64);
    builder.def_var(sps_sp, entry_sp);

    let mut emitter = CaseEmitter {
        arena: plan.arena,
        plan,
        symbols,
        module,
        builder,
        liveness: CaseLiveness::analyze(plan, case),
        raw_scalars: RawScalarPlan::analyze(plan, case),
        vmctx,
        sps_sp,
        constructor_tag: None,
        current_compu: case.body,
        def_vars: HashMap::new(),
        defined_defs: HashSet::new(),
        temp_vars: Vec::new(),
        local_labels: HashMap::new(),
        roots_slot: None,
        func_refs: HashMap::new(),
        data_gvs: HashMap::new(),
        tail_sig_ref: None,
    };

    let mut body = case.body;
    if let Some(entry) = case.entry {
        if let sps::EntryParameters::Continuation { result, .. } = entry
            && plan.layout.constructor_entry(result)
        {
            emitter.constructor_tag = Some(emitter.pop_sps_word());
        }
        for (_, pat) in plan.layout.entry(entry) {
            let word = emitter.pop_sps_word();
            emitter.bind_pattern(pat, EvalValue::Word(word))?;
        }
    } else if let Some(label) = case.label
        && let Some(closed) = plan.closed_label(label)
    {
        emitter.bind_closed_params(closed, &params[2..])?;
        body = closed.inner_body;
    }
    emitter.emit_compu(body)?;
    let target_config = emitter.module.target_config();
    emitter.builder.seal_all_blocks();
    emitter.builder.finalize(target_config);
    Ok(())
}

impl<'a, 'b> CaseEmitter<'a, 'b> {
    pub(crate) fn current_sp(&mut self) -> ClifValue {
        self.builder.use_var(self.sps_sp)
    }

    pub(crate) fn set_sp(&mut self, sp: ClifValue) {
        self.builder.def_var(self.sps_sp, sp);
    }

    pub(crate) fn push_temp(&mut self, value: ClifValue) -> Variable {
        let var = self.builder.declare_var(types::I64);
        self.builder.def_var(var, value);
        self.temp_vars.push(var);
        var
    }

    pub(crate) fn func_ref(&mut self, id: FuncId) -> FuncRef {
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

    pub(crate) fn tail_sig_ref(&mut self) -> SigRef {
        if let Some(sig_ref) = self.tail_sig_ref {
            return sig_ref;
        }
        let sig_ref = self.builder.import_signature(self.symbols.tail_sig.clone());
        self.tail_sig_ref = Some(sig_ref);
        sig_ref
    }

    pub(crate) fn emit_fail(&mut self, failure: RuntimeFailure) {
        let fail_ref = self.func_ref(self.symbols.fail);
        let code = self.builder.ins().iconst(types::I32, i64::from(failure.code()));
        self.builder.ins().call(fail_ref, &[code]);
        let trap = TrapCode::user(1).expect("user trap code 1 is valid");
        self.builder.ins().trap(trap);
    }

    pub(crate) fn ensure_sps_space(&mut self, needed_words: usize) {
        if needed_words == 0 {
            return;
        }
        let needed_bytes = (needed_words * 8) as i64;
        let sp = self.current_sp();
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
        let needed = self.builder.ins().iconst(types::I64, needed_words as i64);
        let call = self.builder.ins().call(grow_ref, &[self.vmctx, sp, needed]);
        let new_sp = self.builder.inst_results(call)[0];
        self.builder.ins().jump(merge_block, &[BlockArg::Value(new_sp)]);

        self.builder.switch_to_block(merge_block);
        let merged_sp = self.builder.block_params(merge_block)[0];
        self.set_sp(merged_sp);
    }

    pub(crate) fn push_sps_words(&mut self, words: &[ClifValue]) {
        if words.is_empty() {
            return;
        }
        self.ensure_sps_space(words.len());
        let sp = self.current_sp();
        for (idx, &word) in words.iter().enumerate() {
            self.builder.ins().store(MemFlagsData::trusted(), word, sp, (idx * 8) as i32);
        }
        let next_sp = self.builder.ins().iadd_imm_s(sp, (words.len() * 8) as i64);
        self.set_sp(next_sp);
    }

    pub(crate) fn pop_sps_word(&mut self) -> ClifValue {
        let sp = self.current_sp();
        let next_sp = self.builder.ins().iadd_imm_s(sp, -8);
        self.set_sp(next_sp);
        self.builder.ins().load(types::I64, MemFlagsData::trusted(), next_sp, 0)
    }

    pub(crate) fn bind_raw_var(&mut self, def: DefId, ty: ScalarType, raw: ClifValue) {
        let clif_ty = raw_clif_type(ty);
        let var = *self
            .def_vars
            .entry(def)
            .or_insert_with(|| vec![self.builder.declare_var(clif_ty)])
            .first()
            .unwrap();
        self.builder.def_var(var, raw);
        self.defined_defs.insert(def);
    }

    pub(crate) fn use_raw_var(&mut self, def: DefId) -> Result<ClifValue, EmitError> {
        let vars = self.def_vars.get(&def).ok_or(EmitError::MissingVariable(def))?;
        Ok(self.builder.use_var(vars[0]))
    }

    fn live_root_variables(&self) -> Vec<Variable> {
        let mut vars = Vec::new();
        let mut live_defs: Vec<DefId> = self
            .liveness
            .live_defs(self.current_compu)
            .filter(|def| self.defined_defs.contains(def) && !self.raw_scalars.contains(*def))
            .collect();
        live_defs.sort_unstable();
        for def in live_defs {
            if let Some(bound) = self.def_vars.get(&def) {
                vars.extend_from_slice(bound);
            }
        }
        vars.extend_from_slice(&self.temp_vars);
        vars
    }

    pub(crate) fn emit_alloc(&mut self, kind: usize, size_words: usize) -> ClifValue {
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

        let live_vars = self.live_root_variables();
        let fast_block = self.builder.create_block();
        let slow_block = self.builder.create_block();
        let merge_block = self.builder.create_block();
        self.builder.append_block_param(merge_block, types::I64);
        for _ in &live_vars {
            self.builder.append_block_param(merge_block, types::I64);
        }
        self.builder.set_cold_block(slow_block);

        self.builder.ins().brif(has_room, fast_block, &[], slow_block, &[]);

        self.emit_alloc_fast(
            fast_block,
            merge_block,
            bump_ptr,
            kind,
            size_words,
            total_bytes,
            &live_vars,
        );
        self.emit_alloc_slow(slow_block, merge_block, kind, size_words, &live_vars);

        self.builder.switch_to_block(merge_block);
        let params: Vec<ClifValue> = self.builder.block_params(merge_block).to_vec();
        for (&var, &param) in live_vars.iter().zip(&params[1..]) {
            self.builder.def_var(var, param);
        }
        params[0]
    }

    #[allow(clippy::too_many_arguments)]
    fn emit_alloc_fast(
        &mut self, fast_block: ClifBlock, merge_block: ClifBlock, bump_ptr: ClifValue, kind: usize,
        size_words: usize, total_bytes: i64, live_vars: &[Variable],
    ) {
        self.builder.switch_to_block(fast_block);
        let header_val =
            self.builder.ins().iconst(types::I64, encode_block_header(size_words, kind) as i64);
        self.builder.ins().store(MemFlagsData::trusted(), header_val, bump_ptr, 0);
        let next_ptr = self.builder.ins().iadd_imm_s(bump_ptr, total_bytes);
        self.builder.ins().store(MemFlagsData::trusted(), next_ptr, self.vmctx, VMCTX_ALLOC_PTR);
        let payload = self.builder.ins().iadd_imm_s(bump_ptr, BLOCK_HEADER_BYTES as i64);
        let mut args = Vec::with_capacity(1 + live_vars.len());
        args.push(BlockArg::Value(payload));
        for &var in live_vars {
            args.push(BlockArg::Value(self.builder.use_var(var)));
        }
        self.builder.ins().jump(merge_block, &args);
    }

    fn spill_live_roots(&mut self, live_vars: &[Variable]) -> (ClifValue, ClifValue) {
        if live_vars.is_empty() {
            return (
                self.builder.ins().iconst(types::I64, 0),
                self.builder.ins().iconst(types::I64, 0),
            );
        }
        let needed_bytes = u32::try_from(live_vars.len() * 8).expect("GC root frame overflow");
        let slot = match self.roots_slot {
            | Some(slot) => {
                if self.builder.func.sized_stack_slots[slot].size < needed_bytes {
                    self.builder.func.sized_stack_slots[slot].size = needed_bytes;
                }
                slot
            }
            | None => {
                let slot = self.builder.create_sized_stack_slot(StackSlotData::new(
                    StackSlotKind::ExplicitSlot,
                    needed_bytes,
                    3,
                ));
                self.roots_slot = Some(slot);
                slot
            }
        };
        let ptr = self.builder.ins().stack_addr(types::I64, slot, 0);
        for (idx, &var) in live_vars.iter().enumerate() {
            let val = self.builder.use_var(var);
            self.builder.ins().store(MemFlagsData::trusted(), val, ptr, (idx * 8) as i32);
        }
        let len = self.builder.ins().iconst(types::I64, live_vars.len() as i64);
        (ptr, len)
    }

    fn emit_alloc_slow(
        &mut self, slow_block: ClifBlock, merge_block: ClifBlock, kind: usize, size_words: usize,
        live_vars: &[Variable],
    ) {
        self.builder.switch_to_block(slow_block);
        let (roots_ptr, roots_len) = self.spill_live_roots(live_vars);

        let sp = self.current_sp();
        self.builder.ins().store(MemFlagsData::trusted(), sp, self.vmctx, VMCTX_SPS_SP);
        let alloc_ref = self.func_ref(self.symbols.alloc_slow);
        let words_val = self.builder.ins().iconst(types::I64, size_words as i64);
        let kind_val = self.builder.ins().iconst(types::I64, kind as i64);
        let call = self
            .builder
            .ins()
            .call(alloc_ref, &[self.vmctx, words_val, kind_val, roots_ptr, roots_len]);
        let payload = self.builder.inst_results(call)[0];

        let mut args = Vec::with_capacity(1 + live_vars.len());
        args.push(BlockArg::Value(payload));
        for idx in 0..live_vars.len() {
            let reloaded = self.builder.ins().load(
                types::I64,
                MemFlagsData::trusted(),
                roots_ptr,
                (idx * 8) as i32,
            );
            args.push(BlockArg::Value(reloaded));
        }
        self.builder.ins().jump(merge_block, &args);
    }

    pub(crate) fn save_defined_defs(&self) -> HashSet<DefId> {
        self.defined_defs.clone()
    }

    pub(crate) fn restore_defined_defs(&mut self, saved: HashSet<DefId>) {
        self.defined_defs = saved;
    }

    pub(crate) fn emit_compu(&mut self, id: CompuId) -> Result<(), EmitError> {
        zydeco_foundation::stack::maybe_grow(|| self.emit_compu_inner(id))
    }

    fn emit_compu_inner(&mut self, mut id: CompuId) -> Result<(), EmitError> {
        loop {
            self.current_compu = id;
            if let Some(call) = self.plan.scalars.memory(id).cloned() {
                scalar::emit_memory_call(self, &call)?;
                id = call.next;
                continue;
            }
            match self.arena.inner.compus[&id].clone() {
                | Computation::Hole(_) => {
                    self.emit_fail(RuntimeFailure::PatternMatch);
                    return Ok(());
                }
                | Computation::ProductMatch(sps::SProductMatch { scrut, binder, body }) => {
                    let value = self.emit_value(scrut)?;
                    self.current_compu = body;
                    self.bind_pattern(binder, value)?;
                    id = body;
                }
                | Computation::LetValue(sps::LetValue { binder, bindee, tail }) => {
                    if !self.plan.scalars.elided(id) {
                        if let ValuePattern::Var(def) = self.arena.inner.vpats[&binder]
                            && let Some(ty) = self.raw_scalars.get(def)
                        {
                            let (raw, _) = scalar::emit_raw_scalar(self, bindee, ty)?;
                            self.bind_raw_var(def, ty, raw);
                        } else {
                            let value = self.emit_value(bindee)?;
                            self.current_compu = tail;
                            self.bind_pattern(binder, value)?;
                        }
                    }
                    id = tail;
                }
                | Computation::LetStack(sps::LetStack { bindee, tail, .. }) => {
                    self.emit_stack(bindee)?;
                    id = tail;
                }
                | Computation::LetArg(sps::LetArg {
                    binder: sps::Cons(binder, _),
                    bindee,
                    tail,
                }) => {
                    let word = self.eval_let_arg(bindee)?;
                    self.current_compu = tail;
                    self.bind_pattern(binder, EvalValue::Word(word))?;
                    id = tail;
                }
                | Computation::Compare(cmp) => {
                    return scalar::emit_compare_branch(self, cmp);
                }
                | Computation::CoprodMatch(sps::SCoprodMatch { scrut, arms }) => {
                    return self.emit_coprod_match(scrut, arms);
                }
                | Computation::CoCase(sps::SCoMatch { scrut, arms }) => {
                    return self.emit_cocase(scrut, arms);
                }
                | Computation::Memory(step) => {
                    id = scalar::emit_memory_step(self, step)?;
                }
                | Computation::ExternCall(sps::ExternCall { function, stack }) => {
                    return externs::emit_extern_call(self, function, stack);
                }
                | Computation::Ext(ext) => {
                    return self.emit_compu_ext(ext);
                }
            }
        }
    }

    fn emit_compu_ext(&mut self, ext: sps::CompuExt) -> Result<(), EmitError> {
        match ext {
            | sps::CompuExt::OpenClosure(sps::OpenClosure { package, environment, code, body }) => {
                self.emit_open_closure(package, environment, code, body)?;
                self.emit_compu(body)
            }
            | sps::CompuExt::OpenContinuation(sps::OpenContinuation { package, code, body }) => {
                let code_word = self.eval_open_continuation(package)?;
                self.current_compu = body;
                self.bind_pattern(code, EvalValue::Word(code_word))?;
                self.emit_compu(body)
            }
            | sps::CompuExt::Jump(jump) => self.emit_jump(jump),
            | sps::CompuExt::LetLabel(let_label) => self.emit_let_label(let_label),
            | sps::CompuExt::JumpLabel(jump_label) => self.emit_jump_label(jump_label),
        }
    }

    fn emit_open_closure(
        &mut self, package: ValueId, environment: VPatId, code: VPatId, body: CompuId,
    ) -> Result<(), EmitError> {
        if let Value::Var(def) = self.arena.inner.values[&package]
            && self.plan.layout.unboxing().unboxed_vars.contains_key(def)
        {
            let vars = self.def_vars.get(&def).ok_or(EmitError::MissingVariable(def))?.clone();
            let env_word = self.builder.use_var(vars[0]);
            let code_word = self.builder.use_var(vars[1]);
            self.current_compu = body;
            self.bind_pattern(code, EvalValue::Word(code_word))?;
            self.bind_pattern(environment, EvalValue::Word(env_word))?;
            return Ok(());
        }
        if self.plan.layout.unboxing().values.contains(package)
            && let Value::Ext(ValueExt::ClosurePackage(sps::ClosurePackage {
                environment: env_val,
                code: code_val,
            })) = self.arena.inner.values[&package].clone()
        {
            let temp_base = self.temp_vars.len();
            let env_eval = self.emit_value(env_val)?;
            let env_vars: Vec<Variable> = match &env_eval {
                | EvalValue::Word(w) => vec![self.push_temp(*w)],
                | EvalValue::Unboxed(ws) => ws.iter().map(|&w| self.push_temp(w)).collect(),
            };
            let code_word = self.emit_word(code_val)?;
            let reloaded: Vec<ClifValue> =
                env_vars.into_iter().map(|v| self.builder.use_var(v)).collect();
            self.temp_vars.truncate(temp_base);
            let env_reloaded = match env_eval {
                | EvalValue::Word(_) => EvalValue::Word(reloaded[0]),
                | EvalValue::Unboxed(_) => EvalValue::Unboxed(reloaded),
            };
            self.current_compu = body;
            self.bind_pattern(code, EvalValue::Word(code_word))?;
            self.bind_pattern(environment, env_reloaded)?;
            return Ok(());
        }
        let pkg = self.emit_word(package)?;
        let env_word = self.builder.ins().load(
            types::I64,
            MemFlagsData::trusted(),
            pkg,
            ClosureField::Environment.offset() as i32,
        );
        let code_word = self.builder.ins().load(
            types::I64,
            MemFlagsData::trusted(),
            pkg,
            ClosureField::Code.offset() as i32,
        );
        self.current_compu = body;
        self.bind_pattern(code, EvalValue::Word(code_word))?;
        self.bind_pattern(environment, EvalValue::Word(env_word))?;
        Ok(())
    }

    fn eval_open_continuation(&mut self, package: StackId) -> Result<ClifValue, EmitError> {
        if let Stack::Ext(sps::StackExt::ContinuationPackage(sps::ContinuationPackage {
            code,
            residual,
        })) = self.arena.inner.stacks[&package].clone()
        {
            let temp_base = self.temp_vars.len();
            let code_word = self.emit_word(code)?;
            let code_var = self.push_temp(code_word);
            self.emit_stack(residual)?;
            let reloaded = self.builder.use_var(code_var);
            self.temp_vars.truncate(temp_base);
            return Ok(reloaded);
        }
        self.emit_stack(package)?;
        Ok(self.pop_sps_word())
    }

    fn eval_let_arg(&mut self, bindee: StackId) -> Result<ClifValue, EmitError> {
        let (args, rest) = self.plan.layout.peel_args(bindee, 1);
        if let [val] = args.as_slice()
            && matches!(self.arena.inner.stacks[&rest], Stack::Var(_))
        {
            return self.emit_word(*val);
        }
        self.emit_stack(bindee)?;
        Ok(self.pop_sps_word())
    }

    fn emit_jump(&mut self, jump: sps::Jump) -> Result<(), EmitError> {
        let temp_base = self.temp_vars.len();
        let (tag, argument) = self.plan.layout.jump_argument(jump.argument);
        if let Some(idx) = tag {
            let tag = self.builder.ins().iconst(types::I64, RuntimeWord::index(idx)? as i64);
            self.push_temp(tag);
        }
        let arg_word = self.emit_word(argument)?;
        self.push_temp(arg_word);
        self.eval_stack_words(jump.stack)?;
        let prefix = temp_base..self.temp_vars.len();
        if let Some(label) = self.plan.layout.direct_return(jump.argument) {
            self.push_rooted_prefix(prefix);
            self.temp_vars.truncate(temp_base);
            return self.return_to_case(label);
        }
        let target_word = self.emit_word(jump.target)?;
        let target_var = self.push_temp(target_word);

        self.push_rooted_prefix(prefix);
        let next_sp = self.current_sp();
        let target_code = self.builder.use_var(target_var);
        self.temp_vars.truncate(temp_base);
        let tail_sig = self.tail_sig_ref();
        self.builder.ins().return_call_indirect(tail_sig, target_code, &[self.vmctx, next_sp]);
        Ok(())
    }

    fn peeled_param_types(&self, patterns: &[VPatId]) -> Vec<Option<ScalarType>> {
        patterns
            .iter()
            .map(|&pat| match self.arena.inner.vpats[&pat] {
                | ValuePattern::Var(def) => self.raw_scalars.get(def),
                | _ => None,
            })
            .collect()
    }

    fn bind_peeled_params(
        &mut self, patterns: &[VPatId], peeled_tys: &[Option<ScalarType>], values: &[ClifValue],
        inner_body: CompuId,
    ) -> Result<(), EmitError> {
        self.current_compu = inner_body;
        let has_ctor = patterns.iter().any(|&pat| self.pattern_contains_ctor(pat));
        let temp_base = self.temp_vars.len();
        let rooted: Vec<Option<Variable>> = if has_ctor {
            peeled_tys
                .iter()
                .zip(values)
                .map(|(&ty_opt, &val)| ty_opt.is_none().then(|| self.push_temp(val)))
                .collect()
        } else {
            Vec::new()
        };
        for (idx, ((&pat, &ty_opt), &arg_val)) in
            patterns.iter().zip(peeled_tys).zip(values).enumerate()
        {
            if let Some(ty) = ty_opt {
                let ValuePattern::Var(def) = self.arena.inner.vpats[&pat] else {
                    unreachable!("raw scalar peeled slot must be a Var pattern");
                };
                self.bind_raw_var(def, ty, arg_val);
            } else {
                let word = rooted
                    .get(idx)
                    .and_then(|v| *v)
                    .map_or(arg_val, |var| self.builder.use_var(var));
                self.bind_pattern(pat, EvalValue::Word(word))?;
            }
        }
        self.temp_vars.truncate(temp_base);
        Ok(())
    }

    fn emit_let_label(&mut self, let_label: sps::LetLabel) -> Result<(), EmitError> {
        if let_label.kind == sps::LabelKind::Closed {
            return self.emit_compu(let_label.tail);
        }
        let (peeled, inner_body) = peel_leading_let_args(self.plan, let_label.body);
        if peeled.is_empty()
            && let Some(arms) = peel_local_cocase_arms(self.plan, inner_body)
        {
            return self.emit_cocase_let_label(let_label, arms);
        }

        let peeled_tys = self.peeled_param_types(&peeled);
        let label_block = self.builder.create_block();
        self.builder.append_block_param(label_block, types::I64);
        for &ty_opt in &peeled_tys {
            self.builder.append_block_param(label_block, ty_opt.map_or(types::I64, raw_clif_type));
        }

        let saved_defined = self.save_defined_defs();
        self.local_labels.insert(
            let_label.label,
            LocalLabelTarget {
                block: label_block,
                peeled: peeled_tys.clone(),
                reached: false,
                cocase_arms: HashMap::new(),
            },
        );
        self.emit_compu(let_label.tail)?;

        let target = self
            .local_labels
            .remove(&let_label.label)
            .expect("local label remains registered until tail completes");
        self.restore_defined_defs(saved_defined);

        self.builder.switch_to_block(label_block);
        if !target.reached {
            let trap = TrapCode::user(1).expect("user trap code 1 is valid");
            self.builder.ins().trap(trap);
            return Ok(());
        }

        let params: Vec<ClifValue> = self.builder.block_params(label_block).to_vec();
        self.set_sp(params[0]);
        self.bind_peeled_params(&peeled, &peeled_tys, &params[1..], inner_body)?;
        if let_label.recursive {
            self.local_labels.insert(let_label.label, target);
        }
        self.emit_compu(inner_body)?;
        if let_label.recursive {
            self.local_labels.remove(&let_label.label);
        }
        Ok(())
    }

    fn emit_cocase_let_label(
        &mut self, let_label: sps::LetLabel, arms: Vec<(usize, Vec<VPatId>, CompuId)>,
    ) -> Result<(), EmitError> {
        let label_block = self.builder.create_block();
        self.builder.append_block_param(label_block, types::I64);

        let mut cocase_arms = HashMap::with_capacity(arms.len());
        let mut arm_specs = Vec::with_capacity(arms.len());
        for (dtor_idx, pats, inner_body) in arms {
            let peeled_tys = self.peeled_param_types(&pats);
            let arm_block = self.builder.create_block();
            self.builder.append_block_param(arm_block, types::I64);
            for &ty_opt in &peeled_tys {
                self.builder
                    .append_block_param(arm_block, ty_opt.map_or(types::I64, raw_clif_type));
            }
            cocase_arms.insert(
                dtor_idx,
                LocalArmTarget { block: arm_block, peeled: peeled_tys.clone(), reached: false },
            );
            arm_specs.push(CoCaseArmSpec {
                dtor_idx,
                block: arm_block,
                pats,
                peeled_tys,
                inner_body,
            });
        }

        let saved_defined = self.save_defined_defs();
        self.local_labels.insert(
            let_label.label,
            LocalLabelTarget {
                block: label_block,
                peeled: Vec::new(),
                reached: false,
                cocase_arms,
            },
        );
        self.emit_compu(let_label.tail)?;

        let mut nonrec_target =
            if let_label.recursive { None } else { self.local_labels.remove(&let_label.label) };

        let mut fallback_emitted = false;
        let mut arm_emitted = vec![false; arm_specs.len()];
        loop {
            let mut progress = false;
            let fallback_reached = match &nonrec_target {
                | Some(t) => t.reached,
                | None => self.local_labels[&let_label.label].reached,
            };
            if fallback_reached && !fallback_emitted {
                fallback_emitted = true;
                self.emit_cocase_fallback(label_block, &arm_specs);
                if let Some(t) = &mut nonrec_target {
                    for arm in t.cocase_arms.values_mut() {
                        arm.reached = true;
                    }
                } else if let Some(t) = self.local_labels.get_mut(&let_label.label) {
                    for arm in t.cocase_arms.values_mut() {
                        arm.reached = true;
                    }
                }
                progress = true;
            }
            for (idx, spec) in arm_specs.iter().enumerate() {
                if arm_emitted[idx] {
                    continue;
                }
                let reached = match &nonrec_target {
                    | Some(t) => t.cocase_arms[&spec.dtor_idx].reached,
                    | None => {
                        self.local_labels[&let_label.label].cocase_arms[&spec.dtor_idx].reached
                    }
                };
                if reached {
                    arm_emitted[idx] = true;
                    self.restore_defined_defs(saved_defined.clone());
                    self.builder.switch_to_block(spec.block);
                    let params: Vec<ClifValue> = self.builder.block_params(spec.block).to_vec();
                    self.set_sp(params[0]);
                    self.bind_peeled_params(
                        &spec.pats,
                        &spec.peeled_tys,
                        &params[1..],
                        spec.inner_body,
                    )?;
                    self.emit_compu(spec.inner_body)?;
                    progress = true;
                }
            }
            if !progress {
                break;
            }
        }
        if let_label.recursive {
            self.local_labels.remove(&let_label.label);
        }

        let trap = TrapCode::user(1).expect("user trap code 1 is valid");
        if !fallback_emitted {
            self.builder.switch_to_block(label_block);
            self.builder.ins().trap(trap);
        }
        for (idx, spec) in arm_specs.iter().enumerate() {
            if !arm_emitted[idx] {
                self.builder.switch_to_block(spec.block);
                self.builder.ins().trap(trap);
            }
        }
        Ok(())
    }

    fn emit_cocase_fallback(&mut self, label_block: ClifBlock, arm_specs: &[CoCaseArmSpec]) {
        self.builder.switch_to_block(label_block);
        let entry_sp = self.builder.block_params(label_block)[0];
        self.set_sp(entry_sp);
        let dtor_tag = self.pop_sps_word();
        let sp_after_tag = self.current_sp();
        let raw_idx = self.builder.ins().ushr_imm_u(dtor_tag, 1);
        let fail_block = self.builder.create_block();
        self.builder.set_cold_block(fail_block);

        let mut switch = Switch::new();
        let mut pop_blocks = Vec::with_capacity(arm_specs.len());
        for spec in arm_specs {
            let pop_block = self.builder.create_block();
            switch.set_entry(spec.dtor_idx as u128, pop_block);
            pop_blocks.push(pop_block);
        }
        switch.emit(&mut self.builder, raw_idx, fail_block);

        self.builder.switch_to_block(fail_block);
        self.emit_fail(RuntimeFailure::PatternMatch);

        for (spec, pop_block) in arm_specs.iter().zip(pop_blocks) {
            self.builder.switch_to_block(pop_block);
            self.set_sp(sp_after_tag);
            let mut popped = Vec::with_capacity(spec.peeled_tys.len());
            for &ty_opt in &spec.peeled_tys {
                debug_assert!(ty_opt.is_none(), "reachable fallback disqualifies raw arm params");
                popped.push(self.pop_sps_word());
            }
            let mut args = Vec::with_capacity(1 + popped.len());
            args.push(BlockArg::Value(self.current_sp()));
            for word in popped {
                args.push(BlockArg::Value(word));
            }
            self.builder.ins().jump(spec.block, &args);
        }
    }

    fn emit_jump_to_block(
        &mut self, target_block: ClifBlock, peeled: &[Option<ScalarType>], stack: StackId,
    ) -> Result<(), EmitError> {
        enum JumpArg {
            Raw(ClifValue),
            Boxed(Variable),
        }

        let (syntactic, rest) = self.plan.layout.peel_args(stack, peeled.len());
        let temp_base = self.temp_vars.len();
        let mut syn_args = Vec::with_capacity(syntactic.len());
        for (slot, val) in syntactic.into_iter().enumerate() {
            if let Some(ty) = peeled[slot] {
                let (raw, _) = scalar::emit_raw_scalar(self, val, ty)?;
                syn_args.push(JumpArg::Raw(raw));
            } else {
                let w = self.emit_word(val)?;
                syn_args.push(JumpArg::Boxed(self.push_temp(w)));
            }
        }
        self.emit_stack(rest)?;

        let shortfall = peeled.len() - syn_args.len();
        let mut popped = Vec::with_capacity(shortfall);
        for &ty_opt in peeled.iter().skip(syn_args.len()) {
            debug_assert!(ty_opt.is_none(), "shortfall slot cannot be a raw scalar");
            popped.push(self.pop_sps_word());
        }

        let mut args = Vec::with_capacity(1 + peeled.len());
        args.push(BlockArg::Value(self.current_sp()));
        for arg in syn_args {
            match arg {
                | JumpArg::Raw(v) => args.push(BlockArg::Value(v)),
                | JumpArg::Boxed(var) => args.push(BlockArg::Value(self.builder.use_var(var))),
            }
        }
        for w in popped {
            args.push(BlockArg::Value(w));
        }
        self.temp_vars.truncate(temp_base);
        self.builder.ins().jump(target_block, &args);
        Ok(())
    }

    fn bind_closed_params(
        &mut self, closed: &ClosedLabelAbi, reg_params: &[ClifValue],
    ) -> Result<(), EmitError> {
        self.current_compu = closed.inner_body;
        let has_ctor = closed.params.iter().zip(&closed.patterns).any(|(abi, &pat)| {
            matches!(abi, ClosedParamAbi::Word) && self.pattern_contains_ctor(pat)
        });
        let temp_base = self.temp_vars.len();
        let mut rooted = vec![None; reg_params.len()];
        if has_ctor {
            let mut slot = 0;
            for abi in &closed.params {
                match *abi {
                    | ClosedParamAbi::RawScalar(_) => slot += 1,
                    | ClosedParamAbi::Word => {
                        rooted[slot] = Some(self.push_temp(reg_params[slot]));
                        slot += 1;
                    }
                    | ClosedParamAbi::FlattenedTuple { arity } => {
                        for offset in 0..arity {
                            rooted[slot + offset] = Some(self.push_temp(reg_params[slot + offset]));
                        }
                        slot += arity;
                    }
                }
            }
        }
        let mut slot = 0;
        for (abi, &pat) in closed.params.iter().zip(&closed.patterns) {
            match *abi {
                | ClosedParamAbi::RawScalar(ty) => {
                    let ValuePattern::Var(def) = self.arena.inner.vpats[&pat] else {
                        unreachable!("raw scalar closed param must be a Var pattern");
                    };
                    self.bind_raw_var(def, ty, reg_params[slot]);
                    slot += 1;
                }
                | ClosedParamAbi::Word => {
                    let word =
                        rooted[slot].map_or(reg_params[slot], |var| self.builder.use_var(var));
                    self.bind_pattern(pat, EvalValue::Word(word))?;
                    slot += 1;
                }
                | ClosedParamAbi::FlattenedTuple { arity } => {
                    let ValuePattern::VCons(sps::VCons { items }) =
                        self.arena.inner.vpats[&pat].clone()
                    else {
                        unreachable!("flattened tuple closed param must be a VCons pattern");
                    };
                    debug_assert_eq!(items.len(), arity);
                    for (offset, item_pat) in items.into_iter().enumerate() {
                        let idx = slot + offset;
                        let word =
                            rooted[idx].map_or(reg_params[idx], |var| self.builder.use_var(var));
                        self.bind_pattern(item_pat, EvalValue::Word(word))?;
                    }
                    slot += arity;
                }
            }
        }
        debug_assert_eq!(slot, reg_params.len());
        self.temp_vars.truncate(temp_base);
        Ok(())
    }

    fn emit_jump_closed_label(
        &mut self, label: DefId, closed: &ClosedLabelAbi, stack: StackId,
    ) -> Result<(), EmitError> {
        enum ClosedArg {
            Raw(ClifValue),
            Word(Variable),
        }

        let (syntactic, rest) = self.plan.layout.peel_args(stack, closed.params.len());
        debug_assert_eq!(syntactic.len(), closed.params.len());
        let temp_base = self.temp_vars.len();
        let mut args = Vec::with_capacity(closed.params.len());
        for (abi, val) in closed.params.iter().zip(syntactic) {
            match *abi {
                | ClosedParamAbi::RawScalar(ty) => {
                    let (raw, _) = scalar::emit_raw_scalar(self, val, ty)?;
                    args.push(ClosedArg::Raw(raw));
                }
                | ClosedParamAbi::Word => {
                    let word = self.emit_word(val)?;
                    args.push(ClosedArg::Word(self.push_temp(word)));
                }
                | ClosedParamAbi::FlattenedTuple { arity } => {
                    match self.arena.inner.values[&val].clone() {
                        | Value::VCons(sps::VCons { items }) => {
                            debug_assert_eq!(items.len(), arity);
                            for item in items {
                                let word = self.emit_word(item)?;
                                args.push(ClosedArg::Word(self.push_temp(word)));
                            }
                        }
                        | Value::Var(_) => {
                            let EvalValue::Unboxed(words) = self.emit_value(val)? else {
                                unreachable!("verified unboxed tuple variable");
                            };
                            debug_assert_eq!(words.len(), arity);
                            for word in words {
                                args.push(ClosedArg::Word(self.push_temp(word)));
                            }
                        }
                        | _ => unreachable!("verified flattened tuple argument"),
                    }
                }
            }
        }
        self.emit_stack(rest)?;
        let sp = self.current_sp();
        let mut call_args = Vec::with_capacity(2 + args.len());
        call_args.push(self.vmctx);
        call_args.push(sp);
        for arg in args {
            match arg {
                | ClosedArg::Raw(v) => call_args.push(v),
                | ClosedArg::Word(var) => call_args.push(self.builder.use_var(var)),
            }
        }
        self.temp_vars.truncate(temp_base);
        let &case_index =
            self.plan.case_labels.get(&label).ok_or(EmitError::MissingLabel(label))?;
        let fref = self.func_ref(self.symbols.cases[case_index]);
        self.builder.ins().return_call(fref, &call_args);
        Ok(())
    }

    fn emit_jump_label(&mut self, jump: sps::JumpLabel) -> Result<(), EmitError> {
        if let Some(target) = self.local_labels.get(&jump.label).cloned() {
            if !target.cocase_arms.is_empty() {
                if let Stack::Tag(sps::Cons(dtor, after_tag)) =
                    &self.arena.inner.stacks[&jump.stack]
                    && let Some(arm) = target.cocase_arms.get(&dtor.idx)
                {
                    let dtor_idx = dtor.idx;
                    let after_tag = *after_tag;
                    self.local_labels
                        .get_mut(&jump.label)
                        .expect("checked above")
                        .cocase_arms
                        .get_mut(&dtor_idx)
                        .expect("checked above")
                        .reached = true;
                    return self.emit_jump_to_block(arm.block, &arm.peeled, after_tag);
                }
                self.local_labels.get_mut(&jump.label).expect("checked above").reached = true;
                return self.emit_jump_to_block(target.block, &[], jump.stack);
            }
            self.local_labels.get_mut(&jump.label).expect("checked above").reached = true;
            return self.emit_jump_to_block(target.block, &target.peeled, jump.stack);
        }

        if let Some(closed) = self.plan.closed_label(jump.label).cloned() {
            return self.emit_jump_closed_label(jump.label, &closed, jump.stack);
        }

        self.emit_stack(jump.stack)?;
        self.return_to_case(jump.label)
    }

    fn return_to_case(&mut self, label: DefId) -> Result<(), EmitError> {
        let &case_index =
            self.plan.case_labels.get(&label).ok_or(EmitError::MissingLabel(label))?;
        let sp = self.current_sp();
        let fref = self.func_ref(self.symbols.cases[case_index]);
        self.builder.ins().return_call(fref, &[self.vmctx, sp]);
        Ok(())
    }

    fn emit_coprod_match(
        &mut self, scrut: ValueId, arms: Vec<sps::Matcher<VPatId, CompuId>>,
    ) -> Result<(), EmitError> {
        let scrut_val = self.emit_word(scrut)?;
        let all_ctors = arms
            .iter()
            .all(|arm| matches!(self.arena.inner.vpats[&arm.binder], ValuePattern::Ctor(_)));
        if !all_ctors {
            let [sps::Matcher { binder, tail }] = arms.as_slice() else {
                return Err(EmitError::InvalidCoprodMatch);
            };
            self.current_compu = *tail;
            self.bind_pattern(*binder, EvalValue::Word(scrut_val))?;
            return self.emit_compu(*tail);
        }

        let (raw_idx, is_inline) = if self.plan.layout.constructor_match(scrut) {
            let tag = self.constructor_tag.expect("constructor match requires an entry tag");
            (self.builder.ins().ushr_imm_u(tag, 1), None)
        } else {
            let (idx, inline) = self.decode_ctor_tag(scrut_val);
            (idx, Some(inline))
        };
        let fail_block = self.builder.create_block();
        self.builder.set_cold_block(fail_block);
        let saved_defined = self.save_defined_defs();

        let mut switch = Switch::new();
        let mut arm_blocks = Vec::with_capacity(arms.len());
        let mut seen = HashSet::new();
        for arm in arms {
            let ValuePattern::Ctor(sps::Ctor(ctor, body)) =
                self.arena.inner.vpats[&arm.binder].clone()
            else {
                unreachable!("verified all arms are Ctor patterns");
            };
            let arm_block = self.builder.create_block();
            if seen.insert(ctor.idx) {
                switch.set_entry(ctor.idx as u128, arm_block);
                arm_blocks.push((arm_block, body, arm.tail));
            }
        }
        switch.emit(&mut self.builder, raw_idx, fail_block);

        self.builder.switch_to_block(fail_block);
        self.emit_fail(RuntimeFailure::PatternMatch);

        for (arm_block, body, tail) in arm_blocks {
            self.restore_defined_defs(saved_defined.clone());
            self.builder.switch_to_block(arm_block);
            self.current_compu = tail;
            if let Some(inline) = is_inline {
                self.bind_ctor_payload(scrut_val, inline, body)?;
            } else {
                self.bind_pattern(body, EvalValue::Word(scrut_val))?;
            }
            self.emit_compu(tail)?;
        }
        Ok(())
    }

    /// Decode `(raw_ctor_index, inline_bit_word)` from a constructor `Word`.
    fn decode_ctor_tag(&mut self, scrut: ClifValue) -> (ClifValue, ClifValue) {
        let low_bit = self.builder.ins().band_imm_s(scrut, 1);
        let is_imm = self.builder.ins().icmp_imm_s(IntCC::NotEqual, low_bit, 0);
        let heap_block = self.builder.create_block();
        let imm_block = self.builder.create_block();
        let merge_block = self.builder.create_block();
        self.builder.append_block_param(merge_block, types::I64);
        self.builder.append_block_param(merge_block, types::I64);

        self.builder.ins().brif(is_imm, imm_block, &[], heap_block, &[]);

        self.builder.switch_to_block(heap_block);
        let h_tag = self.builder.ins().load(types::I64, MemFlagsData::trusted(), scrut, 0);
        let h_idx = self.builder.ins().ushr_imm_u(h_tag, 2);
        let h_inline =
            self.builder.ins().band_imm_s(h_tag, RuntimeWord::HEAP_CTOR_INLINE_BIT as i64);
        self.builder.ins().jump(merge_block, &[BlockArg::Value(h_idx), BlockArg::Value(h_inline)]);

        self.builder.switch_to_block(imm_block);
        let imm_idx = self.builder.ins().ushr_imm_u(scrut, 1);
        let zero = self.builder.ins().iconst(types::I64, 0);
        self.builder.ins().jump(merge_block, &[BlockArg::Value(imm_idx), BlockArg::Value(zero)]);

        self.builder.switch_to_block(merge_block);
        let params = self.builder.block_params(merge_block);
        (params[0], params[1])
    }

    /// Bind a constructor's payload without allowing an inline-constructor interior pointer
    /// (`scrut + 8`) to escape into any variable or cross a GC safepoint.
    fn bind_ctor_payload(
        &mut self, scrut: ClifValue, is_inline: ClifValue, body: VPatId,
    ) -> Result<(), EmitError> {
        match self.arena.inner.vpats[&body].clone() {
            | ValuePattern::Hole(_) | ValuePattern::Triv(_) => Ok(()),
            | ValuePattern::VCons(sps::VCons { items }) => {
                // Compute a transient base address, load every needed field immediately into SSA
                // registers, and drop the transient base before recursing into sub-patterns.
                let slot1 = self.builder.ins().load(types::I64, MemFlagsData::trusted(), scrut, 8);
                let inline_base = self.builder.ins().iadd_imm_s(scrut, 8);
                let is_inline_b = self.builder.ins().icmp_imm_s(IntCC::NotEqual, is_inline, 0);
                let fields_base = self.builder.ins().select(is_inline_b, inline_base, slot1);
                let loaded = items
                    .iter()
                    .enumerate()
                    .map(|(index, &pat)| {
                        if matches!(
                            self.arena.inner.vpats[&pat],
                            ValuePattern::Hole(_) | ValuePattern::Triv(_)
                        ) {
                            None
                        } else {
                            Some(self.builder.ins().load(
                                types::I64,
                                MemFlagsData::trusted(),
                                fields_base,
                                (index * 8) as i32,
                            ))
                        }
                    })
                    .collect();
                self.bind_words_to_patterns(items, loaded)
            }
            | ValuePattern::Var(_) | ValuePattern::Alias(_) | ValuePattern::Ctor(_) => {
                let payload = self.materialize_ctor_payload(scrut, is_inline)?;
                self.bind_pattern(body, EvalValue::Word(payload))
            }
        }
    }

    /// Materialize a constructor's payload as a standalone base-pointer `Word` (or immediate `Unit`
    /// for a nullary constructor). Inline-tuple constructors copy their fields into a fresh tuple
    /// block on a cold path so the runtime never needs GC interior-pointer support.
    fn materialize_ctor_payload(
        &mut self, scrut: ClifValue, is_inline: ClifValue,
    ) -> Result<ClifValue, EmitError> {
        let live_vars = self.live_root_variables();
        let imm_block = self.builder.create_block();
        let heap_block = self.builder.create_block();
        let indirect_block = self.builder.create_block();
        let reify_block = self.builder.create_block();
        let merge_block = self.builder.create_block();
        self.builder.append_block_param(merge_block, types::I64);
        for _ in &live_vars {
            self.builder.append_block_param(merge_block, types::I64);
        }
        self.builder.set_cold_block(reify_block);

        let low_bit = self.builder.ins().band_imm_s(scrut, 1);
        let is_imm = self.builder.ins().icmp_imm_s(IntCC::NotEqual, low_bit, 0);
        self.builder.ins().brif(is_imm, imm_block, &[], heap_block, &[]);

        self.builder.switch_to_block(imm_block);
        let unit = self.builder.ins().iconst(types::I64, RuntimeWord::index(0)? as i64);
        let mut args = Vec::with_capacity(1 + live_vars.len());
        args.push(BlockArg::Value(unit));
        for &var in &live_vars {
            args.push(BlockArg::Value(self.builder.use_var(var)));
        }
        self.builder.ins().jump(merge_block, &args);

        self.builder.switch_to_block(heap_block);
        let is_inline_b = self.builder.ins().icmp_imm_s(IntCC::NotEqual, is_inline, 0);
        self.builder.ins().brif(is_inline_b, reify_block, &[], indirect_block, &[]);

        self.builder.switch_to_block(indirect_block);
        let slot1 = self.builder.ins().load(types::I64, MemFlagsData::trusted(), scrut, 8);
        let mut args = Vec::with_capacity(1 + live_vars.len());
        args.push(BlockArg::Value(slot1));
        for &var in &live_vars {
            args.push(BlockArg::Value(self.builder.use_var(var)));
        }
        self.builder.ins().jump(merge_block, &args);

        self.builder.switch_to_block(reify_block);
        let (roots_ptr, roots_len) = self.spill_live_roots(&live_vars);
        let sp = self.current_sp();
        self.builder.ins().store(MemFlagsData::trusted(), sp, self.vmctx, VMCTX_SPS_SP);
        let reify_ref = self.func_ref(self.symbols.reify_ctor_payload);
        let call = self.builder.ins().call(reify_ref, &[self.vmctx, scrut, roots_ptr, roots_len]);
        let payload = self.builder.inst_results(call)[0];
        let mut args = Vec::with_capacity(1 + live_vars.len());
        args.push(BlockArg::Value(payload));
        for idx in 0..live_vars.len() {
            let reloaded = self.builder.ins().load(
                types::I64,
                MemFlagsData::trusted(),
                roots_ptr,
                (idx * 8) as i32,
            );
            args.push(BlockArg::Value(reloaded));
        }
        self.builder.ins().jump(merge_block, &args);

        self.builder.switch_to_block(merge_block);
        let params: Vec<ClifValue> = self.builder.block_params(merge_block).to_vec();
        for (&var, &param) in live_vars.iter().zip(&params[1..]) {
            self.builder.def_var(var, param);
        }
        Ok(params[0])
    }

    fn emit_cocase(
        &mut self, scrut: StackId,
        arms: Vec<sps::CoMatcher<sps::Cons<sps::DtorIdx, sps::StackVar>, CompuId>>,
    ) -> Result<(), EmitError> {
        self.emit_stack(scrut)?;
        let dtor_tag = self.pop_sps_word();
        let raw_idx = self.builder.ins().ushr_imm_u(dtor_tag, 1);
        let fail_block = self.builder.create_block();
        self.builder.set_cold_block(fail_block);
        let saved_defined = self.save_defined_defs();

        let mut switch = Switch::new();
        let mut arm_blocks = Vec::with_capacity(arms.len());
        let mut seen = HashSet::new();
        for sps::CoMatcher { dtor: sps::Cons(dtor, _), tail } in arms {
            let arm_block = self.builder.create_block();
            if seen.insert(dtor.idx) {
                switch.set_entry(dtor.idx as u128, arm_block);
                arm_blocks.push((arm_block, tail));
            }
        }
        switch.emit(&mut self.builder, raw_idx, fail_block);

        self.builder.switch_to_block(fail_block);
        self.emit_fail(RuntimeFailure::PatternMatch);

        for (arm_block, tail) in arm_blocks {
            self.restore_defined_defs(saved_defined.clone());
            self.builder.switch_to_block(arm_block);
            self.emit_compu(tail)?;
        }
        Ok(())
    }

    /// Evaluate in pop order. Each word stays rooted while later words or the target allocate.
    fn eval_stack_words(&mut self, id: StackId) -> Result<(), EmitError> {
        for item in self.plan.layout.stack(id) {
            let word = match item {
                | StackWord::Value(value) => self.emit_word(value)?,
                | StackWord::Tag(dtor) => {
                    self.builder.ins().iconst(types::I64, RuntimeWord::index(dtor.idx)? as i64)
                }
            };
            self.push_temp(word);
        }
        Ok(())
    }

    fn push_rooted_prefix(&mut self, prefix: Range<usize>) {
        let count = prefix.len();
        if count == 0 {
            return;
        }
        self.ensure_sps_space(count);
        let sp = self.current_sp();
        for (idx, &var) in self.temp_vars[prefix].iter().rev().enumerate() {
            let word = self.builder.use_var(var);
            self.builder.ins().store(MemFlagsData::trusted(), word, sp, (idx * 8) as i32);
        }
        let next_sp = self.builder.ins().iadd_imm_s(sp, (count * 8) as i64);
        self.set_sp(next_sp);
    }

    pub(crate) fn emit_stack(&mut self, id: StackId) -> Result<(), EmitError> {
        let temp_base = self.temp_vars.len();
        self.eval_stack_words(id)?;
        self.push_rooted_prefix(temp_base..self.temp_vars.len());
        self.temp_vars.truncate(temp_base);
        Ok(())
    }

    pub(crate) fn emit_word(&mut self, id: ValueId) -> Result<ClifValue, EmitError> {
        match self.emit_value(id)? {
            | EvalValue::Word(w) => Ok(w),
            | EvalValue::Unboxed(_) => {
                unreachable!("unboxed value appeared where single machine word was expected")
            }
        }
    }

    pub(crate) fn emit_value(&mut self, id: ValueId) -> Result<EvalValue, EmitError> {
        zydeco_foundation::stack::maybe_grow(|| self.emit_value_inner(id))
    }

    fn emit_value_inner(&mut self, id: ValueId) -> Result<EvalValue, EmitError> {
        let unboxed = self.plan.layout.unboxing().values.contains(id);
        match self.arena.inner.values[&id].clone() {
            | Value::Hole(_) | Value::Triv(_) => {
                Ok(EvalValue::Word(self.builder.ins().iconst(types::I64, UNIT_WORD as i64)))
            }
            | Value::Var(def) => {
                if let Some(&case_index) = self.plan.case_labels.get(&def) {
                    let fref = self.func_ref(self.symbols.cases[case_index]);
                    return Ok(EvalValue::Word(self.builder.ins().func_addr(types::I64, fref)));
                }
                if let Some(ty) = self.raw_scalars.get(def) {
                    let raw = self.use_raw_var(def)?;
                    return Ok(EvalValue::Word(scalar::encode_scalar(self, ty, raw)));
                }
                let vars = self.def_vars.get(&def).ok_or(EmitError::MissingVariable(def))?.clone();
                if self.plan.layout.unboxing().unboxed_vars.contains_key(def) {
                    let words = vars.into_iter().map(|v| self.builder.use_var(v)).collect();
                    Ok(EvalValue::Unboxed(words))
                } else {
                    Ok(EvalValue::Word(self.builder.use_var(vars[0])))
                }
            }
            | Value::Ext(ValueExt::Block(block)) => {
                let &case_index = self
                    .plan
                    .case_labels
                    .get(&block.label)
                    .ok_or(EmitError::MissingLabel(block.label))?;
                let fref = self.func_ref(self.symbols.cases[case_index]);
                Ok(EvalValue::Word(self.builder.ins().func_addr(types::I64, fref)))
            }
            | Value::Ext(ValueExt::ClosurePackage(sps::ClosurePackage { environment, code })) => {
                if !unboxed
                    && self.plan.strategy != RepresentationStrategy::Boxed
                    && let Some(label) = self.arena.inner.static_closure_label(id)
                {
                    let &case =
                        self.plan.case_labels.get(&label).ok_or(EmitError::MissingLabel(label))?;
                    let data = self.symbols.static_closure(self.module, case)?;
                    return Ok(EvalValue::Word(self.data_addr(data)));
                }
                let temp_base = self.temp_vars.len();
                let env_w = self.emit_word(environment)?;
                let env_var = self.push_temp(env_w);
                let code_w = self.emit_word(code)?;
                let code_var = self.push_temp(code_w);
                if unboxed {
                    let e = self.builder.use_var(env_var);
                    let c = self.builder.use_var(code_var);
                    self.temp_vars.truncate(temp_base);
                    return Ok(EvalValue::Unboxed(vec![e, c]));
                }
                let ptr = self.emit_alloc(ALLOC_KIND_SCANNED, sps::ClosurePackage::FIELDS);
                let e = self.builder.use_var(env_var);
                let c = self.builder.use_var(code_var);
                self.temp_vars.truncate(temp_base);
                self.builder.ins().store(
                    MemFlagsData::trusted(),
                    e,
                    ptr,
                    ClosureField::Environment.offset() as i32,
                );
                self.builder.ins().store(
                    MemFlagsData::trusted(),
                    c,
                    ptr,
                    ClosureField::Code.offset() as i32,
                );
                Ok(EvalValue::Word(ptr))
            }
            | Value::Ctor(sps::Ctor(ctor, body)) => {
                if let Some(tag) = self.arena.inner.nullary_ctor_tag(id) {
                    let imm = RuntimeWord::index(tag)? as i64;
                    return Ok(EvalValue::Word(self.builder.ins().iconst(types::I64, imm)));
                }
                if self.plan.layout.unboxing().inline_ctor_payloads.contains(body)
                    && let Value::VCons(sps::VCons { items }) =
                        self.arena.inner.values[&body].clone()
                {
                    return self.emit_inline_ctor(ctor.idx, items);
                }
                let temp_base = self.temp_vars.len();
                let body_w = self.emit_word(body)?;
                let body_var = self.push_temp(body_w);
                let ptr = self.emit_alloc(ALLOC_KIND_SCANNED, 2);
                let reloaded = self.builder.use_var(body_var);
                self.temp_vars.truncate(temp_base);
                let tag_imm = self
                    .builder
                    .ins()
                    .iconst(types::I64, RuntimeWord::heap_ctor_tag(ctor.idx, false)? as i64);
                self.builder.ins().store(MemFlagsData::trusted(), tag_imm, ptr, 0);
                self.builder.ins().store(MemFlagsData::trusted(), reloaded, ptr, 8);
                Ok(EvalValue::Word(ptr))
            }
            | Value::VCons(sps::VCons { items }) => self.emit_vcons(items, unboxed),
            | Value::Literal(lit) => self.emit_literal(id, lit).map(EvalValue::Word),
            | Value::Primitive(_) => scalar::emit_scalar_call(self, id).map(EvalValue::Word),
            | Value::AddrOffset(sps::AddrOffset { base, displacement }) => {
                let (raw_off, _) = scalar::emit_raw_scalar(
                    self,
                    displacement,
                    ScalarType::Integer(IntegerType::Int),
                )?;
                let base_w = self.emit_word(base)?;
                Ok(EvalValue::Word(self.builder.ins().iadd(base_w, raw_off)))
            }
        }
    }

    fn emit_inline_ctor(
        &mut self, ctor_idx: usize, items: Vec<ValueId>,
    ) -> Result<EvalValue, EmitError> {
        let temp_base = self.temp_vars.len();
        let arity = items.len();
        let mut vars = Vec::with_capacity(arity);
        for item in items {
            let w = self.emit_word(item)?;
            vars.push(self.push_temp(w));
        }
        let ptr = self.emit_alloc(ALLOC_KIND_SCANNED, 1 + arity);
        let tag_imm = self
            .builder
            .ins()
            .iconst(types::I64, RuntimeWord::heap_ctor_tag(ctor_idx, true)? as i64);
        self.builder.ins().store(MemFlagsData::trusted(), tag_imm, ptr, 0);
        for (index, var) in vars.into_iter().enumerate() {
            let word = self.builder.use_var(var);
            self.builder.ins().store(MemFlagsData::trusted(), word, ptr, ((index + 1) * 8) as i32);
        }
        self.temp_vars.truncate(temp_base);
        Ok(EvalValue::Word(ptr))
    }

    fn emit_vcons(&mut self, items: Vec<ValueId>, unboxed: bool) -> Result<EvalValue, EmitError> {
        let temp_base = self.temp_vars.len();
        let arity = items.len();
        let mut vars = Vec::with_capacity(arity);
        for item in items {
            let w = self.emit_word(item)?;
            vars.push(self.push_temp(w));
        }
        if unboxed {
            let words = vars.into_iter().map(|v| self.builder.use_var(v)).collect();
            self.temp_vars.truncate(temp_base);
            return Ok(EvalValue::Unboxed(words));
        }
        let ptr = self.emit_alloc(ALLOC_KIND_SCANNED, arity);
        for (index, var) in vars.into_iter().enumerate() {
            let word = self.builder.use_var(var);
            self.builder.ins().store(MemFlagsData::trusted(), word, ptr, (index * 8) as i32);
        }
        self.temp_vars.truncate(temp_base);
        Ok(EvalValue::Word(ptr))
    }

    fn emit_literal(&mut self, id: ValueId, lit: Literal) -> Result<ClifValue, EmitError> {
        match lit {
            | Literal::Integer(int) => match int.encode_runtime()? {
                | zydeco_syntax::word::EncodedScalar::Immediate(w) => {
                    Ok(self.builder.ins().iconst(types::I64, w as i64))
                }
                | zydeco_syntax::word::EncodedScalar::Boxed(bits) => {
                    Ok(self.emit_alloc_opaque_const(bits as i64))
                }
            },
            | Literal::Float(flt) => match flt.encode_runtime() {
                | zydeco_syntax::word::EncodedScalar::Immediate(w) => {
                    Ok(self.builder.ins().iconst(types::I64, w as i64))
                }
                | zydeco_syntax::word::EncodedScalar::Boxed(bits) => {
                    Ok(self.emit_alloc_opaque_const(bits as i64))
                }
            },
            | Literal::String(_) => {
                let &idx = self.plan.string_indices.get(&id).expect("string literal planned");
                Ok(self.data_addr(self.symbols.strings[idx]))
            }
            | Literal::Char(ch) => {
                Ok(self.builder.ins().iconst(types::I64, RuntimeWord::index(ch as usize)? as i64))
            }
        }
    }

    fn emit_alloc_opaque_const(&mut self, raw_bits: i64) -> ClifValue {
        let ptr = self.emit_alloc(ALLOC_KIND_OPAQUE, 1);
        let bits = self.builder.ins().iconst(types::I64, raw_bits);
        self.builder.ins().store(MemFlagsData::trusted(), bits, ptr, 0);
        ptr
    }

    fn pattern_contains_ctor(&self, pat_id: VPatId) -> bool {
        let mut stack = vec![pat_id];
        while let Some(id) = stack.pop() {
            match &self.arena.inner.vpats[&id] {
                | ValuePattern::Ctor(_) => return true,
                | ValuePattern::Alias(sps::Alias(pats)) => stack.extend(pats.iter().copied()),
                | ValuePattern::VCons(sps::VCons { items }) => stack.extend(items.iter().copied()),
                | ValuePattern::Hole(_) | ValuePattern::Triv(_) | ValuePattern::Var(_) => {}
            }
        }
        false
    }

    fn bind_words_to_patterns(
        &mut self, pats: Vec<VPatId>, words: Vec<Option<ClifValue>>,
    ) -> Result<(), EmitError> {
        let has_ctor = pats.iter().any(|&pat| self.pattern_contains_ctor(pat));
        if !has_ctor {
            for (pat, word) in pats.into_iter().zip(words) {
                if let Some(w) = word {
                    self.bind_pattern(pat, EvalValue::Word(w))?;
                }
            }
            return Ok(());
        }
        let temp_base = self.temp_vars.len();
        let vars: Vec<Option<Variable>> =
            words.into_iter().map(|w| w.map(|v| self.push_temp(v))).collect();
        for (pat, var) in pats.into_iter().zip(vars) {
            if let Some(var) = var {
                let w = self.builder.use_var(var);
                self.bind_pattern(pat, EvalValue::Word(w))?;
            }
        }
        self.temp_vars.truncate(temp_base);
        Ok(())
    }

    pub(crate) fn bind_pattern(
        &mut self, pat_id: VPatId, value: EvalValue,
    ) -> Result<(), EmitError> {
        zydeco_foundation::stack::maybe_grow(|| self.bind_pattern_inner(pat_id, value))
    }

    fn bind_pattern_inner(&mut self, pat_id: VPatId, value: EvalValue) -> Result<(), EmitError> {
        match (self.arena.inner.vpats[&pat_id].clone(), value) {
            | (ValuePattern::Hole(_) | ValuePattern::Triv(_), _) => Ok(()),
            | (ValuePattern::Var(def), EvalValue::Word(w)) => {
                debug_assert!(
                    !self.raw_scalars.contains(def),
                    "raw scalar def bound as boxed word"
                );
                let var = *self
                    .def_vars
                    .entry(def)
                    .or_insert_with(|| vec![self.builder.declare_var(types::I64)])
                    .first()
                    .unwrap();
                self.builder.def_var(var, w);
                self.defined_defs.insert(def);
                Ok(())
            }
            | (ValuePattern::Var(def), EvalValue::Unboxed(words)) => {
                if self.plan.layout.unboxing().unboxed_vars.get(def).copied() != Some(words.len()) {
                    return Err(EmitError::InvalidUnboxingPattern(pat_id));
                }
                let vars = self.def_vars.entry(def).or_insert_with(|| {
                    (0..words.len()).map(|_| self.builder.declare_var(types::I64)).collect()
                });
                let vars_cloned = vars.clone();
                for (var, word) in vars_cloned.into_iter().zip(words) {
                    self.builder.def_var(var, word);
                }
                self.defined_defs.insert(def);
                Ok(())
            }
            | (ValuePattern::VCons(sps::VCons { items }), EvalValue::Unboxed(words)) => {
                if !self.plan.layout.unboxing().patterns.contains(pat_id)
                    || items.len() != words.len()
                {
                    return Err(EmitError::InvalidUnboxingPattern(pat_id));
                }
                let loaded = words.into_iter().map(Some).collect();
                self.bind_words_to_patterns(items, loaded)
            }
            | (ValuePattern::Alias(sps::Alias(pats)), EvalValue::Unboxed(words)) => {
                if !self.pattern_contains_ctor(pat_id) {
                    for pat in pats {
                        self.bind_pattern(pat, EvalValue::Unboxed(words.clone()))?;
                    }
                    return Ok(());
                }
                let temp_base = self.temp_vars.len();
                let vars: Vec<Variable> = words.into_iter().map(|w| self.push_temp(w)).collect();
                for pat in pats {
                    let reloaded = vars.iter().map(|&v| self.builder.use_var(v)).collect();
                    self.bind_pattern(pat, EvalValue::Unboxed(reloaded))?;
                }
                self.temp_vars.truncate(temp_base);
                Ok(())
            }
            | (_, EvalValue::Unboxed(_)) => Err(EmitError::InvalidUnboxingPattern(pat_id)),
            | (ValuePattern::Alias(sps::Alias(pats)), EvalValue::Word(w)) => {
                if !self.pattern_contains_ctor(pat_id) {
                    for pat in pats {
                        self.bind_pattern(pat, EvalValue::Word(w))?;
                    }
                    return Ok(());
                }
                let temp_base = self.temp_vars.len();
                let var = self.push_temp(w);
                for pat in pats {
                    let reloaded = self.builder.use_var(var);
                    self.bind_pattern(pat, EvalValue::Word(reloaded))?;
                }
                self.temp_vars.truncate(temp_base);
                Ok(())
            }
            | (ValuePattern::VCons(sps::VCons { items }), EvalValue::Word(w)) => {
                let loaded = items
                    .iter()
                    .enumerate()
                    .map(|(index, &pat)| {
                        if matches!(
                            self.arena.inner.vpats[&pat],
                            ValuePattern::Hole(_) | ValuePattern::Triv(_)
                        ) {
                            None
                        } else {
                            Some(self.builder.ins().load(
                                types::I64,
                                MemFlagsData::trusted(),
                                w,
                                (index * 8) as i32,
                            ))
                        }
                    })
                    .collect();
                self.bind_words_to_patterns(items, loaded)
            }
            | (ValuePattern::Ctor(sps::Ctor(ctor, body)), EvalValue::Word(w)) => {
                let expected = ctor.idx as i64;
                let (raw_idx, is_inline) = self.decode_ctor_tag(w);
                let ok = self.builder.ins().icmp_imm_s(IntCC::Equal, raw_idx, expected);
                let ok_block = self.builder.create_block();
                let fail_block = self.builder.create_block();
                self.builder.set_cold_block(fail_block);
                self.builder.ins().brif(ok, ok_block, &[], fail_block, &[]);

                self.builder.switch_to_block(fail_block);
                self.emit_fail(RuntimeFailure::PatternMatch);

                self.builder.switch_to_block(ok_block);
                self.bind_ctor_payload(w, is_inline, body)
            }
        }
    }
}
