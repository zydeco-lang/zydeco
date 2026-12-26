use std::collections::{HashMap, HashSet};

use crate::{
    DataSymbol, ENTRY_SYMBOL, EncodedScalar, FuncRef, HostImport, HostSections, Limits,
    PointerLocal, ProductFields, RelocFunction, RuntimeFailure, RuntimeWord, StaticString,
    StringTable, TableSymbol, WORD_MEMORY, WasmEmitError, WasmModule, WasmObjectBuilder,
    WasmRuntimeFailure, WordEmitter, WordError,
};
use thiserror::Error;
use wasm_encoder::{BlockType, Instruction as WasmInstruction, MemArg, ValType};
use zydeco_abi::{DirectTextOp, HostCallMode};
use zydeco_machine::{
    closure::{Closure, ClosureField},
    transfer::TransferField,
};
use zydeco_stackir::SpsLowProgram;
use zydeco_stackir::low::{
    LocalUnboxing,
    layout::{CallLayout, ClosedLabelTransport, JumpSlot, LayoutError, StackWord},
    representation::{RepresentationPolicy, RepresentationStrategy},
    scalar::ScalarPlans,
    syntax::{
        self as sps, Block, CompuId, Computation, DefId, StackId, VPatId, ValueId, ValuePattern,
    },
};
use zydeco_syntax::{HostOp, Literal};

const CASE_TYPE: u32 = 0;
const PAIR_TYPE: u32 = 1;
const ENTRY_TYPE: u32 = 2;
const FIRST_IMPORT_TYPE: u32 = 3;

const CASES_ALIGNMENT: MemArg = MemArg { offset: 0, align: 2, memory_index: 0 };

/// Direct structured `SPS_l`-to-WebAssembly emitter.
pub struct Emitter<'a> {
    program: &'a SpsLowProgram,
    representation: RepresentationStrategy,
}

impl<'a> Emitter<'a> {
    pub fn new(program: &'a SpsLowProgram) -> Self {
        Self { program, representation: RepresentationStrategy::default() }
    }

    pub fn with_representation(mut self, strategy: RepresentationStrategy) -> Self {
        self.representation = strategy;
        self
    }

    pub fn run(self) -> Result<WasmModule, EmitError> {
        self.run_with_unboxing().map(|(module, _)| module)
    }

    /// Return only the unboxing decisions applied to this object.
    pub fn run_with_unboxing(self) -> Result<(WasmModule, LocalUnboxing), EmitError> {
        let plan = ModulePlan::new(self.program, self.representation)?;
        let module = plan.encode()?;
        Ok((module, plan.layout.into_unboxing().captures_only()))
    }
}

#[derive(Debug, Error)]
pub enum EmitError {
    #[error("SPS WebAssembly backend cannot find block label {0:?}")]
    MissingBlock(DefId),
    #[error("SPS WebAssembly backend cannot find local for variable {0:?}")]
    MissingVariable(DefId),
    #[error("SPS WebAssembly backend cannot find local for value {0:?}")]
    MissingValue(ValueId),
    #[error("SPS WebAssembly backend cannot find local for pattern {0:?}")]
    MissingPattern(VPatId),
    #[error("SPS WebAssembly backend cannot find static string data for value {0:?}")]
    MissingString(ValueId),
    #[error("SPS WebAssembly backend cannot find host import `{0}`")]
    MissingHostImport(HostOp),
    #[error("SPS WebAssembly backend cannot import native foreign symbol `{0}`")]
    UnsupportedForeignImport(String),
    #[error("invalid SPS coproduct match: constructor arms cannot be mixed with a catch-all arm")]
    InvalidCoprodMatch,
    #[error(transparent)]
    Layout(#[from] LayoutError),
    #[error(transparent)]
    Common(#[from] WasmEmitError),
}

impl From<WordError> for EmitError {
    fn from(error: WordError) -> Self {
        Self::Common(WasmEmitError::from(error))
    }
}

#[derive(Clone, Copy)]
struct Case {
    index: u32,
    label: Option<DefId>,
    entry: Option<sps::EntryParameters>,
    body: CompuId,
}

struct LocalPlan {
    variables: HashMap<DefId, u32>,
    values: HashMap<ValueId, u32>,
    patterns: HashMap<VPatId, u32>,
    // A continuation may need its tag after intervening code has reused the scratch locals.
    constructor_tag: Option<u32>,
    scratch_word: u32,
    scratch_payload: u32,
    result: u32,
    scratch_ptr: u32,
    scalar_base: u32,
    local_count: u32,
}

impl LocalPlan {
    fn for_case(plan: &ModulePlan<'_>, case: Case) -> Result<Self, EmitError> {
        let mut collector = CaseNodeCollector {
            plan,
            defs: HashSet::new(),
            values: HashSet::new(),
            patterns: HashSet::new(),
            visited_compus: HashSet::new(),
            scalar_count: 0,
        };
        let abi = case.entry.map(|entry| plan.layout.entry_abi(entry));
        if let Some(abi) = abi {
            for (_, pattern) in abi.bindings() {
                collector.visit_pattern(pattern);
            }
        }
        collector.visit_compu(case.body);

        let mut next = 1_u32;

        let mut defs = collector.defs.into_iter().collect::<Vec<_>>();
        defs.sort_unstable();
        let variables = Self::assign(defs, &mut next, "SPS variable count")?;

        let mut values = collector.values.into_iter().collect::<Vec<_>>();
        values.sort_unstable();
        let values = Self::assign(values, &mut next, "SPS value count")?;

        let mut patterns = collector.patterns.into_iter().collect::<Vec<_>>();
        patterns.sort_unstable();
        let patterns = Self::assign(patterns, &mut next, "SPS pattern count")?;

        let constructor_tag = if abi.is_some_and(|abi| abi.is_split()) {
            Some(Self::take(&mut next, "SPS local count")?)
        } else {
            None
        };
        let scratch_word = Self::take(&mut next, "SPS local count")?;
        let scratch_payload = Self::take(&mut next, "SPS local count")?;
        let result = Self::take(&mut next, "SPS local count")?;
        let scalar_base = next;
        for _ in 0..collector.scalar_count {
            Self::take(&mut next, "SPS scalar local count")?;
        }
        let local_count = next - 1;
        // A wasm32 address for a host transfer record or a byte array.
        let scratch_ptr = next;

        Ok(Self {
            variables,
            values,
            patterns,
            constructor_tag,
            scratch_word,
            scratch_payload,
            result,
            scratch_ptr,
            scalar_base,
            local_count,
        })
    }

    fn assign<Id: Eq + std::hash::Hash>(
        ids: Vec<Id>, next: &mut u32, what: &'static str,
    ) -> Result<HashMap<Id, u32>, EmitError> {
        ids.into_iter().map(|id| Self::take(next, what).map(|local| (id, local))).collect()
    }

    fn take(next: &mut u32, what: &'static str) -> Result<u32, EmitError> {
        let local = *next;
        *next = next.checked_add(1).ok_or(WasmEmitError::Limit { what, value: usize::MAX })?;
        Ok(local)
    }

    fn variable(&self, def: DefId) -> Result<u32, EmitError> {
        self.variables.get(&def).copied().ok_or(EmitError::MissingVariable(def))
    }

    fn value(&self, value: ValueId) -> Result<u32, EmitError> {
        self.values.get(&value).copied().ok_or(EmitError::MissingValue(value))
    }

    fn pattern(&self, pattern: VPatId) -> Result<u32, EmitError> {
        self.patterns.get(&pattern).copied().ok_or(EmitError::MissingPattern(pattern))
    }

    /// The pointer temporary shared by the word-emission sequences.
    fn pointer(&self) -> PointerLocal {
        PointerLocal(self.scratch_word)
    }
}

struct CaseNodeCollector<'a> {
    plan: &'a ModulePlan<'a>,
    defs: HashSet<DefId>,
    values: HashSet<ValueId>,
    patterns: HashSet<VPatId>,
    visited_compus: HashSet<CompuId>,
    scalar_count: usize,
}

impl CaseNodeCollector<'_> {
    fn visit_compu(&mut self, root: CompuId) {
        let mut work = vec![root];
        while let Some(id) = work.pop() {
            if !self.visited_compus.insert(id) {
                continue;
            }
            if let Some(call) = self.plan.scalars.memory(id) {
                self.scalar_count = self.scalar_count.max(call.kernel.definitions());
                for binding in &call.address_bindings {
                    self.visit_value(binding.value);
                    self.visit_pattern(binding.binder);
                }
                for &input in &call.inputs {
                    self.visit_value(input);
                }
                self.visit_value(call.store_address);
                for &load_address in &call.load_addresses {
                    self.visit_value(load_address);
                }
                work.push(call.next);
                continue;
            }
            match &self.plan.arena.compus[&id] {
                | Computation::Memory(sps::MemoryStep::Load { address, result, next, .. }) => {
                    self.visit_value(*address);
                    self.visit_pattern(*result);
                    work.push(*next);
                }
                | Computation::Memory(sps::MemoryStep::Store { address, value, next, .. }) => {
                    self.visit_value(*value);
                    self.visit_value(*address);
                    work.push(*next);
                }
                | Computation::Hole(sps::SHole(stack)) => {
                    self.visit_stack(*stack);
                }
                | Computation::Ext(sps::CompuExt::LetLabel(sps::LetLabel {
                    kind,
                    body,
                    tail,
                    ..
                })) => match kind {
                    | sps::LabelKind::Local => {
                        work.push(*body);
                        work.push(*tail);
                    }
                    | sps::LabelKind::Closed => work.push(*tail),
                },
                | Computation::Ext(sps::CompuExt::JumpLabel(sps::JumpLabel { stack, .. })) => {
                    self.visit_stack(*stack);
                }
                | Computation::Ext(sps::CompuExt::Jump(sps::Jump { target, argument, stack })) => {
                    self.visit_value(self.plan.layout.jump_abi(*argument).value());
                    self.visit_stack(*stack);
                    self.visit_value(*target);
                }
                | Computation::ProductMatch(sps::SProductMatch { scrut, binder, body }) => {
                    self.visit_value(*scrut);
                    self.visit_pattern(*binder);
                    work.push(*body);
                }
                | Computation::Compare(sps::CompareBranch {
                    operands,
                    when_true,
                    when_false,
                    ..
                }) => {
                    for &operand in operands {
                        self.visit_value(operand);
                    }
                    work.push(*when_true);
                    work.push(*when_false);
                }
                | Computation::CoprodMatch(sps::SCoprodMatch { scrut, arms }) => {
                    self.visit_value(*scrut);
                    for arm in arms {
                        self.visit_pattern(arm.binder);
                        work.push(arm.tail);
                    }
                }
                | Computation::LetValue(sps::LetValue { binder, bindee, tail }) => {
                    if !self.plan.scalars.elided(id) {
                        self.visit_value(*bindee);
                        self.visit_pattern(*binder);
                    }
                    work.push(*tail);
                }
                | Computation::LetStack(sps::LetStack { bindee, tail, .. })
                | Computation::LetArg(sps::LetArg { bindee, tail, .. }) => {
                    self.visit_stack(*bindee);
                    if let Computation::LetArg(sps::LetArg {
                        binder: sps::Cons(binder, _), ..
                    }) = &self.plan.arena.compus[&id]
                    {
                        self.visit_pattern(*binder);
                    }
                    work.push(*tail);
                }
                | Computation::CoCase(sps::SCoMatch { scrut, arms }) => {
                    self.visit_stack(*scrut);
                    for arm in arms {
                        work.push(arm.tail);
                    }
                }
                | Computation::Ext(sps::CompuExt::OpenClosure(sps::OpenClosure {
                    package,
                    environment,
                    code,
                    body,
                })) => {
                    self.visit_value(*package);
                    self.visit_pattern(*environment);
                    self.visit_pattern(*code);
                    work.push(*body);
                }
                | Computation::Ext(sps::CompuExt::OpenContinuation(sps::OpenContinuation {
                    package,
                    code,
                    body,
                })) => {
                    self.visit_stack(*package);
                    self.visit_pattern(*code);
                    work.push(*body);
                }
                | Computation::ExternCall(sps::ExternCall { stack, .. }) => {
                    self.visit_stack(*stack);
                }
            }
        }
    }

    fn visit_value(&mut self, root: ValueId) {
        let mut work = vec![root];
        while let Some(id) = work.pop() {
            if !self.values.insert(id) {
                continue;
            }
            match &self.plan.arena.values[&id] {
                | sps::Value::Var(def) => {
                    if !self.plan.labels.contains_key(def) {
                        self.defs.insert(*def);
                    }
                }
                | sps::Value::Ext(sps::ValueExt::ClosurePackage(sps::ClosurePackage {
                    environment,
                    code,
                })) => {
                    if !self.plan.closures.contains_key(&id) {
                        work.push(*environment);
                        work.push(*code);
                    }
                }
                | sps::Value::Ctor(sps::Ctor(_, body)) => {
                    if self.plan.arena.nullary_ctor_tag(id).is_none() {
                        work.push(*body);
                    }
                }
                | sps::Value::VCons(sps::VCons { items, .. }) => {
                    work.extend(items.iter().copied());
                }
                | sps::Value::AddrOffset(sps::AddrOffset { base, displacement }) => {
                    work.push(*base);
                    work.push(*displacement);
                }
                | sps::Value::Primitive(_) => {
                    let call = self.plan.scalars.call(id);
                    self.scalar_count = self.scalar_count.max(call.program.representations().len());
                    work.extend(call.inputs.iter().copied());
                }
                | sps::Value::Hole(_)
                | sps::Value::Triv(_)
                | sps::Value::Literal(_)
                | sps::Value::Ext(sps::ValueExt::Block(_)) => {}
            }
        }
    }

    fn visit_stack(&mut self, root: StackId) {
        for word in self.plan.layout.stack(root) {
            if let StackWord::Value(value) = word {
                self.visit_value(value);
            }
        }
    }

    fn visit_pattern(&mut self, root: VPatId) {
        let mut work = vec![root];
        while let Some(id) = work.pop() {
            if !self.patterns.insert(id) {
                continue;
            }
            match &self.plan.arena.vpats[&id] {
                | ValuePattern::Hole(_) | ValuePattern::Triv(_) => {}
                | ValuePattern::Var(def) => {
                    self.defs.insert(*def);
                }
                | ValuePattern::Ctor(sps::Ctor(_, body)) => {
                    work.push(*body);
                }
                | ValuePattern::Alias(sps::Alias(patterns)) => {
                    work.extend(patterns.iter().copied());
                }
                | ValuePattern::VCons(sps::VCons { items, .. }) => {
                    work.extend(items.iter().copied());
                }
            }
        }
    }
}

struct ModulePlan<'p> {
    arena: &'p sps::SpsLowInnerArena,
    layout: CallLayout<'p>,
    cases: Vec<Case>,
    labels: HashMap<DefId, u32>,
    strings: HashMap<ValueId, StaticString>,
    string_data: Vec<u8>,
    closures: HashMap<ValueId, u32>,
    closure_data: Vec<u8>,
    host_imports: Vec<HostImport>,
    host_functions: HashMap<HostOp, usize>,
    import_count: u32,
    scalars: ScalarPlans,
}

#[derive(Clone, Copy)]
struct DataSymbols {
    cases: DataSymbol,
    strings: Option<DataSymbol>,
    closures: Option<DataSymbol>,
}

impl<'p> ModulePlan<'p> {
    // Every Wasm case takes just the stack depth, under every representation policy.
    const CLOSED_LABEL_TRANSPORT: ClosedLabelTransport<'static> = ClosedLabelTransport::StackOnly;

    fn new(
        program: &'p SpsLowProgram, strategy: RepresentationStrategy,
    ) -> Result<Self, EmitError> {
        let arena = &program.arena().inner;
        let layout = CallLayout::new(program, &strategy)?;
        let mut blocks = arena
            .values
            .iter()
            .filter_map(|(_, value)| match value {
                | sps::Value::Ext(sps::ValueExt::Block(block)) => Some(block.clone()),
                | _ => None,
            })
            .collect::<Vec<_>>();
        blocks.sort_by_key(|block| block.label);

        // A closed label reads no variable, so it runs as a case of its own like a block.
        let mut closed_labels = arena
            .compus
            .iter()
            .filter_map(|(_, compu)| match compu {
                | Computation::Ext(sps::CompuExt::LetLabel(sps::LetLabel {
                    label,
                    kind: sps::LabelKind::Closed,
                    body,
                    ..
                })) => Some((*label, Self::CLOSED_LABEL_TRANSPORT.body(*body))),
                | _ => None,
            })
            .collect::<Vec<_>>();
        closed_labels.sort_by_key(|(label, _)| *label);

        let root = Case { index: 0, label: None, entry: None, body: program.root() };
        let block_cases = blocks
            .into_iter()
            .map(|Block { label, entry, body }| (label, Some(entry), body))
            .chain(closed_labels.into_iter().map(|(label, body)| (label, None, body)))
            .enumerate()
            .map(|(offset, (label, entry, body))| {
                let index = Limits::u32(offset + 1, "SPS block count")?;
                Ok(Case { index, label: Some(label), entry, body })
            })
            .collect::<Result<Vec<_>, EmitError>>()?;
        let cases = std::iter::once(root).chain(block_cases).collect::<Vec<_>>();
        let labels: HashMap<_, _> =
            cases.iter().filter_map(|case| case.label.map(|label| (label, case.index))).collect();

        let mut string_values = arena
            .values
            .iter()
            .filter_map(|(id, value)| {
                matches!(value, sps::Value::Literal(Literal::String(_))).then_some(id)
            })
            .collect::<Vec<_>>();
        string_values.sort_unstable();
        let string_entries = string_values.into_iter().map(|value| {
            let sps::Value::Literal(Literal::String(string)) = &arena.values[&value] else {
                unreachable!("string value collection changed during planning")
            };
            (value, string.clone())
        });
        let (string_data, strings) = StringTable::build(string_entries)?;

        let mut closures = HashMap::new();
        let mut closure_data = Vec::new();
        if strategy != RepresentationStrategy::Boxed {
            let mut packages = arena
                .values
                .iter()
                .filter_map(|(id, _)| arena.static_closure_label(id).map(|label| (id, label)))
                .collect::<Vec<_>>();
            packages.sort_unstable();
            for (id, label) in packages {
                let offset = Limits::u32(closure_data.len(), "static closure offset")?;
                closures.insert(id, offset);
                // Only .rodata.cases needs table relocations. Closure code is a tagged case index.
                let index = *labels.get(&label).ok_or(EmitError::MissingBlock(label))?;
                let closure =
                    Closure { environment: RuntimeWord::index(0)?, code: RuntimeWord::code(index) };
                for word in closure.into_words() {
                    closure_data.extend_from_slice(&word.to_le_bytes());
                }
            }
        }

        let first_host_function = HostSections::IMPORT_COUNT;
        let builtins = arena
            .compus
            .iter()
            .filter_map(|(_, compu)| match compu {
                | sps::Computation::ExternCall(sps::ExternCall {
                    function: sps::ExternalFunction::Host(role),
                    ..
                }) if DirectTextOp::from_host(*role).is_none() => Some(*role),
                | _ => None,
            })
            .collect::<std::collections::BTreeSet<_>>();
        let mut by_name = std::collections::BTreeMap::new();
        let mut unique_roles = Vec::new();
        let mut host_functions = std::collections::HashMap::new();
        for role in builtins {
            let host_name = role.host_name();
            let index = match by_name.get(&host_name) {
                | Some(&index) => index,
                | None => {
                    let index = unique_roles.len();
                    by_name.insert(host_name, index);
                    unique_roles.push(role);
                    index
                }
            };
            host_functions.insert(role, index);
        }
        let host_imports = unique_roles
            .iter()
            .copied()
            .enumerate()
            .map(|(offset, role)| {
                let offset = Limits::u32(offset, "host import count")?;
                Ok(HostImport { function: FuncRef(first_host_function + offset), role })
            })
            .collect::<Result<Vec<_>, EmitError>>()?;
        let import_count = first_host_function
            .checked_add(Limits::u32(host_imports.len(), "host import count")?)
            .ok_or(WasmEmitError::Limit { what: "host import count", value: host_imports.len() })?;
        let scalars = ScalarPlans::new(program, strategy.scalar_boxing());

        Ok(Self {
            arena,
            layout,
            cases,
            labels,
            strings,
            string_data,
            closures,
            closure_data,
            host_imports,
            host_functions,
            import_count,
            scalars,
        })
    }

    fn pair_function(&self) -> FuncRef {
        FuncRef(self.import_count)
    }

    fn case_function(&self, index: u32) -> FuncRef {
        FuncRef(self.import_count + 1 + index)
    }

    fn entry_function(&self) -> Result<FuncRef, EmitError> {
        Ok(FuncRef(self.import_count + 1 + Limits::u32(self.cases.len(), "SPS block count")?))
    }

    fn label(&self, label: DefId) -> Result<u32, EmitError> {
        self.labels.get(&label).copied().ok_or(EmitError::MissingBlock(label))
    }

    fn closed_call(&self, label: DefId, stack: StackId) -> Result<(FuncRef, StackId), EmitError> {
        let case = self.label(label)?;
        if self.cases[case as usize].entry.is_some() {
            return Err(EmitError::MissingBlock(label));
        }
        let (_, rest) = Self::CLOSED_LABEL_TRANSPORT.arguments(&self.layout, stack);
        Ok((self.case_function(case), rest))
    }

    fn string(&self, value: ValueId) -> Result<StaticString, EmitError> {
        self.strings.get(&value).copied().ok_or(EmitError::MissingString(value))
    }

    fn host(&self, role: HostOp) -> Result<HostImport, EmitError> {
        self.host_functions
            .get(&role)
            .map(|index| self.host_imports[*index])
            .ok_or(EmitError::MissingHostImport(role))
    }

    fn encode(&self) -> Result<WasmModule, EmitError> {
        let mut builder = WasmObjectBuilder::new();
        builder.types_mut().ty().function([ValType::I64], []);
        builder.types_mut().ty().function([ValType::I64, ValType::I64], [ValType::I64]);
        builder.types_mut().ty().function([], []);
        HostSections::append_imports(&mut builder, FIRST_IMPORT_TYPE, &self.host_imports);

        let pair_ref = builder.add_function("sps.pair", false, PAIR_TYPE, Self::encode_pair());
        debug_assert_eq!(pair_ref, self.pair_function());

        let case_count = Limits::u32(self.cases.len(), "SPS block count")?;
        let symbols = DataSymbols {
            cases: builder.add_data_segment(
                ".rodata.cases",
                2,
                vec![0_u8; 4 * case_count as usize],
            ),
            strings: (!self.string_data.is_empty()).then(|| {
                builder.add_data_segment(
                    ".rodata.strings",
                    WORD_MEMORY.align,
                    self.string_data.clone(),
                )
            }),
            closures: (!self.closure_data.is_empty()).then(|| {
                builder.add_data_segment(
                    ".rodata.closures",
                    WORD_MEMORY.align,
                    self.closure_data.clone(),
                )
            }),
        };

        for case in &self.cases {
            let body = CaseEncoder::encode(self, *case, symbols)?;
            let name = case
                .label
                .map_or_else(|| "sps.root".to_owned(), |_| format!("sps.case.{}", case.index));
            let case_ref = builder.add_function(name, false, CASE_TYPE, body);
            debug_assert_eq!(case_ref, self.case_function(case.index));
            builder.add_table_reloc(symbols.cases, case.index * 4, case_ref);
        }

        let entry_ref = builder.add_function(ENTRY_SYMBOL, true, ENTRY_TYPE, self.encode_entry());
        debug_assert_eq!(entry_ref, self.entry_function()?);

        Ok(WasmModule::new(builder.finish()?))
    }

    fn encode_pair() -> RelocFunction {
        let mut function = RelocFunction::new([(1, ValType::I32)]);
        function.instruction(&WasmInstruction::I32Const(2));
        function.call(HostSections::ALLOC_FUNCTION);
        function.instruction(&WasmInstruction::LocalTee(2));
        function.instruction(&WasmInstruction::LocalGet(0));
        function.instruction(&WasmInstruction::I64Store(WORD_MEMORY));
        function.instruction(&WasmInstruction::LocalGet(2));
        function.instruction(&WasmInstruction::LocalGet(1));
        function.instruction(&WasmInstruction::I64Store(ProductFields::word_at_const(1)));
        function.instruction(&WasmInstruction::LocalGet(2));
        function.instruction(&WasmInstruction::I64ExtendI32U);
        function.instruction(&WasmInstruction::End);
        function
    }

    fn encode_entry(&self) -> RelocFunction {
        let mut function = RelocFunction::new([]);
        function.instruction(&WasmInstruction::I64Const(0));
        function.return_call(self.case_function(0));
        function.instruction(&WasmInstruction::End);
        function
    }
}

struct CaseEncoder<'a> {
    plan: &'a ModulePlan<'a>,
    symbols: DataSymbols,
    locals: LocalPlan,
    function: RelocFunction,
    /// The number of structured control blocks around the current instruction.
    depth: u32,
    /// The depth inside the `block` of each local label in scope; jumps branch out of it.
    local_labels: HashMap<DefId, u32>,
}

impl<'a> CaseEncoder<'a> {
    fn encode(
        plan: &'a ModulePlan<'a>, case: Case, symbols: DataSymbols,
    ) -> Result<RelocFunction, EmitError> {
        let locals = LocalPlan::for_case(plan, case)?;
        let function = RelocFunction::new([(locals.local_count, ValType::I64), (1, ValType::I32)]);
        let mut encoder =
            Self { plan, symbols, locals, function, depth: 0, local_labels: HashMap::new() };
        if let Some(entry) = case.entry {
            for slot in plan.layout.entry_abi(entry).slots() {
                encoder.function.instruction(&WasmInstruction::LocalGet(0));
                encoder.pop_frame();
                if let Some((_, pattern)) = slot.binding() {
                    encoder.emit_pattern(pattern)?;
                } else {
                    let tag = encoder.locals.constructor_tag.expect("split entry has a tag local");
                    encoder.function.instruction(&WasmInstruction::LocalSet(tag));
                }
            }
        }
        encoder.emit_compu(case.body)?;
        encoder.function.instruction(&WasmInstruction::End);
        Ok(encoder.function)
    }

    /// Emit a computation nested in one more structured control block.
    fn emit_nested(&mut self, id: CompuId) -> Result<(), EmitError> {
        self.depth += 1;
        let result = self.emit_compu(id);
        self.depth -= 1;
        result
    }

    // Consume the depth on the operand stack. Leave the head there and bind the
    // residual depth as the new ambient stack in local 0.
    fn pop_frame(&mut self) {
        self.function.instruction(&WasmInstruction::LocalTee(0));
        self.function.call(HostSections::POP_FUNCTION);
        self.function.instruction(&WasmInstruction::LocalGet(0));
        self.function.instruction(&WasmInstruction::I64Const(1));
        self.function.instruction(&WasmInstruction::I64Sub);
        self.function.instruction(&WasmInstruction::LocalSet(0));
    }

    fn consume_argument(&mut self, binder: VPatId) -> Result<(), EmitError> {
        self.pop_frame();
        self.emit_pattern(binder)
    }

    // One arm per computation form is the clearest shape for this emitter.
    #[allow(clippy::too_many_lines)]
    fn emit_compu(&mut self, mut id: CompuId) -> Result<(), EmitError> {
        zydeco_foundation::stack::maybe_grow(|| {
            loop {
                if let Some(call) = self.plan.scalars.memory(id).cloned() {
                    self.emit_memory_kernel(&call)?;
                    id = call.next;
                    continue;
                }

                match self.plan.arena.compus[&id].clone() {
                    | Computation::Memory(sps::MemoryStep::Load {
                        scalar,
                        address,
                        result,
                        next,
                    }) => {
                        self.emit_value(address)?;
                        {
                            let mut words =
                                WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION);
                            words.raw_load(scalar);
                        }
                        self.function.instruction(&WasmInstruction::LocalSet(self.locals.result));
                        WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION)
                            .memory_encode(scalar, self.locals.result, self.locals.pointer());
                        self.emit_pattern(result)?;
                        id = next;
                    }
                    | Computation::Memory(sps::MemoryStep::Store {
                        scalar,
                        address,
                        value,
                        next,
                    }) => {
                        self.emit_value(value)?;
                        self.function.instruction(&WasmInstruction::Drop);
                        self.emit_value(address)?;
                        let local = self.locals.value(value)?;
                        WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION)
                            .memory_decode(scalar, local);
                        self.function.instruction(&WasmInstruction::LocalGet(local));
                        WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION)
                            .raw_store(scalar, self.locals.scratch_word);
                        id = next;
                    }
                    | Computation::Hole(sps::SHole(stack)) => {
                        self.emit_stack(stack)?;
                        self.function.instruction(&WasmInstruction::Drop);
                        self.function.instruction(&WasmInstruction::Unreachable);
                        break;
                    }
                    | Computation::Ext(sps::CompuExt::LetLabel(sps::LetLabel {
                        label,
                        kind,
                        recursive,
                        body,
                        tail,
                    })) => match kind {
                        // A local label's tail runs inside a `block`; a jump branches out of it into
                        // the label body that follows, keeping this function's locals as its frame.
                        | sps::LabelKind::Local if !recursive => {
                            self.function.instruction(&WasmInstruction::Block(BlockType::Empty));
                            self.local_labels.insert(label, self.depth + 1);
                            self.emit_nested(tail)?;
                            self.function.instruction(&WasmInstruction::End);
                            self.local_labels.remove(&label);
                            id = body;
                        }
                        // A recursive local label enters a structured `loop`, so self-jumps
                        // branch back to the loop header while keeping enclosing frame locals.
                        | sps::LabelKind::Local => {
                            self.function.instruction(&WasmInstruction::Block(BlockType::Empty));
                            self.local_labels.insert(label, self.depth + 1);
                            self.emit_nested(tail)?;
                            self.function.instruction(&WasmInstruction::End);
                            self.function.instruction(&WasmInstruction::Loop(BlockType::Empty));
                            self.local_labels.insert(label, self.depth + 1);
                            self.emit_nested(body)?;
                            self.function.instruction(&WasmInstruction::End);
                            self.local_labels.remove(&label);
                            break;
                        }
                        | sps::LabelKind::Closed => id = tail,
                    },
                    | Computation::Ext(sps::CompuExt::JumpLabel(sps::JumpLabel {
                        label,
                        stack,
                    })) => {
                        if let Some(&depth) = self.local_labels.get(&label) {
                            self.emit_stack(stack)?;
                            self.function.instruction(&WasmInstruction::LocalSet(0));
                            self.function.instruction(&WasmInstruction::Br(self.depth - depth));
                        } else {
                            let (target, rest) = self.plan.closed_call(label, stack)?;
                            self.emit_stack(rest)?;
                            self.function.return_call(target);
                        }
                        break;
                    }
                    | Computation::Ext(sps::CompuExt::Jump(sps::Jump {
                        target,
                        argument,
                        stack,
                    })) => {
                        let mut words = 0_usize;
                        for slot in self.plan.layout.jump_abi(argument).slots() {
                            match slot {
                                | JumpSlot::EncodedCtorTag(tag) => self
                                    .function
                                    .instruction(&WasmInstruction::I64Const(tag.encode()? as i64)),
                                | JumpSlot::Value(value) => self.emit_value(value)?,
                            }
                            words += 1;
                        }
                        self.emit_stack(stack)?;
                        for _ in 0..words {
                            self.function.call(HostSections::PUSH_FUNCTION);
                        }
                        if let Some(label) = self.plan.layout.direct_return(argument) {
                            self.function
                                .return_call(self.plan.case_function(self.plan.label(label)?));
                        } else {
                            self.emit_value(target)?;
                            self.emit_indirect_tail_call();
                        }
                        break;
                    }
                    | Computation::ProductMatch(sps::SProductMatch { scrut, binder, body }) => {
                        self.emit_value(scrut)?;
                        self.emit_pattern(binder)?;
                        id = body;
                    }
                    | Computation::Compare(sps::CompareBranch {
                        operation,
                        operands,
                        when_true,
                        when_false,
                    }) => {
                        for operand in operands.into_iter().rev() {
                            self.emit_value(operand)?;
                            self.function.instruction(&WasmInstruction::Drop);
                        }
                        WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION)
                            .comparison(
                                operation,
                                self.locals.value(operands[0])?,
                                self.locals.value(operands[1])?,
                            );
                        self.function.instruction(&WasmInstruction::If(BlockType::Empty));
                        self.emit_nested(when_true)?;
                        self.function.instruction(&WasmInstruction::Else);
                        self.emit_nested(when_false)?;
                        self.function.instruction(&WasmInstruction::End);
                        break;
                    }
                    | Computation::CoprodMatch(sps::SCoprodMatch { scrut, arms }) => {
                        self.emit_coprod_match(scrut, arms)?;
                        break;
                    }
                    | Computation::LetValue(sps::LetValue { binder, bindee, tail: body }) => {
                        if !self.plan.scalars.elided(id) {
                            self.emit_value(bindee)?;
                            self.emit_pattern(binder)?;
                        }
                        id = body;
                    }
                    | Computation::LetStack(sps::LetStack {
                        binder: sps::StackVar,
                        bindee,
                        tail: body,
                    }) => {
                        self.emit_stack(bindee)?;
                        self.function.instruction(&WasmInstruction::LocalSet(0));
                        id = body;
                    }
                    | Computation::LetArg(sps::LetArg {
                        binder: sps::Cons(binder, sps::StackVar),
                        bindee,
                        tail: body,
                    }) => {
                        self.emit_stack(bindee)?;
                        self.consume_argument(binder)?;
                        id = body;
                    }
                    | Computation::CoCase(sps::SCoMatch { scrut, arms }) => {
                        self.emit_stack(scrut)?;
                        self.pop_frame();
                        self.function
                            .instruction(&WasmInstruction::LocalSet(self.locals.scratch_word));
                        for sps::CoMatcher { dtor: sps::Cons(dtor, sps::StackVar), tail } in arms {
                            self.function
                                .instruction(&WasmInstruction::LocalGet(self.locals.scratch_word));
                            self.function.instruction(&WasmInstruction::I64Const(
                                RuntimeWord::index(dtor.idx)? as i64,
                            ));
                            self.function.instruction(&WasmInstruction::I64Eq);
                            self.function.instruction(&WasmInstruction::If(BlockType::Empty));
                            self.emit_nested(tail)?;
                            self.function.instruction(&WasmInstruction::End);
                        }
                        self.function.instruction(&WasmInstruction::Unreachable);
                        break;
                    }
                    | Computation::Ext(sps::CompuExt::OpenClosure(sps::OpenClosure {
                        package,
                        environment,
                        code,
                        body,
                    })) => {
                        self.emit_value(package)?;
                        self.function
                            .instruction(&WasmInstruction::LocalSet(self.locals.scratch_word));
                        self.load_closure_field(ClosureField::Environment);
                        self.emit_pattern(environment)?;
                        self.load_closure_field(ClosureField::Code);
                        self.emit_pattern(code)?;
                        id = body;
                    }
                    | Computation::Ext(sps::CompuExt::OpenContinuation(
                        sps::OpenContinuation { package, code, body },
                    )) => {
                        self.emit_stack(package)?;
                        self.consume_argument(code)?;
                        id = body;
                    }
                    | Computation::ExternCall(sps::ExternCall { function, stack }) => {
                        match function {
                            | sps::ExternalFunction::Host(function) => {
                                self.emit_extern(function, stack)?
                            }
                            | sps::ExternalFunction::Foreign(import) => {
                                return Err(EmitError::UnsupportedForeignImport(
                                    import.target.symbol.to_string(),
                                ));
                            }
                            | sps::ExternalFunction::Unit(import) => {
                                return Err(EmitError::UnsupportedForeignImport(
                                    import.target.symbol.to_string(),
                                ));
                            }
                        }
                        break;
                    }
                }
            }
            Ok(())
        })
    }

    fn constructor_fields(
        &mut self, scrut: ValueId, scrut_local: u32,
    ) -> Result<(u32, u32), EmitError> {
        if self.plan.layout.constructor_match(scrut) {
            let tag = self.locals.constructor_tag.expect("constructor match in its continuation");
            return Ok((tag, scrut_local));
        }

        // Immediate nullary constructors encode `RuntimeWord::index(tag)` with low bit 1;
        // non-nullary constructors are 8-byte aligned heap pointers with low bit 0.
        let tag_local = self.locals.scratch_word;
        let payload_local = self.locals.scratch_payload;
        self.function.instruction(&WasmInstruction::LocalGet(scrut_local));
        self.function.instruction(&WasmInstruction::I64Const(1));
        self.function.instruction(&WasmInstruction::I64And);
        self.function.instruction(&WasmInstruction::I64Eqz);
        self.function.instruction(&WasmInstruction::If(BlockType::Empty));
        self.load_local_word(scrut_local, 0);
        self.function.instruction(&WasmInstruction::LocalSet(tag_local));
        self.load_local_word(scrut_local, 1);
        self.function.instruction(&WasmInstruction::LocalSet(payload_local));
        self.function.instruction(&WasmInstruction::Else);
        self.function.instruction(&WasmInstruction::LocalGet(scrut_local));
        self.function.instruction(&WasmInstruction::LocalSet(tag_local));
        self.function.instruction(&WasmInstruction::I64Const(RuntimeWord::index(0)? as i64));
        self.function.instruction(&WasmInstruction::LocalSet(payload_local));
        self.function.instruction(&WasmInstruction::End);
        Ok((tag_local, payload_local))
    }

    fn emit_coprod_match(
        &mut self, scrut: ValueId, arms: Vec<sps::Matcher<VPatId, CompuId>>,
    ) -> Result<(), EmitError> {
        self.emit_value(scrut)?;
        self.function.instruction(&WasmInstruction::Drop);
        let scrut_local = self.locals.value(scrut)?;
        let constructors = arms
            .iter()
            .all(|arm| matches!(self.plan.arena.vpats[&arm.binder], ValuePattern::Ctor(_)));
        if constructors {
            let (tag_local, payload_local) = self.constructor_fields(scrut, scrut_local)?;
            for sps::Matcher { binder, tail } in arms {
                let ValuePattern::Ctor(sps::Ctor(ctor, body)) =
                    self.plan.arena.vpats[&binder].clone()
                else {
                    unreachable!("constructor-arm check changed during emission")
                };
                self.function.instruction(&WasmInstruction::LocalGet(tag_local));
                self.function
                    .instruction(&WasmInstruction::I64Const(RuntimeWord::index(ctor.idx)? as i64));
                self.function.instruction(&WasmInstruction::I64Eq);
                self.function.instruction(&WasmInstruction::If(BlockType::Empty));
                self.function.instruction(&WasmInstruction::LocalGet(payload_local));
                self.emit_pattern(body)?;
                self.emit_nested(tail)?;
                self.function.instruction(&WasmInstruction::End);
            }
            WasmRuntimeFailure::emit(RuntimeFailure::PatternMatch, &mut self.function);
        } else {
            let [sps::Matcher { binder, tail }] = arms.as_slice() else {
                return Err(EmitError::InvalidCoprodMatch);
            };
            self.function.instruction(&WasmInstruction::LocalGet(scrut_local));
            self.emit_pattern(*binder)?;
            self.emit_compu(*tail)?;
        }
        Ok(())
    }

    fn emit_value(&mut self, id: ValueId) -> Result<(), EmitError> {
        zydeco_foundation::stack::maybe_grow(|| {
            let target = self.locals.value(id)?;
            match self.plan.arena.values[&id].clone() {
                | sps::Value::Hole(_) => {
                    self.function.instruction(&WasmInstruction::Unreachable);
                }
                | sps::Value::Var(def) => {
                    if let Some(index) = self.plan.labels.get(&def) {
                        self.function
                            .instruction(&WasmInstruction::I64Const(
                                RuntimeWord::code(*index) as i64
                            ));
                    } else {
                        self.function
                            .instruction(&WasmInstruction::LocalGet(self.locals.variable(def)?));
                    }
                }
                | sps::Value::Ext(sps::ValueExt::Block(Block { label, .. })) => {
                    self.function
                        .instruction(&WasmInstruction::I64Const(RuntimeWord::code(
                            self.plan.label(label)?,
                        ) as i64));
                }
                | sps::Value::Ext(sps::ValueExt::ClosurePackage(sps::ClosurePackage {
                    environment,
                    code,
                })) => {
                    if let Some(&offset) = self.plan.closures.get(&id) {
                        let symbol =
                            self.symbols.closures.expect("static closure has a data segment");
                        self.function.i32_const_memory(symbol, offset as i32);
                        self.function.instruction(&WasmInstruction::I64ExtendI32U);
                    } else {
                        self.emit_value(environment)?;
                        self.emit_value(code)?;
                        self.function.call(self.plan.pair_function());
                    }
                }
                | sps::Value::Ctor(sps::Ctor(ctor, body)) => {
                    if let Some(tag) = self.plan.arena.nullary_ctor_tag(id) {
                        self.function
                            .instruction(&WasmInstruction::I64Const(
                                RuntimeWord::index(tag)? as i64
                            ));
                    } else {
                        self.function
                            .instruction(&WasmInstruction::I64Const(
                                RuntimeWord::index(ctor.idx)? as i64
                            ));
                        self.emit_value(body)?;
                        self.function.call(self.plan.pair_function());
                    }
                }
                | sps::Value::Triv(_) => {
                    self.function
                        .instruction(&WasmInstruction::I64Const(RuntimeWord::index(0)? as i64));
                }
                | sps::Value::VCons(sps::VCons { items }) => {
                    self.emit_product(target, items)?;
                }
                | sps::Value::Literal(literal) => self.emit_literal(id, literal)?,
                | sps::Value::AddrOffset(sps::AddrOffset { base, displacement }) => {
                    self.emit_value(displacement)?;
                    self.function.instruction(&WasmInstruction::I64Const(1));
                    self.function.instruction(&WasmInstruction::I64ShrS);
                    self.emit_value(base)?;
                    self.function.instruction(&WasmInstruction::I64Add);
                }
                | sps::Value::Primitive(_) => {
                    self.emit_scalar(id)?;
                }
            }
            self.function.instruction(&WasmInstruction::LocalTee(target));
            Ok(())
        })
    }

    fn emit_product(&mut self, target: u32, items: Vec<ValueId>) -> Result<(), EmitError> {
        let arity = Limits::u32(items.len(), "product arity")?;
        self.function.instruction(&WasmInstruction::I32Const(arity as i32));
        self.function.call(HostSections::ALLOC_FUNCTION);
        self.function.instruction(&WasmInstruction::I64ExtendI32U);
        self.function.instruction(&WasmInstruction::LocalSet(target));

        for (index, value) in items.into_iter().enumerate() {
            self.function.instruction(&WasmInstruction::LocalGet(target));
            self.function.instruction(&WasmInstruction::I32WrapI64);
            self.emit_value(value)?;
            self.function.instruction(&WasmInstruction::I64Store(ProductFields::word_at(index)?));
        }
        self.function.instruction(&WasmInstruction::LocalGet(target));
        Ok(())
    }

    fn emit_literal(&mut self, id: ValueId, literal: Literal) -> Result<(), EmitError> {
        match literal {
            | Literal::Integer(integer) => match integer.encode_runtime()? {
                | EncodedScalar::Immediate(word) => {
                    self.function.instruction(&WasmInstruction::I64Const(word as i64));
                }
                | EncodedScalar::Boxed(bits) => self.emit_boxed(bits),
            },
            | Literal::Float(float) => match float.encode_runtime() {
                | EncodedScalar::Immediate(word) => {
                    self.function.instruction(&WasmInstruction::I64Const(word as i64));
                }
                | EncodedScalar::Boxed(bits) => self.emit_boxed(bits),
            },
            | Literal::String(_) => {
                let string = self.plan.string(id)?;
                let strings = self.symbols.strings.ok_or(EmitError::MissingString(id))?;
                self.function.i32_const_memory(strings, string.offset as i32);
                self.function.instruction(&WasmInstruction::I64ExtendI32U);
            }
            | Literal::Char(character) => {
                self.function.instruction(&WasmInstruction::I64Const(RuntimeWord::index(
                    character as usize,
                )? as i64));
            }
        }
        Ok(())
    }

    fn emit_boxed(&mut self, bits: u64) {
        WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION)
            .boxed(bits, self.locals.pointer());
    }

    fn emit_stack(&mut self, id: StackId) -> Result<(), EmitError> {
        // Leave words on the Wasm operand stack in evaluation order. Each push consumes
        // the last word and the depth returned by the preceding push.
        let mut words = 0_usize;
        for word in self.plan.layout.stack(id) {
            match word {
                | StackWord::Value(value) => self.emit_value(value)?,
                | StackWord::Tag(dtor) => self
                    .function
                    .instruction(&WasmInstruction::I64Const(RuntimeWord::index(dtor.idx)? as i64)),
            }
            words += 1;
        }
        self.function.instruction(&WasmInstruction::LocalGet(0));
        for _ in 0..words {
            self.function.call(HostSections::PUSH_FUNCTION);
        }
        Ok(())
    }

    fn emit_pattern(&mut self, id: VPatId) -> Result<(), EmitError> {
        zydeco_foundation::stack::maybe_grow(|| {
            let bindee = self.locals.pattern(id)?;
            self.function.instruction(&WasmInstruction::LocalSet(bindee));
            match self.plan.arena.vpats[&id].clone() {
                | ValuePattern::Hole(_) | ValuePattern::Triv(_) => {}
                | ValuePattern::Var(def) => {
                    self.function.instruction(&WasmInstruction::LocalGet(bindee));
                    self.function
                        .instruction(&WasmInstruction::LocalSet(self.locals.variable(def)?));
                }
                | ValuePattern::Ctor(sps::Ctor(ctor, body)) => {
                    let expected_tag = RuntimeWord::index(ctor.idx)? as i64;
                    self.function.instruction(&WasmInstruction::LocalGet(bindee));
                    self.function.instruction(&WasmInstruction::I64Const(1));
                    self.function.instruction(&WasmInstruction::I64And);
                    self.function.instruction(&WasmInstruction::I64Eqz);
                    self.function
                        .instruction(&WasmInstruction::If(BlockType::Result(ValType::I64)));
                    self.load_local_word(bindee, 0);
                    self.function.instruction(&WasmInstruction::I64Const(expected_tag));
                    self.function.instruction(&WasmInstruction::I64Ne);
                    self.function.instruction(&WasmInstruction::If(BlockType::Empty));
                    self.function.instruction(&WasmInstruction::Unreachable);
                    self.function.instruction(&WasmInstruction::End);
                    self.load_local_word(bindee, 1);
                    self.function.instruction(&WasmInstruction::Else);
                    self.function.instruction(&WasmInstruction::LocalGet(bindee));
                    self.function.instruction(&WasmInstruction::I64Const(expected_tag));
                    self.function.instruction(&WasmInstruction::I64Ne);
                    self.function.instruction(&WasmInstruction::If(BlockType::Empty));
                    self.function.instruction(&WasmInstruction::Unreachable);
                    self.function.instruction(&WasmInstruction::End);
                    self.function
                        .instruction(&WasmInstruction::I64Const(RuntimeWord::index(0)? as i64));
                    self.function.instruction(&WasmInstruction::End);
                    self.emit_pattern(body)?;
                }
                | ValuePattern::Alias(sps::Alias(patterns)) => {
                    for pattern in patterns {
                        self.function.instruction(&WasmInstruction::LocalGet(bindee));
                        self.emit_pattern(pattern)?;
                    }
                }
                | ValuePattern::VCons(sps::VCons { items }) => {
                    for (index, pattern) in items.into_iter().enumerate() {
                        self.load_local_word(bindee, index);
                        self.emit_pattern(pattern)?;
                    }
                }
            }
            Ok(())
        })
    }

    fn emit_extern(&mut self, role: HostOp, stack: StackId) -> Result<(), EmitError> {
        self.emit_stack(stack)?;
        self.function.instruction(&WasmInstruction::LocalSet(0));
        for _ in 0..role.arity() {
            self.function.instruction(&WasmInstruction::LocalGet(0));
            self.pop_frame();
        }
        if let Some(op) = DirectTextOp::from_host(role) {
            return self.emit_text(op);
        }
        let import = self.plan.host(role)?;
        WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION)
            .spare_box(import.role.spare_box());
        self.function.call(import.function);
        match import.role.call_mode() {
            | HostCallMode::Returning => self.resume_returning_call(),
            | HostCallMode::Control => self.resume_control_call(),
        }
        Ok(())
    }

    /// Arguments are on the operand stack in host ABI order. Optional operations
    /// select a closure directly, without materializing a host transfer record.
    fn emit_text(&mut self, op: DirectTextOp) -> Result<(), EmitError> {
        match op {
            | DirectTextOp::Length => {
                self.function.instruction(&WasmInstruction::I32WrapI64);
                self.function.instruction(&WasmInstruction::I64Load(WORD_MEMORY));
                WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION).tag_immediate();
                self.resume_returning_call();
            }
            // The pointer and the tagged character respectively are already the result.
            | DirectTextOp::AsByteArray | DirectTextOp::Codepoint => self.resume_returning_call(),
            | DirectTextOp::FromCodepoint | DirectTextOp::GetByte => {
                let some = self.locals.scratch_word;
                let none = self.locals.scratch_payload;
                self.function.instruction(&WasmInstruction::LocalSet(some));
                self.function.instruction(&WasmInstruction::LocalSet(none));
                if op == DirectTextOp::FromCodepoint {
                    self.emit_checked_char()?;
                } else {
                    self.emit_checked_byte();
                }
                self.function.instruction(&WasmInstruction::LocalGet(0));
                self.function.call(HostSections::PUSH_FUNCTION);
                self.function.instruction(&WasmInstruction::LocalSet(0));
                self.function.instruction(&WasmInstruction::LocalGet(some));
                self.function.instruction(&WasmInstruction::Else);
                self.function.instruction(&WasmInstruction::LocalGet(none));
                self.function.instruction(&WasmInstruction::End);
                self.resume_closure();
            }
        }
        Ok(())
    }

    // Open the success arm with the original tagged scalar as its argument.
    fn emit_checked_char(&mut self) -> Result<(), EmitError> {
        let code = self.locals.result;
        // Unsigned comparison on the full tagged word also rejects negative Int values.
        self.function.instruction(&WasmInstruction::LocalTee(code));
        self.function.instruction(&WasmInstruction::I64Const(
            RuntimeWord::index(char::MAX as usize)? as i64,
        ));
        self.function.instruction(&WasmInstruction::I64LeU);
        self.function.instruction(&WasmInstruction::LocalGet(code));
        self.function.instruction(&WasmInstruction::I64Const(RuntimeWord::index(0xd800)? as i64));
        self.function.instruction(&WasmInstruction::I64LtU);
        self.function.instruction(&WasmInstruction::LocalGet(code));
        self.function.instruction(&WasmInstruction::I64Const(RuntimeWord::index(0xe000)? as i64));
        self.function.instruction(&WasmInstruction::I64GeU);
        self.function.instruction(&WasmInstruction::I32Or);
        self.function.instruction(&WasmInstruction::I32And);
        self.function.instruction(&WasmInstruction::If(BlockType::Result(ValType::I64)));
        self.function.instruction(&WasmInstruction::LocalGet(code));
        Ok(())
    }

    // Open the success arm before narrowing the index or reading the payload.
    fn emit_checked_byte(&mut self) {
        let index = self.locals.result;
        let array = self.locals.scratch_ptr;
        self.function.instruction(&WasmInstruction::I64Const(1));
        self.function.instruction(&WasmInstruction::I64ShrS);
        self.function.instruction(&WasmInstruction::LocalSet(index));
        self.function.instruction(&WasmInstruction::I32WrapI64);
        self.function.instruction(&WasmInstruction::LocalTee(array));
        self.function.instruction(&WasmInstruction::I64Load(WORD_MEMORY));
        self.function.instruction(&WasmInstruction::LocalGet(index));
        self.function.instruction(&WasmInstruction::I64GtU);
        self.function.instruction(&WasmInstruction::If(BlockType::Result(ValType::I64)));
        self.function.instruction(&WasmInstruction::LocalGet(array));
        self.function.instruction(&WasmInstruction::LocalGet(index));
        self.function.instruction(&WasmInstruction::I32WrapI64);
        self.function.instruction(&WasmInstruction::I32Add);
        self.function.instruction(&WasmInstruction::I64Load8U(MemArg {
            offset: u64::from(crate::WORD_BYTES),
            align: 0,
            memory_index: 0,
        }));
        WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION).tag_immediate();
    }

    fn resume_returning_call(&mut self) {
        // Read the continuation code before its slot is reused for the result.
        self.function.instruction(&WasmInstruction::LocalSet(self.locals.result));
        self.function.instruction(&WasmInstruction::LocalGet(0));
        self.pop_frame();
        self.function.instruction(&WasmInstruction::LocalSet(self.locals.scratch_word));
        self.function.instruction(&WasmInstruction::LocalGet(self.locals.result));
        self.function.instruction(&WasmInstruction::LocalGet(0));
        self.function.call(HostSections::PUSH_FUNCTION);
        self.function.instruction(&WasmInstruction::LocalGet(self.locals.scratch_word));
        self.emit_indirect_tail_call();
    }

    fn resume_control_call(&mut self) {
        self.function.instruction(&WasmInstruction::LocalSet(self.locals.scratch_ptr));

        let arguments = TransferField::ARGUMENTS;
        self.load_transfer_word(TransferField::Arity);
        self.function.instruction(&WasmInstruction::LocalTee(self.locals.result));
        self.function.instruction(&WasmInstruction::I64Const(arguments.len() as i64));
        self.function.instruction(&WasmInstruction::I64GtU);
        self.function.instruction(&WasmInstruction::If(BlockType::Empty));
        self.function.instruction(&WasmInstruction::Unreachable);
        self.function.instruction(&WasmInstruction::End);

        // The stack helper changes depth only. The host record remains valid across pushes.
        for (index, field) in arguments.into_iter().enumerate().rev() {
            self.function.instruction(&WasmInstruction::LocalGet(self.locals.result));
            self.function.instruction(&WasmInstruction::I64Const(index as i64));
            self.function.instruction(&WasmInstruction::I64GtU);
            self.function.instruction(&WasmInstruction::If(BlockType::Empty));
            self.load_transfer_word(field);
            self.function.instruction(&WasmInstruction::LocalGet(0));
            self.function.call(HostSections::PUSH_FUNCTION);
            self.function.instruction(&WasmInstruction::LocalSet(0));
            self.function.instruction(&WasmInstruction::End);
        }

        self.load_transfer_word(TransferField::Closure);
        self.resume_closure();
    }

    fn resume_closure(&mut self) {
        self.function.instruction(&WasmInstruction::LocalSet(self.locals.scratch_word));
        self.load_closure_field(ClosureField::Environment);
        self.function.instruction(&WasmInstruction::LocalGet(0));
        self.function.call(HostSections::PUSH_FUNCTION);
        self.load_closure_field(ClosureField::Code);
        self.emit_indirect_tail_call();
    }

    fn emit_memory_kernel(
        &mut self, call: &zydeco_stackir::low::scalar::MemoryCall,
    ) -> Result<(), EmitError> {
        let scalar = call.kernel.scalar();
        for binding in &call.address_bindings {
            self.emit_value(binding.value)?;
            self.emit_pattern(binding.binder)?;
        }
        for &input in call.inputs.iter().rev() {
            self.emit_value(input)?;
            self.function.instruction(&WasmInstruction::Drop);
        }
        self.emit_value(call.store_address)?;
        self.function.instruction(&WasmInstruction::Drop);
        for &load_address in &call.load_addresses {
            self.emit_value(load_address)?;
            self.function.instruction(&WasmInstruction::Drop);
        }
        for (index, &load_address) in call.load_addresses.iter().enumerate() {
            self.function.instruction(&WasmInstruction::LocalGet(self.locals.value(load_address)?));
            WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION).raw_load(scalar);
            self.function
                .instruction(&WasmInstruction::LocalSet(self.locals.scalar_base + index as u32));
        }
        let load_count = call.load_addresses.len();
        for (index, &input) in call.inputs.iter().enumerate() {
            let local = self.locals.scalar_base + (load_count + index) as u32;
            self.function.instruction(&WasmInstruction::LocalGet(self.locals.value(input)?));
            self.function.instruction(&WasmInstruction::LocalSet(local));
            WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION)
                .memory_decode(call.kernel.region().inputs[load_count + index].into(), local);
        }
        self.function
            .instruction(&WasmInstruction::LocalGet(self.locals.value(call.store_address)?));
        WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION)
            .scalar_kernel(&call.kernel, self.locals.scalar_base);
        WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION)
            .raw_store(scalar, self.locals.scratch_word);
        Ok(())
    }

    fn emit_scalar(&mut self, id: ValueId) -> Result<(), EmitError> {
        let call = self.plan.scalars.call(id).clone();
        // Match the value evaluation order used by Stack IR and ZASM lowering.
        for &operand in call.inputs.iter().rev() {
            self.emit_value(operand)?;
            self.function.instruction(&WasmInstruction::Drop);
        }
        for (index, &operand) in call.inputs.iter().enumerate() {
            self.function.instruction(&WasmInstruction::LocalGet(self.locals.value(operand)?));
            self.function
                .instruction(&WasmInstruction::LocalSet(self.locals.scalar_base + index as u32));
        }
        WordEmitter::new(&mut self.function, HostSections::ALLOC_FUNCTION).scalar_region(
            &call,
            self.locals.scalar_base,
            self.locals.pointer(),
        );
        Ok(())
    }

    fn load_local_word(&mut self, local: u32, index: usize) {
        self.function.instruction(&WasmInstruction::LocalGet(local));
        self.function.instruction(&WasmInstruction::I32WrapI64);
        self.function
            .instruction(&WasmInstruction::I64Load(ProductFields::word_at_const(index as u32)));
    }

    fn load_closure_field(&mut self, field: ClosureField) {
        self.function.instruction(&WasmInstruction::LocalGet(self.locals.scratch_word));
        self.function.instruction(&WasmInstruction::I32WrapI64);
        self.function.instruction(&WasmInstruction::I64Load(MemArg {
            offset: field.offset() as u64,
            ..WORD_MEMORY
        }));
    }

    fn load_transfer_word(&mut self, field: TransferField) {
        let offset = field.offset() as u64;
        self.function.instruction(&WasmInstruction::LocalGet(self.locals.scratch_ptr));
        self.function.instruction(&WasmInstruction::I64Load(MemArg { offset, ..WORD_MEMORY }));
    }

    fn emit_indirect_tail_call(&mut self) {
        self.function.instruction(&WasmInstruction::I64Const(1));
        self.function.instruction(&WasmInstruction::I64ShrU);
        self.function.instruction(&WasmInstruction::I32WrapI64);
        self.function.instruction(&WasmInstruction::I32Const(2));
        self.function.instruction(&WasmInstruction::I32Shl);
        self.function.i32_const_memory(self.symbols.cases, 0);
        self.function.instruction(&WasmInstruction::I32Add);
        self.function.instruction(&WasmInstruction::I32Load(CASES_ALIGNMENT));
        self.function.return_call_indirect(CASE_TYPE, TableSymbol);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use wasmparser::{
        KnownCustom, Linking, Operator, Parser, Payload, RelocationType, SymbolInfo, Validator,
    };
    use zydeco_abi::IntrinsicOp;
    use zydeco_stackir::{SpsFragment, arena::Construct as _, low::SpsLowArena};

    struct Fixture {
        arena: SpsLowArena,
    }

    impl Fixture {
        fn new() -> Self {
            Self { arena: SpsLowArena::default() }
        }

        fn hole(&mut self) -> CompuId {
            let stack = sps::StackVar.build(&mut self.arena, None);
            sps::SHole(stack).build(&mut self.arena, None)
        }

        fn closure_stack(mut self, capture: Literal) -> SpsLowProgram {
            let mut stack = sps::StackVar.build(&mut self.arena, None);
            let first = sps::Triv.build(&mut self.arena, None);
            let captured = capture.build(&mut self.arena, None);
            let last = sps::Triv.build(&mut self.arena, None);
            for environment in [first, captured, last] {
                let label = self.arena.admin.fresh_def();
                let entry = sps::EntryParameters::Closure {
                    environment: sps::Hole.build(&mut self.arena, None),
                };
                let body = self.hole();
                let code = sps::Block { label, entry, body }.build(&mut self.arena, None);
                let package =
                    sps::ClosurePackage { environment, code }.build(&mut self.arena, None);
                stack = sps::Cons(package, stack).build(&mut self.arena, None);
            }
            let root = sps::SHole(stack).build(&mut self.arena, None);
            SpsLowProgram::try_new(self.arena, root, SpsFragment::BranchJoin).unwrap()
        }

        fn custom<'a>(module: &'a WasmModule, name: &str) -> KnownCustom<'a> {
            Parser::new(0)
                .parse_all(module.as_bytes())
                .find_map(|payload| match payload.unwrap() {
                    | Payload::CustomSection(section) if section.name() == name => {
                        Some(section.as_known())
                    }
                    | _ => None,
                })
                .unwrap()
        }

        fn continuation(
            &mut self, captured: ValueId, entry: sps::EntryParameters, rest: StackId,
        ) -> StackId {
            let label = self.arena.admin.fresh_def();
            let body = self.hole();
            let code = sps::Block { label, entry, body }.build(&mut self.arena, None);
            let residual = sps::Cons(captured, rest).build(&mut self.arena, None);
            sps::ContinuationPackage { code, residual }.build(&mut self.arena, None)
        }

        fn case_ops(module: &WasmModule, case: usize) -> impl Iterator<Item = Operator<'_>> {
            Parser::new(0)
                .parse_all(module.as_bytes())
                .filter_map(|payload| match payload.unwrap() {
                    | Payload::CodeSectionEntry(body) => Some(body),
                    | _ => None,
                })
                .nth(1 + case) // The pair constructor precedes the cases.
                .unwrap()
                .get_operators_reader()
                .unwrap()
                .into_iter()
                .map(Result::unwrap)
        }

        fn calls(module: &WasmModule, case: usize, function: FuncRef) -> usize {
            Self::case_ops(module, case)
                .filter(|op| {
                    matches!(op, Operator::Call { function_index } if *function_index == function.0)
                })
                .count()
        }

        fn intrinsic(op: IntrinsicOp) -> WasmModule {
            let mut arena = SpsLowArena::default();
            let stack = sps::StackVar.build(&mut arena, None);
            let function = sps::ExternalFunction::Host(HostOp::Intrinsic(op));
            let root = sps::ExternCall { function, stack }.build(&mut arena, None);
            let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
            let module = Emitter::new(&program).run().unwrap();
            Validator::new().validate_all(module.as_bytes()).unwrap();
            module
        }

        fn imports(module: &WasmModule) -> Vec<&str> {
            Parser::new(0)
                .parse_all(module.as_bytes())
                .find_map(|payload| match payload.unwrap() {
                    | Payload::ImportSection(imports) => Some(imports),
                    | _ => None,
                })
                .unwrap()
                .into_imports()
                .map(|import| import.unwrap().name)
                .collect()
        }

        fn closed_let_chain(mut self, bindings: usize) -> SpsLowProgram {
            let mut body = self.hole();
            for _ in 0..bindings {
                let bindee = sps::Triv.build(&mut self.arena, None);
                let binder = sps::Hole.build(&mut self.arena, None);
                body = sps::LetValue { binder, bindee, tail: body }.build(&mut self.arena, None);
            }
            SpsLowProgram::try_new(self.arena, body, SpsFragment::BranchJoin).unwrap()
        }
    }

    #[test]
    fn direct_text_calls_preserve_stack_protocol_without_host_imports() {
        use IntrinsicOp::*;
        for (op, pops, pushes) in [
            (StringByteLength, 2, 1),
            (ByteArrayLength, 2, 1),
            (StringAsByteArray, 2, 1),
            (CharCodepoint, 2, 1),
            (CharFromCodepoint, 3, 2),
            (ByteArrayGet, 4, 2),
        ] {
            let module = Fixture::intrinsic(op);
            let name = format!("zydeco_{}", op.host_name());
            assert!(!Fixture::imports(&module).contains(&name.as_str()), "{name}");
            assert_eq!(Fixture::calls(&module, 0, HostSections::POP_FUNCTION), pops);
            assert_eq!(Fixture::calls(&module, 0, HostSections::PUSH_FUNCTION), pushes);
            assert_eq!(Fixture::calls(&module, 0, HostSections::ALLOC_FUNCTION), 0);
            assert!(
                Fixture::case_ops(&module, 0)
                    .any(|op| matches!(op, Operator::ReturnCallIndirect { .. }))
            );
        }
        // UTF-8 validation still goes through its original host call.
        let module = Fixture::intrinsic(ByteArrayToString);
        assert!(Fixture::imports(&module).contains(&"zydeco_byte_array_to_string_branch"));
        assert_eq!(Fixture::calls(&module, 0, FuncRef(HostSections::IMPORT_COUNT)), 1);
    }

    #[test]
    fn direct_text_results_use_the_shared_length_header_and_tagged_words() {
        use IntrinsicOp::*;
        for op in [StringByteLength, ByteArrayLength, StringAsByteArray, CharCodepoint] {
            let module = Fixture::intrinsic(op);
            let length = matches!(op, StringByteLength | ByteArrayLength);
            assert_eq!(
                Fixture::case_ops(&module, 0)
                    .any(|op| matches!(op, Operator::I64Load { memarg } if memarg.offset == 0)),
                length
            );
            assert_eq!(
                Fixture::case_ops(&module, 0).any(|op| matches!(op, Operator::I64Shl)),
                length
            );
            assert_eq!(
                Fixture::case_ops(&module, 0).any(|op| matches!(op, Operator::I64Or)),
                length
            );
        }
    }

    #[test]
    fn direct_text_branches_guard_payloads_before_dispatching_the_closure() {
        for op in [IntrinsicOp::CharFromCodepoint, IntrinsicOp::ByteArrayGet] {
            let module = Fixture::intrinsic(op);
            let ops: Vec<_> = Fixture::case_ops(&module, 0).collect();
            let guard = ops.iter().position(|op| matches!(op, Operator::If { .. })).unwrap();
            let otherwise = ops.iter().position(|op| matches!(op, Operator::Else)).unwrap();
            let condition = &ops[..guard];
            let success = &ops[guard + 1..otherwise];
            if op == IntrinsicOp::ByteArrayGet {
                assert!(matches!(condition.last(), Some(Operator::I64GtU)));
                assert!(
                    success.iter().any(
                        |op| matches!(op, Operator::I64Load8U { memarg } if memarg.offset == 8)
                    )
                );
            } else {
                let bounds: Vec<_> = condition
                    .iter()
                    .filter_map(|op| match op {
                        | Operator::I64Const { value } if *value > 1 => {
                            RuntimeWord::decode_signed(*value as u64)
                        }
                        | _ => None,
                    })
                    .collect();
                assert_eq!(bounds, [0x10ffff, 0xd800, 0xe000]);
                assert!(!condition.iter().any(|op| matches!(op, Operator::I32WrapI64)));
            }
            assert!(success.iter().any(|op| {
                matches!(op, Operator::Call { function_index } if *function_index == HostSections::PUSH_FUNCTION.0)
            }));
            let fields: Vec<_> = ops[otherwise..]
                .iter()
                .filter_map(|op| match op {
                    | Operator::I64Load { memarg } => Some(memarg.offset as usize),
                    | _ => None,
                })
                .collect();
            assert_eq!(fields, [ClosureField::Environment.offset(), ClosureField::Code.offset()]);
        }
    }

    #[test]
    fn only_unit_closures_avoid_pair_allocation_in_optimized_policies() {
        let program = Fixture::new().closure_stack(Literal::Integer(sps::IntegerLiteral::Int(42)));
        for &strategy in RepresentationStrategy::ALL {
            let plan = ModulePlan::new(&program, strategy).unwrap();
            let boxed = strategy == RepresentationStrategy::Boxed;
            let module = plan.encode().unwrap();
            Validator::new().validate_all(module.as_bytes()).unwrap();
            assert_eq!(Fixture::calls(&module, 0, plan.pair_function()), if boxed { 3 } else { 1 });
            let constants: Vec<_> = Fixture::case_ops(&module, 0)
                .filter_map(|op| match op {
                    | Operator::I64Const { value } => Some(value),
                    | _ => None,
                })
                .collect();
            // The stack emits cases 3, 2, 1 in that order. Only case 2 captures a value.
            if boxed {
                assert_eq!(constants, [1, 7, 85, 5, 1, 3]);
            } else {
                assert_eq!(constants, [85, 5]);
            }
            let segments = Parser::new(0)
                .parse_all(module.as_bytes())
                .find_map(|payload| match payload.unwrap() {
                    | Payload::DataSection(data) => Some(data),
                    | _ => None,
                })
                .unwrap();
            assert_eq!(segments.count(), if boxed { 1 } else { 2 });
            if !boxed {
                let records = segments.into_iter().nth(1).unwrap().unwrap();
                assert_eq!(records.data, [1_u64, 3, 1, 7].map(u64::to_le_bytes).as_flattened());
            }
        }
    }

    #[test]
    fn closure_addresses_relocate_with_and_without_static_strings() {
        for capture in [Literal::Char('a'), Literal::String("abc".into())] {
            let with_string = matches!(capture, Literal::String(_));
            let program = Fixture::new().closure_stack(capture);
            let module = Emitter::new(&program).run().unwrap();
            Validator::new().validate_all(module.as_bytes()).unwrap();
            let KnownCustom::Linking(linking) = Fixture::custom(&module, "linking") else {
                panic!()
            };
            let mut sections = linking.into_iter().map(Result::unwrap);
            let Linking::SegmentInfo(segments) = sections.next().unwrap() else { panic!() };
            let Linking::SymbolTable(symbols) = sections.next().unwrap() else { panic!() };
            let segments: Vec<_> = segments.into_iter().map(Result::unwrap).collect();
            let symbols: Vec<_> = symbols.into_iter().map(Result::unwrap).collect();
            let KnownCustom::Reloc(code) = Fixture::custom(&module, "reloc.CODE") else { panic!() };
            let addresses: Vec<_> = code
                .entries()
                .into_iter()
                .map(Result::unwrap)
                .filter(|entry| entry.ty == RelocationType::MemoryAddrSleb)
                .map(|entry| {
                    let SymbolInfo::Data { name, symbol: Some(data), .. } =
                        &symbols[entry.index as usize]
                    else {
                        panic!()
                    };
                    let segment = &segments[data.index as usize];
                    assert_eq!(segment.name, *name);
                    assert_eq!(segment.alignment, 3);
                    assert_eq!(data.offset, 0);
                    (*name, entry.addend, data.size)
                })
                .collect();
            let mut expected = vec![(".rodata.closures", 16, 32)];
            if with_string {
                expected.push((".rodata.strings", 0, 11));
            }
            expected.push((".rodata.closures", 0, 32));
            assert_eq!(addresses, expected);

            // Only the four case slots need table relocations, including the root.
            let KnownCustom::Reloc(data) = Fixture::custom(&module, "reloc.DATA") else { panic!() };
            let cases: Vec<_> = data
                .entries()
                .into_iter()
                .map(|entry| {
                    let entry = entry.unwrap();
                    assert_eq!(entry.ty, RelocationType::TableIndexI32);
                    entry.index
                })
                .collect();
            assert_eq!(cases, [1, 2, 3, 4].map(|i| HostSections::IMPORT_COUNT + i));
        }
    }

    #[test]
    fn capture_locals_and_emitted_operands_agree_across_policies() {
        let mut fixture = Fixture::new();
        let arena = &mut fixture.arena;
        let fields: [ValueId; 2] =
            [4, 5].map(|n| Literal::Integer(sps::IntegerLiteral::Int(n)).build(arena, None));
        let patterns: [VPatId; 2] = fields.map(|_| sps::Hole.build(arena, None));
        let captured = sps::VCons::new(fields.to_vec()).build(arena, None);
        let environment = sps::VCons::new(patterns.to_vec()).build(arena, None);
        let result = sps::Hole.build(arena, None);
        let entry = sps::EntryParameters::Continuation { result, environment };
        let ambient = sps::StackVar.build(arena, None);
        let tag = sps::DtorIdx { idx: 7, name: sps::DtorName::new(".next") };
        let suffix = sps::Cons(tag, ambient).build(arena, None);
        let stack = fixture.continuation(captured, entry, suffix);
        let root = sps::SHole(stack).build(&mut fixture.arena, None);
        let program = SpsLowProgram::try_new(fixture.arena, root, SpsFragment::BranchJoin).unwrap();

        for &strategy in RepresentationStrategy::ALL {
            let plan = ModulePlan::new(&program, strategy).unwrap();
            let boxed = strategy == RepresentationStrategy::Boxed;
            let caller = LocalPlan::for_case(&plan, plan.cases[0]).unwrap();
            let callee = LocalPlan::for_case(&plan, plan.cases[1]).unwrap();
            assert_eq!(caller.values.contains_key(&captured), boxed);
            assert_eq!(callee.patterns.contains_key(&environment), boxed);
            assert!(fields.iter().all(|id| caller.values.contains_key(id)));

            let module = plan.encode().unwrap();
            Validator::new().validate_all(module.as_bytes()).unwrap();
            let constants: Vec<_> = Fixture::case_ops(&module, 0)
                .filter_map(|op| match op {
                    | Operator::I64Const { value } => Some(value),
                    | _ => None,
                })
                .collect();
            // In evaluation order the tagged words are block 1, captures 4 and 5, and tag 7.
            assert_eq!(constants, [3, 9, 11, 15]);
            assert_eq!(
                Fixture::calls(&module, 0, HostSections::ALLOC_FUNCTION),
                usize::from(boxed)
            );
            assert_eq!(
                Fixture::calls(&module, 0, HostSections::PUSH_FUNCTION),
                if boxed { 3 } else { 4 }
            );
            assert_eq!(
                Fixture::calls(&module, 1, HostSections::POP_FUNCTION),
                if boxed { 2 } else { 3 }
            );

            // The only other assignments in this case update the depth in local 0.
            let bindings: Vec<_> = Fixture::case_ops(&module, 1)
                .filter_map(|op| match op {
                    | Operator::LocalSet { local_index } if local_index != 0 => Some(local_index),
                    | _ => None,
                })
                .collect();
            let expected: Vec<_> = std::iter::once(result)
                .chain(boxed.then_some(environment))
                .chain(patterns)
                .map(|pattern| callee.pattern(pattern).unwrap())
                .collect();
            assert_eq!(bindings, expected);
        }
    }

    #[derive(Clone, Copy, Debug)]
    enum Receiver {
        Literal,
        Wrapper { recursive: bool },
        Ambient,
    }

    impl Fixture {
        fn callback_ctors() -> [sps::CtorIdx; 2] {
            [
                sps::CtorIdx { idx: 0, name: "Left".into() },
                sps::CtorIdx { idx: 1, name: "Right".into() },
            ]
        }

        fn return_value(&mut self, result: ValueId) -> CompuId {
            use sps::*;
            let arena = &mut self.arena;
            let k = arena.admin.fresh_def();
            let body = Jump {
                target: k.build(arena, None),
                argument: EntryArgument::Continuation { result },
                stack: StackVar.build(arena, None),
            }
            .build(arena, None);
            OpenContinuation {
                package: StackVar.build(arena, None),
                code: k.build(arena, None),
                body,
            }
            .build(arena, None)
        }

        fn callbacks(&mut self) -> [ValueId; 2] {
            use sps::*;
            Self::callback_ctors().map(|ctor| {
                let [label, x] = std::array::from_fn(|_| self.arena.admin.fresh_def());
                let has_arg = ctor.idx == 1;
                let payload: ValueId = if has_arg {
                    x.build(&mut self.arena, None)
                } else {
                    Triv.build(&mut self.arena, None)
                };
                let result = Ctor(ctor, payload).build(&mut self.arena, None);
                let mut body = self.return_value(result);
                if has_arg {
                    let binder = x.build(&mut self.arena, None);
                    body = self.pop_args(&[binder], body);
                }
                let arena = &mut self.arena;
                let entry = EntryParameters::Closure { environment: Triv.build(arena, None) };
                let code = Block { label, entry, body }.build(arena, None);
                ClosurePackage { code, environment: Triv.build(arena, None) }.build(arena, None)
            })
        }

        fn callback_receiver(
            &mut self, environment: VPatId, residual: StackId,
        ) -> (DefId, StackId) {
            use sps::*;
            let arena = &mut self.arena;
            let label = arena.admin.fresh_def();
            let r = arena.admin.fresh_def();
            let entry = EntryParameters::Continuation { result: r.build(arena, None), environment };
            // Match in reverse callback order. The empty rematch must reuse the saved tag.
            let [none, some] = Self::callback_ctors();
            let arms = [some, none].map(|ctor| {
                let tail = if ctor.idx == 0 {
                    SCoprodMatch { scrut: r.build(arena, None), arms: vec![] }.build(arena, None)
                } else {
                    SHole(StackVar.build(arena, None)).build(arena, None)
                };
                Matcher { binder: Ctor(ctor, Hole.build(arena, None)).build(arena, None), tail }
            });
            let body =
                SCoprodMatch { scrut: r.build(arena, None), arms: arms.into() }.build(arena, None);
            let code = Block { label, entry, body }.build(arena, None);
            let package = ContinuationPackage { code, residual }.build(arena, None);
            (label, package)
        }

        fn callback_call(&mut self, [none, some]: [ValueId; 2], mut stack: StackId) -> CompuId {
            use sps::*;
            for arg in [some, none, self.int(65)] {
                stack = Cons(arg, stack).build(&mut self.arena, None);
            }
            let function =
                ExternalFunction::Host(HostOp::Intrinsic(IntrinsicOp::CharFromCodepoint));
            ExternCall { function, stack }.build(&mut self.arena, None)
        }

        fn branch(&mut self, when_true: CompuId, when_false: CompuId) -> CompuId {
            use sps::*;
            CompareBranch {
                operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
                operands: [self.int(1), self.int(2)],
                when_true,
                when_false,
            }
            .build(&mut self.arena, None)
        }
    }

    fn callback_program(receiver: Receiver) -> (SpsLowProgram, DefId) {
        use sps::*;
        let mut fixture = Fixture::new();
        let callbacks = fixture.callbacks();
        let environment = Hole.build(&mut fixture.arena, None);
        let residual = Cons(fixture.int(9), StackVar.build(&mut fixture.arena, None))
            .build(&mut fixture.arena, None);
        let (label, package) = fixture.callback_receiver(environment, residual);
        let arena = &mut fixture.arena;
        let opened = arena.admin.fresh_def();
        let stack = match receiver {
            | Receiver::Literal => package,
            | Receiver::Wrapper { .. } => StackVar.build(arena, None),
            | Receiver::Ambient => {
                let code = opened.build(arena, None);
                let residual = StackVar.build(arena, None);
                ContinuationPackage { code, residual }.build(arena, None)
            }
        };
        let call = fixture.callback_call(callbacks, stack);
        let mut arena = fixture.arena;
        let root = match receiver {
            | Receiver::Literal => call,
            | Receiver::Wrapper { recursive } => {
                let label = arena.admin.fresh_def();
                let tail = JumpLabel { label, stack: package }.build(&mut arena, None);
                LetLabel { label, kind: LabelKind::Closed, recursive, body: call, tail }
                    .build(&mut arena, None)
            }
            | Receiver::Ambient => {
                OpenContinuation { package, code: opened.build(&mut arena, None), body: call }
                    .build(&mut arena, None)
            }
        };
        let program = SpsLowProgram::try_new(arena, root, SpsFragment::Duplicating).unwrap();
        (program, label)
    }

    #[test]
    fn only_a_nonrecursive_wrapper_with_a_visible_receiver_can_return_directly() {
        for (receiver, direct) in [
            (Receiver::Wrapper { recursive: false }, true),
            (Receiver::Wrapper { recursive: true }, false),
            (Receiver::Ambient, false),
        ] {
            let (program, label) = callback_program(receiver);
            let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
            let module = plan.encode().unwrap();
            Validator::new().validate_all(module.as_bytes()).unwrap();
            let index = plan.label(label).unwrap();
            let entry = plan.cases[index as usize].entry.unwrap();
            assert_eq!(plan.layout.entry_abi(entry).is_split(), direct, "{receiver:?}");
            assert_callback_transfers(&module, plan.case_function(index), direct);
        }
    }

    fn assert_callback_transfers(module: &WasmModule, receiver: FuncRef, direct: bool) {
        for case in [1, 2] {
            let ops = || Fixture::case_ops(module, case);
            assert_eq!(
                ops().any(|op| matches!(op, Operator::ReturnCall { function_index } if function_index == receiver.0)),
                direct
            );
            assert_eq!(ops().any(|op| matches!(op, Operator::ReturnCallIndirect { .. })), !direct);
        }
    }

    #[test]
    fn callback_constructor_return_uses_two_stack_words() {
        let (program, label) = callback_program(Receiver::Literal);
        for &strategy in RepresentationStrategy::ALL {
            let plan = ModulePlan::new(&program, strategy).unwrap();
            let module = plan.encode().unwrap();
            Validator::new().validate_all(module.as_bytes()).unwrap();
            let split =
                matches!(strategy, RepresentationStrategy::Local | RepresentationStrategy::Shared);
            let index = plan.label(label).unwrap();
            let entry = plan.cases[index as usize].entry.unwrap();
            assert_eq!(plan.layout.entry_abi(entry).is_split(), split);
            assert_callback_transfers(&module, plan.case_function(index), split);
            for case in [1, 2] {
                assert_eq!(
                    Fixture::calls(&module, case, HostSections::PUSH_FUNCTION),
                    1 + usize::from(split)
                );
            }
            assert_eq!(Fixture::calls(&module, 2, plan.pair_function()), usize::from(!split));
            assert_eq!(Fixture::calls(&module, 3, WasmRuntimeFailure::FUNCTION), 2);
            assert_eq!(
                Fixture::calls(&module, 3, HostSections::POP_FUNCTION),
                2 + usize::from(split)
            );
            assert_eq!(
                Fixture::case_ops(&module, 3).any(|op| matches!(op, Operator::I64Load { .. })),
                !split
            );
        }
    }

    fn mixed_callback_program() -> (SpsLowProgram, [DefId; 2], DefId) {
        use sps::*;
        let mut fixture = Fixture::new();
        let callbacks = fixture.callbacks();
        let wrapper = fixture.arena.admin.fresh_def();
        let fields: Vec<ValueId> = [9, 13].map(|n| fixture.int(n)).into();
        let patterns: Vec<VPatId> = [(); 2].map(|_| Hole.build(&mut fixture.arena, None)).into();
        let arena = &mut fixture.arena;
        let captures: [(ValueId, VPatId); 2] = [
            (Triv.build(arena, None), Triv.build(arena, None)),
            (VCons::new(fields).build(arena, None), VCons::new(patterns).build(arena, None)),
        ];
        let receivers = captures.map(|(saved, environment)| {
            let sentinel = fixture.int(37);
            let arena = &mut fixture.arena;
            let suffix = Cons(sentinel, StackVar.build(arena, None)).build(arena, None);
            let residual = Cons(saved, suffix).build(arena, None);
            fixture.callback_receiver(environment, residual)
        });
        let [a, b] = receivers
            .map(|(_, stack)| JumpLabel { label: wrapper, stack }.build(&mut fixture.arena, None));
        let tail = fixture.branch(a, b);
        let [none, _] = Fixture::callback_ctors();
        let arena = &mut fixture.arena;
        let result = Ctor(none, Triv.build(arena, None)).build(arena, None);
        let early = fixture.return_value(result);
        let ambient = StackVar.build(&mut fixture.arena, None);
        let call = fixture.callback_call(callbacks, ambient);
        let body = fixture.branch(early, call);
        let root =
            LetLabel { label: wrapper, kind: LabelKind::Closed, recursive: false, body, tail }
                .build(&mut fixture.arena, None);
        let program =
            SpsLowProgram::try_new(fixture.arena, root, SpsFragment::Duplicating).unwrap();
        (program, receivers.map(|(label, _)| label), wrapper)
    }

    #[test]
    fn callback_constructor_return_preserves_mixed_receiver_captures() {
        let (program, receivers, wrapper) = mixed_callback_program();
        for &strategy in RepresentationStrategy::ALL {
            let plan = ModulePlan::new(&program, strategy).unwrap();
            let module = plan.encode().unwrap();
            Validator::new().validate_all(module.as_bytes()).unwrap();
            let (split, pops) = match strategy {
                | RepresentationStrategy::Boxed => (false, [2, 2]),
                | RepresentationStrategy::Direct => (false, [1, 3]),
                | RepresentationStrategy::Local | RepresentationStrategy::Shared => (true, [2, 4]),
            };
            let boxed = strategy == RepresentationStrategy::Boxed;
            let [a, b] = receivers.map(|label| plan.label(label).unwrap());
            // Each branch evaluates code, its saved environment and the caller sentinel.
            // The tagged words for 9, 13 and 37 are 19, 27 and 75.
            let constants: Vec<_> = Fixture::case_ops(&module, 0)
                .skip_while(|op| !matches!(op, Operator::If { .. }))
                .filter_map(|op| match op {
                    | Operator::I64Const { value } => Some(value),
                    | _ => None,
                })
                .collect();
            let [a_code, b_code] = [a, b].map(|index| RuntimeWord::code(index) as i64);
            assert_eq!(
                constants,
                if boxed {
                    vec![a_code, 1, 75, b_code, 19, 27, 75]
                } else {
                    vec![a_code, 75, b_code, 19, 27, 75]
                }
            );

            for (index, count) in [a, b].into_iter().zip(pops) {
                let case = plan.cases[index as usize];
                let locals = LocalPlan::for_case(&plan, case).unwrap();
                let entry = case.entry.unwrap();
                assert_eq!(plan.layout.entry_abi(entry).is_split(), split);
                assert_eq!(locals.constructor_tag.is_some(), split);
                assert_eq!(
                    Fixture::calls(&module, index as usize, HostSections::POP_FUNCTION),
                    count
                );
                let sps::EntryParameters::Continuation { result, environment } = entry else {
                    unreachable!()
                };
                let ValuePattern::Var(def) = plan.arena.vpats[result] else { unreachable!() };
                // A write to depth (local 0) precedes the bindings of each popped word.
                let mut expected = Vec::new();
                if let Some(tag) = locals.constructor_tag {
                    expected.extend([0, tag]);
                }
                expected.extend([
                    0,
                    locals.pattern(result).unwrap(),
                    locals.variable(def).unwrap(),
                ]);
                if boxed {
                    expected.extend([0, locals.pattern(environment).unwrap()]);
                }
                if index == b {
                    let ValuePattern::VCons(pair) = &plan.arena.vpats[environment] else {
                        unreachable!()
                    };
                    for &field in &pair.items {
                        if !boxed {
                            expected.push(0);
                        }
                        expected.push(locals.pattern(field).unwrap());
                    }
                }
                // The first value temporary starts the receiver body.
                let writes: Vec<_> = Fixture::case_ops(&module, index as usize)
                    .take_while(
                        |op| !matches!(op, Operator::LocalTee { local_index } if *local_index != 0),
                    )
                    .filter_map(|op| match op {
                        | Operator::LocalSet { local_index } => Some(local_index),
                        | _ => None,
                    })
                    .collect();
                assert_eq!(writes, expected, "{strategy:?}, receiver {index}");
            }

            // The early return and both callbacks must reach either receiver through the table.
            for case in [1, 2, plan.label(wrapper).unwrap() as usize] {
                let ops: Vec<_> = Fixture::case_ops(&module, case)
                    .take_while(|op| !matches!(op, Operator::Else))
                    .collect();
                assert!(!ops.iter().any(|op| matches!(op, Operator::ReturnCall { .. })));
                assert_eq!(
                    ops.iter()
                        .filter(|op| matches!(op, Operator::ReturnCallIndirect { .. }))
                        .count(),
                    1
                );
                let calls = |function: FuncRef| {
                    ops.iter().enumerate().filter_map(move |(i, op)| match op {
                        | Operator::Call { function_index } if *function_index == function.0 => {
                            Some(i)
                        }
                        | _ => None,
                    })
                };
                // Open the continuation once, after any closure environment and argument.
                let openings = match case {
                    | 1 => 2,
                    | 2 => 3,
                    | _ => 1,
                };
                assert_eq!(calls(HostSections::POP_FUNCTION).count(), openings);
                let pushes: Vec<_> = calls(HostSections::PUSH_FUNCTION).collect();
                assert_eq!(pushes.len(), 1 + usize::from(split));
                if split {
                    // Pushing the last Wasm operand first leaves the encoded tag on top.
                    let first = pushes[0];
                    assert_eq!(pushes[1], first + 1);
                    assert!(matches!(ops[first - 1], Operator::LocalGet { local_index: 0 }));
                    assert!(matches!(ops[first - 2], Operator::LocalTee { .. }));
                    let payload = &ops[first - 3];
                    let tag = &ops[first - 4];
                    if case == 2 {
                        assert!(matches!(tag, Operator::I64Const { value: 3 }));
                        assert!(matches!(payload, Operator::LocalGet { .. }));
                    } else {
                        assert!(matches!(tag, Operator::I64Const { value: 1 }));
                        assert!(matches!(payload, Operator::I64Const { value: 1 }));
                    }
                }
            }
        }
    }

    #[test]
    fn long_stack_prefix_emits_on_a_small_compiler_stack() {
        std::thread::Builder::new()
            .stack_size(512 * 1024)
            .spawn(|| {
                let mut fixture = Fixture::new();
                let mut stack = sps::StackVar.build(&mut fixture.arena, None);
                // Each package bounds the temporary evidence dropped by the logical validators.
                // Emission sees one continuous prefix of 128 * (126 args + code + unit) nodes.
                for _ in 0..128 {
                    for _ in 0..126 {
                        let value: ValueId = sps::Triv.build(&mut fixture.arena, None);
                        stack = sps::Cons(value, stack).build(&mut fixture.arena, None);
                    }
                    let captured = sps::Triv.build(&mut fixture.arena, None);
                    let environment = sps::Triv.build(&mut fixture.arena, None);
                    let result = sps::Hole.build(&mut fixture.arena, None);
                    let entry = sps::EntryParameters::Continuation { result, environment };
                    stack = fixture.continuation(captured, entry, stack);
                }
                let root = sps::SHole(stack).build(&mut fixture.arena, None);
                let program =
                    SpsLowProgram::try_new(fixture.arena, root, SpsFragment::BranchJoin).unwrap();
                let boxed = Emitter::new(&program)
                    .with_representation(RepresentationStrategy::Boxed)
                    .run()
                    .unwrap();
                let local = Emitter::new(&program).run().unwrap();
                for (module, pushes, pops) in [(&boxed, 16_384, 2), (&local, 16_384 - 128, 1)] {
                    Validator::new().validate_all(module.as_bytes()).unwrap();
                    assert_eq!(Fixture::calls(module, 0, HostSections::PUSH_FUNCTION), pushes);
                    assert_eq!(Fixture::calls(module, 1, HostSections::POP_FUNCTION), pops);
                }
            })
            .unwrap()
            .join()
            .unwrap();
    }

    #[test]
    fn structured_module_validates() {
        let program = Fixture::new().closed_let_chain(4);
        let module = Emitter::new(&program).run().unwrap();
        Validator::new().validate_all(module.as_bytes()).unwrap();
    }

    #[test]
    fn boxed_literal_module_validates() {
        let mut fixture = Fixture::new();
        let body = fixture.hole();
        let bindee =
            Literal::Float(zydeco_syntax::FloatLiteral::from(1.5)).build(&mut fixture.arena, None);
        let binder = sps::Hole.build(&mut fixture.arena, None);
        let root = sps::LetValue { binder, bindee, tail: body }.build(&mut fixture.arena, None);
        let program = SpsLowProgram::try_new(fixture.arena, root, SpsFragment::BranchJoin).unwrap();
        let module = Emitter::new(&program).run().unwrap();

        Validator::new().validate_all(module.as_bytes()).unwrap();
    }

    #[test]
    fn lexical_computations_do_not_become_wasm_functions() {
        let program = Fixture::new().closed_let_chain(16);
        let module = Emitter::new(&program).run().unwrap();
        let bodies = Parser::new(0)
            .parse_all(module.as_bytes())
            .filter(|payload| matches!(payload, Ok(Payload::CodeSectionEntry(_))))
            .count();

        // pair, one root case, and entry. The sixteen LetValue nodes are
        // structured instructions inside the root case rather than functions.
        assert_eq!(bodies, 3);
    }

    impl Fixture {
        fn int(&mut self, value: i64) -> ValueId {
            Literal::Integer(sps::IntegerLiteral::Int(value)).build(&mut self.arena, None)
        }

        fn jump(&mut self, label: DefId, args: &[ValueId]) -> CompuId {
            let mut stack = sps::StackVar.build(&mut self.arena, None);
            for &arg in args.iter().rev() {
                stack = sps::Cons(arg, stack).build(&mut self.arena, None);
            }
            sps::JumpLabel { label, stack }.build(&mut self.arena, None)
        }

        fn pop_args(&mut self, patterns: &[VPatId], mut tail: CompuId) -> CompuId {
            for &pattern in patterns.iter().rev() {
                let binder = sps::Cons(pattern, sps::StackVar);
                let bindee = sps::StackVar.build(&mut self.arena, None);
                tail = sps::LetArg { binder, bindee, tail }.build(&mut self.arena, None);
            }
            tail
        }

        fn check_closed_call(
            mut self, label: DefId, body: CompuId, tail: CompuId, root_args: usize,
            other: Option<(DefId, usize)>,
        ) {
            let missing = self.arena.admin.fresh_def();
            let kind = sps::LabelKind::Closed;
            let root = sps::LetLabel { label, kind, recursive: false, body, tail }
                .build(&mut self.arena, None);
            let program =
                SpsLowProgram::try_new(self.arena, root, SpsFragment::Duplicating).unwrap();
            for &strategy in RepresentationStrategy::ALL {
                let module = Emitter::new(&program).with_representation(strategy).run().unwrap();
                let types = Validator::new().validate_all(module.as_bytes()).unwrap();
                let plan = ModulePlan::new(&program, strategy).unwrap();
                let case = plan.label(label).unwrap();
                let target = plan.case_function(case);
                assert_eq!(plan.cases[case as usize].body, body);
                assert!(ModulePlan::CLOSED_LABEL_TRANSPORT.parameters().is_empty());
                if let Computation::Ext(sps::CompuExt::JumpLabel(jump)) =
                    &program.arena().inner.compus[tail]
                {
                    let (function, rest) = plan.closed_call(label, jump.stack).unwrap();
                    assert_eq!(function.0, target.0);
                    assert_eq!(rest, jump.stack);
                    assert!(matches!(plan.closed_call(missing, jump.stack),
                        Err(EmitError::MissingBlock(id)) if id == missing));
                }
                let signature = types[types.as_ref().core_function_at(target.0)].unwrap_func();
                assert_eq!(signature.params(), [wasmparser::ValType::I64]);
                assert!(signature.results().is_empty());
                let check_jump = |caller, count| {
                    assert_eq!(
                        Self::calls(&module, caller, HostSections::PUSH_FUNCTION),
                        count,
                        "{strategy} case {caller}"
                    );
                    let targets = Self::case_ops(&module, caller).filter_map(|op| match op {
                        | Operator::ReturnCall { function_index } => Some(function_index),
                        | _ => None,
                    });
                    assert!(targets.eq([target.0]), "{strategy} case {caller}");
                };
                check_jump(0, root_args);
                if let Some((q, count)) = other {
                    check_jump(plan.label(q).unwrap() as usize, count);
                } else {
                    // The isolated case ends in a hole, so only its argument bindings pop.
                    assert_eq!(
                        Self::calls(&module, case as usize, HostSections::POP_FUNCTION),
                        root_args,
                        "{strategy}"
                    );
                }
            }
        }
    }

    #[test]
    fn scalar_conversions_follow_the_ordinary_word_abi() {
        use sps::*;
        for (ty, literals) in [
            (IntegerType::Int, [IntegerLiteral::Int(7), IntegerLiteral::Int(3)]),
            (IntegerType::UInt, [IntegerLiteral::UInt(7), IntegerLiteral::UInt(3)]),
            (IntegerType::Int64, [IntegerLiteral::Int64(7), IntegerLiteral::Int64(3)]),
        ] {
            let mut fixture = Fixture::new();
            let operands = literals.map(|n| Literal::Integer(n).build(&mut fixture.arena, None));
            let bindee =
                Primitive { operation: PrimitiveOp::Integer(ty, IntegerArithmetic::Sub), operands }
                    .build(&mut fixture.arena, None);
            let root = LetValue {
                binder: Hole.build(&mut fixture.arena, None),
                bindee,
                tail: fixture.hole(),
            }
            .build(&mut fixture.arena, None);
            let program =
                SpsLowProgram::try_new(fixture.arena, root, SpsFragment::BranchJoin).unwrap();
            for &policy in RepresentationStrategy::ALL {
                let module = Emitter::new(&program).with_representation(policy).run().unwrap();
                Validator::new().validate_all(module.as_bytes()).unwrap();
                let mut ops = Fixture::case_ops(&module, 0);
                let mut inputs = 0;
                for op in ops.by_ref() {
                    match op {
                        | Operator::I64Sub => break,
                        | Operator::I64ShrS if ty == IntegerType::Int => inputs += 1,
                        | Operator::I64ShrU if ty == IntegerType::UInt => inputs += 1,
                        | Operator::I64Load { .. } if ty == IntegerType::Int64 => inputs += 1,
                        | _ => {}
                    }
                }
                assert_eq!(inputs, 2, "{ty} {policy}");
                if ty == IntegerType::Int64 {
                    assert!(ops.any(|op| matches!(op, Operator::I64Store { .. })));
                    assert_eq!(Fixture::calls(&module, 0, HostSections::ALLOC_FUNCTION), 3);
                } else {
                    assert!(ops.any(|op| matches!(op, Operator::I64Or)));
                    assert_eq!(Fixture::calls(&module, 0, HostSections::ALLOC_FUNCTION), 0);
                }
            }
        }
    }

    #[test]
    fn closed_label_groups_keep_one_stack_word_per_argument() {
        use sps::*;
        for (width, product) in [(1, false), (1, true), (2, true), (2, false)] {
            let mut fixture = Fixture::new();
            let label = fixture.arena.admin.fresh_def();
            let mut patterns: Vec<VPatId> =
                (0..width).map(|_| Hole.build(&mut fixture.arena, None)).collect();
            let mut values: Vec<ValueId> =
                [5, 9].into_iter().take(width).map(|n| fixture.int(n)).collect();
            if product {
                patterns = vec![VCons::new(patterns).build(&mut fixture.arena, None)];
                values = vec![VCons::new(values).build(&mut fixture.arena, None)];
            }
            let end = fixture.hole();
            let body = fixture.pop_args(&patterns, end);
            let tail = fixture.jump(label, &values);
            fixture.check_closed_call(label, body, tail, if product { 1 } else { width }, None);
        }
    }

    #[test]
    fn closed_label_tuple_and_scalar_use_two_stack_words() {
        use sps::*;
        let mut fixture = Fixture::new();
        let [p, a, b, c] = std::array::from_fn(|_| fixture.arena.admin.fresh_def());
        let fields: [VPatId; 2] = [a, b].map(|def| def.build(&mut fixture.arena, None));
        let tuple = VCons::new(fields.into()).build(&mut fixture.arena, None);
        let scalar = c.build(&mut fixture.arena, None);
        let end = fixture.hole();
        let body = fixture.pop_args(&[tuple, scalar], end);
        let values = vec![fixture.int(20), fixture.int(22)];
        let tuple = VCons::new(values).build(&mut fixture.arena, None);
        let scalar = fixture.int(7);
        let tail = fixture.jump(p, &[tuple, scalar]);
        fixture.check_closed_call(p, body, tail, 2, None);
    }

    #[test]
    fn closed_label_jumps_in_uncalled_cases_use_the_explicit_stack() {
        use sps::*;
        enum Caller {
            Short,
            Matching,
            BoxedTuple,
        }
        for caller in [Caller::Short, Caller::Matching, Caller::BoxedTuple] {
            let mut fixture = Fixture::new();
            let [p, q, a, b] = std::array::from_fn(|_| fixture.arena.admin.fresh_def());
            let fields: Vec<VPatId> = [a, b].map(|def| def.build(&mut fixture.arena, None)).into();
            let values = vec![fixture.int(20), fixture.int(22)];
            let (patterns, args) = if matches!(caller, Caller::BoxedTuple) {
                (
                    vec![VCons::new(fields).build(&mut fixture.arena, None)],
                    vec![VCons::new(values).build(&mut fixture.arena, None)],
                )
            } else {
                (fields, values)
            };
            let stack = Cons(fixture.int(0), StackVar.build(&mut fixture.arena, None))
                .build(&mut fixture.arena, None);
            let function = ExternalFunction::Host(BuiltinValueRole::Exit.into());
            let exit = ExternCall { function, stack }.build(&mut fixture.arena, None);
            let body = fixture.pop_args(&patterns, exit);
            let full = fixture.jump(p, &args);
            let (other, count) = match caller {
                | Caller::Short => {
                    let args = [fixture.int(19)];
                    (fixture.jump(p, &args), 1)
                }
                | Caller::Matching => {
                    let args = [fixture.int(19), fixture.int(23)];
                    (fixture.jump(p, &args), 2)
                }
                | Caller::BoxedTuple => {
                    let v = fixture.arena.admin.fresh_def();
                    let arg = v.build(&mut fixture.arena, None);
                    let pattern = v.build(&mut fixture.arena, None);
                    let jump = fixture.jump(p, &[arg]);
                    (fixture.pop_args(&[pattern], jump), 1)
                }
            };
            let kind = LabelKind::Closed;
            let tail = LetLabel { label: q, kind, recursive: false, body: other, tail: full }
                .build(&mut fixture.arena, None);
            fixture.check_closed_call(p, body, tail, args.len(), Some((q, count)));
        }
    }

    #[test]
    fn local_labels_stay_in_their_function_and_closed_labels_become_cases() {
        // label p • -> _ ! • in compare 1 < 2 | true -> jump p ! • | false -> jump p ! • end,
        // bound as a local label and then as a closed one.
        for (kind, cases) in [(sps::LabelKind::Local, 1), (sps::LabelKind::Closed, 2)] {
            let mut fixture = Fixture::new();
            let label: DefId = fixture.arena.admin.fresh_def();
            let body = fixture.hole();
            let jumps = [0, 1].map(|_| {
                let stack = sps::StackVar.build(&mut fixture.arena, None);
                sps::JumpLabel { label, stack }.build(&mut fixture.arena, None)
            });
            let operands = [1, 2].map(|value| {
                Literal::Integer(sps::IntegerLiteral::Int(value)).build(&mut fixture.arena, None)
            });
            let tail = sps::CompareBranch {
                operation: sps::ComparisonOp::Integer(
                    sps::IntegerType::Int,
                    sps::ComparisonPredicate::Lt,
                ),
                operands,
                when_true: jumps[0],
                when_false: jumps[1],
            }
            .build(&mut fixture.arena, None);
            let root = sps::LetLabel { label, kind, recursive: false, body, tail }
                .build(&mut fixture.arena, None);
            let program =
                SpsLowProgram::try_new(fixture.arena, root, SpsFragment::Duplicating).unwrap();
            let module = Emitter::new(&program).run().unwrap();
            Validator::new().validate_all(module.as_bytes()).unwrap();
            let bodies = Parser::new(0)
                .parse_all(module.as_bytes())
                .filter(|payload| matches!(payload, Ok(Payload::CodeSectionEntry(_))))
                .count();
            // pair, entry, and one case per root or closed label.
            assert_eq!(bodies, 2 + cases);
        }
    }

    #[test]
    fn emission_is_deterministic() {
        let program = Fixture::new().closed_let_chain(8);
        let first = Emitter::new(&program).run().unwrap();
        let second = Emitter::new(&program).run().unwrap();

        assert_eq!(first, second);
    }

    #[test]
    fn per_case_local_plan_isolates_tiny_blocks_from_large_roots() {
        let mut fixture = Fixture::new();
        let label: DefId = fixture.arena.admin.fresh_def();
        let environment = sps::Hole.build(&mut fixture.arena, None);
        let block_body = fixture.hole();
        let block = sps::Block {
            label,
            entry: sps::EntryParameters::Closure { environment },
            body: block_body,
        }
        .build(&mut fixture.arena, None);

        let mut tail = fixture.hole();
        for _ in 0..20 {
            let bindee = sps::Triv.build(&mut fixture.arena, None);
            let binder = sps::Hole.build(&mut fixture.arena, None);
            tail = sps::LetValue { binder, bindee, tail }.build(&mut fixture.arena, None);
        }
        let binder = sps::Hole.build(&mut fixture.arena, None);
        let root = sps::LetValue { binder, bindee: block, tail }.build(&mut fixture.arena, None);
        let program = SpsLowProgram::try_new(fixture.arena, root, SpsFragment::BranchJoin).unwrap();
        let module = Emitter::new(&program).run().unwrap();
        Validator::new().validate_all(module.as_bytes()).unwrap();

        let local_counts = Parser::new(0)
            .parse_all(module.as_bytes())
            .filter_map(|payload| match payload {
                | Ok(Payload::CodeSectionEntry(body)) => {
                    let count: u32 = body
                        .get_locals_reader()
                        .unwrap()
                        .into_iter()
                        .map(|entry| entry.unwrap().0)
                        .sum();
                    Some(count)
                }
                | _ => None,
            })
            .collect::<Vec<_>>();
        // pair, root case (0), tiny block case (1), entry.
        assert_eq!(local_counts.len(), 4);
        let root_locals = local_counts[1];
        let block_locals = local_counts[2];
        assert!(root_locals > 40, "expected large root local count, got {root_locals}");
        assert!(block_locals < 12, "expected tiny block local count (< 12), got {block_locals}");
    }

    #[test]
    fn recursive_local_and_closed_labels_validate() {
        for kind in [sps::LabelKind::Local, sps::LabelKind::Closed] {
            let mut fixture = Fixture::new();
            let label: DefId = fixture.arena.admin.fresh_def();
            let done = fixture.hole();
            let self_stack = sps::StackVar.build(&mut fixture.arena, None);
            let self_jump =
                sps::JumpLabel { label, stack: self_stack }.build(&mut fixture.arena, None);
            let operands = [1, 2].map(|value| {
                Literal::Integer(sps::IntegerLiteral::Int(value)).build(&mut fixture.arena, None)
            });
            let body = sps::CompareBranch {
                operation: sps::ComparisonOp::Integer(
                    sps::IntegerType::Int,
                    sps::ComparisonPredicate::Lt,
                ),
                operands,
                when_true: done,
                when_false: self_jump,
            }
            .build(&mut fixture.arena, None);
            let tail_stack = sps::StackVar.build(&mut fixture.arena, None);
            let tail = sps::JumpLabel { label, stack: tail_stack }.build(&mut fixture.arena, None);
            let root = sps::LetLabel { label, kind, recursive: true, body, tail }
                .build(&mut fixture.arena, None);
            let program =
                SpsLowProgram::try_new(fixture.arena, root, SpsFragment::Duplicating).unwrap();
            let module = Emitter::new(&program).run().unwrap();
            Validator::new().validate_all(module.as_bytes()).unwrap();
        }
    }

    #[test]
    fn nullary_and_non_nullary_constructors_validate_without_nullary_allocation() {
        let mut fixture = Fixture::new();
        let triv = sps::Triv.build(&mut fixture.arena, None);
        let nullary = sps::Ctor(sps::CtorIdx { idx: 0, name: "None".into() }, triv)
            .build(&mut fixture.arena, None);
        assert_eq!(fixture.arena.inner.nullary_ctor_tag(nullary), Some(0));

        let lit = Literal::Integer(sps::IntegerLiteral::Int(42)).build(&mut fixture.arena, None);
        let boxed = sps::Ctor(sps::CtorIdx { idx: 1, name: "Some".into() }, lit)
            .build(&mut fixture.arena, None);
        assert_eq!(fixture.arena.inner.nullary_ctor_tag(boxed), None);

        let y: DefId = fixture.arena.admin.fresh_def();
        let arm0 = sps::Matcher {
            binder: sps::Ctor(
                sps::CtorIdx { idx: 0, name: "None".into() },
                sps::Hole.build(&mut fixture.arena, None),
            )
            .build(&mut fixture.arena, None),
            tail: fixture.hole(),
        };
        let arm1 = sps::Matcher {
            binder: sps::Ctor(
                sps::CtorIdx { idx: 1, name: "Some".into() },
                sps::Hole.build(&mut fixture.arena, None),
            )
            .build(&mut fixture.arena, None),
            tail: fixture.hole(),
        };
        let branch = sps::SCoprodMatch { scrut: nullary, arms: vec![arm0, arm1] }
            .build(&mut fixture.arena, None);
        let y_pat = y.build(&mut fixture.arena, None);
        let root = sps::LetValue { binder: y_pat, bindee: boxed, tail: branch }
            .build(&mut fixture.arena, None);
        let program =
            SpsLowProgram::try_new(fixture.arena, root, SpsFragment::Duplicating).unwrap();
        let module = Emitter::new(&program).run().unwrap();
        Validator::new().validate_all(module.as_bytes()).unwrap();
    }
}
