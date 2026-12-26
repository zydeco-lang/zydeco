mod verify;
pub use verify::ClosedLabelError;

use crate::EmitError;
use crate::raw_scalars::peel_leading_let_args_with_tails;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use zydeco_abi::DirectTextOp;
use zydeco_stackir::SpsLowProgram;
use zydeco_stackir::low::layout::{
    CallLayout, ClosedLabelTransport, ClosedParameter, StackWord, ValueRep,
};
use zydeco_stackir::low::protocols::{ScalarFlow, ScalarSource};
use zydeco_stackir::low::representation::{RepresentationPolicy, RepresentationStrategy};
use zydeco_stackir::low::scalar::ScalarPlans;
use zydeco_stackir::low::syntax::{
    self as sps, CompuId, Computation, DefId, EntryProtocol, ExternalFunction, LabelKind, LetLabel,
    SpsLowArena, StackId, VPatId, Value, ValueExt, ValueId, ValuePattern,
};
use zydeco_stackir::protocol::ValueProtocol;
use zydeco_syntax::scalar::ScalarType;
use zydeco_syntax::{
    ForeignImport, ForeignLibraryName, HostOp, Literal, PrimitiveType, UnitImport,
};

pub(crate) const MAX_CLOSED_LABEL_REGS: usize = 8;

/// Cross-case direct-register calling convention for one reachable `LabelKind::Closed` label.
#[derive(Clone, Debug)]
struct ClosedLabelAbi {
    params: Vec<ClosedParameter>,
    inner_body: CompuId,
}

impl ClosedLabelAbi {
    fn transport(&self) -> ClosedLabelTransport<'_> {
        ClosedLabelTransport::NativePrefix { params: &self.params, inner_body: self.inner_body }
    }
}

/// A first-order native procedure compiled as its own `CallConv::Tail` function.
#[derive(Clone, Copy)]
pub(crate) struct Case {
    pub(crate) index: usize,
    pub(crate) label: Option<DefId>,
    pub(crate) entry: Option<sps::EntryParameters>,
    pub(crate) body: CompuId,
}

/// Static immutable UTF-8 `HeapString` record (`[len: u64 LE, utf8_bytes..., padding]`) in `.rodata`.
pub(crate) struct StaticStringLiteral {
    pub(crate) symbol: String,
    pub(crate) bytes: Vec<u8>,
}

/// Deterministic compilation plan for one `SpsLowProgram`.
pub(crate) struct ModulePlan<'p> {
    pub(crate) arena: &'p SpsLowArena,
    pub(crate) cases: Vec<Case>,
    pub(crate) case_labels: HashMap<DefId, usize>,
    closed_labels: HashMap<DefId, ClosedLabelAbi>,
    def_scalars: HashMap<DefId, ScalarState>,
    pub(crate) static_strings: Vec<StaticStringLiteral>,
    pub(crate) string_indices: HashMap<ValueId, usize>,
    pub(crate) host_roles: BTreeSet<HostOp>,
    pub(crate) foreign_imports: Vec<ForeignImport>,
    pub(crate) foreign_libraries: Vec<ForeignLibraryName>,
    pub(crate) unit_imports: Vec<UnitImport>,
    pub(crate) strategy: RepresentationStrategy,
    pub(crate) layout: CallLayout<'p>,
    pub(crate) scalars: ScalarPlans,
}

impl<'p> ModulePlan<'p> {
    pub(crate) fn new(
        program: &'p SpsLowProgram, strategy: RepresentationStrategy,
    ) -> Result<Self, EmitError> {
        let arena = program.arena();
        let (cases, case_labels) = collect_cases(arena, program.root());
        let (static_strings, string_indices) = collect_strings(arena);
        let (host_roles, foreign_imports, foreign_libraries, unit_imports) = collect_externs(arena);
        let layout = CallLayout::new(program, &strategy)?;
        let scalars = ScalarPlans::new(program, strategy.scalar_boxing());
        let facts =
            ClosedLabelCollector::collect(arena, &cases, &case_labels, &layout, &scalars, strategy);
        let closed_labels = facts.verify(&cases, facts.select(&cases))?;

        Ok(Self {
            arena,
            cases,
            def_scalars: facts.def_scalars,
            case_labels,
            closed_labels,
            static_strings,
            string_indices,
            host_roles,
            foreign_imports,
            foreign_libraries,
            unit_imports,
            strategy,
            layout,
            scalars,
        })
    }

    pub(crate) fn scalar_type(&self, def: DefId) -> Option<ScalarType> {
        match self.def_scalars.get(&def) {
            | Some(ScalarState::Scalar(ty)) => Some(*ty),
            | _ => None,
        }
    }

    pub(crate) fn is_code_label(&self, def: DefId) -> bool {
        self.case_labels.contains_key(&def)
    }

    pub(crate) fn closed_label(&self, def: DefId) -> Option<ClosedLabelTransport<'_>> {
        let case = &self.cases[*self.case_labels.get(&def)?];
        if case.entry.is_some() {
            return None;
        }
        Some(
            self.closed_labels
                .get(&def)
                .map_or(ClosedLabelTransport::StackOnly, ClosedLabelAbi::transport),
        )
    }

    pub(crate) fn raw_scalars_enabled(&self) -> bool {
        self.strategy != RepresentationStrategy::Boxed
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum ScalarState {
    Top,
    Scalar(ScalarType),
    Boxed,
}

impl ScalarState {
    pub(crate) fn meet(self, other: Self) -> Self {
        match (self, other) {
            | (Self::Top, x) | (x, Self::Top) => x,
            | (Self::Scalar(a), Self::Scalar(b)) if a == b => Self::Scalar(a),
            | _ => Self::Boxed,
        }
    }
}

fn scalar_of_primitive(primitive: PrimitiveType) -> Option<ScalarType> {
    match primitive {
        | PrimitiveType::Integer(ty) => Some(ScalarType::Integer(ty)),
        | PrimitiveType::Float(ty) => Some(ScalarType::Float(ty)),
        | PrimitiveType::Char | PrimitiveType::String | PrimitiveType::ByteArray => None,
    }
}

fn scalar_of_protocol(protocol: &ValueProtocol) -> Option<ScalarType> {
    match *protocol {
        | ValueProtocol::Primitive(prim) => scalar_of_primitive(prim),
        | _ => None,
    }
}

struct ClosedLabelCollector<'a> {
    arena: &'a SpsLowArena,
    case_labels: &'a HashMap<DefId, usize>,
    layout: &'a CallLayout<'a>,
    scalars: &'a ScalarPlans,
    closed_defs: HashSet<DefId>,
    reachable_cases: HashSet<usize>,
    worklist: Vec<usize>,
    visited_compus: HashSet<CompuId>,
    closed_jumps: HashMap<DefId, Vec<StackId>>,
    value_ref_labels: HashSet<DefId>,
    unboxed_tuple_vars: HashMap<DefId, usize>,
    def_scalars: HashMap<DefId, ScalarState>,
}

impl<'a> ClosedLabelCollector<'a> {
    fn collect(
        arena: &'a SpsLowArena, cases: &[Case], case_labels: &'a HashMap<DefId, usize>,
        layout: &'a CallLayout<'a>, scalars: &'a ScalarPlans, strategy: RepresentationStrategy,
    ) -> Self {
        let closed_defs: HashSet<DefId> = cases
            .iter()
            .filter_map(|case| case.entry.is_none().then_some(case.label).flatten())
            .collect();
        let mut facts = Self {
            arena,
            case_labels,
            layout,
            scalars,
            closed_defs,
            reachable_cases: HashSet::new(),
            worklist: Vec::new(),
            visited_compus: HashSet::new(),
            closed_jumps: HashMap::new(),
            value_ref_labels: HashSet::new(),
            unboxed_tuple_vars: HashMap::new(),
            def_scalars: HashMap::new(),
        };
        if strategy == RepresentationStrategy::Boxed {
            return facts;
        }

        // Emission compiles even uncalled cases. Their jumps constrain a reachable target's
        // signature, but must not make a dead target eligible for specialization.
        let mut flow = ScalarFlow::default();
        for (id, compu) in arena.inner.compus.iter() {
            flow.record(&arena.inner, id);
            if let Computation::Ext(sps::CompuExt::JumpLabel(jump)) = compu
                && facts.closed_defs.contains(&jump.label)
            {
                facts.closed_jumps.entry(jump.label).or_default().push(jump.stack);
            }
        }
        for (_, value) in arena.inner.values.iter() {
            if let Value::Var(def) = value
                && facts.closed_defs.contains(def)
            {
                facts.value_ref_labels.insert(*def);
            }
        }
        facts.reachable_cases.insert(0);
        facts.worklist.push(0);
        while let Some(case_idx) = facts.worklist.pop() {
            let case = cases[case_idx];
            if let Some(entry) = case.entry {
                for (_, pat) in facts.layout.entry_abi(entry).bindings() {
                    facts.record_pattern_protocols(pat);
                }
            }
            facts.visit_compu(case.body);
        }
        facts.propagate_scalars(flow);
        facts
    }

    fn eligible(&self, case: &Case) -> Option<&[StackId]> {
        let label = case.label?;
        if case.entry.is_some()
            || !self.reachable_cases.contains(&case.index)
            || self.value_ref_labels.contains(&label)
        {
            return None;
        }
        self.closed_jumps.get(&label).map(Vec::as_slice)
    }

    fn record_def_state(&mut self, def: DefId, state: ScalarState) {
        self.def_scalars.entry(def).and_modify(|cur| *cur = cur.meet(state)).or_insert(state);
    }

    fn record_pattern_protocols(&mut self, root: VPatId) {
        let mut stack = vec![root];
        while let Some(pat_id) = stack.pop() {
            match &self.arena.inner.vpats[&pat_id] {
                | ValuePattern::Hole(_) | ValuePattern::Triv(_) => {}
                | ValuePattern::Var(def) => {
                    if let Some(proto) = self.arena.inner.pattern_protocols.get(pat_id)
                        && let Some(ty) = scalar_of_protocol(proto)
                    {
                        self.record_def_state(*def, ScalarState::Scalar(ty));
                    }
                }
                | ValuePattern::Ctor(sps::Ctor(_, body)) => stack.push(*body),
                | ValuePattern::Alias(sps::Alias(pats)) => stack.extend(pats.iter().copied()),
                | ValuePattern::VCons(sps::VCons { items }) => stack.extend(items.iter().copied()),
            }
        }
    }

    fn mark_case_reachable(&mut self, label: DefId) {
        if let Some(&idx) = self.case_labels.get(&label)
            && self.reachable_cases.insert(idx)
        {
            self.worklist.push(idx);
        }
    }

    fn visit_value(&mut self, root: ValueId) {
        let mut stack = vec![root];
        while let Some(id) = stack.pop() {
            match &self.arena.inner.values[&id] {
                | Value::Hole(_) | Value::Triv(_) | Value::Literal(_) | Value::Var(_) => {}
                | Value::Ext(ValueExt::Block(block)) => {
                    if let Some(EntryProtocol::Continuation(proto)) =
                        self.arena.inner.entry_protocols.get(id)
                        && let sps::EntryParameters::Continuation { result, .. } = block.entry
                        && let ValuePattern::Var(def) = self.arena.inner.vpats[&result]
                        && let Some(ty) = scalar_of_protocol(proto)
                    {
                        self.record_def_state(def, ScalarState::Scalar(ty));
                    }
                    self.mark_case_reachable(block.label);
                }
                | Value::Ext(ValueExt::ClosurePackage(sps::ClosurePackage {
                    environment,
                    code,
                })) => {
                    stack.push(*environment);
                    stack.push(*code);
                }
                | Value::Ctor(sps::Ctor(_, body)) => stack.push(*body),
                | Value::VCons(sps::VCons { items }) => stack.extend(items.iter().copied()),
                | Value::AddrOffset(sps::AddrOffset { base, displacement }) => {
                    stack.push(*base);
                    stack.push(*displacement);
                }
                | Value::Primitive(sps::Primitive { operands, .. }) => {
                    stack.extend(operands.iter().copied());
                }
            }
        }
    }

    fn visit_stack(&mut self, id: StackId) {
        for word in self.layout.stack(id) {
            if let StackWord::Value(value) = word {
                self.visit_value(value);
            }
        }
    }

    fn visit_compu(&mut self, root: CompuId) {
        zydeco_foundation::stack::maybe_grow(|| self.visit_compu_inner(root))
    }

    fn visit_compu_inner(&mut self, mut id: CompuId) {
        loop {
            if !self.visited_compus.insert(id) {
                return;
            }
            if let Some(call) = self.scalars.memory(id) {
                for binding in &call.address_bindings {
                    self.visit_value(binding.value);
                    self.record_pattern_protocols(binding.binder);
                }
                for &input in &call.inputs {
                    self.visit_value(input);
                }
                self.visit_value(call.store_address);
                for &load_addr in &call.load_addresses {
                    self.visit_value(load_addr);
                }
                id = call.next;
                continue;
            }
            match &self.arena.inner.compus[&id] {
                | Computation::Hole(sps::SHole(stack))
                | Computation::ExternCall(sps::ExternCall { stack, .. }) => {
                    self.visit_stack(*stack);
                    return;
                }
                | Computation::ProductMatch(sps::SProductMatch { scrut, binder, body }) => {
                    self.visit_value(*scrut);
                    self.record_pattern_protocols(*binder);
                    id = *body;
                }
                | Computation::CoprodMatch(sps::SCoprodMatch { scrut, arms }) => {
                    self.visit_value(*scrut);
                    for arm in arms {
                        self.record_pattern_protocols(arm.binder);
                        self.visit_compu(arm.tail);
                    }
                    return;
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
                    self.visit_compu(*when_true);
                    self.visit_compu(*when_false);
                    return;
                }
                | Computation::LetValue(sps::LetValue { binder, bindee, tail }) => {
                    if !self.scalars.elided(id) {
                        self.visit_value(*bindee);
                        self.record_let_value(*binder, *bindee);
                    }
                    id = *tail;
                }
                | Computation::LetStack(sps::LetStack { bindee, tail, .. }) => {
                    self.visit_stack(*bindee);
                    id = *tail;
                }
                | Computation::LetArg(sps::LetArg { binder: sps::Cons(pat, _), bindee, tail }) => {
                    self.visit_stack(*bindee);
                    self.record_pattern_protocols(*pat);
                    id = *tail;
                }
                | Computation::CoCase(sps::SCoMatch { scrut, arms }) => {
                    self.visit_stack(*scrut);
                    for arm in arms {
                        self.visit_compu(arm.tail);
                    }
                    return;
                }
                | Computation::Memory(sps::MemoryStep::Load { scalar, address, result, next }) => {
                    self.visit_value(*address);
                    self.record_pattern_protocols(*result);
                    if let ValuePattern::Var(def) = self.arena.inner.vpats[result]
                        && let Some(ty) = scalar.value_type()
                    {
                        self.record_def_state(def, ScalarState::Scalar(ty));
                    }
                    id = *next;
                }
                | Computation::Memory(sps::MemoryStep::Store { address, value, next, .. }) => {
                    self.visit_value(*address);
                    self.visit_value(*value);
                    id = *next;
                }
                | Computation::Ext(sps::CompuExt::Jump(sps::Jump { target, argument, stack })) => {
                    self.visit_value(*target);
                    self.visit_value(self.layout.jump_abi(*argument).value());
                    self.visit_stack(*stack);
                    return;
                }
                | Computation::Ext(sps::CompuExt::LetLabel(let_label)) => {
                    if let_label.kind == LabelKind::Local {
                        self.visit_compu(let_label.body);
                    }
                    id = let_label.tail;
                }
                | Computation::Ext(sps::CompuExt::JumpLabel(sps::JumpLabel { label, stack })) => {
                    self.visit_stack(*stack);
                    if self.closed_defs.contains(label) {
                        self.mark_case_reachable(*label);
                    }
                    return;
                }
                | Computation::Ext(sps::CompuExt::OpenClosure(sps::OpenClosure {
                    package,
                    environment,
                    code,
                    body,
                })) => {
                    self.visit_value(*package);
                    self.record_pattern_protocols(*environment);
                    self.record_pattern_protocols(*code);
                    id = *body;
                }
                | Computation::Ext(sps::CompuExt::OpenContinuation(sps::OpenContinuation {
                    package,
                    code,
                    body,
                })) => {
                    self.visit_stack(*package);
                    self.record_pattern_protocols(*code);
                    id = *body;
                }
            }
        }
    }

    fn record_let_value(&mut self, binder: VPatId, bindee: ValueId) {
        self.record_pattern_protocols(binder);
        let ValuePattern::Var(def) = self.arena.inner.vpats[&binder] else {
            return;
        };
        if let Value::VCons(sps::VCons { items }) = &self.arena.inner.values[&bindee]
            && self.layout.unboxing().unboxed_vars.get(def).copied() == Some(items.len())
        {
            self.unboxed_tuple_vars.insert(def, items.len());
            return;
        }
        // Aliases take their evidence from the source in propagate_scalars.
        if !matches!(self.arena.inner.values[&bindee], Value::Var(_)) {
            self.def_scalars.insert(def, self.producer(bindee));
        }
    }

    fn producer(&self, value: ValueId) -> ScalarState {
        match &self.arena.inner.values[&value] {
            | Value::Literal(lit) => {
                ScalarType::of_literal(lit).map_or(ScalarState::Boxed, ScalarState::Scalar)
            }
            | Value::Primitive(_) => {
                ScalarState::Scalar(self.scalars.call(value).program.region().output)
            }
            | Value::Var(def)
                if !self.case_labels.contains_key(def)
                    && !self.layout.unboxing().unboxed_vars.contains_key(def) =>
            {
                self.def_scalars.get(def).copied().unwrap_or(ScalarState::Boxed)
            }
            | _ => ScalarState::Boxed,
        }
    }

    fn propagate_scalars(&mut self, flow: ScalarFlow) {
        // A pattern can suggest a representation, but never seed a forwarding cycle.
        let sources = flow.finish(&self.arena.inner);
        for &def in sources.keys() {
            self.def_scalars.insert(def, ScalarState::Top);
        }
        let mut users = HashMap::<DefId, Vec<DefId>>::new();
        for (def, source) in sources {
            let state = match source {
                | ScalarSource::Alias(src) => {
                    users.entry(src).or_default().push(def);
                    continue;
                }
                | ScalarSource::Parameter { incoming, complete: true, .. } => {
                    incoming.into_iter().fold(ScalarState::Top, |state, (_, value)| {
                        if let Value::Var(src) = self.arena.inner.values[&value] {
                            users.entry(src).or_default().push(def);
                            state
                        } else {
                            state.meet(self.producer(value))
                        }
                    })
                }
                | ScalarSource::Parameter { .. } => ScalarState::Boxed,
            };
            self.def_scalars.insert(def, state);
        }

        let mut work: Vec<_> = users.keys().copied().collect();
        self.propagate(&users, &mut work);
        // Any remaining Top is a copy cycle without a concrete producer. Its users
        // must fall back even if a separate edge supplies a known scalar.
        for (&def, state) in &mut self.def_scalars {
            if *state == ScalarState::Top {
                *state = ScalarState::Boxed;
                work.push(def);
            }
        }
        self.propagate(&users, &mut work);
    }

    fn propagate(&mut self, users: &HashMap<DefId, Vec<DefId>>, work: &mut Vec<DefId>) {
        while let Some(src) = work.pop() {
            let state = self.def_scalars.get(&src).copied().unwrap_or(ScalarState::Boxed);
            if let Some(dests) = users.get(&src) {
                for &dst in dests {
                    let prev = self.def_scalars[&dst];
                    let next = prev.meet(state);
                    if next != prev {
                        self.def_scalars.insert(dst, next);
                        work.push(dst);
                    }
                }
            }
        }
    }

    fn arg_matches_scalar(&self, val: ValueId, expected: ScalarType) -> bool {
        self.producer(val) == ScalarState::Scalar(expected)
    }

    fn arg_matches_tuple(&self, val: ValueId, arity: usize) -> bool {
        match &self.arena.inner.values[&val] {
            | Value::VCons(sps::VCons { items }) => items.len() == arity,
            | Value::Var(def) => self.unboxed_tuple_vars.get(def).copied() == Some(arity),
            | _ => false,
        }
    }

    fn is_simple_tuple_pattern(&self, pat_id: VPatId) -> Option<usize> {
        let ValuePattern::VCons(sps::VCons { items }) = &self.arena.inner.vpats[&pat_id] else {
            return None;
        };
        if items.is_empty() {
            return None;
        }
        let all_simple = items.iter().all(|&item| match self.arena.inner.vpats[&item] {
            | ValuePattern::Hole(_) | ValuePattern::Triv(_) => true,
            | ValuePattern::Var(def) => {
                !self.case_labels.contains_key(&def)
                    && !self.layout.unboxing().unboxed_vars.contains_key(def)
            }
            | ValuePattern::Ctor(_) | ValuePattern::Alias(_) | ValuePattern::VCons(_) => false,
        });
        all_simple.then_some(items.len())
    }

    fn raw_scalar_param(&self, pat: VPatId) -> Option<ScalarType> {
        let ValuePattern::Var(def) = self.arena.inner.vpats[&pat] else {
            return None;
        };
        if self.case_labels.contains_key(&def)
            || self.layout.unboxing().unboxed_vars.contains_key(def)
        {
            return None;
        }
        let proto = self.arena.inner.pattern_protocols.get(pat)?;
        scalar_of_protocol(proto)
    }

    fn preferred_param(&self, pat: VPatId) -> ValueRep {
        if let Some(ty) = self.raw_scalar_param(pat) {
            ValueRep::RawScalar(ty)
        } else if let Some(arity) = self.is_simple_tuple_pattern(pat) {
            ValueRep::FlattenedTuple { arity }
        } else {
            ValueRep::Word
        }
    }

    fn accepts(&self, abi: ValueRep, val: ValueId) -> bool {
        match abi {
            | ValueRep::RawScalar(ty) => self.arg_matches_scalar(val, ty),
            | ValueRep::FlattenedTuple { arity } => self.arg_matches_tuple(val, arity),
            | ValueRep::Word => {
                let unboxing = self.layout.unboxing();
                match self.arena.inner.values[val] {
                    | Value::Var(def) => !unboxing.unboxed_vars.contains_key(def),
                    | _ => !unboxing.values.contains(val),
                }
            }
        }
    }

    fn select(&self, cases: &[Case]) -> HashMap<DefId, ClosedLabelAbi> {
        let mut out = HashMap::new();
        for case in cases {
            let Some(label) = case.label else { continue };
            let Some(jumps) = self.eligible(case) else { continue };
            let peeled_pairs = peel_leading_let_args_with_tails(
                self.arena,
                self.layout.unboxing(),
                case.body,
                MAX_CLOSED_LABEL_REGS,
            );
            if peeled_pairs.is_empty() {
                continue;
            }
            let incoming: Vec<Vec<ValueId>> = jumps
                .iter()
                .map(|&stack| self.layout.peel_args(stack, peeled_pairs.len()).0)
                .collect();
            let min_args = incoming.iter().map(Vec::len).min().unwrap_or(0);
            if min_args == 0 {
                continue;
            }

            let mut params = Vec::with_capacity(min_args);
            let mut used_regs = 0usize;
            for (slot, &(pat, _)) in peeled_pairs.iter().take(min_args).enumerate() {
                if used_regs >= MAX_CLOSED_LABEL_REGS {
                    break;
                }
                let preferred = self.preferred_param(pat);
                let abi = if used_regs + preferred.slots().len() <= MAX_CLOSED_LABEL_REGS
                    && incoming.iter().all(|args| self.accepts(preferred, args[slot]))
                {
                    preferred
                } else {
                    ValueRep::Word
                };
                used_regs += abi.slots().len();
                params.push(ClosedParameter { pattern: pat, rep: abi });
            }
            let inner_body = peeled_pairs[params.len() - 1].1;
            out.insert(label, ClosedLabelAbi { params, inner_body });
        }
        out
    }
}

fn collect_cases(arena: &SpsLowArena, root: CompuId) -> (Vec<Case>, HashMap<DefId, usize>) {
    let mut named = Vec::new();
    for (_, value) in arena.inner.values.iter() {
        if let Value::Ext(ValueExt::Block(block)) = value {
            named.push((block.label, Some(block.entry), block.body));
        }
    }
    for (_, compu) in arena.inner.compus.iter() {
        if let Computation::Ext(sps::CompuExt::LetLabel(LetLabel {
            label,
            kind: sps::LabelKind::Closed,
            body,
            ..
        })) = compu
        {
            named.push((*label, None, *body));
        }
    }
    // Sort by label id so emitted functions and symbols are byte-reproducible.
    named.sort_unstable_by_key(|(label, _, _)| *label);

    let mut cases = Vec::with_capacity(1 + named.len());
    cases.push(Case { index: 0, label: None, entry: None, body: root });
    for (offset, (label, entry, body)) in named.into_iter().enumerate() {
        cases.push(Case { index: 1 + offset, label: Some(label), entry, body });
    }
    let case_labels =
        cases.iter().filter_map(|case| case.label.map(|label| (label, case.index))).collect();
    (cases, case_labels)
}

fn collect_strings(arena: &SpsLowArena) -> (Vec<StaticStringLiteral>, HashMap<ValueId, usize>) {
    let mut entries = Vec::new();
    for (id, value) in arena.inner.values.iter() {
        if let Value::Literal(Literal::String(text)) = value {
            entries.push((id, text.as_str().to_owned()));
        }
    }
    entries.sort_unstable_by_key(|(id, _)| *id);

    let mut deduplicated: BTreeMap<String, usize> = BTreeMap::new();
    let mut literals = Vec::new();
    let mut string_indices = HashMap::new();
    for (id, text) in entries {
        let index = if let Some(&existing) = deduplicated.get(&text) {
            existing
        } else {
            let index = literals.len();
            let raw = text.as_bytes();
            let total = (8 + raw.len()).next_multiple_of(8);
            let mut bytes = Vec::with_capacity(total);
            bytes.extend_from_slice(&(raw.len() as u64).to_le_bytes());
            bytes.extend_from_slice(raw);
            bytes.resize(total, 0);
            literals.push(StaticStringLiteral { symbol: format!("zydeco_str_{index}"), bytes });
            deduplicated.insert(text, index);
            index
        };
        string_indices.insert(id, index);
    }
    (literals, string_indices)
}

fn collect_externs(
    arena: &SpsLowArena,
) -> (BTreeSet<HostOp>, Vec<ForeignImport>, Vec<ForeignLibraryName>, Vec<UnitImport>) {
    let mut host_roles = BTreeSet::new();
    let mut foreign_map: BTreeMap<(String, String), ForeignImport> = BTreeMap::new();
    let mut foreign_libs = BTreeSet::new();
    let mut unit_map: BTreeMap<(String, String), UnitImport> = BTreeMap::new();

    for (_, compu) in arena.inner.compus.iter() {
        let Computation::ExternCall(call) = compu else { continue };
        match &call.function {
            | ExternalFunction::Host(role) => {
                if DirectTextOp::from_host(*role).is_none() {
                    host_roles.insert(*role);
                }
            }
            | ExternalFunction::Foreign(import) => {
                foreign_libs.insert(import.target.library.clone());
                foreign_map.insert(
                    (
                        import.target.library.as_str().to_owned(),
                        import.target.symbol.as_str().to_owned(),
                    ),
                    import.clone(),
                );
            }
            | ExternalFunction::Unit(import) => {
                unit_map.insert(
                    (
                        import.target.library.as_str().to_owned(),
                        import.target.symbol.as_str().to_owned(),
                    ),
                    import.clone(),
                );
            }
        }
    }

    (
        host_roles,
        foreign_map.into_values().collect(),
        foreign_libs.into_iter().collect(),
        unit_map.into_values().collect(),
    )
}

#[cfg(test)]
mod tests {
    mod closed_label;

    use super::ModulePlan;
    use crate::{liveness::CaseLiveness, raw_scalars::RawScalarPlan};
    use zydeco_stackir::{
        SpsFragment, SpsLowProgram,
        low::{RepresentationStrategy, syntax::*},
    };

    #[test]
    fn only_text_operations_requiring_the_runtime_are_declared() {
        use zydeco_abi::IntrinsicOp;

        let mut arena = SpsLowArena::default();
        for op in [
            IntrinsicOp::StringByteLength,
            IntrinsicOp::StringAsByteArray,
            IntrinsicOp::ByteArrayLength,
            IntrinsicOp::CharCodepoint,
            IntrinsicOp::CharFromCodepoint,
            IntrinsicOp::ByteArrayGet,
            IntrinsicOp::ByteArrayToString,
        ] {
            let function = ExternalFunction::Host(op.into());
            let stack = StackVar.build(&mut arena, None);
            let _: CompuId = ExternCall { function, stack }.build(&mut arena, None);
        }
        let (roles, ..) = super::collect_externs(&arena);
        assert_eq!(roles, [IntrinsicOp::ByteArrayToString.into()].into());
    }

    #[test]
    fn peeled_parameters_and_live_captures_agree_at_local_jumps() {
        let mut arena = SpsLowArena::default();
        let [label, a, b, x, y, k] = std::array::from_fn(|_| arena.admin.fresh_def());
        let int = |v, arena: &mut SpsLowArena| -> ValueId {
            Literal::Integer(IntegerLiteral::Int(v)).build(arena, None)
        };

        // A local label takes two scalars. One caller supplies both syntactically, followed by
        // a continuation capturing x and y. The other takes b from the ambient stack.
        let mut body = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
        for def in [b, a] {
            let binder = Cons(def.build(&mut arena, None), StackVar);
            let bindee = StackVar.build(&mut arena, None);
            body = LetArg { binder, bindee, tail: body }.build(&mut arena, None);
        }
        let result = Hole.build(&mut arena, None);
        let fields: Vec<VPatId> = (0..2).map(|_| Hole.build(&mut arena, None)).collect();
        let environment = VCons::new(fields).build(&mut arena, None);
        let entry = EntryParameters::Continuation { result, environment };
        let end = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
        let code = Block { label: k, entry, body: end }.build(&mut arena, None);
        let fields: Vec<ValueId> = [x, y].map(|def| def.build(&mut arena, None)).into();
        let env: ValueId = VCons::new(fields).build(&mut arena, None);
        let residual = Cons(env, StackVar.build(&mut arena, None)).build(&mut arena, None);
        let package = ContinuationPackage { code, residual }.build(&mut arena, None);
        let stack = Cons(int(2, &mut arena), package).build(&mut arena, None);
        let stack = Cons(int(1, &mut arena), stack).build(&mut arena, None);
        let when_true = JumpLabel { label, stack }.build(&mut arena, None);
        let ambient = StackVar.build(&mut arena, None);
        let stack = Cons(int(3, &mut arena), ambient).build(&mut arena, None);
        let when_false = JumpLabel { label, stack }.build(&mut arena, None);
        let tail = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
            operands: [int(1, &mut arena), int(2, &mut arena)],
            when_true,
            when_false,
        }
        .build(&mut arena, None);
        let ambient = StackVar.build(&mut arena, None);
        let bindee = Cons(int(4, &mut arena), ambient).build(&mut arena, None);
        let tail = LetStack { binder: StackVar, bindee, tail }.build(&mut arena, None);
        let mut root = LetLabel { label, kind: LabelKind::Local, recursive: false, body, tail }
            .build(&mut arena, None);
        for (def, value) in [(y, 6), (x, 5)] {
            let binder = def.build(&mut arena, None);
            let bindee = Literal::Integer(IntegerLiteral::Int64(value)).build(&mut arena, None);
            root = LetValue { binder, bindee, tail: root }.build(&mut arena, None);
        }
        let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
        for &strategy in RepresentationStrategy::ALL {
            let plan = ModulePlan::new(&program, strategy).unwrap();
            let case = plan.cases[0];
            let live = CaseLiveness::analyze(&plan, case);
            assert!(live.live_defs(when_true).eq([x, y]), "{strategy}");
            assert!(live.live_defs(when_false).next().is_none(), "{strategy}");
            let raw = RawScalarPlan::analyze(&plan, case).unwrap();
            assert_eq!(raw.contains(a), strategy != RepresentationStrategy::Boxed);
            assert!(!raw.contains(b), "{strategy} must pop the shortfall as a word");
            assert!(!raw.contains(x) && !raw.contains(y), "{strategy} must root both captures");
        }
    }

    fn build_let_args(arena: &mut SpsLowArena, pats: &[VPatId], mut tail: CompuId) -> CompuId {
        for &pat in pats.iter().rev() {
            let bindee = StackVar.build(arena, None);
            tail = LetArg { binder: Cons(pat, StackVar), bindee, tail }.build(arena, None);
        }
        tail
    }

    fn push_args(arena: &mut SpsLowArena, vals: &[ValueId], mut rest: StackId) -> StackId {
        for &val in vals.iter().rev() {
            rest = Cons(val, rest).build(arena, None);
        }
        rest
    }

    #[test]
    fn closed_label_abi_promotes_scalars_and_tuples_and_disables_when_boxed() {
        use super::ValueRep;
        use crate::ClosedLabelError as Error;
        use cranelift_codegen::{
            ir::{
                AbiParam,
                types::{F32, F64, I64},
            },
            isa::CallConv,
        };
        use zydeco_stackir::low::layout::SlotKind::{GcWord, RawScalar};
        use zydeco_stackir::protocol::ValueProtocol;
        use zydeco_syntax::{FloatType, IntegerType, PrimitiveType, scalar::ScalarType};

        let mut arena = SpsLowArena::default();
        let [label, p_i, p_f, p_t1, p_t2, p_w, p_u, p_f32, k_var] =
            std::array::from_fn(|_| arena.admin.fresh_def());
        let mut typed = |def: DefId, ty| {
            let pattern = def.build(&mut arena, None);
            arena.inner.pattern_protocols.insert_new(pattern, ValueProtocol::Primitive(ty));
            pattern
        };
        let pat_i = typed(p_i, PrimitiveType::Integer(IntegerType::Int64));
        let pat_f = typed(p_f, PrimitiveType::Float(FloatType::Float64));
        let pat_f32 = typed(p_f32, PrimitiveType::Float(FloatType::Float32));
        let pat_u = typed(p_u, PrimitiveType::Integer(IntegerType::Int));
        let pat_t1 = p_t1.build(&mut arena, None);
        let pat_t2 = p_t2.build(&mut arena, None);
        let pat_tuple = VCons::new(vec![pat_t1, pat_t2]).build(&mut arena, None);
        let pat_w = p_w.build(&mut arena, None);
        let inner = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
        let patterns = [pat_i, pat_f, pat_tuple, pat_w, pat_u, pat_f32];
        let body = build_let_args(&mut arena, &patterns, inner);

        let v_i = Literal::Integer(IntegerLiteral::Int64(7)).build(&mut arena, None);
        let v_f = Literal::Float(FloatLiteral::Float64(1.5_f64.to_bits())).build(&mut arena, None);
        let t_a = Literal::Integer(IntegerLiteral::Int(1)).build(&mut arena, None);
        let t_b = Literal::Integer(IntegerLiteral::Int(2)).build(&mut arena, None);
        let v_tup = VCons::new(vec![t_a, t_b]).build(&mut arena, None);
        let v_w = Literal::Integer(IntegerLiteral::Int64(9)).build(&mut arena, None);
        let v_u = Literal::Integer(IntegerLiteral::Int64(10)).build(&mut arena, None);
        let v_f32 =
            Literal::Float(FloatLiteral::Float32(2.5_f32.to_bits())).build(&mut arena, None);
        let ambient = StackVar.build(&mut arena, None);
        let values = [v_i, v_f, v_tup, v_w, v_u, v_f32];
        let stack = push_args(&mut arena, &values, ambient);
        let jump = JumpLabel { label, stack }.build(&mut arena, None);

        let k_block = Block {
            label: k_var,
            entry: EntryParameters::Closure { environment: Hole.build(&mut arena, None) },
            body: jump,
        }
        .build(&mut arena, None);
        let call_k = Jump {
            target: k_block,
            argument: EntryArgument::Closure { environment: Triv.build(&mut arena, None) },
            stack: StackVar.build(&mut arena, None),
        }
        .build(&mut arena, None);
        let root =
            LetLabel { label, kind: LabelKind::Closed, recursive: false, body, tail: call_k }
                .build(&mut arena, None);

        let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
        let boxed = ModulePlan::new(&program, RepresentationStrategy::Boxed).unwrap();
        let original = boxed.closed_label(label).unwrap();
        assert_eq!(original, super::ClosedLabelTransport::StackOnly);
        assert_eq!(original.body(body), body);
        let (args, rest) = original.arguments(&boxed.layout, stack);
        assert_eq!(args.len(), 0);
        assert_eq!(rest, stack);
        assert_eq!(crate::module::closed_label_sig(original).params.len(), 2);
        assert_eq!(boxed.closed_label(k_var), None);
        assert_eq!(boxed.closed_label(p_i), None);

        for strategy in [
            RepresentationStrategy::Direct,
            RepresentationStrategy::Local,
            RepresentationStrategy::Shared,
        ] {
            let plan = ModulePlan::new(&program, strategy).unwrap();
            let closed = plan.closed_label(label).expect("closed label must be promoted");
            let reps = [
                ValueRep::RawScalar(ScalarType::Integer(IntegerType::Int64)),
                ValueRep::RawScalar(ScalarType::Float(FloatType::Float64)),
                ValueRep::FlattenedTuple { arity: 2 },
                ValueRep::Word,
                ValueRep::Word,
                ValueRep::RawScalar(ScalarType::Float(FloatType::Float32)),
            ];
            assert!(
                closed
                    .parameters()
                    .iter()
                    .map(|p| (p.pattern, p.rep))
                    .eq(patterns.into_iter().zip(reps))
            );
            assert_eq!(closed.body(body), inner);
            let (args, rest) = closed.arguments(&plan.layout, stack);
            assert!(args.eq(reps.into_iter().zip(values)));
            assert_eq!(rest, ambient);
            assert_eq!(
                closed.slots().collect::<Vec<_>>(),
                [
                    RawScalar(ScalarType::Integer(IntegerType::Int64)),
                    RawScalar(ScalarType::Float(FloatType::Float64)),
                    GcWord,
                    GcWord,
                    GcWord,
                    GcWord,
                    RawScalar(ScalarType::Float(FloatType::Float32)),
                ],
                "{strategy}"
            );
            let sig = crate::module::closed_label_sig(closed);
            assert_eq!(sig.call_conv, CallConv::Tail);
            assert_eq!(
                sig.params.iter().map(|p| p.value_type).collect::<Vec<_>>(),
                [I64, I64, I64, F64, I64, I64, I64, I64, F32]
            );
            assert_eq!(sig.returns, [AbiParam::new(I64)]);
            let raw = ValueRep::RawScalar(ScalarType::Integer(IntegerType::Int));
            // Int and Int64 both lower to I64. Only the original protocol distinguishes them.
            for (slot, actual) in [(0, raw), (1, reps[5])] {
                closed_label::reject(
                    &plan,
                    label,
                    |row| row.params[slot].rep = actual,
                    Error::Representation { label, slot, expected: reps[slot], actual },
                );
            }
            // The fifth binder has an Int protocol but the argument is an Int64.
            closed_label::reject(
                &plan,
                label,
                |row| row.params[4].rep = raw,
                Error::Argument { label, stack, slot: 4, expected: raw, value: v_u },
            );
        }
    }

    #[test]
    fn closed_label_abi_handles_shortfall_dead_labels_and_reg_cap() {
        use super::{MAX_CLOSED_LABEL_REGS, ValueRep};
        use zydeco_stackir::protocol::ValueProtocol;
        use zydeco_syntax::{IntegerType, PrimitiveType, scalar::ScalarType};

        // Shortfall JumpLabel limits peeled parameter count.
        let mut arena = SpsLowArena::default();
        let [label, a, b] = std::array::from_fn(|_| arena.admin.fresh_def());
        let pat_a = a.build(&mut arena, None);
        arena
            .inner
            .pattern_protocols
            .insert_new(pat_a, ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int)));
        let pat_b = b.build(&mut arena, None);
        arena
            .inner
            .pattern_protocols
            .insert_new(pat_b, ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int)));
        let body = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
        let body = build_let_args(&mut arena, &[pat_a, pat_b], body);
        let full_args = [
            Literal::Integer(IntegerLiteral::Int(1)).build(&mut arena, None),
            Literal::Integer(IntegerLiteral::Int(2)).build(&mut arena, None),
        ];
        let s_full = StackVar.build(&mut arena, None);
        let suffix = Cons(full_args[1], s_full).build(&mut arena, None);
        let full_stack = Cons(full_args[0], suffix).build(&mut arena, None);
        let j_full = JumpLabel { label, stack: full_stack }.build(&mut arena, None);
        let short_arg = [Literal::Integer(IntegerLiteral::Int(3)).build(&mut arena, None)];
        let s_short = StackVar.build(&mut arena, None);
        let short_stack = push_args(&mut arena, &short_arg, s_short);
        let j_short = JumpLabel { label, stack: short_stack }.build(&mut arena, None);
        let cmp = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
            operands: [
                Literal::Integer(IntegerLiteral::Int(0)).build(&mut arena, None),
                Literal::Integer(IntegerLiteral::Int(0)).build(&mut arena, None),
            ],
            when_true: j_full,
            when_false: j_short,
        }
        .build(&mut arena, None);
        let tail =
            LetStack { binder: StackVar, bindee: StackVar.build(&mut arena, None), tail: cmp }
                .build(&mut arena, None);
        let root = LetLabel { label, kind: LabelKind::Closed, recursive: false, body, tail }
            .build(&mut arena, None);
        let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
        let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
        let closed = plan.closed_label(label).unwrap();
        let rep = ValueRep::RawScalar(ScalarType::Integer(IntegerType::Int));
        assert_eq!(closed.parameters(), &[super::ClosedParameter { pattern: pat_a, rep }]);
        for (stack, first, suffix) in
            [(full_stack, full_args[0], suffix), (short_stack, short_arg[0], s_short)]
        {
            let (args, rest) = closed.arguments(&plan.layout, stack);
            assert!(args.eq([(rep, first)]));
            assert_eq!(rest, suffix);
        }

        // Unreachable Closed label (0 jumps) is skipped.
        let mut arena = SpsLowArena::default();
        let label = arena.admin.fresh_def();
        let pat = arena.admin.fresh_def().build(&mut arena, None);
        let body = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
        let body = build_let_args(&mut arena, &[pat], body);
        let tail = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
        let root = LetLabel { label, kind: LabelKind::Closed, recursive: false, body, tail }
            .build(&mut arena, None);
        let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
        assert_eq!(
            ModulePlan::new(&program, RepresentationStrategy::Local).unwrap().closed_label(label),
            Some(super::ClosedLabelTransport::StackOnly)
        );

        // Register budget caps flattened tuples at MAX_CLOSED_LABEL_REGS = 8.
        let mut arena = SpsLowArena::default();
        let label = arena.admin.fresh_def();
        let mut pats = Vec::new();
        let mut args = Vec::new();
        for _ in 0..3 {
            let fields: Vec<VPatId> =
                (0..3).map(|_| arena.admin.fresh_def().build(&mut arena, None)).collect();
            pats.push(VCons::new(fields).build(&mut arena, None));
            let vals: Vec<ValueId> = (0..3)
                .map(|i| Literal::Integer(IntegerLiteral::Int(i)).build(&mut arena, None))
                .collect();
            args.push(VCons::new(vals).build(&mut arena, None));
        }
        let body = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
        let body = build_let_args(&mut arena, &pats, body);
        let s = StackVar.build(&mut arena, None);
        let tail =
            JumpLabel { label, stack: push_args(&mut arena, &args, s) }.build(&mut arena, None);
        let root = LetLabel { label, kind: LabelKind::Closed, recursive: false, body, tail }
            .build(&mut arena, None);
        let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
        let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
        let closed = plan.closed_label(label).unwrap();
        assert_eq!(
            closed.parameters().iter().map(|p| p.rep).collect::<Vec<_>>(),
            vec![
                ValueRep::FlattenedTuple { arity: 3 },
                ValueRep::FlattenedTuple { arity: 3 },
                ValueRep::Word,
            ]
        );
        let total_regs = closed.slots().count();
        assert!(total_regs <= MAX_CLOSED_LABEL_REGS);
        assert_eq!(total_regs, 7);
        let wrong = ValueRep::FlattenedTuple { arity: 2 };
        closed_label::reject(
            &plan,
            label,
            |row| row.params[0].rep = wrong,
            crate::ClosedLabelError::Representation {
                label,
                slot: 0,
                expected: closed.parameters()[0].rep,
                actual: wrong,
            },
        );
        closed_label::reject(
            &plan,
            label,
            |row| row.params[2].rep = closed.parameters()[0].rep,
            crate::ClosedLabelError::Width { label, width: 9 },
        );
    }
}
