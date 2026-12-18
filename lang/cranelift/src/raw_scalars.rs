//! Intra-case raw scalar promotion for boxed (`Int64`, `UInt64`, `Float64`) and immediate
//! (`Int`, `UInt`, `Int8..32`, `UInt8..32`, `Float32`) scalars.
//!
//! Keeps non-escaping (and profitable cold-exit) scalars in raw Cranelift `I64`/`F32`/`F64`
//! SSA registers across local `LetValue`, `MemoryStep::{Load, Store}`, `CompareBranch`,
//! `AddrOffset`, and peeled local `LetLabel` / `CoCase` arm parameters. Every promoted `DefId`
//! is excluded from GC root spilling (`live_root_variables`).

use crate::plan::{Case, ModulePlan};
use cranelift_codegen::ir::{Type, types};
use std::collections::{HashMap, HashSet};
use zydeco_machine::word::ScalarRepresentation;
use zydeco_stackir::low::syntax::{
    self as sps, CompuId, Computation, DefId, LabelKind, SpsLowArena, Stack, StackExt, StackId,
    VPatId, Value, ValueExt, ValueId, ValuePattern,
};
use zydeco_stackir::protocol::ValueProtocol;
use zydeco_syntax::primitive::ComparisonOp;
use zydeco_syntax::scalar::ScalarType;
use zydeco_syntax::{FloatType, IntegerType, PrimitiveType};

pub(crate) const MAX_PEELED_LABEL_ARGS: usize = 16;

/// Peel up to `MAX_PEELED_LABEL_ARGS` leading `LetArg`s consuming the ambient stack `•`.
pub(crate) fn peel_leading_let_args(
    arena: &SpsLowArena, plan: &ModulePlan, mut body: CompuId,
) -> (Vec<VPatId>, CompuId) {
    let mut peeled = Vec::new();
    while peeled.len() < MAX_PEELED_LABEL_ARGS
        && let Computation::LetArg(sps::LetArg { binder: sps::Cons(pat, _), bindee, tail }) =
            arena.inner.compus[&body]
        && matches!(arena.inner.stacks[&bindee], Stack::Var(_))
        && !plan.unboxing.patterns.contains(pat)
    {
        peeled.push(pat);
        body = tail;
    }
    (peeled, body)
}

/// If `body` is a `CoCase` over ambient `•`, return each unique `dtor.idx` arm with its
/// peeled leading `LetArg` patterns and inner body.
pub(crate) fn peel_local_cocase_arms(
    arena: &SpsLowArena, plan: &ModulePlan, body: CompuId,
) -> Option<Vec<(usize, Vec<VPatId>, CompuId)>> {
    let Computation::CoCase(sps::SCoMatch { scrut, arms }) = &arena.inner.compus[&body] else {
        return None;
    };
    if !matches!(arena.inner.stacks[scrut], Stack::Var(_)) {
        return None;
    }
    let mut seen = HashSet::new();
    let mut out = Vec::with_capacity(arms.len());
    for sps::CoMatcher { dtor: sps::Cons(dtor, _), tail } in arms {
        if seen.insert(dtor.idx) {
            let (peeled, inner_body) = peel_leading_let_args(arena, plan, *tail);
            out.push((dtor.idx, peeled, inner_body));
        }
    }
    Some(out)
}

pub(crate) fn raw_clif_type(ty: ScalarType) -> Type {
    match ty {
        | ScalarType::Float(FloatType::Float64) => types::F64,
        | ScalarType::Float(FloatType::Float32) => types::F32,
        | ScalarType::Integer(_) => types::I64,
    }
}

/// Per-case set of `DefId`s held as raw unboxed 64-bit scalars (`I64` or `F64`).
#[derive(Default)]
pub(crate) struct RawScalarPlan {
    raw_defs: HashMap<DefId, ScalarType>,
}

impl RawScalarPlan {
    pub(crate) fn analyze(arena: &SpsLowArena, plan: &ModulePlan, case: Case) -> Self {
        if !plan.raw_scalars_enabled() {
            return Self::default();
        }
        let mut collector = Collector {
            arena,
            plan,
            def_origins: HashMap::new(),
            def_loop_depth: HashMap::new(),
            known_boxed_scalars: HashMap::new(),
            local_labels: HashMap::new(),
            uses: HashMap::new(),
            visited: HashSet::new(),
        };
        if let Some(entry) = case.entry {
            for (_, pat) in entry.words() {
                collector.record_pattern_protocols(pat);
            }
        }
        collector.visit_compu(case.body, 0);
        collector.solve()
    }

    pub(crate) fn get(&self, def: DefId) -> Option<ScalarType> {
        self.raw_defs.get(&def).copied()
    }

    pub(crate) fn contains(&self, def: DefId) -> bool {
        self.raw_defs.contains_key(&def)
    }
}

enum DefOrigin {
    Fixed(ScalarType),
    Alias(DefId),
    LabelParam { label: DefId, arm: Option<usize>, slot: usize },
}

enum DefUse {
    RawOp(ScalarType),
    AliasTo { dst: DefId, loop_depth: usize },
    JumpToParam { param: DefId, loop_depth: usize },
    Escape { loop_depth: usize },
}

struct SlotTable {
    peeled: Vec<Option<DefId>>,
    shortfall: Vec<bool>,
    incoming: Vec<Vec<ValueId>>,
}

impl SlotTable {
    fn from_patterns(arena: &SpsLowArena, patterns: &[VPatId]) -> Self {
        let peeled = patterns
            .iter()
            .map(|&pat| match arena.inner.vpats[&pat] {
                | ValuePattern::Var(def) => Some(def),
                | _ => None,
            })
            .collect::<Vec<_>>();
        let n = peeled.len();
        Self { peeled, shortfall: vec![false; n], incoming: vec![Vec::new(); n] }
    }
}

enum LocalLabelShape {
    Plain(SlotTable),
    CoCase { fallback_reached: bool, arms: HashMap<usize, SlotTable> },
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum TypeState {
    Top,
    Scalar(ScalarType),
    Boxed,
}

impl TypeState {
    fn meet(self, other: Self) -> Self {
        match (self, other) {
            | (Self::Top, x) | (x, Self::Top) => x,
            | (Self::Scalar(a), Self::Scalar(b)) if a == b => Self::Scalar(a),
            | _ => Self::Boxed,
        }
    }
}

struct Collector<'a> {
    arena: &'a SpsLowArena,
    plan: &'a ModulePlan,
    def_origins: HashMap<DefId, DefOrigin>,
    def_loop_depth: HashMap<DefId, usize>,
    known_boxed_scalars: HashMap<DefId, ScalarType>,
    local_labels: HashMap<DefId, LocalLabelShape>,
    uses: HashMap<DefId, Vec<DefUse>>,
    visited: HashSet<CompuId>,
}

impl Collector<'_> {
    fn record_pattern_protocols(&mut self, root: VPatId) {
        let mut stack = vec![root];
        while let Some(pat_id) = stack.pop() {
            match &self.arena.inner.vpats[&pat_id] {
                | ValuePattern::Hole(_) | ValuePattern::Triv(_) => {}
                | ValuePattern::Var(def) => {
                    let Some(ValueProtocol::Primitive(primitive)) =
                        self.arena.inner.pattern_protocols.get(pat_id)
                    else {
                        continue;
                    };
                    let ty = match *primitive {
                        | PrimitiveType::Integer(ty) => ScalarType::Integer(ty),
                        | PrimitiveType::Float(ty) => ScalarType::Float(ty),
                        | PrimitiveType::Char | PrimitiveType::String => continue,
                    };
                    self.known_boxed_scalars.insert(*def, ty);
                }
                | ValuePattern::Ctor(sps::Ctor(_, body)) => stack.push(*body),
                | ValuePattern::Alias(sps::Alias(pats)) => stack.extend(pats.iter().copied()),
                | ValuePattern::VCons(sps::VCons { items, .. }) => {
                    stack.extend(items.iter().copied());
                }
            }
        }
    }

    fn record_use(&mut self, def: DefId, usage: DefUse) {
        if !self.plan.is_code_label(def) {
            self.uses.entry(def).or_default().push(usage);
        }
    }

    fn visit_compu(&mut self, root: CompuId, loop_depth: usize) {
        zydeco_foundation::stack::maybe_grow(|| self.visit_compu_inner(root, loop_depth))
    }

    fn visit_compu_inner(&mut self, mut id: CompuId, loop_depth: usize) {
        loop {
            if !self.visited.insert(id) {
                return;
            }
            if let Some(call) = self.plan.scalars.memory(id) {
                for binding in &call.address_bindings {
                    self.visit_escaping_value(binding.value, loop_depth);
                }
                let load_count = call.load_addresses.len();
                for (idx, &input) in call.inputs.iter().enumerate() {
                    if let Value::Var(def) = self.arena.inner.values[&input] {
                        self.record_use(
                            def,
                            DefUse::RawOp(call.kernel.region().inputs[load_count + idx]),
                        );
                    } else {
                        self.visit_escaping_value(input, loop_depth);
                    }
                }
                self.visit_escaping_value(call.store_address, loop_depth);
                for &load_addr in &call.load_addresses {
                    self.visit_escaping_value(load_addr, loop_depth);
                }
                id = call.next;
                continue;
            }

            match &self.arena.inner.compus[&id] {
                | Computation::Hole(sps::SHole(stack)) => {
                    self.visit_escaping_stack(*stack, loop_depth);
                    return;
                }
                | Computation::ProductMatch(sps::SProductMatch { scrut, binder, body }) => {
                    self.visit_escaping_value(*scrut, loop_depth);
                    self.record_pattern_protocols(*binder);
                    id = *body;
                }
                | Computation::CoprodMatch(sps::SCoprodMatch { scrut, arms }) => {
                    self.visit_escaping_value(*scrut, loop_depth);
                    for arm in arms {
                        self.record_pattern_protocols(arm.binder);
                        self.visit_compu(arm.tail, loop_depth);
                    }
                    return;
                }
                | Computation::Compare(sps::CompareBranch {
                    operation,
                    operands,
                    when_true,
                    when_false,
                }) => {
                    let cmp_ty = match *operation {
                        | ComparisonOp::Integer(ty, _) => ScalarType::Integer(ty),
                        | ComparisonOp::Float(ty, _) => ScalarType::Float(ty),
                    };
                    for &operand in operands {
                        if let Value::Var(def) = self.arena.inner.values[&operand] {
                            self.record_use(def, DefUse::RawOp(cmp_ty));
                        } else {
                            self.visit_escaping_value(operand, loop_depth);
                        }
                    }
                    self.visit_compu(*when_true, loop_depth);
                    self.visit_compu(*when_false, loop_depth);
                    return;
                }
                | Computation::LetValue(sps::LetValue { binder, bindee, tail }) => {
                    if !self.plan.scalars.elided(id) {
                        self.visit_let_value(*binder, *bindee, loop_depth);
                    }
                    id = *tail;
                }
                | Computation::LetStack(sps::LetStack { bindee, tail, .. }) => {
                    self.visit_escaping_stack(*bindee, loop_depth);
                    id = *tail;
                }
                | Computation::LetArg(sps::LetArg { binder: sps::Cons(pat, _), bindee, tail }) => {
                    self.visit_escaping_stack(*bindee, loop_depth);
                    self.record_pattern_protocols(*pat);
                    id = *tail;
                }
                | Computation::CoCase(sps::SCoMatch { scrut, arms }) => {
                    self.visit_escaping_stack(*scrut, loop_depth);
                    for arm in arms {
                        self.visit_compu(arm.tail, loop_depth);
                    }
                    return;
                }
                | Computation::ExternCall(sps::ExternCall { stack, .. }) => {
                    self.visit_escaping_stack(*stack, loop_depth);
                    return;
                }
                | Computation::Memory(sps::MemoryStep::Load { scalar, address, result, next }) => {
                    self.visit_escaping_value(*address, loop_depth);
                    if let ValuePattern::Var(def) = self.arena.inner.vpats[result]
                        && let Some(ty) = scalar.value_type()
                    {
                        self.def_origins.insert(def, DefOrigin::Fixed(ty));
                        self.def_loop_depth.insert(def, loop_depth);
                    } else {
                        self.record_pattern_protocols(*result);
                    }
                    id = *next;
                }
                | Computation::Memory(sps::MemoryStep::Store { scalar, address, value, next }) => {
                    self.visit_escaping_value(*address, loop_depth);
                    if let Some(ty) = scalar.value_type()
                        && let Value::Var(def) = self.arena.inner.values[value]
                    {
                        self.record_use(def, DefUse::RawOp(ty));
                    } else {
                        self.visit_escaping_value(*value, loop_depth);
                    }
                    id = *next;
                }
                | Computation::Ext(sps::CompuExt::Jump(sps::Jump { target, argument, stack })) => {
                    self.visit_escaping_value(*target, loop_depth);
                    self.visit_escaping_value(argument.word().1, loop_depth);
                    self.visit_escaping_stack(*stack, loop_depth);
                    return;
                }
                | Computation::Ext(sps::CompuExt::LetLabel(let_label)) => {
                    self.visit_let_label(let_label, loop_depth);
                    return;
                }
                | Computation::Ext(sps::CompuExt::JumpLabel(jump)) => {
                    self.visit_jump_label(jump, loop_depth);
                    return;
                }
                | Computation::Ext(sps::CompuExt::OpenClosure(sps::OpenClosure {
                    package,
                    environment,
                    body,
                    ..
                })) => {
                    self.visit_escaping_value(*package, loop_depth);
                    self.record_pattern_protocols(*environment);
                    id = *body;
                }
                | Computation::Ext(sps::CompuExt::OpenContinuation(sps::OpenContinuation {
                    package,
                    body,
                    ..
                })) => {
                    self.visit_escaping_stack(*package, loop_depth);
                    id = *body;
                }
            }
        }
    }

    fn visit_let_value(&mut self, binder: VPatId, bindee: ValueId, loop_depth: usize) {
        let ValuePattern::Var(def) = self.arena.inner.vpats[&binder] else {
            self.visit_escaping_value(bindee, loop_depth);
            self.record_pattern_protocols(binder);
            return;
        };
        if self.plan.unboxing.unboxed_vars.contains_key(def) {
            self.visit_escaping_value(bindee, loop_depth);
            return;
        }
        match &self.arena.inner.values[&bindee] {
            | Value::Primitive(_) => {
                let out_ty = self.plan.scalars.call(bindee).program.region().output;
                self.def_origins.insert(def, DefOrigin::Fixed(out_ty));
                self.def_loop_depth.insert(def, loop_depth);
                self.visit_escaping_value(bindee, loop_depth);
            }
            | Value::Literal(lit) => {
                if let Some(ty) = ScalarType::of_literal(lit) {
                    self.def_origins.insert(def, DefOrigin::Fixed(ty));
                    self.def_loop_depth.insert(def, loop_depth);
                }
            }
            | Value::Var(src) if !self.plan.is_code_label(*src) => {
                self.def_origins.insert(def, DefOrigin::Alias(*src));
                self.def_loop_depth.insert(def, loop_depth);
                self.record_use(*src, DefUse::AliasTo { dst: def, loop_depth });
            }
            | _ => {
                self.visit_escaping_value(bindee, loop_depth);
                self.record_pattern_protocols(binder);
            }
        }
    }

    fn visit_let_label(&mut self, let_label: &sps::LetLabel, loop_depth: usize) {
        if let_label.kind == LabelKind::Closed {
            self.visit_compu(let_label.tail, loop_depth);
            return;
        }
        let body_depth = if let_label.recursive { loop_depth + 1 } else { loop_depth };
        let (peeled, inner_body) = peel_leading_let_args(self.arena, self.plan, let_label.body);
        if peeled.is_empty()
            && let Some(arms) = peel_local_cocase_arms(self.arena, self.plan, inner_body)
        {
            let mut arm_tables = HashMap::with_capacity(arms.len());
            for (dtor_idx, arm_peeled, _) in &arms {
                let table = SlotTable::from_patterns(self.arena, arm_peeled);
                for (slot, param) in table.peeled.iter().enumerate() {
                    if let Some(def) = *param {
                        self.def_origins.insert(
                            def,
                            DefOrigin::LabelParam {
                                label: let_label.label,
                                arm: Some(*dtor_idx),
                                slot,
                            },
                        );
                        self.def_loop_depth.insert(def, body_depth);
                    }
                }
                arm_tables.insert(*dtor_idx, table);
            }
            self.local_labels.insert(
                let_label.label,
                LocalLabelShape::CoCase { fallback_reached: false, arms: arm_tables },
            );
            self.visit_compu(let_label.tail, loop_depth);
            for (_, _, arm_inner_body) in arms {
                self.visit_compu(arm_inner_body, body_depth);
            }
        } else {
            let table = SlotTable::from_patterns(self.arena, &peeled);
            for (slot, param) in table.peeled.iter().enumerate() {
                if let Some(def) = *param {
                    self.def_origins.insert(
                        def,
                        DefOrigin::LabelParam { label: let_label.label, arm: None, slot },
                    );
                    self.def_loop_depth.insert(def, body_depth);
                }
            }
            self.local_labels.insert(let_label.label, LocalLabelShape::Plain(table));
            self.visit_compu(let_label.tail, loop_depth);
            self.visit_compu(inner_body, body_depth);
        }
    }

    fn visit_jump_label(&mut self, jump: &sps::JumpLabel, loop_depth: usize) {
        enum Dispatch {
            Plain(StackId),
            CoCaseArm(usize, StackId),
            Fallback,
            Closed,
        }
        let dispatch = match self.local_labels.get(&jump.label) {
            | None => Dispatch::Closed,
            | Some(LocalLabelShape::Plain(_)) => Dispatch::Plain(jump.stack),
            | Some(LocalLabelShape::CoCase { arms, .. }) => {
                if let Stack::Tag(sps::Cons(dtor, after_tag)) =
                    &self.arena.inner.stacks[&jump.stack]
                    && arms.contains_key(&dtor.idx)
                {
                    Dispatch::CoCaseArm(dtor.idx, *after_tag)
                } else {
                    Dispatch::Fallback
                }
            }
        };
        match dispatch {
            | Dispatch::Closed => self.visit_escaping_stack(jump.stack, loop_depth),
            | Dispatch::Fallback => {
                if let Some(LocalLabelShape::CoCase { fallback_reached, .. }) =
                    self.local_labels.get_mut(&jump.label)
                {
                    *fallback_reached = true;
                }
                self.visit_escaping_stack(jump.stack, loop_depth);
            }
            | Dispatch::Plain(mut cursor) => {
                let arity = match &self.local_labels[&jump.label] {
                    | LocalLabelShape::Plain(t) => t.peeled.len(),
                    | _ => unreachable!(),
                };
                let (syntactic, rest) = self.peel_syntactic_args(&mut cursor, arity);
                self.record_slot_jump(jump.label, None, syntactic, rest, loop_depth);
            }
            | Dispatch::CoCaseArm(dtor_idx, mut cursor) => {
                let arity = match &self.local_labels[&jump.label] {
                    | LocalLabelShape::CoCase { arms, .. } => arms[&dtor_idx].peeled.len(),
                    | _ => unreachable!(),
                };
                let (syntactic, rest) = self.peel_syntactic_args(&mut cursor, arity);
                self.record_slot_jump(jump.label, Some(dtor_idx), syntactic, rest, loop_depth);
            }
        }
    }

    fn peel_syntactic_args(&self, cursor: &mut StackId, arity: usize) -> (Vec<ValueId>, StackId) {
        let mut syntactic = Vec::new();
        while syntactic.len() < arity
            && let Stack::Arg(sps::Cons(val, rest)) = self.arena.inner.stacks[*cursor]
            && !self.plan.unboxing.continuation_values.contains(val)
        {
            syntactic.push(val);
            *cursor = rest;
        }
        (syntactic, *cursor)
    }

    fn record_slot_jump(
        &mut self, label: DefId, arm: Option<usize>, syntactic: Vec<ValueId>, rest: StackId,
        loop_depth: usize,
    ) {
        let peeled_defs: Vec<Option<DefId>> = {
            let table = match (self.local_labels.get_mut(&label).unwrap(), arm) {
                | (LocalLabelShape::Plain(t), None) => t,
                | (LocalLabelShape::CoCase { arms, .. }, Some(idx)) => arms.get_mut(&idx).unwrap(),
                | _ => unreachable!(),
            };
            for (slot, &val) in syntactic.iter().enumerate() {
                table.incoming[slot].push(val);
            }
            for slot in syntactic.len()..table.peeled.len() {
                table.shortfall[slot] = true;
            }
            table.peeled.clone()
        };
        for (slot, val) in syntactic.into_iter().enumerate() {
            if let Some(param_def) = peeled_defs[slot]
                && let Value::Var(src) = self.arena.inner.values[&val]
            {
                self.record_use(src, DefUse::JumpToParam { param: param_def, loop_depth });
            } else {
                self.visit_escaping_value(val, loop_depth);
            }
        }
        self.visit_escaping_stack(rest, loop_depth);
    }

    fn visit_escaping_value(&mut self, root: ValueId, loop_depth: usize) {
        let mut stack = vec![root];
        while let Some(id) = stack.pop() {
            match &self.arena.inner.values[&id] {
                | Value::Hole(_)
                | Value::Triv(_)
                | Value::Literal(_)
                | Value::Ext(ValueExt::Block(_)) => {}
                | Value::Var(def) => {
                    self.record_use(*def, DefUse::Escape { loop_depth });
                }
                | Value::Ctor(sps::Ctor(_, body)) => stack.push(*body),
                | Value::VCons(sps::VCons { items, .. }) => stack.extend(items.iter().copied()),
                | Value::AddrOffset(sps::AddrOffset { base, displacement }) => {
                    stack.push(*base);
                    if let Value::Var(def) = self.arena.inner.values[displacement] {
                        self.record_use(def, DefUse::RawOp(ScalarType::Integer(IntegerType::Int)));
                    } else {
                        stack.push(*displacement);
                    }
                }
                | Value::Primitive(_) => {
                    let call = self.plan.scalars.call(id);
                    for (idx, &input) in call.inputs.iter().enumerate() {
                        if let Value::Var(def) = self.arena.inner.values[&input] {
                            self.record_use(def, DefUse::RawOp(call.program.region().inputs[idx]));
                        } else {
                            stack.push(input);
                        }
                    }
                }
                | Value::Ext(ValueExt::ClosurePackage(sps::ClosurePackage {
                    environment,
                    code,
                })) => {
                    stack.push(*environment);
                    stack.push(*code);
                }
            }
        }
    }

    fn visit_escaping_stack(&mut self, mut cur: StackId, loop_depth: usize) {
        loop {
            match &self.arena.inner.stacks[&cur] {
                | Stack::Var(_) => break,
                | Stack::Arg(sps::Cons(val, rest)) => {
                    self.visit_escaping_value(*val, loop_depth);
                    cur = *rest;
                }
                | Stack::Tag(sps::Cons(_, rest)) => cur = *rest,
                | Stack::Ext(StackExt::ContinuationPackage(sps::ContinuationPackage {
                    code,
                    residual,
                })) => {
                    self.visit_escaping_value(*code, loop_depth);
                    cur = *residual;
                }
            }
        }
    }

    fn value_type(&self, val: ValueId, types: &HashMap<DefId, TypeState>) -> TypeState {
        match &self.arena.inner.values[&val] {
            | Value::Literal(lit) => {
                ScalarType::of_literal(lit).map_or(TypeState::Boxed, TypeState::Scalar)
            }
            | Value::Primitive(_) => {
                TypeState::Scalar(self.plan.scalars.call(val).program.region().output)
            }
            | Value::Var(src) => types
                .get(src)
                .copied()
                .or_else(|| self.known_boxed_scalars.get(src).copied().map(TypeState::Scalar))
                .unwrap_or(TypeState::Boxed),
            | _ => TypeState::Boxed,
        }
    }

    fn solve(self) -> RawScalarPlan {
        // Phase 1: greatest fixed point proving which DefIds always carry a single ScalarType.
        let mut types: HashMap<DefId, TypeState> = self
            .def_origins
            .iter()
            .map(|(&def, origin)| {
                let init = match *origin {
                    | DefOrigin::Fixed(ty) => TypeState::Scalar(ty),
                    | DefOrigin::Alias(_) | DefOrigin::LabelParam { .. } => TypeState::Top,
                };
                (def, init)
            })
            .collect();

        let mut changed = true;
        while changed {
            changed = false;
            for (&def, origin) in &self.def_origins {
                let current = types[&def];
                if current == TypeState::Boxed {
                    continue;
                }
                let inferred = match *origin {
                    | DefOrigin::Fixed(ty) => TypeState::Scalar(ty),
                    | DefOrigin::Alias(src) => types.get(&src).copied().unwrap_or(TypeState::Boxed),
                    | DefOrigin::LabelParam { label, arm, slot } => {
                        let (table, blocked) = match (&self.local_labels[&label], arm) {
                            | (LocalLabelShape::Plain(t), None) => (t, false),
                            | (LocalLabelShape::CoCase { fallback_reached, arms }, Some(idx)) => {
                                (&arms[&idx], *fallback_reached)
                            }
                            | _ => unreachable!(),
                        };
                        if blocked || table.shortfall[slot] || table.incoming[slot].is_empty() {
                            TypeState::Boxed
                        } else {
                            table.incoming[slot].iter().fold(TypeState::Top, |acc, &val| {
                                acc.meet(self.value_type(val, &types))
                            })
                        }
                    }
                };
                let next = current.meet(inferred);
                if next != current {
                    types.insert(def, next);
                    changed = true;
                }
            }
        }

        let mut raw_defs: HashMap<DefId, ScalarType> = types
            .into_iter()
            .filter_map(|(def, state)| match state {
                | TypeState::Scalar(ty) => Some((def, ty)),
                | TypeState::Top | TypeState::Boxed => None,
            })
            .collect();

        // Phase 2: profitability / escape demotion fixed point.
        // Keep raw if never escaped, or escaped at most once at <= def loop depth with >=1 raw use.
        let mut demoted = true;
        while demoted {
            demoted = false;
            let candidates: Vec<(DefId, ScalarType)> =
                raw_defs.iter().map(|(&d, &t)| (d, t)).collect();
            for (def, ty) in candidates {
                let def_depth = self.def_loop_depth[&def];
                let mut raw_uses = 0usize;
                let mut escape_count = 0usize;
                let mut deeper_escape = false;
                if let Some(def_uses) = self.uses.get(&def) {
                    for usage in def_uses {
                        match *usage {
                            | DefUse::RawOp(use_ty) if use_ty == ty => raw_uses += 1,
                            | DefUse::RawOp(_) => escape_count += 1,
                            | DefUse::AliasTo { dst, loop_depth } => {
                                if raw_defs.get(&dst) == Some(&ty) {
                                    raw_uses += 1;
                                } else {
                                    escape_count += 1;
                                    deeper_escape |= loop_depth > def_depth;
                                }
                            }
                            | DefUse::JumpToParam { param, loop_depth } => {
                                if raw_defs.get(&param) == Some(&ty) {
                                    raw_uses += 1;
                                } else {
                                    escape_count += 1;
                                    deeper_escape |= loop_depth > def_depth;
                                }
                            }
                            | DefUse::Escape { loop_depth } => {
                                escape_count += 1;
                                deeper_escape |= loop_depth > def_depth;
                            }
                        }
                    }
                }
                let keep = match ty.representation() {
                    | ScalarRepresentation::OpaqueBox => {
                        escape_count == 0 || (escape_count == 1 && !deeper_escape && raw_uses > 0)
                    }
                    | ScalarRepresentation::Immediate => {
                        escape_count == 0
                            || (!deeper_escape && raw_uses > 0 && escape_count <= 1 + raw_uses)
                    }
                };
                if !keep {
                    raw_defs.remove(&def);
                    demoted = true;
                }
            }
        }

        RawScalarPlan { raw_defs }
    }
}
