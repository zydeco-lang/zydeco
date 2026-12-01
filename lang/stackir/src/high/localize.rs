//! Localization turns a value-bound closure into a second-class procedure when every use of its
//! binder calls it directly, either outside every remaining closure/fixed-point boundary or as a
//! value-closed procedure reachable across closure boundaries.
//!
//! The rewrite reads the stack-passing-style paper's localize equation,
//! `let x = λ_c •. N in M = letproc x • = N in M`, from left to right: each call `x ! S` in `M`
//! becomes a procedure call. Closure conversion lowers a procedure to a label that calls reach by
//! direct jumps, so its binding builds no closure package. Value-closed procedures capture no
//! runtime values and lower to closed labels reachable from nested closures and fixed points.
//! Normalization runs first in the default plan, so that a closure called once is inlined rather
//! than localized.
//!
//! A single traversal collects value-escape summaries, free variables, and enclosing closure
//! barriers for every candidate binding; a greatest-fixed-point pass then computes the maximal
//! sound set of localized and value-closed procedures, and a second traversal collects the calls
//! to rewrite in place.

use super::{
    check::FragmentProgram,
    syntax::*,
    traverse::{Edge, EntityId, Node, Occurrence, Scopes, Traversal, Visitor},
    variables::{Variables, Vars as _},
};
use crate::protocol::ValueProtocol;
use rustc_hash::FxHashMap;
use std::convert::Infallible;
use zydeco_foundation::{
    context::{CoContext, Context},
    pass::CompilerPass,
};

/// Localize every eligible closure binding.
pub struct Localizer;

impl CompilerPass<FragmentProgram> for Localizer {
    type Output = FragmentProgram;
    type Error = Infallible;

    fn run(&mut self, program: FragmentProgram) -> Result<Self::Output, Self::Error> {
        let scheme = program.scheme();
        let (mut arena, root) = program.into_program().into_parts();
        let eligible = Escapes::analyze(&arena.inner, root);
        let calls = Calls::collect(&arena.inner, root, &eligible);
        for (binding, procedure) in eligible.lets {
            let Computation::LetValue(Let { bindee, tail, .. }) = arena.inner.compus[&binding]
            else {
                unreachable!("an eligible binding is a value let")
            };
            let Value::Ext(ValueExt::Closure(Closure { body, .. })) = arena.inner.values[&bindee]
            else {
                unreachable!("an eligible binding binds a closure")
            };
            // The procedure's body expects the stack its closure did.
            if let Some(ValueProtocol::Thunk(stack)) = arena.inner.value_protocols.get(bindee) {
                let stack = (**stack).clone();
                arena.inner.compu_protocols.insert_new(binding, stack);
            }
            arena.inner.compus.replace_existing(
                binding,
                LetProc { procedure, recursive: false, stack: StackVar, body, tail }.into(),
            );
        }
        for (fix_id, procedure, recursive) in eligible.fixes {
            let Computation::Ext(CompuExt::Fix(SFix { stack, body, .. })) =
                arena.inner.compus[&fix_id]
            else {
                unreachable!("an eligible fix is an SFix")
            };
            let site = arena.admin.term_site(fix_id);
            let tail = CallProc { procedure, stack }.build(&mut arena, site);
            arena.inner.compus.replace_existing(
                fix_id,
                LetProc { procedure, recursive, stack: StackVar, body, tail }.into(),
            );
        }
        for Call { call, procedure, stack } in calls {
            arena.inner.compus.replace_existing(call, CallProc { procedure, stack }.into());
        }
        Ok(FragmentProgram::from_pass(SpsProgram::new(arena, root), scheme))
    }
}

struct Eligible {
    lets: Vec<(CompuId, DefId)>,
    fixes: Vec<(CompuId, DefId, bool)>,
}

#[derive(Clone, Copy)]
enum CandidateKind {
    Let,
    Fix { recursive: bool },
}

struct Candidate {
    compu: CompuId,
    def: DefId,
    kind: CandidateKind,
    /// Whether the candidate's body references any non-procedure free variable.
    has_value_capture: bool,
    /// Lexically enclosing candidates or existing procedures referenced by the candidate's body.
    proc_deps: Vec<ProcRef>,
    /// Whether `def` never escapes as a first-class value (and for `Let`, is called in its tail).
    initially_eligible: bool,
    /// Whether any call to `def` lies inside a closure that is not itself a localization candidate.
    under_permanent_barrier: bool,
    /// Candidate indices whose closure or fixed-point body encloses some call to `def`.
    call_barriers: Vec<usize>,
}

struct ExistingProc {
    has_value_capture: bool,
    proc_deps: Vec<ProcRef>,
}

#[derive(Clone, Copy)]
enum Barrier {
    Permanent,
    Candidate(usize),
}

#[derive(Clone, Copy)]
enum ProcRef {
    Candidate(usize),
    Existing(usize),
}

#[derive(Clone, Copy)]
enum ScopeEntry {
    Value(DefId),
    Candidate { def: DefId, idx: usize, barrier_depth: usize },
    Existing { def: DefId, idx: usize },
}

impl ScopeEntry {
    fn def(self) -> DefId {
        match self {
            | Self::Value(def) | Self::Candidate { def, .. } | Self::Existing { def, .. } => def,
        }
    }
}

#[derive(Clone, Copy)]
enum PendingScope {
    Pattern(VPatId),
    LetCandidate { def: DefId, idx: usize },
    FixBody { def: DefId, idx: usize },
    Existing { def: DefId, idx: usize },
}

/// Collect first-class value escapes, lexically resolved procedure dependencies, and enclosing
/// barriers in one traversal, then solve the greatest fixed point for localized and value-closed
/// procedures.
struct Escapes<'a> {
    arena: &'a SpsInnerArena,
    variables: Variables,
    value_summaries: SecondaryMap<ValueId, CoContext<DefId>>,
    stack_summaries: SecondaryMap<StackId, CoContext<DefId>>,
    compu_summaries: SecondaryMap<CompuId, CoContext<DefId>>,
    candidates: Vec<Candidate>,
    cand_by_compu: SecondaryMap<CompuId, usize>,
    existing_procs: Vec<ExistingProc>,
    existing_by_compu: SecondaryMap<CompuId, usize>,
    pending_closure_cands: FxHashMap<ValueId, usize>,
    pending_scopes: FxHashMap<CompuId, PendingScope>,
    /// Enclosing closure and fixed-point barriers along the active traversal path.
    barriers: Vec<(EntityId, Barrier)>,
    /// Lexically active value, candidate, and existing-procedure bindings.
    env_scopes: Scopes<ScopeEntry>,
}

impl<'a> Escapes<'a> {
    fn analyze(arena: &'a SpsInnerArena, root: CompuId) -> Eligible {
        let mut escapes = Self {
            arena,
            variables: Variables::default(),
            value_summaries: SecondaryMap::new(),
            stack_summaries: SecondaryMap::new(),
            compu_summaries: SecondaryMap::new(),
            candidates: Vec::new(),
            cand_by_compu: SecondaryMap::new(),
            existing_procs: Vec::new(),
            existing_by_compu: SecondaryMap::new(),
            pending_closure_cands: FxHashMap::default(),
            pending_scopes: FxHashMap::default(),
            barriers: Vec::new(),
            env_scopes: Scopes::default(),
        };
        Traversal { arena }.run(root.into(), &mut escapes);
        escapes.solve()
    }

    fn solve(self) -> Eligible {
        let mut localized: Vec<bool> =
            self.candidates.iter().map(|candidate| candidate.initially_eligible).collect();
        let mut cand_closed: Vec<bool> = self
            .candidates
            .iter()
            .map(|candidate| candidate.initially_eligible && !candidate.has_value_capture)
            .collect();
        let mut existing_closed: Vec<bool> =
            self.existing_procs.iter().map(|existing| !existing.has_value_capture).collect();

        let is_closed = |dep: ProcRef, cand_closed: &[bool], existing_closed: &[bool]| match dep {
            | ProcRef::Candidate(idx) => cand_closed[idx],
            | ProcRef::Existing(idx) => existing_closed[idx],
        };

        loop {
            let mut changed = false;
            for (idx, existing) in self.existing_procs.iter().enumerate() {
                if existing_closed[idx]
                    && existing
                        .proc_deps
                        .iter()
                        .any(|&dep| !is_closed(dep, &cand_closed, &existing_closed))
                {
                    existing_closed[idx] = false;
                    changed = true;
                }
            }
            for (idx, candidate) in self.candidates.iter().enumerate() {
                if cand_closed[idx]
                    && candidate
                        .proc_deps
                        .iter()
                        .any(|&dep| !is_closed(dep, &cand_closed, &existing_closed))
                {
                    cand_closed[idx] = false;
                    changed = true;
                }
            }
            for (idx, candidate) in self.candidates.iter().enumerate() {
                if localized[idx]
                    && !cand_closed[idx]
                    && (candidate.under_permanent_barrier
                        || candidate.call_barriers.iter().any(|&barrier| !localized[barrier]))
                {
                    localized[idx] = false;
                    changed = true;
                }
            }
            if !changed {
                break;
            }
        }

        let mut lets = Vec::new();
        let mut fixes = Vec::new();
        for (candidate, eligible) in self.candidates.into_iter().zip(localized) {
            if !eligible {
                continue;
            }
            match candidate.kind {
                | CandidateKind::Let => lets.push((candidate.compu, candidate.def)),
                | CandidateKind::Fix { recursive } => {
                    fixes.push((candidate.compu, candidate.def, recursive));
                }
            }
        }
        Eligible { lets, fixes }
    }

    fn resolve_body_deps(
        &self, free: CoContext<DefId>, self_def: Option<DefId>,
    ) -> (bool, Vec<ProcRef>) {
        let mut has_value_capture = false;
        let mut proc_deps = Vec::new();
        for def in free {
            if self_def == Some(def) {
                continue;
            }
            match self.env_scopes.innermost_first().find(|entry| entry.def() == def).copied() {
                | Some(ScopeEntry::Candidate { idx, .. }) => {
                    proc_deps.push(ProcRef::Candidate(idx))
                }
                | Some(ScopeEntry::Existing { idx, .. }) => proc_deps.push(ProcRef::Existing(idx)),
                | Some(ScopeEntry::Value(_)) | None => {
                    has_value_capture = true;
                    break;
                }
            }
        }
        (has_value_capture, proc_deps)
    }

    fn take_value(&mut self, id: ValueId) -> CoContext<DefId> {
        self.value_summaries.remove(id).expect("a child exits before its parent")
    }

    fn take_stack(&mut self, id: StackId) -> CoContext<DefId> {
        self.stack_summaries.remove(id).expect("a child exits before its parent")
    }

    fn take_compu(&mut self, id: CompuId) -> CoContext<DefId> {
        self.compu_summaries.remove(id).expect("a child exits before its parent")
    }

    fn free(&self, term: impl Into<TermId>) -> CoContext<DefId> {
        self.variables.free_variables(term.into()).expect("acyclic SPS").clone()
    }

    fn bound(&self, pattern: VPatId) -> Context<DefId> {
        self.variables.bound_variables(pattern).expect("acyclic SPS").clone()
    }

    fn register_candidate(&mut self, compu: CompuId, def: DefId, kind: CandidateKind) -> usize {
        let idx = self.candidates.len();
        self.candidates.push(Candidate {
            compu,
            def,
            kind,
            has_value_capture: false,
            proc_deps: Vec::new(),
            initially_eligible: false,
            under_permanent_barrier: false,
            call_barriers: Vec::new(),
        });
        self.cand_by_compu.insert_new(compu, idx);
        idx
    }

    fn value(&mut self, value: &Value) -> CoContext<DefId> {
        match value {
            | Value::Var(def) => CoContext::singleton(*def),
            | Value::Ext(ValueExt::Closure(Closure { body, .. })) => self.take_compu(*body),
            | Value::Ctor(Ctor(_, body)) => self.take_value(*body),
            | Value::VCons(VCons { items, .. }) => {
                items.iter().fold(CoContext::new(), |acc, item| acc + self.take_value(*item))
            }
            | Value::Primitive(Primitive { operands, .. }) => operands
                .iter()
                .fold(CoContext::new(), |acc, operand| acc + self.take_value(*operand)),
            | Value::AddrOffset(AddrOffset { base, displacement }) => {
                self.take_value(*base) + self.take_value(*displacement)
            }
            | Value::Hole(_) | Value::Triv(_) | Value::Literal(_) => CoContext::new(),
        }
    }

    fn stack(&mut self, stack: &Stack) -> CoContext<DefId> {
        match stack {
            | Stack::Ext(StackExt::Kont(Kont { binder, body })) => {
                self.take_compu(*body) - self.bound(*binder)
            }
            | Stack::Var(_) => CoContext::new(),
            | Stack::Arg(Cons(value, rest)) => self.take_value(*value) + self.take_stack(*rest),
            | Stack::Tag(Cons(_, rest)) => self.take_stack(*rest),
        }
    }

    fn computation(&mut self, id: CompuId, computation: &Computation) -> CoContext<DefId> {
        match computation {
            | Computation::Hole(SHole(stack))
            | Computation::ExternCall(ExternCall { stack, .. })
            | Computation::Ext(CompuExt::CallProc(CallProc { stack, .. })) => {
                self.take_stack(*stack)
            }
            | Computation::Ext(CompuExt::Force(SForce { thunk, stack })) => {
                let thunk_escapes = self.take_value(*thunk);
                let stack_escapes = self.take_stack(*stack);
                if matches!(self.arena.values[thunk], Value::Var(_)) {
                    stack_escapes
                } else {
                    thunk_escapes + stack_escapes
                }
            }
            | Computation::Ext(CompuExt::Ret(SReturn { stack, value })) => {
                self.take_stack(*stack) + self.take_value(*value)
            }
            | Computation::Ext(CompuExt::Fix(SFix { param, stack, body })) => {
                let body_escapes = self.take_compu(*body);
                let stack_escapes = self.take_stack(*stack);
                let free = self.free(*body);
                let recursive = free.iter().any(|def| def == param);
                let (has_value_capture, proc_deps) = self.resolve_body_deps(free, Some(*param));
                let idx = self.cand_by_compu[id];
                let candidate = &mut self.candidates[idx];
                candidate.kind = CandidateKind::Fix { recursive };
                candidate.has_value_capture = has_value_capture;
                candidate.proc_deps = proc_deps;
                candidate.initially_eligible =
                    !body_escapes.iter().any(|escaping| escaping == param);
                stack_escapes + (body_escapes - param)
            }
            | Computation::ProductMatch(SProductMatch { scrut, binder, body }) => {
                self.take_value(*scrut) + (self.take_compu(*body) - self.bound(*binder))
            }
            | Computation::Compare(CompareBranch { operands, when_true, when_false, .. }) => {
                self.take_value(operands[0])
                    + self.take_value(operands[1])
                    + self.take_compu(*when_true)
                    + self.take_compu(*when_false)
            }
            | Computation::CoprodMatch(SCoprodMatch { scrut, arms }) => {
                arms.iter().fold(self.take_value(*scrut), |acc, Matcher { binder, tail }| {
                    acc + (self.take_compu(*tail) - self.bound(*binder))
                })
            }
            | Computation::LetValue(Let { binder, bindee, tail }) => {
                let bindee_escapes = self.take_value(*bindee);
                let tail_escapes = self.take_compu(*tail);
                if let Some(&idx) = self.cand_by_compu.get(id) {
                    let Value::Ext(ValueExt::Closure(Closure { body, .. })) =
                        self.arena.values[bindee]
                    else {
                        unreachable!("a registered let candidate binds a closure")
                    };
                    let def = self.candidates[idx].def;
                    let (has_value_capture, proc_deps) =
                        self.resolve_body_deps(self.free(body), None);
                    let called = self.free(*tail).iter().any(|free| *free == def);
                    let escapes = tail_escapes.iter().any(|escaping| *escaping == def);
                    let candidate = &mut self.candidates[idx];
                    candidate.has_value_capture = has_value_capture;
                    candidate.proc_deps = proc_deps;
                    candidate.initially_eligible = called && !escapes;
                }
                bindee_escapes + (tail_escapes - self.bound(*binder))
            }
            | Computation::LetStack(Let { bindee, tail, .. }) => {
                self.take_stack(*bindee) + self.take_compu(*tail)
            }
            | Computation::Ext(CompuExt::LetProc(LetProc {
                procedure,
                recursive,
                body,
                tail,
                ..
            })) => {
                let (has_value_capture, proc_deps) =
                    self.resolve_body_deps(self.free(*body), (*recursive).then_some(*procedure));
                let idx = self.existing_by_compu[id];
                let existing = &mut self.existing_procs[idx];
                existing.has_value_capture = has_value_capture;
                existing.proc_deps = proc_deps;
                self.take_compu(*body) + self.take_compu(*tail)
            }
            | Computation::LetArg(Let { binder: Cons(binder, _), bindee, tail }) => {
                self.take_stack(*bindee) + (self.take_compu(*tail) - self.bound(*binder))
            }
            | Computation::CoCase(SCoMatch { scrut, arms }) => {
                arms.iter().fold(self.take_stack(*scrut), |acc, CoMatcher { tail, .. }| {
                    acc + self.take_compu(*tail)
                })
            }
            | Computation::Memory(MemoryStep::Load { address, result, next, .. }) => {
                self.take_value(*address) + (self.take_compu(*next) - self.bound(*result))
            }
            | Computation::Memory(MemoryStep::Store { address, value, next, .. }) => {
                self.take_value(*address) + self.take_value(*value) + self.take_compu(*next)
            }
        }
    }
}

impl Visitor<Sps> for Escapes<'_> {
    fn enter(&mut self, node: Node<'_>, edge: Edge, occurrence: Occurrence) {
        self.variables.enter(node, edge, occurrence);
        if occurrence != Occurrence::First {
            return;
        }
        match node {
            | Node::Computation(id, _) => {
                if let Some(pending) = self.pending_scopes.remove(&id) {
                    match pending {
                        | PendingScope::Pattern(pattern) => {
                            for def in pattern.vars(self.arena) {
                                self.env_scopes.push(node.id(), ScopeEntry::Value(def));
                            }
                        }
                        | PendingScope::LetCandidate { def, idx } => {
                            let barrier_depth = self.barriers.len();
                            self.env_scopes
                                .push(node.id(), ScopeEntry::Candidate { def, idx, barrier_depth });
                        }
                        | PendingScope::FixBody { def, idx } => {
                            self.barriers.push((node.id(), Barrier::Candidate(idx)));
                            let barrier_depth = self.barriers.len();
                            self.env_scopes
                                .push(node.id(), ScopeEntry::Candidate { def, idx, barrier_depth });
                        }
                        | PendingScope::Existing { def, idx } => {
                            self.env_scopes.push(node.id(), ScopeEntry::Existing { def, idx });
                        }
                    }
                }
            }
            | Node::Value(id, Value::Ext(ValueExt::Closure(_))) => {
                let barrier = self
                    .pending_closure_cands
                    .remove(&id)
                    .map_or(Barrier::Permanent, Barrier::Candidate);
                self.barriers.push((node.id(), barrier));
            }
            | _ => {}
        }
        match node {
            | Node::Computation(id, Computation::LetValue(Let { binder, bindee, tail })) => {
                if let ValuePattern::Var(def) = self.arena.vpats[binder]
                    && matches!(self.arena.values[bindee], Value::Ext(ValueExt::Closure(_)))
                    && self.arena.builtin_functions.get(bindee).is_none()
                {
                    let idx = self.register_candidate(id, def, CandidateKind::Let);
                    self.pending_closure_cands.insert(*bindee, idx);
                    self.pending_scopes.insert(*tail, PendingScope::LetCandidate { def, idx });
                } else {
                    self.pending_scopes.insert(*tail, PendingScope::Pattern(*binder));
                }
            }
            | Node::Computation(id, Computation::Ext(CompuExt::Fix(SFix { param, body, .. }))) => {
                let idx =
                    self.register_candidate(id, *param, CandidateKind::Fix { recursive: false });
                self.pending_scopes.insert(*body, PendingScope::FixBody { def: *param, idx });
            }
            | Node::Computation(
                id,
                Computation::Ext(CompuExt::LetProc(LetProc {
                    procedure,
                    recursive,
                    body,
                    tail,
                    ..
                })),
            ) => {
                let idx = self.existing_procs.len();
                self.existing_procs
                    .push(ExistingProc { has_value_capture: false, proc_deps: Vec::new() });
                self.existing_by_compu.insert_new(id, idx);
                self.pending_scopes.insert(*tail, PendingScope::Existing { def: *procedure, idx });
                if *recursive {
                    self.pending_scopes
                        .insert(*body, PendingScope::Existing { def: *procedure, idx });
                }
            }
            | Node::Computation(
                _,
                Computation::ProductMatch(SProductMatch { binder, body, .. }),
            ) => {
                self.pending_scopes.insert(*body, PendingScope::Pattern(*binder));
            }
            | Node::Computation(_, Computation::CoprodMatch(SCoprodMatch { arms, .. })) => {
                for Matcher { binder, tail } in arms {
                    self.pending_scopes.insert(*tail, PendingScope::Pattern(*binder));
                }
            }
            | Node::Computation(
                _,
                Computation::LetArg(Let { binder: Cons(binder, _), tail, .. }),
            ) => {
                self.pending_scopes.insert(*tail, PendingScope::Pattern(*binder));
            }
            | Node::Computation(_, Computation::Memory(MemoryStep::Load { result, next, .. })) => {
                self.pending_scopes.insert(*next, PendingScope::Pattern(*result));
            }
            | Node::Stack(_, Stack::Ext(StackExt::Kont(Kont { binder, body }))) => {
                self.pending_scopes.insert(*body, PendingScope::Pattern(*binder));
            }
            | Node::Computation(_, Computation::Ext(CompuExt::Force(SForce { thunk, .. }))) => {
                if let Value::Var(def) = self.arena.values[thunk]
                    && let Some(ScopeEntry::Candidate { idx, barrier_depth, .. }) =
                        self.env_scopes.innermost_first().find(|entry| entry.def() == def).copied()
                {
                    let candidate = &mut self.candidates[idx];
                    for &(_, barrier) in &self.barriers[barrier_depth..] {
                        match barrier {
                            | Barrier::Permanent => candidate.under_permanent_barrier = true,
                            | Barrier::Candidate(barrier_idx) => {
                                if !candidate.call_barriers.contains(&barrier_idx) {
                                    candidate.call_barriers.push(barrier_idx);
                                }
                            }
                        }
                    }
                }
            }
            | _ => {}
        }
    }

    fn exit(&mut self, node: Node<'_>) {
        self.variables.exit(node);
        match node {
            | Node::Pattern(_, _) => {}
            | Node::Value(id, value) => {
                let summary = self.value(value);
                self.value_summaries.insert_new(id, summary);
            }
            | Node::Stack(id, stack) => {
                let summary = self.stack(stack);
                self.stack_summaries.insert_new(id, summary);
            }
            | Node::Computation(id, computation) => {
                let summary = self.computation(id, computation);
                self.compu_summaries.insert_new(id, summary);
            }
        }
        while self.barriers.last().is_some_and(|(opener, _)| *opener == node.id()) {
            self.barriers.pop();
        }
        self.env_scopes.exit(node.id());
    }
}

/// A call of a localized binder, which becomes a procedure call.
struct Call {
    call: CompuId,
    procedure: DefId,
    stack: StackId,
}

#[derive(Clone, Copy)]
enum PendingCallScope {
    Pattern(VPatId),
    Def(DefId, bool),
}

/// The calls of each localized binder within its binding's tail or contified fixed-point body.
struct Calls<'a> {
    arena: &'a SpsInnerArena,
    lets: SecondaryMap<CompuId, DefId>,
    fixes: SecondaryMap<CompuId, DefId>,
    pending_scopes: FxHashMap<CompuId, PendingCallScope>,
    /// Lexically active binders in scope (`true` for localized procedures, `false` for shadowing).
    scopes: Scopes<(DefId, bool)>,
    calls: Vec<Call>,
}

impl<'a> Calls<'a> {
    fn collect(arena: &'a SpsInnerArena, root: CompuId, eligible: &Eligible) -> Vec<Call> {
        if eligible.lets.is_empty() && eligible.fixes.is_empty() {
            return Vec::new();
        }
        let mut lets = SecondaryMap::new();
        for &(compu, def) in &eligible.lets {
            lets.insert_new(compu, def);
        }
        let mut fixes = SecondaryMap::new();
        for &(compu, def, _) in &eligible.fixes {
            fixes.insert_new(compu, def);
        }
        let mut calls = Self {
            arena,
            lets,
            fixes,
            pending_scopes: FxHashMap::default(),
            scopes: Scopes::default(),
            calls: Vec::new(),
        };
        Traversal { arena }.run(root.into(), &mut calls);
        calls.calls
    }
}

impl Visitor<Sps> for Calls<'_> {
    fn enter(&mut self, node: Node<'_>, _: Edge, occurrence: Occurrence) {
        if occurrence != Occurrence::First {
            return;
        }
        if let Node::Computation(id, _) = node
            && let Some(pending) = self.pending_scopes.remove(&id)
        {
            match pending {
                | PendingCallScope::Pattern(pattern) => {
                    for def in pattern.vars(self.arena) {
                        self.scopes.push(node.id(), (def, false));
                    }
                }
                | PendingCallScope::Def(def, localized) => {
                    self.scopes.push(node.id(), (def, localized));
                }
            }
        }
        match node {
            | Node::Computation(id, Computation::LetValue(Let { binder, tail, .. })) => {
                if let Some(&procedure) = self.lets.get(id) {
                    self.pending_scopes.insert(*tail, PendingCallScope::Def(procedure, true));
                } else {
                    self.pending_scopes.insert(*tail, PendingCallScope::Pattern(*binder));
                }
            }
            | Node::Computation(id, Computation::Ext(CompuExt::Fix(SFix { param, body, .. }))) => {
                if let Some(&procedure) = self.fixes.get(id) {
                    self.pending_scopes.insert(*body, PendingCallScope::Def(procedure, true));
                } else {
                    self.pending_scopes.insert(*body, PendingCallScope::Def(*param, false));
                }
            }
            | Node::Computation(
                _,
                Computation::Ext(CompuExt::LetProc(LetProc {
                    procedure,
                    recursive,
                    body,
                    tail,
                    ..
                })),
            ) => {
                self.pending_scopes.insert(*tail, PendingCallScope::Def(*procedure, false));
                if *recursive {
                    self.pending_scopes.insert(*body, PendingCallScope::Def(*procedure, false));
                }
            }
            | Node::Computation(
                _,
                Computation::ProductMatch(SProductMatch { binder, body, .. }),
            ) => {
                self.pending_scopes.insert(*body, PendingCallScope::Pattern(*binder));
            }
            | Node::Computation(_, Computation::CoprodMatch(SCoprodMatch { arms, .. })) => {
                for Matcher { binder, tail } in arms {
                    self.pending_scopes.insert(*tail, PendingCallScope::Pattern(*binder));
                }
            }
            | Node::Computation(
                _,
                Computation::LetArg(Let { binder: Cons(binder, _), tail, .. }),
            ) => {
                self.pending_scopes.insert(*tail, PendingCallScope::Pattern(*binder));
            }
            | Node::Computation(_, Computation::Memory(MemoryStep::Load { result, next, .. })) => {
                self.pending_scopes.insert(*next, PendingCallScope::Pattern(*result));
            }
            | Node::Stack(_, Stack::Ext(StackExt::Kont(Kont { binder, body }))) => {
                self.pending_scopes.insert(*body, PendingCallScope::Pattern(*binder));
            }
            | Node::Computation(
                call,
                Computation::Ext(CompuExt::Force(SForce { thunk, stack })),
            ) => {
                if let Value::Var(def) = self.arena.values[thunk]
                    && matches!(
                        self.scopes.innermost_first().find(|(bound, _)| *bound == def),
                        Some((_, true))
                    )
                {
                    self.calls.push(Call { call, procedure: def, stack: *stack });
                }
            }
            | _ => {}
        }
    }

    fn exit(&mut self, node: Node<'_>) {
        self.scopes.exit(node.id());
    }
}

#[cfg(test)]
mod tests;
