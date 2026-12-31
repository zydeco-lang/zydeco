//! Sharing-preserving local reductions and demand-driven rebuilding of SPS.
//!
//! Producer facts flow into consumers; surviving consumers return field demands.
//! Stack substitution stops at binders, including branch joins. General closure
//! bodies move from literal forces or singly used variable bindings; small
//! non-recursive closures and known comatch arms may also inline across multiple
//! force sites with freshened binders.

use super::{
    check::FragmentProgram,
    demand::{Demand, Demands},
    syntax::*,
    traverse::{EntityId, Node, Traversal, Visitor},
    variables::Vars as _,
};
use crate::{
    SpsFragment,
    remark::{Obstacle, Rule},
};
use derive_more::{AsMut, AsRef};
use std::{
    collections::{HashMap, HashSet},
    convert::Infallible,
    rc::Rc,
};
use zydeco_foundation::{fold::Explicit, pass::CompilerPass};

mod fold;
mod inline;
mod pattern;
mod decision;

#[cfg(test)]
mod reconstruction_tests;

use fold::NormalizationFolder;

/// Normalize SPS using fresh construction state for each input program.
pub struct Normalizer;

impl CompilerPass<FragmentProgram> for Normalizer {
    type Output = FragmentProgram;
    type Error = Infallible;

    fn run(&mut self, program: FragmentProgram) -> Result<Self::Output, Self::Error> {
        Ok(Normalization::new(program).run())
    }
}

#[derive(Clone, Default)]
enum KnownValue {
    #[default]
    Unknown,
    Alias(DefId),
    Literal(Literal),
    Triv,
    External(ExternalFunction),
    BuiltinBody(CompuId),
    /// A closure with exactly one use, whose body moves to that use.
    Closure {
        body: CompuId,
        env: EnvId,
        /// The variable that it is bound to, which others may stand for.
        owner: DefId,
    },
    /// A small non-recursive closure or comatch eligible for multi-use inlining with freshened
    /// binders. `fallback` forwards surviving value-position uses to an existing output binding.
    SmallClosure {
        body: CompuId,
        env: EnvId,
        fallback: Option<DefId>,
    },
    /// A closure with several uses that is not copied to them, which only its calls ask for.
    /// Everything else treats it as unknown.
    LargeClosure,
    /// A procedure with exactly one call, whose body moves to that call.
    Procedure {
        body: CompuId,
        env: EnvId,
    },
    Product(Vec<Rc<KnownValue>>),
    Constructor {
        tag: CtorIdx,
        payload: Rc<KnownValue>,
        /// When the constructor's payload was an in-scope variable, retain its output binding so a
        /// matching `CoprodMatch` with a variable payload binder can alias it directly.
        alias_payload: Option<DefId>,
        /// For a singly used, discardable product payload, retain the original payload value so a
        /// matching `CoprodMatch` can split it via `Work::Binding` without retaining the tag box.
        product_payload: Option<ScopedValue>,
    },
}

#[derive(Clone, Copy)]
struct EnvId(usize);

#[derive(Clone)]
struct EnvBinding {
    known: Rc<KnownValue>,
    output: DefId,
}

struct Environment {
    parent: Option<EnvId>,
    bindings: HashMap<DefId, EnvBinding>,
    /// Whether binders introduced in this scope allocate fresh output `DefId`s.
    freshen: bool,
    /// Current nesting depth of multi-use inlining.
    inline_depth: usize,
}

#[derive(Clone, Copy)]
struct ScopedStackId(usize);

/// A delayed stack retains the value and ambient-stack scopes of its producer.
#[derive(Clone)]
struct ScopedStack {
    node: StackId,
    scope: Scope,
}

#[derive(Clone)]
struct Scope {
    values: EnvId,
    stack: Option<ScopedStackId>,
}

#[derive(Clone, Copy)]
struct ScopedValue {
    node: ValueId,
    env: EnvId,
}

struct Residual<T> {
    node: T,
    demands: Demands,
}

/// A rebuilt stack. Under the full fragment, `node` is the ambient stack, one frame over it, or a
/// continuation, and `spine` holds the frames beneath it, deepest first, which the consuming
/// computation names with stack let-bindings; the other fragments keep `spine` empty.
struct StackResidual {
    node: StackId,
    sites: FrameSites,
    spine: Vec<NamedFrame>,
    demands: Demands,
}

/// Where the source names a frame. Only the full fragment names every frame.
#[derive(Clone, Copy, Default)]
pub(super) struct FrameSites {
    /// The stack let.
    name: Option<crate::ir::TermId>,
    /// The `•` in place of the frame, or else the frame itself.
    mention: Option<crate::ir::TermId>,
}

/// Count the current tree, excluding nodes abandoned by earlier in-place rewrites.
#[derive(Default)]
struct InputCounts {
    occurrences: HashMap<DefId, usize>,
    calls: HashMap<DefId, usize>,
    computations: usize,
}

impl Visitor<Sps> for InputCounts {
    fn exit(&mut self, node: Node<'_>) {
        match node {
            | Node::Value(_, Value::Var(def)) => *self.occurrences.entry(*def).or_default() += 1,
            | Node::Computation(_, compu) => {
                self.computations += 1;
                if let Computation::Ext(CompuExt::CallProc(call)) = compu {
                    *self.calls.entry(call.procedure).or_default() += 1;
                }
            }
            | _ => {}
        }
    }
}

/// Consume a lexical program and rebuild its normalized tree with fresh nodes.
/// Moving a single-use body preserves its definition IDs, unless a copy also refers to its binding,
/// which then stays. Such a body and every multi-use inlined body freshen each binder in their
/// scope, so output definition IDs stay unique.
#[derive(AsRef, AsMut)]
struct Normalization {
    source: SpsArena,
    #[as_ref]
    #[as_mut]
    arena: SpsArena,
    root: CompuId,
    envs: Vec<Environment>,
    delayed_stacks: Vec<ScopedStack>,
    /// The site of the stack let behind each delayed frame, under the full fragment.
    frame_names: HashMap<StackId, crate::ir::TermId>,
    /// The only use of each closure or procedure whose body stands there now, until it is known
    /// whether the binding goes.
    entered: HashMap<DefId, Option<crate::ir::TermId>>,
    /// Single-use bodies and constructor payloads that a copied body also refers to through their
    /// bindings. Copies of a binding are made in its tail, before the original is rebuilt, so this
    /// is complete by the time one of these moves to the use in that original.
    captured_by_copies: HashSet<EntityId>,
    /// Whether each delayed stack and every frame beneath it already freshens its binders.
    delayed_stacks_freshened: Vec<bool>,
    counts: InputCounts,
    /// Remaining program-wide cost budget for multi-use inlining.
    inlined_nodes_remaining: usize,
    /// The SPS fragment preserved by normalization.
    fragment: SpsFragment,
}

impl Normalization {
    fn new(program: FragmentProgram) -> Self {
        let fragment = program.fragment();
        let SpsRebuild { source, target: arena, root } = program.into_program().into_rebuild();
        let mut counts = InputCounts::default();
        Traversal { arena: &source.inner }.run(root.into(), &mut counts);
        let inlined_nodes_remaining = counts.computations.saturating_mul(6).max(4096);
        let envs = vec![Environment {
            parent: None,
            bindings: HashMap::new(),
            freshen: false,
            inline_depth: 0,
        }];
        Self {
            source,
            arena,
            root,
            envs,
            delayed_stacks: Vec::new(),
            frame_names: HashMap::new(),
            entered: HashMap::new(),
            captured_by_copies: HashSet::new(),
            delayed_stacks_freshened: Vec::new(),
            counts,
            inlined_nodes_remaining,
            fragment,
        }
    }

    fn value_uses(&self, def: DefId) -> usize {
        self.counts.occurrences.get(&def).copied().unwrap_or(0)
    }

    /// A procedure called once moves its body to the call; a small non-recursive CPS combinator
    /// procedure may also inline across multiple call sites with freshened binders.
    fn procedure_fact(&self, procedure: DefId, body: CompuId, env: EnvId) -> Rc<KnownValue> {
        if self.counts.calls.get(&procedure) == Some(&1) {
            Rc::new(KnownValue::Procedure { body, env })
        } else if inline::is_small_cps_procedure(&self.source.inner, body) {
            Rc::new(KnownValue::SmallClosure { body, env, fallback: None })
        } else {
            Rc::default()
        }
    }

    fn run(mut self) -> FragmentProgram {
        let source_root = self.root;
        let root = NormalizationFolder::new(&mut self).run(source_root);
        FragmentProgram::from_pass(SpsProgram::new(self.arena, root), self.fragment)
    }

    fn lookup_binding(&self, mut env: EnvId, def: DefId) -> (Rc<KnownValue>, DefId) {
        loop {
            let Environment { parent, bindings, .. } = &self.envs[env.0];
            if let Some(binding) = bindings.get(&def) {
                return (binding.known.clone(), binding.output);
            }
            match parent {
                | Some(parent) => env = *parent,
                | None => return (Rc::default(), def),
            }
        }
    }

    fn output_def(&self, env: EnvId, def: DefId) -> DefId {
        self.lookup_binding(env, def).1
    }

    fn freshen_def(&mut self, env: EnvId, original: DefId) -> DefId {
        if self.envs[env.0].freshen { self.arena.admin.alloc_like(original) } else { original }
    }

    fn freshen_env(&mut self, parent: EnvId) -> EnvId {
        let inline_depth = self.envs[parent.0].inline_depth;
        let env = EnvId(self.envs.len());
        self.envs.push(Environment {
            parent: Some(parent),
            bindings: HashMap::new(),
            freshen: true,
            inline_depth,
        });
        env
    }

    fn extend_bindings(
        &mut self, parent: EnvId, bindings: impl IntoIterator<Item = (DefId, EnvBinding)>,
    ) -> EnvId {
        let freshen = self.envs[parent.0].freshen;
        let inline_depth = self.envs[parent.0].inline_depth;
        let env = EnvId(self.envs.len());
        self.envs.push(Environment {
            parent: Some(parent),
            bindings: bindings.into_iter().collect(),
            freshen,
            inline_depth,
        });
        env
    }

    fn extend_with_freshen(
        &mut self, parent: EnvId, facts: Vec<(DefId, Rc<KnownValue>)>,
    ) -> (EnvId, HashMap<DefId, DefId>) {
        let freshen = self.envs[parent.0].freshen;
        let inline_depth = self.envs[parent.0].inline_depth;
        let mut renamings = HashMap::new();
        let mut bindings = HashMap::with_capacity(facts.len());
        for (def, known) in facts {
            let output = if freshen {
                *renamings.entry(def).or_insert_with(|| self.arena.admin.alloc_like(def))
            } else {
                def
            };
            bindings.insert(def, EnvBinding { known, output });
        }
        let env = EnvId(self.envs.len());
        self.envs.push(Environment { parent: Some(parent), bindings, freshen, inline_depth });
        (env, renamings)
    }

    fn bind(&mut self, env: EnvId, binder: VPatId, value: Rc<KnownValue>) -> EnvId {
        let facts = self.pattern_facts(binder, value);
        self.extend_bindings(
            env,
            facts.into_iter().map(|(def, known)| (def, EnvBinding { known, output: def })),
        )
    }

    fn bind_pattern(
        &mut self, env: EnvId, binder: VPatId, value: Rc<KnownValue>,
    ) -> (EnvId, HashMap<DefId, DefId>) {
        let facts = self.pattern_facts(binder, value);
        self.extend_with_freshen(env, facts)
    }

    fn pattern_facts(&self, id: VPatId, value: Rc<KnownValue>) -> Vec<(DefId, Rc<KnownValue>)> {
        let mut pending = vec![(id, value)];
        let mut facts = Vec::new();
        while let Some((id, value)) = pending.pop() {
            match &self.source.inner.vpats[&id] {
                | ValuePattern::Var(def) => facts.push((*def, value)),
                | ValuePattern::Hole(_) | ValuePattern::Triv(_) => {}
                | ValuePattern::Alias(Alias(patterns)) => {
                    pending.extend(patterns.iter().rev().map(|pattern| (*pattern, value.clone())));
                }
                | ValuePattern::Ctor(Ctor(ctor, body)) => {
                    let value = match value.as_ref() {
                        | KnownValue::Constructor { tag, payload, .. } if tag == ctor => {
                            payload.clone()
                        }
                        | _ => Rc::default(),
                    };
                    pending.push((*body, value));
                }
                | ValuePattern::VCons(VCons { items }) => {
                    pending.extend(items.iter().enumerate().rev().map(|(position, pattern)| {
                        let field = match value.as_ref() {
                            | KnownValue::Product(fields) if fields.len() == items.len() => {
                                fields[position].clone()
                            }
                            | _ => Rc::default(),
                        };
                        (*pattern, field)
                    }));
                }
            }
        }
        facts
    }

    /// Products and aliases of patterns can share a closure among several names.
    /// Exclusive ownership never crosses sharing, but small non-recursive closures promote to
    /// multi-use inlinable closures whose binders freshen at each force site.
    fn shared(&self, id: ValueId, env: EnvId) -> Rc<KnownValue> {
        let known = self.known(id, env);
        match known.as_ref() {
            | KnownValue::Closure { body, env: closure_env, .. } => {
                let fallback = match self.source.inner.values[&id] {
                    | Value::Var(def) => Some(self.output_def(env, def)),
                    | _ => None,
                };
                if inline::is_small_closure(&self.source.inner, *body) {
                    Rc::new(KnownValue::SmallClosure { body: *body, env: *closure_env, fallback })
                } else if let Some(alias) = fallback {
                    Rc::new(KnownValue::Alias(alias))
                } else {
                    Rc::default()
                }
            }
            | KnownValue::Unknown => {
                if let Value::Ext(ValueExt::Closure(Closure { body, .. })) =
                    self.source.inner.values[&id]
                    && inline::is_small_closure(&self.source.inner, body)
                {
                    Rc::new(KnownValue::SmallClosure { body, env, fallback: None })
                } else {
                    known
                }
            }
            | KnownValue::Constructor { tag, payload, alias_payload, .. } => {
                Rc::new(KnownValue::Constructor {
                    tag: tag.clone(),
                    payload: payload.clone(),
                    alias_payload: *alias_payload,
                    product_payload: None,
                })
            }
            | _ => known,
        }
    }

    fn known(&self, id: ValueId, env: EnvId) -> Rc<KnownValue> {
        match &self.source.inner.values[&id] {
            | Value::Var(def) => {
                let (known, output) = self.lookup_binding(env, *def);
                match known.as_ref() {
                    | KnownValue::Unknown | KnownValue::LargeClosure => {
                        Rc::new(KnownValue::Alias(output))
                    }
                    | KnownValue::SmallClosure { body, env: closure_env, fallback } => {
                        Rc::new(KnownValue::SmallClosure {
                            body: *body,
                            env: *closure_env,
                            fallback: fallback.or(Some(output)),
                        })
                    }
                    | _ => known,
                }
            }
            | Value::Ext(ValueExt::Closure(Closure { body, .. }))
                if self.source.inner.builtin_functions.get(id).is_some() =>
            {
                Rc::new(KnownValue::BuiltinBody(*body))
            }
            | Value::Ext(ValueExt::Closure(Closure { body, .. })) => {
                match &self.source.inner.compus[body] {
                    | Computation::ExternCall(ExternCall { function, stack })
                        if matches!(self.source.inner.stacks[stack], Stack::Var(StackVar)) =>
                    {
                        Rc::new(KnownValue::External(function.clone()))
                    }
                    | Computation::Ext(CompuExt::Force(SForce { thunk, stack }))
                        if matches!(self.source.inner.stacks[stack], Stack::Var(StackVar))
                            && matches!(self.source.inner.values[thunk], Value::Var(_)) =>
                    {
                        self.known(*thunk, env)
                    }
                    | _ => Rc::default(),
                }
            }
            | Value::VCons(VCons { items }) => {
                let fields = items.iter().map(|item| self.shared(*item, env)).collect::<Vec<_>>();
                Rc::new(KnownValue::Product(fields))
            }
            | Value::Ctor(Ctor(ctor, body)) => {
                let alias_payload = match self.source.inner.values[body] {
                    | Value::Var(def) => self.alias_target(def, env),
                    | _ => None,
                };
                Rc::new(KnownValue::Constructor {
                    tag: ctor.clone(),
                    payload: self.shared(*body, env),
                    alias_payload,
                    product_payload: None,
                })
            }
            | Value::Triv(_) => Rc::new(KnownValue::Triv),
            | Value::Literal(literal) => Rc::new(KnownValue::Literal(literal.clone())),
            | Value::Primitive(Primitive { operation, operands }) => self
                .fold_primitive(*operation, operands.map(|node| ScopedValue { node, env }))
                .map_or_else(Rc::default, |literal| Rc::new(KnownValue::Literal(literal))),
            | Value::Hole(_) => Rc::default(),
            | Value::AddrOffset(AddrOffset { base, displacement }) => {
                if self.zero_displacement(ScopedValue { node: *displacement, env }) {
                    self.shared(*base, env)
                } else {
                    Rc::default()
                }
            }
        }
    }

    fn alias_target(&self, def: DefId, env: EnvId) -> Option<DefId> {
        let (known, output) = self.lookup_binding(env, def);
        match known.as_ref() {
            | KnownValue::Alias(alias) => Some(*alias),
            | KnownValue::SmallClosure { fallback: Some(alias), .. } => Some(*alias),
            | KnownValue::Unknown
            | KnownValue::LargeClosure
            | KnownValue::Product(_)
            | KnownValue::Constructor { .. } => Some(output),
            | KnownValue::Literal(_) if self.value_uses(def) != 1 => Some(output),
            | _ => None,
        }
    }

    fn binding_fact(&self, binder: VPatId, value: ScopedValue) -> Rc<KnownValue> {
        let known = self.known(value.node, value.env);
        if let ValuePattern::Var(owner) = self.source.inner.vpats[&binder]
            && self.value_uses(owner) == 1
        {
            if matches!(known.as_ref(), KnownValue::Unknown)
                && let Value::Ext(ValueExt::Closure(Closure { body, .. })) =
                    self.source.inner.values[&value.node]
            {
                return Rc::new(KnownValue::Closure { body, env: value.env, owner });
            }
            if let Value::Ctor(Ctor(tag, payload_node)) = &self.source.inner.values[&value.node]
                && matches!(self.source.inner.values[payload_node], Value::VCons(_))
                && self.discardable(*payload_node)
                && let KnownValue::Constructor { payload, alias_payload, .. } = known.as_ref()
            {
                return Rc::new(KnownValue::Constructor {
                    tag: tag.clone(),
                    payload: payload.clone(),
                    alias_payload: *alias_payload,
                    product_payload: Some(ScopedValue { node: *payload_node, env: value.env }),
                });
            }
            known
        } else {
            match known.as_ref() {
                | KnownValue::Closure { body, env, .. } => {
                    let fallback = match self.source.inner.values[&value.node] {
                        | Value::Var(def) => Some(self.output_def(value.env, def)),
                        | _ => None,
                    };
                    if inline::is_small_closure(&self.source.inner, *body) {
                        Rc::new(KnownValue::SmallClosure { body: *body, env: *env, fallback })
                    } else if let Some(alias) = fallback {
                        Rc::new(KnownValue::Alias(alias))
                    } else {
                        Rc::default()
                    }
                }
                | KnownValue::Unknown => {
                    let Value::Ext(ValueExt::Closure(Closure { body, .. })) =
                        self.source.inner.values[&value.node]
                    else {
                        return Rc::default();
                    };
                    Rc::new(if inline::is_small_closure(&self.source.inner, body) {
                        KnownValue::SmallClosure { body, env: value.env, fallback: None }
                    } else {
                        KnownValue::LargeClosure
                    })
                }
                | KnownValue::Constructor { tag, payload, alias_payload, .. } => {
                    Rc::new(KnownValue::Constructor {
                        tag: tag.clone(),
                        payload: payload.clone(),
                        alias_payload: *alias_payload,
                        product_payload: None,
                    })
                }
                | _ => known,
            }
        }
    }

    /// Enter a multi-use inlinable closure or selected comatch arm with a flat, sanitized capture
    /// environment and fresh binder allocation enabled.
    fn enter_small_closure(
        &mut self, body: CompuId, closure_env: EnvId, stack: ScopedStack, caller_env: EnvId,
        site: Option<crate::ir::TermId>,
    ) -> Option<(CompuId, EnvId, ScopedStack)> {
        let caller_depth = self.envs[caller_env.0].inline_depth;
        if caller_depth >= inline::MAX_INLINE_DEPTH {
            self.arena.admin.remark(site, Obstacle::InlineDepth);
            return None;
        }
        let (target, entry_stack) = match &self.source.inner.compus[&body] {
            | Computation::CoCase(SCoMatch { scrut, arms })
                if matches!(self.source.inner.stacks[scrut], Stack::Var(StackVar)) =>
            {
                let resolved = self.resolve_stack(stack);
                let Stack::Tag(Cons(tag, rest)) = &self.source.inner.stacks[&resolved.node] else {
                    return None;
                };
                let arm = arms.iter().find(|arm| arm.dtor.0 == *tag)?;
                (arm.tail, ScopedStack { node: *rest, scope: resolved.scope })
            }
            | _ => (body, stack),
        };
        let limit = inline::inline_cost_limit(&self.source.inner, target);
        let Some(summary) = inline::analyze_small_body(&self.source.inner, target, limit) else {
            self.arena.admin.remark(site, Obstacle::TooLarge);
            return None;
        };
        if summary.cost > self.inlined_nodes_remaining
            || !self.can_enter_with_stack(target, entry_stack.clone())
        {
            return None;
        }
        let mut bindings = HashMap::with_capacity(summary.free.len());
        for def in summary.free {
            let (known, output) = self.lookup_binding(closure_env, def);
            match known.as_ref() {
                | KnownValue::Closure { body, .. } | KnownValue::Procedure { body, .. } => {
                    self.captured_by_copies.insert((*body).into());
                }
                | KnownValue::Constructor { product_payload: Some(payload), .. } => {
                    self.captured_by_copies.insert(payload.node.into());
                }
                | _ => {}
            }
            let (sanitized, output) = match known.as_ref() {
                | KnownValue::External(_) | KnownValue::Literal(Literal::String(_)) => {
                    self.arena.admin.remark(site, Obstacle::CapturesHostOrString);
                    return None;
                }
                | KnownValue::Alias(alias) => (Rc::new(KnownValue::Alias(*alias)), output),
                | KnownValue::LargeClosure => (Rc::new(KnownValue::LargeClosure), output),
                | KnownValue::Triv => (Rc::new(KnownValue::Triv), output),
                | KnownValue::BuiltinBody(builtin) => {
                    (Rc::new(KnownValue::BuiltinBody(*builtin)), output)
                }
                | KnownValue::Literal(literal) => {
                    (Rc::new(KnownValue::Literal(literal.clone())), output)
                }
                | KnownValue::SmallClosure { body, env, fallback } => (
                    Rc::new(KnownValue::SmallClosure {
                        body: *body,
                        env: *env,
                        fallback: fallback.or(Some(output)),
                    }),
                    output,
                ),
                | KnownValue::Closure { body, env, .. }
                    if inline::is_small_closure(&self.source.inner, *body) =>
                {
                    (
                        Rc::new(KnownValue::SmallClosure {
                            body: *body,
                            env: *env,
                            fallback: Some(output),
                        }),
                        output,
                    )
                }
                | KnownValue::Constructor { .. } | KnownValue::Product(_) => {
                    (Self::sanitize_nested_fact(known), output)
                }
                // Never duplicate exclusive single-use closures or procedures across inlined
                // copies; reference the outer binding.
                | KnownValue::Unknown
                | KnownValue::Closure { .. }
                | KnownValue::Procedure { .. } => (Rc::default(), output),
            };
            bindings.insert(def, EnvBinding { known: sanitized, output });
        }
        self.inlined_nodes_remaining -= summary.cost;
        if target != body {
            self.arena.admin.remark(self.source.admin.term_site(body), Rule::DestructorSelected);
        }
        let body_env = EnvId(self.envs.len());
        self.envs.push(Environment {
            parent: None,
            bindings,
            freshen: true,
            inline_depth: caller_depth + 1,
        });
        Some((target, body_env, entry_stack))
    }

    /// Retain read-only structural facts (tags, product arities, aliases, trivial values, and
    /// non-string scalar literals) across multi-use inlining without duplicating compound values,
    /// exclusive closures, host externals, or string literals.
    fn sanitize_nested_fact(root: Rc<KnownValue>) -> Rc<KnownValue> {
        enum Frame {
            Enter(Rc<KnownValue>),
            FinishCtor(CtorIdx, Option<DefId>),
            FinishProduct(usize),
        }
        let mut work = vec![Frame::Enter(root)];
        let mut results: Vec<Rc<KnownValue>> = Vec::new();
        while let Some(frame) = work.pop() {
            match frame {
                | Frame::Enter(known) => match known.as_ref() {
                    | KnownValue::Triv => results.push(Rc::new(KnownValue::Triv)),
                    | KnownValue::Alias(alias) => results.push(Rc::new(KnownValue::Alias(*alias))),
                    | KnownValue::Literal(literal) if !matches!(literal, Literal::String(_)) => {
                        results.push(Rc::new(KnownValue::Literal(literal.clone())));
                    }
                    | KnownValue::Constructor { tag, payload, alias_payload, .. } => {
                        work.push(Frame::FinishCtor(tag.clone(), *alias_payload));
                        work.push(Frame::Enter(payload.clone()));
                    }
                    | KnownValue::Product(fields) => {
                        work.push(Frame::FinishProduct(fields.len()));
                        work.extend(fields.iter().rev().cloned().map(Frame::Enter));
                    }
                    | KnownValue::Unknown
                    | KnownValue::LargeClosure
                    | KnownValue::Literal(_)
                    | KnownValue::External(_)
                    | KnownValue::BuiltinBody(_)
                    | KnownValue::Closure { .. }
                    | KnownValue::SmallClosure { .. }
                    | KnownValue::Procedure { .. } => results.push(Rc::default()),
                },
                | Frame::FinishCtor(tag, alias_payload) => {
                    let payload = results.pop().expect("sanitized constructor payload");
                    results.push(Rc::new(KnownValue::Constructor {
                        tag,
                        payload,
                        alias_payload,
                        product_payload: None,
                    }));
                }
                | Frame::FinishProduct(len) => {
                    let start = results.len() - len;
                    let fields = results.split_off(start);
                    results.push(Rc::new(KnownValue::Product(fields)));
                }
            }
        }
        results.pop().expect("sanitized root fact")
    }

    /// Split matching introductions and eliminations into bindings in value
    /// evaluation order. Alias patterns keep their single shared scrutinee.
    fn components(&self, binder: VPatId, value: ScopedValue) -> Option<Vec<(VPatId, ScopedValue)>> {
        match (&self.source.inner.vpats[&binder], &self.source.inner.values[&value.node]) {
            | (ValuePattern::VCons(pattern), Value::VCons(product))
                if pattern.items.len() == product.items.len() =>
            {
                Some(
                    pattern
                        .items
                        .iter()
                        .zip(&product.items)
                        .map(|(binder, node)| (*binder, ScopedValue { node: *node, ..value }))
                        .collect(),
                )
            }
            | (ValuePattern::Ctor(Ctor(left, binder)), Value::Ctor(Ctor(right, node)))
                if left == right =>
            {
                Some(vec![(*binder, ScopedValue { node: *node, ..value })])
            }
            | _ => None,
        }
    }

    fn binding_facts(&self, binder: VPatId, value: ScopedValue) -> Vec<(DefId, Rc<KnownValue>)> {
        let mut pending = vec![(binder, value)];
        let mut facts = Vec::new();
        while let Some((binder, value)) = pending.pop() {
            if let Some(components) = self.components(binder, value) {
                pending.extend(components.into_iter().rev());
            } else {
                facts.extend(self.pattern_facts(binder, self.binding_fact(binder, value)));
            }
        }
        facts
    }

    fn discardable(&self, id: ValueId) -> bool {
        let mut pending = vec![id];
        while let Some(id) = pending.pop() {
            match &self.source.inner.values[&id] {
                | Value::Var(_)
                | Value::Triv(_)
                | Value::Literal(_)
                | Value::Ext(ValueExt::Closure(_)) => {}
                | Value::Ctor(Ctor(_, body)) => pending.push(*body),
                | Value::VCons(VCons { items, .. }) => pending.extend(items.iter().rev().copied()),
                | Value::Primitive(Primitive { operation, operands }) => {
                    if operation.may_trap() {
                        return false;
                    }
                    pending.extend(operands.iter().rev().copied());
                }
                | Value::Hole(_) => return false,
                | Value::AddrOffset(AddrOffset { base, displacement }) => {
                    pending.extend([*base, *displacement]);
                }
            }
        }
        true
    }

    fn discardable_scoped(&self, value: ScopedValue) -> bool {
        if self.discardable(value.node) {
            return true;
        }
        matches!(
            &self.source.inner.values[&value.node],
            Value::Primitive(Primitive { operation, operands })
                if operands.iter().all(|&operand| self.discardable(operand))
                    && self
                        .fold_primitive(
                            *operation,
                            operands.map(|node| ScopedValue { node, env: value.env }),
                        )
                        .is_some()
        )
    }

    fn movable_scoped_stack(&self, mut stack: ScopedStack) -> bool {
        loop {
            stack = self.resolve_stack(stack);
            match &self.source.inner.stacks[&stack.node] {
                | Stack::Var(_) | Stack::Ext(StackExt::Kont(_)) => return true,
                | Stack::Arg(Cons(value, rest)) => {
                    if !self
                        .discardable_scoped(ScopedValue { node: *value, env: stack.scope.values })
                    {
                        return false;
                    }
                    stack.node = *rest;
                }
                | Stack::Tag(Cons(_, rest)) => stack.node = *rest,
            }
        }
    }

    /// A thunk or procedure whose leading parameter pops are already present on `stack`
    /// may bind those trapping arguments directly in source order before checking whether
    /// the remaining stack can cross the rest of `body`.
    fn can_enter_with_stack(&self, mut body: CompuId, mut stack: ScopedStack) -> bool {
        loop {
            if self.movable_scoped_stack(stack.clone()) {
                return true;
            }
            let Computation::LetArg(Let { binder: Cons(_, StackVar), bindee, tail }) =
                self.source.inner.compus[&body]
            else {
                return false;
            };
            if !matches!(self.source.inner.stacks[&bindee], Stack::Var(StackVar)) {
                return false;
            }
            let resolved = self.resolve_stack(stack);
            let Stack::Arg(Cons(_, rest)) = self.source.inner.stacks[&resolved.node] else {
                return false;
            };
            body = tail;
            stack = ScopedStack { node: rest, scope: resolved.scope };
        }
    }

    /// Substitution may delay constructing frames until their consumer runs.
    /// Only total value construction can move across an intervening computation.
    /// Continuation bodies stay suspended at this boundary.
    fn movable_stack(&self, mut id: StackId) -> bool {
        loop {
            match &self.source.inner.stacks[&id] {
                | Stack::Var(_) | Stack::Ext(StackExt::Kont(_)) => return true,
                | Stack::Arg(Cons(value, rest)) => {
                    if !self.discardable(*value) {
                        return false;
                    }
                    id = *rest;
                }
                | Stack::Tag(Cons(_, rest)) => id = *rest,
            }
        }
    }

    fn pattern_with(&mut self, id: VPatId, renamings: &HashMap<DefId, DefId>) -> VPatId {
        Explicit::run(&mut pattern::PatternFolder { norm: self, renamings }, id)
    }

    /// A builtin body can be expanded repeatedly inside one continuation. Each
    /// load must bind a distinct observation, including while older observations
    /// remain live across a later store and load. A load that only moves is still the same one.
    fn load_pattern(&mut self, result: VPatId, env: EnvId) -> (VPatId, EnvId) {
        let read = VarName::new("__memory_read__");
        let renamings: HashMap<_, _> = result
            .vars(&self.source)
            .into_iter()
            .map(|original| {
                let fresh = if !self.envs[env.0].freshen {
                    original
                } else if self.arena.admin.def_name(&original) == read {
                    self.arena.admin.alloc_like(original)
                } else {
                    // Every unfolded operation reads a value of its own.
                    self.arena.admin.alloc_def(read)
                };
                (original, fresh)
            })
            .collect();
        let env = self.extend_bindings(
            env,
            renamings.iter().map(|(original, fresh)| {
                (
                    *original,
                    EnvBinding { known: Rc::new(KnownValue::Alias(*fresh)), output: *fresh },
                )
            }),
        );
        let pattern = Explicit::run(
            &mut pattern::PatternFolder { norm: self, renamings: &renamings },
            result,
        );
        (pattern, env)
    }

    /// Explain why a body stands at the only use of these, now that their binding went or stayed.
    fn settle(&mut self, bound: impl IntoIterator<Item = DefId>, rule: Rule) {
        for def in bound {
            if let Some(site) = self.entered.remove(&def) {
                self.arena.admin.remark(site, rule);
            }
        }
    }

    fn delay_stack(&mut self, stack: ScopedStack) -> ScopedStackId {
        let freshened = self.envs[stack.scope.values.0].freshen
            && stack.scope.stack.is_none_or(|outer| self.delayed_stacks_freshened[outer.0]);
        let id = ScopedStackId(self.delayed_stacks.len());
        self.delayed_stacks.push(stack);
        self.delayed_stacks_freshened.push(freshened);
        id
    }

    /// Ensure a delayed stack chain freshens binders whenever a branch duplicates it across arms.
    fn freshen_stack(&mut self, id: ScopedStackId) -> ScopedStackId {
        if self.delayed_stacks_freshened[id.0] {
            return id;
        }
        let mut chain = Vec::new();
        let mut cursor = Some(id);
        while let Some(current) = cursor {
            if self.delayed_stacks_freshened[current.0] {
                break;
            }
            chain.push(current);
            cursor = self.delayed_stacks[current.0].scope.stack;
        }
        let mut rebuilt = cursor;
        for current in chain.into_iter().rev() {
            let ScopedStack { node, scope } = self.delayed_stacks[current.0].clone();
            let values = if self.envs[scope.values.0].freshen {
                scope.values
            } else {
                self.freshen_env(scope.values)
            };
            rebuilt = Some(
                self.delay_stack(ScopedStack { node, scope: Scope { values, stack: rebuilt } }),
            );
        }
        rebuilt.expect("non-empty freshen chain")
    }

    fn inherit_inline_context(&mut self, env: EnvId, caller: EnvId) -> EnvId {
        let freshen = self.envs[caller.0].freshen || self.envs[env.0].freshen;
        let inline_depth = self.envs[caller.0].inline_depth.max(self.envs[env.0].inline_depth);
        if freshen == self.envs[env.0].freshen && inline_depth == self.envs[env.0].inline_depth {
            return env;
        }
        let next = EnvId(self.envs.len());
        self.envs.push(Environment {
            parent: Some(env),
            bindings: HashMap::new(),
            freshen,
            inline_depth,
        });
        next
    }

    /// The scope in which a body or payload moves to its only use. It takes fresh names there when
    /// the binding that it leaves may stay for a copy.
    fn move_context(&mut self, moved: EntityId, env: EnvId, caller: EnvId) -> EnvId {
        let env = self.inherit_inline_context(env, caller);
        if self.captured_by_copies.contains(&moved) && !self.envs[env.0].freshen {
            self.freshen_env(env)
        } else {
            env
        }
    }

    /// Whether a delayed stack resolves to the ambient stack of the output.
    fn ambient(&self, stack: &ScopedStack) -> bool {
        let resolved = self.resolve_stack(stack.clone());
        matches!(self.source.inner.stacks[&resolved.node], Stack::Var(_))
    }

    fn resolve_stack(&self, mut stack: ScopedStack) -> ScopedStack {
        while matches!(self.source.inner.stacks[&stack.node], Stack::Var(StackVar)) {
            match stack.scope.stack {
                | Some(ambient) => stack = self.delayed_stacks[ambient.0].clone(),
                | None => break,
            }
        }
        stack
    }

    /// Whether binding `pat` directly to `known` keeps every referenced variable as an alias,
    /// unit value, or single-use literal without rebuilding the matched value node.
    fn can_elide_pattern_binding(&self, pat: VPatId, known: &KnownValue) -> bool {
        match &self.source.inner.vpats[&pat] {
            | ValuePattern::Triv(_) | ValuePattern::Hole(_) => true,
            | ValuePattern::Var(def) => {
                let uses = self.value_uses(*def);
                uses == 0
                    || matches!(known, KnownValue::Alias(_) | KnownValue::Triv)
                    || (uses <= 1 && matches!(known, KnownValue::Literal(_)))
            }
            | ValuePattern::Alias(Alias(patterns)) => {
                patterns.iter().all(|&item| self.can_elide_pattern_binding(item, known))
            }
            | ValuePattern::VCons(VCons { items }) => {
                let KnownValue::Product(fields) = known else {
                    return false;
                };
                if fields.len() != items.len() {
                    return false;
                }
                items
                    .iter()
                    .zip(fields)
                    .all(|(&item, field)| self.can_elide_pattern_binding(item, field.as_ref()))
            }
            | ValuePattern::Ctor(_) => false,
        }
    }

    /// A decision is useful only when no earlier arm could match instead.
    fn matches(&self, binder: VPatId, known: &KnownValue) -> Option<bool> {
        Explicit::run(&mut decision::DecisionFolder { source: &self.source.inner }, (binder, known))
    }

    fn zero_displacement(&self, value: ScopedValue) -> bool {
        self.discardable(value.node)
            && matches!(self.known(value.node, value.env).as_ref(),
                KnownValue::Literal(Literal::Integer(value))
                    if value.integer_type() == Some(IntegerType::Int) && value.value() == 0)
    }

    fn fold_primitive(
        &self, operation: PrimitiveOp, operands: [ScopedValue; 2],
    ) -> Option<Literal> {
        let [first, second] = operands.map(|value| self.known(value.node, value.env));
        let (KnownValue::Literal(first), KnownValue::Literal(second)) =
            (first.as_ref(), second.as_ref())
        else {
            return None;
        };
        operation.evaluate(&[first.clone(), second.clone()]).ok()
    }
}

#[cfg(test)]
mod depth_tests;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::high::variables::FreeVars as _;

    #[derive(Default)]
    struct Fixture {
        arena: SpsArena,
        fragment: SpsFragment,
    }

    impl Fixture {
        fn def(&mut self, name: &str) -> DefId {
            self.arena.admin.alloc_def(VarName::new(name))
        }

        fn build<U, S, T>(&mut self, node: U) -> T
        where
            U: Construct<S, T, SpsArena>,
        {
            node.build(&mut self.arena, None)
        }

        fn primitive(&mut self) -> ValueId {
            ExternalFunction::Host(HostOp::Intrinsic(IntrinsicOp::Integer(
                IntegerType::Int,
                IntegerIntrinsicOp::Add,
            )))
            .make_function(self.fragment, None, &mut self.arena)
        }

        fn force(&mut self, thunk: ValueId) -> CompuId {
            let stack = self.build(StackVar);
            self.build(SForce { thunk, stack })
        }

        fn ret(&mut self, value: ValueId) -> CompuId {
            let stack = self.build(StackVar);
            self.build(SReturn { stack, value })
        }

        fn returning_thunk(&mut self) -> ValueId {
            let value = self.build(Triv);
            let body = self.ret(value);
            self.build(Closure { stack: StackVar, body })
        }

        /// A non-recursive closure whose body exceeds `inline::MAX_INLINE_COST`, used to test
        /// that oversized shared closures stay bound rather than duplicating.
        fn large_returning_thunk(&mut self) -> ValueId {
            let value = self.build(Triv);
            let mut body = self.ret(value);
            for _ in 0..=inline::MAX_INLINE_COST {
                let binder: VPatId = self.build(Hole);
                let bindee: ValueId = self.build(Triv);
                body = self.build(Let { binder, bindee, tail: body });
            }
            self.build(Closure { stack: StackVar, body })
        }

        fn external(&mut self, role: BuiltinValueRole) -> CompuId {
            let stack = self.build(StackVar);
            self.build(ExternCall {
                function: ExternalFunction::Host(HostOp::Builtin(role)),
                stack,
            })
        }

        fn trap(&mut self, operation: &str) -> ValueId {
            let first = self.build(Literal::Integer(IntegerLiteral::Int(if operation == "left" {
                1
            } else {
                2
            })));
            let second = self.build(Literal::Integer(IntegerLiteral::Int(0)));
            self.build(Primitive {
                operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Div),
                operands: [first, second],
            })
        }

        fn effect_before_popping_argument(&mut self) -> CompuId {
            let tail = self.external(BuiltinValueRole::WriteLine);
            let binder = self.build(Hole);
            let ambient = self.build(StackVar);
            let body = self.build(Let { binder: Cons(binder, StackVar), bindee: ambient, tail });
            let binder = self.build(Hole);
            let stack = self.build(Kont { binder, body });
            self.build(ExternCall {
                function: ExternalFunction::Host(HostOp::Builtin(BuiltinValueRole::WriteStr)),
                stack,
            })
        }

        fn ctor(index: usize) -> CtorIdx {
            CtorIdx { idx: index, name: CtorName::new(format!("C{index}")) }
        }

        fn normalize(self, root: CompuId) -> SpsProgram {
            let normalized =
                reconstruction_tests::Fixture::normalize(&self.arena, root, self.fragment);
            assert!(normalized.root().free_vars(normalized.arena()).is_empty());
            normalized
        }
    }

    #[test]
    fn address_offsets_eliminate_only_total_zero_displacements() {
        for displacement in [None, Some(0), Some(-7)] {
            let mut fixture = Fixture::default();
            let base = fixture.def("address");
            let address = fixture.build(base);
            let delta = match displacement {
                | Some(value) => fixture.build(Literal::Integer(IntegerLiteral::Int(value))),
                | None => fixture.trap("offset"),
            };
            let offset = fixture.build(AddrOffset { base: address, displacement: delta });
            let tail = fixture.ret(offset);
            let binder = fixture.build(base);
            let bindee = fixture.build(StackVar);
            let root = fixture.build(Let { binder: Cons(binder, StackVar), bindee, tail });
            let program = fixture.normalize(root);
            let retained = program
                .arena()
                .inner
                .values
                .iter()
                .any(|(_, value)| matches!(value, Value::AddrOffset(_)));
            assert_eq!(retained, displacement != Some(0));
            if displacement.is_none() {
                assert!(
                    program
                        .arena()
                        .inner
                        .values
                        .iter()
                        .any(|(_, value)| matches!(value, Value::Primitive(_)))
                );
            }
        }
    }

    #[test]
    fn known_primitive_calls_discard_thunks_and_package_projection_bindings() {
        let mut fixture = Fixture::default();
        let tail_def = fixture.def("tail");
        let operation = fixture.def("operation");
        let alias = fixture.def("alias");
        let thunk = fixture.primitive();
        let unit: ValueId = fixture.build(Triv);
        let pair: ValueId = fixture.build(VCons::new(vec![thunk, unit]));
        let unit: ValueId = fixture.build(Triv);
        let package = fixture.build(VCons::new(vec![unit, pair]));
        let skip: VPatId = fixture.build(Hole);
        let tail_pat: VPatId = fixture.build(tail_def);
        let package_pat = fixture.build(VCons::new(vec![skip, tail_pat]));
        let operation_pat: VPatId = fixture.build(operation);
        let skip: VPatId = fixture.build(Hole);
        let projection = fixture.build(VCons::new(vec![operation_pat, skip]));
        let alias_value = fixture.build(alias);
        let force = fixture.force(alias_value);
        let alias_pat = fixture.build(alias);
        let continuation = fixture.build(Kont { binder: alias_pat, body: force });
        let operation_value = fixture.build(operation);
        let returned = fixture.build(SReturn { stack: continuation, value: operation_value });
        let tail_value = fixture.build(tail_def);
        let projected =
            fixture.build(SProductMatch { scrut: tail_value, binder: projection, body: returned });
        let ambient = fixture.build(StackVar);
        let stack = fixture.build(Cons(package, ambient));
        let root = fixture.build(Let {
            binder: Cons(package_pat, StackVar),
            bindee: stack,
            tail: projected,
        });

        let program = fixture.normalize(root);
        let arena = &program.arena().inner;
        let Computation::LetArg(Let { tail, .. }) = arena.compus[&program.root()] else {
            panic!("a primitive with an ambient argument stack must pop its first argument")
        };
        let Computation::LetArg(Let { tail, .. }) = arena.compus[&tail] else {
            panic!("the primitive must pop its second argument")
        };
        let Computation::Ext(CompuExt::Ret(SReturn { value, .. })) = arena.compus[&tail] else {
            panic!("the primitive must return its inline result")
        };
        assert!(matches!(arena.values[&value], Value::Primitive(_)));
        assert_eq!(arena.compus.iter().count(), 3);
        assert_eq!(arena.values.iter().count(), 3);
    }

    #[test]
    fn an_escaping_primitive_remains_suspended() {
        let mut fixture = Fixture::default();
        let thunk = fixture.primitive();
        let root = fixture.ret(thunk);

        let program = fixture.normalize(root);
        let Computation::Ext(CompuExt::Ret(SReturn { value, .. })) =
            &program.arena().inner.compus[&program.root()]
        else {
            panic!("returning a primitive must not invoke it")
        };
        assert!(matches!(program.arena().inner.values[value], Value::Ext(ValueExt::Closure(_))));
    }

    #[test]
    fn unused_primitive_calls_disappear_only_when_their_evaluation_is_total() {
        for (arithmetic, divisor, trapping_operand, retained) in [
            (IntegerArithmetic::Add, 0, false, false),
            (IntegerArithmetic::Div, 2, false, false),
            (IntegerArithmetic::Div, 0, false, true),
            (IntegerArithmetic::Mod, 0, false, true),
            (IntegerArithmetic::Add, 1, true, true),
        ] {
            let mut fixture = Fixture::default();
            let role = PrimitiveOp::Integer(IntegerType::Int, arithmetic).host();
            let thunk = ExternalFunction::Host(role).make_function(
                SpsFragment::BranchJoin,
                None,
                &mut fixture.arena,
            );
            let first = if trapping_operand {
                fixture.trap("operand")
            } else {
                fixture.build(Literal::Integer(IntegerLiteral::Int(7)))
            };
            let second = fixture.build(Literal::Integer(IntegerLiteral::Int(divisor)));
            let after = fixture.external(BuiltinValueRole::WriteLine);
            let binder = fixture.build(Hole);
            let rest = fixture.build(Kont { binder, body: after });
            let stack: StackId = fixture.build(Cons(second, rest));
            let stack = fixture.build(Cons(first, stack));
            let call = fixture.build(SForce { thunk, stack });
            let binder = fixture.build(Hole);
            let stack = fixture.build(Kont { binder, body: call });
            let root = fixture.build(ExternCall {
                function: ExternalFunction::Host(HostOp::Builtin(BuiltinValueRole::WriteStr)),
                stack,
            });

            let program = fixture.normalize(root);
            let arena = &program.arena().inner;
            let Computation::ExternCall(ExternCall {
                function: ExternalFunction::Host(name),
                stack,
            }) = &arena.compus[&program.root()]
            else {
                panic!("the preceding effect must remain first")
            };
            assert_eq!(*name, HostOp::Builtin(BuiltinValueRole::WriteStr));
            let Stack::Ext(StackExt::Kont(Kont { body, .. })) = arena.stacks[stack] else {
                panic!("the effect must resume its consumer")
            };
            let body = if retained {
                let Computation::LetValue(Let { bindee, tail, .. }) = arena.compus[&body] else {
                    panic!("trapping arithmetic must remain bound before the following effect")
                };
                assert!(matches!(arena.values[&bindee], Value::Primitive(_)));
                tail
            } else {
                assert!(
                    !arena.values.iter().any(|(_, value)| matches!(value, Value::Primitive(_)))
                );
                body
            };
            assert!(
                matches!(&arena.compus[&body], Computation::ExternCall(ExternCall { function: ExternalFunction::Host(name), .. }) if *name == HostOp::Builtin(BuiltinValueRole::WriteLine))
            );
        }
    }

    #[test]
    fn unknown_callees_and_recursive_calls_remain_indirect() {
        for recursive in [false, true] {
            let mut fixture = Fixture::default();
            let function = fixture.def("function");
            let thunk = fixture.build(function);
            let body = fixture.force(thunk);
            let stack = fixture.build(StackVar);
            let root = if recursive {
                fixture.build(SFix { param: function, stack, body })
            } else {
                let binder = fixture.build(function);
                fixture.build(Let { binder: Cons(binder, StackVar), bindee: stack, tail: body })
            };

            let program = fixture.normalize(root);
            assert!(
                program
                    .arena()
                    .inner
                    .compus
                    .iter()
                    .any(|(_, node)| matches!(node, Computation::Ext(CompuExt::Force(_))))
            );
            assert!(
                !program
                    .arena()
                    .inner
                    .compus
                    .iter()
                    .any(|(_, node)| matches!(node, Computation::ExternCall(_)))
            );
            assert!(
                matches!(
                    program.arena().inner.compus[&program.root()],
                    Computation::Ext(CompuExt::Fix(_))
                ) == recursive
            );
        }
    }

    #[test]
    fn closure_beta_preserves_changes_to_the_incoming_stack() {
        let mut fixture = Fixture::default();
        let value: ValueId = fixture.build(Triv);
        let ambient = fixture.build(StackVar);
        let stack = fixture.build(Cons(value, ambient));
        let body = fixture.build(ExternCall {
            function: ExternalFunction::Host(HostOp::Builtin(BuiltinValueRole::WriteStr)),
            stack,
        });
        let thunk = fixture.build(Closure { stack: StackVar, body });
        let root = fixture.force(thunk);

        let program = fixture.normalize(root);
        let Computation::ExternCall(ExternCall { stack, .. }) =
            program.arena().inner.compus[&program.root()]
        else {
            panic!("a direct closure should reduce to its body")
        };
        assert!(matches!(program.arena().inner.stacks[&stack], Stack::Arg(_)));
    }

    #[test]
    fn return_beta_reduction_preserves_runtime_value_sharing() {
        let mut fixture = Fixture::default();
        let shared = fixture.def("shared");
        let left = fixture.build(shared);
        let right = fixture.build(shared);
        let pair = fixture.build(VCons::new(vec![left, right]));
        let body = fixture.ret(pair);
        let binder = fixture.build(shared);
        let stack = fixture.build(Kont { binder, body });
        let first = fixture.build(Triv);
        let second = fixture.build(Triv);
        let value = fixture.build(VCons::new(vec![first, second]));
        let root = fixture.build(SReturn { stack, value });

        let program = fixture.normalize(root);
        assert!(matches!(program.arena().inner.compus[&program.root()], Computation::LetValue(_)));
        assert_eq!(
            program
                .arena()
                .inner
                .values
                .iter()
                .filter(|(_, node)| matches!(node, Value::VCons(_)))
                .count(),
            2
        );
        assert_eq!(
            program
                .arena()
                .inner
                .values
                .iter()
                .filter(|(_, node)| matches!(node, Value::Var(def) if *def == shared))
                .count(),
            2
        );
        assert!(
            !program
                .arena()
                .inner
                .stacks
                .iter()
                .any(|(_, stack)| matches!(stack, Stack::Ext(StackExt::Kont(_))))
        );
    }

    #[test]
    fn unused_trapping_primitive_results_still_execute() {
        let mut fixture = Fixture::default();
        let left = fixture.build(Triv);
        let right = fixture.build(Triv);
        let bindee = fixture.build(Primitive {
            operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Div),
            operands: [left, right],
        });
        let value = fixture.build(Triv);
        let tail = fixture.ret(value);
        let binder: VPatId = fixture.build(Hole);
        let root = fixture.build(Let { binder, bindee, tail });

        let program = fixture.normalize(root);
        assert!(matches!(program.arena().inner.compus[&program.root()], Computation::LetValue(_)));
        assert!(
            program
                .arena()
                .inner
                .values
                .iter()
                .any(|(_, value)| matches!(value, Value::Primitive(_)))
        );
    }

    #[test]
    fn field_demand_retains_nested_shapes_but_prunes_their_contents() {
        for escape in [false, true] {
            let mut fixture = Fixture::default();
            let package = fixture.def("package");
            let selected = fixture.def("selected");
            let dead_a = fixture.returning_thunk();
            let dead_b = fixture.returning_thunk();
            let nested = fixture.build(VCons::new(vec![dead_a, dead_b]));
            let live = fixture.returning_thunk();
            let product = fixture.build(VCons::new(vec![live, nested]));
            let value = fixture.build(package);
            let tail = if escape {
                fixture.ret(value)
            } else {
                let selected_value = fixture.build(selected);
                let body = fixture.ret(selected_value);
                let first = fixture.build(selected);
                let hole_a = fixture.build(Hole);
                let hole_b = fixture.build(Hole);
                let nested = fixture.build(VCons::new(vec![hole_a, hole_b]));
                let binder = fixture.build(VCons::new(vec![first, nested]));
                fixture.build(SProductMatch { scrut: value, binder, body })
            };
            let binder = fixture.build(package);
            let root = fixture.build(Let { binder, bindee: product, tail });
            let program = fixture.normalize(root);
            let values = &program.arena().inner.values;
            assert_eq!(
                values.iter().filter(|(_, value)| matches!(value, Value::VCons(_))).count(),
                2
            );
            assert_eq!(
                values
                    .iter()
                    .filter(|(_, value)| matches!(value, Value::Ext(ValueExt::Closure(_))))
                    .count(),
                if escape { 3 } else { 1 }
            );
        }
    }

    #[test]
    fn product_beta_keeps_trapping_fields_in_evaluation_order() {
        let mut fixture = Fixture::default();
        let left = fixture.trap("left");
        let right = fixture.trap("right");
        let bindee = fixture.build(VCons::new(vec![left, right]));
        let left = fixture.build(Hole);
        let right = fixture.build(Hole);
        let binder = fixture.build(VCons::new(vec![left, right]));
        let tail = fixture.external(BuiltinValueRole::WriteLine);
        let root = fixture.build(Let { binder, bindee, tail });
        let program = fixture.normalize(root);
        let arena = program.arena();
        let mut node = program.root();
        for expected in ["left", "right"] {
            let Computation::LetValue(Let { bindee, tail, .. }) = arena.inner.compus[&node] else {
                panic!("each trapping value must keep its evaluation")
            };
            assert!(
                matches!(&arena.inner.values[&bindee], Value::Primitive(Primitive { operands, .. })
                    if matches!(&arena.inner.values[&operands[0]], Value::Literal(Literal::Integer(value))
                        if value.value() == if expected == "left" { 1 } else { 2 }))
            );
            node = tail;
        }
        assert!(matches!(arena.inner.compus[&node], Computation::ExternCall(_)));
        assert!(!arena.inner.values.iter().any(|(_, value)| matches!(value, Value::VCons(_))));
    }

    #[test]
    fn oversized_general_closure_bodies_move_only_through_single_use_bindings() {
        for shared in [false, true] {
            let mut fixture = Fixture::default();
            let first = fixture.def("first");
            let second = fixture.def("second");
            let thunk = fixture.large_returning_thunk();
            let first_value = fixture.build(first);
            let (binder, tail) = if shared {
                // Each alias has one use, but they share the same closure body.
                let second_value = fixture.build(second);
                let body = fixture.force(second_value);
                let hole = fixture.build(Hole);
                let stack = fixture.build(Kont { binder: hole, body });
                let tail = fixture.build(SForce { thunk: first_value, stack });
                let first = fixture.build(first);
                let second = fixture.build(second);
                let binder = fixture.build(Alias(ConsN::from_vec(vec![first, second]).unwrap()));
                (binder, tail)
            } else {
                let binder = fixture.build(first);
                (binder, fixture.force(first_value))
            };
            let root = fixture.build(Let { binder, bindee: thunk, tail });
            let program = fixture.normalize(root);
            assert_eq!(
                program
                    .arena()
                    .inner
                    .values
                    .iter()
                    .filter(|(_, value)| matches!(value, Value::Ext(ValueExt::Closure(_))))
                    .count(),
                usize::from(shared)
            );
            assert_eq!(
                program
                    .arena()
                    .inner
                    .compus
                    .iter()
                    .filter(|(_, node)| matches!(node, Computation::Ext(CompuExt::Force(_))))
                    .count(),
                if shared { 2 } else { 0 }
            );
        }
    }

    #[test]
    fn stack_substitution_keeps_one_continuation_at_an_unknown_branch() {
        let mut fixture = Fixture::default();
        let condition = fixture.def("condition");
        let scrut = fixture.build(condition);
        let arms = (0..2)
            .map(|index| {
                let payload = fixture.build(Hole);
                let binder = fixture.build(Ctor(Fixture::ctor(index), payload));
                let unit = fixture.build(Triv);
                let tail = fixture.ret(unit);
                Matcher { binder, tail }
            })
            .collect();
        let branch = fixture.build(SCoprodMatch { scrut, arms });
        let ambient = fixture.build(StackVar);
        let body = fixture.build(Let { binder: StackVar, bindee: ambient, tail: branch });
        let thunk = fixture.build(Closure { stack: StackVar, body });
        let after = fixture.external(BuiltinValueRole::WriteLine);
        let hole = fixture.build(Hole);
        let stack = fixture.build(Kont { binder: hole, body: after });
        let tail = fixture.build(SForce { thunk, stack });
        let ambient = fixture.build(StackVar);
        let binder = fixture.build(condition);
        let root = fixture.build(Let { binder: Cons(binder, StackVar), bindee: ambient, tail });
        let program = fixture.normalize(root);
        assert_eq!(
            program
                .arena()
                .inner
                .stacks
                .iter()
                .filter(|(_, stack)| matches!(stack, Stack::Ext(StackExt::Kont(_))))
                .count(),
            1
        );
        assert_eq!(
            program
                .arena()
                .inner
                .compus
                .iter()
                .filter(|(_, node)| matches!(node, Computation::ExternCall(_)))
                .count(),
            1
        );
        assert!(
            !program
                .arena()
                .inner
                .values
                .iter()
                .any(|(_, value)| matches!(value, Value::Ext(ValueExt::Closure(_))))
        );
    }

    #[test]
    fn duplicating_unknown_branches_give_each_arm_its_own_delayed_continuation() {
        let mut fixture = Fixture { fragment: SpsFragment::Duplicating, ..Fixture::default() };
        let condition = fixture.def("condition");
        let scrut = fixture.build(condition);
        let arms = (0..2)
            .map(|index| {
                let payload = fixture.build(Hole);
                let binder = fixture.build(Ctor(Fixture::ctor(index), payload));
                let unit = fixture.build(Triv);
                let tail = fixture.ret(unit);
                Matcher { binder, tail }
            })
            .collect();
        let body = fixture.build(SCoprodMatch { scrut, arms });
        let thunk = fixture.build(Closure { stack: StackVar, body });
        let after = fixture.external(BuiltinValueRole::WriteLine);
        let hole = fixture.build(Hole);
        let stack = fixture.build(Kont { binder: hole, body: after });
        let tail = fixture.build(SForce { thunk, stack });
        let ambient = fixture.build(StackVar);
        let binder = fixture.build(condition);
        let root = fixture.build(Let { binder: Cons(binder, StackVar), bindee: ambient, tail });
        let program = fixture.normalize(root);
        let inner = &program.arena().inner;
        // Each arm returns into its own copy of the continuation, which then reduces away.
        assert_eq!(
            inner
                .compus
                .iter()
                .filter(|(_, node)| matches!(node, Computation::ExternCall(_)))
                .count(),
            2
        );
        assert!(
            !inner.stacks.iter().any(|(_, stack)| matches!(stack, Stack::Ext(StackExt::Kont(_))))
        );
        assert!(!inner.compus.iter().any(|(_, node)| matches!(node, Computation::LetStack(_))));
        assert!(
            !inner
                .values
                .iter()
                .any(|(_, value)| matches!(value, Value::Ext(ValueExt::Closure(_))))
        );
    }

    #[test]
    fn full_fragment_reductions_see_through_movable_frame_lets() {
        // let • = arg(()) :: • in { • -> let arg(x) :: • = • in • @ x } ! •
        let mut fixture = Fixture { fragment: SpsFragment::Full, ..Fixture::default() };
        let x = fixture.def("x");
        let returned = fixture.build(x);
        let body = fixture.ret(returned);
        let binder = fixture.build(x);
        let ambient = fixture.build(StackVar);
        let body =
            fixture.build(Let { binder: Cons(binder, StackVar), bindee: ambient, tail: body });
        let thunk = fixture.build(Closure { stack: StackVar, body });
        let call = fixture.force(thunk);
        let argument: ValueId = fixture.build(Triv);
        let ambient = fixture.build(StackVar);
        let bindee: StackId = fixture.build(Cons(argument, ambient));
        let root = fixture.build(Let { binder: StackVar, bindee, tail: call });
        let program = fixture.normalize(root);
        let inner = &program.arena().inner;
        assert!(matches!(inner.compus[&program.root()], Computation::Ext(CompuExt::Ret(_))));
        assert!(!inner.compus.iter().any(|(_, node)| matches!(node, Computation::LetStack(_))));
    }

    #[test]
    fn full_fragment_keeps_a_trapping_frame_named_where_it_was_pushed() {
        // let • = arg(1 / 0) :: • in h ! •
        let mut fixture = Fixture { fragment: SpsFragment::Full, ..Fixture::default() };
        let h = fixture.def("h");
        let thunk = fixture.build(h);
        let call = fixture.force(thunk);
        let argument = fixture.trap("left");
        let ambient = fixture.build(StackVar);
        let bindee = fixture.build(Cons(argument, ambient));
        let tail = fixture.build(Let { binder: StackVar, bindee, tail: call });
        let binder = fixture.build(h);
        let ambient = fixture.build(StackVar);
        let root = fixture.build(Let { binder: Cons(binder, StackVar), bindee: ambient, tail });
        let program = fixture.normalize(root);
        let inner = &program.arena().inner;
        let Computation::LetArg(Let { tail, .. }) = inner.compus[&program.root()] else {
            panic!("the argument pop survives")
        };
        let Computation::LetStack(Let { bindee, tail, .. }) = inner.compus[&tail] else {
            panic!("the trapping frame keeps its stack let")
        };
        assert!(matches!(inner.stacks[&bindee], Stack::Arg(_)));
        let Computation::Ext(CompuExt::Force(SForce { stack, .. })) = inner.compus[&tail] else {
            panic!("call")
        };
        assert!(matches!(inner.stacks[&stack], Stack::Var(_)));
    }

    #[test]
    fn full_fragment_names_a_bare_branch_consumer_above_the_branch() {
        // let • = kont _ -> write_line • in case c | C0(_) -> • @ () | C1(_) -> • @ () end
        let mut fixture = Fixture { fragment: SpsFragment::Full, ..Fixture::default() };
        let condition = fixture.def("condition");
        let scrut = fixture.build(condition);
        let arms = (0..2)
            .map(|index| {
                let payload = fixture.build(Hole);
                let binder = fixture.build(Ctor(Fixture::ctor(index), payload));
                let unit = fixture.build(Triv);
                let tail = fixture.ret(unit);
                Matcher { binder, tail }
            })
            .collect();
        let branch = fixture.build(SCoprodMatch { scrut, arms });
        let after = fixture.external(BuiltinValueRole::WriteLine);
        let hole = fixture.build(Hole);
        let bindee = fixture.build(Kont { binder: hole, body: after });
        let tail = fixture.build(Let { binder: StackVar, bindee, tail: branch });
        let ambient = fixture.build(StackVar);
        let binder = fixture.build(condition);
        let root = fixture.build(Let { binder: Cons(binder, StackVar), bindee: ambient, tail });
        let program = fixture.normalize(root);
        let inner = &program.arena().inner;
        let count = |matches: fn(&Computation) -> bool| {
            inner.compus.iter().filter(|(_, node)| matches(node)).count()
        };
        assert_eq!(
            inner
                .stacks
                .iter()
                .filter(|(_, stack)| matches!(stack, Stack::Ext(StackExt::Kont(_))))
                .count(),
            1
        );
        assert_eq!(count(|node| matches!(node, Computation::LetStack(_))), 1);
        assert_eq!(count(|node| matches!(node, Computation::ExternCall(_))), 1);
    }

    #[test]
    fn known_constructor_selection_preserves_payload_traps() {
        let mut fixture = Fixture::default();
        let payload = fixture.trap("payload");
        let scrut = fixture.build(Ctor(Fixture::ctor(1), payload));
        let arms = (0..2)
            .map(|index| {
                let payload = fixture.build(Hole);
                let binder = fixture.build(Ctor(Fixture::ctor(index), payload));
                let tail = fixture.external(if index == 1 {
                    BuiltinValueRole::WriteStr
                } else {
                    BuiltinValueRole::WriteLine
                });
                Matcher { binder, tail }
            })
            .collect();
        let tail = fixture.build(SCoprodMatch { scrut, arms });
        let bindee = fixture.build(StackVar);
        let root = fixture.build(Let { binder: StackVar, bindee, tail });
        let program = fixture.normalize(root);
        assert!(
            program
                .arena()
                .inner
                .values
                .iter()
                .any(|(_, value)| matches!(value, Value::Primitive(_)))
        );
        assert!(!program.arena().inner.compus.iter().any(|(_, node)| matches!(
            node,
            Computation::CoprodMatch(_) | Computation::LetStack(_)
        )));
        let calls = program
            .arena()
            .inner
            .compus
            .iter()
            .filter_map(|(_, node)| match node {
                | Computation::ExternCall(ExternCall {
                    function: ExternalFunction::Host(name),
                    ..
                }) => Some(*name),
                | _ => None,
            })
            .collect::<Vec<_>>();
        assert_eq!(calls, [HostOp::Builtin(BuiltinValueRole::WriteStr)]);
    }

    #[test]
    fn known_constructor_aliases_keep_the_match_that_extracts_the_payload() {
        let mut fixture = Fixture::default();
        let stored = fixture.def("stored");
        let alias = fixture.def("alias");
        let scrut = fixture.build(alias);
        let arms = (0..2)
            .map(|index| {
                let payload = fixture.def("payload");
                let value = fixture.build(payload);
                let tail = fixture.ret(value);
                let payload = fixture.build(payload);
                let binder = fixture.build(Ctor(Fixture::ctor(index), payload));
                Matcher { binder, tail }
            })
            .collect();
        let tail = fixture.build(SCoprodMatch { scrut, arms });
        let bindee = fixture.build(StackVar);
        let tail = fixture.build(Let { binder: StackVar, bindee, tail });
        let binder: VPatId = fixture.build(alias);
        let bindee: ValueId = fixture.build(stored);
        let tail = fixture.build(Let { binder, bindee, tail });
        let payload = fixture.trap("payload");
        let bindee = fixture.build(Ctor(Fixture::ctor(1), payload));
        let binder: VPatId = fixture.build(stored);
        let root = fixture.build(Let { binder, bindee, tail });

        let program = fixture.normalize(root);
        let arena = &program.arena().inner;
        let branches = arena
            .compus
            .iter()
            .filter_map(|(_, node)| match node {
                | Computation::CoprodMatch(branch) => Some(branch),
                | _ => None,
            })
            .collect::<Vec<_>>();
        let [branch] = branches.as_slice() else {
            panic!("a known tag does not expose the payload stored in a variable")
        };
        assert_eq!(branch.arms.len(), 2, "retain the complete constructor table");
        assert!(arena.compus.iter().all(|(_, node)| match node {
            | Computation::LetValue(Let { binder, .. }) => {
                !matches!(arena.vpats[binder], ValuePattern::Ctor(_))
            }
            | _ => true,
        }));
        assert_eq!(
            arena.values.iter().filter(|(_, value)| matches!(value, Value::Primitive(_))).count(),
            1,
            "extracting a shared payload must not duplicate its evaluation"
        );
    }

    #[test]
    fn tag_beta_consumes_the_selected_tag_and_argument_frames() {
        for known in [false, true] {
            let mut fixture = Fixture::default();
            let tag = DtorIdx { idx: 0, name: DtorName::new("selected") };
            let argument = fixture.def("argument");
            let returned = fixture.build(argument);
            let tail = fixture.ret(returned);
            let binder = fixture.build(argument);
            let ambient = fixture.build(StackVar);
            let body = fixture.build(Let { binder: Cons(binder, StackVar), bindee: ambient, tail });
            let arms = vec![CoMatcher { dtor: Cons(tag.clone(), StackVar), tail: body }];
            let ambient = fixture.build(StackVar);
            let scrut = if known {
                let value: ValueId = fixture.build(Triv);
                let rest: StackId = fixture.build(Cons(value, ambient));
                fixture.build(Cons(tag, rest))
            } else {
                ambient
            };
            let root = fixture.build(SCoMatch { scrut, arms });
            let program = fixture.normalize(root);
            assert_eq!(
                matches!(
                    program.arena().inner.compus[&program.root()],
                    Computation::Ext(CompuExt::Ret(_))
                ),
                known
            );
            assert_eq!(
                matches!(program.arena().inner.compus[&program.root()], Computation::CoCase(_)),
                !known
            );
        }
    }

    #[test]
    fn forwarding_thunks_and_continuations_reduce_without_entering_unknown_code() {
        for returned in [false, true] {
            let mut fixture = Fixture::default();
            let function = fixture.def("function");
            let value = fixture.build(function);
            let body = fixture.force(value);
            let thunk = fixture.build(Closure { stack: StackVar, body });
            let tail = if returned {
                fixture.ret(thunk)
            } else {
                let result = fixture.def("result");
                let value = fixture.build(result);
                let body = fixture.ret(value);
                let binder = fixture.build(result);
                let stack = fixture.build(Kont { binder, body });
                fixture.build(SForce { thunk, stack })
            };
            let binder = fixture.build(function);
            let ambient = fixture.build(StackVar);
            let root = fixture.build(Let { binder: Cons(binder, StackVar), bindee: ambient, tail });
            let program = fixture.normalize(root);
            assert!(
                !program
                    .arena()
                    .inner
                    .values
                    .iter()
                    .any(|(_, value)| matches!(value, Value::Ext(ValueExt::Closure(_))))
            );
            assert!(
                !program
                    .arena()
                    .inner
                    .stacks
                    .iter()
                    .any(|(_, stack)| matches!(stack, Stack::Ext(StackExt::Kont(_))))
            );
            assert_eq!(
                program
                    .arena()
                    .inner
                    .compus
                    .iter()
                    .filter(|(_, node)| matches!(node, Computation::Ext(CompuExt::Force(_))))
                    .count(),
                usize::from(!returned)
            );
        }
    }

    #[test]
    fn stack_reductions_do_not_delay_traps_past_effects() {
        enum Consumer {
            Closure,
            Argument,
            Destructor,
            Branch,
        }
        for consumer in
            [Consumer::Closure, Consumer::Argument, Consumer::Destructor, Consumer::Branch]
        {
            let mut fixture = Fixture::default();
            let value = fixture.trap("argument");
            let ambient = fixture.build(StackVar);
            let rest: StackId = fixture.build(Cons(value, ambient));
            let body = fixture.effect_before_popping_argument();
            let root = match consumer {
                | Consumer::Closure => {
                    let thunk = fixture.build(Closure { stack: StackVar, body });
                    fixture.build(SForce { thunk, stack: rest })
                }
                | Consumer::Argument => {
                    let value: ValueId = fixture.build(Triv);
                    let bindee = fixture.build(Cons(value, rest));
                    let binder = fixture.build(Hole);
                    fixture.build(Let { binder: Cons(binder, StackVar), bindee, tail: body })
                }
                | Consumer::Destructor => {
                    let tag = DtorIdx { idx: 0, name: DtorName::new("run") };
                    let scrut = fixture.build(Cons(tag.clone(), rest));
                    let arms = vec![CoMatcher { dtor: Cons(tag, StackVar), tail: body }];
                    fixture.build(SCoMatch { scrut, arms })
                }
                | Consumer::Branch => {
                    let value = fixture.build(Triv);
                    let scrut = fixture.build(Ctor(Fixture::ctor(0), value));
                    let hole = fixture.build(Hole);
                    let binder = fixture.build(Ctor(Fixture::ctor(0), hole));
                    let tail = fixture
                        .build(SCoprodMatch { scrut, arms: vec![Matcher { binder, tail: body }] });
                    fixture.build(Let { binder: StackVar, bindee: rest, tail })
                }
            };
            let program = fixture.normalize(root);
            let node = &program.arena().inner.compus[&program.root()];
            assert!(match consumer {
                | Consumer::Closure => matches!(node, Computation::Ext(CompuExt::Force(_))),
                | Consumer::Argument => matches!(node, Computation::LetArg(_)),
                | Consumer::Destructor => matches!(node, Computation::CoCase(_)),
                | Consumer::Branch => matches!(node, Computation::LetStack(_)),
            });
            assert_eq!(
                program
                    .arena()
                    .inner
                    .values
                    .iter()
                    .filter(|(_, value)| matches!(value, Value::Primitive(_)))
                    .count(),
                1
            );
        }
    }

    /// Reachable procedure bindings and calls of a normalized program.
    fn procedure_forms(program: &SpsProgram) -> (usize, usize) {
        use crate::high::traverse::{Edge, Node, Occurrence, Traversal, Visitor};
        #[derive(Default)]
        struct Forms(usize, usize);
        impl Visitor<Sps> for Forms {
            fn enter(&mut self, node: Node<'_>, _: Edge, _: Occurrence) {
                match node {
                    | Node::Computation(_, Computation::Ext(CompuExt::LetProc(_))) => self.0 += 1,
                    | Node::Computation(_, Computation::Ext(CompuExt::CallProc(_))) => self.1 += 1,
                    | _ => {}
                }
            }
        }
        let mut forms = Forms::default();
        Traversal { arena: &program.arena().inner }.run(program.root().into(), &mut forms);
        (forms.0, forms.1)
    }

    impl Fixture {
        /// `letproc p • = (let arg(x) :: • = • in • @ x) in` the computation that `tail` builds.
        fn identity_procedure(
            &mut self, tail: impl FnOnce(&mut Self, DefId) -> CompuId,
        ) -> CompuId {
            let procedure = self.def("p");
            let x = self.def("x");
            let returned = self.build(x);
            let body = self.ret(returned);
            let binder = self.build(x);
            let ambient = self.build(StackVar);
            let body =
                self.build(Let { binder: Cons(binder, StackVar), bindee: ambient, tail: body });
            let tail = tail(self, procedure);
            self.build(LetProc { procedure, recursive: false, stack: StackVar, body, tail })
        }

        /// `p ! arg(()) :: stack`
        fn call_procedure(&mut self, procedure: DefId, stack: StackId) -> CompuId {
            let argument: ValueId = self.build(Triv);
            let stack = self.build(Cons(argument, stack));
            self.build(CallProc { procedure, stack })
        }

        /// Full SPS names the argument frame in `let • = arg(()) :: • in p ! •`.
        fn call_procedure_named(&mut self, procedure: DefId) -> CompuId {
            let ambient = self.build(StackVar);
            let call = self.build(CallProc { procedure, stack: ambient });
            let argument: ValueId = self.build(Triv);
            let ambient = self.build(StackVar);
            let frame: StackId = self.build(Cons(argument, ambient));
            self.build(Let { binder: StackVar, bindee: frame, tail: call })
        }
    }

    #[test]
    fn a_procedure_called_once_moves_to_its_call() {
        let mut fixture = Fixture::default();
        let root = fixture.identity_procedure(|fixture, procedure| {
            let ambient = fixture.build(StackVar);
            fixture.call_procedure(procedure, ambient)
        });
        let program = fixture.normalize(root);
        assert!(matches!(
            program.arena().inner.compus[&program.root()],
            Computation::Ext(CompuExt::Ret(_))
        ));
        assert_eq!(procedure_forms(&program), (0, 0));
    }

    #[test]
    fn normalization_after_specialization_counts_only_live_uses_and_calls() {
        use crate::high::specialize::Specializer;

        // Specializing a forwarding wrapper copies the recursive body. Only the new
        // body can call the identity procedure or read the captured literal.
        for uses in [1, 2] {
            let mut f = Fixture::default();
            let captured = f.def("captured");
            let tail = f.identity_procedure(|f, identity| {
                let outer = f.def("outer");
                let inner = f.def("inner");
                let stack = f.build(StackVar);
                let recur = f.build(CallProc { procedure: inner, stack });
                let again = DtorIdx { idx: 0, name: DtorName::new("again") };
                let mut arms = vec![CoMatcher { dtor: Cons(again, StackVar), tail: recur }];
                for name in ["get", "also"].into_iter().take(uses) {
                    let value: ValueId = f.build(captured);
                    let rest = f.build(StackVar);
                    let stack = f.build(Cons(value, rest));
                    let tail = f.build(CallProc { procedure: identity, stack });
                    let tag = DtorIdx { idx: arms.len(), name: DtorName::new(name) };
                    arms.push(CoMatcher { dtor: Cons(tag, StackVar), tail });
                }
                let scrut = f.build(StackVar);
                let body = f.build(SCoMatch { scrut, arms });
                let stack = f.build(StackVar);
                let tail = f.build(CallProc { procedure: inner, stack });
                let body = f.build(LetProc {
                    procedure: inner,
                    recursive: true,
                    stack: StackVar,
                    body,
                    tail,
                });
                let stack = f.build(StackVar);
                let tail = f.build(CallProc { procedure: outer, stack });
                f.build(LetProc { procedure: outer, recursive: false, stack: StackVar, body, tail })
            });
            let binder = f.build(captured);
            let bindee = f.build(Literal::Integer(IntegerLiteral::Int(42)));
            let root = f.build(LetValue { binder, bindee, tail });
            let input =
                FragmentProgram::try_new(SpsProgram::new(f.arena, root), f.fragment).unwrap();
            let specialized = Specializer.run_infallible(input);
            // The forwarding wrapper is gone. The recursive procedure still has its
            // entry call and self-call, and each getter calls the identity procedure.
            assert_eq!(procedure_forms(specialized.as_program()), (2, 2 + uses));
            let normalized = Normalizer.run_infallible(specialized).into_program();
            let arena = &normalized.arena().inner;
            if uses == 1 {
                assert_eq!(procedure_forms(&normalized), (1, 2));
                let Computation::Ext(CompuExt::LetProc(proc)) = &arena.compus[normalized.root()]
                else {
                    panic!("only the recursive procedure should remain")
                };
                let Computation::CoCase(case) = &arena.compus[proc.body] else { unreachable!() };
                let Computation::Ext(CompuExt::Ret(ret)) = &arena.compus[case.arms[1].tail] else {
                    panic!("the getter should return directly")
                };
                assert!(matches!(
                    arena.values[ret.value],
                    Value::Literal(Literal::Integer(IntegerLiteral::Int(42)))
                ));
            } else {
                assert_eq!(procedure_forms(&normalized), (2, 4));
                assert!(matches!(arena.compus[normalized.root()], Computation::LetValue(_)));
            }
        }
    }

    #[test]
    fn a_procedure_stays_bound_while_calls_share_it_and_disappears_without_calls() {
        // letproc p • = … in p ! arg(()) :: (kont _ -> p ! arg(()) :: •)
        let mut fixture = Fixture::default();
        let root = fixture.identity_procedure(|fixture, procedure| {
            let ambient = fixture.build(StackVar);
            let resumed = fixture.call_procedure(procedure, ambient);
            let binder = fixture.build(Hole);
            let kont = fixture.build(Kont { binder, body: resumed });
            fixture.call_procedure(procedure, kont)
        });
        let program = fixture.normalize(root);
        assert_eq!(procedure_forms(&program), (1, 2));

        let mut fixture = Fixture::default();
        let root = fixture.identity_procedure(|fixture, _| {
            let value = fixture.build(Triv);
            fixture.ret(value)
        });
        let program = fixture.normalize(root);
        assert!(matches!(
            program.arena().inner.compus[&program.root()],
            Computation::Ext(CompuExt::Ret(_))
        ));
        assert_eq!(procedure_forms(&program), (0, 0));
    }

    #[test]
    fn full_fragment_names_the_frames_a_procedure_call_receives() {
        // letproc p • = … in
        // let • = (kont _ -> let • = arg(()) :: • in p ! •) in let • = arg(()) :: • in p ! •
        let mut fixture = Fixture { fragment: SpsFragment::Full, ..Fixture::default() };
        let root = fixture.identity_procedure(|fixture, procedure| {
            let resumed = fixture.call_procedure_named(procedure);
            let binder = fixture.build(Hole);
            let kont = fixture.build(Kont { binder, body: resumed });
            let tail = fixture.call_procedure_named(procedure);
            fixture.build(Let { binder: StackVar, bindee: kont, tail })
        });
        let program = fixture.normalize(root);
        assert_eq!(procedure_forms(&program), (1, 2));
    }

    #[test]
    fn packed_closure_variable_retains_alias_for_projection_and_localizes() {
        use crate::high::localize::Localizer;

        let mut fixture = Fixture::default();
        let f = fixture.def("f");
        let a = fixture.def("a");
        let b = fixture.def("b");
        let p = fixture.def("p");
        let closure = fixture.large_returning_thunk();

        // `(f, ())` packs `f` despite `f` only appearing once in `values`.
        let f_var: ValueId = fixture.build(f);
        let unit: ValueId = fixture.build(Triv);
        let packed = fixture.build(VCons::new(vec![f_var, unit]));

        // Match `(f, ())` into `a`, then re-match `(f, ())` via `p` or bind `(a, _)` twice:
        // pack `(f, ())` as `p`, then project `let (a, _) = p in let (b, _) = p in ...`
        let p_pat = fixture.build(p);
        let p_val_1: ValueId = fixture.build(p);
        let p_val_2: ValueId = fixture.build(p);
        let a_pat = fixture.build(a);
        let hole_1 = fixture.build(Hole);
        let pat_1 = fixture.build(VCons::new(vec![a_pat, hole_1]));
        let b_pat = fixture.build(b);
        let hole_2 = fixture.build(Hole);
        let pat_2 = fixture.build(VCons::new(vec![b_pat, hole_2]));

        // `b ! •` inside continuation of `a ! kont _ -> b ! •`.
        let b_val: ValueId = fixture.build(b);
        let second_call = fixture.force(b_val);
        let hole_k = fixture.build(Hole);
        let kont = fixture.build(Kont { binder: hole_k, body: second_call });
        let a_val: ValueId = fixture.build(a);
        let first_call = fixture.build(SForce { thunk: a_val, stack: kont });

        let inner_match =
            fixture.build(SProductMatch { scrut: p_val_2, binder: pat_2, body: first_call });
        let outer_match =
            fixture.build(SProductMatch { scrut: p_val_1, binder: pat_1, body: inner_match });
        let bind_p = fixture.build(Let { binder: p_pat, bindee: packed, tail: outer_match });
        let f_pat = fixture.build(f);
        let root = fixture.build(Let { binder: f_pat, bindee: closure, tail: bind_p });

        let normalized = fixture.normalize(root);
        let norm_inner = &normalized.arena().inner;
        assert!(
            !norm_inner.values.iter().any(|(_, value)| matches!(value, Value::VCons(_))),
            "packing and projecting `f` must be eliminated"
        );
        assert!(
            !norm_inner
                .compus
                .iter()
                .any(|(_, compu)| matches!(compu, Computation::ProductMatch(_))),
            "product projections must disappear"
        );
        assert_eq!(
            norm_inner
                .values
                .iter()
                .filter(|(_, value)| matches!(value, Value::Ext(ValueExt::Closure(_))))
                .count(),
            1,
            "`f`'s closure must be kept once rather than duplicated"
        );

        let fragment = FragmentProgram::try_new(normalized, SpsFragment::BranchJoin).unwrap();
        let localized = Localizer.run(fragment).unwrap().into_program();
        assert_eq!(procedure_forms(&localized), (1, 2));
    }

    #[test]
    fn coprod_match_folds_known_constructor_alias_without_duplicating_literals() {
        // Known `+Some(y)` matches and folds `+Some(z) => ...` when `y` is an unknown alias:
        // let x = +Some(y) in match x | +None() => () | +Some(z) => • @ z
        let mut fixture = Fixture::default();
        let y = fixture.def("y");
        let z = fixture.def("z");
        let some = Fixture::ctor(1);
        let none = Fixture::ctor(0);

        let y_val: ValueId = fixture.build(y);
        let packed: ValueId = fixture.build(Ctor(some.clone(), y_val));
        let x = fixture.def("x");
        let x_pat: VPatId = fixture.build(x);
        let x_val: ValueId = fixture.build(x);

        let none_triv: VPatId = fixture.build(Triv);
        let none_pat: VPatId = fixture.build(Ctor(none, none_triv));
        let unit: ValueId = fixture.build(Triv);
        let none_tail = fixture.ret(unit);
        let z_pat: VPatId = fixture.build(z);
        let some_pat: VPatId = fixture.build(Ctor(some, z_pat));
        let z_val: ValueId = fixture.build(z);
        let some_tail = fixture.ret(z_val);
        let match_x = fixture.build(SCoprodMatch {
            scrut: x_val,
            arms: vec![
                Matcher { binder: none_pat, tail: none_tail },
                Matcher { binder: some_pat, tail: some_tail },
            ],
        });
        let ambient: StackId = fixture.build(StackVar);
        let guarded = fixture.build(Let { binder: StackVar, bindee: ambient, tail: match_x });
        let bind_x: CompuId = fixture.build(Let { binder: x_pat, bindee: packed, tail: guarded });
        let y_pat: VPatId = fixture.build(y);
        let ambient_y: StackId = fixture.build(StackVar);
        let root: CompuId =
            fixture.build(Let { binder: Cons(y_pat, StackVar), bindee: ambient_y, tail: bind_x });

        let normalized = fixture.normalize(root);
        let inner = &normalized.arena().inner;
        assert!(
            !inner.compus.iter().any(|(_, c)| matches!(c, Computation::CoprodMatch(_))),
            "match on known constructor alias `+Some(y)` must fold"
        );
        assert!(
            !inner.values.iter().any(|(_, v)| matches!(v, Value::Ctor(_))),
            "dead `+Some(y)` allocation must be pruned"
        );

        // Negative case: if the payload literal in `+Some(99)` is bound to `z` used twice,
        // the match stays instead of duplicating the literal across uses.
        let mut fixture = Fixture::default();
        let z = fixture.def("z");
        let some = Fixture::ctor(1);
        let lit: ValueId = fixture.build(Literal::Integer(IntegerLiteral::Int(99)));
        let packed: ValueId = fixture.build(Ctor(some.clone(), lit));
        let x = fixture.def("x");
        let x_pat: VPatId = fixture.build(x);
        let x_val: ValueId = fixture.build(x);
        let z_pat: VPatId = fixture.build(z);
        let some_pat: VPatId = fixture.build(Ctor(some, z_pat));
        let z1: ValueId = fixture.build(z);
        let z2: ValueId = fixture.build(z);
        let pair: ValueId = fixture.build(VCons::new(vec![z1, z2]));
        let some_tail = fixture.ret(pair);
        let match_x = fixture.build(SCoprodMatch {
            scrut: x_val,
            arms: vec![Matcher { binder: some_pat, tail: some_tail }],
        });
        let ambient: StackId = fixture.build(StackVar);
        let guarded = fixture.build(Let { binder: StackVar, bindee: ambient, tail: match_x });
        let root: CompuId = fixture.build(Let { binder: x_pat, bindee: packed, tail: guarded });

        let normalized = fixture.normalize(root);
        let inner = &normalized.arena().inner;
        assert!(
            inner.compus.iter().any(|(_, c)| matches!(c, Computation::CoprodMatch(_))),
            "multi-use literal binding must preserve match instead of duplicating literal"
        );
    }

    fn assert_unique_binders(program: &SpsProgram) {
        use crate::high::traverse::{Edge, Node, Occurrence, Traversal, Visitor};
        use std::collections::HashSet;

        #[derive(Default)]
        struct UniqueBinders {
            seen: HashSet<DefId>,
        }

        impl Visitor<Sps> for UniqueBinders {
            fn enter(&mut self, node: Node<'_>, _: Edge, occurrence: Occurrence) {
                if occurrence != Occurrence::First {
                    return;
                }
                match node {
                    | Node::Pattern(_, ValuePattern::Var(def)) => {
                        assert!(self.seen.insert(*def), "duplicate pattern binder {def:?}");
                    }
                    | Node::Computation(_, Computation::Ext(CompuExt::Fix(SFix { param, .. }))) => {
                        assert!(self.seen.insert(*param), "duplicate fix binder {param:?}");
                    }
                    | Node::Computation(
                        _,
                        Computation::Ext(CompuExt::LetProc(LetProc { procedure, .. })),
                    ) => {
                        assert!(
                            self.seen.insert(*procedure),
                            "duplicate procedure binder {procedure:?}"
                        );
                    }
                    | _ => {}
                }
            }
        }

        let mut checker = UniqueBinders::default();
        Traversal { arena: &program.arena().inner }.run(program.root().into(), &mut checker);
    }

    #[test]
    fn small_multi_use_closure_inlines_with_unique_freshened_binders_across_fragments() {
        use crate::SpsLowConverter;

        for fragment in [SpsFragment::BranchJoin, SpsFragment::Duplicating, SpsFragment::Full] {
            let mut fixture = Fixture { fragment, ..Fixture::default() };
            // Small helper mirroring `height`:
            // `let h = { • -> let arg(t) = • in case t | C0() -> • @ 0 | C1(x) -> • @ x }`
            let h = fixture.def("height");
            let t = fixture.def("t");
            let x = fixture.def("x");
            let arg_a = fixture.def("arg_a");
            let arg_b = fixture.def("arg_b");
            let r1 = fixture.def("r1");

            let zero = fixture.build(Literal::Integer(IntegerLiteral::Int(0)));
            let arm0_tail = fixture.ret(zero);
            let triv_pat = fixture.build(Triv);
            let arm0_pat = fixture.build(Ctor(Fixture::ctor(0), triv_pat));
            let x_val = fixture.build(x);
            let arm1_tail = fixture.ret(x_val);
            let x_pat = fixture.build(x);
            let arm1_pat = fixture.build(Ctor(Fixture::ctor(1), x_pat));
            let t_val = fixture.build(t);
            let mut body = fixture.build(SCoprodMatch {
                scrut: t_val,
                arms: vec![
                    Matcher { binder: arm0_pat, tail: arm0_tail },
                    Matcher { binder: arm1_pat, tail: arm1_tail },
                ],
            });
            if fragment == SpsFragment::BranchJoin {
                let guard = fixture.build(StackVar);
                body = fixture.build(Let { binder: StackVar, bindee: guard, tail: body });
            }
            let t_pat = fixture.build(t);
            let ambient = fixture.build(StackVar);
            let body =
                fixture.build(Let { binder: Cons(t_pat, StackVar), bindee: ambient, tail: body });
            let closure = fixture.build(Closure { stack: StackVar, body });

            // Call `h` twice: `do r1 <- h ! arg_a; h ! arg_b` (keeping `r1` live across call 2).
            let r1_val = fixture.build(r1);
            let r2 = fixture.def("r2");
            let r2_val = fixture.build(r2);
            let pair = fixture.build(VCons::new(vec![r1_val, r2_val]));
            let done = fixture.ret(pair);
            let r2_pat = fixture.build(r2);
            let kont2 = fixture.build(Kont { binder: r2_pat, body: done });
            let arg_b_val: ValueId = fixture.build(arg_b);
            let h2: ValueId = fixture.build(h);
            let call2 = if fragment == SpsFragment::Full {
                let amb = fixture.build(StackVar);
                let c = fixture.build(SForce { thunk: h2, stack: amb });
                let amb = fixture.build(StackVar);
                let frame: StackId = fixture.build(Cons(arg_b_val, amb));
                let c = fixture.build(Let { binder: StackVar, bindee: frame, tail: c });
                fixture.build(Let { binder: StackVar, bindee: kont2, tail: c })
            } else {
                let stack = fixture.build(Cons(arg_b_val, kont2));
                fixture.build(SForce { thunk: h2, stack })
            };
            let r1_pat = fixture.build(r1);
            let kont1 = fixture.build(Kont { binder: r1_pat, body: call2 });
            let arg_a_val: ValueId = fixture.build(arg_a);
            let h1: ValueId = fixture.build(h);
            let call1 = if fragment == SpsFragment::Full {
                let amb = fixture.build(StackVar);
                let c = fixture.build(SForce { thunk: h1, stack: amb });
                let amb = fixture.build(StackVar);
                let frame: StackId = fixture.build(Cons(arg_a_val, amb));
                let c = fixture.build(Let { binder: StackVar, bindee: frame, tail: c });
                fixture.build(Let { binder: StackVar, bindee: kont1, tail: c })
            } else {
                let stack = fixture.build(Cons(arg_a_val, kont1));
                fixture.build(SForce { thunk: h1, stack })
            };
            let h_pat = fixture.build(h);
            let tail = fixture.build(Let { binder: h_pat, bindee: closure, tail: call1 });
            let arg_b_pat = fixture.build(arg_b);
            let amb = fixture.build(StackVar);
            let tail = fixture.build(Let { binder: Cons(arg_b_pat, StackVar), bindee: amb, tail });
            let arg_a_pat = fixture.build(arg_a);
            let amb = fixture.build(StackVar);
            let root = fixture.build(Let { binder: Cons(arg_a_pat, StackVar), bindee: amb, tail });

            let normalized = fixture.normalize(root);
            assert_unique_binders(&normalized);
            let inner = &normalized.arena().inner;
            assert!(
                !inner.values.iter().any(|(_, v)| matches!(v, Value::Ext(ValueExt::Closure(_)))),
                "small shared closure must inline and prune its binding under {fragment:?}"
            );
            assert!(
                !inner
                    .compus
                    .iter()
                    .any(|(_, c)| matches!(c, Computation::Ext(CompuExt::Force(_)))),
                "all force sites must inline under {fragment:?}"
            );
            // Under Duplicating, the first call's continuation (containing the second call) is
            // duplicated across both arms of the first match, expanding `h` three times with
            // distinct freshened binders.
            let expected_matches = if fragment == SpsFragment::Duplicating { 3 } else { 2 };
            assert_eq!(
                inner
                    .compus
                    .iter()
                    .filter(|(_, c)| matches!(c, Computation::CoprodMatch(_)))
                    .count(),
                expected_matches,
                "every reachable force site must expand the match body under {fragment:?}"
            );
            let program = FragmentProgram::try_new(normalized, fragment).unwrap();
            SpsLowConverter.run(program).unwrap();
        }
    }

    #[test]
    fn small_multi_use_comatch_inlines_at_known_tags_and_keeps_binding_when_escaping() {
        let tag_id = DtorIdx { idx: 0, name: DtorName::new("id") };
        let tag_const = DtorIdx { idx: 1, name: DtorName::new("const") };

        for escaping in [false, true] {
            let mut fixture = Fixture::default();
            let dict = fixture.def("dict");
            let v1 = fixture.def("v1");
            let v2 = fixture.def("v2");
            let input = fixture.def("input");

            // `.id => fn v1 => ret v1`, `.const => fn v2 => ret 42`
            let v1_val = fixture.build(v1);
            let id_ret = fixture.ret(v1_val);
            let v1_pat = fixture.build(v1);
            let amb = fixture.build(StackVar);
            let id_arm =
                fixture.build(Let { binder: Cons(v1_pat, StackVar), bindee: amb, tail: id_ret });

            let forty_two = fixture.build(Literal::Integer(IntegerLiteral::Int(42)));
            let const_ret = fixture.ret(forty_two);
            let v2_pat = fixture.build(v2);
            let amb = fixture.build(StackVar);
            let const_arm =
                fixture.build(Let { binder: Cons(v2_pat, StackVar), bindee: amb, tail: const_ret });

            let scrut = fixture.build(StackVar);
            let cocase = fixture.build(SCoMatch {
                scrut,
                arms: vec![
                    CoMatcher { dtor: Cons(tag_id.clone(), StackVar), tail: id_arm },
                    CoMatcher { dtor: Cons(tag_const.clone(), StackVar), tail: const_arm },
                ],
            });
            let dict_closure = fixture.build(Closure { stack: StackVar, body: cocase });

            // Site 1: `dict ! .id :: arg(input) :: kont x -> Site 2`
            let x = fixture.def("x");
            let y = fixture.def("y");
            let x_val = fixture.build(x);
            let y_val = fixture.build(y);
            let final_val = if escaping {
                let d_escape = fixture.build(dict);
                fixture.build(VCons::new(vec![x_val, y_val, d_escape]))
            } else {
                fixture.build(VCons::new(vec![x_val, y_val]))
            };
            let done = fixture.ret(final_val);
            let y_pat = fixture.build(y);
            let kont2 = fixture.build(Kont { binder: y_pat, body: done });
            let x_arg: ValueId = fixture.build(x);
            let stack2: StackId = fixture.build(Cons(x_arg, kont2));
            let stack2 = fixture.build(Cons(tag_const.clone(), stack2));
            let d2: ValueId = fixture.build(dict);
            let call2 = fixture.build(SForce { thunk: d2, stack: stack2 });

            let x_pat = fixture.build(x);
            let kont1 = fixture.build(Kont { binder: x_pat, body: call2 });
            let in_arg: ValueId = fixture.build(input);
            let stack1: StackId = fixture.build(Cons(in_arg, kont1));
            let stack1 = fixture.build(Cons(tag_id.clone(), stack1));
            let d1: ValueId = fixture.build(dict);
            let call1 = fixture.build(SForce { thunk: d1, stack: stack1 });

            let dict_pat = fixture.build(dict);
            let tail = fixture.build(Let { binder: dict_pat, bindee: dict_closure, tail: call1 });
            let in_pat = fixture.build(input);
            let amb = fixture.build(StackVar);
            let root = fixture.build(Let { binder: Cons(in_pat, StackVar), bindee: amb, tail });

            let normalized = fixture.normalize(root);
            assert_unique_binders(&normalized);
            let inner = &normalized.arena().inner;
            assert!(
                !inner
                    .compus
                    .iter()
                    .any(|(_, c)| matches!(c, Computation::Ext(CompuExt::Force(_))))
            );
            assert_eq!(
                inner.compus.iter().filter(|(_, c)| matches!(c, Computation::CoCase(_))).count(),
                usize::from(escaping),
                "comatch binding survives only when escaping as a value"
            );
        }
    }

    /// What a wrapper runs, and nothing else mentions.
    #[derive(Clone, Copy)]
    enum Helper {
        Closure,
        Procedure,
        /// A closure in the product payload of a constructor.
        Payload,
    }

    impl Helper {
        /// One call copies the wrapper, which also stays as a value. The copy keeps the binding of
        /// the helper, while the body of the helper moves into the wrapper that stays.
        ///
        /// ```text
        /// let helper = { • -> let arg(a) :: • = • in let arg(b) :: • = • in … • @ (a, b) } in
        /// let wrap = { • -> let arg(x) :: • = • in helper ! arg(x) :: • } in
        /// wrap ! arg(()) :: arg(()) :: (kont r -> • @ (r, wrap))
        /// ```
        fn run_by_a_copy_and_the_original(self) -> SpsProgram {
            let mut f = Fixture::default();
            let [helper, field, wrap, a, b, x, r] =
                ["helper", "field", "wrap", "a", "b", "x", "r"].map(|name| f.def(name));

            // Too large to copy. The wrapper passes only the first argument, so the helper still
            // binds the second one after it moves there.
            let returned = [f.build(a), f.build(b)];
            let returned = f.build(VCons::new(returned.to_vec()));
            let mut body = f.ret(returned);
            for _ in 0..=inline::MAX_INLINE_COST {
                let binder: VPatId = f.build(Hole);
                let bindee: ValueId = f.build(Triv);
                body = f.build(Let { binder, bindee, tail: body });
            }
            for parameter in [b, a] {
                let binder = f.build(parameter);
                let bindee = f.build(StackVar);
                body = f.build(Let { binder: Cons(binder, StackVar), bindee, tail: body });
            }

            let argument: ValueId = f.build(x);
            let rest = f.build(StackVar);
            let stack = f.build(Cons(argument, rest));
            let tail = match self {
                | Self::Closure => {
                    let thunk = f.build(helper);
                    f.build(SForce { thunk, stack })
                }
                | Self::Procedure => f.build(CallProc { procedure: helper, stack }),
                | Self::Payload => {
                    // case helper | C0(field, _) -> field ! arg(x) :: •
                    let thunk = f.build(field);
                    let tail = f.build(SForce { thunk, stack });
                    let field: VPatId = f.build(field);
                    let rest: VPatId = f.build(Hole);
                    let fields = f.build(VCons::new(vec![field, rest]));
                    let binder = f.build(Ctor(Fixture::ctor(0), fields));
                    let scrut = f.build(helper);
                    let arms = vec![Matcher { binder, tail }];
                    let tail = f.build(SCoprodMatch { scrut, arms });
                    let bindee = f.build(StackVar);
                    f.build(Let { binder: StackVar, bindee, tail })
                }
            };
            let binder = f.build(x);
            let bindee = f.build(StackVar);
            let run = f.build(Let { binder: Cons(binder, StackVar), bindee, tail });
            let wrapper = f.build(Closure { stack: StackVar, body: run });

            let result: ValueId = f.build(r);
            let escaping: ValueId = f.build(wrap);
            let pair = f.build(VCons::new(vec![result, escaping]));
            let done = f.ret(pair);
            let binder = f.build(r);
            let kont: StackId = f.build(Kont { binder, body: done });
            let stack = [Triv, Triv].into_iter().fold(kont, |rest, unit| {
                let argument: ValueId = f.build(unit);
                f.build(Cons(argument, rest))
            });
            let thunk = f.build(wrap);
            let call = f.build(SForce { thunk, stack });
            let binder = f.build(wrap);
            let tail = f.build(Let { binder, bindee: wrapper, tail: call });

            let root = match self {
                | Self::Closure => {
                    let binder = f.build(helper);
                    let bindee = f.build(Closure { stack: StackVar, body });
                    f.build(Let { binder, bindee, tail })
                }
                | Self::Procedure => f.build(LetProc {
                    procedure: helper,
                    recursive: false,
                    stack: StackVar,
                    body,
                    tail,
                }),
                | Self::Payload => {
                    let closure: ValueId = f.build(Closure { stack: StackVar, body });
                    let unit: ValueId = f.build(Triv);
                    let fields = f.build(VCons::new(vec![closure, unit]));
                    let binder = f.build(helper);
                    let bindee = f.build(Ctor(Fixture::ctor(0), fields));
                    f.build(Let { binder, bindee, tail })
                }
            };
            f.normalize(root)
        }
    }

    #[test]
    fn a_closure_that_copies_still_call_moves_under_fresh_names() {
        assert_unique_binders(&Helper::Closure.run_by_a_copy_and_the_original());
    }

    #[test]
    fn a_procedure_that_copies_still_call_moves_under_fresh_names() {
        assert_unique_binders(&Helper::Procedure.run_by_a_copy_and_the_original());
    }

    #[test]
    fn a_payload_that_copies_still_match_moves_under_fresh_names() {
        assert_unique_binders(&Helper::Payload.run_by_a_copy_and_the_original());
    }

    #[test]
    fn recursive_closures_and_captured_exclusive_large_closures_are_never_duplicated() {
        // Negative 1: small closure wrapping an `SFix` must never multi-use inline.
        let mut fixture = Fixture::default();
        let f = fixture.def("f");
        let loop_def = fixture.def("loop");
        let loop_val = fixture.build(loop_def);
        let self_call = fixture.force(loop_val);
        let amb = fixture.build(StackVar);
        let fix_body = fixture.build(SFix { param: loop_def, stack: amb, body: self_call });
        let rec_closure = fixture.build(Closure { stack: StackVar, body: fix_body });
        let f2 = fixture.build(f);
        let call2 = fixture.force(f2);
        let hole = fixture.build(Hole);
        let kont = fixture.build(Kont { binder: hole, body: call2 });
        let f1 = fixture.build(f);
        let call1 = fixture.build(SForce { thunk: f1, stack: kont });
        let f_pat = fixture.build(f);
        let root = fixture.build(Let { binder: f_pat, bindee: rec_closure, tail: call1 });
        let normalized = fixture.normalize(root);
        assert_unique_binders(&normalized);
        assert_eq!(
            normalized
                .arena()
                .inner
                .compus
                .iter()
                .filter(|(_, c)| matches!(c, Computation::Ext(CompuExt::Fix(_))))
                .count(),
            1,
            "recursive closure body must not be duplicated across multiple force sites"
        );

        // Negative 2: small multi-use wrapper calling an exclusive oversized closure `big`
        // must demote `big` to a variable reference rather than duplicating `big`'s body.
        let mut fixture = Fixture::default();
        let big = fixture.def("big");
        let wrap = fixture.def("wrap");
        let big_closure = fixture.large_returning_thunk();
        let big_val = fixture.build(big);
        let wrap_body = fixture.force(big_val);
        let wrap_closure = fixture.build(Closure { stack: StackVar, body: wrap_body });
        let w2 = fixture.build(wrap);
        let call2 = fixture.force(w2);
        let hole = fixture.build(Hole);
        let kont = fixture.build(Kont { binder: hole, body: call2 });
        let w1 = fixture.build(wrap);
        let call1 = fixture.build(SForce { thunk: w1, stack: kont });
        let wrap_pat = fixture.build(wrap);
        let bind_wrap = fixture.build(Let { binder: wrap_pat, bindee: wrap_closure, tail: call1 });
        let big_pat = fixture.build(big);
        let root = fixture.build(Let { binder: big_pat, bindee: big_closure, tail: bind_wrap });
        let normalized = fixture.normalize(root);
        assert_unique_binders(&normalized);
        assert_eq!(
            normalized
                .arena()
                .inner
                .values
                .iter()
                .filter(|(_, v)| matches!(v, Value::Ext(ValueExt::Closure(_))))
                .count(),
            1,
            "exclusive oversized closure captured by a small wrapper must remain bound once"
        );
        assert_eq!(
            normalized
                .arena()
                .inner
                .compus
                .iter()
                .filter(|(_, c)| matches!(c, Computation::Ext(CompuExt::Force(_))))
                .count(),
            2,
            "both sites must call the single shared `big` binding"
        );
    }

    #[test]
    fn small_multi_use_inlining_respects_traps_externals_strings_and_depth_limit() {
        // Negative 3a: trapping argument before a non-extern step blocks multi-use inlining.
        let mut fixture = Fixture::default();
        let f = fixture.def("f");
        let unknown = fixture.def("unknown");
        let ret_zero = {
            let zero = fixture.build(Literal::Integer(IntegerLiteral::Int(0)));
            fixture.ret(zero)
        };
        let arg_hole = fixture.build(Hole);
        let amb = fixture.build(StackVar);
        let after_effect =
            fixture.build(Let { binder: Cons(arg_hole, StackVar), bindee: amb, tail: ret_zero });
        let kont_hole = fixture.build(Hole);
        let effect_kont = fixture.build(Kont { binder: kont_hole, body: after_effect });
        let unknown_val = fixture.build(unknown);
        let body = fixture.build(SForce { thunk: unknown_val, stack: effect_kont });
        let closure = fixture.build(Closure { stack: StackVar, body });
        let trap1 = fixture.trap("left");
        let trap2 = fixture.trap("right");
        let amb = fixture.build(StackVar);
        let stack2 = fixture.build(Cons(trap2, amb));
        let f2 = fixture.build(f);
        let call2 = fixture.build(SForce { thunk: f2, stack: stack2 });
        let hole = fixture.build(Hole);
        let kont = fixture.build(Kont { binder: hole, body: call2 });
        let stack1 = fixture.build(Cons(trap1, kont));
        let f1 = fixture.build(f);
        let call1 = fixture.build(SForce { thunk: f1, stack: stack1 });
        let f_pat = fixture.build(f);
        let tail = fixture.build(Let { binder: f_pat, bindee: closure, tail: call1 });
        let unk_pat = fixture.build(unknown);
        let amb = fixture.build(StackVar);
        let root = fixture.build(Let { binder: Cons(unk_pat, StackVar), bindee: amb, tail });
        let normalized = fixture.normalize(root);
        assert_unique_binders(&normalized);
        assert_eq!(
            normalized
                .arena()
                .inner
                .values
                .iter()
                .filter(|(_, v)| matches!(v, Value::Ext(ValueExt::Closure(_))))
                .count(),
            1,
            "trapping arguments must block multi-use inlining across preceding effects"
        );

        // Negative 3b: small shared closures containing a string literal or ExternCall stay bound.
        for use_extern in [false, true] {
            let mut fixture = Fixture::default();
            let handler = fixture.def("handler");
            let body = if use_extern {
                let exit = fixture.external(BuiltinValueRole::Exit);
                let hole = fixture.build(Hole);
                let kont = fixture.build(Kont { binder: hole, body: exit });
                fixture.build(ExternCall {
                    function: ExternalFunction::Host(HostOp::Builtin(BuiltinValueRole::WriteStr)),
                    stack: kont,
                })
            } else {
                let text = fixture.build(Literal::String("M5".into()));
                fixture.ret(text)
            };
            let closure = fixture.build(Closure { stack: StackVar, body });
            let h2 = fixture.build(handler);
            let call2 = fixture.force(h2);
            let hole = fixture.build(Hole);
            let kont = fixture.build(Kont { binder: hole, body: call2 });
            let h1 = fixture.build(handler);
            let call1 = fixture.build(SForce { thunk: h1, stack: kont });
            let h_pat = fixture.build(handler);
            let root = fixture.build(Let { binder: h_pat, bindee: closure, tail: call1 });
            let normalized = fixture.normalize(root);
            assert_unique_binders(&normalized);
            assert_eq!(
                normalized
                    .arena()
                    .inner
                    .values
                    .iter()
                    .filter(|(_, v)| matches!(v, Value::Ext(ValueExt::Closure(_))))
                    .count(),
                1,
                "string-literal and extern-call handlers must not duplicate across force sites"
            );
            assert_eq!(
                normalized
                    .arena()
                    .inner
                    .compus
                    .iter()
                    .filter(|(_, c)| matches!(c, Computation::Ext(CompuExt::Force(_))))
                    .count(),
                2,
                "both force sites must call the shared handler"
            );
        }

        // Negative 4: chained doubling wrappers `f0 -> f1 -> ... -> f10` stop at `MAX_INLINE_DEPTH`.
        let mut fixture = Fixture::default();
        let defs: Vec<_> = (0..11).map(|i| fixture.def(&format!("f{i}"))).collect();
        let last_call = {
            let v1 = fixture.build(defs[10]);
            let v2 = fixture.build(defs[10]);
            let c2 = fixture.force(v2);
            let hole = fixture.build(Hole);
            let kont = fixture.build(Kont { binder: hole, body: c2 });
            fixture.build(SForce { thunk: v1, stack: kont })
        };
        let mut root = last_call;
        for i in (1..11).rev() {
            let v2: ValueId = fixture.build(defs[i - 1]);
            let c2 = fixture.force(v2);
            let hole = fixture.build(Hole);
            let kont = fixture.build(Kont { binder: hole, body: c2 });
            let v1: ValueId = fixture.build(defs[i - 1]);
            let c1 = fixture.build(SForce { thunk: v1, stack: kont });
            let closure = fixture.build(Closure { stack: StackVar, body: c1 });
            let pat: VPatId = fixture.build(defs[i]);
            root = fixture.build(Let { binder: pat, bindee: closure, tail: root });
        }
        let leaf = fixture.returning_thunk();
        let pat0 = fixture.build(defs[0]);
        root = fixture.build(Let { binder: pat0, bindee: leaf, tail: root });
        let normalized = fixture.normalize(root);
        assert_unique_binders(&normalized);
        assert!(
            normalized
                .arena()
                .inner
                .compus
                .iter()
                .any(|(_, c)| matches!(c, Computation::Ext(CompuExt::Force(_)))),
            "chained doubling multi-use closures must stop expanding at the depth limit"
        );
    }

    #[test]
    fn elided_string_constructor_captured_by_small_multi_use_closure_stays_closed() {
        use crate::{SpsLowConverter, high::check::check};

        // Repro for #1: `let v = +Wrap("hello") in match v | +Wrap(x) => let f = { fn _ => ret x }
        // in do _ <- ! f 1; ! f 2` must not emit a dangling `Var(x)` or duplicate `"hello"`.
        for fragment in [SpsFragment::BranchJoin, SpsFragment::Duplicating, SpsFragment::Full] {
            let mut fixture = Fixture { fragment, ..Fixture::default() };
            let wrap = Fixture::ctor(0);
            let v = fixture.def("v");
            let x = fixture.def("x");
            let f = fixture.def("f");
            let p = fixture.def("p");
            let s1 = fixture.def("s1");
            let s2 = fixture.def("s2");

            let x_val = fixture.build(x);
            let f_ret = fixture.ret(x_val);
            let p_pat = fixture.build(p);
            let amb = fixture.build(StackVar);
            let f_body =
                fixture.build(Let { binder: Cons(p_pat, StackVar), bindee: amb, tail: f_ret });
            let f_closure = fixture.build(Closure { stack: StackVar, body: f_body });

            let s1_val = fixture.build(s1);
            let s2_val = fixture.build(s2);
            let pair = fixture.build(VCons::new(vec![s1_val, s2_val]));
            let done = fixture.ret(pair);
            let s2_pat = fixture.build(s2);
            let kont2 = fixture.build(Kont { binder: s2_pat, body: done });
            let two: ValueId = fixture.build(Literal::Integer(IntegerLiteral::Int(2)));
            let f2: ValueId = fixture.build(f);
            let call2 = if fragment == SpsFragment::Full {
                let amb = fixture.build(StackVar);
                let c = fixture.build(SForce { thunk: f2, stack: amb });
                let amb = fixture.build(StackVar);
                let frame: StackId = fixture.build(Cons(two, amb));
                let c = fixture.build(Let { binder: StackVar, bindee: frame, tail: c });
                fixture.build(Let { binder: StackVar, bindee: kont2, tail: c })
            } else {
                let stack = fixture.build(Cons(two, kont2));
                fixture.build(SForce { thunk: f2, stack })
            };
            let s1_pat = fixture.build(s1);
            let kont1 = fixture.build(Kont { binder: s1_pat, body: call2 });
            let one: ValueId = fixture.build(Literal::Integer(IntegerLiteral::Int(1)));
            let f1: ValueId = fixture.build(f);
            let call1 = if fragment == SpsFragment::Full {
                let amb = fixture.build(StackVar);
                let c = fixture.build(SForce { thunk: f1, stack: amb });
                let amb = fixture.build(StackVar);
                let frame: StackId = fixture.build(Cons(one, amb));
                let c = fixture.build(Let { binder: StackVar, bindee: frame, tail: c });
                fixture.build(Let { binder: StackVar, bindee: kont1, tail: c })
            } else {
                let stack = fixture.build(Cons(one, kont1));
                fixture.build(SForce { thunk: f1, stack })
            };
            let f_pat = fixture.build(f);
            let match_arm_tail =
                fixture.build(Let { binder: f_pat, bindee: f_closure, tail: call1 });

            let x_pat = fixture.build(x);
            let wrap_pat = fixture.build(Ctor(wrap.clone(), x_pat));
            let v_val = fixture.build(v);
            let mut match_v = fixture.build(SCoprodMatch {
                scrut: v_val,
                arms: vec![Matcher { binder: wrap_pat, tail: match_arm_tail }],
            });
            if fragment == SpsFragment::BranchJoin {
                let guard = fixture.build(StackVar);
                match_v = fixture.build(Let { binder: StackVar, bindee: guard, tail: match_v });
            }
            let hello = fixture.build(Literal::String("hello".into()));
            let wrapped = fixture.build(Ctor(wrap, hello));
            let v_pat = fixture.build(v);
            let root = fixture.build(Let { binder: v_pat, bindee: wrapped, tail: match_v });

            let normalized = fixture.normalize(root);
            check(&normalized);
            assert_unique_binders(&normalized);
            let inner = &normalized.arena().inner;
            assert_eq!(
                inner
                    .values
                    .iter()
                    .filter(|(_, v)| matches!(v, Value::Literal(Literal::String(s)) if s.as_str() == "hello"))
                    .count(),
                1,
                "string literal must remain bound once under {fragment:?}"
            );
            let program = FragmentProgram::try_new(normalized, fragment).unwrap();
            SpsLowConverter.run(program).unwrap();
        }
    }

    #[test]
    fn duplicating_branch_freshens_outer_continuation_binders_across_fragments() {
        use crate::{SpsLowConverter, high::localize::Localizer};

        // Rebuilding across all 3 fragments with a surviving `kont_var` referenced in both arms
        // (and an outer continuation with a residual binder under Duplicating) keeps binders unique.
        for fragment in [SpsFragment::BranchJoin, SpsFragment::Duplicating, SpsFragment::Full] {
            let mut fixture = Fixture { fragment, ..Fixture::default() };
            let a = fixture.def("a");
            let flag = fixture.def("flag");
            let unk = fixture.def("unk");
            let res = fixture.def("res");
            let c_yes = Fixture::ctor(0);
            let c_no = Fixture::ctor(1);

            let make_arm_tail = |fixture: &mut Fixture, n: i64| {
                let flag_ref = fixture.build(flag);
                let num = fixture.build(Literal::Integer(IntegerLiteral::Int(n)));
                let pair = fixture.build(VCons::new(vec![flag_ref, num]));
                fixture.ret(pair)
            };
            let arm_yes_tail = make_arm_tail(&mut fixture, 1);
            let arm_no_tail = make_arm_tail(&mut fixture, 2);
            let t1 = fixture.build(Triv);
            let t2 = fixture.build(Triv);
            let arm_yes =
                Matcher { binder: fixture.build(Ctor(c_yes.clone(), t1)), tail: arm_yes_tail };
            let arm_no =
                Matcher { binder: fixture.build(Ctor(c_no.clone(), t2)), tail: arm_no_tail };
            let flag_val = fixture.build(flag);
            let mut inner_match =
                fixture.build(SCoprodMatch { scrut: flag_val, arms: vec![arm_yes, arm_no] });
            if fragment == SpsFragment::BranchJoin {
                let amb = fixture.build(StackVar);
                inner_match =
                    fixture.build(Let { binder: StackVar, bindee: amb, tail: inner_match });
            }
            let flag_pat = fixture.build(flag);
            let kont_flag = fixture.build(Kont { binder: flag_pat, body: inner_match });

            // Outer continuation with a residual binder (`unk ! res :: •`) to stress Duplicating.
            let res_val: ValueId = fixture.build(res);
            let unk_val: ValueId = fixture.build(unk);
            let outer_body = if fragment == SpsFragment::Full {
                let amb = fixture.build(StackVar);
                let call = fixture.build(SForce { thunk: unk_val, stack: amb });
                let amb = fixture.build(StackVar);
                let frame: StackId = fixture.build(Cons(res_val, amb));
                fixture.build(Let { binder: StackVar, bindee: frame, tail: call })
            } else {
                let amb = fixture.build(StackVar);
                let stack: StackId = fixture.build(Cons(res_val, amb));
                fixture.build(SForce { thunk: unk_val, stack })
            };
            let res_pat = fixture.build(res);
            let outer_kont = fixture.build(Kont { binder: res_pat, body: outer_body });

            let t3 = fixture.build(Triv);
            let t4 = fixture.build(Triv);
            let yes_val = fixture.build(Ctor(c_yes, t3));
            let no_val = fixture.build(Ctor(c_no, t4));
            let when_true = fixture.ret(yes_val);
            let when_false = fixture.ret(no_val);
            let a_val = fixture.build(a);
            let ten = fixture.build(Literal::Integer(IntegerLiteral::Int(10)));
            let compare = fixture.build(CompareBranch {
                operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
                operands: [a_val, ten],
                when_true,
                when_false,
            });
            let body = match fragment {
                | SpsFragment::BranchJoin => {
                    let c =
                        fixture.build(Let { binder: StackVar, bindee: kont_flag, tail: compare });
                    let inner_thunk = fixture.build(Closure { stack: StackVar, body: c });
                    fixture.build(SForce { thunk: inner_thunk, stack: outer_kont })
                }
                | SpsFragment::Full => {
                    let c =
                        fixture.build(Let { binder: StackVar, bindee: kont_flag, tail: compare });
                    fixture.build(Let { binder: StackVar, bindee: outer_kont, tail: c })
                }
                | SpsFragment::Duplicating => {
                    let c = fixture.build(Closure { stack: StackVar, body: compare });
                    let f = fixture.build(SForce { thunk: c, stack: kont_flag });
                    let outer_c = fixture.build(Closure { stack: StackVar, body: f });
                    fixture.build(SForce { thunk: outer_c, stack: outer_kont })
                }
            };
            let unk_pat = fixture.build(unk);
            let amb = fixture.build(StackVar);
            let body =
                fixture.build(Let { binder: Cons(unk_pat, StackVar), bindee: amb, tail: body });
            let a_pat = fixture.build(a);
            let amb = fixture.build(StackVar);
            let root =
                fixture.build(Let { binder: Cons(a_pat, StackVar), bindee: amb, tail: body });

            let normalized = fixture.normalize(root);
            assert_unique_binders(&normalized);
            let program = FragmentProgram::try_new(normalized, fragment).unwrap();
            let localized = Localizer.run_infallible(program);
            assert_unique_binders(localized.as_program());
            SpsLowConverter.run(localized).unwrap();
        }
    }

    #[test]
    fn alternating_small_closure_and_single_use_argument_closure_respects_inline_depth() {
        // Repro for #4: `apply(k) = ! k; ! k` called in a chain of single-use thunks that each
        // call `apply` again must still hit `MAX_INLINE_DEPTH` via `inherit_inline_context`.
        let mut fixture = Fixture::default();
        let apply = fixture.def("apply");
        let k = fixture.def("k");
        let k2 = fixture.build(k);
        let c2 = fixture.force(k2);
        let hole = fixture.build(Hole);
        let kont = fixture.build(Kont { binder: hole, body: c2 });
        let k1 = fixture.build(k);
        let c1 = fixture.build(SForce { thunk: k1, stack: kont });
        let k_pat = fixture.build(k);
        let amb = fixture.build(StackVar);
        let apply_body =
            fixture.build(Let { binder: Cons(k_pat, StackVar), bindee: amb, tail: c1 });
        let apply_closure = fixture.build(Closure { stack: StackVar, body: apply_body });

        // Build 10 nested `let step_i = { apply ! step_{i-1} }` layers.
        let mut prev_body = {
            let zero = fixture.build(Literal::Integer(IntegerLiteral::Int(0)));
            fixture.ret(zero)
        };
        for i in 0..10 {
            let step = fixture.def(&format!("step_{i}"));
            let step_closure = fixture.build(Closure { stack: StackVar, body: prev_body });
            let step_val: ValueId = fixture.build(step);
            let amb = fixture.build(StackVar);
            let stack: StackId = fixture.build(Cons(step_val, amb));
            let apply_val: ValueId = fixture.build(apply);
            let call = fixture.build(SForce { thunk: apply_val, stack });
            let step_pat = fixture.build(step);
            prev_body = fixture.build(Let { binder: step_pat, bindee: step_closure, tail: call });
        }
        let apply_pat = fixture.build(apply);
        let root = fixture.build(Let { binder: apply_pat, bindee: apply_closure, tail: prev_body });

        let normalized = fixture.normalize(root);
        assert_unique_binders(&normalized);
        assert!(
            normalized
                .arena()
                .inner
                .compus
                .iter()
                .any(|(_, c)| matches!(c, Computation::Ext(CompuExt::Force(_)))),
            "alternating SmallClosure -> single-use Closure chain must stop at MAX_INLINE_DEPTH"
        );
    }

    #[test]
    fn small_closure_captures_downgrade_small_single_use_closures_and_retain_sanitized_ctors() {
        // Mirrors `std`'s `int/eq`: a multi-use small closure (`eq`) captures a single-use small
        // closure (`compare`), which captures top-level `let t = +True(())` and `let f = +False(())`.
        // Meanwhile a captured constructor carrying a string literal keeps its tag without
        // duplicating the string literal into an inlined copy.
        let mut fixture = Fixture::default();
        let wrap_params = |fixture: &mut Fixture, params: &[DefId], mut tail: CompuId| {
            for &def in params.iter().rev() {
                let pat = fixture.build(def);
                let amb = fixture.build(StackVar);
                tail = fixture.build(Let { binder: Cons(pat, StackVar), bindee: amb, tail });
            }
            tail
        };
        let t_def = fixture.def("true_val");
        let f_def = fixture.def("false_val");
        let str_ctor_def = fixture.def("tagged_str");
        let cmp_def = fixture.def("compare");
        let eq_def = fixture.def("eq");
        let a_def = fixture.def("a");
        let b_def = fixture.def("b");
        let done_def = fixture.def("done");

        let true_ctor = CtorIdx { name: CtorName::new("+True"), idx: 1 };
        let false_ctor = CtorIdx { name: CtorName::new("+False"), idx: 0 };
        let t_val = {
            let triv = fixture.build(Triv);
            fixture.build(Ctor(true_ctor.clone(), triv))
        };
        let f_val = {
            let triv = fixture.build(Triv);
            fixture.build(Ctor(false_ctor.clone(), triv))
        };
        let str_ctor_val = {
            let lit = fixture.build(Literal::String("keep".into()));
            fixture.build(Ctor(true_ctor.clone(), lit))
        };

        let cmp_closure = {
            let (cmp_x, cmp_y) = (fixture.def("cx"), fixture.def("cy"));
            let (x_val, y_val) = (fixture.build(cmp_x), fixture.build(cmp_y));
            let (t_ref, f_ref) = (fixture.build(t_def), fixture.build(f_def));
            let (ret_t, ret_f) = (fixture.ret(t_ref), fixture.ret(f_ref));
            let branch = fixture.build(CompareBranch {
                operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
                operands: [x_val, y_val],
                when_true: ret_t,
                when_false: ret_f,
            });
            let amb = fixture.build(StackVar);
            let guarded = fixture.build(Let { binder: StackVar, bindee: amb, tail: branch });
            let body = wrap_params(&mut fixture, &[cmp_x, cmp_y], guarded);
            fixture.build(Closure { stack: StackVar, body })
        };

        let eq_closure = {
            let (eq_x, eq_y) = (fixture.def("ex"), fixture.def("ey"));
            let x_val: ValueId = fixture.build(eq_x);
            let y_val: ValueId = fixture.build(eq_y);
            let amb: StackId = fixture.build(StackVar);
            let s1: StackId = fixture.build(Cons(y_val, amb));
            let s2: StackId = fixture.build(Cons(x_val, s1));
            let cmp_ref = fixture.build(cmp_def);
            let call = fixture.build(SForce { thunk: cmp_ref, stack: s2 });
            let body = wrap_params(&mut fixture, &[eq_x, eq_y], call);
            fixture.build(Closure { stack: StackVar, body })
        };

        // Multi-use consumer of `str_ctor_def`: matching `+True(s)` must NOT duplicate `"keep"`.
        let use_str_def = fixture.def("use_str");
        let use_str_closure = {
            let s_def = fixture.def("s");
            let s_pat: VPatId = fixture.build(s_def);
            let pat = fixture.build(Ctor(true_ctor.clone(), s_pat));
            let s_val = fixture.build(s_def);
            let ret_s = fixture.ret(s_val);
            let scrut = fixture.build(str_ctor_def);
            let matched = fixture
                .build(SCoprodMatch { scrut, arms: vec![Matcher { binder: pat, tail: ret_s }] });
            let amb = fixture.build(StackVar);
            let body = fixture.build(Let { binder: StackVar, bindee: amb, tail: matched });
            fixture.build(Closure { stack: StackVar, body })
        };

        let eq_call = |fixture: &mut Fixture,
                       lhs_def: DefId,
                       done: DefId,
                       on_true: CompuId,
                       on_false: CompuId| {
            let lhs: ValueId = fixture.build(lhs_def);
            let zero: ValueId = fixture.build(Literal::Integer(IntegerLiteral::Int(0)));
            let done_pat: VPatId = fixture.build(done);
            let done_scrut = fixture.build(done);
            let (h1, h2): (VPatId, VPatId) = (fixture.build(Hole), fixture.build(Hole));
            let pat_t = fixture.build(Ctor(true_ctor.clone(), h1));
            let pat_f = fixture.build(Ctor(false_ctor.clone(), h2));
            let matched = fixture.build(SCoprodMatch {
                scrut: done_scrut,
                arms: vec![
                    Matcher { binder: pat_t, tail: on_true },
                    Matcher { binder: pat_f, tail: on_false },
                ],
            });
            let amb = fixture.build(StackVar);
            let kont_body = fixture.build(Let { binder: StackVar, bindee: amb, tail: matched });
            let kont = fixture.build(Kont { binder: done_pat, body: kont_body });
            let s1: StackId = fixture.build(Cons(zero, kont));
            let s2: StackId = fixture.build(Cons(lhs, s1));
            let eq_ref = fixture.build(eq_def);
            fixture.build(SForce { thunk: eq_ref, stack: s2 })
        };

        // Call `eq` twice (making `eq` a SmallClosure) with immediate matches on `done`.
        let u1 = fixture.build(use_str_def);
        let arm_t = fixture.force(u1);
        let u2 = fixture.build(use_str_def);
        let arm_f = fixture.force(u2);
        let done2 = fixture.def("done2");
        let second_call = eq_call(&mut fixture, b_def, done2, arm_t, arm_f);
        let zero_ret = fixture.build(Literal::Integer(IntegerLiteral::Int(0)));
        let fallback_f = fixture.ret(zero_ret);
        let mut root = eq_call(&mut fixture, a_def, done_def, second_call, fallback_f);

        for (def, val) in [
            (use_str_def, use_str_closure),
            (eq_def, eq_closure),
            (cmp_def, cmp_closure),
            (str_ctor_def, str_ctor_val),
            (f_def, f_val),
            (t_def, t_val),
        ] {
            let pat: VPatId = fixture.build(def);
            root = fixture.build(Let { binder: pat, bindee: val, tail: root });
        }
        root = wrap_params(&mut fixture, &[a_def, b_def], root);

        let normalized = fixture.normalize(root);
        assert_unique_binders(&normalized);
        let inner = &normalized.arena().inner;
        let compares =
            inner.compus.iter().filter(|(_, c)| matches!(c, Computation::Compare(_))).count();
        assert_eq!(compares, 2, "both `eq` calls must inline through `compare` into CompareBranch");
        let forces = inner
            .compus
            .iter()
            .filter(|(_, c)| matches!(c, Computation::Ext(CompuExt::Force(_))))
            .count();
        assert_eq!(forces, 0, "multi-use `eq`, captured `compare`, and `use_str` must all inline");
        let strings = inner
            .values
            .iter()
            .filter(|(_, v)| matches!(v, Value::Literal(Literal::String(_))))
            .count();
        assert_eq!(strings, 1, "string payload inside captured constructor must not duplicate");
        let fragment = FragmentProgram::try_new(normalized, SpsFragment::BranchJoin).unwrap();
        let localized = crate::high::localize::Localizer.run_infallible(fragment);
        let low = crate::SpsLowConverter.run(localized).unwrap();
        let low_konts = low
            .arena()
            .inner
            .stacks
            .iter()
            .filter(|(_, s)| matches!(s, crate::low::syntax::Stack::Ext(_)))
            .count();
        assert_eq!(low_konts, 0, "both `eq` continuations must contract completely in localize");
    }
}
