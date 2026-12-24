//! Call-by-name block elaboration.
//!
//! The body of a `@[cbn]` block is written in call-by-name and elaborated in
//! one pass into the CBPV core, following Levy's call-by-name translation:
//!
//! ```text
//! [[VType]]n        = CType
//! [[K1 -> K2]]n     = [[K1]]n -> [[K2]]n
//!
//! [[P]]n            = Ret P
//! [[A -> B]]n       = Thk [[A]]n -> [[B]]n
//! [[A1 * ... * An]]n = Ret (Thk [[A1]]n * ... * Thk [[An]]n)
//! [[data | +Ci : Ai end]]n   = Ret (data | +Ci : Thk [[Ai]]n end)
//! [[codata | .di : Ai end]]n = codata | .di : [[Ai]]n end
//!
//! [[x]]n            = ! x                           (x bound at Thk [[A]]n)
//! [[fn x : A => e]]n = fn (x : Thk [[A]]n) => [[e]]n
//! [[e1 e2]]n        = [[e1]]n { [[e2]]n }
//! [[let x = e1 in e2]]n = let x = { [[e1]]n } in [[e2]]n
//! ```
//!
//! Unlike `@[cbv]`, every source type elaborates directly to a computation type
//! of kind `CType`, and every source term elaborates directly to a computation
//! of type `[[A]]n` without an outer `Ret` shift. The block synthesizes
//! independently at its boundary and reconciles against the host's expected
//! type afterward.

use super::*;
use crate::traverse::CheckedNode;
use patterns::CbnPosition;
use std::ops::ControlFlow;
use zydeco_surface::scoped::traverse::{Node, Traversal, Visitor};

mod declarations;
mod patterns;
mod terms;
mod types;

/// Lexical scope and closed-block membership tracked during `@[cbn]` elaboration.
#[derive(Clone)]
struct CbnScope {
    env: ss::TyEnv,
    /// Term variables bound inside the block so far (each at `Thk [[A]]n`).
    bound: std::collections::HashSet<DefId>,
    /// Every definition bound anywhere inside the block's scoped source.
    block_names: std::rc::Rc<std::collections::HashSet<DefId>>,
}

impl CbnScope {
    fn root(env: ss::TyEnv, block_names: std::collections::HashSet<DefId>) -> Self {
        Self {
            env,
            bound: std::collections::HashSet::new(),
            block_names: std::rc::Rc::new(block_names),
        }
    }

    fn binding(&self, env: ss::TyEnv, defs: impl IntoIterator<Item = DefId>) -> Self {
        let mut bound = self.bound.clone();
        bound.extend(defs);
        Self { env, bound, block_names: self.block_names.clone() }
    }

    fn type_binding(&self, env: ss::TyEnv) -> Self {
        Self { env, bound: self.bound.clone(), block_names: self.block_names.clone() }
    }
}

/// Collects every variable definition introduced within a `@[cbn]` block body.
struct CbnBlockNames {
    defs: std::collections::HashSet<DefId>,
}

impl Visitor for CbnBlockNames {
    type Break = std::convert::Infallible;

    fn enter(&mut self, node: Node<'_>) -> ControlFlow<Self::Break> {
        if let Node::Pattern(_, su::Pattern::Var(def)) = node {
            self.defs.insert(*def);
        }
        ControlFlow::Continue(())
    }
}

/// Searches a scoped subtree for uses of `defs` or an import boundary.
struct CbnMentions<'a> {
    defs: &'a std::collections::HashSet<DefId>,
}

enum CbnMention {
    Found(su::TermId),
    Boundary,
}

impl Visitor for CbnMentions<'_> {
    type Break = CbnMention;

    fn enter(&mut self, node: Node<'_>) -> ControlFlow<CbnMention> {
        match node {
            | Node::Term(term, su::Term::Var(def)) if self.defs.contains(def) => {
                ControlFlow::Break(CbnMention::Found(term))
            }
            | Node::Term(_, su::Term::SourceBoundary(_)) => {
                ControlFlow::Break(CbnMention::Boundary)
            }
            | _ => ControlFlow::Continue(()),
        }
    }
}

/// Parsed shape of a `def X : K = fn (X1 : K1) ... => D` declaration.
struct CbnSealedDefinition {
    parameters: Vec<ss::TPatId>,
    ascriptions: Vec<(usize, su::TermId)>,
    declaration: su::TermId,
    shape: CbnDeclarationShape,
}

/// Which declaration a sealed definition makes, deciding where its seal sits:
/// on the inner value type for `data` (wrapped in `Ret` by the source name),
/// and directly on the computation type for `codata`.
#[derive(Clone, Copy, PartialEq, Eq)]
enum CbnDeclarationShape {
    Data,
    CoData,
}

struct CbnSealedBinding {
    binder: su::PatId,
    sealed: su::TermId,
    known_kind: Option<ss::KindId>,
}

struct CbnDeclaredSeal {
    seal: ss::AbstId,
    /// `params -> VType` for `data`; `params -> CType` for `codata`.
    seal_kind: ss::KindId,
    def: Option<DefId>,
    definition: CbnSealedDefinition,
}

struct CbnTypeBinding {
    binder: su::PatId,
    source: su::TermId,
    declared: ss::KindId,
}

impl TermChecker<'_> {
    pub(super) fn check_cbn_block<'db>(
        &self, tycker: &mut Tycker<'db>, term: su::CbnBlock, switch: Switch<AnnId>,
    ) -> Result<TermAnnId> {
        let su::CbnBlock { body } = term;
        let environment = self.info.clone();
        let checked = tycker.synthesize_once(self.inner, &environment, |tycker| {
            let mut names = CbnBlockNames { defs: std::collections::HashSet::new() };
            let ControlFlow::Continue(()) = Traversal::new(tycker.scoped)
                .run(body.into(), &mut names)
                .expect("resolved source syntax is acyclic");
            let scope = CbnScope::root(environment.clone(), names.defs);
            let (compu, ty) = self.cbn_term(tycker, &scope, body, None)?;
            Ok(TermAnnId::Compu(compu, ty))
        })?;
        checked.reconcile(tycker, switch)
    }

    fn cbn_reuse_check<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, term: su::TermId,
        expected: Option<ss::TypeId>,
    ) -> Result<(ss::ValueId, ss::TypeId)> {
        let action = match expected {
            | Some(expected) => Action::ana(expected.into()),
            | None => Action::syn(),
        };
        let checked = TyEnvT::new(scope.env.clone(), term).tyck(tycker, action)?;
        checked.try_as_value(tycker, TyckError::SortMismatch)
    }

    fn cbn_reject_import<'db, T>(&self, tycker: &mut Tycker<'db>) -> Result<T> {
        tycker.err(TyckError::Expressivity("a call-by-name block may not import"))
    }

    /// Execute a nested CBN judgment with its own task frame, occurrence key,
    /// allocator scope, and recorded source facts.
    fn cbn_sourced<'db, T>(
        &self, tycker: &mut Tycker<'db>, site: su::TermId,
        with: impl FnOnce(&mut Tycker<'db>) -> Result<T>,
        facts: impl FnOnce(&mut Tycker<'db>, &T) -> Option<TermAnnId>,
    ) -> Result<T> {
        tycker.guarded(|tycker| {
            tycker.tasks.push(TyckTask::Term(site, Switch::Syn));
            tycker.visited_terms.insert(site);
            let result = with(tycker)?;
            if let Some(annotation) = facts(tycker, &result)
                && let Some(out) = annotation.as_term()
            {
                tycker.statics.terms.record(site, out);
                tycker.statics.record_term_annotation(site, annotation);
            }
            Ok(result)
        })
    }

    fn cbn_pattern_bindings(&self, tycker: &Tycker<'_>, pattern: ss::VPatId) -> Vec<DefId> {
        let mut defs = Vec::new();
        let mut pending = vec![pattern];
        while let Some(pattern) = pending.pop() {
            if let ss::ValuePattern::Var(def) = tycker.statics.vpats[&pattern] {
                defs.push(def);
            }
            CheckedNode::Pattern(pattern).children(&tycker.statics, |child| {
                if let CheckedNode::Pattern(child) = child {
                    pending.push(child);
                }
            });
        }
        defs
    }
}
