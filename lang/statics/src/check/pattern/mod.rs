//! Pattern checking, lexical bindings, and the witnesses introduced by opening patterns.

use super::*;
use crate::check::binding::Assign;
use crate::check::functions::PackageSignature;
use crate::check::judgment::{Action, Switch, Tyck, TyckTask};
use crate::check::projection::{
    DeferredTelescopeExistsMode, DeferredTelescopeType, DeferredTelescopeView,
    ExistentialProjectionPattern, FieldProjectionResolver,
};
use std::collections::HashMap;
use std::sync::Arc;

/// Non-contextual output of the pattern-checking judgment.
///
/// The surrounding [`TyEnvT`] carries the environment after the pattern. This
/// payload records only the checked pattern and the existential identities it
/// opened, in source order.
#[derive(Clone, Debug, Deref)]
pub struct PatternCheck {
    #[deref]
    pub(super) annotation: PatAnnId,
    pub(super) opened: Vec<AbstId>,
}

/// A checked pattern paired with the environment it makes available to its
/// body.
pub type CheckedPattern = TyEnvT<PatternCheck>;

impl PatternCheck {
    pub(super) fn new(annotation: PatAnnId) -> Self {
        Self { annotation, opened: Vec::new() }
    }

    pub(super) fn with_opened(annotation: PatAnnId, opened: Vec<AbstId>) -> Self {
        Self { annotation, opened }
    }
}

/// Deterministic materializer for the high-frequency leaf-pattern cases.
///
/// These nodes depend only on the current allocation site and the annotation
/// the checker has already computed. Keeping them inside the active check
/// avoids retaining a second copy as a salsa producer-query memo.
enum PatternLeaf {
    Hole,
    Variable(su::DefId),
}

impl PatternLeaf {
    fn materialize(self, tycker: &mut Tycker<'_>, _env: &TyEnv, ann: AnnId) -> PatAnnId {
        match (self, ann) {
            | (Self::Hole, AnnId::Set) => PatAnnId::Kind(Alloc::alloc(tycker, ss::Hole, (), &())),
            | (Self::Variable(def), AnnId::Set) => {
                PatAnnId::Kind(Alloc::alloc(tycker, def, (), &()))
            }
            | (Self::Hole, AnnId::Kind(kd)) => {
                PatAnnId::Type(Alloc::alloc(tycker, ss::Hole, kd, &()), kd)
            }
            | (Self::Variable(def), AnnId::Kind(kd)) => {
                PatAnnId::Type(Alloc::alloc(tycker, def, kd, &()), kd)
            }
            | (Self::Hole, AnnId::Type(ty)) => {
                PatAnnId::Value(Alloc::alloc(tycker, ss::Hole, ty, &()), ty)
            }
            | (Self::Variable(def), AnnId::Type(ty)) => {
                PatAnnId::Value(Alloc::alloc(tycker, def, ty, &()), ty)
            }
        }
    }
}

/// Materializer for the inference stand-in of an unannotated variable pattern.
struct PatternVariableStandIn;

impl PatternVariableStandIn {
    fn materialize(tycker: &mut Tycker<'_>, env: &TyEnv, source: su::PatId) -> AnnId {
        let fill = Alloc::alloc(tycker, source, (), &());
        let ty: ss::TypeId =
            Alloc::alloc(tycker, fill, tycker.intrinsics.vtype, env.skolem_scope());
        ty.into()
    }
}

/// Patterns that match every value of their checked type.
pub(super) struct ValuePatternShape;

impl ValuePatternShape {
    /// A package opening that binds only static components, discarding its value body.
    /// This recognizes the checked projection shape; value binders and views cannot
    /// disappear merely because the continuation happens to be a classifier.
    pub(super) fn is_static_opening(tycker: &Tycker<'_>, pattern: ss::VPatId) -> bool {
        Self::static_opening_shape(tycker, pattern) == Some(true)
    }

    fn static_opening_shape(tycker: &Tycker<'_>, pattern: ss::VPatId) -> Option<bool> {
        match &tycker.statics.vpats[&pattern] {
            | ss::ValuePattern::Hole(_) | ss::ValuePattern::Triv(_) => Some(false),
            | ss::ValuePattern::Named(ss::Named(_, inner)) => {
                Self::static_opening_shape(tycker, *inner)
            }
            | ss::ValuePattern::SCons(ss::ConsN(_, body)) => {
                Self::static_opening_shape(tycker, *body).map(|_| true)
            }
            | ss::ValuePattern::VCons(patterns) => {
                patterns.iter().try_fold(false, |opened, pattern| {
                    Self::static_opening_shape(tycker, *pattern).map(|next| opened || next)
                })
            }
            | ss::ValuePattern::Alias(ss::Alias(patterns)) => {
                patterns.iter().try_fold(false, |opened, pattern| {
                    Self::static_opening_shape(tycker, *pattern).map(|next| opened || next)
                })
            }
            | ss::ValuePattern::Var(_)
            | ss::ValuePattern::Ctor(_)
            | ss::ValuePattern::Lit(_)
            | ss::ValuePattern::View(_) => None,
        }
    }

    pub(super) fn require_binding(
        tycker: &mut Tycker<'_>, source: su::PatId, pattern: ss::VPatId,
    ) -> Result<()> {
        if !Self::is_irrefutable(tycker, pattern) && !tycker.scoped.allows_partial_binding(source) {
            return tycker.err(TyckError::RefutableBinding(source));
        }
        Ok(())
    }

    pub(super) fn is_irrefutable(tycker: &Tycker<'_>, pattern: ss::VPatId) -> bool {
        match &tycker.statics.vpats[&pattern] {
            | ss::ValuePattern::Hole(_) | ss::ValuePattern::Var(_) | ss::ValuePattern::Triv(_) => {
                true
            }
            | ss::ValuePattern::Named(ss::Named(_, inner)) => Self::is_irrefutable(tycker, *inner),
            | ss::ValuePattern::Ctor(ss::Ctor(_, inner)) => {
                tycker.statics.data_pat_hints.get(pattern).is_some_and(|data| {
                    tycker.statics.datas[data].len() == 1 && Self::is_irrefutable(tycker, *inner)
                })
            }
            | ss::ValuePattern::Lit(_) => false,
            | ss::ValuePattern::Alias(ss::Alias(patterns)) => {
                patterns.iter().all(|pattern| Self::is_irrefutable(tycker, *pattern))
            }
            | ss::ValuePattern::VCons(patterns) => {
                patterns.iter().all(|pattern| Self::is_irrefutable(tycker, *pattern))
            }
            | ss::ValuePattern::SCons(ss::ConsN(_, body)) => Self::is_irrefutable(tycker, *body),
            | ss::ValuePattern::View(view) => Self::is_irrefutable(tycker, view.pattern),
        }
    }
}

pub(super) trait CheckedPatternExt {
    fn with_annotation(self, annotation: PatAnnId) -> Self;
    fn close_scope(&self, tycker: &mut Tycker<'_>, result: ss::TypeId) -> Result<()>;
    fn package_telescope(&self, tycker: &mut Tycker<'_>) -> Result<Option<ss::PackTelescope>>;
}

impl CheckedPatternExt for CheckedPattern {
    fn with_annotation(self, annotation: PatAnnId) -> Self {
        let TyEnvT { info, inner } = self;
        TyEnvT::new(info, PatternCheck::with_opened(annotation, inner.opened))
    }
    fn close_scope(&self, tycker: &mut Tycker<'_>, result: ss::TypeId) -> Result<()> {
        if self.inner.opened.is_empty() {
            return Ok(());
        }
        let outer = self.info.skolem_scope().without(&self.inner.opened);
        result.constrain_to_scope(tycker, &outer)
    }
    fn package_telescope(&self, tycker: &mut Tycker<'_>) -> Result<Option<ss::PackTelescope>> {
        let Some((first, rest)) = self.inner.opened.split_first() else {
            return Ok(None);
        };
        let (pattern, _) = self.inner.annotation.try_as_value(tycker, TyckError::SortMismatch)?;
        let boundary_arity = pattern.package_witness_arity(tycker).unwrap_or_default();
        if boundary_arity < self.inner.opened.len() {
            tycker.err(TyckError::PackageWitnessArityMismatch {
                expected: self.inner.opened.len(),
                found: boundary_arity,
            })?
        }
        Ok(Some(ss::PackTelescope::new(*first, rest.iter().copied())))
    }
}

/// Canonical existential identities assigned to package-pattern components.
#[derive(Clone, Debug, Default)]
pub(super) struct PatternSkolems {
    pub(super) patterns: rpds::HashTrieMapSync<su::PatId, ss::AbstId>,
    pub(super) witnesses: rpds::HashTrieMapSync<ss::AbstId, ss::AbstId>,
}

impl PatternSkolems {
    pub(super) fn new(
        patterns: impl IntoIterator<Item = (su::PatId, ss::AbstId)>,
        witnesses: impl IntoIterator<Item = (ss::AbstId, ss::AbstId)>,
    ) -> Self {
        Self {
            patterns: patterns.into_iter().collect(),
            witnesses: witnesses.into_iter().collect(),
        }
    }

    pub(super) fn get(&self, pattern: &su::PatId) -> Option<ss::AbstId> {
        self.patterns.get(pattern).copied()
    }

    pub(super) fn get_witness(&self, witness: &ss::AbstId) -> Option<ss::AbstId> {
        self.witnesses.get(witness).copied()
    }

    pub(super) fn merge(mut self, other: Self) -> Self {
        other.patterns.iter().for_each(|(pattern, witness)| {
            self.patterns.insert_mut(*pattern, *witness);
        });
        other.witnesses.iter().for_each(|(source, canonical)| {
            self.witnesses.insert_mut(*source, *canonical);
        });
        self
    }
}

/// How one scoped annotation contributes to a prepared pattern judgment.
#[derive(Clone, Copy, Debug)]
pub(super) enum PreparedAnnotation {
    Known(AnnId),
    Inherit,
}

/// Prepared annotations belong to a single root, including when the map is empty.
#[derive(Clone, Debug)]
enum PatternAnnotations {
    Synthesize,
    Prepared(Arc<HashMap<su::PatId, PreparedAnnotation>>),
}

/// Pattern-checking mode, canonical package witnesses and annotation interpretation.
#[derive(Clone, Debug)]
pub struct PatternAction {
    switch: Switch<AnnId>,
    pub(super) skolems: PatternSkolems,
    annotations: PatternAnnotations,
}

impl PatternAction {
    pub fn syn() -> Self {
        Self::switch(Switch::Syn)
    }

    pub fn ana(ann: AnnId) -> Self {
        Self::switch(Switch::Ana(ann))
    }

    pub fn switch(switch: Switch<AnnId>) -> Self {
        Self {
            switch,
            skolems: PatternSkolems::default(),
            annotations: PatternAnnotations::Synthesize,
        }
    }

    pub(super) fn prepared(
        switch: Switch<AnnId>, annotations: HashMap<su::PatId, PreparedAnnotation>,
    ) -> Self {
        Self {
            switch,
            skolems: PatternSkolems::default(),
            annotations: PatternAnnotations::Prepared(Arc::new(annotations)),
        }
    }

    /// Change only the expected classifier when descending into a component.
    pub(super) fn with_expected(&self, expected: AnnId) -> Self {
        Self { switch: Switch::Ana(expected), ..self.clone() }
    }

    pub(super) fn with_skolems(mut self, skolems: PatternSkolems) -> Self {
        self.skolems = skolems;
        self
    }
}

mod atomic;
mod data;
mod named;
mod product;

#[cfg(test)]
mod tests;

#[derive(Deref)]
struct PatternChecker<'site> {
    #[deref]
    site: &'site TyEnvT<su::PatId>,
    action: PatternAction,
}

impl<'a> Tyck<'a> for TyEnvT<su::PatId> {
    type Out = CheckedPattern;
    type Action = PatternAction;

    fn tyck(&self, tycker: &mut Tycker<'a>, action: Self::Action) -> Result<Self::Out> {
        tycker.guarded(|tycker| {
            // administrative
            tycker.tasks.push(TyckTask::Pat(self.inner, action.switch));
            self.tyck_inner(tycker, action)
        })
    }

    fn tyck_inner(&self, tycker: &mut Tycker<'a>, action: Self::Action) -> Result<Self::Out> {
        use su::Pattern as Pat;
        let checker = PatternChecker { site: self, action };
        let elaboration = match tycker.scoped.pats[&self.inner].clone() {
            | Pat::Ann(pat) => checker.check_ann(tycker, pat)?,
            | Pat::Hole(pat) => checker.check_hole(tycker, pat)?,
            | Pat::Var(def) => checker.check_var(tycker, def)?,
            | Pat::Named(pat) => checker.check_named(tycker, pat)?,
            | Pat::Project(su::ProjectionPattern(field, inner)) => {
                checker.check_project(tycker, field, inner)?
            }
            | Pat::View(su::ViewPattern { function, pattern }) => {
                checker.check_view(tycker, function, pattern)?
            }
            | Pat::Ctor(pat) => checker.check_ctor(tycker, pat)?,
            | Pat::Lit(literal) => checker.check_lit(tycker, literal)?,
            | Pat::Alias(su::Alias(patterns)) => checker.check_alias(tycker, patterns)?,
            | Pat::Triv(su::Triv) => checker.check_triv(tycker)?,
            | Pat::Cons(pat) => checker.check_cons(tycker, pat)?,
        };

        // maintain back mapping
        tycker.statics.pats.record(self.inner, elaboration.annotation.as_pat());

        Ok(elaboration)
    }
}

impl Tycker<'_> {
    /// Check a type binder against its payload's inferred kind, preserving the
    /// binder's named wrappers and any explicit payload annotation.
    pub(in crate::check) fn check_type_payload_pattern(
        &mut self, pattern: TyEnvT<su::PatId>, payload_kind: KindId,
    ) -> Result<CheckedPattern> {
        let action = if self.pattern_has_payload_annotation(pattern.inner) {
            PatternAction::syn()
        } else {
            // The definition classifies the innermost payload. Ordinary pattern
            // checking expects a kind for the whole named pattern instead.
            let mut inner_pattern = pattern.inner;
            let mut names = Vec::new();
            while let su::Pattern::Named(su::Named(name, inner)) = &self.scoped.pats[&inner_pattern]
            {
                names.push(*name);
                inner_pattern = *inner;
            }
            let kind = names.into_iter().rev().fold(payload_kind, |kind, name| {
                Alloc::alloc(self, ss::Label(name, kind), (), &())
            });
            PatternAction::ana(kind.into())
        };
        pattern.tyck(self, action)
    }

    fn pattern_has_payload_annotation(&self, pattern: su::PatId) -> bool {
        match self.scoped.pats[&pattern].clone() {
            | su::Pattern::Ann(_) => true,
            | su::Pattern::Named(su::Named(_, inner)) => self.pattern_has_payload_annotation(inner),
            | su::Pattern::Project(su::ProjectionPattern(_, inner)) => {
                self.pattern_has_payload_annotation(inner)
            }
            | su::Pattern::Alias(su::Alias(patterns)) => {
                patterns.iter().any(|pattern| self.pattern_has_payload_annotation(*pattern))
            }
            | su::Pattern::View(su::ViewPattern { pattern, .. }) => {
                self.pattern_has_payload_annotation(pattern)
            }
            | su::Pattern::Hole(_)
            | su::Pattern::Var(_)
            | su::Pattern::Ctor(_)
            | su::Pattern::Lit(_)
            | su::Pattern::Triv(_)
            | su::Pattern::Cons(_) => false,
        }
    }
}
