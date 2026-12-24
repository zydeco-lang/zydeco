//! Source restrictions and classifier preparation for `@[cbn]` patterns.

use super::*;
use crate::check::pattern::PreparedAnnotation;
use std::collections::{HashMap, HashSet};

#[derive(Clone, Copy)]
pub(super) enum CbnPosition<'a> {
    Binding,
    /// Root pattern of a destructuring `let` or unwrapped arm payload, where a
    /// root annotation names the source type before unwrapping `Ret`.
    DestructuringBinding,
    Parameter,
    Arm,
    Signature {
        later: &'a [su::PatId],
        body: su::TermId,
    },
    RecursiveName,
    TypeAbstraction,
    Package,
    KindDomain,
    Declaration,
}

#[derive(Clone, Copy)]
enum CbnAnnotationRole {
    Parameter,
    /// A thunked source value position: `A` becomes `Thk [[A]]n`.
    ThunkedValue,
    /// A destructured root position: `A` becomes the payload inside `Ret`.
    UnwrappedValue,
    Kind,
}

#[derive(Default)]
struct CbnPattern {
    definitions: HashSet<DefId>,
    annotations: Vec<(su::PatId, su::TermId, CbnAnnotationRole)>,
    declared: bool,
    missing: Option<TyckTask>,
}

impl CbnPattern {
    fn inspect(
        &mut self, tycker: &mut Tycker<'_>, source: su::PatId, position: CbnPosition<'_>,
    ) -> Result<su::PatId> {
        use CbnAnnotationRole as Role;
        use CbnPosition as Pos;
        use su::Pattern as P;
        let role = match position {
            | Pos::Parameter | Pos::Signature { .. } => Role::Parameter,
            | Pos::TypeAbstraction | Pos::KindDomain | Pos::Package => Role::Kind,
            | Pos::DestructuringBinding => Role::UnwrappedValue,
            | Pos::Binding | Pos::RecursiveName | Pos::Arm | Pos::Declaration => Role::ThunkedValue,
        };
        let value = !matches!(role, Role::Kind) && !matches!(position, Pos::Declaration);
        let mut head = source;
        let mut pending = vec![(source, role, true, None)];
        while let Some((id, role, needs_domain, placeholder)) = pending.pop() {
            let pattern = &tycker.scoped.pats[&id];
            let root = id == head;
            match pattern {
                | P::Ann(su::Ann { tm, ty }) if !matches!(position, Pos::Declaration) => {
                    self.annotations.push((id, *ty, role));
                    let inherit = matches!(tycker.scoped.terms[ty], su::Term::Hole(_));
                    if root {
                        head = *tm;
                        self.declared |= !inherit;
                    }
                    pending.push((*tm, role, needs_domain && inherit, Some(*ty)));
                    continue;
                }
                | P::Var(def) => {
                    self.definitions.insert(*def);
                }
                | P::Hole(_) => {}
                | P::Triv(_) if value => continue,
                | P::Cons(items) if value => {
                    pending.extend(
                        items
                            .iter()
                            .rev()
                            .map(|&item| (item, Role::ThunkedValue, needs_domain, placeholder)),
                    );
                    continue;
                }
                | P::Named(su::Named(_, inner)) if value || matches!(position, Pos::Package) => {
                    let next_role = if matches!(position, Pos::Package) {
                        Role::Kind
                    } else {
                        Role::ThunkedValue
                    };
                    pending.push((*inner, next_role, needs_domain, placeholder));
                    continue;
                }
                | P::Project(su::ProjectionPattern(_, inner)) if value => {
                    pending.push((*inner, Role::ThunkedValue, false, None))
                }
                | P::Ctor(su::Ctor(_, inner))
                    if matches!(
                        position,
                        Pos::Binding
                            | Pos::DestructuringBinding
                            | Pos::Parameter
                            | Pos::Signature { .. }
                    ) || (root && matches!(position, Pos::Arm)) =>
                {
                    pending.push((*inner, Role::ThunkedValue, false, None))
                }
                | _ => return Self::invalid_shape(tycker, id, position),
            }
            if needs_domain && self.missing.is_none() {
                self.missing = Some(match placeholder {
                    | Some(ty) => TyckTask::Term(ty, Switch::Syn),
                    | None => TyckTask::Pat(id, Switch::Syn),
                });
            }
        }
        Ok(head)
    }

    fn invalid_shape<T>(
        tycker: &mut Tycker<'_>, site: su::PatId, position: CbnPosition<'_>,
    ) -> Result<T> {
        let message = match position {
            | CbnPosition::Declaration => {
                "a call-by-name type binding must be named by a variable or a wildcard"
            }
            | CbnPosition::Package | CbnPosition::TypeAbstraction | CbnPosition::KindDomain => {
                "a call-by-name type binder must be a name or a wildcard, and only a package's may name its field"
            }
            | CbnPosition::Arm => {
                "a call-by-name match arm may have only one outer constructor over a plain pattern"
            }
            | _ => "unsupported pattern in a call-by-name binding",
        };
        tycker.tasks.push(TyckTask::Pat(site, Switch::Syn));
        tycker.err(TyckError::Expressivity(message))
    }

    fn reject_reference(
        &self, tycker: &mut Tycker<'_>, entity: su::EntityId, error: TyckError,
    ) -> Result<()> {
        if tycker.source_contexts.mentions_any(entity, &self.definitions)
            && let ControlFlow::Break(CbnMention::Found(name)) = Traversal::new(tycker.scoped)
                .run(entity, &mut CbnMentions { defs: &self.definitions })
                .expect("resolved source syntax is acyclic")
        {
            tycker.tasks.push(TyckTask::Term(name, Switch::Syn));
            return tycker.err(error);
        }
        Ok(())
    }
}

impl TermChecker<'_> {
    pub(super) fn cbn_guard_kind_domain(
        &self, tycker: &mut Tycker<'_>, scope: &CbnScope, binder: su::PatId,
    ) -> Result<()> {
        let mut pattern = CbnPattern::default();
        pattern.inspect(tycker, binder, CbnPosition::KindDomain)?;
        pattern
            .annotations
            .into_iter()
            .try_for_each(|(_, ty, _)| self.cbn_classifier_shape(tycker, scope, ty))
    }

    /// True when stripping pattern annotations yields a variable or wildcard.
    pub(super) fn cbn_is_direct_binder(&self, tycker: &Tycker<'_>, mut pat: su::PatId) -> bool {
        loop {
            match tycker.scoped.pats[&pat] {
                | su::Pattern::Ann(su::Ann { tm, .. }) => pat = tm,
                | su::Pattern::Var(_) | su::Pattern::Hole(_) => return true,
                | _ => return false,
            }
        }
    }

    /// Extract the outermost concrete type annotation from a pattern, if any.
    pub(super) fn cbn_outer_pattern_annotation(
        &self, tycker: &Tycker<'_>, mut pat: su::PatId,
    ) -> Option<su::TermId> {
        loop {
            match tycker.scoped.pats[&pat] {
                | su::Pattern::Ann(su::Ann { tm, ty }) => {
                    if !matches!(tycker.scoped.terms[&ty], su::Term::Hole(_)) {
                        return Some(ty);
                    }
                    pat = tm;
                }
                | _ => return None,
            }
        }
    }

    fn cbn_pattern_annotation<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, ty: su::TermId, role: CbnAnnotationRole,
    ) -> Result<PreparedAnnotation> {
        use CbnAnnotationRole as Role;
        if matches!(tycker.scoped.terms[&ty], su::Term::Hole(_)) {
            return Ok(PreparedAnnotation::Inherit);
        }
        tycker.guarded(|tycker| {
            tycker.tasks.push(TyckTask::Term(ty, Switch::Syn));
            let kind = match role {
                | Role::Parameter => self.cbn_annotation_kind(tycker, scope, ty)?,
                | Role::Kind => Some(self.cbn_require_annotation_kind(tycker, scope, ty)?),
                | Role::ThunkedValue | Role::UnwrappedValue => None,
            };
            let ann = if let Some(kind) = kind {
                AnnId::Kind(kind)
            } else {
                let compu_ty = self.cbn_type(tycker, scope, ty)?;
                self.cbn_require_compu_type(tycker, scope, compu_ty)?;
                match role {
                    | Role::UnwrappedValue => {
                        let Some(payload) = compu_ty.destruct_ret_app(tycker) else {
                            return tycker.err(TyckError::TypeExpected {
                                expected: "a positive call-by-name type (Ret _)".to_string(),
                                found: compu_ty,
                            });
                        };
                        AnnId::Type(payload)
                    }
                    | Role::Parameter | Role::ThunkedValue | Role::Kind => {
                        AnnId::Type(cs::Thk(compu_ty).build(tycker, &scope.env))
                    }
                }
            };
            Ok(PreparedAnnotation::Known(ann))
        })
    }

    pub(super) fn check_cbn_pattern<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, source: su::PatId,
        position: CbnPosition<'_>, switch: Switch<AnnId>,
    ) -> Result<CheckedPattern> {
        use CbnPosition as Pos;
        tycker.guarded(|tycker| {
            tycker.tasks.push(TyckTask::Pat(source, switch));
            let mut pattern = CbnPattern::default();
            let head = pattern.inspect(tycker, source, position)?;
            for &(_, ty, _) in &pattern.annotations {
                let error = TyckError::Expressivity(
                    "an annotation inside a call-by-name binder may not mention a variable the same binder introduces",
                );
                pattern.reject_reference(tycker, ty.into(), error)?;
            }
            let mut prepared = HashMap::with_capacity(pattern.annotations.len());
            let mut type_parameter =
                !pattern.declared && matches!(switch, Switch::Ana(AnnId::Kind(_)));
            for &(id, ty, role) in &pattern.annotations {
                let annotation = self.cbn_pattern_annotation(tycker, scope, ty, role)?;
                type_parameter |= matches!(annotation, PreparedAnnotation::Known(AnnId::Kind(_)));
                prepared.insert(id, annotation);
            }
            if type_parameter
                && matches!(position, Pos::Parameter | Pos::Signature { .. })
                && !matches!(tycker.scoped.pats[&head], su::Pattern::Var(_) | su::Pattern::Hole(_))
            {
                return CbnPattern::invalid_shape(tycker, head, Pos::TypeAbstraction);
            }
            if matches!(switch, Switch::Syn) {
                if matches!(position, Pos::Signature { .. }) && !pattern.declared {
                    if let su::Pattern::Ann(su::Ann { ty, .. }) = tycker.scoped.pats[&source] {
                        tycker.tasks.push(TyckTask::Term(ty, Switch::Syn));
                    }
                    return tycker.err(TyckError::Expressivity(
                        "a call-by-name signature needs a declared domain",
                    ));
                }
                if let Some(site) = pattern.missing {
                    tycker.tasks.push(site);
                    return tycker.err(TyckError::Expressivity(
                        "a call-by-name parameter needs an explicit annotation or an expected classifier",
                    ));
                }
            }
            let action = PatternAction::prepared(switch, prepared);
            let checked = TyEnvT::new(scope.env.clone(), source).tyck(tycker, action)?;
            match checked.inner.annotation {
                | PatAnnId::Value(value, _) => {
                    if !matches!(position, Pos::Arm)
                        && !ValuePatternShape::is_irrefutable(tycker, value)
                    {
                        return tycker.err(TyckError::RefutableBinding(source));
                    }
                    if let Pos::Signature { later, body } = position {
                        for entity in
                            later.iter().copied().map(su::EntityId::from).chain([body.into()])
                        {
                            pattern.reject_reference(tycker, entity, TyckError::SortMismatch)?;
                        }
                    }
                }
                | PatAnnId::Type(_, kind)
                    if !matches!(position, Pos::Declaration | Pos::KindDomain) =>
                {
                    self.cbn_require_source_kind(tycker, kind)?;
                }
                | _ => {}
            }
            Ok(checked)
        })
    }

    pub(super) fn cbn_value_scope(
        &self, tycker: &Tycker<'_>, scope: &CbnScope, checked: &CheckedPattern,
    ) -> (ss::VPatId, CbnScope) {
        let (pattern, _) = checked.inner.as_value();
        let defs = self.cbn_pattern_bindings(tycker, pattern);
        (pattern, scope.binding(checked.info.clone(), defs))
    }

    pub(super) fn cbn_close_scope(
        tycker: &mut Tycker<'_>, checked: &CheckedPattern, body: su::TermId, result: ss::TypeId,
    ) -> Result<()> {
        tycker.guarded(|tycker| {
            let mut body = body;
            while let su::Term::Residual(su::Residual(inner)) = tycker.scoped.terms[&body] {
                body = inner;
            }
            tycker.tasks.push(TyckTask::Term(body, Switch::Syn));
            checked.close_scope(tycker, result)
        })
    }
}
