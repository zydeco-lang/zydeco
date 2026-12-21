//! Pattern annotations, leaves, units, and statically checked views.

use super::*;

impl PatternChecker<'_> {
    pub(super) fn check_ann<'db>(
        &self, tycker: &mut Tycker<'db>, pat: su::Ann<su::PatId, su::TermId>,
    ) -> Result<CheckedPattern> {
        let su::Ann { tm, ty } = pat;
        let found = match &self.action.annotations {
            | PatternAnnotations::Synthesize => match self.mk(ty).tyck(tycker, Action::syn())? {
                | TermAnnId::Kind(kind) => kind.into(),
                | TermAnnId::Type(ty, _) => ty.into(),
                | TermAnnId::Hole(_) | TermAnnId::Value(_, _) | TermAnnId::Compu(_, _) => {
                    return tycker.err(TyckError::SortMismatch);
                }
            },
            | PatternAnnotations::Prepared(annotations) => match annotations
                .get(&self.inner)
                .expect("every annotation in a prepared pattern has an interpretation")
            {
                | PreparedAnnotation::Known(ann) => *ann,
                | PreparedAnnotation::Inherit => return self.check_inherited_ann(tycker, tm, ty),
            },
        };
        let ann = match self.action.switch {
            | Switch::Syn => found,
            | Switch::Ana(expected) => tycker.guarded(|tycker| {
                if matches!(self.action.annotations, PatternAnnotations::Prepared(_)) {
                    tycker.tasks.push(TyckTask::Term(ty, Switch::Syn));
                }
                Lub::lub(expected, found, tycker)
            })?,
        };
        self.mk(tm).tyck(tycker, self.action.with_expected(ann))
    }

    fn check_inherited_ann(
        &self, tycker: &mut Tycker<'_>, child: su::PatId, placeholder: su::TermId,
    ) -> Result<CheckedPattern> {
        let checked = self.mk(child).tyck(tycker, self.action.clone())?;
        // A placeholder borrows the classifier. Keep its original source representative.
        let fact = match checked.annotation {
            | PatAnnId::Value(_, ty) => TermAnnId::Type(ty, tycker.statics.type_kind(ty)),
            | PatAnnId::Type(_, kind) => TermAnnId::Kind(kind),
            // Set has no corresponding classifier term.
            | PatAnnId::Kind(_) => return Ok(checked),
        };
        tycker.statics.record_term_annotation(placeholder, fact);
        Ok(checked)
    }

    pub(super) fn check_hole<'db>(
        &self, tycker: &mut Tycker<'db>, pat: su::Hole,
    ) -> Result<CheckedPattern> {
        Ok({
            let su::Hole = pat;
            match self.action.switch {
                | Switch::Syn => tycker.err(TyckError::MissingAnnotation)?,
                | Switch::Ana(ann) => {
                    let ann = PatternLeaf::Hole.materialize(tycker, &self.info, ann);
                    self.mk(PatternCheck::new(ann))
                }
            }
        })
    }

    pub(super) fn check_var<'db>(
        &self, tycker: &mut Tycker<'db>, def: su::DefId,
    ) -> Result<CheckedPattern> {
        Ok({
            let ann = match self.action.switch {
                | Switch::Syn => match tycker.statics.annotations_var.get(&def) {
                    | Some(ann) => ann.to_owned(),
                    | None => PatternVariableStandIn::materialize(tycker, &self.info, self.inner),
                },
                | Switch::Ana(ann) => ann,
            };
            let ann = match ann {
                | AnnId::Set => AnnId::Set,
                | AnnId::Kind(kd) => kd.into(),
                | AnnId::Type(ty) => {
                    let vtype = ss::VType.build(tycker, &self.info);
                    let kd = tycker.statics.type_kind(ty);
                    Lub::lub(vtype, kd, tycker)?;
                    ty.into()
                }
            };
            if let Some(ann_) = tycker.statics.annotations_var.insert_or_get(def, ann) {
                let ann = Lub::lub(ann, ann_, tycker)?;
                tycker.statics.annotations_var.replace_existing(def, ann);
            }

            let ann = PatternLeaf::Variable(def).materialize(tycker, &self.info, ann);
            self.mk(PatternCheck::new(ann))
        })
    }

    pub(super) fn check_view<'db>(
        &self, tycker: &mut Tycker<'db>, function: su::TermId, pattern: su::PatId,
    ) -> Result<CheckedPattern> {
        Ok({
            let function = self.mk(function).tyck(tycker, Action::syn())?;
            let (function, function_ty) = function.try_as_value(tycker, TyckError::SortMismatch)?;
            let function_kind = tycker.statics.type_kind(function_ty);
            let function_ty = function_ty.normalize(tycker, function_kind)?;
            let function_view = function_ty.unroll(tycker)?.subst_env(tycker, &self.info)?;
            let ss::Type::ValPi(pi) = tycker.type_filled(&function_view)?.to_owned() else {
                tycker.err(TyckError::TypeExpected {
                    expected: "a value function with a runtime parameter".to_string(),
                    found: function_view,
                })?
            };
            let ss::ValPi { binder, codomain } = *pi;
            let ss::ValPiBinder::Value(parameter) = binder else {
                tycker.err(TyckError::TypeExpected {
                    expected: "a value function with a runtime parameter".to_string(),
                    found: function_view,
                })?
            };
            let domain = match self.action.switch {
                | Switch::Syn => parameter.domain,
                | Switch::Ana(AnnId::Type(expected)) => {
                    Lub::lub(expected, parameter.domain, tycker)?
                }
                | Switch::Ana(AnnId::Set | AnnId::Kind(_)) => {
                    tycker.err(TyckError::SortMismatch)?
                }
            };
            let (pattern_env, codomain, mut opened) = match parameter.witnesses {
                | None => (self.info.clone(), codomain, Vec::new()),
                | Some(witnesses) => {
                    PackageSignature { domain: parameter.domain, witnesses, codomain }
                        .open_codomain(tycker, &self.info)?
                }
            };
            let nested = TyEnvT::new(pattern_env, pattern)
                .tyck(tycker, self.action.with_expected(codomain.into()))?;
            let (pattern, _) = nested.annotation.try_as_value(tycker, TyckError::SortMismatch)?;
            opened.extend(nested.inner.opened.iter().copied());
            let view_pattern =
                Alloc::alloc(tycker, Box::new(ss::ViewPattern { function, pattern }), domain, &());
            TyEnvT::new(
                nested.info,
                PatternCheck::with_opened(PatAnnId::Value(view_pattern, domain), opened),
            )
        })
    }

    pub(super) fn check_triv<'db>(&self, tycker: &mut Tycker<'db>) -> Result<CheckedPattern> {
        Ok(match self.action.switch {
            | Switch::Syn => {
                let ty = tycker.intrinsics.unit;
                let id = Alloc::alloc(tycker, ss::Triv, ty, &());
                self.mk(PatternCheck::new(PatAnnId::Value(id, ty)))
            }
            | Switch::Ana(AnnId::Type(ana)) => {
                let unit = ss::UnitTy.build(tycker, &self.info);
                let ann = Lub::lub(ana, unit, tycker)?;
                let triv = Alloc::alloc(tycker, ss::Triv, ann, &());
                self.mk(PatternCheck::new(PatAnnId::Value(triv, ann)))
            }
            | Switch::Ana(AnnId::Set | AnnId::Kind(_)) => tycker.err(TyckError::SortMismatch)?,
        })
    }
}
