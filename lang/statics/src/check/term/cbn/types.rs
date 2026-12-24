//! Kind and type elaboration for `@[cbn]` blocks.

use super::*;

impl TermChecker<'_> {
    /// Translate a source kind annotation into a core kind (`[[VType]]n = CType`),
    /// returning `Ok(None)` when `annotation` does not denote a kind.
    pub(super) fn cbn_annotation_kind<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, annotation: su::TermId,
    ) -> Result<Option<ss::KindId>> {
        use su::Term as Tm;
        match tycker.scoped.terms[&annotation].to_owned() {
            | Tm::Var(def) => {
                if !matches!(tycker.statics.annotations_var.get(&def), Some(AnnId::Set)) {
                    return Ok(None);
                }
                self.cbn_require_block_name(tycker, scope, annotation, def)?;
                let checked =
                    TyEnvT::new(scope.env.clone(), annotation).tyck(tycker, Action::syn())?;
                Ok(match checked {
                    | TermAnnId::Kind(kind) => Some(kind),
                    | _ => None,
                })
            }
            | Tm::Internal(su::Internal::VType) => self.cbn_sourced(
                tycker,
                annotation,
                |tycker| Ok(Some(ss::CType.build(tycker, &scope.env))),
                |_tycker, kind| kind.map(TermAnnId::Kind),
            ),
            | Tm::Internal(su::Internal::CType) => self.cbn_sourced(
                tycker,
                annotation,
                |tycker| {
                    tycker.err(TyckError::Expressivity(
                        "a call-by-name block may not use `CType`; use `VType`, which elaborates to `CType`",
                    ))
                },
                |_tycker, _kind: &Option<ss::KindId>| None,
            ),
            | Tm::Pi(_) | Tm::Label(_) => self.cbn_sourced(
                tycker,
                annotation,
                |tycker| self.cbn_composite_kind(tycker, scope, annotation),
                |_tycker, kind| kind.map(TermAnnId::Kind),
            ),
            | _ => Ok(None),
        }
    }

    pub(super) fn cbn_composite_kind<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, annotation: su::TermId,
    ) -> Result<Option<ss::KindId>> {
        zydeco_foundation::stack::maybe_grow(|| {
            use su::Term as Tm;
            match tycker.scoped.terms[&annotation].to_owned() {
                | Tm::Pi(su::Pi(binders, codomain)) => {
                    self.cbn_kind_telescope(tycker, scope, &binders, codomain)
                }
                | Tm::Label(su::Label(name, inner)) => {
                    let Some(payload) = self.cbn_annotation_kind(tycker, scope, inner)? else {
                        return Ok(None);
                    };
                    Ok(Some(Alloc::alloc(tycker, ss::Label(name, payload), (), &())))
                }
                | _ => Ok(None),
            }
        })
    }

    pub(super) fn cbn_kind_telescope<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, binders: &[su::PatId],
        codomain: su::TermId,
    ) -> Result<Option<ss::KindId>> {
        let Some(result) = self.cbn_annotation_kind(tycker, scope, codomain)? else {
            return Ok(None);
        };
        let domains = self.cbn_kind_domains(tycker, scope, binders)?;
        Ok(Some(Self::cbn_kind_arrows(tycker, scope, &domains, result)))
    }

    pub(super) fn cbn_kind_domains(
        &self, tycker: &mut Tycker<'_>, scope: &CbnScope, binders: &[su::PatId],
    ) -> Result<Vec<ss::TPatId>> {
        binders
            .iter()
            .map(|&binder| {
                let checked = self.check_cbn_pattern(
                    tycker,
                    scope,
                    binder,
                    CbnPosition::KindDomain,
                    Switch::Syn,
                )?;
                Ok(checked.inner.as_type().0)
            })
            .collect()
    }

    pub(super) fn cbn_kind_arrows(
        tycker: &mut Tycker<'_>, scope: &CbnScope, domains: &[ss::TPatId], result: ss::KindId,
    ) -> ss::KindId {
        domains.iter().rev().fold(result, |tail, pattern| {
            Arrow(tycker.statics.annotations_tpat[pattern], tail).build(tycker, &scope.env)
        })
    }

    pub(super) fn cbn_open_type_binder(
        tycker: &mut Tycker<'_>, scope: &CbnScope, pattern: ss::TPatId,
    ) -> (ss::TypeBinder, CbnScope) {
        let mut env = scope.env.clone();
        let witness: ss::AbstId = Alloc::alloc(tycker, pattern, (), &());
        if let (Some(def), payload_kind) = pattern.try_destruct_def(tycker) {
            let variable: ss::TypeId = Alloc::alloc(tycker, witness, payload_kind, &());
            env += [(def, variable.into())];
        }
        (ss::TypeBinder { pattern, witness }, scope.type_binding(env))
    }

    pub(super) fn cbn_type_abstraction(
        tycker: &mut Tycker<'_>, env: &ss::TyEnv, binder: ss::TypeBinder, body: ss::TypeId,
    ) -> ss::TypeId {
        let kind =
            Arrow(binder.domain_kind(tycker), tycker.statics.type_kind(body)).build(tycker, env);
        Alloc::alloc(tycker, ss::TypeAbstraction { binder, body }, kind, &())
    }

    /// Require a translated call-by-name source type to have core kind `CType`.
    pub(super) fn cbn_require_compu_type<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, ty: ss::TypeId,
    ) -> Result<()> {
        let ctype = ss::CType.build(tycker, &scope.env);
        let actual = tycker.statics.type_kind(ty);
        Lub::lub(ctype, actual, tycker)?;
        Ok(())
    }

    /// `[[exists (X : K) . A]]n = Ret (exists (X : [[K]]n) . Thk [[A]]n)`.
    pub(super) fn cbn_exists<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, binder: su::PatId, body: su::TermId,
    ) -> Result<ss::TypeId> {
        let checked =
            self.check_cbn_pattern(tycker, scope, binder, CbnPosition::Package, Switch::Syn)?;
        let (binder, body_scope) =
            Self::cbn_open_type_binder(tycker, scope, checked.inner.as_type().0);
        let body = self.cbn_type(tycker, &body_scope, body)?;
        self.cbn_require_compu_type(tycker, &body_scope, body)?;
        let body = cs::Thk(body).build(tycker, &body_scope.env);
        let vtype = ss::VType.build(tycker, &scope.env);
        let exists = Alloc::alloc(tycker, ss::Exists::new(binder, body), vtype, &());
        Ok(cs::Ret(exists).build(tycker, &scope.env))
    }

    /// `[[exists (X as S : K) . A]]n = Ret (exists (X as [[S]]n : [[K]]n) . Thk [[A]]n)`.
    pub(super) fn cbn_manifest_exists<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope,
        su::ManifestExists { binder, definition, body }: su::ManifestExists,
    ) -> Result<ss::TypeId> {
        let mut cursor = binder;
        let mut labels = Vec::new();
        let declared = loop {
            match tycker.scoped.pats[&cursor] {
                | su::Pattern::Ann(su::Ann { tm, ty })
                    if matches!(tycker.scoped.terms[&ty], su::Term::Hole(_)) =>
                {
                    cursor = tm
                }
                | su::Pattern::Ann(_) => break true,
                | su::Pattern::Named(su::Named(name, inner)) => {
                    labels.push(name);
                    cursor = inner;
                }
                | _ => break false,
            }
        };
        let (checked, definition) = if declared {
            let checked =
                self.check_cbn_pattern(tycker, scope, binder, CbnPosition::Package, Switch::Syn)?;
            let (pattern, _) = checked.inner.as_type();
            let (_, payload) = pattern.try_destruct_def(tycker);
            (checked, self.cbn_type_against(tycker, scope, definition, payload)?)
        } else {
            let definition = self.cbn_type(tycker, scope, definition)?;
            let payload = tycker.statics.type_kind(definition);
            let kind = labels
                .into_iter()
                .rev()
                .fold(payload, |kind, name| Alloc::alloc(tycker, ss::Label(name, kind), (), &()));
            let checked = self.check_cbn_pattern(
                tycker,
                scope,
                binder,
                CbnPosition::Package,
                Switch::Ana(kind.into()),
            )?;
            (checked, definition)
        };
        let (pattern, _) = checked.inner.as_type();
        let env = checked.info;
        let witness: ss::AbstId = Alloc::alloc(tycker, pattern, (), &());
        let full_definition = pattern.introduce_payload(tycker, definition)?;
        let assigned = TyEnvT::new(env, Assign(pattern, full_definition)).tyck(tycker, ())?;
        let body_scope = scope.type_binding(assigned.info.clone());
        let body = self.cbn_type(tycker, &body_scope, body)?;
        self.cbn_require_compu_type(tycker, &body_scope, body)?;
        let body = cs::Thk(body).build(tycker, &body_scope.env);
        let vtype = ss::VType.build(tycker, &scope.env);
        let exists =
            ss::Exists::with_manifest(ss::TypeBinder { pattern, witness }, definition, body);
        let exists = Alloc::alloc(tycker, exists, vtype, &());
        Ok(cs::Ret(exists).build(tycker, &scope.env))
    }

    pub(super) fn cbn_type_operator<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, binders: &[su::PatId], body: su::TermId,
        against: Option<(ss::KindId, ss::KindId)>,
    ) -> Result<ss::TypeId> {
        let (binder, later) = binders.split_first().expect("a telescope has a binder");
        let switch = against.map_or(Switch::Syn, |(domain, _)| Switch::Ana(domain.into()));
        let checked =
            self.check_cbn_pattern(tycker, scope, *binder, CbnPosition::TypeAbstraction, switch)?;
        let (binder, body_scope) =
            Self::cbn_open_type_binder(tycker, scope, checked.inner.as_type().0);
        let body = match (later, against) {
            | ([], Some((_, codomain))) => {
                self.cbn_type_against(tycker, &body_scope, body, codomain)?
            }
            | ([], None) => self.cbn_type(tycker, &body_scope, body)?,
            | (_, Some((_, codomain))) => {
                let ss::Kind::Arrow(Arrow(next_domain, next_codomain)) =
                    tycker.kind_filled(&codomain)?.to_owned()
                else {
                    return tycker.err(TyckError::KindMismatch);
                };
                self.cbn_type_operator(
                    tycker,
                    &body_scope,
                    later,
                    body,
                    Some((next_domain, next_codomain)),
                )?
            }
            | (_, None) => self.cbn_type_operator(tycker, &body_scope, later, body, None)?,
        };
        Ok(Self::cbn_type_abstraction(tycker, &scope.env, binder, body))
    }

    pub(super) fn cbn_type<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, ty: su::TermId,
    ) -> Result<ss::TypeId> {
        self.cbn_sourced(
            tycker,
            ty,
            |tycker| self.cbn_type_inner(tycker, scope, ty),
            |tycker, translated| {
                let kind = tycker.statics.type_kind(*translated);
                Some(TermAnnId::Type(*translated, kind))
            },
        )
    }

    pub(super) fn cbn_type_against<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, ty: su::TermId, expected: ss::KindId,
    ) -> Result<ss::TypeId> {
        zydeco_foundation::stack::maybe_grow(|| {
            if let su::Term::Named(su::Named(name, inner)) = tycker.scoped.terms[&ty].to_owned()
                && let ss::Kind::Label(Label(label, payload)) =
                    tycker.kind_filled(&expected)?.to_owned()
                && label == name
            {
                let translated = self.cbn_sourced(
                    tycker,
                    ty,
                    |tycker| {
                        let inner = self.cbn_type_against(tycker, scope, inner, payload)?;
                        self.cbn_named_type(tycker, scope, ty, inner)
                    },
                    |tycker, translated| {
                        let kind = tycker.statics.type_kind(*translated);
                        Some(TermAnnId::Type(*translated, kind))
                    },
                )?;
                let actual = tycker.statics.type_kind(translated);
                Lub::lub(expected, actual, tycker)?;
                return Ok(translated);
            }
            let operator = match tycker.scoped.terms[&ty].to_owned() {
                | su::Term::Abs(su::Abs(binders, body)) => match tycker.kind_filled(&expected)? {
                    | ss::Kind::Arrow(Arrow(domain, codomain)) => {
                        Some((binders, body, domain, codomain))
                    }
                    | _ => return tycker.err(TyckError::KindMismatch),
                },
                | _ => None,
            };
            let translated = match operator {
                | Some((binders, body, domain, codomain)) => self.cbn_sourced(
                    tycker,
                    ty,
                    |tycker| {
                        self.cbn_type_operator(
                            tycker,
                            scope,
                            &binders,
                            body,
                            Some((domain, codomain)),
                        )
                    },
                    |tycker, translated| {
                        let kind = tycker.statics.type_kind(*translated);
                        Some(TermAnnId::Type(*translated, kind))
                    },
                )?,
                | None => self.cbn_type(tycker, scope, ty)?,
            };
            let actual = tycker.statics.type_kind(translated);
            Lub::lub(expected, actual, tycker)?;
            Ok(translated)
        })
    }

    pub(super) fn cbn_named_type<'db>(
        &self, tycker: &mut Tycker<'db>, _scope: &CbnScope, ty: su::TermId, inner: ss::TypeId,
    ) -> Result<ss::TypeId> {
        let su::Term::Named(su::Named(name, _)) = tycker.scoped.terms[&ty].to_owned() else {
            unreachable!("named type helper only runs on Named terms")
        };
        let kind = tycker.statics.type_kind(inner);
        let kind_id = Alloc::alloc(tycker, ss::Kind::Label(ss::Label(name, kind)), (), &());
        Ok(Alloc::alloc(tycker, ss::Type::Named(ss::Named(name, inner)), kind_id, &()))
    }

    /// Translate a record field type `#f :: A` into the value type `#f :: Thk [[A]]n`.
    fn cbn_field_value_type<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, name: FieldName, inner: su::TermId,
    ) -> Result<ss::TypeId> {
        let inner = self.cbn_type(tycker, scope, inner)?;
        self.cbn_require_compu_type(tycker, scope, inner)?;
        let thk = cs::Thk(inner).build(tycker, &scope.env);
        let vtype = ss::VType.build(tycker, &scope.env);
        Ok(Alloc::alloc(tycker, ss::Label(name, thk), vtype, &()))
    }

    pub(super) fn cbn_type_inner<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, ty: su::TermId,
    ) -> Result<ss::TypeId> {
        use su::Term as Tm;
        match tycker.scoped.terms[&ty].to_owned() {
            // [[pi p1 ... pn . B]]n = p1' ... pn' . [[B]]n
            | Tm::Pi(su::Pi(binders, body)) => {
                self.cbn_function_computation(tycker, scope, &binders, body)
            }
            | Tm::Sigma(su::Sigma(binder, body)) => self.cbn_exists(tycker, scope, binder, body),
            | Tm::Abs(su::Abs(binders, body)) => {
                self.cbn_type_operator(tycker, scope, &binders, body, None)
            }
            // [[A1 * ... * An]]n = Ret (Thk [[A1]]n * ... * Thk [[An]]n),
            // with direct field labels `#f :: Ai` kept as `#f :: Thk [[Ai]]n`
            // so record projection stays directly reachable beneath `Ret`.
            | Tm::Cons(components) => {
                let components = components
                    .into_iter()
                    .map(|component| match tycker.scoped.terms[&component].to_owned() {
                        | Tm::Label(su::Label(name, inner)) => self.cbn_sourced(
                            tycker,
                            component,
                            |tycker| self.cbn_field_value_type(tycker, scope, name, inner),
                            |tycker, translated| {
                                Some(TermAnnId::Type(
                                    *translated,
                                    tycker.statics.type_kind(*translated),
                                ))
                            },
                        ),
                        | _ => {
                            let component = self.cbn_type(tycker, scope, component)?;
                            self.cbn_require_compu_type(tycker, scope, component)?;
                            Ok(cs::Thk(component).build(tycker, &scope.env))
                        }
                    })
                    .collect::<Result<Vec<_>>>()?;
                let prod = Prod(components).build(tycker, &scope.env);
                Ok(cs::Ret(prod).build(tycker, &scope.env))
            }
            // Strip desugaring's host-kind marker around inline data/codata.
            | Tm::Ann(su::Ann { tm, .. })
                if matches!(tycker.scoped.terms[&tm], Tm::Data(_) | Tm::CoData(_)) =>
            {
                self.cbn_type(tycker, scope, tm)
            }
            | Tm::Ann(su::Ann { tm, ty }) => {
                let declared = self.cbn_require_annotation_kind(tycker, scope, ty)?;
                self.cbn_type_against(tycker, scope, tm, declared)
            }
            // [[data | +Ci : Ai end]]n = Ret (data | +Ci : Thk [[Ai]]n end)
            | Tm::Data(_) => {
                let data = self.cbn_data_value_type(tycker, scope, ty)?;
                Ok(cs::Ret(data).build(tycker, &scope.env))
            }
            // [[codata | .di : Ai end]]n = codata | .di : [[Ai]]n end
            | Tm::CoData(_) => self.cbn_codata_type(tycker, scope, ty),
            // Standalone field type: [[#f :: A]]n = Ret (#f :: Thk [[A]]n)
            | Tm::Label(su::Label(name, inner)) => {
                let label = self.cbn_field_value_type(tycker, scope, name, inner)?;
                Ok(cs::Ret(label).build(tycker, &scope.env))
            }
            | Tm::Named(su::Named(_, inner)) => {
                let inner = self.cbn_type(tycker, scope, inner)?;
                self.cbn_named_type(tycker, scope, ty, inner)
            }
            | Tm::Proj(su::Proj(head, name)) => {
                let head = self.cbn_type(tycker, scope, head)?;
                let head_kind = tycker.statics.type_kind(head);
                let candidate = FieldProjectionResolver::r#type(tycker, head_kind, &name)?;
                let payload_kind = candidate.projected;
                FieldProjectionResolver::project_type(tycker, head, candidate, payload_kind)
            }
            | Tm::ManifestExists(manifest) => self.cbn_manifest_exists(tycker, scope, *manifest),
            | Tm::App(_) => self.cbn_type_app(tycker, scope, ty),
            | Tm::SourceBoundary(_) => self.cbn_reject_import(tycker),
            | _ => self.cbn_leaf_type(tycker, scope, ty),
        }
    }

    /// Inner value type of a `data` declaration: `data | +Ci : Thk [[Ai]]n end`.
    pub(super) fn cbn_data_value_type<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, ty: su::TermId,
    ) -> Result<ss::TypeId> {
        let su::Term::Data(su::Data { arms }) = tycker.scoped.terms[&ty].to_owned() else {
            unreachable!("only a data declaration is translated as one")
        };
        let arms = arms
            .into_iter()
            .map(|su::DataArm { name, param }| {
                let param = self.cbn_type(tycker, scope, param)?;
                self.cbn_require_compu_type(tycker, scope, param)?;
                Ok((name, cs::Thk(param).build(tycker, &scope.env)))
            })
            .collect::<Result<Vec<_>>>()?;
        let vtype = ss::VType.build(tycker, &scope.env);
        let data_id = tycker.statics.datas.alloc(ss::Data::new(arms));
        Ok(Alloc::alloc(tycker, data_id, vtype, &()))
    }

    /// Direct computation type of a `codata` declaration: `codata | .di : [[Ai]]n end`.
    pub(super) fn cbn_codata_type<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, ty: su::TermId,
    ) -> Result<ss::TypeId> {
        let su::Term::CoData(su::CoData { arms }) = tycker.scoped.terms[&ty].to_owned() else {
            unreachable!("only a codata declaration is translated as one")
        };
        let arms = arms
            .into_iter()
            .map(|su::CoDataArm { name, out }| {
                let out = self.cbn_type(tycker, scope, out)?;
                self.cbn_require_compu_type(tycker, scope, out)?;
                Ok((name, out))
            })
            .collect::<Result<Vec<_>>>()?;
        let ctype = ss::CType.build(tycker, &scope.env);
        let codata_id = tycker.statics.codatas.alloc(ss::CoData::new(arms));
        Ok(Alloc::alloc(tycker, codata_id, ctype, &()))
    }

    pub(super) fn cbn_type_app<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, ty: su::TermId,
    ) -> Result<ss::TypeId> {
        let mut arguments = Vec::new();
        let mut head = ty;
        while let su::Term::App(su::App(function, group)) = tycker.scoped.terms[&head].to_owned() {
            arguments.extend(group.into_iter().rev());
            head = function;
        }
        arguments.reverse();
        let operator = self.cbn_type(tycker, scope, head)?;
        let mut remaining = tycker.statics.type_kind(operator);
        let arguments = arguments
            .into_iter()
            .map(|argument| match tycker.kind_filled(&remaining)? {
                | ss::Kind::Arrow(Arrow(domain, codomain)) => {
                    remaining = codomain;
                    self.cbn_type_against(tycker, scope, argument, domain)
                }
                | _ => self.cbn_type(tycker, scope, argument),
            })
            .collect::<Result<Vec<_>>>()?;
        operator.normalize_apps(tycker, arguments)
    }

    /// Provenance guard admitting only closed type-level shapes before synthesis.
    pub(super) fn cbn_classifier_shape<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, ty: su::TermId,
    ) -> Result<()> {
        use su::Term as Tm;
        match tycker.scoped.terms[&ty].to_owned() {
            | Tm::Var(def) => self.cbn_require_block_name(tycker, scope, ty, def),
            | Tm::Internal(_) => Ok(()),
            | Tm::App(su::App(function, arguments)) => {
                self.cbn_classifier_shape(tycker, scope, function)?;
                arguments
                    .into_iter()
                    .try_for_each(|argument| self.cbn_classifier_shape(tycker, scope, argument))
            }
            | Tm::Ann(su::Ann { tm, ty }) => {
                self.cbn_classifier_shape(tycker, scope, tm)?;
                self.cbn_classifier_shape(tycker, scope, ty)
            }
            | Tm::Label(su::Label(_, inner)) => self.cbn_classifier_shape(tycker, scope, inner),
            | Tm::Pi(su::Pi(binders, body)) => {
                for binder in binders {
                    self.cbn_guard_kind_domain(tycker, scope, binder)?;
                }
                self.cbn_classifier_shape(tycker, scope, body)
            }
            | Tm::SourceBoundary(_) => self.cbn_reject_import(tycker),
            | _ => tycker.err(TyckError::Expressivity(
                "a call-by-name source type must be built from names, type application and ascription",
            )),
        }
    }

    pub(super) fn cbn_leaf_type<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, ty: su::TermId,
    ) -> Result<ss::TypeId> {
        self.cbn_classifier_shape(tycker, scope, ty)?;
        if let su::Term::Internal(internal) = tycker.scoped.terms[&ty] {
            Self::cbn_require_source_intrinsic(tycker, internal)?;
            if matches!(internal, su::Internal::Unit | su::Internal::Primitive(_)) {
                let checked = TyEnvT::new(scope.env.clone(), ty).tyck(tycker, Action::syn())?;
                let (prim, _kind) = checked.try_as_type(tycker, TyckError::SortMismatch)?;
                return Ok(cs::Ret(prim).build(tycker, &scope.env));
            }
        }
        let checked = TyEnvT::new(scope.env.clone(), ty).tyck(tycker, Action::syn())?;
        let (ty, _kind) = checked.try_as_type(tycker, TyckError::SortMismatch)?;
        Ok(ty)
    }

    pub(super) fn cbn_require_block_name<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, name: su::TermId, def: DefId,
    ) -> Result<()> {
        if scope.block_names.contains(&def) {
            return Ok(());
        }
        self.cbn_sourced(
            tycker,
            name,
            |tycker| {
                tycker.err(TyckError::Expressivity(
                    "a call-by-name block may not name a type or kind declared outside it",
                ))
            },
            |_tycker, ()| None,
        )
    }

    #[track_caller]
    pub(super) fn cbn_require_source_intrinsic(
        tycker: &mut Tycker<'_>, internal: su::Internal,
    ) -> Result<()> {
        match internal {
            | su::Internal::Unit | su::Internal::Primitive(_) | su::Internal::VType => Ok(()),
            | su::Internal::CType => tycker.err(TyckError::Expressivity(
                "a call-by-name block may not use `CType`; use `VType`, which elaborates to `CType`",
            )),
            | _ => tycker.err(TyckError::Expressivity(
                "an intrinsic inside a call-by-name block must name a primitive source type, `unit`, or `vtype`",
            )),
        }
    }

    /// Every translated source kind in `@[cbn]` is built from `CType`
    /// (the image of `VType`), arrows, and labels.
    pub(super) fn cbn_source_kind<'db>(
        &self, tycker: &mut Tycker<'db>, kind: ss::KindId,
    ) -> Result<bool> {
        Ok(match tycker.kind_filled(&kind)? {
            | ss::Kind::CType(_) => true,
            | ss::Kind::Arrow(Arrow(domain, codomain)) => {
                self.cbn_source_kind(tycker, domain)? && self.cbn_source_kind(tycker, codomain)?
            }
            | ss::Kind::Label(Label(_, payload)) => self.cbn_source_kind(tycker, payload)?,
            | _ => false,
        })
    }

    #[track_caller]
    pub(super) fn cbn_require_source_kind<'db>(
        &self, tycker: &mut Tycker<'db>, kind: ss::KindId,
    ) -> Result<()> {
        if !self.cbn_source_kind(tycker, kind)? {
            tycker.err(TyckError::Expressivity(
                "a call-by-name type binder's kind must be built from VType",
            ))?
        }
        Ok(())
    }

    /// `[[pi p1 ... pn . B]]n = p1' ... pn' . [[B]]n`, where value binders
    /// become `Thk [[A]]n -> ...` and type binders become `forall (X : [[K]]n) . ...`.
    pub(super) fn cbn_function_computation<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, binders: &[su::PatId], body: su::TermId,
    ) -> Result<ss::TypeId> {
        let Some((binder, later)) = binders.split_first() else {
            let result = self.cbn_type(tycker, scope, body)?;
            self.cbn_require_compu_type(tycker, scope, result)?;
            return Ok(result);
        };
        let checked = self.check_cbn_pattern(
            tycker,
            scope,
            *binder,
            CbnPosition::Signature { later, body },
            Switch::Syn,
        )?;
        if let PatAnnId::Type(pattern, _) = checked.inner.annotation {
            let (binder, body_scope) = Self::cbn_open_type_binder(tycker, scope, pattern);
            let inner = self.cbn_function_computation(tycker, &body_scope, later, body)?;
            let ctype = ss::CType.build(tycker, &scope.env);
            return Ok(Alloc::alloc(tycker, ss::Forall(binder, inner), ctype, &()));
        }
        let (_, domain) = checked.inner.as_value();
        let inner = self.cbn_function_computation(tycker, scope, later, body)?;
        Ok(Arrow(domain, inner).build(tycker, &scope.env))
    }
}
