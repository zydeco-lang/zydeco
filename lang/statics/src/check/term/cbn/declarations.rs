//! Type, kind, recursive-group, and sealed-declaration elaboration for `@[cbn]` blocks.

use super::*;

impl TermChecker<'_> {
    pub(super) fn cbn_kind_bindee(
        &self, tycker: &mut Tycker<'_>, scope: &CbnScope, mut bindee: su::TermId,
    ) -> Result<Option<ss::KindId>> {
        while let su::Term::Ann(su::Ann { tm, ty }) = tycker.scoped.terms[&bindee]
            && matches!(tycker.scoped.terms[&ty], su::Term::Hole(_))
        {
            bindee = tm;
        }
        self.cbn_annotation_kind(tycker, scope, bindee)
    }

    pub(super) fn cbn_kind_binding<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, binder: su::PatId, kind: ss::KindId,
        tail: su::TermId, expected: Option<ss::TypeId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        let bound = self.check_cbn_pattern(
            tycker,
            scope,
            binder,
            CbnPosition::Declaration,
            Switch::Ana(AnnId::Set),
        )?;
        let pattern = bound.inner.try_as_kind(tycker, TyckError::SortMismatch)?;
        let assigned = TyEnvT::new(bound.info.clone(), Assign(pattern, kind)).tyck(tycker, ())?;
        let tail_scope = scope.type_binding(assigned.info.clone());
        self.cbn_term(tycker, &tail_scope, tail, expected)
    }

    pub(super) fn cbn_type_binding<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, binding: CbnTypeBinding,
        tail: su::TermId, expected: Option<ss::TypeId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        let CbnTypeBinding { binder, source, declared } = binding;
        let translated = self.cbn_type_against(tycker, scope, source, declared)?;
        let bound = self.check_cbn_pattern(
            tycker,
            scope,
            binder,
            CbnPosition::Declaration,
            Switch::Ana(declared.into()),
        )?;
        let (pattern, _kind) = bound.inner.as_type();
        let (def, _) = pattern.try_destruct_def(tycker);
        if let Some(def) = def {
            let _ = tycker.statics.type_definitions.upsert(def, translated);
        }
        let assigned =
            TyEnvT::new(bound.info.clone(), Assign(pattern, translated)).tyck(tycker, ())?;
        let tail_scope = scope.type_binding(assigned.info.clone());
        self.cbn_term(tycker, &tail_scope, tail, expected)
    }

    pub(super) fn cbn_rec_group<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, group: su::RecGroup,
        expected: Option<ss::TypeId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        let su::RecGroup { definitions, tail } = group;
        let mut bindings = Vec::with_capacity(definitions.len());
        for su::RecursiveDefinition { binder, bindee } in definitions {
            if BindingCycle::has_value_body(tycker, bindee) {
                tycker.err(TyckError::InvalidBindingCycle(binder))?
            }
            let known = bindee.syntactically_annotated(tycker).filter(|annotation| {
                !matches!(tycker.scoped.terms[annotation], su::Term::Hole(_))
                    && tycker
                        .source_free_variables(annotation)
                        .iter()
                        .all(|definition| tycker.statics.annotations_var.get(definition).is_some())
            });
            let Some(annotation) = known else {
                return tycker.err(TyckError::InvalidBindingCycle(binder));
            };
            let Some(kind) = self.cbn_annotation_kind(tycker, scope, annotation)? else {
                self.cbn_classifier_shape(tycker, scope, annotation)?;
                return tycker.err(TyckError::InvalidBindingCycle(binder));
            };
            let Some(sealed) = bindee.syntactically_sealed(tycker) else {
                return tycker.err(TyckError::MissingSeal);
            };
            bindings.push(CbnSealedBinding { binder, sealed, known_kind: Some(kind) });
        }
        self.cbn_sealed_bindings(tycker, scope, bindings, tail, expected)
    }

    pub(super) fn cbn_sealed_bindings<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, bindings: Vec<CbnSealedBinding>,
        tail: su::TermId, expected: Option<ss::TypeId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        let (declared_scope, declared) = bindings.into_iter().try_fold(
            (scope.clone(), Vec::new()),
            |(scope, mut declared), binding| {
                let (scope, seal) = self.cbn_declare_seal(tycker, &scope, binding)?;
                declared.push(seal);
                Ok((scope, declared))
            },
        )?;
        let seals = declared
            .into_iter()
            .map(|seal| self.cbn_define_seal(tycker, &declared_scope, seal))
            .collect::<Result<Vec<_>>>()?;
        let (tail, tail_ty) = self.cbn_term(tycker, &declared_scope, tail, expected)?;
        let escaped = seals
            .into_iter()
            .map(|seal| {
                let mentioned = tail_ty.mentions_declaration(tycker, seal)?;
                Ok(mentioned.then_some(seal))
            })
            .collect::<Result<Vec<_>>>()?
            .into_iter()
            .flatten()
            .collect::<Vec<_>>();
        if !escaped.is_empty() {
            tycker.err(TyckError::EscapingDeclaration { declarations: escaped, result: tail_ty })?
        }
        Ok((tail, tail_ty))
    }

    fn cbn_declare_seal<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, binding: CbnSealedBinding,
    ) -> Result<(CbnScope, CbnDeclaredSeal)> {
        let CbnSealedBinding { binder, sealed, known_kind } = binding;
        use su::Term as Tm;
        let (classifier, mut body) = match tycker.scoped.terms[&sealed].to_owned() {
            | Tm::Ann(su::Ann { tm, ty }) if Self::cbn_declaration_shape(tycker, tm).is_none() => {
                (Some(ty), tm)
            }
            | _ => (None, sealed),
        };
        let mut parameters = Vec::new();
        let mut ascriptions = Vec::new();
        let declaration = loop {
            match tycker.scoped.terms[&body].to_owned() {
                | Tm::Abs(su::Abs(binders, inner)) => {
                    parameters.extend(binders);
                    body = inner;
                }
                | Tm::Ann(su::Ann { tm, .. })
                    if Self::cbn_declaration_shape(tycker, tm).is_some() =>
                {
                    break tm;
                }
                | Tm::Ann(su::Ann { tm, ty }) => {
                    ascriptions.push((parameters.len(), ty));
                    body = tm;
                }
                | _ => break body,
            }
        };
        let Some(shape) = Self::cbn_declaration_shape(tycker, declaration) else {
            return tycker.err(TyckError::Expressivity(
                "a sealed definition inside a call-by-name block declares a data or codata type, possibly under type parameters",
            ));
        };
        let (kind, inferred) = match known_kind {
            | Some(kind) => (kind, Vec::new()),
            | None => self.cbn_definition_kind(tycker, scope, classifier, &parameters)?,
        };
        self.cbn_require_source_kind(tycker, kind)?;
        let (parameters, result) =
            self.cbn_seal_parameters(tycker, scope, &parameters, kind, inferred)?;
        let definition = CbnSealedDefinition { parameters, ascriptions, declaration, shape };
        // Dual of `@[cbv]`: in `@[cbn]`, `codata` seals directly at `CType`,
        // while `data` seals the inner `VType` definition and the source name
        // wraps applications in `Ret`.
        let seal_kind = match shape {
            | CbnDeclarationShape::CoData => kind,
            | CbnDeclarationShape::Data => {
                let ctype = ss::CType.build(tycker, &scope.env);
                Lub::lub(ctype, result, tycker)?;
                let vtype = ss::VType.build(tycker, &scope.env);
                Self::cbn_kind_arrows(tycker, scope, &definition.parameters, vtype)
            }
        };
        let seal: ss::AbstId = Alloc::alloc(tycker, None::<su::DefId>, seal_kind, &());
        let sealed: ss::TypeId = Alloc::alloc(tycker, seal, seal_kind, &());
        let denoted = match shape {
            | CbnDeclarationShape::CoData => sealed,
            | CbnDeclarationShape::Data => {
                self.cbn_data_name(tycker, &scope.env, sealed, &definition.parameters)
            }
        };
        let bound = self.check_cbn_pattern(
            tycker,
            scope,
            binder,
            CbnPosition::Declaration,
            Switch::Ana(kind.into()),
        )?;
        let (pattern, _kind) = bound.inner.as_type();
        let (def, _) = pattern.try_destruct_def(tycker);
        if let Some(def) = def {
            tycker.statics.abst_hints.insert_new(seal, def);
        }
        let assigned =
            TyEnvT::new(bound.info.clone(), Assign(pattern, denoted)).tyck(tycker, ())?;
        let declared_scope = scope.type_binding(assigned.info.clone());
        Ok((declared_scope, CbnDeclaredSeal { seal, seal_kind, def, definition }))
    }

    fn cbn_seal_parameters(
        &self, tycker: &mut Tycker<'_>, scope: &CbnScope, parameters: &[su::PatId],
        kind: ss::KindId, inferred: Vec<ss::TPatId>,
    ) -> Result<(Vec<ss::TPatId>, ss::KindId)> {
        let prefix = parameters.len() - inferred.len();
        let mut result = kind;
        let mut checked = Vec::with_capacity(parameters.len());
        for (index, &parameter) in parameters.iter().enumerate() {
            let ss::Kind::Arrow(Arrow(domain, rest)) = tycker.kind_filled(&result)? else {
                return tycker.err(TyckError::KindMismatch);
            };
            if index < prefix {
                let bound = self.check_cbn_pattern(
                    tycker,
                    scope,
                    parameter,
                    CbnPosition::TypeAbstraction,
                    Switch::Ana(domain.into()),
                )?;
                checked.push(bound.inner.as_type().0);
            }
            result = rest;
        }
        checked.extend(inferred);
        Ok((checked, result))
    }

    fn cbn_definition_kind<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, classifier: Option<su::TermId>,
        parameters: &[su::PatId],
    ) -> Result<(ss::KindId, Vec<ss::TPatId>)> {
        let Some(classifier) =
            classifier.filter(|id| !matches!(tycker.scoped.terms[id], su::Term::Hole(_)))
        else {
            let inferred = self.cbn_kind_domains(tycker, scope, parameters)?;
            let result = ss::CType.build(tycker, &scope.env);
            return Ok((Self::cbn_kind_arrows(tycker, scope, &inferred, result), inferred));
        };
        if let su::Term::Pi(su::Pi(binders, codomain)) = tycker.scoped.terms[&classifier].to_owned()
            && Self::cbn_result_inferred(tycker, codomain)
        {
            return self.cbn_sourced(
                tycker,
                classifier,
                |tycker| {
                    let domains = self.cbn_kind_domains(tycker, scope, &binders)?;
                    let rest = parameters.get(binders.len()..).unwrap_or_default();
                    let (result, inferred) =
                        self.cbn_definition_kind(tycker, scope, Some(codomain), rest)?;
                    Ok((Self::cbn_kind_arrows(tycker, scope, &domains, result), inferred))
                },
                |_tycker, (kind, _)| Some(TermAnnId::Kind(*kind)),
            );
        }
        Ok((self.cbn_require_annotation_kind(tycker, scope, classifier)?, Vec::new()))
    }

    pub(super) fn cbn_result_inferred(tycker: &Tycker<'_>, classifier: su::TermId) -> bool {
        match &tycker.scoped.terms[&classifier] {
            | su::Term::Hole(_) => true,
            | su::Term::Pi(su::Pi(_, codomain)) => Self::cbn_result_inferred(tycker, *codomain),
            | _ => false,
        }
    }

    pub(super) fn cbn_require_annotation_kind<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, annotation: su::TermId,
    ) -> Result<ss::KindId> {
        match self.cbn_annotation_kind(tycker, scope, annotation)? {
            | Some(kind) => Ok(kind),
            | None => {
                self.cbn_classifier_shape(tycker, scope, annotation)?;
                tycker.err(TyckError::SortMismatch)
            }
        }
    }

    pub(super) fn cbn_declaration_shape(
        tycker: &Tycker<'_>, term: su::TermId,
    ) -> Option<CbnDeclarationShape> {
        match tycker.scoped.terms[&term] {
            | su::Term::Data(_) => Some(CbnDeclarationShape::Data),
            | su::Term::CoData(_) => Some(CbnDeclarationShape::CoData),
            | _ => None,
        }
    }

    pub(super) fn cbn_define_seal<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, declared: CbnDeclaredSeal,
    ) -> Result<ss::AbstId> {
        let CbnDeclaredSeal { seal, seal_kind, def, definition } = declared;
        let translated = self.cbn_seal_definition(tycker, scope, &definition, 0)?;
        let translated_kind = tycker.statics.type_kind(translated);
        Lub::lub(seal_kind, translated_kind, tycker)?;
        tycker.record_seal(seal, translated);
        if let Some(def) = def {
            let body = match definition.shape {
                | CbnDeclarationShape::CoData => translated,
                | CbnDeclarationShape::Data => {
                    Self::cbn_ret_beneath_parameters(tycker, &scope.env, translated)?
                }
            };
            let _ = tycker.statics.type_definitions.upsert(def, body);
        }
        Ok(seal)
    }

    fn cbn_ret_beneath_parameters(
        tycker: &mut Tycker<'_>, env: &ss::TyEnv, operator: ss::TypeId,
    ) -> Result<ss::TypeId> {
        let filled = tycker.type_filled(&operator)?.to_owned();
        let ss::Type::Abs(ss::TypeAbstraction { binder, body }) = filled else {
            return Ok(cs::Ret(operator).build(tycker, env));
        };
        let body = Self::cbn_ret_beneath_parameters(tycker, env, body)?;
        Ok(Self::cbn_type_abstraction(tycker, env, binder, body))
    }

    /// Denotation of a sealed `data` name: `fn (Y1 : K1) ... => Ret (σ Y1 ...)`.
    fn cbn_data_name<'db>(
        &self, tycker: &mut Tycker<'db>, env: &ss::TyEnv, sealed: ss::TypeId,
        parameters: &[ss::TPatId],
    ) -> ss::TypeId {
        let (applied, binders) =
            parameters.iter().fold((sealed, Vec::new()), |(applied, mut binders), parameter| {
                let domain = tycker.statics.annotations_tpat[parameter];
                let pattern: ss::TPatId = cs::Pat(ss::Hole, domain).build(tycker, env);
                let witness: ss::AbstId = Alloc::alloc(tycker, pattern, (), &());
                let variable: ss::TypeId = Alloc::alloc(tycker, witness, domain, &());
                binders.push(ss::TypeBinder { pattern, witness });
                (App(applied, variable).build(tycker, env), binders)
            });
        let returner = cs::Ret(applied).build(tycker, env);
        binders
            .into_iter()
            .rev()
            .fold(returner, |body, binder| Self::cbn_type_abstraction(tycker, env, binder, body))
    }

    pub(super) fn cbn_seal_definition<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, definition: &CbnSealedDefinition,
        depth: usize,
    ) -> Result<ss::TypeId> {
        let CbnSealedDefinition { parameters, ascriptions, declaration, shape } = definition;
        let (declaration, shape) = (*declaration, *shape);
        for &(_, ascription) in ascriptions.iter().filter(|(at, _)| *at == depth) {
            let ascribed = self.cbn_require_annotation_kind(tycker, scope, ascription)?;
            let ctype = ss::CType.build(tycker, &scope.env);
            let expected = Self::cbn_kind_arrows(tycker, scope, &parameters[depth..], ctype);
            Lub::lub(ascribed, expected, tycker)?;
        }
        let Some(&parameter) = parameters.get(depth) else {
            return match shape {
                | CbnDeclarationShape::Data => self.cbn_sourced(
                    tycker,
                    declaration,
                    |tycker| self.cbn_data_value_type(tycker, scope, declaration),
                    |tycker, translated| {
                        let kind = tycker.statics.type_kind(*translated);
                        Some(TermAnnId::Type(*translated, kind))
                    },
                ),
                | CbnDeclarationShape::CoData => self.cbn_type(tycker, scope, declaration),
            };
        };
        let (binder, body_scope) = Self::cbn_open_type_binder(tycker, scope, parameter);
        let body = self.cbn_seal_definition(tycker, &body_scope, definition, depth + 1)?;
        Ok(Self::cbn_type_abstraction(tycker, &scope.env, binder, body))
    }
}
