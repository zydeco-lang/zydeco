//! Type, kind, recursive-group, and sealed-declaration elaboration for `@[cbv]` blocks.

use super::*;

impl TermChecker<'_> {
    /// Omitted classifiers on the bindee are transparent when asking whether
    /// the right side itself denotes a kind.
    pub(super) fn cbv_kind_bindee(
        &self, tycker: &mut Tycker<'_>, scope: &CbvScope, mut bindee: su::TermId,
    ) -> Result<Option<ss::KindId>> {
        while let su::Term::Ann(su::Ann { tm, ty }) = tycker.scoped.terms[&bindee]
            && matches!(tycker.scoped.terms[&ty], su::Term::Hole(_))
        {
            bindee = tm;
        }
        self.cbv_annotation_kind(tycker, scope, bindee)
    }

    /// The kind-binding clause: `[[let K = κ in M]]v = [[M]]v[κ/K]`.
    ///
    /// It emits nothing, as a type binding does, and binds as the host's kind
    /// alias binds: the binder is checked against the set of kinds, and the
    /// name stands for the kind in the tail. A block closed over kinds needs
    /// it, since `VType` named outside is not the block's to name.
    pub(super) fn cbv_kind_binding<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbvScope, binder: su::PatId, kind: ss::KindId,
        tail: su::TermId, expected: Option<ss::TypeId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        let bound = self.check_cbv_pattern(
            tycker,
            scope,
            binder,
            CbvPosition::Declaration,
            Switch::Ana(AnnId::Set),
        )?;
        let pattern = bound.inner.try_as_kind(tycker, TyckError::SortMismatch)?;
        let assigned = TyEnvT::new(bound.info.clone(), Assign(pattern, kind)).tyck(tycker, ())?;
        let tail_scope = scope.type_binding(assigned.info.clone());
        self.cbv_term(tycker, &tail_scope, tail, expected)
    }

    /// The type-binding clause: `[[let X : K = A in M]]v = [[M]]v[[[A]]v/X]`.
    ///
    /// A type binding emits nothing, so the block's computation is the tail's.
    /// What it contributes is an entry in the typing environment, which is why
    /// this mirrors the host's type-alias path rather than the `do` the term
    /// binding compiles to: the name is *inlined*, and every occurrence in the
    /// tail resolves to the translated type.
    ///
    /// This is the only way a block can name a source arrow. `Int -> Int` is
    /// ill-kinded in the host, so no host binding can stand for it; here the
    /// arrow is translated first and the name stands for `Thk (Int -> Ret Int)`.
    pub(super) fn cbv_type_binding<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbvScope, binding: CbvTypeBinding,
        tail: su::TermId, expected: Option<ss::TypeId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        let CbvTypeBinding { binder, source, declared } = binding;
        let translated = self.cbv_type_against(tycker, scope, source, declared)?;
        let bound = self.check_cbv_pattern(
            tycker,
            scope,
            binder,
            CbvPosition::Declaration,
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
        self.cbv_term(tycker, &tail_scope, tail, expected)
    }

    /// The recursive-group clause: sealed definitions that mention themselves
    /// or one another.
    ///
    /// The host admits a cycle only among nominal type definitions with known
    /// kinds, and so does this clause, with the host's own diagnostics: a
    /// value cycle is directed to `let fix`, a transparent `let` in the group
    /// is missing its seal, and a kind that is absent, or that mentions the
    /// group itself, cannot be known before the group is. A group of more
    /// than one member is mutual recursion, and it is translated as the host's
    /// fixpoint checks one: every member is declared before any is defined.
    pub(super) fn cbv_rec_group<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbvScope, group: su::RecGroup,
        expected: Option<ss::TypeId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        let su::RecGroup { definitions, tail } = group;
        // These checks run member by member in the host's order, so each gets
        // the host's diagnostic, and for every member before what only a
        // block requires of one, which `cbv_sealed_bindings` checks. The
        // kind has to be known before the group is, which is also what keeps
        // reading it from synthesizing the group's own name before its binder
        // has been checked.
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
            // A known name is not a known kind: the host requires the
            // annotation to denote one before it asks about the seal. One that
            // reaches outside the block is still reported as that first.
            let Some(annotation) = known else {
                return tycker.err(TyckError::InvalidBindingCycle(binder));
            };
            let Some(kind) = self.cbv_annotation_kind(tycker, scope, annotation)? else {
                self.cbv_classifier_shape(tycker, scope, annotation)?;
                return tycker.err(TyckError::InvalidBindingCycle(binder));
            };
            let Some(sealed) = bindee.syntactically_sealed(tycker) else {
                return tycker.err(TyckError::MissingSeal);
            };
            bindings.push(CbvSealedBinding { binder, sealed, known_kind: Some(kind) });
        }
        self.cbv_sealed_bindings(tycker, scope, bindings, tail, expected)
    }

    /// `[[def X1 : K1 = D1 … def Xn : Kn = Dn in M]]v`: declare every seal,
    /// define each, then translate the tail with each `Xi` denoting its own,
    /// and refuse a tail whose type mentions any of them.
    ///
    /// Every name is bound before any declaration is translated, which is what
    /// lets the members of a group mention themselves and one another. A
    /// `def` that does not mention itself is translated as a group of one,
    /// with a fresh identity.
    ///
    /// A declaration's scope is the rest of its block, so the tail's type is
    /// where it would escape, as an unpack's witness would. Packing the
    /// result as an existential exports it: an abstract package hides the
    /// seal, and a manifest one discloses it and is refused.
    pub(super) fn cbv_sealed_bindings<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbvScope, bindings: Vec<CbvSealedBinding>,
        tail: su::TermId, expected: Option<ss::TypeId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        let (declared_scope, declared) = bindings.into_iter().try_fold(
            (scope.clone(), Vec::new()),
            |(scope, mut declared), binding| {
                let (scope, seal) = self.cbv_declare_seal(tycker, &scope, binding)?;
                declared.push(seal);
                Ok((scope, declared))
            },
        )?;
        let seals = declared
            .into_iter()
            .map(|seal| self.cbv_define_seal(tycker, &declared_scope, seal))
            .collect::<Result<Vec<_>>>()?;
        let (tail, tail_ty) = self.cbv_term(tycker, &declared_scope, tail, expected)?;
        let escaped = seals
            .into_iter()
            .map(|seal| {
                let mentioned = tail_ty.mentions_declaration(tycker, seal);
                Ok((mentioned)?.then_some(seal))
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

    /// Read the classifier and parameters before opening any of their witnesses.
    /// A kind cannot depend on a type parameter. Ascriptions in the body can
    /// refer to earlier parameters and are checked later at their original depth.
    fn cbv_declare_seal<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbvScope, binding: CbvSealedBinding,
    ) -> Result<(CbvScope, CbvDeclaredSeal)> {
        let CbvSealedBinding { binder, sealed, known_kind } = binding;
        use su::Term as Tm;
        let (classifier, mut body) = match tycker.scoped.terms[&sealed].to_owned() {
            | Tm::Ann(su::Ann { tm, ty }) if Self::cbv_declaration_shape(tycker, tm).is_none() => {
                (Some(ty), tm)
            }
            | _ => (None, sealed),
        };
        // `def List (X : VType) : VType = D` desugars to `fn (X : VType) => D`
        // under the kind, so the parameters are the abstractions around `D`.
        // An ascription the author writes at any depth is an ordinary one, kept
        // to be checked where the parameters outside it are bound; the
        // innermost ascription is desugaring's own, around the declaration.
        let mut parameters = Vec::new();
        let mut ascriptions = Vec::new();
        let declaration = loop {
            match tycker.scoped.terms[&body].to_owned() {
                | Tm::Abs(su::Abs(binders, inner)) => {
                    parameters.extend(binders);
                    body = inner;
                }
                | Tm::Ann(su::Ann { tm, .. })
                    if Self::cbv_declaration_shape(tycker, tm).is_some() =>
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
        let Some(shape) = Self::cbv_declaration_shape(tycker, declaration) else {
            return tycker.err(
                TyckError::Expressivity(
                    "a sealed definition inside a call-by-value block declares a data or codata type, possibly under type parameters",
                ));
        };
        let (kind, inferred) = match known_kind {
            | Some(kind) => (kind, Vec::new()),
            | None => self.cbv_definition_kind(tycker, scope, classifier, &parameters)?,
        };
        self.cbv_require_source_kind(tycker, kind)?;
        let (parameters, result) =
            self.cbv_seal_parameters(tycker, scope, &parameters, kind, inferred)?;
        let definition = CbvSealedDefinition { parameters, ascriptions, declaration, shape };
        let seal_kind = match shape {
            | CbvDeclarationShape::Data => kind,
            | CbvDeclarationShape::CoData => {
                let vtype = ss::VType.build(tycker, &scope.env);
                Lub::lub(vtype, result, tycker)?;
                let ctype = ss::CType.build(tycker, &scope.env);
                Self::cbv_kind_arrows(tycker, scope, &definition.parameters, ctype)
            }
        };
        let seal: ss::AbstId = Alloc::alloc(tycker, None::<su::DefId>, seal_kind, &());
        let sealed: ss::TypeId = Alloc::alloc(tycker, seal, seal_kind, &());
        let denoted = match shape {
            | CbvDeclarationShape::Data => sealed,
            | CbvDeclarationShape::CoData => {
                self.cbv_codata_name(tycker, &scope.env, sealed, &definition.parameters)
            }
        };
        let bound = self.check_cbv_pattern(
            tycker,
            scope,
            binder,
            CbvPosition::Declaration,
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
        Ok((declared_scope, CbvDeclaredSeal { seal, seal_kind, def, definition }))
    }

    /// The written prefix supplies expected kinds. The remaining patterns
    /// have already supplied their own domains during inference.
    fn cbv_seal_parameters(
        &self, tycker: &mut Tycker<'_>, scope: &CbvScope, parameters: &[su::PatId],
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
                let bound = self.check_cbv_pattern(
                    tycker,
                    scope,
                    parameter,
                    CbvPosition::TypeAbstraction,
                    Switch::Ana(domain.into()),
                )?;
                checked.push(bound.inner.as_type().0);
            }
            result = rest;
        }
        checked.extend(inferred);
        Ok((checked, result))
    }

    /// Return the kind and the body parameters used to infer its missing suffix.
    fn cbv_definition_kind<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbvScope, classifier: Option<su::TermId>,
        parameters: &[su::PatId],
    ) -> Result<(ss::KindId, Vec<ss::TPatId>)> {
        let Some(classifier) =
            classifier.filter(|id| !matches!(tycker.scoped.terms[id], su::Term::Hole(_)))
        else {
            let inferred = self.cbv_kind_domains(tycker, scope, parameters)?;
            let result = ss::VType.build(tycker, &scope.env);
            return Ok((Self::cbv_kind_arrows(tycker, scope, &inferred, result), inferred));
        };
        if let su::Term::Pi(su::Pi(binders, codomain)) = tycker.scoped.terms[&classifier].to_owned()
            && Self::cbv_result_inferred(tycker, codomain)
        {
            return self.cbv_sourced(
                tycker,
                classifier,
                |tycker| {
                    let domains = self.cbv_kind_domains(tycker, scope, &binders)?;
                    let rest = parameters.get(binders.len()..).unwrap_or_default();
                    let (result, inferred) =
                        self.cbv_definition_kind(tycker, scope, Some(codomain), rest)?;
                    Ok((Self::cbv_kind_arrows(tycker, scope, &domains, result), inferred))
                },
                |_tycker, (kind, _)| Some(TermAnnId::Kind(*kind)),
            );
        }
        Ok((self.cbv_require_annotation_kind(tycker, scope, classifier)?, Vec::new()))
    }

    /// Whether a classifier's result is left to inference: a hole, possibly
    /// after arrows.
    pub(super) fn cbv_result_inferred(tycker: &Tycker<'_>, classifier: su::TermId) -> bool {
        match &tycker.scoped.terms[&classifier] {
            | su::Term::Hole(_) => true,
            | su::Term::Pi(su::Pi(_, codomain)) => Self::cbv_result_inferred(tycker, *codomain),
            | _ => false,
        }
    }

    /// The kind an annotation that must be one denotes. One that is not a kind
    /// goes through the shape guard first, so one reaching outside the block
    /// is reported as that rather than as the wrong sort.
    pub(super) fn cbv_require_annotation_kind<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbvScope, annotation: su::TermId,
    ) -> Result<ss::KindId> {
        match self.cbv_annotation_kind(tycker, scope, annotation)? {
            | Some(kind) => Ok(kind),
            | None => {
                self.cbv_classifier_shape(tycker, scope, annotation)?;
                tycker.err(TyckError::SortMismatch)
            }
        }
    }

    pub(super) fn cbv_declaration_shape(
        tycker: &Tycker<'_>, term: su::TermId,
    ) -> Option<CbvDeclarationShape> {
        match tycker.scoped.terms[&term] {
            | su::Term::Data(_) => Some(CbvDeclarationShape::Data),
            | su::Term::CoData(_) => Some(CbvDeclarationShape::CoData),
            | _ => None,
        }
    }

    /// The second half: `D` translated where every name of its group is
    /// bound, and recorded as what the seal is over.
    pub(super) fn cbv_define_seal<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbvScope, declared: CbvDeclaredSeal,
    ) -> Result<ss::AbstId> {
        let CbvDeclaredSeal { seal, seal_kind, def, definition } = declared;
        let translated = self.cbv_seal_definition(tycker, scope, &definition, 0)?;
        let translated_kind = tycker.statics.type_kind(translated);
        Lub::lub(seal_kind, translated_kind, tycker)?;
        tycker.record_seal(seal, translated);
        // The definition table holds the checked body, which the editor shows
        // as the definition, and the host records the body before sealing it.
        // A `data` body is what the seal is over. A `codata` body is its
        // translation as a source type, the thunk of what the seal is over,
        // which has the source name's kind.
        if let Some(def) = def {
            let body = match definition.shape {
                | CbvDeclarationShape::Data => translated,
                | CbvDeclarationShape::CoData => {
                    Self::cbv_thunk_beneath_parameters(tycker, &scope.env, translated)?
                }
            };
            let _ = tycker.statics.type_definitions.upsert(def, body);
        }
        Ok(seal)
    }

    /// `fn (X1 : K1) … => Thk C` from `fn (X1 : K1) … => C`, keeping each
    /// parameter's binder.
    pub(super) fn cbv_thunk_beneath_parameters(
        tycker: &mut Tycker<'_>, env: &ss::TyEnv, operator: ss::TypeId,
    ) -> Result<ss::TypeId> {
        let filled = tycker.type_filled(&operator);
        let ss::Type::Abs(ss::TypeAbstraction { binder, body }) = (filled)?.to_owned() else {
            return Ok(cs::Thk(operator).build(tycker, env));
        };
        let body = Self::cbv_thunk_beneath_parameters(tycker, env, body)?;
        Ok(Self::cbv_type_abstraction(tycker, env, binder, body))
    }

    /// The type a codata declaration's source name denotes:
    /// `fn (Y1 : K1) … => Thk (σ Y1 …)`, so that `S A` translates to
    /// `Thk (σ A')` by the ordinary application rule.
    pub(super) fn cbv_codata_name<'db>(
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
        let thunk = cs::Thk(applied).build(tycker, env);
        binders
            .into_iter()
            .rev()
            .fold(thunk, |body, binder| Self::cbv_type_abstraction(tycker, env, binder, body))
    }

    /// The seal's definition: each parameter opened at the domain the kind
    /// gives it, and the declaration translated beneath them. A `codata`
    /// declaration is translated without its thunk, since the seal goes
    /// inside it.
    ///
    /// `depth` parameters are open in `scope`.
    pub(super) fn cbv_seal_definition<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbvScope, definition: &CbvSealedDefinition,
        depth: usize,
    ) -> Result<ss::TypeId> {
        let CbvSealedDefinition { parameters, ascriptions, declaration, shape, .. } = definition;
        let (declaration, shape) = (*declaration, *shape);
        // The author's ascriptions at this depth, read where the parameters
        // outside them are bound, and checked as the type clause checks one:
        // against the source kind of what they ascribe, the remaining
        // parameters over `VType`, whichever declaration it is. Read before
        // the parameters were bound, one naming a parameter reached it ahead
        // of its binder.
        for &(_, ascription) in ascriptions.iter().filter(|(at, _)| *at == depth) {
            let ascribed = self.cbv_require_annotation_kind(tycker, scope, ascription)?;
            let vtype = ss::VType.build(tycker, &scope.env);
            let expected = Self::cbv_kind_arrows(tycker, scope, &parameters[depth..], vtype);
            Lub::lub(ascribed, expected, tycker)?;
        }
        let Some(&parameter) = parameters.get(depth) else {
            return match shape {
                | CbvDeclarationShape::Data => self.cbv_type(tycker, scope, declaration),
                | CbvDeclarationShape::CoData => self.cbv_sourced(
                    tycker,
                    declaration,
                    |tycker| self.cbv_codata_type(tycker, scope, declaration),
                    |tycker, translated| {
                        let kind = tycker.statics.type_kind(*translated);
                        Some(TermAnnId::Type(*translated, kind))
                    },
                ),
            };
        };
        let (binder, body_scope) = Self::cbv_open_type_binder(tycker, scope, parameter);
        let body = self.cbv_seal_definition(tycker, &body_scope, definition, depth + 1)?;
        Ok(Self::cbv_type_abstraction(tycker, &scope.env, binder, body))
    }
}
