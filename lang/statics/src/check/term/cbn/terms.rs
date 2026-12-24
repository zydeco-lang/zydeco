//! Term elaboration for `@[cbn]` blocks.

use super::*;

impl TermChecker<'_> {
    fn cbn_meets_expectation<'db>(
        &self, tycker: &mut Tycker<'db>, synthesized: ss::TypeId, expected: Option<ss::TypeId>,
    ) -> Result<()> {
        let Some(expected) = expected else { return Ok(()) };
        Lub::lub(expected, synthesized, tycker)?;
        Ok(())
    }

    fn cbn_fresh_binder(
        tycker: &mut Tycker<'_>, scope: &CbnScope, name: &str, ty: ss::TypeId,
    ) -> (ss::VPatId, DefId) {
        let binder: ss::VPatId = cs::Pat(name, ty).build(tycker, &scope.env);
        let (def, _) = binder.try_destruct_def(tycker);
        (binder, def.expect("a named binder is a definition"))
    }

    fn cbn_bind_fresh<'db>(
        tycker: &mut Tycker<'db>, scope: &CbnScope, name: &str, bindee: ss::CompuId,
        returned: ss::TypeId, tail: impl FnOnce(&mut Tycker<'db>, DefId) -> Result<ss::CompuId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        let (binder, def) = Self::cbn_fresh_binder(tycker, scope, name, returned);
        let tail = tail(tycker, def)?;
        let ty = tycker.statics.annotations_compu[&tail];
        let compu = Alloc::alloc(tycker, ss::Bind { binder, bindee, tail }, ty, &());
        Ok((compu, ty))
    }

    /// Translate a source term directly into a core computation of type `[[A]]n`.
    pub(super) fn cbn_term<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, term: su::TermId,
        expected: Option<ss::TypeId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        self.cbn_sourced(
            tycker,
            term,
            |tycker| {
                let (compu, ty) = self.cbn_term_inner(tycker, scope, term, expected)?;
                self.cbn_meets_expectation(tycker, ty, expected)?;
                Ok((compu, ty))
            },
            |_tycker, (compu, ty)| Some(TermAnnId::Compu(*compu, *ty)),
        )
    }

    #[allow(clippy::too_many_lines)]
    fn cbn_term_inner<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, term: su::TermId,
        expected: Option<ss::TypeId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        use su::Term as Tm;
        match tycker.scoped.terms[&term].to_owned() {
            // [[x]]n = ! x
            | Tm::Var(def) => self.cbn_var(tycker, scope, term, def),
            // [[lit]]n = ret lit, [[()]]n = ret ()
            | Tm::Lit(_) | Tm::Triv(_) => {
                let val_expected = expected.and_then(|exp| exp.destruct_ret_app(tycker));
                let (value, val_ty) = self.cbn_reuse_check(tycker, scope, term, val_expected)?;
                let compu = Return(value).build(tycker, &scope.env);
                let returner = cs::Ret(val_ty).build(tycker, &scope.env);
                Ok((compu, returner))
            }
            // [[_]]n = _ at the expected computation type
            | Tm::Hole(_) => {
                let Some(expected) = expected else { tycker.err(TyckError::MissingAnnotation)? };
                let compu = Alloc::alloc(tycker, ss::Computation::Hole(ss::Hole), expected, &());
                Ok((compu, expected))
            }
            // [[fn p1 ... pn => e]]n = fn p1' ... pn' => [[e]]n
            | Tm::Abs(su::Abs(binders, body)) => {
                let compu = self.cbn_abstraction(tycker, scope, &binders, body, expected)?;
                let ty = tycker.statics.annotations_compu[&compu];
                Ok((compu, ty))
            }
            // [[e e1 ... en]]n applies unevaluated thunks `{ [[ei]]n }` and types `[[Ti]]n`.
            | Tm::App(su::App(source_func, source_args)) => {
                self.cbn_app(tycker, scope, source_func, source_args)
            }
            | Tm::Ann(su::Ann { tm, ty }) => {
                let inner = if matches!(tycker.scoped.terms[&ty], Tm::Hole(_)) {
                    expected
                } else {
                    let authored = self.cbn_type(tycker, scope, ty)?;
                    self.cbn_require_compu_type(tycker, scope, authored)?;
                    if let Some(outer) = expected {
                        Lub::lub(outer, authored, tycker)?;
                    }
                    Some(authored)
                };
                self.cbn_term(tycker, scope, tm, inner)
            }
            | Tm::Meta(annotated) if matches!(annotated.meta, su::ResolvedMeta::Debug(_)) => {
                let su::MetaTerm { meta, body } = *annotated;
                let su::ResolvedMeta::Debug(metadata) = meta else { unreachable!() };
                let (compu, ty) = self.cbn_term(tycker, scope, body, expected)?;
                tycker
                    .observations
                    .push(TyckObservation::Debug { metadata, result: TermAnnId::Compu(compu, ty) });
                Ok((compu, ty))
            }
            // [[(e1, ..., en)]]n = ret ({ [[e1]]n }, ..., { [[en]]n })
            // (with `#f = e` kept as `#f = { [[e]]n }`, or existential pack when expected).
            | Tm::Cons(components) => self.cbn_cons(tycker, scope, components, expected),
            // Standalone field: [[#f = e]]n = ret (#f = { [[e]]n })
            | Tm::Named(su::Named(name, inner)) => {
                let wanted =
                    expected.and_then(|exp| exp.destruct_ret_app(tycker)).and_then(|inner_ty| {
                        match tycker.type_filled(&inner_ty).ok().map(|ty| ty.to_owned()) {
                            | Some(ss::Type::Label(Label(found, payload))) if found == name => {
                                payload.destruct_thk_app(tycker)
                            }
                            | _ => None,
                        }
                    });
                let (inner_compu, inner_ty) = self.cbn_term(tycker, scope, inner, wanted)?;
                let thunk = Thunk(inner_compu).build(tycker, &scope.env);
                let thk_ty = cs::Thk(inner_ty).build(tycker, &scope.env);
                let vtype = ss::VType.build(tycker, &scope.env);
                let label_ty = Alloc::alloc(tycker, ss::Label(name, thk_ty), vtype, &());
                let named = Alloc::alloc(tycker, ss::Named(name, thunk), label_ty, &());
                let compu = Return(named).build(tycker, &scope.env);
                let returner = cs::Ret(label_ty).build(tycker, &scope.env);
                Ok((compu, returner))
            }
            // [[e/f]]n = do r <- [[e]]n; ! (r/f)
            | Tm::Proj(su::Proj(head, name)) => {
                let (bindee, bindee_ty) = self.cbn_term(tycker, scope, head, None)?;
                let Some(head_ty) = bindee_ty.destruct_ret_app(tycker) else {
                    tycker.err(TyckError::TypeExpected {
                        expected: "a record or tuple (Ret _)".to_string(),
                        found: bindee_ty,
                    })?
                };
                let candidate =
                    FieldProjectionResolver::value_term(tycker, &scope.env, head_ty, &name)?;
                let target = FieldProjectionResolver::value_target(&candidate);
                let projected_ty = candidate.projected;
                let Some(field_compu_ty) = projected_ty.destruct_thk_app(tycker) else {
                    tycker.err(TyckError::Expressivity(
                        "a call-by-name projected field must hold a suspended computation",
                    ))?
                };
                Self::cbn_bind_fresh(tycker, scope, "record", bindee, head_ty, |tycker, def| {
                    let record: ss::ValueId = def.build(tycker, &scope.env);
                    let field = ss::ResolvedField { name, target };
                    let projected: ss::ValueId =
                        Alloc::alloc(tycker, ss::Proj(record, field), projected_ty, &());
                    Ok(Alloc::alloc(
                        tycker,
                        ss::Computation::Force(ss::Force(projected)),
                        field_compu_ty,
                        &(),
                    ))
                })
            }
            // [[+C e]]n = ret (+C { [[e]]n })
            | Tm::Ctor(su::Ctor(name, payload)) => {
                let Some(expected) = expected else { tycker.err(TyckError::MissingAnnotation)? };
                let (data_ty, data_id, arm_ty) =
                    self.cbn_data_arm(tycker, scope, expected, &name)?;
                let Some(payload_expected) = arm_ty.destruct_thk_app(tycker) else {
                    tycker.err(TyckError::Expressivity(
                        "a call-by-name data constructor arm must be a suspended computation",
                    ))?
                };
                let (payload_compu, _) =
                    self.cbn_term(tycker, scope, payload, Some(payload_expected))?;
                let thunk = Thunk(payload_compu).build(tycker, &scope.env);
                let ctor =
                    Alloc::alloc(tycker, ss::Value::Ctor(ss::Ctor(name, thunk)), data_ty, &());
                let _ = tycker.statics.data_hints.upsert(ctor, data_id);
                let compu = Return(ctor).build(tycker, &scope.env);
                Ok((compu, expected))
            }
            // [[comatch | .di => ei end]]n = comatch | .di => [[ei]]n end
            | Tm::CoMatchClauses(su::CoMatchClauses { clauses }) => {
                let Some(expected) = expected else { tycker.err(TyckError::MissingAnnotation)? };
                let (codata_id, fields) = self.cbn_codata(tycker, scope, expected)?;
                let mut comatchers = Vec::with_capacity(clauses.len());
                for su::CoPatternClause { spine, tail } in clauses {
                    let su::CoPatternItem::Dtor(dtor) = spine.head else {
                        tycker.err(TyckError::Expressivity(
                            "a call-by-name comatch clause must begin with an observation",
                        ))?
                    };
                    if !spine.tail.is_empty() {
                        tycker.err(TyckError::Expressivity(
                            "an interleaved call-by-name copattern is not translated yet",
                        ))?
                    }
                    let Some(field) = fields.get(&dtor) else {
                        tycker.err(TyckError::UnknownCoDataDestructor(dtor))?
                    };
                    let (tail, _) = self.cbn_term(tycker, scope, tail, Some(field))?;
                    comatchers.push(ss::CoMatcher { dtor, tail });
                }
                let compu = Alloc::alloc(
                    tycker,
                    ss::Computation::CoMatch(ss::CoMatch { arms: comatchers }),
                    expected,
                    &(),
                );
                let _ = tycker.statics.codata_hints.upsert(compu, codata_id);
                Ok((compu, expected))
            }
            // [[e.d]]n = ([[e]]n) .d
            | Tm::Dtor(su::Dtor(body, dtor)) => {
                let (bindee, ty) = self.cbn_term(tycker, scope, body, None)?;
                let (codata_id, fields) = self.cbn_codata(tycker, scope, ty)?;
                let Some(field) = fields.get(&dtor) else {
                    tycker.err(TyckError::UnknownCoDataDestructor(dtor))?
                };
                let _ = tycker.statics.codata_hints.upsert(bindee, codata_id);
                let compu =
                    Alloc::alloc(tycker, ss::Computation::Dtor(ss::Dtor(bindee, dtor)), field, &());
                Ok((compu, field))
            }
            // [[match e | +Ci pi => Ni end]]n = do s <- [[e]]n; match s | +Ci pi => [[Ni]]n end
            | Tm::Match(arms) => self.cbn_match(tycker, scope, term, arms, expected),
            | Tm::Let(binding) => self.cbn_let(tycker, scope, *binding, expected),
            | Tm::Block(su::Block(body)) => {
                let inference = InferenceRegion::enter(tycker);
                let translated = self.cbn_term(tycker, scope, body, expected)?;
                inference.close(tycker)?;
                Ok(translated)
            }
            | Tm::Residual(su::Residual(body)) => self.cbn_term(tycker, scope, body, expected),
            | Tm::RecGroup(group) => self.cbn_rec_group(tycker, scope, group, expected),
            | Tm::Seal(_) => tycker.err(TyckError::Expressivity(
                "applicative sealing is not supported inside `@[cbn]` blocks",
            )),
            | Tm::SourceBoundary(_) => self.cbn_reject_import(tycker),
            | _ => tycker.err(TyckError::Expressivity(
                "this form is not supported inside a call-by-name block yet",
            )),
        }
    }

    fn cbn_var<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, term: su::TermId, def: DefId,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        if !scope.bound.contains(&def) {
            let checked = TyEnvT::new(scope.env.clone(), term).tyck(tycker, Action::syn())?;
            let message = match checked {
                | TermAnnId::Type(_, _) | TermAnnId::Kind(_) => {
                    "a call-by-name block may not use a type as a term; a type binding is written `let X : VType = A`"
                }
                | _ => "a call-by-name block may not refer to a variable bound outside it",
            };
            tycker.err(TyckError::Expressivity(message))?
        }
        let (value, thk_ty) = self.cbn_reuse_check(tycker, scope, term, None)?;
        let Some(compu_ty) = thk_ty.destruct_thk_app(tycker) else {
            tycker.err(TyckError::Expressivity(
                "a call-by-name variable must hold a suspended computation",
            ))?
        };
        let forced = Alloc::alloc(tycker, ss::Computation::Force(ss::Force(value)), compu_ty, &());
        Ok((forced, compu_ty))
    }

    fn cbn_app<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, source_func: su::TermId,
        source_args: Vec<su::TermId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        let mut call = self.cbn_term(tycker, scope, source_func, None)?;
        let mut arguments = std::collections::VecDeque::from(source_args);
        while !arguments.is_empty() {
            let (func, func_ty) = call;
            call = self.cbn_call(tycker, scope, func, func_ty, &mut arguments)?;
        }
        Ok(call)
    }

    fn cbn_call<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, mut call: ss::CompuId,
        mut residual: ss::TypeId, arguments: &mut std::collections::VecDeque<su::TermId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        let not_a_function = TyckError::Expressivity(
            "only a call-by-name function can be applied inside a call-by-name block",
        );
        let mut applied = false;
        while let Some(&argument) = arguments.front() {
            if let Some((binder, _)) = residual.destruct_forall_binder(tycker) {
                arguments.pop_front();
                let domain = binder.domain_kind(tycker);
                let argument = self.cbn_type_against(tycker, scope, argument, domain)?;
                call = App(call, cs::Ty(argument)).build(tycker, &scope.env);
            } else if let Some((domain, _)) = residual.destruct_arrow(tycker) {
                arguments.pop_front();
                let Some(arg_expected) = domain.destruct_thk_app(tycker) else {
                    tycker.err(not_a_function)?
                };
                let (arg_compu, arg_ty) =
                    self.cbn_term(tycker, scope, argument, Some(arg_expected))?;
                let thunk = Thunk(arg_compu).build(tycker, &scope.env);
                let thunk_ty = cs::Thk(arg_ty).build(tycker, &scope.env);
                Lub::lub(domain, thunk_ty, tycker)?;
                call = App(call, thunk).build(tycker, &scope.env);
            } else {
                break;
            }
            residual = tycker.statics.annotations_compu[&call];
            applied = true;
        }
        if !applied {
            tycker.err(not_a_function)?;
        }
        Ok((call, residual))
    }

    fn cbn_abstraction<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, binders: &[su::PatId], body: su::TermId,
        wanted: Option<ss::TypeId>,
    ) -> Result<ss::CompuId> {
        let Some((binder, later)) = binders.split_first() else {
            let takes_more = wanted.is_some_and(|wanted| {
                wanted.destruct_arrow(tycker).is_some()
                    || wanted.destruct_forall_binder(tycker).is_some()
            });
            if takes_more {
                tycker.err(TyckError::Expressivity(
                    "the expected type takes more parameters at once than this call-by-name function; group them, as in `fn x y => e`",
                ))?
            }
            let (body, _) = self.cbn_term(tycker, scope, body, wanted)?;
            return Ok(body);
        };
        if wanted.is_some_and(|wanted| wanted.destruct_ret_app(tycker).is_some()) {
            tycker.err(TyckError::Expressivity(
                "the expected type takes fewer parameters at once than this call-by-name function; nest the rest, as in `fn x => fn y => e`",
            ))?
        }
        let quantifier = wanted.and_then(|ty| ty.destruct_forall_binder(tycker));
        let arrow = wanted.and_then(|ty| ty.destruct_arrow(tycker));
        if self.cbn_is_direct_binder(tycker, *binder) {
            let switch = match (&quantifier, arrow) {
                | (Some((q_binder, _)), _) => Switch::Ana(q_binder.domain_kind(tycker).into()),
                | (_, Some((domain, _))) => Switch::Ana(domain.into()),
                | _ => Switch::Syn,
            };
            let checked =
                self.check_cbn_pattern(tycker, scope, *binder, CbnPosition::Parameter, switch)?;
            if let PatAnnId::Type(pattern, kind) = checked.inner.annotation {
                let (t_binder, body_scope) = Self::cbn_open_type_binder(tycker, scope, pattern);
                let wanted = match quantifier {
                    | Some((quantifier, quantified)) => {
                        let argument: ss::TypeId =
                            Alloc::alloc(tycker, t_binder.witness, kind, &());
                        let payload = quantifier.pattern.bind_argument(tycker, argument)?;
                        Some(quantified.subst_abst(tycker, (quantifier.witness, payload))?)
                    }
                    | None => None,
                };
                let inner = self.cbn_abstraction(tycker, &body_scope, later, body, wanted)?;
                let body_ty = tycker.statics.annotations_compu[&inner];
                let ctype = ss::CType.build(tycker, &scope.env);
                let ty = Alloc::alloc(tycker, ss::Forall(t_binder, body_ty), ctype, &());
                return Ok(Alloc::alloc(tycker, ss::Abs(pattern, inner), ty, &()));
            }
            let (pattern, body_scope) = self.cbn_value_scope(tycker, scope, &checked);
            let inner = self.cbn_abstraction(
                tycker,
                &body_scope,
                later,
                body,
                arrow.map(|(_, rest)| rest),
            )?;
            let result = tycker.statics.annotations_compu[&inner];
            Self::cbn_close_scope(tycker, &checked, body, result)?;
            return Ok(Abs(pattern, |_: ss::VPatId| inner).build(tycker, &scope.env));
        }
        // Structured parameter (e.g. `(x, y)`, `()`, `#f = x`): bind a fresh
        // thunked parameter `arg` and force-match it at entry.
        let param_ty = if let Some(ann_ty) = self.cbn_outer_pattern_annotation(tycker, *binder) {
            let compu_ty = self.cbn_type(tycker, scope, ann_ty)?;
            self.cbn_require_compu_type(tycker, scope, compu_ty)?;
            let thk_ty = cs::Thk(compu_ty).build(tycker, &scope.env);
            if let Some((domain, _)) = arrow {
                Lub::lub(domain, thk_ty, tycker)?;
            }
            thk_ty
        } else if let Some((domain, _)) = arrow {
            domain
        } else {
            tycker.err(TyckError::Expressivity(
                "a call-by-name parameter needs an explicit annotation or an expected classifier",
            ))?
        };
        let Some(inner_ret_ty) = param_ty.destruct_thk_app(tycker) else {
            tycker.err(TyckError::Expressivity(
                "a call-by-name parameter must hold a suspended computation",
            ))?
        };
        let unrolled_ret = inner_ret_ty.unroll(tycker)?.subst_env(tycker, &scope.env)?;
        let Some(payload_ty) = unrolled_ret.destruct_ret_app(tycker) else {
            tycker.err(TyckError::TypeExpected {
                expected: "a positive call-by-name parameter type (Ret _)".to_string(),
                found: inner_ret_ty,
            })?
        };
        let checked = self.check_cbn_pattern(
            tycker,
            scope,
            *binder,
            CbnPosition::DestructuringBinding,
            Switch::Ana(payload_ty.into()),
        )?;
        let (inner_pat, body_scope) = self.cbn_value_scope(tycker, scope, &checked);
        let inner =
            self.cbn_abstraction(tycker, &body_scope, later, body, arrow.map(|(_, rest)| rest))?;
        let result = tycker.statics.annotations_compu[&inner];
        Self::cbn_close_scope(tycker, &checked, body, result)?;
        let (arg_pat, arg_def) = Self::cbn_fresh_binder(tycker, scope, "arg", param_ty);
        let arg_val: ss::ValueId = arg_def.build(tycker, &scope.env);
        let forced =
            Alloc::alloc(tycker, ss::Computation::Force(ss::Force(arg_val)), inner_ret_ty, &());
        let matched = Alloc::alloc(
            tycker,
            ss::Computation::Do(ss::Bind { binder: inner_pat, bindee: forced, tail: inner }),
            result,
            &(),
        );
        Ok(Abs(arg_pat, |_: ss::VPatId| matched).build(tycker, &scope.env))
    }

    fn cbn_expected_components(
        &self, tycker: &mut Tycker<'_>, expected: Option<ss::TypeId>, arity: usize,
    ) -> Vec<Option<ss::TypeId>> {
        let components = expected
            .and_then(|expected| expected.destruct_ret_app(tycker))
            .and_then(|inner| tycker.type_filled(&inner).ok().map(|ty| ty.to_owned()))
            .and_then(|filled| match filled {
                | ss::Type::Prod(Prod(components)) => Some(components),
                | _ => None,
            })
            .filter(|components| components.len() == arity);
        match components {
            | Some(components) => components.into_iter().map(Some).collect(),
            | None => vec![None; arity],
        }
    }

    fn cbn_pack_telescope<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, components: &[su::TermId],
        expected: Option<ss::TypeId>,
    ) -> Result<Option<(Vec<ss::TypeId>, ss::TypeId, ss::TypeId, usize)>> {
        let Some(expected) = expected else { return Ok(None) };
        let Some(inner_expected) = expected.destruct_ret_app(tycker) else { return Ok(None) };
        let mut witnesses = Vec::new();
        let mut body_ty = inner_expected;
        let mut index = 0;
        loop {
            let filled = tycker.type_filled(&body_ty).ok().map(|ty| ty.to_owned());
            let Some(ss::Type::Exists(exists)) = filled else { break };
            let Some(&item) = components.get(index) else { break };
            let ss::Exists { binder, mode, body } = *exists;
            let domain = binder.domain_kind(tycker);
            let witness = self.cbn_type_against(tycker, scope, item, domain)?;
            let payload = binder.pattern.bind_argument(tycker, witness)?;
            let payload = match mode {
                | ss::ExistsMode::Abstract => payload,
                | ss::ExistsMode::Manifest(definition) => Lub::lub(definition, payload, tycker)?,
            };
            body_ty = body.subst_abst(tycker, (binder.witness, payload))?;
            witnesses.push(witness);
            index += 1;
        }
        if witnesses.is_empty() {
            return Ok(None);
        }
        if index >= components.len() {
            tycker.err(TyckError::Expressivity(
                "a call-by-name package needs a payload after its witnesses",
            ))?
        }
        Ok(Some((witnesses, body_ty, inner_expected, index)))
    }

    fn cbn_cons<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, components: Vec<su::TermId>,
        expected: Option<ss::TypeId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        if let Some((witnesses, body_thk_ty, inner_expected, index)) =
            self.cbn_pack_telescope(tycker, scope, &components, expected)?
        {
            let expected = expected.expect("a telescope was peeled from an expectation");
            let Some(payload_expected) = body_thk_ty.destruct_thk_app(tycker) else {
                tycker.err(TyckError::Expressivity(
                    "a call-by-name existential body must be a suspended computation",
                ))?
            };
            let rest = &components[index..];
            let (payload_compu, _) = if let [only] = rest {
                self.cbn_term(tycker, scope, *only, Some(payload_expected))?
            } else {
                self.cbn_cons(tycker, scope, rest.to_vec(), Some(payload_expected))?
            };
            let payload_thunk = Thunk(payload_compu).build(tycker, &scope.env);
            let witnesses = witnesses.into_iter().map(ss::StaticTermId::from).collect::<Vec<_>>();
            let pack = Alloc::alloc(tycker, ConsN(witnesses, payload_thunk), inner_expected, &());
            let compu = Return(pack).build(tycker, &scope.env);
            return Ok((compu, expected));
        }

        let wanted = self.cbn_expected_components(tycker, expected, components.len());
        let mut values = Vec::with_capacity(components.len());
        let mut types = Vec::with_capacity(components.len());
        let vtype = ss::VType.build(tycker, &scope.env);
        for (component, wanted) in components.into_iter().zip(wanted) {
            if let su::Term::Named(su::Named(name, inner)) =
                tycker.scoped.terms[&component].to_owned()
            {
                let field_wanted = wanted.and_then(|exp| {
                    match tycker.type_filled(&exp).ok().map(|ty| ty.to_owned()) {
                        | Some(ss::Type::Label(Label(found, payload))) if found == name => {
                            payload.destruct_thk_app(tycker)
                        }
                        | _ => None,
                    }
                });
                let (inner_compu, inner_ty) = self.cbn_term(tycker, scope, inner, field_wanted)?;
                let thunk = Thunk(inner_compu).build(tycker, &scope.env);
                let thk_ty = cs::Thk(inner_ty).build(tycker, &scope.env);
                let label_ty = Alloc::alloc(tycker, ss::Label(name, thk_ty), vtype, &());
                let named = Alloc::alloc(tycker, ss::Named(name, thunk), label_ty, &());
                values.push(named);
                types.push(label_ty);
            } else {
                let comp_wanted = wanted.and_then(|exp| exp.destruct_thk_app(tycker));
                let (comp_compu, comp_ty) = self.cbn_term(tycker, scope, component, comp_wanted)?;
                let thunk = Thunk(comp_compu).build(tycker, &scope.env);
                let thk_ty = cs::Thk(comp_ty).build(tycker, &scope.env);
                values.push(thunk);
                types.push(thk_ty);
            }
        }
        let prod_ty = Prod(types).build(tycker, &scope.env);
        let prod_val = Alloc::alloc(tycker, ss::Value::VCons(values), prod_ty, &());
        let compu = Return(prod_val).build(tycker, &scope.env);
        let returner = cs::Ret(prod_ty).build(tycker, &scope.env);
        Ok((compu, returner))
    }

    fn cbn_let<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope,
        binding: su::Let<su::PatId, su::TermId, su::TermId>, expected: Option<ss::TypeId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        let su::Let { binder, bindee, tail } = binding;
        if let Some(sealed) = bindee.syntactically_sealed(tycker) {
            let sealed_binding = CbnSealedBinding { binder, sealed, known_kind: None };
            return self.cbn_sealed_bindings(tycker, scope, vec![sealed_binding], tail, expected);
        }
        if let Some(&header) = tycker.scoped.binding_headers.get(&bindee) {
            let (thunk, signature) = self.cbn_fixed_binding(tycker, scope, header)?;
            let bound = self.check_cbn_pattern(
                tycker,
                scope,
                binder,
                CbnPosition::RecursiveName,
                Switch::Ana(signature.into()),
            )?;
            let (pattern, tail_scope) = self.cbn_value_scope(tycker, scope, &bound);
            let (tail_compu, tail_ty) = self.cbn_term(tycker, &tail_scope, tail, expected)?;
            Self::cbn_close_scope(tycker, &bound, tail, tail_ty)?;
            let compu = Alloc::alloc(
                tycker,
                ss::Computation::Let(ss::Let { binder: pattern, bindee: thunk, tail: tail_compu }),
                tail_ty,
                &(),
            );
            return Ok((compu, tail_ty));
        }
        if let su::Term::Ann(su::Ann { tm: source, ty }) = tycker.scoped.terms[&bindee]
            && let Some(declared) = self.cbn_annotation_kind(tycker, scope, ty)?
        {
            let type_binding = CbnTypeBinding { binder, source, declared };
            return self.cbn_type_binding(tycker, scope, type_binding, tail, expected);
        }
        if let Some(kind) = self.cbn_kind_bindee(tycker, scope, bindee)? {
            return self.cbn_kind_binding(tycker, scope, binder, kind, tail, expected);
        }
        let bindee_expected = match self.cbn_outer_pattern_annotation(tycker, binder) {
            | Some(ann) => {
                let compu_ty = self.cbn_type(tycker, scope, ann)?;
                self.cbn_require_compu_type(tycker, scope, compu_ty)?;
                Some(compu_ty)
            }
            | None => None,
        };
        if self.cbn_is_direct_binder(tycker, binder) {
            // Lazy binding: `let x = { [[e1]]n } in [[e2]]n`.
            let (bindee_compu, bindee_ty) =
                self.cbn_term(tycker, scope, bindee, bindee_expected)?;
            let thunk = Thunk(bindee_compu).build(tycker, &scope.env);
            let thunk_ty = cs::Thk(bindee_ty).build(tycker, &scope.env);
            let bound = self.check_cbn_pattern(
                tycker,
                scope,
                binder,
                CbnPosition::Binding,
                Switch::Ana(thunk_ty.into()),
            )?;
            let (pattern, tail_scope) = self.cbn_value_scope(tycker, scope, &bound);
            let (tail_compu, tail_ty) = self.cbn_term(tycker, &tail_scope, tail, expected)?;
            Self::cbn_close_scope(tycker, &bound, tail, tail_ty)?;
            let compu = Alloc::alloc(
                tycker,
                ss::Computation::Let(ss::Let { binder: pattern, bindee: thunk, tail: tail_compu }),
                tail_ty,
                &(),
            );
            Ok((compu, tail_ty))
        } else {
            // Tuple/record/existential/constructor pattern: `do p <- [[e1]]n; [[e2]]n`.
            let (bindee_compu, bindee_ty) =
                self.cbn_term(tycker, scope, bindee, bindee_expected)?;
            let Some(payload) = bindee_ty.destruct_ret_app(tycker) else {
                tycker.err(TyckError::TypeExpected {
                    expected: "a positive call-by-name type (Ret _)".to_string(),
                    found: bindee_ty,
                })?
            };
            let bound = self.check_cbn_pattern(
                tycker,
                scope,
                binder,
                CbnPosition::DestructuringBinding,
                Switch::Ana(payload.into()),
            )?;
            let (pattern, tail_scope) = self.cbn_value_scope(tycker, scope, &bound);
            let (tail_compu, tail_ty) = self.cbn_term(tycker, &tail_scope, tail, expected)?;
            Self::cbn_close_scope(tycker, &bound, tail, tail_ty)?;
            let compu = Alloc::alloc(
                tycker,
                ss::Computation::Do(ss::Bind {
                    binder: pattern,
                    bindee: bindee_compu,
                    tail: tail_compu,
                }),
                tail_ty,
                &(),
            );
            Ok((compu, tail_ty))
        }
    }

    /// Elaborate `let fix f p1 ... pn : B = e1` (including 0 parameters for
    /// recursive lazy values and infinite streams) or `let ! f : B = fix g => ...`.
    fn cbn_fixed_binding<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, header: su::BindingHeader,
    ) -> Result<(ss::ValueId, ss::TypeId)> {
        use su::Term as Tm;
        let su::BindingHeader { flavor, body, classifier } = header;
        let Tm::Fix(su::Fix(recursive, inner)) = tycker.scoped.terms[&body] else {
            tycker.tasks.push(TyckTask::Term(body, Switch::Syn));
            return tycker.err(TyckError::Expressivity(match flavor {
                | su::BindingHeaderFlavor::Recursive => {
                    "a call-by-name `let fix` binding requires a fixed body"
                }
                | su::BindingHeaderFlavor::Computation => {
                    "a call-by-name `let !` binding requires a fixed expression, as in `fix g => ...`"
                }
            }));
        };
        let codomain = match tycker.scoped.terms[&classifier] {
            | Tm::Pi(su::Pi(_, result)) => result,
            | _ => classifier,
        };
        if matches!(tycker.scoped.terms[&codomain], Tm::Hole(_)) {
            tycker.tasks.push(TyckTask::Term(codomain, Switch::Syn));
            return tycker.err(TyckError::MissingAnnotation);
        }
        let computation = self.cbn_type(tycker, scope, classifier)?;
        self.cbn_require_compu_type(tycker, scope, computation)?;
        let signature = cs::Thk(computation).build(tycker, &scope.env);
        let bound = self.check_cbn_pattern(
            tycker,
            scope,
            recursive,
            CbnPosition::RecursiveName,
            Switch::Ana(signature.into()),
        )?;
        let (recursive, recursive_scope) = self.cbn_value_scope(tycker, scope, &bound);
        let inner_compu = match tycker.scoped.terms[&inner].to_owned() {
            | Tm::Abs(su::Abs(parameters, abs_body)) => self.cbn_abstraction(
                tycker,
                &recursive_scope,
                &parameters,
                abs_body,
                Some(computation),
            )?,
            | _ => self.cbn_term(tycker, &recursive_scope, inner, Some(computation))?.0,
        };
        let actual = tycker.statics.annotations_compu[&inner_compu];
        Lub::lub(computation, actual, tycker)?;
        let fixed = Alloc::alloc(tycker, ss::Fix(recursive, inner_compu), computation, &());
        let thunk = Alloc::alloc(tycker, ss::Thunk(fixed), signature, &());
        Ok((thunk, signature))
    }

    /// Return `(inner_data_ty, data_id, arm_thk_ty)` for a constructor of `expected = Ret D`.
    fn cbn_data_arm<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, expected: ss::TypeId, name: &CtorName,
    ) -> Result<(ss::TypeId, ss::DataId, ss::TypeId)> {
        let Some(data_ty) = expected.destruct_ret_app(tycker) else {
            tycker.err(TyckError::TypeExpected {
                expected: "a call-by-name data type (Ret _)".to_string(),
                found: expected,
            })?
        };
        let unrolled = data_ty.unroll(tycker)?.subst_env(tycker, &scope.env)?;
        let ss::Type::Data(data_id) = tycker.type_filled(&unrolled)? else {
            tycker.err(TyckError::TypeExpected {
                expected: "data type definition".to_string(),
                found: unrolled,
            })?
        };
        match tycker.statics.datas[&data_id].get(name) {
            | Some(arm) => Ok((data_ty, data_id, arm)),
            | None => tycker.err(TyckError::UnknownDataConstructor(*name)),
        }
    }

    fn cbn_codata<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, ty: ss::TypeId,
    ) -> Result<(ss::CoDataId, ss::CoData)> {
        let unrolled = ty.unroll(tycker)?.subst_env(tycker, &scope.env)?;
        let ss::Type::CoData(codata_id) = tycker.type_filled(&unrolled)? else {
            tycker.err(TyckError::TypeExpected {
                expected: "a codata type definition".to_string(),
                found: ty,
            })?
        };
        Ok((codata_id, tycker.statics.codatas[&codata_id].clone()))
    }

    fn cbn_match<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, source: su::TermId,
        term: su::Match<su::TermId, su::PatId, su::TermId>, expected: Option<ss::TypeId>,
    ) -> Result<(ss::CompuId, ss::TypeId)> {
        let su::Match { scrut, arms } = term;
        let (bindee, scrut_ty) = self.cbn_term(tycker, scope, scrut, None)?;
        let Some(payload) = scrut_ty.destruct_ret_app(tycker) else {
            tycker.err(TyckError::TypeExpected {
                expected: "a call-by-name data type (Ret _)".to_string(),
                found: scrut_ty,
            })?
        };
        let (binder, def) = Self::cbn_fresh_binder(tycker, scope, "scrutinee", payload);
        let scrutinee: ss::ValueId = def.build(tycker, &scope.env);
        let unrolled = payload.unroll(tycker)?.subst_env(tycker, &scope.env)?;
        if let ss::Type::Data(data_id) = tycker.type_filled(&unrolled)? {
            let _ = tycker.statics.data_hints.upsert(scrutinee, data_id);
        }
        let mut result = expected;
        let mut matchers = Vec::with_capacity(arms.len());
        for su::Matcher { binder: arm_binder, tail } in arms {
            let (arm_pat, arm_tail, arm_ty, join_bound) =
                self.cbn_match_arm(tycker, scope, scrut_ty, unrolled, arm_binder, tail, expected)?;
            let joined =
                Self::join_match_arm(tycker, &join_bound, tail, Switch::Syn, result, arm_ty)?;
            result = Some(joined);
            matchers.push(ss::Matcher { binder: arm_pat, tail: arm_tail });
        }
        let Some(result_ty) = result else { tycker.err(TyckError::MissingAnnotation)? };
        let tail = Alloc::alloc(
            tycker,
            ss::Computation::Match(ss::Match { scrut: scrutinee, arms: matchers }),
            result_ty,
            &(),
        );
        tycker.statics.terms.record(source, ss::TermId::Compu(tail));
        let compu = Alloc::alloc(tycker, ss::Bind { binder, bindee, tail }, result_ty, &());
        Ok((compu, result_ty))
    }

    #[allow(clippy::too_many_arguments)]
    fn cbn_match_arm<'db>(
        &self, tycker: &mut Tycker<'db>, scope: &CbnScope, scrut_ty: ss::TypeId,
        unrolled: ss::TypeId, arm_binder: su::PatId, tail: su::TermId,
        expected: Option<ss::TypeId>,
    ) -> Result<(ss::VPatId, ss::CompuId, ss::TypeId, CheckedPattern)> {
        // When a constructor arm matches a structured pattern such as
        // `+Cons(h, t)` or `+Nil(())`, bind its thunked payload to a fresh
        // variable and force-match the inner pattern at arm entry.
        let mut head = arm_binder;
        while let su::Pattern::Ann(su::Ann { tm, .. }) = tycker.scoped.pats[&head] {
            head = tm;
        }
        if let su::Pattern::Ctor(su::Ctor(ctor_name, inner)) = tycker.scoped.pats[&head]
            && !self.cbn_is_direct_binder(tycker, inner)
        {
            if let Some(ann) = self.cbn_outer_pattern_annotation(tycker, arm_binder) {
                let compu_ty = self.cbn_type(tycker, scope, ann)?;
                let Some(inner_ann) = compu_ty.destruct_ret_app(tycker) else {
                    tycker.err(TyckError::TypeExpected {
                        expected: "a call-by-name data type (Ret _)".to_string(),
                        found: compu_ty,
                    })?
                };
                Lub::lub(
                    unrolled,
                    inner_ann.unroll(tycker)?.subst_env(tycker, &scope.env)?,
                    tycker,
                )?;
            }
            let (_, data_id, arm_thk_ty) =
                self.cbn_data_arm(tycker, scope, scrut_ty, &ctor_name)?;
            let Some(inner_ret_ty) = arm_thk_ty.destruct_thk_app(tycker) else {
                tycker.err(TyckError::Expressivity(
                    "a call-by-name data constructor arm must be a suspended computation",
                ))?
            };
            let inner_unrolled = inner_ret_ty.unroll(tycker)?.subst_env(tycker, &scope.env)?;
            let Some(inner_payload_ty) = inner_unrolled.destruct_ret_app(tycker) else {
                tycker.err(TyckError::TypeExpected {
                    expected: "a positive call-by-name constructor payload (Ret _)".to_string(),
                    found: inner_ret_ty,
                })?
            };
            let (payload_pat, payload_def) =
                Self::cbn_fresh_binder(tycker, scope, "payload", arm_thk_ty);
            let ctor_pat = Alloc::alloc(
                tycker,
                ss::ValuePattern::Ctor(ss::Ctor(ctor_name, payload_pat)),
                unrolled,
                &(),
            );
            let _ = tycker.statics.data_pat_hints.upsert(ctor_pat, data_id);
            tycker.statics.pats.record(arm_binder, ctor_pat.into());
            let inner_bound = self.check_cbn_pattern(
                tycker,
                scope,
                inner,
                CbnPosition::DestructuringBinding,
                Switch::Ana(inner_payload_ty.into()),
            )?;
            let (inner_pat, inner_scope) = self.cbn_value_scope(tycker, scope, &inner_bound);
            let (tail_compu, tail_ty) = self.cbn_term(tycker, &inner_scope, tail, expected)?;
            Self::cbn_close_scope(tycker, &inner_bound, tail, tail_ty)?;
            let payload_val: ss::ValueId = payload_def.build(tycker, &scope.env);
            let forced = Alloc::alloc(
                tycker,
                ss::Computation::Force(ss::Force(payload_val)),
                inner_ret_ty,
                &(),
            );
            let wrapped = Alloc::alloc(
                tycker,
                ss::Computation::Do(ss::Bind {
                    binder: inner_pat,
                    bindee: forced,
                    tail: tail_compu,
                }),
                tail_ty,
                &(),
            );
            return Ok((ctor_pat, wrapped, tail_ty, inner_bound));
        }

        let bound = self.check_cbn_pattern(
            tycker,
            scope,
            arm_binder,
            CbnPosition::Arm,
            Switch::Ana(unrolled.into()),
        )?;
        let (arm_pat, arm_scope) = self.cbn_value_scope(tycker, scope, &bound);
        let (arm_tail, arm_ty) = self.cbn_term(tycker, &arm_scope, tail, expected)?;
        Ok((arm_pat, arm_tail, arm_ty, bound))
    }
}
