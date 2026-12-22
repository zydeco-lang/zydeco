use std::sync::Arc;
use zydeco_statics::{
    AnnId, ArenaAccess, Computation, SourceCheckOutcome, StaticsArena, TPatId, TermAnnId,
    TyckDiagnosticCode, Tycker, Type, TypeId, TypePattern, ValuePattern,
};
use zydeco_surface::{
    scoped::{ResolveFolder, syntax as su},
    textual::{StrictParser, syntax as t},
};

#[test]
fn cbv_requires_total_bindings_even_in_a_previously_marked_arena() {
    for (body, site) in [
        ("let +T() = (+F() : B) in 0", "+T()"),
        ("let +T() = (+F() : B) that 0", "+T()"),
        ("fn (+T() : B) => 0", "+T() : B"),
        ("((fn (+T()) => 0) : B -> I)", "+T()"),
        ("param (+T() : B) that 0", "+T() : B"),
        ("fn (f : pi (+T() : B) . I) => 0", "+T() : B"),
        ("let fix f (+T() : B) : I = 0 in 0", "+T() : B"),
        ("let fix f (+T() : B) : I = 0 that 0", "+T() : B"),
        ("let ! f : B -> I = fix g => fn (+T()) => 0 that 0", "+T()"),
    ] {
        let source = format!(
            "@[cbv] (let V = @(intrinsic(vtype)) that
            let I : V = @(intrinsic(int)) that
            let B : V = data | +T : @(intrinsic(unit)) | +F : @(intrinsic(unit)) end that {body})"
        );
        let mut parser = t::Parser::new();
        let unit = StrictParser::source(&source, &mut parser).unwrap();
        let (spans, textual) = parser.finish();
        let resolved = ResolveFolder::new(&spans, &textual).run_source(unit.root).unwrap();
        let mut arena = resolved.arena.into_inner();
        // Mark both the complete patterns and their children.
        arena.partial_binders.extend(textual.pats.iter().map(|(id, _)| *id));
        let checker = Tycker::new(&Default::default(), resolved.root, &spans, &arena);
        let Err(diagnostics) = checker.check_source(resolved.root) else {
            panic!("accepted a refutable CBV binder in {body}");
        };
        let error = diagnostics
            .iter()
            .find(|d| d.code == TyckDiagnosticCode::RefutableBinding)
            .unwrap_or_else(|| panic!("{body}: {diagnostics:?}"));
        assert_eq!(&source[error.primary.as_ref().unwrap().span.range()], site, "{body}");
        assert!(error.message.contains("`match`"));
        assert!(!error.message.contains("@[partial]"));
    }
}

struct CbvFacts {
    root: su::TermId,
    source: String,
    spans: t::SpanArena,
    scoped: su::ScopedArena,
    statics: Arc<StaticsArena>,
}

impl CbvFacts {
    fn check(body: &str, error: Option<TyckDiagnosticCode>) -> Self {
        let source = format!(
            "@[cbv] (let V = @(intrinsic(vtype)) that
            let I : V = @(intrinsic(int)) that
            let U : V = @(intrinsic(unit)) that {body})"
        );
        let mut parser = t::Parser::new();
        let unit = StrictParser::source(&source, &mut parser).unwrap();
        let (spans, textual) = parser.finish();
        let resolved = ResolveFolder::new(&spans, &textual).run_source(unit.root).unwrap();
        let scoped = resolved.arena.into_inner();
        let checker = Tycker::new(&Default::default(), resolved.root, &spans, &scoped);
        let outcome = checker.check_source_outcome(resolved.root);
        match (&outcome, error) {
            | (SourceCheckOutcome::Checked(_), None) => {}
            | (SourceCheckOutcome::Checked(_), Some(code)) => panic!("expected {code:?} in {body}"),
            | (SourceCheckOutcome::Rejected(rejected), expected) => {
                let errors = &rejected.diagnostics;
                assert!(errors.iter().any(|d| Some(d.code) == expected), "{body}: {errors:?}");
            }
        }
        Self { root: resolved.root, source, spans, scoped, statics: outcome.statics_arc() }
    }

    // Look up source patterns independently of the checker’s representative table.
    fn annotations<const N: usize>(&self, text: &str) -> [su::PatId; N] {
        self.scoped
            .pats
            .iter()
            .filter_map(|(id, pat)| {
                let su::Pattern::Ann(_) = pat else { return None };
                let origin = self.scoped.origins.source(&id.into())?;
                (&self.source[self.spans[&origin].range()] == text).then_some(id)
            })
            .collect::<Vec<_>>()
            .try_into()
            .unwrap_or_else(|ids| panic!("expected {N} copies of {text}, got {ids:?}"))
    }

    fn annotation(&self, id: su::PatId) -> &su::Ann<su::PatId, su::TermId> {
        let su::Pattern::Ann(ann) = &self.scoped.pats[&id] else {
            panic!("expected an annotation")
        };
        ann
    }

    fn variable(&self, root: su::PatId) -> su::DefId {
        let mut inner = root;
        while let su::Pattern::Ann(ann) = &self.scoped.pats[&inner] {
            inner = ann.tm;
        }
        let su::Pattern::Var(def) = self.scoped.pats[&inner] else { panic!("expected a variable") };
        def
    }

    fn type_variable(&self, root: su::PatId) -> TPatId {
        let def = self.variable(root);
        let mut patterns =
            self.statics.tpats.iter().filter_map(|(id, pat)| {
                matches!(pat, TypePattern::Var(d) if *d == def).then_some(id)
            });
        let pattern = patterns.next().unwrap();
        assert!(patterns.next().is_none(), "duplicate type binder for {root:?}");
        assert_eq!(self.statics.pats.source(&pattern.into()), Some(root));
        assert_eq!(
            self.statics.annotations_var[&def].as_kind(),
            self.statics.annotations_tpat[&pattern]
        );
        pattern
    }

    fn value(&self, root: su::PatId) -> TypeId {
        let def = self.variable(root);
        let mut typed =
            self.statics.vpats.iter().filter_map(|(id, pat)| {
                matches!(pat, ValuePattern::Var(d) if *d == def).then_some(id)
            });
        let pattern = typed.next().unwrap();
        assert!(typed.next().is_none(), "annotation wrappers duplicated the typed variable");
        assert_eq!(self.statics.pats.source(&pattern.into()), Some(root));
        let ty = self.statics.annotations_vpat[pattern];
        assert_eq!(self.statics.annotations_var.get(&def), Some(&AnnId::Type(ty)));
        ty
    }

    fn inherited_value(&self, root: su::PatId) -> TypeId {
        let ty = self.value(root);
        let hole = self.annotation(root).ty;
        assert!(matches!(self.scoped.terms[&hole], su::Term::Hole(_)));
        assert_eq!(
            self.statics.term_annotation(hole),
            Some(TermAnnId::Type(ty, self.statics.type_kind(ty)))
        );
        assert_ne!(self.statics.terms.source(&ty.into()), Some(hole));
        ty
    }
}

#[test]
fn cbv_annotated_variables_keep_the_complete_pattern_as_representative() {
    for body in ["fn (x : I) => x", "let (x : I) = 1 in x", "match 1 | (x : I) => x end"] {
        let facts = CbvFacts::check(body, None);
        let [root] = facts.annotations("x : I");
        let ty = facts.value(root);
        assert!(matches!(facts.statics.normalized_at(ty), Some(Type::Primitive(_))));
        assert_eq!(
            facts.statics.term_annotation(facts.annotation(root).ty),
            Some(TermAnnId::Type(ty, facts.statics.type_kind(ty)))
        );
    }
}

#[test]
fn cbv_inherited_annotations_borrow_the_classifier_without_claiming_its_origin() {
    for body in
        ["fn ((x : I) : _) => x", "let ((x : I) : _) = 1 in x", "match 1 | ((x : I) : _) => x end"]
    {
        let facts = CbvFacts::check(body, None);
        let [root] = facts.annotations("(x : I) : _");
        let ty = facts.inherited_value(root);
        let concrete = facts.annotation(facts.annotation(root).tm).ty;
        assert_eq!(facts.statics.terms.source(&ty.into()), Some(concrete));
    }
}

#[test]
fn cbv_unresolved_placeholders_do_not_create_facts_or_inference_variables() {
    let facts = CbvFacts::check("fn (x : _) => x", Some(TyckDiagnosticCode::Expressivity));
    let [root] = facts.annotations("x : _");
    let ann = facts.annotation(root);
    assert_eq!(facts.statics.term_annotation(ann.ty), None);
    let su::Pattern::Var(def) = facts.scoped.pats[&ann.tm] else { panic!() };
    assert!(facts.statics.annotations_var.get(&def).is_none());
    assert!(facts.statics.fills.is_empty());
}

#[test]
fn cbv_editing_a_sibling_preserves_the_first_component_and_only_records_successful_holes() {
    for (sibling, error) in [("U", None), ("I", Some(TyckDiagnosticCode::TypeMismatch))] {
        let facts = CbvFacts::check(
            &format!("((fn ((x : _), ((y : {sibling}) : _)) => x) : (I * U) -> I)"),
            error,
        );
        let [left] = facts.annotations("x : _");
        let left_ty = facts.inherited_value(left);
        assert!(matches!(facts.statics.normalized_at(left_ty), Some(Type::Primitive(_))));
        let [right] = facts.annotations(&format!("(y : {sibling}) : _"));
        if error.is_none() {
            let right_ty = facts.inherited_value(right);
            assert!(matches!(facts.statics.normalized_at(right_ty), Some(Type::Unit(_))));
        } else {
            assert_eq!(facts.statics.term_annotation(facts.annotation(right).ty), None);
        }
    }
}

#[test]
fn cbv_fixed_functions_keep_one_checked_arrow_group() {
    for placement in ["in", "that"] {
        for binding in [
            "let fix f (x : I) (y : U) : I = x",
            "let ! f : pi (_ : I) (_ : U) . I = fix g => fn x y => x",
        ] {
            let facts = CbvFacts::check(&format!("{binding} {placement} f 3 ()"), None);
            let s = &facts.statics;
            let (fixed, recursive, body) = s
                .compus
                .iter()
                .find_map(|(id, term)| {
                    let Computation::Fix(su::Fix(name, body)) = term else { return None };
                    Some((id, *name, *body))
                })
                .unwrap();
            let computation = s.annotations_compu[&fixed];
            let (bindee, header) = facts.scoped.binding_headers.iter().next().unwrap();
            let ty = s.annotations_vpat[recursive];
            let outer = facts
                .scoped
                .terms
                .iter()
                .find_map(|(_, term)| {
                    let su::Term::Let(binding) = term else { return None };
                    (binding.bindee == *bindee).then_some(binding.binder)
                })
                .unwrap();
            assert_eq!(facts.value(outer), ty, "the outer name reuses the recursive signature");
            assert_eq!(
                s.term_annotation(header.classifier),
                Some(TermAnnId::Type(ty, s.type_kind(ty)))
            );
            let Some(Type::App(su::App(thk, signature))) = s.normalized_at(ty) else { panic!() };
            assert!(matches!(s.normalized_at(*thk), Some(Type::Thk(_))));
            assert_eq!(*signature, computation);
            let mut ty = computation;
            let mut term = body;
            for is_unit in [false, true] {
                let Some(Type::Arrow(su::Arrow(domain, rest))) = s.normalized_at(ty) else {
                    panic!()
                };
                let Computation::VAbs(su::Abs(parameter, inner)) = s.compus[&term] else {
                    panic!()
                };
                assert_eq!(s.annotations_vpat[parameter], *domain);
                assert_eq!(matches!(s.normalized_at(*domain), Some(Type::Unit(_))), is_unit);
                (ty, term) = (*rest, inner);
            }
            let Some(Type::App(su::App(ret, result))) = s.normalized_at(ty) else { panic!() };
            assert!(matches!(s.normalized_at(*ret), Some(Type::Ret(_))));
            assert!(matches!(s.normalized_at(*result), Some(Type::Primitive(_))));
        }
    }
}

#[test]
fn cbv_header_provenance_is_independent_of_the_generated_thunk_type() {
    let mut facts = CbvFacts::check("let fix f (x : I) : I = x in f 1", None);
    let (&bindee, _) = facts.scoped.binding_headers.iter().next().unwrap();
    let su::Term::Ann(su::Ann { ty, .. }) = facts.scoped.terms[&bindee] else { panic!() };
    let check = |arena: &su::ScopedArena| {
        Tycker::new(&Default::default(), facts.root, &facts.spans, arena).check_source(facts.root)
    };

    // The expansion alone cannot grant a plain binding the recursion rule.
    let headers = std::mem::take(&mut facts.scoped.binding_headers);
    let Err(errors) = check(&facts.scoped) else { panic!("inferred a header from its expansion") };
    assert!(errors.iter().any(|d| d.code == TyckDiagnosticCode::Expressivity));

    // Conversely the stored classifier suffices even if the generated wrapper changes.
    facts.scoped.binding_headers = headers;
    let classifier = facts.scoped.binding_headers[&bindee].classifier;
    facts.scoped.patch_term(ty, su::Term::Residual(su::Residual(classifier)));
    check(&facts.scoped).unwrap();
}

#[test]
fn cbv_signature_and_body_inherit_independent_witnesses_for_the_same_header() {
    let facts = CbvFacts::check("let fix f (X : V) (((x : _), y) : X * I) : X = x in 0", None);
    let [first, second] = facts.annotations("x : _");
    assert_ne!(first, second);
    assert_eq!(
        facts.scoped.origins.source(&first.into()),
        facts.scoped.origins.source(&second.into())
    );
    assert_ne!(facts.annotation(first).ty, facts.annotation(second).ty);
    let witnesses = [first, second].map(|root| {
        let ty = facts.inherited_value(root);
        let Some(Type::Abst(witness)) = facts.statics.normalized_at(ty) else { panic!() };
        facts.statics.abst_hints[witness]
    });
    assert_ne!(witnesses[0], witnesses[1]);
    for def in witnesses {
        assert_eq!(facts.scoped.defs[&def].as_str(), "X");
    }
}

#[test]
fn cbv_rechecking_an_edited_body_domain_does_not_reuse_the_signature_fact() {
    let mut facts =
        CbvFacts::check("let fix f (x : I) ((y : _) : @(intrinsic(int))) : I = x in 0", None);
    let terms = &facts.scoped.terms;
    let header = facts.scoped.binding_headers.iter().next().unwrap().1;
    let su::Term::Fix(su::Fix(_, function)) = terms[&header.body] else { panic!() };
    let su::Term::Abs(su::Abs(params, _)) = &terms[&function] else { panic!() };
    let su::Term::Pi(su::Pi(domains, _)) = &terms[&header.classifier] else { panic!() };
    let (body, signature) = (params[1], domains[1]);
    assert_ne!(body, signature);
    let hole = |root| facts.annotation(facts.annotation(root).tm).ty;
    let (body_hole, signature_hole) = (hole(body), hole(signature));
    for (root, hole) in [(body, body_hole), (signature, signature_hole)] {
        let ty = facts.value(root);
        assert_eq!(
            facts.statics.term_annotation(hole),
            Some(TermAnnId::Type(ty, facts.statics.type_kind(ty)))
        );
    }

    // Change only the later body domain, retaining both scoped IDs and their shared text.
    let domain = facts.annotation(body).ty;
    facts.scoped.patch_term(domain, su::Term::Internal(su::Internal::Unit));
    let checker = Tycker::new(&Default::default(), facts.root, &facts.spans, &facts.scoped);
    let SourceCheckOutcome::Rejected(rejected) = checker.check_source_outcome(facts.root) else {
        panic!("accepted a body domain inconsistent with the signature")
    };
    assert!(rejected.diagnostics.iter().any(|d| d.code == TyckDiagnosticCode::TypeMismatch));
    assert!(matches!(rejected.statics.term_annotation(signature_hole), Some(TermAnnId::Type(..))));
    assert_eq!(rejected.statics.term_annotation(body_hole), None);
}

#[test]
fn cbv_inherited_kind_and_synthetic_domain_keep_their_origins() {
    let facts = CbvFacts::check("((fn (X : _) => fn x => x) : forall (A : V) . A -> A)", None);
    let [root] = facts.annotations("X : _");
    let ann = facts.annotation(root);
    let pattern = facts.type_variable(root);
    let kind = facts.statics.annotations_tpat[&pattern];
    assert!(facts.statics.compus.iter().any(|(_, compu)| {
        matches!(compu, Computation::TAbs(su::Abs(binder, _)) if *binder == pattern)
    }));
    assert_eq!(facts.statics.term_annotation(ann.ty), Some(TermAnnId::Kind(kind)));
    let [declared] = facts.annotations("A : V");
    assert_eq!(facts.statics.terms.source(&kind.into()), Some(facts.annotation(declared).ty));
    let [domain] = facts.annotations("A -> A");
    assert!(facts.statics.vpats.iter().any(|(id, pat)| {
        matches!(pat, ValuePattern::Hole(_))
            && facts.statics.pats.source(&id.into()) == Some(domain)
    }));
}

#[test]
fn cbv_sealed_parameters_have_one_typed_pattern_per_scoped_binder() {
    for tail in ["end in 0", "| +Next : D X end that 0"] {
        let facts = CbvFacts::check(&format!("def D (X : V) : V = data | +Mk : X {tail}"), None);
        let [first, second] = facts.annotations("X : V");
        assert_ne!(facts.type_variable(first), facts.type_variable(second));
    }
    for (body, source) in [
        ("def D (X : V) = data | +Mk : X end in 0", "X : V"),
        ("def D ((X : V) : _) = codata | .get : X end in 0", "(X : V) : _"),
        ("def D : V -> _ = fn X (Y : V) => data | +Mk : X * Y end in 0", "Y : V"),
    ] {
        let facts = CbvFacts::check(body, None);
        let [root] = facts.annotations(source);
        facts.type_variable(root);
    }
}

#[test]
fn cbv_package_placeholders_preserve_witness_order_and_payload_dependencies() {
    for pattern in ["X, Y, x, y", "(X : _), (Y : _), (x : _), (y : _)"] {
        let facts = CbvFacts::check(
            &format!(
                "fn (p : exists (A : V) . exists (B : V) . A * B) => let ({pattern}) = p in 0"
            ),
            None,
        );
        let s = &facts.statics;
        let (package, components, body) = s
            .vpats
            .iter()
            .find_map(|(id, pat)| {
                let ValuePattern::SCons(su::ConsN(components, body)) = pat else { return None };
                Some((id, components, *body))
            })
            .unwrap();
        assert_eq!(s.package_pattern_opened_arity[package], 2);
        assert_eq!(components.len(), 2);
        let ValuePattern::VCons(payload) = &s.vpats[body] else { panic!() };
        assert_eq!(payload.len(), 2);
        for (index, (name, value)) in [("X", "x"), ("Y", "y")].into_iter().enumerate() {
            let binder = components[index].as_type().unwrap();
            let TypePattern::Var(def) = s.tpats[binder] else { panic!() };
            assert_eq!(facts.scoped.defs[&def].as_str(), name);
            let ValuePattern::Var(payload_def) = s.vpats[payload[index]] else { panic!() };
            assert_eq!(facts.scoped.defs[&payload_def].as_str(), value);
            let ty = s.annotations_vpat[payload[index]];
            let Some(Type::Abst(witness)) = s.normalized_at(ty) else { panic!() };
            assert!(s.existential_skolems.contains(*witness));
            assert_eq!(s.abst_hints[witness], def);
            if pattern.contains('_') {
                let [root] = facts.annotations(&format!("{name} : _"));
                assert_eq!(s.pats.source(&binder.into()), Some(root));
                assert_eq!(
                    s.term_annotation(facts.annotation(root).ty),
                    Some(TermAnnId::Kind(s.annotations_tpat[binder]))
                );
                let [root] = facts.annotations(&format!("{value} : _"));
                assert_eq!(facts.inherited_value(root), ty);
            }
        }
    }
}
