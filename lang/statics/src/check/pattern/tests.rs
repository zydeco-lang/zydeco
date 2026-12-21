use super::*;
use crate::check::tests::{anonymous_type_binder, with_tycker};

#[test]
#[should_panic(expected = "every annotation in a prepared pattern has an interpretation")]
fn empty_prepared_map_does_not_fall_back_to_synthesis() {
    with_tycker(
        |allocator, scoped| {
            let ty: su::TermId = allocator.alloc();
            let tm: su::PatId = allocator.alloc();
            let pattern: su::PatId = allocator.alloc();
            scoped.terms.insert_new(ty, su::Hole.into());
            scoped.pats.insert_new(tm, su::Hole.into());
            scoped.pats.insert_new(pattern, su::Ann { tm, ty }.into());
            (ty, pattern)
        },
        |tycker, pattern| {
            let action = PatternAction::prepared(Switch::Syn, HashMap::new());
            let _ = TyEnvT::new(TyEnv::new(), pattern).tyck(tycker, action);
        },
    );
}

#[test]
fn prepared_package_preserves_witness_order_and_classifier_origins() {
    with_tycker(
        |allocator, scoped| {
            let origin: su::TermId = allocator.alloc();
            let placeholder: su::TermId = allocator.alloc();
            let kind_placeholder: su::TermId = allocator.alloc();
            for term in [origin, placeholder, kind_placeholder] {
                scoped.terms.insert_new(term, su::Hole.into());
            }
            let hole: su::PatId = allocator.alloc();
            let witness: su::PatId = allocator.alloc();
            let second: su::PatId = allocator.alloc();
            let payload: su::PatId = allocator.alloc();
            let pair: su::PatId = allocator.alloc();
            let known: su::PatId = allocator.alloc();
            let outer: su::PatId = allocator.alloc();
            scoped.pats.insert_new(hole, su::Hole.into());
            scoped.pats.insert_new(witness, su::Ann { tm: hole, ty: kind_placeholder }.into());
            scoped.pats.insert_new(second, su::Hole.into());
            scoped.pats.insert_new(payload, su::Hole.into());
            scoped.pats.insert_new(pair, su::Pattern::Cons(vec![witness, second, payload]));
            scoped.pats.insert_new(known, su::Ann { tm: pair, ty: origin }.into());
            scoped.pats.insert_new(outer, su::Ann { tm: known, ty: placeholder }.into());
            (origin, (outer, known, witness, second, placeholder, kind_placeholder))
        },
        |tycker, (outer, known, witness, second, placeholder, kind_placeholder)| {
            let env = TyEnv::new();
            let kind = tycker.intrinsics.vtype;
            let ty = (0..2).fold(tycker.intrinsics.unit, |body, _| {
                let binder = anonymous_type_binder(tycker, kind, &env);
                Alloc::alloc(tycker, ss::Exists::new(binder, body), kind, &())
            });
            tycker.statics.terms.record(tycker.root, ty.into());
            let canonical =
                [witness, second].map(|_| Alloc::alloc(tycker, None::<ss::DefId>, kind, &()));
            let annotations = HashMap::from([
                (outer, PreparedAnnotation::Inherit),
                (known, PreparedAnnotation::Known(ty.into())),
                (witness, PreparedAnnotation::Inherit),
            ]);
            let action = PatternAction::prepared(Switch::Syn, annotations).with_skolems(
                PatternSkolems::new([witness, second].into_iter().zip(canonical), []),
            );
            let checked = TyEnvT::new(env, outer).tyck(tycker, action).unwrap();

            assert_eq!(checked.opened, canonical);
            assert_eq!(tycker.statics.pats.source(&checked.annotation.as_pat()), Some(outer));
            assert_eq!(
                tycker.statics.term_annotation(placeholder),
                Some(TermAnnId::Type(ty, kind))
            );
            assert_eq!(
                tycker.statics.term_annotation(kind_placeholder),
                Some(TermAnnId::Kind(kind))
            );
            assert_eq!(tycker.statics.terms.source(&ty.into()), Some(tycker.root));
            assert!(tycker.errors.is_empty());
        },
    );
}

#[test]
fn failed_prepared_annotation_leaves_no_placeholder_fact_or_action_for_retry() {
    with_tycker(
        |allocator, scoped| {
            let site: su::TermId = allocator.alloc();
            let placeholder: su::TermId = allocator.alloc();
            scoped.terms.insert_new(site, su::Hole.into());
            scoped.terms.insert_new(placeholder, su::Hole.into());
            let hole: su::PatId = allocator.alloc();
            let known: su::PatId = allocator.alloc();
            let outer: su::PatId = allocator.alloc();
            scoped.pats.insert_new(hole, su::Hole.into());
            scoped.pats.insert_new(known, su::Ann { tm: hole, ty: site }.into());
            scoped.pats.insert_new(outer, su::Ann { tm: known, ty: placeholder }.into());
            (site, (outer, known, placeholder))
        },
        |tycker, (outer, known, placeholder)| {
            let pattern = TyEnvT::new(TyEnv::new(), outer);
            let unit = tycker.intrinsics.unit;
            let int = ss::PrimitiveTy(ss::PrimitiveType::Integer(ss::IntegerType::Int))
                .build(tycker, &pattern.info);
            let action = |found: ss::TypeId| {
                PatternAction::prepared(
                    Switch::Ana(unit.into()),
                    HashMap::from([
                        (outer, PreparedAnnotation::Inherit),
                        (known, PreparedAnnotation::Known(found.into())),
                    ]),
                )
            };
            assert!(pattern.tyck(tycker, action(int)).is_err());
            assert_eq!(tycker.statics.term_annotation(placeholder), None);
            assert!(tycker.tasks.is_empty());
            let error = tycker.errors.pop().unwrap();
            assert!(matches!(error.error, TyckError::TypeMismatch { expected, found }
                if expected == unit && found == int));
            assert!(
                error
                    .stack
                    .iter()
                    .any(|task| matches!(task, TyckTask::Term(site, _) if *site == tycker.root))
            );

            pattern.tyck(tycker, action(unit)).unwrap();
            assert_eq!(
                tycker.statics.term_annotation(placeholder),
                Some(TermAnnId::Type(unit, tycker.intrinsics.vtype))
            );
            assert!(tycker.errors.is_empty());
        },
    );
}
