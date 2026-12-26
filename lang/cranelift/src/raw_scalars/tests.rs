use super::{Collector, DefUse, ModulePlan, RawScalarError as Error, RawScalarPlan};
use zydeco_stackir::{
    SpsFragment, SpsLowProgram,
    low::{RepresentationStrategy, syntax::*},
    protocol::ValueProtocol,
};
use zydeco_syntax::scalar::ScalarType;

const INT: ScalarType = ScalarType::Integer(IntegerType::Int);
const I64: ScalarType = ScalarType::Integer(IntegerType::Int64);
const U64: ScalarType = ScalarType::Integer(IntegerType::UInt64);

fn end(arena: &mut SpsLowArena, words: &[DefId]) -> CompuId {
    let mut stack = StackVar.build(arena, None);
    for def in words {
        let value: ValueId = def.build(arena, None);
        stack = Cons(value, stack).build(arena, None);
    }
    SHole(stack).build(arena, None)
}

fn argument(arena: &mut SpsLowArena, def: DefId, tail: CompuId) -> CompuId {
    let pattern = def.build(arena, None);
    arena
        .inner
        .pattern_protocols
        .insert_new(pattern, ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int64)));
    let bindee = StackVar.build(arena, None);
    LetArg { binder: Cons(pattern, StackVar), bindee, tail }.build(arena, None)
}

fn branch(arena: &mut SpsLowArena, when_true: CompuId, when_false: CompuId) -> CompuId {
    let operands = [1, 2].map(|n| Literal::Integer(IntegerLiteral::Int(n)).build(arena, None));
    CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
        operands,
        when_true,
        when_false,
    }
    .build(arena, None)
}

fn jump(arena: &mut SpsLowArena, label: DefId, value: ValueId) -> CompuId {
    let stack = Cons(value, StackVar.build(arena, None)).build(arena, None);
    JumpLabel { label, stack }.build(arena, None)
}

#[test]
fn pinned_closed_parameter_survives_escapes_but_must_match_the_slot_and_uses() {
    let mut a = SpsLowArena::default();
    let [label, x] = std::array::from_fn(|_| a.admin.fresh_def());
    let tail = end(&mut a, &[x, x, x]);
    let body = argument(&mut a, x, tail);
    let value = Literal::Integer(IntegerLiteral::Int64(7)).build(&mut a, None);
    let tail = jump(&mut a, label, value);
    let root = LetLabel { label, kind: LabelKind::Closed, recursive: false, body, tail }
        .build(&mut a, None);
    let program = SpsLowProgram::try_new(a, root, SpsFragment::Duplicating).unwrap();
    for &strategy in RepresentationStrategy::ALL {
        let plan = ModulePlan::new(&program, strategy).unwrap();
        let case = plan.cases[plan.case_labels[&label]];
        let raw = RawScalarPlan::analyze(&plan, case).unwrap();
        if strategy == RepresentationStrategy::Boxed {
            assert!(raw.raw_defs.is_empty());
            continue;
        }
        assert_eq!(raw.get(x), Some(I64));
        let mut facts = Collector::collect(&plan, case);
        let proven = facts.infer();
        for actual in [None, Some(U64)] {
            let forged = actual.into_iter().map(|ty| (x, ty)).collect();
            assert_eq!(
                facts.verify(&proven, forged).unwrap_err(),
                Error::Definition { def: x, expected: Some(I64), actual }
            );
        }
        facts.record_use(x, DefUse::RawOp(INT));
        assert_eq!(facts.solve().unwrap_err(), Error::Use { def: x, expected: INT, actual: I64 });
    }
}

#[test]
fn verify_every_local_edge_including_shortfalls_and_dynamic_arms() {
    for tagged in [false, true] {
        for second in [Some(IntegerLiteral::Int64(8)), Some(IntegerLiteral::UInt64(8)), None] {
            let mut a = SpsLowArena::default();
            let [label, x] = std::array::from_fn(|_| a.admin.fresh_def());
            let end = end(&mut a, &[]);
            let mut body = argument(&mut a, x, end);
            let tag = DtorIdx { idx: 0, name: DtorName::new(".next") };
            if tagged {
                let arms = vec![CoMatcher { dtor: Cons(tag.clone(), StackVar), tail: body }];
                let scrut = StackVar.build(&mut a, None);
                body = SCoMatch { scrut, arms }.build(&mut a, None);
            }
            let [left, right] = [Some(IntegerLiteral::Int64(7)), second].map(|input| {
                let mut stack = StackVar.build(&mut a, None);
                if let Some(n) = input {
                    let value: ValueId = Literal::Integer(n).build(&mut a, None);
                    stack = Cons(value, stack).build(&mut a, None);
                    if tagged {
                        stack = Cons(tag.clone(), stack).build(&mut a, None);
                    }
                }
                JumpLabel { label, stack }.build(&mut a, None)
            });
            let tail = branch(&mut a, left, right);
            let root = LetLabel { label, kind: LabelKind::Local, recursive: false, body, tail }
                .build(&mut a, None);
            let program = SpsLowProgram::try_new(a, root, SpsFragment::Duplicating).unwrap();
            let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
            let case = plan.cases[0];
            let facts = Collector::collect(&plan, case);
            let proven = facts.infer();
            let expected = matches!(second, Some(IntegerLiteral::Int64(_))).then_some(I64);
            assert_eq!(plan.scalar_type(x), expected, "module proof for {tagged} {second:?}");
            let raw = RawScalarPlan::analyze(&plan, case).unwrap();
            assert_eq!(raw.get(x), expected, "{tagged} {second:?}");
            facts.verify(&proven, Default::default()).unwrap();
            let actual = if expected.is_some() { U64 } else { I64 };
            assert_eq!(
                facts.verify(&proven, [(x, actual)].into()).unwrap_err(),
                Error::Definition { def: x, expected, actual: Some(actual) }
            );
        }
    }
}

#[test]
fn recursive_alias_needs_its_own_seed_even_when_forwarded_to_a_seeded_join() {
    for seeded in [false, true] {
        let mut a = SpsLowArena::default();
        let [join, recur, x, alias, y] = std::array::from_fn(|_| a.admin.fresh_def());
        let end = end(&mut a, &[]);
        let body = argument(&mut a, y, end);
        let value = x.build(&mut a, None);
        let backedge = jump(&mut a, recur, value);
        let value = alias.build(&mut a, None);
        let forward = jump(&mut a, join, value);
        let tail = branch(&mut a, backedge, forward);
        let binder = alias.build(&mut a, None);
        let bindee = x.build(&mut a, None);
        let tail = LetValue { binder, bindee, tail }.build(&mut a, None);
        let loop_body = argument(&mut a, x, tail);
        let value = Literal::Integer(IntegerLiteral::Int64(7)).build(&mut a, None);
        let mut tail = jump(&mut a, join, value);
        if seeded {
            let value = Literal::Integer(IntegerLiteral::Int64(8)).build(&mut a, None);
            let seed = jump(&mut a, recur, value);
            tail = branch(&mut a, tail, seed);
        }
        let tail = LetLabel {
            label: recur,
            kind: LabelKind::Local,
            recursive: true,
            body: loop_body,
            tail,
        }
        .build(&mut a, None);
        let root = LetLabel { label: join, kind: LabelKind::Local, recursive: false, body, tail }
            .build(&mut a, None);
        let program = SpsLowProgram::try_new(a, root, SpsFragment::Duplicating).unwrap();
        let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
        let case = plan.cases[0];
        let facts = Collector::collect(&plan, case);
        let proven = facts.infer();
        let raw = RawScalarPlan::analyze(&plan, case).unwrap();
        for def in [x, alias, y] {
            let expected = seeded.then_some(I64);
            assert_eq!(plan.scalar_type(def), expected, "module proof for {def:?}");
            assert_eq!(raw.get(def), expected);
            let actual = if seeded { U64 } else { I64 };
            assert_eq!(
                facts.verify(&proven, [(def, actual)].into()).unwrap_err(),
                Error::Definition { def, expected, actual: Some(actual) }
            );
        }
        if seeded {
            // An alias may decode its demoted source, and the join may decode the alias.
            for def in [alias, y] {
                facts.verify(&proven, [(def, I64)].into()).unwrap();
            }
        }
        assert_eq!(
            facts.verify(&proven, [(join, I64)].into()).unwrap_err(),
            Error::Definition { def: join, expected: None, actual: Some(I64) }
        );
    }
}

#[test]
fn typed_mismatch_is_not_an_ordinary_escape() {
    let mut a = SpsLowArena::default();
    let x = a.admin.fresh_def();
    let [when_true, when_false] = std::array::from_fn(|_| end(&mut a, &[]));
    let tail = CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
        operands: [x, x].map(|def| def.build(&mut a, None)),
        when_true,
        when_false,
    }
    .build(&mut a, None);
    let binder = x.build(&mut a, None);
    let bindee = Literal::Integer(IntegerLiteral::Int(7)).build(&mut a, None);
    let root = LetValue { binder, bindee, tail }.build(&mut a, None);
    let program = SpsLowProgram::try_new(a, root, SpsFragment::Duplicating).unwrap();
    let plan = ModulePlan::new(&program, RepresentationStrategy::Direct).unwrap();
    let case = plan.cases[0];
    assert_eq!(RawScalarPlan::analyze(&plan, case).unwrap().get(x), Some(INT));
    let mut facts = Collector::collect(&plan, case);
    // Forge the second requirement after public validation, retaining a profitable first use.
    let uses = facts.uses.get_mut(&x).unwrap();
    assert!(matches!(uses.as_slice(), [DefUse::RawOp(INT), DefUse::RawOp(INT)]));
    uses[1] = DefUse::RawOp(I64);
    assert_eq!(facts.solve().unwrap_err(), Error::Use { def: x, expected: I64, actual: INT });
}

#[test]
fn ordinary_escape_cost_depends_on_representation_count_and_depth() {
    for (ty, count, deeper, keep) in [
        (IntegerType::Int64, 1, false, true),
        (IntegerType::Int64, 2, false, false),
        (IntegerType::Int64, 1, true, false),
        (IntegerType::Int, 2, false, true),
        (IntegerType::Int, 3, false, false),
        (IntegerType::Int, 1, true, false),
    ] {
        let mut a = SpsLowArena::default();
        let x = a.admin.fresh_def();
        let mut when_true = end(&mut a, &vec![x; count]);
        if deeper {
            let label = a.admin.fresh_def();
            let stack = StackVar.build(&mut a, None);
            let tail = JumpLabel { label, stack }.build(&mut a, None);
            when_true =
                LetLabel { label, kind: LabelKind::Local, recursive: true, body: when_true, tail }
                    .build(&mut a, None);
        }
        let when_false = end(&mut a, &[]);
        let literal = |n| Literal::Integer(IntegerLiteral::from_value(n, ty));
        let tail = CompareBranch {
            operation: ComparisonOp::Integer(ty, ComparisonPredicate::Lt),
            operands: [x.build(&mut a, None), literal(3).build(&mut a, None)],
            when_true,
            when_false,
        }
        .build(&mut a, None);
        let binder = x.build(&mut a, None);
        let bindee = literal(7).build(&mut a, None);
        let root = LetValue { binder, bindee, tail }.build(&mut a, None);
        let program = SpsLowProgram::try_new(a, root, SpsFragment::Duplicating).unwrap();
        for &strategy in RepresentationStrategy::ALL {
            let plan = ModulePlan::new(&program, strategy).unwrap();
            let raw = RawScalarPlan::analyze(&plan, plan.cases[0]).unwrap();
            let expected = (keep && strategy != RepresentationStrategy::Boxed)
                .then_some(ScalarType::Integer(ty));
            assert_eq!(raw.get(x), expected, "{strategy} {ty:?} {count} {deeper}");
        }
    }
}

#[test]
fn ordinary_closed_argument_forwards_its_producer_type_despite_stale_hints() {
    let mut a = SpsLowArena::default();
    let [closed, local, x, alias, y] = std::array::from_fn(|_| a.admin.fresh_def());
    let tail = end(&mut a, &[]);
    let body = argument(&mut a, y, tail);
    let [left, right] = [x, alias].map(|def| {
        let value = def.build(&mut a, None);
        jump(&mut a, local, value)
    });
    let tail = branch(&mut a, left, right);
    let tail = LetLabel { label: local, kind: LabelKind::Local, recursive: false, body, tail }
        .build(&mut a, None);
    let binder = alias.build(&mut a, None);
    let bindee = x.build(&mut a, None);
    let tail = LetValue { binder, bindee, tail }.build(&mut a, None);
    let body = argument(&mut a, x, tail);
    let value = Literal::Integer(IntegerLiteral::Int(7)).build(&mut a, None);
    let tail = jump(&mut a, closed, value);
    let root = LetLabel { label: closed, kind: LabelKind::Closed, recursive: false, body, tail }
        .build(&mut a, None);
    let program = SpsLowProgram::try_new(a, root, SpsFragment::Duplicating).unwrap();
    for &strategy in RepresentationStrategy::ALL {
        let plan = ModulePlan::new(&program, strategy).unwrap();
        let case = plan.cases[plan.case_labels[&closed]];
        let raw = RawScalarPlan::analyze(&plan, case).unwrap();
        assert_eq!(raw.get(x), None);
        let expected = (strategy != RepresentationStrategy::Boxed).then_some(INT);
        assert_eq!(raw.get(alias), expected, "{strategy}");
        assert_eq!(raw.get(y), expected, "{strategy}");
    }
}
