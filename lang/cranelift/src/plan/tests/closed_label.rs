use super::*;
use crate::{
    ClosedLabelError as Error, Emitter, NativeTarget,
    plan::{ClosedLabelAbi, ClosedLabelCollector},
};
use std::collections::HashMap;
use zydeco_stackir::low::layout::{
    ClosedLabelTransport, ClosedParameter, ValueRep, ValueRep::Word,
};
use zydeco_stackir::protocol::ValueProtocol;

const UNARY: ValueRep = ValueRep::FlattenedTuple { arity: 1 };
const PAIR: ValueRep = ValueRep::FlattenedTuple { arity: 2 };

fn reps(row: &ClosedLabelAbi) -> Vec<ValueRep> {
    row.params.iter().map(|param| param.rep).collect()
}

fn int(n: i64, arena: &mut SpsLowArena) -> ValueId {
    Literal::Integer(IntegerLiteral::Int(n)).build(arena, None)
}

fn arguments(arena: &mut SpsLowArena, groups: &[ValueRep]) -> (Vec<VPatId>, Vec<ValueId>) {
    let mut numbers = (20..).step_by(2);
    groups
        .iter()
        .map(|&rep| match rep {
            | Word => {
                (arena.admin.fresh_def().build(arena, None), int(numbers.next().unwrap(), arena))
            }
            | ValueRep::FlattenedTuple { arity } => {
                let fields: Vec<VPatId> =
                    (0..arity).map(|_| arena.admin.fresh_def().build(arena, None)).collect();
                let items: Vec<ValueId> =
                    numbers.by_ref().take(arity).map(|n| int(n, arena)).collect();
                (VCons::new(fields).build(arena, None), VCons::new(items).build(arena, None))
            }
            | ValueRep::RawScalar(_) => unreachable!(),
        })
        .unzip()
}

#[derive(Clone, Copy, Debug)]
enum Caller {
    Short,
    SelfJump,
    Matching,
    OtherInteger,
    BoxedTuple(usize),
}

struct Fixture {
    program: SpsLowProgram,
    p: DefId,
    q: DefId,
    other_stack: StackId,
    other_value: ValueId,
    ambient: StackId,
}

// The second edge comes from the uncalled Q or from P itself.
fn program(caller: Caller) -> Fixture {
    let mut arena = SpsLowArena::default();
    let [p, q] = std::array::from_fn(|_| arena.admin.fresh_def());
    let (patterns, values) = match caller {
        | Caller::BoxedTuple(arity) => arguments(&mut arena, &[ValueRep::FlattenedTuple { arity }]),
        | _ => arguments(&mut arena, &[Word, Word]),
    };
    if matches!(caller, Caller::OtherInteger) {
        let protocol = ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int));
        arena.inner.pattern_protocols.insert_new(patterns[0], protocol);
    }
    let ambient = StackVar.build(&mut arena, None);
    let stack = push_args(&mut arena, &values, ambient);
    let full = JumpLabel { label: p, stack }.build(&mut arena, None);
    let mut binders = Vec::new();
    let args = match caller {
        | Caller::Short | Caller::SelfJump => vec![int(19, &mut arena)],
        | Caller::Matching => vec![int(19, &mut arena), int(23, &mut arena)],
        | Caller::OtherInteger => vec![
            Literal::Integer(IntegerLiteral::Int64(19)).build(&mut arena, None),
            int(23, &mut arena),
        ],
        | Caller::BoxedTuple(_) => {
            let v = arena.admin.fresh_def();
            binders.push(v.build(&mut arena, None));
            vec![v.build(&mut arena, None)]
        }
    };
    let ambient = StackVar.build(&mut arena, None);
    let stack = push_args(&mut arena, &args, ambient);
    let other = JumpLabel { label: p, stack }.build(&mut arena, None);
    let other = build_let_args(&mut arena, &binders, other);
    let recursive = matches!(caller, Caller::SelfJump);
    let (end, tail) = if recursive {
        (other, full)
    } else {
        let code = int(0, &mut arena);
        let ambient = StackVar.build(&mut arena, None);
        let stack = Cons(code, ambient).build(&mut arena, None);
        let exit =
            ExternCall { function: ExternalFunction::Host(BuiltinValueRole::Exit.into()), stack }
                .build(&mut arena, None);
        let tail = LetLabel {
            label: q,
            kind: LabelKind::Closed,
            recursive: false,
            body: other,
            tail: full,
        }
        .build(&mut arena, None);
        (exit, tail)
    };
    let body = build_let_args(&mut arena, &patterns, end);
    let root = LetLabel { label: p, kind: LabelKind::Closed, recursive, body, tail }
        .build(&mut arena, None);
    let program = SpsLowProgram::try_new(arena, root, SpsFragment::Duplicating).unwrap();
    Fixture { program, p, q, other_stack: stack, other_value: args[0], ambient }
}

fn emit(caller: Caller) {
    let Fixture { program, p, q, .. } = program(caller);
    for &strategy in RepresentationStrategy::ALL {
        Emitter::new(&program, NativeTarget::host().unwrap())
            .with_representation(strategy)
            .run()
            .unwrap();
        let plan = ModulePlan::new(&program, strategy).unwrap();
        assert_eq!(plan.closed_label(q), Some(ClosedLabelTransport::StackOnly));
        if strategy == RepresentationStrategy::Boxed {
            assert_eq!(plan.closed_label(p), Some(ClosedLabelTransport::StackOnly));
        } else {
            let width =
                if matches!(caller, Caller::Matching | Caller::OtherInteger) { 2 } else { 1 };
            assert_eq!(
                reps(plan.closed_labels.get(&p).unwrap()),
                vec![Word; width],
                "{strategy} {caller:?}"
            );
        }
    }
}

#[test]
fn scalar_argument_preserves_unused_word_fallback() {
    use zydeco_syntax::scalar::ScalarType;
    let ty = IntegerType::Int64;
    for (actual, alias) in
        [(ty, false), (IntegerType::Int, false), (ty, true), (IntegerType::Int, true)]
    {
        let mut a = SpsLowArena::default();
        let [j, k, x, z, y] = std::array::from_fn(|_| a.admin.fresh_def());
        let [px, pz] = [x, z].map(|def| {
            let pat = def.build(&mut a, None);
            a.inner
                .pattern_protocols
                .insert_new(pat, ValueProtocol::Primitive(PrimitiveType::Integer(ty)));
            pat
        });
        let end = SHole(StackVar.build(&mut a, None)).build(&mut a, None);
        let closed = build_let_args(&mut a, &[pz], end);
        let arg = if alias { y } else { x }.build(&mut a, None);
        let ambient = StackVar.build(&mut a, None);
        let stack = push_args(&mut a, &[arg], ambient);
        let call = JumpLabel { label: k, stack }.build(&mut a, None);
        let value = Literal::Integer(IntegerLiteral::from_value(7, actual)).build(&mut a, None);
        let tail = if alias {
            let bindee = x.build(&mut a, None);
            for id in [value, bindee, arg] {
                a.inner
                    .value_protocols
                    .insert_new(id, ValueProtocol::Primitive(PrimitiveType::Integer(ty)));
            }
            let tail =
                LetValue { binder: y.build(&mut a, None), bindee, tail: call }.build(&mut a, None);
            LetValue { binder: px, bindee: value, tail }.build(&mut a, None)
        } else {
            let body = build_let_args(&mut a, &[px], call);
            let ambient = StackVar.build(&mut a, None);
            let stack = push_args(&mut a, &[value], ambient);
            let tail = JumpLabel { label: j, stack }.build(&mut a, None);
            LetLabel { label: j, kind: LabelKind::Local, recursive: false, body, tail }
                .build(&mut a, None)
        };
        let root =
            LetLabel { label: k, kind: LabelKind::Closed, recursive: false, body: closed, tail }
                .build(&mut a, None);
        let program = SpsLowProgram::try_new(a, root, SpsFragment::Duplicating).unwrap();
        for &policy in RepresentationStrategy::ALL {
            let plan = ModulePlan::new(&program, policy).unwrap();
            if policy == RepresentationStrategy::Boxed {
                assert!(plan.closed_labels.is_empty());
                continue;
            }
            let raw = ValueRep::RawScalar(ScalarType::Integer(ty));
            assert_eq!(
                reps(&plan.closed_labels[&k]),
                [if actual == ty { raw } else { Word }],
                "{policy}"
            );
            if actual != ty {
                reject(
                    &plan,
                    k,
                    |row| row.params[0].rep = raw,
                    Error::Argument { label: k, stack, slot: 0, expected: raw, value: arg },
                );
            }
        }
    }
}

#[test]
fn uncalled_short_caller() {
    emit(Caller::Short);
}

#[test]
fn uncalled_boxed_tuple_caller() {
    emit(Caller::BoxedTuple(1));
    emit(Caller::BoxedTuple(2));
}

#[test]
fn uncalled_matching_caller() {
    emit(Caller::Matching);
}

// Mutate only the selected row. Recollect the original evidence from the frozen program.
pub(super) fn reject(
    plan: &ModulePlan<'_>, label: DefId, mutate: impl FnOnce(&mut ClosedLabelAbi), expected: Error,
) {
    let mut rows = plan.closed_labels.clone();
    mutate(rows.get_mut(&label).unwrap());
    reject_rows(plan, rows, expected);
}

fn collect<'a>(plan: &'a ModulePlan<'_>) -> ClosedLabelCollector<'a> {
    ClosedLabelCollector::collect(
        plan.arena,
        &plan.cases,
        &plan.case_labels,
        &plan.layout,
        &plan.scalars,
        plan.strategy,
    )
}

fn reject_rows(plan: &ModulePlan<'_>, rows: HashMap<DefId, ClosedLabelAbi>, expected: Error) {
    let facts = collect(plan);
    assert_eq!(facts.verify(&plan.cases, rows).unwrap_err(), expected);
    facts.verify(&plan.cases, facts.select(&plan.cases)).unwrap();
}

#[test]
fn rejects_overlong_prefix_on_uncalled_and_recursive_edges() {
    for caller in [Caller::Short, Caller::SelfJump] {
        let fixture = program(caller);
        let label = fixture.p;
        let plan = ModulePlan::new(&fixture.program, RepresentationStrategy::Local).unwrap();
        let row = plan.closed_labels.get(&label).unwrap();
        assert_eq!(reps(row), [Word]);
        let Computation::LetArg(ref next) = plan.arena.inner.compus[row.inner_body] else {
            panic!("expected remaining binding")
        };
        let stack = fixture.other_stack;
        assert_eq!(plan.layout.peel_args(stack, 2), (vec![fixture.other_value], fixture.ambient));
        reject(
            &plan,
            label,
            |row| {
                row.params.push(ClosedParameter { pattern: next.binder.0, rep: Word });
                row.inner_body = next.tail;
            },
            Error::Prefix { label, stack, expected: 2, actual: 1 },
        );
        reject(
            &plan,
            label,
            |row| row.inner_body = next.tail,
            Error::Body { label, expected: row.inner_body, actual: next.tail },
        );
    }
}

#[test]
fn rejects_flattening_an_ordinary_tuple_variable() {
    for arity in [1, 2] {
        let fixture = program(Caller::BoxedTuple(arity));
        let plan = ModulePlan::new(&fixture.program, RepresentationStrategy::Local).unwrap();
        assert_eq!(reps(plan.closed_labels.get(&fixture.p).unwrap()), [Word]);
        let expected = ValueRep::FlattenedTuple { arity };
        reject(
            &plan,
            fixture.p,
            |row| row.params[0].rep = expected,
            Error::Argument {
                label: fixture.p,
                stack: fixture.other_stack,
                slot: 0,
                expected,
                value: fixture.other_value,
            },
        );
    }
}

fn after_first_binding(plan: &ModulePlan<'_>, label: DefId) -> CompuId {
    let body = plan.cases[plan.case_labels[&label]].body;
    let Computation::LetArg(ref binding) = plan.arena.inner.compus[body] else {
        panic!("expected first binding")
    };
    binding.tail
}

#[test]
fn rejects_reordered_missing_and_empty_bindings() {
    let fixture = program(Caller::Matching);
    let label = fixture.p;
    let plan = ModulePlan::new(&fixture.program, RepresentationStrategy::Local).unwrap();
    let row = plan.closed_labels.get(&label).unwrap();
    let [first, second] = row.params.as_slice() else { panic!("expected two bindings") };
    reject(
        &plan,
        label,
        |row| row.params.swap(0, 1),
        Error::Pattern { label, slot: 0, expected: first.pattern, actual: second.pattern },
    );
    reject(
        &plan,
        label,
        |row| row.params.truncate(1),
        Error::Body { label, expected: after_first_binding(&plan, label), actual: row.inner_body },
    );
    reject(
        &plan,
        label,
        |row| row.params.clear(),
        Error::Bindings { label, params: 0, patterns: 0, available: 0 },
    );
}

#[test]
fn rejects_specializing_boxed_or_uncalled_targets() {
    let fixture = program(Caller::BoxedTuple(2));
    let plan = ModulePlan::new(&fixture.program, RepresentationStrategy::Local).unwrap();
    let boxed = ModulePlan::new(&fixture.program, RepresentationStrategy::Boxed).unwrap();
    reject_rows(&boxed, plan.closed_labels.clone(), Error::Ineligible { label: fixture.p });
    let mut rows = plan.closed_labels.clone();
    rows.insert(fixture.q, rows[&fixture.p].clone());
    reject_rows(&plan, rows, Error::Ineligible { label: fixture.q });
}

#[test]
fn rejects_specializing_a_value_referenced_target() {
    let Fixture { program, p: label, .. } = program(Caller::Matching);
    let rows = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap().closed_labels;
    assert_eq!(reps(rows.get(&label).unwrap()), [Word, Word]);

    // Value references anywhere in the arena disqualify even a reachable jump target.
    let (mut arena, root) = program.into_parts();
    let _: ValueId = label.build(&mut arena, None);
    let program = SpsLowProgram::try_new(arena, root, SpsFragment::Duplicating).unwrap();
    let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
    assert!(!plan.closed_labels.contains_key(&label));
    reject_rows(&plan, rows, Error::Ineligible { label });
}

fn grouped(groups: &[ValueRep]) -> (SpsLowProgram, DefId) {
    let mut arena = SpsLowArena::default();
    let (patterns, values) = arguments(&mut arena, groups);
    closed_program(arena, &patterns, &values)
}

fn closed_program(
    mut arena: SpsLowArena, patterns: &[VPatId], values: &[ValueId],
) -> (SpsLowProgram, DefId) {
    let label = arena.admin.fresh_def();
    let end = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
    let body = build_let_args(&mut arena, patterns, end);
    let ambient = StackVar.build(&mut arena, None);
    let stack = push_args(&mut arena, values, ambient);
    let tail = JumpLabel { label, stack }.build(&mut arena, None);
    let root = LetLabel { label, kind: LabelKind::Closed, recursive: false, body, tail }
        .build(&mut arena, None);
    (SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap(), label)
}

#[test]
fn distinguishes_a_word_from_a_unary_product_and_rejects_zero_arity() {
    let zero = ValueRep::FlattenedTuple { arity: 0 };
    for (expected, actual) in [(Word, UNARY), (UNARY, zero)] {
        let (program, label) = grouped(&[expected]);
        let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
        assert_eq!(reps(plan.closed_labels.get(&label).unwrap()), [expected]);
        reject(
            &plan,
            label,
            |row| row.params[0].rep = actual,
            Error::Representation { label, slot: 0, expected, actual },
        );
    }
}

#[test]
fn unit_uses_one_word_even_with_no_fields() {
    let mut arena = SpsLowArena::default();
    let pattern = Triv.build(&mut arena, None);
    let value = Triv.build(&mut arena, None);
    let (program, label) = closed_program(arena, &[pattern], &[value]);
    let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
    assert_eq!(reps(&plan.closed_labels[&label]), [Word]);
    let actual = ValueRep::FlattenedTuple { arity: 0 };
    reject(
        &plan,
        label,
        |row| row.params[0].rep = actual,
        Error::Representation { label, slot: 0, expected: Word, actual },
    );
}

#[test]
fn accepts_passing_a_unary_product_as_a_word() {
    let (program, label) = grouped(&[UNARY]);
    let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
    let mut rows = plan.closed_labels.clone();
    let row = rows.get_mut(&label).unwrap();
    assert_eq!(reps(row), [UNARY]);
    row.params[0].rep = Word;
    let verified = collect(&plan).verify(&plan.cases, rows).unwrap();
    assert_eq!(reps(verified.get(&label).unwrap()), [Word]);
}

#[test]
fn rejects_splitting_a_pair_or_merging_two_words() {
    let (program, label) = grouped(&[PAIR]);
    let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
    let pair = plan.closed_labels.get(&label).unwrap();
    assert_eq!(reps(pair), [PAIR]);
    let ValuePattern::VCons(fields) = &plan.arena.inner.vpats[pair.params[0].pattern] else {
        panic!("expected a pair pattern")
    };
    reject(
        &plan,
        label,
        |row| {
            row.params = fields
                .items
                .iter()
                .map(|&pattern| ClosedParameter { pattern, rep: Word })
                .collect();
            assert!(row.transport().slots().eq(pair.transport().slots()));
        },
        Error::Bindings { label, params: 2, patterns: 2, available: 1 },
    );

    let (program, label) = grouped(&[Word, Word]);
    let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
    assert_eq!(reps(plan.closed_labels.get(&label).unwrap()), [Word, Word]);
    reject(
        &plan,
        label,
        |row| {
            row.params.truncate(1);
            row.params[0].rep = PAIR;
            row.inner_body = after_first_binding(&plan, label);
        },
        Error::Representation { label, slot: 0, expected: Word, actual: PAIR },
    );
}

#[test]
fn rejects_exchanged_product_arities_at_equal_width() {
    for groups in [[UNARY, PAIR], [PAIR, UNARY]] {
        let (program, label) = grouped(&groups);
        let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
        assert_eq!(reps(plan.closed_labels.get(&label).unwrap()), groups);
        let [expected, actual] = groups;
        reject(
            &plan,
            label,
            |row| {
                row.params[0].rep = actual;
                row.params[1].rep = expected;
            },
            Error::Representation { label, slot: 0, expected, actual },
        );
    }
}

#[test]
fn seven_words_leave_one_register_for_a_pair() {
    let (program, label) = grouped(&[Word, Word, Word, Word, Word, Word, Word, PAIR]);
    let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
    assert_eq!(reps(plan.closed_labels.get(&label).unwrap()), [Word; 8]);
    reject(&plan, label, |row| row.params[7].rep = PAIR, Error::Width { label, width: 9 });
}

#[test]
fn rejects_a_raw_scalar_unsupported_by_an_uncalled_edge() {
    use zydeco_syntax::scalar::ScalarType;
    let Fixture { program, p: label, other_stack: stack, other_value: value, .. } =
        program(Caller::OtherInteger);
    let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
    let expected = ValueRep::RawScalar(ScalarType::Integer(IntegerType::Int));
    assert_eq!(reps(&plan.closed_labels[&label]), [Word, Word]);
    reject(
        &plan,
        label,
        |row| row.params[0].rep = expected,
        Error::Argument { label, stack, slot: 0, expected, value },
    );
}

#[test]
fn rejects_passing_an_unboxed_local_product_as_a_word() {
    let (program, label) = grouped(&[PAIR]);
    let (mut arena, tail) = program.into_parts();
    let (patterns, values) = arguments(&mut arena, &[PAIR]);
    let value = values[0];
    let root = LetValue { binder: patterns[0], bindee: value, tail }.build(&mut arena, None);
    // Forge a caller referencing the direct let product without sharing nodes in the program.
    let stack = Cons(value, StackVar.build(&mut arena, None)).build(&mut arena, None);
    let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
    let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
    assert!(plan.layout.unboxing().values.contains(value));
    let mut facts = collect(&plan);
    facts.closed_jumps.get_mut(&label).unwrap().push(stack);
    let mut rows = plan.closed_labels.clone();
    facts.verify(&plan.cases, rows.clone()).unwrap();
    rows.get_mut(&label).unwrap().params[0].rep = Word;
    assert_eq!(
        facts.verify(&plan.cases, rows).unwrap_err(),
        Error::Argument { label, stack, slot: 0, expected: Word, value }
    );
    facts.verify(&plan.cases, facts.select(&plan.cases)).unwrap();
}

#[test]
fn nested_product_binder_keeps_its_word() {
    let mut arena = SpsLowArena::default();
    let (fields, items) = arguments(&mut arena, &[UNARY, Word]);
    let binder = VCons::new(fields).build(&mut arena, None);
    let value = VCons::new(items).build(&mut arena, None);
    let (program, label) = closed_program(arena, &[binder], &[value]);
    let plan = ModulePlan::new(&program, RepresentationStrategy::Local).unwrap();
    assert_eq!(reps(&plan.closed_labels[&label]), [Word]);
    reject(
        &plan,
        label,
        |row| row.params[0].rep = PAIR,
        Error::Representation { label, slot: 0, expected: Word, actual: PAIR },
    );
}
