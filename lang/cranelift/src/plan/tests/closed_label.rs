use super::*;
use crate::{
    ClosedLabelError as Error, ClosedParamAbi, Emitter, NativeTarget,
    plan::{ClosedLabelAbi, ClosedLabelCollector},
};
use std::collections::HashMap;

fn int(n: i64, arena: &mut SpsLowArena) -> ValueId {
    Literal::Integer(IntegerLiteral::Int(n)).build(arena, None)
}

#[derive(Clone, Copy, Debug)]
enum Caller {
    Short,
    SelfJump,
    Matching,
    BoxedTuple,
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
    let [p, q, a, b] = std::array::from_fn(|_| arena.admin.fresh_def());
    let fields: Vec<VPatId> = [a, b].map(|d| d.build(&mut arena, None)).into();
    let values: Vec<ValueId> = [20, 22].map(|n| int(n, &mut arena)).into();
    let (patterns, values) = if matches!(caller, Caller::BoxedTuple) {
        (
            vec![VCons::new(fields).build(&mut arena, None)],
            vec![VCons::new(values).build(&mut arena, None)],
        )
    } else {
        (fields, values)
    };
    let ambient = StackVar.build(&mut arena, None);
    let stack = push_args(&mut arena, &values, ambient);
    let full = JumpLabel { label: p, stack }.build(&mut arena, None);
    let mut binders = Vec::new();
    let args = match caller {
        | Caller::Short | Caller::SelfJump => vec![int(19, &mut arena)],
        | Caller::Matching => vec![int(19, &mut arena), int(23, &mut arena)],
        | Caller::BoxedTuple => {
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
        assert!(plan.closed_label(q).is_none());
        if strategy == RepresentationStrategy::Boxed {
            assert!(plan.closed_label(p).is_none());
        } else {
            let width = if matches!(caller, Caller::Matching) { 2 } else { 1 };
            assert_eq!(
                plan.closed_label(p).unwrap().params,
                vec![ClosedParamAbi::Word; width],
                "{strategy} {caller:?}"
            );
        }
    }
}

#[test]
fn uncalled_short_caller() {
    emit(Caller::Short);
}

#[test]
fn uncalled_boxed_tuple_caller() {
    emit(Caller::BoxedTuple);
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

fn reject_rows(plan: &ModulePlan<'_>, rows: HashMap<DefId, ClosedLabelAbi>, expected: Error) {
    let facts = ClosedLabelCollector::collect(
        plan.arena,
        &plan.cases,
        &plan.case_labels,
        &plan.layout,
        &plan.scalars,
        plan.strategy,
    );
    assert_eq!(facts.verify(&plan.cases, rows).unwrap_err(), expected);
    facts.verify(&plan.cases, facts.select(&plan.cases)).unwrap();
}

#[test]
fn rejects_overlong_prefix_on_uncalled_and_recursive_edges() {
    for caller in [Caller::Short, Caller::SelfJump] {
        let fixture = program(caller);
        let label = fixture.p;
        let plan = ModulePlan::new(&fixture.program, RepresentationStrategy::Local).unwrap();
        let row = plan.closed_label(label).unwrap();
        assert_eq!(row.params, [ClosedParamAbi::Word]);
        let Computation::LetArg(ref next) = plan.arena.inner.compus[row.inner_body] else {
            panic!("expected remaining binding")
        };
        let stack = fixture.other_stack;
        assert_eq!(plan.layout.peel_args(stack, 2), (vec![fixture.other_value], fixture.ambient));
        reject(
            &plan,
            label,
            |row| {
                row.params.push(ClosedParamAbi::Word);
                row.patterns.push(next.binder.0);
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
    let fixture = program(Caller::BoxedTuple);
    let plan = ModulePlan::new(&fixture.program, RepresentationStrategy::Local).unwrap();
    let expected = ClosedParamAbi::FlattenedTuple { arity: 2 };
    reject(
        &plan,
        fixture.p,
        |row| row.params[0] = expected,
        Error::Argument {
            label: fixture.p,
            stack: fixture.other_stack,
            slot: 0,
            expected,
            value: fixture.other_value,
        },
    );
}

#[test]
fn rejects_reordered_missing_and_empty_bindings() {
    let fixture = program(Caller::Matching);
    let label = fixture.p;
    let plan = ModulePlan::new(&fixture.program, RepresentationStrategy::Local).unwrap();
    let patterns = &plan.closed_label(label).unwrap().patterns;
    reject(
        &plan,
        label,
        |row| row.patterns.swap(0, 1),
        Error::Pattern { label, slot: 0, expected: patterns[0], actual: patterns[1] },
    );
    reject(
        &plan,
        label,
        |row| row.patterns.truncate(1),
        Error::Bindings { label, params: 2, patterns: 1, available: 2 },
    );
    reject(
        &plan,
        label,
        |row| {
            row.patterns.clear();
            row.params.clear();
        },
        Error::Bindings { label, params: 0, patterns: 0, available: 0 },
    );
}

#[test]
fn rejects_specializing_boxed_or_uncalled_targets() {
    let fixture = program(Caller::BoxedTuple);
    let plan = ModulePlan::new(&fixture.program, RepresentationStrategy::Local).unwrap();
    let boxed = ModulePlan::new(&fixture.program, RepresentationStrategy::Boxed).unwrap();
    reject_rows(&boxed, plan.closed_labels.clone(), Error::Ineligible { label: fixture.p });
    let mut rows = plan.closed_labels.clone();
    rows.insert(fixture.q, rows[&fixture.p].clone());
    reject_rows(&plan, rows, Error::Ineligible { label: fixture.q });
}
