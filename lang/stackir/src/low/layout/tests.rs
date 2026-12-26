use super::*;
use crate::{
    SpsFragment,
    low::representation::{Local, RepresentationStrategy},
};
use std::cell::RefCell;

mod returns;

/// The caller sentinel must survive both omitting an empty environment and expanding a tuple.
struct Fixture {
    program: SpsLowProgram,
    package: StackId,
    code: ValueId,
    residual: StackId,
    entry: EntryParameters,
    outer: ValueId,
    values: Vec<ValueId>,
    patterns: Vec<VPatId>,
    result: VPatId,
    sentinel: ValueId,
}

impl Fixture {
    fn saved_value(arena: &mut SpsLowArena, width: usize) -> (ValueId, Vec<ValueId>) {
        let fields: Vec<ValueId> = (0..width)
            .map(|i| {
                if i == 1 {
                    // A nested product still travels in one word.
                    let pair = (0..2).map(|_| Triv.build(arena, None)).collect();
                    VCons::new(pair).build(arena, None)
                } else {
                    Triv.build(arena, None)
                }
            })
            .collect();
        let value = match fields.as_slice() {
            | [] => Triv.build(arena, None),
            | [single] => *single,
            | _ => VCons::new(fields.clone()).build(arena, None),
        };
        (value, fields)
    }

    fn new(width: usize, recursive: bool) -> Self {
        let mut arena = SpsLowArena::default();
        let (outer, values) = Self::saved_value(&mut arena, width);
        let mut patterns: Vec<VPatId> = (0..width).map(|_| Hole.build(&mut arena, None)).collect();
        if width >= 2 {
            let pair = (0..2).map(|_| Hole.build(&mut arena, None)).collect();
            patterns[1] = VCons::new(pair).build(&mut arena, None);
        }
        let environment = match patterns.as_slice() {
            | [] => Triv.build(&mut arena, None),
            | [single] => *single,
            | _ => VCons::new(patterns.clone()).build(&mut arena, None),
        };
        let label = arena.admin.fresh_def();
        let result = Hole.build(&mut arena, None);
        let entry = EntryParameters::Continuation { result, environment };
        let ambient = StackVar.build(&mut arena, None);
        let body = if recursive {
            let target = label.build(&mut arena, None);
            let result = Triv.build(&mut arena, None);
            let (saved, _) = Self::saved_value(&mut arena, width);
            let stack = Cons(saved, ambient).build(&mut arena, None);
            Jump { target, argument: EntryArgument::Continuation { result }, stack }
                .build(&mut arena, None)
        } else {
            SHole(ambient).build(&mut arena, None)
        };
        let code = Block { label, entry, body }.build(&mut arena, None);
        let ambient = StackVar.build(&mut arena, None);
        let sentinel: ValueId = Literal::Integer(IntegerLiteral::Int(42)).build(&mut arena, None);
        let suffix = Cons(sentinel, ambient).build(&mut arena, None);
        let residual = Cons(outer, suffix).build(&mut arena, None);
        let package = ContinuationPackage { code, residual }.build(&mut arena, None);
        let root = SHole(package).build(&mut arena, None);
        let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
        Self { program, package, code, residual, entry, outer, values, patterns, result, sentinel }
    }

    fn check(&self, policy: &dyn RepresentationPolicy, expanded: bool) {
        let plan = CallLayout::new(&self.program, policy).unwrap();
        let mut saved = if expanded { self.values.clone() } else { vec![self.outer] };
        saved.push(self.sentinel);
        let mut words = vec![StackWord::Value(self.code)];
        words.extend(saved.into_iter().map(StackWord::Value));
        assert_eq!(plan.stack(self.package).collect::<Vec<_>>(), words);
        assert_eq!(plan.stack(self.residual).collect::<Vec<_>>(), words[1..]);
        let mut bindings = vec![(EntryRole::Result, self.result)];
        if expanded {
            bindings.extend(self.patterns.iter().map(|&p| (EntryRole::Environment, p)));
            assert_eq!(plan.peel_args(self.residual, 2), (vec![], self.residual));
        } else {
            bindings.push((EntryRole::Environment, self.entry.environment()));
        }
        assert_eq!(plan.entry_abi(self.entry).bindings().collect::<Vec<_>>(), bindings);
        assert_eq!(plan.peel_args(self.package, 1), (vec![], self.package));
    }

    fn reject_forged_recursive_layout(width: usize) {
        Self::new(width, false).check(&Local, true);
        let fixture = Self::new(width, true);
        fixture.check(&Local, false);
        let arena = &fixture.program.arena().inner;
        let package = fixture.package;
        let pattern = fixture.entry.environment();
        let (unboxing, self_references) = LocalUnboxing::select(&fixture.program, &Local);
        let mut captures = unboxing.captures;
        // Bypass only the self-reference guard during selection. Verify with the real facts.
        captures.select(arena, package, &IdBitSet::new(), &Local);
        assert_eq!(captures.producers.get(&fixture.outer), Some(&0));
        assert_eq!(captures.consumers.get(&pattern), Some(&0));
        assert_eq!(
            captures.rows,
            [CaptureLayout {
                package,
                code: fixture.code,
                value: fixture.outer,
                pattern,
                fields: fixture
                    .values
                    .iter()
                    .copied()
                    .zip(fixture.patterns.iter().copied())
                    .collect(),
            }]
        );
        assert_eq!(
            captures.check(arena, &self_references),
            Err(LayoutError::Capture { package, pattern })
        );
        fixture.check(&Local, false);
    }
}

#[test]
fn stack_and_entry_share_field_order_across_replanning() {
    for width in [0, 1, 3] {
        let fixture = Fixture::new(width, false);
        for &policy in RepresentationStrategy::ALL {
            fixture.check(&policy, policy != RepresentationStrategy::Boxed && width != 1);
        }
    }
}

#[test]
fn self_jump_with_an_independent_residual_keeps_the_environment_word() {
    for width in [0, 3] {
        let fixture = Fixture::new(width, true);
        for &policy in RepresentationStrategy::ALL {
            fixture.check(&policy, false);
        }
    }
}

#[test]
fn rejects_forged_recursive_unit_layout() {
    Fixture::reject_forged_recursive_layout(0);
}

#[test]
fn rejects_forged_recursive_three_field_layout() {
    Fixture::reject_forged_recursive_layout(3);
}

#[test]
fn nested_self_jump_keeps_only_its_own_environment_word() {
    let inner = Fixture::new(0, true);
    let (mut arena, body) = inner.program.into_parts();
    let label = arena.admin.fresh_def();
    let result = Hole.build(&mut arena, None);
    let environment = Triv.build(&mut arena, None);
    let entry = EntryParameters::Continuation { result, environment };
    let code = Block { label, entry, body }.build(&mut arena, None);
    let saved: ValueId = Triv.build(&mut arena, None);
    let residual = Cons(saved, StackVar.build(&mut arena, None)).build(&mut arena, None);
    let outer = ContinuationPackage { code, residual }.build(&mut arena, None);
    let root = SHole(outer).build(&mut arena, None);
    let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
    let layout = CallLayout::new(&program, &Local).unwrap();
    assert!(layout.stack(outer).eq([StackWord::Value(code)]));
    assert!(
        layout
            .stack(inner.package)
            .eq([inner.code, inner.outer, inner.sentinel].map(StackWord::Value))
    );
    assert_eq!(layout.entry_abi(entry).slots().count(), 1);
    assert_eq!(layout.entry_abi(inner.entry).slots().count(), 2);
}

#[test]
fn reopening_forwards_the_opaque_suffix_and_binds_a_product_result_once() {
    let mut arena = SpsLowArena::default();
    let [label, first, second] = std::array::from_fn(|_| arena.admin.fresh_def());
    let fields = (0..2).map(|_| Hole.build(&mut arena, None)).collect();
    let result: VPatId = VCons::new(fields).build(&mut arena, None);
    let fields = (0..2).map(|_| Hole.build(&mut arena, None)).collect();
    let environment = VCons::new(fields).build(&mut arena, None);
    let entry = EntryParameters::Continuation { result, environment };
    let body = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
    let code = Block { label, entry, body }.build(&mut arena, None);
    let fields: [ValueId; 2] = std::array::from_fn(|_| Triv.build(&mut arena, None));
    let saved: ValueId = VCons::new(fields.into()).build(&mut arena, None);
    let residual = Cons(saved, StackVar.build(&mut arena, None)).build(&mut arena, None);
    let original = ContinuationPackage { code, residual }.build(&mut arena, None);

    let opened = first.build(&mut arena, None);
    let residual = StackVar.build(&mut arena, None);
    let forwarded = ContinuationPackage { code: opened, residual }.build(&mut arena, None);
    let items = (0..2).map(|_| Triv.build(&mut arena, None)).collect();
    let pair = VCons::new(items).build(&mut arena, None);
    let jump = Jump {
        target: second.build(&mut arena, None),
        argument: EntryArgument::Continuation { result: pair },
        stack: StackVar.build(&mut arena, None),
    }
    .build(&mut arena, None);
    let body =
        OpenContinuation { package: forwarded, code: second.build(&mut arena, None), body: jump }
            .build(&mut arena, None);
    let root = OpenContinuation { package: original, code: first.build(&mut arena, None), body }
        .build(&mut arena, None);
    let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
    let layout = CallLayout::new(&program, &Local).unwrap();
    assert!(layout.stack(original).eq([code, fields[0], fields[1]].map(StackWord::Value)));
    assert!(layout.stack(forwarded).eq([StackWord::Value(opened)]));
    assert_eq!(layout.stack(residual).next(), None);
    assert!(
        layout
            .jump_abi(EntryArgument::Continuation { result: pair })
            .slots()
            .eq([JumpSlot::Value(pair)])
    );
    assert_eq!(layout.entry_abi(entry).slots().next(), Some(EntrySlot::Result(result)));
    assert_eq!(layout.entry_abi(entry).slots().count(), 3);
    let cells = crate::low::unbox::CellCounts::collect(&program, Some(layout.unboxing()));
    assert_eq!((cells.products, cells.eliminated), (1, 1));
}

#[test]
fn each_pair_queries_the_policy_once_even_on_refusal() {
    struct RecordingPolicy {
        accept: bool,
        widths: RefCell<Vec<usize>>,
    }
    impl RepresentationPolicy for RecordingPolicy {
        fn unbox(&self, opportunity: UnboxingOpportunity) -> bool {
            assert_eq!(opportunity.reason, UnboxingReason::DirectProduct);
            self.widths.borrow_mut().push(opportunity.fields);
            self.accept
        }
    }
    for accept in [false, true] {
        let policy = RecordingPolicy { accept, widths: RefCell::default() };
        for width in [0, 1, 3] {
            Fixture::new(width, false).check(&policy, accept && width != 1);
        }
        Fixture::new(0, true).check(&policy, false);
        Fixture::new(3, true).check(&policy, false);
        assert_eq!(policy.widths.into_inner(), [0, 3]);
    }
}

#[test]
fn rejects_misindexed_or_reordered_fields_before_emission() {
    let fixture = Fixture::new(3, false);
    let arena = &fixture.program.arena().inner;
    let pattern = fixture.entry.environment();
    let expected = LayoutError::Capture { package: fixture.package, pattern };
    let (unboxing, self_references) = LocalUnboxing::select(&fixture.program, &Local);
    let mut captures = unboxing.captures;
    captures.check(arena, &self_references).unwrap();
    captures.rows[0].fields.swap(0, 1);
    assert_eq!(captures.check(arena, &self_references), Err(expected.clone()));
    captures.rows[0].fields.swap(0, 1);
    captures.consumers.remove(&pattern);
    assert_eq!(captures.check(arena, &self_references), Err(expected.clone()));
    captures.consumers.insert(pattern, 0);
    captures.select(arena, fixture.package, &self_references, &Local);
    assert_eq!(captures.check(arena, &self_references), Err(expected));
}

#[test]
fn peeling_leaves_the_expanded_capture_and_its_sentinel_intact() {
    let fixture = Fixture::new(3, false);
    let local = CallLayout::new(&fixture.program, &Local).unwrap();
    let boxed = CallLayout::new(&fixture.program, &RepresentationStrategy::Boxed).unwrap();
    let Stack::Arg(Cons(_, suffix)) = fixture.program.arena().inner.stacks[fixture.residual] else {
        unreachable!()
    };
    assert_eq!(boxed.peel_args(fixture.residual, 1), (vec![fixture.outer], suffix));
    assert_eq!(local.peel_args(fixture.residual, 1), (vec![], fixture.residual));
    assert_eq!(local.stack(suffix).collect::<Vec<_>>(), [StackWord::Value(fixture.sentinel)]);
}

#[test]
fn equal_slot_sequences_preserve_distinct_logical_groups() {
    use ValueRep::{FlattenedTuple, Word};
    let unary = FlattenedTuple { arity: 1 };
    let pair = FlattenedTuple { arity: 2 };
    assert_ne!(unary, Word);
    assert!(unary.slots().eq(Word.slots()));
    assert!(pair.slots().eq([Word, Word].into_iter().flat_map(ValueRep::slots)));
    assert!(
        [unary, pair]
            .into_iter()
            .flat_map(ValueRep::slots)
            .eq([pair, unary].into_iter().flat_map(ValueRep::slots))
    );
}

#[test]
fn closed_label_transport_preserves_opaque_stack_boundaries() {
    let fixture = Fixture::new(3, false);
    let layout = CallLayout::new(&fixture.program, &Local).unwrap();
    let params = [ClosedParameter { pattern: fixture.result, rep: ValueRep::Word }];
    let direct =
        ClosedLabelTransport::NativePrefix { params: &params, inner_body: fixture.program.root() };
    for stack in [fixture.package, fixture.residual] {
        let (args, rest) = direct.arguments(&layout, stack);
        assert_eq!(args.len(), 0);
        assert_eq!(rest, stack);
    }
}

#[test]
fn peeling_stops_at_its_limit_at_a_tag_and_at_the_ambient_suffix() {
    let mut arena = SpsLowArena::default();
    let ambient = StackVar.build(&mut arena, None);
    let tag = DtorIdx { idx: 2, name: DtorName::new(".next") };
    let tagged = Cons(tag.clone(), ambient).build(&mut arena, None);
    let items = (0..2).map(|_| Triv.build(&mut arena, None)).collect();
    let product: ValueId = VCons::new(items).build(&mut arena, None);
    let suffix = Cons(product, tagged).build(&mut arena, None);
    let arg: ValueId = Triv.build(&mut arena, None);
    let stack = Cons(arg, suffix).build(&mut arena, None);
    let root = SHole(stack).build(&mut arena, None);
    let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
    let plan = CallLayout::new(&program, &Local).unwrap();
    assert_eq!(plan.peel_args(stack, 0), (vec![], stack));
    assert_eq!(plan.peel_args(stack, 1), (vec![arg], suffix));
    assert_eq!(plan.peel_args(stack, 3), (vec![arg, product], tagged));
    assert_eq!(plan.peel_args(ambient, 1), (vec![], ambient));
    assert_eq!(
        plan.stack(stack).collect::<Vec<_>>(),
        [StackWord::Value(arg), StackWord::Value(product), StackWord::Tag(tag),]
    );
}
