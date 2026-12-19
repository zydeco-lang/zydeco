use super::*;
use crate::{
    SpsFragment,
    low::representation::{Local, RepresentationStrategy},
};
use std::cell::RefCell;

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
    fn new(width: usize, recursive: bool) -> Self {
        let mut arena = SpsLowArena::default();
        let mut values: Vec<ValueId> = (0..width).map(|_| Triv.build(&mut arena, None)).collect();
        let mut patterns: Vec<VPatId> = (0..width).map(|_| Hole.build(&mut arena, None)).collect();
        if width >= 2 {
            // Only the outer product is eligible. A nested product still travels in one word.
            let pair = (0..2).map(|_| Triv.build(&mut arena, None)).collect();
            values[1] = VCons::new(pair).build(&mut arena, None);
            let pair = (0..2).map(|_| Hole.build(&mut arena, None)).collect();
            patterns[1] = VCons::new(pair).build(&mut arena, None);
        }
        let (outer, environment) = match width {
            | 0 => (Triv.build(&mut arena, None), Triv.build(&mut arena, None)),
            | 1 => (values[0], patterns[0]),
            | _ => (
                VCons::new(values.clone()).build(&mut arena, None),
                VCons::new(patterns.clone()).build(&mut arena, None),
            ),
        };
        let label = arena.admin.fresh_def();
        let result = Hole.build(&mut arena, None);
        let entry = EntryParameters::Continuation { result, environment };
        let ambient = StackVar.build(&mut arena, None);
        let body = if recursive {
            let target = label.build(&mut arena, None);
            let result = Triv.build(&mut arena, None);
            let saved: ValueId = Triv.build(&mut arena, None);
            let stack = Cons(saved, ambient).build(&mut arena, None);
            Jump { target, argument: EntryArgument::Continuation { result }, stack }
                .build(&mut arena, None)
        } else {
            SHole(ambient).build(&mut arena, None)
        };
        let code = Block { label, entry, body }.build(&mut arena, None);
        let ambient = StackVar.build(&mut arena, None);
        let sentinel: ValueId = Triv.build(&mut arena, None);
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
        assert_eq!(plan.entry(self.entry).collect::<Vec<_>>(), bindings);
        assert_eq!(plan.peel_args(self.package, 1), (vec![], self.package));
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
    Fixture::new(0, true).check(&Local, false);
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
    assert_eq!(layout.entry(entry).next(), Some((EntryRole::Result, result)));
    assert_eq!(layout.entry(entry).count(), 3);
    let cells = crate::low::unbox::CellCounts::collect(&program, Some(layout.unboxing()));
    assert_eq!((cells.products, cells.eliminated), (1, 1));
}

#[test]
fn each_pair_queries_the_policy_once_even_on_refusal() {
    #[derive(Default)]
    struct Refuse(RefCell<Vec<usize>>);
    impl RepresentationPolicy for Refuse {
        fn unbox(&self, opportunity: UnboxingOpportunity) -> bool {
            assert_eq!(opportunity.reason, UnboxingReason::DirectProduct);
            self.0.borrow_mut().push(opportunity.fields);
            false
        }
    }
    let policy = Refuse::default();
    for width in [0, 1, 3] {
        Fixture::new(width, false).check(&policy, false);
    }
    Fixture::new(0, true).check(&policy, false);
    assert_eq!(policy.0.into_inner(), [0, 3]);
}

#[test]
fn rejects_misindexed_or_reordered_fields_before_emission() {
    let fixture = Fixture::new(3, false);
    let arena = &fixture.program.arena().inner;
    let expected = LayoutError { package: fixture.package, pattern: fixture.entry.environment() };
    let mut captures = LocalUnboxing::collect(&fixture.program).captures;
    captures.check(arena).unwrap();
    captures.rows[0].fields.swap(0, 1);
    assert_eq!(captures.check(arena), Err(expected.clone()));
    captures.rows[0].fields.swap(0, 1);
    captures.consumers.remove(&expected.pattern);
    assert_eq!(captures.check(arena), Err(expected.clone()));
    captures.select(arena, fixture.package, &IdBitSet::new(), &Local);
    assert_eq!(captures.check(arena), Err(expected));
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
