use super::*;

struct Receiver {
    label: DefId,
    result: VPatId,
    scrut: ValueId,
    failure: ValueId,
    package: StackId,
    capture: ValueId,
    sentinel: ValueId,
}

impl Receiver {
    fn new(arena: &mut SpsLowArena, [none, some]: [CtorIdx; 2]) -> Self {
        let label = arena.admin.fresh_def();
        let r = arena.admin.fresh_def();
        let result = r.build(arena, None);
        let entry = EntryParameters::Continuation { result, environment: Hole.build(arena, None) };
        let scrut = r.build(arena, None);
        let failure = r.build(arena, None);
        // Reverse the callback order. The empty rematch must still dispatch on the saved tag.
        let arms = vec![
            Matcher {
                binder: Ctor(some, Hole.build(arena, None)).build(arena, None),
                tail: SHole(StackVar.build(arena, None)).build(arena, None),
            },
            Matcher {
                binder: Ctor(none, Hole.build(arena, None)).build(arena, None),
                tail: SCoprodMatch { scrut: failure, arms: vec![] }.build(arena, None),
            },
        ];
        let body = SCoprodMatch { scrut, arms }.build(arena, None);
        let code = Block { label, entry, body }.build(arena, None);
        let [capture, sentinel]: [ValueId; 2] =
            [9, 37].map(|n| Literal::Integer(IntegerLiteral::Int(n)).build(arena, None));
        let suffix = Cons(sentinel, StackVar.build(arena, None)).build(arena, None);
        let residual = Cons(capture, suffix).build(arena, None);
        let package = ContinuationPackage { code, residual }.build(arena, None);
        Self { label, result, scrut, failure, package, capture, sentinel }
    }
}

struct Callbacks {
    producers: Vec<ValueId>,
    receivers: Vec<Receiver>,
}

impl Callbacks {
    fn return_value(arena: &mut SpsLowArena, result: ValueId) -> CompuId {
        let k = arena.admin.fresh_def();
        let body = Jump {
            target: k.build(arena, None),
            argument: EntryArgument::Continuation { result },
            stack: StackVar.build(arena, None),
        }
        .build(arena, None);
        OpenContinuation { package: StackVar.build(arena, None), code: k.build(arena, None), body }
            .build(arena, None)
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

    fn build(arena: &mut SpsLowArena, shared: bool, all_unit: bool) -> (Self, CompuId) {
        let ctors =
            [CtorIdx { idx: 0, name: "None".into() }, CtorIdx { idx: 1, name: "Some".into() }];
        let callbacks = ctors.clone().map(|ctor| {
            let [label, x] = std::array::from_fn(|_| arena.admin.fresh_def());
            let has_arg = ctor.idx == 1;
            let payload: ValueId =
                if has_arg && !all_unit { x.build(arena, None) } else { Triv.build(arena, None) };
            let result = Ctor(ctor, payload).build(arena, None);
            let mut body = Self::return_value(arena, result);
            if has_arg {
                body = LetArg {
                    binder: Cons(x.build(arena, None), StackVar),
                    bindee: StackVar.build(arena, None),
                    tail: body,
                }
                .build(arena, None);
            }
            let entry = EntryParameters::Closure { environment: Triv.build(arena, None) };
            let code = Block { label, entry, body }.build(arena, None);
            let package: ValueId =
                ClosurePackage { code, environment: Triv.build(arena, None) }.build(arena, None);
            (result, package)
        });
        let receivers: Vec<_> =
            (0..if shared { 2 } else { 1 }).map(|_| Receiver::new(arena, ctors.clone())).collect();
        let mut stack = if shared { StackVar.build(arena, None) } else { receivers[0].package };
        let scalar = Literal::Integer(IntegerLiteral::Int(65)).build(arena, None);
        for arg in [callbacks[1].1, callbacks[0].1, scalar] {
            stack = Cons(arg, stack).build(arena, None);
        }
        let function = ExternalFunction::Host(HostOp::Intrinsic(IntrinsicOp::CharFromCodepoint));
        let call = ExternCall { function, stack }.build(arena, None);
        let mut producers = callbacks.map(|(result, _)| result).to_vec();
        let root = if shared {
            // A direct exit from the wrapper must agree with both callback exits.
            let result = Ctor(ctors[0].clone(), Triv.build(arena, None)).build(arena, None);
            producers.push(result);
            let early = Self::return_value(arena, result);
            let body = Self::branch(arena, early, call);
            let label = arena.admin.fresh_def();
            let [a, b] =
                [0, 1].map(|i| JumpLabel { label, stack: receivers[i].package }.build(arena, None));
            let tail = Self::branch(arena, a, b);
            LetLabel { label, kind: LabelKind::Closed, recursive: false, body, tail }
                .build(arena, None)
        } else {
            call
        };
        (Self { producers, receivers }, root)
    }
}

struct Fixture {
    program: SpsLowProgram,
    mixed: Callbacks,
    ordinary: Callbacks,
}

impl Fixture {
    fn new(shared: bool) -> Self {
        let mut arena = SpsLowArena::default();
        let (mixed, left) = Callbacks::build(&mut arena, shared, false);
        // A reachable all-unit group gives us legitimate but unrelated occurrence IDs.
        let (ordinary, right) = Callbacks::build(&mut arena, false, true);
        let root = Callbacks::branch(&mut arena, left, right);
        let program = SpsLowProgram::try_new(arena, root, SpsFragment::Duplicating).unwrap();
        Self { program, mixed, ordinary }
    }

    fn check(&self, policy: &dyn RepresentationPolicy, split: bool) {
        let layout = CallLayout::new(&self.program, policy).unwrap();
        for (group, selected) in [(&self.mixed, split), (&self.ordinary, false)] {
            let direct =
                (selected && group.receivers.len() == 1).then_some(group.receivers[0].label);
            for &result in &group.producers {
                let Value::Ctor(Ctor(tag, payload)) = &self.program.arena().inner.values[result]
                else {
                    unreachable!()
                };
                let argument = EntryArgument::Continuation { result };
                let expected = if selected { (Some(tag.idx), *payload) } else { (None, result) };
                assert_eq!(layout.jump_argument(argument), expected);
                assert_eq!(layout.direct_return(argument), direct);
            }
            for r in &group.receivers {
                assert_eq!(layout.constructor_entry(r.result), selected);
                assert_eq!(layout.constructor_match(r.scrut), selected);
                assert_eq!(layout.constructor_match(r.failure), selected);
                let Stack::Ext(StackExt::ContinuationPackage(package)) =
                    &self.program.arena().inner.stacks[r.package]
                else {
                    unreachable!()
                };
                let Value::Ext(ValueExt::Block(block)) =
                    &self.program.arena().inner.values[package.code]
                else {
                    unreachable!()
                };
                assert!(layout.entry(block.entry).eq([
                    (EntryRole::Result, r.result),
                    (EntryRole::Environment, block.entry.environment()),
                ]));
                assert!(
                    layout
                        .stack(package.residual)
                        .eq([r.capture, r.sentinel].map(StackWord::Value))
                );
            }
        }
    }

    fn reject(&self, expected: LayoutError, forge: impl FnOnce(&mut ConstructorReturns)) {
        self.check(&Local, true);
        let mut selected = ConstructorReturns::select(&self.program, &Local);
        forge(&mut selected.indexes);
        assert_eq!(selected.verify().err(), Some(expected));
        self.check(&Local, true);
    }
}

#[test]
fn missing_second_receiver() {
    let f = Fixture::new(true);
    let result = f.mixed.receivers[1].result;
    f.reject(LayoutError::ConstructorEntry(result), |plan| {
        assert!(plan.entries.remove(result));
        assert!(plan.entries.contains(f.mixed.receivers[0].result));
        assert!(f.mixed.producers.iter().all(|id| plan.producers.contains(id)));
    });
}

#[test]
fn early_exit_uses_the_same_transport_as_both_callbacks() {
    let f = Fixture::new(true);
    let early = f.mixed.producers[2];
    f.reject(LayoutError::ConstructorProducer(early), |plan| {
        assert!(plan.producers.remove(early));
    });
}

#[test]
fn missing_empty_rematch() {
    let f = Fixture::new(false);
    let r = &f.mixed.receivers[0];
    f.reject(LayoutError::ConstructorMatch(r.failure), |plan| {
        assert!(plan.matches.remove(r.failure));
        assert!(plan.matches.contains(r.scrut));
    });
}

#[test]
fn missing_producer_and_substituted_primary_match() {
    let f = Fixture::new(false);
    let unit = f.mixed.producers[0];
    f.reject(LayoutError::ConstructorProducer(unit), |plan| {
        assert!(plan.producers.remove(unit));
    });
    let scrut = f.mixed.receivers[0].scrut;
    f.reject(LayoutError::ConstructorMatch(scrut), |plan| {
        assert!(plan.matches.remove(scrut));
        assert!(plan.matches.insert(f.ordinary.receivers[0].scrut));
    });
}

#[test]
fn ordinary_group_cannot_contribute_extra_members() {
    let f = Fixture::new(false);
    let producer = f.ordinary.producers[0];
    let r = &f.ordinary.receivers[0];
    f.reject(LayoutError::ConstructorProducer(producer), |plan| {
        assert!(plan.producers.insert(producer));
    });
    f.reject(LayoutError::ConstructorEntry(r.result), |plan| {
        assert!(plan.entries.insert(r.result));
    });
    f.reject(LayoutError::ConstructorMatch(r.scrut), |plan| {
        assert!(plan.matches.insert(r.scrut));
    });
    f.reject(
        LayoutError::ConstructorDirectTarget { producer, expected: None, actual: Some(r.label) },
        |plan| {
            assert_eq!(plan.direct.insert(producer, r.label), None);
        },
    );
}

#[test]
fn direct_targets_require_the_exact_sole_receiver() {
    let f = Fixture::new(false);
    let producer = f.mixed.producers[1];
    let expected = Some(f.mixed.receivers[0].label);
    for actual in [None, Some(f.ordinary.receivers[0].label)] {
        f.reject(LayoutError::ConstructorDirectTarget { producer, expected, actual }, |plan| {
            let old = match actual {
                | Some(label) => plan.direct.insert(producer, label),
                | None => plan.direct.remove(&producer),
            };
            assert_eq!(old, expected);
        });
    }
    let f = Fixture::new(true);
    let producer = f.mixed.producers[0];
    let first = f.mixed.receivers[0].label;
    f.reject(
        LayoutError::ConstructorDirectTarget { producer, expected: None, actual: Some(first) },
        |plan| {
            assert_eq!(plan.direct.insert(producer, first), None);
        },
    );
}

#[test]
fn one_policy_query_per_eligible_group_and_exact_payload_occurrences() {
    struct Count {
        calls: std::cell::Cell<usize>,
        accept: bool,
    }
    impl RepresentationPolicy for Count {
        fn unbox(&self, opportunity: UnboxingOpportunity) -> bool {
            if opportunity.reason == UnboxingReason::ConstructorReturn {
                assert_eq!(opportunity.fields, 2);
                self.calls.set(self.calls.get() + 1);
                return self.accept;
            }
            false
        }
    }
    for shared in [false, true] {
        let f = Fixture::new(shared);
        for &policy in RepresentationStrategy::ALL {
            f.check(
                &policy,
                matches!(policy, RepresentationStrategy::Local | RepresentationStrategy::Shared),
            );
        }
        for accept in [true, false] {
            let policy = Count { calls: std::cell::Cell::new(0), accept };
            f.check(&policy, accept);
            assert_eq!(policy.calls.get(), 1);
        }
    }
}
