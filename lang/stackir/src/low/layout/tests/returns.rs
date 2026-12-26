use super::*;

struct Receiver {
    label: DefId,
    entry: EntryParameters,
    result: VPatId,
    scrut: ValueId,
    failure: ValueId,
    package: StackId,
    capture: ValueId,
    sentinel: ValueId,
}

impl Receiver {
    fn new(arena: &mut SpsLowArena, [none, some]: [CtorIdx; 2], saved: usize) -> Self {
        let label = arena.admin.fresh_def();
        let r = arena.admin.fresh_def();
        let result = r.build(arena, None);
        let (capture, environment) = match saved {
            | 0 => (Triv.build(arena, None), Triv.build(arena, None)),
            | 1 => (
                Literal::Integer(IntegerLiteral::Int(9)).build(arena, None),
                Hole.build(arena, None),
            ),
            | 2 => {
                let fields: Vec<ValueId> = [9, 13]
                    .map(|n| Literal::Integer(IntegerLiteral::Int(n)).build(arena, None))
                    .into();
                let pats: Vec<VPatId> = fields.iter().map(|_| Hole.build(arena, None)).collect();
                (VCons::new(fields).build(arena, None), VCons::new(pats).build(arena, None))
            }
            | _ => unreachable!(),
        };
        let entry = EntryParameters::Continuation { result, environment };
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
        let sentinel: ValueId = Literal::Integer(IntegerLiteral::Int(37)).build(arena, None);
        let suffix = Cons(sentinel, StackVar.build(arena, None)).build(arena, None);
        let residual = Cons(capture, suffix).build(arena, None);
        let package = ContinuationPackage { code, residual }.build(arena, None);
        Self { label, entry, result, scrut, failure, package, capture, sentinel }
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
        let widths: &[usize] = if shared { &[0, 2] } else { &[1] };
        let receivers: Vec<_> =
            widths.iter().map(|&n| Receiver::new(arena, ctors.clone(), n)).collect();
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

    fn check(&self, policy: &dyn RepresentationPolicy, split: bool, expand: bool) {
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
                let jump = layout.jump_abi(argument);
                assert_eq!(jump.value(), if selected { *payload } else { result });
                let mut slots = jump.slots();
                if selected {
                    let Some(JumpSlot::EncodedCtorTag(index)) = slots.next() else {
                        panic!("missing tag for {result:?}")
                    };
                    assert_eq!(index.index(), tag.idx);
                    assert_eq!(index.encode().unwrap(), 2 * tag.idx as u64 + 1);
                }
                assert!(slots.eq([JumpSlot::Value(jump.value())]));
                assert!(jump.slots().all(|slot| slot.kind() == SlotKind::GcWord));
                assert_eq!(layout.direct_return(argument), direct);
            }
            for r in &group.receivers {
                let abi = layout.entry_abi(r.entry);
                assert_eq!(abi.kind(), EntryKind::Continuation);
                assert_eq!(abi.is_split(), selected);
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
                let arena = &self.program.arena().inner;
                let mut slots = if selected {
                    vec![EntrySlot::EncodedCtorTag(r.result), EntrySlot::Payload(r.result)]
                } else {
                    vec![EntrySlot::Result(r.result)]
                };
                let mut bindings = vec![(EntryRole::Result, r.result)];
                let mut saved = Vec::new();
                let env = block.entry.environment();
                assert_eq!(abi.environment(), env);
                if expand && group.receivers.len() == 2 {
                    if let Value::VCons(v) = &arena.values[r.capture] {
                        let ValuePattern::VCons(p) = &arena.vpats[env] else { unreachable!() };
                        saved.extend(v.items.iter().copied());
                        slots.extend(p.items.iter().enumerate().map(|(index, &pattern)| {
                            EntrySlot::Capture { environment: env, index, pattern }
                        }));
                        bindings.extend(p.items.iter().map(|&pat| (EntryRole::Environment, pat)));
                    }
                } else {
                    slots.push(EntrySlot::Environment(env));
                    bindings.push((EntryRole::Environment, env));
                    saved.push(r.capture);
                }
                saved.push(r.sentinel);
                assert_eq!(abi.slots().collect::<Vec<_>>(), slots);
                assert!(abi.bindings().eq(bindings));
                assert!(layout.stack(package.residual).eq(saved.into_iter().map(StackWord::Value)));
            }
        }
    }

    fn reject(&self, expected: LayoutError, forge: impl FnOnce(&mut ConstructorReturns)) {
        self.check(&Local, true, true);
        let mut selected = ConstructorReturns::select(&self.program, &Local);
        forge(&mut selected.indexes);
        assert_eq!(selected.verify().err(), Some(expected));
        self.check(&Local, true, true);
    }
}

#[test]
fn extra_capture_producer_cannot_expand_the_sentinel() {
    let f = Fixture::new(true);
    let b = &f.mixed.receivers[1];
    let (mut plan, refs) = LocalUnboxing::select(&f.program, &Local);
    let captures = &mut plan.captures;
    let arena = &f.program.arena().inner;
    captures.check(arena, &refs).unwrap();
    for row in [captures.producers[&b.capture], captures.rows.len()] {
        assert_eq!(captures.producers.insert(b.sentinel, row), None);
        assert_eq!(
            captures.check(arena, &refs),
            Err(LayoutError::CaptureProducer { value: b.sentinel, row })
        );
        captures.producers.remove(&b.sentinel);
    }
    captures.check(arena, &refs).unwrap();
    f.check(&Local, true, true);
}

#[test]
fn extra_capture_consumer_cannot_expand_a_result() {
    let f = Fixture::new(true);
    let a = &f.mixed.receivers[0];
    let b = &f.mixed.receivers[1];
    let (mut plan, refs) = LocalUnboxing::select(&f.program, &Local);
    let captures = &mut plan.captures;
    let arena = &f.program.arena().inner;
    captures.check(arena, &refs).unwrap();
    for row in [captures.producers[&b.capture], captures.rows.len()] {
        assert_eq!(captures.consumers.insert(a.result, row), None);
        assert_eq!(
            captures.check(arena, &refs),
            Err(LayoutError::CaptureConsumer { pattern: a.result, row })
        );
        captures.consumers.remove(&a.result);
    }
    captures.check(arena, &refs).unwrap();
    f.check(&Local, true, true);
}

#[test]
fn mixed_receivers_share_the_result_but_own_their_environments() {
    let f = Fixture::new(true);
    for &strategy in RepresentationStrategy::ALL {
        let layout = CallLayout::new(&f.program, &strategy).unwrap();
        let expected = match strategy {
            | RepresentationStrategy::Boxed => [2, 2],
            | RepresentationStrategy::Direct => [1, 3],
            | RepresentationStrategy::Local | RepresentationStrategy::Shared => [2, 4],
        };
        for (r, count) in f.mixed.receivers.iter().zip(expected) {
            assert_eq!(layout.entry_abi(r.entry).slots().count(), count);
        }
    }
}

#[test]
fn mixed_receiver_rejects_foreign_and_reordered_capture_fields() {
    let f = Fixture::new(true);
    let [a, b] = f.mixed.receivers.as_slice() else { unreachable!() };
    let (mut plan, refs) = LocalUnboxing::select(&f.program, &Local);
    let captures = &mut plan.captures;
    let arena = &f.program.arena().inner;
    let index = captures.producers[&b.capture];
    let pattern = b.entry.environment();
    let error = LayoutError::Capture { package: b.package, pattern };
    captures.check(arena, &refs).unwrap();
    captures.rows[index].fields.swap(0, 1);
    assert_eq!(captures.check(arena, &refs), Err(error.clone()));
    captures.rows[index].fields.swap(0, 1);
    let field = captures.rows[index].fields[0].1;
    captures.rows[index].fields[0].1 = a.entry.environment();
    assert_eq!(captures.check(arena, &refs), Err(error));
    captures.rows[index].fields[0].1 = field;
    captures.check(arena, &refs).unwrap();
    f.check(&Local, true, true);
}

#[test]
fn raw_int64_is_not_an_encoded_word_even_at_the_same_machine_width() {
    use zydeco_syntax::scalar::ScalarType;

    let f = Fixture::new(true);
    let raw = SlotKind::RawScalar(ScalarType::Integer(IntegerType::Int64));
    for &strategy in RepresentationStrategy::ALL {
        let layout = CallLayout::new(&f.program, &strategy).unwrap();
        for r in &f.mixed.receivers {
            for slot in layout.entry_abi(r.entry).slots() {
                assert_eq!(slot.check_kind(SlotKind::GcWord), Ok(()));
                assert_eq!(
                    slot.check_kind(raw),
                    Err(LayoutError::SlotKind { slot, expected: SlotKind::GcWord, actual: raw })
                );
            }
        }
    }
}

#[test]
fn closure_unit_environment_always_uses_one_word() {
    let f = Fixture::new(true);
    let arena = &f.program.arena().inner;
    let package = arena
        .values
        .iter()
        .find_map(|(_, value)| match value {
            | Value::Ext(ValueExt::ClosurePackage(package)) => Some(package),
            | _ => None,
        })
        .unwrap();
    let Value::Ext(ValueExt::Block(block)) = &arena.values[package.code] else { unreachable!() };
    for &strategy in RepresentationStrategy::ALL {
        let layout = CallLayout::new(&f.program, &strategy).unwrap();
        let abi = layout.entry_abi(block.entry);
        assert_eq!(abi.kind(), EntryKind::Closure);
        assert!(abi.slots().eq([EntrySlot::Environment(block.entry.environment())]));
        let argument = EntryArgument::Closure { environment: package.environment };
        assert!(layout.jump_abi(argument).slots().eq([JumpSlot::Value(package.environment)]));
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
                policy != RepresentationStrategy::Boxed,
            );
        }
        for accept in [true, false] {
            let policy = Count { calls: std::cell::Cell::new(0), accept };
            f.check(&policy, accept, false);
            assert_eq!(policy.calls.get(), 1);
        }
    }
}
