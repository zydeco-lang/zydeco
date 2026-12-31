use std::path::PathBuf;
use zydeco_cli::{CommandCompiler, RepresentationStrategy, SpsPass, SpsPlan};
use zydeco_stackir::{
    SpsFragment, SpsLowProgram, SpsLowValidationError,
    low::{protocols::ProtocolError, syntax::*},
    protocol::{
        CodataProtocolId, ProtocolGraphError, ProtocolParameterId, ProtocolParameterKind,
        StackProtocol, ValueProtocol,
    },
};
use zydeco_tests::utils::{ExecutionTarget, SourceProgram};

struct Fixture;

impl Fixture {
    fn program() -> SpsLowProgram {
        Self::source("stack-protocols.zy")
    }

    fn source(name: &str) -> SpsLowProgram {
        Self::source_with_passes(name, SpsPlan::Default)
    }

    fn source_with_passes(name: &str, passes: SpsPlan) -> SpsLowProgram {
        Self::lower(name, CommandCompiler::default().with_sps_passes(passes))
    }

    fn lower(name: &str, compiler: CommandCompiler) -> SpsLowProgram {
        let path =
            PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../lib/tests/core").join(name);
        compiler.lower(&path).unwrap().sps_low
    }

    fn before_localization() -> SpsLowProgram {
        // Localization pushes the observations through `choose` and eliminates the returned thunk.
        Self::source_with_passes(
            "parameterized-protocols.zy",
            SpsPlan::Custom(vec![SpsPass::Normalize]),
        )
    }

    fn integer() -> ValueProtocol {
        ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int))
    }

    fn worker() -> StackProtocol {
        StackProtocol::Argument(
            Box::new(Self::integer()),
            Box::new(StackProtocol::Continuation(Box::new(Self::integer()))),
        )
    }

    fn polymorphic_worker(arena: &SpsLowInnerArena) -> (ProtocolParameterId, StackProtocol) {
        arena
            .value_protocols
            .iter()
            .find_map(|(_, value)| {
                let ValueProtocol::Thunk(stack) = value else { return None };
                let StackProtocol::Argument(input, rest) = &**stack else { return None };
                let StackProtocol::Parameter(parameter) = **rest else { return None };
                (**input == Self::integer()).then(|| (parameter, *stack.clone()))
            })
            .expect("the forwarder's worker must retain its computation parameter")
    }

    fn stream(arena: &SpsLowInnerArena) -> CodataProtocolId {
        Self::stream_with(arena, Self::integer())
    }

    fn stream_with(arena: &SpsLowInnerArena, input: ValueProtocol) -> CodataProtocolId {
        arena
            .protocols
            .iter()
            .find_map(|(id, definition)| {
                let [(done, result), (item, rest)] = definition.observations.as_slice() else {
                    return None;
                };
                (item.name.as_str() == ".item"
                    && item.idx == 1
                    && done.name.as_str() == ".done"
                    && done.idx == 0
                    && *rest
                        == StackProtocol::Argument(
                            Box::new(input.clone()),
                            Box::new(StackProtocol::Codata(id)),
                        )
                    && *result == StackProtocol::Continuation(Box::new(input.clone())))
                .then_some(id)
            })
            .unwrap_or_else(|| {
                panic!(
                    "the source stream must retain its recursive observation graph: {:?}",
                    arena.protocols
                )
            })
    }

    fn callable_protocols(arena: &SpsLowInnerArena) -> impl Iterator<Item = &StackProtocol> {
        arena
            .entry_protocols
            .iter()
            .filter_map(|(_, entry)| match entry {
                | EntryProtocol::Closure(protocol) => Some(protocol),
                | EntryProtocol::Continuation(_) => None,
            })
            .chain(arena.label_protocols.iter().map(|(_, protocol)| protocol))
    }

    /// Result value protocols surviving either on residual continuation blocks or on localized
    /// or contified local join labels (`Argument(result, Unknown)`).
    fn continuation_protocols(arena: &SpsLowInnerArena) -> impl Iterator<Item = &ValueProtocol> {
        arena
            .entry_protocols
            .iter()
            .filter_map(|(_, entry)| match entry {
                | EntryProtocol::Continuation(protocol) => Some(protocol),
                | EntryProtocol::Closure(_) => None,
            })
            .chain(arena.label_protocols.iter().filter_map(|(_, stack)| match stack {
                | StackProtocol::Argument(value, rest) if **rest == StackProtocol::Unknown => {
                    Some(value.as_ref())
                }
                | _ => None,
            }))
    }

    fn item_jump(arena: &SpsLowInnerArena) -> (CompuId, StackId) {
        arena
            .compus
            .iter()
            .find_map(|(id, computation)| {
                let (Computation::Ext(CompuExt::Jump(Jump { stack, .. }))
                | Computation::Ext(CompuExt::JumpLabel(JumpLabel { stack, .. }))) = computation
                else {
                    return None;
                };
                let mut stack = *stack;
                loop {
                    match &arena.stacks[&stack] {
                        | Stack::Tag(Cons(tag, _)) if tag.name.as_str() == ".item" => {
                            return Some((id, stack));
                        }
                        | Stack::Arg(Cons(_, rest)) | Stack::Tag(Cons(_, rest)) => stack = *rest,
                        | _ => return None,
                    }
                }
            })
            .expect("the recursive caller must push an item observation")
    }

    fn second_item(arena: &SpsLowInnerArena, stack: StackId) -> Option<ValueId> {
        let Stack::Tag(Cons(first, argument)) = &arena.stacks[&stack] else { return None };
        let Stack::Arg(Cons(_, rest)) = &arena.stacks[argument] else { return None };
        let Stack::Tag(Cons(second, argument)) = &arena.stacks[rest] else { return None };
        let Stack::Arg(Cons(value, _)) = arena.stacks[argument] else { return None };
        (first.name.as_str() == ".item" && second == first).then_some(value)
    }

    fn assert_malformed_items(found: StackProtocol) {
        let StackProtocol::Tag(_, first) = found else { unreachable!() };
        let StackProtocol::Argument(input, rest) = *first else { unreachable!() };
        assert_eq!(*input, Self::integer(), "the first observation remains well typed");
        let StackProtocol::Tag(_, second) = *rest else { unreachable!() };
        let StackProtocol::Argument(input, _) = *second else { unreachable!() };
        assert_eq!(*input, ValueProtocol::Primitive(PrimitiveType::Char));
    }

    fn assert_stream_entries(arena: &SpsLowInnerArena) -> CodataProtocolId {
        let integer = Self::stream(arena);
        let character = Self::stream_with(arena, ValueProtocol::Primitive(PrimitiveType::Char));
        assert_ne!(integer, character);
        assert!(
            !arena
                .protocols
                .stacks_agree(&StackProtocol::Codata(integer), &StackProtocol::Codata(character),)
        );
        for (input, expected) in
            [(Self::integer(), integer), (ValueProtocol::Primitive(PrimitiveType::Char), character)]
        {
            assert!(
                Self::callable_protocols(arena).any(|entry| {
                    let StackProtocol::Argument(found, rest) = entry else {
                        return false;
                    };
                    **found == input
                        && matches!(**rest, StackProtocol::Codata(_))
                        && arena.protocols.stacks_agree(rest, &StackProtocol::Codata(expected))
                }),
                "the specialized consumer must retain its input and recursive remainder"
            );
        }
        integer
    }
}

#[test]
fn instantiated_recursive_interfaces_survive_entries_and_returned_thunks() {
    let program = Fixture::before_localization();
    let arena = &program.arena().inner;
    let integer = Fixture::assert_stream_entries(arena);
    assert!(
        Fixture::continuation_protocols(arena).any(|value| {
            let ValueProtocol::Thunk(rest) = value else {
                return false;
            };
            matches!(**rest, StackProtocol::Codata(_))
                && arena.protocols.stacks_agree(rest, &StackProtocol::Codata(integer))
        }),
        "a dynamically returned thunk must retain its instantiated interface"
    );
}

#[test]
fn an_instantiated_recursive_transfer_checks_arguments_after_the_first_observation() {
    let program = Fixture::before_localization();
    program.validate().unwrap();
    let (mut arena, root) = program.into_parts();
    let (jump, value) = arena
        .inner
        .compus
        .iter()
        .find_map(|(id, compu)| {
            let Computation::Ext(CompuExt::Jump(Jump { stack, .. })) = compu else { return None };
            Fixture::second_item(&arena.inner, *stack).map(|value| (id, value))
        })
        .expect("the returned stream receives two consecutive item observations");
    assert!(matches!(arena.inner.values[&value], Value::Literal(Literal::Integer(_))));
    arena.inner.values[&value] = Value::Literal(Literal::Char('x'));
    let graph = arena.inner.protocols.clone();
    let SpsLowValidationError::Protocol(ProtocolError::Stack { compu, expected, found }) =
        SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap_err()
    else {
        panic!("the recursive application must retain its known payload requirement")
    };
    assert_eq!(compu, jump);
    let StackProtocol::Codata(id) = expected else { panic!("expected the instantiated interface") };
    assert_eq!(
        graph.get(id).unwrap().observations[0].1,
        StackProtocol::Continuation(Box::new(Fixture::integer()))
    );
    Fixture::assert_malformed_items(found);
}

#[test]
fn optimized_instantiated_recursive_transfer_checks_the_shared_observation_stack() {
    let program = Fixture::source("parameterized-protocols.zy");
    program.validate().unwrap();
    let (mut arena, root) = program.into_parts();
    let stream = Fixture::assert_stream_entries(&arena.inner);
    let (branch, value) = arena
        .inner
        .compus
        .iter()
        .find_map(|(_, compu)| {
            let Computation::LetStack(LetStack { bindee, tail, .. }) = compu else { return None };
            Fixture::second_item(&arena.inner, *bindee).map(|value| (*tail, value))
        })
        .expect("localization shares both item observations across the choice");
    let Computation::Compare(CompareBranch { when_true, when_false, .. }) =
        arena.inner.compus[&branch]
    else {
        panic!("the shared observations must be installed before the choice")
    };
    let jumps = [when_true, when_false].map(|mut id| {
        while let Computation::LetValue(binding) = &arena.inner.compus[&id] {
            id = binding.tail;
        }
        let Computation::Ext(CompuExt::JumpLabel(JumpLabel { stack, .. })) =
            arena.inner.compus[&id]
        else {
            panic!("each branch must jump to the stream consumer")
        };
        let Stack::Arg(Cons(_, rest)) = arena.inner.stacks[&stack] else { unreachable!() };
        assert!(matches!(arena.inner.stacks[&rest], Stack::Var(_)));
        id
    });
    let graph = arena.inner.protocols.clone();
    assert!(matches!(arena.inner.values[&value], Value::Literal(Literal::Integer(_))));
    arena.inner.values[&value] = Value::Literal(Literal::Char('x'));
    let SpsLowValidationError::Protocol(ProtocolError::Stack { compu, expected, found }) =
        SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap_err()
    else {
        panic!("the label jump must check the shared observation stack")
    };
    assert!(jumps.contains(&compu));
    let StackProtocol::Argument(input, rest) = expected else { unreachable!() };
    assert_eq!(*input, Fixture::integer());
    assert!(matches!(*rest, StackProtocol::Codata(_)));
    assert!(graph.stacks_agree(&rest, &StackProtocol::Codata(stream)));
    let StackProtocol::Argument(total, items) = found else { unreachable!() };
    assert_eq!(*total, Fixture::integer());
    Fixture::assert_malformed_items(*items);
}

#[test]
fn parameterized_and_growing_protocols_execute_on_every_backend() {
    for backend in [ExecutionTarget::Interpreter, ExecutionTarget::Exe, ExecutionTarget::WasmSps] {
        for input in ["", "abc"] {
            SourceProgram::setup("tests/core/parameterized-protocols.zy")
                .with_args([input])
                .test(backend);
        }
        SourceProgram::setup("tests/core/growing-protocols.zy").test(backend);
    }
}

#[test]
fn erased_polymorphic_calls_check_repeated_value_parameters_together() {
    let program = Fixture::source("symbolic-protocols.zy");
    assert!(
        Fixture::callable_protocols(&program.arena().inner).any(|entry| {
            let StackProtocol::Forall(a, body) = entry else {
                return false;
            };
            let StackProtocol::Forall(r, body) = &**body else { return false };
            let StackProtocol::Argument(count, body) = &**body else { return false };
            let expected = StackProtocol::Argument(
                Box::new(ValueProtocol::Parameter(*a)),
                Box::new(StackProtocol::Argument(
                    Box::new(ValueProtocol::Parameter(*a)),
                    Box::new(StackProtocol::Argument(
                        Box::new(ValueProtocol::Thunk(Box::new(StackProtocol::Argument(
                            Box::new(ValueProtocol::Parameter(*a)),
                            Box::new(StackProtocol::Argument(
                                Box::new(ValueProtocol::Parameter(*a)),
                                Box::new(StackProtocol::Parameter(*r)),
                            )),
                        )))),
                        Box::new(StackProtocol::Parameter(*r)),
                    )),
                )),
            );
            **count == Fixture::integer() && **body == expected
        }),
        "both binders and all of their related occurrences must survive SPS"
    );
    let (mut arena, root) = program.into_parts();
    let (jump, second) = arena
        .inner
        .compus
        .iter()
        .find_map(|(id, compu)| {
            // The default plan localizes the relay, so its calls are label jumps.
            let (Computation::Ext(CompuExt::Jump(Jump { stack, .. }))
            | Computation::Ext(CompuExt::JumpLabel(JumpLabel { stack, .. }))) = compu
            else {
                return None;
            };
            let Stack::Arg(Cons(_, rest)) = &arena.inner.stacks[stack] else { return None };
            let Stack::Arg(Cons(first, rest)) = &arena.inner.stacks[rest] else { return None };
            let Stack::Arg(Cons(second, _)) = &arena.inner.stacks[rest] else { return None };
            matches!(
                (&arena.inner.values[first], &arena.inner.values[second]),
                (
                    Value::Literal(Literal::Integer(IntegerLiteral::Int(5))),
                    Value::Literal(Literal::Integer(IntegerLiteral::Int(7)))
                ),
            )
            .then_some((id, *second))
        })
        .expect("the generic relay receives two concrete integer arguments");
    arena.inner.values[&second] = Value::Literal(Literal::Char('x'));
    let SpsLowValidationError::Protocol(ProtocolError::Stack { compu, expected, found }) =
        SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap_err()
    else {
        panic!("conflicting instantiations of the same parameter must reject the transfer")
    };
    assert_eq!(compu, jump);
    assert!(matches!(expected, StackProtocol::Forall(_, _)));
    let StackProtocol::Argument(_, rest) = found else { unreachable!() };
    let StackProtocol::Argument(first, rest) = *rest else { unreachable!() };
    let StackProtocol::Argument(second, _) = *rest else { unreachable!() };
    assert_eq!(*first, Fixture::integer());
    assert_eq!(*second, ValueProtocol::Primitive(PrimitiveType::Char));
}

#[test]
fn low_publication_checks_parameter_kinds_before_transfers() {
    let (mut arena, root) = Fixture::source("symbolic-protocols.zy").into_parts();
    let (parameter, _) = arena
        .inner
        .protocols
        .parameters()
        .find(|(_, kind)| *kind == ProtocolParameterKind::Value)
        .unwrap();
    let block = arena
        .inner
        .entry_protocols
        .iter()
        .find(|(_, entry)| matches!(entry, EntryProtocol::Closure(_)))
        .unwrap()
        .0;
    arena.inner.entry_protocols[&block] =
        EntryProtocol::Closure(StackProtocol::Parameter(parameter));
    assert_eq!(
        SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap_err(),
        SpsLowValidationError::Protocol(ProtocolError::Graph(ProtocolGraphError::ParameterKind {
            parameter,
            expected: ProtocolParameterKind::Stack,
            found: ProtocolParameterKind::Value
        },))
    );
}

#[test]
fn polymorphic_calls_choose_independent_instantiations_on_every_backend() {
    for backend in [ExecutionTarget::Interpreter, ExecutionTarget::Exe, ExecutionTarget::WasmSps] {
        for input in ["", "abc"] {
            SourceProgram::setup("tests/core/symbolic-protocols.zy")
                .with_args([input])
                .test(backend);
        }
    }
}

#[test]
fn source_protocols_survive_normalization_and_closure_conversion() {
    let program = Fixture::program();
    let stream = StackProtocol::Codata(Fixture::stream(&program.arena().inner));
    let (parameter, worker) = Fixture::polymorphic_worker(&program.arena().inner);
    for required in [
        EntryProtocol::Closure(Fixture::worker()),
        EntryProtocol::Continuation(ValueProtocol::Thunk(Box::new(Fixture::worker()))),
        EntryProtocol::Continuation(ValueProtocol::Thunk(Box::new(stream.clone()))),
        EntryProtocol::Closure(StackProtocol::Forall(
            parameter,
            Box::new(StackProtocol::Argument(
                Box::new(Fixture::integer()),
                Box::new(StackProtocol::Argument(
                    Box::new(ValueProtocol::Thunk(Box::new(worker.clone()))),
                    Box::new(worker),
                )),
            )),
        )),
        // Recursion is a reference to an observation graph, with no extent bound.
        EntryProtocol::Closure(StackProtocol::Argument(
            Box::new(Fixture::integer()),
            Box::new(stream),
        )),
    ] {
        let found = match &required {
            | EntryProtocol::Closure(stack) => {
                Fixture::callable_protocols(&program.arena().inner).any(|entry| entry == stack)
            }
            | EntryProtocol::Continuation(value) => {
                Fixture::continuation_protocols(&program.arena().inner).any(|entry| entry == value)
            }
        };
        assert!(found, "missing {required}");
    }
}

#[test]
fn contified_loops_no_longer_declare_their_former_return() {
    for fragment in [SpsFragment::BranchJoin, SpsFragment::Duplicating] {
        let compiler = CommandCompiler::default().with_sps_fragment(fragment);
        Fixture::lower("contified-loops.zy", compiler).validate().unwrap();
    }
}

#[test]
fn a_contified_loop_keeps_only_the_observations_its_call_reaches() {
    for fragment in [SpsFragment::BranchJoin, SpsFragment::Duplicating] {
        let compiler = CommandCompiler::default().with_sps_fragment(fragment);
        let program = Fixture::lower("contified-observations.zy", compiler);
        program.validate().unwrap();
        // The copy also keeps what the call reaches through the loop, or it could not take over
        // what follows the call.
        let mut stacks = program.arena().inner.stacks.iter();
        assert!(
            !stacks.any(|(_, s)| matches!(s, Stack::Ext(StackExt::ContinuationPackage(_)))),
            "{fragment}"
        );
    }
}

#[test]
fn recursive_observations_check_tags_payloads_and_residual_protocols() {
    enum Corruption {
        Name,
        Index,
        Payload,
        Residual,
    }
    for corruption in
        [Corruption::Name, Corruption::Index, Corruption::Payload, Corruption::Residual]
    {
        let (mut arena, root) = Fixture::program().into_parts();
        let stream = Fixture::stream(&arena.inner);
        let (jump, tag_id) = Fixture::item_jump(&arena.inner);
        let Stack::Tag(Cons(_, argument)) = arena.inner.stacks[&tag_id].clone() else {
            unreachable!()
        };
        let Stack::Arg(Cons(value, rest)) = arena.inner.stacks[&argument].clone() else {
            unreachable!()
        };
        match corruption {
            | Corruption::Name | Corruption::Index => {
                let Stack::Tag(Cons(tag, _)) = &mut arena.inner.stacks[&tag_id] else {
                    unreachable!()
                };
                if matches!(corruption, Corruption::Name) {
                    tag.name = DtorName::new(".missing");
                } else {
                    tag.idx += 10;
                }
            }
            | Corruption::Payload => {
                arena.inner.values[&value] = Value::Literal(Literal::Char('x'))
            }
            | Corruption::Residual => {
                let original = arena.inner.stacks[&rest].clone().build(&mut arena, None);
                let extra: ValueId = Triv.build(&mut arena, None);
                arena.inner.stacks[&rest] = Stack::Arg(Cons(extra, original));
            }
        }
        let SpsLowValidationError::Protocol(ProtocolError::Stack { compu, expected, found }) =
            SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap_err()
        else {
            panic!("a malformed recursive transfer must fail its protocol check")
        };
        assert_eq!(compu, jump);
        assert_eq!(
            expected,
            StackProtocol::Argument(
                Box::new(Fixture::integer()),
                Box::new(StackProtocol::Argument(
                    Box::new(ValueProtocol::Thunk(Box::new(StackProtocol::Codata(stream)))),
                    Box::new(StackProtocol::Codata(stream))
                ))
            )
        );
        let StackProtocol::Argument(_, rest) = found else {
            panic!("expected recursion's counter")
        };
        assert!(
            matches!(*rest, StackProtocol::Argument(_, rest) if matches!(*rest, StackProtocol::Tag(_, _)))
        );
    }
}

#[test]
fn codata_cases_retain_branch_protocols_and_complete_observations() {
    for missing_arm in [false, true] {
        let (mut arena, root) = Fixture::program().into_parts();
        let stream = Fixture::stream(&arena.inner);
        let case = arena
            .inner
            .case_protocols
            .iter()
            .find(|(_, protocol)| **protocol == StackProtocol::Codata(stream))
            .unwrap()
            .0;
        let Computation::CoCase(SCoMatch { arms, .. }) = &arena.inner.compus[&case] else {
            unreachable!()
        };
        let item = arms.iter().find(|arm| arm.dtor.0.name.as_str() == ".item").unwrap().tail;
        let Computation::LetArg(LetArg { binder: Cons(parameter, _), .. }) =
            arena.inner.compus[&item]
        else {
            unreachable!()
        };
        let expected = if missing_arm {
            let Computation::CoCase(SCoMatch { arms, .. }) = &mut arena.inner.compus[&case] else {
                unreachable!()
            };
            arms.retain(|arm| arm.dtor.0.name.as_str() == ".item");
            ProtocolError::Observations {
                compu: case,
                expected: arena
                    .inner
                    .protocols
                    .get(stream)
                    .unwrap()
                    .observations
                    .iter()
                    .map(|(tag, _)| tag.clone())
                    .collect(),
                found: arms.iter().map(|arm| arm.dtor.0.clone()).collect(),
            }
        } else {
            let expected = ValueProtocol::Primitive(PrimitiveType::Char);
            arena.inner.pattern_protocols[&parameter] = expected.clone();
            ProtocolError::Parameter { pattern: parameter, expected, found: Fixture::integer() }
        };
        assert_eq!(
            SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap_err(),
            SpsLowValidationError::Protocol(expected)
        );
    }
}

#[test]
fn low_publication_rejects_a_missing_protocol_graph() {
    let (mut arena, root) = Fixture::program().into_parts();
    let graph = std::mem::take(&mut arena.inner.protocols);
    // Removing the graph leaves both codata and parameter references dangling;
    // either kind can be visited first during validation.
    match SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap_err() {
        | SpsLowValidationError::Protocol(ProtocolError::Graph(
            ProtocolGraphError::MissingDefinition(id),
        )) => {
            assert!(graph.get(id).is_some(), "the missing codata belonged to the removed graph");
        }
        | SpsLowValidationError::Protocol(ProtocolError::Graph(
            ProtocolGraphError::MissingParameter(id),
        )) => {
            assert!(
                graph.parameter_kind(id).is_some(),
                "the missing parameter belonged to the removed graph"
            );
        }
        | error => panic!("expected a reference to the removed protocol graph, found {error:?}"),
    }
}

#[test]
fn equivalent_codata_interfaces_share_tag_numbers_across_declaration_orders() {
    let path =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../lib/tests/core/codata-order.zy");
    let program = CommandCompiler::default().lower(&path).unwrap().sps_low;
    let graph = &program.arena().inner.protocols;
    let interfaces = graph
        .iter()
        .filter(|(_, definition)| {
            definition.observations.iter().any(|(tag, _)| tag.name.as_str() == ".read")
        })
        .collect::<Vec<_>>();
    assert!(interfaces.len() >= 2, "both structural declarations retain their descriptors");
    for (id, definition) in &interfaces {
        assert_eq!(
            definition
                .observations
                .iter()
                .map(|(tag, _)| (tag.idx, tag.name.as_str()))
                .collect::<Vec<_>>(),
            [(0, ".read"), (1, ".shift")]
        );
        assert!(
            graph
                .stacks_agree(&StackProtocol::Codata(*id), &StackProtocol::Codata(interfaces[0].0))
        );
    }
    for backend in [ExecutionTarget::Interpreter, ExecutionTarget::Exe, ExecutionTarget::WasmSps] {
        SourceProgram::setup("tests/core/codata-order.zy").test(backend);
    }
}

#[test]
fn a_known_result_must_match_the_installed_continuation() {
    let (mut arena, root) = Fixture::program().into_parts();
    let result = arena
        .inner
        .compus
        .iter()
        .find_map(|(_, compu)| {
            let Computation::Ext(CompuExt::Jump(Jump {
                argument: EntryArgument::Continuation { result },
                ..
            })) = compu
            else {
                return None;
            };
            matches!(arena.inner.values[result], Value::Primitive(_)).then_some(*result)
        })
        .unwrap();
    arena.inner.values[&result] = Value::Literal(Literal::Char('x'));
    assert_eq!(
        SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap_err(),
        SpsLowValidationError::Protocol(ProtocolError::Value {
            value: result,
            expected: Fixture::integer(),
            found: ValueProtocol::Primitive(PrimitiveType::Char),
        })
    );
}

#[test]
fn entry_protocols_agree_with_their_roles_and_result_parameters() {
    for change_kind in [false, true] {
        let (mut arena, root) = Fixture::program().into_parts();
        let block = arena
            .inner
            .entry_protocols
            .iter()
            .find_map(|(id, protocol)| {
                (*protocol == EntryProtocol::Continuation(Fixture::integer())).then_some(id)
            })
            .unwrap();
        let Value::Ext(ValueExt::Block(Block {
            entry: EntryParameters::Continuation { result, .. },
            ..
        })) = arena.inner.values[&block]
        else {
            unreachable!()
        };
        let expected = if change_kind {
            arena.inner.entry_protocols[&block] = EntryProtocol::Closure(Fixture::worker());
            ProtocolError::EntryKind {
                block,
                expected: EntryKind::Continuation,
                found: EntryKind::Closure,
            }
        } else {
            let found = ValueProtocol::Primitive(PrimitiveType::Char);
            arena.inner.entry_protocols[&block] = EntryProtocol::Continuation(found.clone());
            ProtocolError::Parameter { pattern: result, expected: Fixture::integer(), found }
        };
        assert_eq!(
            SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap_err(),
            SpsLowValidationError::Protocol(expected)
        );
    }
}

#[test]
fn an_indirect_worker_rejects_an_incompatible_argument_prefix() {
    let (mut arena, root) = Fixture::program().into_parts();
    let (_, worker) = Fixture::polymorphic_worker(&arena.inner);
    let expected_value = ValueProtocol::Thunk(Box::new(worker.clone()));
    let jump = arena
        .inner
        .compus
        .iter()
        .find_map(|(_, compu)| {
            let Computation::Ext(CompuExt::OpenClosure(OpenClosure { package, body, .. })) = compu
            else {
                return None;
            };
            (arena.inner.value_protocols.get(package) == Some(&expected_value)).then_some(*body)
        })
        .unwrap();
    let Computation::Ext(CompuExt::Jump(Jump { stack, .. })) = arena.inner.compus[&jump] else {
        panic!("opening must transfer to the worker")
    };
    let wrong: ValueId = Literal::Char('x').build(&mut arena, None);
    let stack = Cons(wrong, stack).build(&mut arena, None);
    let Computation::Ext(CompuExt::Jump(transfer)) = &mut arena.inner.compus[&jump] else {
        unreachable!()
    };
    transfer.stack = stack;
    let SpsLowValidationError::Protocol(ProtocolError::Stack { compu, expected, found }) =
        SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap_err()
    else {
        panic!("expected a stack protocol mismatch")
    };
    assert_eq!(compu, jump);
    assert_eq!(expected, worker);
    assert!(
        matches!(found, StackProtocol::Argument(value, _) if *value == ValueProtocol::Primitive(PrimitiveType::Char))
    );
}

#[test]
fn dynamic_argument_stacks_and_returned_workers_execute_on_every_backend() {
    for backend in [ExecutionTarget::Interpreter, ExecutionTarget::Exe, ExecutionTarget::WasmSps] {
        for argument in ["abc".to_owned(), "x".repeat(257)] {
            SourceProgram::setup("tests/core/stack-protocols.zy")
                .with_args([argument])
                .test(backend);
        }
    }
}

#[test]
fn closed_label_calls_preserve_arguments_and_live_suffix() {
    let program = Fixture::source("closed-label-arguments.zy");
    let arena = &program.arena().inner;
    let Computation::Ext(CompuExt::LetLabel(LetLabel {
        label, kind: LabelKind::Closed, tail, ..
    })) = arena.compus[&program.root()]
    else {
        panic!("score must lower to a closed label")
    };
    let after_factor = |id| {
        let Computation::Ext(CompuExt::JumpLabel(jump)) = &arena.compus[&id] else {
            panic!("expected a direct call to score")
        };
        assert_eq!(jump.label, label);
        let Stack::Arg(Cons(factor, rest)) = arena.stacks[&jump.stack] else { unreachable!() };
        assert!(matches!(arena.values[&factor], Value::Literal(Literal::Integer(_))));
        rest
    };
    let after_tuple = |stack| {
        let Stack::Arg(Cons(pair, rest)) = arena.stacks[&stack] else { unreachable!() };
        assert!(matches!(&arena.values[&pair], Value::VCons(tuple) if tuple.arity() == 2));
        let Stack::Ext(StackExt::ContinuationPackage(package)) = &arena.stacks[&rest] else {
            panic!("the pair must sit above a continuation")
        };
        package
    };
    let first = after_tuple(after_factor(tail));
    let Value::Ext(ValueExt::Block(block)) = &arena.values[&first.code] else { unreachable!() };

    // Both branches supply only the factor. Their shared stack already holds the pair.
    let Computation::LetStack(LetStack { bindee, tail, .. }) = arena.compus[&block.body] else {
        panic!("the second call must share its tuple and continuation across the choice")
    };
    after_tuple(bindee);
    let Computation::Compare(branch) = &arena.compus[&tail] else { unreachable!() };
    for arm in [branch.when_true, branch.when_false] {
        assert!(matches!(arena.stacks[&after_factor(arm)], Stack::Var(_)));
    }

    // score computes left - factor * right. The second continuation prints the first result.
    for &strategy in RepresentationStrategy::ALL {
        for backend in [ExecutionTarget::Exe, ExecutionTarget::WasmSps] {
            SourceProgram::setup("tests/core/closed-label-arguments.zy")
                .with_representation(strategy)
                .test_io(backend, "39\n", 30);
        }
    }
}
