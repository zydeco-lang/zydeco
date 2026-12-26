use super::*;
use zydeco_abi::{BuiltinValueRole, HostOp, IntegerIntrinsicOp, IntrinsicOp};

#[derive(Clone, Copy)]
enum Input {
    Continuation,
    Opaque,
    Argument,
    Tag,
    Block,
}

impl Input {
    fn stack(self, a: &mut SpsLowArena) -> StackId {
        let rest = StackVar.build(a, None);
        match self {
            | Self::Opaque => rest,
            | Self::Argument => Cons(int(a, Int), rest).build(a, None),
            | Self::Tag => Cons(Self::tag(0), rest).build(a, None),
            | Self::Block | Self::Continuation => {
                let label = a.admin.fresh_def();
                let environment = Hole.build(a, None);
                let entry = if matches!(self, Self::Block) {
                    EntryParameters::Closure { environment }
                } else {
                    EntryParameters::Continuation { result: Hole.build(a, None), environment }
                };
                let body = SHole(StackVar.build(a, None)).build(a, None);
                let code = Block { label, entry, body }.build(a, None);
                if matches!(self, Self::Block) {
                    return Cons(code, rest).build(a, None);
                }
                let environment: ValueId = Triv.build(a, None);
                let residual = Cons(environment, rest).build(a, None);
                ContinuationPackage { code, residual }.build(a, None)
            }
        }
    }

    fn tag(idx: usize) -> DtorIdx {
        DtorIdx { idx, name: DtorName::new(format!(".case{idx}")) }
    }

    fn open(a: &mut SpsLowArena) -> CompuId {
        let code = a.admin.fresh_def();
        let body = Jump {
            target: code.build(a, None),
            argument: EntryArgument::Continuation { result: Triv.build(a, None) },
            stack: StackVar.build(a, None),
        }
        .build(a, None);
        OpenContinuation { package: StackVar.build(a, None), code: code.build(a, None), body }
            .build(a, None)
    }
}

#[test]
fn returning_host_calls_require_a_continuation_after_their_arguments() {
    for input in [Input::Continuation, Input::Opaque, Input::Argument, Input::Tag, Input::Block] {
        let mut a = SpsLowArena::default();
        let rest = input.stack(&mut a);
        let value: ValueId = Literal::Char('A').build(&mut a, None);
        let stack = Cons(value, rest).build(&mut a, None);
        let function = ExternalFunction::Host(IntrinsicOp::CharCodepoint.into());
        let compu = ExternCall { function, stack }.build(&mut a, None);
        let suffix = match input {
            | Input::Continuation | Input::Opaque => {
                check_protocol(a, compu, None);
                continue;
            }
            | Input::Argument => StackProtocol::Argument(
                Box::new(ValueProtocol::Primitive(PrimitiveType::Integer(Int))),
                Box::default(),
            ),
            | Input::Tag => StackProtocol::Tag(Input::tag(0), Box::default()),
            | Input::Block => StackProtocol::Argument(Box::default(), Box::default()),
        };
        let expected = StackProtocol::Argument(
            Box::default(),
            Box::new(StackProtocol::Continuation(Box::default())),
        );
        let found = StackProtocol::Argument(
            Box::new(ValueProtocol::Primitive(PrimitiveType::Char)),
            Box::new(suffix),
        );
        check_protocol(a, compu, Some(ProtocolError::Stack { compu, expected, found }));
    }
}

#[test]
fn host_return_slots_follow_the_abi_across_a_label() {
    for (op, arity) in [
        (HostOp::Builtin(BuiltinValueRole::MemoryNull), 0),
        (HostOp::Intrinsic(IntrinsicOp::Int64FromInt), 1),
        (HostOp::Intrinsic(IntrinsicOp::Integer(Int, IntegerIntrinsicOp::Add)), 2),
    ] {
        for count in 0..=arity + 1 {
            let mut a = SpsLowArena::default();
            let label = a.admin.fresh_def();
            let function = ExternalFunction::Host(op);
            let stack = StackVar.build(&mut a, None);
            let call = ExternCall { function, stack }.build(&mut a, None);
            let package = Input::Continuation.stack(&mut a);
            let mut stack = package;
            let mut error = (count < arity).then_some(ProtocolError::HostArgument { call, stack });
            for i in 0..count {
                let value = int(&mut a, Int);
                stack = Cons(value, stack).build(&mut a, None);
                if i == 0 && count > arity {
                    error = Some(ProtocolError::ContinuationPrefix { consumer: call, stack });
                }
            }
            let tail = JumpLabel { label, stack }.build(&mut a, None);
            let root =
                LetLabel { label, kind: LabelKind::Local, recursive: false, body: call, tail }
                    .build(&mut a, None);
            check_protocol(a, root, error);
        }
    }
}

#[test]
fn control_calls_do_not_consume_a_return_slot() {
    let mut a = SpsLowArena::default();
    let function = ExternalFunction::Host(BuiltinValueRole::Exit.into());
    let stack = Input::Tag.stack(&mut a);
    let stack = Cons(int(&mut a, Int), stack).build(&mut a, None);
    let call = ExternCall { function, stack }.build(&mut a, None);
    check_protocol(a, call, None);
}

#[test]
fn opening_checks_explicit_prefixes_at_every_incoming_jump() {
    for kind in [LabelKind::Local, LabelKind::Closed] {
        for input in [Input::Continuation, Input::Opaque, Input::Argument, Input::Tag, Input::Block]
        {
            let mut a = SpsLowArena::default();
            let label = a.admin.fresh_def();
            let opening = Input::open(&mut a);
            let stack = input.stack(&mut a);
            let edge = JumpLabel { label, stack }.build(&mut a, None);
            let unknown =
                JumpLabel { label, stack: StackVar.build(&mut a, None) }.build(&mut a, None);
            let tail = branch(&mut a, unknown, edge);
            let root =
                LetLabel { label, kind, recursive: false, body: opening, tail }.build(&mut a, None);
            let error = match input {
                | Input::Continuation | Input::Opaque => None,
                | _ => Some(ProtocolError::ContinuationPrefix { consumer: opening, stack }),
            };
            check_protocol(a, root, error);
        }
    }
}

#[test]
fn forwarding_and_recursive_jumps_preserve_the_prefix_after_a_pop() {
    for extra in [false, true] {
        let mut a = SpsLowArena::default();
        let [receiver, forward] = std::array::from_fn(|_| a.admin.fresh_def());
        let opening = Input::open(&mut a);
        let hole = Hole.build(&mut a, None);
        let body = bind(&mut a, hole, opening);
        let [back, exit] = [forward, receiver].map(|label| {
            JumpLabel { label, stack: StackVar.build(&mut a, None) }.build(&mut a, None)
        });
        let dispatch = branch(&mut a, back, exit);
        let suffix = if extra { Input::Argument } else { Input::Continuation }.stack(&mut a);
        let stack = Cons(int(&mut a, Int), suffix).build(&mut a, None);
        let tail = JumpLabel { label: forward, stack }.build(&mut a, None);
        let tail = LetLabel {
            label: forward,
            kind: LabelKind::Local,
            recursive: true,
            body: dispatch,
            tail,
        }
        .build(&mut a, None);
        let root =
            LetLabel { label: receiver, kind: LabelKind::Closed, recursive: false, body, tail }
                .build(&mut a, None);
        check_protocol(
            a,
            root,
            extra.then_some(ProtocolError::ContinuationPrefix { consumer: opening, stack: suffix }),
        );
    }
}

#[test]
fn a_named_frame_is_visible_to_an_ambient_jump() {
    for bad in [false, true] {
        let mut a = SpsLowArena::default();
        let label = a.admin.fresh_def();
        let opening = Input::open(&mut a);
        let stack = if bad { Input::Tag } else { Input::Continuation }.stack(&mut a);
        let edge = JumpLabel { label, stack: StackVar.build(&mut a, None) }.build(&mut a, None);
        let tail = LetStack { binder: StackVar, bindee: stack, tail: edge }.build(&mut a, None);
        let root =
            LetLabel { label, kind: LabelKind::Local, recursive: false, body: opening, tail }
                .build(&mut a, None);
        let result = SpsLowProgram::try_new(a, root, SpsFragment::Full).and_then(|p| p.validate());
        let error = ProtocolError::ContinuationPrefix { consumer: opening, stack };
        assert_eq!(result, if bad { Err(SpsLowValidationError::Protocol(error)) } else { Ok(()) });
    }
}

#[test]
fn only_the_selected_tag_arm_sees_the_explicit_suffix() {
    for selected in [1, 0] {
        let mut a = SpsLowArena::default();
        let label = a.admin.fresh_def();
        let opening = Input::open(&mut a);
        let ignore = SHole(StackVar.build(&mut a, None)).build(&mut a, None);
        let arms = [opening, ignore]
            .into_iter()
            .enumerate()
            .map(|(idx, tail)| CoMatcher { dtor: Cons(Input::tag(idx), StackVar), tail })
            .collect();
        let body = SCoMatch { scrut: StackVar.build(&mut a, None), arms }.build(&mut a, None);
        let suffix = Input::Block.stack(&mut a);
        let stack = Cons(Input::tag(selected), suffix).build(&mut a, None);
        let tail = JumpLabel { label, stack }.build(&mut a, None);
        let root = LetLabel { label, kind: LabelKind::Local, recursive: false, body, tail }
            .build(&mut a, None);
        check_protocol(
            a,
            root,
            (selected == 0)
                .then_some(ProtocolError::ContinuationPrefix { consumer: opening, stack: suffix }),
        );
    }
}
