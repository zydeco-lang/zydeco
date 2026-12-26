use super::*;
use IntegerType::{Int, Int32, Int64, UInt32, UInt64};

mod code;
mod continuation;

fn int(a: &mut SpsLowArena, ty: IntegerType) -> ValueId {
    Literal::Integer(IntegerLiteral::from_value(7, ty)).build(a, None)
}

fn bind(a: &mut SpsLowArena, pat: VPatId, tail: CompuId) -> CompuId {
    LetArg { binder: Cons(pat, StackVar), bindee: StackVar.build(a, None), tail }.build(a, None)
}

fn subtract(a: &mut SpsLowArena, operand: ValueId, ty: IntegerType, tail: CompuId) -> CompuId {
    let bindee = Primitive {
        operation: PrimitiveOp::Integer(ty, IntegerArithmetic::Sub),
        operands: [operand, int(a, ty)],
    }
    .build(a, None);
    LetValue { binder: Hole.build(a, None), bindee, tail }.build(a, None)
}

fn branch(a: &mut SpsLowArena, when_true: CompuId, when_false: CompuId) -> CompuId {
    CompareBranch {
        operation: ComparisonOp::Integer(Int, ComparisonPredicate::Eq),
        operands: [int(a, Int), int(a, Int)],
        when_true,
        when_false,
    }
    .build(a, None)
}

fn jump(a: &mut SpsLowArena, label: DefId, value: ValueId) -> CompuId {
    let stack = Cons(value, StackVar.build(a, None)).build(a, None);
    JumpLabel { label, stack }.build(a, None)
}

#[test]
fn tagged_arms_keep_distinct_requirements_beyond_the_register_prefix() {
    const SLOT: usize = 17;
    let tag = |idx| DtorIdx { idx, name: DtorName::new(format!(".read{idx}")) };
    for actual in [Int64, Int] {
        let mut a = SpsLowArena::default();
        let [label, x, y] = std::array::from_fn(|_| a.admin.fresh_def());
        let [use_site, other] = [x, y].map(|def| def.build(&mut a, None));
        let arms = [(0, x, use_site, Int64), (1, y, other, Int)]
            .into_iter()
            .map(|(idx, def, operand, ty)| {
                let end = SHole(StackVar.build(&mut a, None)).build(&mut a, None);
                let sub = subtract(&mut a, operand, ty, end);
                let pat = def.build(&mut a, None);
                let mut tail = bind(&mut a, pat, sub);
                for _ in 0..SLOT {
                    let hole = Hole.build(&mut a, None);
                    tail = bind(&mut a, hole, tail);
                }
                CoMatcher { dtor: Cons(tag(idx), StackVar), tail }
            })
            .collect();
        let body = SCoMatch { scrut: StackVar.build(&mut a, None), arms }.build(&mut a, None);
        let [(edge, value), (other, _)] = [(0, actual), (1, Int)].map(|(idx, ty)| {
            let value = int(&mut a, ty);
            let mut stack = Cons(value, StackVar.build(&mut a, None)).build(&mut a, None);
            for _ in 0..SLOT {
                stack = Cons(int(&mut a, Int), stack).build(&mut a, None);
            }
            let stack = Cons(tag(idx), stack).build(&mut a, None);
            (JumpLabel { label, stack }.build(&mut a, None), value)
        });
        let stack = StackVar.build(&mut a, None);
        let dynamic = JumpLabel { label, stack }.build(&mut a, None);
        let rest = branch(&mut a, other, dynamic);
        let tail = branch(&mut a, rest, edge);
        let root = LetLabel { label, kind: LabelKind::Local, recursive: false, body, tail }
            .build(&mut a, None);
        check_protocol(
            a,
            root,
            (actual == Int).then_some(ProtocolError::ScalarArgument {
                label,
                arm: Some(0),
                slot: SLOT,
                jump: edge,
                value,
                expected: ScalarType::Integer(Int64),
                found: ValueProtocol::Primitive(PrimitiveType::Integer(Int)),
                use_site,
            }),
        );
    }
}

#[test]
fn scalar_argument_checks_local_jump() {
    use PrimitiveType::{Float, Integer};
    for (ty, actual) in [
        (Int64, Integer(Int64)),
        (Int64, Integer(Int)),
        (Int, Integer(Int64)),
        (Int64, Integer(UInt64)),
        (Int32, Integer(UInt32)),
        (Int64, Float(FloatType::Float64)),
        (Int, PrimitiveType::Char),
    ] {
        let mut a = SpsLowArena::default();
        let [label, x] = std::array::from_fn(|_| a.admin.fresh_def());
        let use_site = x.build(&mut a, None);
        let end = SHole(StackVar.build(&mut a, None)).build(&mut a, None);
        let tail = subtract(&mut a, use_site, ty, end);
        let pat = x.build(&mut a, None);
        let body = bind(&mut a, pat, tail);
        let value = match actual {
            | Integer(t) => int(&mut a, t),
            | Float(t) => {
                Literal::Float(FloatLiteral::from(7.0).with_type(t).unwrap()).build(&mut a, None)
            }
            | PrimitiveType::Char => Literal::Char('7').build(&mut a, None),
            | _ => unreachable!(),
        };
        let tail = jump(&mut a, label, value);
        let root = LetLabel { label, kind: LabelKind::Local, recursive: false, body, tail }
            .build(&mut a, None);
        check_protocol(
            a,
            root,
            (actual != Integer(ty)).then_some(ProtocolError::ScalarArgument {
                label,
                arm: None,
                slot: 0,
                jump: tail,
                value,
                expected: ScalarType::Integer(ty),
                found: ValueProtocol::Primitive(actual),
                use_site,
            }),
        );
    }
}

#[test]
fn forwarded_alias_checks_every_predecessor_even_after_an_unknown_or_short_call() {
    for reverse in [false, true] {
        for actual in [Int64, Int] {
            let mut a = SpsLowArena::default();
            let [label, x, y, k, z, unknown] = std::array::from_fn(|_| a.admin.fresh_def());
            let [px, pz, pu] = [x, z, unknown].map(|def| def.build(&mut a, None));
            let hint = ValueProtocol::Primitive(PrimitiveType::Integer(Int64));
            a.inner.pattern_protocols.insert_new(px, hint.clone());
            a.inner.pattern_protocols.insert_new(pz, hint.clone());
            let use_site = z.build(&mut a, None);
            let end = SHole(StackVar.build(&mut a, None)).build(&mut a, None);
            let sub = subtract(&mut a, use_site, Int64, end);
            let closed = bind(&mut a, pz, sub);
            let forwarded = y.build(&mut a, None);
            a.inner.value_protocols.insert_new(forwarded, hint);
            let tail = jump(&mut a, k, forwarded);
            let copy =
                LetValue { binder: y.build(&mut a, None), bindee: x.build(&mut a, None), tail }
                    .build(&mut a, None);
            let body = bind(&mut a, px, copy);
            let stack = StackVar.build(&mut a, None);
            let short = JumpLabel { label, stack }.build(&mut a, None);
            let ambient = unknown.build(&mut a, None);
            let other = jump(&mut a, label, ambient);
            let good = int(&mut a, Int64);
            let matching = jump(&mut a, label, good);
            let rest = branch(&mut a, short, other);
            let rest = branch(&mut a, matching, rest);
            let value = int(&mut a, actual);
            let edge = jump(&mut a, label, value);
            let tail =
                if reverse { branch(&mut a, edge, rest) } else { branch(&mut a, rest, edge) };
            let tail = LetLabel { label, kind: LabelKind::Local, recursive: false, body, tail }
                .build(&mut a, None);
            let tail = LetLabel {
                label: k,
                kind: LabelKind::Closed,
                recursive: false,
                body: closed,
                tail,
            }
            .build(&mut a, None);
            let root = bind(&mut a, pu, tail);
            check_protocol(
                a,
                root,
                (actual == Int).then_some(ProtocolError::ScalarArgument {
                    label,
                    arm: None,
                    slot: 0,
                    jump: edge,
                    value,
                    expected: ScalarType::Integer(Int64),
                    found: ValueProtocol::Primitive(PrimitiveType::Integer(Int)),
                    use_site,
                }),
            );
        }
    }
}

#[test]
fn declared_contract_follows_forwarded_values_and_preserves_direct_stack_errors() {
    for (direct, ty) in [(false, Int64), (false, Int), (true, Int64), (true, Int)] {
        let mut a = SpsLowArena::default();
        let [label, x, k] = std::array::from_fn(|_| a.admin.fresh_def());
        let expected = ValueProtocol::Primitive(PrimitiveType::Integer(Int64));
        let contract = StackProtocol::Argument(Box::new(expected), Box::default());
        a.inner.label_protocols.insert_new(if direct { label } else { k }, contract.clone());
        let use_site = x.build(&mut a, None);
        let forward = jump(&mut a, k, use_site);
        let pat = x.build(&mut a, None);
        let body = bind(&mut a, pat, forward);
        let value = int(&mut a, ty);
        let edge = jump(&mut a, label, value);
        let tail = LetLabel { label, kind: LabelKind::Local, recursive: false, body, tail: edge }
            .build(&mut a, None);
        let body = SHole(StackVar.build(&mut a, None)).build(&mut a, None);
        let root = LetLabel { label: k, kind: LabelKind::Closed, recursive: false, body, tail }
            .build(&mut a, None);
        let found = ValueProtocol::Primitive(PrimitiveType::Integer(ty));
        let error = if ty == Int64 {
            None
        } else if direct {
            Some(ProtocolError::Stack {
                compu: edge,
                expected: contract,
                found: StackProtocol::Argument(Box::new(found), Box::default()),
            })
        } else {
            Some(ProtocolError::ScalarArgument {
                label,
                arm: None,
                slot: 0,
                jump: edge,
                value,
                expected: ScalarType::Integer(Int64),
                found,
                use_site,
            })
        };
        check_protocol(a, root, error);
    }
}

#[test]
fn recursive_copy_and_a_second_typed_use_cannot_hide_a_bad_edge() {
    for (backedge, second_use) in [(None, Int), (Some(Int64), Int), (None, Int64)] {
        let mut a = SpsLowArena::default();
        let [label, x] = std::array::from_fn(|_| a.admin.fresh_def());
        let copy = match backedge {
            | Some(ty) => int(&mut a, ty),
            | None => x.build(&mut a, None),
        };
        let recur = jump(&mut a, label, copy);
        let use_site = x.build(&mut a, None);
        let second = subtract(&mut a, use_site, second_use, recur);
        let first = x.build(&mut a, None);
        let first_use = subtract(&mut a, first, Int, second);
        let pat = x.build(&mut a, None);
        let body = bind(&mut a, pat, first_use);
        let value = int(&mut a, Int);
        let tail = jump(&mut a, label, value);
        let root = LetLabel { label, kind: LabelKind::Local, recursive: true, body, tail }
            .build(&mut a, None);
        let error = if let Some(ty) = backedge {
            Some(ProtocolError::ScalarArgument {
                label,
                arm: None,
                slot: 0,
                jump: recur,
                value: copy,
                expected: ScalarType::Integer(Int),
                found: ValueProtocol::Primitive(PrimitiveType::Integer(ty)),
                use_site: first,
            })
        } else if second_use != Int {
            Some(ProtocolError::ScalarArgument {
                label,
                arm: None,
                slot: 0,
                jump: tail,
                value,
                expected: ScalarType::Integer(second_use),
                found: ValueProtocol::Primitive(PrimitiveType::Integer(Int)),
                use_site,
            })
        } else {
            None
        };
        check_protocol(a, root, error);
    }
}
