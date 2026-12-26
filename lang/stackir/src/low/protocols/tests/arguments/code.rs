use super::*;

#[derive(Clone, Copy)]
enum Use {
    Scalar,
    Open,
}

impl Use {
    fn expected(self) -> ValueProtocol {
        match self {
            | Self::Scalar => ValueProtocol::Primitive(PrimitiveType::Integer(Int64)),
            | Self::Open => ValueProtocol::Thunk(Box::default()),
        }
    }

    fn consume(self, a: &mut SpsLowArena, value: ValueId) -> CompuId {
        let end = SHole(StackVar.build(a, None)).build(a, None);
        match self {
            | Self::Scalar => subtract(a, value, Int64, end),
            | Self::Open => OpenClosure {
                package: value,
                environment: Hole.build(a, None),
                code: Hole.build(a, None),
                body: end,
            }
            .build(a, None),
        }
    }

    fn data(self, a: &mut SpsLowArena) -> ValueId {
        match self {
            | Self::Scalar => int(a, Int64),
            | Self::Open => {
                ClosurePackage { environment: Triv.build(a, None), code: Self::block(a) }
                    .build(a, None)
            }
        }
    }

    fn block(a: &mut SpsLowArena) -> ValueId {
        let label = a.admin.fresh_def();
        let entry = EntryParameters::Closure { environment: Hole.build(a, None) };
        let body = Jump {
            target: label.build(a, None),
            argument: EntryArgument::Closure { environment: Triv.build(a, None) },
            stack: StackVar.build(a, None),
        }
        .build(a, None);
        Block { label, entry, body }.build(a, None)
    }
}

#[test]
fn bare_code_cannot_supply_data_even_with_matching_hints() {
    enum Route {
        Direct,
        Alias,
        Stack,
    }
    for usage in [Use::Scalar, Use::Open] {
        for route in [Route::Direct, Route::Alias, Route::Stack] {
            for bare in [false, true] {
                let mut a = SpsLowArena::default();
                let input = if bare { Use::block(&mut a) } else { usage.data(&mut a) };
                let x = a.admin.fresh_def();
                let value =
                    if matches!(route, Route::Direct) { input } else { x.build(&mut a, None) };
                a.inner.value_protocols.insert_new(value, usage.expected());
                let tail = usage.consume(&mut a, value);
                let root = match route {
                    | Route::Direct => tail,
                    | Route::Alias => {
                        LetValue { binder: x.build(&mut a, None), bindee: input, tail }
                            .build(&mut a, None)
                    }
                    | Route::Stack => {
                        let bindee = Cons(input, StackVar.build(&mut a, None)).build(&mut a, None);
                        LetArg { binder: Cons(x.build(&mut a, None), StackVar), bindee, tail }
                            .build(&mut a, None)
                    }
                };
                check_protocol(
                    a,
                    root,
                    bare.then_some(ProtocolError::CodeAsData {
                        value,
                        kind: EntryKind::Closure,
                        expected: usage.expected(),
                        use_site: value,
                    }),
                );
            }
        }
    }
}

#[test]
fn forwarded_code_conflicts_survive_an_unknown_predecessor_and_recursive_copy() {
    for usage in [Use::Scalar, Use::Open] {
        for bare in [false, true] {
            let mut a = SpsLowArena::default();
            let [label, x, y] = std::array::from_fn(|_| a.admin.fresh_def());
            let use_site = y.build(&mut a, None);
            let consumer = usage.consume(&mut a, use_site);
            let copy = y.build(&mut a, None);
            let back = jump(&mut a, label, copy);
            let tail = branch(&mut a, consumer, back);
            let tail =
                LetValue { binder: y.build(&mut a, None), bindee: x.build(&mut a, None), tail }
                    .build(&mut a, None);
            let pat = x.build(&mut a, None);
            a.inner.pattern_protocols.insert_new(pat, usage.expected());
            let body = bind(&mut a, pat, tail);
            let unknown =
                JumpLabel { label, stack: StackVar.build(&mut a, None) }.build(&mut a, None);
            let value = if bare { Use::block(&mut a) } else { usage.data(&mut a) };
            let edge = jump(&mut a, label, value);
            let tail = branch(&mut a, unknown, edge);
            let root = LetLabel { label, kind: LabelKind::Local, recursive: true, body, tail }
                .build(&mut a, None);
            check_protocol(
                a,
                root,
                bare.then_some(ProtocolError::CodeAsData {
                    value,
                    kind: EntryKind::Closure,
                    expected: usage.expected(),
                    use_site,
                }),
            );
        }
    }
}

#[test]
fn opened_continuation_code_is_distinct_from_an_unknown_argument() {
    for usage in [Use::Scalar, Use::Open] {
        for opened in [false, true] {
            let mut a = SpsLowArena::default();
            let x = a.admin.fresh_def();
            let value = x.build(&mut a, None);
            let pat = x.build(&mut a, None);
            let body = usage.consume(&mut a, value);
            let root = if opened {
                OpenContinuation { package: StackVar.build(&mut a, None), code: pat, body }
                    .build(&mut a, None)
            } else {
                bind(&mut a, pat, body)
            };
            check_protocol(
                a,
                root,
                opened.then_some(ProtocolError::CodeAsData {
                    value,
                    kind: EntryKind::Continuation,
                    expected: usage.expected(),
                    use_site: value,
                }),
            );
        }
    }
}

#[test]
fn opening_a_forwarded_value_requires_a_closure_package() {
    for found in [
        None,
        Some(ValueProtocol::Primitive(PrimitiveType::Integer(Int64))),
        Some(ValueProtocol::Product(vec![ValueProtocol::Unit, ValueProtocol::Unknown])),
    ] {
        let mut a = SpsLowArena::default();
        let [label, x] = std::array::from_fn(|_| a.admin.fresh_def());
        let use_site = x.build(&mut a, None);
        let open = Use::Open.consume(&mut a, use_site);
        let pat = x.build(&mut a, None);
        let body = bind(&mut a, pat, open);
        let value = match &found {
            | None => Use::Open.data(&mut a),
            | Some(ValueProtocol::Product(_)) => {
                let fields = vec![Triv.build(&mut a, None), Use::block(&mut a)];
                VCons::new(fields).build(&mut a, None)
            }
            | Some(_) => int(&mut a, Int64),
        };
        let tail = jump(&mut a, label, value);
        let root = LetLabel { label, kind: LabelKind::Closed, recursive: false, body, tail }
            .build(&mut a, None);
        check_protocol(
            a,
            root,
            found.map(|found| ProtocolError::Value {
                value,
                expected: Use::Open.expected(),
                found,
            }),
        );
    }
}

#[test]
fn recursive_code_can_be_packaged_but_cannot_be_opened_bare() {
    for bare in [false, true] {
        let mut a = SpsLowArena::default();
        let label = a.admin.fresh_def();
        let code = label.build(&mut a, None);
        let value = if bare {
            code
        } else {
            ClosurePackage { environment: Triv.build(&mut a, None), code }.build(&mut a, None)
        };
        let body = Use::Open.consume(&mut a, value);
        let entry = EntryParameters::Closure { environment: Hole.build(&mut a, None) };
        let bindee = Block { label, entry, body }.build(&mut a, None);
        let tail = SHole(StackVar.build(&mut a, None)).build(&mut a, None);
        let root = LetValue { binder: Hole.build(&mut a, None), bindee, tail }.build(&mut a, None);
        check_protocol(
            a,
            root,
            bare.then_some(ProtocolError::CodeAsData {
                value,
                kind: EntryKind::Closure,
                expected: Use::Open.expected(),
                use_site: value,
            }),
        );
    }
}
