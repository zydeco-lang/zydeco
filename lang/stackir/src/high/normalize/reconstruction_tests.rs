use super::*;
use crate::protocol::{StackProtocol, ValueProtocol};

pub(super) struct Fixture;

impl Fixture {
    fn integer(arena: &mut SpsArena, value: i64) -> ValueId {
        Literal::Integer(IntegerLiteral::Int(value)).build(arena, None)
    }

    fn trap(arena: &mut SpsArena) -> ValueId {
        let operands = [Self::integer(arena, 1), Self::integer(arena, 0)];
        Primitive {
            operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Div),
            operands,
        }
        .build(arena, None)
    }

    // Bounded semantic fixtures can copy immutable inputs. Each run receives a
    // fresh allocator, preserving source IDs without duplicating allocation rights.
    fn input(source: &SpsArena, root: CompuId, fragment: SpsFragment) -> FragmentProgram {
        let arena = SpsArena {
            admin: AdminArena {
                defs: source.admin.defs.clone(),
                pat_sites: source.admin.pat_sites.clone(),
                value_sites: source.admin.value_sites.clone(),
                stack_sites: source.admin.stack_sites.clone(),
                compu_sites: source.admin.compu_sites.clone(),
                renamed: source.admin.renamed.clone(),
                remarks: None,
            },
            inner: SpsInnerArena {
                protocols: source.inner.protocols.clone(),
                builtin_functions: source.inner.builtin_functions.clone(),
                value_protocols: source.inner.value_protocols.clone(),
                pattern_protocols: source.inner.pattern_protocols.clone(),
                compu_protocols: source.inner.compu_protocols.clone(),
                vpats: source.inner.vpats.clone(),
                values: source.inner.values.clone(),
                stacks: source.inner.stacks.clone(),
                compus: source.inner.compus.clone(),
            },
        };
        FragmentProgram::try_new(SpsProgram::new(arena, root), fragment).unwrap()
    }

    pub(super) fn normalize(source: &SpsArena, root: CompuId, fragment: SpsFragment) -> SpsProgram {
        Normalizer.run_infallible(Self::input(source, root, fragment)).into_program()
    }
}

#[test]
fn normalization_folds_comparisons_and_preserves_unknown_operands_and_movement_barriers() {
    enum Case {
        True,
        False,
        Unknown,
        OperandTrap,
        StackTrap,
    }
    for case in [Case::True, Case::False, Case::Unknown, Case::OperandTrap, Case::StackTrap] {
        let mut arena = SpsArena::default();
        let first = match case {
            | Case::Unknown => Hole.build(&mut arena, None),
            | Case::OperandTrap => Fixture::trap(&mut arena),
            | Case::False => Fixture::integer(&mut arena, 3),
            | _ => Fixture::integer(&mut arena, 1),
        };
        let second = Fixture::integer(&mut arena, 2);
        let [when_true, when_false] = [11, 22].map(|result| {
            let value = Fixture::integer(&mut arena, result);
            let stack = StackVar.build(&mut arena, None);
            SReturn { stack, value }.build(&mut arena, None)
        });
        let tail = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
            operands: [first, second],
            when_true,
            when_false,
        }
        .build(&mut arena, None);
        let mut bindee = StackVar.build(&mut arena, None);
        if matches!(case, Case::StackTrap) {
            let value = Fixture::trap(&mut arena);
            bindee = Cons(value, bindee).build(&mut arena, None);
        }
        let root = Let { binder: StackVar, bindee, tail }.build(&mut arena, None);
        let output = Fixture::normalize(&arena, root, SpsFragment::BranchJoin);
        let inner = &output.arena().inner;
        match case {
            | Case::True | Case::False => {
                let Computation::Ext(CompuExt::Ret(SReturn { value, .. })) =
                    inner.compus[&output.root()]
                else {
                    panic!("selected successor expected")
                };
                let expected = if matches!(case, Case::True) { 11 } else { 22 };
                assert!(
                    matches!(inner.values[&value], Value::Literal(Literal::Integer(IntegerLiteral::Int(found))) if found == expected)
                );
            }
            | _ => {
                assert!(
                    inner.compus.iter().any(|(_, node)| matches!(node, Computation::Compare(_)))
                );
                if matches!(case, Case::OperandTrap | Case::StackTrap) {
                    assert!(
                        inner.values.iter().any(|(_, node)| matches!(node, Value::Primitive(_))),
                        "the trapping operation must remain"
                    );
                }
            }
        }
    }
}

#[derive(Debug, PartialEq, Eq)]
struct Snapshot {
    rendered: String,
    counts: [usize; 4],
    terms: Vec<(u32, Option<crate::ir::TermId>)>,
    patterns: Vec<(u32, Option<crate::ir::VPatId>)>,
    value_protocols: Vec<(u32, ValueProtocol)>,
    pattern_protocols: Vec<(u32, ValueProtocol)>,
    compu_protocols: Vec<(u32, StackProtocol)>,
}

impl Snapshot {
    fn sorted<Id: DenseId, T>(items: impl Iterator<Item = (Id, T)>) -> Vec<(u32, T)> {
        let mut items = items.map(|(id, value)| (id.raw_u32(), value)).collect::<Vec<_>>();
        items.sort_by_key(|(slot, _)| *slot);
        items
    }

    fn of(program: &SpsProgram) -> Self {
        let arena = program.arena();
        let formatter = crate::high::fmt::Formatter::new(&arena.admin, &arena.inner);
        let rendered = program.root().ugly(&formatter);
        let mut terms = arena
            .inner
            .values
            .iter()
            .map(|(id, _)| TermId::Value(id))
            .chain(arena.inner.stacks.iter().map(|(id, _)| TermId::Stack(id)))
            .chain(arena.inner.compus.iter().map(|(id, _)| TermId::Compu(id)))
            .map(|id| {
                let slot = match id {
                    | TermId::Value(id) => id.raw_u32(),
                    | TermId::Stack(id) => id.raw_u32(),
                    | TermId::Compu(id) => id.raw_u32(),
                };
                (slot, arena.admin.term_site(id))
            })
            .collect::<Vec<_>>();
        terms.sort_by_key(|(slot, _)| *slot);
        Self {
            rendered,
            counts: [
                arena.inner.vpats.len(),
                arena.inner.values.len(),
                arena.inner.stacks.len(),
                arena.inner.compus.len(),
            ],
            terms,
            patterns: Self::sorted(
                arena.inner.vpats.iter().map(|(id, _)| (id, arena.admin.pattern_site(id))),
            ),
            value_protocols: Self::sorted(
                arena.inner.value_protocols.iter().map(|(id, protocol)| (id, protocol.clone())),
            ),
            pattern_protocols: Self::sorted(
                arena.inner.pattern_protocols.iter().map(|(id, protocol)| (id, protocol.clone())),
            ),
            compu_protocols: Self::sorted(
                arena.inner.compu_protocols.iter().map(|(id, protocol)| (id, protocol.clone())),
            ),
        }
    }
}

#[test]
fn normalization_preserves_reconstruction_sites_and_protocols() {
    let mut arena = SpsArena::default();
    let pattern_site = crate::ir::VPatId::from_index(0);
    let value_site = crate::ir::TermId::Value(crate::ir::ValueId::from_index(0));
    let computation_site = crate::ir::TermId::Compu(crate::ir::CompuId::from_index(0));
    let parameter: DefId = arena.admin.alloc_def(VarName::new("argument"));
    let binder = parameter.build(&mut arena, Some(pattern_site));
    arena.inner.pattern_protocols.insert_new(binder, ValueProtocol::Unit);
    let value = parameter.build(&mut arena, Some(value_site));
    arena.inner.value_protocols.insert_new(value, ValueProtocol::Unit);
    let stack = StackVar.build(&mut arena, None);
    let tail = SReturn { stack, value }.build(&mut arena, None);
    let stack = StackVar.build(&mut arena, None);
    let body = Let { binder: Cons(binder, StackVar), bindee: stack, tail }.build(&mut arena, None);
    let param: DefId = arena.admin.alloc_def(VarName::new("recursive"));
    let stack = StackVar.build(&mut arena, None);
    let root = SFix { param, stack, body }.build(&mut arena, Some(computation_site));
    let protocol = StackProtocol::Argument(
        Box::new(ValueProtocol::Unit),
        Box::new(StackProtocol::Continuation(Box::new(ValueProtocol::Unit))),
    );
    arena.inner.compu_protocols.insert_new(root, protocol.clone());

    let normalized = Fixture::normalize(&arena, root, SpsFragment::BranchJoin);
    let snapshot = Snapshot::of(&normalized);
    assert_eq!(snapshot.pattern_protocols.len(), 1);
    assert_eq!(snapshot.value_protocols.len(), 1);
    assert_eq!(snapshot.compu_protocols.len(), 1);
    assert_eq!(normalized.arena().inner.compu_protocols[&normalized.root()], protocol);
    assert_eq!(
        normalized.arena().admin.term_site(TermId::Compu(normalized.root())),
        Some(computation_site)
    );
    assert!(snapshot.patterns.iter().any(|(_, site)| *site == Some(pattern_site)));
    assert!(snapshot.terms.iter().any(|(_, site)| *site == Some(value_site)));
}

#[test]
fn normalization_preserves_empty_and_wide_child_sequences() {
    enum Children {
        Values,
        ComatchArms,
        CoproductArms,
    }
    for count in [0, 1, 64] {
        for children in [Children::Values, Children::ComatchArms, Children::CoproductArms] {
            let mut arena = SpsArena::default();
            let (root, expected) = match children {
                | Children::Values => {
                    let count = count.max(1);
                    let items = (0..count).map(|_| Triv.build(&mut arena, None)).collect();
                    let value = VCons::new(items).build(&mut arena, None);
                    let stack = StackVar.build(&mut arena, None);
                    let root = SReturn { stack, value }.build(&mut arena, None);
                    (root, [0, count + 1, 1, 1])
                }
                | Children::ComatchArms => {
                    let arms = (0..count)
                        .map(|idx| {
                            let value = Triv.build(&mut arena, None);
                            let stack = StackVar.build(&mut arena, None);
                            let tail = SReturn { stack, value }.build(&mut arena, None);
                            let tag = DtorIdx { idx, name: DtorName::new(format!("arm{idx}")) };
                            CoMatcher { dtor: Cons(tag, StackVar), tail }
                        })
                        .collect();
                    let scrut = StackVar.build(&mut arena, None);
                    let root = SCoMatch { scrut, arms }.build(&mut arena, None);
                    (root, [0, count, count + 1, count + 1])
                }
                | Children::CoproductArms => {
                    let arms = (0..count)
                        .map(|idx| {
                            let value = Triv.build(&mut arena, None);
                            let stack = StackVar.build(&mut arena, None);
                            let tail = SReturn { stack, value }.build(&mut arena, None);
                            let payload: VPatId = Hole.build(&mut arena, None);
                            let tag = CtorIdx { idx, name: CtorName::new(format!("+Arm{idx}")) };
                            let binder = Ctor(tag, payload).build(&mut arena, None);
                            Matcher { binder, tail }
                        })
                        .collect();
                    let scrut = Hole.build(&mut arena, None);
                    let tail = SCoprodMatch { scrut, arms }.build(&mut arena, None);
                    let bindee = StackVar.build(&mut arena, None);
                    let root = Let { binder: StackVar, bindee, tail }.build(&mut arena, None);
                    (root, [count * 2, count + 1, count + 1, count + 2])
                }
            };
            let normalized = Fixture::normalize(&arena, root, SpsFragment::BranchJoin);
            assert_eq!(Snapshot::of(&normalized).counts, expected);
        }
    }
}

#[test]
fn constructor_alias_payload_elides_variable_binder_over_product() {
    let mut arena = SpsArena::default();
    let a = arena.admin.alloc_def(VarName::new("a"));
    let b = arena.admin.alloc_def(VarName::new("b"));
    let pair_def = arena.admin.alloc_def(VarName::new("pair"));
    let wrap_def = arena.admin.alloc_def(VarName::new("wrap"));
    let y_def = arena.admin.alloc_def(VarName::new("y"));
    let some_tag = CtorIdx { idx: 0, name: CtorName::new("+Some") };
    let none_tag = CtorIdx { idx: 1, name: CtorName::new("+None") };

    // let pair = (a, b) in let wrap = +Some(pair) in let • = • in case wrap | +None() -> • @ () | +Some(y) -> • @ y
    let none_s = StackVar.build(&mut arena, None);
    let none_v = Triv.build(&mut arena, None);
    let none_tail = SReturn { stack: none_s, value: none_v }.build(&mut arena, None);
    let none_inner = Triv.build(&mut arena, None);
    let none_pat = Ctor(none_tag, none_inner).build(&mut arena, None);

    let some_s = StackVar.build(&mut arena, None);
    let some_y = y_def.build(&mut arena, None);
    let some_tail = SReturn { stack: some_s, value: some_y }.build(&mut arena, None);
    let y_pat = y_def.build(&mut arena, None);
    let some_pat = Ctor(some_tag.clone(), y_pat).build(&mut arena, None);

    let scrut = wrap_def.build(&mut arena, None);
    let case = SCoprodMatch {
        scrut,
        arms: vec![
            Matcher { binder: none_pat, tail: none_tail },
            Matcher { binder: some_pat, tail: some_tail },
        ],
    }
    .build(&mut arena, None);
    let guard_s = StackVar.build(&mut arena, None);
    let guarded = Let { binder: StackVar, bindee: guard_s, tail: case }.build(&mut arena, None);

    let pair_use: ValueId = pair_def.build(&mut arena, None);
    let wrap_val: ValueId = Ctor(some_tag, pair_use).build(&mut arena, None);
    let wrap_pat: VPatId = wrap_def.build(&mut arena, None);
    let let_wrap =
        Let { binder: wrap_pat, bindee: wrap_val, tail: guarded }.build(&mut arena, None);

    let a_use: ValueId = a.build(&mut arena, None);
    let b_use: ValueId = b.build(&mut arena, None);
    let pair_val: ValueId = VCons::new(vec![a_use, b_use]).build(&mut arena, None);
    let pair_pat: VPatId = pair_def.build(&mut arena, None);
    let let_pair =
        Let { binder: pair_pat, bindee: pair_val, tail: let_wrap }.build(&mut arena, None);

    let b_pat = b.build(&mut arena, None);
    let s1 = StackVar.build(&mut arena, None);
    let arg_b =
        Let { binder: Cons(b_pat, StackVar), bindee: s1, tail: let_pair }.build(&mut arena, None);
    let a_pat = a.build(&mut arena, None);
    let s0 = StackVar.build(&mut arena, None);
    let root =
        Let { binder: Cons(a_pat, StackVar), bindee: s0, tail: arg_b }.build(&mut arena, None);

    let normalized = Fixture::normalize(&arena, root, SpsFragment::BranchJoin);
    let inner = &normalized.arena().inner;
    assert!(
        !inner.compus.iter().any(|(_, c)| matches!(c, Computation::CoprodMatch(_))),
        "known constructor wrapping a compound variable must elide CoprodMatch"
    );
    assert!(
        !inner.values.iter().any(|(_, v)| matches!(v, Value::Ctor(_))),
        "constructor wrapper allocation must be pruned"
    );
}
