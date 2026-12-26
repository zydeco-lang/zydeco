use super::*;
use crate::SpsFragment;

#[derive(Default)]
struct Fixture {
    arena: SpsLowArena,
}

impl Fixture {
    fn definition(&mut self, name: &str) -> DefId {
        self.arena.admin.alloc_def(name.into())
    }

    fn literal(&mut self, value: i64) -> ValueId {
        Literal::Integer(IntegerLiteral::Int64(value)).build(&mut self.arena, None)
    }

    fn chain(shared: bool, separator: bool) -> (SpsLowProgram, CompuId, ValueId, ValueId) {
        let mut fixture = Self::default();
        let sum = fixture.definition("sum");
        let product = fixture.definition("product");
        let maximum = fixture.literal(i64::MAX);
        let one = fixture.literal(1);
        let first = Primitive {
            operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Add),
            operands: [maximum, one],
        }
        .build(&mut fixture.arena, None);
        let sum_use = sum.build(&mut fixture.arena, None);
        let two = fixture.literal(2);
        let second = Primitive {
            operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Mul),
            operands: [sum_use, two],
        }
        .build(&mut fixture.arena, None);
        let mut stack = StackVar.build(&mut fixture.arena, None);
        if shared {
            let value: ValueId = sum.build(&mut fixture.arena, None);
            stack = Cons(value, stack).build(&mut fixture.arena, None);
        }
        let value: ValueId = product.build(&mut fixture.arena, None);
        let stack = Cons(value, stack).build(&mut fixture.arena, None);
        let tail = SHole(stack).build(&mut fixture.arena, None);
        let binder = product.build(&mut fixture.arena, None);
        let mut tail = LetValue { binder, bindee: second, tail }.build(&mut fixture.arena, None);
        if separator {
            let binder = Hole.build(&mut fixture.arena, None);
            let bindee = Triv.build(&mut fixture.arena, None);
            tail = LetValue { binder, bindee, tail }.build(&mut fixture.arena, None);
        }
        let binder = sum.build(&mut fixture.arena, None);
        let root = LetValue { binder, bindee: first, tail }.build(&mut fixture.arena, None);
        (
            SpsLowProgram::try_new(fixture.arena, root, SpsFragment::BranchJoin).unwrap(),
            root,
            first,
            second,
        )
    }
}

#[test]
fn scalar_actions_preserve_types_and_definition_ids() {
    use ScalarAction::{Arithmetic, Convert};
    use ScalarConversion::{BoxScalar, TagImmediate, UnboxScalar, UntagImmediate};
    use ScalarId as Id;
    let integers =
        IntegerType::VARIANTS.iter().map(|&ty| PrimitiveOp::Integer(ty, IntegerArithmetic::Sub));
    let floats = FloatType::VARIANTS.iter().map(|&ty| PrimitiveOp::Float(ty, FloatArithmetic::Sub));
    for operation in integers.chain(floats) {
        let ty = operation.scalar_type();
        let (decode, encode) = match ty {
            | ScalarType::Integer(IntegerType::Int64 | IntegerType::UInt64)
            | ScalarType::Float(FloatType::Float64) => (UnboxScalar(ty), BoxScalar(ty)),
            | _ => (UntagImmediate(ty), TagImmediate(ty)),
        };
        let mut arena = SpsLowArena::default();
        let literal = |n: i32| match ty {
            | ScalarType::Integer(int) => {
                Literal::Integer(IntegerLiteral::from_value(n.into(), int))
            }
            | ScalarType::Float(FloatType::Float32) => {
                Literal::Float(FloatLiteral::Float32((n as f32).to_bits()))
            }
            | ScalarType::Float(FloatType::Float64) => {
                Literal::Float(FloatLiteral::Float64(f64::from(n).to_bits()))
            }
        };
        let operands = [7, 3].map(|n| literal(n).build(&mut arena, None));
        let id: ValueId = Primitive { operation, operands }.build(&mut arena, None);
        let plans = ScalarPlans::unoptimized(&arena.inner);
        let call = plans.call(id);
        assert_eq!(call.program.evaluate(&[7, 3].map(literal)).unwrap(), literal(4));
        assert_eq!(call.inputs, operands);
        assert_eq!(
            call.actions().collect::<Vec<_>>(),
            [
                (Id(2), Convert { conversion: decode, source: Id(0) }),
                (Id(3), Convert { conversion: decode, source: Id(1) }),
                (Id(4), Arithmetic { operation, operands: [Id(2), Id(3)] }),
                (Id(5), Convert { conversion: encode, source: Id(4) }),
            ]
        );
        assert_eq!(call.program.region().result, Id(5));
    }
}

#[test]
fn fused_subtractions_preserve_operand_order_and_only_box_the_exit() {
    use ScalarAction::{Arithmetic, Convert};
    use ScalarConversion::{BoxScalar, UnboxScalar};
    use ScalarId as Id;

    let mut fixture = Fixture::default();
    let inputs = [37, 9, 5].map(|n| fixture.literal(n));
    let operation = PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Sub);
    let inner =
        Primitive { operation, operands: [inputs[1], inputs[2]] }.build(&mut fixture.arena, None);
    let outer =
        Primitive { operation, operands: [inputs[0], inner] }.build(&mut fixture.arena, None);
    let stack =
        Cons(outer, StackVar.build(&mut fixture.arena, None)).build(&mut fixture.arena, None);
    let root = SHole(stack).build(&mut fixture.arena, None);
    let program = SpsLowProgram::try_new(fixture.arena, root, SpsFragment::Duplicating).unwrap();

    let literal = |n| Literal::Integer(IntegerLiteral::Int64(n));
    let keep = ScalarPlans::new(&program, ScalarBoxing::Keep);
    assert_eq!(keep.call(inner).inputs, [inputs[1], inputs[2]]);
    assert_eq!(keep.call(outer).inputs, [inputs[0], inner]);
    let delta = keep.call(inner).program.evaluate(&[literal(9), literal(5)]).unwrap();
    let expected = keep.call(outer).program.evaluate(&[literal(37), delta]).unwrap();
    assert_eq!(expected, literal(33));

    let fused = ScalarPlans::new(&program, ScalarBoxing::Eliminate);
    let call = fused.call(outer);
    let ty = operation.scalar_type();
    assert_eq!(call.inputs, inputs);
    assert_eq!(
        call.actions().collect::<Vec<_>>(),
        [
            (Id(3), Convert { conversion: UnboxScalar(ty), source: Id(1) }),
            (Id(4), Convert { conversion: UnboxScalar(ty), source: Id(2) }),
            (Id(5), Arithmetic { operation, operands: [Id(3), Id(4)] }),
            (Id(6), Convert { conversion: UnboxScalar(ty), source: Id(0) }),
            (Id(7), Arithmetic { operation, operands: [Id(6), Id(5)] }),
            (Id(8), Convert { conversion: BoxScalar(ty), source: Id(7) }),
        ]
    );
    assert_eq!(call.program.region().result, Id(8));
    assert_eq!(call.program.evaluate(&[37, 9, 5].map(literal)).unwrap(), expected);
}

#[test]
fn adjacent_single_use_bindings_remove_one_box_and_preserve_wrapping() {
    let (program, first_binding, first, second) = Fixture::chain(false, false);
    let keep = ScalarPlans::new(&program, ScalarBoxing::Keep);
    let fused = ScalarPlans::new(&program, ScalarBoxing::Eliminate);
    assert!(!keep.elided(first_binding));
    assert_eq!(
        keep.call(first).program.allocation_count() + keep.call(second).program.allocation_count(),
        2
    );
    assert!(fused.elided(first_binding));
    let call = fused.call(second);
    assert_eq!(call.program.allocation_count(), 1);
    let inputs = call
        .inputs
        .iter()
        .map(|id| {
            let Value::Literal(literal) = &program.arena().inner.values[id] else {
                panic!("fused inputs are original literals")
            };
            literal.clone()
        })
        .collect::<Vec<_>>();
    assert_eq!(call.program.evaluate(&inputs).unwrap(), Literal::Integer(IntegerLiteral::Int64(0)));
}

#[test]
fn shared_bindings_and_intervening_constructions_keep_value_boundaries() {
    for (shared, separator) in [(true, false), (false, true)] {
        let (program, first_binding, _, second) = Fixture::chain(shared, separator);
        let plans = ScalarPlans::new(&program, ScalarBoxing::Eliminate);
        assert!(!plans.elided(first_binding));
        assert_eq!(plans.call(second).program.region().inputs.len(), 2);
    }
}

#[test]
fn long_chains_split_at_the_region_bound() {
    let mut fixture = Fixture::default();
    let definitions =
        (0..40).map(|index| fixture.definition(&format!("x{index}"))).collect::<Vec<_>>();
    let mut values = Vec::new();
    for (index, _) in definitions.iter().enumerate() {
        let left = if index == 0 {
            fixture.literal(0)
        } else {
            definitions[index - 1].build(&mut fixture.arena, None)
        };
        let right = fixture.literal(1);
        values.push(
            Primitive {
                operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Add),
                operands: [left, right],
            }
            .build(&mut fixture.arena, None),
        );
    }
    let result: ValueId = definitions[39].build(&mut fixture.arena, None);
    let ambient = StackVar.build(&mut fixture.arena, None);
    let stack = Cons(result, ambient).build(&mut fixture.arena, None);
    let mut root = SHole(stack).build(&mut fixture.arena, None);
    for (&definition, &bindee) in definitions.iter().zip(&values).rev() {
        let binder = definition.build(&mut fixture.arena, None);
        root = LetValue { binder, bindee, tail: root }.build(&mut fixture.arena, None);
    }
    let program = SpsLowProgram::try_new(fixture.arena, root, SpsFragment::BranchJoin).unwrap();
    let plans = ScalarPlans::new(&program, ScalarBoxing::Eliminate);
    assert_eq!(plans.elided.len(), 38);
    for (value, operations) in [(values[31], 32), (values[39], 8)] {
        let region = &plans.call(value).program;
        assert_eq!(region.allocation_count(), 1);
        assert_eq!(
            region
                .region()
                .steps
                .iter()
                .filter(|step| matches!(step, ScalarStep::Arithmetic { .. }))
                .count(),
            operations
        );
    }
}

#[test]
fn multi_use_binding_in_chain_fuses_with_one_box() {
    // let y = 7 + 1 in let z = y * y in _ ! z
    let mut fixture = Fixture::default();
    let y = fixture.definition("y");
    let z = fixture.definition("z");
    let seven = fixture.literal(7);
    let one = fixture.literal(1);
    let first = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Add),
        operands: [seven, one],
    }
    .build(&mut fixture.arena, None);
    let y_use_left = y.build(&mut fixture.arena, None);
    let y_use_right = y.build(&mut fixture.arena, None);
    let second = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Mul),
        operands: [y_use_left, y_use_right],
    }
    .build(&mut fixture.arena, None);
    let z_use: ValueId = z.build(&mut fixture.arena, None);
    let ambient = StackVar.build(&mut fixture.arena, None);
    let stack = Cons(z_use, ambient).build(&mut fixture.arena, None);
    let hole = SHole(stack).build(&mut fixture.arena, None);
    let z_binder = z.build(&mut fixture.arena, None);
    let inner =
        LetValue { binder: z_binder, bindee: second, tail: hole }.build(&mut fixture.arena, None);
    let y_binder = y.build(&mut fixture.arena, None);
    let root =
        LetValue { binder: y_binder, bindee: first, tail: inner }.build(&mut fixture.arena, None);
    let program = SpsLowProgram::try_new(fixture.arena, root, SpsFragment::BranchJoin).unwrap();
    let plans = ScalarPlans::new(&program, ScalarBoxing::Eliminate);
    assert!(plans.elided(root));
    let call = plans.call(second);
    assert_eq!(call.program.allocation_count(), 1);
    let inputs = call
        .inputs
        .iter()
        .map(|id| {
            let Value::Literal(literal) = &program.arena().inner.values[id] else { unreachable!() };
            literal.clone()
        })
        .collect::<Vec<_>>();
    assert_eq!(
        call.program.evaluate(&inputs).unwrap(),
        Literal::Integer(IntegerLiteral::Int64(64))
    );
}

#[test]
fn multi_use_transitive_chain_elides_all_intermediate_boxes() {
    // let y = 3 + 1 in let t = y + 2 in let r = t * y in _ ! r
    let mut fixture = Fixture::default();
    let y = fixture.definition("y");
    let t = fixture.definition("t");
    let r = fixture.definition("r");
    let three = fixture.literal(3);
    let one = fixture.literal(1);
    let e1 = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Add),
        operands: [three, one],
    }
    .build(&mut fixture.arena, None);
    let y_u1 = y.build(&mut fixture.arena, None);
    let two = fixture.literal(2);
    let e2 = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Add),
        operands: [y_u1, two],
    }
    .build(&mut fixture.arena, None);
    let t_u1 = t.build(&mut fixture.arena, None);
    let y_u2 = y.build(&mut fixture.arena, None);
    let e3 = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Mul),
        operands: [t_u1, y_u2],
    }
    .build(&mut fixture.arena, None);
    let r_u: ValueId = r.build(&mut fixture.arena, None);
    let ambient = StackVar.build(&mut fixture.arena, None);
    let stack = Cons(r_u, ambient).build(&mut fixture.arena, None);
    let hole = SHole(stack).build(&mut fixture.arena, None);
    let r_pat = r.build(&mut fixture.arena, None);
    let c3 = LetValue { binder: r_pat, bindee: e3, tail: hole }.build(&mut fixture.arena, None);
    let t_pat = t.build(&mut fixture.arena, None);
    let c2 = LetValue { binder: t_pat, bindee: e2, tail: c3 }.build(&mut fixture.arena, None);
    let y_pat = y.build(&mut fixture.arena, None);
    let root = LetValue { binder: y_pat, bindee: e1, tail: c2 }.build(&mut fixture.arena, None);
    let program = SpsLowProgram::try_new(fixture.arena, root, SpsFragment::BranchJoin).unwrap();
    let plans = ScalarPlans::new(&program, ScalarBoxing::Eliminate);
    assert!(plans.elided(root));
    assert!(plans.elided(c2));
    assert_eq!(plans.call(e3).program.allocation_count(), 1);
}

#[test]
fn escaping_multi_use_binding_rolls_back_without_eliding() {
    // let y = 7 + 1 in let z = y * y in _ ! (y, z)
    let mut fixture = Fixture::default();
    let y = fixture.definition("y");
    let z = fixture.definition("z");
    let seven = fixture.literal(7);
    let one = fixture.literal(1);
    let first = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Add),
        operands: [seven, one],
    }
    .build(&mut fixture.arena, None);
    let y1 = y.build(&mut fixture.arena, None);
    let y2 = y.build(&mut fixture.arena, None);
    let second = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Mul),
        operands: [y1, y2],
    }
    .build(&mut fixture.arena, None);
    let y3: ValueId = y.build(&mut fixture.arena, None);
    let z1: ValueId = z.build(&mut fixture.arena, None);
    let pair = VCons::new(vec![y3, z1]).build(&mut fixture.arena, None);
    let ambient = StackVar.build(&mut fixture.arena, None);
    let stack = Cons(pair, ambient).build(&mut fixture.arena, None);
    let hole = SHole(stack).build(&mut fixture.arena, None);
    let z_pat = z.build(&mut fixture.arena, None);
    let inner =
        LetValue { binder: z_pat, bindee: second, tail: hole }.build(&mut fixture.arena, None);
    let y_pat = y.build(&mut fixture.arena, None);
    let root =
        LetValue { binder: y_pat, bindee: first, tail: inner }.build(&mut fixture.arena, None);
    let program = SpsLowProgram::try_new(fixture.arena, root, SpsFragment::BranchJoin).unwrap();
    let plans = ScalarPlans::new(&program, ScalarBoxing::Eliminate);
    assert!(!plans.elided(root));
}

impl Fixture {
    // Load x, bind y = x + 1 and z = y + 2, store z, then install a continuation
    // whose body either reads y or ignores it.
    fn continuation_after_store(capture: bool) -> SpsLowProgram {
        use crate::{FragmentProgram, SpsLowConverter, high::syntax as high};
        use zydeco_foundation::pass::CompilerPass;

        let mut arena = high::SpsArena::default();
        let [addr, x, y, z] = [(); 4].map(|()| arena.admin.fresh_def());
        let mut resumed = StackVar.build(&mut arena, None);
        if capture {
            let saved: high::ValueId = y.build(&mut arena, None);
            resumed = Cons(saved, resumed).build(&mut arena, None);
        }
        let body = SHole(resumed).build(&mut arena, None);
        let binder = Hole.build(&mut arena, None);
        let stack = high::Kont { binder, body }.build(&mut arena, None);
        let next = SHole(stack).build(&mut arena, None);
        let scalar = high::memory::MemoryScalar::Integer(IntegerType::Int64);
        let address = addr.build(&mut arena, None);
        let value = z.build(&mut arena, None);
        let mut tail =
            high::MemoryStep::Store { scalar, address, value, next }.build(&mut arena, None);
        for (def, input, n) in [(z, y, 2), (y, x, 1)] {
            let operation = PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Add);
            let operands = [
                input.build(&mut arena, None),
                Literal::Integer(IntegerLiteral::Int64(n)).build(&mut arena, None),
            ];
            let bindee = high::Primitive { operation, operands }.build(&mut arena, None);
            let binder = def.build(&mut arena, None);
            tail = high::LetValue { binder, bindee, tail }.build(&mut arena, None);
        }
        let address = addr.build(&mut arena, None);
        let result = x.build(&mut arena, None);
        let tail =
            high::MemoryStep::Load { scalar, address, result, next: tail }.build(&mut arena, None);
        let binder = Cons(addr.build(&mut arena, None), StackVar);
        let bindee = StackVar.build(&mut arena, None);
        let root = high::LetArg { binder, bindee, tail }.build(&mut arena, None);
        let input =
            FragmentProgram::try_new(high::SpsProgram::new(arena, root), SpsFragment::BranchJoin)
                .unwrap();
        SpsLowConverter.run_infallible(input)
    }
}

#[test]
fn continuation_captures_count_once_and_keep_escaping_scalars_live() {
    for capture in [false, true] {
        let program = Fixture::continuation_after_store(capture);
        let inner = &program.arena().inner;
        let Computation::LetArg(arg) = &inner.compus[program.root()] else { unreachable!() };
        let Computation::Memory(MemoryStep::Load { next, .. }) = inner.compus[arg.tail] else {
            unreachable!()
        };
        let plans = ScalarPlans::new(&program, ScalarBoxing::Eliminate);
        assert_eq!(plans.elided(next), !capture);
        assert_eq!(plans.memory(arg.tail).is_some(), !capture);

        let Computation::LetValue(sum) = &inner.compus[next] else { unreachable!() };
        let ValuePattern::Var(source) = inner.vpats[sum.binder] else { unreachable!() };
        let uses = ScalarPlans::variable_uses(inner);
        assert_eq!(uses[source], if capture { 2 } else { 1 });
        if capture {
            let binding = inner
                .values
                .iter()
                .find_map(|(_, value)| {
                    let Value::Ext(ValueExt::Block(block)) = value else { return None };
                    let ValuePattern::Var(binding) = inner.vpats[block.entry.environment()] else {
                        return None;
                    };
                    Some(binding)
                })
                .expect("continuation must bind its saved scalar");
            assert_eq!(uses[binding], 1);
        }
    }
}

#[test]
fn multi_use_memory_kernel_fuses_load_square_store_without_boxing() {
    let mut fixture = Fixture::default();
    let addr = fixture.definition("addr");
    let x = fixture.definition("x");
    let load_addr = addr.build(&mut fixture.arena, None);
    let store_addr = addr.build(&mut fixture.arena, None);
    let x1 = x.build(&mut fixture.arena, None);
    let x2 = x.build(&mut fixture.arena, None);
    let squared = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Mul),
        operands: [x1, x2],
    }
    .build(&mut fixture.arena, None);
    let ambient = StackVar.build(&mut fixture.arena, None);
    let done = SHole(ambient).build(&mut fixture.arena, None);
    let store = MemoryStep::Store {
        scalar: crate::syntax::memory::MemoryScalar::Integer(IntegerType::Int64),
        address: store_addr,
        value: squared,
        next: done,
    }
    .build(&mut fixture.arena, None);
    let x_pat = x.build(&mut fixture.arena, None);
    let load = MemoryStep::Load {
        scalar: crate::syntax::memory::MemoryScalar::Integer(IntegerType::Int64),
        address: load_addr,
        result: x_pat,
        next: store,
    }
    .build(&mut fixture.arena, None);
    let addr_pat = addr.build(&mut fixture.arena, None);
    let addr_stack = StackVar.build(&mut fixture.arena, None);
    let root = LetArg { binder: Cons(addr_pat, StackVar), bindee: addr_stack, tail: load }
        .build(&mut fixture.arena, None);
    let program = SpsLowProgram::try_new(fixture.arena, root, SpsFragment::BranchJoin).unwrap();
    let plans = ScalarPlans::new(&program, ScalarBoxing::Eliminate);
    assert!(plans.memory(load).is_some());
}

#[test]
fn multi_load_memory_kernel_fuses_two_loads_and_rejects_trapping_div_before_second_load() {
    for trapping_between in [false, true] {
        let mut fixture = Fixture::default();
        let addr0 = fixture.definition("addr0");
        let addr1 = fixture.definition("addr1");
        let x0 = fixture.definition("x0");
        let mid = fixture.definition("mid");
        let x1 = fixture.definition("x1");
        let load_addr0 = addr0.build(&mut fixture.arena, None);
        let load_addr1 = addr1.build(&mut fixture.arena, None);
        let store_addr = addr0.build(&mut fixture.arena, None);
        let x0_use = x0.build(&mut fixture.arena, None);
        let two = fixture.literal(2);
        let mid_expr = Primitive {
            operation: PrimitiveOp::Integer(
                IntegerType::Int64,
                if trapping_between { IntegerArithmetic::Div } else { IntegerArithmetic::Mul },
            ),
            operands: [x0_use, two],
        }
        .build(&mut fixture.arena, None);
        let mid_use = mid.build(&mut fixture.arena, None);
        let x1_use = x1.build(&mut fixture.arena, None);
        let sum = Primitive {
            operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Add),
            operands: [mid_use, x1_use],
        }
        .build(&mut fixture.arena, None);
        let ambient = StackVar.build(&mut fixture.arena, None);
        let done = SHole(ambient).build(&mut fixture.arena, None);
        let store = MemoryStep::Store {
            scalar: crate::syntax::memory::MemoryScalar::Integer(IntegerType::Int64),
            address: store_addr,
            value: sum,
            next: done,
        }
        .build(&mut fixture.arena, None);
        let x1_pat = x1.build(&mut fixture.arena, None);
        let load1 = MemoryStep::Load {
            scalar: crate::syntax::memory::MemoryScalar::Integer(IntegerType::Int64),
            address: load_addr1,
            result: x1_pat,
            next: store,
        }
        .build(&mut fixture.arena, None);
        let mid_pat = mid.build(&mut fixture.arena, None);
        let let_mid = LetValue { binder: mid_pat, bindee: mid_expr, tail: load1 }
            .build(&mut fixture.arena, None);
        let x0_pat = x0.build(&mut fixture.arena, None);
        let load0 = MemoryStep::Load {
            scalar: crate::syntax::memory::MemoryScalar::Integer(IntegerType::Int64),
            address: load_addr0,
            result: x0_pat,
            next: let_mid,
        }
        .build(&mut fixture.arena, None);
        let addr1_pat = addr1.build(&mut fixture.arena, None);
        let stack1 = StackVar.build(&mut fixture.arena, None);
        let arg1 = LetArg { binder: Cons(addr1_pat, StackVar), bindee: stack1, tail: load0 }
            .build(&mut fixture.arena, None);
        let addr0_pat = addr0.build(&mut fixture.arena, None);
        let stack0 = StackVar.build(&mut fixture.arena, None);
        let root = LetArg { binder: Cons(addr0_pat, StackVar), bindee: stack0, tail: arg1 }
            .build(&mut fixture.arena, None);
        let program = SpsLowProgram::try_new(fixture.arena, root, SpsFragment::BranchJoin).unwrap();
        let plans = ScalarPlans::new(&program, ScalarBoxing::Eliminate);
        if trapping_between {
            // Cannot hoist load1 across a potentially trapping Div; load1 alone still fuses.
            assert!(plans.memory(load0).is_none());
            let inner = plans.memory(load1).expect("inner load still forms single-load kernel");
            assert_eq!(inner.load_addresses.len(), 1);
        } else {
            // Both loads fuse into one non-overlapping two-load kernel.
            let fused = plans.memory(load0).expect("outer load absorbs inner load");
            assert_eq!(fused.load_addresses.len(), 2);
            assert!(plans.memory(load1).is_none(), "absorbed inner load must not register");
            assert_eq!(
                fused
                    .kernel
                    .evaluate(&[
                        Literal::Integer(IntegerLiteral::Int64(10)),
                        Literal::Integer(IntegerLiteral::Int64(7)),
                    ])
                    .unwrap(),
                Literal::Integer(IntegerLiteral::Int64(27))
            );
        }
    }
}
