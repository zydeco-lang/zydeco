use super::{ModuleEmitter, ModulePlan, NativeEntry, NativeTarget, lower};
use cranelift_codegen::ir::{
    BlockArg, ExternalName, Function, Inst, InstBuilder, InstructionData, Value as Word, types,
};
use cranelift_frontend::FunctionBuilderContext;
use cranelift_module::Module;
use std::collections::HashMap;
use zydeco_machine::clif::{ALLOC_KIND_OPAQUE, VMCTX_SPS_SP};
use zydeco_stackir::{
    SpsFragment, SpsLowProgram,
    low::{RepresentationStrategy, syntax::*},
};

// let x = (7, 8); let (Pair payload, y) = (Pair (7, 8), 88:Int64); use (x, payload, y).
// Boxing 88 must protect both x and the constructor temporary. Reification later
// needs x and the still-unbound sibling y, even when the outer pair was unboxed.
fn program() -> SpsLowProgram {
    let mut arena = SpsLowArena::default();
    let [x, payload, y] = std::array::from_fn(|_| arena.admin.fresh_def());
    let ctor = CtorIdx { idx: 0, name: "Pair".into() };
    let pair = |arena: &mut SpsLowArena| -> ValueId {
        let fields = [7, 8].map(|n| Literal::Integer(IntegerLiteral::Int(n)).build(arena, None));
        VCons::new(fields.into()).build(arena, None)
    };

    let tail = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
    let fields: [ValueId; 3] = [x, payload, y].map(|d| d.build(&mut arena, None));
    let bindee = VCons::new(fields.into()).build(&mut arena, None);
    let binder = Hole.build(&mut arena, None);
    let tail = LetValue { binder, bindee, tail }.build(&mut arena, None);

    let first: VPatId = Ctor(ctor.clone(), payload.build(&mut arena, None)).build(&mut arena, None);
    let binder = VCons::new(vec![first, y.build(&mut arena, None)]).build(&mut arena, None);
    let first: ValueId = Ctor(ctor, pair(&mut arena)).build(&mut arena, None);
    let second = Literal::Integer(IntegerLiteral::Int64(88)).build(&mut arena, None);
    let bindee = VCons::new(vec![first, second]).build(&mut arena, None);
    let tail = LetValue { binder, bindee, tail }.build(&mut arena, None);

    let binder = x.build(&mut arena, None);
    let bindee = pair(&mut arena);
    let root = LetValue { binder, bindee, tail }.build(&mut arena, None);
    SpsLowProgram::try_new(arena, root, SpsFragment::Duplicating).unwrap()
}

#[derive(Clone)]
struct Lowered {
    func: Function,
    allocs: Vec<Inst>,
    reify: Inst,
}

impl Lowered {
    fn new(program: &SpsLowProgram, strategy: RepresentationStrategy) -> Self {
        let plan = ModulePlan::new(program, strategy).unwrap();
        let mut emitter =
            ModuleEmitter::new(NativeTarget::host().unwrap(), &NativeEntry::Process, plan).unwrap();
        let mut ctx = emitter.module.make_context();
        ctx.func.signature = emitter.symbols.case_sigs[0].clone();
        lower::emit_case(
            &emitter.plan,
            &mut emitter.symbols,
            &mut emitter.module,
            &mut ctx.func,
            &mut FunctionBuilderContext::new(),
            emitter.plan.cases[0],
        )
        .unwrap();
        let mut func = ctx.func;
        func.dfg.resolve_all_aliases();
        let calls = |id: cranelift_module::FuncId| {
            func.layout
                .blocks()
                .flat_map(|b| func.layout.block_insts(b))
                .filter(|&i| {
                    let InstructionData::Call { func_ref, .. } = func.dfg.insts[i] else {
                        return false;
                    };
                    let ExternalName::User(name) = func.dfg.ext_funcs[func_ref].name else {
                        return false;
                    };
                    func.params.user_named_funcs()[name].index == id.as_u32()
                })
                .collect::<Vec<_>>()
        };
        let allocs = calls(emitter.symbols.alloc_slow);
        let [reify] = calls(emitter.symbols.reify_ctor_payload)[..] else {
            panic!("expected one reification")
        };
        Self { func, allocs, reify }
    }

    fn constant(&self, word: Word) -> i64 {
        let dfg = &self.func.dfg;
        let InstructionData::UnaryImm { imm, .. } = dfg.insts[dfg.value_def(word).inst().unwrap()]
        else {
            panic!("expected constant {word}")
        };
        imm.bits()
    }

    // Follow each required SSA value through the published slice and the post-call
    // loads into the merge block. Never consult CaseLiveness or live_root_variables.
    fn check(&self, call: Inst, required: &[Word]) -> Result<&[Word], RootError> {
        let f = &self.func;
        let dfg = &f.dfg;
        let &[vmctx, .., ptr, len] = dfg.inst_args(call) else { unreachable!() };
        let len = self.constant(len);
        let InstructionData::StackAddr { stack_slot, offset, .. } =
            dfg.insts[dfg.value_def(ptr).inst().unwrap()]
        else {
            panic!("expected a stack root frame")
        };
        assert_eq!(i32::from(offset), 0);
        assert!(len * 8 <= i64::from(f.sized_stack_slots[stack_slot].size));
        let block = f.layout.inst_block(call).unwrap();
        let mut insts = f.layout.block_insts(block);
        let mut stores = HashMap::new();
        for i in insts.by_ref().take_while(|&i| i != call) {
            if let InstructionData::Store { args: [word, base], offset, .. } = dfg.insts[i] {
                stores.insert((base, i32::from(offset)), word);
            }
        }
        let entry = dfg.block_params(f.layout.entry_block().unwrap());
        assert_eq!(vmctx, entry[0]);
        assert_eq!(stores[&(vmctx, VMCTX_SPS_SP)], entry[1]);
        let InstructionData::Jump { destination, .. } =
            dfg.insts[f.layout.last_inst(block).unwrap()]
        else {
            panic!("missing merge")
        };
        let mut passed = destination.args(&dfg.value_lists);
        assert_eq!(passed.next().unwrap().as_value(), Some(dfg.first_result(call)));
        for (slot, &word) in required.iter().enumerate() {
            let offset = (slot * 8) as i32;
            if slot as i64 >= len || stores.get(&(ptr, offset)) != Some(&word) {
                return Err(RootError::Missing(call, slot));
            }
            let reload = insts.by_ref().find_map(|i| match dfg.insts[i] {
                | InstructionData::Load { arg, offset: off, .. }
                    if arg == ptr && i32::from(off) == offset =>
                {
                    Some(dfg.first_result(i))
                }
                | _ => None,
            });
            if reload.is_none() || reload != passed.next().and_then(|arg| arg.as_value()) {
                return Err(RootError::Stale(call, slot));
            }
        }
        let params = dfg.block_params(destination.block(&dfg.value_lists));
        assert_eq!(params.len() as i64, 1 + len);
        Ok(params)
    }

    fn boxing_index(&self) -> usize {
        self.allocs
            .iter()
            .position(|&call| {
                self.constant(self.func.dfg.inst_args(call)[2]) == ALLOC_KIND_OPAQUE as i64
            })
            .unwrap()
    }

    fn verify(&self) -> Result<(), RootError> {
        let boxing = self.boxing_index();
        let mut x = self.check(self.allocs[0], &[])?[0];
        let (&constructor, earlier) = self.allocs[1..boxing].split_last().unwrap();
        for &call in earlier {
            x = self.check(call, &[x])?[1];
        }
        let &[ctor, x, ..] = self.check(constructor, &[x])? else { unreachable!() };
        let &[y, x, ctor] = self.check(self.allocs[boxing], &[x, ctor])? else {
            panic!("expected binding and temporary")
        };
        let (x, ctor, y) = match &self.allocs[boxing + 1..] {
            | [_] => (x, ctor, y),
            | [outer, _] => {
                // Boxed products store both relocated fields and then load them to bind the pattern.
                let merged = self.check(*outer, &[x, ctor, y])?;
                let fields = self.product(merged[0], &merged[2..]);
                (merged[1], fields[0], fields[1])
            }
            | _ => panic!("expected optional outer product and final use"),
        };
        assert_eq!(self.func.dfg.inst_args(self.reify)[1], ctor);
        let &[payload, x, _, y] = self.check(self.reify, &[x, ctor, y])? else {
            panic!("expected binding and both fields")
        };
        let result = self.check(*self.allocs.last().unwrap(), &[x, payload, y, x, payload, y])?;
        self.product(result[0], &result[4..]);
        Ok(())
    }

    // Verify the product is initialized from merge parameters. Return the fields
    // loaded by a following destructuring pattern, if present.
    fn product(&self, ptr: Word, fields: &[Word]) -> Vec<Word> {
        let dfg = &self.func.dfg;
        let block = dfg.value_def(ptr).unwrap_block();
        let mut stores = Vec::new();
        let mut loads = Vec::new();
        for i in self.func.layout.block_insts(block) {
            match dfg.insts[i] {
                | InstructionData::Store { args: [word, base], offset, .. } if base == ptr => {
                    assert_eq!(i32::from(offset), (stores.len() * 8) as i32);
                    stores.push(word);
                }
                | InstructionData::Load { arg, offset, .. } if arg == ptr => {
                    assert_eq!(i32::from(offset), (loads.len() * 8) as i32);
                    loads.push(dfg.first_result(i));
                }
                | _ => {}
            }
        }
        assert_eq!(stores, fields);
        loads
    }
}

#[derive(Debug, Eq, PartialEq)]
enum RootError {
    Missing(Inst, usize),
    Stale(Inst, usize),
}

#[test]
fn managed_roots_across_allocation_and_reification() {
    let program = program();
    for &strategy in RepresentationStrategy::ALL {
        let lowered = Lowered::new(&program, strategy);
        assert_eq!(lowered.verify(), Ok(()), "{strategy}");

        // Corrupt only copies of pre-codegen CLIF. The last root at each call is a
        // temporary, and the first is x. Neither copy reaches the runtime.
        for (call, last) in [(lowered.allocs[lowered.boxing_index()], 1), (lowered.reify, 2)] {
            let mut short = lowered.clone();
            let dfg = &short.func.dfg;
            let len = dfg.value_def(*dfg.inst_args(call).last().unwrap()).inst().unwrap();
            short.func.replace(len).iconst(types::I64, last as i64);
            assert_eq!(short.verify(), Err(RootError::Missing(call, last)), "{strategy}");

            let mut stale = lowered.clone();
            let layout = &lowered.func.layout;
            let block = layout.inst_block(call).unwrap();
            let dfg = &mut stale.func.dfg;
            let &[.., roots, _] = dfg.inst_args(call) else { unreachable!() };
            let old_x = layout
                .block_insts(block)
                .find_map(|i| match dfg.insts[i] {
                    | InstructionData::Store { args: [word, base], offset, .. }
                        if base == roots && i32::from(offset) == 0 =>
                    {
                        Some(word)
                    }
                    | _ => None,
                })
                .expect("spill of x into the first root slot");
            let jump = layout.last_inst(block).unwrap();
            let InstructionData::Jump { destination, .. } = &mut dfg.insts[jump] else {
                unreachable!()
            };
            let reload = destination.args(&dfg.value_lists).nth(1).unwrap();
            destination.update_args(&mut dfg.value_lists, |arg| {
                if arg == reload { BlockArg::Value(old_x) } else { arg }
            });
            assert_eq!(stale.verify(), Err(RootError::Stale(call, 0)), "{strategy}");
        }
    }
}
