use super::*;

#[derive(Default)]
struct Fixture {
    arena: SpsLowArena,
}

impl Fixture {
    fn abort(&mut self) -> CompuId {
        SHole(StackVar.build(&mut self.arena, None)).build(&mut self.arena, None)
    }

    fn bind(&mut self, binder: VPatId, bindee: ValueId, tail: CompuId) -> CompuId {
        LetValue { binder, bindee, tail }.build(&mut self.arena, None)
    }

    fn ignore(&mut self, bindee: ValueId, tail: CompuId) -> CompuId {
        let binder = Hole.build(&mut self.arena, None);
        self.bind(binder, bindee, tail)
    }

    fn call(&mut self, target: ValueId) -> CompuId {
        let argument = EntryArgument::Closure { environment: Triv.build(&mut self.arena, None) };
        let stack = StackVar.build(&mut self.arena, None);
        Jump { target, argument, stack }.build(&mut self.arena, None)
    }

    fn recursive_closure(&mut self, label: DefId) -> ValueId {
        let target = label.build(&mut self.arena, None);
        let body = self.call(target);
        let entry = EntryParameters::Closure { environment: Hole.build(&mut self.arena, None) };
        Block { label, entry, body }.build(&mut self.arena, None)
    }

    fn check(self, root: CompuId, expected: Result<(), SpsLowValidationError>) {
        let fragment = SpsFragment::Duplicating;
        let program = SpsLowProgram { arena: FrozenArena::new(self.arena), root, fragment };
        assert_eq!(program.validate(), expected);
        let (arena, root) = program.into_parts();
        assert_eq!(SpsLowProgram::try_new(arena, root, fragment).map(drop), expected);
    }
}

#[test]
fn local_label_cannot_hide_a_pair_live_across_allocation() {
    for collide in [false, true] {
        let mut f = Fixture::default();
        let a = &mut f.arena;
        let [x, local] = std::array::from_fn(|_| a.admin.fresh_def());
        let label = if collide { x } else { local };
        let binder = x.build(a, None);
        let mut sevens = || [7, 7].map(|n| Literal::Integer(IntegerLiteral::Int(n)).build(a, None));
        let operands = sevens();
        let pair = VCons::new(sevens().into()).build(a, None);
        let use_pair = VCons::new(vec![x.build(a, None), Triv.build(a, None)]).build(a, None);
        let wide = Literal::Integer(IntegerLiteral::Int64(88)).build(a, None);
        let when_false = JumpLabel { label, stack: StackVar.build(a, None) }.build(a, None);
        let end = f.abort();
        let tail = f.ignore(use_pair, end);
        let when_true = f.ignore(wide, tail);
        let operation = ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq);
        let tail =
            CompareBranch { operation, operands, when_true, when_false }.build(&mut f.arena, None);
        let body = f.abort();
        let tail = LetLabel { label, kind: LabelKind::Local, recursive: false, body, tail }
            .build(&mut f.arena, None);
        let root = f.bind(binder, pair, tail);
        let error = SpsLowValidationError::LabelValueConflict { label, pattern: binder };
        f.check(root, if collide { Err(error) } else { Ok(()) });
    }
}

#[test]
fn closure_alias_cannot_resolve_to_a_continuation_label() {
    for collide in [false, true] {
        let mut f = Fixture::default();
        let [closure, label, alias] = std::array::from_fn(|_| f.arena.admin.fresh_def());
        let alias = if collide { label } else { alias };
        let entry = EntryParameters::Continuation {
            environment: Hole.build(&mut f.arena, None),
            result: Hole.build(&mut f.arena, None),
        };
        let body = f.abort();
        let continuation = Block { label, entry, body }.build(&mut f.arena, None);
        let code = f.recursive_closure(closure);
        let binder = alias.build(&mut f.arena, None);
        let target = alias.build(&mut f.arena, None);
        let tail = f.call(target);
        let tail = f.bind(binder, code, tail);
        let root = f.ignore(continuation, tail);
        let error = SpsLowValidationError::LabelValueConflict { label, pattern: binder };
        f.check(root, if collide { Err(error) } else { Ok(()) });
    }
}

#[test]
fn detached_closed_label_cannot_replace_a_block_case() {
    for collide in [false, true] {
        let mut f = Fixture::default();
        let [block, closed] = std::array::from_fn(|_| f.arena.admin.fresh_def());
        let target = f.recursive_closure(block);
        let label = if collide { block } else { closed };
        let body = f.abort();
        let tail = f.abort();
        let _: CompuId = LetLabel { label, kind: LabelKind::Closed, recursive: false, body, tail }
            .build(&mut f.arena, None);
        let root = f.call(target);
        let error = SpsLowValidationError::DuplicateLabel { label };
        f.check(root, if collide { Err(error) } else { Ok(()) });
    }
}
