use super::*;
use crate::SpsFragment;

struct Fixture {
    arena: SpsArena,
}

/// Reachable computations by the forms that localization changes.
#[derive(Debug, Default, PartialEq)]
struct Forms {
    procedures: usize,
    recursive_procedures: usize,
    calls: usize,
    forces: usize,
    fixes: usize,
}

impl Visitor<Sps> for Forms {
    fn enter(&mut self, node: Node<'_>, _: Edge, _: Occurrence) {
        match node {
            | Node::Computation(_, Computation::Ext(CompuExt::LetProc(proc_node))) => {
                self.procedures += 1;
                if proc_node.recursive {
                    self.recursive_procedures += 1;
                }
            }
            | Node::Computation(_, Computation::Ext(CompuExt::CallProc(_))) => self.calls += 1,
            | Node::Computation(_, Computation::Ext(CompuExt::Force(_))) => self.forces += 1,
            | Node::Computation(_, Computation::Ext(CompuExt::Fix(_))) => self.fixes += 1,
            | _ => {}
        }
    }
}

impl Fixture {
    fn new() -> Self {
        Self { arena: SpsArena::default() }
    }

    fn def(&mut self) -> DefId {
        self.arena.admin.fresh_def()
    }

    fn ambient(&mut self) -> StackId {
        StackVar.build(&mut self.arena, None)
    }

    fn returns(&mut self, value: ValueId) -> CompuId {
        let stack = self.ambient();
        SReturn { stack, value }.build(&mut self.arena, None)
    }

    fn returns_unit(&mut self) -> CompuId {
        let value = Triv.build(&mut self.arena, None);
        self.returns(value)
    }

    fn closure(&mut self, body: CompuId) -> ValueId {
        Closure { stack: StackVar, body }.build(&mut self.arena, None)
    }

    fn var(&mut self, def: DefId) -> ValueId {
        def.build(&mut self.arena, None)
    }

    /// `let x = value in tail`
    fn bind(&mut self, x: DefId, value: ValueId, tail: CompuId) -> CompuId {
        let binder: VPatId = x.build(&mut self.arena, None);
        Let { binder, bindee: value, tail }.build(&mut self.arena, None)
    }

    /// `x ! stack`
    fn call(&mut self, x: DefId, stack: StackId) -> CompuId {
        let thunk = self.var(x);
        SForce { thunk, stack }.build(&mut self.arena, None)
    }

    fn kont(&mut self, body: CompuId) -> StackId {
        let binder: VPatId = Triv.build(&mut self.arena, None);
        Kont { binder, body }.build(&mut self.arena, None)
    }

    /// `let x = { • -> • @ () } in` the computation that `tail` builds.
    fn unit_procedure(&mut self, tail: impl FnOnce(&mut Self, DefId) -> CompuId) -> CompuId {
        let x = self.def();
        let body = self.returns_unit();
        let closure = self.closure(body);
        let tail = tail(self, x);
        self.bind(x, closure, tail)
    }

    fn localize(self, root: CompuId, fragment: SpsFragment) -> Forms {
        let program =
            FragmentProgram::try_new(SpsProgram::new(self.arena, root), fragment).unwrap();
        let program = Localizer.run(program).unwrap().into_program();
        let mut forms = Forms::default();
        Traversal { arena: &program.arena().inner }.run(program.root().into(), &mut forms);
        forms
    }
}

#[test]
fn a_closure_that_is_only_called_becomes_a_procedure() {
    let mut fixture = Fixture::new();
    let root = fixture.unit_procedure(|fixture, x| {
        let ambient = fixture.ambient();
        let resumed = fixture.call(x, ambient);
        let kont = fixture.kont(resumed);
        fixture.call(x, kont)
    });
    let forms = fixture.localize(root, SpsFragment::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 1, recursive_procedures: 0, calls: 2, forces: 0, fixes: 0 }
    );
}

#[test]
fn a_closure_that_escapes_or_is_never_called_stays_bound() {
    let mut fixture = Fixture::new();
    let root = fixture.unit_procedure(|fixture, x| {
        let value = fixture.var(x);
        let returned = fixture.returns(value);
        let kont = fixture.kont(returned);
        fixture.call(x, kont)
    });
    let forms = fixture.localize(root, SpsFragment::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 0, recursive_procedures: 0, calls: 0, forces: 1, fixes: 0 }
    );

    let mut fixture = Fixture::new();
    let root = fixture.unit_procedure(|fixture, _| fixture.returns_unit());
    let forms = fixture.localize(root, SpsFragment::BranchJoin);
    assert_eq!(forms, Forms::default());
}

#[test]
fn nothing_is_said_about_a_closure_that_nothing_uses() {
    let mut fixture = Fixture::new();
    let root = fixture.unit_procedure(|fixture, _| fixture.returns_unit());
    let program = SpsProgram::new(fixture.arena, root);
    let program = FragmentProgram::try_new(program, SpsFragment::BranchJoin).unwrap();
    let program = Localizer.run(program.numbered().program).unwrap().into_program();
    assert_eq!(program.arena().admin.remarks, Some(Vec::new()));
}

#[test]
fn closed_closures_localize_under_closures_and_escaping_fixed_points() {
    use crate::{SpsLowConverter, low::syntax as low};

    for fragment in [SpsFragment::BranchJoin, SpsFragment::Duplicating, SpsFragment::Full] {
        let mut fixture = Fixture::new();
        let root = fixture.unit_procedure(|fixture, x| {
            let ambient = fixture.ambient();
            let call = fixture.call(x, ambient);
            let thunk = fixture.closure(call);
            fixture.returns(thunk)
        });
        let program =
            FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), fragment).unwrap();
        let localized = Localizer.run(program).unwrap();
        let mut forms = Forms::default();
        Traversal { arena: &localized.as_program().arena().inner }
            .run(localized.as_program().root().into(), &mut forms);
        assert_eq!(
            forms,
            Forms { procedures: 1, recursive_procedures: 0, calls: 1, forces: 0, fixes: 0 }
        );
        // Must validate cleanly through closure conversion into a `Closed` label with zero captures.
        let low = SpsLowConverter.run(localized).unwrap();
        assert!(low.arena().inner.compus.iter().any(|(_, c)| matches!(
            c,
            low::Computation::Ext(low::CompuExt::LetLabel(low::LetLabel {
                kind: low::LabelKind::Closed,
                ..
            }))
        )));
    }

    // Closed `x` called under an escaping `SFix`: `SFix` stays a fix, while closed `x` localizes.
    let mut fixture = Fixture::new();
    let root = fixture.unit_procedure(|fixture, x| {
        let param = fixture.def();
        let ambient = fixture.ambient();
        let call = fixture.call(x, ambient);
        let escaping = fixture.var(param);
        let ret_escape = fixture.returns(escaping);
        let operands = [0, 1]
            .map(|v| Literal::Integer(IntegerLiteral::Int(v)).build(&mut fixture.arena, None));
        let branch = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
            operands,
            when_true: call,
            when_false: ret_escape,
        }
        .build(&mut fixture.arena, None);
        let stack = fixture.ambient();
        let body =
            Let { binder: StackVar, bindee: stack, tail: branch }.build(&mut fixture.arena, None);
        let stack = fixture.ambient();
        SFix { param, stack, body }.build(&mut fixture.arena, None)
    });
    let forms = fixture.localize(root, SpsFragment::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 1, recursive_procedures: 0, calls: 1, forces: 0, fixes: 1 }
    );
}

#[test]
fn transitive_closed_helpers_localize_under_nested_closures() {
    use crate::{SpsLowConverter, low::syntax as low};

    // Mirrors `avl-map`: `g` is closed, `f` calls `g`, and a nested closure calls `f` and `g`.
    let mut fixture = Fixture::new();
    let root = fixture.unit_procedure(|fixture, g| {
        let f = fixture.def();
        let ambient = fixture.ambient();
        let f_body = fixture.call(g, ambient);
        let f_closure = fixture.closure(f_body);
        let ambient = fixture.ambient();
        let call_f = fixture.call(f, ambient);
        let kont = fixture.kont(call_f);
        let call_g = fixture.call(g, kont);
        let inner = fixture.closure(call_g);
        let outer = fixture.returns(inner);
        let outer_closure = fixture.closure(outer);
        let tail = fixture.returns(outer_closure);
        fixture.bind(f, f_closure, tail)
    });
    let program =
        FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), SpsFragment::BranchJoin)
            .unwrap();
    let localized = Localizer.run(program).unwrap();
    let mut forms = Forms::default();
    Traversal { arena: &localized.as_program().arena().inner }
        .run(localized.as_program().root().into(), &mut forms);
    assert_eq!(
        forms,
        Forms { procedures: 2, recursive_procedures: 0, calls: 3, forces: 0, fixes: 0 }
    );
    let low = SpsLowConverter.run(localized).unwrap();
    // Both helpers lower to closed labels; the returned closures capture empty environments.
    let closed_labels = low
        .arena()
        .inner
        .compus
        .iter()
        .filter(|(_, c)| {
            matches!(
                c,
                low::Computation::Ext(low::CompuExt::LetLabel(low::LetLabel {
                    kind: low::LabelKind::Closed,
                    ..
                }))
            )
        })
        .count();
    assert_eq!(closed_labels, 2);
}

#[test]
fn closed_recursive_fix_called_from_inner_closure_localizes() {
    // Mirrors `codata-streams`: `fix f -> return { • -> f ! • }`.
    let mut fixture = Fixture::new();
    let f = fixture.def();
    let ambient = fixture.ambient();
    let self_call = fixture.call(f, ambient);
    let thunk = fixture.closure(self_call);
    let body = fixture.returns(thunk);
    let stack = fixture.ambient();
    let root = SFix { param: f, stack, body }.build(&mut fixture.arena, None);
    let forms = fixture.localize(root, SpsFragment::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 1, recursive_procedures: 1, calls: 2, forces: 0, fixes: 0 }
    );
}

#[test]
fn capturing_recursive_fix_under_escaping_closure_respects_capture_budget() {
    use crate::{SpsLowConverter, low::syntax as low};

    // Counterpart to `closed_recursive_fix_called_from_inner_closure_localizes`:
    // within `MAX_CROSS_CLOSURE_CAPTURES`, an open `SFix` called inside an escaping closure
    // localizes into a closed recursive label; above the budget it stays an `SFix` and closure
    // conversion builds a self-referential closure block.
    for captures in [1, MAX_CROSS_CLOSURE_CAPTURES, MAX_CROSS_CLOSURE_CAPTURES + 1] {
        let should_localize = captures <= MAX_CROSS_CLOSURE_CAPTURES;
        for fragment in [SpsFragment::BranchJoin, SpsFragment::Duplicating, SpsFragment::Full] {
            let mut fixture = Fixture::new();
            let vars: Vec<DefId> = (0..captures).map(|_| fixture.def()).collect();
            let f = fixture.def();
            let ambient = fixture.ambient();
            let self_call = if fragment == SpsFragment::Full {
                let call_stack = fixture.ambient();
                let mut compu = fixture.call(f, call_stack);
                for &var in vars.iter().rev() {
                    let val = fixture.var(var);
                    let amb = fixture.ambient();
                    let frame = Cons(val, amb).build(&mut fixture.arena, None);
                    compu = Let { binder: StackVar, bindee: frame, tail: compu }
                        .build(&mut fixture.arena, None);
                }
                let _ = ambient;
                compu
            } else {
                let stack = vars.iter().rev().fold(ambient, |rest, &var| {
                    let val = fixture.var(var);
                    Cons(val, rest).build(&mut fixture.arena, None)
                });
                fixture.call(f, stack)
            };
            let thunk = fixture.closure(self_call);
            // The recursive call pushes one argument per capture above the caller's continuation.
            let mut body = fixture.returns(thunk);
            for _ in &vars {
                let binder = Cons(Hole.build(&mut fixture.arena, None), StackVar);
                body = Let { binder, bindee: fixture.ambient(), tail: body }
                    .build(&mut fixture.arena, None);
            }
            let stack = fixture.ambient();
            let mut root = SFix { param: f, stack, body }.build(&mut fixture.arena, None);
            for &var in vars.iter().rev() {
                let unit = Triv.build(&mut fixture.arena, None);
                root = fixture.bind(var, unit, root);
            }

            let program =
                FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), fragment).unwrap();
            let localized = Localizer.run(program).unwrap();
            let mut forms = Forms::default();
            Traversal { arena: &localized.as_program().arena().inner }
                .run(localized.as_program().root().into(), &mut forms);
            if should_localize {
                assert_eq!(
                    forms,
                    Forms { procedures: 1, recursive_procedures: 1, calls: 2, forces: 0, fixes: 0 },
                    "captures={captures}, fragment={fragment}"
                );
            } else {
                assert_eq!(
                    forms,
                    Forms { procedures: 0, recursive_procedures: 0, calls: 0, forces: 1, fixes: 1 },
                    "captures={captures}, fragment={fragment}"
                );
            }

            let low = SpsLowConverter.run(localized).unwrap();
            low.validate().unwrap();
            let inner = &low.arena().inner;
            let closed_labels = inner
                .compus
                .iter()
                .filter(|(_, c)| {
                    matches!(
                        c,
                        low::Computation::Ext(low::CompuExt::LetLabel(low::LetLabel {
                            kind: low::LabelKind::Closed,
                            ..
                        }))
                    )
                })
                .count();
            let closure_packages = inner
                .values
                .iter()
                .filter(|(_, v)| matches!(v, low::Value::Ext(low::ValueExt::ClosurePackage(_))))
                .count();
            if should_localize {
                assert_eq!(closed_labels, 1, "captures={captures}, fragment={fragment}");
                assert_eq!(closure_packages, 1, "captures={captures}, fragment={fragment}");
                assert!(
                    !inner.compus.iter().any(|(_, c)| matches!(
                        c,
                        low::Computation::Ext(low::CompuExt::OpenClosure(_))
                    )),
                    "captures={captures}, fragment={fragment}"
                );
            } else {
                assert_eq!(closed_labels, 0, "captures={captures}, fragment={fragment}");
                assert_eq!(closure_packages, 2, "captures={captures}, fragment={fragment}");
                assert!(
                    inner.compus.iter().any(|(_, c)| matches!(
                        c,
                        low::Computation::Ext(low::CompuExt::OpenClosure(_))
                    )),
                    "captures={captures}, fragment={fragment}"
                );
            }
        }
    }
}

#[test]
fn small_capturing_closures_lift_across_closures_and_escaping_fixed_points() {
    use crate::{SpsLowConverter, low::syntax as low};

    // Single direct capture (`1 <= MAX_CROSS_CLOSURE_CAPTURES`) localizes under a closure.
    let mut fixture = Fixture::new();
    let y = fixture.def();
    let x = fixture.def();
    let y_val = fixture.var(y);
    let x_body = fixture.returns(y_val);
    let x_closure = fixture.closure(x_body);
    let ambient = fixture.ambient();
    let call = fixture.call(x, ambient);
    let thunk = fixture.closure(call);
    let tail = fixture.returns(thunk);
    let bind_x = fixture.bind(x, x_closure, tail);
    let unit = Triv.build(&mut fixture.arena, None);
    let root = fixture.bind(y, unit, bind_x);
    let program =
        FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), SpsFragment::BranchJoin)
            .unwrap();
    let localized = Localizer.run(program).unwrap();
    let mut forms = Forms::default();
    Traversal { arena: &localized.as_program().arena().inner }
        .run(localized.as_program().root().into(), &mut forms);
    assert_eq!(
        forms,
        Forms { procedures: 1, recursive_procedures: 0, calls: 1, forces: 0, fixes: 0 }
    );
    let low = SpsLowConverter.run(localized).unwrap();
    assert!(low.arena().inner.compus.iter().any(|(_, c)| matches!(
        c,
        low::Computation::Ext(low::CompuExt::LetLabel(low::LetLabel {
            kind: low::LabelKind::Closed,
            ..
        }))
    )));

    // Transitive single capture: `g` captures `y`, `f` calls `g`, closure calls `f` -> both lift.
    let mut fixture = Fixture::new();
    let y = fixture.def();
    let g = fixture.def();
    let f = fixture.def();
    let y_val = fixture.var(y);
    let g_body = fixture.returns(y_val);
    let g_closure = fixture.closure(g_body);
    let ambient = fixture.ambient();
    let f_body = fixture.call(g, ambient);
    let f_closure = fixture.closure(f_body);
    let ambient = fixture.ambient();
    let call_f = fixture.call(f, ambient);
    let thunk = fixture.closure(call_f);
    let tail = fixture.returns(thunk);
    let bind_f = fixture.bind(f, f_closure, tail);
    let bind_g = fixture.bind(g, g_closure, bind_f);
    let unit = Triv.build(&mut fixture.arena, None);
    let root = fixture.bind(y, unit, bind_g);
    let forms = fixture.localize(root, SpsFragment::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 2, recursive_procedures: 0, calls: 2, forces: 0, fixes: 0 }
    );

    // Escaping dependency: `g` escapes as a value (1 runtime variable), so `f` calling `g` has
    // 1 capture and lifts into a closed label while `g` stays a closure.
    let mut fixture = Fixture::new();
    let root = fixture.unit_procedure(|fixture, g| {
        let f = fixture.def();
        let ambient = fixture.ambient();
        let f_body = fixture.call(g, ambient);
        let f_closure = fixture.closure(f_body);
        let ambient = fixture.ambient();
        let call_f = fixture.call(f, ambient);
        let thunk = fixture.closure(call_f);
        let g_val = fixture.var(g);
        let pair = VCons::new(vec![g_val, thunk]).build(&mut fixture.arena, None);
        let tail = fixture.returns(pair);
        fixture.bind(f, f_closure, tail)
    });
    let forms = fixture.localize(root, SpsFragment::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 1, recursive_procedures: 0, calls: 1, forces: 1, fixes: 0 }
    );

    // Single-capture `x` called under an escaping `SFix` lifts into a closed label.
    let mut fixture = Fixture::new();
    let y = fixture.def();
    let x = fixture.def();
    let y_val = fixture.var(y);
    let x_body = fixture.returns(y_val);
    let x_closure = fixture.closure(x_body);
    let param = fixture.def();
    let ambient = fixture.ambient();
    let call = fixture.call(x, ambient);
    let escaping = fixture.var(param);
    let ret_escape = fixture.returns(escaping);
    let operands =
        [0, 1].map(|v| Literal::Integer(IntegerLiteral::Int(v)).build(&mut fixture.arena, None));
    let branch = CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
        operands,
        when_true: call,
        when_false: ret_escape,
    }
    .build(&mut fixture.arena, None);
    let stack = fixture.ambient();
    let body =
        Let { binder: StackVar, bindee: stack, tail: branch }.build(&mut fixture.arena, None);
    let stack = fixture.ambient();
    let fix = SFix { param, stack, body }.build(&mut fixture.arena, None);
    let bind_x = fixture.bind(x, x_closure, fix);
    let unit = Triv.build(&mut fixture.arena, None);
    let root = fixture.bind(y, unit, bind_x);
    let forms = fixture.localize(root, SpsFragment::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 1, recursive_procedures: 0, calls: 1, forces: 0, fixes: 1 }
    );
}

#[test]
fn over_budget_capturing_closures_called_under_closures_or_escaping_fixed_points_stay_bound() {
    let over_budget = MAX_CROSS_CLOSURE_CAPTURES + 1;
    let tuple_of = |fixture: &mut Fixture, vars: &[DefId]| -> ValueId {
        let items: Vec<ValueId> = vars.iter().map(|&def| fixture.var(def)).collect();
        VCons::new(items).build(&mut fixture.arena, None)
    };
    let wrap_units = |fixture: &mut Fixture, vars: &[DefId], mut body: CompuId| -> CompuId {
        for &var in vars.iter().rev() {
            let unit = Triv.build(&mut fixture.arena, None);
            body = fixture.bind(var, unit, body);
        }
        body
    };

    // Direct over-budget capture: `x` captures `MAX + 1` variables under an escaping closure.
    let mut fixture = Fixture::new();
    let vars: Vec<DefId> = (0..over_budget).map(|_| fixture.def()).collect();
    let x = fixture.def();
    let tuple = tuple_of(&mut fixture, &vars);
    let x_body = fixture.returns(tuple);
    let x_closure = fixture.closure(x_body);
    let ambient = fixture.ambient();
    let call = fixture.call(x, ambient);
    let thunk = fixture.closure(call);
    let tail = fixture.returns(thunk);
    let bind_x = fixture.bind(x, x_closure, tail);
    let root = wrap_units(&mut fixture, &vars, bind_x);
    let forms = fixture.localize(root, SpsFragment::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 0, recursive_procedures: 0, calls: 0, forces: 1, fixes: 0 }
    );

    // Transitive over-budget capture: `g` captures `MAX + 1` vars, `f` calls `g`, closure calls `f`.
    let mut fixture = Fixture::new();
    let vars: Vec<DefId> = (0..over_budget).map(|_| fixture.def()).collect();
    let g = fixture.def();
    let f = fixture.def();
    let tuple = tuple_of(&mut fixture, &vars);
    let g_body = fixture.returns(tuple);
    let g_closure = fixture.closure(g_body);
    let ambient = fixture.ambient();
    let f_body = fixture.call(g, ambient);
    let f_closure = fixture.closure(f_body);
    let ambient = fixture.ambient();
    let call_f = fixture.call(f, ambient);
    let thunk = fixture.closure(call_f);
    let tail = fixture.returns(thunk);
    let bind_f = fixture.bind(f, f_closure, tail);
    let bind_g = fixture.bind(g, g_closure, bind_f);
    let root = wrap_units(&mut fixture, &vars, bind_g);
    let forms = fixture.localize(root, SpsFragment::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 0, recursive_procedures: 0, calls: 0, forces: 2, fixes: 0 }
    );

    // Over-budget `x` called under an escaping `SFix` stays bound.
    let mut fixture = Fixture::new();
    let vars: Vec<DefId> = (0..over_budget).map(|_| fixture.def()).collect();
    let x = fixture.def();
    let tuple = tuple_of(&mut fixture, &vars);
    let x_body = fixture.returns(tuple);
    let x_closure = fixture.closure(x_body);
    let param = fixture.def();
    let ambient = fixture.ambient();
    let call = fixture.call(x, ambient);
    let escaping = fixture.var(param);
    let ret_escape = fixture.returns(escaping);
    let operands =
        [0, 1].map(|v| Literal::Integer(IntegerLiteral::Int(v)).build(&mut fixture.arena, None));
    let branch = CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
        operands,
        when_true: call,
        when_false: ret_escape,
    }
    .build(&mut fixture.arena, None);
    let stack = fixture.ambient();
    let body =
        Let { binder: StackVar, bindee: stack, tail: branch }.build(&mut fixture.arena, None);
    let stack = fixture.ambient();
    let fix = SFix { param, stack, body }.build(&mut fixture.arena, None);
    let bind_x = fixture.bind(x, x_closure, fix);
    let root = wrap_units(&mut fixture, &vars, bind_x);
    let forms = fixture.localize(root, SpsFragment::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 0, recursive_procedures: 0, calls: 0, forces: 1, fixes: 1 }
    );
}

#[test]
fn non_escaping_fixed_points_contify_into_recursive_procedures_and_unlock_localization() {
    // Non-escaping tail-recursive loop calling an outer localized closure `x`:
    // both `x` and the `SFix` parameter become procedures.
    let mut fixture = Fixture::new();
    let root = fixture.unit_procedure(|fixture, x| {
        let param = fixture.def();
        let ambient = fixture.ambient();
        let self_call = fixture.call(param, ambient);
        let ambient = fixture.ambient();
        let call_x = fixture.call(x, ambient);
        let operands = [0, 1]
            .map(|v| Literal::Integer(IntegerLiteral::Int(v)).build(&mut fixture.arena, None));
        let branch = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
            operands,
            when_true: call_x,
            when_false: self_call,
        }
        .build(&mut fixture.arena, None);
        let stack = fixture.ambient();
        let body =
            Let { binder: StackVar, bindee: stack, tail: branch }.build(&mut fixture.arena, None);
        let stack = fixture.ambient();
        SFix { param, stack, body }.build(&mut fixture.arena, None)
    });
    let forms = fixture.localize(root, SpsFragment::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 2, recursive_procedures: 1, calls: 3, forces: 0, fixes: 0 }
    );
}

#[test]
fn localizing_an_inner_closure_lets_the_closure_it_calls_localize() {
    // let x = { • -> • @ () } in let y = { • -> x ! • } in y ! (kont _ -> y ! •)
    let mut fixture = Fixture::new();
    let root = fixture.unit_procedure(|fixture, x| {
        let y = fixture.def();
        let ambient = fixture.ambient();
        let inner = fixture.call(x, ambient);
        let closure = fixture.closure(inner);
        let ambient = fixture.ambient();
        let resumed = fixture.call(y, ambient);
        let kont = fixture.kont(resumed);
        let tail = fixture.call(y, kont);
        fixture.bind(y, closure, tail)
    });
    let forms = fixture.localize(root, SpsFragment::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 2, recursive_procedures: 0, calls: 3, forces: 0, fixes: 0 }
    );
}

#[test]
fn localization_preserves_the_full_fragment() {
    // let x = { • -> • @ () } in let • = (kont _ -> x ! •) in x ! •
    let mut fixture = Fixture::new();
    let root = fixture.unit_procedure(|fixture, x| {
        let ambient = fixture.ambient();
        let resumed = fixture.call(x, ambient);
        let bindee = fixture.kont(resumed);
        let ambient = fixture.ambient();
        let tail = fixture.call(x, ambient);
        Let { binder: StackVar, bindee, tail }.build(&mut fixture.arena, None)
    });
    let forms = fixture.localize(root, SpsFragment::Full);
    assert_eq!(
        forms,
        Forms { procedures: 1, recursive_procedures: 0, calls: 2, forces: 0, fixes: 0 }
    );
}

#[test]
fn sibling_branches_reusing_def_ids_resolve_dependencies_lexically() {
    use crate::SpsLowConverter;

    // Arm 0 binds `shared_def` as an over-budget open closure (or a value alongside extra
    // captures), and `f` calls it under a permanent escaping closure; Arm 1 binds the SAME
    // `DefId` as a value-closed closure. Lexical scope resolution must keep Arm 0's `f`
    // unlocalized while localizing Arm 1's closure.
    let over_budget = MAX_CROSS_CLOSURE_CAPTURES + 1;
    for arm0_is_open_closure in [false, true] {
        let mut fixture = Fixture::new();
        let shared_def = fixture.def();
        let caps: Vec<DefId> = (0..over_budget).map(|_| fixture.def()).collect();
        let f = fixture.def();
        let g = fixture.def();

        let arm0 = if arm0_is_open_closure {
            // let c_0 = () .. c_k = () in
            // let shared_def = { ret (c_0, .., c_k) } in
            // let f = { shared_def ! • } in
            // let esc = { f ! • } in ret esc
            let cap_vals: Vec<ValueId> = caps.iter().map(|&cap| fixture.var(cap)).collect();
            let tuple = VCons::new(cap_vals).build(&mut fixture.arena, None);
            let h_body = fixture.returns(tuple);
            let h_closure = fixture.closure(h_body);
            let amb = fixture.ambient();
            let f_body = fixture.call(shared_def, amb);
            let f_closure = fixture.closure(f_body);
            let amb = fixture.ambient();
            let esc_body = fixture.call(f, amb);
            let esc = fixture.closure(esc_body);
            let ret_esc = fixture.returns(esc);
            let bind_f = fixture.bind(f, f_closure, ret_esc);
            let mut body = fixture.bind(shared_def, h_closure, bind_f);
            for &cap in caps.iter().rev() {
                let unit = Triv.build(&mut fixture.arena, None);
                body = fixture.bind(cap, unit, body);
            }
            body
        } else {
            // let c_0 = () .. c_{k-1} = () in
            // let shared_def = () in
            // let f = { ret (shared_def, c_0, .., c_{k-1}) } in
            // let esc = { f ! • } in ret esc
            let extra = &caps[..MAX_CROSS_CLOSURE_CAPTURES];
            let mut items = vec![fixture.var(shared_def)];
            items.extend(extra.iter().map(|&cap| fixture.var(cap)));
            let tuple = VCons::new(items).build(&mut fixture.arena, None);
            let f_body = fixture.returns(tuple);
            let f_closure = fixture.closure(f_body);
            let amb = fixture.ambient();
            let esc_body = fixture.call(f, amb);
            let esc = fixture.closure(esc_body);
            let ret_esc = fixture.returns(esc);
            let bind_f = fixture.bind(f, f_closure, ret_esc);
            let unit = Triv.build(&mut fixture.arena, None);
            let mut body = fixture.bind(shared_def, unit, bind_f);
            for &cap in extra.iter().rev() {
                let unit = Triv.build(&mut fixture.arena, None);
                body = fixture.bind(cap, unit, body);
            }
            body
        };

        // Arm 1: let shared_def = { ret () } in let g = { shared_def ! • } in ret g
        // Both `shared_def` (closed!) and calling it from escaping `g` are valid in Arm 1.
        let closed_body = fixture.returns_unit();
        let closed_closure = fixture.closure(closed_body);
        let amb = fixture.ambient();
        let g_body = fixture.call(shared_def, amb);
        let g_closure = fixture.closure(g_body);
        let ret_g = fixture.returns(g_closure);
        let arm1 = fixture.bind(shared_def, closed_closure, ret_g);
        let _ = g;

        let operands = [0, 1]
            .map(|v| Literal::Integer(IntegerLiteral::Int(v)).build(&mut fixture.arena, None));
        let branch = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
            operands,
            when_true: arm0,
            when_false: arm1,
        }
        .build(&mut fixture.arena, None);
        let amb = fixture.ambient();
        let root =
            Let { binder: StackVar, bindee: amb, tail: branch }.build(&mut fixture.arena, None);

        let program =
            FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), SpsFragment::BranchJoin)
                .unwrap();
        let localized = Localizer.run(program).unwrap();
        localized.validate().unwrap();
        let mut forms = Forms::default();
        Traversal { arena: &localized.as_program().arena().inner }
            .run(localized.as_program().root().into(), &mut forms);
        // Only Arm 1's closed `shared_def` localizes; Arm 0's over-budget `f` (and `shared_def`
        // when open-closure) stays bound because it is called under an escaping closure.
        assert_eq!(forms.procedures, 1, "arm0_is_open_closure={arm0_is_open_closure}: {forms:?}");
        assert_eq!(forms.calls, 1, "arm0_is_open_closure={arm0_is_open_closure}: {forms:?}");
        SpsLowConverter.run(localized).unwrap();
    }
}

#[test]
fn plain_branch_join_localizes_in_branch_join_and_full_and_preserves_protocols() {
    for fragment in [SpsFragment::BranchJoin, SpsFragment::Full] {
        let mut fixture = Fixture::new();
        let x_def = fixture.def();
        let x_pat: VPatId = x_def.build(&mut fixture.arena, None);
        fixture
            .arena
            .inner
            .pattern_protocols
            .insert_new(x_pat, ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int)));
        let x_val = fixture.var(x_def);
        let kont_body = fixture.returns(x_val);
        let kont = Kont { binder: x_pat, body: kont_body }.build(&mut fixture.arena, None);

        let v1 = Literal::Integer(IntegerLiteral::Int(1)).build(&mut fixture.arena, None);
        let v2 = Literal::Integer(IntegerLiteral::Int(2)).build(&mut fixture.arena, None);
        let arm1 = fixture.returns(v1);
        let arm2 = fixture.returns(v2);
        let operands = [0, 1]
            .map(|v| Literal::Integer(IntegerLiteral::Int(v)).build(&mut fixture.arena, None));
        let branch = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
            operands,
            when_true: arm1,
            when_false: arm2,
        }
        .build(&mut fixture.arena, None);
        let root =
            Let { binder: StackVar, bindee: kont, tail: branch }.build(&mut fixture.arena, None);

        let program =
            FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), fragment).unwrap();
        let localized = Localizer.run(program).unwrap();
        localized.validate().unwrap();
        let inner = &localized.as_program().arena().inner;
        let mut forms = Forms::default();
        Traversal { arena: inner }.run(localized.as_program().root().into(), &mut forms);
        assert_eq!(forms.procedures, 1, "{fragment:?}: {forms:?}");
        assert_eq!(forms.calls, 2, "{fragment:?}: {forms:?}");
        let low = crate::SpsLowConverter.run(localized).unwrap();
        let low_konts = low
            .arena()
            .inner
            .stacks
            .iter()
            .filter(|(_, s)| matches!(s, crate::low::syntax::Stack::Ext(_)))
            .count();
        assert_eq!(low_konts, 0, "{fragment:?}: branch join kont must not reach SPSLow");
        assert!(
            low.arena().inner.label_protocols.iter().any(|(_, proto)| matches!(
                proto,
                crate::protocol::StackProtocol::Argument(val, rest)
                    if **val == ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int))
                        && **rest == crate::protocol::StackProtocol::Unknown
            )),
            "{fragment:?}: localized join must preserve its argument protocol"
        );
    }
}

#[test]
fn plain_branch_join_declines_when_an_arm_pushes_a_nested_continuation() {
    // Regression guard: `false -> f ! (kont y -> • @ y)` captures the outer ambient stack `•`
    // inside the nested `Kont`, so the outer `LetStack(Kont)` MUST NOT be localized as a plain join.
    let mut fixture = Fixture::new();
    let f_def = fixture.def();
    let f_pat: VPatId = f_def.build(&mut fixture.arena, None);
    let x_def = fixture.def();
    let x_pat: VPatId = x_def.build(&mut fixture.arena, None);
    let x_val = fixture.var(x_def);
    let outer_kont_body = fixture.returns(x_val);
    let outer_kont = Kont { binder: x_pat, body: outer_kont_body }.build(&mut fixture.arena, None);

    let v1 = Literal::Integer(IntegerLiteral::Int(1)).build(&mut fixture.arena, None);
    let arm_true = fixture.returns(v1);

    let y_def = fixture.def();
    let y_pat: VPatId = y_def.build(&mut fixture.arena, None);
    let y_val = fixture.var(y_def);
    let nested_kont_body = fixture.returns(y_val);
    let nested_kont =
        Kont { binder: y_pat, body: nested_kont_body }.build(&mut fixture.arena, None);
    let arm_false = fixture.call(f_def, nested_kont);

    let operands =
        [0, 1].map(|v| Literal::Integer(IntegerLiteral::Int(v)).build(&mut fixture.arena, None));
    let branch = CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
        operands,
        when_true: arm_true,
        when_false: arm_false,
    }
    .build(&mut fixture.arena, None);
    let guarded =
        Let { binder: StackVar, bindee: outer_kont, tail: branch }.build(&mut fixture.arena, None);
    let amb = fixture.ambient();
    let root = Let { binder: Cons(f_pat, StackVar), bindee: amb, tail: guarded }
        .build(&mut fixture.arena, None);

    let program =
        FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), SpsFragment::BranchJoin)
            .unwrap();
    let localized = Localizer.run(program).unwrap();
    localized.validate().unwrap();
    let mut forms = Forms::default();
    Traversal { arena: &localized.as_program().arena().inner }
        .run(localized.as_program().root().into(), &mut forms);
    assert_eq!(forms.procedures, 0, "nested-kont arm must decline plain-join localization");
    assert_eq!(forms.calls, 0);
    crate::SpsLowConverter.run(localized).unwrap();
}

#[test]
fn zero_arg_branch_join_keeps_trapping_returns_and_elides_discardable_returns() {
    for trapping in [false, true] {
        let mut fixture = Fixture::new();
        let hole: VPatId = Hole.build(&mut fixture.arena, None);
        let kont_body = fixture.returns_unit();
        let kont = Kont { binder: hole, body: kont_body }.build(&mut fixture.arena, None);

        let v1 = if trapping {
            let a = Literal::Integer(IntegerLiteral::Int(1)).build(&mut fixture.arena, None);
            let b = Literal::Integer(IntegerLiteral::Int(0)).build(&mut fixture.arena, None);
            Primitive {
                operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Div),
                operands: [a, b],
            }
            .build(&mut fixture.arena, None)
        } else {
            Triv.build(&mut fixture.arena, None)
        };
        let v2 = Triv.build(&mut fixture.arena, None);
        let arm1 = fixture.returns(v1);
        let arm2 = fixture.returns(v2);
        let operands = [0, 1]
            .map(|v| Literal::Integer(IntegerLiteral::Int(v)).build(&mut fixture.arena, None));
        let branch = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
            operands,
            when_true: arm1,
            when_false: arm2,
        }
        .build(&mut fixture.arena, None);
        let root =
            Let { binder: StackVar, bindee: kont, tail: branch }.build(&mut fixture.arena, None);

        let program =
            FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), SpsFragment::BranchJoin)
                .unwrap();
        let localized = Localizer.run(program).unwrap();
        localized.validate().unwrap();
        let inner = &localized.as_program().arena().inner;
        let has_let_arg = inner.compus.iter().any(|(_, c)| matches!(c, Computation::LetArg(_)));
        assert_eq!(
            has_let_arg, trapping,
            "trapping={trapping}: trapping return must remain 1-arg while discardable drops arg"
        );
        crate::SpsLowConverter.run(localized).unwrap();
    }
}

#[test]
fn case_of_join_resolves_let_bound_nullary_ctors_and_respects_capture_budget() {
    let true_ctor = CtorIdx { name: CtorName::new("+True"), idx: 1 };
    let false_ctor = CtorIdx { name: CtorName::new("+False"), idx: 0 };

    for over_budget in [false, true] {
        let mut fixture = Fixture::new();
        let t_def = fixture.def();
        let f_def = fixture.def();
        let z_def = fixture.def();
        let unk_def = fixture.def();

        let cap_count =
            if over_budget { MAX_CROSS_CLOSURE_CAPTURES + 1 } else { MAX_CROSS_CLOSURE_CAPTURES };
        let caps: Vec<DefId> = (0..cap_count).map(|_| fixture.def()).collect();
        let cap_tuple = {
            let items = caps.iter().map(|&d| fixture.var(d)).collect();
            VCons::new(items).build(&mut fixture.arena, None)
        };
        let arm_true = fixture.returns(cap_tuple);
        let arm_false = fixture.returns_unit();

        let h1: VPatId = Hole.build(&mut fixture.arena, None);
        let pat_t: VPatId = Ctor(true_ctor.clone(), h1).build(&mut fixture.arena, None);
        let h2: VPatId = Hole.build(&mut fixture.arena, None);
        let pat_f: VPatId = Ctor(false_ctor.clone(), h2).build(&mut fixture.arena, None);
        let z_scrut = fixture.var(z_def);
        let kont_match = SCoprodMatch {
            scrut: z_scrut,
            arms: vec![
                Matcher { binder: pat_t, tail: arm_true },
                Matcher { binder: pat_f, tail: arm_false },
            ],
        }
        .build(&mut fixture.arena, None);
        let amb = fixture.ambient();
        let kont_body =
            Let { binder: StackVar, bindee: amb, tail: kont_match }.build(&mut fixture.arena, None);
        let z_pat: VPatId = z_def.build(&mut fixture.arena, None);
        let kont = Kont { binder: z_pat, body: kont_body }.build(&mut fixture.arena, None);

        // One arm returns let-bound nullary `t_def`; the other calls unknown `unk_def ! •`
        // (creating a partial Case-of-Join with a dispatch `Kont` barrier).
        let t_ref = fixture.var(t_def);
        let branch_true = fixture.returns(t_ref);
        let amb = fixture.ambient();
        let branch_false = fixture.call(unk_def, amb);
        let operands = [0, 1]
            .map(|v| Literal::Integer(IntegerLiteral::Int(v)).build(&mut fixture.arena, None));
        let branch = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
            operands,
            when_true: branch_true,
            when_false: branch_false,
        }
        .build(&mut fixture.arena, None);
        let mut root =
            Let { binder: StackVar, bindee: kont, tail: branch }.build(&mut fixture.arena, None);
        let triv = Triv.build(&mut fixture.arena, None);
        let t_val = Ctor(true_ctor.clone(), triv).build(&mut fixture.arena, None);
        let triv = Triv.build(&mut fixture.arena, None);
        let f_val = Ctor(false_ctor.clone(), triv).build(&mut fixture.arena, None);
        root = fixture.bind(f_def, f_val, root);
        root = fixture.bind(t_def, t_val, root);
        for &cap in caps.iter().rev() {
            let unit = Triv.build(&mut fixture.arena, None);
            root = fixture.bind(cap, unit, root);
        }
        let unk_pat: VPatId = unk_def.build(&mut fixture.arena, None);
        let amb = fixture.ambient();
        root = Let { binder: Cons(unk_pat, StackVar), bindee: amb, tail: root }
            .build(&mut fixture.arena, None);

        let program =
            FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), SpsFragment::BranchJoin)
                .unwrap();
        let localized = Localizer.run(program).unwrap();
        localized.validate().unwrap();
        let mut forms = Forms::default();
        Traversal { arena: &localized.as_program().arena().inner }
            .run(localized.as_program().root().into(), &mut forms);
        if over_budget {
            assert_eq!(forms.procedures, 0, "over-budget partial Case-of-Join must decline");
        } else {
            assert_eq!(forms.procedures, 1, "in-budget partial Case-of-Join must factor hit arm");
            assert_eq!(forms.calls, 2, "both direct arm and dispatch kont jump to join_arm");
        }
        crate::SpsLowConverter.run(localized).unwrap();
    }
}

#[test]
fn case_of_join_inlines_single_hit_arms_and_factors_shared_arms_without_duplication() {
    use crate::{SpsLowConverter, low::syntax as low};

    let c_true = CtorIdx { name: CtorName::new("+True"), idx: 1 };
    let c_false = CtorIdx { name: CtorName::new("+False"), idx: 0 };

    for fragment in [SpsFragment::BranchJoin, SpsFragment::Full] {
        for duplicate in [false, true] {
            let mut fixture = Fixture::new();
            let a = fixture.def();
            let b = fixture.def();

            let s1 = fixture.ambient();
            let m1 = ExternCall {
                function: ExternalFunction::Host(HostOp::Builtin(BuiltinValueRole::WriteLine)),
                stack: s1,
            }
            .build(&mut fixture.arena, None);
            let s2 = fixture.ambient();
            let m2 = ExternCall {
                function: ExternalFunction::Host(HostOp::Builtin(BuiltinValueRole::WriteStr)),
                stack: s2,
            }
            .build(&mut fixture.arena, None);
            let t1: VPatId = Triv.build(&mut fixture.arena, None);
            let t2: VPatId = Triv.build(&mut fixture.arena, None);
            let pat_t: VPatId = Ctor(c_true.clone(), t1).build(&mut fixture.arena, None);
            let pat_f: VPatId = Ctor(c_false.clone(), t2).build(&mut fixture.arena, None);
            let b_val = fixture.var(b);
            let mut kont_body = SCoprodMatch {
                scrut: b_val,
                arms: vec![
                    Matcher { binder: pat_t, tail: m1 },
                    Matcher { binder: pat_f, tail: m2 },
                ],
            }
            .build(&mut fixture.arena, None);
            if fragment == SpsFragment::BranchJoin {
                let amb = fixture.ambient();
                kont_body = Let { binder: StackVar, bindee: amb, tail: kont_body }
                    .build(&mut fixture.arena, None);
            }
            let b_pat: VPatId = b.build(&mut fixture.arena, None);
            let kont = Kont { binder: b_pat, body: kont_body }.build(&mut fixture.arena, None);

            let v_t: ValueId = Triv.build(&mut fixture.arena, None);
            let v_f: ValueId = Triv.build(&mut fixture.arena, None);
            let true_ctor: ValueId = Ctor(c_true.clone(), v_t).build(&mut fixture.arena, None);
            let false_ctor: ValueId =
                Ctor(if duplicate { c_true.clone() } else { c_false.clone() }, v_f)
                    .build(&mut fixture.arena, None);
            let when_true = fixture.returns(true_ctor);
            let when_false = fixture.returns(false_ctor);
            let a_val = fixture.var(a);
            let one: ValueId =
                Literal::Integer(IntegerLiteral::Int(1)).build(&mut fixture.arena, None);
            let compare = CompareBranch {
                operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
                operands: [a_val, one],
                when_true,
                when_false,
            }
            .build(&mut fixture.arena, None);
            let let_kont = Let { binder: StackVar, bindee: kont, tail: compare }
                .build(&mut fixture.arena, None);
            let a_pat: VPatId = a.build(&mut fixture.arena, None);
            let amb = fixture.ambient();
            let root = Let { binder: Cons(a_pat, StackVar), bindee: amb, tail: let_kont }
                .build(&mut fixture.arena, None);

            let program =
                FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), fragment).unwrap();
            let localized = Localizer.run(program).unwrap();
            localized.validate().unwrap();
            let mut forms = Forms::default();
            Traversal { arena: &localized.as_program().arena().inner }
                .run(localized.as_program().root().into(), &mut forms);
            if duplicate {
                assert_eq!(
                    forms.procedures, 1,
                    "{fragment:?}: shared arm must factor into LetProc"
                );
                assert_eq!(forms.calls, 2, "{fragment:?}: both arms call shared join_arm");
            } else {
                assert_eq!(forms.procedures, 0, "{fragment:?}: 1-hit arms must inline directly");
                assert_eq!(forms.calls, 0, "{fragment:?}: 1-hit arms need no CallProc");
            }

            let low = SpsLowConverter.run(localized).unwrap();
            let low_inner = &low.arena().inner;
            let write_lines = low_inner
                .compus
                .iter()
                .filter(|(_, c)| {
                    matches!(
                        c,
                        low::Computation::ExternCall(low::ExternCall {
                            function: ExternalFunction::Host(HostOp::Builtin(
                                BuiltinValueRole::WriteLine
                            )),
                            ..
                        })
                    )
                })
                .count();
            assert_eq!(write_lines, 1, "{fragment:?} duplicate={duplicate}: no code duplication");
            assert!(
                !low_inner.stacks.iter().any(|(_, s)| matches!(s, low::Stack::Ext(_))),
                "{fragment:?} duplicate={duplicate}: kont must not survive"
            );
            assert!(
                !low_inner
                    .compus
                    .iter()
                    .any(|(_, c)| matches!(c, low::Computation::CoprodMatch(_))),
                "{fragment:?} duplicate={duplicate}: intermediate match must not survive"
            );
            assert!(
                !low_inner.values.iter().any(|(_, v)| matches!(v, low::Value::Ctor(_))),
                "{fragment:?} duplicate={duplicate}: intermediate constructors must not survive"
            );
        }
    }
}

#[test]
fn case_of_join_hoists_inner_plain_join_without_duplicating_non_ambient_continuation() {
    use crate::{SpsLowConverter, low::syntax as low};

    let c_yes = CtorIdx { name: CtorName::new("+Yes"), idx: 0 };
    let c_no = CtorIdx { name: CtorName::new("+No"), idx: 1 };

    for fragment in [SpsFragment::BranchJoin, SpsFragment::Full] {
        let mut fixture = Fixture::new();
        let a = fixture.def();
        let flag = fixture.def();
        let x = fixture.def();

        let marker: ValueId = Literal::String("JOIN_ONCE".into()).build(&mut fixture.arena, None);
        let x_val = fixture.var(x);
        let pair: ValueId = VCons::new(vec![marker, x_val]).build(&mut fixture.arena, None);
        let join_tail = fixture.returns(pair);
        let x_pat: VPatId = x.build(&mut fixture.arena, None);
        let join_kont = Kont { binder: x_pat, body: join_tail }.build(&mut fixture.arena, None);

        let one: ValueId = Literal::Integer(IntegerLiteral::Int(1)).build(&mut fixture.arena, None);
        let two: ValueId = Literal::Integer(IntegerLiteral::Int(2)).build(&mut fixture.arena, None);
        let arm_yes_tail = fixture.returns(one);
        let arm_no_tail = fixture.returns(two);
        let t1: VPatId = Triv.build(&mut fixture.arena, None);
        let t2: VPatId = Triv.build(&mut fixture.arena, None);
        let pat_yes: VPatId = Ctor(c_yes.clone(), t1).build(&mut fixture.arena, None);
        let pat_no: VPatId = Ctor(c_no.clone(), t2).build(&mut fixture.arena, None);
        let flag_val = fixture.var(flag);
        let inner_match = SCoprodMatch {
            scrut: flag_val,
            arms: vec![
                Matcher { binder: pat_yes, tail: arm_yes_tail },
                Matcher { binder: pat_no, tail: arm_no_tail },
            ],
        }
        .build(&mut fixture.arena, None);
        let guarded_inner = Let { binder: StackVar, bindee: join_kont, tail: inner_match }
            .build(&mut fixture.arena, None);
        let flag_pat: VPatId = flag.build(&mut fixture.arena, None);
        let outer_kont =
            Kont { binder: flag_pat, body: guarded_inner }.build(&mut fixture.arena, None);

        let t3: ValueId = Triv.build(&mut fixture.arena, None);
        let t4: ValueId = Triv.build(&mut fixture.arena, None);
        let yes_val: ValueId = Ctor(c_yes.clone(), t3).build(&mut fixture.arena, None);
        let no_val: ValueId = Ctor(c_no.clone(), t4).build(&mut fixture.arena, None);
        let when_true = fixture.returns(yes_val);
        let when_false = fixture.returns(no_val);
        let a_val = fixture.var(a);
        let ten: ValueId =
            Literal::Integer(IntegerLiteral::Int(10)).build(&mut fixture.arena, None);
        let compare = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
            operands: [a_val, ten],
            when_true,
            when_false,
        }
        .build(&mut fixture.arena, None);
        let tail = Let { binder: StackVar, bindee: outer_kont, tail: compare }
            .build(&mut fixture.arena, None);
        let a_pat: VPatId = a.build(&mut fixture.arena, None);
        let amb = fixture.ambient();
        let root = Let { binder: Cons(a_pat, StackVar), bindee: amb, tail }
            .build(&mut fixture.arena, None);

        let program =
            FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), fragment).unwrap();
        let localized = Localizer.run(program).unwrap();
        localized.validate().unwrap();
        let low = SpsLowConverter.run(localized).unwrap();
        let low_inner = &low.arena().inner;
        let markers = low_inner
            .values
            .iter()
            .filter(|(_, v)| matches!(v, low::Value::Literal(Literal::String(s)) if s.as_str() == "JOIN_ONCE"))
            .count();
        assert_eq!(markers, 1, "{fragment:?}: non-ambient continuation must not duplicate");
        assert!(
            !low_inner.stacks.iter().any(|(_, s)| matches!(s, low::Stack::Ext(_))),
            "{fragment:?}: both continuations must collapse into one hoisted join label"
        );
        assert!(
            !low_inner.compus.iter().any(|(_, c)| matches!(c, low::Computation::CoprodMatch(_))),
            "{fragment:?}: intermediate flag match must disappear"
        );
    }
}

#[test]
fn case_of_join_eliminates_constructors_through_straight_line_prefixes() {
    use crate::{SpsLowConverter, low::syntax as low};

    let ok_tag = CtorIdx { idx: 0, name: CtorName::new("+Ok") };
    let err_tag = CtorIdx { idx: 1, name: CtorName::new("+Err") };

    for fragment in [SpsFragment::BranchJoin, SpsFragment::Full] {
        for distinct in [true, false] {
            let mut fixture = Fixture::new();
            let x = fixture.def();
            let tmp = fixture.def();
            let out = fixture.def();
            let a_def = fixture.def();
            let b_def = fixture.def();

            let a_ret_v = fixture.var(a_def);
            let ok_tail = fixture.returns(a_ret_v);
            let a_pat: VPatId = a_def.build(&mut fixture.arena, None);
            let ok_pat: VPatId = Ctor(ok_tag.clone(), a_pat).build(&mut fixture.arena, None);

            let b_ret_v = fixture.var(b_def);
            let err_tail = fixture.returns(b_ret_v);
            let b_pat: VPatId = b_def.build(&mut fixture.arena, None);
            let err_pat: VPatId = Ctor(err_tag.clone(), b_pat).build(&mut fixture.arena, None);

            let out_scrut = fixture.var(out);
            let mut kont_body = SCoprodMatch {
                scrut: out_scrut,
                arms: vec![
                    Matcher { binder: ok_pat, tail: ok_tail },
                    Matcher { binder: err_pat, tail: err_tail },
                ],
            }
            .build(&mut fixture.arena, None);
            if fragment == SpsFragment::BranchJoin {
                let amb = fixture.ambient();
                kont_body = Let { binder: StackVar, bindee: amb, tail: kont_body }
                    .build(&mut fixture.arena, None);
            }
            let out_pat: VPatId = out.build(&mut fixture.arena, None);
            let kont = Kont { binder: out_pat, body: kont_body }.build(&mut fixture.arena, None);

            let t_x = fixture.var(x);
            let t_tag = if distinct { err_tag.clone() } else { ok_tag.clone() };
            let t_ctor: ValueId = Ctor(t_tag, t_x).build(&mut fixture.arena, None);
            let when_true = fixture.returns(t_ctor);

            let f_x = fixture.var(x);
            let f_one: ValueId =
                Literal::Integer(IntegerLiteral::Int(1)).build(&mut fixture.arena, None);
            let f_add: ValueId = Primitive {
                operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Add),
                operands: [f_x, f_one],
            }
            .build(&mut fixture.arena, None);
            let f_tmp = fixture.var(tmp);
            let f_ctor: ValueId = Ctor(ok_tag.clone(), f_tmp).build(&mut fixture.arena, None);
            let f_ret = fixture.returns(f_ctor);
            let when_false = fixture.bind(tmp, f_add, f_ret);

            let cmp_lhs = fixture.var(x);
            let cmp_rhs: ValueId =
                Literal::Integer(IntegerLiteral::Int(0)).build(&mut fixture.arena, None);
            let cmp = CompareBranch {
                operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
                operands: [cmp_lhs, cmp_rhs],
                when_true,
                when_false,
            }
            .build(&mut fixture.arena, None);
            let let_stack =
                Let { binder: StackVar, bindee: kont, tail: cmp }.build(&mut fixture.arena, None);
            let x_pat: VPatId = x.build(&mut fixture.arena, None);
            let arg_s = fixture.ambient();
            let root = Let { binder: Cons(x_pat, StackVar), bindee: arg_s, tail: let_stack }
                .build(&mut fixture.arena, None);

            let program =
                FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), fragment).unwrap();
            let localized = Localizer.run(program).unwrap();
            localized.validate().unwrap();
            let mut forms = Forms::default();
            Traversal { arena: &localized.as_program().arena().inner }
                .run(localized.as_program().root().into(), &mut forms);
            if distinct {
                assert_eq!(
                    forms.procedures, 0,
                    "{fragment:?}: distinct prefix arms inline directly"
                );
            } else {
                assert_eq!(
                    forms.procedures, 1,
                    "{fragment:?}: shared prefix arm factors into proc"
                );
                assert_eq!(forms.calls, 2, "{fragment:?}: both arms jump to shared join_arm");
            }
            let low = SpsLowConverter.run(localized).unwrap();
            let low_inner = &low.arena().inner;
            assert!(
                !low_inner.stacks.iter().any(|(_, s)| matches!(s, low::Stack::Ext(_))),
                "{fragment:?} distinct={distinct}: kont must disappear"
            );
            assert!(
                !low_inner.values.iter().any(|(_, v)| matches!(v, low::Value::Ctor(_))),
                "{fragment:?} distinct={distinct}: constructor allocations must disappear"
            );
            assert!(
                !low_inner
                    .compus
                    .iter()
                    .any(|(_, c)| matches!(c, low::Computation::CoprodMatch(_))),
                "{fragment:?} distinct={distinct}: intermediate match must disappear"
            );
        }
    }
}

#[test]
fn chained_case_of_join_collapses_bottom_up_and_prunes_dead_nullary_ctors() {
    use crate::{SpsLowConverter, low::syntax as low};

    let c_true = CtorIdx { name: CtorName::new("+True"), idx: 1 };
    let c_false = CtorIdx { name: CtorName::new("+False"), idx: 0 };

    // Models `compare -> bool/not -> bool/if` using let-bound nullary constructors in both
    // `BranchJoin` and `Full`, verifying zero Konts, zero Matches, zero Ctors, and zero Procs
    // from a single `Localizer` pass.
    for fragment in [SpsFragment::BranchJoin, SpsFragment::Full] {
        let mut fixture = Fixture::new();
        let a = fixture.def();
        let t_def = fixture.def();
        let f_def = fixture.def();
        let b1 = fixture.def();
        let b2 = fixture.def();

        let one: ValueId = Literal::Integer(IntegerLiteral::Int(1)).build(&mut fixture.arena, None);
        let zero: ValueId =
            Literal::Integer(IntegerLiteral::Int(0)).build(&mut fixture.arena, None);
        let if_true = fixture.returns(one);
        let if_false = fixture.returns(zero);
        let h1: VPatId = Hole.build(&mut fixture.arena, None);
        let h2: VPatId = Hole.build(&mut fixture.arena, None);
        let if_pat_t: VPatId = Ctor(c_true.clone(), h1).build(&mut fixture.arena, None);
        let if_pat_f: VPatId = Ctor(c_false.clone(), h2).build(&mut fixture.arena, None);
        let b2_scrut = fixture.var(b2);
        let mut if_match = SCoprodMatch {
            scrut: b2_scrut,
            arms: vec![
                Matcher { binder: if_pat_t, tail: if_true },
                Matcher { binder: if_pat_f, tail: if_false },
            ],
        }
        .build(&mut fixture.arena, None);
        if fragment == SpsFragment::BranchJoin {
            let amb = fixture.ambient();
            if_match = Let { binder: StackVar, bindee: amb, tail: if_match }
                .build(&mut fixture.arena, None);
        }
        let b2_pat: VPatId = b2.build(&mut fixture.arena, None);
        let kont_if = Kont { binder: b2_pat, body: if_match }.build(&mut fixture.arena, None);

        let f_ref1 = fixture.var(f_def);
        let t_ref1 = fixture.var(t_def);
        let not_true = fixture.returns(f_ref1);
        let not_false = fixture.returns(t_ref1);
        let h3: VPatId = Hole.build(&mut fixture.arena, None);
        let h4: VPatId = Hole.build(&mut fixture.arena, None);
        let not_pat_t: VPatId = Ctor(c_true.clone(), h3).build(&mut fixture.arena, None);
        let not_pat_f: VPatId = Ctor(c_false.clone(), h4).build(&mut fixture.arena, None);
        let b1_scrut = fixture.var(b1);
        let not_match = SCoprodMatch {
            scrut: b1_scrut,
            arms: vec![
                Matcher { binder: not_pat_t, tail: not_true },
                Matcher { binder: not_pat_f, tail: not_false },
            ],
        }
        .build(&mut fixture.arena, None);

        let t_ref2 = fixture.var(t_def);
        let f_ref2 = fixture.var(f_def);
        let cmp_true = fixture.returns(t_ref2);
        let cmp_false = fixture.returns(f_ref2);
        let a_val = fixture.var(a);
        let ten: ValueId =
            Literal::Integer(IntegerLiteral::Int(10)).build(&mut fixture.arena, None);
        let compare = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Gt),
            operands: [a_val, ten],
            when_true: cmp_true,
            when_false: cmp_false,
        }
        .build(&mut fixture.arena, None);

        let b1_pat: VPatId = b1.build(&mut fixture.arena, None);
        let body = if fragment == SpsFragment::BranchJoin {
            let not_guarded = Let { binder: StackVar, bindee: kont_if, tail: not_match }
                .build(&mut fixture.arena, None);
            let kont_not =
                Kont { binder: b1_pat, body: not_guarded }.build(&mut fixture.arena, None);
            Let { binder: StackVar, bindee: kont_not, tail: compare }
                .build(&mut fixture.arena, None)
        } else {
            let kont_not = Kont { binder: b1_pat, body: not_match }.build(&mut fixture.arena, None);
            let inner = Let { binder: StackVar, bindee: kont_not, tail: compare }
                .build(&mut fixture.arena, None);
            Let { binder: StackVar, bindee: kont_if, tail: inner }.build(&mut fixture.arena, None)
        };

        let triv1: ValueId = Triv.build(&mut fixture.arena, None);
        let t_ctor: ValueId = Ctor(c_true.clone(), triv1).build(&mut fixture.arena, None);
        let triv2: ValueId = Triv.build(&mut fixture.arena, None);
        let f_ctor: ValueId = Ctor(c_false.clone(), triv2).build(&mut fixture.arena, None);
        let body = fixture.bind(f_def, f_ctor, body);
        let body = fixture.bind(t_def, t_ctor, body);
        let a_pat: VPatId = a.build(&mut fixture.arena, None);
        let amb = fixture.ambient();
        let root = Let { binder: Cons(a_pat, StackVar), bindee: amb, tail: body }
            .build(&mut fixture.arena, None);

        let program =
            FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), fragment).unwrap();
        let localized = Localizer.run(program).unwrap();
        localized.validate().unwrap();
        let mut forms = Forms::default();
        Traversal { arena: &localized.as_program().arena().inner }
            .run(localized.as_program().root().into(), &mut forms);
        assert_eq!(forms.procedures, 0, "{fragment:?}: 1-hit chain needs no LetProc");

        let low = SpsLowConverter.run(localized).unwrap();
        let low_inner = &low.arena().inner;
        assert!(
            !low_inner.stacks.iter().any(|(_, s)| matches!(s, low::Stack::Ext(_))),
            "{fragment:?}: chained konts must disappear"
        );
        assert!(
            !low_inner.compus.iter().any(|(_, c)| matches!(c, low::Computation::CoprodMatch(_))),
            "{fragment:?}: chained matches must disappear"
        );
        assert!(
            !low_inner.values.iter().any(|(_, v)| matches!(v, low::Value::Ctor(_))),
            "{fragment:?}: dead let-bound nullary constructors must be pruned"
        );
    }
}
