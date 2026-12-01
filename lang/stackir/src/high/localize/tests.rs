use super::*;
use crate::scheme::SpsScheme;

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

    fn localize(self, root: CompuId, scheme: SpsScheme) -> Forms {
        let program = FragmentProgram::try_new(SpsProgram::new(self.arena, root), scheme).unwrap();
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
    let forms = fixture.localize(root, SpsScheme::BranchJoin);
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
    let forms = fixture.localize(root, SpsScheme::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 0, recursive_procedures: 0, calls: 0, forces: 1, fixes: 0 }
    );

    let mut fixture = Fixture::new();
    let root = fixture.unit_procedure(|fixture, _| fixture.returns_unit());
    let forms = fixture.localize(root, SpsScheme::BranchJoin);
    assert_eq!(forms, Forms::default());
}

#[test]
fn closed_closures_localize_under_closures_and_escaping_fixed_points() {
    use crate::{SpsLowConverter, low::syntax as low};

    for scheme in [SpsScheme::BranchJoin, SpsScheme::Duplicating, SpsScheme::Full] {
        let mut fixture = Fixture::new();
        let root = fixture.unit_procedure(|fixture, x| {
            let ambient = fixture.ambient();
            let call = fixture.call(x, ambient);
            let thunk = fixture.closure(call);
            fixture.returns(thunk)
        });
        let program =
            FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), scheme).unwrap();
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
    let forms = fixture.localize(root, SpsScheme::BranchJoin);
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
        FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), SpsScheme::BranchJoin)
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
    let forms = fixture.localize(root, SpsScheme::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 1, recursive_procedures: 1, calls: 2, forces: 0, fixes: 0 }
    );
}

#[test]
fn capturing_closures_called_under_closures_or_escaping_fixed_points_stay_bound() {
    // Direct capture: `let y = () in let x = { • -> • @ y } in • @ { • -> x ! • }`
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
    let forms = fixture.localize(root, SpsScheme::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 0, recursive_procedures: 0, calls: 0, forces: 1, fixes: 0 }
    );

    // Transitive capture: `g` captures `y`, `f` calls `g`, closure calls `f` -> neither localizes.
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
    let forms = fixture.localize(root, SpsScheme::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 0, recursive_procedures: 0, calls: 0, forces: 2, fixes: 0 }
    );

    // Escaping dependency: `g` is closed but escapes as a value, so `f` (which calls `g`) is open
    // and cannot localize under a closure.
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
        let pair = VCons::new(vec![g_val, thunk], ProductLayout { arity: 2 })
            .build(&mut fixture.arena, None);
        let tail = fixture.returns(pair);
        fixture.bind(f, f_closure, tail)
    });
    let forms = fixture.localize(root, SpsScheme::BranchJoin);
    assert_eq!(
        forms,
        Forms { procedures: 0, recursive_procedures: 0, calls: 0, forces: 2, fixes: 0 }
    );

    // Capturing `x` called under an escaping `SFix` stays bound.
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
    let forms = fixture.localize(root, SpsScheme::BranchJoin);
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
    let forms = fixture.localize(root, SpsScheme::BranchJoin);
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
    let forms = fixture.localize(root, SpsScheme::BranchJoin);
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
    let forms = fixture.localize(root, SpsScheme::Full);
    assert_eq!(
        forms,
        Forms { procedures: 1, recursive_procedures: 0, calls: 2, forces: 0, fixes: 0 }
    );
}

#[test]
fn sibling_branches_reusing_def_ids_resolve_dependencies_lexically() {
    use crate::SpsLowConverter;

    // Arm 0 binds `shared_def` as an open closure capturing `cap` (or a value), and `f` calls it
    // under a permanent escaping closure; Arm 1 binds the SAME `DefId` as a value-closed closure.
    // Lexical scope resolution must keep Arm 0's `f` unlocalized while localizing Arm 1's closure.
    for arm0_is_open_closure in [false, true] {
        let mut fixture = Fixture::new();
        let shared_def = fixture.def();
        let cap = fixture.def();
        let f = fixture.def();
        let g = fixture.def();

        let arm0 = if arm0_is_open_closure {
            // let shared_def = { ret cap } in
            // let f = { shared_def ! • } in
            // let esc = { f ! • } in ret esc
            let cap_val = cap.build(&mut fixture.arena, None);
            let h_body = fixture.returns(cap_val);
            let h_closure = fixture.closure(h_body);
            let amb = fixture.ambient();
            let f_body = fixture.call(shared_def, amb);
            let f_closure = fixture.closure(f_body);
            let amb = fixture.ambient();
            let esc_body = fixture.call(f, amb);
            let esc = fixture.closure(esc_body);
            let ret_esc = fixture.returns(esc);
            let bind_f = fixture.bind(f, f_closure, ret_esc);
            let bind_h = fixture.bind(shared_def, h_closure, bind_f);
            let unit = Triv.build(&mut fixture.arena, None);
            fixture.bind(cap, unit, bind_h)
        } else {
            // let shared_def = () in
            // let f = { ret shared_def } in
            // let esc = { f ! • } in ret esc
            let val = shared_def.build(&mut fixture.arena, None);
            let f_body = fixture.returns(val);
            let f_closure = fixture.closure(f_body);
            let amb = fixture.ambient();
            let esc_body = fixture.call(f, amb);
            let esc = fixture.closure(esc_body);
            let ret_esc = fixture.returns(esc);
            let bind_f = fixture.bind(f, f_closure, ret_esc);
            let unit = Triv.build(&mut fixture.arena, None);
            fixture.bind(shared_def, unit, bind_f)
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
            FragmentProgram::try_new(SpsProgram::new(fixture.arena, root), SpsScheme::BranchJoin)
                .unwrap();
        let localized = Localizer.run(program).unwrap();
        localized.validate().unwrap();
        let mut forms = Forms::default();
        Traversal { arena: &localized.as_program().arena().inner }
            .run(localized.as_program().root().into(), &mut forms);
        // Only Arm 1's closed `shared_def` localizes; Arm 0's open `f` (and `shared_def` when
        // open-closure) stays bound because it is called under an escaping closure.
        assert_eq!(forms.procedures, 1, "arm0_is_open_closure={arm0_is_open_closure}: {forms:?}");
        assert_eq!(forms.calls, 1, "arm0_is_open_closure={arm0_is_open_closure}: {forms:?}");
        SpsLowConverter.run(localized).unwrap();
    }
}
