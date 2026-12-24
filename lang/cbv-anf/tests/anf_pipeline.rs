use zydeco_cbv_anf::{
    AnfAtom, AnfBody, AnfJoinId, AnfOptPlan, AnfParam, AnfProgram, AnfRhs, AnfValidationError,
    AnfVarId, CbvBuilder, CbvCmpOp, CbvCtorDecl, CbvMatchArm, CbvPrimOp, CbvType, ExtractError,
    HarnessRunner, MAX_COMMUTE_ARMS, TypedCbvProgram,
};
use zydeco_stackir::passes::SpsPlan;

fn assert_all_agree(name: &str, program: &TypedCbvProgram, expected_stdout: &str) {
    let dyn_out = HarnessRunner::run_dynamics(program)
        .unwrap_or_else(|e| panic!("{name}: dynamics failed: {e}"));
    assert_eq!(dyn_out.exit_code, Some(0), "{name}: dynamics stderr: {}", dyn_out.stderr);
    assert_eq!(dyn_out.stdout, expected_stdout, "{name}: dynamics stdout");

    let (a_none, _) = HarnessRunner::run_pipeline_a(program, AnfOptPlan::None)
        .unwrap_or_else(|e| panic!("{name}: Pipeline A (None) failed: {e}"));
    assert_eq!(a_none.exit_code, Some(0), "{name}: Pipeline A (None) stderr: {}", a_none.stderr);
    assert_eq!(a_none.stdout, expected_stdout, "{name}: Pipeline A (None) stdout");

    let (a_def, _) = HarnessRunner::run_pipeline_a(program, AnfOptPlan::Default)
        .unwrap_or_else(|e| panic!("{name}: Pipeline A (Default) failed: {e}"));
    assert_eq!(a_def.exit_code, Some(0), "{name}: Pipeline A (Default) stderr: {}", a_def.stderr);
    assert_eq!(a_def.stdout, expected_stdout, "{name}: Pipeline A (Default) stdout");

    let b_out = HarnessRunner::run_pipeline_b(program, SpsPlan::Default)
        .unwrap_or_else(|e| panic!("{name}: Pipeline B failed: {e}"));
    assert_eq!(b_out.exit_code, Some(0), "{name}: Pipeline B stderr: {}", b_out.stderr);
    assert_eq!(b_out.stdout, expected_stdout, "{name}: Pipeline B stdout");
}

#[test]
fn arithmetic_and_comparisons_match_across_all_pipelines() {
    let mut b = CbvBuilder::new();
    let x = b.fresh_var("x");
    let y = b.fresh_var("y");
    let z = b.fresh_var("z");
    // x = (10 + 32) * 2 = 84; y = (x - 4) / 3 = 26; z = y % 7 = 5
    // eq(5, 5) + ne(5, 6) + lt(4, 5) + le(5, 5) + gt(6, 5) + ge(5, 5) = 6
    // result = 84 + 26 + 5 + 6 = 121
    let cmp_sum = CbvBuilder::prim(
        CbvPrimOp::Add,
        vec![
            CbvBuilder::prim(
                CbvPrimOp::Add,
                vec![
                    CbvBuilder::prim(CbvPrimOp::Eq, vec![CbvBuilder::var(z), CbvBuilder::int(5)]),
                    CbvBuilder::prim(CbvPrimOp::Ne, vec![CbvBuilder::var(z), CbvBuilder::int(6)]),
                ],
            ),
            CbvBuilder::prim(
                CbvPrimOp::Add,
                vec![
                    CbvBuilder::prim(
                        CbvPrimOp::Add,
                        vec![
                            CbvBuilder::prim(
                                CbvPrimOp::Lt,
                                vec![CbvBuilder::int(4), CbvBuilder::var(z)],
                            ),
                            CbvBuilder::prim(
                                CbvPrimOp::Le,
                                vec![CbvBuilder::var(z), CbvBuilder::int(5)],
                            ),
                        ],
                    ),
                    CbvBuilder::prim(
                        CbvPrimOp::Add,
                        vec![
                            CbvBuilder::prim(
                                CbvPrimOp::Gt,
                                vec![CbvBuilder::int(6), CbvBuilder::var(z)],
                            ),
                            CbvBuilder::prim(
                                CbvPrimOp::Ge,
                                vec![CbvBuilder::var(z), CbvBuilder::int(5)],
                            ),
                        ],
                    ),
                ],
            ),
        ],
    );
    let body = CbvBuilder::let_in(
        x,
        CbvType::Int,
        CbvBuilder::prim(
            CbvPrimOp::Mul,
            vec![
                CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::int(10), CbvBuilder::int(32)]),
                CbvBuilder::int(2),
            ],
        ),
        CbvBuilder::let_in(
            y,
            CbvType::Int,
            CbvBuilder::prim(
                CbvPrimOp::Div,
                vec![
                    CbvBuilder::prim(CbvPrimOp::Sub, vec![CbvBuilder::var(x), CbvBuilder::int(4)]),
                    CbvBuilder::int(3),
                ],
            ),
            CbvBuilder::let_in(
                z,
                CbvType::Int,
                CbvBuilder::prim(CbvPrimOp::Mod, vec![CbvBuilder::var(y), CbvBuilder::int(7)]),
                CbvBuilder::prim(
                    CbvPrimOp::Add,
                    vec![
                        CbvBuilder::prim(
                            CbvPrimOp::Add,
                            vec![CbvBuilder::var(x), CbvBuilder::var(y)],
                        ),
                        CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(z), cmp_sum]),
                    ],
                ),
            ),
        ),
    );
    let prog = b.finish(body, CbvType::Int);
    assert_all_agree("arithmetic", &prog, "121\n");
}

#[test]
fn div_and_mod_by_zero_trap_across_all_pipelines() {
    for op in [CbvPrimOp::Div, CbvPrimOp::Mod] {
        let b = CbvBuilder::new();
        let body = CbvBuilder::prim(op, vec![CbvBuilder::int(10), CbvBuilder::int(0)]);
        let prog = b.finish(body, CbvType::Int);

        let expected_msg = if op == CbvPrimOp::Div {
            "integer division by zero"
        } else {
            "integer remainder by zero"
        };

        let dyn_out = HarnessRunner::run_dynamics(&prog).unwrap();
        assert_ne!(dyn_out.exit_code, Some(0), "dynamics {op:?} must trap");
        assert!(dyn_out.stderr.contains(expected_msg), "dynamics stderr: {}", dyn_out.stderr);

        for plan in [AnfOptPlan::None, AnfOptPlan::Default] {
            let (out, _) = HarnessRunner::run_pipeline_a(&prog, plan).unwrap();
            assert_ne!(out.exit_code, Some(0), "Pipeline A ({plan:?}) {op:?} must trap");
            assert!(out.stderr.contains(expected_msg), "Pipeline A stderr: {}", out.stderr);
        }

        let b_out = HarnessRunner::run_pipeline_b(&prog, SpsPlan::Default).unwrap();
        assert_ne!(b_out.exit_code, Some(0), "Pipeline B {op:?} must trap");
        assert!(b_out.stderr.contains(expected_msg), "Pipeline B stderr: {}", b_out.stderr);
    }
}

#[test]
fn dead_trapping_div_is_preserved_under_default_opt() {
    let mut b = CbvBuilder::new();
    let dead = b.fresh_var("dead");
    let body = CbvBuilder::let_in(
        dead,
        CbvType::Int,
        CbvBuilder::prim(CbvPrimOp::Div, vec![CbvBuilder::int(1), CbvBuilder::int(0)]),
        CbvBuilder::int(42),
    );
    let prog = b.finish(body, CbvType::Int);
    let (out, _) = HarnessRunner::run_pipeline_a(&prog, AnfOptPlan::Default).unwrap();
    assert_ne!(out.exit_code, Some(0), "dead div-by-zero must not be eliminated");
    assert!(out.stderr.contains("integer division by zero"));
}

#[test]
fn fib_matches_across_all_pipelines() {
    let mut b = CbvBuilder::new();
    let fib = b.fresh_var("fib");
    let n = b.param("n", CbvType::Int);
    let fib_body = CbvBuilder::if_cmp(
        CbvCmpOp::Le,
        CbvBuilder::var(n.var),
        CbvBuilder::int(1),
        CbvBuilder::var(n.var),
        CbvBuilder::prim(
            CbvPrimOp::Add,
            vec![
                CbvBuilder::call(
                    CbvBuilder::var(fib),
                    vec![CbvBuilder::prim(
                        CbvPrimOp::Sub,
                        vec![CbvBuilder::var(n.var), CbvBuilder::int(1)],
                    )],
                ),
                CbvBuilder::call(
                    CbvBuilder::var(fib),
                    vec![CbvBuilder::prim(
                        CbvPrimOp::Sub,
                        vec![CbvBuilder::var(n.var), CbvBuilder::int(2)],
                    )],
                ),
            ],
        ),
    );
    let body = CbvBuilder::let_rec(
        fib,
        vec![n],
        CbvType::Int,
        fib_body,
        CbvBuilder::call(CbvBuilder::var(fib), vec![CbvBuilder::int(20)]),
    );
    let prog = b.finish(body, CbvType::Int);
    assert_all_agree("fib(20)", &prog, "6765\n");
}

#[test]
fn collatz_contifies_with_zero_heap_allocations() {
    let mut b = CbvBuilder::new();
    let go = b.fresh_var("go");
    let n = b.param("n", CbvType::Int);
    let steps = b.param("steps", CbvType::Int);
    let next_steps =
        CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(steps.var), CbvBuilder::int(1)]);
    let go_body = CbvBuilder::if_cmp(
        CbvCmpOp::Le,
        CbvBuilder::var(n.var),
        CbvBuilder::int(1),
        CbvBuilder::var(steps.var),
        CbvBuilder::if_cmp(
            CbvCmpOp::Eq,
            CbvBuilder::prim(CbvPrimOp::Mod, vec![CbvBuilder::var(n.var), CbvBuilder::int(2)]),
            CbvBuilder::int(0),
            CbvBuilder::call(
                CbvBuilder::var(go),
                vec![
                    CbvBuilder::prim(
                        CbvPrimOp::Div,
                        vec![CbvBuilder::var(n.var), CbvBuilder::int(2)],
                    ),
                    next_steps.clone(),
                ],
            ),
            CbvBuilder::call(
                CbvBuilder::var(go),
                vec![
                    CbvBuilder::prim(
                        CbvPrimOp::Add,
                        vec![
                            CbvBuilder::prim(
                                CbvPrimOp::Mul,
                                vec![CbvBuilder::var(n.var), CbvBuilder::int(3)],
                            ),
                            CbvBuilder::int(1),
                        ],
                    ),
                    next_steps,
                ],
            ),
        ),
    );
    let body = CbvBuilder::let_rec(
        go,
        vec![n, steps],
        CbvType::Int,
        go_body,
        CbvBuilder::call(CbvBuilder::var(go), vec![CbvBuilder::int(27), CbvBuilder::int(0)]),
    );
    let prog = b.finish(body, CbvType::Int);
    assert_all_agree("collatz(27)", &prog, "111\n");

    let (out, static_m) = HarnessRunner::run_pipeline_a(&prog, AnfOptPlan::Default).unwrap();
    assert!(static_m.recursive_join_sites >= 1, "collatz should contify: {static_m:?}");
    assert_eq!(static_m.closure_sites, 0, "collatz should have 0 closure sites: {static_m:?}");
    assert!(static_m.raw_int_bindings > 0, "collatz should promote raw Int locals: {static_m:?}");
    let rt_m = out.metrics.expect("runtime metrics");
    assert_eq!(rt_m.allocated_bytes, 0, "collatz should allocate 0 bytes: {rt_m:?}");
}

#[test]
fn multi_arg_vs_curried_write_int_effect_order_matches() {
    // Multi-arg: f(a, b, c) evaluated left-to-right, printing 1, 2, 3 then body prints 4.
    let mut b_multi = CbvBuilder::new();
    let f = b_multi.fresh_var("f");
    let a = b_multi.param("a", CbvType::Unit);
    let b_p = b_multi.param("b", CbvType::Unit);
    let c = b_multi.param("c", CbvType::Unit);
    let u1 = b_multi.fresh_var("u1");
    let u2 = b_multi.fresh_var("u2");
    let u3 = b_multi.fresh_var("u3");
    let multi_body = CbvBuilder::let_in(
        f,
        CbvType::func(vec![CbvType::Unit, CbvType::Unit, CbvType::Unit], CbvType::Unit),
        CbvBuilder::lambda(
            vec![a, b_p, c],
            CbvType::Unit,
            CbvBuilder::write_int(CbvBuilder::int(4)),
        ),
        CbvBuilder::call(
            CbvBuilder::let_in(
                u1,
                CbvType::Unit,
                CbvBuilder::write_int(CbvBuilder::int(0)),
                CbvBuilder::var(f),
            ),
            vec![
                CbvBuilder::let_in(
                    u2,
                    CbvType::Unit,
                    CbvBuilder::write_int(CbvBuilder::int(1)),
                    CbvBuilder::unit(),
                ),
                CbvBuilder::let_in(
                    u3,
                    CbvType::Unit,
                    CbvBuilder::write_int(CbvBuilder::int(2)),
                    CbvBuilder::unit(),
                ),
                CbvBuilder::write_int(CbvBuilder::int(3)),
            ],
        ),
    );
    let multi_prog = b_multi.finish(multi_body, CbvType::Unit);
    assert_all_agree("multi_arg_effects", &multi_prog, "01234");

    // Curried: g(1)(2)(3) prints 1, 5, 2, 6, 3, 7 in strict CBV order.
    let mut b_cur = CbvBuilder::new();
    let g = b_cur.fresh_var("g");
    let p1 = b_cur.param("p1", CbvType::Unit);
    let p2 = b_cur.param("p2", CbvType::Unit);
    let p3 = b_cur.param("p3", CbvType::Unit);
    let w1 = b_cur.fresh_var("w1");
    let w2 = b_cur.fresh_var("w2");
    let g_ty = CbvType::func(
        vec![CbvType::Unit],
        CbvType::func(vec![CbvType::Unit], CbvType::func(vec![CbvType::Unit], CbvType::Unit)),
    );
    let g_expr = CbvBuilder::lambda(
        vec![p1],
        CbvType::func(vec![CbvType::Unit], CbvType::func(vec![CbvType::Unit], CbvType::Unit)),
        CbvBuilder::let_in(
            w1,
            CbvType::Unit,
            CbvBuilder::write_int(CbvBuilder::int(5)),
            CbvBuilder::lambda(
                vec![p2],
                CbvType::func(vec![CbvType::Unit], CbvType::Unit),
                CbvBuilder::let_in(
                    w2,
                    CbvType::Unit,
                    CbvBuilder::write_int(CbvBuilder::int(6)),
                    CbvBuilder::lambda(
                        vec![p3],
                        CbvType::Unit,
                        CbvBuilder::write_int(CbvBuilder::int(7)),
                    ),
                ),
            ),
        ),
    );
    let cur_body = CbvBuilder::let_in(
        g,
        g_ty,
        g_expr,
        CbvBuilder::call(
            CbvBuilder::call(
                CbvBuilder::call(
                    CbvBuilder::var(g),
                    vec![CbvBuilder::write_int(CbvBuilder::int(1))],
                ),
                vec![CbvBuilder::write_int(CbvBuilder::int(2))],
            ),
            vec![CbvBuilder::write_int(CbvBuilder::int(3))],
        ),
    );
    let cur_prog = b_cur.finish(cur_body, CbvType::Unit);
    assert_all_agree("curried_effects", &cur_prog, "152637");
}

#[test]
fn sums_and_nested_matches_with_nontail_join_match_all_pipelines() {
    let mut b = CbvBuilder::new();
    let opt = b.add_data(
        "Opt",
        vec![
            CbvCtorDecl { name: "None".to_owned(), payload: CbvType::Unit },
            CbvCtorDecl { name: "Some".to_owned(), payload: CbvType::Int },
        ],
    );
    let opt_opt = b.add_data(
        "OptOpt",
        vec![
            CbvCtorDecl { name: "Empty".to_owned(), payload: CbvType::Unit },
            CbvCtorDecl { name: "Wrap".to_owned(), payload: CbvType::Data(opt) },
        ],
    );
    let u = b.fresh_var("u");
    let v = b.fresh_var("v");
    let inner_u = b.fresh_var("inner_u");
    let x = b.fresh_var("x");
    let nested = CbvBuilder::match_data(
        opt_opt,
        CbvBuilder::ctor(opt_opt, 1, CbvBuilder::ctor(opt, 1, CbvBuilder::int(20))),
        vec![
            CbvMatchArm { ctor_idx: 0, binder: u, body: CbvBuilder::int(0) },
            CbvMatchArm {
                ctor_idx: 1,
                binder: v,
                body: CbvBuilder::match_data(
                    opt,
                    CbvBuilder::var(v),
                    vec![
                        CbvMatchArm { ctor_idx: 0, binder: inner_u, body: CbvBuilder::int(1) },
                        CbvMatchArm {
                            ctor_idx: 1,
                            binder: x,
                            body: CbvBuilder::prim(
                                CbvPrimOp::Mul,
                                vec![CbvBuilder::var(x), CbvBuilder::int(2)],
                            ),
                        },
                    ],
                ),
            },
        ],
    );
    // Non-tail match bound to `res` tests local join point emission without duplicating `res + 2`.
    let res = b.fresh_var("res");
    let body = CbvBuilder::let_in(
        res,
        CbvType::Int,
        nested,
        CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(res), CbvBuilder::int(2)]),
    );
    let prog = b.finish(body, CbvType::Int);
    assert_all_agree("nested_match", &prog, "42\n");
}

#[test]
fn single_call_of_join_commuting_eliminates_closures() {
    for (flag, expected) in [(1, "7\n"), (0, "99\n")] {
        let mut b = CbvBuilder::new();
        let c = b.fresh_var("c");
        let b_flag = b.fresh_var("b_flag");
        let x1 = b.param("x1", CbvType::Int);
        let x2 = b.param("x2", CbvType::Int);
        let body = CbvBuilder::let_in(
            c,
            CbvType::Int,
            CbvBuilder::int(99),
            CbvBuilder::let_in(
                b_flag,
                CbvType::Int,
                CbvBuilder::prim(CbvPrimOp::Mul, vec![CbvBuilder::int(flag), CbvBuilder::int(1)]),
                CbvBuilder::call(
                    CbvBuilder::if_cmp(
                        CbvCmpOp::Eq,
                        CbvBuilder::var(b_flag),
                        CbvBuilder::int(1),
                        CbvBuilder::lambda(vec![x1.clone()], CbvType::Int, CbvBuilder::var(x1.var)),
                        CbvBuilder::lambda(vec![x2], CbvType::Int, CbvBuilder::var(c)),
                    ),
                    vec![CbvBuilder::int(7)],
                ),
            ),
        );
        // Prevent constant folding on `b_flag` by deriving it from `WriteInt`? Wait: if `b_flag`
        // is constant-folded, the branch disappears too; use a non-const parameter of an outer
        // helper so the `if` stays live at commute time!
        let prog = b.finish(body, CbvType::Int);
        assert_all_agree(&format!("commute_const_{flag}"), &prog, expected);

        let (def_out, def_m) = HarnessRunner::run_pipeline_a(&prog, AnfOptPlan::Default).unwrap();
        assert_eq!(def_m.closure_sites, 0, "expected 0 closures: {def_m:?}");
        assert_eq!(def_m.indirect_calls, 0, "expected 0 indirect calls: {def_m:?}");
        assert_eq!(def_out.metrics.unwrap().allocated_bytes, 0);
    }

    // Now test with a truly dynamic branch parameter (non-foldable `IfCmp`) so Single-Call-of-Join
    // commuting itself must fire!
    let mut b = CbvBuilder::new();
    let pick = b.fresh_var("pick");
    let flag = b.param("flag", CbvType::Int);
    let c = b.param("c", CbvType::Int);
    let x1 = b.param("x1", CbvType::Int);
    let x2 = b.param("x2", CbvType::Int);
    let pick_body = CbvBuilder::call(
        CbvBuilder::if_cmp(
            CbvCmpOp::Eq,
            CbvBuilder::var(flag.var),
            CbvBuilder::int(1),
            CbvBuilder::lambda(vec![x1.clone()], CbvType::Int, CbvBuilder::var(x1.var)),
            CbvBuilder::lambda(vec![x2], CbvType::Int, CbvBuilder::var(c.var)),
        ),
        vec![CbvBuilder::int(7)],
    );
    let body = CbvBuilder::let_rec(
        pick,
        vec![flag, c],
        CbvType::Int,
        pick_body,
        CbvBuilder::prim(
            CbvPrimOp::Add,
            vec![
                CbvBuilder::call(
                    CbvBuilder::var(pick),
                    vec![CbvBuilder::int(1), CbvBuilder::int(99)],
                ),
                CbvBuilder::call(
                    CbvBuilder::var(pick),
                    vec![CbvBuilder::int(0), CbvBuilder::int(99)],
                ),
            ],
        ),
    );
    let prog = b.finish(body, CbvType::Int);
    assert_all_agree("commute_dynamic", &prog, "106\n");

    let (none_out, none_m) = HarnessRunner::run_pipeline_a(&prog, AnfOptPlan::None).unwrap();
    let (def_out, def_m) = HarnessRunner::run_pipeline_a(&prog, AnfOptPlan::Default).unwrap();
    assert!(none_m.closure_sites > 0, "None should retain closure sites: {none_m:?}");
    assert!(none_out.metrics.unwrap().allocated_bytes > 0, "None should allocate closure");
    assert_eq!(def_m.closure_sites, 0, "Default should eliminate closures: {def_m:?}");
    assert_eq!(def_m.indirect_calls, 0, "Default should eliminate indirect calls: {def_m:?}");
    assert_eq!(def_out.metrics.unwrap().allocated_bytes, 0, "Default should allocate 0 bytes");
}

#[test]
fn wide_dispatch_exceeding_commute_limit_retains_closures() {
    assert_eq!(MAX_COMMUTE_ARMS, 4);
    let mut b = CbvBuilder::new();
    let dispatch = b.fresh_var("dispatch");
    let tag = b.param("tag", CbvType::Int);
    let c = b.param("c", CbvType::Int);
    let mk_arm = |b: &mut CbvBuilder, k: i64| {
        let x = b.param("x", CbvType::Int);
        CbvBuilder::lambda(
            vec![x.clone()],
            CbvType::Int,
            CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(x.var), CbvBuilder::int(k)]),
        )
    };
    let arm1 = mk_arm(&mut b, 1);
    let arm2 = mk_arm(&mut b, 2);
    let arm3 = mk_arm(&mut b, 3);
    let arm4 = mk_arm(&mut b, 4);
    let x5 = b.param("x5", CbvType::Int);
    let arm5 = CbvBuilder::lambda(vec![x5], CbvType::Int, CbvBuilder::var(c.var));
    // 5-way nested if dispatch (> MAX_COMMUTE_ARMS = 4) returning closures joined at one call.
    let choose = CbvBuilder::if_cmp(
        CbvCmpOp::Eq,
        CbvBuilder::var(tag.var),
        CbvBuilder::int(1),
        arm1,
        CbvBuilder::if_cmp(
            CbvCmpOp::Eq,
            CbvBuilder::var(tag.var),
            CbvBuilder::int(2),
            arm2,
            CbvBuilder::if_cmp(
                CbvCmpOp::Eq,
                CbvBuilder::var(tag.var),
                CbvBuilder::int(3),
                arm3,
                CbvBuilder::if_cmp(
                    CbvCmpOp::Eq,
                    CbvBuilder::var(tag.var),
                    CbvBuilder::int(4),
                    arm4,
                    arm5,
                ),
            ),
        ),
    );
    let dispatch_body = CbvBuilder::call(choose, vec![CbvBuilder::int(10)]);
    let body = CbvBuilder::let_rec(
        dispatch,
        vec![tag, c],
        CbvType::Int,
        dispatch_body,
        CbvBuilder::prim(
            CbvPrimOp::Add,
            vec![
                CbvBuilder::call(
                    CbvBuilder::var(dispatch),
                    vec![CbvBuilder::int(2), CbvBuilder::int(50)],
                ),
                CbvBuilder::call(
                    CbvBuilder::var(dispatch),
                    vec![CbvBuilder::int(5), CbvBuilder::int(50)],
                ),
            ],
        ),
    );
    let prog = b.finish(body, CbvType::Int);
    // Wait: prevent inlining `dispatch` by calling it 2x with > MAX_INLINE_COST body.
    assert_all_agree("wide_dispatch_5", &prog, "62\n");
    let (_, def_m) = HarnessRunner::run_pipeline_a(&prog, AnfOptPlan::Default).unwrap();
    assert!(
        def_m.indirect_calls > 0,
        "5-arm dispatch must exceed MAX_COMMUTE_ARMS and keep indirect call: {def_m:?}"
    );
}

fn build_gc_churn_body(
    b: &mut CbvBuilder, churn: zydeco_cbv_anf::CbvVarId, n: &zydeco_cbv_anf::CbvParam,
    acc: &zydeco_cbv_anf::CbvParam, list_ty: zydeco_cbv_anf::CbvDataId,
) -> zydeco_cbv_anf::CbvExpr {
    let head = b.fresh_var("head");
    let rest = b.fresh_var("rest");
    let u = b.fresh_var("u");
    let pair = b.fresh_var("pair");
    // Build a live linked list of length `n` (> 256 KiB nursery), then return its head tag
    // so neither DCE nor tuple-projection folding can eliminate the allocations.
    CbvBuilder::if_cmp(
        CbvCmpOp::Le,
        CbvBuilder::var(n.var),
        CbvBuilder::int(0),
        CbvBuilder::match_data(
            list_ty,
            CbvBuilder::var(acc.var),
            vec![
                CbvMatchArm { ctor_idx: 0, binder: u, body: CbvBuilder::int(0) },
                CbvMatchArm {
                    ctor_idx: 1,
                    binder: pair,
                    body: CbvBuilder::let_in(
                        head,
                        CbvType::Int,
                        CbvBuilder::proj(CbvBuilder::var(pair), 0),
                        CbvBuilder::let_in(
                            rest,
                            CbvType::Data(list_ty),
                            CbvBuilder::proj(CbvBuilder::var(pair), 1),
                            CbvBuilder::var(head),
                        ),
                    ),
                },
            ],
        ),
        CbvBuilder::call(
            CbvBuilder::var(churn),
            vec![
                CbvBuilder::prim(CbvPrimOp::Sub, vec![CbvBuilder::var(n.var), CbvBuilder::int(1)]),
                CbvBuilder::ctor(
                    list_ty,
                    1,
                    CbvBuilder::tuple(vec![CbvBuilder::var(n.var), CbvBuilder::var(acc.var)]),
                ),
            ],
        ),
    )
}

fn build_gc_closures_program() -> TypedCbvProgram {
    let mut b = CbvBuilder::new();
    let list_ty = b.add_data("List", Vec::new());
    b.set_data_ctors(
        list_ty,
        vec![
            CbvCtorDecl { name: "Nil".to_owned(), payload: CbvType::Unit },
            CbvCtorDecl {
                name: "Cons".to_owned(),
                payload: CbvType::Tuple(vec![CbvType::Int, CbvType::Data(list_ty)]),
            },
        ],
    );
    let churn = b.fresh_var("churn");
    let n = b.param("n", CbvType::Int);
    let acc = b.param("acc", CbvType::Data(list_ty));
    let churn_body = build_gc_churn_body(&mut b, churn, &n, &acc, list_ty);

    let tup = b.fresh_var("tup");
    let a = b.fresh_var("a");
    let d = b.fresh_var("d");
    let cl1 = b.fresh_var("cl1");
    let cl3 = b.fresh_var("cl3");
    let x1 = b.param("x1", CbvType::Int);
    let x3 = b.param("x3", CbvType::Int);
    let after1 = b.fresh_var("after1");
    let after2 = b.fresh_var("after2");
    let invoke = b.fresh_var("invoke");
    let f_p = b.param("f", CbvType::func(vec![CbvType::Int], CbvType::Int));
    let arg_p = b.param("arg", CbvType::Int);
    let nil = || CbvBuilder::ctor(list_ty, 0, CbvBuilder::unit());
    let add = |l, r| CbvBuilder::prim(CbvPrimOp::Add, vec![l, r]);
    let int_fn = CbvType::func(vec![CbvType::Int], CbvType::Int);
    let cl1_expr = CbvBuilder::lambda(
        vec![x1.clone()],
        CbvType::Int,
        add(CbvBuilder::proj(CbvBuilder::var(tup), 0), CbvBuilder::var(x1.var)),
    );
    let cl3_expr = CbvBuilder::lambda(
        vec![x3.clone()],
        CbvType::Int,
        add(
            add(CbvBuilder::proj(CbvBuilder::var(tup), 1), CbvBuilder::var(a)),
            add(CbvBuilder::var(d), CbvBuilder::var(x3.var)),
        ),
    );
    let invoke_expr = CbvBuilder::lambda(
        vec![f_p.clone(), arg_p.clone()],
        CbvType::Int,
        CbvBuilder::call(CbvBuilder::var(f_p.var), vec![CbvBuilder::var(arg_p.var)]),
    );
    let result = add(
        CbvBuilder::call(CbvBuilder::var(invoke), vec![CbvBuilder::var(cl1), CbvBuilder::int(5)]),
        add(
            CbvBuilder::call(
                CbvBuilder::var(invoke),
                vec![CbvBuilder::var(cl3), CbvBuilder::int(1)],
            ),
            add(CbvBuilder::var(after1), CbvBuilder::var(after2)),
        ),
    );
    let body = CbvBuilder::let_rec(
        churn,
        vec![n, acc],
        CbvType::Int,
        churn_body,
        CbvBuilder::let_in(
            tup,
            CbvType::Tuple(vec![CbvType::Int, CbvType::Int]),
            CbvBuilder::tuple(vec![CbvBuilder::int(10), CbvBuilder::int(20)]),
            CbvBuilder::let_in(
                a,
                CbvType::Int,
                CbvBuilder::int(3),
                CbvBuilder::let_in(
                    d,
                    CbvType::Int,
                    CbvBuilder::int(4),
                    CbvBuilder::let_in(
                        cl1,
                        int_fn.clone(),
                        cl1_expr,
                        CbvBuilder::let_in(
                            cl3,
                            int_fn.clone(),
                            cl3_expr,
                            CbvBuilder::let_in(
                                invoke,
                                CbvType::func(vec![int_fn, CbvType::Int], CbvType::Int),
                                invoke_expr,
                                CbvBuilder::let_in(
                                    after1,
                                    CbvType::Int,
                                    CbvBuilder::call(
                                        CbvBuilder::var(churn),
                                        vec![CbvBuilder::int(12000), nil()],
                                    ),
                                    CbvBuilder::let_in(
                                        after2,
                                        CbvType::Int,
                                        CbvBuilder::call(
                                            CbvBuilder::var(churn),
                                            vec![CbvBuilder::int(12000), nil()],
                                        ),
                                        result,
                                    ),
                                ),
                            ),
                        ),
                    ),
                ),
            ),
        ),
    );
    b.finish(body, CbvType::Int)
}

#[test]
fn heap_closures_survive_forced_nursery_gc_collections() {
    // cl1(5) = 15; cl3(1) = 28; after1 = 1; after2 = 1; sum = 45.
    let prog = build_gc_closures_program();
    assert_all_agree("gc_closures", &prog, "45\n");

    for plan in [AnfOptPlan::None, AnfOptPlan::Default] {
        let (out, _) = HarnessRunner::run_pipeline_a(&prog, plan).unwrap();
        let metrics = out.metrics.expect("metrics");
        assert!(
            metrics.collections >= 1,
            "expected forced nursery GC collections under {plan:?}, got {metrics:?}"
        );
    }
}

#[test]
fn extracts_zydeco_cbv_blocks_and_runs_both_pipelines() {
    let source = r#"
do _ <- @[cbv] (
  let VType = @(intrinsic(vtype)) that
  let Int : VType = @(intrinsic(int)) that
  let Unit : VType = @(intrinsic(unit)) that
  def Nat : VType = data | +Zero : Unit | +Succ : Nat end that
  let fix to_zero (n : Nat) : Int =
    match n
    | +Zero(_) => 42
    | +Succ(k) => to_zero k
    end
  in
  let pair = fn (x : Int) (y : Int) => y in
  let curried = fn (x : Int) => fn (y : Int) => x in
  let _unused = pair 1 2 in
  let _unused2 = curried 10 20 in
  to_zero +Succ(+Succ(+Zero(())))
);
ret ()
"#;
    let prog = TypedCbvProgram::from_cbv_source(source).expect("valid cbv block");
    assert_eq!(prog.result_ty, CbvType::Int);
    assert_eq!(prog.datas.len(), 1);
    assert_all_agree("extracted_cbv", &prog, "42\n");
}

#[test]
fn rejects_invalid_anf_join_and_scope_invariants() {
    let mk_prog = |body: AnfBody| AnfProgram {
        datas: Vec::new(),
        body,
        result_ty: CbvType::Int,
        next_var: 100,
        next_join: 100,
    };

    // 1. Cross-closure join jump.
    let cross_closure = mk_prog(AnfBody::LetJoin {
        join: AnfJoinId(0),
        recursive: false,
        params: vec![AnfParam { var: AnfVarId(0), ty: CbvType::Int }],
        body: Box::new(AnfBody::Return(AnfAtom::Var(AnfVarId(0)))),
        tail: Box::new(AnfBody::Let {
            binder: AnfVarId(1),
            ty: CbvType::func(vec![CbvType::Int], CbvType::Int),
            rhs: AnfRhs::Closure {
                params: vec![AnfParam { var: AnfVarId(2), ty: CbvType::Int }],
                ret_ty: CbvType::Int,
                body: Box::new(AnfBody::Jump {
                    join: AnfJoinId(0),
                    args: vec![AnfAtom::Var(AnfVarId(2))],
                }),
            },
            tail: Box::new(AnfBody::TailCall {
                callee: AnfAtom::Var(AnfVarId(1)),
                args: vec![AnfAtom::Int(7)],
            }),
        }),
    });
    assert_eq!(
        cross_closure.validate(),
        Err(AnfValidationError::CrossClosureJoinJump(AnfJoinId(0)))
    );

    // 2. Join arity mismatch.
    let arity_mismatch = mk_prog(AnfBody::LetJoin {
        join: AnfJoinId(0),
        recursive: false,
        params: vec![
            AnfParam { var: AnfVarId(0), ty: CbvType::Int },
            AnfParam { var: AnfVarId(1), ty: CbvType::Int },
        ],
        body: Box::new(AnfBody::Return(AnfAtom::Var(AnfVarId(0)))),
        tail: Box::new(AnfBody::Jump { join: AnfJoinId(0), args: vec![AnfAtom::Int(1)] }),
    });
    assert_eq!(
        arity_mismatch.validate(),
        Err(AnfValidationError::JoinArityMismatch { join: AnfJoinId(0), expected: 2, found: 1 })
    );

    // 3. Non-recursive join self jump.
    let nonrec_self = mk_prog(AnfBody::LetJoin {
        join: AnfJoinId(0),
        recursive: false,
        params: vec![AnfParam { var: AnfVarId(0), ty: CbvType::Int }],
        body: Box::new(AnfBody::Jump { join: AnfJoinId(0), args: vec![AnfAtom::Var(AnfVarId(0))] }),
        tail: Box::new(AnfBody::Jump { join: AnfJoinId(0), args: vec![AnfAtom::Int(1)] }),
    });
    assert_eq!(
        nonrec_self.validate(),
        Err(AnfValidationError::NonRecursiveJoinSelfJump(AnfJoinId(0)))
    );

    // 4. Out-of-scope / unbound join jump.
    let unbound_join = mk_prog(AnfBody::Jump { join: AnfJoinId(42), args: vec![] });
    assert_eq!(unbound_join.validate(), Err(AnfValidationError::UnboundJoin(AnfJoinId(42))));

    // 5. Unbound variable.
    let unbound_var = mk_prog(AnfBody::Return(AnfAtom::Var(AnfVarId(99))));
    assert_eq!(unbound_var.validate(), Err(AnfValidationError::UnboundVariable(AnfVarId(99))));
}

#[test]
fn rejects_unsupported_cbv_source_forms() {
    // Missing @[cbv] block.
    assert!(matches!(
        TypedCbvProgram::from_cbv_source("ret ()"),
        Err(ExtractError::MissingCbvBlock)
    ));

    // Multiple @[cbv] blocks.
    let multi = "do _ <- @[cbv] (1); do _ <- @[cbv] (2); ret ()";
    assert!(matches!(
        TypedCbvProgram::from_cbv_source(multi),
        Err(ExtractError::MultipleCbvBlocks)
    ));

    // Codata / comatch.
    let codata = r#"
do _ <- @[cbv] (
  let VType = @(intrinsic(vtype)) that
  let Int : VType = @(intrinsic(int)) that
  let Fn : VType = codata | .at : Int -> Int end that
  ((comatch | .at => fn (n : Int) => n end) : Fn)
);
ret ()
"#;
    assert!(matches!(
        TypedCbvProgram::from_cbv_source(codata),
        Err(ExtractError::UnsupportedType(_)
            | ExtractError::UnsupportedForm(_)
            | ExtractError::TypeCheck(_))
    ));

    // Polymorphism.
    let poly = r#"
do _ <- @[cbv] (
  let VType = @(intrinsic(vtype)) that
  let Int : VType = @(intrinsic(int)) that
  let id = fn (X : VType) (x : X) => x in
  id Int 5
);
ret ()
"#;
    assert!(matches!(
        TypedCbvProgram::from_cbv_source(poly),
        Err(ExtractError::UnsupportedType(_) | ExtractError::UnsupportedForm(_))
    ));

    // Named record / projection.
    let record = r#"
do _ <- @[cbv] (
  let VType = @(intrinsic(vtype)) that
  let Int : VType = @(intrinsic(int)) that
  let r = (#x = 7) in
  r/x
);
ret ()
"#;
    assert!(matches!(
        TypedCbvProgram::from_cbv_source(record),
        Err(ExtractError::UnsupportedType(_) | ExtractError::UnsupportedForm(_))
    ));

    // Partial application of curried-vs-grouped function fails cleanly.
    let partial = r#"
do _ <- @[cbv] (
  let VType = @(intrinsic(vtype)) that
  let Int : VType = @(intrinsic(int)) that
  let f = fn (x : Int) (y : Int) => x in
  f 1
);
ret ()
"#;
    assert!(matches!(
        TypedCbvProgram::from_cbv_source(partial),
        Err(ExtractError::PartialApplication | ExtractError::TypeCheck(_))
    ));
}
