use std::path::PathBuf;
use std::process::{Command, Output};
use std::sync::OnceLock;
use tempfile::TempDir;
use zydeco_abi::BENCH_METRICS_ENV;
use zydeco_cranelift::{Emitter, NativeEntry, NativeTarget};
use zydeco_stackir::low::representation::RepresentationStrategy;
use zydeco_stackir::low::syntax::*;
use zydeco_stackir::protocol::ValueProtocol;
use zydeco_stackir::{SpsFragment, SpsLowProgram};

struct RuntimeArchive {
    _dir: TempDir,
    process_lib: PathBuf,
    main_shim: PathBuf,
}

static RUNTIME: OnceLock<RuntimeArchive> = OnceLock::new();

fn repo_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..").canonicalize().unwrap()
}

fn runtime() -> &'static RuntimeArchive {
    RUNTIME.get_or_init(|| {
        let dir = tempfile::tempdir().unwrap();
        let manifest = repo_root().join("runtime/Cargo.toml");
        let output = Command::new("cargo")
            .args(["build", "--manifest-path"])
            .arg(&manifest)
            .args(["--lib", "--target-dir"])
            .arg(dir.path())
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "building runtime archive failed:\nstdout: {}\nstderr: {}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        let process_lib = dir.path().join("debug/libzydeco_runtime.a");
        assert!(process_lib.is_file(), "missing archive at {}", process_lib.display());
        let main_c = dir.path().join("main_shim.c");
        let main_shim = dir.path().join("main_shim.o");
        std::fs::write(
            &main_c,
            "extern void zydeco_clif_run_process(void);\nint main(void) { zydeco_clif_run_process(); return 0; }\n",
        )
        .unwrap();
        let status =
            Command::new("cc").args(["-c"]).arg(&main_c).arg("-o").arg(&main_shim).status().unwrap();
        assert!(status.success(), "failed to compile main_shim.c");
        RuntimeArchive { _dir: dir, process_lib, main_shim }
    })
}

#[derive(Debug, Default)]
struct BenchMetrics {
    allocated_bytes: u64,
    collections: u64,
}

impl BenchMetrics {
    fn parse(raw: &str) -> Self {
        let mut metrics = Self::default();
        let trimmed = raw.trim().trim_start_matches('{').trim_end_matches('}');
        for pair in trimmed.split(',') {
            let Some((key, val)) = pair.split_once(':') else { continue };
            let key = key.trim().trim_matches('"');
            let val: u64 = val.trim().parse().unwrap_or(0);
            match key {
                | "allocated_bytes" => metrics.allocated_bytes = val,
                | "collections" => metrics.collections = val,
                | _ => {}
            }
        }
        metrics
    }
}

fn compile_and_run(
    program: &SpsLowProgram, strategy: RepresentationStrategy,
) -> (Output, BenchMetrics) {
    let rt = runtime();
    let target = NativeTarget::host().unwrap();
    let artifact = Emitter::new(program, target)
        .with_entry(NativeEntry::Process)
        .with_representation(strategy)
        .run()
        .unwrap();
    let dir = tempfile::tempdir().unwrap();
    let obj = dir.path().join("mod.o");
    std::fs::write(&obj, &artifact.object).unwrap();
    let exe = dir.path().join("prog");
    let mut cmd = Command::new("cc");
    cmd.arg(&obj).arg(&rt.main_shim).arg(&rt.process_lib);
    #[cfg(target_os = "linux")]
    cmd.args(["-lpthread", "-ldl", "-lm"]);
    cmd.arg("-o").arg(&exe);
    let link = cmd.output().unwrap();
    assert!(
        link.status.success(),
        "link failed:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&link.stdout),
        String::from_utf8_lossy(&link.stderr)
    );
    let metrics_path = dir.path().join("metrics.json");
    let output = Command::new(&exe).env(BENCH_METRICS_ENV, &metrics_path).output().unwrap();
    let raw = std::fs::read_to_string(&metrics_path).unwrap_or_default();
    let metrics = BenchMetrics::parse(&raw);
    (output, metrics)
}

fn assert_run_ok(output: &Output) {
    assert!(
        output.status.success(),
        "program exited with {:?}\nstdout: {}\nstderr: {}",
        output.status.code(),
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

fn exit_with(arena: &mut SpsLowArena, code: i64) -> CompuId {
    let code_val = Literal::Integer(IntegerLiteral::Int(code)).build(arena, None);
    let stack = StackVar.build(arena, None);
    let stack = Cons(code_val, stack).build(arena, None);
    ExternCall { function: ExternalFunction::Host(BuiltinValueRole::Exit.into()), stack }
        .build(arena, None)
}

fn typed_var_pat(arena: &mut SpsLowArena, def: DefId, prim: PrimitiveType) -> VPatId {
    let pat = def.build(arena, None);
    arena.inner.pattern_protocols.insert_new(pat, ValueProtocol::Primitive(prim));
    pat
}

fn build_let_args(arena: &mut SpsLowArena, pats: &[VPatId], mut tail: CompuId) -> CompuId {
    for &pat in pats.iter().rev() {
        let bindee = StackVar.build(arena, None);
        tail = LetArg { binder: Cons(pat, StackVar), bindee, tail }.build(arena, None);
    }
    tail
}

fn push_args(arena: &mut SpsLowArena, vals: &[ValueId], mut rest: StackId) -> StackId {
    for &val in vals.iter().rev() {
        rest = Cons(val, rest).build(arena, None);
    }
    rest
}

fn guard_branch(arena: &mut SpsLowArena, tail: CompuId) -> CompuId {
    let bindee = StackVar.build(arena, None);
    LetStack { binder: StackVar, bindee, tail }.build(arena, None)
}

fn wrap_in_closure_entry(arena: &mut SpsLowArena, body: CompuId) -> CompuId {
    let k = arena.admin.fresh_def();
    let code = Block {
        label: k,
        entry: EntryParameters::Closure { environment: Hole.build(arena, None) },
        body,
    }
    .build(arena, None);
    Jump {
        target: code,
        argument: EntryArgument::Closure { environment: Triv.build(arena, None) },
        stack: StackVar.build(arena, None),
    }
    .build(arena, None)
}

fn push_continuation(
    arena: &mut SpsLowArena, result_pat: VPatId, env_pat: VPatId, env_val: ValueId, body: CompuId,
    ambient: StackId,
) -> StackId {
    let k = arena.admin.fresh_def();
    let code = Block {
        label: k,
        entry: EntryParameters::Continuation { result: result_pat, environment: env_pat },
        body,
    }
    .build(arena, None);
    let residual = Cons(env_val, ambient).build(arena, None);
    ContinuationPackage { code, residual }.build(arena, None)
}

fn resume_continuation(arena: &mut SpsLowArena, result: ValueId) -> CompuId {
    let k = arena.admin.fresh_def();
    let jump = Jump {
        target: k.build(arena, None),
        argument: EntryArgument::Continuation { result },
        stack: StackVar.build(arena, None),
    }
    .build(arena, None);
    OpenContinuation {
        package: StackVar.build(arena, None),
        code: k.build(arena, None),
        body: jump,
    }
    .build(arena, None)
}

#[test]
fn closed_label_non_tail_int64_and_float64_elide_call_boxes() {
    const ITERS: i64 = 2000;
    let mut arena = SpsLowArena::default();
    let [label, n, acc_i, acc_f, status] = std::array::from_fn(|_| arena.admin.fresh_def());
    let pat_n = typed_var_pat(&mut arena, n, PrimitiveType::Integer(IntegerType::Int));
    let pat_i = typed_var_pat(&mut arena, acc_i, PrimitiveType::Integer(IntegerType::Int64));
    let pat_f = typed_var_pat(&mut arena, acc_f, PrimitiveType::Float(FloatType::Float64));

    // Base case: verify exact Int64 and Float64 totals, then return 0 (or nonzero error code)
    // through the stack of ContinuationPackages.
    let zero_ret = Literal::Integer(IntegerLiteral::Int(0)).build(&mut arena, None);
    let ok_exit = resume_continuation(&mut arena, zero_ret);
    let bad_f = exit_with(&mut arena, 12);
    let exp_f = Literal::Float(FloatLiteral::Float64((ITERS as f64 * 0.5).to_bits()))
        .build(&mut arena, None);
    let check_f = CompareBranch {
        operation: ComparisonOp::Float(FloatType::Float64, ComparisonPredicate::Eq),
        operands: [acc_f.build(&mut arena, None), exp_f],
        when_true: ok_exit,
        when_false: bad_f,
    }
    .build(&mut arena, None);
    let check_f = guard_branch(&mut arena, check_f);
    let bad_i = exit_with(&mut arena, 11);
    let exp_i = Literal::Integer(IntegerLiteral::Int64(ITERS * 3)).build(&mut arena, None);
    let base = CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int64, ComparisonPredicate::Eq),
        operands: [acc_i.build(&mut arena, None), exp_i],
        when_true: check_f,
        when_false: bad_i,
    }
    .build(&mut arena, None);
    let base = guard_branch(&mut arena, base);

    // Recursive non-tail step: push a ContinuationPackage onto the SPS stack and recurse into
    // `label` with raw Int, Int64, and Float64 arguments.
    let next_n = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Sub),
        operands: [
            n.build(&mut arena, None),
            Literal::Integer(IntegerLiteral::Int(1)).build(&mut arena, None),
        ],
    }
    .build(&mut arena, None);
    let next_i = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Add),
        operands: [
            acc_i.build(&mut arena, None),
            Literal::Integer(IntegerLiteral::Int64(3)).build(&mut arena, None),
        ],
    }
    .build(&mut arena, None);
    let next_f = Primitive {
        operation: PrimitiveOp::Float(FloatType::Float64, FloatArithmetic::Add),
        operands: [
            acc_f.build(&mut arena, None),
            Literal::Float(FloatLiteral::Float64(0.5_f64.to_bits())).build(&mut arena, None),
        ],
    }
    .build(&mut arena, None);

    let cont_res = arena.admin.fresh_def();
    let cont_res_pat =
        typed_var_pat(&mut arena, cont_res, PrimitiveType::Integer(IntegerType::Int));
    let cont_env_pat = Hole.build(&mut arena, None);
    let cont_env_val = Triv.build(&mut arena, None);
    let cont_res_val = cont_res.build(&mut arena, None);
    let cont_body = resume_continuation(&mut arena, cont_res_val);
    let ambient = StackVar.build(&mut arena, None);
    let cont_pkg =
        push_continuation(&mut arena, cont_res_pat, cont_env_pat, cont_env_val, cont_body, ambient);
    let rec_stack = push_args(&mut arena, &[next_n, next_i, next_f], cont_pkg);
    let rec = JumpLabel { label, stack: rec_stack }.build(&mut arena, None);

    let body = CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
        operands: [
            n.build(&mut arena, None),
            Literal::Integer(IntegerLiteral::Int(0)).build(&mut arena, None),
        ],
        when_true: base,
        when_false: rec,
    }
    .build(&mut arena, None);
    let body = guard_branch(&mut arena, body);
    let body = build_let_args(&mut arena, &[pat_n, pat_i, pat_f], body);

    // Invoke `label` from inside a nested Block so `LabelKind::Closed` is required.
    let status_pat = typed_var_pat(&mut arena, status, PrimitiveType::Integer(IntegerType::Int));
    let exit_code: ValueId = status.build(&mut arena, None);
    let ambient = StackVar.build(&mut arena, None);
    let root_exit = ExternCall {
        function: ExternalFunction::Host(BuiltinValueRole::Exit.into()),
        stack: Cons(exit_code, ambient).build(&mut arena, None),
    }
    .build(&mut arena, None);
    let root_env_pat = Hole.build(&mut arena, None);
    let root_env_val = Triv.build(&mut arena, None);
    let root_ambient = StackVar.build(&mut arena, None);
    let root_cont = push_continuation(
        &mut arena,
        status_pat,
        root_env_pat,
        root_env_val,
        root_exit,
        root_ambient,
    );
    let init_n = Literal::Integer(IntegerLiteral::Int(ITERS)).build(&mut arena, None);
    let init_i = Literal::Integer(IntegerLiteral::Int64(0)).build(&mut arena, None);
    let init_f = Literal::Float(FloatLiteral::Float64(0.0_f64.to_bits())).build(&mut arena, None);
    let entry_jump =
        JumpLabel { label, stack: push_args(&mut arena, &[init_n, init_i, init_f], root_cont) }
            .build(&mut arena, None);
    let tail = wrap_in_closure_entry(&mut arena, entry_jump);
    let root = LetLabel { label, kind: LabelKind::Closed, recursive: true, body, tail }
        .build(&mut arena, None);

    let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
    let (local_out, local_metrics) = compile_and_run(&program, RepresentationStrategy::Local);
    assert_run_ok(&local_out);
    assert_eq!(
        local_metrics.allocated_bytes, 0,
        "Local must not allocate OpaqueBoxes: {local_metrics:?}"
    );

    let (boxed_out, boxed_metrics) = compile_and_run(&program, RepresentationStrategy::Boxed);
    assert_run_ok(&boxed_out);
    assert!(
        boxed_metrics.allocated_bytes >= (ITERS as u64) * 32,
        "Boxed must allocate OpaqueBoxes on every call: {boxed_metrics:?}"
    );
}

#[test]
fn scalar_conversions_box_only_the_ordinary_result() {
    for raw_binder in [false, true] {
        let mut arena = SpsLowArena::default();
        let [label, x] = std::array::from_fn(|_| arena.admin.fresh_def());
        let int = |n| Literal::Integer(IntegerLiteral::Int64(n));
        let ty = IntegerType::Int64;
        let binder = if raw_binder {
            typed_var_pat(&mut arena, x, PrimitiveType::Integer(ty))
        } else {
            x.build(&mut arena, None)
        };
        let value = Primitive {
            operation: PrimitiveOp::Integer(ty, IntegerArithmetic::Sub),
            operands: [7, 3].map(|n| int(n).build(&mut arena, None)),
        }
        .build(&mut arena, None);
        let stack = Cons(value, StackVar.build(&mut arena, None)).build(&mut arena, None);
        let tail = JumpLabel { label, stack }.build(&mut arena, None);
        let test = CompareBranch {
            operation: ComparisonOp::Integer(ty, ComparisonPredicate::Eq),
            operands: [x.build(&mut arena, None), int(4).build(&mut arena, None)],
            when_true: exit_with(&mut arena, 0),
            when_false: exit_with(&mut arena, 41),
        }
        .build(&mut arena, None);
        let guarded = guard_branch(&mut arena, test);
        let body = build_let_args(&mut arena, &[binder], guarded);
        let root = LetLabel { label, kind: LabelKind::Closed, recursive: false, body, tail }
            .build(&mut arena, None);
        let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
        for &strategy in RepresentationStrategy::ALL {
            let (out, metrics) = compile_and_run(&program, strategy);
            assert_run_ok(&out);
            // Boxed materializes both operands, the result and the comparison literal.
            let boxes =
                if strategy == RepresentationStrategy::Boxed { 4 } else { u64::from(!raw_binder) };
            assert_eq!(metrics.allocated_bytes, boxes * 16, "{strategy} raw binder {raw_binder}");
        }
    }
}

#[test]
fn closed_label_groups_preserve_the_ambient_sentinel() {
    use zydeco_stackir::low::layout::CallLayout;

    // A unary product and a word use one slot. A pair and two words use two.
    // The final LetArg always consumes the earlier 37 from the ambient stack.
    for (width, product) in [(1, false), (1, true), (2, true), (2, false)] {
        let mut arena = SpsLowArena::default();
        let [label, x, y, sentinel] = std::array::from_fn(|_| arena.admin.fresh_def());
        let int = |n| Literal::Integer(IntegerLiteral::Int(n));
        let sub = |a, b| Primitive {
            operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Sub),
            operands: [a, b],
        };
        let mut patterns: Vec<VPatId> = vec![x.build(&mut arena, None)];
        let mut values: Vec<ValueId> = vec![int(5).build(&mut arena, None)];
        let mut value = x.build(&mut arena, None);
        if width == 2 {
            patterns.push(y.build(&mut arena, None));
            values.push(int(9).build(&mut arena, None));
            value = sub(y.build(&mut arena, None), value).build(&mut arena, None);
        }
        if product {
            patterns = vec![VCons::new(patterns).build(&mut arena, None)];
            values = vec![VCons::new(values).build(&mut arena, None)];
        }
        patterns.push(sentinel.build(&mut arena, None));
        let actual = sub(sentinel.build(&mut arena, None), value).build(&mut arena, None);
        let eq = ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq);
        let check = CompareBranch {
            operation: eq,
            operands: [actual, int(if width == 2 { 33 } else { 32 }).build(&mut arena, None)],
            when_true: exit_with(&mut arena, 0),
            when_false: exit_with(&mut arena, 41),
        }
        .build(&mut arena, None);
        let guarded = guard_branch(&mut arena, check);
        let body = build_let_args(&mut arena, &patterns, guarded);
        let ambient = StackVar.build(&mut arena, None);
        let stack = push_args(&mut arena, &values, ambient);
        let choose = CompareBranch {
            operation: eq,
            operands: [1, 1].map(|n| int(n).build(&mut arena, None)),
            when_true: JumpLabel { label, stack }.build(&mut arena, None),
            when_false: exit_with(&mut arena, 92),
        }
        .build(&mut arena, None);
        let bindee = Cons(int(37).build(&mut arena, None), StackVar.build(&mut arena, None))
            .build(&mut arena, None);
        let tail = LetStack { binder: StackVar, bindee, tail: choose }.build(&mut arena, None);
        let root = LetLabel { label, kind: LabelKind::Closed, recursive: false, body, tail }
            .build(&mut arena, None);
        let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
        for &strategy in RepresentationStrategy::ALL {
            let layout = CallLayout::new(&program, &strategy).unwrap();
            assert_eq!(layout.peel_args(stack, patterns.len()), (values.clone(), ambient));
            let (out, metrics) = compile_and_run(&program, strategy);
            assert_run_ok(&out);
            assert_eq!(
                metrics.allocated_bytes > 0,
                product && strategy == RepresentationStrategy::Boxed,
                "{strategy:?}, width {width}, product {product}"
            );
        }
    }
}

#[test]
fn closed_label_flattened_tuple_elides_tuple_allocations() {
    const ITERS: i64 = 4000;
    let mut arena = SpsLowArena::default();
    let [label, n, a, b] = std::array::from_fn(|_| arena.admin.fresh_def());
    let pat_n = typed_var_pat(&mut arena, n, PrimitiveType::Integer(IntegerType::Int));
    let pat_a = typed_var_pat(&mut arena, a, PrimitiveType::Integer(IntegerType::Int));
    let pat_b = typed_var_pat(&mut arena, b, PrimitiveType::Integer(IntegerType::Int));
    let pat_pair = VCons::new(vec![pat_a, pat_b]).build(&mut arena, None);

    let ok_exit = exit_with(&mut arena, 0);
    let bad_b = exit_with(&mut arena, 22);
    let exp_b = Literal::Integer(IntegerLiteral::Int(2002)).build(&mut arena, None);
    let check_b = CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
        operands: [b.build(&mut arena, None), exp_b],
        when_true: ok_exit,
        when_false: bad_b,
    }
    .build(&mut arena, None);
    let check_b = guard_branch(&mut arena, check_b);
    let bad_a = exit_with(&mut arena, 21);
    let exp_a = Literal::Integer(IntegerLiteral::Int(2001)).build(&mut arena, None);
    let base = CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
        operands: [a.build(&mut arena, None), exp_a],
        when_true: check_b,
        when_false: bad_a,
    }
    .build(&mut arena, None);
    let base = guard_branch(&mut arena, base);

    let next_n = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Sub),
        operands: [
            n.build(&mut arena, None),
            Literal::Integer(IntegerLiteral::Int(1)).build(&mut arena, None),
        ],
    }
    .build(&mut arena, None);
    let a_plus = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Add),
        operands: [
            a.build(&mut arena, None),
            Literal::Integer(IntegerLiteral::Int(1)).build(&mut arena, None),
        ],
    }
    .build(&mut arena, None);
    let next_pair = VCons::new(vec![b.build(&mut arena, None), a_plus]).build(&mut arena, None);
    let ambient = StackVar.build(&mut arena, None);
    let rec = JumpLabel { label, stack: push_args(&mut arena, &[next_n, next_pair], ambient) }
        .build(&mut arena, None);

    let body = CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
        operands: [
            n.build(&mut arena, None),
            Literal::Integer(IntegerLiteral::Int(0)).build(&mut arena, None),
        ],
        when_true: base,
        when_false: rec,
    }
    .build(&mut arena, None);
    let body = guard_branch(&mut arena, body);
    let body = build_let_args(&mut arena, &[pat_n, pat_pair], body);

    let init_n = Literal::Integer(IntegerLiteral::Int(ITERS)).build(&mut arena, None);
    let init_pair = VCons::new(vec![
        Literal::Integer(IntegerLiteral::Int(1)).build(&mut arena, None),
        Literal::Integer(IntegerLiteral::Int(2)).build(&mut arena, None),
    ])
    .build(&mut arena, None);
    let ambient = StackVar.build(&mut arena, None);
    let entry_jump =
        JumpLabel { label, stack: push_args(&mut arena, &[init_n, init_pair], ambient) }
            .build(&mut arena, None);
    let tail = wrap_in_closure_entry(&mut arena, entry_jump);
    let root = LetLabel { label, kind: LabelKind::Closed, recursive: true, body, tail }
        .build(&mut arena, None);

    let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
    let (local_out, local_metrics) = compile_and_run(&program, RepresentationStrategy::Local);
    assert_run_ok(&local_out);
    assert_eq!(local_metrics.allocated_bytes, 0, "Local must flatten tuples: {local_metrics:?}");

    let (boxed_out, boxed_metrics) = compile_and_run(&program, RepresentationStrategy::Boxed);
    assert_run_ok(&boxed_out);
    assert!(
        boxed_metrics.allocated_bytes >= (ITERS as u64) * 24,
        "Boxed must heap-allocate tuples on every call: {boxed_metrics:?}"
    );
}

fn check_int64_pair(
    arena: &mut SpsLowArena, pair_val: ValueId, expected_a: i64, expected_b: i64, err_base: i64,
    on_ok: CompuId,
) -> CompuId {
    let [a_def, b_def] = std::array::from_fn(|_| arena.admin.fresh_def());
    let bad_b = exit_with(arena, err_base + 1);
    let exp_b = Literal::Integer(IntegerLiteral::Int64(expected_b)).build(arena, None);
    let check_b = CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int64, ComparisonPredicate::Eq),
        operands: [b_def.build(arena, None), exp_b],
        when_true: on_ok,
        when_false: bad_b,
    }
    .build(arena, None);
    let check_b = guard_branch(arena, check_b);
    let bad_a = exit_with(arena, err_base);
    let exp_a = Literal::Integer(IntegerLiteral::Int64(expected_a)).build(arena, None);
    let check_a = CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int64, ComparisonPredicate::Eq),
        operands: [a_def.build(arena, None), exp_a],
        when_true: check_b,
        when_false: bad_a,
    }
    .build(arena, None);
    let check_a = guard_branch(arena, check_a);
    let pat_a = typed_var_pat(arena, a_def, PrimitiveType::Integer(IntegerType::Int64));
    let pat_b = typed_var_pat(arena, b_def, PrimitiveType::Integer(IntegerType::Int64));
    let binder = VCons::new(vec![pat_a, pat_b]).build(arena, None);
    SProductMatch { scrut: pair_val, binder, body: check_a }.build(arena, None)
}

#[test]
fn raw_int64_escapes_survive_collection_in_closed_label_captures() {
    const BASE: i64 = 0x0000_7fff_0000_0000;
    const DEPTH: i64 = 12_000;
    const START: i64 = BASE + 8 * DEPTH;
    let mut arena = SpsLowArena::default();
    let [label, x, next, result, a, b, c, final_result] =
        std::array::from_fn(|_| arena.admin.fresh_def());
    let int = |n| Literal::Integer(IntegerLiteral::Int64(n));
    let eq = ComparisonOp::Integer(IntegerType::Int64, ComparisonPredicate::Eq);

    // On unwind, both copies of x must agree and next must equal the returned counter.
    let restored = a.build(&mut arena, None);
    let mut check = resume_continuation(&mut arena, restored);
    for pair in [[a, c], [b, result]] {
        check = CompareBranch {
            operation: eq,
            operands: pair.map(|def| def.build(&mut arena, None)),
            when_true: check,
            when_false: exit_with(&mut arena, 42),
        }
        .build(&mut arena, None);
        check = guard_branch(&mut arena, check);
    }

    // The pinned parameter escapes twice. Its local successor escapes once and also
    // travels raw on the backedge. Three boxes per frame force GC between captures.
    let fields = [x, next, x].map(|def| def.build(&mut arena, None));
    let pats = [a, b, c].map(|def| def.build(&mut arena, None));
    let env = VCons::new(fields.into()).build(&mut arena, None);
    let env_pat = VCons::new(pats.into()).build(&mut arena, None);
    let result_pat = result.build(&mut arena, None);
    let stack = StackVar.build(&mut arena, None);
    let stack = push_continuation(&mut arena, result_pat, env_pat, env, check, stack);
    let arg: ValueId = next.build(&mut arena, None);
    let stack = Cons(arg, stack).build(&mut arena, None);
    let recur = JumpLabel { label, stack }.build(&mut arena, None);
    let step = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Sub),
        operands: [x.build(&mut arena, None), int(8).build(&mut arena, None)],
    }
    .build(&mut arena, None);
    let base = x.build(&mut arena, None);
    let body = CompareBranch {
        operation: eq,
        operands: [x.build(&mut arena, None), int(BASE).build(&mut arena, None)],
        when_true: resume_continuation(&mut arena, base),
        when_false: recur,
    }
    .build(&mut arena, None);
    let body = guard_branch(&mut arena, body);
    // Compute next even in the base case, where eagerly boxing it would waste one box.
    let body = LetValue { binder: next.build(&mut arena, None), bindee: step, tail: body }
        .build(&mut arena, None);
    let pat = typed_var_pat(&mut arena, x, PrimitiveType::Integer(IntegerType::Int64));
    let body = build_let_args(&mut arena, &[pat], body);

    let done = CompareBranch {
        operation: eq,
        operands: [final_result.build(&mut arena, None), int(START).build(&mut arena, None)],
        when_true: exit_with(&mut arena, 0),
        when_false: exit_with(&mut arena, 43),
    }
    .build(&mut arena, None);
    let done = guard_branch(&mut arena, done);
    let result_pat = final_result.build(&mut arena, None);
    let env_pat = Hole.build(&mut arena, None);
    let env = Triv.build(&mut arena, None);
    let stack = StackVar.build(&mut arena, None);
    let stack = push_continuation(&mut arena, result_pat, env_pat, env, done, stack);
    let stack = Cons(int(START).build(&mut arena, None), stack).build(&mut arena, None);
    let tail = JumpLabel { label, stack }.build(&mut arena, None);
    let root = LetLabel { label, kind: LabelKind::Closed, recursive: true, body, tail }
        .build(&mut arena, None);
    let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
    for &strategy in RepresentationStrategy::ALL {
        let (out, metrics) = compile_and_run(&program, strategy);
        assert_run_ok(&out);
        assert!(metrics.collections > 0, "{strategy}: {metrics:?}");
        if strategy != RepresentationStrategy::Boxed {
            // Only the three escapes per frame and the base result need opaque boxes.
            assert_eq!(metrics.allocated_bytes, (3 * DEPTH as u64 + 1) * 16, "{strategy}");
        }
    }
}

#[test]
fn closed_label_forced_gc_mid_recursion_relocates_stack_and_word_params() {
    // Enough recursive frames holding fresh heap tuples (plus one word-param tuple and one
    // raw Int64 accumulator) to trigger multiple Cheney nursery collections mid-recursion.
    const DEPTH: i64 = 12_000;
    let mut arena = SpsLowArena::default();
    let [label, n, wp, raw_acc, res_v] = std::array::from_fn(|_| arena.admin.fresh_def());
    let pat_n = typed_var_pat(&mut arena, n, PrimitiveType::Integer(IntegerType::Int));
    let pat_wp = wp.build(&mut arena, None);
    let pat_acc = typed_var_pat(&mut arena, raw_acc, PrimitiveType::Integer(IntegerType::Int64));
    let [left, right] = std::array::from_fn(|_| arena.admin.fresh_def());
    let fields = [left, right].map(|d| d.build(&mut arena, None));
    let flat_pat = VCons::new(fields.into()).build(&mut arena, None);

    // Base case: unpack word_pair, verify both Int64 fields and raw_acc, then unwind stack.
    let ok_ret = Literal::Integer(IntegerLiteral::Int(0)).build(&mut arena, None);
    let check_ok = resume_continuation(&mut arena, ok_ret);
    let bad_acc = exit_with(&mut arena, 33);
    let exp_acc = Literal::Integer(IntegerLiteral::Int64(DEPTH * 2)).build(&mut arena, None);
    let check_acc = CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int64, ComparisonPredicate::Eq),
        operands: [raw_acc.build(&mut arena, None), exp_acc],
        when_true: check_ok,
        when_false: bad_acc,
    }
    .build(&mut arena, None);
    let check_acc = guard_branch(&mut arena, check_acc);
    let wp_scrut = wp.build(&mut arena, None);
    let base = check_int64_pair(&mut arena, wp_scrut, 111, 222, 31, check_acc);
    let right_pair = right.build(&mut arena, None);
    let base = check_int64_pair(&mut arena, right_pair, 77, 88, 36, base);
    let left_pair = left.build(&mut arena, None);
    let base = check_int64_pair(&mut arena, left_pair, 55, 66, 38, base);

    // Recursive step: push a ContinuationPackage holding a live heap tuple on sps_storage,
    // and pass a freshly allocated heap tuple as `wp` (kept as Word because caller passes a Var).
    let next_n = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int, IntegerArithmetic::Sub),
        operands: [
            n.build(&mut arena, None),
            Literal::Integer(IntegerLiteral::Int(1)).build(&mut arena, None),
        ],
    }
    .build(&mut arena, None);
    let next_acc = Primitive {
        operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Add),
        operands: [
            raw_acc.build(&mut arena, None),
            Literal::Integer(IntegerLiteral::Int64(2)).build(&mut arena, None),
        ],
    }
    .build(&mut arena, None);
    let saved_a = Literal::Integer(IntegerLiteral::Int64(333)).build(&mut arena, None);
    let saved_b = Literal::Integer(IntegerLiteral::Int64(444)).build(&mut arena, None);
    let saved_tup = VCons::new(vec![saved_a, saved_b]).build(&mut arena, None);
    let [st_res, k_env_def] = std::array::from_fn(|_| arena.admin.fresh_def());
    let st_res_val = st_res.build(&mut arena, None);
    let k_ok = resume_continuation(&mut arena, st_res_val);
    let k_env_val = k_env_def.build(&mut arena, None);
    let k_body = check_int64_pair(&mut arena, k_env_val, 333, 444, 34, k_ok);
    let st_res_pat = typed_var_pat(&mut arena, st_res, PrimitiveType::Integer(IntegerType::Int));
    let k_env_pat = k_env_def.build(&mut arena, None);
    let k_ambient = StackVar.build(&mut arena, None);
    let cont_pkg =
        push_continuation(&mut arena, st_res_pat, k_env_pat, saved_tup, k_body, k_ambient);
    let fresh_wp = VCons::new(vec![
        Literal::Integer(IntegerLiteral::Int64(111)).build(&mut arena, None),
        Literal::Integer(IntegerLiteral::Int64(222)).build(&mut arena, None),
    ])
    .build(&mut arena, None);
    let fields = [left, right].map(|d| d.build(&mut arena, None));
    let flat_next = VCons::new(fields.into()).build(&mut arena, None);
    let stack = push_args(&mut arena, &[next_n, flat_next, fresh_wp, next_acc], cont_pkg);
    let rec = JumpLabel { label, stack }.build(&mut arena, None);

    let body = CompareBranch {
        operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
        operands: [
            n.build(&mut arena, None),
            Literal::Integer(IntegerLiteral::Int(0)).build(&mut arena, None),
        ],
        when_true: base,
        when_false: rec,
    }
    .build(&mut arena, None);
    let body = guard_branch(&mut arena, body);
    let body = build_let_args(&mut arena, &[pat_n, flat_pat, pat_wp, pat_acc], body);

    // Both fields must retain the same heap objects across all collections.
    let pairs: Vec<ValueId> = [[55, 66], [77, 88]]
        .into_iter()
        .map(|pair| {
            let fields =
                pair.map(|n| Literal::Integer(IntegerLiteral::Int64(n)).build(&mut arena, None));
            VCons::new(fields.into()).build(&mut arena, None)
        })
        .collect();
    let flat_init = VCons::new(pairs).build(&mut arena, None);

    // The caller supplies a boxed variable, so `wp` travels as one word.
    let init_wp_def = arena.admin.fresh_def();
    let init_wp_val = VCons::new(vec![
        Literal::Integer(IntegerLiteral::Int64(111)).build(&mut arena, None),
        Literal::Integer(IntegerLiteral::Int64(222)).build(&mut arena, None),
    ])
    .build(&mut arena, None);
    let res_val: ValueId = res_v.build(&mut arena, None);
    let ambient = StackVar.build(&mut arena, None);
    let root_exit = ExternCall {
        function: ExternalFunction::Host(BuiltinValueRole::Exit.into()),
        stack: Cons(res_val, ambient).build(&mut arena, None),
    }
    .build(&mut arena, None);
    let res_pat = typed_var_pat(&mut arena, res_v, PrimitiveType::Integer(IntegerType::Int));
    let root_env_pat = Hole.build(&mut arena, None);
    let root_env_val = Triv.build(&mut arena, None);
    let root_ambient = StackVar.build(&mut arena, None);
    let root_cont =
        push_continuation(&mut arena, res_pat, root_env_pat, root_env_val, root_exit, root_ambient);
    let init_n = Literal::Integer(IntegerLiteral::Int(DEPTH)).build(&mut arena, None);
    let init_wp_ref = init_wp_def.build(&mut arena, None);
    let init_acc = Literal::Integer(IntegerLiteral::Int64(0)).build(&mut arena, None);
    let entry_jump = JumpLabel {
        label,
        stack: push_args(&mut arena, &[init_n, flat_init, init_wp_ref, init_acc], root_cont),
    }
    .build(&mut arena, None);
    let tail = LetValue {
        binder: init_wp_def.build(&mut arena, None),
        bindee: init_wp_val,
        tail: entry_jump,
    }
    .build(&mut arena, None);
    let root = LetLabel { label, kind: LabelKind::Closed, recursive: true, body, tail }
        .build(&mut arena, None);

    let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
    for strategy in [RepresentationStrategy::Local, RepresentationStrategy::Boxed] {
        let (out, metrics) = compile_and_run(&program, strategy);
        assert_run_ok(&out);
        assert!(
            metrics.collections > 0,
            "{strategy:?}: expected GC collection during deep recursion: {metrics:?}"
        );
    }
}

#[test]
fn closed_label_boxed_and_shortfall_fallbacks_execute_correctly() {
    // Run both the full-arg branch and the shortfall branch (where `b` comes from ambient stack).
    for take_short in [false, true] {
        let mut arena = SpsLowArena::default();
        let [label, a, b] = std::array::from_fn(|_| arena.admin.fresh_def());
        let pat_a = typed_var_pat(&mut arena, a, PrimitiveType::Integer(IntegerType::Int64));
        let pat_b = typed_var_pat(&mut arena, b, PrimitiveType::Integer(IntegerType::Int64));

        let sum = Primitive {
            operation: PrimitiveOp::Integer(IntegerType::Int64, IntegerArithmetic::Add),
            operands: [a.build(&mut arena, None), b.build(&mut arena, None)],
        }
        .build(&mut arena, None);
        let ok = exit_with(&mut arena, 0);
        let bad = exit_with(&mut arena, 41);
        let check = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int64, ComparisonPredicate::Eq),
            operands: [sum, Literal::Integer(IntegerLiteral::Int64(42)).build(&mut arena, None)],
            when_true: ok,
            when_false: bad,
        }
        .build(&mut arena, None);
        let body = guard_branch(&mut arena, check);
        let body = build_let_args(&mut arena, &[pat_a, pat_b], body);

        let f0 = Literal::Integer(IntegerLiteral::Int64(20)).build(&mut arena, None);
        let f1 = Literal::Integer(IntegerLiteral::Int64(22)).build(&mut arena, None);
        let s_full = StackVar.build(&mut arena, None);
        let full_stack = push_args(&mut arena, &[f0, f1], s_full);
        let call_full = JumpLabel { label, stack: full_stack }.build(&mut arena, None);

        let sh0 = Literal::Integer(IntegerLiteral::Int64(19)).build(&mut arena, None);
        let s_short = StackVar.build(&mut arena, None);
        let short_stack = push_args(&mut arena, &[sh0], s_short);
        let call_short = JumpLabel { label, stack: short_stack }.build(&mut arena, None);

        let cmp = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Eq),
            operands: [
                Literal::Integer(IntegerLiteral::Int(1)).build(&mut arena, None),
                Literal::Integer(IntegerLiteral::Int(if take_short { 2 } else { 1 }))
                    .build(&mut arena, None),
            ],
            when_true: call_full,
            when_false: call_short,
        }
        .build(&mut arena, None);
        let tail = LetStack {
            binder: StackVar,
            bindee: Cons(
                Literal::Integer(IntegerLiteral::Int64(23)).build(&mut arena, None),
                StackVar.build(&mut arena, None),
            )
            .build(&mut arena, None),
            tail: cmp,
        }
        .build(&mut arena, None);
        let root = LetLabel { label, kind: LabelKind::Closed, recursive: false, body, tail }
            .build(&mut arena, None);

        let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
        for &strategy in RepresentationStrategy::ALL {
            let (out, _) = compile_and_run(&program, strategy);
            assert_run_ok(&out);
        }
    }
}
