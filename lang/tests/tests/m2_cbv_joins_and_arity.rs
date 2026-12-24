//! Milestone M2 end-to-end verification: `@[cbv]` Force-of-Join, CoCase-of-Join,
//! Projection-of-Join, polarity-directed arity raising, `multi-argument-effects.zy`,
//! and nested-split `O(k)` (`br`) vs `O(2^k)` (`dup`) node-count bounds.

use std::path::PathBuf;
use zydeco_cli::{CommandCompiler, ExecutionRunner, SpsFragment, SpsPlan};
use zydeco_stackir::{
    SpsLowProgram,
    low::{
        syntax::*,
        traverse::{Edge, Node, Occurrence, Traversal, Visitor},
    },
};
use zydeco_tests::utils::{ExecutionTarget, SourceLiteral, SourceProgram};

#[derive(Debug, Default, PartialEq, Eq)]
struct LowFacts {
    closure_packages: usize,
    continuation_packages: usize,
    open_closures: usize,
    open_continuations: usize,
    vcons: usize,
    cocases: usize,
    labels: usize,
    recursive_labels: usize,
    label_jumps: usize,
    compus: usize,
}

impl LowFacts {
    fn collect(program: &SpsLowProgram) -> Self {
        let mut facts = Self::default();
        Traversal { arena: &program.arena().inner }.run(program.root().into(), &mut facts);
        facts
    }
}

impl Visitor<SpsLow> for LowFacts {
    fn enter(&mut self, node: Node<'_>, _: Edge, occ: Occurrence) {
        if occ != Occurrence::First {
            return;
        }
        match node {
            | Node::Value(_, Value::Ext(ValueExt::ClosurePackage(_))) => {
                self.closure_packages += 1;
            }
            | Node::Value(_, Value::VCons(_)) => self.vcons += 1,
            | Node::Stack(_, Stack::Ext(StackExt::ContinuationPackage(_))) => {
                self.continuation_packages += 1;
            }
            | Node::Computation(_, compu) => {
                self.compus += 1;
                match compu {
                    | Computation::Ext(CompuExt::OpenClosure(_)) => self.open_closures += 1,
                    | Computation::Ext(CompuExt::OpenContinuation(_)) => {
                        self.open_continuations += 1;
                    }
                    | Computation::CoCase(_) => self.cocases += 1,
                    | Computation::Ext(CompuExt::LetLabel(label)) => {
                        self.labels += 1;
                        if label.recursive {
                            self.recursive_labels += 1;
                        }
                    }
                    | Computation::Ext(CompuExt::JumpLabel(_)) => self.label_jumps += 1,
                    | _ => {}
                }
            }
            | _ => {}
        }
    }
}

fn cbv_program(body: &str) -> String {
    let std_dir = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../lib/std");
    let builtin = SourceLiteral::escape(&std_dir.join("builtin.zy"));
    let numeric = SourceLiteral::escape(&std_dir.join("primitive/package.zy"));
    format!(
        "begin
  param (/Thk; /Ret; /Int; /Unit; /OS; /process) : @(import(\"{builtin}\")) that
  let (/numeric = _prim_numeric) = @(import(\"{numeric}\")) that
  let (/int) = _prim_numeric that
  {body}
end
"
    )
}

fn lower_source(source: &str, fragment: SpsFragment, plan: SpsPlan) -> SpsLowProgram {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("m2.zy");
    std::fs::write(&path, source).unwrap();
    CommandCompiler::default()
        .with_sps_fragment(fragment)
        .with_sps_passes(plan)
        .lower(&path)
        .unwrap_or_else(|err| panic!("lowering failed ({fragment:?}): {err}"))
        .sps_low
}

fn run_source_all_backends(source: &str, want_out: &str, want_code: i32) {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("m2.zy");
    std::fs::write(&path, source).unwrap();
    let runtime = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../runtime");
    for &fragment in SpsFragment::ALL {
        let compiler = CommandCompiler::default()
            .with_sps_fragment(fragment)
            .with_sps_passes(SpsPlan::Default);
        let executable = compiler.executable(&path).unwrap();
        let runner = ExecutionRunner::new(
            &compiler,
            [ExecutionTarget::Interpreter, ExecutionTarget::Exe, ExecutionTarget::WasmSps],
            runtime.clone(),
        )
        .unwrap();
        for prepared in runner.prepare(executable).unwrap() {
            let target = prepared.target;
            let run = prepared.test(&[], "").unwrap();
            assert_eq!(
                (run.output.as_str(), run.code),
                (want_out, want_code),
                "{fragment:?} {target:?} stderr={}",
                run.stderr
            );
        }
    }
}

#[test]
fn cbv_if_fn_app_allocates_zero_dynamic_closures_and_agrees_across_backends() {
    let source = cbv_program(
        "do r_pair <- @[cbv] (
    let VType = @(intrinsic(vtype)) that
    let Int : VType = @(intrinsic(int)) that
    let Unit : VType = @(intrinsic(unit)) that
    let Bool : VType = data | +False : Unit | +True : Unit end that
    fn (b : Bool) => fn (fallback : Int) =>
      (match b
       | +True(_) => (fn (x : Int) => x)
       | +False(_) => (fn (x : Int) => fallback)
       end) 7
  );
  do r1 <- ! r_pair +True(());
  do a <- ! r1 42;
  do r2 <- ! r_pair +False(());
  do b <- ! r2 42;
  ! int/eq OS 7 a {
    ! int/eq OS 42 b { ! process/exit 0 } { ! process/exit 2 }
  } { ! process/exit 1 }",
    );
    let baseline =
        LowFacts::collect(&lower_source(&source, SpsFragment::BranchJoin, SpsPlan::None));
    let optimized_prog = lower_source(&source, SpsFragment::BranchJoin, SpsPlan::Default);
    let optimized = LowFacts::collect(&optimized_prog);
    eprintln!("cbv_if_fn_app br/none: {baseline:?}");
    eprintln!("cbv_if_fn_app br/default: {optimized:?}");
    assert!(baseline.closure_packages > 0, "negative control must allocate closures: {baseline:?}");
    assert_eq!(
        optimized.closure_packages, 0,
        "translated CBV branch-of-functions must allocate 0 dynamic closures: {optimized:?}"
    );
    assert_eq!(optimized.open_closures, 0, "unexpected open closure: {optimized:?}");

    for fragment in [SpsFragment::Full, SpsFragment::Duplicating] {
        let facts = LowFacts::collect(&lower_source(&source, fragment, SpsPlan::Default));
        eprintln!("cbv_if_fn_app {fragment:?}/default: {facts:?}");
        if fragment == SpsFragment::Duplicating {
            assert_eq!(facts.closure_packages, 0, "{fragment:?}: {facts:?}");
        } else {
            // In `Full`, `r` is called across separate `LetStack` bindings so the outer curried
            // forwarding wrapper retains 1 closure while the branch itself allocates 0 closures.
            assert!(facts.closure_packages <= 1, "{fragment:?}: {facts:?}");
        }
    }
    run_source_all_backends(&source, "", 0);
}

#[test]
fn cbv_cocase_of_join_eliminates_closures_and_cocases() {
    let source = cbv_program(
        "do r <- @[cbv] (
    let VType = @(intrinsic(vtype)) that
    let Int : VType = @(intrinsic(int)) that
    let Unit : VType = @(intrinsic(unit)) that
    let Bool : VType = data | +False : Unit | +True : Unit end that
    let Pair : VType = codata | .fst : Int | .snd : Int end that
    fn (sel : Bool) => fn (fallback : Int) =>
      (match sel
       | +True(_) => (comatch | .fst => 10 | .snd => 20 end : Pair)
       | +False(_) => (comatch | .fst => fallback | .snd => 40 end : Pair)
       end) .fst
  );
  do r1 <- ! r +True(());
  do a <- ! r1 99;
  do r2 <- ! r +False(());
  do b <- ! r2 99;
  ! int/eq OS 10 a {
    ! int/eq OS 99 b { ! process/exit 0 } { ! process/exit 2 }
  } { ! process/exit 1 }",
    );
    let baseline =
        LowFacts::collect(&lower_source(&source, SpsFragment::BranchJoin, SpsPlan::None));
    assert!(baseline.closure_packages > 0, "{baseline:?}");
    for &fragment in SpsFragment::ALL {
        let facts = LowFacts::collect(&lower_source(&source, fragment, SpsPlan::Default));
        eprintln!("cbv_cocase_of_join {fragment:?}/default: {facts:?}");
        assert_eq!(facts.cocases, 0, "{fragment:?}: {facts:?}");
        if fragment == SpsFragment::Full {
            assert!(facts.closure_packages <= 1, "{fragment:?}: {facts:?}");
        } else {
            assert_eq!(facts.closure_packages, 0, "{fragment:?}: {facts:?}");
        }
    }
    run_source_all_backends(&source, "", 0);
}

#[test]
fn cbv_projection_of_join_eliminates_tuples_and_agrees_across_backends() {
    let source = cbv_program(
        "do r <- @[cbv] (
    let VType = @(intrinsic(vtype)) that
    let Int : VType = @(intrinsic(int)) that
    let Unit : VType = @(intrinsic(unit)) that
    let Bool : VType = data | +False : Unit | +True : Unit end that
    fn (sel : Bool) => fn (v : Int) =>
      let (x, y) =
        match sel
        | +True(_) => (10, 20)
        | +False(_) => (v, 40)
        end
      in
      y
  );
  do r1 <- ! r +True(());
  do a <- ! r1 99;
  do r2 <- ! r +False(());
  do b <- ! r2 99;
  ! int/eq OS 20 a {
    ! int/eq OS 40 b { ! process/exit 0 } { ! process/exit 2 }
  } { ! process/exit 1 }",
    );
    let baseline =
        LowFacts::collect(&lower_source(&source, SpsFragment::BranchJoin, SpsPlan::None));
    assert!(baseline.vcons > 0, "negative control must build tuples: {baseline:?}");
    for fragment in [SpsFragment::BranchJoin, SpsFragment::Full] {
        let facts = LowFacts::collect(&lower_source(&source, fragment, SpsPlan::Default));
        eprintln!("cbv_projection_of_join {fragment:?}/default: {facts:?}");
        assert_eq!(facts.vcons, 0, "{fragment:?}: {facts:?}");
        if fragment == SpsFragment::Full {
            assert!(facts.closure_packages <= 1, "{fragment:?}: {facts:?}");
        } else {
            assert_eq!(facts.closure_packages, 0, "{fragment:?}: {facts:?}");
        }
    }
    // Validate Duplicating lowers and runs cleanly (Projection-of-Join targets br/full).
    let dup_facts =
        LowFacts::collect(&lower_source(&source, SpsFragment::Duplicating, SpsPlan::Default));
    eprintln!("cbv_projection_of_join Duplicating/default: {dup_facts:?}");
    run_source_all_backends(&source, "", 0);
}

#[test]
fn cbv_multi_use_curried_recursive_curried_and_multi_argument_effects() {
    let multi_use = cbv_program(
        "do r <- @[cbv] (
    let VType = @(intrinsic(vtype)) that
    let Int : VType = @(intrinsic(int)) that
    let pick = fn (x : Int) => fn (y : Int) => y in
    fn (u : Int) => fn (v : Int) =>
      let first = pick u v in
      let second = pick first u in
      second
  );
  do r1 <- ! r 1;
  do got <- ! r1 7;
  ! int/eq OS 1 got { ! process/exit 0 } { ! process/exit 1 }",
    );
    let multi_opt =
        LowFacts::collect(&lower_source(&multi_use, SpsFragment::BranchJoin, SpsPlan::Default));
    assert_eq!(multi_opt.closure_packages, 0, "multi-use curried fn: {multi_opt:?}");
    run_source_all_backends(&multi_use, "", 0);

    let recursive = cbv_program(
        "do out <- @[cbv] (
    let VType = @(intrinsic(vtype)) that
    let Int : VType = @(intrinsic(int)) that
    let Unit : VType = @(intrinsic(unit)) that
    def Nat : VType = data | +Zero : Unit | +Succ : Nat end that
    let fix last (n : Nat) : Int -> Int =
      fn (x : Int) =>
        match n
        | +Zero(_) => x
        | +Succ(m) => last m 99
        end
    in
    last +Succ(+Succ(+Succ(+Zero(())))) 22
  );
  ! int/eq OS 99 out { ! process/exit 0 } { ! process/exit 1 }",
    );
    let rec_opt =
        LowFacts::collect(&lower_source(&recursive, SpsFragment::BranchJoin, SpsPlan::Default));
    let rec_none =
        LowFacts::collect(&lower_source(&recursive, SpsFragment::BranchJoin, SpsPlan::None));
    eprintln!("cbv_recursive_curried br/none: {rec_none:?}");
    eprintln!("cbv_recursive_curried br/default: {rec_opt:?}");
    assert!(rec_none.closure_packages > 0, "{rec_none:?}");
    assert_eq!(rec_opt.closure_packages, 0, "recursive curried fn: {rec_opt:?}");
    run_source_all_backends(&recursive, "", 0);

    // Ensure `multi-argument-effects.zy` preserves effect timing under all fragments.
    for &fragment in SpsFragment::ALL {
        SourceProgram::setup("tests/cbv/multi-argument-effects.zy")
            .with_sps_fragment(fragment)
            .with_sps_passes(SpsPlan::Default)
            .test_all();
    }
}

fn nested_split_source(depth: usize) -> String {
    let mut expr = format!("match x{depth} | +True(_) => 1 | +False(_) => 0 end");
    for i in (1..=depth).rev() {
        expr = format!(
            "let x{i} : Bool = match x{} | +True(_) => +False(()) | +False(_) => +True(()) end in {expr}",
            i - 1
        );
    }
    cbv_program(&format!(
        "do r <- @[cbv] (
    let VType = @(intrinsic(vtype)) that
    let Int : VType = @(intrinsic(int)) that
    let Unit : VType = @(intrinsic(unit)) that
    let Bool : VType = data | +False : Unit | +True : Unit end that
    fn (x0 : Bool) => {expr}
  );
  do out <- ! r +True(());
  ! process/exit out"
    ))
}

#[test]
fn nested_splits_stay_linear_in_branch_join_and_exponential_in_duplicating() {
    let mut br_counts = Vec::new();
    let mut dup_counts = Vec::new();
    for k in 1..=5 {
        let source = nested_split_source(k);
        let br_low = lower_source(&source, SpsFragment::BranchJoin, SpsPlan::None);
        let dup_low = lower_source(&source, SpsFragment::Duplicating, SpsPlan::None);
        let br_opt = lower_source(&source, SpsFragment::BranchJoin, SpsPlan::Default);
        let dup_opt = lower_source(&source, SpsFragment::Duplicating, SpsPlan::Default);
        let _full_opt = lower_source(&source, SpsFragment::Full, SpsPlan::Default);
        br_counts.push(LowFacts::collect(&br_low).compus);
        dup_counts.push(LowFacts::collect(&dup_low).compus);
        assert_eq!(LowFacts::collect(&br_opt).continuation_packages, 0, "k={k}");
        assert_eq!(LowFacts::collect(&dup_opt).continuation_packages, 0, "k={k}");
    }
    eprintln!("nested_splits k=1..5 br_compus={br_counts:?} dup_compus={dup_counts:?}");
    let br_steps: Vec<usize> = br_counts.windows(2).map(|w| w[1] - w[0]).collect();
    let dup_steps: Vec<usize> = dup_counts.windows(2).map(|w| w[1] - w[0]).collect();
    assert!(
        br_steps.iter().all(|&s| s == br_steps[0]),
        "br node count must grow linearly: {br_counts:?} steps={br_steps:?}"
    );
    assert!(
        dup_steps.windows(2).all(|w| w[1] == w[0] * 2),
        "dup step count must double at each level (O(2^k)): {dup_counts:?} steps={dup_steps:?}"
    );
    assert!(
        dup_counts[4] > br_counts[4] * 2,
        "k=5 dup must greatly exceed br: br={br_counts:?} dup={dup_counts:?}"
    );
}
