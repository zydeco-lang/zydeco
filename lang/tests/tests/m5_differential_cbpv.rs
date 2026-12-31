//! 5-oracle deterministic differential property/fuzz test suite for Milestone M5.
//!
//! Generates 84 closed, well-typed Zydeco programs (core CBPV and `@[cbv]`) via `SplitMix64`,
//! validates SPS (`FragmentProgram::validate`) and SPSLow (`SpsLowProgram::validate`, including
//! entry and protocol checks) across `br`, `dup`, and `full` with `none` and `default` plans,
//! evaluates both on the stack machine of `zydeco-dynamics` and compares them with its reference
//! interpreter, and executes 24 representative programs natively via Cranelift across `(br, none)`,
//! `(br, default)`, `(dup, default)`, and `Boxed` vs `Local`.

use std::path::PathBuf;
use std::process::{Command, Output, Stdio};
use std::sync::OnceLock;
use tempfile::TempDir;
use zydeco_cli::{CommandCompiler, RepresentationStrategy, SpsFragment, SpsPlan};
use zydeco_cranelift::{Emitter, NativeEntry, NativeTarget};
use zydeco_stackir::RootLowerer;
use zydeco_stackir::passes::{SpsInspection, SpsSelection};
use zydeco_tests::evaluation::Evaluation;

#[derive(Clone, Copy)]
struct SplitMix64(u64);

impl SplitMix64 {
    const fn new(seed: u64) -> Self {
        Self(seed)
    }

    fn next_u64(&mut self) -> u64 {
        self.0 = self.0.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let mut z = self.0;
        z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        z ^ (z >> 31)
    }

    fn range(&mut self, lo: i64, hi_excl: i64) -> i64 {
        let span = (hi_excl - lo) as u64;
        lo + (self.next_u64() % span) as i64
    }

    fn pick<T: Copy>(&mut self, items: &[T]) -> T {
        items[(self.next_u64() as usize) % items.len()]
    }
}

struct GeneratedCase {
    id: String,
    source: String,
    expects_trap: bool,
    native_sample: bool,
    strategy_pair: bool,
}

struct RuntimeArchive {
    _dir: TempDir,
    process_lib: PathBuf,
    main_shim: PathBuf,
}

static RUNTIME: OnceLock<RuntimeArchive> = OnceLock::new();

fn repo_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..").canonicalize().unwrap()
}

fn builtin_path() -> String {
    repo_root().join("lib/std/builtin.zy").to_str().unwrap().to_owned()
}

fn primitive_path() -> String {
    repo_root().join("lib/std/primitive/package.zy").to_str().unwrap().to_owned()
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

fn wrap_cbpv(body: &str) -> String {
    let builtin = builtin_path();
    let primitive = primitive_path();
    format!(
        r#"let (/numeric) = @(import({primitive:?})) in
param (/VType; /CType; /OS; /Unit; /Int; /Int64; /Float64; /Ret; /Thk; /process; /system) : @(import({builtin:?})) in
{body}
"#
    )
}

fn gen_ho_branch(rng: &mut SplitMix64, idx: usize) -> GeneratedCase {
    let a = rng.range(-15, 25);
    let b = rng.range(-15, 25);
    let c = rng.range(1, 12);
    let d = rng.range(2, 9);
    let use_codata = idx % 2 == 1;
    let body = if use_codata {
        format!(
            r#"begin
  def Worker : CType =
    codata
    | .apply : Int -> Ret Int
    | .shift : Int -> Int -> Ret Int
    end
  that
  let w1 : Thk Worker = {{
    comatch
    | .apply x => ! numeric/int/add x {c}
    | .shift x y =>
      do t <- ! numeric/int/mul x y;
      ! numeric/int/add t {a}
    end
  }} in
  let w2 : Thk Worker = {{
    comatch
    | .apply x => ! numeric/int/sub x {d}
    | .shift x y =>
      do t <- ! numeric/int/add x y;
      ! numeric/int/sub t {b}
    end
  }} in
  do chosen <- ! numeric/int/lt (Ret (Thk Worker)) {a} {b} {{ ret w1 }} {{ ret w2 }};
  do r1 <- ! chosen .apply {c};
  do r2 <- ! chosen .shift r1 {d};
  ! system/stdio/write_int r1 {{
    ! system/stdio/write_line "" {{
      ! system/stdio/write_int r2 {{
        ! system/stdio/write_line "" {{ ! process/exit 0 }}
      }}
    }}
  }}
end"#
        )
    } else {
        let op1 = rng.pick(&["add", "sub", "mul"]);
        let op2 = rng.pick(&["add", "sub"]);
        format!(
            r#"begin
  let F = Thk (Int -> Thk (Int -> OS) -> OS) in
  let k1 : F = {{ fn x cont =>
    do t <- ! numeric/int/{op1} x {c};
    ! system/stdio/write_int 1 {{ ! cont t }}
  }} in
  let k2 : F = {{ fn x cont =>
    do t <- ! numeric/int/{op2} x {d};
    ! system/stdio/write_int 2 {{ ! cont t }}
  }} in
  do f1 <- ! numeric/int/gt (Ret F) {a} {b} {{ ret k1 }} {{ ret k2 }};
  do f2 <- ! numeric/int/eq (Ret F) {c} {d} {{ ret k2 }} {{ ret k1 }};
  ! f1 {a} {{ fn v1 =>
    ! f2 v1 {{ fn v2 =>
      ! system/stdio/write_line "" {{
        ! system/stdio/write_int v2 {{
          ! system/stdio/write_line "" {{ ! process/exit 0 }}
        }}
      }}
    }}
  }}
end"#
        )
    };
    GeneratedCase {
        id: format!("ho_branch_{idx:02}"),
        source: wrap_cbpv(&body),
        expects_trap: false,
        native_sample: idx < 4,
        strategy_pair: idx == 0,
    }
}

fn gen_curried_effects(rng: &mut SplitMix64, idx: usize) -> GeneratedCase {
    let x = rng.range(1, 20);
    let y = rng.range(1, 20);
    let z = rng.range(1, 20);
    let w = rng.range(1, 10);
    let op = rng.pick(&["add", "sub", "mul"]);
    let body = if idx.is_multiple_of(2) {
        format!(
            r#"begin
  def ! emit (tag : Int) (num : Int) (cont : Thk (Int -> OS)) : OS =
    ! system/stdio/write_int tag {{
      ! system/stdio/write_int num {{ ! cont num }}
    }}
  that
  def ! curried (a : Int) (b : Int) (c : Int) (cont : Thk (Int -> OS)) : OS =
    do s1 <- ! numeric/int/{op} a b;
    ! system/stdio/write_int s1 {{
      do total <- ! numeric/int/add s1 c;
      ! cont total
    }}
  that
  ! emit 1 {x} {{ fn a =>
    ! emit 2 {y} {{ fn b =>
      ! emit 3 {z} {{ fn c =>
        ! curried a b c {{ fn res =>
          ! system/stdio/write_line "" {{
            ! system/stdio/write_int res {{
              ! system/stdio/write_line "" {{ ! process/exit 0 }}
            }}
          }}
        }}
      }}
    }}
  }}
end"#
        )
    } else {
        format!(
            r#"begin
  def ! pair_call (p : Int * Int) (k : Thk (Int -> Thk (Int -> OS) -> OS)) (cont : Thk (Int -> OS)) : OS =
    let (a, b) = p in
    ! k a {{ fn r1 =>
      ! k b {{ fn r2 =>
        do total <- ! numeric/int/add r1 r2;
        ! cont total
      }}
    }}
  that
  let eff : Thk (Int -> Thk (Int -> OS) -> OS) = {{ fn v cont =>
    ! system/stdio/write_int v {{
      do prod <- ! numeric/int/mul v {w};
      ! cont prod
    }}
  }} in
  ! pair_call ({x}, {y}) eff {{ fn res =>
    ! system/stdio/write_int {z} {{
      ! system/stdio/write_line "" {{
        ! system/stdio/write_int res {{
          ! system/stdio/write_line "" {{ ! process/exit 0 }}
        }}
      }}
    }}
  }}
end"#
        )
    };
    GeneratedCase {
        id: format!("curried_eff_{idx:02}"),
        source: wrap_cbpv(&body),
        expects_trap: false,
        native_sample: idx < 4,
        strategy_pair: idx == 0,
    }
}

fn gen_recursion(rng: &mut SplitMix64, idx: usize) -> GeneratedCase {
    let n = rng.range(4, 14);
    let step = rng.range(1, 5);
    let init = rng.range(0, 10);
    let body = match idx % 3 {
        | 0 => {
            // Tail recursion with Int64 and Float64 accumulators.
            format!(
                r#"begin
  def fix loop (k : Int) (ai : Int64) (af : Float64) : OS =
    ! numeric/int/eq OS k 0 {{
      do s64 <- ! numeric/int64/to_string ai;
      do sf <- ! numeric/float64/to_string af;
      ! system/stdio/write_line s64 {{
        ! system/stdio/write_line sf {{ ! process/exit 0 }}
      }}
    }} {{
      do next_k <- ! numeric/int/sub k 1;
      do next_i <- ! numeric/int64/add ai ({step} : Int64);
      do next_f <- ! numeric/float64/add af (0.5 : Float64);
      ! loop next_k next_i next_f
    }}
  that
  ! loop {n} ({init} : Int64) (1.0 : Float64)
end"#
            )
        }
        | 1 => {
            // Non-tail recursion with ordered OS side effects via continuation passing.
            let m = rng.range(3, 9);
            format!(
                r#"begin
  def fix rec_sum (k : Int) (cont : Thk (Int -> OS)) : OS =
    ! numeric/int/eq OS k 0 {{ ! cont {init} }} {{
      do prev <- ! numeric/int/sub k 1;
      ! rec_sum prev {{ fn sub =>
        ! system/stdio/write_int k {{
          do added <- ! numeric/int/add sub k;
          do res <- ! numeric/int/add added {step};
          ! cont res
        }}
      }}
    }}
  that
  ! rec_sum {m} {{ fn ans =>
    ! system/stdio/write_line "" {{
      ! system/stdio/write_int ans {{
        ! system/stdio/write_line "" {{ ! process/exit 0 }}
      }}
    }}
  }}
end"#
            )
        }
        | _ => {
            // Non-tail Int64 recursion computing a polynomial recurrence.
            let m = rng.range(4, 10);
            format!(
                r#"begin
  def fix poly (k : Int) : Ret Int64 =
    ! numeric/int/eq (Ret Int64) k 0 {{ ret ({init} : Int64) }} {{
      do prev <- ! numeric/int/sub k 1;
      do r <- ! poly prev;
      do k64 <- ! numeric/int64/from_int k;
      do p <- ! numeric/int64/mul r (2 : Int64);
      do q <- ! numeric/int64/add p k64;
      ! numeric/int64/add q ({step} : Int64)
    }}
  that
  do ans <- ! poly {m};
  do s <- ! numeric/int64/to_string ans;
  ! system/stdio/write_line s {{ ! process/exit 0 }}
end"#
            )
        }
    };
    GeneratedCase {
        id: format!("recursion_{idx:02}"),
        source: wrap_cbpv(&body),
        expects_trap: false,
        native_sample: idx < 4,
        strategy_pair: idx < 2,
    }
}

fn gen_data_products(rng: &mut SplitMix64, idx: usize) -> GeneratedCase {
    let a = rng.range(-20, 40);
    let b = rng.range(-20, 40);
    let c = rng.range(1, 20);
    let d = rng.range(1, 20);
    let body = if idx.is_multiple_of(2) {
        format!(
            r#"begin
  def Opt (A : VType) : VType =
    data
    | +None : Unit
    | +Some : A
    end
  that
  def Box : VType =
    data
    | +Empty : Unit
    | +Wrap : Opt (Int * Int) * Int
    end
  that
  def ! eval (item : Box) : Ret Int =
    match item
    | +Empty() => ret {a}
    | +Wrap(+None(), z) => ! numeric/int/add z {b}
    | +Wrap(+Some(((x, y); whole)), z) =>
      let (wx, wy) = whole in
      do s1 <- ! numeric/int/add x wy;
      do s2 <- ! numeric/int/add s1 wx;
      do s3 <- ! numeric/int/sub s2 y;
      ! numeric/int/add s3 z
    end
  that
  do v1 <- ! eval (+Empty() : Box);
  do v2 <- ! eval (+Wrap(+None(), {c}) : Box);
  do v3 <- ! eval (+Wrap(+Some({a}, {b}), {d}) : Box);
  do t1 <- ! numeric/int/add v1 v2;
  do total <- ! numeric/int/add t1 v3;
  ! system/stdio/write_int total {{
    ! system/stdio/write_line "" {{ ! process/exit 0 }}
  }}
end"#
        )
    } else {
        format!(
            r#"begin
  def Tree : VType =
    data
    | +Leaf : Int
    | +Node : Tree * Int * Tree
    end
  that
  def fix sum_tree (t : Tree) : Ret Int =
    match t
    | +Leaf v => ret v
    | +Node(left, mid, right) =>
      do ls <- ! sum_tree left;
      do rs <- ! sum_tree right;
      do lr <- ! numeric/int/add ls rs;
      ! numeric/int/add lr mid
    end
  that
  let tree : Tree = +Node(+Node(+Leaf {a}, {c}, +Leaf {b}), {d}, +Leaf {a}) in
  do ans <- ! sum_tree tree;
  ! system/stdio/write_int ans {{
    ! system/stdio/write_line "" {{ ! process/exit 0 }}
  }}
end"#
        )
    };
    GeneratedCase {
        id: format!("data_prod_{idx:02}"),
        source: wrap_cbpv(&body),
        expects_trap: false,
        native_sample: idx < 4,
        strategy_pair: idx == 0,
    }
}

fn gen_cbv(rng: &mut SplitMix64, idx: usize) -> GeneratedCase {
    let x = rng.range(1, 10);
    let y = rng.range(1, 10);
    let z = rng.range(1, 10);
    let reverse = idx % 2 == 1;
    let walk_body = if reverse {
        r#"let _ = go rest in
          write v"#
    } else {
        r#"let _ = write v in
          go rest"#
    };
    let monad_path = repo_root().join("lib/std/effect/monad.zy");
    let monad_path = monad_path.to_str().unwrap();
    let state_path = repo_root().join("lib/std/effect/state.zy");
    let state_path = state_path.to_str().unwrap();
    let body = format!(
        r#"let (/Monad; /Algebra) = @(import({monad_path:?})) in
let (/State; /instance; /run_state) = @(import({state_path:?})) in
let (_, state_instance) = instance Int in
begin
  def ! walk =
    @[monadic] begin
      fn (put : Thk (Int -> Ret Unit)) =>
        do run <- @[cbv] (
          let VType = @(intrinsic(vtype)) that
          let Int : VType = @(intrinsic(int)) that
          let Unit : VType = @(intrinsic(unit)) that
          def List : VType =
            data
            | +Nil : Unit
            | +Cons : Int * List
            end
          that
          fn (write : Int -> Unit) =>
            let fix go (l : List) : Unit =
              match l
              | +Nil(_) => ()
              | +Cons(v, rest) =>
                {walk_body}
              end
            in
            go +Cons({x}, +Cons({y}, +Cons({z}, +Nil())))
        );
        do _ <- ! run put;
        ret 0
    end
  that
  ! run_state Int Int OS 0 {{
    ! walk (State Int) state_instance/monad {{ fn v =>
      ! state_instance/monad .bind Int Unit {{ ! state_instance/state .get }} {{ fn cur =>
        do scaled <- ! numeric/int/mul cur 16;
        do next <- ! numeric/int/add scaled v;
        ! state_instance/state .put next
      }}
    }}
  }} {{ fn trace _ =>
    ! system/stdio/write_int trace {{
      ! system/stdio/write_line "" {{ ! process/exit 0 }}
    }}
  }}
end"#
    );
    GeneratedCase {
        id: format!("cbv_{idx:02}"),
        source: wrap_cbpv(&body),
        expects_trap: false,
        native_sample: idx < 4,
        strategy_pair: idx == 0,
    }
}

fn gen_div_zero_trap(rng: &mut SplitMix64, idx: usize) -> GeneratedCase {
    let a = rng.range(1, 50);
    let b = rng.range(1, 20);
    let op = if idx.is_multiple_of(2) { "div" } else { "mod" };
    let body = match idx % 3 {
        | 0 => {
            format!(
                r#"begin
  do zero <- ! numeric/int/sub {b} {b};
  do _ <- ! numeric/int/{op} {a} zero;
  ! process/exit 0
end"#
            )
        }
        | 1 => {
            // Ordered side effect before trapping inside a branch.
            format!(
                r#"begin
  ! system/stdio/write_int {a} {{
    ! numeric/int/lt OS {a} 100 {{
      do z <- ! numeric/int/sub {b} {b};
      do r <- ! numeric/int/{op} {a} z;
      ! process/exit r
    }} {{
      ! process/exit 0
    }}
  }}
end"#
            )
        }
        | _ => {
            // Trap when recursive countdown hits 0.
            let n = rng.range(2, 6);
            format!(
                r#"begin
  def fix countdown (k : Int) : OS =
    do _ <- ! numeric/int/{op} {a} k;
    ! numeric/int/eq OS k 0 {{ ! process/exit 0 }} {{
      do prev <- ! numeric/int/sub k 1;
      ! countdown prev
    }}
  that
  ! countdown {n}
end"#
            )
        }
    };
    GeneratedCase {
        id: format!("div_trap_{idx:02}"),
        source: wrap_cbpv(&body),
        expects_trap: true,
        native_sample: idx < 4,
        strategy_pair: idx == 0,
    }
}

fn generate_suite() -> Vec<GeneratedCase> {
    let mut rng = SplitMix64::new(0x5a79_6465_636f_4d35);
    let mut cases = Vec::with_capacity(84);
    for i in 0..14 {
        cases.push(gen_ho_branch(&mut rng, i));
    }
    for i in 0..14 {
        cases.push(gen_curried_effects(&mut rng, i));
    }
    for i in 0..14 {
        cases.push(gen_recursion(&mut rng, i));
    }
    for i in 0..14 {
        cases.push(gen_data_products(&mut rng, i));
    }
    for i in 0..14 {
        cases.push(gen_cbv(&mut rng, i));
    }
    for i in 0..14 {
        cases.push(gen_div_zero_trap(&mut rng, i));
    }
    cases
}

fn link_and_run(object: &[u8]) -> Output {
    let rt = runtime();
    let dir = tempfile::tempdir().unwrap();
    let obj = dir.path().join("mod.o");
    std::fs::write(&obj, object).unwrap();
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
    Command::new(&exe).stdin(Stdio::null()).output().unwrap()
}

fn is_div_or_rem_trap_msg(text: &str) -> bool {
    let lower = text.to_ascii_lowercase();
    lower.contains("division by zero") || lower.contains("remainder by zero")
}

#[test]
fn differential_cbpv_and_cbv_suite_matches_across_oracles() {
    let cases = generate_suite();
    assert_eq!(cases.len(), 84);
    let src_dir = tempfile::tempdir().unwrap();
    let target = NativeTarget::host().unwrap();
    let compiler = CommandCompiler::default();
    let verify = SpsInspection { trace: false, verify: true, dump: false };

    let mut validated_lowerings = 0usize;
    let mut native_runs = 0usize;
    let mut strategy_pairs = 0usize;

    for case in &cases {
        let file = src_dir.path().join(format!("{}.zy", case.id));
        std::fs::write(&file, &case.source).unwrap();

        let exec = compiler.executable(&file).unwrap_or_else(|err| {
            panic!("typecheck failed for {}:\n{err}\n{}", case.id, case.source)
        });

        // Oracle 0: the stack machine on SPS and SPSLow against the reference interpreter.
        let reference = Evaluation::core(&exec);
        for plan in [SpsPlan::None, SpsPlan::Default] {
            reference.assert_preserved(&exec, &SpsSelection { plan, ..Default::default() });
        }

        // Oracle 1: SPS (`FragmentProgram::validate`) + SPSLow (`SpsLowProgram::validate`,
        // including entry contracts and protocols) across br, dup, full x {none, default}.
        for &fragment in SpsFragment::ALL {
            let frag = RootLowerer { fragment }.run_with_builtin(&exec.core, Some(&exec.builtin));
            frag.validate().unwrap_or_else(|err| {
                panic!("FragmentProgram::validate failed for {} ({fragment:?}): {err:?}", case.id)
            });
            for plan in [SpsPlan::None, SpsPlan::Default] {
                let lowered = compiler
                    .clone()
                    .with_sps_fragment(fragment)
                    .with_sps_passes(plan.clone())
                    .with_pass_inspection(verify)
                    .lower_executable(exec.clone())
                    .unwrap_or_else(|err| {
                        panic!("SPSLow failed for {} ({fragment:?}, {plan:?}): {err}", case.id)
                    });
                lowered.sps_low.validate().unwrap_or_else(|err| {
                    panic!(
                        "SpsLowProgram::validate failed for {} ({fragment:?}, {plan:?}): {err}",
                        case.id
                    )
                });
                validated_lowerings += 1;
            }
        }

        // Oracle 2: zydeco-dynamics interpreter on all 84 programs.
        let interp = CommandCompiler::test_io_program(exec.clone(), &[], "");
        let interp_ok = if case.expects_trap {
            let err = interp.expect_err(&format!("expected trap from interpreter for {}", case.id));
            let msg = err.to_string();
            assert!(
                is_div_or_rem_trap_msg(&msg),
                "unexpected interpreter error for {}: {msg}",
                case.id
            );
            None
        } else {
            let ok = interp.unwrap();
            assert_eq!(ok.code, 0, "interpreter exited nonzero for {}: {ok:?}", case.id);
            Some(ok)
        };

        if !case.native_sample {
            continue;
        }

        // Oracle 3: Native Cranelift across (br, none), (br, default), (dup, default).
        let configs = [
            (SpsFragment::BranchJoin, SpsPlan::None),
            (SpsFragment::BranchJoin, SpsPlan::Default),
            (SpsFragment::Duplicating, SpsPlan::Default),
        ];
        for (fragment, plan) in configs {
            let backend = compiler
                .clone()
                .with_sps_fragment(fragment)
                .with_sps_passes(plan.clone())
                .with_pass_inspection(verify)
                .lower_executable(exec.clone())
                .unwrap();
            let artifact = Emitter::new(&backend.sps_low, target)
                .with_entry(NativeEntry::Process)
                .with_representation(RepresentationStrategy::Local)
                .run()
                .unwrap();
            let out = link_and_run(&artifact.object);
            native_runs += 1;
            if case.expects_trap {
                assert!(
                    !out.status.success(),
                    "native ({fragment:?}, {plan:?}) did not trap for {}",
                    case.id
                );
                let stderr = String::from_utf8_lossy(&out.stderr);
                assert!(
                    is_div_or_rem_trap_msg(&stderr),
                    "unexpected native trap stderr for {} ({fragment:?}, {plan:?}): {stderr}",
                    case.id
                );
            } else {
                let expected = interp_ok.as_ref().unwrap();
                let stdout = String::from_utf8(out.stdout).unwrap();
                assert_eq!(
                    (stdout.as_str(), out.status.code()),
                    (expected.output.as_str(), Some(expected.code)),
                    "mismatch for {} ({fragment:?}, {plan:?})\nstderr: {}",
                    case.id,
                    String::from_utf8_lossy(&out.stderr)
                );
            }
        }

        // Oracle 4: Boxed vs Local native parity on representative subset.
        if case.strategy_pair {
            let selection =
                SpsSelection { fragment: SpsFragment::BranchJoin, plan: SpsPlan::Default };
            let backend =
                zydeco_cli::BackendProgram::lower_with_selection(exec.clone(), &selection, verify)
                    .unwrap();
            for strategy in [RepresentationStrategy::Boxed, RepresentationStrategy::Local] {
                let artifact = Emitter::new(&backend.sps_low, target)
                    .with_entry(NativeEntry::Process)
                    .with_representation(strategy)
                    .run()
                    .unwrap();
                let out = link_and_run(&artifact.object);
                strategy_pairs += 1;
                if case.expects_trap {
                    assert!(!out.status.success(), "{strategy:?} did not trap for {}", case.id);
                    let stderr = String::from_utf8_lossy(&out.stderr);
                    assert!(
                        is_div_or_rem_trap_msg(&stderr),
                        "unexpected {strategy:?} trap stderr for {}: {stderr}",
                        case.id
                    );
                } else {
                    let expected = interp_ok.as_ref().unwrap();
                    let stdout = String::from_utf8(out.stdout).unwrap();
                    assert_eq!(
                        (stdout.as_str(), out.status.code()),
                        (expected.output.as_str(), Some(expected.code)),
                        "{strategy:?} mismatch for {}\nstderr: {}",
                        case.id,
                        String::from_utf8_lossy(&out.stderr)
                    );
                }
            }
        }
    }

    assert_eq!(validated_lowerings, 84 * 6);
    assert!(native_runs >= 24 * 3);
    assert!(strategy_pairs >= 7 * 2);
}
