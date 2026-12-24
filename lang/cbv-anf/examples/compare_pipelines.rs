//! Head-to-head `--release` evaluation comparing Pipeline A (`zydeco-cbv-anf`: direct CBV -> ANF +
//! join points -> Cranelift) against Pipeline B (CBPV -> SPS -> `SpsLow` -> `zydeco-cranelift`)
//! across the six decisive workload families in `docs/logs/cbpv-ir-mission-2026-12-23.md`.

use serde::Serialize;
use std::collections::HashSet;
use std::env;
use std::fs;
use std::io::Write as _;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::Arc;
use tempfile::TempDir;
use zydeco_abi::BENCH_METRICS_ENV;
use zydeco_cbv_anf::{
    AnfOptPlan, AnfProgram, CbvBuilder, CbvCmpOp, CbvCtorDecl, CbvExpr, CbvMatchArm, CbvPrimOp,
    CbvType, ClBody, ClFunc, ClRhs, ClosureProgram, HarnessRunner, RuntimeMetrics, TypedCbvProgram,
    emit_object,
};
use zydeco_cranelift::{Emitter, NativeEntry, NativeTarget};
use zydeco_foundation::pass::CompilerPass;
use zydeco_session::CompilerSession;
use zydeco_session::source::{PackageId, Project};
use zydeco_stackir::low::representation::RepresentationStrategy;
use zydeco_stackir::low::syntax as low;
use zydeco_stackir::passes::{SpsPass, SpsPlan};
use zydeco_stackir::{RootLowerer, SpsFragment, SpsLowPipeline, SpsLowProgram};

type AnyError = Box<dyn std::error::Error>;

const TIMER_RUNNER_C: &str = r#"
#define _DEFAULT_SOURCE
#include <fcntl.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/resource.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

static uint64_t now_ns(void) {
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0) {
        perror("clock_gettime");
        exit(2);
    }
    return (uint64_t)ts.tv_sec * 1000000000ULL + (uint64_t)ts.tv_nsec;
}

int main(int argc, char **argv) {
    if (argc < 2) {
        fprintf(stderr, "usage: timer_runner <exe> [args...]\n");
        return 2;
    }
    int devnull = open("/dev/null", O_RDWR);
    if (devnull < 0) {
        perror("open /dev/null");
        return 2;
    }
    uint64_t t0 = now_ns();
    pid_t pid = fork();
    if (pid < 0) {
        perror("fork");
        return 2;
    }
    if (pid == 0) {
        dup2(devnull, STDIN_FILENO);
        dup2(devnull, STDOUT_FILENO);
        close(devnull);
        execv(argv[1], &argv[1]);
        perror("execv");
        _exit(127);
    }
    close(devnull);
    int status = 0;
    struct rusage ru;
    if (wait4(pid, &status, 0, &ru) < 0) {
        perror("wait4");
        return 2;
    }
    uint64_t t1 = now_ns();
    int code = WIFEXITED(status) ? WEXITSTATUS(status) : -WTERMSIG(status);
    uint64_t wall_ns = t1 - t0;
    uint64_t user_us =
        (uint64_t)ru.ru_utime.tv_sec * 1000000ULL + (uint64_t)ru.ru_utime.tv_usec;
    printf("%d %llu %llu\n", code, (unsigned long long)wall_ns, (unsigned long long)user_us);
    return 0;
}
"#;

const MAIN_SHIM_C: &str = r#"
extern void zydeco_clif_run_process(void);
int main(void) { zydeco_clif_run_process(); return 0; }
"#;

#[derive(Clone, Debug, Default)]
struct StaticMetrics {
    closure_sites: usize,
    static_closure_sites: usize,
    join_or_cont_sites: usize,
    call_or_jump_sites: usize,
    indirect_calls: usize,
    ir_nodes: usize,
    object_bytes: usize,
}

#[derive(Clone, Debug, Serialize)]
struct BenchmarkRow {
    family: String,
    workload: String,
    pipeline: String,
    param: String,
    closure_sites: usize,
    static_closure_sites: usize,
    join_or_cont_sites: usize,
    call_or_jump_sites: usize,
    indirect_calls: usize,
    ir_nodes: usize,
    object_bytes: usize,
    allocated_bytes: u64,
    copied_bytes: u64,
    collections: u64,
    sps_capacity_words: usize,
    sps_grows: u64,
    wall_ms_median: f64,
    wall_ms_q1: f64,
    wall_ms_q3: f64,
    user_ms_median: f64,
    user_ms_q1: f64,
    user_ms_q3: f64,
    stdout_verified: String,
}

struct Cli {
    csv: Option<PathBuf>,
    json: Option<PathBuf>,
    warmups: usize,
    samples: usize,
    filter: Option<String>,
}

impl Cli {
    fn parse() -> Result<Self, AnyError> {
        let mut args = env::args().skip(1);
        let mut cli = Self { csv: None, json: None, warmups: 2, samples: 11, filter: None };
        while let Some(arg) = args.next() {
            match arg.as_str() {
                | "--csv" => cli.csv = Some(PathBuf::from(args.next().ok_or("missing --csv")?)),
                | "--json" => cli.json = Some(PathBuf::from(args.next().ok_or("missing --json")?)),
                | "--warmups" => {
                    cli.warmups = args.next().ok_or("missing --warmups")?.parse()?;
                }
                | "--samples" => {
                    cli.samples = args.next().ok_or("missing --samples")?.parse()?;
                }
                | "--filter" => {
                    cli.filter = Some(args.next().ok_or("missing --filter")?);
                }
                | "--quick" => {
                    cli.warmups = 0;
                    cli.samples = 1;
                }
                | "--help" | "-h" => {
                    eprintln!(
                        "usage: compare_pipelines [--csv PATH] [--json PATH] [--warmups N] [--samples N] [--filter SUBSTR] [--quick]"
                    );
                    std::process::exit(0);
                }
                | other => return Err(format!("unknown argument: {other}").into()),
            }
        }
        if cli.samples == 0 {
            return Err("--samples must be >= 1".into());
        }
        Ok(cli)
    }

    fn matches(&self, family: &str, workload: &str) -> bool {
        match &self.filter {
            | None => true,
            | Some(pat) => format!("{family}/{workload}").contains(pat),
        }
    }
}

struct BenchEnv {
    _dir: TempDir,
    archive: PathBuf,
    main_shim: PathBuf,
    timer_runner: PathBuf,
    primitive: String,
    builtin: String,
    target: NativeTarget,
}

impl BenchEnv {
    fn new() -> Result<Self, AnyError> {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..").canonicalize()?;
        let primitive =
            root.join("lib/std/primitive/package.zy").to_str().ok_or("non-utf8 path")?.to_owned();
        let builtin = root.join("lib/std/builtin.zy").to_str().ok_or("non-utf8 path")?.to_owned();
        let dir = tempfile::tempdir()?;
        let rt_target = dir.path().join("rt-target");
        let manifest = root.join("runtime/Cargo.toml");
        let status = Command::new("cargo")
            .args(["build", "--release", "--manifest-path"])
            .arg(&manifest)
            .args(["--lib", "--target-dir"])
            .arg(&rt_target)
            .output()?;
        if !status.status.success() {
            return Err(format!(
                "building release runtime failed:\n{}\n{}",
                String::from_utf8_lossy(&status.stdout),
                String::from_utf8_lossy(&status.stderr)
            )
            .into());
        }
        let archive = rt_target.join("release/libzydeco_runtime.a");
        if !archive.is_file() {
            return Err(format!("missing runtime archive at {}", archive.display()).into());
        }

        let main_c = dir.path().join("main_shim.c");
        let main_shim = dir.path().join("main_shim.o");
        fs::write(&main_c, MAIN_SHIM_C)?;
        let cc = Command::new("cc")
            .args(["-O2", "-c"])
            .arg(&main_c)
            .arg("-o")
            .arg(&main_shim)
            .output()?;
        if !cc.status.success() {
            return Err(format!(
                "main_shim compile failed: {}",
                String::from_utf8_lossy(&cc.stderr)
            )
            .into());
        }

        let timer_c = dir.path().join("timer_runner.c");
        let timer_runner = dir.path().join("timer_runner");
        fs::write(&timer_c, TIMER_RUNNER_C)?;
        let cc =
            Command::new("cc").args(["-O2"]).arg(&timer_c).arg("-o").arg(&timer_runner).output()?;
        if !cc.status.success() {
            return Err(format!(
                "timer_runner compile failed: {}",
                String::from_utf8_lossy(&cc.stderr)
            )
            .into());
        }

        Ok(Self {
            _dir: dir,
            archive,
            main_shim,
            timer_runner,
            primitive,
            builtin,
            target: NativeTarget::host()?,
        })
    }

    fn link(&self, dir: &Path, object: &[u8]) -> Result<PathBuf, AnyError> {
        let obj = dir.join("mod.o");
        fs::write(&obj, object)?;
        let exe = dir.join("prog");
        let mut cmd = Command::new("cc");
        cmd.arg(&obj).arg(&self.main_shim).arg(&self.archive);
        #[cfg(target_os = "linux")]
        cmd.args(["-lpthread", "-ldl", "-lm"]);
        cmd.arg("-o").arg(&exe);
        let out = cmd.output()?;
        if !out.status.success() {
            return Err(format!(
                "link failed:\n{}\n{}",
                String::from_utf8_lossy(&out.stdout),
                String::from_utf8_lossy(&out.stderr)
            )
            .into());
        }
        Ok(exe)
    }

    fn compile_pipeline_a(
        &self, program: &TypedCbvProgram, opt: AnfOptPlan,
    ) -> Result<(Vec<u8>, StaticMetrics), AnyError> {
        let anf = AnfProgram::from_cbv(program)?.optimize(opt)?;
        let closure = ClosureProgram::from_anf(&anf, opt == AnfOptPlan::Default);
        let ir_nodes = count_closure_ir_nodes(&closure);
        let (object, m) = emit_object(&closure, self.target)?;
        Ok((
            object,
            StaticMetrics {
                closure_sites: m.closure_sites,
                static_closure_sites: m.static_closure_sites,
                join_or_cont_sites: m.join_sites,
                call_or_jump_sites: m.call_sites,
                indirect_calls: m.indirect_calls,
                ir_nodes,
                object_bytes: m.object_bytes,
            },
        ))
    }

    fn compile_pipeline_b_source(
        &self, source: &str, fragment: SpsFragment, plan: SpsPlan, strategy: RepresentationStrategy,
    ) -> Result<(Vec<u8>, StaticMetrics), AnyError> {
        let dir = tempfile::tempdir()?;
        let file = dir.path().join("main.zy");
        fs::write(&file, source)?;
        let session = CompilerSession::default();
        let analysis = session
            .analyze_package(&PackageId { path: file, name: None }, Arc::new(Project::default()))?;
        let exec = session.executable_program(&analysis).map_err(|err| {
            format!("{err}; diagnostics={:?}\nsource:\n{source}", analysis.outcome().diagnostics())
        })?;
        let frag = RootLowerer { fragment }.run_with_builtin(&exec.core, Some(&exec.builtin));
        let low = SpsLowPipeline.with_optimizations(plan.instantiate()).run_infallible(frag);
        low.validate()?;
        let mut metrics = collect_sps_low_metrics(&low);
        let artifact = Emitter::new(&low, self.target)
            .with_entry(NativeEntry::Process)
            .with_representation(strategy)
            .run()?;
        metrics.object_bytes = artifact.object.len();
        Ok((artifact.object, metrics))
    }
}

#[derive(Clone, Copy)]
struct WorkloadId<'a> {
    family: &'a str,
    workload: &'a str,
    param: &'a str,
}

impl BenchEnv {
    fn measure(
        &self, id: WorkloadId<'_>, pipeline: &str, object: &[u8], statics: StaticMetrics, cli: &Cli,
    ) -> Result<(BenchmarkRow, String), AnyError> {
        let dir = tempfile::tempdir()?;
        let exe = self.link(dir.path(), object)?;

        // Separate untimed run collects stdout verification and GC/SPS telemetry.
        let metrics_path = dir.path().join("metrics.json");
        let verify = Command::new(&exe)
            .env(BENCH_METRICS_ENV, &metrics_path)
            .stdin(Stdio::null())
            .output()?;
        if verify.status.code() != Some(0) {
            return Err(format!(
                "{}/{} [{pipeline}] exited {:?}; stderr:\n{}",
                id.family,
                id.workload,
                verify.status.code(),
                String::from_utf8_lossy(&verify.stderr)
            )
            .into());
        }
        let stdout = String::from_utf8(verify.stdout)?;
        let rt: RuntimeMetrics = serde_json::from_str(&fs::read_to_string(&metrics_path)?)?;

        for _ in 0..cli.warmups {
            let w = Command::new(&self.timer_runner).arg(&exe).output()?;
            if !w.status.success() {
                return Err(format!(
                    "warmup failed for {}/{} [{pipeline}]",
                    id.family, id.workload
                )
                .into());
            }
        }
        let mut wall_ms = Vec::with_capacity(cli.samples);
        let mut user_ms = Vec::with_capacity(cli.samples);
        for _ in 0..cli.samples {
            let out = Command::new(&self.timer_runner).arg(&exe).output()?;
            if !out.status.success() {
                return Err(format!(
                    "sample failed for {}/{} [{pipeline}]",
                    id.family, id.workload
                )
                .into());
            }
            let text = String::from_utf8(out.stdout)?;
            let mut parts = text.split_whitespace();
            let code: i32 = parts.next().ok_or("missing exit code")?.parse()?;
            let wall_ns: u64 = parts.next().ok_or("missing wall_ns")?.parse()?;
            let user_us: u64 = parts.next().ok_or("missing user_us")?.parse()?;
            if code != 0 {
                return Err(format!(
                    "{}/{} [{pipeline}] timed run exited {code}",
                    id.family, id.workload
                )
                .into());
            }
            wall_ms.push(wall_ns as f64 / 1_000_000.0);
            user_ms.push(user_us as f64 / 1_000.0);
        }
        let (wall_med, wall_q1, wall_q3) = quartiles(&mut wall_ms);
        let (user_med, user_q1, user_q3) = quartiles(&mut user_ms);

        let row = BenchmarkRow {
            family: id.family.to_owned(),
            workload: id.workload.to_owned(),
            pipeline: pipeline.to_owned(),
            param: id.param.to_owned(),
            closure_sites: statics.closure_sites,
            static_closure_sites: statics.static_closure_sites,
            join_or_cont_sites: statics.join_or_cont_sites,
            call_or_jump_sites: statics.call_or_jump_sites,
            indirect_calls: statics.indirect_calls,
            ir_nodes: statics.ir_nodes,
            object_bytes: statics.object_bytes,
            allocated_bytes: rt.allocated_bytes,
            copied_bytes: rt.copied_bytes,
            collections: rt.collections,
            sps_capacity_words: rt.sps_capacity_words,
            sps_grows: rt.sps_grows,
            wall_ms_median: wall_med,
            wall_ms_q1: wall_q1,
            wall_ms_q3: wall_q3,
            user_ms_median: user_med,
            user_ms_q1: user_q1,
            user_ms_q3: user_q3,
            stdout_verified: stdout.trim().to_owned(),
        };
        Ok((row, stdout))
    }
}

fn percentile(sorted: &[f64], p: f64) -> f64 {
    if sorted.len() == 1 {
        return sorted[0];
    }
    let idx = p * (sorted.len() - 1) as f64;
    let lo = idx.floor() as usize;
    let hi = idx.ceil() as usize;
    let frac = idx - lo as f64;
    sorted[lo] * (1.0 - frac) + sorted[hi] * frac
}

fn quartiles(values: &mut [f64]) -> (f64, f64, f64) {
    values.sort_by(|a, b| a.total_cmp(b));
    (percentile(values, 0.5), percentile(values, 0.25), percentile(values, 0.75))
}

/* ----------------------------- Static IR counts ----------------------------- */

fn count_closure_ir_nodes(program: &ClosureProgram) -> usize {
    program.funcs.iter().map(count_cl_func).sum()
}

fn count_cl_func(func: &ClFunc) -> usize {
    1 + count_cl_body(&func.body)
}

fn count_cl_body(body: &ClBody) -> usize {
    match body {
        | ClBody::Let { rhs, tail, .. } => 1 + count_cl_rhs(rhs) + count_cl_body(tail),
        | ClBody::LetJoin { body, tail, .. } => 1 + count_cl_body(body) + count_cl_body(tail),
        | ClBody::Jump { .. } | ClBody::TailCall { .. } | ClBody::Return(_) => 1,
        | ClBody::IfCmp { then_branch, else_branch, .. } => {
            1 + count_cl_body(then_branch) + count_cl_body(else_branch)
        }
        | ClBody::Switch { arms, .. } => {
            1 + arms.iter().map(|arm| count_cl_body(&arm.body)).sum::<usize>()
        }
    }
}

fn count_cl_rhs(rhs: &ClRhs) -> usize {
    match rhs {
        | ClRhs::Atom(_)
        | ClRhs::Prim { .. }
        | ClRhs::Tuple(_)
        | ClRhs::Proj { .. }
        | ClRhs::Ctor { .. }
        | ClRhs::MakeClosure { .. }
        | ClRhs::MakeSelfClosure { .. }
        | ClRhs::Call { .. } => 1,
    }
}

fn collect_sps_low_metrics(program: &SpsLowProgram) -> StaticMetrics {
    let arena = &program.arena().inner;
    let mut metrics = StaticMetrics::default();
    let mut seen_c = HashSet::new();
    let mut seen_s = HashSet::new();
    let mut seen_v = HashSet::new();
    let mut stack_c = vec![program.root()];
    let mut stack_s = Vec::new();
    let mut stack_v = Vec::new();

    while !stack_c.is_empty() || !stack_s.is_empty() || !stack_v.is_empty() {
        while let Some(id) = stack_c.pop() {
            if !seen_c.insert(id) {
                continue;
            }
            metrics.ir_nodes += 1;
            match &arena.compus[&id] {
                | low::Computation::Hole(h) => stack_s.push(h.0),
                | low::Computation::ProductMatch(m) => {
                    stack_v.push(m.scrut);
                    stack_c.push(m.body);
                }
                | low::Computation::CoprodMatch(m) => {
                    stack_v.push(m.scrut);
                    for arm in &m.arms {
                        stack_c.push(arm.tail);
                    }
                }
                | low::Computation::Compare(c) => {
                    stack_v.extend(c.operands.iter().copied());
                    stack_c.push(c.when_true);
                    stack_c.push(c.when_false);
                }
                | low::Computation::LetValue(l) => {
                    stack_v.push(l.bindee);
                    stack_c.push(l.tail);
                }
                | low::Computation::LetStack(l) => {
                    stack_s.push(l.bindee);
                    stack_c.push(l.tail);
                }
                | low::Computation::LetArg(l) => {
                    stack_s.push(l.bindee);
                    stack_c.push(l.tail);
                }
                | low::Computation::CoCase(c) => {
                    stack_s.push(c.scrut);
                    for arm in &c.arms {
                        stack_c.push(arm.tail);
                    }
                }
                | low::Computation::ExternCall(e) => stack_s.push(e.stack),
                | low::Computation::Memory(m) => match m {
                    | low::MemoryStep::Load { address, next, .. } => {
                        stack_v.push(*address);
                        stack_c.push(*next);
                    }
                    | low::MemoryStep::Store { address, value, next, .. } => {
                        stack_v.push(*address);
                        stack_v.push(*value);
                        stack_c.push(*next);
                    }
                },
                | low::Computation::Ext(ext) => match ext {
                    | low::CompuExt::Jump(j) => {
                        metrics.call_or_jump_sites += 1;
                        stack_v.push(j.target);
                        match j.argument {
                            | low::EntryArgument::Closure { environment } => {
                                stack_v.push(environment)
                            }
                            | low::EntryArgument::Continuation { result } => stack_v.push(result),
                        }
                        stack_s.push(j.stack);
                    }
                    | low::CompuExt::LetLabel(l) => {
                        metrics.join_or_cont_sites += 1;
                        stack_c.push(l.body);
                        stack_c.push(l.tail);
                    }
                    | low::CompuExt::JumpLabel(j) => {
                        metrics.call_or_jump_sites += 1;
                        stack_s.push(j.stack);
                    }
                    | low::CompuExt::OpenClosure(o) => {
                        metrics.indirect_calls += 1;
                        stack_v.push(o.package);
                        stack_c.push(o.body);
                    }
                    | low::CompuExt::OpenContinuation(o) => {
                        metrics.indirect_calls += 1;
                        stack_s.push(o.package);
                        stack_c.push(o.body);
                    }
                },
            }
        }
        while let Some(id) = stack_s.pop() {
            if !seen_s.insert(id) {
                continue;
            }
            metrics.ir_nodes += 1;
            match &arena.stacks[&id] {
                | low::Stack::Var(_) => {}
                | low::Stack::Arg(low::Cons(v, r)) => {
                    stack_v.push(*v);
                    stack_s.push(*r);
                }
                | low::Stack::Tag(low::Cons(_, r)) => stack_s.push(*r),
                | low::Stack::Ext(low::StackExt::ContinuationPackage(pkg)) => {
                    metrics.join_or_cont_sites += 1;
                    stack_v.push(pkg.code);
                    stack_s.push(pkg.residual);
                }
            }
        }
        while let Some(id) = stack_v.pop() {
            if !seen_v.insert(id) {
                continue;
            }
            metrics.ir_nodes += 1;
            match &arena.values[&id] {
                | low::Value::Hole(_)
                | low::Value::Var(_)
                | low::Value::Triv(_)
                | low::Value::Literal(_) => {}
                | low::Value::Ctor(low::Ctor(_, v)) => stack_v.push(*v),
                | low::Value::VCons(v) => stack_v.extend(v.items.iter().copied()),
                | low::Value::Primitive(p) => stack_v.extend(p.operands.iter().copied()),
                | low::Value::AddrOffset(a) => {
                    stack_v.push(a.base);
                    stack_v.push(a.displacement);
                }
                | low::Value::Ext(ext) => match ext {
                    | low::ValueExt::Block(b) => stack_c.push(b.body),
                    | low::ValueExt::ClosurePackage(pkg) => {
                        metrics.closure_sites += 1;
                        if arena.static_closure_label(id).is_some() {
                            metrics.static_closure_sites += 1;
                        }
                        stack_v.push(pkg.environment);
                        stack_v.push(pkg.code);
                    }
                },
            }
        }
    }
    metrics
}

/* ------------------------------ Shared runner ------------------------------- */

#[derive(Clone, Copy)]
struct BConfig {
    name: &'static str,
    fragment: SpsFragment,
    plan_kind: PlanKind,
    strategy: RepresentationStrategy,
}

#[derive(Clone, Copy)]
enum PlanKind {
    None,
    Default,
    Spec,
}

impl PlanKind {
    fn to_plan(self) -> SpsPlan {
        match self {
            | Self::None => SpsPlan::None,
            | Self::Default => SpsPlan::Default,
            | Self::Spec => SpsPlan::Custom(vec![
                SpsPass::Normalize,
                SpsPass::Localize,
                SpsPass::Specialize,
                SpsPass::Normalize,
            ]),
        }
    }
}

const B_NONE: BConfig = BConfig {
    name: "cbpv-br-none",
    fragment: SpsFragment::BranchJoin,
    plan_kind: PlanKind::None,
    strategy: RepresentationStrategy::Local,
};
const B_DEFAULT: BConfig = BConfig {
    name: "cbpv-br-default",
    fragment: SpsFragment::BranchJoin,
    plan_kind: PlanKind::Default,
    strategy: RepresentationStrategy::Local,
};
const B_DUP: BConfig = BConfig {
    name: "cbpv-dup-default",
    fragment: SpsFragment::Duplicating,
    plan_kind: PlanKind::Default,
    strategy: RepresentationStrategy::Local,
};
const B_BOXED: BConfig = BConfig {
    name: "cbpv-br-boxed",
    fragment: SpsFragment::BranchJoin,
    plan_kind: PlanKind::Default,
    strategy: RepresentationStrategy::Boxed,
};
const B_SPEC: BConfig = BConfig {
    name: "cbpv-br-spec",
    fragment: SpsFragment::BranchJoin,
    plan_kind: PlanKind::Spec,
    strategy: RepresentationStrategy::Local,
};

struct Runner<'a> {
    env: &'a BenchEnv,
    cli: &'a Cli,
    rows: Vec<BenchmarkRow>,
}

impl Runner<'_> {
    fn run_shared_cbv(
        &mut self, id: WorkloadId<'_>, program: &TypedCbvProgram, sanity: Option<&TypedCbvProgram>,
        a_plans: &[(AnfOptPlan, &'static str)], b_configs: &[BConfig],
    ) -> Result<(), AnyError> {
        if !self.cli.matches(id.family, id.workload) {
            return Ok(());
        }
        if let Some(small) = sanity {
            let dyn_out = HarnessRunner::run_dynamics(small)?;
            if dyn_out.exit_code != Some(0) {
                return Err(format!(
                    "{}/{} dynamics sanity failed: {}",
                    id.family, id.workload, dyn_out.stderr
                )
                .into());
            }
            let (a_small_obj, _) = self.env.compile_pipeline_a(small, AnfOptPlan::Default)?;
            let dir = tempfile::tempdir()?;
            let exe = self.env.link(dir.path(), &a_small_obj)?;
            let out = Command::new(&exe).output()?;
            let a_stdout = String::from_utf8(out.stdout)?;
            if out.status.code() != Some(0) || a_stdout != dyn_out.stdout {
                return Err(format!(
                    "{}/{} sanity mismatch: dynamics={:?} anf={:?}",
                    id.family, id.workload, dyn_out.stdout, a_stdout
                )
                .into());
            }
        }

        let mut expected: Option<String> = None;
        for &(opt, name) in a_plans {
            let (obj, statics) = self.env.compile_pipeline_a(program, opt)?;
            let (row, stdout) = self.env.measure(id, name, &obj, statics, self.cli)?;
            if let Some(ref exp) = expected {
                if exp != &stdout {
                    return Err(format!(
                        "{}/{} [{name}] stdout mismatch: expected={exp:?} got={stdout:?}",
                        id.family, id.workload
                    )
                    .into());
                }
            } else {
                expected = Some(stdout);
            }
            self.rows.push(row);
        }

        let source = program.to_zydeco_source(&self.env.primitive, &self.env.builtin)?;
        self.run_zydeco_only(id, &source, b_configs, expected.as_deref())
    }

    fn run_zydeco_only(
        &mut self, id: WorkloadId<'_>, source: &str, b_configs: &[BConfig],
        expected_override: Option<&str>,
    ) -> Result<(), AnyError> {
        if !self.cli.matches(id.family, id.workload) {
            return Ok(());
        }
        let mut expected = expected_override.map(str::to_owned);
        for &cfg in b_configs {
            let (obj, statics) = self.env.compile_pipeline_b_source(
                source,
                cfg.fragment,
                cfg.plan_kind.to_plan(),
                cfg.strategy,
            )?;
            let (row, stdout) = self.env.measure(id, cfg.name, &obj, statics, self.cli)?;
            if let Some(ref exp) = expected {
                if exp != &stdout {
                    return Err(format!(
                        "{}/{} [{}] stdout mismatch: expected={exp:?} got={stdout:?}",
                        id.family, id.workload, cfg.name
                    )
                    .into());
                }
            } else {
                expected = Some(stdout);
            }
            self.rows.push(row);
        }
        Ok(())
    }
}

/* --------------------------- Family 1: First-order -------------------------- */

fn build_collatz(limit: i64) -> TypedCbvProgram {
    let mut b = CbvBuilder::new();
    let clen = b.fresh_var("collatz_len");
    let n = b.param("n", CbvType::Int);
    let steps = b.param("steps", CbvType::Int);
    let clen_body = CbvBuilder::if_cmp(
        CbvCmpOp::Le,
        CbvBuilder::var(n.var),
        CbvBuilder::int(1),
        CbvBuilder::var(steps.var),
        CbvBuilder::if_cmp(
            CbvCmpOp::Eq,
            CbvBuilder::prim(CbvPrimOp::Mod, vec![CbvBuilder::var(n.var), CbvBuilder::int(2)]),
            CbvBuilder::int(0),
            CbvBuilder::call(
                CbvBuilder::var(clen),
                vec![
                    CbvBuilder::prim(
                        CbvPrimOp::Div,
                        vec![CbvBuilder::var(n.var), CbvBuilder::int(2)],
                    ),
                    CbvBuilder::prim(
                        CbvPrimOp::Add,
                        vec![CbvBuilder::var(steps.var), CbvBuilder::int(1)],
                    ),
                ],
            ),
            CbvBuilder::call(
                CbvBuilder::var(clen),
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
                    CbvBuilder::prim(
                        CbvPrimOp::Add,
                        vec![CbvBuilder::var(steps.var), CbvBuilder::int(1)],
                    ),
                ],
            ),
        ),
    );
    let outer = b.fresh_var("sum_collatz");
    let i = b.param("i", CbvType::Int);
    let lim = b.param("limit", CbvType::Int);
    let acc = b.param("acc", CbvType::Int);
    let outer_body = CbvBuilder::if_cmp(
        CbvCmpOp::Gt,
        CbvBuilder::var(i.var),
        CbvBuilder::var(lim.var),
        CbvBuilder::var(acc.var),
        CbvBuilder::call(
            CbvBuilder::var(outer),
            vec![
                CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(i.var), CbvBuilder::int(1)]),
                CbvBuilder::var(lim.var),
                CbvBuilder::prim(
                    CbvPrimOp::Add,
                    vec![
                        CbvBuilder::var(acc.var),
                        CbvBuilder::call(
                            CbvBuilder::var(clen),
                            vec![CbvBuilder::var(i.var), CbvBuilder::int(0)],
                        ),
                    ],
                ),
            ],
        ),
    );
    let body = CbvBuilder::let_rec(
        clen,
        vec![n, steps],
        CbvType::Int,
        clen_body,
        CbvBuilder::let_rec(
            outer,
            vec![i, lim, acc],
            CbvType::Int,
            outer_body,
            CbvBuilder::call(
                CbvBuilder::var(outer),
                vec![CbvBuilder::int(1), CbvBuilder::int(limit), CbvBuilder::int(0)],
            ),
        ),
    );
    b.finish(body, CbvType::Int)
}

fn build_fib(n_val: i64) -> TypedCbvProgram {
    let mut b = CbvBuilder::new();
    let fib = b.fresh_var("fib");
    let n = b.param("n", CbvType::Int);
    let body = CbvBuilder::let_rec(
        fib,
        vec![n.clone()],
        CbvType::Int,
        CbvBuilder::if_cmp(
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
        ),
        CbvBuilder::call(CbvBuilder::var(fib), vec![CbvBuilder::int(n_val)]),
    );
    b.finish(body, CbvType::Int)
}

fn build_tree_sum_int(depth: i64) -> TypedCbvProgram {
    let mut b = CbvBuilder::new();
    let f = b.fresh_var("tree_sum");
    let d = b.param("d", CbvType::Int);
    let seed = b.param("seed", CbvType::Int);
    let body = CbvBuilder::let_rec(
        f,
        vec![d.clone(), seed.clone()],
        CbvType::Int,
        CbvBuilder::if_cmp(
            CbvCmpOp::Le,
            CbvBuilder::var(d.var),
            CbvBuilder::int(0),
            CbvBuilder::var(seed.var),
            CbvBuilder::prim(
                CbvPrimOp::Add,
                vec![
                    CbvBuilder::call(
                        CbvBuilder::var(f),
                        vec![
                            CbvBuilder::prim(
                                CbvPrimOp::Sub,
                                vec![CbvBuilder::var(d.var), CbvBuilder::int(1)],
                            ),
                            CbvBuilder::prim(
                                CbvPrimOp::Add,
                                vec![CbvBuilder::var(seed.var), CbvBuilder::int(1)],
                            ),
                        ],
                    ),
                    CbvBuilder::call(
                        CbvBuilder::var(f),
                        vec![
                            CbvBuilder::prim(
                                CbvPrimOp::Sub,
                                vec![CbvBuilder::var(d.var), CbvBuilder::int(1)],
                            ),
                            CbvBuilder::prim(
                                CbvPrimOp::Add,
                                vec![CbvBuilder::var(seed.var), CbvBuilder::int(2)],
                            ),
                        ],
                    ),
                ],
            ),
        ),
        CbvBuilder::call(CbvBuilder::var(f), vec![CbvBuilder::int(depth), CbvBuilder::int(0)]),
    );
    b.finish(body, CbvType::Int)
}

fn zydeco_tree_sum_i64(env: &BenchEnv, depth: i64) -> String {
    let primitive = &env.primitive;
    let builtin = &env.builtin;
    format!(
        r#"
let (/numeric) = @(import({primitive:?})) in
param (/OS; /Unit; /Int; /Int64; /process; /system) : @(import({builtin:?})) in
begin
  def fix tree_sum (d : Int) (seed : Int64) : Ret Int64 =
    ! numeric/int/gt (Ret Int64) d 0
      {{
        do nd <- ! numeric/int/sub d 1;
        do s1 <- ! numeric/int64/add seed (1 : Int64);
        do s2 <- ! numeric/int64/add seed (2 : Int64);
        do l <- ! tree_sum nd s1;
        do r <- ! tree_sum nd s2;
        ! numeric/int64/add l r
      }}
      {{ ret seed }}
  in
  do zero <- ! numeric/int64/from_int 0;
  do answer <- ! tree_sum {depth} zero;
  do s <- ! numeric/int64/to_string answer;
  ! system/stdio/write_line s {{ ! process/exit 0 }}
end
"#
    )
}

/* --------------------- Family 2: Higher-order branch ------------------------ */

fn build_if_fn_app(limit: i64, mode: &'static str) -> TypedCbvProgram {
    let mut b = CbvBuilder::new();
    let loop_fn = b.fresh_var("loop");
    let i = b.param("i", CbvType::Int);
    let lim = b.param("limit", CbvType::Int);
    let acc = b.param("acc", CbvType::Int);
    let f = b.fresh_var("f");
    let x1 = b.param("x1", CbvType::Int);
    let x2 = b.param("x2", CbvType::Int);
    let fn_ty = CbvType::func(vec![CbvType::Int], CbvType::Int);

    let (op, lhs, rhs, then_e, else_e) = match mode {
        | "closed" => (
            CbvCmpOp::Le,
            CbvBuilder::var(i.var),
            CbvBuilder::var(lim.var),
            CbvBuilder::lambda(vec![x1.clone()], CbvType::Int, CbvBuilder::var(x1.var)),
            CbvBuilder::lambda(
                vec![x2.clone()],
                CbvType::Int,
                CbvBuilder::prim(
                    CbvPrimOp::Add,
                    vec![CbvBuilder::var(x2.var), CbvBuilder::var(i.var)],
                ),
            ),
        ),
        | "capture" => (
            CbvCmpOp::Le,
            CbvBuilder::var(i.var),
            CbvBuilder::var(lim.var),
            CbvBuilder::lambda(
                vec![x2.clone()],
                CbvType::Int,
                CbvBuilder::prim(
                    CbvPrimOp::Add,
                    vec![CbvBuilder::var(x2.var), CbvBuilder::var(i.var)],
                ),
            ),
            CbvBuilder::lambda(vec![x1.clone()], CbvType::Int, CbvBuilder::var(x1.var)),
        ),
        | _ => (
            CbvCmpOp::Eq,
            CbvBuilder::prim(CbvPrimOp::Mod, vec![CbvBuilder::var(i.var), CbvBuilder::int(2)]),
            CbvBuilder::int(0),
            CbvBuilder::lambda(vec![x1.clone()], CbvType::Int, CbvBuilder::var(x1.var)),
            CbvBuilder::lambda(
                vec![x2.clone()],
                CbvType::Int,
                CbvBuilder::prim(
                    CbvPrimOp::Add,
                    vec![CbvBuilder::var(x2.var), CbvBuilder::var(i.var)],
                ),
            ),
        ),
    };

    let step = CbvBuilder::let_in(
        f,
        fn_ty,
        CbvBuilder::if_cmp(op, lhs, rhs, then_e, else_e),
        CbvBuilder::call(
            CbvBuilder::var(loop_fn),
            vec![
                CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(i.var), CbvBuilder::int(1)]),
                CbvBuilder::var(lim.var),
                CbvBuilder::prim(
                    CbvPrimOp::Add,
                    vec![
                        CbvBuilder::var(acc.var),
                        CbvBuilder::call(CbvBuilder::var(f), vec![CbvBuilder::int(7)]),
                    ],
                ),
            ],
        ),
    );
    let body = CbvBuilder::let_rec(
        loop_fn,
        vec![i.clone(), lim.clone(), acc.clone()],
        CbvType::Int,
        CbvBuilder::if_cmp(
            CbvCmpOp::Gt,
            CbvBuilder::var(i.var),
            CbvBuilder::var(lim.var),
            CbvBuilder::var(acc.var),
            step,
        ),
        CbvBuilder::call(
            CbvBuilder::var(loop_fn),
            vec![CbvBuilder::int(1), CbvBuilder::int(limit), CbvBuilder::int(0)],
        ),
    );
    b.finish(body, CbvType::Int)
}

fn build_stage_dispatch(stages: usize, limit: i64) -> TypedCbvProgram {
    let mut b = CbvBuilder::new();
    let fn_ty = CbvType::func(vec![CbvType::Int], CbvType::Int);
    let loop_fn = b.fresh_var("loop");
    let i = b.param("i", CbvType::Int);
    let lim = b.param("limit", CbvType::Int);
    let acc = b.param("acc", CbvType::Int);
    let dyn_a = b.param("dyn_a", fn_ty.clone());
    let dyn_b = b.param("dyn_b", fn_ty.clone());

    let mut cur_acc = CbvBuilder::var(acc.var);
    let mut stage_vars = Vec::with_capacity(stages);
    for s in 0..stages {
        let r = b.fresh_var(&format!("r{s}"));
        let f = b.fresh_var(&format!("f{s}"));
        stage_vars.push((s, r, f, cur_acc));
        cur_acc = CbvBuilder::var(r);
    }

    // Wrap stages inside-out: each stage picks either a capturing known closure or `dyn_a`,
    // then immediately applies it to the running accumulator before handing off to the next stage.
    let mut inner = CbvBuilder::call(
        CbvBuilder::var(loop_fn),
        vec![
            CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(i.var), CbvBuilder::int(1)]),
            CbvBuilder::var(lim.var),
            CbvBuilder::prim(CbvPrimOp::Mod, vec![cur_acc, CbvBuilder::int(1_000_000_007)]),
            CbvBuilder::var(dyn_b.var),
            CbvBuilder::var(dyn_a.var),
        ],
    );
    for (s, r, f, prev) in stage_vars.into_iter().rev() {
        let x = b.param(&format!("x{s}"), CbvType::Int);
        let known = CbvBuilder::lambda(
            vec![x.clone()],
            CbvType::Int,
            CbvBuilder::prim(
                CbvPrimOp::Add,
                vec![
                    CbvBuilder::var(x.var),
                    CbvBuilder::prim(
                        CbvPrimOp::Add,
                        vec![CbvBuilder::var(i.var), CbvBuilder::int((s + 1) as i64)],
                    ),
                ],
            ),
        );
        let chosen = CbvBuilder::if_cmp(
            CbvCmpOp::Eq,
            CbvBuilder::prim(
                CbvPrimOp::Mod,
                vec![
                    CbvBuilder::prim(
                        CbvPrimOp::Add,
                        vec![CbvBuilder::var(i.var), CbvBuilder::int(s as i64)],
                    ),
                    CbvBuilder::int(2),
                ],
            ),
            CbvBuilder::int(0),
            known,
            CbvBuilder::var(dyn_a.var),
        );
        inner = CbvBuilder::let_in(
            f,
            fn_ty.clone(),
            chosen,
            CbvBuilder::let_in(
                r,
                CbvType::Int,
                CbvBuilder::call(CbvBuilder::var(f), vec![prev]),
                inner,
            ),
        );
    }

    let xa = b.param("xa", CbvType::Int);
    let xb = b.param("xb", CbvType::Int);
    let body = CbvBuilder::let_rec(
        loop_fn,
        vec![i.clone(), lim.clone(), acc.clone(), dyn_a, dyn_b],
        CbvType::Int,
        CbvBuilder::if_cmp(
            CbvCmpOp::Gt,
            CbvBuilder::var(i.var),
            CbvBuilder::var(lim.var),
            CbvBuilder::var(acc.var),
            inner,
        ),
        CbvBuilder::call(
            CbvBuilder::var(loop_fn),
            vec![
                CbvBuilder::int(1),
                CbvBuilder::int(limit),
                CbvBuilder::int(7),
                CbvBuilder::lambda(
                    vec![xa.clone()],
                    CbvType::Int,
                    CbvBuilder::prim(
                        CbvPrimOp::Add,
                        vec![CbvBuilder::var(xa.var), CbvBuilder::int(3)],
                    ),
                ),
                CbvBuilder::lambda(
                    vec![xb.clone()],
                    CbvType::Int,
                    CbvBuilder::prim(
                        CbvPrimOp::Add,
                        vec![CbvBuilder::var(xb.var), CbvBuilder::int(5)],
                    ),
                ),
            ],
        ),
    );
    b.finish(body, CbvType::Int)
}

fn build_wide_dispatch_5(limit: i64) -> TypedCbvProgram {
    let mut b = CbvBuilder::new();
    let op5 = b.add_data(
        "Op5",
        (0..5).map(|k| CbvCtorDecl { name: format!("Op{k}"), payload: CbvType::Unit }).collect(),
    );
    let fn_ty = CbvType::func(vec![CbvType::Int], CbvType::Int);
    let loop_fn = b.fresh_var("loop");
    let i = b.param("i", CbvType::Int);
    let lim = b.param("limit", CbvType::Int);
    let acc = b.param("acc", CbvType::Int);
    let tag_v = b.fresh_var("tag");
    let f = b.fresh_var("f");
    let rem = b.fresh_var("rem");

    let tag_expr = CbvBuilder::if_cmp(
        CbvCmpOp::Eq,
        CbvBuilder::var(rem),
        CbvBuilder::int(0),
        CbvBuilder::ctor(op5, 0, CbvBuilder::unit()),
        CbvBuilder::if_cmp(
            CbvCmpOp::Eq,
            CbvBuilder::var(rem),
            CbvBuilder::int(1),
            CbvBuilder::ctor(op5, 1, CbvBuilder::unit()),
            CbvBuilder::if_cmp(
                CbvCmpOp::Eq,
                CbvBuilder::var(rem),
                CbvBuilder::int(2),
                CbvBuilder::ctor(op5, 2, CbvBuilder::unit()),
                CbvBuilder::if_cmp(
                    CbvCmpOp::Eq,
                    CbvBuilder::var(rem),
                    CbvBuilder::int(3),
                    CbvBuilder::ctor(op5, 3, CbvBuilder::unit()),
                    CbvBuilder::ctor(op5, 4, CbvBuilder::unit()),
                ),
            ),
        ),
    );
    let offsets = [1_i64, 3, 5, 7, 11];
    let mut arms = Vec::with_capacity(5);
    for (k, off) in offsets.into_iter().enumerate() {
        let binder = b.fresh_var(&format!("u{k}"));
        let x = b.param(&format!("x{k}"), CbvType::Int);
        arms.push(CbvMatchArm {
            ctor_idx: k,
            binder,
            body: CbvBuilder::lambda(
                vec![x.clone()],
                CbvType::Int,
                CbvBuilder::prim(
                    CbvPrimOp::Add,
                    vec![
                        CbvBuilder::var(x.var),
                        CbvBuilder::prim(
                            CbvPrimOp::Add,
                            vec![CbvBuilder::var(i.var), CbvBuilder::int(off)],
                        ),
                    ],
                ),
            ),
        });
    }
    let step = CbvBuilder::let_in(
        rem,
        CbvType::Int,
        CbvBuilder::prim(CbvPrimOp::Mod, vec![CbvBuilder::var(i.var), CbvBuilder::int(5)]),
        CbvBuilder::let_in(
            tag_v,
            CbvType::Data(op5),
            tag_expr,
            CbvBuilder::let_in(
                f,
                fn_ty,
                CbvBuilder::match_data(op5, CbvBuilder::var(tag_v), arms),
                CbvBuilder::call(
                    CbvBuilder::var(loop_fn),
                    vec![
                        CbvBuilder::prim(
                            CbvPrimOp::Add,
                            vec![CbvBuilder::var(i.var), CbvBuilder::int(1)],
                        ),
                        CbvBuilder::var(lim.var),
                        CbvBuilder::prim(
                            CbvPrimOp::Add,
                            vec![
                                CbvBuilder::var(acc.var),
                                CbvBuilder::call(CbvBuilder::var(f), vec![CbvBuilder::int(7)]),
                            ],
                        ),
                    ],
                ),
            ),
        ),
    );
    let body = CbvBuilder::let_rec(
        loop_fn,
        vec![i.clone(), lim.clone(), acc.clone()],
        CbvType::Int,
        CbvBuilder::if_cmp(
            CbvCmpOp::Gt,
            CbvBuilder::var(i.var),
            CbvBuilder::var(lim.var),
            CbvBuilder::var(acc.var),
            step,
        ),
        CbvBuilder::call(
            CbvBuilder::var(loop_fn),
            vec![CbvBuilder::int(1), CbvBuilder::int(limit), CbvBuilder::int(0)],
        ),
    );
    b.finish(body, CbvType::Int)
}

/* --------------------- Family 3: Curried combinators ------------------------ */

fn build_curried_mix_body(b: &mut CbvBuilder) -> CbvExpr {
    let pa = b.param("a", CbvType::Int);
    let pb = b.param("b", CbvType::Int);
    let pc = b.param("c", CbvType::Int);
    let t1 = b.fresh_var("t1");
    let t2 = b.fresh_var("t2");
    let t3 = b.fresh_var("t3");
    let t4 = b.fresh_var("t4");
    let e1 = CbvBuilder::prim(
        CbvPrimOp::Add,
        vec![
            CbvBuilder::prim(CbvPrimOp::Mul, vec![CbvBuilder::var(pa.var), CbvBuilder::int(3)]),
            CbvBuilder::var(pb.var),
        ],
    );
    let e2 = CbvBuilder::prim(
        CbvPrimOp::Mod,
        vec![
            CbvBuilder::prim(
                CbvPrimOp::Add,
                vec![
                    CbvBuilder::prim(
                        CbvPrimOp::Mul,
                        vec![CbvBuilder::var(pc.var), CbvBuilder::int(7)],
                    ),
                    CbvBuilder::var(pa.var),
                ],
            ),
            CbvBuilder::int(997),
        ],
    );
    let e3 =
        CbvBuilder::prim(CbvPrimOp::Sub, vec![CbvBuilder::var(pb.var), CbvBuilder::var(pc.var)]);
    let e4 = CbvBuilder::prim(CbvPrimOp::Mul, vec![CbvBuilder::var(t1), CbvBuilder::int(5)]);
    let sum = CbvBuilder::prim(
        CbvPrimOp::Add,
        vec![
            CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(t4), CbvBuilder::var(t2)]),
            CbvBuilder::var(t3),
        ],
    );
    // Body cost exceeds Pipeline A's `MAX_INLINE_COST = 12` so multi-use stays un-inlined.
    let inner = CbvBuilder::let_in(
        t1,
        CbvType::Int,
        e1,
        CbvBuilder::let_in(
            t2,
            CbvType::Int,
            e2,
            CbvBuilder::let_in(t3, CbvType::Int, e3, CbvBuilder::let_in(t4, CbvType::Int, e4, sum)),
        ),
    );
    CbvBuilder::lambda(
        vec![pa],
        CbvType::func(vec![CbvType::Int], CbvType::func(vec![CbvType::Int], CbvType::Int)),
        CbvBuilder::lambda(
            vec![pb],
            CbvType::func(vec![CbvType::Int], CbvType::Int),
            CbvBuilder::lambda(vec![pc], CbvType::Int, inner),
        ),
    )
}

fn build_curried_multi_use(limit: i64) -> TypedCbvProgram {
    let mut b = CbvBuilder::new();
    let mix = b.fresh_var("mix");
    let mix_ty = CbvType::func(
        vec![CbvType::Int],
        CbvType::func(vec![CbvType::Int], CbvType::func(vec![CbvType::Int], CbvType::Int)),
    );
    let mix_body = build_curried_mix_body(&mut b);
    let call_mix = |a: CbvExpr, bb: CbvExpr, c: CbvExpr| {
        CbvBuilder::call(
            CbvBuilder::call(CbvBuilder::call(CbvBuilder::var(mix), vec![a]), vec![bb]),
            vec![c],
        )
    };
    let loop_fn = b.fresh_var("loop");
    let i = b.param("i", CbvType::Int);
    let lim = b.param("limit", CbvType::Int);
    let acc = b.param("acc", CbvType::Int);
    let s1 = b.fresh_var("s1");
    let s2 = b.fresh_var("s2");
    let s3 = b.fresh_var("s3");
    let step = CbvBuilder::let_in(
        s1,
        CbvType::Int,
        call_mix(
            CbvBuilder::var(i.var),
            CbvBuilder::int(11),
            CbvBuilder::prim(CbvPrimOp::Mod, vec![CbvBuilder::var(acc.var), CbvBuilder::int(97)]),
        ),
        CbvBuilder::let_in(
            s2,
            CbvType::Int,
            call_mix(
                CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(i.var), CbvBuilder::int(1)]),
                CbvBuilder::var(s1),
                CbvBuilder::int(17),
            ),
            CbvBuilder::let_in(
                s3,
                CbvType::Int,
                call_mix(CbvBuilder::int(5), CbvBuilder::var(s2), CbvBuilder::var(i.var)),
                CbvBuilder::call(
                    CbvBuilder::var(loop_fn),
                    vec![
                        CbvBuilder::prim(
                            CbvPrimOp::Add,
                            vec![CbvBuilder::var(i.var), CbvBuilder::int(1)],
                        ),
                        CbvBuilder::var(lim.var),
                        CbvBuilder::prim(
                            CbvPrimOp::Mod,
                            vec![
                                CbvBuilder::prim(
                                    CbvPrimOp::Add,
                                    vec![CbvBuilder::var(acc.var), CbvBuilder::var(s3)],
                                ),
                                CbvBuilder::int(1_000_000_007),
                            ],
                        ),
                    ],
                ),
            ),
        ),
    );
    let body = CbvBuilder::let_in(
        mix,
        mix_ty,
        mix_body,
        CbvBuilder::let_rec(
            loop_fn,
            vec![i.clone(), lim.clone(), acc.clone()],
            CbvType::Int,
            CbvBuilder::if_cmp(
                CbvCmpOp::Gt,
                CbvBuilder::var(i.var),
                CbvBuilder::var(lim.var),
                CbvBuilder::var(acc.var),
                step,
            ),
            CbvBuilder::call(
                CbvBuilder::var(loop_fn),
                vec![CbvBuilder::int(1), CbvBuilder::int(limit), CbvBuilder::int(0)],
            ),
        ),
    );
    b.finish(body, CbvType::Int)
}

fn build_curried_rec(limit: i64) -> TypedCbvProgram {
    let mut b = CbvBuilder::new();
    let f = b.fresh_var("sum_curried");
    let n = b.param("n", CbvType::Int);
    let acc = b.param("acc", CbvType::Int);
    let body = CbvBuilder::let_rec(
        f,
        vec![n.clone()],
        CbvType::func(vec![CbvType::Int], CbvType::Int),
        CbvBuilder::lambda(
            vec![acc.clone()],
            CbvType::Int,
            CbvBuilder::if_cmp(
                CbvCmpOp::Le,
                CbvBuilder::var(n.var),
                CbvBuilder::int(0),
                CbvBuilder::var(acc.var),
                CbvBuilder::call(
                    CbvBuilder::call(
                        CbvBuilder::var(f),
                        vec![CbvBuilder::prim(
                            CbvPrimOp::Sub,
                            vec![CbvBuilder::var(n.var), CbvBuilder::int(1)],
                        )],
                    ),
                    vec![CbvBuilder::prim(
                        CbvPrimOp::Add,
                        vec![CbvBuilder::var(acc.var), CbvBuilder::var(n.var)],
                    )],
                ),
            ),
        ),
        CbvBuilder::call(
            CbvBuilder::call(CbvBuilder::var(f), vec![CbvBuilder::int(limit)]),
            vec![CbvBuilder::int(0)],
        ),
    );
    b.finish(body, CbvType::Int)
}

/* --------------------- Family 4: Pull iterators ----------------------------- */

fn build_pull_iter_cbv(limit: i64) -> TypedCbvProgram {
    let mut b = CbvBuilder::new();
    let step_id = b.add_data("Step", vec![]);
    let iter_id = b.add_data("Iter", vec![]);
    let step_ty = CbvType::Data(step_id);
    let iter_ty = CbvType::Data(iter_id);
    b.set_data_ctors(
        step_id,
        vec![
            CbvCtorDecl { name: "Done".into(), payload: CbvType::Unit },
            CbvCtorDecl {
                name: "Yield".into(),
                payload: CbvType::tuple(vec![CbvType::Int, iter_ty.clone()]),
            },
        ],
    );
    b.set_data_ctors(
        iter_id,
        vec![CbvCtorDecl {
            name: "Iter".into(),
            payload: CbvType::func(vec![CbvType::Unit], step_ty.clone()),
        }],
    );

    let (range, r_cur, r_lim, range_body) = pull_iter_range(&mut b, step_id, iter_id);
    let (map_fn, m_src, map_body) = pull_iter_map(&mut b, step_id, iter_id);
    let (filter_fn, f_src, filter_body) = pull_iter_filter(&mut b, step_id, iter_id);
    let (fold_fn, s_src, s_acc, fold_body) = pull_iter_fold(&mut b, step_id, iter_id);

    let main_call = CbvBuilder::call(
        CbvBuilder::var(fold_fn),
        vec![
            CbvBuilder::call(
                CbvBuilder::var(filter_fn),
                vec![CbvBuilder::call(
                    CbvBuilder::var(map_fn),
                    vec![CbvBuilder::call(
                        CbvBuilder::var(range),
                        vec![CbvBuilder::int(1), CbvBuilder::int(limit)],
                    )],
                )],
            ),
            CbvBuilder::int(0),
        ],
    );
    let body = CbvBuilder::let_rec(
        range,
        vec![r_cur, r_lim],
        iter_ty.clone(),
        range_body,
        CbvBuilder::let_rec(
            map_fn,
            vec![m_src],
            iter_ty.clone(),
            map_body,
            CbvBuilder::let_rec(
                filter_fn,
                vec![f_src],
                iter_ty,
                filter_body,
                CbvBuilder::let_rec(
                    fold_fn,
                    vec![s_src, s_acc],
                    CbvType::Int,
                    fold_body,
                    main_call,
                ),
            ),
        ),
    );
    b.finish(body, CbvType::Int)
}

fn pull_next_step(b: &mut CbvBuilder, iter_id: zydeco_cbv_anf::CbvDataId, it: CbvExpr) -> CbvExpr {
    let thk = b.fresh_var("step_fn");
    CbvBuilder::match_data(
        iter_id,
        it,
        vec![CbvMatchArm {
            ctor_idx: 0,
            binder: thk,
            body: CbvBuilder::call(CbvBuilder::var(thk), vec![CbvBuilder::unit()]),
        }],
    )
}

fn pull_iter_range(
    b: &mut CbvBuilder, step_id: zydeco_cbv_anf::CbvDataId, iter_id: zydeco_cbv_anf::CbvDataId,
) -> (zydeco_cbv_anf::CbvVarId, zydeco_cbv_anf::CbvParam, zydeco_cbv_anf::CbvParam, CbvExpr) {
    let step_ty = CbvType::Data(step_id);
    let range = b.fresh_var("range");
    let r_cur = b.param("cur", CbvType::Int);
    let r_lim = b.param("limit", CbvType::Int);
    let r_u = b.param("u", CbvType::Unit);
    let next =
        CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(r_cur.var), CbvBuilder::int(1)]);
    let tail = CbvBuilder::ctor(
        step_id,
        1,
        CbvBuilder::tuple(vec![
            CbvBuilder::var(r_cur.var),
            CbvBuilder::call(CbvBuilder::var(range), vec![next, CbvBuilder::var(r_lim.var)]),
        ]),
    );
    let body = CbvBuilder::ctor(
        iter_id,
        0,
        CbvBuilder::lambda(
            vec![r_u],
            step_ty,
            CbvBuilder::if_cmp(
                CbvCmpOp::Gt,
                CbvBuilder::var(r_cur.var),
                CbvBuilder::var(r_lim.var),
                CbvBuilder::ctor(step_id, 0, CbvBuilder::unit()),
                tail,
            ),
        ),
    );
    (range, r_cur, r_lim, body)
}

fn pull_iter_map(
    b: &mut CbvBuilder, step_id: zydeco_cbv_anf::CbvDataId, iter_id: zydeco_cbv_anf::CbvDataId,
) -> (zydeco_cbv_anf::CbvVarId, zydeco_cbv_anf::CbvParam, CbvExpr) {
    let step_ty = CbvType::Data(step_id);
    let iter_ty = CbvType::Data(iter_id);
    let map_fn = b.fresh_var("map_triple_inc");
    let m_src = b.param("src", iter_ty);
    let m_u = b.param("u", CbvType::Unit);
    let m_done = b.fresh_var("d");
    let m_pair = b.fresh_var("p");
    let m_pull = pull_next_step(b, iter_id, CbvBuilder::var(m_src.var));
    let mapped = CbvBuilder::prim(
        CbvPrimOp::Add,
        vec![
            CbvBuilder::prim(
                CbvPrimOp::Mul,
                vec![CbvBuilder::proj(CbvBuilder::var(m_pair), 0), CbvBuilder::int(3)],
            ),
            CbvBuilder::int(1),
        ],
    );
    let rest = CbvBuilder::call(
        CbvBuilder::var(map_fn),
        vec![CbvBuilder::proj(CbvBuilder::var(m_pair), 1)],
    );
    let body = CbvBuilder::ctor(
        iter_id,
        0,
        CbvBuilder::lambda(
            vec![m_u],
            step_ty,
            CbvBuilder::match_data(
                step_id,
                m_pull,
                vec![
                    CbvMatchArm {
                        ctor_idx: 0,
                        binder: m_done,
                        body: CbvBuilder::ctor(step_id, 0, CbvBuilder::unit()),
                    },
                    CbvMatchArm {
                        ctor_idx: 1,
                        binder: m_pair,
                        body: CbvBuilder::ctor(step_id, 1, CbvBuilder::tuple(vec![mapped, rest])),
                    },
                ],
            ),
        ),
    );
    (map_fn, m_src, body)
}

fn pull_iter_filter(
    b: &mut CbvBuilder, step_id: zydeco_cbv_anf::CbvDataId, iter_id: zydeco_cbv_anf::CbvDataId,
) -> (zydeco_cbv_anf::CbvVarId, zydeco_cbv_anf::CbvParam, CbvExpr) {
    let step_ty = CbvType::Data(step_id);
    let iter_ty = CbvType::Data(iter_id);
    let filter_fn = b.fresh_var("filter_odd");
    let f_src = b.param("src", iter_ty.clone());
    let f_u = b.param("u", CbvType::Unit);
    let f_done = b.fresh_var("d");
    let f_pair = b.fresh_var("p");
    let f_y = b.fresh_var("y");
    let f_rest = b.fresh_var("rest");
    let f_pull = pull_next_step(b, iter_id, CbvBuilder::var(f_src.var));
    let f_tail_pull = pull_next_step(
        b,
        iter_id,
        CbvBuilder::call(CbvBuilder::var(filter_fn), vec![CbvBuilder::var(f_rest)]),
    );
    let yield_arm = CbvBuilder::ctor(
        step_id,
        1,
        CbvBuilder::tuple(vec![
            CbvBuilder::var(f_y),
            CbvBuilder::call(CbvBuilder::var(filter_fn), vec![CbvBuilder::var(f_rest)]),
        ]),
    );
    let branch = CbvBuilder::if_cmp(
        CbvCmpOp::Eq,
        CbvBuilder::prim(CbvPrimOp::Mod, vec![CbvBuilder::var(f_y), CbvBuilder::int(2)]),
        CbvBuilder::int(0),
        f_tail_pull,
        yield_arm,
    );
    let body = CbvBuilder::ctor(
        iter_id,
        0,
        CbvBuilder::lambda(
            vec![f_u],
            step_ty,
            CbvBuilder::match_data(
                step_id,
                f_pull,
                vec![
                    CbvMatchArm {
                        ctor_idx: 0,
                        binder: f_done,
                        body: CbvBuilder::ctor(step_id, 0, CbvBuilder::unit()),
                    },
                    CbvMatchArm {
                        ctor_idx: 1,
                        binder: f_pair,
                        body: CbvBuilder::let_in(
                            f_y,
                            CbvType::Int,
                            CbvBuilder::proj(CbvBuilder::var(f_pair), 0),
                            CbvBuilder::let_in(
                                f_rest,
                                iter_ty,
                                CbvBuilder::proj(CbvBuilder::var(f_pair), 1),
                                branch,
                            ),
                        ),
                    },
                ],
            ),
        ),
    );
    (filter_fn, f_src, body)
}

fn pull_iter_fold(
    b: &mut CbvBuilder, step_id: zydeco_cbv_anf::CbvDataId, iter_id: zydeco_cbv_anf::CbvDataId,
) -> (zydeco_cbv_anf::CbvVarId, zydeco_cbv_anf::CbvParam, zydeco_cbv_anf::CbvParam, CbvExpr) {
    let fold_fn = b.fresh_var("fold_sum");
    let s_src = b.param("src", CbvType::Data(iter_id));
    let s_acc = b.param("acc", CbvType::Int);
    let s_done = b.fresh_var("d");
    let s_pair = b.fresh_var("p");
    let s_pull = pull_next_step(b, iter_id, CbvBuilder::var(s_src.var));
    let body = CbvBuilder::match_data(
        step_id,
        s_pull,
        vec![
            CbvMatchArm { ctor_idx: 0, binder: s_done, body: CbvBuilder::var(s_acc.var) },
            CbvMatchArm {
                ctor_idx: 1,
                binder: s_pair,
                body: CbvBuilder::call(
                    CbvBuilder::var(fold_fn),
                    vec![
                        CbvBuilder::proj(CbvBuilder::var(s_pair), 1),
                        CbvBuilder::prim(
                            CbvPrimOp::Add,
                            vec![
                                CbvBuilder::var(s_acc.var),
                                CbvBuilder::proj(CbvBuilder::var(s_pair), 0),
                            ],
                        ),
                    ],
                ),
            },
        ],
    );
    (fold_fn, s_src, s_acc, body)
}

fn zydeco_pull_iter_codata(env: &BenchEnv, limit: i64) -> String {
    let primitive = &env.primitive;
    let builtin = &env.builtin;
    format!(
        r#"
param (/OS; /stdio; /process) : @(import({builtin:?})) in
let (/numeric) = @(import({primitive:?})) in
let int = numeric/int in
begin
  def Step : VType =
    data
    | +Done : Unit
    | +Yield : Int * Thk Stream
    end
  that
  def Stream : CType =
    codata
    | .next : Ret Step
    end
  that
  def fix range_stream (cur : Int) (limit : Int) : Stream =
    comatch
    | .next =>
      ! int/gt (Ret Step) cur limit {{ ret +Done() }} {{
        do next_cur <- ! int/add cur 1;
        ret +Yield(cur, {{ ! range_stream next_cur limit }})
      }}
    end
  that
  def fix map_triple_inc (src : Thk Stream) : Stream =
    comatch
    | .next =>
      do step <- ! src .next;
      match step
      | +Done() => ret +Done()
      | +Yield(x, rest) =>
        do prod <- ! int/mul x 3;
        do mapped <- ! int/add prod 1;
        ret +Yield(mapped, {{ ! map_triple_inc rest }})
      end
    end
  that
  def fix filter_odd (src : Thk Stream) : Stream =
    comatch
    | .next =>
      do step <- ! src .next;
      match step
      | +Done() => ret +Done()
      | +Yield(y, rest) =>
        do rem <- ! int/mod y 2;
        ! int/eq (Ret Step) rem 0
          {{ ! filter_odd rest .next }}
          {{ ret +Yield(y, {{ ! filter_odd rest }}) }}
      end
    end
  that
  def fix fold_sum (src : Thk Stream) (acc : Int) : Ret Int =
    do step <- ! src .next;
    match step
    | +Done() => ret acc
    | +Yield(v, rest) =>
      do next_acc <- ! int/add acc v;
      ! fold_sum rest next_acc
    end
  that
  let s0 : Thk Stream = {{ ! range_stream 1 {limit} }} in
  let s1 : Thk Stream = {{ ! map_triple_inc s0 }} in
  let s2 : Thk Stream = {{ ! filter_odd s1 }} in
  do answer <- ! fold_sum s2 0;
  ! stdio/write_int answer {{
    ! stdio/write_line "" {{ ! process/exit 0 }}
  }}
end
"#
    )
}

/* --------------------- Family 5: Layered StateExn --------------------------- */

struct StateExnOps {
    outcome_int: zydeco_cbv_anf::CbvDataId,
    se_int: CbvType,
    se_unit: CbvType,
    se_pair: CbvType,
}

fn state_exn_bind(
    b: &mut CbvBuilder, name: &str, src_data: zydeco_cbv_anf::CbvDataId, src_payload: CbvType,
    out_data: zydeco_cbv_anf::CbvDataId,
) -> (zydeco_cbv_anf::CbvVarId, zydeco_cbv_anf::CbvParam, zydeco_cbv_anf::CbvParam, CbvExpr) {
    let se_src = CbvType::func(vec![CbvType::Int], CbvType::Data(src_data));
    let se_out = CbvType::func(vec![CbvType::Int], CbvType::Data(out_data));
    let fn_id = b.fresh_var(name);
    let comp = b.param("comp", se_src);
    let cont = b.param("cont", CbvType::func(vec![src_payload], se_out));
    let st = b.param("st", CbvType::Int);
    let e = b.fresh_var("e");
    let ok = b.fresh_var("ok");
    let body = CbvBuilder::lambda(
        vec![st.clone()],
        CbvType::Data(out_data),
        CbvBuilder::match_data(
            src_data,
            CbvBuilder::call(CbvBuilder::var(comp.var), vec![CbvBuilder::var(st.var)]),
            vec![
                CbvMatchArm {
                    ctor_idx: 0,
                    binder: e,
                    body: CbvBuilder::ctor(out_data, 0, CbvBuilder::var(e)),
                },
                CbvMatchArm {
                    ctor_idx: 1,
                    binder: ok,
                    body: CbvBuilder::call(
                        CbvBuilder::call(
                            CbvBuilder::var(cont.var),
                            vec![CbvBuilder::proj(CbvBuilder::var(ok), 0)],
                        ),
                        vec![CbvBuilder::proj(CbvBuilder::var(ok), 1)],
                    ),
                },
            ],
        ),
    );
    (fn_id, comp, cont, body)
}

fn state_exn_step_body(
    b: &mut CbvBuilder, ops: &StateExnOps, fns: &[zydeco_cbv_anf::CbvVarId; 7],
) -> (zydeco_cbv_anf::CbvVarId, zydeco_cbv_anf::CbvParam, CbvExpr) {
    let [guard_fn, get_fn, calc_fn, put_fn, bu_fn, bi_fn, bp_fn] = *fns;
    let step_fn = b.fresh_var("monadic_step");
    let si = b.param("i", CbvType::Int);
    let su = b.param("u", CbvType::Unit);
    let ss = b.param("s", CbvType::Int);
    let sp = b.param("p", CbvType::tuple(vec![CbvType::Int, CbvType::Int]));
    let su2 = b.param("u2", CbvType::Unit);
    let rs = b.param("rs", CbvType::Int);
    let ret_val = CbvBuilder::lambda(
        vec![rs.clone()],
        CbvType::Data(ops.outcome_int),
        CbvBuilder::ctor(
            ops.outcome_int,
            1,
            CbvBuilder::tuple(vec![
                CbvBuilder::proj(CbvBuilder::var(sp.var), 1),
                CbvBuilder::var(rs.var),
            ]),
        ),
    );
    let after_put = CbvBuilder::call(
        CbvBuilder::var(bu_fn),
        vec![
            CbvBuilder::call(
                CbvBuilder::var(put_fn),
                vec![CbvBuilder::proj(CbvBuilder::var(sp.var), 0)],
            ),
            CbvBuilder::lambda(vec![su2], ops.se_int.clone(), ret_val),
        ],
    );
    let after_calc = CbvBuilder::call(
        CbvBuilder::var(bp_fn),
        vec![
            CbvBuilder::call(
                CbvBuilder::var(calc_fn),
                vec![CbvBuilder::var(ss.var), CbvBuilder::var(si.var)],
            ),
            CbvBuilder::lambda(vec![sp], ops.se_int.clone(), after_put),
        ],
    );
    let after_get = CbvBuilder::call(
        CbvBuilder::var(bi_fn),
        vec![CbvBuilder::var(get_fn), CbvBuilder::lambda(vec![ss], ops.se_int.clone(), after_calc)],
    );
    let body = CbvBuilder::call(
        CbvBuilder::var(bu_fn),
        vec![
            CbvBuilder::call(CbvBuilder::var(guard_fn), vec![CbvBuilder::var(si.var)]),
            CbvBuilder::lambda(vec![su], ops.se_int.clone(), after_get),
        ],
    );
    (step_fn, si, body)
}

fn state_exn_loop(
    b: &mut CbvBuilder, outcome_int: zydeco_cbv_anf::CbvDataId, step_fn: zydeco_cbv_anf::CbvVarId,
    limit: i64,
) -> CbvExpr {
    let loop_fn = b.fresh_var("run_loop");
    let li = b.param("i", CbvType::Int);
    let ll = b.param("limit", CbvType::Int);
    let lst = b.param("state", CbvType::Int);
    let lacc = b.param("acc", CbvType::Int);
    let le = b.fresh_var("e");
    let lok = b.fresh_var("ok");
    let err_arm = CbvBuilder::call(
        CbvBuilder::var(loop_fn),
        vec![
            CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(li.var), CbvBuilder::int(1)]),
            CbvBuilder::var(ll.var),
            CbvBuilder::prim(
                CbvPrimOp::Mod,
                vec![
                    CbvBuilder::prim(
                        CbvPrimOp::Add,
                        vec![CbvBuilder::var(lst.var), CbvBuilder::var(le)],
                    ),
                    CbvBuilder::int(1_000_000_007),
                ],
            ),
            CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(lacc.var), CbvBuilder::var(le)]),
        ],
    );
    let ok_arm = CbvBuilder::call(
        CbvBuilder::var(loop_fn),
        vec![
            CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(li.var), CbvBuilder::int(1)]),
            CbvBuilder::var(ll.var),
            CbvBuilder::proj(CbvBuilder::var(lok), 1),
            CbvBuilder::prim(
                CbvPrimOp::Add,
                vec![CbvBuilder::var(lacc.var), CbvBuilder::proj(CbvBuilder::var(lok), 0)],
            ),
        ],
    );
    let step_match = CbvBuilder::match_data(
        outcome_int,
        CbvBuilder::call(
            CbvBuilder::call(CbvBuilder::var(step_fn), vec![CbvBuilder::var(li.var)]),
            vec![CbvBuilder::var(lst.var)],
        ),
        vec![
            CbvMatchArm { ctor_idx: 0, binder: le, body: err_arm },
            CbvMatchArm { ctor_idx: 1, binder: lok, body: ok_arm },
        ],
    );
    let body = CbvBuilder::if_cmp(
        CbvCmpOp::Gt,
        CbvBuilder::var(li.var),
        CbvBuilder::var(ll.var),
        CbvBuilder::prim(CbvPrimOp::Add, vec![CbvBuilder::var(lacc.var), CbvBuilder::var(lst.var)]),
        step_match,
    );
    let entry = CbvBuilder::call(
        CbvBuilder::var(loop_fn),
        vec![CbvBuilder::int(1), CbvBuilder::int(limit), CbvBuilder::int(1), CbvBuilder::int(0)],
    );
    CbvBuilder::let_rec(loop_fn, vec![li, ll, lst, lacc], CbvType::Int, body, entry)
}

fn build_state_exn_cbv(limit: i64) -> TypedCbvProgram {
    let mut b = CbvBuilder::new();
    let pair_ii = CbvType::tuple(vec![CbvType::Int, CbvType::Int]);
    let outcome_int = b.add_data(
        "OutcomeInt",
        vec![
            CbvCtorDecl { name: "ErrI".into(), payload: CbvType::Int },
            CbvCtorDecl { name: "OkI".into(), payload: pair_ii.clone() },
        ],
    );
    let outcome_unit = b.add_data(
        "OutcomeUnit",
        vec![
            CbvCtorDecl { name: "ErrU".into(), payload: CbvType::Int },
            CbvCtorDecl {
                name: "OkU".into(),
                payload: CbvType::tuple(vec![CbvType::Unit, CbvType::Int]),
            },
        ],
    );
    let outcome_pair = b.add_data(
        "OutcomePair",
        vec![
            CbvCtorDecl { name: "ErrP".into(), payload: CbvType::Int },
            CbvCtorDecl {
                name: "OkP".into(),
                payload: CbvType::tuple(vec![pair_ii.clone(), CbvType::Int]),
            },
        ],
    );
    let ops = StateExnOps {
        outcome_int,
        se_int: CbvType::func(vec![CbvType::Int], CbvType::Data(outcome_int)),
        se_unit: CbvType::func(vec![CbvType::Int], CbvType::Data(outcome_unit)),
        se_pair: CbvType::func(vec![CbvType::Int], CbvType::Data(outcome_pair)),
    };

    let guard_fn = b.fresh_var("guard_step");
    let gi = b.param("i", CbvType::Int);
    let gs = b.param("state", CbvType::Int);
    let guard_body = CbvBuilder::lambda(
        vec![gs.clone()],
        CbvType::Data(outcome_unit),
        CbvBuilder::if_cmp(
            CbvCmpOp::Eq,
            CbvBuilder::prim(CbvPrimOp::Mod, vec![CbvBuilder::var(gi.var), CbvBuilder::int(7)]),
            CbvBuilder::int(0),
            CbvBuilder::ctor(outcome_unit, 0, CbvBuilder::var(gi.var)),
            CbvBuilder::ctor(
                outcome_unit,
                1,
                CbvBuilder::tuple(vec![CbvBuilder::unit(), CbvBuilder::var(gs.var)]),
            ),
        ),
    );
    let get_fn = b.fresh_var("get_state");
    let gts = b.param("state", CbvType::Int);
    let get_body = CbvBuilder::lambda(
        vec![gts.clone()],
        CbvType::Data(outcome_int),
        CbvBuilder::ctor(
            outcome_int,
            1,
            CbvBuilder::tuple(vec![CbvBuilder::var(gts.var), CbvBuilder::var(gts.var)]),
        ),
    );
    let calc_fn = b.fresh_var("compute_next");
    let cs = b.param("s", CbvType::Int);
    let ci = b.param("i", CbvType::Int);
    let cst = b.param("state", CbvType::Int);
    let c_next_s = b.fresh_var("next_s");
    let c_contrib = b.fresh_var("contrib");
    let calc_expr = CbvBuilder::let_in(
        c_next_s,
        CbvType::Int,
        CbvBuilder::prim(
            CbvPrimOp::Mod,
            vec![
                CbvBuilder::prim(
                    CbvPrimOp::Add,
                    vec![
                        CbvBuilder::prim(
                            CbvPrimOp::Mul,
                            vec![CbvBuilder::var(cs.var), CbvBuilder::int(31)],
                        ),
                        CbvBuilder::var(ci.var),
                    ],
                ),
                CbvBuilder::int(1_000_000_007),
            ],
        ),
        CbvBuilder::let_in(
            c_contrib,
            CbvType::Int,
            CbvBuilder::prim(CbvPrimOp::Mod, vec![CbvBuilder::var(c_next_s), CbvBuilder::int(997)]),
            CbvBuilder::ctor(
                outcome_pair,
                1,
                CbvBuilder::tuple(vec![
                    CbvBuilder::tuple(vec![CbvBuilder::var(c_next_s), CbvBuilder::var(c_contrib)]),
                    CbvBuilder::var(cst.var),
                ]),
            ),
        ),
    );
    let calc_body = CbvBuilder::lambda(vec![cst], CbvType::Data(outcome_pair), calc_expr);
    let put_fn = b.fresh_var("put_state");
    let pns = b.param("new_state", CbvType::Int);
    let pst = b.param("state", CbvType::Int);
    let put_body = CbvBuilder::lambda(
        vec![pst],
        CbvType::Data(outcome_unit),
        CbvBuilder::ctor(
            outcome_unit,
            1,
            CbvBuilder::tuple(vec![CbvBuilder::unit(), CbvBuilder::var(pns.var)]),
        ),
    );

    let (bu_fn, bu_c, bu_k, bu_body) =
        state_exn_bind(&mut b, "bind_unit_int", outcome_unit, CbvType::Unit, outcome_int);
    let (bi_fn, bi_c, bi_k, bi_body) =
        state_exn_bind(&mut b, "bind_int_int", outcome_int, CbvType::Int, outcome_int);
    let (bp_fn, bp_c, bp_k, bp_body) =
        state_exn_bind(&mut b, "bind_pair_int", outcome_pair, pair_ii, outcome_int);
    let (step_fn, si, step_body) = state_exn_step_body(
        &mut b,
        &ops,
        &[guard_fn, get_fn, calc_fn, put_fn, bu_fn, bi_fn, bp_fn],
    );
    let mut body = state_exn_loop(&mut b, outcome_int, step_fn, limit);
    body = CbvBuilder::let_rec(step_fn, vec![si], ops.se_int.clone(), step_body, body);
    body = CbvBuilder::let_rec(bp_fn, vec![bp_c, bp_k], ops.se_int.clone(), bp_body, body);
    body = CbvBuilder::let_rec(bi_fn, vec![bi_c, bi_k], ops.se_int.clone(), bi_body, body);
    body = CbvBuilder::let_rec(bu_fn, vec![bu_c, bu_k], ops.se_int.clone(), bu_body, body);
    body = CbvBuilder::let_rec(put_fn, vec![pns], ops.se_unit.clone(), put_body, body);
    body = CbvBuilder::let_rec(calc_fn, vec![cs, ci], ops.se_pair.clone(), calc_body, body);
    body = CbvBuilder::let_in(get_fn, ops.se_int.clone(), get_body, body);
    body = CbvBuilder::let_rec(guard_fn, vec![gi], ops.se_unit.clone(), guard_body, body);
    b.finish(body, CbvType::Int)
}

fn zydeco_state_exn_monadic(env: &BenchEnv, limit: i64) -> String {
    let primitive = &env.primitive;
    let builtin = &env.builtin;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..").canonicalize().unwrap();
    let monad = root.join("lib/std/effect/monad.zy");
    format!(
        r#"
param (/OS; /stdio; /process) : @(import({builtin:?})) in
let (/numeric) = @(import({primitive:?})) in
let (/Monad; /Algebra) = @(import({monad:?})) in
let int = numeric/int in
begin
  def Outcome (A : VType) : VType =
    data
    | +Err : Int
    | +Ok : A * Int
    end
  that
  let StateExn (A : VType) : CType = Int -> Ret (Outcome A) that
  let state_exn_monad : Thk (Monad StateExn) = {{
    comatch
    | .return A value => fn state => ret +Ok(value, state)
    | .bind A B comp cont => fn state =>
      do res <- ! comp state;
      match res
      | +Err(e) => ret +Err(e)
      | +Ok(v, next_state) => ! cont v next_state
      end
    end
  }} that
  let get_state : Thk (StateExn Int) = {{
    fn state => ret +Ok(state, state)
  }} that
  let put_state : Thk (Int -> StateExn Unit) = {{
    fn new_state _ => ret +Ok((), new_state)
  }} that
  let guard_step : Thk (Int -> StateExn Unit) = {{
    fn i state =>
      do rem <- ! int/mod i 7;
      ! int/eq (Ret (Outcome Unit)) rem 0
        {{ ret +Err(i) }}
        {{ ret +Ok((), state) }}
  }} that
  let compute_next : Thk (Int -> Int -> StateExn (Int * Int)) = {{
    fn s i state =>
      do p <- ! int/mul s 31;
      do sum <- ! int/add p i;
      do next_s <- ! int/mod sum 1000000007;
      do contrib <- ! int/mod next_s 997;
      ret +Ok((next_s, contrib), state)
  }} that
  let monadic_step : Thk (Int -> StateExn Int) = {{
    (
      @[monadic]
      fn (guard : Thk (Int -> Ret Unit))
        (get : Thk (Ret Int))
        (calc : Thk (Int -> Int -> Ret (Int * Int)))
        (put : Thk (Int -> Ret Unit))
        (i : Int)
      =>
        do _ <- ! guard i;
        do s <- ! get;
        do (next_s, contrib) <- ! calc s i;
        do _ <- ! put next_s;
        ret contrib
    ) StateExn state_exn_monad guard_step get_state compute_next put_state
  }} that
  def fix run_loop (i : Int) (limit : Int) (state : Int) (acc : Int) : Ret Int =
    ! int/gt (Ret Int) i limit {{
      ! int/add acc state
    }} {{
      do out <- ! monadic_step i state;
      match out
      | +Err(e) =>
        do sum_s <- ! int/add state e;
        do next_s <- ! int/mod sum_s 1000000007;
        do next_acc <- ! int/add acc e;
        do next_i <- ! int/add i 1;
        ! run_loop next_i limit next_s next_acc
      | +Ok(contrib, next_s) =>
        do next_acc <- ! int/add acc contrib;
        do next_i <- ! int/add i 1;
        ! run_loop next_i limit next_s next_acc
      end
    }}
  that
  do answer <- ! run_loop 1 {limit} 1 0;
  ! stdio/write_int answer {{
    ! stdio/write_line "" {{ ! process/exit 0 }}
  }}
end
"#
    )
}

/* --------------------- Family 6: Cross-paradigm @[cbn] ---------------------- */

fn zydeco_cbn_thunk_elim(env: &BenchEnv, limit: i64) -> String {
    let primitive = &env.primitive;
    let builtin = &env.builtin;
    format!(
        r#"
begin
  param (/Thk; /Ret; /Int; /Unit; /OS; /stdio; /process) : @(import({builtin:?})) that
  let (/numeric = _prim_numeric) = @(import({primitive:?})) that
  let (/int) = _prim_numeric that

  let id_cbn = {{
    @[cbn] (
      let VType = @(intrinsic(vtype)) that
      let Int : VType = @(intrinsic(int)) that
      fn (x : Int) => x
    )
  }} in
  def fix loop (i : Int) (limit : Int) (acc : Int) : Ret Int =
    ! int/gt (Ret Int) i limit {{
      ret acc
    }} {{
      do n <- ! id_cbn {{ ret i }};
      do next_acc <- ! int/add acc n;
      do next_i <- ! int/add i 1;
      ! loop next_i limit next_acc
    }}
  in
  do answer <- ! loop 1 {limit} 0;
  ! stdio/write_int answer {{
    ! stdio/write_line "" {{ ! process/exit 0 }}
  }}
end
"#
    )
}

fn zydeco_cbn_stream_fusion(env: &BenchEnv, limit: i64) -> String {
    let primitive = &env.primitive;
    let builtin = &env.builtin;
    format!(
        r#"
begin
  param (/VType; /CType; /Thk; /Ret; /Int; /Unit; /OS; /stdio; /process) : @(import({builtin:?})) that
  let (/numeric = _prim_numeric) = @(import({primitive:?})) that
  let (/int) = _prim_numeric that

  def Stream : CType =
    codata
    | .next : Ret Step
    end
  that
  def Step : VType =
    data
    | +Done : Unit
    | +Yield : Int * Thk Stream
    end
  that

  let add_cbn : Thk (Thk (Ret Int) -> Thk (Ret Int) -> Ret Int) = {{
    fn a b =>
      do x <- ! a;
      do y <- ! b;
      ! int/add x y
  }} in

  let cbn_cell = {{
    @[cbn] (
      let VType = @(intrinsic(vtype)) that
      let Int : VType = @(intrinsic(int)) that
      let Cell : VType =
        codata
        | .head : Int
        | .next : Int
        end
      that
      fn (add : Int -> Int -> Int) (n : Int) =>
        (
          comatch
          | .head => n
          | .next => add n 1
          end : Cell
        )
    )
  }} in

  def fix nats (cur : Int) (limit : Int) : Stream =
    comatch
    | .next =>
      ! int/gt (Ret Step) cur limit {{
        ret +Done(())
      }} {{
        do head <- ! cbn_cell add_cbn {{ ret cur }} .head;
        do next <- ! cbn_cell add_cbn {{ ret cur }} .next;
        ret +Yield(head, {{ ! nats next limit }})
      }}
    end
  in

  def fix fold_stream (s : Thk Stream) (acc : Int) : Ret Int =
    do step <- ! s .next;
    match step
    | +Done() => ret acc
    | +Yield(v, rest) =>
      do next_acc <- ! int/add acc v;
      ! fold_stream rest next_acc
    end
  in
  let s : Thk Stream = {{ ! nats 1 {limit} }} in
  do answer <- ! fold_stream s 0;
  ! stdio/write_int answer {{
    ! stdio/write_line "" {{ ! process/exit 0 }}
  }}
end
"#
    )
}

/* ---------------------------------- CSV ------------------------------------ */

fn write_csv(rows: &[BenchmarkRow], w: &mut impl std::io::Write) -> Result<(), AnyError> {
    writeln!(
        w,
        "family,workload,pipeline,param,closure_sites,static_closure_sites,join_or_cont_sites,call_or_jump_sites,indirect_calls,ir_nodes,object_bytes,allocated_bytes,copied_bytes,collections,sps_capacity_words,sps_grows,wall_ms_median,wall_ms_q1,wall_ms_q3,user_ms_median,user_ms_q1,user_ms_q3,stdout_verified"
    )?;
    for r in rows {
        writeln!(
            w,
            "{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{:.3},{:.3},{:.3},{:.3},{:.3},{:.3},{}",
            r.family,
            r.workload,
            r.pipeline,
            r.param,
            r.closure_sites,
            r.static_closure_sites,
            r.join_or_cont_sites,
            r.call_or_jump_sites,
            r.indirect_calls,
            r.ir_nodes,
            r.object_bytes,
            r.allocated_bytes,
            r.copied_bytes,
            r.collections,
            r.sps_capacity_words,
            r.sps_grows,
            r.wall_ms_median,
            r.wall_ms_q1,
            r.wall_ms_q3,
            r.user_ms_median,
            r.user_ms_q1,
            r.user_ms_q3,
            r.stdout_verified,
        )?;
    }
    Ok(())
}

fn run_families_1_to_3(r: &mut Runner<'_>) -> Result<(), AnyError> {
    let a_both = [(AnfOptPlan::None, "anf-none"), (AnfOptPlan::Default, "anf-default")];
    let a_def = [(AnfOptPlan::Default, "anf-default")];

    r.run_shared_cbv(
        WorkloadId { family: "first-order", workload: "collatz", param: "50000" },
        &build_collatz(50_000),
        Some(&build_collatz(50)),
        &a_both,
        &[B_NONE, B_DEFAULT],
    )?;
    r.run_shared_cbv(
        WorkloadId { family: "first-order", workload: "fib", param: "34" },
        &build_fib(34),
        Some(&build_fib(12)),
        &a_both,
        &[B_NONE, B_DEFAULT],
    )?;
    r.run_shared_cbv(
        WorkloadId { family: "first-order", workload: "tree_sum_int", param: "20" },
        &build_tree_sum_int(20),
        Some(&build_tree_sum_int(6)),
        &a_both,
        &[B_NONE, B_DEFAULT, B_BOXED],
    )?;
    let src_i64 = zydeco_tree_sum_i64(r.env, 20);
    r.run_zydeco_only(
        WorkloadId { family: "first-order", workload: "tree_sum_i64", param: "20" },
        &src_i64,
        &[B_DEFAULT, B_BOXED],
        None,
    )?;

    r.run_shared_cbv(
        WorkloadId { family: "ho-branch", workload: "if_fn_app", param: "2000000" },
        &build_if_fn_app(2_000_000, "alt"),
        Some(&build_if_fn_app(10, "alt")),
        &a_both,
        &[B_NONE, B_DEFAULT, B_DUP],
    )?;
    r.run_shared_cbv(
        WorkloadId { family: "ho-branch", workload: "if_fn_app_closed", param: "2000000" },
        &build_if_fn_app(2_000_000, "closed"),
        Some(&build_if_fn_app(10, "closed")),
        &a_both,
        &[B_NONE, B_DEFAULT],
    )?;
    r.run_shared_cbv(
        WorkloadId { family: "ho-branch", workload: "if_fn_app_capture", param: "2000000" },
        &build_if_fn_app(2_000_000, "capture"),
        Some(&build_if_fn_app(10, "capture")),
        &a_both,
        &[B_NONE, B_DEFAULT],
    )?;
    for k in 1..=5 {
        let param = format!("k={k};n=500000");
        r.run_shared_cbv(
            WorkloadId { family: "ho-branch", workload: "stage_dispatch_k", param: &param },
            &build_stage_dispatch(k, 500_000),
            Some(&build_stage_dispatch(k, 8)),
            &a_def,
            &[B_DEFAULT, B_DUP],
        )?;
    }
    r.run_shared_cbv(
        WorkloadId { family: "ho-branch", workload: "wide_dispatch_5", param: "1500000" },
        &build_wide_dispatch_5(1_500_000),
        Some(&build_wide_dispatch_5(20)),
        &a_both,
        &[B_NONE, B_DEFAULT, B_DUP],
    )?;

    r.run_shared_cbv(
        WorkloadId { family: "curried", workload: "curried_multi_use", param: "300000" },
        &build_curried_multi_use(300_000),
        Some(&build_curried_multi_use(10)),
        &a_both,
        &[B_NONE, B_DEFAULT],
    )?;
    r.run_shared_cbv(
        WorkloadId { family: "curried", workload: "curried_rec", param: "1000000" },
        &build_curried_rec(1_000_000),
        Some(&build_curried_rec(20)),
        &a_both,
        &[B_NONE, B_DEFAULT],
    )
}

fn run_families_4_to_6(r: &mut Runner<'_>) -> Result<(), AnyError> {
    let a_both = [(AnfOptPlan::None, "anf-none"), (AnfOptPlan::Default, "anf-default")];

    let before = r.rows.len();
    r.run_shared_cbv(
        WorkloadId { family: "pull-iter", workload: "pull_iter_cbv", param: "1000000" },
        &build_pull_iter_cbv(1_000_000),
        Some(&build_pull_iter_cbv(20)),
        &a_both,
        &[],
    )?;
    let pull_exp = r.rows.get(before).map(|row| format!("{}\n", row.stdout_verified));
    let pull_src = zydeco_pull_iter_codata(r.env, 1_000_000);
    r.run_zydeco_only(
        WorkloadId { family: "pull-iter", workload: "pull_iter_codata", param: "1000000" },
        &pull_src,
        &[B_NONE, B_DEFAULT, B_DUP],
        pull_exp.as_deref(),
    )?;

    let before = r.rows.len();
    r.run_shared_cbv(
        WorkloadId { family: "state-exn", workload: "state_exn_cbv", param: "1000000" },
        &build_state_exn_cbv(1_000_000),
        Some(&build_state_exn_cbv(20)),
        &a_both,
        &[],
    )?;
    let state_exp = r.rows.get(before).map(|row| format!("{}\n", row.stdout_verified));
    let state_src = zydeco_state_exn_monadic(r.env, 1_000_000);
    r.run_zydeco_only(
        WorkloadId { family: "state-exn", workload: "state_exn_monadic", param: "1000000" },
        &state_src,
        &[B_NONE, B_DEFAULT, B_DUP],
        state_exp.as_deref(),
    )?;

    let tri_1m = "500000500000\n";
    let thunk_src = zydeco_cbn_thunk_elim(r.env, 1_000_000);
    r.run_zydeco_only(
        WorkloadId { family: "cbn-interop", workload: "cbn_thunk_elim", param: "1000000" },
        &thunk_src,
        &[B_NONE, B_DEFAULT, B_DUP],
        Some(tri_1m),
    )?;
    let stream_src = zydeco_cbn_stream_fusion(r.env, 1_000_000);
    r.run_zydeco_only(
        WorkloadId { family: "cbn-interop", workload: "cbn_stream_fusion", param: "1000000" },
        &stream_src,
        &[B_NONE, B_SPEC, B_DEFAULT, B_DUP],
        Some(tri_1m),
    )
}

fn main() -> Result<(), AnyError> {
    let cli = Cli::parse()?;
    let env = BenchEnv::new()?;
    let mut runner = Runner { env: &env, cli: &cli, rows: Vec::new() };
    run_families_1_to_3(&mut runner)?;
    run_families_4_to_6(&mut runner)?;
    let rows = runner.rows;

    if let Some(ref csv_path) = cli.csv {
        if let Some(parent) = csv_path.parent() {
            fs::create_dir_all(parent)?;
        }
        let mut f = fs::File::create(csv_path)?;
        write_csv(&rows, &mut f)?;
    } else {
        let mut out = std::io::stdout().lock();
        write_csv(&rows, &mut out)?;
        out.flush()?;
    }
    if let Some(ref json_path) = cli.json {
        if let Some(parent) = json_path.parent() {
            fs::create_dir_all(parent)?;
        }
        fs::write(json_path, serde_json::to_string_pretty(&rows)?)?;
    }
    Ok(())
}
