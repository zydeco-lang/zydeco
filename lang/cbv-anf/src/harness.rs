//! Shared native compilation, linking, and execution harness for Pipeline A, Pipeline B, and
//! `zydeco-dynamics`.

use crate::anf::{AnfProgram, AnfValidationError};
use crate::closure::ClosureProgram;
use crate::emit::{AnfEmitError, AnfStaticMetrics, emit_object};
use crate::optimize::AnfOptPlan;
use crate::syntax::{BridgeError, TypedCbvProgram};
use serde::{Deserialize, Serialize};
use std::io::Cursor;
use std::path::PathBuf;
use std::process::{Command, Stdio};
use std::sync::{Arc, OnceLock};
use tempfile::TempDir;
use thiserror::Error;
use zydeco_abi::BENCH_METRICS_ENV;
use zydeco_cranelift::{Emitter, NativeEntry, NativeTarget};
use zydeco_dynamics::{ProgKont, Runtime};
use zydeco_foundation::pass::CompilerPass;
use zydeco_session::CompilerSession;
use zydeco_session::source::{PackageId, Project};
use zydeco_stackir::passes::SpsPlan;
use zydeco_stackir::{RootLowerer, SpsFragment, SpsLowPipeline};

/// Runtime GC and SPS stack telemetry read from `ZYDECO_BENCH_METRICS_PATH`.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct RuntimeMetrics {
    pub allocated_bytes: u64,
    pub copied_bytes: u64,
    pub collections: u64,
    pub live_bytes: u64,
    pub peak_semispace_bytes: u64,
    pub sps_capacity_words: usize,
    pub sps_grows: u64,
}

/// Captured result of running a compiled executable or `zydeco-dynamics`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExecutionOutcome {
    pub exit_code: Option<i32>,
    pub stdout: String,
    pub stderr: String,
    pub metrics: Option<RuntimeMetrics>,
}

/// Errors produced by [`HarnessRunner`].
#[derive(Debug, Error)]
pub enum HarnessError {
    #[error(transparent)]
    Io(#[from] std::io::Error),
    #[error(transparent)]
    Bridge(#[from] BridgeError),
    #[error(transparent)]
    Anf(#[from] AnfValidationError),
    #[error(transparent)]
    Emit(#[from] AnfEmitError),
    #[error("Pipeline B error: {0}")]
    PipelineB(String),
    #[error("building runtime archive failed: {0}")]
    RuntimeBuild(String),
    #[error("linking native executable failed: {0}")]
    Link(String),
    #[error("failed to parse runtime metrics JSON: {0}")]
    Metrics(#[from] serde_json::Error),
}

struct RuntimeArchive {
    _dir: TempDir,
    archive: PathBuf,
    main_shim: PathBuf,
}

static RUNTIME_ARCHIVE: OnceLock<RuntimeArchive> = OnceLock::new();

fn repo_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..").canonicalize().expect("repo root")
}

fn primitive_path() -> String {
    repo_root().join("lib/std/primitive/package.zy").to_str().expect("utf8 path").to_owned()
}

fn builtin_path() -> String {
    repo_root().join("lib/std/builtin.zy").to_str().expect("utf8 path").to_owned()
}

fn add_platform_link_libs(cmd: &mut Command) {
    #[cfg(target_os = "linux")]
    {
        cmd.args(["-lpthread", "-ldl", "-lm"]);
    }
    #[cfg(target_os = "macos")]
    {
        let _ = cmd;
    }
}

fn runtime_archive() -> Result<&'static RuntimeArchive, HarnessError> {
    if let Some(rt) = RUNTIME_ARCHIVE.get() {
        return Ok(rt);
    }
    let dir = tempfile::tempdir()?;
    let manifest = repo_root().join("runtime/Cargo.toml");
    let build = Command::new("cargo")
        .args(["build", "--manifest-path"])
        .arg(&manifest)
        .args(["--lib", "--target-dir"])
        .arg(dir.path())
        .output()?;
    if !build.status.success() {
        return Err(HarnessError::RuntimeBuild(format!(
            "stdout:\n{}\nstderr:\n{}",
            String::from_utf8_lossy(&build.stdout),
            String::from_utf8_lossy(&build.stderr)
        )));
    }
    let archive = dir.path().join("debug/libzydeco_runtime.a");
    let main_c = dir.path().join("main_shim.c");
    let main_shim = dir.path().join("main_shim.o");
    std::fs::write(
        &main_c,
        "extern void zydeco_clif_run_process(void);\nint main(void) { zydeco_clif_run_process(); return 0; }\n",
    )?;
    let cc = Command::new("cc").args(["-c"]).arg(&main_c).arg("-o").arg(&main_shim).output()?;
    if !cc.status.success() {
        return Err(HarnessError::RuntimeBuild(format!(
            "main_shim.c compile failed:\n{}",
            String::from_utf8_lossy(&cc.stderr)
        )));
    }
    let _ = RUNTIME_ARCHIVE.set(RuntimeArchive { _dir: dir, archive, main_shim });
    Ok(RUNTIME_ARCHIVE.get().expect("initialized"))
}

/// Shared harness for compiling, linking, and running Pipeline A, Pipeline B, and dynamics.
pub struct HarnessRunner;

impl HarnessRunner {
    /// Lower, optimize, closure-convert, and emit a native object through Pipeline A.
    pub fn compile_pipeline_a(
        program: &TypedCbvProgram, opt: AnfOptPlan,
    ) -> Result<(Vec<u8>, AnfStaticMetrics), HarnessError> {
        let target =
            NativeTarget::host().map_err(|err| HarnessError::PipelineB(err.to_string()))?;
        let anf = AnfProgram::from_cbv(program)?.optimize(opt)?;
        let closure = ClosureProgram::from_anf(&anf, opt == AnfOptPlan::Default);
        Ok(emit_object(&closure, target)?)
    }

    /// Compile, link against `libzydeco_runtime.a`, and run a program through Pipeline A.
    pub fn run_pipeline_a(
        program: &TypedCbvProgram, opt: AnfOptPlan,
    ) -> Result<(ExecutionOutcome, AnfStaticMetrics), HarnessError> {
        let (object, metrics) = Self::compile_pipeline_a(program, opt)?;
        let outcome = Self::link_and_run(&object)?;
        Ok((outcome, metrics))
    }

    /// Analyze a [`TypedCbvProgram`] via [`TypedCbvProgram::to_zydeco_source`] and compile through
    /// Pipeline B (CBPV -> SPS -> SPSLow -> Cranelift).
    pub fn compile_pipeline_b(
        program: &TypedCbvProgram, sps_plan: SpsPlan,
    ) -> Result<Vec<u8>, HarnessError> {
        let source = program.to_zydeco_source(&primitive_path(), &builtin_path())?;
        let dir = tempfile::tempdir()?;
        let file = dir.path().join("main.zy");
        std::fs::write(&file, &source)?;
        let session = CompilerSession::default();
        let analysis = session
            .analyze_package(&PackageId { path: file, name: None }, Arc::new(Project::default()))
            .map_err(|err| HarnessError::PipelineB(err.to_string()))?;
        let exec = session.executable_program(&analysis).map_err(|err| {
            let diags = analysis.outcome().diagnostics();
            HarnessError::PipelineB(format!("{err}; diagnostics={diags:?}\nsource:\n{source}"))
        })?;
        let frag = RootLowerer { fragment: SpsFragment::BranchJoin }
            .run_with_builtin(&exec.core, Some(&exec.builtin));
        let low = SpsLowPipeline.with_optimizations(sps_plan.instantiate()).run_infallible(frag);
        low.validate().map_err(|err| HarnessError::PipelineB(err.to_string()))?;
        let target =
            NativeTarget::host().map_err(|err| HarnessError::PipelineB(err.to_string()))?;
        let artifact = Emitter::new(&low, target)
            .with_entry(NativeEntry::Process)
            .run()
            .map_err(|err| HarnessError::PipelineB(err.to_string()))?;
        Ok(artifact.object)
    }

    /// Compile, link against `libzydeco_runtime.a`, and run a program through Pipeline B.
    pub fn run_pipeline_b(
        program: &TypedCbvProgram, sps_plan: SpsPlan,
    ) -> Result<ExecutionOutcome, HarnessError> {
        let object = Self::compile_pipeline_b(program, sps_plan)?;
        Self::link_and_run(&object)
    }

    /// Execute a [`TypedCbvProgram`] via `zydeco-dynamics` using the shared Zydeco bridge.
    pub fn run_dynamics(program: &TypedCbvProgram) -> Result<ExecutionOutcome, HarnessError> {
        let source = program.to_zydeco_source(&primitive_path(), &builtin_path())?;
        let dir = tempfile::tempdir()?;
        let file = dir.path().join("main.zy");
        std::fs::write(&file, &source)?;
        let session = CompilerSession::default();
        let analysis = session
            .analyze_package(&PackageId { path: file, name: None }, Arc::new(Project::default()))
            .map_err(|err| HarnessError::PipelineB(err.to_string()))?;
        let exec = session.executable_program(&analysis).map_err(|err| {
            let diags = analysis.outcome().diagnostics();
            HarnessError::PipelineB(format!("{err}; diagnostics={diags:?}\nsource:\n{source}"))
        })?;
        let mut input = Cursor::new(Vec::<u8>::new());
        let mut stdout = Vec::<u8>::new();
        let mut stderr = Vec::<u8>::new();
        let args: Vec<String> = Vec::new();
        let kont = {
            let mut rt = Runtime::new(&mut input, &mut stdout, &mut stderr, &args, &exec.core)
                .with_packages(std::slice::from_ref(&exec.builtin));
            rt.run()
        };
        let (exit_code, err_text) = match kont {
            | ProgKont::ExitCode(code) => (Some(code), String::new()),
            | ProgKont::Ret(_) => (Some(0), String::new()),
            | ProgKont::Error(err) => (Some(1), format!("Zydeco runtime: {err}\n")),
        };
        let mut stderr_s = String::from_utf8_lossy(&stderr).into_owned();
        stderr_s.push_str(&err_text);
        Ok(ExecutionOutcome {
            exit_code,
            stdout: String::from_utf8_lossy(&stdout).into_owned(),
            stderr: stderr_s,
            metrics: None,
        })
    }

    /// Link a relocatable `.o` object against `libzydeco_runtime.a` and execute it with
    /// `ZYDECO_BENCH_METRICS_PATH` enabled.
    pub fn link_and_run(object: &[u8]) -> Result<ExecutionOutcome, HarnessError> {
        let rt = runtime_archive()?;
        let dir = tempfile::tempdir()?;
        let obj_path = dir.path().join("mod.o");
        std::fs::write(&obj_path, object)?;
        let exe_path = dir.path().join("prog");
        let metrics_path = dir.path().join("metrics.json");

        let mut cmd = Command::new("cc");
        cmd.arg(&obj_path).arg(&rt.main_shim).arg(&rt.archive);
        add_platform_link_libs(&mut cmd);
        cmd.arg("-o").arg(&exe_path);
        let link = cmd.output()?;
        if !link.status.success() {
            return Err(HarnessError::Link(format!(
                "stdout:\n{}\nstderr:\n{}",
                String::from_utf8_lossy(&link.stdout),
                String::from_utf8_lossy(&link.stderr)
            )));
        }

        let run = Command::new(&exe_path)
            .env(BENCH_METRICS_ENV, &metrics_path)
            .stdin(Stdio::null())
            .output()?;
        let metrics = if metrics_path.is_file() {
            let raw = std::fs::read_to_string(&metrics_path)?;
            Some(serde_json::from_str::<RuntimeMetrics>(&raw)?)
        } else {
            None
        };
        Ok(ExecutionOutcome {
            exit_code: run.status.code(),
            stdout: String::from_utf8_lossy(&run.stdout).into_owned(),
            stderr: String::from_utf8_lossy(&run.stderr).into_owned(),
            metrics,
        })
    }
}
