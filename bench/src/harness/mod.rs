//! Benchmark execution harness: oracle verification, untimed telemetry pass, warmup, and sampling.

pub mod telemetry;
pub mod unix_rusage;

use std::{
    num::NonZeroUsize,
    path::{Path, PathBuf},
};

use serde::{Deserialize, Serialize};
use thiserror::Error;

use crate::{
    harness::{
        telemetry::{RuntimeTelemetry, TelemetryError, TelemetryFormat},
        unix_rusage::{CaptureBuffers, ProcessRun, ProcessRunError, ProcessSample},
    },
    manifest::ScaleSpec,
    stats::DistributionSummary,
};

/// Invocation plan produced by a [`crate::toolchain::Toolchain`] after compiling one implementation.
#[derive(Clone, Debug)]
pub struct PreparedInvocation {
    pub program: PathBuf,
    pub prefix_args: Vec<String>,
    pub working_dir: PathBuf,
    pub base_env: Vec<(String, String)>,
    pub telemetry_hook: Option<TelemetryHook>,
}

/// Optional mechanism used to collect GC/stack metrics on an untimed preflight run.
#[derive(Clone, Debug)]
pub enum TelemetryHook {
    EnvFile { var_name: String, format: TelemetryFormat },
    GhcRtsFlag { format: TelemetryFormat },
}

/// Sampling parameters controlling warmup, sample count, and collector telemetry.
#[derive(Clone, Copy, Debug)]
pub struct HarnessConfig {
    pub warmup_runs: usize,
    pub sample_runs: NonZeroUsize,
    pub collect_telemetry: bool,
}

impl HarnessConfig {
    pub fn verify_only() -> Self {
        Self { warmup_runs: 0, sample_runs: NonZeroUsize::MIN, collect_telemetry: true }
    }
}

/// Aggregated timing, RSS, and collector measurements for one `(workload, implementation, toolchain)`.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct ExecutionMeasurement {
    pub wall_summary: DistributionSummary,
    pub user_summary: DistributionSummary,
    pub peak_rss_bytes: u64,
    pub raw_samples: Vec<ProcessSample>,
    pub telemetry: Option<RuntimeTelemetry>,
}

pub struct BenchmarkHarness;

impl BenchmarkHarness {
    pub fn measure(
        config: HarnessConfig, invocation: &PreparedInvocation, scale: &ScaleSpec,
        scratch_dir: &Path,
    ) -> Result<ExecutionMeasurement, HarnessError> {
        let mut buffers = CaptureBuffers::in_dir(scratch_dir)?;

        // 1. Oracle preflight + optional runtime telemetry pass (untimed, so exit JSON file I/O
        // never perturbs timed samples).
        let telemetry = Self::run_preflight_and_telemetry(
            config.collect_telemetry,
            invocation,
            scale,
            scratch_dir,
            &mut buffers,
        )?;

        // 2. Warmup iterations (verify exit status and oracle on every warmup too).
        let full_args = Self::compose_args(&invocation.prefix_args, &scale.args, None);
        for _ in 0..config.warmup_runs {
            let run = buffers.execute(
                &invocation.program,
                &full_args,
                &invocation.working_dir,
                &invocation.base_env,
            )?;
            Self::verify_oracle(&run, &scale.expected_stdout)?;
        }

        // 3. Timed sample iterations.
        let mut raw_samples = Vec::with_capacity(config.sample_runs.get());
        let mut peak_rss_bytes = 0_u64;
        for _ in 0..config.sample_runs.get() {
            let run = buffers.execute(
                &invocation.program,
                &full_args,
                &invocation.working_dir,
                &invocation.base_env,
            )?;
            Self::verify_oracle(&run, &scale.expected_stdout)?;
            peak_rss_bytes = peak_rss_bytes.max(run.sample.max_rss_bytes);
            raw_samples.push(run.sample);
        }

        let wall_vec = raw_samples.iter().map(|sample| sample.wall_seconds).collect::<Vec<_>>();
        let user_vec = raw_samples.iter().map(|sample| sample.user_seconds).collect::<Vec<_>>();
        let wall_summary = DistributionSummary::from_samples(&wall_vec)
            .expect("nonempty finite wall-clock sample vector");
        let user_summary = DistributionSummary::from_samples(&user_vec)
            .expect("nonempty finite user-CPU sample vector");

        Ok(ExecutionMeasurement {
            wall_summary,
            user_summary,
            peak_rss_bytes,
            raw_samples,
            telemetry,
        })
    }

    fn run_preflight_and_telemetry(
        collect_telemetry: bool, invocation: &PreparedInvocation, scale: &ScaleSpec,
        scratch_dir: &Path, buffers: &mut CaptureBuffers,
    ) -> Result<Option<RuntimeTelemetry>, HarnessError> {
        let telemetry_path = scratch_dir.join("telemetry.out");
        let _ = std::fs::remove_file(&telemetry_path);

        let mut env = invocation.base_env.clone();
        let mut ghc_extra: Option<Vec<String>> = None;
        let active_format = if collect_telemetry {
            match &invocation.telemetry_hook {
                | Some(TelemetryHook::EnvFile { var_name, format }) => {
                    env.push((var_name.clone(), telemetry_path.display().to_string()));
                    Some(*format)
                }
                | Some(TelemetryHook::GhcRtsFlag { format }) => {
                    ghc_extra = Some(vec![
                        "+RTS".to_owned(),
                        format!("-t{}", telemetry_path.display()),
                        "--machine-readable".to_owned(),
                        "-RTS".to_owned(),
                    ]);
                    Some(*format)
                }
                | None => None,
            }
        } else {
            None
        };

        let args = Self::compose_args(&invocation.prefix_args, &scale.args, ghc_extra.as_deref());
        let run = buffers.execute(&invocation.program, &args, &invocation.working_dir, &env)?;
        Self::verify_oracle(&run, &scale.expected_stdout)?;

        match active_format {
            | Some(format) if telemetry_path.is_file() => {
                Ok(Some(RuntimeTelemetry::read_file(&telemetry_path, format)?))
            }
            | _ => Ok(None),
        }
    }

    fn compose_args(
        prefix: &[String], scale_args: &[String], extra_suffix: Option<&[String]>,
    ) -> Vec<String> {
        let mut combined = Vec::with_capacity(
            prefix.len() + scale_args.len() + extra_suffix.map_or(0, <[String]>::len),
        );
        combined.extend_from_slice(prefix);
        combined.extend_from_slice(scale_args);
        if let Some(suffix) = extra_suffix {
            combined.extend_from_slice(suffix);
        }
        combined
    }

    fn verify_oracle(run: &ProcessRun, expected_stdout: &str) -> Result<(), HarnessError> {
        if run.exit_code != Some(0) {
            return Err(HarnessError::NonZeroExit {
                exit_code: run.exit_code,
                signal: run.signal,
                stderr: run.stderr.trim().to_owned(),
            });
        }
        if run.stdout != expected_stdout {
            return Err(HarnessError::OracleMismatch {
                expected: expected_stdout.to_owned(),
                actual: run.stdout.clone(),
            });
        }
        Ok(())
    }
}

#[derive(Debug, Error)]
pub enum HarnessError {
    #[error(transparent)]
    Process(#[from] ProcessRunError),
    #[error("execution failed (exit={exit_code:?}, signal={signal:?}): {stderr}")]
    NonZeroExit { exit_code: Option<i32>, signal: Option<i32>, stderr: String },
    #[error("output oracle mismatch: expected `{expected:?}`, got `{actual:?}`")]
    OracleMismatch { expected: String, actual: String },
    #[error(transparent)]
    Telemetry(#[from] TelemetryError),
}
