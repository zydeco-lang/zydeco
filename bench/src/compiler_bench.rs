//! In-process per-phase Zydeco compiler profiler superseding `scripts/bench-check.sh`.

use std::{
    fmt::Write as _,
    hint::black_box,
    num::NonZeroUsize,
    path::{Path, PathBuf},
    time::Instant,
};

use serde::{Deserialize, Serialize};
use thiserror::Error;
use zydeco_cli::{CommandCompiler, TargetArchitecture, TargetOs};

use crate::stats::DistributionSummary;

/// Default representative Zydeco sources profiled when no explicit paths are supplied.
pub const DEFAULT_COMPILER_SOURCES: &[&str] = &[
    "lib/std/std.zy",
    "lib/tests/oopsla/core.zydeco",
    "lib/tests/monadic/shadow.zy",
    "lib/tests/delimcc/try-catch.zy",
    "lib/tests/demos/avl-hash.zy",
];

/// Aggregated per-phase latency distributions for one Zydeco source file.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct CompilerProfileRecord {
    pub source: String,
    pub is_executable: bool,
    pub check_ms: DistributionSummary,
    pub lower_sps_ms: Option<DistributionSummary>,
    pub cranelift_emit_ms: Option<DistributionSummary>,
    pub sps_low_compus: Option<usize>,
    pub object_bytes: Option<usize>,
}

pub struct CompilerProfiler;

impl CompilerProfiler {
    pub fn run(
        repo_root: &Path, sources: &[PathBuf], iterations: NonZeroUsize,
    ) -> Result<Vec<CompilerProfileRecord>, CompilerProfileError> {
        let host_arch = TargetArchitecture::host()
            .map_err(|arch| CompilerProfileError::HostUnsupported(arch.to_owned()))?;
        let host_os =
            TargetOs::host().map_err(|os| CompilerProfileError::HostUnsupported(os.to_owned()))?;

        sources
            .iter()
            .map(|source| Self::profile_one(repo_root, source, iterations, host_arch, host_os))
            .collect()
    }

    fn profile_one(
        repo_root: &Path, source: &Path, iterations: NonZeroUsize, arch: TargetArchitecture,
        os: TargetOs,
    ) -> Result<CompilerProfileRecord, CompilerProfileError> {
        let full_path =
            if source.is_absolute() { source.to_owned() } else { repo_root.join(source) };

        // Warmup & determine whether this source is a standalone executable root or library term.
        let probe_compiler = CommandCompiler::default();
        let analysis = probe_compiler.analyze(&full_path).map_err(|err| {
            CompilerProfileError::CompileFailed {
                path: source.display().to_string(),
                message: err.to_string(),
            }
        })?;
        let is_executable = probe_compiler.executable_program(&analysis).is_ok();

        let count = iterations.get();
        let mut check_samples = Vec::with_capacity(count);
        let mut lower_samples = Vec::with_capacity(count);
        let mut emit_samples = Vec::with_capacity(count);
        let mut sps_low_compus = None;
        let mut object_bytes = None;

        for _ in 0..count {
            // Fresh session each iteration measures cold whole-source analysis deterministically.
            let compiler = CommandCompiler::default();
            let t_check = Instant::now();
            let analysis = black_box(compiler.analyze(black_box(&full_path))).map_err(|err| {
                CompilerProfileError::CompileFailed {
                    path: source.display().to_string(),
                    message: err.to_string(),
                }
            })?;
            check_samples.push(t_check.elapsed().as_secs_f64() * 1_000.0);

            if is_executable {
                let executable = compiler.executable_program(&analysis).map_err(|err| {
                    CompilerProfileError::CompileFailed {
                        path: source.display().to_string(),
                        message: err.to_string(),
                    }
                })?;
                let t_lower = Instant::now();
                let backend =
                    black_box(compiler.lower_executable(black_box(executable))).map_err(|err| {
                        CompilerProfileError::CompileFailed {
                            path: source.display().to_string(),
                            message: err.to_string(),
                        }
                    })?;
                lower_samples.push(t_lower.elapsed().as_secs_f64() * 1_000.0);
                sps_low_compus = Some(backend.sps_low.arena().inner.compus.iter().count());

                let t_emit = Instant::now();
                let artifact = black_box(backend.emit_native(arch, os)).map_err(|err| {
                    CompilerProfileError::CompileFailed {
                        path: source.display().to_string(),
                        message: err.to_string(),
                    }
                })?;
                emit_samples.push(t_emit.elapsed().as_secs_f64() * 1_000.0);
                object_bytes = Some(artifact.object.len());
            }
        }

        Ok(CompilerProfileRecord {
            source: source.display().to_string(),
            is_executable,
            check_ms: DistributionSummary::from_samples(&check_samples)
                .expect("nonempty check samples"),
            lower_sps_ms: DistributionSummary::from_samples(&lower_samples),
            cranelift_emit_ms: DistributionSummary::from_samples(&emit_samples),
            sps_low_compus,
            object_bytes,
        })
    }

    pub fn format_table(records: &[CompilerProfileRecord]) -> String {
        let mut out = String::new();
        let _ = writeln!(
            out,
            "{:<36} {:>11} {:>11} {:>11} {:>11} {:>10} {:>10}",
            "SOURCE", "CHECK(ms)", "CHECK_IQR", "SPS_LOW(ms)", "CLIF(ms)", "COMPUS", "OBJ(KiB)"
        );
        let _ = writeln!(out, "{}", "-".repeat(106));
        for rec in records {
            let lower = rec
                .lower_sps_ms
                .map_or_else(|| "          -".to_owned(), |s| format!("{:>11.3}", s.median));
            let emit = rec
                .cranelift_emit_ms
                .map_or_else(|| "          -".to_owned(), |s| format!("{:>11.3}", s.median));
            let compus = rec.sps_low_compus.map_or_else(|| "-".to_owned(), |c| c.to_string());
            let obj_kib = rec
                .object_bytes
                .map_or_else(|| "-".to_owned(), |b| format!("{:.1}", b as f64 / 1024.0));
            let _ = writeln!(
                out,
                "{:<36} {:>11.3} {:>11.3} {} {} {:>10} {:>10}",
                rec.source, rec.check_ms.median, rec.check_ms.iqr, lower, emit, compus, obj_kib,
            );
        }
        out
    }
}

#[derive(Debug, Error)]
pub enum CompilerProfileError {
    #[error("unsupported host target `{0}`")]
    HostUnsupported(String),
    #[error("failed profiling `{path}`: {message}")]
    CompileFailed { path: String, message: String },
}
