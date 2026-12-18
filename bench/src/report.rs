//! Versioned JSON benchmark artifacts, terminal tables, A/B comparisons, and evaluation exports.

use std::{collections::BTreeMap, fmt::Write as _, path::Path, process::Command};

use serde::{Deserialize, Serialize};
use sha3::{Digest as _, Sha3_256};
use thiserror::Error;

use crate::{
    harness::ExecutionMeasurement,
    manifest::{ImplementationRole, LanguageKind, ScaleKind, TierKind, ToolchainId, WorkloadId},
    stats::{ComparisonRatio, GeometricMean},
};

pub const ARTIFACT_SCHEMA_VERSION: u32 = 2;

/// Host hardware, operating-system, translation, and repository provenance for a benchmark run.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct HostMetadata {
    pub os: String,
    pub arch: String,
    pub cpu_brand: Option<String>,
    pub rosetta_translated: bool,
    pub git_commit: Option<String>,
    pub git_dirty: bool,
}

impl HostMetadata {
    pub fn collect(repo_root: &Path) -> Self {
        let git_commit = Self::run_trimmed(repo_root, "git", &["rev-parse", "HEAD"]);
        let git_dirty = Self::run_trimmed(repo_root, "git", &["status", "--porcelain"])
            .is_some_and(|status| !status.is_empty());
        let cpu_brand = Self::detect_cpu_brand(repo_root);
        Self {
            os: std::env::consts::OS.to_owned(),
            arch: std::env::consts::ARCH.to_owned(),
            cpu_brand,
            rosetta_translated: Self::detect_rosetta(),
            git_commit,
            git_dirty,
        }
    }

    fn detect_cpu_brand(repo_root: &Path) -> Option<String> {
        if cfg!(target_os = "macos") {
            Self::run_trimmed(repo_root, "sysctl", &["-n", "machdep.cpu.brand_string"])
        } else if cfg!(target_os = "linux") {
            std::fs::read_to_string("/proc/cpuinfo").ok().and_then(|text| {
                text.lines()
                    .find_map(|line| line.strip_prefix("model name")?.split_once(':'))
                    .map(|(_, brand)| brand.trim().to_owned())
            })
        } else {
            None
        }
    }

    #[cfg(target_os = "macos")]
    fn detect_rosetta() -> bool {
        let mut ret: libc::c_int = 0;
        let mut size = std::mem::size_of::<libc::c_int>();
        let name = c"sysctl.proc_translated";
        let rc = unsafe {
            libc::sysctlbyname(
                name.as_ptr(),
                (&raw mut ret).cast(),
                &mut size,
                std::ptr::null_mut(),
                0,
            )
        };
        rc == 0 && ret == 1
    }

    #[cfg(not(target_os = "macos"))]
    fn detect_rosetta() -> bool {
        false
    }

    fn run_trimmed(cwd: &Path, program: &str, args: &[&str]) -> Option<String> {
        let output = Command::new(program).args(args).current_dir(cwd).output().ok()?;
        if !output.status.success() {
            return None;
        }
        Some(String::from_utf8_lossy(&output.stdout).trim().to_owned())
    }
}

/// Static code-size and compiler-IR attributes extracted during compilation.
#[derive(Clone, Debug, Default, Eq, PartialEq, Serialize, Deserialize)]
pub struct StaticArtifactMetrics {
    pub binary_bytes: u64,
    pub code_section_bytes: Option<u64>,
    pub rodata_section_bytes: Option<u64>,
    pub sps_low: Option<ZydecoStaticCounts>,
}

/// Static `SpsLowProgram` counts recorded for Zydeco compilations.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq, Serialize, Deserialize)]
pub struct ZydecoStaticCounts {
    pub compus: usize,
    pub product_cells: usize,
    pub closure_packages: usize,
    pub continuation_packages: usize,
    /// Native product and closure cells removed, including flattened and inlined tuples.
    /// Both local unboxing fields are absent on backends that do not run this analysis.
    pub eliminated_cells: Option<usize>,
    pub unboxed_vars: Option<usize>,
}

/// Probed version or unavailability status recorded for a toolchain.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct ToolchainRecord {
    pub id: ToolchainId,
    pub language: LanguageKind,
    pub available: bool,
    pub version_or_reason: String,
}

/// One completed `(workload, implementation, toolchain)` entry inside a [`RunArtifact`].
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct BenchmarkRecord {
    pub workload: WorkloadId,
    pub tier: TierKind,
    pub implementation: String,
    pub language: LanguageKind,
    pub role: ImplementationRole,
    pub toolchain: ToolchainId,
    pub source_rel_path: String,
    pub source_sha3_256: String,
    pub compile_seconds: f64,
    pub static_metrics: StaticArtifactMetrics,
    pub execution: ExecutionMeasurement,
}

/// Top-level persisted benchmark report written by `run` and `ablate`.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct RunArtifact {
    pub schema_version: u32,
    pub host: HostMetadata,
    pub scale: ScaleKind,
    pub warmup_runs: usize,
    pub sample_runs: usize,
    pub toolchains: BTreeMap<ToolchainId, ToolchainRecord>,
    pub records: Vec<BenchmarkRecord>,
}

impl RunArtifact {
    pub fn sha3_file(path: &Path) -> Result<String, ReportError> {
        let bytes = std::fs::read(path).map_err(|err| ReportError::Io {
            path: path.display().to_string(),
            message: err.to_string(),
        })?;
        let digest = Sha3_256::digest(&bytes);
        let mut hex = String::with_capacity(64);
        for byte in digest {
            let _ = write!(hex, "{byte:02x}");
        }
        Ok(hex)
    }

    pub fn save_json(&self, path: &Path) -> Result<(), ReportError> {
        if let Some(parent) = path.parent() {
            std::fs::create_dir_all(parent).map_err(|err| ReportError::Io {
                path: parent.display().to_string(),
                message: err.to_string(),
            })?;
        }
        let json = serde_json::to_string_pretty(self)
            .map_err(|err| ReportError::Serialize(err.to_string()))?;
        std::fs::write(path, format!("{json}\n")).map_err(|err| ReportError::Io {
            path: path.display().to_string(),
            message: err.to_string(),
        })
    }

    pub fn load_json(path: &Path) -> Result<Self, ReportError> {
        let text = std::fs::read_to_string(path).map_err(|err| ReportError::Io {
            path: path.display().to_string(),
            message: err.to_string(),
        })?;
        serde_json::from_str(&text).map_err(|err| ReportError::Serialize(err.to_string()))
    }

    pub fn format_terminal_summary(&self) -> String {
        let mut out = String::new();
        let _ = writeln!(
            out,
            "Host: {} {} (rosetta={}, commit={}, dirty={}) | scale={} warmup={} samples={}",
            self.host.os,
            self.host.arch,
            self.host.rosetta_translated,
            self.host.git_commit.as_deref().map_or("unknown", |sha| &sha[..sha.len().min(8)]),
            self.host.git_dirty,
            self.scale,
            self.warmup_runs,
            self.sample_runs,
        );
        let _ = writeln!(
            out,
            "{:<28} {:<16} {:<22} {:>10} {:>10} {:>9} {:>10} {:>8} {:>9}",
            "WORKLOAD",
            "IMPL",
            "TOOLCHAIN",
            "MEDIAN(ms)",
            "IQR(ms)",
            "VS_ZY",
            "ALLOC(KiB)",
            "GCS",
            "CODE(KiB)"
        );
        let _ = writeln!(out, "{}", "-".repeat(130));

        let baseline_samples = self.zydeco_baselines_by_workload();
        let mut tier_ratios: BTreeMap<(TierKind, ToolchainId), Vec<f64>> = BTreeMap::new();

        for rec in &self.records {
            let wall_ms = rec.execution.wall_summary.median * 1_000.0;
            let iqr_ms = rec.execution.wall_summary.iqr * 1_000.0;
            let cand_vec =
                rec.execution.raw_samples.iter().map(|s| s.wall_seconds).collect::<Vec<_>>();
            let ratio_cell = baseline_samples
                .get(&rec.workload)
                .and_then(|base| ComparisonRatio::between(&cand_vec, base))
                .map_or_else(
                    || "     -".to_owned(),
                    |ratio| {
                        if matches!(
                            rec.role,
                            ImplementationRole::Canonical | ImplementationRole::ReferenceCeiling
                        ) {
                            tier_ratios
                                .entry((rec.tier, rec.toolchain.clone()))
                                .or_default()
                                .push(ratio.ratio_median);
                        }
                        format!("{:>8.2}x", ratio.ratio_median)
                    },
                );
            let alloc_kib = rec
                .execution
                .telemetry
                .as_ref()
                .and_then(|t| t.allocated_bytes)
                .map_or_else(|| "-".to_owned(), |bytes| format!("{}", bytes / 1024));
            let gcs = rec
                .execution
                .telemetry
                .as_ref()
                .and_then(|t| t.collections)
                .map_or_else(|| "-".to_owned(), |count| count.to_string());
            let code_kib =
                rec.static_metrics.code_section_bytes.unwrap_or(rec.static_metrics.binary_bytes)
                    as f64
                    / 1024.0;
            let _ = writeln!(
                out,
                "{:<28} {:<16} {:<22} {:>10.3} {:>10.3} {:>9} {:>10} {:>8} {:>9.1}",
                rec.workload.as_str(),
                rec.implementation,
                rec.toolchain.as_str(),
                wall_ms,
                iqr_ms,
                ratio_cell,
                alloc_kib,
                gcs,
                code_kib,
            );
        }

        Self::append_tier_geomeans(&mut out, &tier_ratios);
        out
    }

    fn zydeco_baselines_by_workload(&self) -> BTreeMap<WorkloadId, Vec<f64>> {
        let mut map = BTreeMap::new();
        for rec in &self.records {
            if rec.language == LanguageKind::Zydeco
                && rec.role == ImplementationRole::Canonical
                && rec.toolchain.as_str().starts_with("zydeco-exe")
                && !map.contains_key(&rec.workload)
            {
                let samples =
                    rec.execution.raw_samples.iter().map(|s| s.wall_seconds).collect::<Vec<_>>();
                map.insert(rec.workload.clone(), samples);
            }
        }
        map
    }

    fn append_tier_geomeans(
        out: &mut String, tier_ratios: &BTreeMap<(TierKind, ToolchainId), Vec<f64>>,
    ) {
        if tier_ratios.is_empty() {
            return;
        }
        let _ = writeln!(
            out,
            "\nPer-tier geometric mean wall-time ratio (candidate / canonical zydeco-exe; <1.00x is faster):"
        );
        for ((tier, toolchain), values) in tier_ratios {
            if let Some(geomean) = GeometricMean::compute(values) {
                let _ = writeln!(
                    out,
                    "  {:<18} {:<22} {:>7.3}x  (n={})",
                    tier.as_str(),
                    toolchain.as_str(),
                    geomean,
                    values.len()
                );
            }
        }
    }

    pub fn compare_artifacts(baseline: &Self, candidate: &Self) -> String {
        let mut out = String::new();
        let _ = writeln!(
            out,
            "{:<28} {:<16} {:<20} {:>10} {:>10} {:>24}",
            "WORKLOAD", "IMPL", "TOOLCHAIN", "BASE(ms)", "CAND(ms)", "CAND/BASE [95% CI]"
        );
        let _ = writeln!(out, "{}", "-".repeat(114));

        let base_index = baseline
            .records
            .iter()
            .map(|r| ((&r.workload, &r.implementation, &r.toolchain), r))
            .collect::<BTreeMap<_, _>>();

        let mut all_ratios = Vec::new();
        for cand in &candidate.records {
            let Some(base) =
                base_index.get(&(&cand.workload, &cand.implementation, &cand.toolchain))
            else {
                continue;
            };
            let base_vec =
                base.execution.raw_samples.iter().map(|s| s.wall_seconds).collect::<Vec<_>>();
            let cand_vec =
                cand.execution.raw_samples.iter().map(|s| s.wall_seconds).collect::<Vec<_>>();
            let ratio_str = if let Some(ratio) = ComparisonRatio::between(&cand_vec, &base_vec) {
                all_ratios.push(ratio.ratio_median);
                format!(
                    "{:.3}x [{:.3}x, {:.3}x]",
                    ratio.ratio_median, ratio.ci95_low, ratio.ci95_high
                )
            } else {
                "-".to_owned()
            };
            let _ = writeln!(
                out,
                "{:<28} {:<16} {:<20} {:>10.3} {:>10.3} {:>24}",
                cand.workload.as_str(),
                cand.implementation,
                cand.toolchain.as_str(),
                base.execution.wall_summary.median * 1_000.0,
                cand.execution.wall_summary.median * 1_000.0,
                ratio_str,
            );
        }
        if let Some(geomean) = GeometricMean::compute(&all_ratios) {
            let _ = writeln!(out, "\nOverall geometric mean (candidate / baseline): {geomean:.3}x");
        }
        out
    }

    pub fn export_evaluation(&self, target_dir: &Path) -> Result<(), ReportError> {
        std::fs::create_dir_all(target_dir).map_err(|err| ReportError::Io {
            path: target_dir.display().to_string(),
            message: err.to_string(),
        })?;
        self.save_json(&target_dir.join("results.json"))?;

        let mut md = String::new();
        let _ = writeln!(md, "# Benchmark evaluation snapshot\n");
        let _ = writeln!(
            md,
            "- Host: `{}` (`{}`), Rosetta translated: `{}`",
            self.host.os, self.host.arch, self.host.rosetta_translated
        );
        if let Some(brand) = &self.host.cpu_brand {
            let _ = writeln!(md, "- CPU: `{brand}`");
        }
        let _ = writeln!(
            md,
            "- Revision: `{}` (dirty: `{}`)",
            self.host.git_commit.as_deref().unwrap_or("unknown"),
            self.host.git_dirty
        );
        let _ = writeln!(
            md,
            "- Scale: `{}` ({} warmup, {} timed samples)\n",
            self.scale, self.warmup_runs, self.sample_runs
        );
        let _ = writeln!(md, "## Toolchains\n\n| Toolchain | Status / Version |\n| --- | --- |");
        for tc in self.toolchains.values() {
            let _ = writeln!(md, "| `{}` | `{}` |", tc.id, tc.version_or_reason);
        }
        let _ = writeln!(md, "\n## Summary\n\n```text\n{}```", self.format_terminal_summary());

        let readme_path = target_dir.join("README.md");
        std::fs::write(&readme_path, md).map_err(|err| ReportError::Io {
            path: readme_path.display().to_string(),
            message: err.to_string(),
        })
    }
}

#[derive(Debug, Error)]
pub enum ReportError {
    #[error("report I/O error at `{path}`: {message}")]
    Io { path: String, message: String },
    #[error("report serialization error: {0}")]
    Serialize(String),
}
