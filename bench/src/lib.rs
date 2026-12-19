//! Workspace-integrated cross-compiler and in-tree benchmark framework for Zydeco.

pub mod compiler_bench;
pub mod harness;
pub mod manifest;
pub mod report;
pub mod stats;
pub mod toolchain;

use std::{
    collections::BTreeMap,
    path::{Path, PathBuf},
};

use thiserror::Error;
use zydeco_cli::{RepresentationStrategy, SpsFragment, SpsPlan};

use crate::{
    harness::{BenchmarkHarness, HarnessConfig, HarnessError},
    manifest::{ManifestError, ScaleKind, SuiteCatalog, TierKind, ToolchainId, WorkloadSpec},
    report::{
        ARTIFACT_SCHEMA_VERSION, BenchmarkRecord, HostMetadata, ReportError, RunArtifact,
        ToolchainRecord,
    },
    toolchain::{
        Toolchain, ToolchainError,
        external::{
            CCompilerToolchain, ChezToolchain, GhcToolchain, KokaToolchain, OcamlToolchain,
            RustcToolchain,
        },
        zydeco::{ZydecoTargetKind, ZydecoToolchain},
    },
};

/// Selection and sampling parameters for executing a benchmark suite run.
pub struct SuiteRunPlan {
    pub repo_root: PathBuf,
    pub suites_dir: PathBuf,
    pub scale: ScaleKind,
    pub tier: Option<TierKind>,
    pub workload_filter: Option<String>,
    pub harness: HarnessConfig,
    pub allow_rosetta: bool,
    pub require_all_toolchains: bool,
}

/// Orchestrates toolchain probing, artifact compilation, oracle checks, and measurement collection.
pub struct SuiteRunner;

impl SuiteRunner {
    pub fn default_toolchains(
        repo_root: &Path, filter: Option<&[String]>,
    ) -> Vec<Box<dyn Toolchain>> {
        let all: Vec<Box<dyn Toolchain>> = vec![
            Box::new(ZydecoToolchain::native_default(repo_root.to_owned())),
            Box::new(ZydecoToolchain::wasm_default(repo_root.to_owned())),
            Box::new(OcamlToolchain::new(repo_root.to_owned())),
            Box::new(GhcToolchain::new(repo_root.to_owned())),
            Box::new(KokaToolchain::new(repo_root.to_owned())),
            Box::new(ChezToolchain::new(repo_root.to_owned())),
            Box::new(RustcToolchain::new(repo_root.to_owned())),
            Box::new(CCompilerToolchain::new(repo_root.to_owned())),
        ];
        let Some(names) = filter else {
            return all;
        };
        all.into_iter().filter(|tc| names.iter().any(|wanted| wanted == tc.id().as_str())).collect()
    }

    pub fn ablation_toolchains(
        repo_root: &Path, representations: &[RepresentationStrategy], fragments: &[SpsFragment],
        include_wasm: bool,
    ) -> Vec<Box<dyn Toolchain>> {
        let mut list: Vec<Box<dyn Toolchain>> = Vec::new();
        let mut wasm_ids = std::collections::BTreeSet::new();
        for &fragment in fragments {
            for &repr in representations {
                list.push(Box::new(ZydecoToolchain::with_ablation(
                    repo_root.to_owned(),
                    ZydecoTargetKind::NativeExe,
                    repr,
                    fragment,
                    SpsPlan::Default,
                )));
                if include_wasm {
                    let wasm = ZydecoToolchain::with_ablation(
                        repo_root.to_owned(),
                        ZydecoTargetKind::WasmSps,
                        repr,
                        fragment,
                        SpsPlan::Default,
                    );
                    // Direct, local and shared agree on both scalar boxing and capture layout.
                    if wasm_ids.insert(wasm.id().clone()) {
                        list.push(Box::new(wasm));
                    }
                }
            }
        }
        list
    }

    pub fn probe_toolchains(
        toolchains: &[Box<dyn Toolchain>],
    ) -> BTreeMap<ToolchainId, ToolchainRecord> {
        toolchains
            .iter()
            .map(|tc| {
                let (available, version_or_reason) = match tc.probe() {
                    | Ok(ver) => (true, ver),
                    | Err(reason) => (false, reason),
                };
                (
                    tc.id().clone(),
                    ToolchainRecord {
                        id: tc.id().clone(),
                        language: tc.language(),
                        available,
                        version_or_reason,
                    },
                )
            })
            .collect()
    }

    pub fn execute(
        plan: &SuiteRunPlan, toolchains: &[Box<dyn Toolchain>],
    ) -> Result<RunArtifact, BenchError> {
        let host = HostMetadata::collect(&plan.repo_root);
        if host.rosetta_translated && !plan.allow_rosetta {
            return Err(BenchError::RosettaRejected);
        }

        let catalog = SuiteCatalog::discover(&plan.suites_dir).map_err(Box::new)?;
        let selected = catalog.select(plan.tier, plan.workload_filter.as_deref());
        if selected.is_empty() {
            return Err(BenchError::EmptySelection);
        }

        let probed = Self::probe_toolchains(toolchains);
        if plan.require_all_toolchains {
            for record in probed.values() {
                if !record.available {
                    return Err(BenchError::ToolchainUnavailable {
                        toolchain: record.id.to_string(),
                        reason: record.version_or_reason.clone(),
                    });
                }
            }
        }

        let workspace_temp =
            tempfile::tempdir().map_err(|err| BenchError::TempDir(err.to_string()))?;
        let mut records = Vec::new();

        for workload in selected {
            let Some(scale_spec) = workload.scales.get(&plan.scale) else {
                return Err(BenchError::MissingScale {
                    workload: workload.id.to_string(),
                    scale: plan.scale,
                });
            };
            Self::run_workload(
                plan,
                workload,
                scale_spec,
                toolchains,
                &probed,
                workspace_temp.path(),
                &mut records,
            )?;
        }

        Ok(RunArtifact {
            schema_version: ARTIFACT_SCHEMA_VERSION,
            host,
            scale: plan.scale,
            warmup_runs: plan.harness.warmup_runs,
            sample_runs: plan.harness.sample_runs.get(),
            toolchains: probed,
            records,
        })
    }

    fn run_workload(
        plan: &SuiteRunPlan, workload: &WorkloadSpec, scale_spec: &manifest::ScaleSpec,
        toolchains: &[Box<dyn Toolchain>], probed: &BTreeMap<ToolchainId, ToolchainRecord>,
        temp_root: &Path, out_records: &mut Vec<BenchmarkRecord>,
    ) -> Result<(), BenchError> {
        for implementation in &workload.implementations {
            let source_full = implementation.source_path(&workload.manifest_dir);
            let source_rel = source_full
                .strip_prefix(&plan.repo_root)
                .unwrap_or(&source_full)
                .display()
                .to_string();
            let source_sha3_256 = RunArtifact::sha3_file(&source_full)?;

            for tc in toolchains {
                if !tc.supports_implementation(implementation) {
                    continue;
                }
                let Some(tc_status) = probed.get(tc.id()) else {
                    continue;
                };
                if !tc_status.available {
                    continue;
                }

                let case_slug = format!(
                    "{}__{}__{}",
                    workload.id.slug(),
                    implementation.name,
                    tc.id().as_str().replace(['[', ',', ']'], "_")
                );
                let build_dir = temp_root.join("build").join(&case_slug);
                let run_dir = temp_root.join("run").join(&case_slug);
                std::fs::create_dir_all(&run_dir)
                    .map_err(|err| BenchError::TempDir(err.to_string()))?;

                let prepared =
                    tc.prepare(workload, implementation, &build_dir).map_err(Box::new)?;
                let execution = BenchmarkHarness::measure(
                    plan.harness,
                    &prepared.invocation,
                    scale_spec,
                    &run_dir,
                )
                .map_err(|err| BenchError::ExecutionFailed {
                    workload: workload.id.to_string(),
                    implementation: implementation.name.clone(),
                    toolchain: tc.id().to_string(),
                    source: Box::new(err),
                })?;

                out_records.push(BenchmarkRecord {
                    workload: workload.id.clone(),
                    tier: workload.tier,
                    implementation: implementation.name.clone(),
                    language: implementation.language,
                    role: implementation.role,
                    toolchain: tc.id().clone(),
                    source_rel_path: source_rel.clone(),
                    source_sha3_256: source_sha3_256.clone(),
                    compile_seconds: prepared.compile_seconds,
                    static_metrics: prepared.static_metrics,
                    execution,
                });
            }
        }
        Ok(())
    }
}

#[derive(Debug, Error)]
pub enum BenchError {
    #[error(
        "refusing to collect benchmark timings under Rosetta binary translation (pass `--allow-rosetta` to override)"
    )]
    RosettaRejected,
    #[error("no benchmark workloads matched the requested tier/filter")]
    EmptySelection,
    #[error("required toolchain `{toolchain}` is unavailable: {reason}")]
    ToolchainUnavailable { toolchain: String, reason: String },
    #[error("workload `{workload}` does not define scale `{scale}`")]
    MissingScale { workload: String, scale: ScaleKind },
    #[error("failed creating temporary benchmark directory: {0}")]
    TempDir(String),
    #[error(transparent)]
    Manifest(#[from] Box<ManifestError>),
    #[error(transparent)]
    Toolchain(#[from] Box<ToolchainError>),
    #[error("benchmark `{workload}` (`{implementation}` on `{toolchain}`) failed: {source}")]
    ExecutionFailed {
        workload: String,
        implementation: String,
        toolchain: String,
        #[source]
        source: Box<HarnessError>,
    },
    #[error(transparent)]
    Report(#[from] ReportError),
}
