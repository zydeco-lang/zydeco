//! Command-line entrypoint for `zydeco-bench` (`cargo bench-zydeco`).

use std::{num::NonZeroUsize, path::PathBuf, process::ExitCode, str::FromStr as _};

use clap::{Parser, Subcommand};
use zydeco_bench::{
    SuiteRunPlan, SuiteRunner,
    compiler_bench::{CompilerProfiler, DEFAULT_COMPILER_SOURCES},
    harness::HarnessConfig,
    manifest::{ScaleKind, SuiteCatalog, TierKind},
    report::RunArtifact,
};
use zydeco_cli::{RepresentationStrategy, SpsScheme};

#[derive(Parser)]
#[command(
    name = "zydeco-bench",
    about = "Cross-compiler and in-tree benchmark framework for Zydeco"
)]
struct Cli {
    /// Repository root directory (defaults to parent of `bench/`).
    #[arg(long)]
    repo_root: Option<PathBuf>,
    #[command(subcommand)]
    command: Commands,
}

#[derive(Subcommand)]
enum Commands {
    /// List discovered benchmark suites, tiers, scales, and implementations.
    List {
        #[arg(long)]
        tier: Option<TierKind>,
    },
    /// Probe configured Zydeco and external compiler toolchains on this host.
    Toolchains,
    /// Compile and verify exact output oracles across workloads (defaults to `smoke` scale).
    Verify {
        #[arg(long, default_value = "smoke")]
        scale: ScaleKind,
        #[arg(long)]
        tier: Option<TierKind>,
        #[arg(long)]
        workload: Option<String>,
        #[arg(long, value_delimiter = ',')]
        toolchains: Option<Vec<String>>,
        #[arg(long)]
        require_toolchains: bool,
        #[arg(long)]
        allow_rosetta: bool,
    },
    /// Run cross-compiler runtime benchmarks and collect timing, RSS, and GC telemetry.
    Run {
        #[arg(long, default_value = "standard")]
        scale: ScaleKind,
        #[arg(long)]
        tier: Option<TierKind>,
        #[arg(long)]
        workload: Option<String>,
        #[arg(long, value_delimiter = ',')]
        toolchains: Option<Vec<String>>,
        #[arg(long, default_value_t = 3)]
        warmup: usize,
        #[arg(long, default_value = "10")]
        samples: NonZeroUsize,
        #[arg(long)]
        save: Option<PathBuf>,
        #[arg(long)]
        require_toolchains: bool,
        #[arg(long)]
        allow_rosetta: bool,
    },
    /// Sweep Zydeco representation policies and SPS schemes on selected workloads.
    Ablate {
        #[arg(long, default_value = "standard")]
        scale: ScaleKind,
        #[arg(long)]
        tier: Option<TierKind>,
        #[arg(long)]
        workload: Option<String>,
        #[arg(long, value_delimiter = ',', default_value = "boxed,direct,local,shared")]
        representations: Vec<String>,
        #[arg(long, value_delimiter = ',', default_value = "branch-join")]
        sps_schemes: Vec<String>,
        #[arg(long)]
        include_wasm: bool,
        #[arg(long, default_value_t = 2)]
        warmup: usize,
        #[arg(long, default_value = "7")]
        samples: NonZeroUsize,
        #[arg(long)]
        save: Option<PathBuf>,
        #[arg(long)]
        allow_rosetta: bool,
    },
    /// Profile in-process Zydeco compiler phase latencies (`check`, `sps-low`, `cranelift`).
    Compiler {
        #[arg(long, default_value = "10")]
        iterations: NonZeroUsize,
        sources: Vec<PathBuf>,
    },
    /// Compare two saved JSON benchmark artifacts with 95% bootstrap confidence intervals.
    Compare { baseline: PathBuf, candidate: PathBuf },
    /// Export a saved JSON benchmark artifact into a dated `docs/evaluations/` study directory.
    Export {
        artifact: PathBuf,
        #[arg(long = "into")]
        target_dir: PathBuf,
    },
}

struct App;

impl App {
    fn default_repo_root() -> PathBuf {
        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .expect("bench crate sits inside repository root")
            .to_owned()
    }

    fn parse_representation(raw: &str) -> Result<RepresentationStrategy, String> {
        match raw {
            | "boxed" => Ok(RepresentationStrategy::Boxed),
            | "direct" => Ok(RepresentationStrategy::Direct),
            | "local" => Ok(RepresentationStrategy::Local),
            | "shared" => Ok(RepresentationStrategy::Shared),
            | _ => Err(format!(
                "unknown representation `{raw}` (expected boxed, direct, local, shared)"
            )),
        }
    }

    fn parse_scheme(raw: &str) -> Result<SpsScheme, String> {
        match raw {
            | "branch-join" => Ok(SpsScheme::BranchJoin),
            | "dup" | "duplicating" => Ok(SpsScheme::Duplicating),
            | "full" => Ok(SpsScheme::Full),
            | _ => Err(format!("unknown SPS scheme `{raw}` (expected branch-join, dup, full)")),
        }
    }

    fn list_suites(suites_dir: &std::path::Path, tier: Option<TierKind>) -> Result<(), String> {
        let catalog = SuiteCatalog::discover(suites_dir).map_err(|err| err.to_string())?;
        for spec in catalog.select(tier, None) {
            let scales = spec.scales.keys().map(|k| k.as_str()).collect::<Vec<_>>().join(",");
            let impls = spec
                .implementations
                .iter()
                .map(|imp| format!("{}:{}", imp.name, imp.language))
                .collect::<Vec<_>>()
                .join(", ");
            println!("{:<28} [{}]  impls: {} — {}", spec.id, scales, impls, spec.summary);
        }
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    fn run_ablate(
        repo_root: PathBuf, suites_dir: PathBuf, scale: ScaleKind, tier: Option<TierKind>,
        workload: Option<String>, representations: &[String], sps_schemes: &[String],
        include_wasm: bool, warmup: usize, samples: NonZeroUsize, save: Option<PathBuf>,
        allow_rosetta: bool,
    ) -> Result<(), String> {
        let reprs = representations
            .iter()
            .map(|raw| Self::parse_representation(raw))
            .collect::<Result<Vec<_>, _>>()?;
        let schemes =
            sps_schemes.iter().map(|raw| Self::parse_scheme(raw)).collect::<Result<Vec<_>, _>>()?;
        let selected_tcs =
            SuiteRunner::ablation_toolchains(&repo_root, &reprs, &schemes, include_wasm);
        let plan = SuiteRunPlan {
            repo_root,
            suites_dir,
            scale,
            tier,
            workload_filter: workload,
            harness: HarnessConfig {
                warmup_runs: warmup,
                sample_runs: samples,
                collect_telemetry: true,
            },
            allow_rosetta,
            require_all_toolchains: true,
        };
        let artifact = SuiteRunner::execute(&plan, &selected_tcs).map_err(|err| err.to_string())?;
        print!("{}", artifact.format_terminal_summary());
        if let Some(path) = save {
            artifact.save_json(&path).map_err(|err| err.to_string())?;
            println!("Saved ablation artifact to `{}`.", path.display());
        }
        Ok(())
    }

    fn run(cli: Cli) -> Result<(), String> {
        let repo_root = cli.repo_root.unwrap_or_else(Self::default_repo_root);
        let suites_dir = repo_root.join("bench/suites");

        match cli.command {
            | Commands::List { tier } => Self::list_suites(&suites_dir, tier),
            | Commands::Toolchains => {
                let toolchains = SuiteRunner::default_toolchains(&repo_root, None);
                let probed = SuiteRunner::probe_toolchains(&toolchains);
                for rec in probed.values() {
                    let badge = if rec.available { "READY" } else { "UNAVAILABLE" };
                    println!("{:<14} {:<12} {}", rec.id, badge, rec.version_or_reason);
                }
                Ok(())
            }
            | Commands::Verify {
                scale,
                tier,
                workload,
                toolchains,
                require_toolchains,
                allow_rosetta,
            } => {
                let selected_tcs =
                    SuiteRunner::default_toolchains(&repo_root, toolchains.as_deref());
                let plan = SuiteRunPlan {
                    repo_root,
                    suites_dir,
                    scale,
                    tier,
                    workload_filter: workload,
                    harness: HarnessConfig::verify_only(),
                    allow_rosetta,
                    require_all_toolchains: require_toolchains,
                };
                let artifact =
                    SuiteRunner::execute(&plan, &selected_tcs).map_err(|err| err.to_string())?;
                print!("{}", artifact.format_terminal_summary());
                println!("Verified {} workload/toolchain pairs.", artifact.records.len());
                Ok(())
            }
            | Commands::Run {
                scale,
                tier,
                workload,
                toolchains,
                warmup,
                samples,
                save,
                require_toolchains,
                allow_rosetta,
            } => {
                let selected_tcs =
                    SuiteRunner::default_toolchains(&repo_root, toolchains.as_deref());
                let plan = SuiteRunPlan {
                    repo_root,
                    suites_dir,
                    scale,
                    tier,
                    workload_filter: workload,
                    harness: HarnessConfig {
                        warmup_runs: warmup,
                        sample_runs: samples,
                        collect_telemetry: true,
                    },
                    allow_rosetta,
                    require_all_toolchains: require_toolchains,
                };
                let artifact =
                    SuiteRunner::execute(&plan, &selected_tcs).map_err(|err| err.to_string())?;
                print!("{}", artifact.format_terminal_summary());
                if let Some(path) = save {
                    artifact.save_json(&path).map_err(|err| err.to_string())?;
                    println!("Saved benchmark artifact to `{}`.", path.display());
                }
                Ok(())
            }
            | Commands::Ablate {
                scale,
                tier,
                workload,
                representations,
                sps_schemes,
                include_wasm,
                warmup,
                samples,
                save,
                allow_rosetta,
            } => Self::run_ablate(
                repo_root,
                suites_dir,
                scale,
                tier,
                workload,
                &representations,
                &sps_schemes,
                include_wasm,
                warmup,
                samples,
                save,
                allow_rosetta,
            ),
            | Commands::Compiler { iterations, sources } => {
                let paths = if sources.is_empty() {
                    DEFAULT_COMPILER_SOURCES.iter().map(PathBuf::from).collect()
                } else {
                    sources
                };
                let records = CompilerProfiler::run(&repo_root, &paths, iterations)
                    .map_err(|err| err.to_string())?;
                print!("{}", CompilerProfiler::format_table(&records));
                Ok(())
            }
            | Commands::Compare { baseline, candidate } => {
                let base = RunArtifact::load_json(&baseline).map_err(|err| err.to_string())?;
                let cand = RunArtifact::load_json(&candidate).map_err(|err| err.to_string())?;
                print!("{}", RunArtifact::compare_artifacts(&base, &cand));
                Ok(())
            }
            | Commands::Export { artifact, target_dir } => {
                let loaded = RunArtifact::load_json(&artifact).map_err(|err| err.to_string())?;
                loaded.export_evaluation(&target_dir).map_err(|err| err.to_string())?;
                println!("Exported evaluation snapshot to `{}`.", target_dir.display());
                Ok(())
            }
        }
    }
}

fn main() -> ExitCode {
    let _ = ScaleKind::from_str("smoke");
    let cli = Cli::parse();
    match App::run(cli) {
        | Ok(()) => ExitCode::SUCCESS,
        | Err(error) => {
            eprintln!("error: {error}");
            ExitCode::FAILURE
        }
    }
}
