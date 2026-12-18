//! In-process Zydeco native (`exe`) and WASI (`wasm-sps`) toolchain drivers and static IR counters.

use std::{
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};

use zydeco_cli::{
    BuildOptions, CommandCompiler, DiagnosticRenderer, RepresentationStrategy, SpsFragment, SpsPlan,
};
use zydeco_stackir::{
    SpsLowProgram,
    low::{
        syntax::{Stack, StackExt, Value, ValueExt},
        unbox::LocalUnboxing,
    },
};

use crate::{
    harness::{PreparedInvocation, TelemetryHook, telemetry::TelemetryFormat},
    manifest::{ImplementationSpec, LanguageKind, ToolchainId, WorkloadSpec},
    report::ZydecoStaticCounts,
    toolchain::{BinaryInspector, PreparedBuild, Toolchain, ToolchainError},
};

/// Compilation backend selected for a [`ZydecoToolchain`] instance.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ZydecoTargetKind {
    NativeExe,
    WasmSps,
}

/// Configured Zydeco compiler driver sharing the workspace's runtime build cache.
pub struct ZydecoToolchain {
    id: ToolchainId,
    repo_root: PathBuf,
    target_kind: ZydecoTargetKind,
    representation: RepresentationStrategy,
    sps_fragment: SpsFragment,
    sps_plan: SpsPlan,
}

impl ZydecoToolchain {
    pub fn native_default(repo_root: PathBuf) -> Self {
        Self {
            id: ToolchainId("zydeco-exe".to_owned()),
            repo_root,
            target_kind: ZydecoTargetKind::NativeExe,
            representation: RepresentationStrategy::Local,
            sps_fragment: SpsFragment::default(),
            sps_plan: SpsPlan::Default,
        }
    }

    pub fn wasm_default(repo_root: PathBuf) -> Self {
        Self {
            id: ToolchainId("zydeco-wasm".to_owned()),
            repo_root,
            target_kind: ZydecoTargetKind::WasmSps,
            representation: RepresentationStrategy::Local,
            sps_fragment: SpsFragment::default(),
            sps_plan: SpsPlan::Default,
        }
    }

    pub fn with_ablation(
        repo_root: PathBuf, target_kind: ZydecoTargetKind, representation: RepresentationStrategy,
        sps_fragment: SpsFragment, sps_plan: SpsPlan,
    ) -> Self {
        let prefix = match target_kind {
            | ZydecoTargetKind::NativeExe => "zydeco-exe",
            | ZydecoTargetKind::WasmSps => "zydeco-wasm",
        };
        // Keep saved ablation IDs comparable with earlier benchmark runs.
        let fragment_name = match sps_fragment {
            | SpsFragment::BranchJoin => "branch-join",
            | other => other.name(),
        };
        let id = ToolchainId(format!("{prefix}[{},{fragment_name}]", representation.name()));
        Self { id, repo_root, target_kind, representation, sps_fragment, sps_plan }
    }

    fn detect_wasmtime() -> Result<PathBuf, String> {
        let candidate =
            std::env::var_os("WASMTIME").map_or_else(|| PathBuf::from("wasmtime"), PathBuf::from);
        let output = Command::new(&candidate)
            .arg("--version")
            .output()
            .map_err(|err| format!("`{}` unavailable: {err}", candidate.display()))?;
        if !output.status.success() {
            return Err(format!("`{}` --version failed", candidate.display()));
        }
        Ok(candidate)
    }

    fn verify_wasm_rust_target() -> Result<(), String> {
        let output = Command::new("rustc")
            .args(["--print", "target-libdir", "--target", "wasm32-wasip1"])
            .output()
            .map_err(|err| format!("rustc failed: {err}"))?;
        if !output.status.success() {
            return Err("`wasm32-wasip1` Rust target unavailable".to_owned());
        }
        let libdir = PathBuf::from(String::from_utf8_lossy(&output.stdout).trim());
        if !libdir.is_dir() {
            return Err(format!("missing `wasm32-wasip1` sysroot `{}`", libdir.display()));
        }
        Ok(())
    }

    pub fn warm_runtime_cache(&self, scratch_root: &Path) -> Result<(), ToolchainError> {
        let runtime_dir = self.repo_root.join("runtime");
        let warm_dir = scratch_root.join("warm-zydeco");
        let options = BuildOptions::host(warm_dir, runtime_dir).map_err(|err| {
            ToolchainError::SetupFailed { toolchain: self.id.to_string(), message: err.to_string() }
        })?;
        // Trigger runtime cache population via a tiny synthetic check only when needed;
        // `link_native` / `link_wasm` reuse `ZYDECO_RUNTIME_CACHE_DIR` across workloads.
        let _ = options;
        Ok(())
    }

    pub fn count_sps_low(
        program: &SpsLowProgram, representation: RepresentationStrategy,
    ) -> ZydecoStaticCounts {
        let unboxing = LocalUnboxing::with_policy(program, &representation);
        let arena = &program.arena().inner;
        let compus = arena.compus.iter().count();
        let mut product_cells = 0_usize;
        let mut closure_packages = 0_usize;
        let mut eliminated_cells = 0_usize;

        for (id, value) in arena.values.iter() {
            let is_box_candidate =
                matches!(value, Value::VCons(_) | Value::Ext(ValueExt::ClosurePackage(_)));
            let is_unboxed = unboxing.values.contains(id)
                || unboxing.continuation_values.contains(id)
                || unboxing.inline_ctor_payloads.contains(id);
            if is_unboxed {
                if is_box_candidate {
                    eliminated_cells += 1;
                }
                continue;
            }
            match value {
                | Value::VCons(_) => product_cells += 1,
                | Value::Ext(ValueExt::ClosurePackage(_)) => closure_packages += 1,
                | _ => {}
            }
        }

        let continuation_packages = arena
            .stacks
            .iter()
            .filter(|(_, stack)| matches!(stack, Stack::Ext(StackExt::ContinuationPackage(_))))
            .count();

        ZydecoStaticCounts {
            compus,
            product_cells,
            closure_packages,
            continuation_packages,
            eliminated_cells,
            unboxed_vars: unboxing.unboxed_vars.len(),
        }
    }
}

impl Toolchain for ZydecoToolchain {
    fn id(&self) -> &ToolchainId {
        &self.id
    }

    fn language(&self) -> LanguageKind {
        LanguageKind::Zydeco
    }

    fn supports_implementation(&self, spec: &ImplementationSpec) -> bool {
        spec.language == LanguageKind::Zydeco
            && (self.target_kind != ZydecoTargetKind::WasmSps || spec.wasm_compatible)
    }

    fn probe(&self) -> Result<String, String> {
        let rustc = BinaryInspector::probe_command_line("rustc", &["--version"])?;
        match self.target_kind {
            | ZydecoTargetKind::NativeExe => {
                BinaryInspector::probe_command_line("ar", &["--version"]).or_else(|_| {
                    // BSD `ar` on macOS does not support `--version`; check `-V` or binary presence.
                    Command::new("ar")
                        .output()
                        .map(|_| "ar".to_owned())
                        .map_err(|err| format!("`ar` unavailable: {err}"))
                })?;
                Ok(format!(
                    "zydeco {} (cranelift, repr={}, {rustc})",
                    env!("CARGO_PKG_VERSION"),
                    self.representation.name()
                ))
            }
            | ZydecoTargetKind::WasmSps => {
                Self::verify_wasm_rust_target()?;
                let wasmtime = Self::detect_wasmtime()?;
                let wt_ver = BinaryInspector::probe_command_line(
                    &wasmtime.to_string_lossy(),
                    &["--version"],
                )?;
                Ok(format!(
                    "zydeco {} (wasm-sps, repr={}, {wt_ver})",
                    env!("CARGO_PKG_VERSION"),
                    self.representation.name()
                ))
            }
        }
    }

    fn prepare(
        &self, workload: &WorkloadSpec, implementation: &ImplementationSpec, build_dir: &Path,
    ) -> Result<PreparedBuild, ToolchainError> {
        std::fs::create_dir_all(build_dir).map_err(|err| ToolchainError::SetupFailed {
            toolchain: self.id.to_string(),
            message: err.to_string(),
        })?;
        let source_path = implementation.source_path(&workload.manifest_dir);
        let runtime_dir = self.repo_root.join("runtime");
        let build_options =
            BuildOptions::host(build_dir.to_owned(), runtime_dir).map_err(|err| {
                ToolchainError::SetupFailed {
                    toolchain: self.id.to_string(),
                    message: err.to_string(),
                }
            })?;

        let started = Instant::now();
        let compiler = CommandCompiler::default()
            .with_sps_fragment(self.sps_fragment)
            .with_sps_passes(self.sps_plan.clone())
            .with_representation(self.representation);

        let backend = compiler.lower(&source_path).map_err(|err| {
            DiagnosticRenderer::error(&err);
            ToolchainError::CompileFailed {
                toolchain: self.id.to_string(),
                workload: workload.id.to_string(),
                implementation: implementation.name.clone(),
                message: err.to_string(),
            }
        })?;
        let sps_counts = Self::count_sps_low(&backend.sps_low, self.representation);
        let artifact_stem = format!("{}__{}", workload.id.slug(), implementation.name);

        match self.target_kind {
            | ZydecoTargetKind::NativeExe => {
                let native = backend
                    .emit_native(build_options.architecture, build_options.operating_system)
                    .map_err(|err| ToolchainError::CompileFailed {
                        toolchain: self.id.to_string(),
                        workload: workload.id.to_string(),
                        implementation: implementation.name.clone(),
                        message: err.to_string(),
                    })?;
                let exe = build_options
                    .link_native(&artifact_stem, &native.object, &native.foreign_libraries)
                    .map_err(|err| ToolchainError::CompileFailed {
                        toolchain: self.id.to_string(),
                        workload: workload.id.to_string(),
                        implementation: implementation.name.clone(),
                        message: err.to_string(),
                    })?;
                let compile_seconds = started.elapsed().as_secs_f64();
                let mut static_metrics = BinaryInspector::inspect_native(exe.path());
                static_metrics.sps_low = Some(sps_counts);
                let invocation = PreparedInvocation {
                    program: exe.path().to_owned(),
                    prefix_args: Vec::new(),
                    working_dir: self.repo_root.clone(),
                    base_env: Vec::new(),
                    telemetry_hook: Some(TelemetryHook::EnvFile {
                        var_name: zydeco_abi::BENCH_METRICS_ENV.to_owned(),
                        format: TelemetryFormat::ZydecoJson,
                    }),
                };
                Ok(PreparedBuild { invocation, compile_seconds, static_metrics })
            }
            | ZydecoTargetKind::WasmSps => {
                let wasm_obj =
                    backend.emit_wasm_sps().map_err(|err| ToolchainError::CompileFailed {
                        toolchain: self.id.to_string(),
                        workload: workload.id.to_string(),
                        implementation: implementation.name.clone(),
                        message: err.to_string(),
                    })?;
                let wasm = build_options.link_wasm(&artifact_stem, &wasm_obj).map_err(|err| {
                    ToolchainError::CompileFailed {
                        toolchain: self.id.to_string(),
                        workload: workload.id.to_string(),
                        implementation: implementation.name.clone(),
                        message: err.to_string(),
                    }
                })?;
                let compile_seconds = started.elapsed().as_secs_f64();
                let mut static_metrics = BinaryInspector::inspect_wasm(wasm.path());
                static_metrics.sps_low = Some(sps_counts);
                let wasmtime = Self::detect_wasmtime().map_err(|message| {
                    ToolchainError::SetupFailed { toolchain: self.id.to_string(), message }
                })?;
                let invocation = PreparedInvocation {
                    program: wasmtime,
                    prefix_args: vec![
                        "run".to_owned(),
                        "-W".to_owned(),
                        "tail-call=y".to_owned(),
                        "--".to_owned(),
                        wasm.path().display().to_string(),
                    ],
                    working_dir: self.repo_root.clone(),
                    base_env: Vec::new(),
                    telemetry_hook: None,
                };
                Ok(PreparedBuild { invocation, compile_seconds, static_metrics })
            }
        }
    }
}
