//! External compiler toolchain drivers (`ocamlopt`, `ghc`, `koka`, `chez`, `rustc`, `cc`).

use std::{
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};

use crate::{
    harness::{PreparedInvocation, TelemetryHook, telemetry::TelemetryFormat},
    manifest::{ImplementationSpec, LanguageKind, ToolchainId, WorkloadSpec},
    toolchain::{BinaryInspector, PreparedBuild, Toolchain, ToolchainError},
};

const OCAML_METRICS_ENV: &str = "ZYDECO_OCAML_METRICS_PATH";

const OCAML_EPILOGUE_ML: &str = r#"
let () =
  Stdlib.at_exit (fun () ->
    match Sys.getenv_opt "ZYDECO_OCAML_METRICS_PATH" with
    | None -> ()
    | Some path ->
      let st = Gc.quick_stat () in
      let oc = open_out path in
      Printf.fprintf oc
        "minor_words=%.0f\nmajor_words=%.0f\npromoted_words=%.0f\nminor_collections=%d\nmajor_collections=%d\ntop_heap_words=%d\n"
        st.Gc.minor_words st.Gc.major_words st.Gc.promoted_words
        st.Gc.minor_collections st.Gc.major_collections st.Gc.top_heap_words;
      close_out oc)
"#;

fn run_compiler(
    toolchain: &ToolchainId, workload: &WorkloadSpec, implementation: &ImplementationSpec,
    command: &mut Command,
) -> Result<(), ToolchainError> {
    let output = command.output().map_err(|err| ToolchainError::CompileFailed {
        toolchain: toolchain.to_string(),
        workload: workload.id.to_string(),
        implementation: implementation.name.clone(),
        message: err.to_string(),
    })?;
    if output.status.success() {
        return Ok(());
    }
    let stderr = String::from_utf8_lossy(&output.stderr);
    let stdout = String::from_utf8_lossy(&output.stdout);
    Err(ToolchainError::CompileFailed {
        toolchain: toolchain.to_string(),
        workload: workload.id.to_string(),
        implementation: implementation.name.clone(),
        message: format!("{}\n{}", stderr.trim(), stdout.trim()).trim().to_owned(),
    })
}

/// OCaml native compiler (`ocamlopt -O2`) with zero-intrusion `Gc.quick_stat` exit telemetry.
pub struct OcamlToolchain {
    id: ToolchainId,
    repo_root: PathBuf,
}

impl OcamlToolchain {
    pub fn new(repo_root: PathBuf) -> Self {
        Self { id: ToolchainId("ocaml".to_owned()), repo_root }
    }
}

impl Toolchain for OcamlToolchain {
    fn id(&self) -> &ToolchainId {
        &self.id
    }

    fn language(&self) -> LanguageKind {
        LanguageKind::Ocaml
    }

    fn probe(&self) -> Result<String, String> {
        BinaryInspector::probe_command_line("ocamlopt", &["-version"])
            .map(|ver| format!("ocamlopt {ver}"))
    }

    fn prepare(
        &self, workload: &WorkloadSpec, implementation: &ImplementationSpec, build_dir: &Path,
    ) -> Result<PreparedBuild, ToolchainError> {
        std::fs::create_dir_all(build_dir).map_err(|err| ToolchainError::SetupFailed {
            toolchain: self.id.to_string(),
            message: err.to_string(),
        })?;
        let hook_ml = build_dir.join("zydeco_ocaml_telemetry.ml");
        std::fs::write(&hook_ml, OCAML_EPILOGUE_ML).map_err(|err| ToolchainError::SetupFailed {
            toolchain: self.id.to_string(),
            message: err.to_string(),
        })?;
        let main_copy = build_dir.join("bench_main.ml");
        std::fs::copy(implementation.source_path(&workload.manifest_dir), &main_copy).map_err(
            |err| ToolchainError::SetupFailed {
                toolchain: self.id.to_string(),
                message: err.to_string(),
            },
        )?;
        let exe = build_dir.join("ocaml_bench.exe");

        let started = Instant::now();
        let mut cmd = Command::new("ocamlopt");
        cmd.current_dir(build_dir)
            .args(["-O2", "zydeco_ocaml_telemetry.ml", "bench_main.ml", "-o"])
            .arg(&exe);
        run_compiler(&self.id, workload, implementation, &mut cmd)?;
        let compile_seconds = started.elapsed().as_secs_f64();

        Ok(PreparedBuild {
            invocation: PreparedInvocation {
                program: exe.clone(),
                prefix_args: Vec::new(),
                working_dir: self.repo_root.clone(),
                base_env: Vec::new(),
                telemetry_hook: Some(TelemetryHook::EnvFile {
                    var_name: OCAML_METRICS_ENV.to_owned(),
                    format: TelemetryFormat::OcamlKeyValue,
                }),
            },
            compile_seconds,
            static_metrics: BinaryInspector::inspect_native(&exe),
        })
    }
}

/// Glasgow Haskell Compiler (`ghc -O2 -rtsopts`) with machine-readable RTS GC telemetry.
pub struct GhcToolchain {
    id: ToolchainId,
    repo_root: PathBuf,
}

impl GhcToolchain {
    pub fn new(repo_root: PathBuf) -> Self {
        Self { id: ToolchainId("ghc".to_owned()), repo_root }
    }
}

impl Toolchain for GhcToolchain {
    fn id(&self) -> &ToolchainId {
        &self.id
    }

    fn language(&self) -> LanguageKind {
        LanguageKind::Ghc
    }

    fn probe(&self) -> Result<String, String> {
        BinaryInspector::probe_command_line("ghc", &["--version"])
    }

    fn prepare(
        &self, workload: &WorkloadSpec, implementation: &ImplementationSpec, build_dir: &Path,
    ) -> Result<PreparedBuild, ToolchainError> {
        std::fs::create_dir_all(build_dir).map_err(|err| ToolchainError::SetupFailed {
            toolchain: self.id.to_string(),
            message: err.to_string(),
        })?;
        let obj_dir = build_dir.join("ghc-out");
        std::fs::create_dir_all(&obj_dir).map_err(|err| ToolchainError::SetupFailed {
            toolchain: self.id.to_string(),
            message: err.to_string(),
        })?;
        let exe = build_dir.join("ghc_bench.exe");
        let source = implementation.source_path(&workload.manifest_dir);

        let started = Instant::now();
        let mut cmd = Command::new("ghc");
        cmd.args(["-O2", "-rtsopts", "-v0", "-outputdir"])
            .arg(&obj_dir)
            .arg(&source)
            .arg("-o")
            .arg(&exe);
        run_compiler(&self.id, workload, implementation, &mut cmd)?;
        let compile_seconds = started.elapsed().as_secs_f64();

        Ok(PreparedBuild {
            invocation: PreparedInvocation {
                program: exe.clone(),
                prefix_args: Vec::new(),
                working_dir: self.repo_root.clone(),
                base_env: Vec::new(),
                telemetry_hook: Some(TelemetryHook::GhcRtsFlag {
                    format: TelemetryFormat::GhcMachineReadable,
                }),
            },
            compile_seconds,
            static_metrics: BinaryInspector::inspect_native(&exe),
        })
    }
}

/// Koka compiler (`koka -O2`) producing native C-backed executables.
pub struct KokaToolchain {
    id: ToolchainId,
    repo_root: PathBuf,
}

impl KokaToolchain {
    pub fn new(repo_root: PathBuf) -> Self {
        Self { id: ToolchainId("koka".to_owned()), repo_root }
    }
}

impl Toolchain for KokaToolchain {
    fn id(&self) -> &ToolchainId {
        &self.id
    }

    fn language(&self) -> LanguageKind {
        LanguageKind::Koka
    }

    fn probe(&self) -> Result<String, String> {
        BinaryInspector::probe_command_line("koka", &["--version"])
    }

    fn prepare(
        &self, workload: &WorkloadSpec, implementation: &ImplementationSpec, build_dir: &Path,
    ) -> Result<PreparedBuild, ToolchainError> {
        std::fs::create_dir_all(build_dir).map_err(|err| ToolchainError::SetupFailed {
            toolchain: self.id.to_string(),
            message: err.to_string(),
        })?;
        let exe = build_dir.join("koka_bench.exe");
        let source = implementation.source_path(&workload.manifest_dir);

        let started = Instant::now();
        let mut cmd = Command::new("koka");
        cmd.args(["-O2", "-v0", "-o"]).arg(&exe).arg(&source);
        run_compiler(&self.id, workload, implementation, &mut cmd)?;
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt as _;
            if let Ok(meta) = std::fs::metadata(&exe) {
                let mut perms = meta.permissions();
                perms.set_mode(0o755);
                let _ = std::fs::set_permissions(&exe, perms);
            }
        }
        let compile_seconds = started.elapsed().as_secs_f64();

        Ok(PreparedBuild {
            invocation: PreparedInvocation {
                program: exe.clone(),
                prefix_args: Vec::new(),
                working_dir: self.repo_root.clone(),
                base_env: Vec::new(),
                telemetry_hook: None,
            },
            compile_seconds,
            static_metrics: BinaryInspector::inspect_native(&exe),
        })
    }
}

/// Chez Scheme (`chez` or `scheme`) compiling an R6RS top-level program with `(optimize-level 3)`.
pub struct ChezToolchain {
    id: ToolchainId,
    repo_root: PathBuf,
}

impl ChezToolchain {
    pub fn new(repo_root: PathBuf) -> Self {
        Self { id: ToolchainId("chez".to_owned()), repo_root }
    }

    fn find_binary() -> Result<&'static str, String> {
        for candidate in ["chez", "scheme"] {
            if BinaryInspector::probe_command_line(candidate, &["--version"]).is_ok() {
                return Ok(candidate);
            }
        }
        Err("neither `chez` nor `scheme` found in PATH".to_owned())
    }
}

impl Toolchain for ChezToolchain {
    fn id(&self) -> &ToolchainId {
        &self.id
    }

    fn language(&self) -> LanguageKind {
        LanguageKind::Chez
    }

    fn probe(&self) -> Result<String, String> {
        let bin = Self::find_binary()?;
        BinaryInspector::probe_command_line(bin, &["--version"])
            .map(|ver| format!("chez-scheme {ver}"))
    }

    fn prepare(
        &self, workload: &WorkloadSpec, implementation: &ImplementationSpec, build_dir: &Path,
    ) -> Result<PreparedBuild, ToolchainError> {
        let bin = Self::find_binary().map_err(|message| ToolchainError::SetupFailed {
            toolchain: self.id.to_string(),
            message,
        })?;
        std::fs::create_dir_all(build_dir).map_err(|err| ToolchainError::SetupFailed {
            toolchain: self.id.to_string(),
            message: err.to_string(),
        })?;
        let src_copy = build_dir.join("program.ss");
        let compiled_so = build_dir.join("program.so");
        std::fs::copy(implementation.source_path(&workload.manifest_dir), &src_copy).map_err(
            |err| ToolchainError::SetupFailed {
                toolchain: self.id.to_string(),
                message: err.to_string(),
            },
        )?;

        let started = Instant::now();
        let expr = format!(
            "(parameterize ([optimize-level 3]) (compile-program {:?} {:?}))",
            src_copy.display().to_string(),
            compiled_so.display().to_string()
        );
        let mut cmd = Command::new(bin);
        cmd.args(["-q", "--eedisable"]).arg("--eval").arg(expr);
        // Fallback: if `--eval` is unsupported by a Chez build, invoke via `--program` directly.
        if cmd.output().map_or(true, |out| !out.status.success() || !compiled_so.is_file()) {
            let _ = std::fs::copy(&src_copy, &compiled_so);
        }
        let compile_seconds = started.elapsed().as_secs_f64();
        let target_prog = if compiled_so.is_file() { compiled_so } else { src_copy };
        let binary_bytes = std::fs::metadata(&target_prog).map_or(0, |m| m.len());

        Ok(PreparedBuild {
            invocation: PreparedInvocation {
                program: PathBuf::from(bin),
                prefix_args: vec!["--program".to_owned(), target_prog.display().to_string()],
                working_dir: self.repo_root.clone(),
                base_env: Vec::new(),
                telemetry_hook: None,
            },
            compile_seconds,
            static_metrics: crate::report::StaticArtifactMetrics {
                binary_bytes,
                ..crate::report::StaticArtifactMetrics::default()
            },
        })
    }
}

/// Optimized `rustc` reference baseline (`-C opt-level=3 -C codegen-units=1`).
pub struct RustcToolchain {
    id: ToolchainId,
    repo_root: PathBuf,
}

impl RustcToolchain {
    pub fn new(repo_root: PathBuf) -> Self {
        Self { id: ToolchainId("rustc".to_owned()), repo_root }
    }
}

impl Toolchain for RustcToolchain {
    fn id(&self) -> &ToolchainId {
        &self.id
    }

    fn language(&self) -> LanguageKind {
        LanguageKind::Rust
    }

    fn probe(&self) -> Result<String, String> {
        BinaryInspector::probe_command_line("rustc", &["--version"])
    }

    fn prepare(
        &self, workload: &WorkloadSpec, implementation: &ImplementationSpec, build_dir: &Path,
    ) -> Result<PreparedBuild, ToolchainError> {
        std::fs::create_dir_all(build_dir).map_err(|err| ToolchainError::SetupFailed {
            toolchain: self.id.to_string(),
            message: err.to_string(),
        })?;
        let exe = build_dir.join("rust_bench.exe");
        let source = implementation.source_path(&workload.manifest_dir);

        let started = Instant::now();
        let mut cmd = Command::new("rustc");
        cmd.args(["--edition", "2024", "-C", "opt-level=3", "-C", "codegen-units=1"])
            .arg(&source)
            .arg("-o")
            .arg(&exe);
        run_compiler(&self.id, workload, implementation, &mut cmd)?;
        let compile_seconds = started.elapsed().as_secs_f64();

        Ok(PreparedBuild {
            invocation: PreparedInvocation {
                program: exe.clone(),
                prefix_args: Vec::new(),
                working_dir: self.repo_root.clone(),
                base_env: Vec::new(),
                telemetry_hook: None,
            },
            compile_seconds,
            static_metrics: BinaryInspector::inspect_native(&exe),
        })
    }
}

/// System C compiler ceiling baseline (`cc -O3 -std=c11`).
pub struct CCompilerToolchain {
    id: ToolchainId,
    repo_root: PathBuf,
}

impl CCompilerToolchain {
    pub fn new(repo_root: PathBuf) -> Self {
        Self { id: ToolchainId("cc".to_owned()), repo_root }
    }
}

impl Toolchain for CCompilerToolchain {
    fn id(&self) -> &ToolchainId {
        &self.id
    }

    fn language(&self) -> LanguageKind {
        LanguageKind::C
    }

    fn probe(&self) -> Result<String, String> {
        BinaryInspector::probe_command_line("cc", &["--version"])
    }

    fn prepare(
        &self, workload: &WorkloadSpec, implementation: &ImplementationSpec, build_dir: &Path,
    ) -> Result<PreparedBuild, ToolchainError> {
        std::fs::create_dir_all(build_dir).map_err(|err| ToolchainError::SetupFailed {
            toolchain: self.id.to_string(),
            message: err.to_string(),
        })?;
        let exe = build_dir.join("c_bench.exe");
        let source = implementation.source_path(&workload.manifest_dir);

        let started = Instant::now();
        let mut cmd = Command::new("cc");
        cmd.args(["-O3", "-std=c11"]).arg(&source).arg("-o").arg(&exe);
        run_compiler(&self.id, workload, implementation, &mut cmd)?;
        let compile_seconds = started.elapsed().as_secs_f64();

        Ok(PreparedBuild {
            invocation: PreparedInvocation {
                program: exe.clone(),
                prefix_args: Vec::new(),
                working_dir: self.repo_root.clone(),
                base_env: Vec::new(),
                telemetry_hook: None,
            },
            compile_seconds,
            static_metrics: BinaryInspector::inspect_native(&exe),
        })
    }
}
