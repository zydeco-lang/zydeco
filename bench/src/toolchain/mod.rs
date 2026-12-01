//! Pluggable compiler toolchain contract and binary section-size inspector.

pub mod external;
pub mod zydeco;

use std::{path::Path, process::Command};

use object::{Object as _, ObjectSection as _, SectionKind};
use thiserror::Error;
use wasmparser::{Parser as WasmParser, Payload};

use crate::{
    harness::PreparedInvocation,
    manifest::{ImplementationSpec, LanguageKind, ToolchainId, WorkloadSpec},
    report::StaticArtifactMetrics,
};

/// Result of compiling one workload implementation with a [`Toolchain`].
#[derive(Clone, Debug)]
pub struct PreparedBuild {
    pub invocation: PreparedInvocation,
    pub compile_seconds: f64,
    pub static_metrics: StaticArtifactMetrics,
}

/// Pluggable compiler backend able to compile implementations of one [`LanguageKind`].
pub trait Toolchain {
    fn id(&self) -> &ToolchainId;
    fn language(&self) -> LanguageKind;
    fn probe(&self) -> Result<String, String>;
    fn supports_implementation(&self, spec: &ImplementationSpec) -> bool {
        spec.language == self.language()
    }
    fn prepare(
        &self, workload: &WorkloadSpec, implementation: &ImplementationSpec, build_dir: &Path,
    ) -> Result<PreparedBuild, ToolchainError>;
}

/// Inspects native ELF/Mach-O executables and Wasm modules for `.text` and `.rodata` sizes.
pub struct BinaryInspector;

impl BinaryInspector {
    pub fn inspect_native(path: &Path) -> StaticArtifactMetrics {
        let Ok(bytes) = std::fs::read(path) else {
            return StaticArtifactMetrics::default();
        };
        let binary_bytes = bytes.len() as u64;
        let Ok(file) = object::File::parse(&*bytes) else {
            return StaticArtifactMetrics { binary_bytes, ..StaticArtifactMetrics::default() };
        };
        let mut code_bytes = 0_u64;
        let mut rodata_bytes = 0_u64;
        for section in file.sections() {
            match section.kind() {
                | SectionKind::Text => code_bytes += section.size(),
                | SectionKind::ReadOnlyData
                | SectionKind::ReadOnlyDataWithRel
                | SectionKind::ReadOnlyString => rodata_bytes += section.size(),
                | _ => {}
            }
        }
        StaticArtifactMetrics {
            binary_bytes,
            code_section_bytes: Some(code_bytes),
            rodata_section_bytes: Some(rodata_bytes),
            sps_low: None,
        }
    }

    pub fn inspect_wasm(path: &Path) -> StaticArtifactMetrics {
        let Ok(bytes) = std::fs::read(path) else {
            return StaticArtifactMetrics::default();
        };
        let binary_bytes = bytes.len() as u64;
        let mut code_bytes = 0_u64;
        let mut data_bytes = 0_u64;
        for payload in WasmParser::new(0).parse_all(&bytes).flatten() {
            match payload {
                | Payload::CodeSectionStart { size, .. } => code_bytes += u64::from(size),
                | Payload::DataSection(reader) => {
                    let range = reader.range();
                    data_bytes += range.end.saturating_sub(range.start);
                }
                | _ => {}
            }
        }
        StaticArtifactMetrics {
            binary_bytes,
            code_section_bytes: Some(code_bytes),
            rodata_section_bytes: Some(data_bytes),
            sps_low: None,
        }
    }

    pub fn probe_command_line(program: &str, args: &[&str]) -> Result<String, String> {
        let output = Command::new(program)
            .args(args)
            .output()
            .map_err(|err| format!("`{program}`: {err}"))?;
        if !output.status.success() {
            let stderr = String::from_utf8_lossy(&output.stderr);
            return Err(format!("`{program}` exited with {}: {}", output.status, stderr.trim()));
        }
        let stdout = String::from_utf8_lossy(&output.stdout);
        let stderr = String::from_utf8_lossy(&output.stderr);
        let first = stdout
            .lines()
            .chain(stderr.lines())
            .map(str::trim)
            .find(|line| !line.is_empty())
            .unwrap_or(program);
        Ok(first.to_owned())
    }
}

#[derive(Debug, Error)]
pub enum ToolchainError {
    #[error(
        "toolchain `{toolchain}` failed compiling `{workload}` (`{implementation}`): {message}"
    )]
    CompileFailed { toolchain: String, workload: String, implementation: String, message: String },
    #[error("toolchain `{toolchain}` initialization failed: {message}")]
    SetupFailed { toolchain: String, message: String },
}
