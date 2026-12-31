use clap::{Args, Parser, Subcommand, ValueEnum};
use std::path::PathBuf;
use zydeco_cranelift::{NativeArch, NativeOs, NativeTarget};
use zydeco_runtime_build::Platform;
use zydeco_surface::metadata::{PackagePath, SourceReference};

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq, ValueEnum)]
pub enum BuildTarget {
    Zir,
    Object,
    Staticlib,
    Sharedlib,
    WasmSps,
    #[default]
    Exe,
}

impl BuildTarget {
    /// Whether the native Cranelift backend produces this target.
    pub fn is_native(self) -> bool {
        match self {
            | Self::Object | Self::Staticlib | Self::Sharedlib | Self::Exe => true,
            | Self::Zir | Self::WasmSps => false,
        }
    }
}

/// Backends that can execute a program with the host Builtin package.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq, ValueEnum)]
pub enum ExecutionTarget {
    #[default]
    Interpreter,
    Exe,
    WasmSps,
}

impl std::fmt::Display for ExecutionTarget {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.to_possible_value().expect("execution target has a CLI name").get_name())
    }
}

/// A test selection expands to concrete backends before execution.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum TestTarget {
    One(ExecutionTarget),
    All,
}

impl TestTarget {
    pub fn parser() -> impl clap::builder::TypedValueParser<Value = Self> {
        use clap::builder::{PossibleValue, PossibleValuesParser, TypedValueParser};
        PossibleValuesParser::new(
            ExecutionTarget::value_variants()
                .iter()
                .filter_map(ValueEnum::to_possible_value)
                .chain([PossibleValue::new("all")]),
        )
        .map(|value| match value.as_str() {
            | "all" => Self::All,
            | _ => Self::One(ExecutionTarget::from_str(&value, false).expect("validated backend")),
        })
    }

    pub fn expand(&self) -> &[ExecutionTarget] {
        match self {
            | Self::One(target) => std::slice::from_ref(target),
            | Self::All => ExecutionTarget::value_variants(),
        }
    }
}

#[derive(Args)]
pub struct ExecutionOptions {
    /// Native runtime sources that replace the built-in runtime, used by exe
    #[arg(short = 'r', long)]
    pub runtime_dir: Option<PathBuf>,
    /// Resolve a compiled library through its checked artifact manifest (repeatable)
    #[arg(long = "link-library", value_name = "MANIFEST")]
    pub link_libraries: Vec<PathBuf>,
}

/// Command-line spelling, translated to the compiler's representation policy at entry.
#[derive(Clone, Copy, Debug, Eq, PartialEq, ValueEnum)]
pub enum RepresentationChoice {
    Boxed,
    Direct,
    Local,
    Shared,
}

/// CLI names of the three SPS fragments.
#[derive(Clone, Copy, Debug, Eq, PartialEq, ValueEnum)]
pub enum SpsFragmentChoice {
    /// Name each pushed frame with a stack let
    Full,
    /// Branch-join shares the waiting stack across all arms of a split (default)
    #[value(name = "br")]
    BranchJoin,
    /// Copy the waiting stack into each arm without stack lets
    #[value(name = "dup")]
    Duplicating,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, ValueEnum)]
pub enum TargetArchitecture {
    #[value(alias = "x86", alias = "amd64")]
    X86_64,
    #[value(alias = "arm64")]
    Aarch64,
}

impl TargetArchitecture {
    pub fn host() -> Result<Self, &'static str> {
        match std::env::consts::ARCH {
            | "x86" | "x86_64" => Ok(Self::X86_64),
            | "aarch64" => Ok(Self::Aarch64),
            | architecture => Err(architecture),
        }
    }

    pub fn platform(self, operating_system: TargetOs) -> Platform {
        match (self, operating_system) {
            | (Self::X86_64, TargetOs::Linux) => Platform::X86_64Linux,
            | (Self::X86_64, TargetOs::Macos) => Platform::X86_64Macos,
            | (Self::Aarch64, TargetOs::Linux) => Platform::Aarch64Linux,
            | (Self::Aarch64, TargetOs::Macos) => Platform::Aarch64Macos,
        }
    }

    pub fn native_target(self, operating_system: TargetOs) -> NativeTarget {
        let architecture = match self {
            | Self::X86_64 => NativeArch::X86_64,
            | Self::Aarch64 => NativeArch::Aarch64,
        };
        let operating_system = match operating_system {
            | TargetOs::Linux => NativeOs::Linux,
            | TargetOs::Macos => NativeOs::Macos,
        };
        NativeTarget::new(architecture, operating_system)
    }
}

impl std::fmt::Display for TargetArchitecture {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(
            self.to_possible_value().expect("target architecture has a CLI name").get_name(),
        )
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, ValueEnum)]
pub enum TargetOs {
    Linux,
    #[value(alias = "darwin")]
    Macos,
}

impl TargetOs {
    pub fn host() -> Result<Self, &'static str> {
        match std::env::consts::OS {
            | "linux" => Ok(Self::Linux),
            | "macos" => Ok(Self::Macos),
            | operating_system => Err(operating_system),
        }
    }
}

#[derive(Parser)]
#[command(version, about, long_about = None,
    after_help = "Packages are loaded from package.zy and workspace.zy in the working directory.")]
pub struct Cli {
    #[command(subcommand)]
    pub command: Commands,
}

#[derive(Subcommand)]
pub enum Commands {
    /// List the project's packages and relationships without checking or executing code
    Show {
        /// Select declared packages by name; omit to list all packages
        #[arg(short = 'p', long = "pkg", visible_alias = "package", value_name = "NAME")]
        packages: Vec<PackagePath>,
    },
    /// List optional compiler passes and SPS fragments, or explain a selected SPS plan
    Passes {
        #[command(flatten)]
        sps: SpsOptions,
    },
    /// Format Zydeco source files in place
    Fmt {
        /// Paths to the files to format
        #[arg(value_name = "FILE", required = true)]
        files: Vec<PathBuf>,
        /// Report files that would change without writing them, and exit
        /// unsuccessfully when at least one file would change
        #[arg(long)]
        check: bool,
    },
    /// Run a zydeco program
    Run {
        #[command(flatten)]
        selection: SourceSelection,
        /// Execution backend
        #[arg(short, long, default_value = "interpreter")]
        target: ExecutionTarget,
        #[command(flatten)]
        execution: ExecutionOptions,
        /// Dry run (don't execute)
        #[arg(long, default_value_t = false)]
        dry: bool,
        /// Environmental arguments to pass to the program
        #[arg(last = true)]
        args: Vec<String>,
    },
    /// Check a source package and its code dependencies, including its declared executable role
    Check {
        #[command(flatten)]
        selection: SourceSelection,
    },
    /// Run explicitly selected test packages with empty stdin
    Test {
        #[command(flatten)]
        selection: SourceSelection,
        /// Execution backend or all; repeat to test multiple backends in order
        #[arg(short, long = "target", default_value = "interpreter", value_parser = TestTarget::parser())]
        targets: Vec<TestTarget>,
        #[command(flatten)]
        execution: ExecutionOptions,
    },
    /// Start the declaration-free terminal REPL
    Repl,
    /// Write every program on the way through the compiler, and where its nodes came from, as
    /// lines of JSON
    Trace {
        /// Path to the source file
        #[arg(value_name = "FILE")]
        file: PathBuf,
        /// Read the text of FILE from standard input; the file need not exist
        #[arg(long)]
        stdin: bool,
        /// Run every program as well: for a moment, and without files, raw memory, or foreign code
        #[arg(long)]
        run: bool,
        #[command(flatten)]
        sps: SpsOptions,
    },
    /// Build a Zydeco program for the selected target
    Build {
        #[command(flatten)]
        selection: SourceSelection,
        /// Target OS (defaults to host OS)
        #[arg(long)]
        target_os: Option<TargetOs>,
        /// Target architecture (defaults to host architecture)
        #[arg(long)]
        target_arch: Option<TargetArchitecture>,
        /// Target backend
        #[arg(short, long, default_value = "exe")]
        target: BuildTarget,
        /// Local representation policy for native, ZASM, and Wasm targets
        #[arg(long)]
        representation: Option<RepresentationChoice>,
        #[command(flatten)]
        pipeline: PipelineOptions,
        /// Build Directory
        #[arg(short = 'b', long)]
        build_dir: Option<PathBuf>,
        /// Native runtime sources that replace the built-in runtime
        #[arg(short = 'r', long)]
        runtime_dir: Option<PathBuf>,
        /// Resolve a compiled library through its checked artifact manifest (repeatable)
        #[arg(long = "link-library", value_name = "MANIFEST")]
        link_libraries: Vec<PathBuf>,
        /// Keep only the executable, for programs that are soon deleted
        #[arg(long, default_value_t = false)]
        disposable: bool,
        /// Run the program after building
        #[arg(short = 'x', long, default_value_t = false)]
        execute: bool,
    },
}

/// Select an existing package or a standalone source; never add declaration files.
#[derive(Args)]
#[group(required = true, multiple = false)]
pub struct SourceSelection {
    /// Package name, or source path (use ./ for an extensionless file)
    #[arg(value_name = "SOURCE")]
    pub file: Option<SourceReference>,
    /// Select declared packages by name; repeat for multiple packages
    #[arg(short = 'p', long = "pkg", visible_alias = "package", value_name = "NAME")]
    pub packages: Vec<PackagePath>,
}

/// Select what happens to the stack program. External text is parsed into phase-owned plan types
/// before source loading.
#[derive(Args, Debug, Default)]
pub struct SpsOptions {
    /// SPS passes: default, none, or a comma-separated list; order and duplicates are preserved
    #[arg(long, value_name = "PLAN")]
    pub sps_passes: Option<String>,
    /// Select the SPS fragment produced by lowering
    #[arg(long, value_enum, value_name = "FRAGMENT")]
    pub sps_fragment: Option<SpsFragmentChoice>,
}

#[derive(Args, Debug, Default)]
pub struct PipelineOptions {
    #[command(flatten)]
    pub sps: SpsOptions,
    /// Trace each selected SPS pass and its execution time on stderr
    #[arg(long)]
    pub trace_passes: bool,
    /// Verify SPS invariants before and after each selected pass
    #[arg(long)]
    pub verify_passes: bool,
    /// Print SPS IR before and after each selected pass on stderr
    #[arg(long)]
    pub dump_passes: bool,
}

#[cfg(test)]
mod tests {
    use super::Cli;
    use clap::{CommandFactory, ValueEnum};
    use clap_complete::{Generator, Shell, generate};
    use std::path::Path;

    const UPDATE: &str = "ZYDECO_UPDATE_COMPLETIONS";

    /// A test owns the tracked scripts because a build script would compile
    /// the front end a second time for the build host.
    #[test]
    fn completions_match_the_command_line() {
        let directory = Path::new(env!("CARGO_MANIFEST_DIR")).join("completions");
        for &shell in Shell::value_variants() {
            let mut script = Vec::new();
            generate(shell, &mut Cli::command(), "zydeco", &mut script);
            let path = directory.join(shell.file_name("zydeco"));
            if std::env::var_os(UPDATE).is_some() {
                std::fs::write(&path, &script).unwrap();
            }
            assert!(
                std::fs::read(&path).unwrap() == script,
                "{} is outdated; rerun this test with {UPDATE}=1",
                path.display(),
            );
        }
    }
}
