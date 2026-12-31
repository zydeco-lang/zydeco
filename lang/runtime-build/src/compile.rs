use crate::{NativeTool, Platform, RuntimeBuildError, ToolError};
use std::{
    ffi::OsStr,
    path::{Path, PathBuf},
    process::Command,
};

/// Code generation options of every runtime crate, and part of each cache key.
///
/// `lto=off` keeps exports that only generated objects reference.
/// Without LTO nothing reads LLVM bitcode, which `rustc` would otherwise embed.
pub const RUNTIME_CODEGEN: [&str; 5] =
    ["opt-level=2", "codegen-units=1", "panic=abort", "lto=off", "embed-bitcode=no"];

pub const WASM_TARGET: &str = "wasm32-wasip1";

/// Compiled runtime crates in one directory.
#[derive(Clone, Debug)]
pub struct RuntimeCrates {
    pub directory: PathBuf,
}

impl RuntimeCrates {
    pub fn rlib(&self, name: &str) -> PathBuf {
        self.directory.join(format!("lib{name}.rlib"))
    }
}

/// Compiles staged runtime sources for one target.
#[derive(Clone, Debug)]
pub struct RuntimeCompiler<'a> {
    rustc: &'a OsStr,
    target: &'a str,
    sources: &'a Path,
    /// Rust's own sources, which panic locations inside the standard library name.
    rust_sources: PathBuf,
}

struct CrateBuild<'a> {
    root: &'a str,
    name: &'a str,
    kind: &'a str,
    features: &'a [&'a str],
    dependencies: &'a [&'a str],
}

impl<'a> RuntimeCompiler<'a> {
    /// Prepare to compile the `sources` directory
    /// that [`RuntimeSources::stage`](crate::RuntimeSources::stage) filled.
    pub fn new(rustc: &'a OsStr, target: &'a str, sources: &'a Path) -> Result<Self, ToolError> {
        let sysroot = NativeTool::Rustc.output(Command::new(rustc).args(["--print", "sysroot"]))?;
        let rust_sources = Path::new(sysroot.trim_end()).join("lib/rustlib/src/rust");
        Ok(Self { rustc, target, sources, rust_sources })
    }

    /// Verbose version text, which identifies the toolchain in cache keys.
    pub fn version(rustc: &OsStr) -> Result<String, ToolError> {
        NativeTool::Rustc.output(Command::new(rustc).args(["-v", "-V"]))
    }

    /// Compile the native runtime and the crates it depends on into `directory`.
    pub fn native_crates(&self, directory: &Path) -> Result<RuntimeCrates, RuntimeBuildError> {
        let crates = self.model_crates(directory, &["runtime"], &["std"])?;
        self.compile(
            &Self::stub("rlib", &["process-entry"]),
            &crates,
            &crates.rlib("zydeco_runtime"),
        )?;
        Ok(crates)
    }

    /// Compile the WASI host and the crates it depends on into `directory`.
    pub fn wasm_crates(&self, directory: &Path) -> Result<RuntimeCrates, RuntimeBuildError> {
        self.model_crates(directory, &[], &["std", "wasm-runtime"])
    }

    fn model_crates(
        &self, directory: &Path, machine_features: &[&str], host_features: &[&str],
    ) -> Result<RuntimeCrates, RuntimeBuildError> {
        let crates = RuntimeCrates { directory: directory.to_owned() };
        let generated = directory.join("machine_out");
        std::fs::create_dir_all(&generated)
            .and_then(|()| {
                std::fs::write(generated.join("clif_contract.rs"), Self::machine_contract())
            })
            .map_err(RuntimeBuildError::Write)?;

        let machine = CrateBuild {
            root: "machine/src/lib.rs",
            name: "zydeco_machine",
            kind: "rlib",
            features: machine_features,
            dependencies: &[],
        };
        NativeTool::Rustc.run(
            self.command(&machine, &crates, &crates.rlib(machine.name)).env("OUT_DIR", generated),
        )?;
        for build in [
            CrateBuild {
                root: "abi/src/lib.rs",
                name: "zydeco_abi",
                kind: "rlib",
                features: &["std"],
                dependencies: &["zydeco_machine"],
            },
            CrateBuild {
                root: "host/src/lib.rs",
                name: "zydeco_host",
                kind: "rlib",
                features: host_features,
                dependencies: &["zydeco_machine", "zydeco_abi"],
            },
        ] {
            self.compile(&build, &crates, &crates.rlib(build.name))?;
        }
        Ok(crates)
    }

    /// Compile a self-contained archive that includes the Rust standard library.
    ///
    /// The archive holds the whole library, which makes it far larger than a launcher.
    pub fn archive(&self, crates: &RuntimeCrates, output: &Path) -> Result<(), RuntimeBuildError> {
        self.compile(&Self::stub("staticlib", &[]), crates, output)
    }

    /// Prelink one relocatable object with the process launcher, the runtime,
    /// and the parts of the Rust standard library that they use.
    ///
    /// Only the entry of the generated program is missing, so `cc` can finish the link.
    /// `stage` receives intermediate files that the caller may delete.
    pub fn launcher(
        &self, crates: &RuntimeCrates, platform: Platform, stage: &Path, output: &Path,
    ) -> Result<(), RuntimeBuildError> {
        let main = stage.join("main.o");
        let build = CrateBuild {
            root: "main.rs",
            name: "main",
            kind: "bin",
            features: &[],
            dependencies: &["zydeco_runtime"],
        };
        NativeTool::Rustc.run(self.command(&build, crates, &main).args(["--emit", "obj"]))?;
        let archive = stage.join("whole-runtime.a");
        self.archive(crates, &archive)?;

        let mut linker = platform.portable(platform.relocatable_linker());
        // The archive hides the Rust function that `main` calls, so the crate that
        // defines it comes first and the archive supplies the standard library.
        linker
            .arg("-Wl,-S")
            .args([&main, &crates.rlib("zydeco_runtime"), &archive])
            .arg("-o")
            .arg(output);
        Ok(NativeTool::Linker.run(&mut linker)?)
    }

    fn stub<'b>(kind: &'b str, features: &'b [&'b str]) -> CrateBuild<'b> {
        CrateBuild {
            root: "stub.rs",
            name: "zydeco_runtime",
            kind,
            features,
            dependencies: &["zydeco_machine", "zydeco_abi", "zydeco_host"],
        }
    }

    fn compile(
        &self, build: &CrateBuild<'_>, crates: &RuntimeCrates, output: &Path,
    ) -> Result<(), RuntimeBuildError> {
        Ok(NativeTool::Rustc.run(&mut self.command(build, crates, output))?)
    }

    fn command(&self, build: &CrateBuild<'_>, crates: &RuntimeCrates, output: &Path) -> Command {
        let mut command = Command::new(self.rustc);
        command.arg(self.sources.join(build.root)).args([
            "--crate-name",
            build.name,
            "--crate-type",
            build.kind,
            "--edition",
            "2024",
            "--target",
            self.target,
        ]);
        command.args(RUNTIME_CODEGEN.iter().flat_map(|option| ["-C", option]));
        if self.target != WASM_TARGET {
            command.args(["-C", "relocation-model=pic"]);
        }
        for feature in build.features {
            command.arg("--cfg").arg(format!("feature={feature:?}"));
        }
        command.arg("-L").arg(format!("dependency={}", crates.directory.display()));
        for dependency in build.dependencies {
            command
                .arg("--extern")
                .arg(format!("{dependency}={}", crates.rlib(dependency).display()));
        }
        // Every program carries these locations. The staged sources are temporary,
        // and the toolchain's path names the home directory of whoever built the compiler.
        for (path, name) in [(self.sources, "/zydeco-runtime"), (&self.rust_sources, "/rust")] {
            command.arg("--remap-path-prefix").arg(format!("{}={name}", path.display()));
        }
        command.arg("-o").arg(output);
        command
    }

    fn machine_contract() -> String {
        let clif_entry = zydeco_machine::clif::CLIF_ENTRY_SYMBOL;
        format!(
            "pub const CLIF_ENTRY_SYMBOL: &str = {clif_entry:?};\n\
             #[cfg(feature = \"runtime\")]\nunsafe extern \"C\" {{\n\
             #[link_name = {clif_entry:?}]\n\
             pub fn clif_entry(vmctx: *mut ClifVmCtxHeader);\n}}\n",
        )
    }
}
