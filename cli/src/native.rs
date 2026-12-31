use crate::{TargetArchitecture, TargetOs};
use std::{
    borrow::Cow,
    path::{Path, PathBuf},
    process::{Command, ExitStatus, Stdio},
    sync::{Mutex, OnceLock},
    time::{Duration, Instant},
};
use thiserror::Error;
use zydeco_runtime_build::{
    NativeTool, Platform, RUNTIME_CODEGEN, RuntimeBuildError, RuntimeCompiler, RuntimeCrates,
    RuntimeSources, ToolError, WASM_TARGET,
};

/// The built-in runtime, prelinked by the build script for the compiler's own target.
///
/// It is absent when the compiler was built for a system that its builder could not link for.
const EMBEDDED_LAUNCHER: Option<(Platform, &[u8])> =
    include!(concat!(env!("OUT_DIR"), "/launcher.rs"));

/// What a native executable build leaves in its build directory.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum BuildLifetime {
    /// Keep the program's object and archive beside a Cargo project that can link it again.
    #[default]
    Persistent,
    /// Keep only the executable.
    Disposable,
}

/// Filesystem and target policy selected by the command-line frontend.
#[derive(Clone, Debug)]
pub struct BuildOptions {
    pub build_dir: PathBuf,
    pub runtime: RuntimeSources,
    pub architecture: TargetArchitecture,
    pub operating_system: TargetOs,
    pub lifetime: BuildLifetime,
}

impl BuildOptions {
    pub fn new(
        build_dir: PathBuf, runtime: impl Into<RuntimeSources>, architecture: TargetArchitecture,
        operating_system: TargetOs,
    ) -> Self {
        Self {
            build_dir,
            runtime: runtime.into(),
            architecture,
            operating_system,
            lifetime: BuildLifetime::default(),
        }
    }

    pub fn with_lifetime(mut self, lifetime: BuildLifetime) -> Self {
        self.lifetime = lifetime;
        self
    }

    pub fn platform(&self) -> Platform {
        self.architecture.platform(self.operating_system)
    }

    pub fn host(
        build_dir: PathBuf, runtime: impl Into<RuntimeSources>,
    ) -> Result<Self, NativeError> {
        let architecture =
            TargetArchitecture::host().map_err(NativeError::UnsupportedHostArchitecture)?;
        let operating_system =
            TargetOs::host().map_err(NativeError::UnsupportedHostOperatingSystem)?;
        Ok(Self::new(build_dir, runtime, architecture, operating_system))
    }

    /// Write a Cargo project with the selected runtime and the compiler's own model crates.
    ///
    /// The model comes from the compiler, including when installed outside this repository.
    fn stage_project(&self, directory: &Path) -> Result<(), NativeError> {
        let mut files = self.runtime.files()?;
        let manifest = files
            .iter_mut()
            .find(|file| *file.name == *Path::new("Cargo.toml"))
            .ok_or(NativeError::RuntimeModelDependency)?;
        manifest.contents = Cow::Owned(Self::localize_manifest(&manifest.contents)?.into_bytes());
        Ok(RuntimeSources::stage(&files, directory)?)
    }

    /// Point the runtime's inherited dependencies at the model crates staged beside it.
    fn localize_manifest(contents: &[u8]) -> Result<String, NativeError> {
        let mut manifest = std::str::from_utf8(contents)
            .map_err(|error| RuntimeBuildError::ReadSources(std::io::Error::other(error)))?
            .parse::<toml_edit::DocumentMut>()
            .map_err(NativeError::RuntimeManifest)?;
        for (crate_name, directory_name) in
            [("zydeco-machine", "machine"), ("zydeco-abi", "abi"), ("zydeco-host", "host")]
        {
            let inherits_crate = manifest
                .get("dependencies")
                .and_then(|item| item.get(crate_name))
                .and_then(|item| item.get("workspace"))
                .and_then(toml_edit::Item::as_bool);
            if inherits_crate != Some(true) {
                return Err(NativeError::RuntimeModelDependency);
            }
            let dependency = manifest
                .get_mut("workspace")
                .and_then(|item| item.get_mut("dependencies"))
                .and_then(|item| item.get_mut(crate_name))
                .and_then(toml_edit::Item::as_table_like_mut)
                .ok_or(NativeError::RuntimeModelDependency)?;
            dependency.insert("path", toml_edit::value(directory_name));
        }
        Ok(manifest.to_string())
    }

    pub fn link_native(
        &self, artifact: &str, object: &[u8],
        foreign_libraries: &[zydeco_syntax::ForeignLibraryName],
    ) -> Result<Executable, NativeError> {
        self.link_native_resolved(
            artifact,
            object,
            foreign_libraries,
            &crate::library::LinkedLibraries::default(),
        )
    }

    pub fn link_native_resolved(
        &self, artifact: &str, object: &[u8],
        foreign_libraries: &[zydeco_syntax::ForeignLibraryName],
        libraries: &crate::library::LinkedLibraries,
    ) -> Result<Executable, NativeError> {
        std::fs::create_dir_all(&self.build_dir).map_err(NativeError::PrepareBuildDirectory)?;
        let stage =
            tempfile::tempdir_in(&self.build_dir).map_err(NativeError::PrepareBuildDirectory)?;
        let object_path = match self.lifetime {
            | BuildLifetime::Persistent => {
                self.stage_project(&self.build_dir)?;
                self.build_dir.join(format!("{artifact}.o"))
            }
            | BuildLifetime::Disposable => stage.path().join("program.o"),
        };
        std::fs::write(&object_path, object).map_err(NativeError::WriteBackendOutput)?;
        libraries.bundle_raw(&object_path, self.architecture, self.operating_system)?;
        if self.lifetime == BuildLifetime::Persistent {
            // The staged Cargo project finds the program through this archive.
            let archive =
                self.build_dir.join(format!("{}zy{artifact}.a", std::env::consts::DLL_PREFIX));
            NativeTool::Archive
                .run(Command::new("ar").arg("crs").arg(archive).arg(&object_path))?;
        }

        let platform = self.platform();
        let staged_executable = stage.path().join("program.exe");
        let mut linker = platform.executable_linker();
        linker.arg(&object_path).arg(self.launcher(stage.path())?).arg("-L").arg(&self.build_dir);
        for foreign in foreign_libraries.iter().filter(|foreign| !libraries.contains(foreign)) {
            linker.arg(format!("-l{}", foreign.as_str()));
        }
        linker
            .args(libraries.link_arguments())
            .args(platform.executable_link_arguments())
            .arg("-o")
            .arg(&staged_executable);
        NativeTool::Linker.run(&mut linker)?;

        let executable_path = self.build_dir.join(format!("{artifact}.exe"));
        Self::publish_executable(&staged_executable, &executable_path)?;
        Ok(Executable { path: executable_path })
    }

    /// Return a prelinked runtime for `cc`, compiling one only for custom sources or other targets.
    fn launcher(&self, stage: &Path) -> Result<PathBuf, NativeError> {
        match EMBEDDED_LAUNCHER {
            | Some((platform, object))
                if platform == self.platform() && self.runtime.is_built_in()? =>
            {
                let launcher = stage.join("launcher.o");
                std::fs::write(&launcher, object).map_err(NativeError::PrepareBuildDirectory)?;
                Ok(launcher)
            }
            | _ => self.cached_runtime("launcher.o", |compiler, crates, stage, output| {
                compiler.launcher(crates, self.platform(), stage, output)
            }),
        }
    }

    /// Return the self-contained runtime archive that published libraries carry.
    pub(crate) fn runtime_archive(&self) -> Result<PathBuf, NativeError> {
        self.cached_runtime("libzydeco_runtime.a", |compiler, crates, _, output| {
            compiler.archive(crates, output)
        })
    }

    /// Return a cached artifact of the selected runtime, compiling its crates when it is missing.
    fn cached_runtime(
        &self, name: &str,
        link: impl FnOnce(
            &RuntimeCompiler<'_>,
            &RuntimeCrates,
            &Path,
            &Path,
        ) -> Result<(), RuntimeBuildError>,
    ) -> Result<PathBuf, NativeError> {
        let target = self.platform().triple();
        let digest = crate::library::LibraryDigest::runtime(&self.runtime)?;
        let codegen = RUNTIME_CODEGEN.join("\0");
        let key = crate::library::LibraryDigest::bytes(
            format!("{digest}\0{target}\0{}\0{codegen}", rustc_version()?).as_bytes(),
        );
        let artifact = runtime_cache_root().join(key).join(name);
        fill_cache_entry(&artifact, |stage| {
            let sources = stage.join("sources");
            self.stage_project(&sources)?;
            let compiler = RuntimeCompiler::new("rustc".as_ref(), target, &sources)?;
            let crates = compiler.native_crates(&stage.join("crates"))?;
            let output = stage.join(name);
            link(&compiler, &crates, stage, &output)?;
            Ok(output)
        })?;
        Ok(artifact)
    }

    fn cached_wasm_runtime() -> Result<RuntimeCrates, NativeError> {
        let codegen = RUNTIME_CODEGEN.join("\0");
        let mut key = format!("{WASM_TARGET}\0{}\0{codegen}", rustc_version()?);
        for (name, path, contents) in RuntimeSources::model() {
            key.extend([name, "/", path, "\0", contents, "\0"]);
        }
        let key = crate::library::LibraryDigest::bytes(key.as_bytes());
        let directory = runtime_cache_root().join(WASM_TARGET).join(key);
        fill_cache_entry(&directory, |stage| {
            let sources = stage.join("sources");
            RuntimeSources::stage_model(&sources)?;
            let compiler = RuntimeCompiler::new("rustc".as_ref(), WASM_TARGET, &sources)?;
            Ok(compiler.wasm_crates(&stage.join("crates"))?.directory)
        })?;
        Ok(RuntimeCrates { directory })
    }

    fn publish_executable(source: &Path, destination: &Path) -> Result<(), NativeError> {
        // Keep executable writes inside child processes. Copying here would open the destination
        // for writing in this multithreaded process, allowing another concurrent fork to inherit
        // the descriptor briefly and make Linux reject an immediate exec with ETXTBSY.
        std::fs::rename(source, destination).map_err(NativeError::PublishExecutable)?;
        Ok(())
    }

    /// Link a relocatable `wasm-sps` object file with `zydeco-host` (`wasm32-wasip1`) into
    /// a standalone WASI executable whose imports are strictly `wasi_snapshot_preview1`.
    pub fn link_wasm(&self, artifact: &str, object: &[u8]) -> Result<WasmArtifact, NativeError> {
        std::fs::create_dir_all(&self.build_dir).map_err(NativeError::PrepareBuildDirectory)?;
        let runtime = Self::cached_wasm_runtime()?;
        let stage =
            tempfile::tempdir_in(&self.build_dir).map_err(NativeError::PrepareBuildDirectory)?;
        let obj_path = stage.path().join(format!("{artifact}.sps.o"));
        let main_rs = stage.path().join("wasm_main.rs");
        std::fs::write(&obj_path, object).map_err(NativeError::WriteBackendOutput)?;
        std::fs::write(
            &main_rs,
            "unsafe extern \"C\" {\n    fn zydeco_wasm_entry();\n}\n\
             fn main() {\n    zydeco_host::wasm::run_process(zydeco_wasm_entry);\n}\n",
        )
        .map_err(NativeError::WriteBackendOutput)?;

        let staged_wasm = self.build_dir.join(format!(".{artifact}.main.sps.wasm"));
        let final_wasm = self.build_dir.join(format!("{artifact}.sps.wasm"));
        let mut rustc = Command::new("rustc");
        rustc
            .arg(&main_rs)
            .args([
                "--crate-name",
                "main",
                "--crate-type",
                "bin",
                "--edition",
                "2024",
                "--target",
                WASM_TARGET,
                "-C",
                "opt-level=2",
                "-C",
                "panic=abort",
                "-C",
                "lto=off",
                // Debug information of the Rust standard library outweighs the program.
                // Function names stay, so traps remain readable.
                "-C",
                "strip=debuginfo",
                "-C",
                "target-feature=+tail-call",
                "-C",
                "link-arg=--no-check-features",
            ])
            .arg("-C")
            .arg(format!("link-arg={}", obj_path.display()))
            .arg("-L")
            .arg(format!("dependency={}", runtime.directory.display()))
            .arg("--extern")
            .arg(format!("zydeco_host={}", runtime.rlib("zydeco_host").display()))
            .arg("-o")
            .arg(&staged_wasm);
        if let Err(error) = NativeTool::Rustc.run(&mut rustc) {
            let _ = std::fs::remove_file(&staged_wasm);
            return Err(error.into());
        }
        Self::publish_executable(&staged_wasm, &final_wasm)?;
        Ok(WasmArtifact { path: final_wasm })
    }
}

struct CacheLockGuard(PathBuf);

impl Drop for CacheLockGuard {
    fn drop(&mut self) {
        if !self.0.as_os_str().is_empty() {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }
}

/// Build the cache item at `path` unless it exists, at most once across threads and processes.
///
/// `build` receives a staging path beside the item and returns the finished item below it.
/// The staging path does not exist yet, and it is removed afterwards even when the build fails.
/// Both share a filesystem, so the final rename publishes complete items only.
fn fill_cache_entry(
    path: &Path, build: impl FnOnce(&Path) -> Result<PathBuf, NativeError>,
) -> Result<(), NativeError> {
    static THREADS: Mutex<()> = Mutex::new(());

    if path.exists() {
        return Ok(());
    }
    let _thread_guard = THREADS.lock().unwrap_or_else(|poison| poison.into_inner());
    let parent = path.parent().expect("cache items live below the cache root");
    let name = path.file_name().expect("cache items are named").to_string_lossy();
    std::fs::create_dir_all(parent).map_err(NativeError::PrepareBuildDirectory)?;
    let lock_dir = parent.join(format!(".{name}.lock"));
    let _process_guard = acquire_cache_lock(&lock_dir, || path.exists())?;
    if path.exists() {
        return Ok(());
    }
    let staged = build(&lock_dir.join("stage"))?;
    std::fs::rename(staged, path).map_err(NativeError::PrepareBuildDirectory)
}

fn runtime_cache_root() -> PathBuf {
    std::env::var_os("ZYDECO_RUNTIME_CACHE_DIR")
        .map(PathBuf::from)
        .unwrap_or_else(|| std::env::temp_dir().join("zydeco-runtime-cache-v3"))
}

fn acquire_cache_lock(
    lock_dir: &Path, is_ready: impl Fn() -> bool,
) -> Result<CacheLockGuard, NativeError> {
    let deadline = Instant::now() + Duration::from_secs(180);
    loop {
        match std::fs::create_dir(lock_dir) {
            | Ok(()) => return Ok(CacheLockGuard(lock_dir.to_path_buf())),
            | Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => {
                if is_ready() || Instant::now() >= deadline {
                    if is_ready() {
                        // Return a dummy non-locked guard path so the caller sees `is_ready()`.
                        return Ok(CacheLockGuard(PathBuf::new()));
                    }
                    let _ = std::fs::remove_dir_all(lock_dir);
                    continue;
                }
                std::thread::sleep(Duration::from_millis(20));
            }
            | Err(error) => return Err(NativeError::PrepareBuildDirectory(error)),
        }
    }
}

fn rustc_version() -> Result<&'static str, NativeError> {
    static VERSION: OnceLock<String> = OnceLock::new();
    if let Some(version) = VERSION.get() {
        return Ok(version.as_str());
    }
    let version = RuntimeCompiler::version("rustc".as_ref())?;
    Ok(VERSION.get_or_init(|| version).as_str())
}

#[cfg(all(test, unix))]
mod tests {
    use super::{BuildOptions, NativeError, RuntimeSources};
    use crate::{TargetArchitecture, TargetOs};
    use std::os::unix::fs::MetadataExt;

    #[test]
    fn publishes_an_executable_by_moving_its_inode() {
        let directory = tempfile::tempdir().unwrap();
        let source = directory.path().join("cargo-output");
        let destination = directory.path().join("program.exe");
        std::fs::write(&source, "new executable").unwrap();
        std::fs::write(&destination, "old executable").unwrap();
        let source_inode = source.metadata().unwrap().ino();

        BuildOptions::publish_executable(&source, &destination).unwrap();

        assert!(!source.exists());
        assert_eq!(destination.metadata().unwrap().ino(), source_inode);
        assert_eq!(std::fs::read_to_string(destination).unwrap(), "new executable");
    }

    #[test]
    fn staged_projects_depend_on_their_own_copy_of_the_model() {
        let directory = tempfile::tempdir().unwrap();
        let options = BuildOptions::new(
            directory.path().join("unused"),
            RuntimeSources::BuiltIn,
            TargetArchitecture::X86_64,
            TargetOs::Linux,
        );

        options.stage_project(directory.path()).unwrap();

        let manifest = std::fs::read_to_string(directory.path().join("Cargo.toml"))
            .unwrap()
            .parse::<toml_edit::DocumentMut>()
            .unwrap();
        assert_eq!(
            manifest["workspace"]["dependencies"]["zydeco-machine"]["path"].as_str(),
            Some("machine"),
        );
        assert_eq!(
            manifest["workspace"]["dependencies"]["zydeco-abi"]["path"].as_str(),
            Some("abi")
        );
        assert_eq!(
            manifest["workspace"]["dependencies"]["zydeco-host"]["path"].as_str(),
            Some("host"),
        );
        for subdir in ["machine", "abi", "host"] {
            let manifest =
                std::fs::read_to_string(directory.path().join(subdir).join("Cargo.toml"))
                    .unwrap()
                    .parse::<toml_edit::DocumentMut>()
                    .unwrap();
            assert!(manifest["package"]["version"].is_str());
            assert!(manifest["package"]["edition"].is_str());
        }
        let model = std::fs::read_to_string(directory.path().join("machine/Cargo.toml"))
            .unwrap()
            .parse::<toml_edit::DocumentMut>()
            .unwrap();
        assert!(!model.contains_key("dependencies"));
    }

    #[test]
    fn rejects_runtime_manifests_without_an_inherited_model_dependency() {
        let directory = tempfile::tempdir().unwrap();
        let runtime = directory.path().join("runtime");
        std::fs::create_dir_all(&runtime).unwrap();
        for manifest in [
            "[workspace]\n[dependencies]\n",
            "[workspace.dependencies]\nzydeco-machine = '0.3'\n\
             [dependencies]\nzydeco-machine = { workspace = true }\n",
        ] {
            std::fs::write(runtime.join("Cargo.toml"), manifest).unwrap();
            let build = directory.path().join("build");
            let options = BuildOptions::new(
                directory.path().join("unused"),
                runtime.clone(),
                TargetArchitecture::X86_64,
                TargetOs::Linux,
            );
            assert!(matches!(
                options.stage_project(&build),
                Err(NativeError::RuntimeModelDependency)
            ));
            assert!(!build.exists());
        }
    }
}

/// A WebAssembly module ready to instantiate with the Zydeco host imports.
#[derive(Clone, Debug)]
pub struct WasmArtifact {
    path: PathBuf,
}

impl WasmArtifact {
    pub fn path(&self) -> &Path {
        &self.path
    }
}

/// A native artifact ready to execute with inherited terminal streams.
#[derive(Clone, Debug)]
pub struct Executable {
    path: PathBuf,
}

impl Executable {
    pub fn exit_code(status: ExitStatus) -> i32 {
        if let Some(code) = status.code() {
            return code;
        }
        #[cfg(unix)]
        {
            use std::os::unix::process::ExitStatusExt;
            if let Some(signal) = status.signal() {
                return 128 + signal;
            }
        }
        1
    }

    pub fn path(&self) -> &Path {
        &self.path
    }

    pub fn run(&self, arguments: &[String]) -> Result<ExitStatus, NativeError> {
        Command::new(&self.path)
            .args(arguments)
            .stdin(Stdio::inherit())
            .stdout(Stdio::inherit())
            .stderr(Stdio::inherit())
            .status()
            .map_err(NativeError::RunExecutable)
    }
}

#[derive(Debug, Error)]
pub enum NativeError {
    #[error("unsupported host architecture `{0}`")]
    UnsupportedHostArchitecture(&'static str),
    #[error("unsupported host operating system `{0}`")]
    UnsupportedHostOperatingSystem(&'static str),
    #[error("cannot prepare the build directory: {0}")]
    PrepareBuildDirectory(#[source] std::io::Error),
    #[error("invalid runtime Cargo manifest: {0}")]
    RuntimeManifest(#[source] toml_edit::TomlError),
    #[error("runtime manifest must inherit zydeco-machine from its workspace dependencies")]
    RuntimeModelDependency,
    #[error("cannot write backend output: {0}")]
    WriteBackendOutput(#[source] std::io::Error),
    #[error(transparent)]
    Runtime(#[from] RuntimeBuildError),
    #[error(transparent)]
    Tool(#[from] ToolError),
    #[error("cannot publish the linked executable: {0}")]
    PublishExecutable(#[source] std::io::Error),
    #[error("cannot run the executable: {0}")]
    RunExecutable(#[source] std::io::Error),
    #[error("build --execute is not supported for WebAssembly; use run --target wasm-sps")]
    WasmBuildExecution,
}
