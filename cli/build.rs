//! Prelink the native runtime for the compiler's own target.
//!
//! The CLI embeds the result, so an installed compiler links native programs without Rust.

use std::{
    env, fs,
    path::{Path, PathBuf},
};
use zydeco_runtime_build::{Platform, RuntimeBuildError, RuntimeCompiler, RuntimeSources};

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-env-changed=MACOSX_DEPLOYMENT_TARGET");

    let variable = |name| env::var(name).unwrap_or_else(|error| panic!("{name}: {error}"));
    let output = PathBuf::from(variable("OUT_DIR"));
    let host = Platform::from_triple(&variable("HOST"));
    // `cc` links for the host system. Compilers built for another one link their launcher later.
    let platform = Platform::from_triple(&variable("TARGET")).filter(|&target| {
        host.is_some_and(|host| host == target || host.is_macos() && target.is_macos())
    });

    let expression = match platform {
        | Some(platform) => {
            prelink(platform, &variable("RUSTC"), &output)
                .unwrap_or_else(|error| panic!("cannot prelink the native runtime: {error}"));
            format!("Some((Platform::{platform:?}, include_bytes!(\"launcher.o\")))")
        }
        | None => "None".to_owned(),
    };
    fs::write(output.join("launcher.rs"), expression)
        .unwrap_or_else(|error| panic!("cannot record the native runtime: {error}"));
}

fn prelink(platform: Platform, rustc: &str, output: &Path) -> Result<(), RuntimeBuildError> {
    let stage = output.join("launcher-stage");
    let sources = stage.join("sources");
    RuntimeSources::stage(&RuntimeSources::BuiltIn.files()?, &sources)?;
    let compiler = RuntimeCompiler::new(rustc.as_ref(), platform.triple(), &sources)?;
    let crates = compiler.native_crates(&stage.join("crates"))?;
    compiler.launcher(&crates, platform, &stage, &output.join("launcher.o"))?;
    // The intermediate archive is about ten times larger than the launcher.
    fs::remove_dir_all(stage).map_err(RuntimeBuildError::Write)
}
