use crate::RuntimeBuildError;
use std::{
    borrow::Cow,
    path::{Path, PathBuf},
};

/// The native runtime crate that a program links.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub enum RuntimeSources {
    /// The copy of `runtime/` that this crate was compiled with.
    #[default]
    BuiltIn,
    /// A user-selected replacement with the same layout.
    Directory(PathBuf),
}

impl From<PathBuf> for RuntimeSources {
    fn from(directory: PathBuf) -> Self {
        Self::Directory(directory)
    }
}

impl From<Option<PathBuf>> for RuntimeSources {
    fn from(directory: Option<PathBuf>) -> Self {
        directory.map_or(Self::BuiltIn, Self::Directory)
    }
}

/// One file at the top level of the runtime crate.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RuntimeFile {
    pub name: Cow<'static, Path>,
    pub contents: Cow<'static, [u8]>,
}

macro_rules! built_in {
    ($($name:literal),* $(,)?) => {
        [$(($name, include_str!(concat!("../../../runtime/", $name)))),*]
    };
}

impl RuntimeFile {
    /// Whether the file can influence compiled code, unlike lockfiles and build products.
    fn is_source(&self) -> bool {
        self.name.extension().is_some_and(|extension| extension == "rs")
            || *self.name == *Path::new("Cargo.toml")
    }
}

impl RuntimeSources {
    const BUILT_IN: [(&str, &str); 6] =
        built_in!["Cargo.toml", "build.rs", "clif.rs", "clif_memory.rs", "main.rs", "stub.rs"];

    /// Runtime files in name order.
    pub fn files(&self) -> Result<Vec<RuntimeFile>, RuntimeBuildError> {
        match self {
            | Self::BuiltIn => Ok(Self::BUILT_IN
                .into_iter()
                .map(|(name, contents)| RuntimeFile {
                    name: Cow::Borrowed(Path::new(name)),
                    contents: Cow::Borrowed(contents.as_bytes()),
                })
                .collect()),
            | Self::Directory(directory) => {
                Self::read(directory).map_err(RuntimeBuildError::ReadSources)
            }
        }
    }

    /// The files that determine the compiled runtime.
    pub fn inputs(&self) -> Result<Vec<RuntimeFile>, RuntimeBuildError> {
        Ok(self.files()?.into_iter().filter(RuntimeFile::is_source).collect())
    }

    /// Whether compiling these sources would reproduce the built-in runtime.
    pub fn is_built_in(&self) -> Result<bool, RuntimeBuildError> {
        Ok(*self == Self::BuiltIn || self.inputs()? == Self::BuiltIn.inputs()?)
    }

    fn read(directory: &Path) -> std::io::Result<Vec<RuntimeFile>> {
        let mut entries = std::fs::read_dir(directory)?.collect::<Result<Vec<_>, _>>()?;
        entries.sort_by_key(std::fs::DirEntry::file_name);
        entries
            .into_iter()
            .filter(|entry| entry.path().is_file())
            .map(|entry| {
                Ok(RuntimeFile {
                    name: Cow::Owned(PathBuf::from(entry.file_name())),
                    contents: Cow::Owned(std::fs::read(entry.path())?),
                })
            })
            .collect()
    }

    /// Write runtime files beside the compiler's model crates, ready for compilation.
    pub fn stage(files: &[RuntimeFile], directory: &Path) -> Result<(), RuntimeBuildError> {
        std::fs::create_dir_all(directory).map_err(RuntimeBuildError::Write)?;
        for file in files {
            std::fs::write(directory.join(&file.name), &file.contents)
                .map_err(RuntimeBuildError::Write)?;
        }
        Self::stage_model(directory)
    }

    /// Write only the crates that every runtime shares with the compiler.
    ///
    /// They replace earlier copies, so a deleted source file cannot survive
    /// and influence the next build.
    pub fn stage_model(directory: &Path) -> Result<(), RuntimeBuildError> {
        for name in Self::MODEL {
            match std::fs::remove_dir_all(directory.join(name)) {
                | Err(error) if error.kind() != std::io::ErrorKind::NotFound => {
                    return Err(RuntimeBuildError::Write(error));
                }
                | _ => {}
            }
        }
        for (name, path, contents) in Self::model() {
            let path = directory.join(name).join(path);
            std::fs::create_dir_all(path.parent().expect("bundled files live in a crate"))
                .and_then(|()| std::fs::write(&path, contents))
                .map_err(RuntimeBuildError::Write)?;
        }
        Ok(())
    }

    const MODEL: [&str; 3] = ["machine", "abi", "host"];

    /// Crate directory, relative path, and contents of each model source.
    pub fn model() -> impl Iterator<Item = (&'static str, &'static str, &'static str)> {
        let [machine, abi, host] = Self::MODEL;
        let machine = zydeco_machine::bundle::FILES
            .iter()
            .map(move |source| (machine, source.path, source.contents));
        let abi =
            zydeco_abi::bundle::FILES.iter().map(move |source| (abi, source.path, source.contents));
        let host = zydeco_host::bundle::FILES
            .iter()
            .map(move |source| (host, source.path, source.contents));
        machine.chain(abi).chain(host)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn repository() -> RuntimeSources {
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../../runtime").into()
    }

    /// The crate embeds listed files only, so an unlisted source would go missing silently.
    #[test]
    fn the_repository_runtime_is_the_built_in_one_until_a_source_changes() {
        assert_eq!(
            RuntimeSources::BuiltIn.files().unwrap(),
            repository().inputs().unwrap(),
            "list every file of `runtime/` in `RuntimeSources::BUILT_IN`",
        );

        let directory = tempfile::tempdir().unwrap();
        RuntimeSources::stage(&RuntimeSources::BuiltIn.files().unwrap(), directory.path()).unwrap();
        let sources = RuntimeSources::Directory(directory.path().to_owned());
        std::fs::write(directory.path().join("Cargo.lock"), "lock").unwrap();
        assert!(sources.is_built_in().unwrap(), "a lockfile is not an input");
        std::fs::write(directory.path().join("extra.rs"), "").unwrap();
        assert!(!sources.is_built_in().unwrap());
    }

    #[test]
    fn staging_replaces_model_crates_and_keeps_unrelated_files() {
        let directory = tempfile::tempdir().unwrap();
        let obsolete = directory.path().join("machine/src/obsolete.rs");
        std::fs::create_dir_all(obsolete.parent().unwrap()).unwrap();
        std::fs::write(&obsolete, "obsolete model source").unwrap();
        std::fs::write(directory.path().join("program.o"), "object").unwrap();

        RuntimeSources::stage(&RuntimeSources::BuiltIn.files().unwrap(), directory.path()).unwrap();

        assert!(!obsolete.exists());
        assert!(directory.path().join("program.o").exists());
        for (name, path, contents) in RuntimeSources::model() {
            let staged = directory.path().join(name).join(path);
            assert_eq!(std::fs::read_to_string(staged).unwrap(), contents);
        }
    }

    #[test]
    fn a_missing_runtime_directory_is_an_error_rather_than_the_built_in_runtime() {
        let directory = tempfile::tempdir().unwrap();
        let sources = RuntimeSources::Directory(directory.path().join("missing"));
        assert!(matches!(sources.is_built_in(), Err(RuntimeBuildError::ReadSources(_))));
    }
}
