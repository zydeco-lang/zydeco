//! The standard library backs explicit imports and the implicit, closed prelude.

use super::SourcePath;
use std::{
    io,
    path::{Path, PathBuf},
};
use zydeco_surface::{metadata::PreludeMeta, textual::syntax as t};

const SOURCES: &[(&str, &str)] = include!(concat!(env!("OUT_DIR"), "/stdlib.rs"));

/// The root is fixed for the lifetime of the session, including its snapshots.
#[derive(Clone)]
pub(super) struct StandardLibrary {
    root: PathBuf,
}

impl Default for StandardLibrary {
    fn default() -> Self {
        Self::in_directory(Path::new("."))
    }
}

impl StandardLibrary {
    pub(super) fn in_directory(directory: &Path) -> Self {
        let directory = SourcePath::identity(directory).unwrap_or_else(|_| directory.to_owned());
        // From a checkout subdirectory, share the live prelude with explicit imports.
        let base = directory
            .ancestors()
            .find(|base| {
                base.join("lang/session/Cargo.toml").is_file()
                    && base.join("lib/std/prelude.zy").is_file()
            })
            .unwrap_or(&directory);
        let root = base.join("lib/std");
        Self { root: SourcePath::identity(&root).unwrap_or(root) }
    }

    pub(super) fn prelude(&self) -> PathBuf {
        self.root.join("prelude.zy")
    }

    /// Only prefixes inside the library opt in to discovery of bundled sources.
    pub(super) fn paths_under(&self, prefix: &Path) -> impl Iterator<Item = PathBuf> {
        prefix.strip_prefix(&self.root).into_iter().flat_map(move |relative| {
            SOURCES
                .iter()
                .filter(move |(name, _)| Path::new(name).starts_with(relative))
                .map(|(name, _)| self.root.join(name))
        })
    }

    pub(super) fn read(&self, path: &Path) -> io::Result<String> {
        match std::fs::read_to_string(path) {
            | Err(error) if error.kind() == io::ErrorKind::NotFound => {
                let Ok(relative) = path.strip_prefix(&self.root) else { return Err(error) };
                SOURCES
                    .binary_search_by(|(name, _)| Path::new(name).cmp(relative))
                    .map(|index| SOURCES[index].1.to_owned())
                    .map_err(|_| error)
            }
            | result => result,
        }
    }
}

pub(super) struct DefaultPrelude;

impl DefaultPrelude {
    /// A file-level opt-out also applies to declarations selected from that file.
    /// An opt-out inside a declaration applies when that declaration is selected.
    pub(super) fn enabled(arena: &t::TextArena, mut root: t::TermId) -> bool {
        loop {
            root = match &arena.terms[&root] {
                | t::Term::Meta(t::MetaTerm(metadata, body)) => {
                    let meta = arena.semantic_meta(*metadata);
                    if matches!(meta.specialize::<PreludeMeta>(), Ok(Some(PreludeMeta::None))) {
                        return false;
                    }
                    *body
                }
                | t::Term::Paren(t::Paren(terms)) if terms.len() == 1 => terms[0],
                | _ => return true,
            };
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn default_and_explicit_imports_share_a_local_prelude() {
        let directory = tempfile::tempdir().unwrap();
        let root = directory.path().canonicalize().unwrap();
        let prelude = root.join("lib/std/prelude.zy");
        let main = root.join("main.zy");
        let mut session = crate::CompilerSession::with_working_directory(&root);
        session.set_overlay(&main, r#"@(import("lib/std/prelude.zy"))"#.into()).unwrap();
        let graph = session.graph(&main).unwrap();
        let file = &graph.sources[&graph.root];
        assert_eq!(file.prelude, Some(graph.imports[&file.imports[0]].imported));
        assert_eq!(graph.sources[&file.prelude.unwrap()].path, prelude);
        assert!(graph.source_inputs().all(|file| file.path.starts_with(&root)));
    }

    #[test]
    fn overlays_and_disk_refresh_share_the_bundled_file_identity() {
        let directory = tempfile::tempdir().unwrap();
        let mut session = crate::CompilerSession::with_working_directory(directory.path());
        let file = directory.path().join("lib/std/builtin.zy");
        let id = session.file_id(&file).unwrap();
        let original = session.source_text(&file).unwrap().unwrap();
        assert!(original.contains("name(std/builtin)"));
        session.set_overlay(&file, "1".into()).unwrap();
        std::fs::create_dir_all(file.parent().unwrap()).unwrap();
        std::fs::write(&file, "2").unwrap();
        session.refresh_disk(&file).unwrap();
        assert_eq!(session.source_text(&file).unwrap().as_deref(), Some("1"));
        session.clear_overlay(&file).unwrap();
        assert_eq!(session.source_text(&file).unwrap().as_deref(), Some("2"));
        std::fs::remove_file(&file).unwrap();
        session.refresh_disk(&file).unwrap();
        assert_eq!(session.source_text(&file).unwrap().as_ref(), Some(&original));
        assert_eq!(id, session.file_id(&file).unwrap());
    }

    #[test]
    fn bundled_sources_are_scoped_to_the_session_library() {
        let dir = tempfile::tempdir().unwrap();
        let library = StandardLibrary::in_directory(dir.path());
        for &(name, text) in SOURCES {
            assert_eq!(library.read(&library.root.join(name)).unwrap(), text, "{name}");
        }
        for name in
            ["builtin.zy", "builtin/system/stdio.zy", "primitive/package.zy", "memory/package.zy"]
        {
            assert!(library.read(&library.root.join(name)).is_ok(), "{name}");
        }
        assert!(library.read(&dir.path().join("builtin.zy")).is_err());
        assert!(library.read(&library.root.join("data/missing.zy")).is_err());
        assert!(!library.root.exists());
    }
}
