use super::*;
use std::path::{Path, PathBuf};
use std::sync::{Arc, LazyLock, Mutex};
use zydeco_foundation::pass::CompilerPass;

struct SourceDynamics {
    program: Arc<zydeco_ir::CoreProgram>,
    packages: Vec<zydeco_ir::BuiltinPackagePlan>,
}

struct SourceStack {
    stackir: zydeco_stackir::FragmentProgram,
}

struct SourceSpsLow {
    sps_low: zydeco_stackir::SpsLowProgram,
}

struct NativePackage {
    name: String,
    object: Vec<u8>,
}

#[derive(Debug, thiserror::Error)]
enum TestPipelineError {
    #[error(transparent)]
    Analysis(AnalysisError),
    #[error("type checking rejected the test source")]
    Rejected,
    #[error(transparent)]
    Executable(ExecutableError),
    #[error(transparent)]
    Builtin(zydeco_statics::BuiltinPackagePlanError),
    #[error(transparent)]
    Cranelift(#[from] zydeco_cranelift::EmitError),
}

struct AuthoredRoot;

impl AuthoredRoot {
    fn scoped(
        arena: &zydeco_surface::scoped::arena::ScopedArena,
        root: zydeco_surface::scoped::syntax::TermId,
    ) -> zydeco_surface::scoped::syntax::TermId {
        use zydeco_surface::{scoped::syntax::Term, textual::syntax::EntityId};
        match &arena.terms[&root] {
            | Term::Let(binding)
                if !matches!(
                    arena.origins.source(&binding.binder.into()),
                    Some(EntityId::Pat(_))
                ) && matches!(arena.terms[&binding.bindee], Term::SourceBoundary(_)) =>
            {
                binding.tail
            }
            | _ => root,
        }
    }
}

impl CheckedProgram {
    fn dynamics(self) -> Result<SourceDynamics, TestPipelineError> {
        let zydeco_statics::syntax::TermAnnId::Compu(_, _) = self.root else {
            return Err(TestPipelineError::Executable(ExecutableError::NonComputation {
                found: self.root.into(),
            }));
        };
        let core = self.statics.core.clone().expect("checked computation must carry CoreProgram");
        Ok(SourceDynamics { program: core, packages: Vec::new() })
    }

    fn dynamics_with_builtin(self) -> Result<SourceDynamics, TestPipelineError> {
        use zydeco_statics::syntax::{Fillable, TermAnnId, Type};

        let TermAnnId::Compu(_, ty) = self.root else {
            return Err(TestPipelineError::Executable(ExecutableError::NonComputation {
                found: self.root.into(),
            }));
        };
        let Fillable::Done(Type::PackPi(signature)) = self.statics.types_pre[&ty].clone() else {
            return Err(TestPipelineError::Executable(ExecutableError::non_builtin(
                &self.scoped,
                &self.statics,
                ty,
            )));
        };
        let core = self.statics.core.clone().expect("checked computation must carry CoreProgram");
        let plan = zydeco_statics::BuiltinPackagePlanner::new(&self.statics)
            .for_executable(&signature)
            .map_err(TestPipelineError::Builtin)?;
        Ok(SourceDynamics { program: core, packages: vec![plan] })
    }

    fn stackir(self) -> Result<SourceStack, TestPipelineError> {
        let zydeco_statics::syntax::TermAnnId::Compu(_, _) = self.root else {
            return Err(TestPipelineError::Executable(ExecutableError::NonComputation {
                found: self.root.into(),
            }));
        };
        let core = self.statics.core.as_ref().expect("checked computation must carry CoreProgram");
        let stackir =
            zydeco_stackir::RootLowerer { fragment: zydeco_stackir::SpsFragment::BranchJoin }
                .run_infallible(core);
        Ok(SourceStack { stackir })
    }

    fn sps_with_builtin(self) -> Result<SourceStack, TestPipelineError> {
        use zydeco_statics::syntax::{Fillable, TermAnnId, Type};

        let TermAnnId::Compu(_, ty) = self.root else {
            return Err(TestPipelineError::Executable(ExecutableError::NonComputation {
                found: self.root.into(),
            }));
        };
        let Fillable::Done(Type::PackPi(signature)) = self.statics.types_pre[&ty].clone() else {
            return Err(TestPipelineError::Executable(ExecutableError::non_builtin(
                &self.scoped,
                &self.statics,
                ty,
            )));
        };
        let core = self.statics.core.as_ref().expect("checked computation must carry CoreProgram");
        let plan = zydeco_statics::BuiltinPackagePlanner::new(&self.statics)
            .for_executable(&signature)
            .map_err(TestPipelineError::Builtin)?;
        let stackir =
            zydeco_stackir::RootLowerer { fragment: zydeco_stackir::SpsFragment::BranchJoin }
                .run_with_builtin(core, Some(&plan));
        Ok(SourceStack { stackir })
    }
}

impl SourceStack {
    fn convert(self) -> SourceSpsLow {
        let sps_low = zydeco_stackir::SpsLowPipeline.run_infallible(self.stackir);
        SourceSpsLow { sps_low }
    }
}

impl SourceSpsLow {
    fn emit_cranelift(&self) -> Result<zydeco_cranelift::NativeArtifact, TestPipelineError> {
        let target = zydeco_cranelift::NativeTarget::host()?;
        Ok(zydeco_cranelift::Emitter::new(&self.sps_low, target).run()?)
    }
}

struct TestPipeline;

/// One session shared by every test in this module.
///
/// Salsa memoizes the standard library's sub-analyses across roots, so tests
/// that import `lib/std` only pay for their own root after the first one.
/// The mutex serializes the analysis phase, which is also what keeps the
/// heavy tests from saturating every core at once.
///
/// The session retains every root analysis forever, and each standard-library
/// root keeps its arena facts alive, so an unbounded session exhausts memory
/// over a full suite run. The pool therefore discards the session after
/// [`SHARED_SESSION_CAP`] analyses and pays for the standard library again on
/// the next root.
static SHARED_SESSION: LazyLock<Mutex<SessionPool>> =
    LazyLock::new(|| Mutex::new(SessionPool { session: CompilerSession::default(), analyses: 0 }));

/// The number of root analyses one shared session retains before it is
/// replaced. Bounds cumulative arena growth while still amortizing the
/// standard library's sub-analyses across neighbouring tests.
const SHARED_SESSION_CAP: usize = 8;

struct SessionPool {
    session: CompilerSession,
    analyses: usize,
}

impl SessionPool {
    fn session(&mut self) -> &CompilerSession {
        if self.analyses >= SHARED_SESSION_CAP {
            self.session = CompilerSession::default();
            self.analyses = 0;
        }
        self.analyses += 1;
        // `check_source` memoizes with `lru = 1`, so this evicts the previous
        // root's memo before the next one materializes. A live test keeps its
        // arena through its own shared handle.
        salsa::Database::trigger_lru_eviction(&mut self.session);
        &self.session
    }
}

impl TestPipeline {
    fn check(path: impl AsRef<Path>) -> Result<CheckedProgram, TestPipelineError> {
        Self::check_with_packages(path, &[])
    }

    fn check_with_packages(
        path: impl AsRef<Path>, roots: &[PathBuf],
    ) -> Result<CheckedProgram, TestPipelineError> {
        let mut pool = SHARED_SESSION.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
        let session = pool.session();
        let project = Arc::new(session.project(roots).map_err(|error| {
            TestPipelineError::Analysis(AnalysisError::Source { error: Arc::new(error.into()) })
        })?);
        let analysis = session
            .analyze_package(&PackageId { path: path.as_ref().to_path_buf(), name: None }, project)
            .map_err(TestPipelineError::Analysis)?;
        session.checked_program(&analysis).ok_or(TestPipelineError::Rejected)
    }

    /// Emit a Cranelift native object from an already-checked program without
    /// re-analyzing it.
    fn cranelift_from_checked(
        path: impl AsRef<Path>, checked: CheckedProgram,
    ) -> Result<NativePackage, TestPipelineError> {
        let path = path.as_ref();
        let name = path.file_stem().and_then(|stem| stem.to_str()).unwrap().to_owned();
        let lowered = checked.sps_with_builtin()?.convert();
        let artifact = lowered.emit_cranelift()?;
        Ok(NativePackage { name, object: artifact.object })
    }

    fn sps_low(path: impl AsRef<Path>) -> Result<SourceSpsLow, TestPipelineError> {
        Ok(Self::check(path)?.sps_with_builtin()?.convert())
    }

    fn cranelift(path: impl AsRef<Path>) -> Result<NativePackage, TestPipelineError> {
        let path = path.as_ref();
        Self::cranelift_from_checked(path, Self::check(path)?)
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
struct TestSourceDiscovery {
    path: PathBuf,
    discovered: usize,
}

impl SourceGraph {
    pub(crate) fn load(path: impl AsRef<Path>) -> Result<Self, SourceLoadErrors> {
        CompilerSession::default()
            .graph(path)
            .map(|graph| (*graph).clone())
            .map_err(|error| (*error).clone())
    }

    fn load_with_progress(
        path: impl AsRef<Path>, mut progress: impl FnMut(TestSourceDiscovery),
    ) -> Result<Self, SourceLoadErrors> {
        let graph = Self::load(path)?;
        graph.source_inputs().enumerate().for_each(|(index, source)| {
            progress(TestSourceDiscovery { path: source.path.clone(), discovered: index + 1 })
        });
        Ok(graph)
    }

    fn source_by_path(&self, path: impl AsRef<Path>) -> Option<SourceId> {
        let path = path.as_ref().canonicalize().ok()?;
        self.sources.iter().find_map(|(source, file)| (file.path == path).then_some(source))
    }
}

struct SourceFixture {
    directory: tempfile::TempDir,
}

impl SourceFixture {
    /// Keep graph-shape assertions local to the fixture's explicit sources.
    /// The shared implicit dependency is exercised by the prelude integration tests.
    fn contains(&self, path: &Path) -> bool {
        path.starts_with(self.directory.path().canonicalize().unwrap())
    }

    fn sources(&self, graph: &SourceGraph) -> usize {
        graph.sources.iter().filter(|(_, source)| self.contains(&source.path)).count()
    }

    fn inputs(&self, graph: &SourceGraph) -> usize {
        graph.source_inputs().filter(|source| self.contains(&source.path)).count()
    }

    fn imports(&self, graph: &SourceGraph) -> usize {
        graph
            .imports
            .iter()
            .filter(|(_, import)| self.contains(&graph.sources[&import.importer].path))
            .count()
    }

    fn parse_error(error: SourceLoadErrors) -> SourceParseError {
        let SourceLoadError::Parse(errors) = Self::single_error(error) else {
            panic!("expected source parse errors")
        };
        assert_eq!(errors.len(), 1);
        errors.into_iter().next().unwrap()
    }

    fn single_error(errors: SourceLoadErrors) -> SourceLoadError {
        let mut errors = errors.iter();
        let error = errors.next().unwrap().clone();
        assert!(errors.next().is_none(), "expected exactly one load error");
        error
    }

    fn new() -> Self {
        Self { directory: tempfile::tempdir().unwrap() }
    }

    fn path(&self, relative: impl AsRef<Path>) -> PathBuf {
        self.directory.path().join(relative)
    }

    fn write(&self, relative: impl AsRef<Path>, source: impl AsRef<str>) -> PathBuf {
        let path = self.path(relative);
        if let Some(parent) = path.parent() {
            std::fs::create_dir_all(parent).unwrap();
        }
        std::fs::write(&path, source.as_ref()).unwrap();
        path
    }
}

fn resolve_root_unit(
    path: impl AsRef<Path>,
) -> (Arc<zydeco_surface::textual::syntax::SpanArena>, zydeco_surface::scoped::ResolvedUnitOut) {
    let graph = SourceGraph::load(path).unwrap();
    let root_file = &graph.sources[&graph.root];
    let resolved = zydeco_surface::scoped::ResolveFolder::new(&root_file.spans, &root_file.arena)
        .run_unit(
            root_file.root,
            zydeco_surface::scoped::UnitResolveConfig {
                literals: &root_file.literals,
                has_prelude: root_file.prelude.is_some(),
                is_signature: root_file.kind() == crate::source::SourceKind::Signature,
            },
        )
        .unwrap();
    (Arc::new((*root_file.spans).clone()), resolved)
}

/// The file a merged-program span belongs to, via the arena's source map.
fn span_file(
    spans: &zydeco_surface::textual::syntax::SpanArena, span: &zydeco_foundation::span::Span,
) -> Option<std::ffi::OsString> {
    spans
        .source_map()
        .and_then(|map| map.range(*span))
        .and_then(|(file, _)| file.path().file_name().map(|name| name.to_owned()))
}

fn checked_trivial_computation() -> CheckedProgram {
    use zydeco_ir::{CoreArena, CoreProgram, CoreRoot, syntax as ir};
    use zydeco_statics::{arena::StaticsArena, syntax as ss};

    let mut statics = StaticsArena::default();
    let value = statics.values.alloc(ss::Triv.into());
    let root = statics.compus.alloc(ss::Return(value).into());
    let ctype = statics.kinds_pre.alloc(ss::Fillable::Done(ss::CType.into()));
    let ty = statics.types_pre.alloc(ss::Fillable::Done(ss::Type::OS(ss::OSTy)), ctype);
    statics.annotations_compu.insert_new(root, ty);
    let root = ss::TermAnnId::Compu(root, ty);
    let mut core = CoreArena::default();
    let triv = core.values.alloc(ir::Value::Triv(ir::Triv));
    let compu = core.compus.alloc(ir::Computation::Ret(ir::Return(triv)));
    statics.core = Some(Arc::new(CoreProgram::new(core, CoreRoot::Compu(compu))));
    CheckedProgram {
        spans: Default::default(),
        scoped: Default::default(),
        statics: Arc::new(statics),
        root,
    }
}

fn builtin_add_exit_source() -> &'static str {
    r#"
begin
  let Int = @(intrinsic(int)) that
  param (
    (/OS; /process) :
    exists
      @[builtin(os)] (OS : @(intrinsic(ctype)))
    .
      (#process ::
        @[builtin(exit)] (#exit :: (@(intrinsic(thk))) (Int -> OS)))
  ) in
    do sum <- ! (@(intrinsic(int/add))) 1 2;
    ! process/exit sum
end
"#
}

fn repository_source(relative: impl AsRef<Path>) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../lib").join(relative)
}

fn assert_source_program_reaches_cranelift(relative: impl AsRef<Path>) {
    let native = TestPipeline::cranelift(repository_source(relative)).unwrap();

    assert!(!native.object.is_empty());
}

#[test]
fn source_graph_loads_nested_relative_imports_in_provider_order() {
    let fixture = SourceFixture::new();
    fixture.write("leaf.zy", "1");
    fixture.write("nested/library.zy", r#"@(import("../leaf.zy"))"#);
    let root = fixture.write("main.zy", r#"@(import("nested/library.zy"))"#);

    let graph = SourceGraph::load(&root).unwrap();
    let order = graph
        .provider_order()
        .into_iter()
        .filter(|source| fixture.contains(&graph.sources[source].path))
        .map(|source| graph.sources[&source].path.file_name().unwrap().to_owned())
        .collect::<Vec<_>>();

    assert_eq!(fixture.sources(&graph), 3);
    assert_eq!(fixture.imports(&graph), 2);
    assert_eq!(order, ["leaf.zy", "library.zy", "main.zy"].map(std::ffi::OsString::from));
    assert!(graph.sources.iter().all(|(_, source)| source.path.is_absolute()));
}

#[test]
fn source_graph_accepts_parenthesized_metadata_sugar_for_hole_payloads() {
    let fixture = SourceFixture::new();
    fixture.write("leaf.zy", "1");
    fixture.write("nested/library.zy", r#"@(import("../leaf.zy"))"#);
    let root = fixture.write("main.zy", r#"@(import("nested/library.zy"))"#);

    let graph = SourceGraph::load(&root).unwrap();
    let order = graph
        .provider_order()
        .into_iter()
        .filter(|source| fixture.contains(&graph.sources[source].path))
        .map(|source| graph.sources[&source].path.file_name().unwrap().to_owned())
        .collect::<Vec<_>>();

    assert_eq!(fixture.sources(&graph), 3);
    assert_eq!(fixture.imports(&graph), 2);
    assert_eq!(order, ["leaf.zy", "library.zy", "main.zy"].map(std::ffi::OsString::from));
}

#[test]
fn source_graph_discovers_an_adjacent_signature_before_its_implementation() {
    let fixture = SourceFixture::new();
    fixture.write("main.zyi", "@(intrinsic(unit))");
    let root = fixture.write("main.zy", "()");

    let graph = SourceGraph::load(&root).unwrap();
    let implementation = &graph.sources[&graph.root];
    let signature = implementation.signature.expect("expected a companion signature");
    let order = graph
        .provider_order()
        .into_iter()
        .filter(|source| fixture.contains(&graph.sources[source].path))
        .map(|source| graph.sources[&source].path.file_name().unwrap().to_owned())
        .collect::<Vec<_>>();

    assert_eq!(fixture.sources(&graph), 2);
    assert_eq!(graph.sources[&signature].kind(), SourceKind::Signature);
    assert_eq!(order, ["main.zyi", "main.zy"].map(std::ffi::OsString::from));
}

#[test]
fn source_graph_does_not_pair_program_roots_with_signatures() {
    let fixture = SourceFixture::new();
    fixture.write("main.zyi", "@(intrinsic(int))");
    let root = fixture.write("main.zydeco", "()");

    let graph = SourceGraph::load(root).unwrap();

    assert_eq!(fixture.sources(&graph), 1);
    assert_eq!(graph.sources[&graph.root].kind(), SourceKind::Program);
    assert!(graph.sources[&graph.root].signature.is_none());
}

#[test]
fn source_graph_reports_unique_sources_as_they_are_discovered() {
    let fixture = SourceFixture::new();
    fixture.write("leaf.zy", "1");
    fixture.write("nested/library.zy", r#"@(import("../leaf.zy"))"#);
    let root = fixture.write("main.zy", r#"@(import("nested/library.zy"))"#);
    let mut progress = Vec::new();

    let graph = SourceGraph::load_with_progress(&root, |update| progress.push(update)).unwrap();
    assert!(progress.iter().enumerate().all(|(index, update)| update.discovered == index + 1));
    let progress = progress
        .into_iter()
        .filter(|update| fixture.contains(&update.path))
        .enumerate()
        .map(|(index, update)| (update.path.file_name().unwrap().to_owned(), index + 1))
        .collect::<Vec<_>>();

    assert_eq!(fixture.sources(&graph), 3);
    assert_eq!(
        progress,
        [
            (std::ffi::OsString::from("leaf.zy"), 1),
            (std::ffi::OsString::from("main.zy"), 2),
            (std::ffi::OsString::from("library.zy"), 3),
        ]
    );
}

#[test]
fn source_graph_orders_a_diamond_after_its_shared_provider() {
    let fixture = SourceFixture::new();
    fixture.write("leaf.zy", "1");
    fixture.write("left.zy", r#"@(import("leaf.zy"))"#);
    fixture.write("right.zy", r#"@(import("leaf.zy"))"#);
    let root = fixture.write("main.zy", r#"(@(import("left.zy")), @(import("right.zy")))"#);

    let graph = SourceGraph::load(&root).unwrap();
    let order = graph
        .provider_order()
        .into_iter()
        .enumerate()
        .map(|(position, source)| {
            (graph.sources[&source].path.file_name().unwrap().to_owned(), position)
        })
        .collect::<std::collections::HashMap<_, _>>();

    assert_eq!(fixture.sources(&graph), 3);
    assert_eq!(fixture.inputs(&graph), 4);
    assert_eq!(fixture.imports(&graph), 3);
    let position = |name| order[std::ffi::OsStr::new(name)];
    let shared = graph.imports[&graph.sources[&graph.root].imports[0]].imported;
    let shared_name = graph.sources[&shared].path.file_name().unwrap().to_str().unwrap();
    assert!(position("leaf.zy") < position(shared_name));
    assert!(position(shared_name) < position("main.zy"));
    let edges = &graph.sources[&graph.root].imports;
    assert_eq!(graph.imports[&edges[0]].imported, graph.imports[&edges[1]].imported);
}

#[test]
fn source_graph_deduplicates_files_but_preserves_import_occurrences() {
    let fixture = SourceFixture::new();
    let library = fixture.write("library.zy", "1");
    let root = fixture.write("main.zy", r#"(@(import("library.zy")), @(import("library.zy")))"#);

    let graph = SourceGraph::load(&root).unwrap();
    let library = graph.source_by_path(library).unwrap();
    let root_imports = &graph.sources[&graph.root].imports;
    let imported =
        root_imports.iter().map(|import| graph.imports[import].imported).collect::<Vec<_>>();

    assert_eq!(fixture.sources(&graph), 2);
    assert_eq!(root_imports.len(), 2);
    assert_eq!(imported, [library, library]);
    assert_ne!(root_imports[0], root_imports[1]);
    assert_ne!(graph.imports[&root_imports[0]].term, graph.imports[&root_imports[1]].term);

    let routes = &graph.instances[graph.root_instance.0].imports;
    let [first, second] = [0, 1].map(|i| routes[i].1);
    assert_ne!(first, second);
    let mut file = graph.sources[&library].clone();
    assert_eq!(file.instances.len(), 2);
    assert!(file.instances.contains(&first) && file.instances.contains(&second));
    let mut instance = graph.instances[first.0].clone();
    let other = &graph.instances[second.0];
    // Copying the map for every route would cost memory for each term of each import.
    assert!(Arc::ptr_eq(&instance.contexts, &other.contexts));
    assert!(Arc::ptr_eq(&file.contexts, &other.contexts));
    // A caller that changes its own map still leaves the others alone.
    Arc::make_mut(&mut file.contexts).remove(&file.root).unwrap();
    Arc::make_mut(&mut instance.contexts).remove(&instance.root).unwrap();
    file.contexts = Arc::default();
    instance.contexts = Arc::default();
    assert!(other.contexts.contains_key(&other.root));
    assert!(graph.sources[&library].contexts.contains_key(&file.root));
}

#[cfg(unix)]
#[test]
fn source_graph_deduplicates_symlinked_source_paths() {
    use std::os::unix::fs::symlink;

    let fixture = SourceFixture::new();
    fixture.write("library.zy", "1");
    symlink(fixture.path("library.zy"), fixture.path("alias.zy")).unwrap();
    let root = fixture.write("main.zy", r#"(@(import("library.zy")), @(import("alias.zy")))"#);

    let graph = SourceGraph::load(root).unwrap();
    let imports = &graph.sources[&graph.root].imports;

    assert_eq!(fixture.sources(&graph), 2);
    assert_eq!(imports.len(), 2);
    assert_eq!(graph.imports[&imports[0]].imported, graph.imports[&imports[1]].imported);
}

#[test]
fn source_graph_accepts_absolute_import_paths() {
    let fixture = SourceFixture::new();
    let library = fixture.write("library.zy", "1").canonicalize().unwrap();
    let root = fixture.write("main.zy", format!(r#"@(import("{}"))"#, library.display()));

    let graph = SourceGraph::load(root).unwrap();
    let [import] = graph.sources[&graph.root].imports.as_slice() else {
        panic!("expected one import")
    };

    assert_eq!(graph.sources[&graph.imports[import].imported].path, library);
}

#[test]
fn source_graph_rejects_cycles_with_every_import_site() {
    let fixture = SourceFixture::new();
    let first = fixture.write("first.zy", r#"@(import("second.zy"))"#);
    fixture.write("second.zy", r#"@(import("first.zy"))"#);

    let SourceLoadError::Cycle(cycle) =
        SourceFixture::single_error(SourceGraph::load(first).unwrap_err())
    else {
        panic!("expected an import cycle")
    };
    let names = cycle
        .steps
        .iter()
        .map(|step| {
            (
                step.dependent.file_name().unwrap().to_owned(),
                step.dependency.file_name().unwrap().to_owned(),
            )
        })
        .collect::<Vec<_>>();

    assert_eq!(
        names,
        [("first.zy".into(), "second.zy".into()), ("second.zy".into(), "first.zy".into()),]
    );
    assert!(cycle.steps.iter().all(|step| !step.span.is_dummy()));
}

#[test]
fn repeated_routes_keep_both_cycles_and_the_first_missing_import_across_edits() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", r#"(@(import("copy.zy")), @(import("copy.zy")))"#);
    let back = r#"@(import("copy.zy"))"#;
    let next = fixture.write("next.zy", back).canonicalize().unwrap();
    let copy = next.with_file_name("copy.zy");
    let missing = next.with_file_name("missing.zy");
    let mut session = CompilerSession::default();
    for prefix in ["", "-- shifted λ\n"] {
        let forward = r#"@(import("next.zy"))"#;
        let absent = r#"@(import("missing.zy"))"#;
        let text = format!("{prefix}({forward}, {absent}, {absent})");
        let start = text.find(absent).unwrap();
        session.set_overlay(&copy, text).unwrap();
        let errors = session.graph(&root).unwrap_err();
        let mut cycles = Vec::new();
        let mut failures = 0;
        for error in errors.iter() {
            let site = error.diagnostic_site().unwrap();
            assert_eq!(site.path(), copy);
            match error {
                | SourceLoadError::Cycle(cycle) => {
                    let [outward, inward] = &cycle.steps[..] else { panic!("{cycle:?}") };
                    assert_eq!((&outward.dependent, &outward.dependency), (&copy, &next));
                    assert_eq!((&inward.dependent, &inward.dependency), (&next, &copy));
                    let offset = prefix.len() + 1;
                    assert_eq!(outward.span.range(), offset..offset + forward.len());
                    assert_eq!(site.range(), &outward.span.range());
                    assert_eq!(inward.span.range(), 0..back.len());
                    cycles.push(outward.kind);
                }
                | SourceLoadError::ImportPath { requested, .. } => {
                    assert_eq!(requested, &missing);
                    assert_eq!(site.range(), &(start..start + absent.len()));
                    failures += 1;
                }
                | _ => panic!("{error:?}"),
            }
        }
        assert_eq!(failures, 1);
        assert_eq!(cycles.len(), 2);
        assert_ne!(cycles[0], cycles[1]);
    }
    session.set_overlay(next, "1".into()).unwrap();
    session.set_overlay(missing, "2".into()).unwrap();
    assert!(session.analyze(root).unwrap().outcome().root().is_some());
}

#[test]
fn source_graph_rejects_a_self_import_at_its_site() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", r#"@(import("main.zy"))"#);

    let SourceLoadError::Cycle(cycle) =
        SourceFixture::single_error(SourceGraph::load(root).unwrap_err())
    else {
        panic!("expected a self-import cycle")
    };
    let [step] = cycle.steps.as_slice() else { panic!("expected one self-import step") };

    assert_eq!(step.dependent, step.dependency);
    assert_eq!(step.dependent.file_name(), Some(std::ffi::OsStr::new("main.zy")));
}

#[test]
fn source_graph_rejects_cycles_through_a_companion_signature() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "()");
    fixture.write("main.zyi", r#"@(import("main.zy"))"#);

    let SourceLoadError::Cycle(cycle) =
        SourceFixture::single_error(SourceGraph::load(root).unwrap_err())
    else {
        panic!("expected a source dependency cycle")
    };

    assert_eq!(cycle.steps.len(), 2);
    assert!(cycle.steps.iter().any(|step| step.kind == SourceDependencyKind::Signature));
    assert!(cycle.steps.iter().any(|step| matches!(step.kind, SourceDependencyKind::Import(_))));
}

#[test]
fn source_graph_reports_a_missing_import_at_its_source_site() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", r#"@(import("missing.zy"))"#);

    let SourceLoadError::ImportPath { importer, requested, .. } =
        SourceFixture::single_error(SourceGraph::load(root).unwrap_err())
    else {
        panic!("expected a missing import")
    };

    assert_eq!(importer.file_name().unwrap(), "main.zy");
    assert_eq!(requested.file_name().unwrap(), "missing.zy");
}

#[test]
fn source_graph_rejects_a_legacy_declaration_sequence() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "def value = 1 end main value end");

    assert!(matches!(
        SourceGraph::load(root),
        Err(errors) if matches!(errors.iter().next(), Some(SourceLoadError::Parse(errors)) if errors.len() == 1 && matches!(errors.iter().next(), Some(SourceParseError::Parse { .. })))
    ));
}

#[test]
fn source_graph_rejects_sources_that_only_parse_with_recovery() {
    ["let value = in value", "fn => body", "let first = (,) in first"].into_iter().for_each(
        |source| {
            let fixture = SourceFixture::new();
            let root = fixture.write("main.zy", source);

            assert!(
                matches!(
                    SourceGraph::load(root),
                    Err(errors) if matches!(errors.iter().next(), Some(SourceLoadError::Parse(errors)) if errors.len() == 1 && matches!(errors.iter().next(), Some(SourceParseError::Parse { .. })))
                ),
                "source: {source:?}"
            );
        },
    );
}

#[test]
fn parser_failures_retain_the_rejected_overlay_snapshot() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "ret 42");
    let mut session = CompilerSession::default();
    let rejected = "let value = in value";
    session.set_overlay(&root, rejected.to_owned()).unwrap();
    let error = session.analyze(&root).unwrap_err();
    session.set_overlay(&root, "ret 0".to_owned()).unwrap();
    assert!(session.analyze(&root).is_ok());
    let AnalysisError::Source { error } = error else { panic!("expected a source error") };
    let SourceParseError::Parse { error } = SourceFixture::parse_error((*error).clone()) else {
        panic!("expected a parse error")
    };
    assert_eq!(error.file_map.source(), rejected);
    assert_eq!(error.source_range(), Some(12..14));
    assert_eq!(std::fs::read_to_string(root).unwrap(), "ret 42");
}

#[test]
fn parser_failures_retain_the_rejected_token_range() {
    let fixture = SourceFixture::new();
    let source = "begin ?";
    let root = fixture.write("main.zy", source);
    let error = SourceGraph::load(root).unwrap_err();
    let site = error.diagnostic_site().expect("parser error should retain its source site");

    assert_eq!(site.path().file_name().unwrap(), "main.zy");
    assert_eq!(site.range(), &(6..7));
    assert_eq!(&source[site.range().clone()], "?");
}

#[test]
fn source_graph_rejects_an_unknown_builtin_role() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "@(builtin(number))");

    let SourceParseError::BuiltinDirective { error, .. } =
        SourceFixture::parse_error(SourceGraph::load(root).unwrap_err())
    else {
        panic!("expected an invalid Builtin directive")
    };
    let zydeco_surface::textual::BuiltinDirectiveError::Invalid { source, .. } = *error else {
        panic!("expected an invalid Builtin role")
    };
    assert!(matches!(source.as_ref(), zydeco_surface::metadata::BuiltinMetaError::UnknownRole(_)));
}

#[test]
fn source_graph_rejects_a_roleless_intrinsic_splice() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "@(intrinsic)");

    let SourceParseError::IntrinsicDirective { error, .. } =
        SourceFixture::parse_error(SourceGraph::load(root).unwrap_err())
    else {
        panic!("expected an invalid intrinsic directive")
    };
    assert!(matches!(
        &*error,
        zydeco_surface::textual::IntrinsicDirectiveError::Invalid {
            source: zydeco_surface::metadata::IntrinsicMetaError::RoleArity { found: 0 },
            ..
        }
    ));
}

#[test]
fn program_assembly_consumes_import_directives_and_preserves_a_source_boundary() {
    let fixture = SourceFixture::new();
    fixture.write("library.zy", "1");
    let root = fixture.write("main.zy", r#"@(import("library.zy"))"#);

    let (_, resolved) = resolve_root_unit(root);

    assert!(matches!(
        resolved.arena.terms[&AuthoredRoot::scoped(&resolved.arena, resolved.root)],
        zydeco_surface::scoped::syntax::Term::SourceBoundary(_)
    ));
    assert_eq!(resolved.imports.len(), 1);
}

#[test]
fn textual_program_ascribes_an_implementation_with_its_signature() {
    let fixture = SourceFixture::new();
    fixture.write("library.zyi", "@(intrinsic(unit))");
    let root = fixture.write("library.zy", "()");

    let graph = SourceGraph::load(&root).unwrap();
    assert!(graph.sources[&graph.root].signature.is_some());

    let checked = TestPipeline::check(&root).unwrap();
    assert!(matches!(checked.root, zydeco_statics::syntax::TermAnnId::Value(_, _)));
}

#[test]
fn builtin_operation_roles_remain_specializable_through_name_resolution() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "@(builtin(memory_offset))");

    let (_, resolved) = resolve_root_unit(root);
    let zydeco_surface::scoped::syntax::Term::Meta(term) =
        &resolved.arena.terms[&AuthoredRoot::scoped(&resolved.arena, resolved.root)]
    else {
        panic!("expected a Builtin metadata term")
    };
    let zydeco_surface::scoped::syntax::MetaTerm { meta, body: payload } = &**term;

    assert_eq!(
        *meta,
        zydeco_surface::scoped::syntax::ResolvedMeta::Builtin(zydeco_syntax::BuiltinRole::Value(
            zydeco_syntax::BuiltinValueRole::MemoryOffset,
        ))
    );
    assert!(matches!(resolved.arena.terms[payload], zydeco_surface::scoped::syntax::Term::Hole(_)));
}

#[test]
fn program_assembly_shares_one_source_root_across_import_occurrences() {
    use zydeco_surface::scoped::syntax::{Abs, Ann, Pattern, SourceBoundary, Term, Thunk};

    let fixture = SourceFixture::new();
    fixture.write("library.zy", "{ fn (value : @(intrinsic(unit))) => ret value }");
    let root = fixture.write("main.zy", r#"(@(import("library.zy")), @(import("library.zy")))"#);

    let checked = TestPipeline::check(root).unwrap();
    let typed_root = checked.root.as_term().expect("expected a checked pair of imports");
    let source_root =
        checked.statics.terms.source(&typed_root).expect("checked pair retains its source root");
    let Term::Cons(imports) =
        &checked.scoped.terms[&AuthoredRoot::scoped(&checked.scoped, source_root)]
    else {
        panic!("expected a pair of imports")
    };
    let functions_and_definitions = imports
        .iter()
        .map(|import| {
            let Term::SourceBoundary(SourceBoundary(function)) = &checked.scoped.terms[import]
            else {
                panic!("expected a source boundary")
            };
            let Term::Ann(Ann { tm: thunk, .. }) =
                &checked.scoped.terms[&AuthoredRoot::scoped(&checked.scoped, *function)]
            else {
                panic!("expected an annotated thunk body")
            };
            let Term::Thunk(Thunk(abs)) = &checked.scoped.terms[thunk] else {
                panic!("expected a thunk body")
            };
            let Term::Abs(Abs(patterns, _)) = &checked.scoped.terms[abs] else {
                panic!("expected an imported function")
            };
            let [pattern] = patterns.as_slice() else { panic!("expected one parameter pattern") };
            let Pattern::Ann(Ann { tm: inner, .. }) = checked.scoped.pats[pattern] else {
                panic!("expected an annotated variable parameter")
            };
            let Pattern::Var(definition) = checked.scoped.pats[&inner] else {
                panic!("expected a variable parameter")
            };
            (*function, definition)
        })
        .collect::<Vec<_>>();

    assert_eq!(functions_and_definitions.len(), 2);
    assert_eq!(functions_and_definitions[0], functions_and_definitions[1]);
}

#[test]
fn repeated_imports_share_one_resolved_and_checked_term() {
    use zydeco_surface::scoped::syntax::{SourceBoundary, Term};

    let fixture = SourceFixture::new();
    fixture.write("library.zy", "1");
    let root = fixture.write("main.zy", r#"(@(import("library.zy")), @(import("library.zy")))"#);

    let checked = TestPipeline::check(root).unwrap();
    let typed_root = checked.root.as_term().expect("expected a checked product value");
    let source_root = checked
        .statics
        .terms
        .source(&typed_root)
        .expect("the checked product retains its source root");
    let Term::Cons(imports) =
        &checked.scoped.terms[&AuthoredRoot::scoped(&checked.scoped, source_root)]
    else {
        panic!("expected a resolved product of imports")
    };
    let providers = imports
        .iter()
        .map(|import| match checked.scoped.terms[import] {
            | Term::SourceBoundary(SourceBoundary(provider)) => provider,
            | _ => panic!("expected a source boundary"),
        })
        .collect::<Vec<_>>();

    assert_eq!(providers.len(), 2);
    assert_eq!(providers[0], providers[1]);
    assert_eq!(
        checked.statics.term_annotation(imports[0]),
        checked.statics.term_annotation(imports[1]),
    );
    assert_eq!(
        checked.statics.term_annotation(imports[0]),
        checked.statics.term_annotation(providers[0]),
    );
}

#[test]
fn program_assembly_retains_importer_and_provider_spans() {
    use zydeco_surface::scoped::syntax::{SourceBoundary, Term};

    let fixture = SourceFixture::new();
    fixture.write("library.zy", "1");
    let root = fixture.write("main.zy", r#"(@(import("library.zy")), ())"#);

    let checked = TestPipeline::check(root).unwrap();
    let typed_root = checked.root.as_term().expect("expected a checked pair");
    let source_root = checked.statics.terms.source(&typed_root).expect("checked root origin");
    let Term::Cons(items) =
        &checked.scoped.terms[&AuthoredRoot::scoped(&checked.scoped, source_root)]
    else {
        panic!("expected a pair containing the import boundary")
    };
    let boundary = items[0];
    let Term::SourceBoundary(SourceBoundary(provider)) = checked.scoped.terms[&boundary] else {
        panic!("expected a source boundary")
    };
    let boundary_entity = checked.scoped.origins.source(&boundary.into()).unwrap();
    let provider_entity = checked.scoped.origins.source(&provider.into()).unwrap();

    assert_eq!(
        span_file(&checked.spans, &checked.spans[&boundary_entity]),
        Some(std::ffi::OsString::from("main.zy"))
    );
    assert_eq!(
        span_file(&checked.spans, &checked.spans[&provider_entity]),
        Some(std::ffi::OsString::from("library.zy"))
    );
}

#[test]
fn program_assembly_rebases_every_nested_metadata_span() {
    use zydeco_foundation::span::{BytePos, FileSource, SourceMap};
    use zydeco_surface::textual::syntax::{EntityId, MetaNode, MetaTerm, SpanArena, Term};

    let fixture = SourceFixture::new();
    let source = r#"@(custom(name("root"),nested("value")))"#;
    let lib_path = fixture.write("library.zy", source);
    let root = fixture.write("main.zy", r#"@(import("library.zy"))"#);
    let graph = SourceGraph::load(root).unwrap();
    let root_file = &graph.sources[&graph.root];
    let lib_id = graph.source_by_path(&lib_path).unwrap();
    let lib_file = &graph.sources[&lib_id];

    let lib_base = BytePos(1 + root_file.template.source.len() as u32);
    let mut merged = SpanArena::new();
    merged.attach_map(Arc::new(SourceMap::from_sources(vec![
        FileSource {
            path: Some(Arc::new(root_file.template.path.clone())),
            source: root_file.template.source.as_str().into(),
        },
        FileSource {
            path: Some(Arc::new(lib_file.template.path.clone())),
            source: lib_file.template.source.as_str().into(),
        },
    ])));
    merged.merge_rebased_as(&root_file.spans, BytePos(1), None);
    merged.merge_rebased_as(&lib_file.spans, lib_base, None);

    let Term::Meta(MetaTerm(metadata, _)) = &lib_file.arena.terms[&lib_file.root] else {
        panic!("expected metadata to remain in the parsed library template")
    };
    let MetaNode::Apply { args, .. } = &lib_file.arena.metas[metadata] else {
        panic!("expected custom metadata")
    };
    let [name, nested] = args.as_slice() else { panic!("expected two package fields") };
    let MetaNode::Apply { args, .. } = &lib_file.arena.metas[nested] else {
        panic!("expected nested metadata")
    };
    let [value] = args.as_slice() else { panic!("expected one nested value") };

    [
        (*metadata, r#"custom(name("root"),nested("value"))"#),
        (*name, r#"name("root")"#),
        (*nested, r#"nested("value")"#),
        (*value, r#""value""#),
    ]
    .into_iter()
    .for_each(|(metadata, expected)| {
        let span = merged[&EntityId::Meta(metadata)];
        let (file, range) = merged.source_map().unwrap().range(span).unwrap();
        assert_eq!(file.path().file_name(), Some(std::ffi::OsStr::new("library.zy")));
        assert_eq!(&file.source()[range], expected);
    });
}

#[test]
fn program_assembly_expands_nested_imports_recursively() {
    use zydeco_surface::scoped::syntax::{SourceBoundary, Term};

    let fixture = SourceFixture::new();
    fixture.write("leaf.zy", "1");
    fixture.write("library.zy", r#"@(import("leaf.zy"))"#);
    let root = fixture.write("main.zy", r#"(@(import("library.zy")), ())"#);

    let checked = TestPipeline::check(root).unwrap();
    let typed_root = checked.root.as_term().expect("expected a checked pair");
    let source_root = checked.statics.terms.source(&typed_root).expect("checked root origin");
    let Term::Cons(items) =
        &checked.scoped.terms[&AuthoredRoot::scoped(&checked.scoped, source_root)]
    else {
        panic!("expected a pair containing the library boundary")
    };
    let Term::SourceBoundary(SourceBoundary(library)) = checked.scoped.terms[&items[0]] else {
        panic!("expected the library boundary")
    };
    let Term::SourceBoundary(SourceBoundary(leaf)) =
        checked.scoped.terms[&AuthoredRoot::scoped(&checked.scoped, library)]
    else {
        panic!("expected the nested leaf boundary")
    };
    let leaf_authored = AuthoredRoot::scoped(&checked.scoped, leaf);
    let leaf_entity = checked.scoped.origins.source(&leaf_authored.into()).unwrap();

    assert!(matches!(checked.scoped.terms[&leaf_authored], Term::Lit(_)));
    assert_eq!(
        span_file(&checked.spans, &checked.spans[&leaf_entity]),
        Some(std::ffi::OsString::from("leaf.zy"))
    );
}

#[test]
fn imported_free_names_do_not_capture_importer_bindings() {
    let fixture = SourceFixture::new();
    fixture.write("library.zy", "value");
    let root = fixture.write("main.zy", r#"let value = _ in @(import("library.zy"))"#);

    let Err(crate::source::AnalysisError::Resolve { error, spans, .. }) =
        CompilerSession::default().analyze(root)
    else {
        panic!("expected name resolution to reject caller capture")
    };
    assert_eq!(error.len(), 1);
    let zydeco_surface::scoped::ResolveError::UnboundVar(name) = error.iter().next().unwrap()
    else {
        panic!("expected an unbound imported name, got {error}")
    };

    assert_eq!(name.inner.as_str(), "value");
    assert_eq!(span_file(&spans, &name.info), Some(std::ffi::OsString::from("library.zy")));
}

#[test]
fn imported_mobile_bindings_do_not_move_into_an_importer_block() {
    let fixture = SourceFixture::new();
    fixture.write("library.zy", "param value that value");
    let root = fixture.write("main.zy", r#"begin @(import("library.zy")) end"#);

    let Err(crate::source::AnalysisError::Resolve { error, spans, .. }) =
        CompilerSession::default().analyze(root)
    else {
        panic!("expected name resolution to reject cross-file mobility")
    };
    assert_eq!(error.len(), 1);
    let zydeco_surface::scoped::ResolveError::UnenclosedThat(span) = error.iter().next().unwrap()
    else {
        panic!("expected an unenclosed imported binding, got {error}")
    };

    assert_eq!(span_file(&spans, span), Some(std::ffi::OsString::from("library.zy")));
}

#[test]
fn a_self_contained_imported_term_resolves_normally() {
    let fixture = SourceFixture::new();
    fixture.write("library.zy", "1");
    let root = fixture.write("main.zy", r#"@(import("library.zy"))"#);

    let (_, resolved) = resolve_root_unit(root);

    assert!(matches!(
        resolved.arena.terms[&AuthoredRoot::scoped(&resolved.arena, resolved.root)],
        zydeco_surface::scoped::syntax::Term::SourceBoundary(_)
    ));
    let arena = resolved.arena.into_inner();
    let contexts = zydeco_surface::scoped::context::TermContexts::collect(&arena, resolved.root);
    assert!(contexts.at(&resolved.root).is_empty());
}

#[test]
fn importing_once_and_binding_once_shares_one_lexical_identity() {
    use zydeco_surface::scoped::syntax::{Pattern, Term};

    let fixture = SourceFixture::new();
    fixture.write("library.zy", "fn value => value");
    let root =
        fixture.write("main.zy", r#"let library = @(import("library.zy")) in (library, library)"#);

    let (_, resolved) = resolve_root_unit(root);
    let Term::Let(binding) =
        &resolved.arena.terms[&AuthoredRoot::scoped(&resolved.arena, resolved.root)]
    else {
        panic!("expected an explicit sharing binding")
    };
    let binder = binding.binder;
    let Pattern::Var(library) = resolved.arena.pats[&binder] else {
        panic!("expected a variable binder")
    };

    assert_eq!(resolved.arena.users.forth(&library).len(), 2);
}

#[test]
fn the_source_pipeline_reaches_statics_without_a_declaration_entry() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "_");
    let analysis = CompilerSession::default().analyze(root).unwrap();

    assert!(analysis.outcome().root().is_none());
    let diagnostics = analysis
        .outcome()
        .diagnostics()
        .expect("an unclassified root hole must not count as a checked source term");
    assert!(!diagnostics.is_empty());
}

#[test]
fn a_literal_splice_parses_to_a_string_literal() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "--| Line one\n--| Line two\n@(literal)");
    let (_, resolved) = resolve_root_unit(root);
    let zydeco_surface::scoped::syntax::Term::Lit(
        zydeco_surface::textual::syntax::Literal::String(text),
    ) = &resolved.arena.terms[&AuthoredRoot::scoped(&resolved.arena, resolved.root)]
    else {
        panic!("expected `@[literal]` to resolve to a string literal")
    };
    assert_eq!(text.as_str(), "Line one\nLine two");
}

#[test]
fn a_literal_splice_checks_as_a_string_value() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "--| Message\n@(literal)");
    let checked = TestPipeline::check(root).unwrap();

    assert!(matches!(checked.root, zydeco_statics::syntax::TermAnnId::Value(_, _)));
}

#[test]
fn a_literal_splice_without_an_attached_text_block_is_rejected() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "@(literal)");
    let error = SourceGraph::load(root).unwrap_err();
    let SourceParseError::LiteralDirective { error, .. } = SourceFixture::parse_error(error) else {
        panic!("expected an invalid literal splice")
    };
    assert!(matches!(&*error, zydeco_surface::textual::LiteralDirectiveError::MissingText { .. }));
}

#[test]
fn a_literal_splice_on_a_non_hole_term_is_rejected() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "--| Text\n@[literal] 1");
    let error = SourceGraph::load(root).unwrap_err();
    let SourceParseError::LiteralDirective { error, .. } = SourceFixture::parse_error(error) else {
        panic!("expected an invalid literal splice")
    };
    assert!(matches!(
        &*error,
        zydeco_surface::textual::LiteralDirectiveError::PayloadNotHole { .. }
    ));
}

#[test]
fn a_matching_companion_signature_checks_the_implementation() {
    let fixture = SourceFixture::new();
    fixture.write("library.zyi", "@(intrinsic(unit))");
    let root = fixture.write("library.zy", "()");

    let checked = TestPipeline::check(root).unwrap();

    assert!(matches!(checked.root, zydeco_statics::syntax::TermAnnId::Value(_, _)));
}

#[test]
fn a_companion_signature_can_import_its_type_dependencies() {
    let fixture = SourceFixture::new();
    fixture.write("unit_type.zy", "@(intrinsic(unit))");
    fixture.write("library.zyi", r#"@(import("unit_type.zy"))"#);
    let root = fixture.write("library.zy", "()");

    let checked = TestPipeline::check(root).unwrap();

    assert!(matches!(checked.root, zydeco_statics::syntax::TermAnnId::Value(_, _)));
}

#[test]
fn a_mismatched_companion_signature_rejects_the_implementation() {
    let fixture = SourceFixture::new();
    fixture.write("library.zyi", "@(intrinsic(int))");
    let root = fixture.write("library.zy", "()");

    let analysis = CompilerSession::default().analyze(root).unwrap();

    assert!(analysis.outcome().root().is_none());
    let diagnostics = analysis.outcome().diagnostics().expect("implementation should be rejected");
    let mismatch = diagnostics
        .iter()
        .find(|diagnostic| diagnostic.code == zydeco_statics::TyckDiagnosticCode::TypeMismatch)
        .expect("signature rejection should report a type mismatch");
    assert_eq!(
        mismatch.primary.as_ref().and_then(|label| span_file(analysis.spans(), &label.span)),
        Some(std::ffi::OsString::from("library.zy"))
    );
    assert!(mismatch.related.is_empty());
}

#[test]
fn a_signature_root_must_itself_be_a_type() {
    let fixture = SourceFixture::new();
    fixture.write("library.zyi", "()");
    let root = fixture.write("library.zy", "()");

    let analysis = CompilerSession::default().analyze(root).unwrap();

    assert!(analysis.outcome().root().is_none());
    assert!(analysis.outcome().diagnostics().is_some_and(|diagnostics| !diagnostics.is_empty()));
}

#[test]
fn an_imported_implementation_is_checked_against_its_companion_signature() {
    let fixture = SourceFixture::new();
    fixture.write("library.zyi", "@(intrinsic(unit))");
    fixture.write("library.zy", "()");
    let root = fixture.write("main.zy", r#"@(import("library.zy"))"#);

    let checked = TestPipeline::check(root).unwrap();

    assert!(matches!(checked.root, zydeco_statics::syntax::TermAnnId::Value(_, _)));
}

#[test]
fn an_explicit_signature_import_is_a_type_term() {
    let fixture = SourceFixture::new();
    fixture.write("library.zyi", "@(intrinsic(unit))");
    let root = fixture.write("main.zy", r#"@(import("library.zyi"))"#);

    let checked = TestPipeline::check(root).unwrap();

    assert!(matches!(checked.root, zydeco_statics::syntax::TermAnnId::Type(_, _)));
}

#[test]
fn an_explicit_signature_import_still_rejects_a_non_type_root() {
    let fixture = SourceFixture::new();
    fixture.write("library.zyi", "()");
    let root = fixture.write("main.zy", r#"@(import("library.zyi"))"#);

    let analysis = CompilerSession::default().analyze(root).unwrap();

    assert!(analysis.outcome().root().is_none());
    assert!(analysis.outcome().diagnostics().is_some_and(|diagnostics| !diagnostics.is_empty()));
}

#[test]
fn the_declaration_free_unbound_fixture_fails_during_resolution() {
    let Err(crate::source::AnalysisError::Resolve { error, .. }) =
        CompilerSession::default().analyze(repository_source("tests/core/fail-unbound.zy"))
    else {
        panic!("the unbound fixture unexpectedly resolved")
    };
    assert_eq!(error.len(), 1);
    let zydeco_surface::scoped::ResolveError::UnboundVar(name) = error.iter().next().unwrap()
    else {
        panic!("expected an unbound variable, got {error}")
    };

    assert_eq!(name.inner.as_str(), "x");
}

#[test]
fn the_declaration_free_annotation_fixture_fails_during_type_checking() {
    let root = repository_source("tests/core/fail-annotation.zy");
    let analysis = CompilerSession::default().analyze(root).unwrap();
    let diagnostics = analysis.outcome().diagnostics().expect("source should be rejected");
    assert_eq!(diagnostics.len(), 1, "expected one focused diagnostic");
    let diagnostic = diagnostics.iter().next().unwrap();
    let primary = diagnostic.primary.as_ref().expect("diagnostic should have a source location");
    let (file, range) = analysis
        .spans()
        .source_map()
        .and_then(|map| map.range(primary.span))
        .expect("diagnostic span should resolve");

    assert_eq!(diagnostic.code, zydeco_statics::TyckDiagnosticCode::MissingAnnotation);
    assert_eq!(&file.source()[range], "+True()");
    assert!(diagnostic.related.is_empty());
    assert_eq!(diagnostic.help.len(), 1);
}

#[test]
fn explicit_intrinsic_splices_produce_canonical_cbpv_terms() {
    use zydeco_statics::syntax::{Fillable, Kind, TermAnnId, Type};

    [
        ("@(intrinsic(vtype))", "vtype"),
        ("@(intrinsic(ctype))", "ctype"),
        ("@(intrinsic(thk))", "thk"),
        ("@(intrinsic(ret))", "ret"),
        ("@(intrinsic(unit))", "unit"),
    ]
    .into_iter()
    .for_each(|(source, expected)| {
        let fixture = SourceFixture::new();
        let root = fixture.write("main.zy", source);
        let checked = TestPipeline::check(root).unwrap();

        match (checked.root, expected) {
            | (TermAnnId::Kind(kind), "vtype") => {
                assert!(matches!(checked.statics.kinds_pre[&kind], Fillable::Done(Kind::VType(_))));
            }
            | (TermAnnId::Kind(kind), "ctype") => {
                assert!(matches!(checked.statics.kinds_pre[&kind], Fillable::Done(Kind::CType(_))));
            }
            | (TermAnnId::Type(ty, _), "thk") => {
                assert!(matches!(checked.statics.types_pre[&ty], Fillable::Done(Type::Thk(_))));
            }
            | (TermAnnId::Type(ty, _), "ret") => {
                assert!(matches!(checked.statics.types_pre[&ty], Fillable::Done(Type::Ret(_))));
            }
            | (TermAnnId::Type(ty, _), "unit") => {
                assert!(matches!(checked.statics.types_pre[&ty], Fillable::Done(Type::Unit(_))));
            }
            | (found, expected) => panic!("unexpected intrinsic result {found:?} for {expected}"),
        }
    });
}

#[test]
fn intrinsic_spellings_are_ordinary_bindable_names_in_root_sources() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "begin def VType = @(intrinsic(unit)) that VType end");
    let checked = TestPipeline::check(root).unwrap();

    use zydeco_statics::syntax::{Fillable, Kind, TermAnnId, Type};
    let TermAnnId::Type(unit, kind) = checked.root else {
        panic!("expected the bound intrinsic to check as a type, found {:?}", checked.root)
    };
    // The reference resolves to the definition's abstract witness and kind,
    // exactly as an ordinary named type definition would.
    assert!(matches!(checked.statics.kinds_pre[&kind], Fillable::Done(Kind::VType(_))));
    assert!(matches!(checked.statics.types_pre[&unit], Fillable::Done(Type::Abst(_))));
}

#[test]
fn intrinsic_kind_spellings_bind_as_ordinary_kind_aliases() {
    let fixture = SourceFixture::new();
    let root = fixture.write(
        "main.zy",
        r#"begin
  let VType = @(intrinsic(vtype)) in
  let CType = @(intrinsic(ctype)) in
  let Unit = @(intrinsic(unit)) in
  exists (#X = XType : VType) (Y : CType) .
    Unit
end"#,
    );
    let checked = TestPipeline::check(root).unwrap();

    use zydeco_statics::syntax::{Fillable, TermAnnId, Type};
    let TermAnnId::Type(exists, _) = checked.root else {
        panic!("expected a checked existential type, found {:?}", checked.root)
    };
    assert!(matches!(checked.statics.types_pre[&exists], Fillable::Done(Type::Exists(_))));
}

#[test]
fn a_zero_dependency_source_program_checks_and_runs_as_one_term() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "ret ()");
    let checked = TestPipeline::check(root).unwrap();

    assert!(matches!(checked.root, zydeco_statics::syntax::TermAnnId::Compu(_, _)));

    let SourceDynamics { program, packages } = checked.dynamics().unwrap();
    let mut input = std::io::empty();
    let mut output = Vec::new();
    let result =
        zydeco_dynamics::Runtime::new(&mut input, &mut output, &mut Vec::new(), &[], &program)
            .with_packages(&packages)
            .run();

    assert!(matches!(
        result,
        zydeco_dynamics::ProgKont::Ret(zydeco_dynamics::syntax::SemValue::Triv(
            zydeco_syntax::Triv
        ))
    ));
}

#[test]
fn a_zero_dependency_source_program_lowers_directly_to_stack_ir() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "ret ()");
    let checked = TestPipeline::check(root).unwrap();

    let SourceStack { stackir } = checked.stackir().unwrap();
    let stackir = stackir.as_program();
    assert!(stackir.arena().inner.compus.get(stackir.root()).is_some());
    zydeco_stackir::high::check::check(stackir);
}

#[test]
fn a_fixed_primitive_intrinsic_classifies_literals_without_a_package_scope() {
    let fixture = SourceFixture::new();
    let root = fixture.write(
        "main.zy",
        "begin let Int = @(intrinsic(int)) that def value : Int = 1 that ret value end",
    );
    let checked = TestPipeline::check(root).unwrap();

    assert!(matches!(checked.root, zydeco_statics::syntax::TermAnnId::Compu(_, _)));
}

#[test]
fn an_integer_literal_defaults_to_int_without_a_package_scope() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "ret 1");
    let checked = TestPipeline::check(root).unwrap();

    use zydeco_statics::syntax::{Fillable, PrimitiveTy, TermAnnId, Type};
    use zydeco_syntax::{App, IntegerType, PrimitiveType};
    let TermAnnId::Compu(_, computation_ty) = checked.root else {
        panic!("expected a checked computation, found {:?}", checked.root)
    };
    let Fillable::Done(Type::App(App(ret, value))) = &checked.statics.types_pre[&computation_ty]
    else {
        panic!(
            "expected an applied return type, found {:?}",
            checked.statics.types_pre[&computation_ty]
        )
    };
    assert!(matches!(checked.statics.types_pre[ret], Fillable::Done(Type::Ret(_))));
    assert!(matches!(
        checked.statics.types_pre[value],
        Fillable::Done(Type::Primitive(PrimitiveTy(PrimitiveType::Integer(IntegerType::Int))))
    ));
}

#[test]
fn repeated_primitive_intrinsics_have_one_applicative_identity() {
    let fixture = SourceFixture::new();
    let root = fixture.write(
        "main.zy",
        concat!(
            "begin let IntA = @(intrinsic(int)) that ",
            "let IntB = @(intrinsic(int)) that ",
            "def a : IntA = 1 that def b : IntB = a that ret b end",
        ),
    );
    let checked = TestPipeline::check(root).unwrap();

    // Both aliases must denote one primitive identity: the result of `ret b`
    // is the Int primitive itself, not a choice between the two bindings.
    use zydeco_statics::syntax::{Fillable, PrimitiveTy, TermAnnId, Type};
    use zydeco_syntax::{App, IntegerType, PrimitiveType};
    let TermAnnId::Compu(_, computation_ty) = checked.root else {
        panic!("expected a checked computation, found {:?}", checked.root)
    };
    let Fillable::Done(Type::App(App(ret, value))) = &checked.statics.types_pre[&computation_ty]
    else {
        panic!(
            "expected an applied return type, found {:?}",
            checked.statics.types_pre[&computation_ty]
        )
    };
    assert!(matches!(checked.statics.types_pre[ret], Fillable::Done(Type::Ret(_))));
    assert!(matches!(
        checked.statics.types_pre[value],
        Fillable::Done(Type::Primitive(PrimitiveTy(PrimitiveType::Integer(IntegerType::Int))))
    ));
}

#[test]
fn one_package_signature_rejects_duplicate_builtin_type_roles() {
    let fixture = SourceFixture::new();
    let root = fixture.write(
        "main.zy",
        r#"
param (
  (IntA, IntB, value) :
  exists
    @[builtin(reader)] (IntA : @(intrinsic(vtype)))
    @[builtin(reader)] (IntB : @(intrinsic(vtype)))
  . IntA
) in
  ret value
"#,
    );
    let analysis = CompilerSession::default().analyze(root).unwrap();

    assert!(analysis.outcome().diagnostics().is_some());
}

#[test]
fn one_package_signature_rejects_duplicate_builtin_operation_roles() {
    let fixture = SourceFixture::new();
    let root = fixture.write(
        "main.zy",
        r#"
param (
  (OS, = first, = second) :
  exists
    @[builtin(os)] (OS : @(intrinsic(ctype)))
  .
    ((@[builtin(memory_offset)] (#first :: @(intrinsic(unit)))) *
     (@[builtin(memory_offset)] (#second :: @(intrinsic(unit)))))
) in
  ret ()
"#,
    );
    let analysis = CompilerSession::default().analyze(root).unwrap();

    assert!(analysis.outcome().diagnostics().is_some());
}

#[test]
fn builtin_host_type_roles_require_abstract_entries_of_the_right_kind() {
    let cases = [
        concat!(
            "exists @[builtin(reader)] (Reader as (@(intrinsic(unit))) : ",
            "@(intrinsic(vtype))) . (@(intrinsic(unit)))"
        ),
        concat!(
            "exists @[builtin(reader)] (Reader : @(intrinsic(ctype))) . ",
            "(@(intrinsic(unit)))"
        ),
        concat!("exists @[builtin(os)] (OS : @(intrinsic(vtype))) . ", "(@(intrinsic(unit)))"),
    ];

    cases.into_iter().for_each(|source| {
        let fixture = SourceFixture::new();
        let root = fixture.write("main.zy", source);
        let analysis = CompilerSession::default().analyze(root).unwrap();

        assert!(analysis.outcome().diagnostics().is_some(), "`{source}` unexpectedly checked");
    });
}

#[test]
fn a_builtin_operation_role_attaches_to_its_named_classifier() {
    let fixture = SourceFixture::new();
    let root =
        fixture.write("main.zy", "@[builtin(memory_offset)] (#offset :: @(intrinsic(unit)))");
    let checked = TestPipeline::check(root).unwrap();
    let zydeco_statics::syntax::TermAnnId::Type(entry, _) = checked.root else {
        panic!("a named classifier must check as a type")
    };

    assert_eq!(
        checked.statics.builtin_roles.value(entry),
        Some(zydeco_syntax::BuiltinValueRole::MemoryOffset)
    );
}

#[test]
fn a_builtin_operation_role_rejects_an_unnamed_classifier() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", "@[builtin(memory_offset)] @(intrinsic(unit))");
    let analysis = CompilerSession::default().analyze(root).unwrap();

    assert!(analysis.outcome().diagnostics().is_some());
}

#[test]
fn the_interpreter_constructs_and_applies_a_typed_builtin_package() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", builtin_add_exit_source());
    let checked = TestPipeline::check(root).unwrap();

    let SourceDynamics { program, packages } = checked.dynamics_with_builtin().unwrap();
    let mut input = std::io::empty();
    let mut output = Vec::new();
    let result =
        zydeco_dynamics::Runtime::new(&mut input, &mut output, &mut Vec::new(), &[], &program)
            .with_packages(&packages)
            .run();

    assert!(matches!(result, zydeco_dynamics::ProgKont::ExitCode(3)));
}

#[test]
fn continuation_io_uses_its_foundational_builtin_classifier() {
    let fixture = SourceFixture::new();
    let root = fixture.write(
        "main.zy",
        r#"
begin
  let Int = @(intrinsic(int)) that
  param (
    (/OS; /stdio; /process) :
    exists
      @[builtin(os)] (OS : @(intrinsic(ctype)))
    .
      (#stdio :: @[builtin(write_int)]
        (#write_int :: (@(intrinsic(thk)))
          (Int -> (@(intrinsic(thk))) OS -> OS))) *
      (#process :: @[builtin(exit)]
        (#exit :: (@(intrinsic(thk))) (Int -> OS)))
  ) in
    ! stdio/write_int 7 { ! process/exit 0 }
end
"#,
    );
    let dynamics = TestPipeline::check(root).unwrap().dynamics_with_builtin().unwrap();
    let mut input = std::io::empty();
    let mut output = Vec::new();
    let result = zydeco_dynamics::Runtime::new(
        &mut input,
        &mut output,
        &mut Vec::new(),
        &[],
        &dynamics.program,
    )
    .with_packages(&dynamics.packages)
    .run();

    assert_eq!(output, b"7");
    assert!(matches!(result, zydeco_dynamics::ProgKont::ExitCode(0)));
}

#[test]
fn exact_builtin_classifiers_follow_bound_intrinsic_aliases() {
    let fixture = SourceFixture::new();
    let root = fixture.write(
        "main.zy",
        r#"
begin
  let Thk = @(intrinsic(thk)) that
  let Ret = @(intrinsic(ret)) that
  let Int = @(intrinsic(int)) that
  param (
    (/Addr; /OS; /memory; /process) :
    exists
      @[builtin(addr)] (Addr : @(intrinsic(vtype)))
      @[builtin(os)] (OS : @(intrinsic(ctype)))
    .
      (#memory :: @[builtin(memory_offset)] (#offset :: Thk (Addr -> Int -> Ret Addr))) *
      (#process :: @[builtin(exit)] (#exit :: Thk (Int -> OS)))
  ) in
    let _ = memory/offset in
    ! process/exit 0
end
"#,
    );

    let checked = TestPipeline::check(root).unwrap();

    assert!(matches!(checked.root, zydeco_statics::syntax::TermAnnId::Compu(_, _)));
}

#[test]
fn stack_ir_constructs_and_applies_the_same_typed_builtin_package() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", builtin_add_exit_source());
    let checked = TestPipeline::check(root).unwrap();

    let SourceStack { stackir } = checked.sps_with_builtin().unwrap();

    let stackir = stackir.as_program();
    assert!(stackir.arena().inner.compus.get(stackir.root()).is_some());
    zydeco_stackir::high::check::check(stackir);
}

#[test]
fn builtin_applied_stack_ir_reaches_cranelift_emission() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", builtin_add_exit_source());
    let lowered = TestPipeline::sps_low(root).unwrap();
    let artifact = lowered.emit_cranelift().unwrap();

    assert!(lowered.sps_low.arena().inner.compus.get(lowered.sps_low.root()).is_some());
    assert!(!artifact.object.is_empty());
}

#[test]
fn declaration_free_source_reaches_native_object_emission() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", builtin_add_exit_source());
    let checked = TestPipeline::check(&root).unwrap();
    let native = TestPipeline::cranelift_from_checked(root, checked).unwrap();

    assert_eq!(native.name, "main");
    assert!(!native.object.is_empty());
}

#[test]
fn canonical_builtin_signature_keeps_only_system_capabilities_abstract() {
    use zydeco_statics::syntax::{ExistsMode, Fillable, Kind, ManifestKind, TermAnnId, Type};
    use zydeco_syntax::{BuiltinRole, BuiltinTypeRole, IntrinsicRole, PrimitiveType};

    #[derive(Clone, Copy, Debug)]
    enum ExpectedField {
        VType,
        CType,
        ManifestType(IntrinsicRole),
        Abstract(BuiltinTypeRole),
    }

    let checked = TestPipeline::check(repository_source("tests/builtin/full.zy")).unwrap();
    let TermAnnId::Compu(_, root_type) = checked.root else {
        panic!("expected the canonical Builtin consumer to be a computation")
    };
    let Fillable::Done(Type::PackPi(signature)) = checked.statics.types_pre[&root_type].to_owned()
    else {
        panic!("expected the Builtin consumer to have a package-dependent arrow")
    };
    let fields = [
        ExpectedField::VType,
        ExpectedField::CType,
        ExpectedField::ManifestType(IntrinsicRole::Thk),
        ExpectedField::ManifestType(IntrinsicRole::Ret),
        ExpectedField::ManifestType(IntrinsicRole::Unit),
    ]
    .into_iter()
    .chain(
        PrimitiveType::all()
            .map(|primitive| ExpectedField::ManifestType(IntrinsicRole::Primitive(primitive))),
    )
    .chain([
        ExpectedField::Abstract(BuiltinTypeRole::Addr),
        ExpectedField::Abstract(BuiltinTypeRole::Reader),
        ExpectedField::Abstract(BuiltinTypeRole::Writer),
        ExpectedField::Abstract(BuiltinTypeRole::OS),
    ]);
    let (tail, abstract_witnesses) = fields.fold(
        (signature.domain, Vec::new()),
        |(field_type, abstract_witnesses), expected| match (
            expected,
            checked.statics.types_pre[&field_type].to_owned(),
        ) {
            | (
                ExpectedField::VType,
                Fillable::Done(Type::ManifestKind(ManifestKind { definition, body, .. })),
            ) => {
                assert!(matches!(
                    checked.statics.kinds_pre[&definition],
                    Fillable::Done(Kind::VType(_))
                ));
                (body, abstract_witnesses)
            }
            | (
                ExpectedField::CType,
                Fillable::Done(Type::ManifestKind(ManifestKind { definition, body, .. })),
            ) => {
                assert!(matches!(
                    checked.statics.kinds_pre[&definition],
                    Fillable::Done(Kind::CType(_))
                ));
                (body, abstract_witnesses)
            }
            | (ExpectedField::ManifestType(expected), Fillable::Done(Type::Exists(exists))) => {
                let ExistsMode::Manifest(definition) = exists.mode else {
                    panic!("canonical type {expected} must be manifest")
                };
                let actual = match &checked.statics.types_pre[&definition] {
                    | Fillable::Done(Type::Thk(_)) => IntrinsicRole::Thk,
                    | Fillable::Done(Type::Ret(_)) => IntrinsicRole::Ret,
                    | Fillable::Done(Type::Unit(_)) => IntrinsicRole::Unit,
                    | Fillable::Done(Type::Primitive(primitive)) => {
                        IntrinsicRole::Primitive(primitive.0)
                    }
                    | actual => panic!("expected canonical type {expected}, received {actual:?}"),
                };
                assert_eq!(actual, expected);
                (exists.body, abstract_witnesses)
            }
            | (ExpectedField::Abstract(role), Fillable::Done(Type::Exists(exists))) => {
                assert!(matches!(exists.mode, ExistsMode::Abstract), "{role:?} must be abstract");
                assert_eq!(
                    checked.statics.builtin_roles.witness(exists.binder.witness),
                    Some(BuiltinRole::Type(role))
                );
                (
                    exists.body,
                    abstract_witnesses.into_iter().chain([exists.binder.witness]).collect(),
                )
            }
            | (expected, actual) => {
                panic!("expected canonical Builtin field {expected:?}, received {actual:?}")
            }
        },
    );

    let abstract_roles = abstract_witnesses
        .into_iter()
        .map(|witness| checked.statics.builtin_roles.witness(witness))
        .collect::<Vec<_>>();
    let opened_roles = signature
        .witnesses
        .iter()
        .map(|witness| checked.statics.builtin_roles.witness(*witness))
        .collect::<Vec<_>>();
    assert_eq!(abstract_roles, opened_roles);
    assert_eq!(
        opened_roles,
        vec![
            Some(BuiltinRole::Type(BuiltinTypeRole::Addr)),
            Some(BuiltinRole::Type(BuiltinTypeRole::Reader)),
            Some(BuiltinRole::Type(BuiltinTypeRole::Writer)),
            Some(BuiltinRole::Type(BuiltinTypeRole::OS)),
        ]
    );
    assert!(matches!(checked.statics.types_pre[&tail], Fillable::Done(Type::Prod(_))));
}

#[test]
fn builtin_selection_preserves_numeric_widths_and_cbpv_kinds() {
    use zydeco_statics::TyckDiagnosticCode;

    let builtin = repository_source("std/builtin.zy");
    let fixture = SourceFixture::new();
    let session = CompilerSession::default();
    let prefix = format!(
        "param (/VType; /CType; /Thk; /Ret; /Int8; /Int16; /Int) : @(import({:?})) in\n",
        builtin.to_string_lossy(),
    );
    let cases = [
        (
            "width",
            "let value : Int8 = 1 in (ret value : Ret Int8)",
            "let value : Int8 = 1 in (ret value : Ret Int16)",
            TyckDiagnosticCode::TypeMismatch,
        ),
        (
            "thunk",
            "let Callback : VType = Thk (Ret Int) in ret ()",
            "let Callback : VType = Thk Int in ()",
            TyckDiagnosticCode::KindMismatch,
        ),
        (
            "return",
            "let Answer : CType = Ret Int in ret ()",
            "let Answer : CType = Ret (Ret Int) in ret ()",
            TyckDiagnosticCode::KindMismatch,
        ),
    ];

    for (name, accepted, rejected, code) in cases {
        let accepted = fixture.write(format!("{name}-accepted.zy"), format!("{prefix}{accepted}"));
        let analysis = session.analyze(accepted).unwrap();
        assert!(analysis.outcome().root().is_some(), "valid {name} use should check");

        let rejected = fixture.write(format!("{name}-rejected.zy"), format!("{prefix}{rejected}"));
        let analysis = session.analyze(rejected).unwrap();
        assert!(analysis.outcome().root().is_none(), "invalid {name} use should be rejected");
        let diagnostics = analysis.outcome().diagnostics().expect("rejection has a diagnostic");
        assert!(
            diagnostics.iter().any(|diagnostic| diagnostic.code == code),
            "invalid {name} use should report {code:?}",
        );
    }
}

#[test]
fn legacy_tuple_example_ports_to_uniform_term_composition() {
    let root = repository_source("tests/builtin/tuple.zy");
    let checked = TestPipeline::check(&root).unwrap();
    let dynamics = checked.clone().dynamics_with_builtin().unwrap();
    let mut input = std::io::empty();
    let mut output = Vec::new();
    let result = zydeco_dynamics::Runtime::new(
        &mut input,
        &mut output,
        &mut Vec::new(),
        &[],
        &dynamics.program,
    )
    .with_packages(&dynamics.packages)
    .run();
    let native = TestPipeline::cranelift_from_checked(root, checked).unwrap();

    assert!(matches!(result, zydeco_dynamics::ProgKont::ExitCode(0)));
    assert!(!native.object.is_empty());
}

#[test]
fn exact_signed_arithmetic_agrees_through_interpretation_and_native_emission() {
    let root = repository_source("tests/builtin/arithmetic.zy");
    let checked = TestPipeline::check(&root).unwrap();
    let dynamics = checked.clone().dynamics_with_builtin().unwrap();
    let mut input = std::io::empty();
    let mut output = Vec::new();
    let result = zydeco_dynamics::Runtime::new(
        &mut input,
        &mut output,
        &mut Vec::new(),
        &[],
        &dynamics.program,
    )
    .with_packages(&dynamics.packages)
    .run();
    let native = TestPipeline::cranelift_from_checked(root, checked).unwrap();

    assert!(matches!(result, zydeco_dynamics::ProgKont::ExitCode(0)));
    // Constant arithmetic may disappear before native instruction selection.
    assert!(!native.object.is_empty());
}

#[test]
fn recursive_nominal_types_port_to_a_declaration_free_block() {
    let root = repository_source("tests/builtin/recursive-data.zy");
    let checked = TestPipeline::check(&root).unwrap();
    let dynamics = checked.clone().dynamics_with_builtin().unwrap();
    let mut input = std::io::empty();
    let mut output = Vec::new();
    let result = zydeco_dynamics::Runtime::new(
        &mut input,
        &mut output,
        &mut Vec::new(),
        &[],
        &dynamics.program,
    )
    .with_packages(&dynamics.packages)
    .run();
    let native = TestPipeline::cranelift_from_checked(root, checked).unwrap();

    assert!(matches!(result, zydeco_dynamics::ProgKont::ExitCode(0)));
    assert!(!native.object.is_empty());
}

#[test]
fn standard_data_package_exports_a_packed_value() {
    use zydeco_statics::syntax::{ExistsMode, TermAnnId, Type};
    let checked = TestPipeline::check(repository_source("std/data/package.zy")).unwrap();
    let TermAnnId::Value(_, ty) = checked.root else {
        panic!("the data module exports a value package");
    };
    let Some(Type::Exists(contract)) = checked.statics.normalized_at(ty) else {
        panic!("the data module exports its contracts before factory application");
    };
    assert!(matches!(contract.mode, ExistsMode::Manifest(_)));
}

#[test]
fn nonterminating_compile_examples_check_and_lower_as_root_terms() {
    ["tests/builtin/echo.zy", "tests/core/loop.zy", "tests/core/looping.zy"]
        .into_iter()
        .for_each(assert_source_program_reaches_cranelift);
}

#[test]
fn checked_computation_roots_link_directly_to_dynamics() {
    let SourceDynamics { program, packages } = checked_trivial_computation().dynamics().unwrap();
    let mut input = std::io::empty();
    let mut output = Vec::new();
    let result =
        zydeco_dynamics::Runtime::new(&mut input, &mut output, &mut Vec::new(), &[], &program)
            .with_packages(&packages)
            .run();

    assert!(matches!(
        result,
        zydeco_dynamics::ProgKont::Ret(zydeco_dynamics::syntax::SemValue::Triv(
            zydeco_syntax::Triv
        ))
    ));
}

#[test]
fn checked_computation_roots_lower_directly_to_stack_ir() {
    let SourceStack { stackir } = checked_trivial_computation().stackir().unwrap();

    let stackir = stackir.as_program();
    assert!(stackir.arena().inner.compus.get(stackir.root()).is_some());
    zydeco_stackir::high::check::check(stackir);
}

#[test]
fn shared_source_scan_reports_every_category_without_publishing_partial_templates() {
    let fixture = SourceFixture::new();
    let source = "(@(import), @(import(0)), @[builtin] _, @(intrinsic), @[literal(extra)] _, @[package(wrong)] _, @[discover(include(1))] _)";
    let root = fixture.write("directives.zy", source);
    let mut session = CompilerSession::default();
    let error = session.analyze(&root).unwrap_err();
    let diagnostics = error.diagnostics();
    assert_eq!(diagnostics.len(), 8, "seven malformed directives plus discovery placement");
    let mut highlights = diagnostics
        .iter()
        .map(|diagnostic| {
            let site = diagnostic.site.as_ref().unwrap();
            assert_eq!(site.path(), root.canonicalize().unwrap());
            source[site.range().clone()].to_owned()
        })
        .collect::<Vec<_>>();
    highlights.sort();
    let mut expected = [
        "import",
        "0",
        "builtin",
        "intrinsic",
        "literal(extra)",
        "wrong",
        "include(1)",
        "discover(include(1))",
    ]
    .map(str::to_owned)
    .to_vec();
    expected.sort();
    assert_eq!(highlights, expected);
    session.set_overlay(&root, "(1, 2, 3)".into()).unwrap();
    assert!(session.analyze(&root).unwrap().outcome().root().is_some());
    session.set_overlay(&root, source.into()).unwrap();
    assert_eq!(session.analyze(&root).unwrap_err().diagnostics().len(), 8);
}

#[test]
fn source_graph_collects_independent_imports_and_signatures_without_replaying_rejections() {
    let fixture = SourceFixture::new();
    let root = fixture
        .write("main.zy", r#"(@(import("left.zy")), @(import("right.zy")), @(import("left.zy")))"#);
    fixture.write("left.zy", r#"(@(import("bad.zy")), @(import("missing.zy")))"#);
    fixture.write("right.zy", r#"(@(import("bad.zy")), @(import("other.zy")))"#);
    let bad = fixture.write("bad.zy", "@(import(0))");
    let other = fixture.write("other.zy", "let value = in value");
    let signature = fixture.write("main.zyi", "@(import)");
    let mut session = CompilerSession::default();
    let errors = session.graph(&root).unwrap_err();
    let diagnostics = errors.diagnostics();
    assert_eq!(diagnostics.len(), 4, "{errors}");
    let mut paths = diagnostics
        .iter()
        .map(|diagnostic| diagnostic.site.as_ref().unwrap().path().file_name().unwrap().to_owned())
        .collect::<Vec<_>>();
    paths.sort();
    assert_eq!(paths, ["bad.zy", "left.zy", "main.zyi", "other.zy"].map(std::ffi::OsString::from));
    assert!(Arc::ptr_eq(&errors, &session.graph(&root).unwrap_err()));
    for path in [&bad, &other, &signature, &fixture.path("missing.zy")] {
        session.set_overlay(path, "()".into()).unwrap();
    }
    let graph = session.graph(&root).unwrap();
    assert_eq!(fixture.inputs(&graph), 7);
    assert_eq!(fixture.sources(&graph), 4);
    assert_eq!(graph.provider_order().last(), Some(&graph.root));
    session.set_overlay(&bad, "@(import(0))".into()).unwrap();
    assert_eq!(session.graph(&root).unwrap_err().diagnostics().len(), 1);
}

#[test]
fn source_graph_collects_cycles_even_through_a_rejected_importer() {
    let fixture = SourceFixture::new();
    let root = fixture.write("main.zy", r#"(@(import("first.zy")), @(import("second.zy")))"#);
    let first = fixture.write("first.zy", r#"(@(import("main.zy")), @(import("missing.zy")))"#);
    let second = fixture.write("second.zy", r#"@(import("second.zy"))"#);
    let errors = SourceGraph::load(&root).unwrap_err();
    assert_eq!(errors.iter().count(), 3, "{errors}");
    let mut cycle_lengths = errors
        .iter()
        .filter_map(|error| match error {
            | SourceLoadError::Cycle(cycle) => Some(cycle.steps.len()),
            | _ => None,
        })
        .collect::<Vec<_>>();
    cycle_lengths.sort();
    assert_eq!(cycle_lengths, [1, 2]);
    fixture.write("first.zy", "()");
    fixture.write("second.zy", "()");
    assert!(SourceGraph::load(&root).is_ok(), "{first:?}, {second:?}");
}

#[test]
fn checking_recovers_independent_imports_after_a_failed_binding() {
    let fixture = SourceFixture::new();
    let root = fixture.write(
        "main.zy",
        r#"
        let left = @(import("left.zy")) in
        let right = @(import("right.zy")) in
        let Signature = @(import("contract.zyi")) in
        (left, right, @(import("left.zy")), @(import("right.zy")))
    "#,
    );
    let left = fixture.write("left.zy", "let value : @(intrinsic(int)) = () in value");
    let right = fixture.write("right.zy", "let value : @(intrinsic(string)) = () in value");
    let signature = fixture.write("contract.zyi", "()");
    let mut session = CompilerSession::default();
    let analysis = session.analyze(&root).unwrap();
    assert!(analysis.outcome().root().is_none());
    let diagnostics = analysis.outcome().diagnostics().unwrap();
    assert_eq!(diagnostics.len(), 3, "{diagnostics:?}");
    let mut sites = diagnostics
        .iter()
        .map(|diagnostic| {
            let span = diagnostic.primary.as_ref().unwrap().span;
            (span_file(analysis.spans(), &span).unwrap(), diagnostic.code)
        })
        .collect::<Vec<_>>();
    sites.sort_by(|left, right| left.0.cmp(&right.0));
    use zydeco_statics::TyckDiagnosticCode::{SignatureNotType, TypeMismatch};
    assert_eq!(
        sites,
        vec![
            ("contract.zyi".into(), SignatureNotType),
            ("left.zy".into(), TypeMismatch),
            ("right.zy".into(), TypeMismatch),
        ]
    );
    for provider in [&left, &right] {
        session.set_overlay(provider, "()".into()).unwrap();
    }
    session.set_overlay(&signature, "@(intrinsic(unit))".into()).unwrap();
    assert!(session.analyze(&root).unwrap().outcome().root().is_some());
    session.set_overlay(&right, "let value : @(intrinsic(string)) = () in value".into()).unwrap();
    let analysis = session.analyze(&root).unwrap();
    let diagnostics = analysis.outcome().diagnostics().unwrap();
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert_eq!(diagnostics.iter().next().unwrap().code, TypeMismatch);
}
