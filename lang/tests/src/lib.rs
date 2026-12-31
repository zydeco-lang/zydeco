pub mod evaluation;
pub mod invariants;
mod template;

pub mod utils {
    pub use crate::template::{SourceTemplate, SourceTemplateError};
    use std::{
        collections::BTreeSet,
        path::{Path, PathBuf},
    };
    use thiserror::Error;
    use walkdir::WalkDir;
    pub use zydeco_cli::ExecutionTarget;
    use zydeco_cli::{
        CommandCompiler, CompileError, DiagnosticRenderer, ExecutionError, ExecutionRunner,
        RepresentationStrategy, SpsFragment, SpsPlan, SpsSelection, TestInteraction,
    };
    use zydeco_session::{AnalysisError, ResolveError};
    use zydeco_statics::{TyckDiagnosticCode, TyckObservation, syntax::TermAnnId};
    use zydeco_syntax::Ugly;

    #[derive(Debug, Error)]
    pub enum CaseError {
        #[error(transparent)]
        Compile(#[from] CompileError),
        #[error(transparent)]
        Execution(#[from] ExecutionError),
        #[error(transparent)]
        Io(#[from] std::io::Error),
    }

    impl CaseError {
        pub fn is_resolve_error(&self) -> bool {
            matches!(self, Self::Compile(CompileError::Analysis(AnalysisError::Resolve { .. })))
        }
    }

    pub struct SourceProgram {
        path: PathBuf,
        arguments: Vec<String>,
        standard_input: Option<String>,
        representation: RepresentationStrategy,
        sps: SpsSelection,
    }

    /// A source fixture whose root is checked without imposing the executable contract.
    pub struct SourceLibrary {
        path: PathBuf,
    }

    impl SourceLibrary {
        pub fn setup(relative: impl Into<PathBuf>) -> Self {
            Self { path: SourceProgram::resolve(relative.into()) }
        }

        pub fn check(self) {
            SourceProgram::with_compiler(|compiler| {
                let analysis = compiler.analyze(&self.path).unwrap_or_else(|error| {
                    panic!("Error checking source {}: {error}", self.path.display())
                });
                let checked = compiler
                    .checked_program(&analysis)
                    .expect("successful analysis must be checked");
                assert!(
                    matches!(checked.root, TermAnnId::Value(_, _)),
                    "Library source {} must export a value",
                    self.path.display()
                );
            });
        }
    }

    impl SourceProgram {
        fn with_compiler<T>(action: impl FnOnce(&mut CommandCompiler) -> T) -> T {
            thread_local! {
                static WORKSPACE_COMPILER: std::cell::RefCell<Option<CommandCompiler>> =
                    const { std::cell::RefCell::new(None) };
            }
            let mut compiler =
                WORKSPACE_COMPILER.with(|cell| cell.borrow_mut().take()).unwrap_or_else(|| {
                    let compiler = CommandCompiler::default();
                    let project = compiler
                        .session()
                        .project(&[Self::resolve("../workspace.zy".into())])
                        .expect("repository project");
                    compiler.with_project(project)
                });
            let result = action(&mut compiler);
            compiler.evict_lru();
            let compiler = compiler
                .with_representation(RepresentationStrategy::default())
                .with_sps_fragment(SpsFragment::default())
                .with_sps_passes(SpsPlan::default());
            WORKSPACE_COMPILER.with(|cell| *cell.borrow_mut() = Some(compiler));
            result
        }

        pub fn setup(relative: impl Into<PathBuf>) -> Self {
            let path = Self::resolve(relative.into());
            Self {
                path,
                arguments: Vec::new(),
                standard_input: None,
                representation: RepresentationStrategy::default(),
                sps: SpsSelection::default(),
            }
        }

        fn resolve(relative: PathBuf) -> PathBuf {
            PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                .join("../../lib")
                .join(&relative)
                .canonicalize()
                .unwrap_or_else(|error| {
                    panic!("Error locating source {}: {error}", relative.display())
                })
        }

        pub fn with_args(mut self, arguments: impl IntoIterator<Item = impl Into<String>>) -> Self {
            self.arguments = arguments.into_iter().map(Into::into).collect();
            self
        }

        /// Feed the program this standard input instead of immediate EOF.
        pub fn with_stdin(mut self, input: impl Into<String>) -> Self {
            self.standard_input = Some(input.into());
            self
        }

        /// Select the representation policy for compiled execution.
        pub fn with_representation(mut self, strategy: RepresentationStrategy) -> Self {
            self.representation = strategy;
            self
        }

        /// Select where SPS lowering names the current stack for compiled execution.
        pub fn with_sps_fragment(mut self, fragment: SpsFragment) -> Self {
            self.sps.fragment = fragment;
            self
        }

        /// Select the optional SPS passes for compiled execution.
        pub fn with_sps_passes(mut self, plan: SpsPlan) -> Self {
            self.sps.plan = plan;
            self
        }

        /// Run the program, requiring a zero exit status.
        pub fn test(self, backend: ExecutionTarget) {
            self.assert_interactions([backend], None);
        }

        /// Run the program across all standard backends in one shared compilation pass.
        pub fn test_all(self) {
            self.assert_interactions(
                [ExecutionTarget::Interpreter, ExecutionTarget::Exe, ExecutionTarget::WasmSps],
                None,
            );
        }

        /// Evaluate SPS and SPSLow, requiring the behavior of the reference interpreter.
        pub fn test_stack_ir(self) {
            Self::with_compiler(|compiler| {
                let program = compiler.executable(&self.path).unwrap();
                let reference = crate::evaluation::Evaluation::core(&program);
                for plan in [SpsPlan::None, SpsPlan::Default] {
                    let selection = SpsSelection { plan, ..self.sps.clone() };
                    reference.assert_preserved(&program, &selection);
                }
            });
        }

        /// Run the program across the requested backends in one shared compilation pass.
        pub fn test_backends(self, backends: impl IntoIterator<Item = ExecutionTarget>) {
            self.assert_interactions(backends, None);
        }

        /// Run the program, asserting the exact output and exit status.
        pub fn test_io(self, backend: ExecutionTarget, expected_output: &str, expected_code: i32) {
            self.assert_interactions([backend], Some((expected_output, expected_code)));
        }

        /// Run the program across all standard backends in one shared compilation pass,
        /// asserting the exact output and exit status.
        pub fn test_io_all(self, expected_output: &str, expected_code: i32) {
            self.assert_interactions(
                [ExecutionTarget::Interpreter, ExecutionTarget::Exe, ExecutionTarget::WasmSps],
                Some((expected_output, expected_code)),
            );
        }

        fn assert_interactions(
            self, backends: impl IntoIterator<Item = ExecutionTarget>,
            expected: Option<(&str, i32)>,
        ) {
            let fixture = self.path.display().to_string();
            let backends = backends.into_iter().collect::<Vec<_>>();
            let runs = self
                .run_backends(backends)
                .unwrap_or_else(|error| panic!("Error preparing source {fixture}: {error}"));
            for (backend, result) in runs {
                let run = result.unwrap_or_else(|error| {
                    panic!("Error running source {fixture} with {backend:?}: {error}")
                });
                match expected {
                    | None => assert_eq!(
                        run.code, 0,
                        "source {fixture} with {backend:?} exited with {}:\nstdout:\n{}\nstderr:\n{}",
                        run.code, run.output, run.stderr
                    ),
                    | Some((expected_output, expected_code)) => assert_eq!(
                        (&*run.output, run.code),
                        (expected_output, expected_code),
                        "source {fixture} with {backend:?} interacted unexpectedly:\nstderr:\n{}",
                        run.stderr
                    ),
                }
            }
        }

        fn run_backends(
            &self, backends: Vec<ExecutionTarget>,
        ) -> Result<Vec<(ExecutionTarget, Result<TestInteraction, CaseError>)>, CaseError> {
            let SpsSelection { fragment, plan } = self.sps.clone();
            Self::with_compiler(|compiler| {
                *compiler = std::mem::take(compiler)
                    .with_representation(self.representation)
                    .with_sps_fragment(fragment)
                    .with_sps_passes(plan);
                let executable = compiler.executable(&self.path)?;
                let runner = ExecutionRunner::new(
                    compiler,
                    backends,
                    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../runtime"),
                )?;
                let runs = runner.prepare(executable)?;
                Ok(runs
                    .into_iter()
                    .map(|prepared| {
                        let target = prepared.target;
                        let interaction = prepared
                            .test(&self.arguments, self.standard_input.as_deref().unwrap_or(""))
                            .map_err(CaseError::from);
                        (target, interaction)
                    })
                    .collect())
            })
        }
    }

    /// The standard-library basis a case source is wrapped with.
    #[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
    pub enum SourceCasePrelude {
        #[default]
        Core,
        Monadic,
    }

    /// A path written into zydeco source as a string literal.
    ///
    /// A namespace rather than a value: there is one operation and it has no
    /// state.
    pub struct SourceLiteral;

    impl SourceLiteral {
        /// Escape a path so it can be interpolated into a zydeco string
        /// literal.
        ///
        /// A prelude names library files inside `@(import("…"))`, and the
        /// lexer reads a backslash there as the start of an escape sequence.
        /// An absolute Windows path therefore failed to lex before any case
        /// ran, and **every** test whose prelude names a path this way failed
        /// on such a host — which is how a case asserting the opposite of its
        /// neighbour survived two commits unnoticed.
        ///
        /// This is not a Windows workaround: a POSIX path may legally contain
        /// a backslash or a double quote, so an unescaped path is wrong
        /// everywhere and merely harmless on most hosts.
        ///
        /// Backslashes are escaped before quotes, so that the backslash this
        /// introduces in front of a quote is not doubled in turn.
        pub fn escape(path: &std::path::Path) -> String {
            path.display().to_string().replace('\\', "\\\\").replace('"', "\\\"")
        }
    }

    /// Call-by-value blocks in case sources.
    ///
    /// A namespace rather than a value, as [`SourceLiteral`] is.
    pub struct CbvBlock;

    impl CbvBlock {
        /// The source built-ins, bound inside a block.
        ///
        /// A block is closed over types and kinds as it is over terms, so
        /// `Int` and `VType` named outside it are not the block's to name: an
        /// outside type enters by type abstraction, and a built-in one is
        /// written with its intrinsic. A case that opens its blocks with these
        /// bindings reads as though the built-ins were the source language's
        /// own names.
        pub const BUILTINS: &str = "let VType = @(intrinsic(vtype)) that
  let CType = @(intrinsic(ctype)) that
  let Int : VType = @(intrinsic(int)) that
  let Int64 : VType = @(intrinsic(i64)) that
  let Unit : VType = @(intrinsic(unit)) that
  let String : VType = @(intrinsic(string)) that
  ";

        /// `source` with every block in it, written `@[cbv] (…)`, opening
        /// with [`Self::BUILTINS`].
        pub fn closed(source: &str) -> String {
            source.replace("@[cbv] (", &format!("@[cbv] ({}", Self::BUILTINS))
        }
    }

    /// A temporary root-source fixture with explicit core and host dependencies.
    pub struct SourceCase;

    impl SourceCase {
        fn with_compiler<T>(action: impl FnOnce(&CommandCompiler) -> T) -> T {
            thread_local! {
                static CASE_COMPILER: std::cell::RefCell<Option<CommandCompiler>> =
                    const { std::cell::RefCell::new(None) };
            }
            let mut compiler =
                CASE_COMPILER.with(|cell| cell.borrow_mut().take()).unwrap_or_default();
            let result = action(&compiler);
            compiler.evict_lru();
            CASE_COMPILER.with(|cell| *cell.borrow_mut() = Some(compiler));
            result
        }

        pub fn check(source: &str) -> Result<(), CaseError> {
            Self::with_source(SourceCasePrelude::Core, source, |path| {
                Self::with_compiler(|compiler| {
                    compiler.analyze(path).map(|_| ()).map_err(CaseError::Compile)
                })
            })
        }

        /// Check a source and assert the invariants of its finished arena.
        pub fn check_invariants(source: &str) -> Result<(), CaseError> {
            let (statics, root) = Self::checked_arena(source)?;
            let violations =
                crate::invariants::ArenaInvariants { statics: &statics }.violations(root);
            assert!(violations.is_empty(), "a successful check left {violations:?}");
            Ok(())
        }

        /// The cloned finished arena of a checked source, with its root annotation.
        ///
        /// Mutation tests corrupt the clone and check its invariants directly.
        pub fn checked_arena(
            source: &str,
        ) -> Result<
            (zydeco_statics::arena::StaticsArena, zydeco_statics::syntax::TermAnnId),
            CaseError,
        > {
            Self::with_source(SourceCasePrelude::Core, source, |path| {
                Self::with_compiler(|compiler| {
                    let analysis = compiler.analyze(path).map_err(CaseError::Compile)?;
                    let checked = compiler
                        .checked_program(&analysis)
                        .expect("successful analysis must be checked");
                    Ok(((*checked.statics).clone(), checked.root))
                })
            })
        }

        /// What each `@[debug]` annotation in a checked source observed, in order:
        /// the observed term and its classifier, on one line each.
        pub fn debug_observations(source: &str) -> Result<Vec<String>, CaseError> {
            Self::with_source(SourceCasePrelude::Core, source, |path| {
                Self::with_compiler(|compiler| {
                    let analysis = compiler.analyze(path).map_err(CaseError::Compile)?;
                    let checked = compiler
                        .checked_program(&analysis)
                        .expect("successful analysis must be checked");
                    let formatter =
                        zydeco_statics::fmt::Formatter::new(analysis.scoped(), &checked.statics);
                    Ok(analysis
                        .observations()
                        .iter()
                        .filter_map(|observation| match observation {
                            | TyckObservation::Debug {
                                result: TermAnnId::Compu(term, ty), ..
                            } => {
                                Some(format!("{} : {}", term.ugly(&formatter), ty.ugly(&formatter)))
                            }
                            | TyckObservation::Debug {
                                result: TermAnnId::Value(term, ty), ..
                            } => {
                                Some(format!("{} : {}", term.ugly(&formatter), ty.ugly(&formatter)))
                            }
                            | _ => None,
                        })
                        .collect())
                })
            })
        }

        /// The checked body a source records for each type definition named
        /// `name`, as the editor's definition query reads it.
        pub fn type_definition_bodies(source: &str, name: &str) -> Result<Vec<String>, CaseError> {
            Self::with_source(SourceCasePrelude::Core, source, |path| {
                Self::with_compiler(|compiler| {
                    let analysis = compiler.analyze(path).map_err(CaseError::Compile)?;
                    let checked = compiler
                        .checked_program(&analysis)
                        .expect("successful analysis must be checked");
                    let formatter =
                        zydeco_statics::fmt::Formatter::new(analysis.scoped(), &checked.statics);
                    Ok(analysis
                        .statics()
                        .type_definitions
                        .iter()
                        .filter(|(def, _)| analysis.scoped().defs[*def].as_str() == name)
                        .map(|(_, body)| body.ugly(&formatter))
                        .collect())
                })
            })
        }

        /// The source terms whose node is printed with one of the `shapes`
        /// prefixes, such as `"Pi("`, and which carry no recorded annotation:
        /// the source facts an editor reads, missing.
        pub fn unannotated_terms(source: &str, shapes: &[&str]) -> Result<Vec<String>, CaseError> {
            Self::with_source(SourceCasePrelude::Core, source, |path| {
                Self::with_compiler(|compiler| {
                    let analysis = compiler.analyze(path).map_err(CaseError::Compile)?;
                    Ok(analysis
                        .scoped()
                        .terms
                        .iter()
                        .map(|(id, term)| (id, format!("{term:?}")))
                        .filter(|(id, shape)| {
                            shapes.iter().any(|prefix| shape.starts_with(prefix))
                                && analysis.statics().term_annotation(*id).is_none()
                        })
                        .map(|(_, shape)| shape)
                        .collect())
                })
            })
        }

        /// The annotated source patterns that no checked pattern records as its
        /// source, and the number of definitions named `name` with no recorded
        /// annotation: the pattern facts an editor reads, missing.
        pub fn unrecorded_pattern_facts(
            source: &str, name: &str,
        ) -> Result<(Vec<String>, usize), CaseError> {
            Self::with_source(SourceCasePrelude::Core, source, |path| {
                Self::with_compiler(|compiler| {
                    let analysis = compiler.analyze(path).map_err(CaseError::Compile)?;
                    let checked = compiler
                        .checked_program(&analysis)
                        .expect("successful analysis must be checked");
                    let statics = &checked.statics;
                    let recorded = statics
                        .tpats
                        .iter()
                        .map(|(typed, _)| statics.pats.source(&typed.into()))
                        .chain(
                            statics
                                .kpats
                                .iter()
                                .map(|(typed, _)| statics.pats.source(&typed.into())),
                        )
                        .chain(
                            statics
                                .vpats
                                .iter()
                                .map(|(typed, _)| statics.pats.source(&typed.into())),
                        )
                        .flatten()
                        .collect::<std::collections::HashSet<_>>();
                    let patterns = analysis
                        .scoped()
                        .pats
                        .iter()
                        .map(|(id, pattern)| (id, format!("{pattern:?}")))
                        .filter(|(id, shape)| shape.starts_with("Ann(") && !recorded.contains(id))
                        .map(|(_, shape)| shape)
                        .collect();
                    let annotated = analysis
                        .statics()
                        .annotations_var
                        .iter()
                        .map(|(def, _)| *def)
                        .collect::<std::collections::HashSet<_>>();
                    let definitions = analysis
                        .scoped()
                        .defs
                        .iter()
                        .filter(|(def, var)| var.as_str() == name && !annotated.contains(*def))
                        .count();
                    Ok((patterns, definitions))
                })
            })
        }

        pub fn check_value(source: &str) -> Result<(), CaseError> {
            Self::check(&format!("let case_value = ({source}) in ret ()"))
        }

        pub fn check_monadic(source: &str) -> Result<(), CaseError> {
            Self::with_source(SourceCasePrelude::Monadic, source, |path| {
                Self::with_compiler(|compiler| {
                    compiler.analyze(path).map(|_| ()).map_err(CaseError::Compile)
                })
            })
        }

        pub fn check_monadic_value(source: &str) -> Result<(), CaseError> {
            Self::check_monadic(&format!("let case_value = ({source}) in ret ()"))
        }

        pub fn check_with_import(source: &str, imported: &str) -> Result<(), CaseError> {
            let directory = tempfile::tempdir()?;
            std::fs::write(directory.path().join("imported.zy"), imported)?;
            let root = directory.path().join("case.zy");
            std::fs::write(&root, Self::wrap(SourceCasePrelude::Core, source))?;
            Self::with_compiler(|compiler| {
                compiler.analyze(&root).map(|_| ()).map_err(CaseError::Compile)
            })
        }

        pub fn run(source: &str) -> Result<(), CaseError> {
            Self::with_source(SourceCasePrelude::Core, source, |path| {
                Self::with_compiler(|compiler| compiler.test(path, &[]).map_err(CaseError::Compile))
            })
        }

        pub fn run_monadic(source: &str) -> Result<(), CaseError> {
            Self::with_source(SourceCasePrelude::Monadic, source, |path| {
                Self::with_compiler(|compiler| compiler.test(path, &[]).map_err(CaseError::Compile))
            })
        }

        /// Lower an inline source through shared static elimination and the
        /// compiled-backend entry point.
        pub fn lower(source: &str) -> Result<(), CaseError> {
            Self::with_source(SourceCasePrelude::Core, source, |path| {
                Self::with_compiler(|compiler| {
                    compiler.lower(path).map(|_| ()).map_err(CaseError::Compile)
                })
            })
        }

        /// Assert an accepted case, rendering its diagnostic on failure.
        pub fn assert_accepted(result: Result<(), CaseError>) {
            if let Err(CaseError::Compile(error)) = &result {
                DiagnosticRenderer::error(error);
            }
            result
                .unwrap_or_else(|error| panic!("expected the case to be accepted, found: {error}"));
        }

        /// Assert a rejected case carrying `expected` among its diagnostics.
        ///
        /// A rejection is only actionable when the expected code appears on a
        /// diagnostic that points into the source. Companion diagnostics may
        /// elaborate without a span of their own.
        pub fn assert_rejected(result: Result<(), CaseError>, expected: TyckDiagnosticCode) {
            let Err(CaseError::Compile(CompileError::Rejected(analysis))) = &result else {
                panic!("expected a rejection with `{expected}`, found: {result:?}")
            };
            let diagnostics = analysis.outcome().diagnostics().unwrap();
            let found = diagnostics
                .iter()
                .map(|diagnostic| format!("`{}`: {}", diagnostic.code, diagnostic.message))
                .collect::<Vec<_>>()
                .join(", ");
            assert!(
                diagnostics
                    .iter()
                    .any(|diagnostic| diagnostic.code == expected && diagnostic.primary.is_some()),
                "expected `{expected}` with a primary span, found: {found}"
            );
        }

        /// [`Self::assert_rejected`], with a diagnostic of the expected code
        /// whose primary span covers exactly `site` in the source: the
        /// rejection points at what it refuses.
        pub fn assert_rejected_at(
            result: Result<(), CaseError>, expected: TyckDiagnosticCode, site: &str,
        ) {
            let Err(CaseError::Compile(CompileError::Rejected(analysis))) = &result else {
                panic!("expected a rejection with `{expected}`, found: {result:?}")
            };
            let source_map = analysis.spans().source_map().unwrap();
            let sites = analysis
                .outcome()
                .diagnostics()
                .unwrap()
                .iter()
                .filter(|diagnostic| diagnostic.code == expected)
                .filter_map(|diagnostic| diagnostic.primary.as_ref())
                .map(|primary| {
                    let (file, range) = source_map.range(primary.span).unwrap();
                    file.source()[range].to_owned()
                })
                .collect::<Vec<_>>();
            assert!(
                sites.iter().any(|found| found == site),
                "expected `{expected}` at `{site}`, found it at: {sites:?}"
            );
        }

        /// Assert a case rejected during surface lowering/resolution, before checking runs.
        ///
        /// The predicate identifies the expected resolve error variant;
        /// structural rejections from the surface phase have no diagnostic
        /// codes to match on.
        pub fn assert_resolve_error_matching(
            result: Result<(), CaseError>, expected: impl FnMut(&ResolveError) -> bool,
        ) {
            let Err(CaseError::Compile(CompileError::Analysis(AnalysisError::Resolve {
                error,
                ..
            }))) = &result
            else {
                panic!("expected a resolution rejection, found: {result:?}")
            };
            assert!(error.iter().any(expected), "unexpected resolution rejection: {error:?}");
        }

        /// Assert a case that fails during resolution rather than checking.
        pub fn assert_resolve_error(result: Result<(), CaseError>) {
            match &result {
                | Err(error) if error.is_resolve_error() => {}
                | Ok(()) => panic!("expected a resolution error, but the program was accepted"),
                | Err(error) => panic!("expected a resolution error, found: {error:?}"),
            }
        }

        fn with_source<T>(
            prelude: SourceCasePrelude, source: &str,
            action: impl FnOnce(&std::path::Path) -> Result<T, CaseError>,
        ) -> Result<T, CaseError> {
            let directory = tempfile::tempdir()?;
            let path = directory.path().join("case.zy");
            std::fs::write(&path, Self::wrap(prelude, source))?;
            action(&path)
        }

        fn wrap(prelude: SourceCasePrelude, source: &str) -> String {
            let library = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../lib/std");
            let builtin = library.join("builtin.zy").canonicalize().unwrap();
            let memory_builtin = library.join("builtin/memory.zy").canonicalize().unwrap();
            let primitive = library.join("primitive/package.zy").canonicalize().unwrap();
            let monadic = match prelude {
                | SourceCasePrelude::Core => String::new(),
                | SourceCasePrelude::Monadic => {
                    let basis = library.join("effect/monad.zy").canonicalize().unwrap();
                    format!(
                        concat!("let monadic_basis = @(import(\"{}\")) in\n",),
                        SourceLiteral::escape(&basis)
                    )
                }
            };
            let open_monadic = match prelude {
                | SourceCasePrelude::Core => String::new(),
                | SourceCasePrelude::Monadic => {
                    concat!("let (/Monad; /Algebra) =\n", "  monadic_basis in\n",).to_string()
                }
            };

            format!(
                r#"let Builtin = @(import("{builtin}")) in
let MemoryBuiltin = @(import("{memory_builtin}")) in
let (/numeric; /text) = @(import("{primitive}")) in
let (/char; /string) = text in
{monadic}param (
  /VType; /CType; /Thk; /Ret; /Unit;
  /Int8; /Int16; /Int32; /Int64; /Int;
  /UInt8; /UInt16; /UInt32; /UInt64; /UInt;
  /Float32; /Float64; /Char; /String; /Addr;
  /Reader; /Writer; /OS; /memory_ops; /process; builtin
) : Builtin in
let (/memory; /scalar) = memory_ops in
let memory_builtin : MemoryBuiltin = (= Addr, memory_ops) in
let int = numeric/int in
let Thunk = Thk in
let U = Thk in
let F = Ret in
{open_monadic}
let api = (#int = int, #exit = process/exit) in
let exit = process/exit in
let Top : CType = codata end in
let triv : Thk Top = {{ comatch end }} in
{source}
"#,
                builtin = SourceLiteral::escape(&builtin),
                memory_builtin = SourceLiteral::escape(&memory_builtin),
                primitive = SourceLiteral::escape(&primitive),
            )
        }
    }
    /// The pipeline stage a case fixture exercises.
    #[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
    pub enum CaseStage {
        /// Analyze the source; the default.
        #[default]
        Check,
        /// Analyze the source wrapped in a value binding.
        CheckValue,
        /// Execute the source on the reference interpreter.
        Run,
        /// Lower the source through the compiled-backend entry point.
        Lower,
    }

    /// The outcome a case fixture asserts.
    #[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
    pub enum CaseExpectation {
        /// The directed stage accepts the source; the default.
        #[default]
        Accepted,
        /// Checking rejects the source with this diagnostic code.
        Rejected(TyckDiagnosticCode),
        /// Resolution fails before checking runs.
        ResolveError,
    }

    /// Directives parsed from the leading `--` comment lines of a case fixture.
    ///
    /// A fixture with no directives is checked against the core prelude and must
    /// be accepted. Execution directives (`backends`, `input`, `output`, `args`,
    /// and `setup`) require `stage: run` and are reserved for the file-based
    /// standard-library runner; the inline case runner rejects them. Malformed
    /// directives are errors, never silently skipped: a test whose stated
    /// expectation cannot be honored has no value.
    #[derive(Clone, Debug, Default, PartialEq, Eq)]
    pub struct CaseDirective {
        pub stage: CaseStage,
        pub prelude: SourceCasePrelude,
        pub expectation: CaseExpectation,
        /// Backends selected by the fixture; `None` leaves selection to the caller.
        pub backends: Option<CaseBackends>,
        /// Declared arguments; `None` means unspecified and `Some` requires `stage: run`.
        pub arguments: Option<Vec<String>>,
        /// Standard input supplied to the fixture; requires `stage: run`.
        pub input: Option<String>,
        /// Expected standard output; requires `stage: run`.
        pub output: Option<String>,
        /// Setup hook that prepares the fixture's environment; requires `stage: run`.
        pub setup: Option<CaseSetup>,
    }

    /// The execution targets a case fixture selects.
    #[derive(Clone, Debug, PartialEq, Eq)]
    pub enum CaseBackends {
        /// Every supported execution target.
        All,
        /// The listed targets, in declaration order.
        Only(Vec<ExecutionTarget>),
    }

    /// A setup hook a case fixture needs before execution.
    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    pub enum CaseSetup {
        /// Provide an empty temporary directory as the final argument.
        TempDir,
        /// Provide a temporary directory populated with filesystem fixtures.
        Filesystem,
    }

    /// A case fixture whose directives cannot be honored as written.
    #[derive(Debug, Error, PartialEq, Eq)]
    pub enum CaseDirectiveError {
        #[error("`{line}` is not a directive; the leading comment block must hold only directives")]
        NotADirective { line: String },
        #[error("duplicate directive `{key}`")]
        Duplicate { key: &'static str },
        #[error(
            "unknown directive key `{key}`; expected `stage`, `prelude`, `expect`, `backends`, `input`, `output`, `args`, or `setup`"
        )]
        UnknownKey { key: String },
        #[error("unknown `{key}` spelling `{value}`; expected one of {expected}")]
        UnknownValue { key: &'static str, value: String, expected: &'static str },
        #[error("malformed rejection `{text}`; expected `reject(<diagnostic code>)`")]
        MalformedRejection { text: String },
        #[error("unknown diagnostic code in `{text}`")]
        UnknownDiagnosticCode { text: String },
        #[error("malformed string in `{key}`: {value}; expected a double-quoted string")]
        MalformedString { key: &'static str, value: String },
        #[error("unknown escape `\\{escape}` in `{key}`")]
        UnknownEscape { key: &'static str, escape: char },
        #[error("malformed list in `{key}`: {value}; expected `[\"first\", \"second\"]`")]
        MalformedList { key: &'static str, value: String },
        #[error("duplicate backend `{backend}` in `backends`")]
        DuplicateBackend { backend: String },
        #[error("`{key}` requires `stage: run`")]
        ExecutionRequiresRun { key: &'static str },
        #[error("stage `lower` supports only the core prelude")]
        LowerRequiresCore,
    }

    pub(crate) const BACKENDS_EXPECTED: &str =
        "`all` alone or a comma-separated list of `interpreter`, `exe`, or `wasm-sps`";
    pub(crate) const SETUP_EXPECTED: &str = "`tempdir` or `filesystem`";

    impl CaseDirective {
        /// Parse the leading directive block of a fixture source.
        ///
        /// Scanning skips blank lines, then consumes consecutive `--` lines.
        /// A `--|` documentation line or any source line ends the block, so
        /// directives must come first; every consumed line must be a directive.
        pub fn parse(source: &str) -> Result<Self, CaseDirectiveError> {
            let mut stage: Option<CaseStage> = None;
            let mut prelude: Option<SourceCasePrelude> = None;
            let mut expectation: Option<CaseExpectation> = None;
            let mut backends: Option<CaseBackends> = None;
            let mut arguments: Option<Vec<String>> = None;
            let mut input: Option<String> = None;
            let mut output: Option<String> = None;
            let mut setup: Option<CaseSetup> = None;

            for line in source.lines() {
                let trimmed = line.trim();
                if trimmed.is_empty() {
                    continue;
                }
                let Some(directive) = trimmed.strip_prefix("-- ") else { break };
                if directive.starts_with("|") {
                    break;
                }
                let (key, value) = directive
                    .split_once(':')
                    .ok_or_else(|| CaseDirectiveError::NotADirective { line: line.to_owned() })?;
                let key = key.trim();
                let value = value.trim();
                match key {
                    | "stage" => {
                        duplicate(stage.is_none(), "stage")?;
                        stage = Some(match value {
                            | "check" => CaseStage::Check,
                            | "check-value" => CaseStage::CheckValue,
                            | "run" => CaseStage::Run,
                            | "lower" => CaseStage::Lower,
                            | _ => {
                                return Err(CaseDirectiveError::UnknownValue {
                                    key: "stage",
                                    value: value.to_owned(),
                                    expected: "`check`, `check-value`, `run`, or `lower`",
                                });
                            }
                        });
                    }
                    | "prelude" => {
                        duplicate(prelude.is_none(), "prelude")?;
                        prelude = Some(match value {
                            | "core" => SourceCasePrelude::Core,
                            | "monadic" => SourceCasePrelude::Monadic,
                            | _ => {
                                return Err(CaseDirectiveError::UnknownValue {
                                    key: "prelude",
                                    value: value.to_owned(),
                                    expected: "`core` or `monadic`",
                                });
                            }
                        });
                    }
                    | "expect" => {
                        duplicate(expectation.is_none(), "expect")?;
                        expectation = Some(match value {
                            | "accepted" => CaseExpectation::Accepted,
                            | "resolve-error" => CaseExpectation::ResolveError,
                            | rejection if rejection.starts_with("reject(") => {
                                let code = rejection
                                    .strip_prefix("reject(")
                                    .and_then(|inner| inner.strip_suffix(')'))
                                    .ok_or_else(|| CaseDirectiveError::MalformedRejection {
                                        text: value.to_owned(),
                                    })?;
                                CaseExpectation::Rejected(code.parse().map_err(|_| {
                                    CaseDirectiveError::UnknownDiagnosticCode {
                                        text: value.to_owned(),
                                    }
                                })?)
                            }
                            | _ => {
                                return Err(CaseDirectiveError::UnknownValue {
                                    key: "expect",
                                    value: value.to_owned(),
                                    expected: "`accepted`, `resolve-error`, or `reject(<code>)`",
                                });
                            }
                        });
                    }
                    | "backends" => {
                        duplicate(backends.is_none(), "backends")?;
                        backends = Some(parse_backends(value)?);
                    }
                    | "input" => {
                        duplicate(input.is_none(), "input")?;
                        input = Some(parse_quoted("input", value)?);
                    }
                    | "output" => {
                        duplicate(output.is_none(), "output")?;
                        output = Some(parse_quoted("output", value)?);
                    }
                    | "args" => {
                        duplicate(arguments.is_none(), "args")?;
                        arguments = Some(parse_quoted_list("args", value)?);
                    }
                    | "setup" => {
                        duplicate(setup.is_none(), "setup")?;
                        setup = Some(match value {
                            | "tempdir" => CaseSetup::TempDir,
                            | "filesystem" => CaseSetup::Filesystem,
                            | _ => {
                                return Err(CaseDirectiveError::UnknownValue {
                                    key: "setup",
                                    value: value.to_owned(),
                                    expected: SETUP_EXPECTED,
                                });
                            }
                        });
                    }
                    | _ => {
                        return Err(CaseDirectiveError::UnknownKey { key: key.to_owned() });
                    }
                }
            }

            let stage = stage.unwrap_or_default();
            if stage != CaseStage::Run {
                for (key, present) in [
                    ("backends", backends.is_some()),
                    ("input", input.is_some()),
                    ("output", output.is_some()),
                    ("args", arguments.is_some()),
                    ("setup", setup.is_some()),
                ] {
                    if present {
                        return Err(CaseDirectiveError::ExecutionRequiresRun { key });
                    }
                }
            }

            let directive = Self {
                stage,
                prelude: prelude.unwrap_or_default(),
                expectation: expectation.unwrap_or_default(),
                backends,
                arguments,
                input,
                output,
                setup,
            };
            if directive.stage == CaseStage::Lower
                && directive.prelude == SourceCasePrelude::Monadic
            {
                return Err(CaseDirectiveError::LowerRequiresCore);
            }
            Ok(directive)
        }

        /// Run the fixture source through the directed pipeline stage.
        pub fn run(&self, source: &str) -> Result<(), CaseError> {
            match (self.stage, self.prelude) {
                | (CaseStage::Check, SourceCasePrelude::Core) => SourceCase::check(source),
                | (CaseStage::Check, SourceCasePrelude::Monadic) => {
                    SourceCase::check_monadic(source)
                }
                | (CaseStage::CheckValue, SourceCasePrelude::Core) => {
                    SourceCase::check_value(source)
                }
                | (CaseStage::CheckValue, SourceCasePrelude::Monadic) => {
                    SourceCase::check_monadic_value(source)
                }
                | (CaseStage::Run, SourceCasePrelude::Core) => SourceCase::run(source),
                | (CaseStage::Run, SourceCasePrelude::Monadic) => SourceCase::run_monadic(source),
                | (CaseStage::Lower, SourceCasePrelude::Core) => SourceCase::lower(source),
                | (CaseStage::Lower, SourceCasePrelude::Monadic) => {
                    unreachable!("directive parsing rejects the monadic prelude for `lower`")
                }
            }
        }

        /// Assert the directed outcome of running the fixture source.
        pub fn assert(&self, result: Result<(), CaseError>) {
            match self.expectation {
                | CaseExpectation::Accepted => SourceCase::assert_accepted(result),
                | CaseExpectation::Rejected(code) => SourceCase::assert_rejected(result, code),
                | CaseExpectation::ResolveError => SourceCase::assert_resolve_error(result),
            }
        }

        /// Whether this fixture declares metadata only the file-based runner can honor.
        pub fn requires_execution_runner(&self) -> bool {
            self.backends.is_some()
                || self.arguments.is_some()
                || self.input.is_some()
                || self.output.is_some()
                || self.setup.is_some()
        }
    }

    fn parse_backends(value: &str) -> Result<CaseBackends, CaseDirectiveError> {
        if value == "all" {
            return Ok(CaseBackends::All);
        }
        let mut backends = Vec::new();
        for name in value.split(',') {
            let name = name.trim();
            let backend = match name {
                | "interpreter" => ExecutionTarget::Interpreter,
                | "exe" => ExecutionTarget::Exe,
                | "wasm-sps" => ExecutionTarget::WasmSps,
                | _ => {
                    return Err(CaseDirectiveError::UnknownValue {
                        key: "backends",
                        value: name.to_owned(),
                        expected: BACKENDS_EXPECTED,
                    });
                }
            };
            if backends.contains(&backend) {
                return Err(CaseDirectiveError::DuplicateBackend { backend: name.to_owned() });
            }
            backends.push(backend);
        }
        Ok(CaseBackends::Only(backends))
    }

    fn parse_quoted(key: &'static str, value: &str) -> Result<String, CaseDirectiveError> {
        let malformed = || CaseDirectiveError::MalformedString { key, value: value.to_owned() };
        let mut characters = value.chars();
        if characters.next() != Some('"') {
            return Err(malformed());
        }
        let mut parsed = String::new();
        loop {
            match characters.next() {
                | Some('"') => {
                    return if characters.next().is_none() { Ok(parsed) } else { Err(malformed()) };
                }
                | Some('\\') => match characters.next() {
                    | Some('\\') => parsed.push('\\'),
                    | Some('"') => parsed.push('"'),
                    | Some('n') => parsed.push('\n'),
                    | Some('r') => parsed.push('\r'),
                    | Some('t') => parsed.push('\t'),
                    | Some(escape) => {
                        return Err(CaseDirectiveError::UnknownEscape { key, escape });
                    }
                    | None => return Err(malformed()),
                },
                | Some(character) => parsed.push(character),
                | None => return Err(malformed()),
            }
        }
    }

    fn parse_quoted_list(
        key: &'static str, value: &str,
    ) -> Result<Vec<String>, CaseDirectiveError> {
        let malformed = || CaseDirectiveError::MalformedList { key, value: value.to_owned() };
        let mut rest = value.trim();
        let Some(after_open) = rest.strip_prefix('[') else {
            return Err(malformed());
        };
        rest = after_open.trim_start();
        let mut arguments = Vec::new();
        if let Some(after_close) = rest.strip_prefix(']') {
            return if after_close.trim().is_empty() { Ok(arguments) } else { Err(malformed()) };
        }
        loop {
            let Some(after_quote) = rest.strip_prefix('"') else {
                return Err(malformed());
            };
            let mut escaped = false;
            let mut close = None;
            for (index, character) in after_quote.char_indices() {
                if escaped {
                    escaped = false;
                } else if character == '\\' {
                    escaped = true;
                } else if character == '"' {
                    close = Some(index);
                    break;
                }
            }
            let Some(close) = close else {
                return Err(malformed());
            };
            let quoted = format!("\"{}\"", &after_quote[..close]);
            arguments.push(parse_quoted(key, &quoted)?);
            rest = after_quote[close + 1..].trim_start();
            if let Some(after_close) = rest.strip_prefix(']') {
                return if after_close.trim().is_empty() {
                    Ok(arguments)
                } else {
                    Err(malformed())
                };
            }
            let Some(after_comma) = rest.strip_prefix(',') else {
                return Err(malformed());
            };
            rest = after_comma.trim_start();
        }
    }

    fn duplicate(fresh: bool, key: &'static str) -> Result<(), CaseDirectiveError> {
        fresh.then_some(()).ok_or(CaseDirectiveError::Duplicate { key })
    }

    /// Every `.zy` case fixture under `lang/tests/cases`, sorted by path.
    ///
    /// Discovery is dynamic: dropping a fixture file into the tree registers a
    /// test without any Rust change. Non-`.zy` files (such as a topic README)
    /// are ignored.
    pub fn case_fixtures() -> BTreeSet<PathBuf> {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("cases");
        let files = zy_files_below(&root);
        assert!(!files.is_empty(), "case fixture directory {} is empty", root.display());
        files
    }

    fn zy_files_below(root: &Path) -> BTreeSet<PathBuf> {
        WalkDir::new(root)
            .into_iter()
            .map(|entry| {
                entry.unwrap_or_else(|error| {
                    panic!("cannot walk case fixtures below {}: {error}", root.display())
                })
            })
            .filter(|entry| entry.path().extension().is_some_and(|extension| extension == "zy"))
            .map(|entry| entry.path().to_path_buf())
            .collect()
    }
}

#[macro_export]
macro_rules! check_source {
    ($name:ident, $source:expr) => {
        #[test]
        fn $name() {
            $crate::utils::SourceLibrary::setup($source).check();
        }
    };
}

#[macro_export]
macro_rules! runtime_source {
    ($name:ident, $source:expr) => {
        #[test]
        fn $name() {
            $crate::utils::SourceProgram::setup($source).test_backends([
                $crate::utils::ExecutionTarget::Interpreter,
                $crate::utils::ExecutionTarget::WasmSps,
            ]);
        }
    };
}

#[macro_export]
macro_rules! e2e_sources {
    ({ $($name:ident => $source:expr),* $(,)? }) => {
        $(
            #[test]
            fn $name() {
                $crate::utils::SourceProgram::setup($source).test_all();
            }
        )*
    };
}

/// Register one whole program that reads standard input on every backend,
/// asserting the exact output and exit status; the status defaults to 0.
#[macro_export]
macro_rules! e2e_io_source {
    ($name:ident, $source:expr, $stdin:expr, $output:expr $(, $code:expr)?) => {
        $crate::__source_io_test!($name, $source, $stdin, $output $(, $code)?);
    };
}

#[doc(hidden)]
#[macro_export]
macro_rules! __source_io_test {
    ($name:ident, $source:expr, $stdin:expr, $output:expr) => {
        $crate::__source_io_test!($name, $source, $stdin, $output, 0);
    };
    ($name:ident, $source:expr, $stdin:expr, $output:expr, $code:expr) => {
        #[test]
        fn $name() {
            $crate::utils::SourceProgram::setup($source)
                .with_stdin($stdin)
                .test_io_all($output, $code);
        }
    };
}

#[cfg(test)]
mod directive_tests {
    use crate::utils::{
        BACKENDS_EXPECTED, CaseBackends, CaseDirective, CaseDirectiveError, CaseExpectation,
        CaseSetup, CaseStage, ExecutionTarget, SETUP_EXPECTED, SourceCasePrelude,
    };
    use zydeco_statics::TyckDiagnosticCode;

    fn parse(lines: &[&str]) -> Result<CaseDirective, CaseDirectiveError> {
        CaseDirective::parse(&lines.join("\n"))
    }

    #[test]
    fn sources_without_directives_default_to_core_check_acceptance() {
        let directive = parse(&["ret ()"]).unwrap();
        assert_eq!(directive.stage, CaseStage::Check);
        assert_eq!(directive.prelude, SourceCasePrelude::Core);
        assert_eq!(directive.expectation, CaseExpectation::Accepted);
        assert_eq!(directive.backends, None);
        assert_eq!(directive.input, None);
        assert_eq!(directive.output, None);
        assert_eq!(directive.arguments, None);
        assert_eq!(directive.setup, None);
    }

    #[test]
    fn execution_directives_require_the_file_runner() {
        assert!(!parse(&["ret ()"]).unwrap().requires_execution_runner());
        assert!(parse(&["-- stage: run", "-- args: []"]).unwrap().requires_execution_runner());
        assert!(parse(&["-- stage: run", "-- output: \"\""]).unwrap().requires_execution_runner());
    }

    #[test]
    fn parses_execution_directives() {
        let directive = parse(&[
            "-- stage: run",
            "-- backends: all",
            "-- input: \"123\\n\"",
            "-- output: \"done\\n\"",
            "-- args: [\"alpha\", \"beta\"]",
            "-- setup: filesystem",
        ])
        .unwrap();
        assert_eq!(directive.backends, Some(CaseBackends::All));
        assert_eq!(directive.input.as_deref(), Some("123\n"));
        assert_eq!(directive.output.as_deref(), Some("done\n"));
        assert_eq!(directive.arguments, Some(vec!["alpha".to_owned(), "beta".to_owned()]));
        assert_eq!(directive.setup, Some(CaseSetup::Filesystem));
    }

    #[test]
    fn parses_specific_backends_and_quoted_escapes() {
        let directive = parse(&[
            "-- stage: run",
            "-- backends: interpreter, exe, wasm-sps",
            "-- input: \"a\\nb\\t\\\"c\\\\d\"",
        ])
        .unwrap();
        assert_eq!(
            directive.backends,
            Some(CaseBackends::Only(vec![
                ExecutionTarget::Interpreter,
                ExecutionTarget::Exe,
                ExecutionTarget::WasmSps,
            ]))
        );
        assert_eq!(directive.input.as_deref(), Some("a\nb\t\"c\\d"));
    }

    #[test]
    fn rejects_execution_directives_outside_run() {
        for (line, key) in [
            ("-- backends: all", "backends"),
            ("-- input: \"\"", "input"),
            ("-- output: \"\"", "output"),
            ("-- args: []", "args"),
            ("-- setup: tempdir", "setup"),
        ] {
            assert_eq!(parse(&[line]), Err(CaseDirectiveError::ExecutionRequiresRun { key }));
        }
    }

    #[test]
    fn rejects_malformed_execution_directives() {
        assert_eq!(
            parse(&["-- stage: run", "-- backends: gpu"]),
            Err(CaseDirectiveError::UnknownValue {
                key: "backends",
                value: "gpu".into(),
                expected: BACKENDS_EXPECTED,
            })
        );
        assert_eq!(
            parse(&["-- stage: run", "-- backends: exe, exe"]),
            Err(CaseDirectiveError::DuplicateBackend { backend: "exe".into() })
        );
        assert_eq!(
            parse(&["-- stage: run", "-- backends: amd64"]),
            Err(CaseDirectiveError::UnknownValue {
                key: "backends",
                value: "amd64".into(),
                expected: BACKENDS_EXPECTED,
            })
        );
        assert_eq!(
            parse(&["-- stage: run", "-- setup: network"]),
            Err(CaseDirectiveError::UnknownValue {
                key: "setup",
                value: "network".into(),
                expected: SETUP_EXPECTED,
            })
        );
        assert_eq!(
            parse(&["-- stage: run", "-- input: 123"]),
            Err(CaseDirectiveError::MalformedString { key: "input", value: "123".into() })
        );
        assert_eq!(
            parse(&["-- stage: run", "-- output: 123"]),
            Err(CaseDirectiveError::MalformedString { key: "output", value: "123".into() })
        );
        assert_eq!(
            parse(&["-- stage: run", "-- input: \"bad\\q\""]),
            Err(CaseDirectiveError::UnknownEscape { key: "input", escape: 'q' })
        );
        assert_eq!(
            parse(&["-- stage: run", "-- args: alpha"]),
            Err(CaseDirectiveError::MalformedList { key: "args", value: "alpha".into() })
        );
        assert_eq!(
            parse(&["-- stage: run", "-- args: [\"alpha\",]"]),
            Err(CaseDirectiveError::MalformedList { key: "args", value: "[\"alpha\",]".into() })
        );
    }

    #[test]
    fn rejects_duplicate_execution_directives() {
        assert_eq!(
            parse(&["-- stage: run", "-- backends: all", "-- backends: all"]),
            Err(CaseDirectiveError::Duplicate { key: "backends" })
        );
        assert_eq!(
            parse(&["-- stage: run", "-- input: \"\"", "-- input: \"\""]),
            Err(CaseDirectiveError::Duplicate { key: "input" })
        );
        assert_eq!(
            parse(&["-- stage: run", "-- output: \"\"", "-- output: \"\""]),
            Err(CaseDirectiveError::Duplicate { key: "output" })
        );
        assert_eq!(
            parse(&["-- stage: run", "-- args: []", "-- args: []"]),
            Err(CaseDirectiveError::Duplicate { key: "args" })
        );
        assert_eq!(
            parse(&["-- stage: run", "-- setup: tempdir", "-- setup: tempdir"]),
            Err(CaseDirectiveError::Duplicate { key: "setup" })
        );
    }

    #[test]
    fn parses_every_directive_and_stops_at_source() {
        let directive = parse(&[
            "-- stage: run",
            "-- prelude: monadic",
            "",
            "--| attached documentation",
            "do value <- ret 0;",
        ])
        .unwrap();
        assert_eq!(directive.stage, CaseStage::Run);
        assert_eq!(directive.prelude, SourceCasePrelude::Monadic);
        assert_eq!(directive.expectation, CaseExpectation::Accepted);
    }

    #[test]
    fn parses_rejections_with_their_diagnostic_code() {
        let directive = parse(&["-- expect: reject(tyck.coverage)", "match value end"]).unwrap();
        assert_eq!(directive.expectation, CaseExpectation::Rejected(TyckDiagnosticCode::Coverage));
    }

    #[test]
    fn rejects_malformed_leading_comment_lines() {
        assert_eq!(
            parse(&["-- a prose header", "-- stage: run"]),
            Err(CaseDirectiveError::NotADirective { line: "-- a prose header".into() })
        );
        assert_eq!(
            parse(&["-- stage: fly"]),
            Err(CaseDirectiveError::UnknownValue {
                key: "stage",
                value: "fly".into(),
                expected: "`check`, `check-value`, `run`, or `lower`",
            })
        );
        assert_eq!(
            parse(&["-- tempo: fast"]),
            Err(CaseDirectiveError::UnknownKey { key: "tempo".into() })
        );
        assert_eq!(
            parse(&["-- stage: run", "-- stage: check"]),
            Err(CaseDirectiveError::Duplicate { key: "stage" })
        );
    }

    #[test]
    fn rejects_unknown_or_malformed_rejection_codes() {
        assert_eq!(
            parse(&["-- expect: reject(tyck.nonexistent)"]),
            Err(CaseDirectiveError::UnknownDiagnosticCode {
                text: "reject(tyck.nonexistent)".into()
            })
        );
        assert_eq!(
            parse(&["-- expect: reject coverage"]),
            Err(CaseDirectiveError::UnknownValue {
                key: "expect",
                value: "reject coverage".into(),
                expected: "`accepted`, `resolve-error`, or `reject(<code>)`",
            })
        );
    }

    #[test]
    fn rejects_the_monadic_prelude_for_lowering() {
        assert_eq!(
            parse(&["-- stage: lower", "-- prelude: monadic"]),
            Err(CaseDirectiveError::LowerRequiresCore)
        );
    }
}
