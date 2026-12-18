use crate::{diagnostics::DiagnosticText, submission::ExpressionMode};
use std::{collections::HashSet, path::PathBuf, sync::Arc};
use thiserror::Error;
use zydeco_dynamics::{ProgKont, Runtime, fmt::Formatter as DynamicFormatter};
use zydeco_foundation::dense::DenseId;
use zydeco_ir::{BuiltinPackagePlan, CoreProgram};
use zydeco_session::{
    AnalysisError, CheckedProgram, CompilerSession, ProgramAnalysis, ReplEntry, SourceLoadError,
    source::Project,
};
use zydeco_statics::{
    BuiltinPackagePlanError, BuiltinPackagePlanner, TyckObservation,
    arena::StaticsArena,
    fmt::{self as static_fmt, Formatter as StaticFormatter},
    syntax::{Fillable, PackPi, TermAnnId, Type, TypeId},
};
use zydeco_surface::textual::SourceNumber;
use zydeco_syntax::{App, BuiltinRole, BuiltinTypeRole, Pretty, Ugly};

pub(crate) enum EvaluationOutcome {
    Success(String),
    TypeRejected(String),
    Error(String),
}

#[cfg(test)]
pub(crate) struct InstalledInput {
    path: PathBuf,
}

pub(crate) struct ReplEngine {
    directory: PathBuf,
    session: CompilerSession,
    bindings: Arc<Project>,
}

impl ReplEngine {
    pub(crate) fn new(directory: PathBuf, bindings: Arc<Project>) -> Self {
        let session = CompilerSession::with_working_directory(&directory);
        Self { directory, session, bindings }
    }

    pub(crate) fn install_entry(
        &mut self, number: SourceNumber, source: String,
    ) -> Result<PathBuf, Box<SourceLoadError>> {
        self.session.install_repl_entry(&self.directory, number, source).map_err(Box::new)
    }

    #[cfg(test)]
    pub(crate) fn install(
        &mut self, number: SourceNumber, source: String,
    ) -> Result<InstalledInput, Box<SourceLoadError>> {
        self.install_entry(number, source).map(|path| InstalledInput { path })
    }

    #[cfg(test)]
    pub(crate) fn evaluate(
        &self, input: &InstalledInput, mode: ExpressionMode,
    ) -> EvaluationOutcome {
        Self::finish_evaluation(
            self.session.check_repl_path(&input.path, self.bindings.clone()),
            mode,
        )
    }

    pub(crate) fn evaluate_source(
        &mut self, number: SourceNumber, source: String, mode: ExpressionMode,
    ) -> EvaluationOutcome {
        Self::finish_evaluation(
            self.session.check_repl_entry(&self.directory, number, source, self.bindings.clone()),
            mode,
        )
    }

    fn finish_evaluation(
        entry: Result<ReplEntry, AnalysisError>, mode: ExpressionMode,
    ) -> EvaluationOutcome {
        let ReplEntry { analysis, program } = match entry {
            | Ok(entry) => entry,
            | Err(error) => {
                return EvaluationOutcome::Error(DiagnosticText::analysis_error(&error));
            }
        };
        let Some(program) = program else {
            return EvaluationOutcome::TypeRejected(DiagnosticText::rejected(&analysis));
        };
        let root = program.root;
        let observations = Self::observations(&analysis, &program);
        let result = match mode {
            | ExpressionMode::Type => Ok(Self::inspect(&program, root)),
            | ExpressionMode::Evaluate => Self::evaluate_default(program, root),
            | ExpressionMode::Run => Self::run_checked(program, root, true),
        };
        match result {
            | Ok(result) => {
                EvaluationOutcome::Success(Self::with_observations(observations, result))
            }
            | Err(error) => EvaluationOutcome::Error(Self::with_observations(observations, error)),
        }
    }

    fn evaluate_default(program: CheckedProgram, root: TermAnnId) -> Result<String, String> {
        match root {
            | root @ (TermAnnId::Kind(_) | TermAnnId::Type(_, _)) => {
                Ok(Self::inspect(&program, root))
            }
            | TermAnnId::Value(_, _) if program.statics.core.is_none() => {
                Ok(Self::inspect(&program, root))
            }
            | TermAnnId::Value(_, _) | TermAnnId::Compu(_, _) => {
                Self::run_checked(program, root, false)
            }
            | TermAnnId::Hole(_) => unreachable!("a checked source root cannot remain a hole"),
        }
    }

    fn run_checked(
        program: CheckedProgram, root: TermAnnId, forced: bool,
    ) -> Result<String, String> {
        let classifier = match root {
            | TermAnnId::Value(_, ty) => Some(Self::pretty_in(&program, ty)),
            | TermAnnId::Compu(_, ty) => {
                match Self::evaluation_plan(&program.statics, ty, forced) {
                    | ComputationEvaluationPlan::Return(payload) => {
                        Some(Self::pretty_in(&program, payload))
                    }
                    | ComputationEvaluationPlan::Executable => None,
                    | ComputationEvaluationPlan::HostRequired
                    | ComputationEvaluationPlan::Unsupported
                        if forced =>
                    {
                        return Err(format!(
                            "cannot run a computation of type {} without an argument or host contract",
                            Self::pretty_in(&program, ty),
                        ));
                    }
                    | ComputationEvaluationPlan::HostRequired
                    | ComputationEvaluationPlan::Unsupported => {
                        return Err("this computation is well typed but is not directly runnable"
                            .to_owned());
                    }
                }
            }
            | root @ (TermAnnId::Kind(_) | TermAnnId::Type(_, _)) => {
                return Err(format!(
                    "cannot run {}; use `@[type] expression` to inspect it",
                    Self::inspect(&program, root),
                ));
            }
            | TermAnnId::Hole(_) => unreachable!("a checked source root cannot remain a hole"),
        };
        let (core, packages) = Self::link_checked(program).map_err(|error| error.to_string())?;
        Self::run_dynamics(&core, &packages, classifier)
    }

    fn link_checked(
        program: CheckedProgram,
    ) -> Result<(Arc<CoreProgram>, Vec<BuiltinPackagePlan>), ReplLinkError> {
        let core = program.statics.core.as_ref().ok_or(ReplLinkError::NonDynamicRoot)?.clone();
        zydeco_ir::validate::ExecutionReadiness::check(&core)?;
        match program.root {
            | TermAnnId::Value(_, _) => Ok((core, Vec::new())),
            | TermAnnId::Compu(_, ty) => {
                let mut current = ty;
                let mut visited = HashSet::new();
                let mut packages = Vec::new();
                loop {
                    if !visited.insert(current) {
                        return Err(ReplLinkError::UnsupportedRoot);
                    }
                    match Self::computation_plan(&program.statics, current) {
                        | ComputationPlan::Return(_) | ComputationPlan::Executable => {
                            return Ok((core, packages));
                        }
                        | ComputationPlan::Builtin(signature) => {
                            let plan = BuiltinPackagePlanner::new(&program.statics)
                                .for_computation(&signature)?;
                            packages.push(plan);
                            current = signature.codomain;
                        }
                        | ComputationPlan::Unsupported => {
                            return Err(ReplLinkError::UnsupportedRoot);
                        }
                    }
                }
            }
            | TermAnnId::Kind(_) | TermAnnId::Type(_, _) | TermAnnId::Hole(_) => {
                Err(ReplLinkError::NonDynamicRoot)
            }
        }
    }

    fn run_dynamics(
        core: &CoreProgram, packages: &[BuiltinPackagePlan], classifier: Option<String>,
    ) -> Result<String, String> {
        let mut input = std::io::empty();
        let mut output = Vec::new();
        let mut stderr = Vec::new();
        let arguments: [String; 0] = [];
        let mut runtime = Runtime::new(&mut input, &mut output, &mut stderr, &arguments, core)
            .with_packages(packages);
        let result = runtime.run();
        let formatter = DynamicFormatter::new(core);
        let result = match result {
            | ProgKont::Ret(value) => {
                let value = value.ugly(&formatter);
                classifier.map_or(value.clone(), |classifier| format!("{value} : {classifier}"))
            }
            | ProgKont::ExitCode(code) => format!("Program exited with code {code}"),
            | ProgKont::Error(error) => format!("Runtime error: {error}"),
        };
        let mut output = String::from_utf8_lossy(&output).into_owned();
        if !stderr.is_empty() {
            if !output.is_empty() && !output.ends_with('\n') {
                output.push('\n');
            }
            output.push_str("[stderr]\n");
            output.push_str(&String::from_utf8_lossy(&stderr));
        }
        if output.is_empty() { Ok(result) } else { Ok(format!("{}\n{result}", output.trim_end())) }
    }

    fn computation_plan(statics: &StaticsArena, ty: TypeId) -> ComputationPlan {
        match Self::type_view(statics, ty) {
            | Some(Type::App(App(constructor, payload)))
                if matches!(Self::type_view(statics, *constructor), Some(Type::Ret(_))) =>
            {
                ComputationPlan::Return(*payload)
            }
            | Some(Type::PackPi(signature)) => ComputationPlan::Builtin(signature.as_ref().clone()),
            | Some(Type::Abst(witness))
                if statics.builtin_roles.witness(*witness)
                    == Some(BuiltinRole::Type(BuiltinTypeRole::OS)) =>
            {
                ComputationPlan::Executable
            }
            | _ => ComputationPlan::Unsupported,
        }
    }

    fn evaluation_plan(
        statics: &StaticsArena, ty: TypeId, allow_host: bool,
    ) -> ComputationEvaluationPlan {
        let mut current = ty;
        let mut visited = HashSet::new();
        loop {
            if !visited.insert(current) {
                return ComputationEvaluationPlan::Unsupported;
            }
            match Self::computation_plan(statics, current) {
                | ComputationPlan::Return(payload) => {
                    return ComputationEvaluationPlan::Return(payload);
                }
                | ComputationPlan::Executable => {
                    return ComputationEvaluationPlan::Executable;
                }
                | ComputationPlan::Builtin(signature) if allow_host => {
                    current = signature.codomain;
                }
                | ComputationPlan::Builtin(_) => {
                    return ComputationEvaluationPlan::HostRequired;
                }
                | ComputationPlan::Unsupported => {
                    return ComputationEvaluationPlan::Unsupported;
                }
            }
        }
    }

    fn type_view(statics: &StaticsArena, ty: TypeId) -> Option<&Type> {
        if let Some(normalized) = statics.types_normalized.get(ty) {
            return Some(normalized);
        }
        match statics.types_pre.get(ty)? {
            | Fillable::Done(ty) => Some(ty),
            | Fillable::Fill(_) => None,
        }
    }

    fn inspect(program: &CheckedProgram, root: TermAnnId) -> String {
        let formatter = StaticFormatter::new(&program.scoped, &program.statics);
        Self::inspect_with(&formatter, root)
    }

    fn inspect_with(formatter: &StaticFormatter<'_>, root: TermAnnId) -> String {
        match root {
            | TermAnnId::Kind(kind) => format!("{} : Set", Self::pretty(formatter, kind)),
            | TermAnnId::Type(ty, kind) => {
                format!("{} : {}", Self::pretty(formatter, ty), Self::pretty(formatter, kind))
            }
            | TermAnnId::Value(value, ty) => {
                format!("{} : {}", Self::pretty(formatter, value), Self::pretty(formatter, ty),)
            }
            | TermAnnId::Compu(computation, ty) => format!(
                "{} : {}",
                Self::pretty(formatter, computation),
                Self::pretty(formatter, ty),
            ),
            | TermAnnId::Hole(fill) => format!("unresolved hole ?{}", fill.raw_u32()),
        }
    }

    fn observations(analysis: &ProgramAnalysis, program: &CheckedProgram) -> Vec<String> {
        let formatter = StaticFormatter::new(&program.scoped, &program.statics);
        analysis
            .observations()
            .iter()
            .filter_map(|observation| match observation {
                | TyckObservation::Debug { metadata, result } => {
                    Some(format!("@[{}] {}", metadata, Self::inspect_with(&formatter, *result)))
                }
                | TyckObservation::HoleSolution { .. } => None,
            })
            .collect()
    }

    fn with_observations(observations: Vec<String>, result: String) -> String {
        observations.into_iter().chain(std::iter::once(result)).collect::<Vec<_>>().join("\n")
    }

    fn pretty_in<T>(program: &CheckedProgram, item: T) -> String
    where
        T: for<'format> Pretty<'format, static_fmt::Formatter<'format>>,
    {
        Self::pretty(&StaticFormatter::new(&program.scoped, &program.statics), item)
    }

    fn pretty<T>(formatter: &StaticFormatter<'_>, item: T) -> String
    where
        T: for<'format> Pretty<'format, static_fmt::Formatter<'format>>,
    {
        let mut output = String::new();
        item.pretty(formatter).render_fmt(100, &mut output).unwrap();
        output
    }
}

enum ComputationPlan {
    Return(TypeId),
    Builtin(PackPi),
    Executable,
    Unsupported,
}

enum ComputationEvaluationPlan {
    Return(TypeId),
    Executable,
    HostRequired,
    Unsupported,
}

#[derive(Debug, Error)]
enum ReplLinkError {
    #[error(transparent)]
    Hole(#[from] zydeco_ir::validate::ExecutableHoles),
    #[error(transparent)]
    Builtin(#[from] BuiltinPackagePlanError),
    #[error("checked computation root has no runtime entry contract")]
    UnsupportedRoot,
    #[error("checked source root is not dynamically evaluable")]
    NonDynamicRoot,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn inputs_have_independent_defaults_and_provider_openings() {
        let directory = tempfile::tempdir().unwrap();
        let mut engine = ReplEngine::new(directory.path().to_path_buf(), Arc::default());
        let source = r#"param (/process; builtin) : @(import("lib/std/builtin.zy")) in
let stop : Thk (Int -> OS) = process/exit in
! stop 0"#
            .to_owned();
        let input = engine.install(SourceNumber::new(1).unwrap(), source).unwrap();
        let result = engine.evaluate(&input, ExpressionMode::Run);
        assert!(
            matches!(result, EvaluationOutcome::Success(ref text) if text == "Program exited with code 0")
        );
        let later = engine.install(SourceNumber::new(2).unwrap(), "OS".into()).unwrap();
        assert!(
            matches!(engine.evaluate(&later, ExpressionMode::Type), EvaluationOutcome::TypeRejected(ref text) if text.contains("os"))
        );
    }

    #[test]
    fn named_imports_use_explicit_bindings_in_numbered_inputs() {
        let directory = tempfile::tempdir().unwrap();
        let library = directory.path().join("library.zy");
        std::fs::write(&library, "@[package(library, name(example/value))] 42").unwrap();
        let catalog = CompilerSession::default().project(&[library]).unwrap();
        for (bindings, accepted) in [(Arc::new(catalog), true), (Arc::default(), false)] {
            let mut engine = ReplEngine::new(directory.path().to_path_buf(), bindings);
            let input = engine
                .install(SourceNumber::new(1).unwrap(), "@(import(example/value))".into())
                .unwrap();
            let result = engine.evaluate(&input, ExpressionMode::Evaluate);
            match result {
                | EvaluationOutcome::Success(text) if accepted => assert_eq!(text, "42 : Int"),
                | EvaluationOutcome::Error(text) if !accepted => {
                    assert!(text.contains("unknown package"))
                }
                | _ => panic!("package bindings were not honored"),
            }
            if accepted {
                let later =
                    engine.install(SourceNumber::new(2).unwrap(), "@(import(1))".into()).unwrap();
                assert!(matches!(engine.evaluate(&later, ExpressionMode::Evaluate),
                    EvaluationOutcome::Success(text) if text == "42 : Int"));
            }
        }
    }

    #[test]
    fn typed_holes_can_be_inspected_but_not_evaluated() {
        let directory = tempfile::tempdir().unwrap();
        let mut engine = ReplEngine::new(directory.path().to_path_buf(), Arc::default());
        let input = engine
            .install(
                SourceNumber::new(1).unwrap(),
                "let Int = @(intrinsic(int)) in let x : Int = _ in ret x".to_owned(),
            )
            .unwrap();
        assert!(matches!(
            engine.evaluate(&input, ExpressionMode::Type),
            EvaluationOutcome::Success(_)
        ));
        for mode in [ExpressionMode::Evaluate, ExpressionMode::Run] {
            let EvaluationOutcome::Error(error) = engine.evaluate(&input, mode) else {
                panic!("a runtime hole must be rejected before evaluation");
            };
            assert!(error.contains("unfilled value or computation hole"), "{error}");
        }
    }

    #[test]
    fn a_numbered_input_can_import_an_earlier_expression() {
        let directory = tempfile::tempdir().unwrap();
        let mut engine = ReplEngine::new(directory.path().to_path_buf(), Arc::default());
        let first = SourceNumber::new(1).unwrap();
        let second = SourceNumber::new(2).unwrap();
        let third = SourceNumber::new(3).unwrap();
        let first_path = engine.install(first, "1".to_owned()).unwrap();
        match engine.evaluate(&first_path, ExpressionMode::Evaluate) {
            | EvaluationOutcome::Success(result) => assert_eq!(result, "1 : Int"),
            | EvaluationOutcome::TypeRejected(error) | EvaluationOutcome::Error(error) => {
                panic!("first input failed: {error}")
            }
        }

        let second_path = engine.install(second, "@(import(1))".to_owned()).unwrap();
        match engine.evaluate(&second_path, ExpressionMode::Evaluate) {
            | EvaluationOutcome::Success(result) => assert_eq!(result, "1 : Int"),
            | EvaluationOutcome::TypeRejected(error) | EvaluationOutcome::Error(error) => {
                panic!("numbered import failed: {error}")
            }
        }

        let third_path = engine.install(third, "ret (@(import(1)))".to_owned()).unwrap();
        match engine.evaluate(&third_path, ExpressionMode::Evaluate) {
            | EvaluationOutcome::Success(result) => assert_eq!(result, "1 : Int"),
            | EvaluationOutcome::TypeRejected(error) | EvaluationOutcome::Error(error) => {
                panic!("nested numbered import failed: {error}")
            }
        }
    }

    #[test]
    fn type_metadata_checks_without_running() {
        let directory = tempfile::tempdir().unwrap();
        let mut engine = ReplEngine::new(directory.path().to_path_buf(), Arc::default());
        let path =
            engine.install(SourceNumber::new(1).unwrap(), "@[type] ret 1".to_owned()).unwrap();

        match engine.evaluate(&path, ExpressionMode::Type) {
            | EvaluationOutcome::Success(result) => {
                assert!(result.contains("Ret Int"), "{result}")
            }
            | EvaluationOutcome::TypeRejected(error) | EvaluationOutcome::Error(error) => {
                panic!("type command failed: {error}")
            }
        }
    }

    #[test]
    fn returned_values_are_classified_by_the_return_payload() {
        let directory = tempfile::tempdir().unwrap();
        let mut engine = ReplEngine::new(directory.path().to_path_buf(), Arc::default());
        let path = engine.install(SourceNumber::new(1).unwrap(), "ret 1".to_owned()).unwrap();

        match engine.evaluate(&path, ExpressionMode::Evaluate) {
            | EvaluationOutcome::Success(result) => assert_eq!(result, "1 : Int"),
            | EvaluationOutcome::TypeRejected(error) | EvaluationOutcome::Error(error) => {
                panic!("return evaluation failed: {error}")
            }
        }
    }

    #[test]
    fn type_check_failures_have_a_retryable_outcome() {
        let directory = tempfile::tempdir().unwrap();
        let mut engine = ReplEngine::new(directory.path().to_path_buf(), Arc::default());
        let path = engine.install(SourceNumber::new(1).unwrap(), "1 2".to_owned()).unwrap();

        match engine.evaluate(&path, ExpressionMode::Evaluate) {
            | EvaluationOutcome::TypeRejected(error) => {
                assert!(!error.is_empty(), "type rejection should include a diagnostic")
            }
            | EvaluationOutcome::Success(result) => {
                panic!("ill-typed input unexpectedly evaluated: {result}")
            }
            | EvaluationOutcome::Error(error) => {
                panic!("ill-typed input was not classified as retryable: {error}")
            }
        }
    }

    #[test]
    fn a_missing_number_is_diagnosed_as_an_input_identity() {
        let directory = tempfile::tempdir().unwrap();
        let mut engine = ReplEngine::new(directory.path().to_path_buf(), Arc::default());
        let path =
            engine.install(SourceNumber::new(1).unwrap(), "@(import(2))".to_owned()).unwrap();

        match engine.evaluate(&path, ExpressionMode::Evaluate) {
            | EvaluationOutcome::Error(error) => {
                assert!(error.contains("REPL input [2]"), "{error}")
            }
            | EvaluationOutcome::TypeRejected(error) => {
                panic!("missing input unexpectedly reached type checking: {error}")
            }
            | EvaluationOutcome::Success(result) => {
                panic!("missing numbered input unexpectedly evaluated: {result}")
            }
        }
    }

    #[test]
    fn run_mode_supplies_builtin_to_a_declaration_free_program() {
        let directory = tempfile::tempdir().unwrap();
        let mut engine = ReplEngine::new(directory.path().to_path_buf(), Arc::default());
        engine
            .session
            .set_overlay(
                directory.path().join("lib/tests/builtin/exit.zy"),
                include_str!("../../lib/tests/builtin/exit.zy").to_owned(),
            )
            .unwrap();
        let path = engine
            .install(
                SourceNumber::new(1).unwrap(),
                r#"@(import("lib/tests/builtin/exit.zy"))"#.to_owned(),
            )
            .unwrap();

        match engine.evaluate(&path, ExpressionMode::Run) {
            | EvaluationOutcome::Success(result) => {
                assert_eq!(result, "Program exited with code 3")
            }
            | EvaluationOutcome::TypeRejected(error) | EvaluationOutcome::Error(error) => {
                panic!("declaration-free program failed: {error}")
            }
        }
    }

    #[test]
    fn types_kinds_and_static_values_inspect_directly_without_wrappers() {
        let directory = tempfile::tempdir().unwrap();
        let mut engine = ReplEngine::new(directory.path().to_path_buf(), Arc::default());

        for (index, (source, expected_fragment)) in
            [("Int", "VType"), ("VType", "Set"), ("val (x : Int) => x", "val")]
                .into_iter()
                .enumerate()
        {
            let number = SourceNumber::new(index as u64 + 1).unwrap();
            let eval = engine.evaluate_source(number, source.to_owned(), ExpressionMode::Evaluate);
            assert!(
                matches!(eval, EvaluationOutcome::Success(ref text) if text.contains(expected_fragment)),
                "Evaluate failed for `{source}`"
            );
            let typed = engine.evaluate_source(number, source.to_owned(), ExpressionMode::Type);
            assert!(
                matches!(typed, EvaluationOutcome::Success(ref text) if text.contains(expected_fragment)),
                "Type failed for `{source}`"
            );
            let run = engine.evaluate_source(number, source.to_owned(), ExpressionMode::Run);
            assert!(
                matches!(run, EvaluationOutcome::Error(_)),
                "Run should reject non-runnable `{source}`"
            );
        }
    }

    #[test]
    fn user_debug_observations_are_preserved() {
        let directory = tempfile::tempdir().unwrap();
        let mut engine = ReplEngine::new(directory.path().to_path_buf(), Arc::default());
        let outcome = engine.evaluate_source(
            SourceNumber::new(1).unwrap(),
            r#"@[debug("probe")] 42"#.to_owned(),
            ExpressionMode::Evaluate,
        );
        match outcome {
            | EvaluationOutcome::Success(text) => {
                assert!(text.contains(r#"@[debug("probe")]"#), "{text}");
                assert!(text.contains("42 : Int"), "{text}");
            }
            | EvaluationOutcome::TypeRejected(error) | EvaluationOutcome::Error(error) => {
                panic!("debug observation failed: {error}")
            }
        }
    }
}
