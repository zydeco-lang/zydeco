use zydeco_cli::CompileError;
use zydeco_session::ResolveError;
use zydeco_statics::TyckDiagnosticCode;
use zydeco_tests::utils::{CaseError, SourceCase};

#[test]
fn single_constructor_decomposition_is_irrefutable() {
    for body in [
        "let W = data | +W : Int end in let +W x = (+W 0 : W) in ! exit x",
        "let W = data | +W : Int end in let (whole; +W x) = (+W 0 : W) in ! exit x",
        "let W = data | +W : Int end in let (/field = +W x) = (#field = (+W 0 : W)) in ! exit x",
    ] {
        SourceCase::assert_accepted(SourceCase::check_invariants(body));
        SourceCase::assert_accepted(SourceCase::run(body));
        SourceCase::assert_accepted(SourceCase::lower(body));
    }
}

#[test]
fn refutable_computation_binders_require_an_explicit_opt_in() {
    for body in [
        "let 0 = 0 in ! exit 0",
        "do (0, x) <- ret (0, 3); ! exit 0",
        "do r <- (fn (0 : Int) => ret 0) 0; ! exit r",
        "let f : Thk (Int -> Ret Int) = { fn 0 => ret 0 } in do r <- ! f 0; ! exit r",
        "begin param (0 : Int) that ! exit 0 end",
        "begin let 0 = 0 that ! exit 0 end",
        "let B = data | +T : Unit | +F : Unit end in let +T() = (+T() : B) in ! exit 0",
    ] {
        SourceCase::assert_rejected(SourceCase::check(body), TyckDiagnosticCode::RefutableBinding);
    }
}

#[test]
fn partial_headers_allow_all_their_own_binders() {
    for body in [
        "@[partial] let 0 = 0 in ! exit 0",
        "@[partial] do (0, x) <- ret (0, 3); ! exit 0",
        "do r <- (@[partial] fn (0 : Int) (1 : Int) => ret 0) 0 1; ! exit r",
        "let f : Thk (Int -> Ret Int) = { @[partial] fn 0 => ret 0 } in do r <- ! f 0; ! exit r",
        "do r <- (begin @[partial] param (0 : Int) that ret 0 end) 0; ! exit r",
        "begin @[partial] let 0 = 0 that ! exit 0 end",
        "@[partial] let ! f (0 : Int) (1 : Int) : Ret Int = ret 0 in do r <- ! f 0 1; ! exit r",
        "let B = data | +T : Unit | +F : Unit end in @[partial] let +T() = (+T() : B) in ! exit 0",
    ] {
        SourceCase::assert_accepted(SourceCase::check_invariants(body));
        SourceCase::assert_accepted(SourceCase::run(body));
        SourceCase::assert_accepted(SourceCase::lower(body));
    }
}

#[test]
fn partial_annotations_do_not_cover_nested_or_later_binders() {
    for body in [
        "@[partial] let 0 = 0 in let 1 = 1 in ret 0",
        "@[partial] fn (0 : Int) => let 1 = 1 in ret 0",
        "@[partial] fn (0 : Int) => fn (1 : Int) => ret 0",
        "begin @[partial] param (0 : Int) that let 1 = 1 that ret 0 end",
    ] {
        SourceCase::assert_rejected(SourceCase::check(body), TyckDiagnosticCode::RefutableBinding);
    }
}

#[test]
fn partial_annotations_cannot_make_value_functions_partial() {
    for body in [
        "let f = (@[partial] val (0 : Int) => 0) in ret 0",
        "let val f (x : Int) : Int = @[partial] let 0 = x in 1 in ret (f 0)",
        "let value = (@[partial] let 0 = 0 in 1) in ret value",
    ] {
        SourceCase::assert_rejected(SourceCase::check(body), TyckDiagnosticCode::Expressivity);
    }
}

#[test]
fn partial_annotations_validate_their_arguments_and_target() {
    SourceCase::assert_resolve_error_matching(
        SourceCase::check("@[partial(1)] let x = 0 in ret x"),
        |error| matches!(error, ResolveError::InvalidPartialMeta { .. }),
    );
    SourceCase::assert_resolve_error_matching(
        SourceCase::check("@[partial] begin let x = 0 in ret x end"),
        |error| matches!(error, ResolveError::PartialPayloadNotBinding(_)),
    );
}

#[test]
fn callback_payload_and_partial_match_failure_keep_the_callers_stack() {
    use std::path::PathBuf;
    use zydeco_cli::{CommandCompiler, ExecutionRunner};
    use zydeco_stackir::low::{RepresentationStrategy, layout::CallLayout, syntax::*};
    use zydeco_tests::utils::ExecutionTarget;

    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("argument.zy");
    let builtin = root.join("lib/std/builtin.zy");
    let source = format!(
        r#"param (/args; /stdio; /process; builtin) : @(import({builtin:?})) in
        let Input = data | +Missing : Unit | +Present : String end in
        @[partial]
        do +Present(text) <- ! args/at (Ret Input) 0 {{ ret +Missing() }} {{ fn s => ret +Present(s) }};
        ! stdio/write_line text {{ ! process/exit 0 }}"#
    );
    std::fs::write(&path, source).unwrap();
    let compiler = CommandCompiler::default();
    let executable = compiler.executable(&path).unwrap();
    let program = compiler.lower_executable(executable.clone()).unwrap().sps_low;
    for &strategy in RepresentationStrategy::ALL {
        let layout = CallLayout::new(&program, &strategy).unwrap();
        let split =
            matches!(strategy, RepresentationStrategy::Local | RepresentationStrategy::Shared);
        let arena = &program.arena().inner;
        let selected = arena.values.iter().any(|(_, value)| {
            let Value::Ext(ValueExt::Block(block)) = value else { return false };
            let EntryParameters::Continuation { result, .. } = block.entry else { return false };
            layout.constructor_entry(result)
        });
        assert_eq!(selected, split, "{strategy:?}");
        let compiler = compiler.clone().with_representation(strategy);
        let targets = [ExecutionTarget::Exe, ExecutionTarget::WasmSps];
        let runner = ExecutionRunner::new(&compiler, targets, root.join("runtime")).unwrap();
        for args in [vec!["λ🙂".to_owned()], vec![]] {
            for prepared in runner.prepare(executable.clone()).unwrap() {
                let target = prepared.target;
                let run = prepared.test(&args, "").unwrap();
                if args.is_empty() {
                    assert_eq!((run.code, run.output.as_str()), (1, ""), "{strategy:?} {target:?}");
                    assert!(run.stderr.contains("pattern match failed"), "{run:?}");
                } else {
                    assert_eq!(
                        (run.code, run.output.as_str()),
                        (0, "λ🙂\n"),
                        "{strategy:?} {target:?}"
                    );
                }
            }
        }
    }
}

#[test]
fn failed_partial_patterns_are_runtime_errors() {
    for body in [
        "@[partial] let 0 = 1 in ! exit 0",
        "@[partial] do 0 <- ret 1; ! exit 0",
        "do r <- (@[partial] fn (0 : Int) => ret 0) 1; ! exit r",
        "let B = data | +T : Unit | +F : Unit end in @[partial] let +T() = (+F() : B) in ! exit 0",
    ] {
        SourceCase::assert_accepted(SourceCase::lower(body));
        let error =
            SourceCase::run(body).expect_err("a failed partial pattern must stop evaluation");
        assert!(matches!(error, CaseError::Compile(CompileError::Runtime(_))));
        assert_eq!(error.to_string(), "pattern match failed");
    }
}
