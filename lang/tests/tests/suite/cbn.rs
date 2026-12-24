//! Call-by-name blocks (`@[cbn]`), elaborating directly into the CBPV core.

use std::path::PathBuf;
use zydeco_cli::{CommandCompiler, SpsFragment, SpsPass, SpsPlan};
use zydeco_session::ResolveError;
use zydeco_stackir::{
    SpsLowProgram,
    low::{
        syntax::*,
        traverse::{Edge, Node, Occurrence, Traversal, Visitor},
    },
};
use zydeco_statics::TyckDiagnosticCode;
use zydeco_tests::utils::{ExecutionTarget, SourceCase, SourceProgram};

struct CbnCase;

impl CbnCase {
    const BUILTINS: &str = "let VType = @(intrinsic(vtype)) that
  let Int : VType = @(intrinsic(int)) that
  let Int64 : VType = @(intrinsic(i64)) that
  let Unit : VType = @(intrinsic(unit)) that
  let String : VType = @(intrinsic(string)) that
  ";

    fn closed(source: &str) -> String {
        source.replace("@[cbn] (", &format!("@[cbn] ({}", Self::BUILTINS))
    }

    fn block(source: &str) -> String {
        Self::closed(&format!("let case_result = {{ {source} }} in\nret ()"))
    }

    fn accept(source: &str) {
        SourceCase::assert_accepted(SourceCase::check_invariants(&Self::block(source)));
    }

    fn reject(source: &str, expected: TyckDiagnosticCode) {
        SourceCase::assert_rejected(SourceCase::check(&Self::block(source)), expected);
    }

    fn fixture_path(name: &str) -> PathBuf {
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../lib/tests/cbn").join(name)
    }

    fn lower(name: &str, plan: SpsPlan) -> SpsLowProgram {
        CommandCompiler::default()
            .with_sps_fragment(SpsFragment::BranchJoin)
            .with_sps_passes(plan.clone())
            .lower(&Self::fixture_path(name))
            .unwrap_or_else(|error| panic!("lowering {name} ({plan:?}): {error}"))
            .sps_low
    }
}

/* ------------------------ surface & resolution rules ---------------------- */

#[test]
fn cbn_rejects_arguments_and_keeps_unrecognized_annotations_ignored() {
    SourceCase::assert_accepted(SourceCase::check_invariants(&CbnCase::block("@[cbn] 5")));
    SourceCase::assert_accepted(SourceCase::check_invariants(&CbnCase::block(
        "@[cbn_unregistered] (ret 5)",
    )));
    SourceCase::assert_resolve_error_matching(
        SourceCase::check(&CbnCase::block("@[cbn(1)] 5")),
        |error| matches!(error, ResolveError::InvalidCbnMeta { .. }),
    );
}

#[test]
fn partial_stops_at_cbn_boundary() {
    SourceCase::assert_resolve_error_matching(
        SourceCase::check(&CbnCase::block("@[partial] @[cbn] (let x = 0 in x)")),
        |error| matches!(error, ResolveError::PartialPayloadNotBinding(_)),
    );
}

/* -------------------------- closure & kind rejections --------------------- */

#[test]
fn cbn_rejects_free_outer_variables_and_accepts_parameters() {
    SourceCase::assert_rejected(
        SourceCase::check(&CbnCase::closed("let outer = 1 in do r <- @[cbn] (outer); ret ()")),
        TyckDiagnosticCode::Expressivity,
    );
    CbnCase::accept("@[cbn] (fn (x : Int) => x) 1");
}

#[test]
fn cbn_rejects_imports_inside_block() {
    SourceCase::assert_rejected(
        SourceCase::check_with_import(
            &CbnCase::block("@[cbn] (@(import(\"imported.zy\")))"),
            "ret 1",
        ),
        TyckDiagnosticCode::Expressivity,
    );
    SourceCase::assert_rejected(
        SourceCase::check_with_import(
            &CbnCase::block("@[cbn] (let T : VType = @(import(\"imported.zy\")) in 1)"),
            "@(intrinsic(int))",
        ),
        TyckDiagnosticCode::Expressivity,
    );
}

#[test]
fn cbn_rejects_ctype_and_accepts_vtype() {
    CbnCase::reject("@[cbn] (let K = @(intrinsic(ctype)) in 1)", TyckDiagnosticCode::Expressivity);
    CbnCase::reject("@[cbn] (fn (X : @(intrinsic(ctype))) => 1)", TyckDiagnosticCode::Expressivity);
    CbnCase::reject(
        "@[cbn] (def Bad : @(intrinsic(ctype)) = codata | .x : Int end that 1)",
        TyckDiagnosticCode::Expressivity,
    );
    CbnCase::accept("@[cbn] (let K = VType in fn (X : K) => fn (x : X) => x)");
}

#[test]
fn cbn_rejects_escaping_local_def_seals_and_allows_existential_export() {
    CbnCase::reject(
        "@[cbn] (def Box : VType = data | +Mk : Int end that (+Mk(1) : Box))",
        TyckDiagnosticCode::EscapingDeclaration,
    );
    CbnCase::reject(
        "@[cbn] (def Stream : VType = codata | .hd : Int | .tl : Stream end that let fix s : Stream = comatch | .hd => 1 | .tl => s end in s)",
        TyckDiagnosticCode::EscapingDeclaration,
    );
    CbnCase::accept(
        "@[cbn] (def Box : VType = data | +Mk : Int end that ((Box, +Mk(1)) : exists (T : VType) . T))",
    );
}

/* --------------------- types, metadata, and core parity ------------------- */

#[test]
fn cbn_accepts_curried_partial_application_existentials_and_transparent_meta() {
    CbnCase::accept("@[cbn] ((fn (x : Int) (y : Int) => x) 1)");
    CbnCase::accept("@[cbn] ((fn (x : Int) => fn (y : Int) => x) 1 2)");
    CbnCase::accept("@[cbn] (let x : Int64 = 5 in x)");
    CbnCase::accept(
        "@[cbn] (let p : exists (X : VType) . (X * (X -> Int)) = (Int, (42, fn (n : Int) => n)) in let (X, pair) = p in let (v, f) = pair in f v)",
    );
    CbnCase::accept(
        "@[cbn] (let F : VType -> VType = fn (X : VType) => X -> X in let id : F Int = fn x => x in id 7)",
    );
    CbnCase::accept("@[cbn] (@[doc] (@[debug] (@[format] 42)))");
}

#[test]
fn cbn_rejects_cbpv_shifts_and_other_metadata() {
    CbnCase::reject("@[cbn] (ret 5)", TyckDiagnosticCode::Expressivity);
    CbnCase::reject("@[cbn] (do x <- ret 5; ret x)", TyckDiagnosticCode::Expressivity);
    CbnCase::reject("@[cbn] (@[typeof] 5)", TyckDiagnosticCode::Expressivity);
    CbnCase::reject("@[cbn] (_)", TyckDiagnosticCode::MissingAnnotation);
    SourceCase::assert_accepted(SourceCase::check(&CbnCase::block("@[cbn] ((_ : Int))")));
}

/* ---------------------- end-to-end execution fixtures --------------------- */

#[test]
fn non_strict_runs_on_interpreter_and_native_exe() {
    SourceProgram::setup("tests/cbn/non-strict.zy")
        .test_backends([ExecutionTarget::Interpreter, ExecutionTarget::Exe]);
}

#[test]
fn streams_and_lazy_lists_run_on_interpreter_and_native_exe() {
    SourceProgram::setup("tests/cbn/streams.zy")
        .test_backends([ExecutionTarget::Interpreter, ExecutionTarget::Exe]);
}

#[test]
fn monadic_state_proves_cbn_reevaluation() {
    SourceProgram::setup("tests/cbn/effects.zy")
        .test_backends([ExecutionTarget::Interpreter, ExecutionTarget::Exe]);
}

/* --------------------- cross-boundary SPS assertions ---------------------- */

#[derive(Default, Debug)]
struct LowFacts {
    closures: usize,
    continuations: usize,
    open_closures: usize,
    open_continuations: usize,
    blocks: usize,
    indirect_jumps: usize,
    labels: usize,
}

impl LowFacts {
    fn collect(program: &SpsLowProgram) -> Self {
        let mut facts = Self::default();
        Traversal { arena: &program.arena().inner }.run(program.root().into(), &mut facts);
        facts
    }
}

impl Visitor<SpsLow> for LowFacts {
    fn enter(&mut self, node: Node<'_>, _: Edge, occurrence: Occurrence) {
        if occurrence != Occurrence::First {
            return;
        }
        match node {
            | Node::Value(_, Value::Ext(ValueExt::ClosurePackage(_))) => self.closures += 1,
            | Node::Value(_, Value::Ext(ValueExt::Block(_))) => self.blocks += 1,
            | Node::Stack(_, Stack::Ext(StackExt::ContinuationPackage(_))) => {
                self.continuations += 1;
            }
            | Node::Computation(_, Computation::Ext(CompuExt::OpenClosure(_))) => {
                self.open_closures += 1;
            }
            | Node::Computation(_, Computation::Ext(CompuExt::OpenContinuation(_))) => {
                self.open_continuations += 1;
            }
            | Node::Computation(_, Computation::Ext(CompuExt::Jump(_))) => {
                self.indirect_jumps += 1;
            }
            | Node::Computation(_, Computation::Ext(CompuExt::LetLabel(_))) => {
                self.labels += 1;
            }
            | _ => {}
        }
    }
}

#[test]
fn cross_boundary_thunk_is_eliminated_in_sps_low() {
    SourceProgram::setup("tests/cbn/thunk-elim.zy")
        .test_backends([ExecutionTarget::Interpreter, ExecutionTarget::Exe]);

    let unoptimized = LowFacts::collect(&CbnCase::lower("thunk-elim.zy", SpsPlan::None));
    let optimized = LowFacts::collect(&CbnCase::lower("thunk-elim.zy", SpsPlan::Default));

    assert!(
        unoptimized.closures > 0,
        "negative control should retain the cross-boundary thunk closure: {unoptimized:?}"
    );
    assert_eq!(
        optimized.closures, 0,
        "default SPS plan should eliminate the cross-boundary `{{ ret 42 }}` thunk: {optimized:?}"
    );
    assert_eq!(
        optimized.continuations, 0,
        "default SPS plan should eliminate continuations around the thunk: {optimized:?}"
    );
    assert_eq!(
        optimized.indirect_jumps, 0,
        "default SPS plan should eliminate indirect jumps: {optimized:?}"
    );
}

#[test]
fn cbn_codata_stream_fuses_with_consumer_under_specialize() {
    SourceProgram::setup("tests/cbn/stream-fusion.zy")
        .test_backends([ExecutionTarget::Interpreter, ExecutionTarget::Exe]);

    let without_spec = LowFacts::collect(&CbnCase::lower(
        "stream-fusion.zy",
        SpsPlan::Custom(vec![SpsPass::Normalize, SpsPass::Localize]),
    ));
    let with_spec = LowFacts::collect(&CbnCase::lower(
        "stream-fusion.zy",
        SpsPlan::Custom(vec![
            SpsPass::Normalize,
            SpsPass::Localize,
            SpsPass::Specialize,
            SpsPass::Normalize,
        ]),
    ));

    assert!(
        without_spec.closures > 0 && without_spec.labels == 2,
        "negative control should keep the producer/consumer closures and two labels: {without_spec:?}"
    );
    assert_eq!(
        with_spec.closures, 0,
        "specialize should fuse the CBN codata stream with zero closures: {with_spec:?}"
    );
    assert_eq!(
        with_spec.open_closures, 0,
        "specialize should leave zero open closures: {with_spec:?}"
    );
    assert_eq!(
        with_spec.labels, 1,
        "specialize should fuse producer and consumer into one loop label: {with_spec:?}"
    );
    assert!(
        with_spec.indirect_jumps < without_spec.indirect_jumps,
        "specialize should reduce indirect jumps: without={without_spec:?}, with={with_spec:?}"
    );
}
