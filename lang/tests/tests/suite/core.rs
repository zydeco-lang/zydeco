use zydeco_tests::{check_source, e2e_sources};

e2e_sources!({
    comatch => "tests/core/comatch.zy",
    r#const => "tests/core/const.zy",
    direct_closure => "tests/core/direct-closure.zy",
    direct_tuple => "tests/core/direct-tuple.zy",
    dispatch => "tests/core/dispatch.zy",
    explosion => "tests/core/explosion.zy",
    fact => "tests/core/fact.zy",
    fix_closure => "tests/core/fix-closure.zy",
    fn_cmp_ret => "tests/core/fn-cmp-ret.zy",
    hof => "tests/core/hof.zy",
    id => "tests/core/id.zy",
    kont_clone => "tests/core/kont-clone.zy",
    label => "tests/core/label.zy",
    let_stack => "tests/core/let-stack.zy",
    local_normalization => "tests/core/local-normalization.zy",
    literal_pattern => "tests/core/literal-pattern.zy",
    loop_ => "tests/core/loop.zydeco",
    loopy => "tests/core/loopy.zy",
    r#match => "tests/core/match.zy",
    named => "tests/core/named.zy",
    named_mixed => "tests/core/named-mixed.zy",
    named_nested => "tests/core/named-nested.zy",
    named_pattern => "tests/core/named-pattern.zy",
    named_data => "tests/core/named-data.zy",
    named_function => "tests/core/named-function.zy",
    named_codata => "tests/core/named-codata.zy",
    named_pun => "tests/core/named-pun.zy",
    named_tuple => "tests/core/named-tuple.zy",
    nested => "tests/core/nested.zy",
    nested_out => "tests/core/nested-out.zy",
    partial_annotation => "tests/core/partial-annotation.zy",
    pattern_alias => "tests/core/pattern-alias.zy",
    procedures => "tests/core/procedures.zy",
    string_literal => "tests/core/string-literal.zy",
    sum => "tests/core/sum.zy",
    tagged_values => "tests/core/tagged-values.zy",
    triple => "tests/core/triple.zy",
    tuple => "tests/core/tuple.zy",
    tuple_do => "tests/core/tuple-do.zy",
    uniform => "tests/core/uniform.zy",
    value_views => "tests/core/value-views.zy",
    value_views_runtime => "tests/core/value-views-runtime.zy",
    static_composition => "tests/core/static-composition.zy",
    runtime_codata_contract => "tests/core/runtime-codata-contract.zy",
    runtime_package_adapters => "tests/core/runtime-package-adapters.zy",
    runtime_package_callback => "tests/core/runtime-package-callback.zy",
    runtime_package_payload => "tests/core/runtime-package-payload.zy",
});

#[test]
fn callback_constructor_return() {
    use zydeco_cli::RepresentationStrategy;
    use zydeco_tests::utils::{ExecutionTarget, SourceProgram};

    // The two calls to narrow resume different captures. The fixture checks their
    // payloads, caller state and effect order under both return conventions.
    let fixture = "tests/core/callback-constructor-return.zy";
    SourceProgram::setup(fixture).test(ExecutionTarget::Interpreter);
    for &strategy in RepresentationStrategy::ALL {
        SourceProgram::setup(fixture)
            .with_representation(strategy)
            .test_backends([ExecutionTarget::Exe, ExecutionTarget::WasmSps]);
    }
}

mod normalization {
    use std::path::PathBuf;
    use zydeco_cli::CommandCompiler;

    struct Fixture;

    impl Fixture {
        fn sps(name: &str) -> String {
            let path =
                PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../lib/tests/core").join(name);
            CommandCompiler::default()
                .lower(&path)
                .unwrap_or_else(|error| panic!("fixture {name}: {error}"))
                .render_sps_low()
                .lines()
                .filter(|line| !line.starts_with("[function:"))
                .collect::<Vec<_>>()
                .join("\n")
        }
        fn lower_source(body: &str) -> zydeco_cli::BackendProgram {
            let dir = tempfile::tempdir().unwrap();
            let path = dir.path().join("program.zy");
            let std = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../lib/std");
            let source = format!(
                "param (/process; builtin) : @(import(\"{}\")) in\n\
                 let (/numeric) = @(import(\"{}\")) in\n\
                 begin\n\
                 let int = numeric/int that\n\
                 {body}\n\
                 end\n",
                std.join("builtin.zy").display(),
                std.join("primitive/package.zy").display(),
            );
            std::fs::write(&path, source).unwrap();
            CommandCompiler::default()
                .lower(&path)
                .unwrap_or_else(|error| panic!("inline fixture: {error}"))
        }
        fn sps_source(body: &str) -> String {
            Self::lower_source(body)
                .render_sps_low()
                .lines()
                .filter(|line| !line.starts_with("[function:"))
                .collect::<Vec<_>>()
                .join("\n")
        }
    }

    #[test]
    fn shared_callback_returns_require_every_caller_to_match() {
        use zydeco_stackir::low::{
            RepresentationStrategy,
            layout::{CallLayout, JumpSlot},
            syntax::*,
        };

        for (second, selected) in [
            ("+Good(y) => ! process/exit y", true),
            (
                "+Good(_) => match b | +Bad() => ! process/exit 3 | +Good(y) => ! process/exit y end",
                false,
            ),
        ] {
            let body = format!(
                r#"let Result = data | +Bad : Unit | +Good : Int end that
                let ! read (n : Int64) : Ret Result =
                  ! numeric/int64/to_int (Ret Result) n {{ ret +Bad() }} {{ fn x => ret +Good(x) }}
                in
                do a <- ! read 1;
                match a
                | +Bad() => ! process/exit 1
                | +Good(x) =>
                  do b <- ! read 2;
                  match b | +Bad() => ! process/exit 2 | {second} end
                end"#,
            );
            let program = Fixture::lower_source(&body).sps_low;
            let arena = &program.arena().inner;
            let layout = CallLayout::new(&program, &RepresentationStrategy::Local).unwrap();
            let count = arena
                .values
                .iter()
                .filter(|(_, value)| {
                    let Value::Ext(ValueExt::Block(block)) = value else { return false };
                    layout.entry_abi(block.entry).is_split()
                })
                .count();
            assert_eq!(count, if selected { 2 } else { 0 }, "{second}");
            // Even with the same constructor patterns, these callers resume different bodies.
            let mut split_returns = 0;
            for (_, compu) in arena.compus.iter() {
                if let Computation::Ext(CompuExt::Jump(jump)) = compu {
                    assert_eq!(layout.direct_return(jump.argument), None, "{second}");
                    split_returns += usize::from(matches!(
                        layout.jump_abi(jump.argument).slots().next(),
                        Some(JumpSlot::EncodedCtorTag(_))
                    ));
                }
            }
            assert_eq!(split_returns, if selected { 2 } else { 0 }, "{second}");
        }
    }

    #[test]
    fn direct_eliminations_remove_closure_and_continuation_packages() {
        for name in ["direct-closure.zy", "direct-tuple.zy", "comatch.zy", "match.zy"] {
            let sps = Fixture::sps(name);
            assert_eq!(sps.matches("<extern:exit/1>").count(), 1, "{name}: {sps}");
            if name == "direct-closure.zy" {
                assert!(sps.contains("<extern:exit/1> arg(0) :: •"), "{name}: {sps}");
            }
            assert!(!sps.contains("pack-closure("), "{name}: {sps}");
            assert!(!sps.contains("pack-continuation("), "{name}: {sps}");
        }
    }

    /// Jumps to procedure labels, `jump p ! S`, which carry no administrative word.
    fn label_jumps(sps: &str) -> usize {
        sps.split("jump ")
            .skip(1)
            .filter(|rest| rest.split_once(" ! ").is_some_and(|(target, _)| !target.contains('(')))
            .count()
    }

    #[test]
    fn local_reductions_preserve_shared_bodies_and_remove_dead_branch_dependencies() {
        // Small shared helpers inline and constant-fold completely while dropping dead branches.
        let sps = Fixture::sps("local-normalization.zy");
        assert!(sps.contains("<extern:exit/1> arg(0) :: •"), "{sps}");
        assert!(!sps.contains("pack-closure("), "{sps}");
        assert!(!sps.contains("pack-continuation("), "{sps}");
        assert!(!sps.contains("<extern:int_add/2>"), "{sps}");
        assert!(!sps.contains("<extern:int_mul/2>"), "{sps}");

        // Oversized shared helpers stay shared as a single closed label with zero closure packages.
        let sps = Fixture::sps_source(
            "let shared : Thk (Int -> Ret Int) = { fn x =>
               do a <- ! int/add x 1;
               do b <- ! int/add a x;
               do c <- ! int/add b a;
               do d <- ! int/add c b;
               do e <- ! int/add d c;
               do f <- ! int/add e d;
               do g <- ! int/add f e;
               ! int/add g f
             } that
             do first <- ! shared 1;
             do second <- ! shared first;
             ! process/exit second",
        );
        assert_eq!(sps.matches("closed label ").count(), 1, "{sps}");
        assert_eq!(label_jumps(&sps), 2, "{sps}");
        assert!(!sps.contains("pack-closure("), "{sps}");
        assert!(!sps.contains("open-closure "), "{sps}");
    }

    #[test]
    fn procedures_replace_shared_closures_and_share_their_frame_when_they_can() {
        // Small non-recursive `dispatch.zy` inlines and folds completely.
        let sps = Fixture::sps("dispatch.zy");
        assert!(sps.contains("<extern:exit/1> arg(0) :: •"), "dispatch.zy: {sps}");
        assert!(!sps.contains("pack-closure("), "dispatch.zy: {sps}");
        assert!(!sps.contains("pack-continuation("), "dispatch.zy: {sps}");

        // In `procedures.zy`, small helpers `scale` and `finish` inline while larger `dispatch`
        // localizes to a single closed label with zero closure packages.
        let sps = Fixture::sps("procedures.zy");
        assert_eq!(sps.matches("closed label ").count(), 1, "procedures.zy: {sps}");
        assert_eq!(label_jumps(&sps), 2, "procedures.zy: {sps}");
        assert!(!sps.contains("pack-closure("), "procedures.zy: {sps}");

        // Oversized shared closures still localize into closed labels across continuations and
        // local labels within the same frame.
        let sps = Fixture::sps_source(
            "def Choice = data | +Left : Int | +Right : Int end that
             def ! dispatch : Choice -> Int -> Ret Int = fn (choice : Choice) (offset : Int) =>
               let finish : Thk (Int -> Ret Int) = { fn x =>
                 do a <- ! int/add x offset;
                 do b <- ! int/add a x;
                 do c <- ! int/add b a;
                 do d <- ! int/add c b;
                 do e <- ! int/add d c;
                 do f <- ! int/add e d;
                 do g <- ! int/add f e;
                 ! int/add g f
               } in
               match choice
               | +Left(x) => ! finish x
               | +Right(x) =>
                 do doubled <- ! int/mul x 2;
                 ! finish doubled
               end that
             let factor = 3 that
             let scale : Thk (Int -> Ret Int) = { fn x =>
               do a <- ! int/mul x factor;
               do b <- ! int/add a factor;
               do c <- ! int/add b a;
               do d <- ! int/add c b;
               do e <- ! int/add d c;
               do f <- ! int/add e d;
               do g <- ! int/add f e;
               ! int/add g f
             } that
             do first <- ! scale 2;
             do second <- ! scale first;
             do left <- ! dispatch (+Left(5) : Choice) 1;
             do right <- ! dispatch (+Right(5) : Choice) 1;
             do total <- ! int/add second left;
             do total <- ! int/add total right;
             ! process/exit total",
        );
        assert_eq!(sps.matches("closed label ").count(), 2, "{sps}");
        assert_eq!(
            sps.lines().filter(|line| line.trim_start().starts_with("label ")).count(),
            1,
            "{sps}"
        );
        assert_eq!(label_jumps(&sps), 6, "{sps}");
        assert!(!sps.contains("pack-closure("), "{sps}");
    }

    #[test]
    fn bounded_fix_lifting_localizes_small_captures_and_keeps_large_captures_as_closures() {
        let sps = Fixture::sps("fix-closure.zy");
        // `open_stream` captures 1 runtime variable (`step`) under an escaping thunk, which fits
        // the cross-closure lifting budget and lowers to a closed recursive label.
        assert!(sps.contains("closed rec label open_stream["), "{sps}");
        assert!(sps.contains("jump open_stream["), "{sps}");
        // `heavy_stream` captures 3 runtime variables (`step`, `bonus`, `bias`) under an escaping
        // thunk, exceeding the budget and remaining a self-referential closure block.
        assert_eq!(sps.matches("block [__fix_code__").count(), 1, "{sps}");
        assert!(sps.contains("let heavy_stream["), "{sps}");
        assert!(sps.contains("open-closure heavy_stream#cap["), "{sps}");
        // `closed_stream` (value-closed) and `sum_steps` both contify to closed recursive labels.
        assert!(sps.contains("closed rec label closed_stream["), "{sps}");
        assert!(sps.contains("jump closed_stream["), "{sps}");
        assert!(sps.contains("closed rec label sum_steps["), "{sps}");
        // Single-capture continuation environments pass their variable directly without a 1-tuple.
        assert!(sps.contains("environment: acc'#cap["), "{sps}");
        assert!(!sps.contains("environment: (acc'#cap["), "{sps}");
        assert!(sps.contains("arg(acc'["), "{sps}");
        assert!(!sps.contains("arg((acc'["), "{sps}");
    }
}

// `iota` exports a lazy value rather than exiting, so it is checked, not run.
check_source!(iota, "tests/core/iota.zy");

#[test]
fn interpreter_list_sharing() {
    use zydeco_tests::utils::{ExecutionTarget, SourceProgram};

    // Retain issue #71's source reproducer, including the empty and singleton boundaries.
    // The dynamics syntax unit tests guard the cost invariant without a time limit.
    for length in [0, 1, 1500] {
        SourceProgram::setup("tests/core/interpreter-list-sharing.zy")
            .with_args([length.to_string()])
            .test_io(ExecutionTarget::Interpreter, &format!("{length}\n"), 0);
    }
}

// `loop.zy` and `looping.zy` never terminate when run, so the session crate
// only checks them and emits native assembly.
//
// `fail-annotation.zy`, `fail-unbound.zy`, and `warn-unattached-text.zy` are
// negative fixtures driven by the CLI diagnostic-rendering tests.

mod gc_stress {
    use zydeco_tests::utils::{ExecutionTarget, SourceProgram};

    fn program() -> SourceProgram {
        SourceProgram::setup("tests/core/gc-stress.zy")
    }

    #[test]
    fn exe() {
        program().test(ExecutionTarget::Exe);
    }

    #[test]
    fn wasm_sps() {
        program().test(ExecutionTarget::WasmSps);
    }
}
