use std::{
    path::PathBuf,
    process::{Command, Output},
};
use zydeco_cli::{CommandCompiler, SpsFragment, SpsPlan, SpsSelection};

struct Fixture {
    directory: tempfile::TempDir,
    workspace: PathBuf,
    source: PathBuf,
}

impl Fixture {
    fn new(body: &str) -> Self {
        let directory = tempfile::tempdir().unwrap();
        let source = directory.path().join("program.zy");
        let fixture = Self {
            directory,
            workspace: PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(".."),
            source,
        };
        std::fs::write(fixture.source(), format!(
            "param (/system; /process; /memory_ops; /OS; /Ret; /Thk; /Addr; /Int8; /Int16; /Int32; /Int64; /Int; /UInt8; /UInt16; /UInt32; /UInt64; /UInt; /Float32; /Float64) : @(import(\"{}\")) in let (/memory; /scalar) = memory_ops in let (/numeric) = @(import(\"{}\")) in {body}\n",
            fixture.workspace.join("lib/std/builtin.zy").display(),
            fixture.workspace.join("lib/std/primitive/package.zy").display(),
        )).unwrap();
        fixture
    }

    fn source(&self) -> PathBuf {
        self.source.clone()
    }

    fn with_source(relative: &str) -> Self {
        let workspace = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("..");
        Self {
            directory: tempfile::tempdir().unwrap(),
            source: workspace.join(relative),
            workspace,
        }
    }
    fn build_dir(&self) -> PathBuf {
        self.directory.path().join("build")
    }

    fn build(&self, selection: &str, target: &str, extra: &[&str]) -> Output {
        Command::new(env!("CARGO_BIN_EXE_zydeco"))
            .current_dir(&self.workspace)
            .arg("build")
            .arg(self.source())
            .args(["--target", target, "--sps-passes", selection, "--runtime-dir"])
            .arg(self.workspace.join("runtime"))
            .arg("--build-dir")
            .arg(self.build_dir())
            .args(extra)
            .output()
            .unwrap()
    }

    fn execute(&self, selection: &str, target: &str) -> Output {
        self.execute_options(selection, target, &[])
    }

    fn execute_options(&self, selection: &str, target: &str, extra: &[&str]) -> Output {
        if target == "exe" {
            let extra = extra.iter().copied().chain(["--execute"]).collect::<Vec<_>>();
            return self.build(selection, target, &extra);
        }
        let compiled = self.build(selection, target, extra);
        Self::assert_success(&compiled);
        let module = self
            .build_dir()
            .join(format!("{}.sps.wasm", self.source.file_stem().unwrap().to_string_lossy()));
        zydeco_cli::execution::wasm_command(&module).unwrap().output().unwrap()
    }

    fn assert_success(output: &Output) {
        assert!(output.status.success(), "{}", String::from_utf8_lossy(&output.stderr));
    }

    fn arithmetic() -> Self {
        Self::new("do value <- ! numeric/int/add 20 22; ! process/exit 0")
    }
}

#[test]
fn discovery_and_expansion_need_no_source_file() {
    let output = Command::new(env!("CARGO_BIN_EXE_zydeco")).arg("passes").output().unwrap();
    Fixture::assert_success(&output);
    let text = String::from_utf8(output.stdout).unwrap();
    assert!(text.contains("normalize:"));
    assert!(text.contains("localize:"));
    assert!(text.contains("specialize:"));
    assert!(text.contains("contify:"));
    for fragment in SpsFragment::ALL {
        assert!(text.contains(&format!("{fragment}: {}", fragment.description())), "{text}");
    }
    for plan in
        ["default", "none", "normalize,normalize", "normalize,localize", "specialize,contify"]
    {
        let output = Command::new(env!("CARGO_BIN_EXE_zydeco"))
            .args(["passes", "--sps-passes", plan])
            .output()
            .unwrap();
        Fixture::assert_success(&output);
        let text = String::from_utf8(output.stdout).unwrap();
        let plan = plan.parse::<SpsPlan>().unwrap();
        assert_eq!(text, SpsSelection { plan, ..SpsSelection::default() }.explain());
    }
    for &fragment in SpsFragment::ALL {
        let output = Command::new(env!("CARGO_BIN_EXE_zydeco"))
            .args(["passes", "--sps-fragment", fragment.name()])
            .output()
            .unwrap();
        Fixture::assert_success(&output);
        let text = String::from_utf8(output.stdout).unwrap();
        assert_eq!(text, SpsSelection { fragment, plan: SpsPlan::Default }.explain());
    }
}

#[test]
fn rejected_selections_stop_before_source_loading_or_artifact_creation() {
    let fixture = Fixture::arithmetic();
    std::fs::remove_file(fixture.source()).unwrap();
    for (plan, diagnostic) in [
        ("", "empty SPS pass selection"),
        ("normalize,missing", "position 2"),
        ("normalize,", "empty SPS pass at position 2"),
        ("normalize(limit=2)", "unknown SPS pass"),
        ("normalize,none", "selects a complete plan"),
        ("stack-analysis", "unknown SPS pass"),
    ] {
        let output = fixture.build(plan, "exe", &[]);
        assert!(!output.status.success());
        let text = String::from_utf8_lossy(&output.stderr);
        assert!(text.contains(diagnostic), "{plan}: {text}");
        assert!(!text.contains("panicked"));
        assert!(!text.contains("No such file"));
        assert!(!fixture.build_dir().exists());
    }
    let output = fixture.build("default", "exe", &["--sps-fragment", "cps"]);
    assert!(!output.status.success());
    let text = String::from_utf8_lossy(&output.stderr);
    assert!(text.contains("invalid value 'cps' for '--sps-fragment <FRAGMENT>'"), "{text}");
    assert!(!fixture.build_dir().exists());
    for command in ["run", "check"] {
        for (option, value) in [("--sps-passes", "none"), ("--sps-fragment", "dup")] {
            let output = Command::new(env!("CARGO_BIN_EXE_zydeco"))
                .arg(command)
                .arg(fixture.source())
                .args([option, value])
                .output()
                .unwrap();
            assert!(!output.status.success());
            assert!(
                String::from_utf8_lossy(&output.stderr)
                    .contains(&format!("unexpected argument '{option}'")),
                "{command} {option}"
            );
        }
    }
}

#[test]
fn inspection_preserves_the_selected_program_and_pass_order() {
    let fixture = Fixture::with_source("lib/tests/core/dispatch.zy");
    for &fragment in SpsFragment::ALL {
        let options = ["--sps-fragment", fragment.name()];
        for selection in ["default", "none", "localize,normalize,normalize"] {
            let normal = fixture.build(selection, "zir", &options);
            Fixture::assert_success(&normal);
            let observed = fixture.build(
                selection,
                "zir",
                &[
                    "--sps-fragment",
                    fragment.name(),
                    "--trace-passes",
                    "--verify-passes",
                    "--dump-passes",
                ],
            );
            Fixture::assert_success(&observed);
            assert_eq!(observed.stdout, normal.stdout, "{fragment} {selection}");

            let plan = selection.parse::<SpsPlan>().unwrap();
            let trace = String::from_utf8(observed.stderr).unwrap();
            let events = trace
                .lines()
                .filter_map(|line| {
                    let (event, _) = line.split_once(" (invocation 1)")?;
                    Some(event.to_owned())
                })
                .collect::<Vec<_>>();
            let expected = plan
                .passes()
                .iter()
                .enumerate()
                .flat_map(|(i, pass)| {
                    let location = format!("SPS {pass}[{}]", i + 1);
                    [format!("before {location}"), format!("after {location}")]
                })
                .collect::<Vec<_>>();
            assert_eq!(events, expected, "{trace}");
            if selection == "none" {
                assert!(trace.is_empty());
            } else {
                assert!(trace.lines().count() > events.len(), "missing IR dumps");
            }
        }
    }
}

#[test]
fn verified_localization_hands_procedures_to_later_passes() {
    // Keep `shared` above the multi-use inlining budget so the first `normalize` leaves it bound
    // for `localize`, which then hands a `LetProc` to the second `normalize`.
    let fixture = Fixture::new(
        "let shared : Thk (Int -> Ret Int) = { fn x =>
            do a <- ! numeric/int/add x 1;
            do b <- ! numeric/int/add a x;
            do c <- ! numeric/int/add b a;
            do d <- ! numeric/int/add c b;
            do e <- ! numeric/int/add d c;
            do f <- ! numeric/int/add e d;
            do g <- ! numeric/int/add f e;
            ! numeric/int/add g f
        } in
        do first <- ! shared 1;
        do second <- ! shared first;
        ! process/exit second",
    );
    let inspected = fixture.build(
        "normalize,localize,normalize",
        "zir",
        &["--trace-passes", "--verify-passes"],
    );
    Fixture::assert_success(&inspected);
    let trace = String::from_utf8_lossy(&inspected.stderr);
    assert!(trace.contains("after SPS localize[2] (invocation 1)"), "{trace}");
    // The second call waits for the first inside a continuation, so the label is closed.
    let low = String::from_utf8_lossy(&inspected.stdout);
    assert!(low.contains("closed label "), "{low}");
    assert!(!low.contains("pack-closure("), "{low}");
}

#[test]
fn changing_command_selection_produces_independent_frozen_backend_products() {
    let fixture = Fixture::arithmetic();
    let mut compiler = CommandCompiler::default();
    let original = compiler.lower(&fixture.source()).unwrap();
    let original_size = original.sps_low.arena().inner.compus.len();
    compiler = compiler.with_sps_passes(SpsPlan::None);
    let unoptimized = compiler.lower(&fixture.source()).unwrap();
    assert_eq!(unoptimized.sps_passes(), &SpsPlan::None);
    assert!(unoptimized.sps_low.arena().inner.compus.len() > original_size);
    compiler = compiler.with_sps_passes(SpsPlan::Default);
    let again = compiler.lower(&fixture.source()).unwrap();
    assert_eq!(again.sps_passes(), &SpsPlan::Default);
    assert_eq!(again.sps_low.arena().inner.compus.len(), original_size);
    assert_eq!(original.sps_low.arena().inner.compus.len(), original_size);
    for &fragment in SpsFragment::ALL {
        compiler = compiler.with_sps_fragment(fragment);
        let lowered = compiler.lower(&fixture.source()).unwrap();
        assert_eq!(lowered.sps_fragment(), fragment);
        assert_eq!(lowered.sps_low.fragment(), fragment);
    }
    assert_eq!(original.sps_fragment(), SpsFragment::BranchJoin);
}

#[test]
fn every_build_target_accepts_the_sps_selection() {
    let fixture = Fixture::arithmetic();
    for target in ["zir", "wasm-sps"] {
        Fixture::assert_success(&fixture.build("none", target, &[]));
        for fragment in SpsFragment::ALL {
            let fragment = fragment.to_string();
            Fixture::assert_success(&fixture.build("none", target, &["--sps-fragment", &fragment]));
        }
    }
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn selected_sequences_preserve_sharing_effects_and_results_across_backends() {
    let fixture = Fixture::new(
        r#"
! system/stdio/write_line "before" {
  do value <- ! numeric/int/add 20 22;
  do first <- ! numeric/int/to_string value;
  ! system/stdio/write_line first {
    do second <- ! numeric/int/to_string value;
    ! system/stdio/write_line second { ! process/exit 0 }
  }
}
"#,
    );
    let reference = Command::new(env!("CARGO_BIN_EXE_zydeco"))
        .arg("run")
        .arg(fixture.source())
        .output()
        .unwrap();
    Fixture::assert_success(&reference);
    assert_eq!(reference.stdout, b"before\n42\n42\n");
    for fragment in SpsFragment::ALL.iter().map(ToString::to_string) {
        for plan in ["default", "none", "normalize,normalize"] {
            // Both executable targets run the lowered program with host effects.
            for target in ["wasm-sps", "exe"] {
                let output = fixture.execute_options(plan, target, &["--sps-fragment", &fragment]);
                Fixture::assert_success(&output);
                assert_eq!(output.stdout, reference.stdout, "{fragment}/{plan}/{target}");
            }
        }
    }
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn continuation_preserves_capture_order_and_caller_suffix() {
    use zydeco_cli::{
        BackendProgram, BuildLifetime, BuildOptions, RepresentationStrategy, SpsInspection,
    };
    use zydeco_stackir::low::{
        layout::CallLayout,
        syntax::{EntryParameters, EntryRole, Value, ValueExt, ValuePattern},
    };

    // The recursive return saves x and y above the caller waiting for answer.
    // Swapping the captures changes 543 to 453. The caller also controls the
    // division between the two writes, so a trap must suppress just the newline.
    let branches = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../lib/std/text/branches.zy");
    let fixture = Fixture::new(&format!(
        r#"
let fix combine (r : Int) (x : Int) (y : Int) (n : Int) : Ret Int =
  ! numeric/int/eq (Ret Int) n 0 {{ ret r }} {{
    do prev <- ! numeric/int/sub n 1;
    do resumed <- ! combine r x y prev;
    do tens <- ! numeric/int/mul x 10;
    do hundreds <- ! numeric/int/mul y 100;
    do partial <- ! numeric/int/add resumed tens;
    ! numeric/int/add partial hundreds
  }}
in
let (/string) = @(import({branches:?})) in
let ! read (i : Int) : Ret Int =
  ! system/args/at (Ret Int) i {{ ret 0 }} {{ fn arg =>
    ! string/parse_int (Ret Int) arg {{ ret 0 }} {{ fn value => ret value }}
  }}
in
do r <- ! read 0;
do x <- ! read 1;
do y <- ! read 2;
do caller <- ! read 3;
do answer <- ! combine r x y 1;
! system/stdio/write_int answer {{
  do unused <- ! numeric/int/div answer caller;
  ! system/stdio/write_line "" {{ ! process/exit caller }}
}}
"#
    ));
    let references = [
        (["3", "4", "5", "19"], 19, "543\n", ""),
        (["3", "5", "4", "0"], 1, "453", "integer division by zero"),
    ]
    .map(|(args, code, stdout, error)| {
        let output = Command::new(env!("CARGO_BIN_EXE_zydeco"))
            .arg("run")
            .arg(fixture.source())
            .arg("--")
            .args(args)
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(code), "{args:?}: {output:?}");
        assert_eq!(output.stdout, stdout.as_bytes(), "{args:?}");
        assert_eq!(String::from_utf8_lossy(&output.stderr).trim(), error, "{args:?}");
        (args, output)
    });

    let options = BuildOptions::host(fixture.build_dir(), fixture.workspace.join("runtime"))
        .unwrap()
        .with_lifetime(BuildLifetime::Disposable);
    let check_outputs = |backend: &BackendProgram, case: &str| {
        let native = backend.emit_native(options.architecture, options.operating_system).unwrap();
        let exe =
            options.link_native("program", &native.object, &native.foreign_libraries).unwrap();
        let wasm = options.link_wasm("program", &backend.emit_wasm_sps().unwrap()).unwrap();
        for (args, reference) in &references {
            for (target, mut command) in [
                ("exe", Command::new(exe.path())),
                ("wasm-sps", zydeco_cli::execution::wasm_command(wasm.path()).unwrap()),
            ] {
                let output = command.args(args).output().unwrap();
                let case = format!("{case}/{target}/{args:?}");
                assert_eq!(output.status.code(), reference.status.code(), "{case}: {output:?}");
                assert_eq!(output.stdout, reference.stdout, "{case}");
                let error =
                    output.stderr.strip_prefix(b"Zydeco runtime: ").unwrap_or(&output.stderr);
                assert_eq!(error, reference.stderr, "{case}");
            }
        }
    };

    let executable = CommandCompiler::default().executable(&fixture.source()).unwrap();
    for &fragment in SpsFragment::ALL {
        for plan in [SpsPlan::Default, SpsPlan::None] {
            let selection = SpsSelection { fragment, plan };
            let mut backend = BackendProgram::lower_with_selection(
                executable.clone(),
                &selection,
                SpsInspection { verify: true, ..Default::default() },
            )
            .unwrap();
            // Check this particular continuation. Reading the arguments also creates
            // continuations with multiple captures, even before combine runs.
            let arena = backend.sps_low.arena();
            let entry = arena
                .inner
                .values
                .iter()
                .find_map(|(_, value)| {
                    let Value::Ext(ValueExt::Block(block)) = value else { return None };
                    let EntryParameters::Continuation { result, .. } = block.entry else {
                        return None;
                    };
                    let ValuePattern::Var(def) = arena.inner.vpats[result] else { return None };
                    (arena.admin.defs[def].as_str() == "resumed").then_some(block.entry)
                })
                .expect("recursive return must still bind resumed");
            for &policy in RepresentationStrategy::ALL {
                let case = format!("{fragment}/{}/{policy}", selection.plan);
                backend = backend.with_representation(policy);
                let layout = CallLayout::new(&backend.sps_low, &policy).unwrap();
                let abi = layout.entry_abi(entry);
                let captures = abi.bindings().filter(|(role, _)| *role == EntryRole::Environment);
                let expected = if policy == RepresentationStrategy::Boxed { 1 } else { 2 };
                assert_eq!(captures.count(), expected, "{case}");
                check_outputs(&backend, &case);
            }
        }
    }
}

#[test]
fn wasm_preserves_live_continuations_across_stack_growth_and_reuse() {
    let fixture = Fixture::new(
        r#"
let fix sum (n : Int) : Ret Int =
  ! numeric/int/eq (Ret Int) n 0 { ret 0 } {
    do prev <- ! numeric/int/sub n 1;
    do rest <- ! sum prev;
    ! numeric/int/add rest n
  }
in
do first <- ! sum 10000;
do second <- ! sum 5000;
do answer <- ! numeric/int/sub first second;
! system/stdio/write_int answer { ! process/exit 0 }
"#,
    );
    for fragment in SpsFragment::ALL {
        let output = fixture.execute_options(
            "default",
            "wasm-sps",
            &["--verify-passes", "--sps-fragment", fragment.name()],
        );
        Fixture::assert_success(&output);
        assert_eq!(output.stdout, b"37502500", "{fragment}");
    }
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn runtime_constructor_bindings_work_with_and_without_normalization() {
    let fixture = Fixture::new(
        r#"
let Wrapped = data | +Wrap : Int end in
let val unwrap (wrapped : Wrapped) : Int =
  let +Wrap(value) = wrapped in value
in
do wrapped <- ret (+Wrap(37) : Wrapped);
! process/exit (unwrap wrapped)
"#,
    );
    for fragment in SpsFragment::ALL.iter().map(ToString::to_string) {
        for plan in ["none", "default", "normalize,normalize"] {
            for target in ["wasm-sps", "exe"] {
                let extra = ["--verify-passes", "--sps-fragment", &fragment];
                let output = fixture.execute_options(plan, target, &extra);
                assert_eq!(
                    output.status.code(),
                    Some(37),
                    "{fragment}/{plan}/{target}: {}",
                    String::from_utf8_lossy(&output.stderr)
                );
            }
        }
    }
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn nested_constructor_patterns_work_with_and_without_normalization() {
    let fixture = Fixture::with_source("lib/tests/core/nested-constructor-patterns.zy");
    for fragment in SpsFragment::ALL.iter().map(ToString::to_string) {
        for plan in ["none", "default", "normalize,normalize"] {
            for target in ["wasm-sps", "exe"] {
                let extra = ["--verify-passes", "--sps-fragment", &fragment];
                let output = fixture.execute_options(plan, target, &extra);
                Fixture::assert_success(&output);
                assert!(output.stdout.is_empty(), "{fragment}/{plan}/{target}");
            }
        }
    }
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn selected_sequences_keep_unused_traps_between_effects() {
    let fixture = Fixture::new(
        r#"
let fix divide (x : Int) (y : Int) : Ret Int = ! numeric/int/div x y in
! system/stdio/write_line "before" {
  do unused <- ! divide 7 0;
  ! system/stdio/write_line "after" { ! process/exit 0 }
}

"#,
    );
    for fragment in SpsFragment::ALL.iter().map(ToString::to_string) {
        for plan in ["default", "none", "normalize,normalize"] {
            for target in ["wasm-sps", "exe"] {
                let output = fixture.execute_options(plan, target, &["--sps-fragment", &fragment]);
                let case = format!("{fragment}/{plan}/{target}");
                assert!(!output.status.success(), "{case}");
                assert_eq!(output.stdout, b"before\n", "{case}");
                let error = String::from_utf8_lossy(&output.stderr);
                assert!(error.contains("integer division by zero"), "{case}: {error}");
                assert!(!error.contains("panicked"), "{case}: {error}");
            }
        }
    }
}

#[test]
fn unoptimized_numeric_imports_match_primitive_execution() {
    let mut cases = Vec::new();
    for ty in
        ["Int8", "Int16", "Int32", "Int64", "Int", "UInt8", "UInt16", "UInt32", "UInt64", "UInt"]
    {
        for operation in ["add", "sub", "mul", "div", "mod"] {
            cases.push((ty, operation, "20", "3"));
        }
    }
    for ty in ["Float32", "Float64"] {
        for operation in ["add", "sub", "mul", "div"] {
            cases.push((ty, operation, "20.0", "3.0"));
        }
    }
    cases.extend([
        ("Int64", "add", "9223372036854775807", "1"),
        ("Int64", "div", "-9223372036854775808", "-1"),
        ("Int64", "mod", "-9223372036854775808", "-1"),
        ("UInt64", "sub", "0", "1"),
        ("UInt64", "add", "18446744073709551615", "1"),
        ("UInt64", "div", "18446744073709551615", "2"),
        ("Int8", "add", "127", "1"),
        ("Int16", "sub", "-32768", "1"),
        ("Int32", "mul", "1073741824", "4"),
        ("Int", "add", "4611686018427387903", "1"),
        ("Int", "div", "-4611686018427387904", "-1"),
        ("Int", "mod", "-4611686018427387904", "-1"),
        ("Int", "div", "-20", "3"),
        ("Int", "mod", "-20", "3"),
        ("UInt8", "sub", "0", "1"),
        ("UInt16", "mul", "32768", "2"),
        ("UInt32", "add", "4294967295", "1"),
        ("UInt", "add", "9223372036854775807", "1"),
        ("UInt", "div", "9223372036854775807", "2"),
        ("UInt", "sub", "0", "1"),
        ("Float32", "add", "0.1", "0.2"),
        ("Float64", "add", "0.1", "0.2"),
        ("Float32", "add", "-0.0", "-0.0"),
        ("Float64", "add", "-0.0", "-0.0"),
        ("Float32", "div", "1.0", "0.0"),
        ("Float64", "div", "0.0", "0.0"),
    ]);
    for cases in cases.chunks(24) {
        let body = cases.iter().rev().fold(
            "! process/exit 0".to_owned(),
            |tail, (ty, operation, first, second)| {
                let group = ty.to_lowercase();
                format!("do value <- ! numeric/{group}/{operation} ({first} : {ty}) ({second} : {ty}); do text <- ! numeric/{group}/to_string value; ! system/stdio/write_line text {{ {tail} }}")
            },
        );
        let fixture = Fixture::new(&body);
        let reference = Command::new(env!("CARGO_BIN_EXE_zydeco"))
            .arg("run")
            .arg(fixture.source())
            .output()
            .unwrap();
        Fixture::assert_success(&reference);
        for target in ["wasm-sps", "exe"] {
            if target == "exe" && !cfg!(any(target_os = "linux", target_os = "macos")) {
                continue;
            }
            for plan in ["default", "none"] {
                let output = fixture.execute(plan, target);
                Fixture::assert_success(&output);
                assert_eq!(output.stdout, reference.stdout, "{plan}/{target}");
            }
        }
    }
}

#[test]
fn unoptimized_integer_zero_divisors_fail_before_the_continuation() {
    for target in ["wasm-sps", "exe"] {
        if target == "exe" && !cfg!(any(target_os = "linux", target_os = "macos")) {
            continue;
        }
        for ty in [
            "Int8", "Int16", "Int32", "Int64", "Int", "UInt8", "UInt16", "UInt32", "UInt64", "UInt",
        ] {
            for (operation, diagnostic) in
                [("div", "integer division by zero"), ("mod", "integer remainder by zero")]
            {
                let group = ty.to_lowercase();
                let fixture = Fixture::new(&format!(
                    "do unused <- ! numeric/{group}/{operation} (7 : {ty}) (0 : {ty}); ! process/exit 0"
                ));
                let output = fixture.execute("none", target);
                assert!(!output.status.success(), "{ty}/{operation}/{target}");
                assert!(output.stdout.is_empty());
                assert!(String::from_utf8_lossy(&output.stderr).contains(diagnostic));
            }
        }
    }
}

#[test]
fn address_offsets_lower_without_host_calls_and_preserve_wrapping() {
    use zydeco_stackir::low::syntax::{Computation, ExternalFunction, Value};
    use zydeco_syntax::{BuiltinValueRole, HostOp};

    let fixture = Fixture::new(
        r#"
let fail = { fn (_ : Int) => ! process/exit 41 } in
! memory/allocate OS 16 8 fail {
  fn base =>
    do null <- ! memory/null;
    do before_null <- ! memory/offset null (-1);
    do wrapped <- ! memory/offset before_null 1;
    ! memory/store_addr OS base wrapped {
      ! scalar/uint64/load_le OS base {
        fn bits =>
          ! numeric/uint64/eq OS bits (0 : UInt64) {
            do after <- ! memory/offset base 9;
            do inside <- ! memory/offset after (-8);
            ! scalar/uint8/store_le OS inside (42 : UInt8) {
              do expected <- ! memory/offset base 1;
              ! scalar/uint8/load_le OS expected {
                fn value =>
                  ! memory/free OS base 16 8 fail {
                    ! numeric/uint8/eq OS value (42 : UInt8)
                      { ! process/exit 0 } { ! process/exit 42 }
                  }
              }
            }
          } { ! process/exit 43 }
      }
    }
}
"#,
    );
    let reference = Command::new(env!("CARGO_BIN_EXE_zydeco"))
        .arg("run")
        .arg(fixture.source())
        .output()
        .unwrap();
    Fixture::assert_success(&reference);
    for selection in ["none", "default", "normalize,normalize"] {
        let compiler = CommandCompiler::default().with_sps_passes(selection.parse().unwrap());
        let backend = compiler.lower(&fixture.source()).unwrap();
        let arena = &backend.sps_low.arena().inner;
        assert!(arena.values.iter().any(|(_, value)| matches!(value, Value::AddrOffset(_))));
        assert!(!arena.compus.iter().any(|(_, compu)| matches!(
            compu,
            Computation::ExternCall(call)
                if call.function
                    == ExternalFunction::Host(HostOp::Builtin(BuiltinValueRole::MemoryOffset))
        )));
        for target in ["exe", "wasm-sps"] {
            Fixture::assert_success(&fixture.execute(selection, target));
        }
    }
}

#[test]
fn known_zero_address_offset_disappears() {
    use zydeco_stackir::low::syntax::Value;
    let fixture = Fixture::new(
        r#"
let fail = { fn (_ : Int) => ! process/exit 41 } in
! memory/allocate OS 8 8 fail {
  fn base =>
    let offset = memory/offset in
    do same <- ! offset base 0;
    do same <- ! offset same 0;
    ! scalar/uint64/store_le OS same (42 : UInt64) {
      ! memory/free OS base 8 8 fail { ! process/exit 0 }
    }
}
"#,
    );
    let backend = CommandCompiler::default().lower(&fixture.source()).unwrap();
    assert!(
        !backend
            .sps_low
            .arena()
            .inner
            .values
            .iter()
            .any(|(_, value)| matches!(value, Value::AddrOffset(_)))
    );
}

#[test]
fn scalar_memory_repeated_builtin_loads_keep_independent_observations() {
    let fixture = Fixture::new(
        r#"
let fail = { ! process/exit 41 } in
let no = { fn (_ : Int) => ! fail } in
! memory/allocate OS 8 8 no { fn address =>
  let load = scalar/int/load_le in
  ! scalar/int/store_le OS address 4 {
    ! load OS address { fn saved =>
      ! scalar/int/store_le OS address 0 {
        ! load OS address { fn current =>
          ! numeric/int/eq OS saved 4 {
            ! numeric/int/eq OS current 0 {
              ! memory/free OS address 8 8 no { ! process/exit 0 }
            } fail
          } fail
        }
      }
    }
  }
}
"#,
    );
    for selection in ["none", "default"] {
        for target in ["exe", "wasm-sps"] {
            Fixture::assert_success(&fixture.execute(selection, target));
        }
    }
}

#[test]
fn scalar_memory_accesses_preserve_width_endianness_and_unaligned_extremes() {
    use zydeco_stackir::low::syntax::{Computation, ExternalFunction};
    use zydeco_syntax::memory::{MemoryAccess, MemoryScalar};
    use zydeco_syntax::{IntegerLiteral, Literal};
    let values = [
        IntegerLiteral::Int8(i8::MIN),
        IntegerLiteral::Int8(i8::MAX),
        IntegerLiteral::Int16(i16::MIN),
        IntegerLiteral::Int16(i16::MAX),
        IntegerLiteral::Int32(i32::MIN),
        IntegerLiteral::Int32(i32::MAX),
        IntegerLiteral::Int64(i64::MIN),
        IntegerLiteral::Int64(i64::MAX),
        IntegerLiteral::Int(-(1 << 62)),
        IntegerLiteral::Int((1 << 62) - 1),
        IntegerLiteral::UInt8(u8::MAX),
        IntegerLiteral::UInt16(u16::MAX),
        IntegerLiteral::UInt32(u32::MAX),
        IntegerLiteral::UInt64(u64::MAX),
        IntegerLiteral::UInt((1 << 63) - 1),
    ];
    for value in values {
        let next = "! memory/free OS base 16 8 fail { ! process/exit 0 }".to_owned();
        let ty = value.integer_type().unwrap();
        let group = format!("{ty}").to_lowercase();
        let scalar = MemoryScalar::Integer(ty);
        let bytes = scalar.bits(&Literal::Integer(value)).unwrap().to_le_bytes();
        let checked = bytes[..scalar.bytes() as usize].iter().enumerate().rev().fold(next, |next, (index, byte)| format!(
            "do byte_address <- ! memory/offset slot {index}; ! scalar/uint8/load_le OS byte_address {{ fn byte => ! numeric/uint8/eq OS byte {byte} {{ {next} }} bad }}"
        ));
        let after = scalar.bytes() + 1;
        let body = format!(
            r#"
! memory/fill OS base 16 (165 : UInt8) {{
  ! scalar/{group}/store_le OS slot ({number} : {ty}) {{
    ! scalar/{group}/load_le OS slot {{ fn loaded =>
      ! numeric/{group}/eq OS loaded ({number} : {ty}) {{
        ! scalar/uint8/load_le OS base {{ fn before =>
          ! numeric/uint8/eq OS before (165 : UInt8) {{
            do after <- ! memory/offset base {after};
            ! scalar/uint8/load_le OS after {{ fn after =>
              ! numeric/uint8/eq OS after (165 : UInt8) {{ {checked} }} bad
            }}
          }} bad
        }}
      }} bad
    }}
  }}
}}
"#,
            number = value.value()
        );
        let fixture = Fixture::new(&format!(
            r#"
let fail = {{ fn (_ : Int) => ! process/exit 41 }} in
let bad = {{ ! process/exit 42 }} in
! memory/allocate OS 16 8 fail {{ fn base =>
  do slot <- ! memory/offset base 1;
  {body}
}}
"#
        ));
        let backend = CommandCompiler::default().lower(&fixture.source()).unwrap();
        assert!(!backend.sps_low.arena().inner.compus.iter().any(|(_, compu)| matches!(
            compu,
            Computation::ExternCall(call)
                if matches!(call.function, ExternalFunction::Host(role) if MemoryAccess::from_host(role).is_some())
        )));
        Fixture::assert_success(
            &Command::new(env!("CARGO_BIN_EXE_zydeco"))
                .arg("run")
                .arg(fixture.source())
                .output()
                .unwrap(),
        );
        for selection in ["none", "default"] {
            for target in ["exe", "wasm-sps"] {
                Fixture::assert_success(&fixture.execute(selection, target));
            }
        }
    }
}

#[test]
fn scalar_memory_load_boxing_preserves_live_roots_during_collection() {
    let fixture = Fixture::new(
        r#"
let fail = { fn (_ : Int) => ! process/exit 41 } in
let fix churn (address : Addr) (keep : Int64) (count : Int) : OS =
  ! numeric/int/eq OS count 0 {
    ! memory/free OS address 8 8 fail {
      ! numeric/int64/eq OS keep (4096 : Int64) { ! process/exit 0 } { ! process/exit 42 }
    }
  } {
    ! scalar/uint64/load_le OS address { fn value =>
      do copied <- ! numeric/uint64/add value (0 : UInt64);
      ! scalar/uint64/store_le OS address copied {
        do next <- ! numeric/int/sub count 1;
        ! churn address keep next
      }
    }
  }
in
do keep <- ! numeric/int64/from_int 4096;
! memory/allocate OS 8 8 fail { fn address =>
  ! scalar/uint64/store_le OS address (18446744073709551615 : UInt64) {
    ! churn address keep 200000
  }
}

"#,
    );
    for representation in ["boxed", "local"] {
        Fixture::assert_success(&fixture.execute_options(
            "default",
            "exe",
            &["--representation", representation],
        ));
    }
}

#[test]
fn scalar_memory_keeps_float_bits_through_unknown_callbacks() {
    for (float, integer, bits) in [
        ("Float32", "UInt32", 0x8000_0000_u64),
        ("Float32", "UInt32", 0x7fc1_2345),
        ("Float64", "UInt64", 0x8000_0000_0000_0000),
        ("Float64", "UInt64", 0x7ff8_1234_5678_9abc),
    ] {
        let floats = float.to_lowercase();
        let integers = integer.to_lowercase();
        let fixture = Fixture::new(&format!(
            r#"
let fail = {{ fn (_ : Int) => ! process/exit 41 }} in
let fix read (address : Addr) (next : Thk ({float} -> OS)) : OS =
  ! scalar/{floats}/load_le OS address next
in
! memory/allocate OS 24 8 fail {{ fn base =>
  do source <- ! memory/offset base 1;
  do destination <- ! memory/offset base 11;
  ! scalar/{integers}/store_le OS source ({bits} : {integer}) {{
    ! read source {{ fn value =>
      ! scalar/{floats}/store_le OS destination value {{
        ! scalar/{integers}/load_le OS destination {{ fn result =>
          ! memory/free OS base 24 8 fail {{
            ! numeric/{integers}/eq OS result ({bits} : {integer})
              {{ ! process/exit 0 }} {{ ! process/exit 42 }}
          }}
        }}
      }}
    }}
  }}
}}
"#
        ));
        Fixture::assert_success(
            &Command::new(env!("CARGO_BIN_EXE_zydeco"))
                .arg("run")
                .arg(fixture.source())
                .output()
                .unwrap(),
        );
        for selection in ["none", "default"] {
            for target in ["exe", "wasm-sps"] {
                Fixture::assert_success(&fixture.execute(selection, target));
            }
        }
    }
}

#[test]
fn scalar_memory_checks_invalid_carriers_before_resuming_or_later_effects() {
    for (group, bits) in [("int", 1_u64 << 62), ("int", (3_u64 << 62) - 1), ("uint", 1_u64 << 63)] {
        let fixture = Fixture::new(&format!(
            r#"
let fail = {{ fn (_ : Int) => ! process/exit 41 }} in
! memory/allocate OS 8 8 fail {{ fn address =>
  ! scalar/uint64/store_le OS address ({bits} : UInt64) {{
    ! system/stdio/write_line "before" {{
      ! scalar/{group}/load_le OS address {{ fn _ =>
        ! scalar/uint64/store_le OS address (0 : UInt64) {{
          ! system/stdio/write_line "after" {{ ! process/exit 0 }}
        }}
      }}
    }}
  }}
}}
"#
        ));
        for selection in ["none", "default"] {
            for target in ["exe", "wasm-sps"] {
                let output = fixture.execute(selection, target);
                assert_eq!(output.status.code(), Some(1));
                assert_eq!(output.stdout, b"before\n");
                let error = String::from_utf8_lossy(&output.stderr);
                assert!(
                    error.contains("integer exceeds the tagged payload range"),
                    "{selection}/{target}: {error}"
                );
                assert!(!error.contains("panicked"));
            }
        }
    }
}

#[test]
fn scalar_regions_remove_boxes_and_preserve_results_across_backends() {
    use zydeco_cli::RepresentationStrategy;
    use zydeco_stackir::low::{
        representation::RepresentationPolicy as _,
        scalar::ScalarPlans,
        syntax::{Computation, Value},
    };
    let fixture = Fixture::new(
        r#"
let fix floating (x : Float64) (n : Int) : Ret Float64 =
  ! numeric/int/eq (Ret Float64) n 0 { ret x } {
    do y <- ! numeric/float64/add x 1.0;
    do z <- ! numeric/float64/mul y 2.0;
    do m <- ! numeric/int/sub n 1;
    ! floating z m
  }
in
do x <- ! numeric/int64/from_int 4096;
do y <- ! numeric/int64/add x (9223372036854775807 : Int64);
do z <- ! numeric/int64/sub y (9223372036854775807 : Int64);
do text <- ! numeric/int64/to_string z;
! system/stdio/write_line text {
  do x <- ! numeric/uint64/from_uint 4096;
  do y <- ! numeric/uint64/add x (18446744073709551615 : UInt64);
  do z <- ! numeric/uint64/mul y (2 : UInt64);
  do text <- ! numeric/uint64/to_string z;
  ! system/stdio/write_line text {
    do z <- ! floating 2.0 4;
    do text <- ! numeric/float64/to_string z;
    ! system/stdio/write_line text { ! process/exit 0 }
  }
}

"#,
    );
    let counts = [RepresentationStrategy::Boxed, RepresentationStrategy::Local].map(|policy| {
        let compiler = CommandCompiler::default().with_representation(policy);
        let backend = compiler.lower(&fixture.source()).unwrap();
        let arena = &backend.sps_low.arena().inner;
        let plans = ScalarPlans::new(&backend.sps_low, policy.scalar_boxing());
        arena
            .compus
            .iter()
            .filter(|(id, _)| !plans.elided(*id))
            .map(|(_, compu)| match compu {
                | Computation::LetValue(binding)
                    if matches!(arena.values[&binding.bindee], Value::Primitive(_)) =>
                {
                    plans.call(binding.bindee).program.allocation_count()
                }
                | _ => 0,
            })
            .sum::<usize>()
    });
    assert_eq!(
        counts[0] - counts[1],
        3,
        "one intermediate box removed from each of three scalar chains"
    );
    let reference = Command::new(env!("CARGO_BIN_EXE_zydeco"))
        .arg("run")
        .arg(fixture.source())
        .output()
        .unwrap();
    Fixture::assert_success(&reference);
    assert_eq!(reference.stdout, b"4096\n8190\n62\n");
    for policy in ["boxed", "local"] {
        for target in ["exe", "wasm-sps"] {
            let output = fixture.execute_options("default", target, &["--representation", policy]);
            Fixture::assert_success(&output);
            assert_eq!(output.stdout, reference.stdout, "{policy}/{target}");
        }
    }
}

#[test]
fn scalar_regions_survive_collection_and_keep_failure_order() {
    for (ty, group, initial, increment, expected) in [
        ("Int64", "int64", "9223372036854775807", "1", "-9223372036854575809"),
        ("UInt64", "uint64", "18446744073709551615", "1", "199999"),
        ("Float64", "float64", "1.5", "1.0", "200001.5"),
    ] {
        let fixture = Fixture::new(&format!(
            r#"
let fix churn (n : Int) (value : {ty}) : Ret {ty} =
  ! numeric/int/eq (Ret {ty}) n 0 {{ ret value }} {{
    do first <- ! numeric/{group}/add value ({increment} : {ty});
    do second <- ! numeric/{group}/add first ({increment} : {ty});
    do remaining <- ! numeric/int/sub n 1;
    ! churn remaining second
  }}
in
do result <- ! churn 100000 ({initial} : {ty});
! numeric/{group}/eq OS result ({expected} : {ty}) {{ ! process/exit 0 }} {{ ! process/exit 42 }}
"#
        ));
        for policy in ["boxed", "local"] {
            Fixture::assert_success(&fixture.execute_options(
                "default",
                "exe",
                &["--representation", policy],
            ));
        }
    }
    // Both divisions remain runtime operations. Fusion must keep the first
    // failure, even when the later operation also fails and neither returns.
    let fixture = Fixture::new(
        r#"
! system/stdio/write_line "before" {
  do first <- ! numeric/int64/mod (7 : Int64) (0 : Int64);
  do second <- ! numeric/int64/div first (0 : Int64);
  ! system/stdio/write_line "after" { ! process/exit 0 }
}
"#,
    );
    for policy in ["boxed", "local"] {
        for target in ["exe", "wasm-sps"] {
            let output = fixture.execute_options("default", target, &["--representation", policy]);
            assert!(!output.status.success());
            assert_eq!(output.stdout, b"before\n", "{policy}/{target}");
            let error = String::from_utf8_lossy(&output.stderr);
            assert!(error.contains("integer remainder by zero"), "{policy}/{target}: {error}");
            assert!(!error.contains("panicked"));
        }
    }
}

#[test]
fn scalar_memory_kernels_keep_values_raw_and_preserve_ordinary_fallbacks() {
    use zydeco_cli::{RepresentationStrategy, TargetArchitecture, TargetOs};
    use zydeco_stackir::low::{representation::RepresentationPolicy as _, scalar::ScalarPlans};
    for (ty, group, initial, amount, expected) in [
        ("Int64", "int64", "9223372036854775807", "1", "-9223372036854775808"),
        ("UInt64", "uint64", "18446744073709551615", "1", "0"),
        ("Float64", "float64", "1.25", "0.5", "1.75"),
    ] {
        let one = if ty == "Float64" { "1.0" } else { "1" };
        let fixture = Fixture::new(&format!(
            r#"
let fail = {{ fn (_ : Int) => ! process/exit 41 }} in
let fix update (source : Addr) (destination : Addr) (amount : {ty}) : OS =
  ! scalar/{group}/load_le OS source {{ fn value =>
    do first <- ! numeric/{group}/add value amount;
    do result <- ! numeric/{group}/mul first ({one} : {ty});
    ! scalar/{group}/store_le OS destination result {{
      ! scalar/{group}/load_le OS destination {{ fn observed =>
        ! memory/free OS source 16 8 fail {{
          ! numeric/{group}/eq OS observed ({expected} : {ty}) {{ ! process/exit 0 }} {{ ! process/exit 42 }}
        }}
      }}
    }}
  }}
in
! memory/allocate OS 16 8 fail {{ fn source =>
  do destination <- ! memory/offset source 8;
  ! scalar/{group}/store_le OS source ({initial} : {ty}) {{
    ! system/args/at OS 99
      {{ ! update source destination ({amount} : {ty}) }}
      {{ fn _ => ! update source destination ({one} : {ty}) }}
  }}
}}
"#
        ));
        for (policy, expected_kernels) in
            [(RepresentationStrategy::Boxed, 0), (RepresentationStrategy::Local, 1)]
        {
            let backend = CommandCompiler::default()
                .with_representation(policy)
                .lower(&fixture.source())
                .unwrap();
            let plans = ScalarPlans::new(&backend.sps_low, policy.scalar_boxing());
            let kernels = backend
                .sps_low
                .arena()
                .inner
                .compus
                .iter()
                .filter_map(|(id, _)| plans.memory(id))
                .collect::<Vec<_>>();
            assert_eq!(kernels.len(), expected_kernels, "{group}");
            if let Some(kernel) = kernels.first() {
                assert_eq!(kernel.kernel.region().inputs.len(), 2, "load plus the runtime amount");
            }
        }
        let local = CommandCompiler::default()
            .with_representation(RepresentationStrategy::Local)
            .lower(&fixture.source())
            .unwrap();
        for arch in [TargetArchitecture::X86_64, TargetArchitecture::Aarch64] {
            for os in [TargetOs::Linux, TargetOs::Macos] {
                assert!(!local.emit_native(arch, os).unwrap().object.is_empty(), "{arch}/{os:?}");
            }
        }
        for policy in ["boxed", "local"] {
            for target in ["exe", "wasm-sps"] {
                Fixture::assert_success(&fixture.execute_options(
                    "default",
                    target,
                    &["--representation", policy],
                ));
            }
        }
    }
}

#[test]
fn scalar_memory_kernel_failure_precedes_the_store_and_later_arithmetic() {
    use zydeco_cli::RepresentationStrategy;
    use zydeco_stackir::low::{representation::RepresentationPolicy as _, scalar::ScalarPlans};
    let fixture = Fixture::new(
        r#"
let fail = { fn (_ : Int) => ! process/exit 41 } in
let fix update (address : Addr) (zero : Int64) : OS =
  ! system/stdio/write_line "before" {
    ! scalar/int64/load_le OS address { fn value =>
      do quotient <- ! numeric/int64/div value zero;
      do remainder <- ! numeric/int64/mod quotient zero;
      ! scalar/int64/store_le OS address remainder {
        ! system/stdio/write_line "after" { ! process/exit 42 }
      }
    }
  }
in
! memory/allocate OS 8 8 fail { fn address =>
  ! scalar/int64/store_le OS address (7 : Int64) {
    ! update address (0 : Int64)
  }
}
"#,
    );
    let backend = CommandCompiler::default().lower(&fixture.source()).unwrap();
    let plans = ScalarPlans::new(&backend.sps_low, RepresentationStrategy::Local.scalar_boxing());
    assert_eq!(
        backend
            .sps_low
            .arena()
            .inner
            .compus
            .iter()
            .filter(|(id, _)| plans.memory(*id).is_some())
            .count(),
        1
    );
    for policy in ["boxed", "local"] {
        for target in ["exe", "wasm-sps"] {
            let output = fixture.execute_options("default", target, &["--representation", policy]);
            assert_eq!(output.status.code(), Some(1));
            assert_eq!(output.stdout, b"before\n");
            let message = String::from_utf8_lossy(&output.stderr);
            assert!(message.contains("integer division by zero"), "{message}");
            assert!(!message.contains("remainder by zero"));
        }
    }
}

#[test]
fn scalar_memory_kernel_stops_at_shared_values_and_unknown_callbacks() {
    use zydeco_cli::RepresentationStrategy;
    use zydeco_stackir::low::{representation::RepresentationPolicy as _, scalar::ScalarPlans};
    for (reader, continuation) in [
        (
            "scalar/int64/load_le OS",
            "! numeric/int64/eq OS result (8 : Int64) { ! process/exit 0 } { ! process/exit 42 }",
        ),
        ("read", "! process/exit 0"),
    ] {
        let call_reader = if reader == "read" {
            format!(
                r#"! system/args/at OS 99 {{
      ! read address {{ fn value =>
        do result <- ! numeric/int64/add value (1 : Int64);
        ! scalar/int64/store_le OS address result {{
          ! memory/free OS address 8 8 fail {{ {continuation} }}
        }}
      }}
    }} {{ fn _ =>
      ! read address {{ fn _ => ! process/exit 42 }}
    }}"#
            )
        } else {
            format!(
                r#"! {reader} address {{ fn value =>
      do result <- ! numeric/int64/add value (1 : Int64);
      ! scalar/int64/store_le OS address result {{
        ! memory/free OS address 8 8 fail {{ {continuation} }}
      }}
    }}"#
            )
        };
        let fixture = Fixture::new(&format!(
            r#"
let fail = {{ fn (_ : Int) => ! process/exit 41 }} in
let fix read (address : Addr) (next : Thk (Int64 -> OS)) : OS =
  ! system/args/at OS 99
    {{ ! scalar/int64/load_le OS address next }}
    {{ fn _ => ! process/exit 41 }}
in
! memory/allocate OS 8 8 fail {{ fn address =>
  ! scalar/int64/store_le OS address (7 : Int64) {{
    {call_reader}
  }}
}}
"#
        ));
        let backend = CommandCompiler::default().lower(&fixture.source()).unwrap();
        let plans =
            ScalarPlans::new(&backend.sps_low, RepresentationStrategy::Local.scalar_boxing());
        assert!(
            !backend.sps_low.arena().inner.compus.iter().any(|(id, _)| plans.memory(id).is_some())
        );
        for target in ["exe", "wasm-sps"] {
            Fixture::assert_success(&fixture.execute("default", target));
        }
    }
}

#[test]
fn scalar_memory_kernel_bounds_preserve_fallback_and_aliasing() {
    use zydeco_cli::RepresentationStrategy;
    use zydeco_stackir::low::{representation::RepresentationPolicy as _, scalar::ScalarPlans};
    for (operations, expected_kernels) in [(32, 1), (33, 0)] {
        let arithmetic = (0..operations)
            .map(|index| {
                format!("do v{} <- ! numeric/int64/add v{} (1 : Int64);\n", index + 1, index)
            })
            .collect::<String>();
        let fixture = Fixture::new(&format!(
            r#"
let fail = {{ fn (_ : Int) => ! process/exit 41 }} in
! memory/allocate OS 16 8 fail {{ fn address =>
  ! scalar/int64/store_le OS address (7 : Int64) {{
    do destination <- ! memory/offset address 1;
    ! scalar/int64/load_le OS address {{ fn v0 =>
      {arithmetic}
      ! scalar/int64/store_le OS destination v{operations} {{
        ! scalar/int64/load_le OS destination {{ fn result =>
          ! memory/free OS address 16 8 fail {{
            ! numeric/int64/eq OS result ({expected} : Int64) {{ ! process/exit 0 }} {{ ! process/exit 42 }}
          }}
        }}
      }}
    }}
  }}
}}
"#,
            expected = 7 + operations
        ));
        let backend = CommandCompiler::default().lower(&fixture.source()).unwrap();
        let plans =
            ScalarPlans::new(&backend.sps_low, RepresentationStrategy::Local.scalar_boxing());
        assert_eq!(
            backend
                .sps_low
                .arena()
                .inner
                .compus
                .iter()
                .filter(|(id, _)| plans.memory(*id).is_some())
                .count(),
            expected_kernels
        );
        for target in ["exe", "wasm-sps"] {
            Fixture::assert_success(&fixture.execute("default", target));
        }
    }
}

#[test]
fn scalar_memory_kernel_moves_only_total_independent_address_bindings() {
    use zydeco_cli::RepresentationStrategy;
    use zydeco_stackir::low::{representation::RepresentationPolicy as _, scalar::ScalarPlans};
    for (displacement, expected_kernels, fails) in
        [("8", 1, false), ("calculated", 0, false), ("calculated", 0, true)]
    {
        let calculate = if displacement == "calculated" {
            "do calculated <- ! numeric/int/div 8 divisor;"
        } else {
            ""
        };
        let arithmetic = if fails { "mod value (0 : Int64)" } else { "add value (1 : Int64)" };
        let divisor = if fails { 0 } else { 1 };
        let fixture = Fixture::new(&format!(
            r#"
let fail = {{ fn (_ : Int) => ! process/exit 41 }} in
let fix run (divisor : Int) : OS =
! memory/allocate OS 16 8 fail {{ fn address =>
  ! scalar/int64/store_le OS address (7 : Int64) {{
    ! scalar/int64/load_le OS address {{ fn value =>
      do updated <- ! numeric/int64/{arithmetic};
      {calculate}
      do destination <- ! memory/offset address {displacement};
      ! scalar/int64/store_le OS destination updated {{
        ! scalar/int64/load_le OS destination {{ fn observed =>
          ! numeric/int64/eq OS observed (8 : Int64) {{
            ! memory/free OS address 16 8 fail {{ ! process/exit 0 }}
          }} {{ ! process/exit 42 }}
        }}
      }}
    }}
  }}
}}
in ! system/args/at OS 99 {{ ! run {divisor} }} {{ fn _ => ! run 2 }}
"#
        ));
        let backend = CommandCompiler::default().lower(&fixture.source()).unwrap();
        let plans =
            ScalarPlans::new(&backend.sps_low, RepresentationStrategy::Local.scalar_boxing());
        assert_eq!(
            backend
                .sps_low
                .arena()
                .inner
                .compus
                .iter()
                .filter(|(id, _)| plans.memory(*id).is_some())
                .count(),
            expected_kernels
        );
        for policy in ["boxed", "local"] {
            for target in ["exe", "wasm-sps"] {
                let output =
                    fixture.execute_options("default", target, &["--representation", policy]);
                if fails {
                    assert_eq!(output.status.code(), Some(1));
                    let error = String::from_utf8_lossy(&output.stderr);
                    assert!(
                        error.contains("integer remainder by zero"),
                        "{policy}/{target}: {error}"
                    );
                    assert!(!error.contains("panicked"));
                } else {
                    Fixture::assert_success(&output);
                }
            }
        }
    }
}

#[test]
fn typed_memory_kernels_preserve_checked_header_updates() {
    use zydeco_cli::{RepresentationStrategy, TargetArchitecture, TargetOs};
    use zydeco_stackir::low::{representation::RepresentationPolicy as _, scalar::ScalarPlans};

    for source in [
        "cli/tests/fixtures/header-raw.zy",
        "cli/tests/fixtures/header-typed.zy",
        "lib/tests/std/typed-memory-kernel.zy",
    ] {
        let fixture = Fixture::with_source(source);
        let base = CommandCompiler::default();
        let project = base.session().project(&[fixture.workspace.join("workspace.zy")]).unwrap();
        let compiler = base.with_project(project);
        for (policy, strategy, expected_kernels) in [
            ("boxed", RepresentationStrategy::Boxed, 0),
            ("local", RepresentationStrategy::Local, 1),
        ] {
            let backend =
                compiler.clone().with_representation(strategy).lower(&fixture.source).unwrap();
            let plans = ScalarPlans::new(&backend.sps_low, strategy.scalar_boxing());
            let kernels = backend
                .sps_low
                .arena()
                .inner
                .compus
                .iter()
                .filter_map(|(id, _)| plans.memory(id))
                .collect::<Vec<_>>();
            assert_eq!(kernels.len(), expected_kernels, "{source}/{policy}");
            for kernel in kernels {
                assert!(!kernel.kernel.region().steps.is_empty(), "{source}/{policy}");
            }
            if strategy == RepresentationStrategy::Local {
                let arch = TargetArchitecture::host().unwrap();
                let os = TargetOs::host().unwrap();
                assert!(!backend.emit_native(arch, os).unwrap().object.is_empty());
            }
            for target in ["exe", "wasm-sps"] {
                Fixture::assert_success(&fixture.execute_options(
                    "default",
                    target,
                    &["--representation", policy],
                ));
            }
        }
    }
}

#[test]
fn multi_use_inlining_and_closed_localization_preserve_verification_across_fragments() {
    let dir = tempfile::tempdir().unwrap();
    let workspace = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("..");
    let builtin = workspace.join("lib/std/builtin.zy");
    let prim = workspace.join("lib/std/primitive/package.zy");

    // Repro 1: elided single-use string constructor captured by a small multi-use closure.
    let repro1 = dir.path().join("repro1.zy");
    std::fs::write(
        &repro1,
        format!(
            "param (/stdio; /process; /OS; /Ret; /Thk; /Int; /String) : @(import(\"{}\")) in\n\
             begin\n\
               def Wrap = data | +Wrap : String end that\n\
               do v <- ret (+Wrap(\"hello\") : Wrap);\n\
               match v\n\
               | +Wrap(x) =>\n\
                 let f : Thk (Int -> Ret String) = {{ fn _ => ret x }} in\n\
                 do s1 <- ! f 1;\n\
                 do s2 <- ! f 2;\n\
                 ! stdio/write_line s1 {{ ! stdio/write_line s2 {{ ! process/exit 0 }} }}\n\
               end\n\
             end\n",
            builtin.display(),
        ),
    )
    .unwrap();

    // Repro 2: `int/lt` returning distinct constructors into a non-tail `match` followed by
    // oversized open closures called inside `args/at` callbacks.
    let repro2 = dir.path().join("repro2.zy");
    std::fs::write(
        &repro2,
        format!(
            "param (/args; /process; /OS; /Ret; /Thk; /Int) : @(import(\"{}\")) in\n\
             let (/numeric) = @(import(\"{}\")) in\n\
             let (/string) = @(import(\"{}\")) in\n\
             let int = numeric/int in\n\
             begin\n\
               def Flag = data | +Yes : Int | +No : Unit end that\n\
               ! args/at OS 0 {{ ! process/exit 0 }} {{\n\
                 fn raw =>\n\
                   ! string/parse_int OS raw {{ ! process/exit 0 }} {{\n\
                     fn n =>\n\
                       do flag <- ! int/lt (Ret Flag) n 10 {{ ret (+Yes(n) : Flag) }} {{ ret (+No() : Flag) }};\n\
                       do x <- match flag | +Yes(k) => ret k | +No() => ret 0 end;\n\
                       let h : Thk (Int -> Ret Int) = {{ fn y =>\n\
                         do a <- ! int/add y x;\n\
                         do b <- ! int/add a y;\n\
                         do c <- ! int/add b a;\n\
                         do d <- ! int/add c b;\n\
                         do e <- ! int/add d c;\n\
                         do f <- ! int/add e d;\n\
                         do g <- ! int/add f e;\n\
                         ! int/add g f\n\
                       }} in\n\
                       let f : Thk (Int -> Ret Int) = {{ fn z =>\n\
                         do a <- ! h z;\n\
                         do b <- ! h a;\n\
                         do c <- ! int/add b z;\n\
                         do d <- ! int/add c a;\n\
                         do e <- ! int/add d b;\n\
                         do p <- ! int/add e c;\n\
                         do q <- ! int/add p d;\n\
                         ! int/add q e\n\
                       }} in\n\
                       ! args/at OS 1 {{ do r <- ! f 1; ! process/exit r }} {{ fn _ => do r <- ! f 2; ! process/exit r }}\n\
                   }}\n\
               }}\n\
             end\n",
            builtin.display(),
            prim.display(),
            workspace.join("lib/std/text/branches.zy").display(),
        ),
    )
    .unwrap();

    for source in [&repro1, &repro2] {
        for &fragment in SpsFragment::ALL {
            let output = Command::new(env!("CARGO_BIN_EXE_zydeco"))
                .current_dir(&workspace)
                .args(["build", "--target", "zir", "--verify-passes", "--sps-fragment"])
                .arg(fragment.to_string())
                .arg(source)
                .output()
                .unwrap();
            Fixture::assert_success(&output);
        }
    }
}
