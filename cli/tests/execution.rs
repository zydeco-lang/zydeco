use clap::{Parser, error::ErrorKind};
use std::{
    io::{BufRead, BufReader, Write},
    path::{Path, PathBuf},
    process::{Child, Command, Output, Stdio},
    sync::mpsc,
    time::Duration,
};
use zydeco_cli::{Cli, Commands, ExecutionTarget, RuntimeSources, TestTarget};

struct Fixture {
    directory: tempfile::TempDir,
}

impl Fixture {
    fn new() -> Self {
        Self { directory: tempfile::tempdir().unwrap() }
    }

    fn write(&self, name: &str, source: &str) {
        std::fs::write(self.directory.path().join(name), source).unwrap();
    }

    fn program(body: &str) -> String {
        let builtin = Path::new(env!("CARGO_MANIFEST_DIR")).join("../lib/std/builtin.zy");
        format!(
            "param (/OS; /Unit; /Int; /String; /process; /system) : @(import({:?})) in {body}",
            builtin.to_str().unwrap()
        )
    }

    fn file_effect() -> String {
        Self::program(
            r#"! system/fs/create_writer "executed.marker"
                { fn _ _ => ! process/exit 8 }
                { fn writer => ! system/io/close_writer writer
                    { fn _ _ => ! process/exit 9 }
                    { ! process/exit 0 }
                }"#,
        )
    }

    fn suite(&self, first: &str, second: &str) {
        self.write(
            "package.zy",
            r#"@[discover(include("tests.zy"))] @[package(library, name(suite))] ()"#,
        );
        self.write(
            "tests.zy",
            &format!(
                "(#a = {{ @[package(test(of(/suite)), name(a))] ({first}) }},
                  #b = {{ @[package(test(of(/suite)), name(b))] ({second}) }})"
            ),
        );
    }

    fn command(&self, arguments: &[&str]) -> Command {
        let mut command = Command::new(env!("CARGO_BIN_EXE_zydeco"));
        command.current_dir(self.directory.path()).args(arguments);
        command
    }

    fn stdout(output: &Output, code: i32) -> String {
        assert_eq!(output.status.code(), Some(code), "{}", String::from_utf8_lossy(&output.stderr));
        String::from_utf8(output.stdout.clone()).unwrap()
    }

    fn line(child: &mut Child, lines: &mpsc::Receiver<String>) -> String {
        match lines.recv_timeout(Duration::from_secs(30)) {
            | Ok(line) => line,
            | Err(error) => {
                child.kill().unwrap();
                let mut stderr = String::new();
                std::io::Read::read_to_string(child.stderr.as_mut().unwrap(), &mut stderr).unwrap();
                child.wait().unwrap();
                panic!("program must respond before stdin closes: {error}: {stderr}");
            }
        }
    }
}

#[test]
fn execution_flags_default_to_interpreter_and_only_test_accepts_multiple_targets() {
    for command in ["run", "test"] {
        let cli = Cli::try_parse_from(["zydeco", command, "example"]).unwrap();
        match cli.command {
            | Commands::Run { target, .. } => assert_eq!(target, ExecutionTarget::Interpreter),
            | Commands::Test { targets, .. } => {
                assert_eq!(targets, [TestTarget::One(ExecutionTarget::Interpreter)]);
            }
            | _ => unreachable!(),
        }
        for target in ["zir", "zasm", "asm", "unknown", ""] {
            let error = Cli::try_parse_from(["zydeco", command, "example", "-t", target])
                .err()
                .expect("non-executable targets are rejected");
            assert_eq!(error.kind(), ErrorKind::InvalidValue);
        }
    }
    let cli =
        Cli::try_parse_from(["zydeco", "test", "example", "-t", "wasm-sps", "--target", "exe"])
            .unwrap();
    let Commands::Test { targets, .. } = cli.command else { unreachable!() };
    assert_eq!(
        targets,
        [TestTarget::One(ExecutionTarget::WasmSps), TestTarget::One(ExecutionTarget::Exe)]
    );
    let cli = Cli::try_parse_from(["zydeco", "test", "example", "-t", "all"]).unwrap();
    let Commands::Test { targets, .. } = cli.command else { unreachable!() };
    assert_eq!(targets, [TestTarget::All]);
    assert_eq!(
        targets[0].expand(),
        [ExecutionTarget::Interpreter, ExecutionTarget::Exe, ExecutionTarget::WasmSps]
    );
    for command in ["run", "build"] {
        let error = Cli::try_parse_from(["zydeco", command, "example", "-t", "all"])
            .err()
            .expect("all is a test-only selection");
        assert_eq!(error.kind(), ErrorKind::InvalidValue);
    }
    let error = Cli::try_parse_from(["zydeco", "run", "example", "-t", "exe", "-t", "wasm-sps"])
        .err()
        .expect("run selects one backend");
    assert_eq!(error.kind(), ErrorKind::ArgumentConflict);
}

#[test]
fn test_backends_replace_the_default_and_deduplicate_in_request_order() {
    let fixture = Fixture::new();
    fixture.suite(&Fixture::program("! process/exit 7"), &Fixture::program("! process/exit 0"));
    let output = fixture
        .command(&[
            "test",
            "-p",
            "a",
            "-p",
            "b",
            "-t",
            "wasm-sps",
            "-t",
            "interpreter",
            "-t",
            "wasm-sps",
        ])
        .output()
        .unwrap();
    let stdout = Fixture::stdout(&output, 1);
    let results = stdout
        .lines()
        .filter(|line| line.starts_with("PASS") || line.starts_with("FAIL"))
        .map(|line| line.split(" (").next().unwrap())
        .collect::<Vec<_>>();
    assert_eq!(
        results,
        ["FAIL [wasm-sps] a", "FAIL [interpreter] a", "PASS [wasm-sps] b", "PASS [interpreter] b"]
    );
    assert!(stdout.contains("2 passed; 2 failed."), "{stdout}");
    assert!(!fixture.directory.path().join("build").exists());
}

#[test]
fn runtime_failures_report_each_backend_and_do_not_stop_the_suite() {
    let fixture = Fixture::new();
    fixture.suite(
        &Fixture::program("@[partial] let 0 = 1 in ! process/exit 0"),
        &Fixture::program("! process/exit 0"),
    );
    let output = fixture
        .command(&["test", "-p", "a", "-p", "b", "-t", "interpreter", "-t", "wasm-sps"])
        .output()
        .unwrap();
    let stdout = Fixture::stdout(&output, 1);
    for target in ["interpreter", "wasm-sps"] {
        assert!(stdout.contains(&format!("FAIL [{target}] a")), "{stdout}");
        assert!(stdout.contains(&format!("PASS [{target}] b")), "{stdout}");
    }
    assert!(stdout.contains("2 passed; 2 failed."), "{stdout}");
    assert!(String::from_utf8_lossy(&output.stderr).contains("pattern match failed"));
}

#[test]
fn test_uses_empty_input_and_arguments_and_displays_output_on_failure() {
    let fixture = Fixture::new();
    fixture.write(
        "case.zy",
        &format!(
            "@[package(test)] {}",
            Fixture::program(
                r#"! system/args/at OS 0 {
            ! system/stdio/read_all { fn input =>
                ! system/stdio/write input {
                    ! system/stdio/write_line "captured" { ! process/exit 7 }
                }
            }
        } { fn _ => ! process/exit 8 }"#,
            )
        ),
    );
    for target in ["interpreter", "wasm-sps"] {
        let mut child = fixture
            .command(&["test", "case.zy", "-t", target])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        child.stdin.as_mut().unwrap().write_all(b"must not reach the test").unwrap();
        let output = child.wait_with_output().unwrap();
        let stdout = Fixture::stdout(&output, 1);
        assert!(stdout.contains("(exit 7)\ncaptured\n0 passed; 1 failed."), "{stdout}");
    }
}

#[test]
fn invalid_sources_and_missing_hosts_fail_before_any_test_runs() {
    let fixture = Fixture::new();
    for (second, diagnostic) in [
        ("42".to_owned(), "classified as a value"),
        (Fixture::program("! process/exit 0"), "cannot start"),
    ] {
        fixture.suite(
            &Fixture::program("! system/stdio/write_line \"effect\" { ! process/exit 0 }"),
            &second,
        );
        let output = fixture
            .command(&["test", "-p", "a", "-p", "b", "-t", "all"])
            .env("WASMTIME", fixture.directory.path().join("missing-wasmtime"))
            .output()
            .unwrap();
        assert!(Fixture::stdout(&output, 1).is_empty());
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains(diagnostic), "{stderr}");
        assert!(!fixture.directory.path().join("build").exists());
    }
}

#[test]
fn test_preflight_failures_leave_filesystem_effects_unexecuted() {
    let fixture = Fixture::new();
    let marker = fixture.directory.path().join("executed.marker");
    let valid = Fixture::program("! process/exit 0");
    for (second, diagnostic) in [("42", "classified as a value"), (valid.as_str(), "cannot start")]
    {
        fixture.suite(&Fixture::file_effect(), second);
        for selection in [&["-p", "a", "-p", "b"][..], &["--pkg", "a", "--package", "b"]] {
            let output = fixture
                .command(&["test"])
                .args(selection)
                .args(["-t", "interpreter", "-t", "wasm-sps"])
                .env("WASMTIME", fixture.directory.path().join("missing-wasmtime"))
                .output()
                .unwrap();
            assert!(Fixture::stdout(&output, 1).is_empty());
            let stderr = String::from_utf8_lossy(&output.stderr);
            assert!(stderr.contains(diagnostic), "{stderr}");
            assert!(!marker.exists(), "a test executed before preparation completed");
        }
    }

    let output = fixture.command(&["test", "-p", "a", "-p", "b"]).output().unwrap();
    assert!(Fixture::stdout(&output, 0).contains("2 passed; 0 failed."));
    assert!(marker.is_file(), "the successful control must actually perform the effect");
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn native_preparation_failure_does_not_execute_already_prepared_interpreter_programs() {
    let fixture = Fixture::new();
    fixture.suite(&Fixture::file_effect(), &Fixture::program("! process/exit 0"));
    let output = fixture
        .command(&[
            "test",
            "-p",
            "a",
            "-p",
            "b",
            "-t",
            "interpreter",
            "-t",
            "exe",
            "-r",
            "missing-runtime",
        ])
        .output()
        .unwrap();
    assert!(Fixture::stdout(&output, 1).is_empty());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("runtime directory"), "{stderr}");
    assert!(!fixture.directory.path().join("executed.marker").exists());
    assert!(!fixture.directory.path().join("build").exists());
}

#[test]
fn build_execute_outside_exe_is_rejected_or_ignored_without_running() {
    let fixture = Fixture::new();
    fixture.write("main.zy", &Fixture::file_effect());
    for target in ["zasm", "asm"] {
        let error = Cli::try_parse_from(["zydeco", "build", "main.zy", "-t", target])
            .err()
            .expect("retired native text targets must be rejected");
        assert_eq!(error.kind(), ErrorKind::InvalidValue, "{target}");
    }
    {
        let output = fixture
            .command(&["build", "main.zy", "-t", "wasm-sps", "--execute", "-b", "build"])
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(1), "wasm-sps");
        assert!(output.stdout.is_empty(), "wasm-sps: {}", String::from_utf8_lossy(&output.stdout));
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.contains("build --execute is not supported for WebAssembly"),
            "wasm-sps: {stderr}"
        );
        assert!(!stderr.contains("panicked"), "wasm-sps: {stderr}");
    }
    let output = fixture
        .command(&["build", "main.zy", "-t", "zir", "--execute", "-b", "build"])
        .output()
        .unwrap();
    assert!(!Fixture::stdout(&output, 0).is_empty(), "zir");
    assert!(!fixture.directory.path().join("executed.marker").exists());
    assert!(!fixture.directory.path().join("build").exists());
}

/// Everything but the executable would be deleted unread, so nothing else may appear.
#[test]
fn disposable_builds_keep_only_an_equivalent_executable() {
    let fixture = Fixture::new();
    fixture.write(
        "main.zy",
        &Fixture::program("! system/stdio/write_line \"disposable\" { ! process/exit 7 }"),
    );
    let run = |directory: &str, options: &[&str]| {
        let output = fixture
            .command(&["build", "main.zy", "--build-dir", directory, "--runtime-dir"])
            .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("../runtime"))
            .args(options)
            .output()
            .unwrap();
        Fixture::stdout(&output, 0);
        let executable = fixture.directory.path().join(directory).join("main.exe");
        Fixture::stdout(&Command::new(executable).output().unwrap(), 7)
    };
    assert_eq!(run("disposable", &["--disposable"]), "disposable\n");
    assert_eq!(run("persistent", &[]), "disposable\n");

    let files = std::fs::read_dir(fixture.directory.path().join("disposable"))
        .unwrap()
        .map(|entry| entry.unwrap().file_name())
        .collect::<Vec<_>>();
    assert_eq!(files, ["main.exe"]);
}

/// An installed compiler must not need the toolchain that built it.
#[cfg(unix)]
#[test]
fn native_programs_build_without_rust_unless_the_runtime_is_replaced() {
    use std::os::unix::fs::PermissionsExt;

    let fixture = Fixture::new();
    fixture.write("main.zy", &Fixture::program("! process/exit 7"));
    let root = fixture.directory.path();
    let tools = root.join("tools");
    std::fs::create_dir(&tools).unwrap();
    for tool in ["rustc", "cargo"] {
        let path = tools.join(tool);
        std::fs::write(&path, "#!/bin/sh\necho 'Rust is unavailable' >&2\nexit 1\n").unwrap();
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    }
    let paths = std::env::var_os("PATH").unwrap();
    let path = std::env::join_paths([tools].into_iter().chain(std::env::split_paths(&paths)));
    let path = path.unwrap();
    let without_rust =
        |arguments: &[&str]| fixture.command(arguments).env("PATH", &path).output().unwrap();

    Fixture::stdout(&without_rust(&["run", "main.zy", "-t", "exe"]), 7);
    Fixture::stdout(&without_rust(&["build", "main.zy", "-b", "build", "--execute"]), 7);

    let runtime = root.join("runtime");
    std::fs::create_dir(&runtime).unwrap();
    for file in RuntimeSources::BuiltIn.files().unwrap() {
        std::fs::write(runtime.join(file.name), file.contents).unwrap();
    }
    std::fs::write(
        runtime.join("main.rs"),
        "fn main() {\n    println!(\"replaced\");\n    zydeco_runtime::run_process();\n}\n",
    )
    .unwrap();
    let replaced = ["build", "main.zy", "-b", "replaced", "--execute", "--runtime-dir", "runtime"];
    let output = without_rust(&replaced);
    Fixture::stdout(&output, 1);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("Rust is unavailable"), "{stderr}");
    assert!(!root.join("replaced/main.exe").exists());

    let output = fixture.command(&replaced).output().unwrap();
    assert!(Fixture::stdout(&output, 7).ends_with("replaced\n"));
}

#[test]
fn disposable_builds_reject_targets_other_than_exe_before_compiling() {
    let fixture = Fixture::new();
    fixture.write("main.zy", &Fixture::file_effect());
    for target in ["zir", "object", "staticlib", "sharedlib", "wasm-sps"] {
        let output = fixture
            .command(&["build", "main.zy", "-t", target, "--disposable", "-b", "build"])
            .output()
            .unwrap();
        assert!(Fixture::stdout(&output, 1).is_empty(), "{target}");
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains("build --disposable requires --target exe"), "{target}: {stderr}");
    }
    assert!(!fixture.directory.path().join("build").exists());
}

#[test]
fn native_targets_accept_supported_architectures_and_reject_unknown_before_compiling() {
    let fixture = Fixture::new();
    fixture.write("main.zy", &Fixture::file_effect());
    for target in ["exe", "object", "staticlib", "sharedlib"] {
        let error = Cli::try_parse_from([
            "zydeco",
            "build",
            "main.zy",
            "-t",
            target,
            "--target-arch",
            "riscv64",
            "-b",
            "build",
        ])
        .err()
        .expect("unsupported target architecture must be rejected");
        assert_eq!(error.kind(), ErrorKind::InvalidValue, "{target}");
    }
    assert!(!fixture.directory.path().join("build").exists());

    let builtin = Path::new(env!("CARGO_MANIFEST_DIR")).join("../lib/std/builtin.zy");
    let unit = format!(
        "@[\n  package(library(zydeco), name(example/unit))\n]\nparam val (/Unit) : @(import({:?})) in\n( () : Unit )\n",
        builtin
    );
    fixture.write("unit.zy", &unit);
    let runtime = Path::new(env!("CARGO_MANIFEST_DIR")).join("../runtime");
    for architecture in ["x86-64", "x86", "amd64", "aarch64", "arm64"] {
        let build = format!("build-{architecture}");
        let output = fixture
            .command(&[
                "build",
                "unit.zy",
                "-t",
                "object",
                "--target-arch",
                architecture,
                "-b",
                &build,
            ])
            .arg("--runtime-dir")
            .arg(&runtime)
            .output()
            .unwrap();
        assert!(!Fixture::stdout(&output, 0).is_empty(), "{architecture}");
    }
    assert!(!fixture.directory.path().join("executed.marker").exists());
}

#[test]
fn dry_run_needs_no_backend_tools_and_does_not_execute() {
    let fixture = Fixture::new();
    fixture.write(
        "main.zy",
        &Fixture::program("! system/stdio/write_line \"effect\" { ! process/exit 7 }"),
    );
    for target in ["interpreter", "exe", "wasm-sps"] {
        let output = fixture
            .command(&["run", "main.zy", "--dry", "-t", target, "-r", "missing-runtime"])
            .env("WASMTIME", fixture.directory.path().join("missing-wasmtime"))
            .env("NODE", fixture.directory.path().join("missing-node"))
            .output()
            .unwrap();
        assert!(Fixture::stdout(&output, 0).is_empty());
        assert!(output.stderr.is_empty());
        assert!(!fixture.directory.path().join("build").exists());
    }
    fixture.write("main.zy", "42");
    let output = fixture.command(&["run", "main.zy", "--dry", "-t", "wasm-sps"]).output().unwrap();
    assert!(Fixture::stdout(&output, 1).is_empty());
    assert!(String::from_utf8_lossy(&output.stderr).contains("classified as a value"));
}

#[test]
fn run_forwards_arguments_and_line_input_without_waiting_for_stdin_eof() {
    let fixture = Fixture::new();
    fixture.write(
        "main.zy",
        &Fixture::program(
            r#"
        ! system/args/at OS 0 { ! process/exit 8 } { fn argument =>
            ! system/stdio/write_line argument {
                ! system/stdio/read_line { fn line =>
                    ! system/stdio/write_line line { ! process/exit 7 }
                }
            }
        }
    "#,
        ),
    );
    for target in ["interpreter", "wasm-sps"] {
        let mut child = fixture
            .command(&["run", "main.zy", "-t", target, "--", "--argument"])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        let stdin = child.stdin.take().unwrap();
        let stdout = child.stdout.take().unwrap();
        let (sender, lines) = mpsc::channel();
        let reader = std::thread::spawn(move || {
            for line in BufReader::new(stdout).lines() {
                sender.send(line.unwrap()).unwrap();
            }
        });
        assert_eq!(Fixture::line(&mut child, &lines), "--argument", "{target}");
        let mut stdin = stdin;
        stdin.write_all(b"hello\r\n").unwrap();
        assert_eq!(Fixture::line(&mut child, &lines), "hello", "{target}");
        // Keep stdin open until the child exits: neither printing nor line input needs EOF.
        let output = child.wait_with_output().unwrap();
        Fixture::stdout(&output, 7);
        assert!(output.stderr.is_empty(), "{}", String::from_utf8_lossy(&output.stderr));
        drop(stdin);
        reader.join().unwrap();
    }
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn native_run_and_all_backend_tests_share_the_runner() {
    let fixture = Fixture::new();
    let runtime = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../runtime");
    fixture.write(
        "main.zy",
        &Fixture::program("! system/stdio/write_line \"native\" { ! process/exit 7 }"),
    );
    let output =
        fixture.command(&["run", "main.zy", "-t", "exe", "-r"]).arg(&runtime).output().unwrap();
    assert_eq!(Fixture::stdout(&output, 7), "native\n");
    fixture.write("case.zy", &format!("@[package(test)] {}", Fixture::program("! process/exit 0")));
    for (targets, expected) in [
        (vec!["-t", "all"], ["[interpreter]", "[exe]", "[wasm-sps]"]),
        (
            vec!["-t", "wasm-sps", "-t", "all", "--target", "interpreter", "-t", "all"],
            ["[wasm-sps]", "[interpreter]", "[exe]"],
        ),
    ] {
        let output = fixture
            .command(&["test", "case.zy"])
            .args(targets)
            .arg("-r")
            .arg(&runtime)
            .output()
            .unwrap();
        let stdout = Fixture::stdout(&output, 0);
        let backends = stdout
            .lines()
            .filter(|line| line.starts_with("PASS"))
            .map(|line| line.split_whitespace().nth(1).unwrap())
            .collect::<Vec<_>>();
        assert_eq!(backends, expected, "{stdout}");
        assert!(stdout.contains("3 passed; 0 failed."), "{stdout}");
    }
    assert!(!fixture.directory.path().join("build").exists());
}

#[test]
fn wasm_random_integers_use_the_host_generator_and_wrap_to_payload_width() {
    let fixture = Fixture::new();
    fixture.write(
        "main.zy",
        &Fixture::program(
            "! system/random/generate { fn value => ! system/stdio/write_int value { ! process/exit 0 } }",
        ),
    );
    let output = fixture.command(&["run", "main.zy", "-t", "wasm-sps"]).output().unwrap();
    let rendered = Fixture::stdout(&output, 0);
    let parsed: i64 = rendered.trim().parse().expect("random_int outputs a signed integer");
    assert!(
        (zydeco_syntax::word::RuntimeWord::SIGNED_MIN
            ..=zydeco_syntax::word::RuntimeWord::SIGNED_MAX)
            .contains(&parsed),
        "generated integer {parsed} exceeded 63-bit tagged payload range",
    );
}

#[test]
fn wasm_sps_linked_module_imports_only_wasi_and_omits_debug_information() {
    let fixture = Fixture::new();
    fixture.write(
        "main.zy",
        &Fixture::program("! system/stdio/write_line \"standalone wasi\" { ! process/exit 0 }"),
    );
    let build = fixture.directory.path().join("build");
    let output = fixture
        .command(&["build", "main.zy", "--target", "wasm-sps", "--build-dir"])
        .arg(&build)
        .output()
        .unwrap();
    assert!(output.status.success(), "{}", String::from_utf8_lossy(&output.stderr));

    let bytes = std::fs::read(build.join("main.sps.wasm")).unwrap();
    wasmparser::Validator::new().validate_all(&bytes).unwrap();
    let import_modules: std::collections::BTreeSet<String> = wasmparser::Parser::new(0)
        .parse_all(&bytes)
        .filter_map(|payload| match payload.unwrap() {
            | wasmparser::Payload::ImportSection(reader) => Some(reader),
            | _ => None,
        })
        .flat_map(|reader| reader.into_imports())
        .map(|import| import.unwrap().module.to_owned())
        .collect();
    assert_eq!(import_modules, ["wasi_snapshot_preview1".to_owned()].into_iter().collect());

    // The Rust standard library's debug information would dwarf the program,
    // while function names keep traps readable.
    let custom_sections = wasmparser::Parser::new(0)
        .parse_all(&bytes)
        .filter_map(|payload| match payload.unwrap() {
            | wasmparser::Payload::CustomSection(section) => Some(section.name().to_owned()),
            | _ => None,
        })
        .collect::<Vec<_>>();
    assert!(custom_sections.iter().any(|name| name == "name"), "{custom_sections:?}");
    assert!(!custom_sections.iter().any(|name| name.starts_with(".debug")), "{custom_sections:?}");
}

#[test]
fn wasm_sps_reuses_consumed_frames_under_a_linear_memory_limit() {
    use wasm_encoder::{MemorySection, MemoryType, Module, RawSection};
    use wasmparser::{Parser, Payload};

    let fixture = Fixture::new();
    let source = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../bench/suites/tail-control/collatz-parity/codata.zy");
    let build = fixture.directory.path().join("build");
    let output = fixture
        .command(&["build"])
        .arg(source)
        .args(["-t", "wasm-sps", "--sps-fragment", "full", "--build-dir"])
        .arg(&build)
        .output()
        .unwrap();
    Fixture::stdout(&output, 0);

    // Cap the linked module itself so the same test works on Wasmtime and Node.
    // The live stack is shallow, but allocating a capture tuple on each iteration
    // would exhaust the budget even with full reuse of consumed stack slots.
    let bytes = std::fs::read(build.join("codata.sps.wasm")).unwrap();
    let mut module = Module::new();
    let mut capped = false;
    for payload in Parser::new(0).parse_all(&bytes) {
        let payload = payload.unwrap();
        if let Payload::MemorySection(memories) = payload {
            assert_eq!(memories.count(), 1);
            let memory = memories.into_iter().next().unwrap().unwrap();
            let mut section = MemorySection::new();
            section.memory(MemoryType {
                minimum: memory.initial,
                maximum: Some(128), // 8 MiB
                memory64: memory.memory64,
                shared: memory.shared,
                page_size_log2: memory.page_size_log2,
            });
            module.section(&section);
            capped = true;
        } else if let Some((id, range)) = payload.as_section() {
            let data = &bytes[range.start as usize..range.end as usize];
            module.section(&RawSection { id, data });
        }
    }
    assert!(capped);
    let path = build.join("capped.wasm");
    std::fs::write(&path, module.finish()).unwrap();
    let output =
        zydeco_cli::execution::wasm_command(&path).unwrap().arg("500000").output().unwrap();
    assert_eq!(Fixture::stdout(&output, 0), "62134795\n");
}

#[test]
fn wasm_sps_tail_calls_run_100k_iterations_without_stack_overflow() {
    let fixture = Fixture::new();
    let builtin = Path::new(env!("CARGO_MANIFEST_DIR")).join("../lib/std/builtin.zy");
    let primitive = Path::new(env!("CARGO_MANIFEST_DIR")).join("../lib/std/primitive/package.zy");
    fixture.write(
        "tail.zy",
        &format!(
            "let (/numeric) = @(import({:?})) in\n\
             param (/OS; /Int; /process; /system) : @(import({:?})) in\n\
             let fix count (n : Int) : OS =\n\
               ! numeric/int/eq OS n 0\n\
                 {{ ! system/stdio/write_line \"done\" {{ ! process/exit 0 }} }}\n\
                 {{ do next <- ! numeric/int/sub n 1; ! count next }}\n\
             in\n\
             ! count 100000\n",
            primitive.to_str().unwrap(),
            builtin.to_str().unwrap(),
        ),
    );
    let output = fixture.command(&["run", "tail.zy", "-t", "wasm-sps"]).output().unwrap();
    assert_eq!(Fixture::stdout(&output, 0), "done\n");
    assert!(output.stderr.is_empty(), "{}", String::from_utf8_lossy(&output.stderr));

    let compiled = zydeco_cli::CommandCompiler::default()
        .lower(&fixture.directory.path().join("tail.zy"))
        .unwrap()
        .render_sps_low();
    assert!(
        compiled.contains("rec label "),
        "tail loop should contify to a recursive label:\n{compiled}"
    );
    assert!(
        compiled.contains("jump count"),
        "tail loop should emit a self-jump instead of calling a closure:\n{compiled}"
    );
    // Only the exit `write_line` callback closure remains; the loop allocates no closure.
    assert_eq!(
        compiled.matches("pack-closure(").count(),
        1,
        "contified tail loop should allocate no closure package for recursion:\n{compiled}"
    );
}

#[test]
fn polymorphic_nullary_and_nested_constructors_execute_in_wasm_sps() {
    let fixture = Fixture::new();
    let builtin = Path::new(env!("CARGO_MANIFEST_DIR")).join("../lib/std/builtin.zy");
    fixture.write(
        "ctors.zy",
        &format!(
            r#"param (/VType; /Thk; /Ret; /OS; /Unit; /Int; /String; /args; /process; /system) : @(import({:?})) in
let PolyOpt (A : VType) = data
  | +None : Unit
  | +Some : A
end in
let ! check_unit (o : PolyOpt Unit) (msg : String) (next : Thk OS) : OS =
  match o
  | +None() => ! system/stdio/write "N:" next
  | +Some(_) => ! system/stdio/write msg next
  end
in
let ! mk_none : Ret (PolyOpt Unit) = ret +None() in
let ! mk_some_lit : Ret (PolyOpt Unit) = ret +Some(()) in
let ! mk_some (u : Unit) : Ret (PolyOpt Unit) = ret +Some(u) in
let ! mk_nested : Ret (PolyOpt (PolyOpt Int)) = ret +Some(+None()) in
do u <- ! args/at (Ret Unit) 0 {{ ret () }} {{ fn _ => ret () }};
do r_none <- ! mk_none;
do r_lit <- ! mk_some_lit;
do r_var <- ! mk_some u;
do nested <- ! mk_nested;
let ! finish : OS =
  match nested
  | +None() => ! process/exit 2
  | +Some(+None()) => ! system/stdio/write_line ":ok" {{ ! process/exit 0 }}
  | +Some(+Some(_)) => ! process/exit 3
  end
in
! check_unit r_none "X" {{ ! check_unit r_lit "L:" {{ ! check_unit r_var "V" finish }} }}
"#,
            builtin.to_str().unwrap(),
        ),
    );
    for target in ["interpreter", "wasm-sps"] {
        let output = fixture.command(&["run", "ctors.zy", "-t", target]).output().unwrap();
        assert_eq!(Fixture::stdout(&output, 0), "N:L:V:ok\n", "target {target}");
        assert!(output.stderr.is_empty(), "{}", String::from_utf8_lossy(&output.stderr));
    }
}

#[test]
fn line_integer_input_accepts_payload_limits_and_rejects_carrier_overflow() {
    let fixture = Fixture::new();
    fixture.write(
        "input.zy",
        &Fixture::program(
            r#"
! system/stdio/read_int
    { ! system/stdio/write "invalid" { ! process/exit 0 } }
    { fn value => ! system/stdio/write_int value { ! process/exit 0 } }
"#,
        ),
    );
    let runtime = Path::new(env!("CARGO_MANIFEST_DIR")).join("../runtime");
    for target in ["interpreter", "exe", "wasm-sps"] {
        for (input, expected) in [
            ("-4611686018427387904", "-4611686018427387904"),
            ("4611686018427387903", "4611686018427387903"),
            ("-4611686018427387905", "invalid"),
            ("4611686018427387904", "invalid"),
        ] {
            let mut child = fixture
                .command(&["run", "input.zy", "-t", target])
                .arg("-r")
                .arg(&runtime)
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()
                .unwrap();
            writeln!(child.stdin.take().unwrap(), "{input}").unwrap();
            let output = child.wait_with_output().unwrap();
            assert_eq!(Fixture::stdout(&output, 0), expected, "{target}, {input}");
            assert!(output.stderr.is_empty());
        }
    }
}
