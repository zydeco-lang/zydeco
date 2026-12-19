use std::{
    path::PathBuf,
    process::{Command, Output},
};

struct RuntimeFixture {
    workspace: PathBuf,
    directory: tempfile::TempDir,
}

impl RuntimeFixture {
    fn new() -> Self {
        Self {
            workspace: PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(".."),
            directory: tempfile::tempdir().unwrap(),
        }
    }

    fn source(&self, body: &str) -> PathBuf {
        let source = self.directory.path().join("runtime.zy");
        std::fs::write(
            &source,
            format!(
            "let (/numeric) = @(import(\"{}\")) in param (/Addr; /OS; /Ret; /Int8; /Int16; /Int32; /Int64; /Int; /UInt8; /UInt16; /UInt32; /UInt64; /UInt; /Float32; /Float64; /String; /memory_ops; /process; /system; builtin) : @(import(\"{}\")) in let memory_builtin : @(import(\"{}\")) = (= Addr, memory_ops) in let (/memory; /scalar) = memory_ops in {body}\n",
                self.workspace.join("lib/std/primitive/package.zy").display(),
                self.workspace.join("lib/std/builtin.zy").display(),
                self.workspace.join("lib/std/builtin/memory.zy").display(),
            ),
        )
        .unwrap();
        source
    }

    fn run(&self, body: &str, backend: &str) -> Output {
        let source = self.source(body);
        let build = self.directory.path().join("build");
        let mut command = Command::new(env!("CARGO_BIN_EXE_zydeco"));
        if backend == "interpreter" {
            return command.arg("run").arg(&source).output().unwrap();
        }
        command.arg("build").arg(&source).args(["--target", backend, "--build-dir"]).arg(&build);
        if backend == "exe" {
            command.arg("--runtime-dir").arg(self.workspace.join("runtime")).arg("--execute");
            return command.output().unwrap();
        }
        let output = command.output().unwrap();
        assert!(output.status.success(), "{}", String::from_utf8_lossy(&output.stderr));
        zydeco_cli::execution::wasm_command(&build.join("runtime.sps.wasm"))
            .unwrap()
            .output()
            .unwrap()
    }

    // A fixpoint's parameters stay unknown during normalization, so these cases
    // execute residual instructions even when the caller supplies literals.
    fn arithmetic_case(ty: &str, operation: &str, first: &str, second: &str, tail: &str) -> String {
        let group = ty.to_lowercase();
        format!(
            "let fix calculate (x : {ty}) (y : {ty}) : Ret {ty} = do result <- ! numeric/{group}/{operation} x y; ret result in do result <- ! calculate {first} {second}; do text <- ! numeric/{group}/to_string result; ! system/stdio/write_line text {{ {tail} }}"
        )
    }

    fn assert_failure(output: Output, expected: &str, context: &str) {
        let diagnostic = String::from_utf8_lossy(&output.stderr);
        assert!(!output.status.success(), "{context}: failure must stop execution");
        assert!(output.status.code().is_some(), "{context}: must not terminate by signal");
        assert!(diagnostic.contains(expected), "{context}: {diagnostic}");
        assert!(!diagnostic.contains("panicked"), "{context}: {diagnostic}");
        assert!(output.stdout.is_empty(), "{context}: must not produce stdout");
    }
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn string_construction_stops_on_allocation_failure() {
    let fixture = RuntimeFixture::new();
    let materialize = fixture.workspace.join("lib/std/text/materialize.zy");
    let contract = fixture.workspace.join("lib/std/builtin/memory.zy");
    let program = format!(
        r#"
let denied : @(import({contract:?})) = (
  = Addr,
  #memory = (
    #null = memory/null,
    #offset = memory/offset,
    #allocate = {{ fn R _ _ fail _ => ! fail 1 }},
    #free = memory/free,
    #retain = memory/retain,
    #copy = memory/copy,
    #copy_from_byte_array = memory/copy_from_byte_array,
    #fill = memory/fill,
    #load_addr = memory/load_addr,
    #store_addr = memory/store_addr,
    #from_string = memory/from_string,
    #to_string = memory/to_string,
    #to_byte_array = memory/to_byte_array
  ),
  = scalar,
  ()
) in
let (/whole) = denied |> (@(import({materialize:?}))) in
do empty <- ! whole/append "" "";
do text <- ! whole/append empty "λ";
! system/stdio/write_line text {{ ! process/exit 0 }}
"#,
    );
    for backend in ["interpreter", "exe", "wasm-sps"] {
        RuntimeFixture::assert_failure(
            fixture.run(&program, backend),
            "pattern match failed",
            backend,
        );
    }
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn host_transfers_preserve_the_environment_arguments_and_caller() {
    let fixture = RuntimeFixture::new();
    // The host supplies two words (address and count), then one (the decoded string),
    // then none (missing argument). Each transfer must preserve captures and the caller.
    let operations = fixture.workspace.join("lib/std/text/operations.zy");
    let program = format!(
        r#"
let (/string) = builtin |> (@(import({operations:?}))) in
do bias <- ! string/length "abc";
do joined <- ! string/append "12:" "34";
let ! combine (input : String) : Ret Int =
  ! string/split_once (Ret Int) input ':' {{ ret -1 }} {{
    fn left right =>
      do first <- ! string/parse_int (Ret Int) left {{ ret -2 }} {{
        fn x => ! numeric/int/add x bias
      }};
      ! string/parse_int (Ret Int) right {{ ret -3 }} {{
        fn y => ! string/parse_int (Ret Int) input {{
          do high <- ! numeric/int/mul first 100;
          ! numeric/int/add high y
        }} {{ fn _ => ret -4 }}
      }}
  }}
in
do pair <- ! memory/from_string (Ret Int) joined {{ fn _ => ret -5 }} {{
  fn address count => ! memory/to_string (Ret Int) address count {{ fn _ => ret -6 }} {{
    fn input => ! system/args/at (Ret Int) -1 {{ ! combine input }} {{ fn _ => ret -7 }}
  }}
}};
do answer <- ! numeric/int/sub pair bias;
! system/stdio/write_int answer {{ ! process/exit 0 }}
"#
    );
    for backend in ["interpreter", "exe", "wasm-sps"] {
        let output = fixture.run(&program, backend);
        assert!(output.status.success(), "{backend}: {output:?}");
        assert_eq!(output.stdout, b"1531", "{backend}");
        assert!(output.stderr.is_empty(), "{backend}: {output:?}");
    }
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn inline_arithmetic_executes_at_every_numeric_width() {
    let fixture = RuntimeFixture::new();
    let mut cases = Vec::new();
    for ty in
        ["Int8", "Int16", "Int32", "Int64", "Int", "UInt8", "UInt16", "UInt32", "UInt64", "UInt"]
    {
        for (operation, expected) in
            [("add", "23"), ("sub", "17"), ("mul", "60"), ("div", "6"), ("mod", "2")]
        {
            cases.push((ty, operation, "20", "3", expected));
        }
    }
    for ty in ["Float32", "Float64"] {
        for (operation, expected) in [("add", "23"), ("sub", "17"), ("mul", "60"), ("div", "4")] {
            cases.push((
                ty,
                operation,
                "20.0",
                if operation == "div" { "5.0" } else { "3.0" },
                expected,
            ));
        }
    }
    cases.extend([
        ("Int64", "add", "9223372036854775807", "1", "-9223372036854775808"),
        ("Int64", "div", "-9223372036854775808", "-1", "-9223372036854775808"),
        ("Int64", "mod", "-9223372036854775808", "-1", "0"),
        ("UInt64", "sub", "0", "1", "18446744073709551615"),
        ("UInt64", "add", "18446744073709551615", "1", "0"),
        ("UInt64", "div", "18446744073709551615", "2", "9223372036854775807"),
        ("Int8", "add", "127", "1", "-128"),
        ("Int16", "add", "32767", "1", "-32768"),
        ("Int32", "mul", "1073741824", "4", "0"),
        ("Int", "add", "4611686018427387903", "1", "-4611686018427387904"),
        ("UInt8", "sub", "0", "1", "255"),
        ("UInt16", "mul", "32768", "2", "0"),
        ("UInt32", "add", "4294967295", "1", "0"),
        ("UInt", "add", "9223372036854775807", "1", "0"),
        ("Int", "mul", "2305843009213693952", "2", "-4611686018427387904"),
        ("Int", "sub", "-4611686018427387904", "1", "4611686018427387903"),
        ("Int", "sub", "-4611686018427387903", "1", "-4611686018427387904"),
        ("Int", "div", "-4611686018427387904", "-1", "-4611686018427387904"),
        ("Int", "mod", "-4611686018427387904", "-1", "0"),
        ("Int", "div", "-20", "3", "-6"),
        ("Int", "mod", "-20", "3", "-2"),
        ("UInt", "add", "4611686018427387903", "1", "4611686018427387904"),
        ("UInt", "sub", "0", "1", "9223372036854775807"),
        ("UInt", "div", "9223372036854775807", "2", "4611686018427387903"),
        ("UInt", "mod", "9223372036854775807", "2", "1"),
        ("Float32", "add", "0.1", "0.2", "0.3"),
        ("Float64", "add", "0.1", "0.2", "0.30000000000000004"),
        ("Float32", "add", "-0.0", "-0.0", "-0"),
        ("Float64", "add", "-0.0", "-0.0", "-0"),
        ("Float32", "div", "1.0", "0.0", "inf"),
        ("Float64", "div", "0.0", "0.0", "NaN"),
    ]);
    // Bound source nesting so this matrix tests arithmetic, rather than frontend stack depth.
    for cases in cases.chunks(24) {
        let body = cases.iter().rev().fold(
            "! process/exit 0".to_owned(),
            |tail, (ty, operation, first, second, _)| {
                RuntimeFixture::arithmetic_case(ty, operation, first, second, &tail)
            },
        );
        let expected =
            cases.iter().map(|(_, _, _, _, text)| format!("{text}\n")).collect::<String>();
        for backend in ["interpreter", "exe", "wasm-sps"] {
            let output = fixture.run(&body, backend);
            assert!(
                output.status.success(),
                "{backend}: {}",
                String::from_utf8_lossy(&output.stderr)
            );
            assert_eq!(String::from_utf8_lossy(&output.stdout), expected, "{backend}");
            assert!(
                output.stderr.is_empty(),
                "{backend}: {}",
                String::from_utf8_lossy(&output.stderr)
            );
        }
    }
}

#[test]
fn native_arithmetic_lowers_to_primitives_without_runtime_arithmetic_calls() {
    use zydeco_cli::{CommandCompiler, TargetArchitecture, TargetOs};
    use zydeco_stackir::low::syntax::{Computation, ExternalFunction, Value};
    use zydeco_syntax::PrimitiveOp;

    let fixture = RuntimeFixture::new();
    for (ty, operation) in [
        ("Int32", "add"),
        ("Int", "sub"),
        ("UInt", "mul"),
        ("Int", "div"),
        ("UInt", "mod"),
        ("Float32", "add"),
        ("Float64", "add"),
    ] {
        let float = ty.starts_with("Float");
        let body = RuntimeFixture::arithmetic_case(
            ty,
            operation,
            if float { "20.0" } else { "20" },
            if float { "3.0" } else { "3" },
            "! process/exit 0",
        );
        // Exercise the primitive emitter before constant propagation folds the two literals.
        let backend = CommandCompiler::default()
            .with_sps_passes(zydeco_cli::SpsPlan::None)
            .lower(&fixture.source(&body))
            .unwrap();
        let low = backend.render_sps_low();
        let host_call = format!("<extern:{}_{operation}/2>", ty.to_lowercase());
        assert!(!low.contains(&host_call), "{low}");
        let arena = &backend.sps_low.arena().inner;
        assert!(
            arena.values.iter().any(|(_, value)| matches!(value, Value::Primitive(_))),
            "{ty}/{operation}: {low}"
        );
        assert!(
            arena.compus.iter().all(|(_, compu)| {
                !matches!(
                    compu,
                    Computation::ExternCall(call)
                        if matches!(
                            call.function,
                            ExternalFunction::Host(role) if PrimitiveOp::from_host(role).is_some()
                        )
                )
            }),
            "{ty}/{operation}: {low}"
        );
        for arch in [TargetArchitecture::X86_64, TargetArchitecture::Aarch64] {
            for target in [TargetOs::Linux, TargetOs::Macos] {
                let object = backend.emit_native(arch, target).unwrap().object;
                match target {
                    | TargetOs::Linux => {
                        assert!(object.starts_with(b"\x7fELF"), "{arch}/{target:?}")
                    }
                    | TargetOs::Macos => {
                        assert!(
                            object.starts_with(&0xFEED_FACF_u32.to_le_bytes()),
                            "{arch}/{target:?}"
                        )
                    }
                }
            }
        }
    }
}

#[test]
fn arithmetic_modules_import_only_their_remaining_host_calls() {
    let fixture = RuntimeFixture::new();
    let source = fixture.source(
        "let fix add (x : Int) (y : Int) : Ret Int = ! numeric/int/add x y in do result <- ! add 20 22; ! process/exit result",
    );
    let backend = zydeco_cli::CommandCompiler::default().lower(&source).unwrap();
    let module = backend.emit_wasm_sps().unwrap();
    let imports = wasmparser::Parser::new(0)
        .parse_all(&module)
        .filter_map(|payload| match payload.unwrap() {
            | wasmparser::Payload::ImportSection(imports) => Some(imports),
            | _ => None,
        })
        .flat_map(|imports| imports.into_imports())
        .map(|import| import.unwrap().name)
        .collect::<std::collections::BTreeSet<_>>();
    assert_eq!(
        imports,
        [
            "__indirect_function_table",
            "__linear_memory",
            "zydeco_exit",
            "zydeco_runtime_error",
            "zydeco_wasm_alloc",
            "zydeco_wasm_stack_pop",
            "zydeco_wasm_stack_push",
        ]
        .into_iter()
        .collect()
    );
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn float_text_agrees_across_runtime_backends() {
    let fixture = RuntimeFixture::new();
    let cases = [
        ("float32", "add -0.0 -0.0", (-0.0_f32).to_string()),
        ("float64", "add -0.0 -0.0", (-0.0_f64).to_string()),
        ("float32", "add 0.1 0.2", (0.1_f32 + 0.2).to_string()),
        ("float64", "add 0.1 0.2", (0.1_f64 + 0.2).to_string()),
        ("float32", "add 1e21 0.0", 1e21_f32.to_string()),
        ("float64", "add 1e21 0.0", 1e21_f64.to_string()),
        ("float32", "div 1.0 0.0", f32::INFINITY.to_string()),
        ("float64", "div -1.0 0.0", f64::NEG_INFINITY.to_string()),
        ("float64", "div 0.0 0.0", f64::NAN.to_string()),
        ("float32", "add 1e-45 0.0", f32::from_bits(1).to_string()),
        ("float64", "add 5e-324 0.0", f64::from_bits(1).to_string()),
        ("float64", "add 1.7976931348623157e308 0.0", f64::MAX.to_string()),
    ];
    let body = cases.iter().rev().fold("! process/exit 0".to_owned(), |tail, (group, operation, _)| {
        format!(
            "do value <- ! numeric/{group}/{operation}; do text <- ! numeric/{group}/to_string value; ! system/stdio/write_line text {{ {tail} }}"
        )
    });
    let expected = cases.iter().map(|(_, _, text)| format!("{text}\n")).collect::<String>();
    for backend in ["interpreter", "exe", "wasm-sps"] {
        let output = fixture.run(&body, backend);
        assert!(output.status.success(), "{backend}: {}", String::from_utf8_lossy(&output.stderr));
        assert_eq!(String::from_utf8_lossy(&output.stdout), expected, "{backend}");
        assert!(output.stderr.is_empty(), "{backend}: {}", String::from_utf8_lossy(&output.stderr));
    }
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn standard_error_uses_its_own_injected_stream() {
    let fixture = RuntimeFixture::new();
    let body = r#"
do writer <- ! system/stdio/stderr;
do message <- ! bytes/from_string "stderr only\n";
let failed = { fn (_ : Int) (_ : String) => ! process/exit 42 } in
! bytes/unsafe/with_window OS message { fn _ => ! process/exit 42 } {
  fn address count =>
    ! system/io/write_all writer address count failed {
      ! system/io/flush writer failed {
        ! system/io/close_writer writer failed {
          ! system/stdio/write "stdout only\n" { ! process/exit 0 }
        }
      }
    }
}
"#;
    let body = format!(
        "let (/Bytes; /bytes) = memory_builtin |> (@(import(\"{}\"))) in {body}",
        fixture.workspace.join("lib/std/text/bytes.zy").display(),
    );
    for backend in ["interpreter", "exe", "wasm-sps"] {
        let output = fixture.run(&body, backend);
        assert!(output.status.success(), "{backend}: {}", String::from_utf8_lossy(&output.stderr));
        assert_eq!(String::from_utf8_lossy(&output.stdout), "stdout only\n", "{backend}");
        assert_eq!(String::from_utf8_lossy(&output.stderr), "stderr only\n", "{backend}");
    }
    let captured = zydeco_cli::CommandCompiler::default()
        .test_io(&fixture.directory.path().join("runtime.zy"), &[], "")
        .unwrap();
    assert_eq!(captured.code, 0);
    assert_eq!(captured.output, "stdout only\n");
    assert_eq!(captured.stderr, "stderr only\n");
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn integer_zero_divisors_are_runtime_errors_at_every_width() {
    let fixture = RuntimeFixture::new();
    for integer in
        ["int8", "int16", "int32", "int64", "int", "uint8", "uint16", "uint32", "uint64", "uint"]
    {
        for (operation, message) in
            [("div", "integer division by zero"), ("mod", "integer remainder by zero")]
        {
            let body =
                format!("do result <- ! numeric/{integer}/{operation} 7 0; ! process/exit 0");
            for backend in ["interpreter", "exe", "wasm-sps"] {
                RuntimeFixture::assert_failure(
                    fixture.run(&body, backend),
                    message,
                    &format!("{integer}/{operation}: {backend}"),
                );
            }
        }
    }
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn inline_division_errors_keep_their_position_between_effects() {
    let fixture = RuntimeFixture::new();
    let body = r#"
let fix divide (x : Int) (y : Int) : Ret Int = ! numeric/int/div x y in
! system/stdio/write_line "before" {
  do unused <- ! divide 7 0;
  ! system/stdio/write_line "after" { ! process/exit 0 }
}
"#;
    for backend in ["interpreter", "exe", "wasm-sps"] {
        let mut output = fixture.run(body, backend);
        assert_eq!(String::from_utf8_lossy(&output.stdout), "before\n", "{backend}");
        output.stdout.clear();
        RuntimeFixture::assert_failure(output, "integer division by zero", backend);
    }
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn inline_boxed_results_survive_native_collection() {
    let fixture = RuntimeFixture::new();
    // Allocate more than a semispace of boxed results. The raw arithmetic result
    // must survive allocation without being mistaken for a tagged GC root.
    let body = r#"
let fix churn (n : Int) (value : Float64) : Ret Float64 =
  ! numeric/int/eq (Ret Float64) n 0 { ret value } {
    do next <- ! numeric/float64/add value 1.0;
    do remaining <- ! numeric/int/sub n 1;
    ! churn remaining next
  }
in
do result <- ! churn 100000 1.5;
! numeric/float64/eq OS result 100001.5 { ! process/exit 0 } { ! process/exit 42 }
"#;
    let output = fixture.run(body, "exe");
    assert!(output.status.success(), "{}", String::from_utf8_lossy(&output.stderr));
    assert!(output.stdout.is_empty());
    assert!(output.stderr.is_empty());
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[test]
fn integer_division_and_remainder_preserve_wrapping_at_every_width() {
    let fixture = RuntimeFixture::new();
    let cases = [
        ("int8", "-128", "-1", "-128", "0"),
        ("int16", "-32768", "-1", "-32768", "0"),
        ("int32", "-2147483648", "-1", "-2147483648", "0"),
        ("int", "-4611686018427387904", "-1", "-4611686018427387904", "0"),
        ("uint8", "7", "2", "3", "1"),
        ("uint16", "7", "2", "3", "1"),
        ("uint32", "7", "2", "3", "1"),
        ("uint", "7", "2", "3", "1"),
    ];
    let body = cases.into_iter().fold("! process/exit 0".to_owned(), |tail, (integer, first, second, quotient, remainder)| {
        format!("do q <- ! numeric/{integer}/div {first} {second}; do r <- ! numeric/{integer}/mod {first} {second}; ! numeric/{integer}/eq OS q {quotient} {{ ! numeric/{integer}/eq OS r {remainder} {{ {tail} }} {{ ! process/exit 42 }} }} {{ ! process/exit 42 }}")
    });
    for backend in ["interpreter", "exe", "wasm-sps"] {
        let output = fixture.run(&body, backend);
        assert!(output.status.success(), "{backend}: {}", String::from_utf8_lossy(&output.stderr));
        assert!(output.stdout.is_empty());
    }
}

#[test]
fn integer_decoding_rejects_noncanonical_storage_on_every_backend() {
    let fixture = RuntimeFixture::new();
    for (integer, high) in [("int", 64), ("int", 191), ("uint", 128)] {
        let body = format!(
            r#"
let (/Bytes; /bytes) = memory_builtin |> (@(import("{root}/lib/std/text/bytes.zy"))) in
let codecs = memory_builtin |> (@(import("{root}/lib/std/numeric/codecs.zy"))) in
do prefix <- ! bytes/from_string "1234567";
do high <- ! bytes/singleton {high};
do invalid <- ! bytes/append prefix high;
! bytes/unsafe/with_window OS invalid {{ fn _ => ! process/exit 42 }} {{
    fn address _ => ! scalar/{integer}/load_le OS address {{ fn _ => ! system/stdio/write_line "must not resume" {{ ! process/exit 0 }} }}
}}
"#,
            root = fixture.workspace.display()
        );
        for backend in ["interpreter", "exe", "wasm-sps"] {
            RuntimeFixture::assert_failure(
                fixture.run(&body, backend),
                "integer exceeds the tagged payload range",
                backend,
            );
        }
    }
}

#[test]
fn integer_parsing_and_byte_codecs_reject_out_of_range_values() {
    let fixture = RuntimeFixture::new();
    let mut tail = "! process/exit 0".to_owned();
    for value in ["-4611686018427387905", "4611686018427387904", "9223372036854775807"] {
        tail = format!(
            "! text/string/parse_int OS \"{value}\" {{ {tail} }} {{ fn _ => ! process/exit 42 }}"
        );
    }
    for value in ["-4611686018427387904", "4611686018427387903"] {
        tail = format!(
            "! text/string/parse_int OS \"{value}\" {{ ! process/exit 42 }} {{ fn value => ! numeric/int/eq OS value {value} {{ {tail} }} {{ ! process/exit 42 }} }}"
        );
    }
    for (integer, high) in [("int", 64), ("int", 128), ("int", 191), ("uint", 128), ("uint", 255)] {
        tail = format!(
            "do high <- ! bytes/singleton {high}; do invalid <- ! bytes/append prefix high; ! codecs/{integer}/from_le_bytes OS invalid {{ {tail} }} {{ fn _ => ! process/exit 42 }}"
        );
    }
    let body = format!(
        r#"
let text = @(import("{root}/lib/std/text/branches.zy")) in
let (/Bytes; /bytes) = memory_builtin |> (@(import("{root}/lib/std/text/bytes.zy"))) in
let codecs = memory_builtin |> (@(import("{root}/lib/std/numeric/codecs.zy"))) in
do prefix <- ! bytes/from_string "1234567";
{tail}
"#,
        root = fixture.workspace.display()
    );
    for backend in ["interpreter", "exe", "wasm-sps"] {
        let output = fixture.run(&body, backend);
        assert!(output.status.success(), "{backend}: {}", String::from_utf8_lossy(&output.stderr));
        assert!(output.stdout.is_empty());
    }
}
