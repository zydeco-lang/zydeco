use super::*;
use crate::{
    host::Host,
    stack::{Executable, StackRuntime},
};
use std::{path::PathBuf, process::Command};
use zydeco_foundation::pass::CompilerPass;
use zydeco_ir::{self as ir, CoreArena, CoreProgram, CoreRoot};
use zydeco_machine::memory::{Address, MemoryLayout, RetainedMemory};
use zydeco_stackir::{
    RootLowerer, SpsFragment, SpsLowConverter, high::syntax::Sps, low::syntax::SpsLow,
};
use zydeco_syntax::{App, CheckedImport, Force, ForeignParameter, ForeignTarget};

struct ForeignFixture {
    runtime: ForeignRuntime,
    memory: RetainedMemory,
    library: PathBuf,
    _directory: tempfile::TempDir,
}

impl ForeignFixture {
    const NONE: Vec<ds::SemValue> = Vec::new();

    fn new() -> Self {
        let directory = tempfile::tempdir().unwrap();
        let library = directory.path().join(if cfg!(target_os = "macos") {
            "libzyffi_boundary.dylib"
        } else {
            "libzyffi_boundary.so"
        });
        let source =
            PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../lib/tests/ffi/boundary.c");
        let output = Command::new("cc")
            .args(if cfg!(target_os = "macos") {
                &["-dynamiclib", "-fPIC"][..]
            } else {
                &["-shared", "-fPIC"][..]
            })
            .arg(source)
            .arg("-o")
            .arg(&library)
            .output()
            .expect("C compiler is required for FFI tests");
        assert!(output.status.success(), "{}", String::from_utf8_lossy(&output.stderr));
        let name = ForeignLibraryName::parse("zyffi_boundary").unwrap();
        use std::os::unix::ffi::OsStrExt;
        let filename = CString::new(library.as_os_str().as_bytes()).unwrap();
        let mut runtime = ForeignRuntime::new();
        let opened = DynamicLibrary::open_filename(&name, &filename).unwrap();
        runtime.libraries.insert(name, opened);
        Self { runtime, memory: RetainedMemory::default(), library, _directory: directory }
    }

    /// Run a stack program that can find the library, and hand back the value that it returns.
    fn evaluate<P: Executable>(&self, nodes: &P::Nodes, root: P::CompuId) -> Literal {
        let (mut input, mut output, mut stderr) = (std::io::empty(), Vec::new(), Vec::new());
        let name = ForeignLibraryName::parse("zyffi_boundary").unwrap();
        let host = Host::new(&mut input, &mut output, &mut stderr, &[])
            .with_foreign_libraries([(name, self.library.clone())].into());
        match StackRuntime::<P>::new(host, nodes, root).run() {
            | ds::ProgKont::Ret(ds::SemValue::Literal(ref value)) => value.clone(),
            | end => panic!("the call must return: {end:?}"),
        }
    }

    fn import(symbol: &str, parameters: Vec<ForeignParameter>) -> ForeignImport {
        ForeignImport {
            target: ForeignTarget {
                abi: ForeignAbi::C,
                library: ForeignLibraryName::parse("zyffi_boundary").unwrap(),
                symbol: ForeignSymbolName::parse(symbol).unwrap(),
            },
            signature: ForeignSignature::new(parameters, ForeignResult::Integer(IntegerType::UInt))
                .unwrap(),
        }
    }

    fn integer(value: u64) -> ds::SemValue {
        ds::SemValue::Literal(Literal::Integer(IntegerLiteral::UInt(value)))
    }

    fn window(&mut self, value: &[u8]) -> ds::SemValue {
        HostValue::Address(self.memory.import(value).unwrap()).into()
    }

    fn address(address: Address) -> ds::SemValue {
        HostValue::Address(address).into()
    }

    fn call(
        &mut self, symbol: &str, parameters: Vec<ForeignParameter>, arguments: Vec<ds::SemValue>,
    ) -> u64 {
        let import = Self::import(symbol, parameters);
        let ds::SemValue::Literal(Literal::Integer(IntegerLiteral::UInt(result))) =
            self.runtime.invoke(&import, arguments).unwrap()
        else {
            panic!("C call must preserve the UInt result representation")
        };
        result
    }

    fn call_result(
        &mut self, symbol: &str, result: ForeignResult, argument: Option<IntegerLiteral>,
    ) -> ds::SemValue {
        let parameters = argument
            .iter()
            .map(|value| ForeignParameter::Integer(value.integer_type().unwrap()))
            .collect();
        let mut import = Self::import(symbol, vec![]);
        import.signature = ForeignSignature::new(parameters, result).unwrap();
        let arguments = argument
            .into_iter()
            .map(|value| ds::SemValue::Literal(Literal::Integer(value)))
            .collect();
        self.runtime.invoke(&import, arguments).unwrap()
    }
}

#[test]
fn preserves_every_integer_width_and_signedness() {
    let mut fixture = ForeignFixture::new();
    for (integer, minimum, maximum) in [
        (IntegerType::Int8, i8::MIN as i128, i8::MAX as i128),
        (IntegerType::Int16, i16::MIN as i128, i16::MAX as i128),
        (IntegerType::Int32, i32::MIN as i128, i32::MAX as i128),
        (IntegerType::Int64, i64::MIN as i128, i64::MAX as i128),
        (
            IntegerType::Int,
            zydeco_syntax::word::RuntimeWord::SIGNED_MIN as i128,
            zydeco_syntax::word::RuntimeWord::SIGNED_MAX as i128,
        ),
        (IntegerType::UInt8, 0, u8::MAX as i128),
        (IntegerType::UInt16, 0, u16::MAX as i128),
        (IntegerType::UInt32, 0, u32::MAX as i128),
        (IntegerType::UInt64, 0, u64::MAX as i128),
        (IntegerType::UInt, 0, zydeco_syntax::word::RuntimeWord::UNSIGNED_MAX as i128),
    ] {
        for value in [minimum, maximum] {
            let literal = IntegerLiteral::from_value(value, integer);
            let returned = fixture.call_result(
                &format!("zyffi_{}", integer.source_name()),
                ForeignResult::Integer(integer),
                Some(literal),
            );
            assert!(
                matches!(returned, ds::SemValue::Literal(Literal::Integer(actual)) if actual == literal)
            );
        }
    }
    for (integer, expected) in [
        (IntegerType::Int8, -128),
        (IntegerType::Int16, -32640),
        (IntegerType::Int32, -2147450752),
        (IntegerType::UInt8, 128),
        (IntegerType::UInt16, 32896),
        (IntegerType::UInt32, 2147516544),
    ] {
        let returned = fixture.call_result(
            &format!("zyffi_dirty_{}", integer.source_name()),
            ForeignResult::Integer(integer),
            None,
        );
        assert!(matches!(returned, ds::SemValue::Literal(Literal::Integer(actual))
            if actual == IntegerLiteral::from_value(expected, integer)));
    }
}

#[test]
fn void_calls_execute_and_resume_with_unit() {
    let mut fixture = ForeignFixture::new();
    for value in
        [zydeco_syntax::word::RuntimeWord::SIGNED_MIN, zydeco_syntax::word::RuntimeWord::SIGNED_MAX]
    {
        let literal = IntegerLiteral::Int(value);
        let returned = fixture.call_result("zyffi_save", ForeignResult::Unit, Some(literal));
        assert!(matches!(returned, ds::SemValue::Triv(Triv)));
        let returned = fixture.call_result(
            "zyffi_saved_value",
            ForeignResult::Integer(IntegerType::Int),
            None,
        );
        assert!(
            matches!(returned, ds::SemValue::Literal(Literal::Integer(actual)) if actual == literal)
        );
    }
}

#[test]
fn calls_c_with_zero_scalar_and_borrowed_arguments() {
    use ForeignParameter::Address as B;
    const U: ForeignParameter = ForeignParameter::Integer(IntegerType::UInt);
    let mut fixture = ForeignFixture::new();
    assert_eq!(
        fixture.call("zyffi_zero", vec![], vec![]),
        zydeco_syntax::word::RuntimeWord::UNSIGNED_MAX
    );
    for value in [0, 7, 1 << 62, zydeco_syntax::word::RuntimeWord::UNSIGNED_MAX] {
        assert_eq!(
            fixture.call("zyffi_echo", vec![U], vec![ForeignFixture::integer(value)]),
            value
        );
    }
    for (bytes, expected) in [(b"".as_slice(), 0), (b"hello".as_slice(), 1389), (&[0, 255], 514)] {
        let window = fixture.window(bytes);
        assert_eq!(
            fixture.call(
                "zyffi_bytes",
                vec![B, U],
                vec![window, ForeignFixture::integer(bytes.len() as u64)]
            ),
            expected
        );
    }
    assert_eq!(fixture.runtime.functions.len(), 3, "repeated calls reuse their interfaces");
}

#[test]
fn borrows_shared_subranges_of_retained_immutable_storage() {
    let mut fixture = ForeignFixture::new();
    let base = fixture.memory.import(b"..hello!!").unwrap();
    for (offset, length, expected) in [(2, 5, 1389), (3, 3, 872), (7, 0, 0)] {
        let address = base.offset(offset);
        assert_eq!(
            fixture.call(
                "zyffi_bytes",
                vec![ForeignParameter::Address, ForeignParameter::Integer(IntegerType::UInt)],
                vec![ForeignFixture::address(address), ForeignFixture::integer(length as u64)]
            ),
            expected
        );
    }
}

#[test]
fn preserves_source_order_across_six_explicit_c_arguments() {
    use ForeignParameter::Address as B;
    const U: ForeignParameter = ForeignParameter::Integer(IntegerType::UInt);
    let mut fixture = ForeignFixture::new();
    let hello = fixture.window(b"hello");
    let world = fixture.window(b"world");
    let empty = fixture.window(b"");
    assert_eq!(
        fixture.call(
            "zyffi_mixed",
            vec![U, B, U, B, U, U],
            vec![
                ForeignFixture::integer(1 << 62),
                hello.clone(),
                ForeignFixture::integer(5),
                world.clone(),
                ForeignFixture::integer(5),
                ForeignFixture::integer(7),
            ]
        ),
        4_611_692_048_561_472_874
    );
    assert_eq!(
        fixture.call(
            "zyffi_three_bytes",
            vec![B, U, B, U, B, U],
            vec![
                hello,
                ForeignFixture::integer(5),
                empty,
                ForeignFixture::integer(0),
                world,
                ForeignFixture::integer(5),
            ]
        ),
        8409
    );
    assert_eq!(
        fixture.call("zyffi_six", vec![U; 6], (1..=6).map(ForeignFixture::integer).collect()),
        183
    );
}

#[test]
fn rejects_invalid_runtime_arguments_before_loading_or_calling() {
    use ForeignParameter::Address as B;
    const U: ForeignParameter = ForeignParameter::Integer(IntegerType::UInt);
    let mut runtime = ForeignRuntime::new();
    for (parameters, arguments) in [
        (vec![U], vec![]),
        (vec![], vec![ForeignFixture::integer(1)]),
        (vec![U], vec![ds::SemValue::VCons([].into())]),
        (vec![B], vec![ForeignFixture::integer(1)]),
        (vec![U], vec![ds::SemValue::Literal(Literal::Integer(IntegerLiteral::UInt32(1)))]),
    ] {
        let import = ForeignFixture::import("zyffi_echo", parameters);
        assert!(
            matches!(runtime.invoke(&import, arguments), Err(ForeignRuntimeError::InvalidArguments(symbol)) if symbol == import.target.symbol)
        );
        assert!(runtime.libraries.is_empty());
        assert!(runtime.functions.is_empty());
    }
}

#[test]
fn the_stack_machine_calls_foreign_functions() {
    let fixture = ForeignFixture::new();
    let parameters = vec![ForeignParameter::Integer(IntegerType::UInt); 6];
    let import = ForeignFixture::import("zyffi_six", parameters);
    let expected = Literal::Integer(IntegerLiteral::UInt(183));
    let mut arena = CoreArena::default();
    let function = arena.values.alloc(ir::syntax::Value::Foreign(CheckedImport::C(import)));
    let function = arena.compus.alloc(ir::syntax::Computation::Force(Force(function)));
    // The function weighs its arguments, so their order matters.
    let root = (1..=6).fold(function, |function, argument| {
        let argument = Literal::Integer(IntegerLiteral::UInt(argument));
        let argument = arena.values.alloc(ir::syntax::Value::Lit(argument));
        arena.compus.alloc(ir::syntax::Computation::VApp(App(function, argument)))
    });
    let program = CoreProgram::new(arena, CoreRoot::Compu(root));
    let mut lowerer = RootLowerer { fragment: SpsFragment::BranchJoin };
    let sps = lowerer.run_with_builtin(&program, None);
    let (nodes, root) = (&sps.as_program().arena().inner, sps.as_program().root());
    assert_eq!(fixture.evaluate::<Sps>(nodes, root), expected);
    let low = SpsLowConverter.run_infallible(sps);
    assert_eq!(fixture.evaluate::<SpsLow>(&low.arena().inner, low.root()), expected);
}

#[test]
fn missing_library_is_a_recoverable_loader_error() {
    let mut runtime = ForeignRuntime::new();
    let mut import = ForeignFixture::import("zyffi_zero", vec![]);
    import.target.library =
        ForeignLibraryName::parse("zydeco_ffi_missing_library_83710a6f").unwrap();
    for _ in 0..2 {
        assert!(
            matches!(runtime.invoke(&import, ForeignFixture::NONE), Err(ForeignRuntimeError::OpenLibrary { library, .. }) if library == import.target.library)
        );
        assert!(runtime.libraries.is_empty());
        assert!(runtime.functions.is_empty());
    }
}

#[test]
fn missing_symbol_does_not_poison_subsequent_calls() {
    let mut fixture = ForeignFixture::new();
    let import = ForeignFixture::import("zyffi_missing_symbol", vec![]);
    assert!(
        matches!(fixture.runtime.invoke(&import, ForeignFixture::NONE), Err(ForeignRuntimeError::MissingSymbol { library, symbol, .. })
        if library == import.target.library && symbol == import.target.symbol)
    );
    assert!(fixture.runtime.functions.is_empty());
    assert_eq!(
        fixture.call("zyffi_zero", vec![], vec![]),
        zydeco_syntax::word::RuntimeWord::UNSIGNED_MAX
    );
}

#[test]
fn foreign_borrows_preserve_concrete_storage_alignment_and_contents() {
    let mut fixture = ForeignFixture::new();
    let mut octets = vec![0; 64];
    octets[0] = 7;
    octets[4..8].copy_from_slice(&16909060u32.to_le_bytes());
    let layout = MemoryLayout::for_request(64, 64).unwrap();
    let base = layout.allocate().unwrap();
    // SAFETY: this allocation is exclusive and octets initializes its entire extent.
    unsafe {
        base.write(&octets);
        fixture.memory.retain(base, layout).unwrap();
    }
    for (offset, length, expected) in [(0, 64, 1), (1, 63, 0), (0, 64, 1)] {
        let address = base.offset(offset);
        assert_eq!(
            fixture.call(
                "zyffi_record",
                vec![ForeignParameter::Address, ForeignParameter::Integer(IntegerType::UInt)],
                vec![ForeignFixture::address(address), ForeignFixture::integer(length as u64)]
            ),
            expected
        );
    }
}

#[test]
fn mutable_c_output_preserves_failed_preflight_and_initializes_fields() {
    let mut fixture = ForeignFixture::new();
    let layout = MemoryLayout::for_request(8, 4).unwrap();
    let address = layout.allocate().unwrap();
    // SAFETY: exclusive allocation of eight bytes; both C calls receive its correct base.
    unsafe {
        address.write(&[0x58; 8]);
    }
    let mut import = ForeignFixture::import("zyffi_write_record", vec![]);
    import.signature = ForeignSignature::new(
        vec![
            ForeignParameter::Address,
            ForeignParameter::Integer(IntegerType::UInt),
            ForeignParameter::Integer(IntegerType::UInt8),
            ForeignParameter::Integer(IntegerType::UInt32),
        ],
        ForeignResult::Integer(IntegerType::Int32),
    )
    .unwrap();
    for (capacity, expected) in [(7, -1), (8, 0)] {
        let arguments = vec![
            ForeignFixture::address(address),
            ForeignFixture::integer(capacity),
            ds::SemValue::Literal(Literal::Integer(IntegerLiteral::UInt8(7))),
            ds::SemValue::Literal(Literal::Integer(IntegerLiteral::UInt32(42))),
        ];
        let value = fixture.runtime.invoke(&import, arguments).unwrap();
        assert!(
            matches!(value, ds::SemValue::Literal(Literal::Integer(IntegerLiteral::Int32(actual))) if actual == expected)
        );
        if capacity == 7 {
            assert_eq!(unsafe { address.bytes(8) }, &[0x58; 8]);
        }
    }
    assert_eq!(unsafe { address.bytes(4) }, &[7, 0x58, 0x58, 0x58]);
    assert_eq!(unsafe { address.offset(4).bytes(4) }, &42u32.to_ne_bytes());
    unsafe {
        layout.deallocate(address);
    }
}

#[test]
fn rejects_foreign_integers_outside_the_payload_before_resuming() {
    let mut fixture = ForeignFixture::new();
    for (symbol, integer) in [
        ("zyffi_int_below_range", IntegerType::Int),
        ("zyffi_int_above_range", IntegerType::Int),
        ("zyffi_uint_above_range", IntegerType::UInt),
    ] {
        let mut import = ForeignFixture::import(symbol, vec![]);
        import.signature = ForeignSignature::new(vec![], ForeignResult::Integer(integer)).unwrap();
        assert!(matches!(fixture.runtime.invoke(&import, ForeignFixture::NONE),
            Err(ForeignRuntimeError::InvalidResult(name)) if name == import.target.symbol));
    }
    // An invalid argument fails before trying to load even a nonexistent symbol.
    for literal in [
        IntegerLiteral::Int(i64::MIN),
        IntegerLiteral::Int(i64::MAX),
        IntegerLiteral::UInt(u64::MAX),
    ] {
        let integer = literal.integer_type().unwrap();
        let import =
            ForeignFixture::import("must_not_load", vec![ForeignParameter::Integer(integer)]);
        assert!(matches!(
            fixture
                .runtime
                .invoke(&import, vec![<ds::SemValue>::Literal(Literal::Integer(literal))]),
            Err(ForeignRuntimeError::InvalidArguments(_))
        ));
    }
    assert_eq!(
        fixture.call("zyffi_zero", vec![], vec![]),
        zydeco_syntax::word::RuntimeWord::UNSIGNED_MAX
    );
}
