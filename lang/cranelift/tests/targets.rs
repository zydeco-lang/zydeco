use std::path::PathBuf;
use std::sync::Arc;
use zydeco_cranelift::{
    CExportEntry, Emitter, NativeArch, NativeEntry, NativeOs, NativeTarget, emit_guard_object,
};
use zydeco_foundation::pass::CompilerPass;
use zydeco_session::CompilerSession;
use zydeco_session::source::{PackageId, Project};
use zydeco_stackir::low::representation::RepresentationStrategy;
use zydeco_stackir::{RootLowerer, SpsFragment, SpsLowPipeline, SpsLowProgram};
use zydeco_surface::metadata::{LibraryRole, PackageRole};
use zydeco_syntax::ForeignSymbolName;

const ALL_TARGETS: [NativeTarget; 4] = [
    NativeTarget::new(NativeArch::X86_64, NativeOs::Linux),
    NativeTarget::new(NativeArch::X86_64, NativeOs::Macos),
    NativeTarget::new(NativeArch::Aarch64, NativeOs::Linux),
    NativeTarget::new(NativeArch::Aarch64, NativeOs::Macos),
];

fn primitive_path() -> String {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../lib/std/primitive/package.zy")
        .canonicalize()
        .unwrap()
        .to_str()
        .unwrap()
        .to_owned()
}

fn builtin_path() -> String {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../lib/std/builtin.zy")
        .canonicalize()
        .unwrap()
        .to_str()
        .unwrap()
        .to_owned()
}

fn lower_process(source: &str) -> SpsLowProgram {
    let dir = tempfile::tempdir().unwrap();
    let file = dir.path().join("main.zy");
    std::fs::write(&file, source).unwrap();
    let session = CompilerSession::default();
    let project = Arc::new(Project::default());
    let analysis = session.analyze_package(&PackageId { path: file, name: None }, project).unwrap();
    let exec = session.executable_program(&analysis).unwrap();
    let frag = RootLowerer { fragment: SpsFragment::BranchJoin }
        .run_with_builtin(&exec.core, Some(&exec.builtin));
    let low = SpsLowPipeline.run_infallible(frag);
    low.validate().unwrap();
    low
}

fn lower_c_export(source: &str) -> (SpsLowProgram, CExportEntry) {
    let dir = tempfile::tempdir().unwrap();
    let file = dir.path().join("lib.zy");
    std::fs::write(&file, source).unwrap();
    let session = CompilerSession::default();
    let project = Arc::new(Project::default());
    let id = PackageId { path: file, name: None };
    let pkg = session.package_in(&id, project.clone()).unwrap();
    let PackageRole::Library(LibraryRole::Compiled(contract)) = pkg.role else {
        panic!("expected compiled library package");
    };
    let analysis = session.analyze_package(&id, project).unwrap();
    let lib = session.library_program(&analysis, &contract).unwrap();
    let export = &lib.library.exports[0];
    let frag = RootLowerer { fragment: SpsFragment::BranchJoin }
        .run_with_builtin(&export.core, export.builtin.as_ref());
    let low = SpsLowPipeline.run_infallible(frag);
    low.validate().unwrap();
    let entry = CExportEntry {
        symbol: export.symbol.clone(),
        signature: export.signature.clone(),
        guard: ForeignSymbolName::parse("zydeco_test_guard").unwrap(),
    };
    (low, entry)
}

fn lower_unit(source: &str) -> SpsLowProgram {
    let dir = tempfile::tempdir().unwrap();
    let file = dir.path().join("unit.zy");
    std::fs::write(&file, source).unwrap();
    let session = CompilerSession::default();
    let project = Arc::new(Project::default());
    let analysis = session.analyze_package(&PackageId { path: file, name: None }, project).unwrap();
    let unit = session.unit_program(&analysis).unwrap();
    let frag = RootLowerer { fragment: SpsFragment::BranchJoin }
        .run_with_builtin(&unit.unit.initializer.core, unit.unit.initializer.builtin.as_ref());
    let low = SpsLowPipeline.run_infallible(frag);
    low.validate().unwrap();
    low
}

fn assert_object_magic(target: NativeTarget, bytes: &[u8]) {
    assert!(bytes.len() > 32, "emitted object for {:?} unexpectedly small", target);
    match target.os {
        | NativeOs::Linux => assert_eq!(&bytes[..4], b"\x7fELF", "expected ELF magic"),
        | NativeOs::Macos => {
            assert_eq!(&bytes[..4], &0xFEED_FACF_u32.to_le_bytes(), "expected Mach-O 64 magic");
        }
    }
}

#[test]
fn only_boxed_uses_of_unit_closures_get_relocatable_constant_records() {
    use cranelift_object::object::{
        self, Object, ObjectSection, ObjectSymbol, RelocationKind, RelocationTarget,
    };
    use zydeco_machine::clif::CLIF_ALLOC_SLOW_SYMBOL;
    use zydeco_stackir::low::syntax::*;

    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    enum Usage {
        Escape,
        Capture,
        Open,
    }

    for usage in [Usage::Escape, Usage::Capture, Usage::Open] {
        let mut arena = SpsLowArena::default();
        let label = arena.admin.fresh_def();
        let entry = EntryParameters::Closure { environment: Hole.build(&mut arena, None) };
        let body = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
        let code = Block { label, entry, body }.build(&mut arena, None);
        let environment = if usage == Usage::Capture {
            Literal::Integer(IntegerLiteral::Int(42)).build(&mut arena, None)
        } else {
            Triv.build(&mut arena, None)
        };
        let package = ClosurePackage { environment, code }.build(&mut arena, None);
        let tail = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
        let root = if usage == Usage::Open {
            let environment = Hole.build(&mut arena, None);
            let code = Hole.build(&mut arena, None);
            OpenClosure { package, environment, code, body: tail }.build(&mut arena, None)
        } else {
            let stack = StackVar.build(&mut arena, None);
            let label = arena.admin.fresh_def();
            let entry = EntryParameters::Closure { environment: Hole.build(&mut arena, None) };
            let target = Block { label, entry, body: tail }.build(&mut arena, None);
            let argument = EntryArgument::Closure { environment: package };
            Jump { target, argument, stack }.build(&mut arena, None)
        };
        let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
        for target in ALL_TARGETS {
            for &strategy in RepresentationStrategy::ALL {
                let (artifact, plan) = Emitter::new(&program, target)
                    .with_representation(strategy)
                    .run_with_unboxing()
                    .unwrap();
                let file = object::File::parse(&*artifact.object).unwrap();
                let context = format!("{usage:?} / {target:?} / {strategy}");
                let boxed = strategy == RepresentationStrategy::Boxed;
                assert_eq!(
                    plan.values.contains(package),
                    !boxed && usage == Usage::Open,
                    "{context}"
                );
                let allocates = file.sections().flat_map(|s| s.relocations()).any(|(_, r)| {
                    let RelocationTarget::Symbol(index) = r.target() else { return false };
                    file.symbol_by_index(index).unwrap().name().unwrap().trim_start_matches('_')
                        == CLIF_ALLOC_SLOW_SYMBOL
                });
                assert_eq!(allocates, boxed || usage == Usage::Capture, "{context}");
                let record =
                    file.symbols().find(|s| s.name().unwrap().ends_with("zydeco_closure_1"));
                assert_eq!(record.is_some(), !boxed && usage == Usage::Escape, "{context}");
                let Some(record) = record else { continue };
                assert!(record.is_local());
                let section = file.section_by_index(record.section_index().unwrap()).unwrap();
                match target.os {
                    | NativeOs::Linux => assert_eq!(section.name().unwrap(), ".data.rel.ro"),
                    | NativeOs::Macos => {
                        assert_eq!(section.segment_name().unwrap(), Some("__DATA"));
                        assert_eq!(section.name().unwrap(), "__const");
                    }
                }
                assert!(section.align() >= 8);
                assert_eq!(section.data().unwrap(), &[1_u64.to_le_bytes(), [0; 8]].concat());
                let mut relocations = section.relocations();
                let (offset, relocation) = relocations.next().unwrap();
                assert!(relocations.next().is_none());
                assert_eq!(
                    (offset, relocation.kind(), relocation.size(), relocation.addend()),
                    (8, RelocationKind::Absolute, 64, 0)
                );
                let RelocationTarget::Symbol(index) = relocation.target() else {
                    panic!("{context}")
                };
                let code = file.symbol_by_index(index).unwrap();
                assert!(code.is_local() && code.name().unwrap().ends_with("zydeco_case_1"));
            }
        }
    }
}

#[test]
fn all_four_targets_and_strategies_emit_deterministic_elf_and_macho_objects() {
    let builtin = builtin_path();
    let primitive = primitive_path();
    let proc_src = format!(
        r#"
let (/numeric) = @(import({primitive:?})) in
param (/OS; /Unit; /Int; /String; /process; /system) : @(import({builtin:?})) in
! system/stdio/write_line "cross-target" {{
  do s <- ! numeric/int/add 20 22;
  ! process/exit s
}}
"#
    );
    let c_src = format!(
        r#"
@[package(library(c, export(root, symbol("c_add"))), name(example/c))]
let (/numeric) = @(import({primitive:?})) in
({{ fn (a : Int) (b : Int64) =>
  do _ <- ! numeric/int64/add b (1 : Int64);
  ! numeric/int/add a a
}} : Thk (Int -> Int64 -> Ret Int))
"#
    );
    let unit_src = r#"
@[package(library(zydeco), name(example/unit))]
let Thk = @(intrinsic(thk)) in
let Ret = @(intrinsic(ret)) in
let I = @(intrinsic(int)) in
(#make = ({ fn (x : I) => ret { fn (y : I) => ret (x, y) } } : Thk (I -> Ret (Thk (I -> Ret (I * I))))))
"#;

    let proc_low = lower_process(&proc_src);
    let (c_low, c_entry) = lower_c_export(&c_src);
    let unit_low = lower_unit(unit_src);
    let unit_sym = ForeignSymbolName::parse("zydeco_unit_example_unit_init").unwrap();

    for target in ALL_TARGETS {
        let guard1 = emit_guard_object(target, &c_entry.guard).unwrap();
        let guard2 = emit_guard_object(target, &c_entry.guard).unwrap();
        assert_object_magic(target, &guard1);
        assert_eq!(guard1, guard2, "guard object emission not deterministic for {target:?}");

        for &strategy in RepresentationStrategy::ALL {
            let entries: [(&SpsLowProgram, NativeEntry); 3] = [
                (&proc_low, NativeEntry::Process),
                (&c_low, NativeEntry::C(c_entry.clone())),
                (&unit_low, NativeEntry::Unit(unit_sym.clone())),
            ];
            for (program, entry) in entries {
                let first = Emitter::new(program, target)
                    .with_entry(entry.clone())
                    .with_representation(strategy)
                    .run()
                    .unwrap();
                let second = Emitter::new(program, target)
                    .with_entry(entry)
                    .with_representation(strategy)
                    .run()
                    .unwrap();
                assert_object_magic(target, &first.object);
                assert_eq!(
                    first.object, second.object,
                    "emission not deterministic for {target:?} / {strategy:?}"
                );
            }
        }
    }
}
