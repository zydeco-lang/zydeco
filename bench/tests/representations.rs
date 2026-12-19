use std::path::{Path, PathBuf};
use zydeco_bench::{SuiteRunner, toolchain::zydeco::ZydecoToolchain};
use zydeco_cli::{
    BackendProgram, CommandCompiler, RepresentationStrategy, SpsFragment, TargetArchitecture,
    TargetOs,
};

struct Fixture;

impl Fixture {
    fn suite() -> PathBuf {
        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
    }

    fn lower(source: &Path) -> BackendProgram {
        CommandCompiler::default().with_sps_fragment(SpsFragment::BranchJoin).lower(source).unwrap()
    }

    fn wasm_objects(mut backend: BackendProgram) -> Vec<Vec<u8>> {
        let mut objects = Vec::new();
        for &policy in RepresentationStrategy::ALL {
            backend = backend.with_representation(policy);
            objects.push(backend.emit_wasm_sps().unwrap());
        }
        objects
    }
}

#[test]
fn avl_wasm_counts_only_eliminated_captures() {
    let source = Fixture::suite().join("suites/data-gc/avl-map/main.zy");
    let mut backend = Fixture::lower(&source);
    let mut objects = Vec::new();
    for &policy in RepresentationStrategy::ALL {
        backend = backend.with_representation(policy);
        let (object, plan) = backend.emit_wasm_sps_with_unboxing().unwrap();
        objects.push(object);
        let counts = ZydecoToolchain::count_sps_low(&backend.sps_low, &plan);
        // The argument parser and AVL code together have 13 expandable saved environments.
        // Wasm keeps four ordinary products, including the two Node payloads.
        let expected = if policy == RepresentationStrategy::Boxed { 0 } else { 13 };
        assert_eq!(counts.eliminated_cells, Some(expected), "{policy}: {counts:?}");
        assert_eq!(counts.product_cells, 17 - expected, "{policy}");
        assert_eq!((counts.closure_packages, counts.continuation_packages), (6, 20));
        assert_eq!(counts.unboxed_vars, Some(0));
    }
    assert!(objects[0] != objects[1]);
    assert!(objects[1..].iter().all(|object| object == &objects[1]));
}

#[test]
fn avl_native_counts_follow_the_emitted_plan() {
    let source = Fixture::suite().join("suites/data-gc/avl-map/main.zy");
    let mut backend = Fixture::lower(&source);
    for &policy in RepresentationStrategy::ALL {
        backend = backend.with_representation(policy);
        let (artifact, plan) = backend
            .emit_native_with_unboxing(TargetArchitecture::Aarch64, TargetOs::Linux)
            .unwrap();
        assert!(!artifact.object.is_empty());
        let counts = ZydecoToolchain::count_sps_low(&backend.sps_low, &plan);
        let (products, eliminated) =
            if policy == RepresentationStrategy::Boxed { (17, 0) } else { (2, 15) };
        assert_eq!(counts.product_cells, products, "{policy}");
        assert_eq!(counts.eliminated_cells, Some(eliminated), "{policy}");
        assert_eq!(counts.unboxed_vars, Some(0));
        assert_eq!(
            (counts.compus, counts.closure_packages, counts.continuation_packages),
            (370, 6, 20)
        );
    }
}

#[test]
fn wasm_ablation_compares_each_scalar_mode_once_per_fragment() {
    let toolchains = SuiteRunner::ablation_toolchains(
        &Fixture::suite(),
        RepresentationStrategy::ALL,
        &[SpsFragment::BranchJoin],
        true,
    );
    let ids = toolchains.iter().map(|tc| tc.id().as_str()).collect::<Vec<_>>();
    assert_eq!(
        ids,
        [
            "zydeco-exe[boxed,branch-join]",
            "zydeco-wasm[keep,branch-join]",
            "zydeco-exe[direct,branch-join]",
            "zydeco-wasm[eliminate,branch-join]",
            "zydeco-exe[local,branch-join]",
            "zydeco-exe[shared,branch-join]",
        ]
    );

    let subset = SuiteRunner::ablation_toolchains(
        &Fixture::suite(),
        &[RepresentationStrategy::Shared, RepresentationStrategy::Local],
        SpsFragment::ALL,
        true,
    );
    let wasm: Vec<_> = subset
        .iter()
        .map(|tc| tc.id().as_str())
        .filter(|id| id.starts_with("zydeco-wasm"))
        .collect();
    assert_eq!(
        wasm,
        [
            "zydeco-wasm[eliminate,full]",
            "zydeco-wasm[eliminate,branch-join]",
            "zydeco-wasm[eliminate,dup]",
        ]
    );
}

#[test]
fn wasm_scalar_chain_distinguishes_keep_from_eliminate() {
    let workspace = Fixture::suite().join("..");
    let dir = tempfile::tempdir().unwrap();
    let source = dir.path().join("chain.zy");
    std::fs::write(
        &source,
        format!(
            r#"
param (/system; /process) : @(import("{}")) in
let (/numeric) = @(import("{}")) in
do x <- ! numeric/int64/from_int 4096;
do y <- ! numeric/int64/add x (9223372036854775807 : Int64);
do z <- ! numeric/int64/sub y (9223372036854775807 : Int64);
do text <- ! numeric/int64/to_string z;
! system/stdio/write_line text {{ ! process/exit 0 }}
"#,
            workspace.join("lib/std/builtin.zy").display(),
            workspace.join("lib/std/primitive/package.zy").display()
        ),
    )
    .unwrap();
    let objects = Fixture::wasm_objects(Fixture::lower(&source));
    assert!(objects[0] != objects[1], "the intermediate Int64 box must change the emitted object");
    assert!(objects[1..].iter().all(|object| object == &objects[1]));
}
