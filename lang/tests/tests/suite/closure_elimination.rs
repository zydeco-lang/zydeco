//! Continuation, closure, and branch-join elimination inside hot loops.
//!
//! Covers seven loop shapes:
//! - `loop-direct.zy`: baseline passing branch thunks directly to primitive `int/eq`.
//! - `loop-bool.zy`: primitive `int/eq` returning `Ret Bool` with an immediate `match`.
//! - `loop-std.zy`: standard-library `int/eq` + `bool/if` (multi-use `SmallClosure`
//!   capturing single-use `compare` and top-level `bool/true` / `bool/false`).
//! - `loop-std-le.zy`: chained standard-library `int/ge` / `int/ne` (`compare` ->
//!   `bool/not` -> `bool/if`).
//! - `loop-join-int.zy`: plain `Int` branch join (`int/lt (Ret Int)` returning 1 or 2).
//! - `loop-std-min.zy`: standard-library `int/min` combining boolean commutation with
//!   a plain `Int` branch join.
//! - `loop-std-bounds.zy`: non-short-circuiting `int/lt`, `int/gt`, `bool/or`, and
//!   `bool/if` combining nested plain joins with inline Case-of-Join dispatch.
//!
//! Each shape is verified at four layers with unoptimized (`SpsPlan::None`) negative
//! controls: `SPSLow` AST invariants, emitted native objects, runtime GC/stack
//! telemetry, and multi-backend behavioral agreement.

use object::{Object, ObjectSection, ObjectSymbol, RelocationTarget};
use serde::Deserialize;
use std::{
    path::PathBuf,
    process::{Command, Stdio},
};
use zydeco_abi::BENCH_METRICS_ENV;
use zydeco_cli::{
    BuildLifetime, BuildOptions, CommandCompiler, RepresentationStrategy, SpsFragment, SpsPass,
    SpsPlan, TargetArchitecture, TargetOs,
};
use zydeco_cranelift::{Emitter, NativeArch, NativeEntry, NativeOs, NativeTarget};
use zydeco_machine::clif::CLIF_ALLOC_SLOW_SYMBOL;
use zydeco_stackir::{
    SpsLowProgram,
    low::{
        syntax::*,
        traverse::{Edge, Node, Occurrence, Traversal, Visitor},
    },
};
use zydeco_tests::utils::{ExecutionTarget, SourceProgram};

struct Fixture;

impl Fixture {
    const DIRECT: &str = "loop-direct.zy";
    const BOOL: &str = "loop-bool.zy";
    const STD: &str = "loop-std.zy";
    const STD_LE: &str = "loop-std-le.zy";
    const JOIN_INT: &str = "loop-join-int.zy";
    const STD_MIN: &str = "loop-std-min.zy";
    const STD_BOUNDS: &str = "loop-std-bounds.zy";

    const DIRECT_PARITY: [&str; 2] = [Self::BOOL, Self::STD];
    const ZERO_DISPATCH_LOOPS: [&str; 4] = [Self::DIRECT, Self::BOOL, Self::STD, Self::STD_LE];
    const PLAIN_JOIN_LOOPS: [&str; 2] = [Self::JOIN_INT, Self::STD_MIN];
    const ALL_SOURCES: [&str; 7] = [
        Self::DIRECT,
        Self::BOOL,
        Self::STD,
        Self::STD_LE,
        Self::JOIN_INT,
        Self::STD_MIN,
        Self::STD_BOUNDS,
    ];

    const ALL_TARGETS: [NativeTarget; 4] = [
        NativeTarget::new(NativeArch::X86_64, NativeOs::Linux),
        NativeTarget::new(NativeArch::X86_64, NativeOs::Macos),
        NativeTarget::new(NativeArch::Aarch64, NativeOs::Linux),
        NativeTarget::new(NativeArch::Aarch64, NativeOs::Macos),
    ];

    fn path(name: &str) -> PathBuf {
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../lib/tests/core").join(name)
    }

    fn runtime_dir() -> PathBuf {
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../runtime")
    }

    fn lower(name: &str, fragment: SpsFragment, plan: SpsPlan) -> SpsLowProgram {
        CommandCompiler::default()
            .with_sps_fragment(fragment)
            .with_sps_passes(plan.clone())
            .lower(&Self::path(name))
            .unwrap_or_else(|error| panic!("lowering {name} ({fragment:?}, {plan:?}): {error}"))
            .sps_low
    }

    fn emit_object(
        program: &SpsLowProgram, target: NativeTarget, strategy: RepresentationStrategy,
    ) -> Vec<u8> {
        Emitter::new(program, target)
            .with_entry(NativeEntry::Process)
            .with_representation(strategy)
            .run()
            .unwrap_or_else(|error| panic!("emitting {target:?} ({strategy:?}): {error}"))
            .object
    }

    fn run_native_with_metrics(name: &str, plan: SpsPlan) -> RuntimeMetrics {
        let directory = tempfile::tempdir().unwrap();
        let arch = TargetArchitecture::host().unwrap();
        let os = TargetOs::host().unwrap();
        let backend = CommandCompiler::default()
            .with_sps_passes(plan.clone())
            .lower(&Self::path(name))
            .unwrap_or_else(|error| panic!("lowering {name} ({plan:?}): {error}"));
        let artifact = backend.emit_native(arch, os).unwrap();
        let options =
            BuildOptions::new(directory.path().to_path_buf(), Self::runtime_dir(), arch, os)
                .with_lifetime(BuildLifetime::Disposable);
        let executable =
            options.link_native("program", &artifact.object, &artifact.foreign_libraries).unwrap();
        let metrics_path = directory.path().join("metrics.json");
        let output = Command::new(executable.path())
            .env(BENCH_METRICS_ENV, &metrics_path)
            .stdin(Stdio::null())
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{name} ({plan:?}) exited with {:?}:\nstderr:\n{}",
            output.status.code(),
            String::from_utf8_lossy(&output.stderr)
        );
        let raw = std::fs::read_to_string(&metrics_path)
            .unwrap_or_else(|error| panic!("missing telemetry for {name} ({plan:?}): {error}"));
        serde_json::from_str(&raw).unwrap_or_else(|error| {
            panic!("malformed telemetry for {name} ({plan:?}): {error}: {raw}")
        })
    }
}

#[derive(Default, Debug, PartialEq, Eq)]
struct SpsFacts {
    closure_packages: usize,
    continuation_packages: usize,
    open_closures: usize,
    open_continuations: usize,
    blocks: usize,
    indirect_jumps: usize,
    constructors: usize,
    coprod_matches: usize,
    compares: usize,
    labels: Vec<(LabelKind, bool)>,
    label_jumps: usize,
}

impl SpsFacts {
    fn collect(program: &SpsLowProgram) -> Self {
        let arena = &program.arena().inner;
        let mut facts = Self::default();
        Traversal { arena }.run(program.root().into(), &mut facts);
        facts
    }

    fn assert_no_closures_or_continuations(&self, context: &str) {
        assert_eq!(self.closure_packages, 0, "{context}: unexpected closure package: {self:?}");
        assert_eq!(
            self.continuation_packages, 0,
            "{context}: unexpected continuation package: {self:?}"
        );
        assert_eq!(self.open_closures, 0, "{context}: unexpected open-closure: {self:?}");
        assert_eq!(self.open_continuations, 0, "{context}: unexpected open-continuation: {self:?}");
        assert_eq!(self.blocks, 0, "{context}: unexpected closure/continuation block: {self:?}");
        assert_eq!(self.indirect_jumps, 0, "{context}: unexpected indirect jump: {self:?}");
        assert!(
            self.labels.iter().all(|&(kind, _)| kind == LabelKind::Local),
            "{context}: every label must remain local: {self:?}"
        );
    }

    fn assert_bare_compare_loop(&self, context: &str) {
        self.assert_no_closures_or_continuations(context);
        assert_eq!(
            self.constructors, 0,
            "{context}: intermediate Bool constructor survived: {self:?}"
        );
        assert_eq!(self.coprod_matches, 0, "{context}: intermediate Bool match survived: {self:?}");
        assert_eq!(self.compares, 2, "{context}: expected loop test and exit sum check: {self:?}");
        assert_eq!(
            self.labels,
            [(LabelKind::Local, true)],
            "{context}: expected one local recursive loop label: {self:?}"
        );
        assert_eq!(
            self.label_jumps, 2,
            "{context}: expected initial entry jump and recursive back-edge: {self:?}"
        );
    }
}

impl Visitor<SpsLow> for SpsFacts {
    fn enter(&mut self, node: Node<'_>, _: Edge, occurrence: Occurrence) {
        if occurrence != Occurrence::First {
            return;
        }
        match node {
            | Node::Value(_, Value::Ext(ValueExt::ClosurePackage(_))) => {
                self.closure_packages += 1;
            }
            | Node::Value(_, Value::Ext(ValueExt::Block(_))) => self.blocks += 1,
            | Node::Value(_, Value::Ctor(_)) => self.constructors += 1,
            | Node::Stack(_, Stack::Ext(StackExt::ContinuationPackage(_))) => {
                self.continuation_packages += 1;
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
            | Node::Computation(_, Computation::Ext(CompuExt::LetLabel(label))) => {
                self.labels.push((label.kind, label.recursive));
            }
            | Node::Computation(_, Computation::Ext(CompuExt::JumpLabel(_))) => {
                self.label_jumps += 1;
            }
            | Node::Computation(_, Computation::CoprodMatch(_)) => self.coprod_matches += 1,
            | Node::Computation(_, Computation::Compare(_)) => self.compares += 1,
            | _ => {}
        }
    }
}

struct ObjectFacts {
    case_symbols: Vec<String>,
    alloc_slow_relocations: usize,
}

impl ObjectFacts {
    fn strip_leading_underscore(name: &str) -> &str {
        name.strip_prefix('_').unwrap_or(name)
    }

    fn inspect(bytes: &[u8]) -> Self {
        let file = object::File::parse(bytes).expect("emitted native artifact must parse");
        let case_symbols = file
            .symbols()
            .filter_map(|symbol| {
                let name = Self::strip_leading_underscore(symbol.name().ok()?);
                name.starts_with("zydeco_case_").then(|| name.to_owned())
            })
            .collect::<Vec<_>>();
        let alloc_slow_relocations = file
            .sections()
            .flat_map(|section| section.relocations())
            .filter(|(_, relocation)| match relocation.target() {
                | RelocationTarget::Symbol(index) => file
                    .symbol_by_index(index)
                    .ok()
                    .and_then(|symbol| symbol.name().ok())
                    .is_some_and(|name| {
                        Self::strip_leading_underscore(name) == CLIF_ALLOC_SLOW_SYMBOL
                    }),
                | _ => false,
            })
            .count();
        Self { case_symbols, alloc_slow_relocations }
    }
}

#[derive(Debug, Deserialize)]
struct RuntimeMetrics {
    allocated_bytes: u64,
    copied_bytes: u64,
    collections: u64,
    live_bytes: u64,
    sps_grows: u64,
}

#[test]
fn boolean_and_std_loops_match_loop_direct_in_sps_low_across_fragments() {
    for &fragment in SpsFragment::ALL {
        let direct =
            SpsFacts::collect(&Fixture::lower(Fixture::DIRECT, fragment, SpsPlan::Default));
        direct.assert_bare_compare_loop(&format!("loop-direct ({fragment:?})"));
        for name in Fixture::ZERO_DISPATCH_LOOPS {
            let facts = SpsFacts::collect(&Fixture::lower(name, fragment, SpsPlan::Default));
            facts.assert_bare_compare_loop(&format!("{name} ({fragment:?})"));
            if Fixture::DIRECT_PARITY.contains(&name) {
                assert_eq!(facts, direct, "{name} diverged from loop-direct under {fragment:?}");
            }
        }
    }
}

#[test]
fn plain_join_and_bounds_loops_eliminate_all_closures_and_continuations() {
    for &fragment in SpsFragment::ALL {
        for name in Fixture::PLAIN_JOIN_LOOPS {
            let facts = SpsFacts::collect(&Fixture::lower(name, fragment, SpsPlan::Default));
            let context = format!("{name} ({fragment:?})");
            facts.assert_no_closures_or_continuations(&context);
            assert_eq!(facts.constructors, 0, "{context}: {facts:?}");
            assert_eq!(facts.coprod_matches, 0, "{context}: {facts:?}");
            assert_eq!(facts.compares, 3, "{context}: {facts:?}");
            let expected_labels = if fragment == SpsFragment::Duplicating {
                vec![(LabelKind::Local, true)]
            } else {
                vec![(LabelKind::Local, true), (LabelKind::Local, false)]
            };
            assert_eq!(facts.labels, expected_labels, "{context}: {facts:?}");
        }

        let bounds =
            SpsFacts::collect(&Fixture::lower(Fixture::STD_BOUNDS, fragment, SpsPlan::Default));
        bounds.assert_no_closures_or_continuations(&format!("loop-std-bounds ({fragment:?})"));
    }
}

#[test]
fn unoptimized_loops_retain_continuations_as_negative_controls() {
    for name in [
        Fixture::BOOL,
        Fixture::STD,
        Fixture::STD_LE,
        Fixture::JOIN_INT,
        Fixture::STD_MIN,
        Fixture::STD_BOUNDS,
    ] {
        let unoptimized =
            SpsFacts::collect(&Fixture::lower(name, SpsFragment::BranchJoin, SpsPlan::None));
        assert!(unoptimized.continuation_packages > 0, "{name}: {unoptimized:?}");
        assert!(unoptimized.open_continuations > 0, "{name}: {unoptimized:?}");
    }
    let unoptimized_bool =
        SpsFacts::collect(&Fixture::lower(Fixture::BOOL, SpsFragment::BranchJoin, SpsPlan::None));
    assert!(unoptimized_bool.constructors >= 2, "{unoptimized_bool:?}");
    assert!(unoptimized_bool.coprod_matches >= 1, "{unoptimized_bool:?}");
}

#[test]
fn optimized_loops_emit_allocation_free_single_case_native_objects() {
    let lowered: Vec<(&str, SpsLowProgram)> = Fixture::ALL_SOURCES
        .iter()
        .map(|&name| (name, Fixture::lower(name, SpsFragment::BranchJoin, SpsPlan::Default)))
        .collect();
    let direct_low = &lowered[0].1;

    for target in Fixture::ALL_TARGETS {
        let direct_obj =
            Fixture::emit_object(direct_low, target, RepresentationStrategy::default());
        for &(name, ref low) in &lowered {
            let obj = Fixture::emit_object(low, target, RepresentationStrategy::default());
            if Fixture::DIRECT_PARITY.contains(&name) {
                assert_eq!(
                    obj, direct_obj,
                    "{name} native object differed from loop-direct on {target:?}"
                );
            }
            let facts = ObjectFacts::inspect(&obj);
            assert_eq!(
                facts.case_symbols,
                ["zydeco_case_0"],
                "{name}: expected one local loop function on {target:?}"
            );
            assert_eq!(
                facts.alloc_slow_relocations, 0,
                "{name}: optimized loop must not call alloc_slow on {target:?}"
            );
        }
    }

    let host = NativeTarget::host().unwrap();
    for &strategy in RepresentationStrategy::ALL {
        let direct_obj = Fixture::emit_object(direct_low, host, strategy);
        for &(name, ref low) in &lowered {
            let obj = Fixture::emit_object(low, host, strategy);
            if Fixture::DIRECT_PARITY.contains(&name) {
                assert_eq!(
                    obj, direct_obj,
                    "{name} native object differed from loop-direct under {strategy:?}"
                );
            }
            let facts = ObjectFacts::inspect(&obj);
            assert_eq!(facts.case_symbols, ["zydeco_case_0"], "{name} ({strategy:?})");
            assert_eq!(facts.alloc_slow_relocations, 0, "{name} ({strategy:?})");
        }
    }

    for name in [Fixture::BOOL, Fixture::STD, Fixture::JOIN_INT] {
        let unoptimized_low = Fixture::lower(name, SpsFragment::BranchJoin, SpsPlan::None);
        let unoptimized_obj =
            Fixture::emit_object(&unoptimized_low, host, RepresentationStrategy::default());
        let unoptimized_facts = ObjectFacts::inspect(&unoptimized_obj);
        assert!(
            unoptimized_facts.case_symbols.len() > 1,
            "{name}: unoptimized loop must emit closure/continuation blocks: {:?}",
            unoptimized_facts.case_symbols
        );
        assert!(
            unoptimized_facts.alloc_slow_relocations > 0,
            "{name}: unoptimized loop must reference alloc_slow"
        );
    }
}

#[test]
fn native_loops_run_with_zero_heap_allocations_and_zero_stack_growth() {
    for name in Fixture::ALL_SOURCES {
        let metrics = Fixture::run_native_with_metrics(name, SpsPlan::Default);
        assert_eq!(metrics.allocated_bytes, 0, "{name}: {metrics:?}");
        assert_eq!(metrics.copied_bytes, 0, "{name}: {metrics:?}");
        assert_eq!(metrics.collections, 0, "{name}: {metrics:?}");
        assert_eq!(metrics.live_bytes, 0, "{name}: {metrics:?}");
        assert_eq!(metrics.sps_grows, 0, "{name}: {metrics:?}");
    }

    for name in [Fixture::BOOL, Fixture::STD, Fixture::JOIN_INT] {
        let unoptimized = Fixture::run_native_with_metrics(name, SpsPlan::None);
        assert!(
            unoptimized.allocated_bytes > 0,
            "{name}: unoptimized loop must allocate on the heap: {unoptimized:?}"
        );
    }
}

#[test]
fn backends_fragments_and_policies_agree() {
    for name in Fixture::ALL_SOURCES {
        SourceProgram::setup(format!("tests/core/{name}")).test_all();
    }

    let plans = [
        SpsPlan::Default,
        SpsPlan::None,
        SpsPlan::Custom(vec![SpsPass::Localize, SpsPass::Normalize]),
    ];
    for name in [Fixture::BOOL, Fixture::STD, Fixture::STD_LE, Fixture::JOIN_INT, Fixture::STD_MIN]
    {
        for &fragment in SpsFragment::ALL {
            for plan in &plans {
                SourceProgram::setup(format!("tests/core/{name}"))
                    .with_sps_fragment(fragment)
                    .with_sps_passes(plan.clone())
                    .test_backends([ExecutionTarget::Exe, ExecutionTarget::WasmSps]);
            }
        }
    }
    for name in [Fixture::BOOL, Fixture::STD, Fixture::JOIN_INT, Fixture::STD_BOUNDS] {
        for &strategy in RepresentationStrategy::ALL {
            SourceProgram::setup(format!("tests/core/{name}"))
                .with_representation(strategy)
                .test_backends([ExecutionTarget::Exe, ExecutionTarget::WasmSps]);
        }
    }
}
