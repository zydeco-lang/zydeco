# C1. Architecture and a Program's Path Through the Compiler

[CommandCompiler](../../../../cli/src/compile.rs) adapts the revisioned compiler session to CLI commands and tests.
[CompilerSession](../../../../lang/session/src/source/query.rs) owns source inputs and analysis;
its products distinguish retained analysis facts, a complete checked program, and an executable computation.
The interpreter and every compiled target start from the same checked source and static-elimination boundary.
Compiled targets use stack-passing style (SPS), where arguments, destructor observations,
and return continuations form explicit stacks.

```mermaid
flowchart TD
    Sources[Source graph and parsing] --> Frontend[Per-unit lowering and resolution]
    Frontend --> Statics[Checking, finalization, coverage, static elaboration]
    Statics --> Queries[Static queries and editor analysis]
    Statics --> Core[CoreProgram: typed residual CBPV IR]
    Core --> Entry[Builtin planning and execution readiness]
    Entry --> Dynamics[Reference interpreter]
    Entry --> Sps[FragmentProgram: SPS]
    Sps --> Normalize[Selected SPS passes: six-pass default plan]
    Normalize --> Low[SpsLowProgram: closure conversion]
    Low --> Rep[Shared call layout and scalar plans]
    Rep --> Wasm[Structured WebAssembly emission]
    Rep --> Cranelift[Cranelift object emission: aarch64 and x86_64]
    Cranelift --> Link[Native runtime bundling and linking]
```

The main boundaries are concrete program types:

| Product | Establishing entry point | Consumer |
| --- | --- | --- |
| `SourceTemplate`, `ResolvedUnitMemo`, `AssembledProgram` | [Per-unit compilation and assembly](../../../../lang/session/src/source/unit.rs) | The next frontend or statics phase |
| `ProgramAnalysis` | `CompilerSession::analyze` | Diagnostics and tooling facts |
| `CheckedProgram` | `CompilerSession::checked_program` | Full typed-tree inspection |
| `CoreProgram` | [Static elaborator](../../../../lang/statics/src/elaborate/static_values/mod.rs) via `StaticsArena::core` | Readiness validation, Builtin planning, interpretation, SPS lowering, and [traces](tooling/compilation-traces.md) |
| `ExecutableProgram` | `CompilerSession::executable_program` | Reference interpreter (`Runtime::new`) or `RootLowerer` |
| `FragmentProgram` | [`RootLowerer`](../../../../lang/stackir/src/high/lower.rs) | Selected SPS transformations, then closure conversion |
| `SpsLowProgram` | [`SpsLowPipeline`](../../../../lang/stackir/src/pipeline.rs) | Shared call layouts and scalar plans for both targets |
| `NativeArtifact` | [`Emitter::run`](../../../../lang/cranelift/src/lib.rs) | Relocatable ELF/Mach-O object linking (`aarch64` and `x86_64`) |

Checked-root lowering and SPSLow conversion compose through typed compiler passes;
[compiler pass composition](#compiler-pass-composition) below owns their execution and error contract.

Consider this executable, which exits successfully:

```zydeco
param (/process) : @(import("../../lib/std/builtin.zy")) in
let api = (#run = { fn (n : Int) => ret n }, #spare = 7) in
do code <- ! api/run 0;
! process/exit code
```

Source loading checks the Builtin signature independently.
Checking resolves `api/run` to a structural field route and relates `process` to the executable's type witnesses.
Static elaboration erases static evidence while retaining the explicit thunk and computation calls.
SPS lowering constructs the product and its consuming stack.
Normalization exposes the known field and thunk, binds `n` to `0`, forwards the return
into `code`, and removes unused fields.
Any remaining closure crosses C9 as a closure record with explicit captures.
The selected backend then realizes the remaining host exit; the interpreter executes the checked residual term directly.

A source error stops before that fork.
This term is rejected with `tyck.unconstrained-inference`:

```zydeco
fn x => ret x
```

Its inference region cannot close. The session retains a rejected analysis with diagnostics and available facts;
`CommandCompiler::analyze` reports rejection, and executable selection cannot produce a backend input.
Load, parse, desugar, and resolve failures retain the source information available at their own boundary.

## Compiler Pass Composition

An optimization can expose work for a later pass, and applying a pass again may simplify its result.
Compiler developers need explicit control over order, omission, and repetition when comparing transformations.
Rust callers can control these choices through ordinary values and typed pass interfaces.
CLI plans select built-in transformations within a fixed lowering pipeline.
The same interface composes validation and representation-changing lowerers,
so configurable optimization stages fit into the compiler's existing phase boundaries.

### Typed Passes and Static Composition

The [`CompilerPass<Input>` trait](../../../../lang/foundation/src/pass.rs) exposes each transformation's input,
associated `Output`, and domain `Error`.
A pass value holds configuration and typed dependencies;
`run(&mut self, input)` creates the temporary construction state for that invocation.
Inputs can own a program or borrow one, preserving the existing arena ownership boundaries.
Completed phase arenas need not expose mutable access.
Functions and closures returning `Result` also implement the interface, allowing local checks to participate
without additional named types.

`pipeline![first, second, ...]` constructs a nonempty sequence and connects each output to the next input.
Stage expressions are evaluated once, in declaration order, when the pipeline is constructed.
Execution follows that order and stops at the first error.
A sequence is itself a pass, so named pipelines and nested sequences compose through the same interface.
Rust checks adjacent input and output types; semantic ordering requirements remain the responsibility
of the selected stages and their validated program types.

Stages in a sequence share an error type. `map_err` translates domain errors at a composition boundary;
`with_error` gives an infallible pass the enclosing pipeline's error type.
`run_infallible` removes the unreachable error case when executing an entirely infallible sequence.
For an SPS program `sps`, a Rust caller can select repeated normalization without front-end arenas:

```rust
use zydeco_stackir::{SpsLowPipeline, high::normalize::Normalizer};
use zydeco_foundation::{pass::CompilerPass, pipeline};

let optimizations = pipeline![Normalizer, Normalizer];
let mut lowering = SpsLowPipeline.with_optimizations(optimizations);
let sps_low = lowering.run_infallible(sps);
```

### Runtime Sequences

[`PassSequence<'p, Ir, E>`](../../../../lang/foundation/src/pass/sequence.rs) stores a vector
of configured passes sharing one input/output contract and error type.
Static composition retains concrete pass types; a runtime sequence boxes passes at its storage boundary.
`with_pass` appends an occurrence and retains its position, including duplicates,
so a sequence repeats a pass by appending it again.
An empty sequence and `Identity` return their input.
Configuration is constructed once, while each invocation receives the preceding invocation's output.

The sequence lifetime permits borrowed dependencies without imposing `Clone`, `Send`, or `'static` on every pass.
Failure does not roll back ownership of an input consumed by a pass, and each pass remains responsible
for its temporary construction state.

### Observation and Failures

[`with_observer`](../../../../lang/foundation/src/pass/observe.rs) wraps a pass
with typed before/after hooks for inspection, verification, or rendering.
`PassLocation` identifies its occurrence with a name and structural index path;
the wrapper counts invocations, including reuse across outer executions.
Paths are stored with zero-based indices and displayed with one-based positions.
Observers borrow the program, and timing measures pass execution separately from observer callbacks.
A rejected before hook prevents the pass from running; a rejected after hook prevents downstream execution.
`PassFailure` retains the occurrence and distinguishes the original domain error
from a before/after observation failure.
Panics remain compiler bugs and are not converted into ordinary pass errors.

### Built-In Plans and Phase Boundaries

[`SpsLowPipeline`](../../../../lang/stackir/src/pipeline.rs) declares SPS checks,
optional transformations, and closure conversion as a sequence.
Its `with_optimizations` method accepts any pass preserving `FragmentProgram`,
including `Identity`, a custom Rust pass, or a nested sequence.
With debug assertions enabled, the pipeline checks root closure before and after the selected stage.
In the default plan, the first normalization and localization round exposes stream specialization
and join-point contification.
The second round simplifies the resulting procedures.
Every selection, including `none`, ends with closure conversion.
[SPS](sps.md) defines the representation and normalization rules.

[`SpsPlan`](../../../../lang/stackir/src/passes.rs) describes built-in selection.
`Default` selects `normalize,localize,specialize,contify,normalize,localize`,
`None` selects no optional transformations, and `Custom` retains an ordered vector of typed `SpsPass` entries.
The textual forms are `default`, `none`, and comma-separated pass names;
the catalog contains `normalize`, `localize`, `specialize`, and `contify`.
An empty textual selection, unknown names or options, empty list entries,
and presets embedded inside lists are rejected before source loading or artifact creation.
Displaying a plan gives its canonical textual selection. An `SpsSelection` pairs the optimization plan
with the [SPS fragment](sps.md#correspondence-with-sps) produced by lowering.
Its `explain` method lists the fragment, expanded pass sequence, root check positions, and closure conversion.
The two positions labeled `required` describe the shape of the pipeline.
Their checks run only with debug assertions enabled.
Rust callers can provide arbitrary `CompilerPass` implementations without joining the built-in catalog.

`SpsPlan::passes` supplies the same ordered sequence to `SpsLowPipeline`, the command compiler, and `explain`.
Each occurrence runs through `SpsPass`. Inspection wraps each occurrence with a shared borrowed observer,
giving repeated passes distinct positions and invocation counts.
With verification enabled, the SPS observer checks lexical ownership, stack placement, and root closure.
`BackendProgram` records the selection that produced its frozen `SpsLowProgram` input together
with the configured [`RepresentationStrategy`](representation-and-scalar-regions.md#policy-selection).
Selecting another SPS plan or fragment requires a new lowering result.
`BackendProgram::with_representation` reuses the same immutable `SpsLowProgram`
and leaves the [source queries](sessions-and-queries.md) untouched.
Both [Cranelift](native-emission.md) and [WebAssembly](webassembly.md) consume the same
[physical call layout](representation-and-scalar-regions.md#shared-call-layout)
and scalar-region plan for a given policy.
Cranelift also consumes ordinary product, closure and constructor unboxing decisions.

### Selecting and Inspecting Passes

These commands run from the repository root; [CLI setup](../../../../CONTRIBUTING.md#build-the-cli) explains how
to build or install `zydeco`.
Discover the optional passes and explain their enclosing compiler phase without loading a source:

```sh
zydeco passes
zydeco passes --sps-passes default
zydeco passes --sps-passes normalize,normalize
zydeco passes --sps-passes localize,normalize
zydeco passes --sps-fragment dup
```

Every `build` target accepts `--sps-passes` and `--sps-fragment`, and so does `trace`.
The source interpreter (`run`), `check`, and the REPL do not execute this backend phase and do not accept the options.
These examples select repeated normalization or disable optimization to expose stack placement in each fragment.

```sh
zydeco build lib/tests/core/representation-policies.zy --target zir --sps-passes none
zydeco build lib/tests/core/representation-policies.zy --target wasm-sps --sps-passes normalize,normalize
zydeco build lib/tests/core/dispatch.zy --target zir --sps-passes none --sps-fragment br
zydeco build lib/tests/core/dispatch.zy --target zir --sps-passes none --sps-fragment dup
zydeco build lib/tests/core/dispatch.zy --target zir --sps-passes none --sps-fragment full
```

Use `--trace-passes` to report occurrences and timings and `--dump-passes` to render intermediate programs.
Both write to stderr, leaving the selected target's stdout intact.
A [compilation trace](tooling/compilation-traces.md) relates each intermediate program to the one before it.
`--verify-passes` checks SPS invariants before and after each selected pass and validates the final SPSLow program.
With `none` there are no pass callbacks, so explicit verification checks only SPSLow.
Independently, debug builds validate compiler-produced [SPS](../../../../lang/stackir/src/high/check.rs)
and [SPSLow](../../../../lang/stackir/src/low/check.rs) programs at construction.

```sh
zydeco build lib/tests/core/representation-policies.zy --target zir \
  --sps-passes normalize,normalize --trace-passes --verify-passes --dump-passes
```

### Pipeline Examples and Validation

The runnable Rust example [`cli/examples/pipelines.rs`](../../../../cli/examples/pipelines.rs) demonstrates static
and dynamic composition, a custom pass with borrowed configuration, and a timing comparison on the same checked source:

```sh
cargo run --release -p zydeco-cli --example pipelines -- --iterations 30 \
  lib/tests/core/representation-policies.zy lib/tests/core/gc-stress.zy
```

The CSV reports average pipeline construction and normalization times separately,
excluding source checking and SPS construction.
It also records the resulting computation-node count.
Use repeated runs when comparing timings; these measurements do not establish generated-program performance.

Focused checks cover ordering, failure boundaries, CLI selection, and applicable backend execution:

```sh
cargo test -p zydeco-foundation -p zydeco-stackir --lib
cargo test -p zydeco-cli --test passes
```

The `zir` target prints `SpsLowProgram` on stdout without executing host effects,
while the native and WebAssembly backends execute them.
Arithmetic operations always lower to typed inline primitives inside their closure bodies, including
under an empty pass selection, as described under [primitive calls](sps/operations-and-patterns.md#primitive-calls).
