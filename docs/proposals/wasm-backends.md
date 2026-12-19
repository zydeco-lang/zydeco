# WebAssembly backend strategy

The `wasm-sps` target keeps its qualified name while the unqualified `wasm` target is undecided.
[C13](../references/compiler/src/webassembly.md) owns the current emitter, module ABI,
representations, and embedding limits.
[C10](../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout) defines the common rule
for saved environments and entry bindings.
This proposal covers default target selection, optional features, heap reclamation and the external host ABI.
The structured SPSLow path replaced an abstract-machine prototype over ZASM after a 2026-08-30 comparison
of `lib/tests/compile/fact.zy` showed it emitting about 69 percent fewer bytes and 96 percent fewer functions.
[The 2026-09-08 runtime study](../evaluations/2026-09-08-cbpv-runtime/README.md#webassembly-memory) retains
the later bounded memory evidence for both prototypes.

## Validation Evidence

The [source harness](../references/compiler/src/validation-and-extending.md#source-fixtures-and-runtime-oracles)
supports declared stdin, captured output and expected exits.
The [Wasm memory study](../evaluations/2026-12-18-wasm-memory/README.md) covers all three SPS fragments
and the switch to reusable stack storage.
It distinguishes peak stack depth from heap allocation, which can still exhaust linear memory in long-running programs.
The [argument regressions](../../lang/tests/tests/suite/builtin.rs) cover argument passing,
and the [runner tests](../../cli/src/execution.rs) check the Node.js WASI fallback.
The [fragment suite](../../lang/tests/tests/suite/sps_fragments.rs) exercises local procedures, nested patterns,
cloned continuations and tagged values under different optimization plans.
The [emitter tests](../../lang/wasm-sps/src/emit.rs) also check deterministic module generation.

## Alternatives Considered

### Require typed function references

The [current backend](../references/compiler/src/webassembly.md) already requires Wasm tail calls.
Replacing table dispatch with typed references would add an engine requirement.
Measure its effect on dispatch time and module size before making it mandatory.

### Choose an unqualified `wasm` target now

Aliasing the prototype now would turn an architectural experiment into a compatibility promise.
The explicit name makes scripts state which lowering they rely on.
Once a default is selected, add `wasm`, update callers and retire `wasm-sps` in the same change.

## Criteria for selecting `wasm`

First establish semantic parity with declared input, output, successful and failing exits,
numeric boxing boundaries, products, closures, continuations, and the shared host calling modes.
Use [C16's runtime oracles](../references/compiler/src/validation-and-extending.md#source-fixtures-and-runtime-oracles)
and identify the cases actually exercised; harness support alone is insufficient evidence.
Continued conformance work should include reuse and abandonment of ordinary source continuations.

Then measure module size and function count, compile and validation time, execution time,
peak and retained linear memory, unsupported-form diagnostics, and host-interface stability.
Workloads must include computation, allocation, and control-heavy programs and long-running phases.
A structural size advantage alone cannot choose the default.

## Shared host transfer record

A separate mechanical change can remove the duplicate [Wasm `HostCallKind`](../../lang/wasm-sps/src/host.rs)
and its conversion in `ModulePlan::new`.
Use the existing [ABI mode](../../lang/abi/src/host.rs) and [builtin metadata](../../lang/abi/src/builtin.rs)
for both declarations and calls.
Replace [ClifHostTransfer](../../lang/machine/src/clif.rs) and [WasmHostTransfer](../../lang/host/src/wasm.rs)
with one `#[repr(C)] HostTransfer<W>` in `zydeco-machine`.
Use `usize` on 64-bit native targets and `u64` on wasm32.
Name the fields `arity`, `closure`, `first`, `second`.
Derive offsets as for [closures](../../lang/machine/src/closure.rs).
Retain the native VM context base and Wasm’s returned `i32` pointer.
Test relative offsets `0, 8, 16, 24`, control arities zero through two
and the pop order `[closure environment, first?, second?]`.
The [native host call](../../lang/cranelift/src/externs.rs) and Wasm still implement their own loads and branches.
This change preserves the physical call layout and the existing external ABI.

## Open questions

- How should the remaining heap values be reclaimed?
  Establish which live roots the runtime must observe before choosing a collector or a region discipline.
- Which further product and closure decisions should extend the
  [shared layout](../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout)?
- Which word layouts and spare-box conventions should external hosts rely on, and how should that ABI be versioned?
- Should the host transfer support more than two arguments?
  The proposed [shared transfer record](#shared-host-transfer-record) keeps the existing limit.
- Should a WASI adapter own process startup and exit, and which layouts belong in shared Wasm support?

Prioritize a reproducible current baseline and long-running reclamation measurements.
Account separately for live values, persistent/control storage, cached capacity, and host resources.
The [runtime evidence](../evaluations/2026-09-08-cbpv-runtime/README.md#evidence-and-limits) retains the commands,
hashes, and limits needed to rerun the earlier experiments; it does not prescribe the answers here.
