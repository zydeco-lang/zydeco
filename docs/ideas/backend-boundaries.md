# Where should the backends diverge?

A new target should be able to use a checked SPSLow program without rediscovering which closure a call can reach,
which arguments it receives, or which saved values survive a return.
The question for each new piece of lowering is what evidence it needs and who can establish that evidence once.

## A test for moving a decision

Consider a continuation that saves `x` and `y`.
The caller must send the two fields in the order the receiver binds them.
The shared [call layout](../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout)
establishes this agreement.
Cranelift keeps earlier fields rooted while evaluating later ones.
Wasm can hold them on its operand stack and push them in reverse order.
These are two useful implementations of one rule.
In [full Collatz](../evaluations/2026-12-18-call-layout/README.md), the change removed 500,000 tuple allocations
at the cost of one extra live stack word.

Apply the same test to other decisions in the [compiler pipeline](../references/compiler/src/architecture.md).

| Question | Where to answer it | What a target still chooses |
| --- | --- | --- |
| Which uses escape, which values must survive a call, and which fields can travel separately? | SPSLow analyses over the frozen program | Profitable representations, machine liveness, spills and root locations |
| What does a builtin return, and how does the next closure receive its arguments? | Builtin metadata and the shared machine record | The native VM context or a Wasm pointer, loads, branches and tail calls |
| When is storage unreachable? | Combine static escape evidence with runtime reachability | Stack slots, region boundaries, tracing and allocation strategy |

Keep the logical entry contract available for validation. Share a physical decision
when both participants must agree or when two targets repeatedly reconstruct the same evidence.
Start with a query on the existing program.
Introduce another IR only if a transformation needs its own independently checkable program structure.
A useful extraction should let us delete the old decisions and name a test that would detect disagreement.

## Order of investigation

1. **Measure the cost of host transfers.** The
   [shared transfer contract](../references/compiler/src/representation-and-scalar-regions.md#host-control-transfers)
   now covers the selected closure, its environment and up to two arguments.
   New host operations should preserve the remaining caller stack under both targets.
   For the [text workloads](benchmark-coverage.md#questions-after-the-first-evaluation),
   count allocations by operation on both sides of the boundary.
   Separate host string storage from products and closures allocated by generated code.
   The [UTF-8 measurements](../evaluations/2026-12-18-utf8-scanner/README.md#allocation-model) show how
   to recover the string allocation from the difference between two Wasm byte counters.
   To isolate the cost of a transfer, keep the host operation and its result fixed while varying the return path.
2. **Measure the remaining stream allocations.** Follow the
   [Wasm memory study](../evaluations/2026-12-18-wasm-memory/README.md) on both stream workloads.
   Both exhausted memory under `full`, where `specialize` leaves the program unchanged. Use the
   [pull and CPS controls](../evaluations/2026-12-18-application-benchmarks/README.md#existing-workload-controls)
   to check the effect of specialization under `br`.
   Scale the input under `full`, `br` and `dup` with the pass plan fixed.
   Attribute allocation counts and bytes to products, closures, scalars and host data.
   Measure peak stack depth and reachable heap separately.
   A growing arena alone cannot tell us how much data the program still needs.
3. **Share more value decisions where measurements justify it.** Start
   with an immediately opened closure and a projected product.
   Pair each with an escaping use and check that the original representation survives. Keep target-specific costs
   and the [boxed control](../references/compiler/src/representation-and-scalar-regions.md#policy-selection) visible.
   To explain [Mandelbrot](../evaluations/2026-12-18-application-benchmarks/README.md#algorithmic-work),
   vary scalar boxing while holding capture layout and product decisions fixed.
   Count scalar boxes per escape iteration separately from saved tuples and peak live stack words.
   Use the [existing controls](../evaluations/2026-12-18-application-benchmarks/README.md#existing-workload-controls)
   to check the measurements.
   The stencil varies the source abstraction around the same arithmetic,
   and Collatz exposes the stack cost of avoiding capture tuples.
   Report only the cells each emitter actually eliminates.
4. **Choose reclamation from lifetime evidence.** Use [escape analysis](../proposals/escape-unboxing.md)
   to identify objects whose last use is local.
   Consider a region when a group dies together.
   Where lifetimes depend on arbitrary sharing, establish the complete root set before evaluating a Wasm collector.
   Include host-held values, transient fields, the SPS stack and references crossing linear memory boundaries.

For a stream that consumes each state once, compare cumulative bytes allocated
with bytes still reachable after each batch.
A flat reachable set with growing allocation suggests reuse or collection.
A growing reachable set calls for finding the retaining references first.
A passing finite workload does not establish a space bound.

Check each change against the interpreter for values, effects and failure order.
Keep the workload, input, fragment and pass plan fixed when comparing representations.
Measure compile time and generated code size alongside runtime and memory.
The [native runtime](../references/compiler/src/native-runtime.md)
and [Wasm runtime](../references/compiler/src/webassembly.md) can keep different collectors and calling conventions.
