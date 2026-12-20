# Where should the backends diverge?

Share the evidence that two sides of a call must agree on. For a continuation saving `x` and `y`,
[SPSLow](../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout) pairs fields
with entry patterns.
Cranelift roots `x` while evaluating `y`.
Wasm can keep both on its operand stack and push in reverse.
Use a query on the checked program when both targets can consume the same facts.
A useful extraction replaces two decisions and has a test that catches disagreement.

## Benchmark questions

The [SPS experiments](../evaluations/2026-12-18-sps-compiler-audit/README.md) separated heap allocation,
stack depth and dispatch.
These comparisons address the gaps left by the [current workloads](../../bench/applications.md).

| Question | Control | Evidence |
| --- | --- | --- |
| Can a runtime query avoid a closure per record? | Apply the same predicates to decoded rows, choosing one stage at runtime. Time rendering and parsing separately. | Ordered results, calls and bytes per row |
| When does dispatch survive? | Vary one pass at a time on codata and direct state machines. Subtract empty-input calls. | Transition trace and indirect calls per message |
| Does scalar boxing explain Mandelbrot? | Fix the grid, arithmetic order and capture layout. Vary boxing alone. | Escape counts, boxes and time per iteration |
| What survives recursion or suspension? | Compare an [evaluator](../../lib/tests/monadic/nominal-expression-evaluator.zy) on balanced and skewed trees, then a FIFO queue of suspended tasks. | First error, effect and resume order, peak live words |
| Does a stream retain its history? | Fix tree size and vary range length with [specialization on and off](../../bench/README.md#controlled-comparisons). Compare one live root with retained versions. | Cumulative allocation, reachable bytes after each batch and GC copying |

A flat reachable set with growing allocation suggests reuse or collection.
If reachability grows, identify the retaining references first.
A Wasm collector would need roots for host values, transient fields and the SPS stack.
Check results and effect order against an independent implementation before timing.
Report setup, repeated timings and generated code size separately from diagnostic counts.
