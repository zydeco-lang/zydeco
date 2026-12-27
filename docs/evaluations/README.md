# Evaluations

Each dated study records the measured revisions, workloads and limits.
Keep its evidence alongside the report or identify the Git commit containing the original files
and the commands to find them.
Use the [benchmark framework](../../bench/README.md), [pipeline comparison](../../cli/examples/pipelines.rs)
and [representation comparison](../../cli/examples/representations.rs) for new runs.
The [references](../references/README.md) describe current behavior.

| Date | Study | Scope |
| --- | --- | --- |
| 2026-09-08 | [CBPV runtime](2026-09-08-cbpv-runtime/README.md) | Environments, roots and Wasm memory |
| 2026-09-15 | [Typed memory](2026-09-15-typed-memory/README.md) | Storage, codecs and header arrays |
| 2026-12-01 | [Baseline benchmarks](2026-12-01-baseline-benchmarks/README.md) | Cross-compiler timings, representations and compiler phases |
| 2026-12-16 | [Native performance](2026-12-16-native-performance/README.md) | Nursery GC, continuations, SPS passes and scalar emission |
| 2026-12-18–19 | [SPS compiler audit and follow-ups](2026-12-18-sps-compiler-audit/README.md) | Branch sharing, returns, stack reuse, applications and text costs across 13 [archived studies](2026-12-18-sps-compiler-audit/README.md#original-studies) |
| 2026-12-19 | [Overlapping native suspensions](2026-12-19-native-overlap/README.md) | Source reachability, capture traffic, GC roots and SPS capacity |
| 2026-12-21 | [Recursive CBV bindings and programs](2026-12-21-cbv-recursion/README.md) | Signature reuse in generated bindings, isolated blocks and complete programs |
| 2026-12-23 | [Direct CBV-ANF vs CBPV-SPS](2026-12-23-cbv-anf-vs-cbpv-sps/README.md) | Head-to-head `--release` evaluation across all six mission workload families, M2 Force-of-Join/uncurrying, M4 `@[cbn]`, and M5 `Closed`-label ABI |
| 2026-12-27 | [Compiling monadic blocks](2026-12-27-monadic-blocks/README.md) | Shared State callbacks, dictionary specialization after translation, and separate native units |

The October 2026 cleanup and size studies remain in Git history.
See [C1](../references/compiler/src/architecture.md) for the resulting architecture.
