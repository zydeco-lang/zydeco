# Evaluations

Experiments inform implementation choices under particular workloads, revisions, and toolchains.
This directory retains dated reports, measurements, and reproduction artifacts so
that their methods, findings, and limits can be assessed together.
Results describe the measured revisions; they do not establish a current performance ranking.

Each study lives in a `YYYY-MM-DD-topic/` directory, with its report in `README.md` beside its evidence files,
reproduction scripts, and study-only supporting sources.
Keep original measurements and manifests intact, including recorded commands, paths, and source hashes.
Reusable measurement tooling remains beside the code it exercises,
such as the [benchmark framework](../../bench/README.md) (`cargo bench-zydeco`),
the [pipeline comparison](../../cli/examples/pipelines.rs),
and the [representation comparison](../../cli/examples/representations.rs);
this directory keeps only the dated runs, evidence, and reproduction instructions.
The [references](../references/README.md) own current contracts and settled design rationale;
concrete unfinished designs belong in [proposals](../proposals/README.md) and open conceptual questions
in [ideas](../ideas/README.md).

| Date | Study | Scope |
| --- | --- | --- |
| 2026-09-08 | [CBPV runtime evaluation](2026-09-08-cbpv-runtime/README.md) | Environment storage, capture copying, root discovery, native runtime comparisons, and Wasm memory. |
| 2026-09-15 | [Typed fields and header-array updates](2026-09-15-typed-memory/README.md) | Independent storage/codecs, allocation-free local kernels, checked raw/typed header comparison, and remaining whole-path allocation sites. |
| 2026-12-01 | [Cross-compiler and representation baseline benchmarks](2026-12-01-baseline-benchmarks/README.md) | Five-tier native/Wasm runtime comparisons against `ocamlopt`, `ghc`, `rustc`, and `cc`, representation policy ablations, GC/stack telemetry, and compiler phase latencies. |
| 2026-12-16 | [Native performance optimization study](2026-12-16-native-performance/README.md) | Nine-suite comparison of generational nursery GC, inline-tuple constructors, flattened continuations, six-pass High-SPS specialization/contification, and raw-scalar Cranelift emission against `34afb763`, `rustc`, and `cc`. |
| 2026-12-18 | [SPS compiler audit for a CBV comparison](2026-12-18-sps-compiler-audit/README.md) | Branch sharing, pass coverage, a nested-return counterexample and simplification candidates. |
| 2026-12-18 | [Contification after the recursive exit fix](2026-12-18-contify-cost/README.md) | Paired runtime and allocation measurements across the nine workloads, with independent map controls. |
| 2026-12-18 | [Wasm memory limits and stack reuse](2026-12-18-wasm-memory/README.md) | Five allocation failures, input thresholds, stack and heap attribution, and validation of reusable frames. |
| 2026-12-18 | [Saved continuation environments in Wasm](2026-12-18-call-layout/README.md) | Capture allocations, 8 MiB Collatz and the 108-run matrix after sharing call layouts. |
| 2026-12-18 | [Six applications and four benchmark controls](2026-12-18-application-benchmarks/README.md) | Paired implementations, standard timings, event counts and the 216-run Wasm matrix. |
| 2026-12-18 | [UTF-8 allocation by window, scalar and byte](2026-12-18-utf8-scanner/README.md) | Matched view and copy measurements, native allocation, Wasm allocator calls and host string storage. |
| 2026-12-19 | [Whole-string migration costs](2026-12-19-whole-string/README.md) | Native and Wasm timings, allocation, payload copies and host calls for append, splits and UTF-8 scans. |
| 2026-12-19 | [Text lowering and bulk copies](2026-12-19-text-lowering/README.md) | Direct byte and scalar operations, checked range copies and their individual costs. |
| 2026-12-19 | [Single managed initialization](2026-12-19-managed-init/README.md) | Checked publication, moving GC, custom allocator behavior and a paired comparison with bulk copies. |
| 2026-12-19 | [Allocation sites in scans and splits](2026-12-19-allocation-sites/README.md) | Four-way site census, static closure records and paired Native and Wasm measurements. |
| 2026-12-19 | [Constructor returns across callbacks](2026-12-19-callback-returns/README.md) | Matched tag and payload transport, failure checks and paired Native and Wasm measurements. |
| 2026-12-19 | [Return stack costs and the Wasm append control](2026-12-19-return-costs/README.md) | Dynamic stack counts, marginal push and pop costs, indirect dispatch and an append replication. |
| 2026-12-19 | [Direct returns to a single matching continuation](2026-12-19-direct-returns/README.md) | Production tail calls, conservative fallback and paired release measurements on Native and Wasm. |

Two earlier studies, the 2026-10-21 cleanup audit and the 2026-10-25 size analysis, were retired on 2026-11-05.
The resulting six-phase architecture refactor has since landed
under [C1 architecture](../references/compiler/src/architecture.md) and its neighboring compiler references;
the original reports, reproduction scripts, and retired refactor proposal remain in version history.
