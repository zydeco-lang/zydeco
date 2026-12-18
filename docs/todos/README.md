# Outstanding discrepancies

Keep observed implementation and documentation drift here, with its governing reference,
current evidence, and a bounded repair.
Recording a discrepancy does not authorize a language-design change.
Remove resolved entries once their repair and durable rationale have reached the owning document or regression.

- [Reference drift](reference-drift.md): remaining formal-calculus disagreements, `DESIGN.md` overlap,
  Cajun package-relationship presentation, pass verification descriptions,
  and stale ZASM/AMD64 help text and comments.
- [Compiler boundaries](compiler-boundaries.md): product inference, computation-witness diagnostics,
  higher-order value-function inference, source-load error locations, monadic closure validation,
  partial-annotation scope during formatting, package-introduction payload annotations,
  unused non-query `Tycker` source lifecycle, stale two-word GC header in C export parameter allocation,
  orphaned `ContinuationEntry` metadata inflating scalar use counts, dead `RepTable` and `may_allocate_gc` helpers,
  dead High-SPS arena nodes counted by `normalize`, and duplicated High-SPS schedules/traversals/helpers.
- [Tooling boundaries](tooling-boundaries.md): installed-binary standard-library resolution through the build checkout.

## Work that needs a new baseline

- Measure [compiler retention and query costs](../ideas/README.md#compiler-memory-retention)
  and [traversal costs](../proposals/traversals.md#performance-validation) on the post-refactor dense-arena,
  per-unit Salsa, and `zydeco-ir` pipeline before another broad representation rewrite.
  Include repeated edits, root switching, inference-region scans, nested closures, and cold versus warm checks.
- Measure native preparation and linking separately from lowering.
  The [execution runner](../../cli/src/execution.rs) shares one lowering across targets,
  and [native linking](../../cli/src/native.rs) now caches `opt-level=2` native
  and WASI runtime builds (`ensure_cached_runtime`, `ensure_cached_wasm_runtime`),
  while `BuildOptions::prepare` still stages runtime sources and embedded bundles
  into `build_dir` before checking the cache.
  Measure warm-cache staging and link overhead before introducing further build-directory caching.
- Evaluate long-running host-resource retention
  under the current [runtime-instance lifetime](../references/compiler/src/native-runtime.md#runtime-instances)
  and [byte ownership questions](../ideas/README.md#functional-byte-updates-with-allocation-reuse).
  Normal native entry teardown now releases its host resources; the older claim
  of permanently leaked `HostString::leak` allocations no longer describes that boundary.
  Any reclamation account must preserve live aliases, host callbacks, and the borrowed buffers
  of the [C FFI contract](../proposals/c-ffi.md), treat strings and bytes separately,
  and start from allocation and reclamation accounting plus workloads whose live result stays bounded.
  Allocator retention makes immediate RSS reduction an unreliable sole assertion.

Concrete unimplemented designs belong in [proposals](../proposals/README.md);
exploratory questions and evaluation directions belong in [design ideas](../ideas/README.md).
[CONTRIBUTING](../../CONTRIBUTING.md#maintain-documentation) owns the writing, consolidation,
and verification workflow; the [reference index](../references/README.md#rule-ownership) locates current rule owners.
