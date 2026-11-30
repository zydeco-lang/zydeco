# Outstanding discrepancies

Keep observed implementation and documentation drift here, with its governing reference,
current evidence, and a bounded repair.
Recording a discrepancy does not authorize a language-design change.
Remove resolved entries once their repair and durable rationale have reached the owning document or regression.

- [Reference drift](reference-drift.md): remaining formal-calculus disagreements, `DESIGN.md` overlap,
  and Cajun package-relationship presentation.
- [Compiler boundaries](compiler-boundaries.md): product inference, computation-witness diagnostics,
  higher-order value-function inference, source-load error locations, monadic closure validation,
  partial-annotation scope during formatting, package-introduction payload annotations,
  and an unused non-query `Tycker` source lifecycle.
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
- Exercise product-suffix layouts through the backend boundary.
  [ProductLayout](../../lang/ir/src/syntax.rs) distinguishes physical arity
  from logical stack elements, so a final element may point
  into an existing product suffix ([C10](../references/compiler/src/representation-and-scalar-regions.md)).
  Source lowering currently emits only full-arity layouts, leaving suffix-pointer branches
  in [Cranelift lowering](../../lang/cranelift/src/lower.rs), [Wasm emission](../../lang/wasm-sps/src/emit.rs),
  and [GC regressions](../../lang/tests/tests/suite/native_gc.rs) without end-to-end suffix coverage.
  Construct the layouts explicitly in backend regressions before adding a source producer: cover field order,
  packing and unpacking, a suffix retained after its original pointer is dropped,
  collection while that suffix is live, interpreter/native agreement, and the corresponding WebAssembly lowering.

Concrete unimplemented designs belong in [proposals](../proposals/README.md);
exploratory questions and evaluation directions belong in [design ideas](../ideas/README.md).
[CONTRIBUTING](../../CONTRIBUTING.md#maintain-documentation) owns the writing, consolidation,
and verification workflow; the [reference index](../references/README.md#rule-ownership) locates current rule owners.
