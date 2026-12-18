# Maintenance review at `edd09facecb4`

The [experiment](README.md) needs an observable decision about what crosses a branch.
Keep the residual CBPV boundary, the three one-pass translations, checked stack placement,
local reduction, escape analysis, first-order labels and at least one execution path.
Keep Wasm as an independent check on native emission.
The cut list below targets duplicate work and unused machinery.
File and function names refer to the measured revision.

## Implementation choices to mark

Here the comparison is with ordinary CBV using value joins and with the draft’s calculus.
Closure conversion, escape analysis, inlining and contification are familiar compiler techniques.
The following particular choices matter to the experiment.

- **Paper mechanism.** [Lowering](../../../lang/stackir/src/high/lower.rs) uses one implicit
  stack variable `•` exactly once per path.
  A join can name a projection, argument and continuation together.
  `br` guards even an empty waiting stack with `let • = •`.
  `full` names frames individually and `dup` copies the consumer into disjoint lexical trees.
  Removing the apparently vacuous guard
  or sharing arena nodes would change what the [fragment checks](../../../lang/stackir/src/high/check.rs) mean.
  A value join can already share a return continuation.
- **Local simplification policy.** The draft’s administrative choice happens in lowering.
  The later [normalizer](../../../lang/stackir/src/high/normalize.rs) also propagates demand,
  folds known cases and duplicates small bodies.
  The [inliner](../../../lang/stackir/src/high/normalize/inline.rs) allows cost 12,
  or 44 for a body recognized as forcing a leading parameter, with depth 8.
  This can favor callback-shaped code.
  Compare a uniform budget before attributing a difference to the IR.
- **Unequal pass coverage.** [Localization](../../../lang/stackir/src/high/localize.rs)
  first attempts [branch joins](../../../lang/stackir/src/high/localize/branch_joins.rs),
  skipped for `dup`, then localizes call-only closures and fixed points.
  An apparent gain from `localize` can come from sending a known constructor directly to the matching join arm.
  [Specialization](../../../lang/stackir/src/high/specialize.rs)
  and [contification](../../../lang/stackir/src/high/contify.rs) both return immediately on `full`.
  Record fragment and pass order together.
- **Stream-specific rules.** `specialize` first unwraps or hoists forwarding procedures,
  then recognizes specific producer/consumer shapes, with limits of 24 steps and 16 parameters.
  In `finish_compu` an outer name starting with `__` and an inner name without it select a different renaming path.
  Use one capture-avoiding path and keep display naming separate if alpha-renamed inputs yield the same code.
  A changed dump alone cannot show fusion.
- **Closure representation.**
  [Closure conversion](../../references/compiler/src/closure-conversion.md#correspondence-with-sps_l)
  saves used variables.
  A local label can read its enclosing frame.
  Crossing a block can require a closed label with explicit environment arguments even for a direct jump.
  Count the words passed as well as the packages saved.
- **Machine costs.** [Native](../../../runtime/clif.rs) uses a growable word buffer.
  [Wasm](../../../lang/wasm-sps/src/emit.rs) constructs two-word pairs for `Arg`, `Tag` and continuation frames.
  `boxed` still permits native [label argument peeling](../../../lang/cranelift/src/lower.rs)
  and [constant division](../../../lang/cranelift/src/scalar.rs).
  Keep the same target and representation on both routes.
  Native capacity and growth counters do not measure maximum live stack depth.

### Capture policy check

The [two-capture rule](../../references/compiler/src/sps/normalization-and-demand.md#second-class-procedures)
mentions continuations alongside closures and fixed points.
Run [capture](capture.zy) with `br` and only `localize` to keep the interesting binders visible.
The three functions differ in the use of `work` or its distinct free values.

| Call to `work` | Captures | Result after `localize` |
| --- | ---: | --- |
| Inside the continuation of `f` | 3 | Procedure, then a closed label with three lifted arguments |
| Inside a wrapper passed as a value | 3 | Remains a closure |
| Inside a wrapper passed as a value | 2 | Procedure, then a closed label with two lifted arguments |

`Escapes::enter` records a continuation binder without adding a capture barrier.
[Label placement](../../../lang/stackir/src/low/convert/procedures.rs) still treats its body as a separate frame.
This is a cost-policy distinction.
A limit of two distinct free values across every kind of frame would misdescribe the measured compiler.

## What to simplify first

These are source-review findings.
The measurements above do not estimate the speedups from removing code.

### Small independent cuts

1. **Reuse the result type.** [CBV `Return` construction](../../../lang/statics/src/check/term/cbv/mod.rs)
   already records `Ret` in `annotations_compu`.
   [`cbv_value_as_term`](../../../lang/statics/src/check/term/cbv/terms.rs) builds it again.
   Read the annotation as [tuple translation](../../../lang/statics/src/check/term/cbv/values.rs) does.
   Check inferred, annotated and rejected values, preserving diagnostics.
2. **Drop write-only Wasm locals.** `LocalPlan::for_case` assigns an `i64` local to each `StackId`.
   In the [emitter](../../../lang/wasm-sps/src/emit.rs), only `emit_stack` asks for this index, to emit `local.tee`.
   Consumers use the operand stack directly. Remove the sort, index map and tee.
   Keep the visited set in `visit_stack`, local 0, scratch storage and pair construction.
   Validate modules, compare local counts and run nested continuations and host calls.
3. **Remove an impossible condition.** In [procedure placement](../../../lang/stackir/src/low/convert/procedures.rs),
   a recursive body with a non-tail self-call has already selected `Closed`.
   In the `Local` arm only `tail_non_tail` can hold.
   Retain recursive and cross-block label tests.
4. **Retire the unused cache warmup.** [`warm_runtime_cache`](../../../bench/src/toolchain/zydeco.rs) builds options
   and discards them.
   There are no in-tree callers.
   `compile_seconds` includes linking and a possible [runtime cache miss](../../../cli/src/native.rs).
   Measure cold and warm builds separately.
   Execution warmups happen [after preparation](../../../bench/src/lib.rs).
5. **Skip a known-empty unboxing plan.** [Native planning](../../../lang/cranelift/src/plan.rs)
   calls [`LocalUnboxing::with_policy`](../../../lang/stackir/src/low/unbox.rs) even
   for [`Boxed`](../../../lang/stackir/src/low/representation.rs), which declines every site.
   Use the empty plan for that strategy to skip both traversals.
   Compare emitted objects and leave custom policy callbacks intact.

### Consolidate where two implementations can drift

- **Resolve calls once.** [Escape analysis](../../../lang/stackir/src/high/localize.rs) already resolves `Force(Var)`
  to a candidate.
  Save `(candidate index, call, stack)` there and filter after the fixed point.
  This can replace `Calls::collect` and its second scope reconstruction when candidates survive. Check peak storage
  for rejected calls and [sibling branches reusing definition IDs](../../../lang/stackir/src/high/localize/tests.rs).
  A global map from `DefId` to procedure would confuse disjoint binders.
- **Share structural copying.** The
  [existing traversal review](../../todos/compiler-boundaries.md#duplicated-high-sps-traversals-and-helpers)
  identifies parallel child tables.
  [Ordinary copies](../../../lang/stackir/src/high/copy.rs) carry `compu_protocols`.
  Both `SpecLayer` builders in [specialization](../../../lang/stackir/src/high/specialize.rs) carry value
  and pattern protocols but omit computation protocols.
  [Label conversion](../../../lang/stackir/src/low/convert/fold.rs) reads that evidence
  and the [jump checker](../../../lang/stackir/src/low/protocols.rs) compares only known protocols.
  Share copying for unchanged signatures, recompute changed ones and test a retained label
  with matching and mismatched arguments.
  This is a risk to checking precision, with no demonstrated miscompile here.
- **Avoid repeated source classification.** On `n` nested constructors ending in an application,
  [`cbv_is_source_value`](../../../lang/statics/src/check/term/cbv/terms.rs) scans successively shorter suffixes
  as `cbv_term` descends, giving quadratic classification work.
  Check visit counts on that shape and a pure value before adding a cache.
  A bottom-up fact on the existing block walk would suffice if the cost matters.

### Check public callers before retiring interfaces

- The four [`ScopedData` queries](../../../lang/statics/src/query/source.rs) have only a local test
  of `check_source` as a direct consumer in this tree.
  The [unit](../../../lang/session/src/source/unit.rs)
  and [completion](../../../lang/session/src/source/query/completion.rs) paths use separate checking.
  Preserve `TyckOutput::check_resolved` and session isolation.
  Confirm external use before retiring the old wrappers.
- [`ScalarStorage`](../../../lang/syntax/src/scalar.rs) assigns separate raw and value slots.
  Only its [own tests](../../../lang/syntax/src/scalar/tests.rs) exercise that model here.
  [Cranelift](../../../lang/cranelift/src/scalar.rs) uses SSA values and temporary roots,
  and [Wasm](../../../lang/wasm-sps/src/word.rs) indexes locals directly.
  Move negative checks to actual backends before removing the model.
  Keep `ScalarRegion::verify`, trap order and tests for raw data surviving collection.

## Measurement safeguards

The [ratio report](../../../bench/src/report.rs) picks the first canonical `zydeco-exe*` record per workload.
The default [ablation order](../../../bench/src/main.rs) starts with `boxed` and `br`.
`compare_artifacts` joins on workload, implementation and toolchain,
skips missing matches and does not check scale or source hash.
For the CBV study, name the two routes explicitly.
Pair by source hash, input, scale, backend, runtime and representation.
Record the two optimization plans separately.
Reject duplicate or missing partners and check that reversing input order leaves the ratios unchanged.

The first experiment can leave separate linking, editor queries, monadic elaboration,
typed memory and GC tuning outside the sample.
They have other clients.
The evidence here supports removing duplicate implementation work without removing those features.
