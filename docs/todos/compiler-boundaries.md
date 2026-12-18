# Compiler boundary discrepancies

These bounded implementation issues were retained from the reference audit and subsequent focused reviews.
Except where a section gives a later baseline, the relevant code was inspected at `3b4dd665` on 2026-09-14;
the accepted and rejected source probes below were rechecked with a newly built debug CLI.
The checkout included the local 16 MiB CLI worker-stack mitigation; none of these probes depends on deep nesting.
They record current limitations and intended repairs, without promoting a wider language feature.

## N-ary product inference refinement

[L5](../references/language/src/values-products-and-data.md) preserves n-ary products;
[L4](../references/language/src/classification-and-inference.md) describes expected-shape refinement.
The [refinement helper](../../lang/statics/src/normalize/inference.rs) fills an unknown expected product
with exactly two fresh component types.
The formal calculus retains this implementation detail in REFINE-PROD; it is not an association law.
This three-component use rejects with `tyck.type-expected` (expected matching components,
found `_ * _`) and a secondary `tyck.missing-solution`:

```zydeco
begin
  let first = { fn triple => let (head, _, _) = triple in ret head } that
  ! first ((), (), ())
end
```

The two-component counterpart, using `(head, _)` and `((), ())`, passes.
The three-component program also passes when `Unit = @(intrinsic(unit))` is bound
and the function parameter is annotated `(triple : Unit * Unit * Unit)`.
Review arity-directed refinement and retain all three probes when implementing a change.

## Nested witness diagnostic

[L9](../references/language/src/polymorphism-and-packed-values.md)
and [C5](../references/compiler/src/checking-and-inference.md#witness-evidence-and-field-lookup)
govern witness evidence.
Computation binders can collect witnesses beneath product patterns,
but [application instantiation](../../lang/statics/src/check/functions/application.rs)
traverses a leading existential prefix.
This complete term rejects at the call with `tyck.package-witness-arity-mismatch`,
reporting “expected 1 witness(es), found 1”:

```zydeco
let VType = @(intrinsic(vtype)) in
let Unit = @(intrinsic(unit)) in
let reveal = { fn ((_, (T, x)) : Unit * (exists (T : VType) . T)) => ret x } in
! reveal ((), (Unit, ()))
```

Removing the outer product from both binder and argument passes: use `(T, x) : exists (T : VType) . T`
and `! reveal (Unit, ())` in the same context.
Give unsupported witness routes a diagnostic explaining their shape,
or review generalized computation instantiation as a separate extension.
Preserve this pair when implementing either change.

A generalized computation witness route remains
in the [computation witness-route idea](../ideas/README.md#computation-witness-routes).
Improving the rejection diagnostic does not require accepting that extension.

## Monadic closure validation

The approved
[closed translation boundary](../references/language/src/translations/monadic-blocks.md#closed-translation-boundary)
requires external types to enter through type parameters inside the monadic annotation.
The implementation's [environment filter](../../lang/statics/src/environment.rs) retains lexical type bindings,
and the translator starts with an empty structure environment.
Consequently an external abstract computation type may work until an operation needs its algebra,
at which point checking reports `tyck.missing-structure`.

At `a12537a0`, this complete term passes checking even though `B` is free in the annotated payload:

```zydeco
param (/CType; /Thk; builtin) : @(import("../../lib/std/builtin.zy")) in
let basis = @(import("../../lib/std/effect/monad.zy")) in
let (/Monad; /Algebra) = basis in
fn (B : CType) => @[monadic] fn (k : Thk B) => ! k
```

Moving `fn (B : CType) =>` inside the annotation gives the intended type-parameter interface
and causes translation to introduce its structure argument.
The retained lexical witness is implementation drift, not an invitation to infer or register an outer algebra.

- [ ] Validate closure over terms and classifiers after resolving intrinsic constants and admissible closed definitions.
  Distinguish parameters bound in the payload from enclosing witnesses; do not reject closed intrinsic aliases just
  because their source names were resolved outside it.
- [ ] Diagnose a free external witness at the block boundary, with a parameter-passing suggestion,
  before partial algebra construction.
  Choose and retain a stable diagnostic code in the implementation change.
- [ ] Pair the rejected outer binder above with the accepted inner binder, including `VType`,
  `CType`, higher-kinded types, and existential witnesses.
  Keep existing runtime-capture rejection and closed-definition cases.
- [ ] Migrate examples whose type parameters precede the annotation, including the effect examples
  under `lib/tests/effects/`, to the explicit interface and update argument order and structure arguments together.

Implemented
[nominal translation](../references/language/src/translations/monadic-blocks.md#applicative-nominal-translation)
rejects external nominal declarations and free external witnesses in reachable local nominal definitions.
It
and [value-function translation](../references/language/src/translations/monadic-blocks.md#polymorphic-value-functions)
do not establish the complete closure validation still required above.

## Inferred higher-order value-function witnesses

[L4](../references/language/src/classification-and-inference.md) governs inferred classifiers,
and [L8](../references/language/src/value-functions-and-views.md) permits higher-order value functions.
Observed on 2026-09-25 while implementing monadic value functions, this ordinary program rejects
at `specialize make` with `tyck.type-mismatch`, reporting distinct identities for the two bound `B` witnesses:

```zydeco
param (/VType; /CType; /Thk; /Ret; /Int; builtin) : @(import("../../lib/std/builtin.zy")) in
let val make (B : CType) = {
  fn (operation : Thk B) => do _ <- ret (); ! operation
} in
let val specialize (factory : val pi (B : CType) . Thk (Thk B -> B)) =
  factory (Ret Int)
in
! (specialize make) { ret 1 }
```

An explicit classifier on `make` passes:
`let make : val pi (B : CType) . Thk (Thk B -> B) = val (B : CType) => { ... }`.
The failure precedes algebra translation and occurs with no monadic annotation.
Investigate inference-hole reconciliation under paired binder scopes,
retaining both versions as regressions when repaired.
The monadic higher-order tests currently use the explicit signature.

## Source-load diagnostic locations

[C2](../references/compiler/src/compiler-data.md) keeps source coordinates with their owning file,
and [C15](../references/compiler/src/tooling.md) owns source-facing diagnostics.
The [source errors](../../lang/session/src/source/err.rs) retain local byte ranges,
but import-path and cycle `Display` implementations render spans directly;
the [CLI renderer](../../cli/src/diagnostics.rs) delegates those load errors to `Display`.

The fresh probe imports `child.zy` from `root.zy`.
The child starts with `-- λ雪🙂`, a blank line, then `@(import("missing.zy"))` on line 3.
The CLI reports the raw range `14-37`, without a line/column location or source excerpt.
Replacing the target with `root.zy` reports a cycle with ranges `0-21` and `14-34`.
Replacing the child's import with `()` passes.

- [ ] Resolve these early locations through the source template's file map before rendering line/column locations.
  Keep template-local ranges distinct from assembled checker spans and preserve all independent load failures.
  Pair missing imports and cycles with an imported source containing non-ASCII text;
  compare each reported location with its owning source.

## Partial annotation scope during formatting

The
[formatter's semantic-identity law](../references/compiler/src/tooling/formatting-and-rendering.md#semantic-identity)
and [partial-binder scope](../references/language/src/patterns-and-coverage.md) govern this boundary.
Observed during the 2026-10-13 fixture migration, formatting this source fragment merges the two function headers:

```zydeco
@[partial] fn (0 : Int) => fn (1 : Int) => ret 0
```

The original rejects with `tyck.refutable-binding`; the printed `@[partial] fn (0 : Int) (1 : Int) => ret 0` is accepted
because both binders now belong to the annotated header.
The [partial-binding tables](../../lang/tests/tests/suite/partial.rs) retain this rejected nested header
and accepted single-header counterparts as inline Rust sources.

Preserve nested headers when flattening would extend a meta annotation's scope.
Add a formatter round-trip regression for this pair.

## Concrete payload annotations during package introduction

Sealing in `pack` rewrites the disclosed witness's occurrences in the payload type into the abstract binder,
so a payload that speaks only in concrete primitive types produces a witness-independent
body ([L9](../references/language/src/polymorphism-and-packed-values.md);
[Packed Value Introduction](../../DESIGN.md#packed-value-introduction) gives the mechanism account).
The payload is checked against the disclosed witness, so an explicit annotation naming the abstract binder is accepted
without abstracting the synthesized body.
Rechecked with the debug CLI on 2026-10-20,
`pack (X : VType) is Int where 0 : X end` synthesizes `exists (X : VType) . Int`,
while an expected `exists (X : VType) . X` rejects with `tyck.type-mismatch`.
This difference is not reported.

- [ ] Retain both probes and decide whether a concrete exported body should warn about the annotation
  or whether the expected-existential spelling needs clearer documentation.
  Accepted dependent payload annotations must keep working,
  so the [existential cases](../../lang/tests/cases/existential) establish intended uses.
  Any semantic change belongs in the package-introduction account, not in this item.

## Unused non-query source lifecycle

Observed at `e2dd8979` on 2026-11-05 and still present at `815a10bc`.
[C3 query and checker ownership](../references/compiler/src/sessions-and-queries.md#query-and-checker-ownership)
assigns checking to a mutable `Tycker` run within the per-unit pipeline.
The public [checker methods](../../lang/statics/src/check/driver.rs) also expose a separate entry point.
`check_source` calls `check_source_outcome`, which calls `run_source`.
There are no other in-tree callers of these three `Tycker` methods.
They repeat the judgment, finalization and static elaboration steps
of the [coarse source request](../../lang/statics/src/query/source.rs) used by `check_resolved`.
After a judgment failure the query preserves static facts, while `run_source` returns early.

- [ ] Check external use before removing `Tycker::{run_source, check_source, check_source_outcome}`
  or consolidating their orchestration with the query.
  Retain the rejected outcome and its facts.

## C export parameter inline allocator uses stale two-word GC header

Observed at `52633062` on 2026-12-18. [C12](../references/compiler/src/native-runtime.md)
and [`zydeco-host::gc`](../../lang/host/src/gc.rs) define a one-word (8-byte) `BlockHeader` packed as
`(size_words << 8) | tag` (`BLOCK_HEADER_BYTES = 8`, `encode_block_header(1, ALLOC_KIND_OPAQUE)`),
with bit 0 reserved as `FORWARDED_BIT`. The duplicated inline fast-path allocator
in [`wrapper_encode_c_param`](../../lang/cranelift/src/externs.rs) (`externs.rs:463-482`)
for `OpaqueBox` (`Int64` and `UInt64`) C export parameters still emits the retired two-word header layout:
it checks `avail >= 24`, stores `[bump + 0] = 1` (setting `FORWARDED_BIT`) and `[bump + 8] = ALLOC_KIND_OPAQUE`,
advances `alloc_ptr` by 24, and returns `bump + 16`.
Any collection encountering a fast-path-allocated `Int64`/`UInt64` C export argument reads a malformed header
and misinterprets `[bump + 0]` as a forwarding pointer.

- [ ] Update `wrapper_encode_c_param` to share the one-word header encoding (`BLOCK_HEADER_BYTES`,
  `encode_block_header(1, ALLOC_KIND_OPAQUE)`, `avail >= 16`, payload at `bump + 8`) used
  by [`lower.rs`](../../lang/cranelift/src/lower.rs).
- [ ] Add a native C-export regression passing `Int64`/`UInt64` parameters through a GC cycle.

## Orphaned `ContinuationEntry` metadata inflates scalar-region use counts

Observed at `52633062` on 2026-12-18. [C12](../references/compiler/src/native-runtime.md) records
that retained ZASM frames have been retired, and neither [`zydeco-cranelift`](../../lang/cranelift/src/lower.rs)
nor [`zydeco-wasm-sps`](../../lang/wasm-sps/src/emit.rs) reads `SpsLowInnerArena.continuations`.
However, [`low/convert/fold.rs`](../../lang/stackir/src/low/convert/fold.rs) (`516-542`) still populates
`continuations`, [`low/check.rs`](../../lang/stackir/src/low/check.rs) (`144-199`) still validates it,
and [`low/scalar.rs`](../../lang/stackir/src/low/scalar.rs) (`73-81`) increments variable `uses` counts
for every `capture.source` and `capture.binding` in `continuations`.
Those extra counts can keep single-use scalar definitions from qualifying for `ScalarProgram` elision
or `ScalarKernel` absorption.

- [ ] Remove `SpsLowInnerArena.continuations`, `ContinuationEntry`, its builder/validator paths,
  and the `continuations` use-count loop in `low/scalar.rs`.
- [ ] Retain tests verifying that captured variables in `ContinuationPackage` values remain counted
  through ordinary value traversal without `ContinuationEntry`.

## Unused representation-table and ZASM-era ABI helpers

Observed at `52633062` on 2026-12-18.
Several representation and ABI helpers remain compiled and tested with no production callers:

- [`RepTable`](../../lang/stackir/src/low/rep.rs),
  `SpsLowInnerArena::{value_rep, pattern_rep}` ([`low/arena.rs`](../../lang/stackir/src/low/arena.rs)),
  `SpsInnerArena::{value_rep, pattern_rep}` ([`high/arena.rs`](../../lang/stackir/src/high/arena.rs)),
  and `RepType::{is_immediate_word, needs_gc_root_when_boxed}` ([`stackir/src/rep.rs`](../../lang/stackir/src/rep.rs))
  are unused outside unit tests.
  Only `RepType::from_protocol` has a production caller (in `raw_scalars.rs`).
- `may_allocate_gc` on `BuiltinValueRole`, `IntrinsicOp`,
  and `HostOp` ([`lang/abi/src/builtin.rs`](../../lang/abi/src/builtin.rs)) is a leftover
  from the retired ZASM five-argument GC host ABI and is read only in `lang/abi/src/lib.rs` tests.

- [ ] Confirm no planned consumer needs `RepTable` or `may_allocate_gc`, then remove the dead code
  and simplify `RepType` to its active callers.

## In-place High-SPS passes leave dead arena nodes counted by `normalize`

Observed at `52633062` on 2026-12-18.
[C8](../references/compiler/src/sps/normalization-and-demand.md#sharing-and-discardability) notes
that occurrence counts conservatively include dead code,
and [`SpsPlan::Default`](../../lang/stackir/src/passes.rs) runs `normalize` a second time
after `localize`, `specialize`, and `contify`.
Unlike `normalize` (which rebuilds a fresh arena via `into_rebuild()`), `localize`,
`specialize`, and `contify` mutate `SpsArena` in place via `into_parts()`,
abandoning replaced nodes in `arena.inner.values` and `arena.inner.compus`.
Because [`Normalization::new`](../../lang/stackir/src/high/normalize.rs) (`162-174`) counts `occurrences` and `calls`
by iterating every slot in `source.inner.values` and `source.inner.compus` rather than reachable nodes from `root`,
unreachable garbage left by earlier in-place passes inflates counts and can block single-use moves or inlining.

- [ ] Count `occurrences` and `calls` over nodes reachable from `root` (or compact dead arena nodes before counting).
- [ ] Add a regression verifying that dead nodes abandoned by in-place passes do not suppress single-use reductions
  on a subsequent `normalize`.

## Duplicated High-SPS pipeline schedule, traversals, and drifted helpers

Observed at `52633062` on 2026-12-18. [AGENTS.local.md](../../AGENTS.local.md#compiler-work)
and [C2](../references/compiler/src/compiler-data.md#choosing-and-composing-traversals)
require reusing shared traversals across compiler passes.
High-SPS currently duplicates both orchestration and traversal plumbing:

- [`SpsLowPipeline::run`](../../lang/stackir/src/pipeline.rs) (`30-40`) hardcodes the six-pass default
  sequence separately from [`SpsPlan::Default`](../../lang/stackir/src/passes.rs) (`169-176`).
- Six separate hand-written mutable child-dispatch tables exist
  across [`high/copy.rs`](../../lang/stackir/src/high/copy.rs),
  [`high/localize/branch_joins.rs`](../../lang/stackir/src/high/localize/branch_joins.rs),
  [`high/specialize.rs`](../../lang/stackir/src/high/specialize.rs),
  and [`high/contify.rs`](../../lang/stackir/src/high/contify.rs)
  (including a copy-paste panic string `"mismatched bj compu child"` at `contify.rs:1035`).
- `is_discardable` and `mentions_def` are triplicated across `normalize.rs`, `branch_joins.rs`,
  `specialize.rs`, and `contify.rs`.
- `match_case_of_join` is duplicated between `branch_joins.rs:502` and `contify.rs:105`
  and has already drifted (`contify.rs` checks `recursive: false` and a single `if let LetStack`,
  whereas `branch_joins.rs` accepts any `LetProc` and a `while let LetStack` loop).
- Scheme coverage across passes is asymmetric: `Specializer` and `Contifier` return early under `SpsScheme::Full`,
  while `localize::branch_joins` returns early under `SpsScheme::Duplicating`.

- [ ] Deduplicate the default pass list, shared predicate/case-of-join helpers,
  and mutable High-SPS child traversal.
