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

Observed at `e2dd8979` on 2026-11-05 and still present on 2026-12-18.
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

## Duplicated High-SPS traversals and helpers

[C2](../references/compiler/src/compiler-data.md#choosing-and-composing-traversals) calls
for shared traversal where the syntax and traversal rules agree.
The following differences matter when consolidating the implementations.

- [Copying](../../lang/stackir/src/high/copy.rs), [branch joins](../../lang/stackir/src/high/localize/branch_joins.rs),
  [specialization](../../lang/stackir/src/high/specialize.rs),
  and [contification](../../lang/stackir/src/high/contify.rs) each dispatch on mutable children.
  The contification helper `rec_set_compu_child` even reports `mismatched bj compu child`.
- Branch joins, specialization, and contification repeat `mentions_def`.
  Branch joins and contification also repeat the recursive discardability test used
  by [normalization](../../lang/stackir/src/high/normalize.rs).
  Specialization's `is_simple_discardable` accepts only variables, literals, and unit.
- Both `match_case_of_join` implementations check tag uniqueness and references to the scrutinee binder.
  Contification skips only nonrecursive procedures and at most one ambient stack binding.
  Branch contraction permits recursive procedures and skips a chain of ambient stack bindings.

- [ ] Share structural child updates while keeping binder freshening, scope and stack rules explicit.
- [ ] Share common predicates and test both matchers with recursive prefixes, repeated stack bindings,
  duplicate tags and potentially trapping operands before changing their accepted shapes.

## Generated definitions in library factories

On 2026-12-18, `zydeco check` panicked with `duplicate key in sparse arena` (exit 101) for this C library.
The same failure occurs with `library(zydeco)` in place of `library(c, export(root, symbol("f")))`.
Deleting the `let add` line makes both variants pass.

```zydeco
@[package(library(c, export(root, symbol("f"))), name(example/identity))]
param val (() : Unit) in
let add = @(intrinsic(val/int/add)) in
({ fn x => ret x } : Thk (Int -> Ret Int))
```

[C2](../references/compiler/src/compiler-data.md) requires replay-stable generated definitions.
The [integer intrinsic](../../lang/statics/src/check/intrinsics.rs) allocates `left` and `right`.
[Assembly](../../lang/statics/src/separate/mod.rs) preserves the definitions,
but [`Tycker::from_assembled`](../../lang/statics/src/check/driver.rs) starts a new
[`DefGenAllocator`](../../lang/statics/src/alloc.rs) at slot zero for the same root.
[Preparing the factory parameter](../../lang/statics/src/check/library.rs) then reissues a live key.

- [ ] Resume allocation after the retained definitions or give export preparation a distinct replay-stable space.
- [ ] Cover both [C exports](../references/language/src/foreign-interfaces.md#compiled-libraries-and-c-exports)
  and [native units](../references/language/src/foreign-interfaces.md#native-zydeco-units) with
  and without generated binders, including a repeat after query eviction.
  Retain rejection of invalid factory domains.

## Repeated checks of externally resolved trees

On 2026-12-18, two calls to [`CompilerSession::check_resolved`](../../lang/session/src/source/query.rs)
in one session returned the first result twice.
Supply separate scoped arenas and fresh roots for `Triv` and `Hole` without an intervening revision.
In this order both calls succeed. In reverse order both fail.
In either order the second output lacks its input root.
Each tree checked in a fresh session gets the expected result.

Writing `PendingParts` into the session mutex does not change a tracked input
of [`intern_pending`](../../lang/statics/src/query/source.rs). Ordinary source analysis uses the
[per-unit queries](../references/compiler/src/sessions-and-queries.md#query-and-checker-ownership).

- [ ] Give the external request an input identity or pass the supplied parts directly to the checker.
  Assert acceptance of `Triv`, rejection of `Hole`, and ownership of the returned root in both orders.
  Preserve the rejected facts when consolidating the [checker entry points](#unused-non-query-source-lifecycle).

## Jumps from closed labels to outer local labels

[C9](../references/compiler/src/closure-conversion.md#correspondence-with-sps_l) confines `Local` jumps
to the binding frame.
On 2026-12-18, both `SpsLowProgram::try_new` and `validate` accepted a hand-built `BranchJoin` program shaped
as `local L = hole in (closed C = jump L in jump C)`.
Use distinct ambient stack nodes for the hole and both jumps.
[Cranelift](../../lang/cranelift/src/lower.rs) returned `MissingLabel(L)`
and [Wasm](../../lang/wasm-sps/src/emit.rs) returned `MissingBlock(L)`.
The other three combinations of `Local` and `Closed` for `L` and `C` passed validation and both emitters.

The [validator](../../lang/stackir/src/low/check.rs) opens a frame for a `Block`
but only checks free value variables for a `Closed` label.
[Placement](../../lang/stackir/src/low/convert/procedures.rs) already treats that body as enclosed.
The reproducer constructs SPSLow directly.

- [ ] Check the body of a `Closed` label in its own frame and the tail in the enclosing frame.
  Require `LocalLabelAcrossBlock` for the failing combination and retain the three controls and recursive self-jumps.

## Bounded major collection

[C12](../references/compiler/src/native-runtime.md#managed-allocation) requires collection
to preserve live data when the pending allocation cannot fit.
In the [collector test](../../lang/host/src/gc.rs), use `GenerationalHeap::with_capacities(48, 32, Some(64))`
and keep three one-word scanned blocks rooted.
They occupy 48 bytes including headers. On 2026-12-18 a fourth one-word block fit exactly.
Repeating from the three-block state with a three-word request panicked with `live data does not fit in to-space`.
With an initial tenured capacity of 64 bytes, the same request returned `OutOfMemory` and preserved all three roots.

`collect_major` asks for 80 bytes including the pending cell.
`grown_capacity` rejects that size, leaving only 32 bytes to copy 48 bytes of live data.
This case needs an explicit ceiling.
The [native runtime](../../runtime/clif.rs) uses `GenerationalHeap::new()` without one.

- [ ] Reserve enough space to evacuate the existing graph within the ceiling before deciding whether the new cell fits.
  Check the exact fit and the failed request at both initial capacities, including the relocated payloads.
  For failure assert `requested_words = 3`, `live_bytes = 48`, and `capacity_bytes = 64`.
