# M6.1 acceptance criteria for continuation environment layouts

This draft covers the first part of M6 in the [SPSLow proposal](spslow-assembly-ir.md).

A continuation can jump back to its own block with an independently supplied environment.
If the original package omits a unit environment but the self-jump supplies one word,
the receiver leaves that word on the caller’s stack.
The package and its entry can agree perfectly and still corrupt the caller’s suffix.

M6.1 passes when `CallLayout::new` rejects such a selected layout before either emitter can use it,
including in release builds.
Valid programs keep their current layouts, results and calling conventions.
This milestone covers saved continuation environments only.
Constructor results, raw scalars, closed-label registers, GC representation changes
and physical `zir` output remain outside its scope.

## Verification boundary

The [shared call layout](../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout) defines
eligibility, field order and stack consumption.
[Logical entry validation](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md#word-entry-contracts)
continues to reject missing environments, wrong entry kinds and crossed openings. Use a logically valid, frozen
`SpsLowProgram` for every physical layout test.

In the [current layout code](../../lang/stackir/src/low/layout.rs), `CaptureLayouts::select` excludes self-references.
`CaptureLayouts::check` compares each selected row against both indexes and the literal package,
code, environment, pattern and ordered field pairs.
A row that bypasses the recursion guard still passes those checks.

- **Selection.** Keep an ordinary environment word for an ineligible site or a policy refusal.
  Query `DirectProduct` once per eligible pair, including a refusal, and never for a self-referencing block.
- **Verification.** Before returning a layout, check every selected row against the same frozen program.
  Recover the continuation label from the package’s literal block.
  Reject the row if that label occurs in the [self-reference facts](../../lang/stackir/src/low/unbox.rs)
  for the program, including references inside nested blocks.
  The verifier may reuse the original use analysis.
  It must retain access to those facts independently of which rows selection accepted.
  Preserve the existing index and syntax checks without querying the policy again.
- **Failure.** Return `Err(LayoutError { package, pattern })` naming the offending package and its environment pattern.
  A malformed selection must never yield a partial plan, silently revert to one word or panic.
  Replanning the unchanged program with a valid selection must still succeed.

## Decisive regression test

Extend the private [layout tests](../../lang/stackir/src/low/layout/tests.rs).
Use the same final verification path as `CallLayout::new`.
Keep corruption local to the test, with no public unchecked constructor.

1. Start with `Fixture::new(0, true)`.
   Confirm logical validation succeeds and normal `Local` planning keeps the unit word.
   The self-jump supplies a fresh unit independently of the package.
2. In a separate candidate plan, force the otherwise eligible zero-field row for that package.
   For example, pass an empty self-reference set **only to selection**.
   Check that the row exists, both indexes point to it, and the literal code, value,
   pattern and empty field list still match.
3. Verify with the **real** use facts from the original program.
   Expect exactly the package and pattern error above in debug and release.
   The test must fail against the previous checker because it accepts this row.
4. Use `Fixture::new(0, false)` as the positive control.
   The same zero-field layout must verify.
5. Repeat with width three. Accept the nonrecursive expansion and reject the forged recursive expansion.
   Give the self-jump a fresh product matching the original product’s arity and nested shape.
   Adapt the fixture’s self-jump first, since it currently always supplies unit.
   A logical arity error would prevent the test from exercising layout verification.

Retain the independent corruptions for reordered fields, a missing inverse index and duplicate selection.
Change one fact at a time so each failure identifies the check under test.

## Observable behavior

For an ordinary one-word result, put a distinguishable sentinel after the saved environment
and before the opaque caller stack.
Check the following widths under all four built-in policies on the same frozen program.

| Environment | `Boxed` | `Direct`, `Local`, `Shared` |
| --- | ---: | ---: |
| Eligible unit | 1 | 0 |
| Single ordinary capture | 1 | 1 |
| Eligible outer product of three fields, one nested | 1 | 3 |
| Self-referencing block with unit or product | 1 | 1 |

For width `w`, `stack(package)` yields the code, `w` saved words and the sentinel in pop order.
`stack(residual)` omits only the code.
`entry` binds the result once, then the `w` environment patterns in order, consuming exactly `1 + w` words.
The sentinel must be the next word. A nested product occupies one field word.
`peel_args` must stop at a selected environment, even one of width zero.
Opening and repackaging must preserve the opaque suffix.

## Both emitters

[Cranelift](../../lang/cranelift/src/plan.rs) and [Wasm](../../lang/wasm-sps/src/emit.rs) must build their module plans
through the checked `CallLayout::new` path.
Each emitter must propagate `EmitError::Layout` with the original error before producing an object or module.
Test the forged rows once at the shared boundary.
For each backend, trace `ModulePlan::new` through `run_with_unboxing` and confirm
that a layout error exits before emission, with no retry under `Boxed`.
A test that only converts `LayoutError` into `EmitError` cannot establish this ordering.

- **Cranelift.** Retain the live-capture assertions for peeled arguments.
  In the [native execution test](../../lang/cranelift/tests/native_exec.rs),
  require ordered captures `4 < 5 < 6` to survive collection between field evaluations, with exit status zero.
  Only `Boxed` retains the outer product allocation.
- **Wasm.** Validate the module in `capture_locals_and_emitted_operands_agree_across_policies`.
  For the two-field fixture with a trailing tag, expect three pushes and two entry pops
  under `Boxed`, four pushes and three pops otherwise.
  Check that the result binds first and the captured fields stay in order.
- **Execution.** Keep the [representation policy suite](../../lang/tests/tests/suite/representation_policies.rs) green
  on the interpreter and both compiled targets.
  The recursive layout fixture is a structural test only.

## Acceptance commands

Run from the repository root.
Include the new rejection cases in `low::layout::tests` and confirm they run in both profiles.
Passing the existing tests alone establishes the baseline.

```sh
cargo test -p zydeco-stackir --lib -- low::layout::tests low::contracts::tests
cargo test --release -p zydeco-stackir --lib -- low::layout::tests
cargo test -p zydeco-cranelift --lib -- peeled_parameters_and_live_captures
cargo test -p zydeco-cranelift --test native_exec -- capture_temporaries_survive_collection_between_fields
cargo test -p zydeco-wasm-sps --lib -- capture_locals_and_emitted_operands
cargo test -p zydeco-tests --test suite -- representation_policies:: instantiated_recursive
```
