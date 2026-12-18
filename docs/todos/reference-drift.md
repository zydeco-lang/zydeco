# Reference drift

These outstanding documentation repairs follow the 2026-09-08 and 2026-09-10 audits,
with a source review against `3b4dd665` on 2026-09-14.
The component-guide entry below was rechecked at `e2dd8979` on 2026-11-05 and remains open; completed backend,
native-boundary, and WASI repairs have been removed from this work list.
The [reference ownership map](../references/README.md#rule-ownership) locates each canonical account;
[CONTRIBUTING](../../CONTRIBUTING.md#maintain-documentation) defines the consolidation workflow.

## Formal calculus

- [ ] **Recursive field search.** The [calculus](../../lang/statics/type-system.typ) still gives
  `field` an immediate-component search and explicitly excludes deeper traversal.
  [L9](../references/language/src/polymorphism-and-packed-values.md)
  and [field lookup](../../lang/statics/src/check/projection/field.rs) recursively search named wrappers,
  products, and witness telescopes.
  Reconcile the mathematical rule with those supported routes and ambiguity checks.
- [ ] **Computation witnesses.** Compare the calculus's witness-dependent computation rules
  with the leading-prefix boundary in [L9](../references/language/src/polymorphism-and-packed-values.md)
  and [the current application checker](../../lang/statics/src/check/functions/application.rs).
  The [nested-witness probe](compiler-boundaries.md#nested-witness-diagnostic) reaches an application failure.
  Keep value-function witness routes separate;
  their implemented structural routes do not extend computation application.
- [ ] **Value matches and integer operations.** Add the value-producing match
  and integer value forms supported by [L8](../references/language/src/value-functions-and-views.md)
  and [static elimination](../references/compiler/src/elaboration-and-validation.md#static-elimination).
  The current calculus's value grammar and rules omit them.
  The earlier n-ary product repair does not establish conformance of these other judgments.

Validate revised rules against accepted and rejected source examples, then build the mathematical companion:

```sh
typst compile --root . lang/statics/type-system.typ /tmp/zydeco-type-system.pdf
```

Document construction alone does not establish conformance to the compiler.
Stronger recursive admissibility is an [unimplemented design question](../ideas/README.md#recursive-admissibility),
not a missing positivity guarantee to add to the reference.

## Duplicate accounts and scratch records

- [ ] **DESIGN and component overlap.** [DESIGN](../../DESIGN.md) still repeats detailed language,
  runtime, and tooling accounts alongside the references.
  Audit each section against its [reference owner](../references/README.md#rule-ownership),
  preserve implemented rationale there, and shorten the secondary account to orientation and links.
  Keep library recipes and component module maps in their local guides.

## Component and client accounts

- [ ] **Cajun package relationships.** The retired 2026-10-21 cleanup audit claimed
  that Cajun completions surface package relationships.
  In this checkout only document links consume the resolved `relations`:
  [document_links.rs:76-114](../../editor/cajun/src/document_links.rs) builds relationship links,
  while [completion.rs:153-180](../../editor/cajun/src/completion.rs) reads roles
  and package options from the metadata catalog.
  [C15 completion](../references/compiler/src/tooling/interactive-and-docs.md#completion) owns candidate families
  but does not assign relationship targets to a surface.
  Confirm the intended client, then implement relationship completion or document
  that document links own relationship presentation.
- [ ] **Pass explanation and verification.**
  [C1](../references/compiler/src/architecture.md#built-in-plans-and-phase-boundaries) distinguishes debug assertions
  from `--verify-passes`.
  [`SpsSelection::explain`](../../lang/stackir/src/passes.rs) prints two required root checks even for `none`,
  but the [pipeline](../../lang/stackir/src/pipeline.rs) compiles both checks out without debug assertions.
  Describe the conditions in the CLI and test `none` and a repeated pass with and without explicit verification.
  The [CLI](../../cli/src/compile.rs) also repeats [SPSLow validation](../../lang/stackir/src/low/check.rs)
  in debug builds with `--verify-passes`.
  Preserve final validation in release builds if eliminating the duplicate.
- [ ] **Stale ZASM and AMD64 references in CLI help and code comments.** Observed at `52633062` on 2026-12-18.
  [`cli/src/cli.rs`](../../cli/src/cli.rs) still advertises `--representation` for `ZASM`,
  [`lang/machine/src/closure.rs`](../../lang/machine/src/closure.rs) (`1, 4, 23`) still describes ZASM lowering
  and AMD64-only records,
  and [`lang/wasm-sps/src/emit.rs`](../../lang/wasm-sps/src/emit.rs) (`1363`) still cites ZASM lowering.
  Update those help strings and comments to match the active Cranelift (`aarch64`/`x86_64`) and Wasm backends.
