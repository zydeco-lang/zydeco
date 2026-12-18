# Tooling boundary discrepancies

The installed-binary paths were checked at `815a10bc`.
Later entries give their own reproduction conditions.
Each entry names its governing reference, the observed code path, and a bounded repair.
The [reference ownership map](../references/README.md#rule-ownership) identifies the relevant chapters.

## Installed binaries and the build checkout

[C3 source loading](../references/compiler/src/sessions-and-queries.md#source-loading-and-package-selection) owns the
default prelude loader, and [C15 interactive tooling](../references/compiler/src/tooling.md) owns the REPL surfaces.
The [prelude loader](../../lang/session/src/source/prelude.rs) computes the standard-library root
from `env!("CARGO_MANIFEST_DIR")` at `prelude.rs:13`, so a CLI installed
with `cargo install --path cli` resolves `lib/std` against the checkout that compiled it.
The [TUI test fixtures](../../tui/src/engine.rs) still point at checkout-relative paths
at `engine.rs:371` and `engine.rs:544`.
The [bundled fallback](../../lang/session/src/source/prelude.rs)
at `prelude.rs:58-70` covers only the opted-out closed bootstrap files and deliberately excludes `builtin.zy`,
as the assertion at `prelude.rs:84` records, so a missing checkout leaves provider packages unresolved.

Repair options: resolve the standard library through an installed data directory or configuration,
or embed the complete standard library, including provider packages, in the binary.
Keep checkout-relative resolution working for development.

- [ ] Choose the installed-layout source: a data directory or configuration, or a complete embedded standard library.
- [ ] Route the prelude root and any affected test fixtures through the chosen resolution, retaining checkout behavior.

## Completion across package contexts

[Package resolution](../references/language/src/sources/packages.md#copy-resolve-merge-analyze) distinguishes copies
with different resolved dependencies.
[Completion](../references/compiler/src/tooling/interactive-and-docs.md#completion) must preserve this distinction
when using classifier evidence to filter candidates.

On 2026-12-18, a variation
of the [shared-source test](../../lang/session/src/source/package/tests.rs) exposed an order-dependent result.
Put `let value = @(import(data)) in value` in `copy.zy` and place the cursor immediately
after the final `_` in this root.

```zydeco
let ((_, left), (_, right)) = (
  @[package(library, name(a))] (@[package(library, name(data))] 41, @(import("copy.zy"))),
  @[package(library, name(b))] (@[package(library, name(data))] "text", @(import("copy.zy")))
) in (_ : Int)
```

Strict checking accepts only `left` for `Int` and only `right` for `String`.
Among these two names, completion offered both for `Int` and neither for `String`.
Reversing the packages and their corresponding binders reversed the error.
Using two files with identical contents produced the correct candidates in all four cases.

[Completion](../../lang/session/src/source/query/completion.rs) deduplicates by physical path and declaration site.
[Strict unit selection](../../lang/session/src/source/unit.rs) includes the resolved dependencies.

- [ ] Use the graph's merged source identity when selecting completion dependencies.
  Keep the recovered root private.
  Test both annotations, both orders, and the two-file control against insertion followed by strict checking.

## Target-specific benchmark counts

[Policy selection](../references/compiler/src/representation-and-scalar-regions.md#policy-selection)
gives Wasm two scalar boxing modes.
The [benchmark driver](../../bench/src/lib.rs) labels Wasm runs with all four native policies.
[`count_sps_low`](../../bench/src/toolchain/zydeco.rs) applies native `LocalUnboxing`
to both targets during the compile timer.
[Cranelift](../../lang/cranelift/src/plan.rs) repeats the analysis for emission.
[Wasm](../../lang/wasm-sps/src/emit.rs) never consumes those decisions.

Reproduced on macOS arm64 on 2026-12-18 with Wasmtime 51.0.1 and the following smoke run.

```sh
cargo run --locked --bin zydeco-bench -- ablate --scale smoke --workload data-gc/avl-map \
  --sps-fragments br --representations boxed,direct,local,shared --include-wasm \
  --warmup 0 --samples 1 --save target/avl-ablation.json
```

All eight runs produced the expected `5459`.
In policy order, the Wasm records reported `eliminated_cells` of `0, 9, 9, 9` and `product_cells` of `9, 0, 0, 0`.
Separate `zydeco build --target wasm-sps` runs on [the same source](../../bench/suites/data-gc/avl-map/main.zy)
with each `--representation` produced byte-identical binaries.
This workload demonstrates the misleading counts.
Other workloads can distinguish `Keep` from `Eliminate`.

- [ ] Report emitted decisions by target, distinguish unmeasured fields from zero,
  and identify equivalent Wasm settings in comparisons.
  Test the AVL case and a scalar chain that actually changes under `Keep`.
- [ ] Move statistics out of compilation timing or reuse the emitter’s plan.
  Align the [representation example](../../cli/examples/representations.rs) with the native definition
  of eliminated cells, including flattened continuation tuples and inlined constructor payloads
  without counting unit values as cells.
