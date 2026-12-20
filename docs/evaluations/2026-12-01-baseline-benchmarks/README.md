# Cross-compiler and representation baseline benchmarks

The first [benchmark suite](../../../bench/README.md) exposed two distinct costs.
Collatz implementations allocated the same number of bytes but differed in time.
The pull stream allocated 15.1× as many bytes as its CPS counterpart.
The monadic effect loop allocated 7.9× as many as the hand-specialized version.
The [December 16 follow-up](../2026-12-16-native-performance/README.md) measured the subsequent compiler
and runtime changes.

## Workloads, contracts, and toolchains

On 2026-12-01, five workloads checked exact stdout on Apple M5 Pro, macOS arm64.
Four used tagged 63-bit `Int`. The stencil used full-width `Int64`.
Comparisons used Rust 1.100.0, Clang 21, OCaml 5.2, GHC 9.14.1 and Wasmtime 51.0.0 with tail calls.
Integer widths and startup costs differed across toolchains.

## Cross-compiler runtime and memory results

Native Zydeco medians include process startup (`standard`, branch joins, `local`, three warmups, ten samples).
The harness collected allocation and GC telemetry separately.
Each pair follows the implementation order shown.

| Workload | Wall time (ms) | Allocated bytes |
| --- | ---: | ---: |
| Collatz, `fix` / codata | 30.355 / 49.900 | 4,000,192 / 4,000,192 |
| Persistent AVL map | 68.618 | 247,224,528 |
| Stream, pull / CPS | 16.212 / 3.320 | 121,000,528 / 8,000,192 |
| State and exceptions, monadic / direct | 18.693 / 4.003 | 127,372,128 / 16,114,496 |
| Functor stencil | 6.898 | 48,000,544 |

For scale, the C stencil took 4.620 ms and the OCaml AVL map 8.807 ms.
Wasmtime timings also included module loading and compilation.
The [original data](#evidence-scope-limits-and-reproduction) cover 31 implementation and toolchain pairs.

## Representation policy ablation

Across eight native implementations, the stencil was the only one where the four policies changed allocation.
`boxed` allocated 336,000,544 bytes.
`direct`, `local` and `shared` each allocated 48,000,544 bytes, cutting median time from 34.56 ms to 6.85–7.23 ms.
The policy sweep used two warmups and seven samples per case.

## Compiler phase latency breakdown

In ten fresh compiler sessions, median checking for `avl-hash` took 765.224 ms,
versus 1.746 ms for SPS lowering and 19.919 ms for Cranelift.
Checking the standard library alone took 704.131 ms.

## Architectural findings and optimization opportunities

### Heap-allocated continuation environments on non-tail calls

In Collatz, 100,000 three-field capture tuples at 40 bytes each explained all but 192 allocated bytes.
The [shared call layout](../../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout)
now lets eligible fields travel on the control stack.

### Multi-use helper closures, localization scope, and monadic codata dispatch

The AVL code built closures for shared helpers, and the effect loop repeatedly constructed intermediate values.
[Localization and specialization](../../references/compiler/src/sps/normalization-and-demand.md#second-class-procedures)
now address some of these patterns.
Timing alone cannot assign a cost to either rewrite.

### Cross-function tail calls and codata tag traffic versus intra-function SSA loops

The codata Collatz loop dispatched tags across case boundaries while `fix` used local branches.
Both triggered 61 collections and copied zero bytes.
Compare emitted transfers before attributing the timing gap to dispatch.

### Residual Int64 boxing boundaries and single-generation Cheney collection

The stencil still boxed intermediate scalars outside its kernel.
AVL copied 134,927,104 bytes during collection.
These measurements predate [raw scalar promotion](../../references/compiler/src/native-emission.md#activation-lifetime)
and the [generational collector](../../references/compiler/src/native-runtime.md#managed-allocation).

### Front-end checking dominance on standard-library imports

Measure repeated checks and provider edits
in a [shared session](../../references/compiler/src/sessions-and-queries.md#query-and-checker-ownership) separately.
Cold timings alone cannot predict the benefit of a persistent cache.

## Evidence, scope limits, and reproduction

The samples record `b434f5be` with uncommitted harness and telemetry changes.
The next commit, `e0d60f4d`, contains the harness and matches all 23 workload source hashes.
From the repository root, inspect the full report and locate `standard.json`, `ablation.json` and `compiler-phases.txt`.

```sh
git show 51d03fd79934:docs/evaluations/2026-12-01-baseline-benchmarks/README.md
git ls-tree --name-only 51d03fd79934:docs/evaluations/2026-12-01-baseline-benchmarks
```

For a comparable run, use a checkout of `e0d60f4d` with the toolchains above and the `wasm32-wasip1` target.

```sh
cargo build --locked --release --bin zydeco
cargo bench-zydeco run --scale standard --warmup 3 --samples 10
cargo bench-zydeco ablate --scale standard --representations boxed,direct,local,shared --warmup 2 --samples 7
cargo bench-zydeco compiler --iterations 10
```
