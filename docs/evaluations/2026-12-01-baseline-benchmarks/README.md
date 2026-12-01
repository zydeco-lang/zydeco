# Cross-compiler and representation baseline benchmarks

Earlier evaluations isolated individual runtime mechanisms—environment packing
in the [2026-09-08 CBPV runtime study](../2026-09-08-cbpv-runtime/README.md) and static allocation-site counts
in the [2026-09-15 typed memory study](../2026-09-15-typed-memory/README.md)—before the compiler moved
to first-order `SpsLow` and native Cranelift emission.
This 2026-12-01 study establishes an end-to-end baseline across external functional and systems compilers,
Zydeco's native and WebAssembly backends, internal representation policies, and cold per-phase compilation
latencies using the [`zydeco-bench`](../../../bench/README.md) harness (`cargo bench-zydeco`).

The recorded artifacts capture base commit `b434f5be` together with the `zydeco-bench` harness
and collector exit telemetry (`git_dirty = true` prior to commit),
executed natively (`rosetta_translated = false`) on an Apple M5 Pro (`macos` `aarch64`).
Implemented lowering and runtime contracts live
in [native Cranelift emission](../../references/compiler/src/native-emission.md),
[local representations and scalar regions](../../references/compiler/src/representation-and-scalar-regions.md),
and [shared runtime allocation and collection](../../references/compiler/src/native-runtime.md).
The measurements below characterize this revision and host rather than a general cross-language ranking.

## Workloads, contracts, and toolchains

Cross-compiler comparisons are informative only when implementations solve equivalent computational tasks
under stated numeric and memory contracts.
Each suite under `bench/suites/<tier>/<name>/` pairs a canonical Zydeco program (and,
where relevant, an internal control-flow or specialization variant) against idiomatic OCaml, Haskell,
and either Rust or C reference ceilings, checking an exact stdout oracle before and during sampling.

| Workload | `standard` arg | Oracle | Numeric contract | Zydeco sources and exercised boundary |
| --- | ---: | ---: | --- | --- |
| `tail-control/collatz-parity` | `100000` | `10753840` | `tagged-int63` | [`fix.zy`](../../../bench/suites/tail-control/collatz-parity/fix.zy), [`codata.zy`](../../../bench/suites/tail-control/collatz-parity/codata.zy): mutual tail recursion over 63-bit immediate `Int` via local `fix` labels versus codata comatching. |
| `data-gc/avl-map` | `40000` | `1282319984` | `tagged-int63` | [`main.zy`](../../../bench/suites/data-gc/avl-map/main.zy): persistent height-balanced AVL insertions, rotations, overwrites, and lookups under copying GC. |
| `control-codata/codata-streams` | `250000` | `46875500000` | `tagged-int63` | [`codata.zy`](../../../bench/suites/control-codata/codata-streams/codata.zy), [`cps.zy`](../../../bench/suites/control-codata/codata-streams/cps.zy): demand-driven `.next` pull streams versus CPS push streams on range-map-filter-fold. |
| `effects-monads/state-exn` | `150000` | `2519445600` | `tagged-int63` | [`monadic.zy`](../../../bench/suites/effects-monads/state-exn/monadic.zy), [`direct.zy`](../../../bench/suites/effects-monads/state-exn/direct.zy): `@[monadic]` relative-monad `State + Exception` pipeline versus hand-specialized CBPV. |
| `memory-functors/functor-stencil` | `1000000` | `-4540396895433220830` | `boxed-int64` | [`main.zy`](../../../bench/suites/memory-functors/functor-stencil/main.zy): static `val` functor specialization over raw `Int64` load-multiply-add-store memory kernels. |

Numeric representations follow each language's standard idiom while matching overflow
and division behavior on the benchmarked domains.
In the four `tagged-int63` suites, Zydeco `Int` and OCaml `int` carry 63-bit signed immediates in tagged machine words,
whereas GHC `Int` and Rust `i64` use unboxed 64-bit integers (`rustc` uses `Rc<Node>`
for persistent sharing in `avl-map`).
In `memory-functors/functor-stencil`, Zydeco `Int64` carries full-width 64-bit two's-complement values—boxed
as one-word opaque heap payloads at general value boundaries and unboxed inside verified `ScalarKernel` regions—paired
against C11 `uint64_t`/`int64_t` `volatile` slot updates, OCaml 64-bit little-endian byte buffer accesses,
and GHC `Ptr Int64` `peek`/`poke` loops.

[`standard.json`](standard.json) probed eight configured toolchain drivers on the Apple M5 Pro host;
six were available and executed:

| Toolchain ID | Status | Probed version and compilation flags |
| --- | --- | --- |
| `zydeco-exe` | Ready | `zydeco 0.3.0` (`cranelift`, `repr=local`, `sps=branch-join`, linked with `rustc 1.100.0 (0ef1bc386 2026-11-09)`) |
| `zydeco-wasm` | Ready | `zydeco 0.3.0` (`wasm-sps`, `repr=local`, `wasmtime 51.0.0 (32656dc48 2026-11-20)` with `-W tail-call=y`) |
| `ghc` | Ready | `The Glorious Glasgow Haskell Compilation System, version 9.14.1` (`ghc -O2 -rtsopts`) |
| `ocaml` | Ready | `ocamlopt 5.2.0+ox` (`ocamlopt -O2`) |
| `rustc` | Ready | `rustc 1.100.0 (0ef1bc386 2026-11-09)` (`--edition 2024 -C opt-level=3 -C codegen-units=1`) |
| `cc` | Ready | `Apple clang version 21.0.0 (clang-2100.4.1.1)` (`cc -O3 -std=c11`) |
| `chez` | Unavailable | Neither `chez` nor `scheme` present in `PATH` on this host |
| `koka` | Unavailable | `koka` absent in `PATH` on this host |

## Cross-compiler runtime and memory results

To keep telemetry I/O out of timed executions, `zydeco-bench` runs one untimed preflight pass per binary
to verify stdout and collect allocator statistics (`ZYDECO_BENCH_METRICS_PATH` for `zydeco-exe`,
`+RTS -t --machine-readable` for `ghc`, and a `Gc.quick_stat` exit hook for `ocaml`),
followed by 3 warmup runs and 10 timed child executions measured directly via Unix `wait4`.
Ratios (`vs zydeco-exe`) compare median wall times
against each workload's canonical `zydeco-exe` implementation (`< 1.00x` is faster).

| Workload | Implementation | Role | Toolchain | Wall med (ms) | Wall IQR (ms) | User med (ms) | vs `zydeco-exe` | Alloc (KiB) | Copied (KiB) | GCs | Code (KiB) |
| --- | --- | --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `tail-control/collatz-parity` | `zydeco-fix` | `canonical` | `zydeco-exe` | 30.355 | 0.176 | 28.720 | 1.00x | 3,906 | 0 | 61 | 234.9 |
| `tail-control/collatz-parity` | `zydeco-fix` | `canonical` | `zydeco-wasm` | 331.639 | 2.003 | 269.827 | 10.93x | - | - | - | 134.8 |
| `tail-control/collatz-parity` | `zydeco-codata` | `variant` | `zydeco-exe` | 49.900 | 0.339 | 48.129 | 1.64x | 3,906 | 0 | 61 | 235.4 |
| `tail-control/collatz-parity` | `zydeco-codata` | `variant` | `zydeco-wasm` | 484.612 | 3.568 | 390.868 | 15.96x | - | - | - | 134.9 |
| `tail-control/collatz-parity` | `ghc` | `canonical` | `ghc` | 29.413 | 2.092 | 16.107 | 0.97x | 55 | - | 1 | 4,943.5 |
| `tail-control/collatz-parity` | `ocaml` | `canonical` | `ocaml` | 22.751 | 0.347 | 20.841 | 0.75x | 2 | 0 | 0 | 598.4 |
| `tail-control/collatz-parity` | `rustc` | `reference-ceiling` | `rustc` | 10.106 | 0.331 | 8.611 | 0.33x | - | - | - | 218.4 |
| `data-gc/avl-map` | `zydeco` | `canonical` | `zydeco-exe` | 68.618 | 0.739 | 65.768 | 1.00x | 241,430 | 131,764 | 221 | 253.5 |
| `data-gc/avl-map` | `zydeco` | `canonical` | `zydeco-wasm` | 275.196 | 2.656 | 218.378 | 4.01x | - | - | - | 146.5 |
| `data-gc/avl-map` | `ghc` | `canonical` | `ghc` | 17.445 | 0.648 | 8.265 | 0.25x | 25,743 | - | 7 | 4,952.6 |
| `data-gc/avl-map` | `ocaml` | `canonical` | `ocaml` | 8.807 | 0.237 | 6.626 | 0.13x | 24,831 | 2,386 | 6 | 601.7 |
| `data-gc/avl-map` | `rustc` | `reference-ceiling` | `rustc` | 17.665 | 0.308 | 16.159 | 0.26x | - | - | - | 221.6 |
| `control-codata/codata-streams` | `zydeco-codata` | `canonical` | `zydeco-exe` | 16.212 | 0.083 | 14.780 | 1.00x | 118,164 | 318 | 1,851 | 241.1 |
| `control-codata/codata-streams` | `zydeco-codata` | `canonical` | `zydeco-wasm` | 72.838 | 1.054 | 58.307 | 4.49x | - | - | - | 136.8 |
| `control-codata/codata-streams` | `zydeco-cps` | `variant` | `zydeco-exe` | 3.320 | 0.371 | 2.167 | 0.20x | 7,812 | 0 | 122 | 234.9 |
| `control-codata/codata-streams` | `zydeco-cps` | `variant` | `zydeco-wasm` | 21.643 | 0.612 | 16.377 | 1.34x | - | - | - | 134.3 |
| `control-codata/codata-streams` | `ghc` | `canonical` | `ghc` | 17.923 | 1.493 | 3.512 | 1.11x | 31,305 | - | 8 | 4,944.8 |
| `control-codata/codata-streams` | `ocaml` | `canonical` | `ocaml` | 4.755 | 0.446 | 2.807 | 0.29x | 43,947 | 2 | 9 | 598.5 |
| `control-codata/codata-streams` | `rustc` | `reference-ceiling` | `rustc` | 1.841 | 0.261 | 0.665 | 0.11x | - | - | - | 218.5 |
| `effects-monads/state-exn` | `zydeco-monadic` | `canonical` | `zydeco-exe` | 18.693 | 0.081 | 17.294 | 1.00x | 124,386 | 228 | 1,948 | 243.9 |
| `effects-monads/state-exn` | `zydeco-monadic` | `canonical` | `zydeco-wasm` | 93.691 | 1.243 | 75.650 | 5.01x | - | - | - | 138.0 |
| `effects-monads/state-exn` | `zydeco-direct` | `hand-specialized` | `zydeco-exe` | 4.003 | 0.304 | 2.628 | 0.21x | 15,736 | 0 | 245 | 236.3 |
| `effects-monads/state-exn` | `zydeco-direct` | `hand-specialized` | `zydeco-wasm` | 19.785 | 0.543 | 14.775 | 1.06x | - | - | - | 135.1 |
| `effects-monads/state-exn` | `ghc` | `canonical` | `ghc` | 17.882 | 1.305 | 2.665 | 0.96x | 55 | - | 1 | 4,946.2 |
| `effects-monads/state-exn` | `ocaml` | `canonical` | `ocaml` | 5.650 | 0.339 | 3.609 | 0.30x | 60,437 | 1 | 12 | 600.3 |
| `effects-monads/state-exn` | `rustc` | `reference-ceiling` | `rustc` | 2.414 | 0.280 | 1.211 | 0.13x | - | - | - | 218.6 |
| `memory-functors/functor-stencil` | `zydeco` | `canonical` | `zydeco-exe` | 6.898 | 0.277 | 5.553 | 1.00x | 46,875 | 68 | 733 | 237.8 |
| `memory-functors/functor-stencil` | `zydeco` | `canonical` | `zydeco-wasm` | 45.492 | 1.032 | 35.832 | 6.60x | - | - | - | 135.1 |
| `memory-functors/functor-stencil` | `ghc` | `canonical` | `ghc` | 17.905 | 0.532 | 3.299 | 2.60x | 56 | - | 1 | 4,943.7 |
| `memory-functors/functor-stencil` | `ocaml` | `canonical` | `ocaml` | 5.504 | 0.155 | 3.942 | 0.80x | 2 | 0 | 0 | 599.0 |
| `memory-functors/functor-stencil` | `cc` | `reference-ceiling` | `cc` | 4.620 | 0.243 | 3.317 | 0.67x | - | - | - | 0.3 |

Where compile-time static specialization and local scalar kernels apply cleanly,
`zydeco-exe` already approaches optimized external native compilers: on `memory-functors/functor-stencil`,
`zydeco-exe` (`6.898 ms` wall, `5.553 ms` user) runs within `1.49x` of `-O3` C (`4.620 ms`) and `1.25x`
of `ocamlopt` (`5.504 ms`), with a `237.8 KiB` Mach-O `__text` section (dominated
by the statically linked Rust runtime archive).
Pairing wall and user CPU times also clarifies sub-20 ms GHC figures:
GHC's `4.94–4.95 MiB` RTS-linked binaries incur a `~13–15 ms` process-initialization wall-time floor
on macOS (`17.445–17.923 ms` wall versus `2.665–8.265 ms` user CPU across four suites), whereas `zydeco-exe`,
`rustc`, and `cc` incur only `~1.1–1.5 ms` of process startup.

The largest performance gaps appear in allocation-intensive recursive data structures
and unspecialized higher-order control protocols, mirrored by sharp spreads between Zydeco's own source variants.
On `data-gc/avl-map`, `zydeco-exe` (`68.618 ms`) trails `ocamlopt` (`8.807 ms`)
by `7.79x` and `ghc`/`rustc` (`17.445 ms` / `17.665 ms`) by `~3.9x`.
Within Zydeco, CPS push streams (`cps.zy`, `3.320 ms`) beat pull-codata streams (`codata.zy`,
`16.212 ms`) by `4.88x` (and beat `ocamlopt`'s pull stream at `4.755 ms`),
hand-specialized `state-exn/direct.zy` (`4.003 ms`) beats `@[monadic]` `monadic.zy` (`18.693 ms`)
by `4.67x` (and beats `ocamlopt`'s monadic pipeline at `5.650 ms`),
and `collatz-parity/fix.zy` (`30.355 ms`) beats `codata.zy` (`49.900 ms`) by `1.64x`.
Across all workloads, `zydeco-wasm` runs `4.01x–15.96x` slower than `zydeco-exe`,
reflecting Wasmtime CLI startup and `wasm-sps` linear-memory bump allocation without garbage collection.

Static `SpsLow` arena counts and native runtime stack/heap high-water marks recorded
in [`standard.json`](standard.json) locate where those costs originate:

| Zydeco implementation | `compus` | `product_cells` | `closure_packages` | `continuation_packages` | Live at exit (KiB) | Peak semispace (KiB) | `sps_storage` words (`grows`) | Peak RSS (MiB) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `collatz-parity` (`zydeco-fix`) | 47 | 1 | 6 | 2 | 3.4 | 64.0 | 1,024 (`0`) | 2.22 |
| `collatz-parity` (`zydeco-codata`) | 46 | 1 | 6 | 2 | 3.4 | 64.0 | 1,024 (`0`) | 2.22 |
| `avl-map` (`zydeco`) | 200 | 31 | 11 | 24 | 2,960.7 | 4,096.0 | 1,024 (`0`) | 17.64 |
| `codata-streams` (`zydeco-codata`) | 73 | 12 | 15 | 4 | 55.1 | 64.0 | 1,024 (`0`) | 2.22 |
| `codata-streams` (`zydeco-cps`) | 29 | 1 | 6 | 2 | 4.7 | 64.0 | 1,024 (`0`) | 2.22 |
| `state-exn` (`zydeco-monadic`) | 87 | 17 | 15 | 3 | 4.1 | 64.0 | 1,024 (`0`) | 2.22 |
| `state-exn` (`zydeco-direct`) | 40 | 2 | 6 | 2 | 58.0 | 64.0 | 1,024 (`0`) | 2.22 |
| `functor-stencil` (`zydeco`) | 43 | 5 | 9 | 1 | 43.7 | 64.0 | 1,024 (`0`) | 2.20 |

Every benchmark stays within the initial `1,024`-word (`8 KiB`) `sps_storage` control stack (`sps_grows = 0`),
and every workload except `avl-map` stays within the initial `64 KiB` Cheney semispace (`2.20–2.22 MiB` process RSS),
recycling short-lived objects through rapid minor-sized semispace flips.

## Representation policy ablation

To separate intraprocedural unboxing and scalar-region gains
from interprocedural allocation costs, [`ablation.json`](ablation.json) sweeps all four
[`RepresentationStrategy`](../../references/compiler/src/representation-and-scalar-regions.md#policy-selection)
policies—`boxed`, `direct`, `local` (the default), and `shared`—under `SpsScheme::BranchJoin`
across all eight Zydeco implementations (2 warmup runs, 7 timed samples).

| Workload (`impl`) | `boxed` (ms) | `direct` (ms) | `local` (ms) | `shared` (ms) | Alloc `boxed` / `local` (KiB) | GCs `boxed` / `local` | Code `boxed` / `local` (KiB) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `collatz-parity` (`zydeco-fix`) | 30.624 | 30.695 | 30.237 | 30.236 | 3,906 / 3,906 | 61 / 61 | 234.9 / 234.9 |
| `collatz-parity` (`zydeco-codata`) | 50.628 | 50.213 | 52.012 | 50.036 | 3,906 / 3,906 | 61 / 61 | 235.4 / 235.4 |
| `avl-map` (`zydeco`) | 70.348 | 68.440 | 69.857 | 68.278 | 241,430 / 241,430 | 221 / 221 | 253.5 / 253.5 |
| `codata-streams` (`zydeco-codata`) | 16.410 | 16.566 | 16.487 | 16.453 | 118,164 / 118,164 | 1,851 / 1,851 | 241.1 / 241.1 |
| `codata-streams` (`zydeco-cps`) | 3.506 | 3.413 | 3.574 | 3.557 | 7,812 / 7,812 | 122 / 122 | 234.9 / 234.9 |
| `state-exn` (`zydeco-monadic`) | 18.937 | 19.207 | 19.129 | 18.883 | 124,386 / 124,386 | 1,948 / 1,948 | 243.9 / 243.9 |
| `state-exn` (`zydeco-direct`) | 4.118 | 4.043 | 4.149 | 4.094 | 15,736 / 15,736 | 245 / 245 | 236.3 / 236.3 |
| `memory-functors/functor-stencil` (`zydeco`) | 34.562 | 7.226 | 7.148 | 6.851 | 328,125 / 46,875 | 5,138 / 733 | 239.6 / 237.8 |

Enabling [`ScalarPlans`](../../references/compiler/src/native-runtime.md#raw-memory-kernels) (`direct`, `local`,
and `shared`) transforms `memory-functors/functor-stencil`: heap allocation drops `7.0x`
from `336,000,544` bytes (`328,125 KiB`, `5,138` collections) under `boxed` to `48,000,544` bytes (`46,875 KiB`,
`733` collections), shrinking `.text` by `1.8 KiB` and speeding up execution by `4.8x–5.0x` (`34.562 ms` down
to `7.226 ms` / `7.148 ms` / `6.851 ms`).

Across the other seven implementations, all four policies record identical `allocated_bytes`,
identical GC counts, `eliminated_cells = 0`, `unboxed_vars = 0`, byte-sized identical `.text` sections,
and wall times within `0.97x–1.01x` sampling noise.
High-SPS normalization has already reduced immediate product projections and single-use closures
before `SpsLow` is constructed; every remaining product, constructor, closure package, and continuation environment
in these suites crosses a block jump, codata tag dispatch, or continuation stack frame, where intraprocedural
[`LocalUnboxing`](../../references/compiler/src/representation-and-scalar-regions.md#product-layout-and-local-unboxing)
must treat the value as escaping.

## Compiler phase latency breakdown

[`compiler-phases.txt`](compiler-phases.txt) profiles 10 cold in-process compilations per source file,
creating a fresh `CommandCompiler` each iteration to time front-end checking (`check`: parsing, resolution,
type checking, static specialization, and readiness) separately from SPS lowering (`SPS_LOW`: IR lowering,
normalization, localization, closure conversion, and verification) and native Cranelift object generation (`CLIF`).

| Source | Executable | `check` med (ms) | `check` IQR (ms) | `SPS_LOW` med (ms) | `CLIF` med (ms) | `check` share | `compus` | `.o` size (KiB) |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `lib/std/std.zy` | no | 704.131 | 23.142 | - | - | - | - | - |
| `lib/tests/oopsla/core.zydeco` | no | 13.891 | 0.407 | - | - | - | - | - |
| `lib/tests/monadic/shadow.zy` | no | 10.976 | 2.302 | - | - | - | - | - |
| `lib/tests/delimcc/try-catch.zy` | yes | 14.474 | 0.191 | 0.191 | 1.309 | 90.6% | 43 | 6.5 |
| `lib/tests/demos/avl-hash.zy` | yes | 765.224 | 40.400 | 1.746 | 19.919 | 97.2% | 521 | 127.0 |

## Architectural findings and optimization opportunities

Across the runtime benchmarks, one structural pattern accounts for most of Zydeco's gap relative to `ocamlopt`,
`ghc`, and `rustc`: values, helper functions, and return frames whose dynamic lifetimes are strictly lexical
or stack-disciplined are materialized as general heap blocks because `SpsLow` closure conversion
and intraprocedural `LocalUnboxing` treat every cross-block jump and continuation residual as an unrestricted escape.
Inspecting the emitted `SpsLow` (`zydeco build <path> -t zir`) alongside the runtime telemetry separates
five concrete findings below, distinguishing measured and IR evidence from inferred optimization impact.

### Heap-allocated continuation environments on non-tail calls

- **Evidence**: Under [C9 closure conversion](../../references/compiler/src/closure-conversion.md)
  and [C11 native emission](../../references/compiler/src/native-emission.md#activation-lifetime),
  every non-tail `Ret` call and `branch-join` merge constructs `pack-continuation(code, arg(env_tuple) :: •)`.
  While `code` and the single tuple pointer push onto `sps_storage` (`1,024` words, `0` grows across all suites),
  the captured environment tuple allocates a scanned block on `CheneyHeap` (`16` bytes
  of size/kind runtime metadata in the block header plus `8` bytes per captured word).
  This accounts for exact byte totals in `SpsLow`:
  - In `collatz-parity` (`fix.zy` and `codata.zy`),
    `sum_range` allocates one 3-word tuple `(i, limit, total)` (`40` bytes) per outer call:
    `100,000 * 40 + 192 = 4,000,192` bytes (`61` GCs, `0` bytes copied).
  - In `codata-streams/cps.zy`, the fused loop's `int/eq` branch join allocates one 2-word tuple `(cur, n)` (`32` bytes)
    per iteration: `250,000 * 32 + 192 = 8,000,192` bytes (`122` GCs, `0` bytes copied).
  - In `state-exn/direct.zy`, `run_loop` allocates `48` bytes for `(i, limit, state, acc)` on each
    of `150,000` iterations (`7.20 MB` of its `16.11 MB` total, with the remaining `8.91 MB`
    from `+Err`/`+Ok` return values).
  - In `avl-map/main.zy` (`24` static `ContinuationPackage` sites), recursive `insert` frames plus non-tail helper calls
    in `mk_node`, `rot_left`, `rot_right`, `balance`, and `query_loop` allocate `40–88`-byte continuation tuples
    at every tree level, driving `247,224,528` allocated bytes (`241,430 KiB`)—`9.4x–9.7x` more
    than `ghc` (`25,743 KiB`) and `ocaml` (`24,831 KiB`).
- **Inference**: Standard `Ret` continuations in `SpsLow` obey a strict LIFO stack discipline matching `sps_storage`.
  Pushing captured continuation words directly onto `sps_storage` beneath the continuation code word
  (where the `sps_base..sps_sp` slice is already scanned as a root range
  during collection; see [native environments](../../proposals/native-frames.md)
  and [escape and representation](../../proposals/escape-unboxing.md)) would eliminate `100%`
  of heap allocation and GC pauses in `collatz-parity` and `codata-streams/cps.zy`,
  and remove the ephemeral frame-allocation multiplier in `avl-map`.

### Multi-use helper closures, localization scope, and monadic codata dispatch

- **Evidence**:
  [Normalization](../../references/compiler/src/sps/normalization-and-demand.md#sharing-and-discardability)
  inlines variable-bound closures only when they have a single syntactic occurrence,
  and [`localize`](../../references/compiler/src/sps/normalization-and-demand.md#second-class-procedures) converts
  shared closures into package-free procedures (`letproc`) only when no call lies inside a closure or `fix` body.
  Two suites expose the resulting penalty in `SpsLow`:
  - In `avl-map/main.zy`, non-recursive helpers `height` (8 call sites, projecting one constructor field),
    `mk_node` (9 call sites), `rot_right`, `rot_left`, and `balance` are shared and called inside closure
    and `fix` bodies (`insert` nested under CLI `args/at` and `parse_int` callbacks).
    None inline or localize. Instead, `SpsLow` forms a **helper capture cascade**:
    `mk_node` captures `(height)`, rotations capture `(mk_node)`, `balance` captures all four helper closures,
    and `build_loop`/`insert` thread `(mk_node, balance)` through every closed-label jump.
    Inside `balance`, calling two-line `height l` and `height r` forces `ContinuationPackage` tuples of `8`
    and `9` words (`80` and `88` bytes) to preserve those four static helper pointers alongside `(l, k, v, r)`
    across each field read.
  - In `state-exn/monadic.zy`, the `@[monadic]` meta annotation elaborates the five-step `do` block
    into four `.bind` calls and one `.return` call on `state_exn_monad`.
    Because `state_exn_monad` has five occurrences inside `run_loop` (`fix`) and nested monadic continuation lambdas,
    `SpsLow` retains dynamic codata dispatch (`open-closure` + `tag(.bind)` + `cocase`)
    and allocates step/continuation closures, environment tuples, 24-byte `.bind` continuation cells,
    and intermediate `+Ok` pairs every iteration.
    `zydeco-monadic` runs in `18.693 ms` and allocates `127,372,128` bytes (`124,386 KiB`,
    `1,948` GCs)—`4.67x` slower and `7.9x` more allocation-heavy than `direct.zy` (`4.003 ms`, `15,736 KiB`,
    `245` GCs), where single-use `direct_step` inlines directly into `run_loop`.
    Under `-O2`, `ghc` specializes its `Monad StateExn` instance and unboxes the state carrier (`55 KiB` allocated).
- **Inference**: Size-bounded multi-use inlining of small known closures
  and known comatches (eliminating trivial helpers like `height` and known monad dictionaries like `state_exn_monad`),
  paired with lifting top-level or non-capturing helpers across closure/`fix` boundaries into direct `Case` entries
  or extended procedures ([join-point optimization](../../proposals/join-point-optimization.md),
  [procedure environment sharing](../../proposals/procedure-environments.md)),
  would collapse `state-exn/monadic.zy` to the `direct.zy` loop and strip the helper-capture cascade from `avl-map`.

### Cross-function tail calls and codata tag traffic versus intra-function SSA loops

- **Evidence**: In `zydeco-cranelift`, `LabelKind::Local` compiles to an intra-function Cranelift `jump`
  that peels up to `8` leading `LetArg` parameters into virtual SSA registers,
  whereas `LabelKind::Closed` (required whenever a continuation block jumps to the label)
  and `OpenContinuation` emit cross-function `CallConv::Tail` `return_call` / `return_call_indirect`
  transitions passing words through `sps_storage` memory:
  - In `collatz-parity`, `fix.zy` (`30.355 ms`) lowers `step`, `on_even`,
    and `on_odd` as `LabelKind::Local` blocks with `(x, acc)` peeled into SSA registers,
    crossing `sps_storage` and `CallConv::Tail` only once per outer `sum_range` iteration (`100,000` times).
    In `codata.zy` (`49.900 ms`, `1.64x` slower on native and `484.612 ms` versus `331.639 ms` on Wasm
    despite identical `4,000,192`-byte heap telemetry), `stepper` is
    also a local `rec label`, but its body starts with `cocase • | .dispatch -> ... | .even_branch -> ... |
    .odd_branch -> ...` rather than `LetArg`. That leading `CoCase` prevents argument peeling (`peeled = 0`): on
    every inner Collatz transition (`>21.5 million` jumps across `10,753,840` parity steps), generated code runs
    `ensure_sps_space(3)`, stores `acc`, `x`, and the destructor tag to `sps_storage`, jumps to `stepper`, pops
    and switches on the tag, and pops both arguments back from `sps_storage`.
  - In `codata-streams`, pull-based `codata.zy` (`16.212 ms`, `118,164 KiB`,
    `1,851` GCs) rebuilds self-referential `__fix_code__` packages (`32` bytes), allocates `+Yield` cells,
    pairs, and next-step thunks, and dispatches `.next` across closures (`121,000,528` bytes total).
    Push-based `cps.zy` (`3.320 ms`, `4.88x` faster) fuses the entire pipeline at compile time
    into one loop (`loop[#148]`), yet its `branch-join` continuation block forces `loop[#148]`
    to be `LabelKind::Closed`, incurring an indirect continuation return and cross-function `return_call`
    on every element rather than staying inside one SSA loop like `rustc` (`1.841 ms`).
- **Inference**: Contifying local branch-join and single-return continuations into intra-function
  `LabelKind::Local` SSA join blocks ([join-point optimization](../../proposals/join-point-optimization.md),
  [escape and representation](../../proposals/escape-unboxing.md)), and splitting
  or peeling known local `cocase` labels by observation tag so per-method parameters stay in SSA registers,
  would remove `sps_storage` memory round-trips and cross-function tail-call overhead on tight loops and state machines.
  Deforesting recursive pull-codata pipelines (`codata-streams/codata.zy`) would additionally require
  higher-level stream fusion or worker-wrapper transformation.

### Residual Int64 boxing boundaries and single-generation Cheney collection

- **Evidence**: Telemetry isolates two distinct memory-layer costs:
  1. In `functor-stencil/main.zy`, static `val` application completely erases `make_affine_kernel`,
     and `run_iters` lowers to an intra-function `LabelKind::Local` loop.
     Under `local` (`6.898 ms`), `ScalarPlans` forms two `ScalarKernel`s (`load -> mul -> add -> add -> store`),
     eliminating `12` of the `14` opaque 24-byte `Int64` boxes per iteration (`288` bytes/iteration saved relative
     to `boxed`).
     The remaining `48,000,544` bytes (`46,875 KiB`, `733` GCs) come from `peer1` and `peer0`:
     in source they are loaded in `run_iters` and passed as `Int64` arguments into `step0`/`step1`,
     leaving two consecutive `load Integer(Int64)` operations before each `store` in `SpsLow`.
     Because [`ScalarKernel`](../../references/compiler/src/native-runtime.md#raw-memory-kernels) encloses
     at most one load and one store and ordinary `DefId` bindings carry `Int64` as boxed `Value(Int64)` pointers,
     the outer `peer1` and `peer0` loads allocate two 24-byte opaque boxes per iteration (`48,000,000` bytes
     over `1,000,000` iterations) that the immediately adjacent kernels unbox.
  2. In `avl-map/main.zy`, `CheneyHeap` holds a `~3.03 MiB` live tree (`live_bytes = 3,031,712`,
     `peak_heap_bytes = 4,194,304`) while `241.4 MiB` of short-lived continuation tuples
     and path nodes churn through the single semispace.
     Because every Cheney collection traces and copies the entire live graph,
     `zydeco-exe` copies `134,927,104` bytes (`131,764 KiB`, `54.6%` of total allocated bytes) across `221` collections,
     whereas `ocamlopt`'s generational collector promotes `2,443,440` bytes (`2,386 KiB`) across `6` collections.
- **Inference**: Extending scalar regions across multi-load straight-line blocks
  and local SSA parameters ([compiling memory abstractions](../../proposals/memory-compilation.md),
  [escape and representation](../../proposals/escape-unboxing.md)) would eliminate the remaining `48 MB`
  of `Int64` boxes and `733` collections in `functor-stencil`,
  narrowing the remaining `6.898 ms` versus `4.620 ms` C gap.
  On workloads with multi-megabyte retained heaps (`avl-map`),
  eliminating ephemeral continuation/helper allocations will cut collection frequency immediately,
  while adding a nursery generation to `zydeco-host` would avoid repeatedly copying tenured structures.

### Front-end checking dominance on standard-library imports

- **Evidence**: In [`compiler-phases.txt`](compiler-phases.txt), cold compilation
  of `lib/tests/demos/avl-hash.zy` spends `765.224 ms` in `check` versus `1.746 ms` in `SPS_LOW` (`521` `compus`)
  and `19.919 ms` in `CLIF` (`127.0 KiB` `.o`)—a **`97.2%`** front-end share (`765.224 / 786.889 ms`).
  Checking `lib/std/std.zy` alone takes `704.131 ms` (`92.0%` of `avl-hash.zy`'s check time).
  Sources that omit the full `std.zy` umbrella check in `10.976–14.474 ms` (`try-catch.zy`: `14.474 ms` `check`,
  `0.191 ms` `SPS_LOW`, `1.309 ms` `CLIF`), and the benchmark suites—importing only `lib/std/builtin.zy`
  and `lib/std/primitive/package.zy`—compile and link native executables in `106.4–118.5 ms`
  after the initial runtime-archive warm build (`327.1 ms`).
- **Inference**: SPS lowering and Cranelift emission contribute under `3%`
  of compile latency on `std`-importing programs.
  Caching checked module interfaces, persisting Salsa query state across CLI runs, or consuming `std`
  through precompiled [native units](../../references/compiler/src/native-emission.md#native-unit-artifacts)
  targets the `~704 ms` bottleneck directly.

## Evidence, scope limits, and reproduction

The study directory retains three primary artifacts:

- [`standard.json`](standard.json): `standard`-scale cross-compiler timings, `wait4` user/wall/RSS distributions,
  Mach-O/Wasm code-section sizes, `SpsLow` static node counts, source SHA3-256 hashes, and GC/stack telemetry.
- [`ablation.json`](ablation.json): `standard`-scale `boxed`, `direct`, `local`,
  and `shared` sweep on `zydeco-exe` under `SpsScheme::BranchJoin`.
- [`compiler-phases.txt`](compiler-phases.txt): 10-iteration cold in-process `check`,
  `SPS_LOW`, and `CLIF` latency summary on the default compiler-profile corpus.

Several boundaries scope these results:

- All runs execute on one Apple M5 Pro (`aarch64-apple-darwin`) at `standard` scale
  against revision `b434f5be` plus the `zydeco-bench` and telemetry additions;
  physical `x86_64` targets and `large`-scale asymptotic shifts are not measured here.
- Timed samples measure whole child processes via `wait4`, including OS `exec`
  and runtime initialization (notably GHC's `~13–15 ms` RTS startup floor and Wasmtime's CLI startup on `zydeco-wasm`).
- Exit collector telemetry covers `zydeco-exe`, `ghc`, and `ocaml`; `rustc`, `cc`,
  and `zydeco-wasm` report timing and binary metrics only (`wasm-sps` does not yet collect linear memory),
  and GHC `9.14.1` machine stats omit `copied_bytes` under the current parser key.
- `chez` and `koka` toolchains were not installed on this host.

Reproduce the artifacts and `SpsLow` inspections from the repository root:

```sh
cargo bench-zydeco toolchains
cargo bench-zydeco run --scale standard --warmup 3 --samples 10 \
  --save docs/evaluations/2026-12-01-baseline-benchmarks/standard.json
cargo bench-zydeco ablate --scale standard --representations boxed,direct,local,shared \
  --warmup 2 --samples 7 --save docs/evaluations/2026-12-01-baseline-benchmarks/ablation.json
cargo bench-zydeco compiler --iterations 10 \
  > docs/evaluations/2026-12-01-baseline-benchmarks/compiler-phases.txt

cargo run --offline --quiet --bin zydeco -- build bench/suites/data-gc/avl-map/main.zy -t zir
cargo run --offline --quiet --bin zydeco -- build bench/suites/effects-monads/state-exn/monadic.zy -t zir
cargo run --offline --quiet --bin zydeco -- build bench/suites/effects-monads/state-exn/direct.zy -t zir
cargo run --offline --quiet --bin zydeco -- build bench/suites/tail-control/collatz-parity/fix.zy -t zir
cargo run --offline --quiet --bin zydeco -- build bench/suites/tail-control/collatz-parity/codata.zy -t zir
cargo run --offline --quiet --bin zydeco -- build bench/suites/control-codata/codata-streams/codata.zy -t zir
cargo run --offline --quiet --bin zydeco -- build bench/suites/control-codata/codata-streams/cps.zy -t zir
```
