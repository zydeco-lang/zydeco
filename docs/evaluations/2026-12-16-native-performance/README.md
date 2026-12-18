# Native performance optimization study

The [2026-12-01 baseline benchmark study](../2026-12-01-baseline-benchmarks/README.md) measured Zydeco's first-order
`SpsLow` and Cranelift backend against external compilers and exposed four compounding costs on native executables:
full-heap semispace copying during short-lived allocation churn, two-block heap layouts for multi-field constructors
and continuation captures, unspecialized pull-`codata` streams and uncontified branch/loop continuations,
and repeated boxing or tagging of loop-carried scalars inside Cranelift blocks.
This 2026-12-16 study evaluates the combined compiler and runtime changes addressing all four layers
across nine cross-compiler workloads—the five unmodified suites
from the earlier study plus four new suites isolating compositional `codata` pipelines,
retained-heap stream queries, persistent map churn, and checked `lib/std/memory` typed-array views.

All measurements were collected natively (`rosetta_translated = false`)
on an Apple Silicon host (`macos` `aarch64`) using `cargo bench-zydeco` (`warmup = 1`, `samples = 7`,
Unix `wait4` wall and user timings, and `ZYDECO_BENCH_METRICS_PATH` exit telemetry).
The baseline artifacts ([`baseline-large.json`](baseline-large.json)) were built from a clean detached worktree
of commit `34afb763` containing only the four added benchmark directories and zero compiler or runtime modifications;
the candidate artifacts ([`optimized-large.json`](optimized-large.json)) were built
from the optimized tree on the same host.
Canonical contracts for the implemented passes and runtime mechanisms live
in [architecture](../../references/compiler/src/architecture.md),
[normalization and demand](../../references/compiler/src/sps/normalization-and-demand.md),
[local representations and scalar regions](../../references/compiler/src/representation-and-scalar-regions.md),
[native Cranelift emission](../../references/compiler/src/native-emission.md),
and [shared runtime allocation and collection](../../references/compiler/src/native-runtime.md).

## Optimization layers evaluated

Four coordinated layers were added across `zydeco-host`, `zydeco-machine`, `zydeco-stackir`,
`zydeco-cranelift`, and `zydeco-runtime`:

1. **Generational nursery GC (`GenerationalHeap`)**: replaces single-generation `CheneyHeap`
   in the native Cranelift runtime with a 256 KiB nursery, a growing tenured space (starting
   at 512 KiB with 4x growth headroom), and a 64 KiB direct-tenuring threshold in the Rust allocator.
   Because `Scanned` heap blocks are immutable after initialization,
   minor collections promote nursery survivors into tenured space with zero write barriers.
   The measured revision used `BlockStartIndex` for interior pointers.
   The [current collector](../../references/compiler/src/native-runtime.md#managed-allocation) requires payload bases.
2. **Flattened continuations and single-block inline-tuple constructors**: keeps zero-capture
   and multi-capture continuation environments directly on `sps_storage` without allocating a heap capture product,
   and packs non-escaping multi-field constructor payloads into a single `Scanned` heap cell marked
   with `RuntimeWord::HEAP_CTOR_INLINE_BIT`.
3. **Six-pass High-SPS pipeline (`normalize`, `localize`, `specialize`, `contify`, `normalize`, `localize`) and exact exit-`Kont` label placement**:
   adds `Specializer` (forwarding unwrap/hoist plus coinductive stream/call-pattern specialization up to 24 stages and
   16 parameters), branch-guarded join contraction during localization, and `Contifier` for Case-of-Join factoring and
   tail-recursive procedures with plain or `CoCase` prefixes and nested helpers. It also adds CPS combinator inlining
   (`MAX_CPS_INLINE_COST = 44`), straight-line prefix commutation, constructor alias payload recovery, and `non_tail`
   call tracking in `low::convert::procedures` so cold exit continuations do not demote enclosing tail-recursive loops
   to `Closed`.
4. **Cranelift tight-loop lowering**: extends `ScalarKernel` to multi-load regions (`MAX_KERNEL_LOADS = 8`),
   peels local `CoCase` arms into Cranelift SSA blocks (`MAX_PEELED_LABEL_ARGS = 16`),
   promotes both `OpaqueBox` (`Int64`, `UInt64`, `Float64`) and `Immediate` (`Int`,
   `UInt`, `Int8..32`, `UInt8..32`, `Float32`) scalars into raw SSA registers
   via intra-case `RawScalarPlan` (decoding protocol-typed preheader inputs once and excluding promoted definitions
   from GC root spills), lowers `AddrOffset` displacements directly in raw `Int`,
   elides redundant narrowing on `Int`/`UInt` decodes and overflow-free `Mod`/positive-`Div`,
   and uses shifts and masks for power-of-two divisors and `smulhi` for other positive signed divisors above one.

## Large-scale runtime and allocation comparison

At `large` scale across all 12 `zydeco-exe` benchmark implementations,
the optimized compiler delivers a **6.22x geometric-mean wall-time speedup** (**7.19x user-CPU speedup**)
over unmodified `34afb763`, peaking at **44.82x wall / 49.46x user** on `control-codata/retained-stream-query`
and **36.64x wall / 39.60x user** on `control-codata/codata-pipeline`.
Heap allocation drops to zero in the hot loop on seven of the nine suites, reducing total allocated bytes
by up to **21,093,762x** (`4.05 GB -> 192 B` on `codata-pipeline`).

| Workload | Implementation | `34afb763` wall (ms) | Opt wall (ms) | Wall speedup | User speedup | Ref (`rustc`/`cc`) (ms) | `34afb763` alloc | Opt alloc | GCs (`base -> opt`) |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `control-codata/retained-stream-query` | `zydeco-codata` | 1,263.128 | 28.181 | **44.82x** | **49.46x** | 23.735 (`rustc`) | 3,992.3 MiB | 10.5 MiB | `252 -> 42` |
| `control-codata/codata-pipeline` | `zydeco-codata` | 499.361 | 13.630 | **36.64x** | **39.60x** | 7.208 (`rustc`) | 3,862.4 MiB | 192 B | `62,065 -> 0` |
| `control-codata/codata-streams` | `zydeco-codata` | 44.708 | 2.410 | **18.55x** | **30.34x** | 1.620 (`rustc`) | 389.1 MiB | 192 B | `6,232 -> 0` |
| `control-codata/codata-streams` | `zydeco-cps` | 10.804 | 2.510 | **4.30x** | **5.94x** | 1.620 (`rustc`) | 45.8 MiB | 192 B | `732 -> 0` |
| `memory-functors/typed-array-view` | `zydeco` | 61.842 | 4.318 | **14.32x** | **18.83x** | 3.426 (`cc`) | 492.1 MiB | 1,896 B | `7,894 -> 0` |
| `data-gc/avl-map` | `zydeco` | 259.810 | 69.498 | **3.74x** | **4.04x** | 78.160 (`rustc`) | 965.6 MiB | 162.0 MiB | `478 -> 648` |
| `data-gc/persistent-map-churn` | `zydeco` | 1,669.307 | 484.703 | **3.44x** | **3.57x** | 419.549 (`rustc`) | 2,566.1 MiB | 413.0 MiB | `296 -> 1,651` |
| `tail-control/collatz-parity` | `zydeco-codata` | 277.103 | 81.059 | **3.42x** | **3.45x** | 46.282 (`rustc`) | 19.1 MiB | 192 B | `305 -> 0` |
| `tail-control/collatz-parity` | `zydeco-fix` | 166.850 | 81.046 | **2.06x** | **2.07x** | 46.282 (`rustc`) | 19.1 MiB | 192 B | `305 -> 0` |
| `memory-functors/functor-stencil` | `zydeco` | 48.597 | 17.219 | **2.82x** | **2.95x** | 29.590 (`cc`) | 457.8 MiB | 424 B | `7,336 -> 0` |
| `effects-monads/state-exn` | `zydeco-direct` | 15.340 | 5.817 | **2.64x** | **3.10x** | 5.405 (`rustc`) | 102.5 MiB | 192 B | `1,639 -> 0` |
| `effects-monads/state-exn` | `zydeco-monadic` | 15.248 | 5.804 | **2.63x** | **3.06x** | 5.405 (`rustc`) | 102.5 MiB | 192 B | `1,639 -> 0` |

Per-tier geometric-mean wall-time ratios (`candidate / canonical zydeco-exe`,
where `> 1.00x` means `zydeco-exe` is faster than the reference compiler)
at `large` scale show `zydeco-exe` beating `cc -O3` on `memory-functors` (**1.168x**),
matching `rustc -O3` on `data-gc` (**0.987x**, beating `rustc` by 12% on `avl-map`) and `effects-monads` (**0.931x**),
and running within 1.5x–1.75x of `rustc -O3` on `control-codata` (**0.669x**) and `tail-control` (**0.571x**).

## Standard-scale summary

At `standard` scale (`warmup = 1`, `samples = 7`),
the 12 `zydeco-exe` implementations achieve a **3.82x geometric-mean wall-time speedup** (**5.12x user-CPU speedup**),
where shorter workloads approach the ~1.1 ms macOS child-process startup floor:

| Workload | Implementation | `34afb763` wall (ms) | Opt wall (ms) | Wall speedup | User speedup | Ref (`rustc`/`cc`) (ms) | Opt alloc |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `control-codata/retained-stream-query` | `zydeco-codata` | 116.162 | 5.197 | **22.35x** | **29.40x** | 4.808 (`rustc`) | 1,794 KiB |
| `control-codata/codata-pipeline` | `zydeco-codata` | 62.748 | 3.597 | **17.45x** | **24.71x** | 2.358 (`rustc`) | 0 KiB |
| `memory-functors/typed-array-view` | `zydeco` | 13.825 | 2.275 | **6.08x** | **10.74x** | 1.784 (`cc`) | 1 KiB |
| `control-codata/codata-streams` | `zydeco-codata` | 9.255 | 1.778 | **5.20x** | **10.73x** | 1.582 (`rustc`) | 0 KiB |
| `control-codata/codata-streams` | `zydeco-cps` | 3.447 | 1.880 | **1.83x** | **2.88x** | 1.582 (`rustc`) | 0 KiB |
| `data-gc/persistent-map-churn` | `zydeco` | 547.853 | 150.463 | **3.64x** | **3.80x** | 124.296 (`rustc`) | 159,379 KiB |
| `data-gc/avl-map` | `zydeco` | 55.364 | 15.990 | **3.46x** | **3.88x** | 17.268 (`rustc`) | 34,252 KiB |
| `tail-control/collatz-parity` | `zydeco-codata` | 49.206 | 15.120 | **3.25x** | **3.46x** | 9.635 (`rustc`) | 0 KiB |
| `tail-control/collatz-parity` | `zydeco-fix` | 29.171 | 15.111 | **1.93x** | **2.01x** | 9.635 (`rustc`) | 0 KiB |
| `memory-functors/functor-stencil` | `zydeco` | 6.586 | 3.476 | **1.89x** | **2.37x** | 4.734 (`cc`) | 0 KiB |
| `effects-monads/state-exn` | `zydeco-monadic` | 3.889 | 2.181 | **1.78x** | **2.38x** | 2.111 (`rustc`) | 0 KiB |
| `effects-monads/state-exn` | `zydeco-direct` | 4.037 | 2.500 | **1.61x** | **2.30x** | 2.111 (`rustc`) | 0 KiB |

## Attribution and reference-compiler ceilings

The comparisons against `34afb763`, `rustc -O3` and `cc -O3` measure the combined changes.
The mechanisms below help interpret those results.
Individual contributions require [separate pass comparisons](#stream-allocation-by-sps-fragment).

- **Compositional `codata` pipelines (`retained-stream-query`, `codata-pipeline`, `codata-streams`)**:
  `Specializer` fuses all 16 stages of `retained-stream-query`, all 10 stages of `codata-pipeline`,
  and all 4 stages of `codata-streams` into nested `Local` register loops with zero loop allocations;
  `low::convert::procedures` keeps `fold_sum_spec_local` local despite the downstream `query_loop` continuation;
  and `RawScalarPlan` plus constant `div`/`mod` strength reduction removes per-operation tagging,
  untagging, and hardware division.
  On `retained-stream-query`, `zydeco-exe` reaches **28.18 ms** against `rustc -O3`
  at **23.74 ms** (and `rustc -O3` itself is 53.2x–61.0x faster than `34afb763`,
  bounding achievable speedup near the measured 44.8x–49.5x).
- **Persistent heaps under GC churn (`avl-map`, `persistent-map-churn`)**: single-block inline-tuple constructors,
  flattened stack continuation captures, and Case-of-Join `lookup_opt` contification cut total allocation volume
  by **6.0x–6.2x** (`965.6 -> 162.0 MiB` on `avl-map`; `2.51 GiB -> 413.0 MiB`
  on `persistent-map-churn`), while `GenerationalHeap` avoids full-heap semispace copies
  on short-lived AVL rebalancing garbage (the higher GC count reflects fast 256 KiB nursery minor collections rather
  than full-heap collections).
  `zydeco-exe` now outperforms `rustc`'s `Rc`-based persistent AVL tree on `avl-map` (`69.50 ms` vs.
  `78.16 ms`) and tracks within 15% on `persistent-map-churn`.
- **Checked memory abstractions (`typed-array-view`, `functor-stencil`)**:
  CPS combinator inlining (`MAX_CPS_INLINE_COST = 44`) inlines `elements/at` and `checked` header-view wrappers,
  multi-load `ScalarKernel` and `RawScalarPlan` keep both `Int64` payloads and `Int` indices/displacements
  in raw 64-bit registers, cutting `typed-array-view` allocations from `492.1 MiB`
  to `1,896 B` (`14.32x` wall / `18.83x` user) and leaving `functor-stencil` **1.72x faster than `cc -O3`**.
- **Monadic and mutually tail-recursive loops (`state-exn`, `collatz-parity`)**:
  straight-line prefix commutation eliminates all `102.5 MiB` of `+Ok`/`+Err`/tuple boxes
  in `state-exn/monadic.zy` (matching `rustc -O3` within 7%), while `CoCase` SSA peeling,
  unified `Contifier` Transform B, and immediate `RawScalarPlan` eliminate the entire codata tax
  in `collatz-parity` (`zydeco-codata` matches `zydeco-fix` at `81.06 ms` vs.
  `81.05 ms`). The remaining `1.75x` margin behind `rustc -O3` on `collatz-parity` and `1.89x`
  on `codata-pipeline` comes from Zydeco `Int`'s semantic 63-bit signed modular narrowing (`sbfx`)
  on additions and multiplications compared with Rust's 64-bit wrapping `i64`,
  together with LLVM's `csel` if-conversion on unpredictable branch conditions.

## Compiler phase latencies

Cold in-process compilation latencies (`cargo bench-zydeco compiler --iterations 5`) remain small
under the 6-pass default SPS plan and `RawScalarPlan`:

| Source | `check` med (ms) | `check` IQR (ms) | `sps-low` med (ms) | `cranelift` med (ms) | Compus | Object (KiB) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `lib/std/std.zy` | 621.953 | 17.913 | - | - | - | - |
| `lib/tests/oopsla/core.zydeco` | 12.894 | 0.469 | - | - | - | - |
| `lib/tests/monadic/shadow.zy` | 9.660 | 0.248 | - | - | - | - |
| `lib/tests/delimcc/try-catch.zy` | 13.273 | 0.321 | 0.179 | 0.214 | 1 | 0.9 |
| `lib/tests/demos/avl-hash.zy` | 691.119 | 5.206 | 2.699 | 10.696 | 552 | 64.4 |

## Reproduction

```sh
# Smoke verification across all nine suites (21 workload/toolchain pairs)
cargo bench-zydeco verify --scale smoke --toolchains zydeco-exe,rustc,cc

# Large-scale candidate run
cargo bench-zydeco run --scale large --toolchains zydeco-exe,rustc,cc \
  --warmup 1 --samples 7 \
  --save docs/evaluations/2026-12-16-native-performance/optimized-large.json

# Bootstrap comparison against the recorded 34afb763 baseline
cargo bench-zydeco compare \
  docs/evaluations/2026-12-16-native-performance/baseline-large.json \
  docs/evaluations/2026-12-16-native-performance/optimized-large.json

# Compiler phase latency profile
cargo bench-zydeco compiler --iterations 5
```

## Stream allocation by SPS fragment

A follow-up on 2026-12-18 isolated the two middle passes of the default plan
on [`codata.zy`](../../../bench/suites/control-codata/codata-streams/codata.zy).
Each cell below gives `allocated_bytes` for one native process at input `500`, with `--representation local`.
All 18 processes printed `188500` and reported zero collections.
The runs used macOS arm64, Rust 1.100.0, and the debug CLI with verification enabled.
Use `git ls-tree HEAD lang cli/src runtime lib/std bench/suites/control-codata/codata-streams`
to identify the relevant source trees.
The measured IDs were `b5d8ee5aee3e` (`lang`), `2166a21f779c` (`cli/src`), `92d28a11da85` (`runtime`),
`5252ae698d3b` (`lib/std`), and `bc6aba32cf4b` (workload).

| SPS plan | Branch join (`br`) | Duplicating (`dup`) | Full (`full`) |
| --- | ---: | ---: | ---: |
| `none` | 240,864 | 240,864 | 240,864 |
| `normalize` | 146,312 | 146,312 | 146,312 |
| Two rounds of `normalize,localize` | 82,216 | 82,216 | 82,216 |
| Insert `specialize` between rounds | 144 | 144 | 82,216 |
| Insert `contify` between rounds | 82,216 | 82,216 | 82,216 |
| `default` (insert both, in that order) | 144 | 144 | 82,216 |

In `br` and `dup`, inserting `specialize` alone reproduced the default plan's allocation reduction. Both
[middle passes](../../references/compiler/src/sps/normalization-and-demand.md#coinductive-call-pattern-specialization)
leave `full` unchanged.
Comparing fragments only under `default` therefore mixes stack placement with eligibility for specialization.
The counts describe allocations for this input only.
The earlier tables remain measurements of the December 16 implementation.

To repeat the comparison, run the following commands at the repository root and inspect `allocated_bytes`
and `collections` in each generated JSON file.

```sh
set -eu
cargo build --locked --bin zydeco
src=bench/suites/control-codata/codata-streams/codata.zy
out=$(mktemp -d target/codata.XXXXXXXX)
for fragment in br dup full; do
  for plan in none normalize normalize,localize,normalize,localize \
    normalize,localize,specialize,normalize,localize \
    normalize,localize,contify,normalize,localize default; do
    dir="$out/$fragment-$plan"
    target/debug/zydeco build "$src" --target exe --build-dir "$dir" --representation local \
      --sps-fragment "$fragment" --sps-passes "$plan" --verify-passes
    answer=$(ZYDECO_BENCH_METRICS_PATH="$dir.json" "$dir/codata.exe" 500)
    test "$answer" = 188500
  done
done
printf 'Metrics in %s\n' "$out"
```

For scope, on the same 2026-12-18 checkout, tracked Rust files contained 169,794 lines
including tests, comments, and blanks.
`lang/statics/src` accounted for 36,892 and `lang/stackir/src` for 27,620.
The 633 lines under `lang/ir/src` outside `protocol.rs` and `protocol/` include syntax,
formatting, traversal, and validation.
These source sizes describe what each count includes.
Use the phase timings above to assess cost.
To reproduce a count, pipe `git ls-files -z -- '*.rs'` into `xargs -0 wc -l`,
restricting the path pattern for a particular subtree.
