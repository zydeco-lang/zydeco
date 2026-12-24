# Direct CBV-ANF versus CBPV-SPS native evaluation

On December 23, 2026 we ran a controlled `--release` head-to-head comparison between **Pipeline A**
([`zydeco-cbv-anf`](../../../lang/cbv-anf/src/lib.rs): direct CBV lowered to ANF
with multi-argument local join points and Cranelift) and **Pipeline B** (`zydeco-statics` through CBPV,
[`br` or `dup` SPS](../../references/compiler/src/sps.md#correspondence-with-sps),
`SpsLow`, and [`zydeco-cranelift`](../../../lang/cranelift/src/lib.rs)) across all six workload families
in the [CBPV IR mission log](../../logs/cbpv-ir-mission-2026-12-23.md).
The benchmark driver lives in [`compare_pipelines.rs`](../../../lang/cbv-anf/examples/compare_pipelines.rs),
with raw output in [`results.csv`](results.csv) and a reproducible wrapper in [`measure.py`](measure.py).

Every row reflects a release-mode binary linked against the same `--release` `libzydeco_runtime.a`
and compiled with Cranelift `opt_level = speed` on `aarch64` macOS.
The comparison exposes a sharp architectural split rather than a blanket win for either compiler:

- On plain first-order recursion (`fib(34)`), Pipeline A runs **1.22× faster wall time** (`1.29×` user CPU)
  because it keeps calls on the native CPU stack rather than pushing continuation frames onto `sps_storage`.
- On mixed known/dynamic `k`-stage dispatch (`stage_dispatch_k`, `k = 1..5`), Pipeline A is faster
  in wall time (`8.076 ms` vs `13.899 ms` at `k = 5`) despite allocating `30 MB` in zero-copy minor collections,
  while `cbpv-br-default` eliminates all heap allocation with `O(k)` IR growth (`321` nodes vs `1,809` nodes
  for `cbpv-dup-default`).
- On higher-order branches (`if_fn_app`, `wide_dispatch_5`), pull iterators (`pull_iter`),
  layered relative monads (`state_exn`), and cross-paradigm `@[cbv]`/`@[cbn]` boundaries (`cbn_thunk_elim`,
  `cbn_stream_fusion`), Pipeline B eliminates every heap allocation (`0 B` vs `24–722 MB`),
  removes all loop-body indirect calls, and cuts user CPU time by **1.34× to 13.23×** against Pipeline A
  (and **14.55× to 28.62×** against `cbpv-br-none`).

## Environment and methodology

Measurements ran on commit `6fed8612` (incorporating mission log `be86fd1a`, M2 `dd66e3be`, M4 `b298437a`,
M5 `387c0dda`, and M1 `6fed8612`) using:

- Host: Apple M5 Pro (`arm64`), macOS 27.2.1 (26B131)
- Toolchain: `rustc 1.100.0 (0ef1bc386 2026-11-09)`, Apple clang `21.0.0 (clang-2100.5.3.3)`
- Build: `--release` for `compare_pipelines`, `runtime/Cargo.toml`, and Cranelift `opt_level = speed`
- Execution: 1 untimed verification and telemetry pass
  with `ZYDECO_BENCH_METRICS_PATH` enabled (checking exact stdout agreement across pipelines,
  and against `zydeco-dynamics` on small sanity inputs for shared CBV workloads),
  followed by 2 warmups and 11 timed runs without metrics I/O

Wall time uses `clock_gettime(CLOCK_MONOTONIC)`
and user CPU time uses `wait4` (`ru_utime`) inside a minimal C runner compiled with `cc -O2`.
Tables report `median [Q1, Q3]` in milliseconds using Type 7 linear-interpolation quartiles.
The difference `wall_ms - user_ms` is consistently `1.5–2.0 ms`, reflecting macOS process spawn
and runtime initialization overhead shared by every binary.

Static metrics count live IR nodes for each pipeline's final pre-emission representation:

- Pipeline A (`ClosureProgram`): `closure_sites` counts `MakeClosure`
  and `MakeSelfClosure` (`static_closure_sites` counts empty-capture ones), `join_or_cont_sites` counts `LetJoin`,
  `call_or_jump_sites` counts `Call` and `TailCall`, `indirect_calls` counts `ClCallee::Indirect`,
  and `ir_nodes` counts functions plus `ClBody` and `ClRhs` nodes.
- Pipeline B (`SpsLowProgram`, reachable nodes from `root`):
  `closure_sites` counts `ClosurePackage` (`static_closure_sites` counts `.rodata` packages
  via `static_closure_label`), `join_or_cont_sites` counts `LetLabel` plus `ContinuationPackage`,
  `call_or_jump_sites` counts `JumpLabel` plus `Jump`, `indirect_calls` counts `OpenClosure` plus `OpenContinuation`,
  and `ir_nodes` counts reachable computation, stack, and value nodes.

Because `SpsLow` separates `Value`, `Stack`, and `Computation` into distinct arena nodes,
absolute `ir_nodes` are larger than `ClosureProgram` counts on equivalent programs.
Compare `ir_nodes` scaling across pass plans or depth `k` within one IR, and use `object_bytes`, `allocated_bytes`,
and timings for cross-pipeline comparisons.

## 1. First-order control and non-tail recursion

Families `collatz`, `fib`, and `tree_sum_int` compile the exact same `TypedCbvProgram` through both pipelines.
`tree_sum_i64` uses Zydeco source directly
so `seed : Int64` exercises M5's `LabelKind::Closed` register ABI (`ClosedParamAbi::RawScalar(Int64)`)
under `Local` versus `Boxed`.

| Workload | Pipeline | Closures (static) | Joins / conts | Indirect | Object (B) | Alloc (B) | GC | Wall ms [Q1, Q3] | User ms [Q1, Q3] |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `collatz(50000)` | `anf-none` | 2 (1) | 0 | 2 | 1,776 | 24 | 0 | 10.116 [10.037, 10.366] | 8.438 [8.309, 8.651] |
| `collatz(50000)` | `anf-default` | 0 (0) | 1 | 0 | 1,320 | 0 | 0 | 10.847 [10.690, 11.030] | 8.823 [8.736, 8.831] |
| `collatz(50000)` | `cbpv-br-none` | 82 (71) | 40 | 92 | 47,072 | 1,096,625,656 | 4,183 | 236.733 [236.028, 237.560] | 233.586 [233.030, 234.188] |
| `collatz(50000)` | `cbpv-br-default` | 2 (2) | 3 | 1 | 2,496 | 0 | 0 | 9.965 [9.683, 10.220] | 7.434 [7.351, 7.495] |
| `fib(34)` | `anf-none` | 1 (1) | 0 | 1 | 1,472 | 0 | 0 | 52.063 [51.203, 52.317] | 47.155 [46.764, 47.736] |
| `fib(34)` | `anf-default` | 0 (0) | 0 | 0 | 1,320 | 0 | 0 | 46.703 [46.395, 47.371] | 42.411 [42.079, 42.680] |
| `fib(34)` | `cbpv-br-none` | 69 (64) | 15 | 53 | 34,480 | 1,771,674,072 | 6,758 | 407.431 [406.789, 409.158] | 402.394 [402.055, 404.005] |
| `fib(34)` | `cbpv-br-default` | 2 (2) | 4 | 2 | 3,024 | 0 | 0 | 56.877 [56.635, 56.937] | 54.642 [54.529, 54.770] |
| `tree_sum_int(20)` | `anf-none` | 1 (1) | 0 | 1 | 1,520 | 0 | 0 | 8.656 [8.517, 8.825] | 6.885 [6.789, 6.939] |
| `tree_sum_int(20)` | `anf-default` | 0 (0) | 0 | 0 | 1,360 | 0 | 0 | 8.441 [8.266, 8.589] | 6.807 [6.712, 6.854] |
| `tree_sum_int(20)` | `cbpv-br-none` | 71 (66) | 22 | 62 | 37,016 | 218,104,592 | 832 | 72.755 [72.135, 73.155] | 70.417 [69.974, 70.605] |
| `tree_sum_int(20)` | `cbpv-br-default` | 2 (2) | 4 | 2 | 3,072 | 0 | 0 | 8.454 [8.322, 8.579] | 6.831 [6.807, 6.849] |
| `tree_sum_int(20)` | `cbpv-br-boxed` | 2 (2) | 4 | 2 | 3,656 | 25,165,848 | 96 | 10.181 [10.108, 10.415] | 8.680 [8.645, 8.717] |
| `tree_sum_i64(20)` | `cbpv-br-default` | 1 (1) | 6 | 2 | 3,872 | 50,331,640 | 191 | 12.059 [12.034, 12.236] | 10.504 [10.458, 10.540] |
| `tree_sum_i64(20)` | `cbpv-br-boxed` | 1 (1) | 6 | 2 | 4,472 | 109,051,864 | 416 | 12.962 [12.921, 13.032] | 11.388 [11.370, 11.422] |

Both optimized pipelines reduce `collatz(50000)` to a zero-allocation loop (`cbpv-br-default` is 1.09× faster wall
and 1.19× faster user CPU; both emit Cranelift tail loops with `0` GC events).
On `fib(34)`, **Pipeline A wins** (`46.703 ms` vs `56.877 ms`, `1.22×` wall and `1.29×` user CPU)
because `fib` cannot contify and Pipeline B saves/restores continuation frames
via `sps_storage` (`sps_capacity_words = 1024`, `sps_grows = 0`).
On `tree_sum_int(20)`, both pipelines tie (`8.441 ms` vs `8.454 ms`, `0 B` allocated).

On `tree_sum_i64(20)`, M5's `Closed`-label `RawScalar(Int64)` ABI cuts allocations
from `109,051,864 B` (`416` collections under `Boxed`) down to `50,331,640 B` (`191` collections
under `Local`)—a **2.17× reduction** (`58,720,224 B` saved).
The residual `50.3 MB` matches `2^21 - 1 = 2,097,151` calls × `24 B` (`50,331,624 B`,
within 16 B) because `Ret Int64` continuation returns still box their returned `Int64` value;
cross-block unboxed return contracts remain an open M5 follow-up.

## 2. Higher-order branches and `k`-stage dispatch

`if_fn_app` reproduces the [December 18 branch audit](../2026-12-18-sps-compiler-audit/README.md#what-crosses-a-branch)
in a 2,000,000-iteration loop selecting between closed `\x. x` and capturing `\x. x + i`, applied immediately to `7`.
`if_fn_app_closed` and `if_fn_app_capture` isolate each arm with a live loop guard (`i <= limit`).
`wide_dispatch_5` uses a 5-arm `data Op5` match (exceeding `zydeco-cbv-anf`'s `MAX_COMMUTE_ARMS = 4`)
where every arm captures `i`.

| Workload | Pipeline | Closures (static) | Joins / conts | Indirect | Object (B) | Alloc (B) | GC | Wall ms [Q1, Q3] | User ms [Q1, Q3] |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `if_fn_app(2M)` | `anf-none` | 3 (2) | 1 | 2 | 1,840 | 24,000,000 | 91 | 8.077 [8.026, 8.314] | 6.513 [6.463, 6.691] |
| `if_fn_app(2M)` | `anf-default` | 2 (1) | 2 | 1 | 1,624 | 24,000,000 | 91 | 6.076 [5.929, 6.133] | 4.281 [4.268, 4.569] |
| `if_fn_app(2M)` | `cbpv-br-none` | 75 (68) | 24 | 69 | 39,368 | 296,001,000 | 1,129 | 126.459 [125.993, 126.805] | 123.835 [123.424, 123.912] |
| `if_fn_app(2M)` | `cbpv-br-default` | 2 (2) | 2 | 1 | 2,464 | 0 | 0 | 3.289 [3.253, 3.402] | 1.802 [1.795, 1.853] |
| `if_fn_app(2M)` | `cbpv-dup-default` | 2 (2) | 1 | 0 | 2,216 | 0 | 0 | 3.499 [3.367, 3.550] | 1.885 [1.837, 1.978] |
| `if_fn_app_closed(2M)` | `anf-default` | 2 (1) | 2 | 1 | 1,640 | 0 | 0 | 6.127 [5.994, 6.540] | 4.541 [4.515, 4.852] |
| `if_fn_app_closed(2M)` | `cbpv-br-default` | 2 (2) | 2 | 1 | 2,464 | 0 | 0 | 3.598 [3.542, 3.810] | 1.928 [1.898, 2.060] |
| `if_fn_app_capture(2M)` | `anf-default` | 2 (1) | 2 | 1 | 1,640 | 48,000,000 | 183 | 6.076 [5.933, 6.199] | 4.464 [4.396, 4.653] |
| `if_fn_app_capture(2M)` | `cbpv-br-default` | 2 (2) | 2 | 1 | 2,464 | 0 | 0 | 3.625 [3.334, 3.875] | 2.013 [1.859, 2.131] |
| `wide_dispatch_5(1.5M)` | `anf-none` | 6 (1) | 2 | 2 | 2,896 | 36,000,000 | 137 | 7.033 [6.934, 7.147] | 5.417 [5.398, 5.476] |
| `wide_dispatch_5(1.5M)` | `anf-default` | 5 (0) | 3 | 1 | 2,608 | 36,000,000 | 137 | 6.128 [5.970, 6.382] | 4.454 [4.380, 4.582] |
| `wide_dispatch_5(1.5M)` | `cbpv-br-none` | 96 (83) | 56 | 129 | 55,272 | 326,401,000 | 1,245 | 139.299 [138.906, 139.700] | 136.839 [136.464, 137.095] |
| `wide_dispatch_5(1.5M)` | `cbpv-br-default` | 2 (2) | 3 | 1 | 3,224 | 0 | 0 | 6.100 [5.752, 7.946] | 3.336 [3.194, 4.127] |
| `wide_dispatch_5(1.5M)` | `cbpv-dup-default` | 2 (2) | 1 | 0 | 2,424 | 0 | 0 | 4.288 [4.039, 4.857] | 2.297 [2.190, 2.760] |

M2's Force-of-Join closes the December 18 audit's 24-byte capturing-arm closure gap completely:
`anf-default` allocates `48,000,000 B` (`24 B/iter`) on `if_fn_app_capture`
and `24,000,000 B` on alternating `if_fn_app`, because `try_commute_single_call`
in [`optimize.rs`](../../../lang/cbv-anf/src/optimize.rs) (`optimize.rs:648-657`) matches only
when `call f(args)` is the first statement of the join body, whereas left-to-right CBV evaluation
of `loop(i + 1, lim, acc + f 7)` binds `i + 1` before calling `f 7`.
Under `cbpv-br-default`, both arms allocate `0 B`, running **1.85× faster wall** (`2.38×` user CPU) on `if_fn_app`.
On `wide_dispatch_5`, `anf-default` also exceeds `MAX_COMMUTE_ARMS = 4` (`optimize.rs:678`)
and retains `36,000,000 B` (`24 B/iter`), whereas Force-of-Join drops allocation to `0 B` (`1.34×` faster user CPU
under `br`, `1.94×` under `dup`).

`stage_dispatch_k` chains `k = 1..5` sequential binary stages over `500,000` iterations.
Each stage selects between a capturing known lambda and a dynamic parameter (`dyn_a`,
swapped with `dyn_b` each iteration so neither stays statically known).

| `k` | `anf-default` IR / obj / alloc / wall ms | `cbpv-br-default` IR / obj / alloc / wall ms | `cbpv-dup-default` IR / obj / alloc / wall ms |
| ---: | --- | --- | --- |
| 1 | 40 / 1,848 B / 6,000,000 B / 5.215 | 149 / 3,688 B / 0 B / 8.104 | 159 / 3,576 B / 0 B / 5.816 |
| 2 | 58 / 2,264 B / 12,000,000 B / 5.769 | 192 / 4,152 B / 0 B / 7.150 | 269 / 4,408 B / 0 B / 6.378 |
| 3 | 76 / 2,672 B / 18,000,000 B / 6.109 | 235 / 4,624 B / 0 B / 10.945 | 489 / 6,064 B / 0 B / 8.158 |
| 4 | 94 / 3,080 B / 24,000,000 B / 6.350 | 278 / 5,088 B / 0 B / 8.874 | 929 / 9,464 B / 0 B / 9.589 |
| 5 | 112 / 3,488 B / 30,000,000 B / 8.076 | 321 / 5,560 B / 0 B / 13.899 | 1,809 / 16,192 B / 0 B / 12.433 |

The static growth matches the theoretical recurrences exactly:

- `anf-default`: `ir_nodes = 22 + 18k`, `allocated_bytes = 6,000,000 × k` (`12 B/iter/stage`
  because the dynamic arm fails `!all_direct`), and `indirect_calls = k`.
- `cbpv-br-default`: `ir_nodes = 106 + 43k` (`join_or_cont_sites = 2 + k`), `allocated_bytes = 0` for every `k`,
  and `object_bytes` grows by `~468 B` per stage.
- `cbpv-dup-default`: `ir_nodes = 49 + 55 × 2^k` (`join_or_cont_sites = 1 + 2^k`,
  `call_or_jump_sites = 3 + 2^(k+1)`), inflating IR nodes **5.64×** and object bytes **2.91×** over `br` by `k = 5`.

In wall time on `stage_dispatch_k`, **Pipeline A wins** (`8.076 ms` vs `13.899 ms` at `k = 5`, `1.72×` faster).
All `114` minor collections at `k = 5` copy `0 B` of live data,
while `cbpv-br-default` keeps `13` `OpenClosure`/`OpenContinuation` sites (`2.6×` Pipeline A's `5` indirect calls)
and routes the alternating `dyn_a` arm through a local continuation wrapper over `sps_storage`.
Thus `stage_dispatch_k` confirms `br`'s structural code-size and zero-allocation scaling while showing
that reducing dynamic-arm dispatch overhead remains an engineering opportunity for SPS.

## 3. Curried versus grouped higher-order combinators

`curried_multi_use` defines a non-recursive 3-argument pure curried arithmetic mixer
whose body exceeds Pipeline A's `MAX_INLINE_COST = 12` and calls it at three sites per iteration (`300,000` iterations).
`curried_rec` evaluates a 2-argument curried tail-recursive sum (`sum_curried (n - 1) (acc + n)`,
`1,000,000` iterations).

| Workload | Pipeline | Closures (static) | Joins / conts | Indirect | Object (B) | Alloc (B) | GC | Wall ms [Q1, Q3] | User ms [Q1, Q3] |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `curried_multi_use(300k)` | `anf-none` | 4 (1) | 0 | 10 | 3,656 | 64,800,024 | 247 | 10.808 [10.698, 11.070] | 8.624 [8.581, 8.727] |
| `curried_multi_use(300k)` | `anf-default` | 2 (0) | 1 | 6 | 3,048 | 64,800,000 | 247 | 10.404 [10.144, 10.491] | 8.305 [8.257, 8.358] |
| `curried_multi_use(300k)` | `cbpv-br-none` | 83 (75) | 65 | 117 | 52,512 | 100,801,032 | 384 | 97.211 [96.984, 97.673] | 94.374 [94.328, 94.632] |
| `curried_multi_use(300k)` | `cbpv-br-default` | 3 (2) | 9 | 6 | 4,904 | 43,200,000 | 164 | 11.388 [11.235, 11.553] | 9.350 [9.258, 9.450] |
| `curried_rec(1M)` | `anf-none` | 3 (2) | 0 | 4 | 1,816 | 48,000,048 | 183 | 6.821 [6.736, 7.050] | 4.978 [4.932, 4.997] |
| `curried_rec(1M)` | `anf-default` | 2 (1) | 0 | 3 | 1,800 | 48,000,048 | 183 | 6.978 [6.827, 7.051] | 4.992 [4.970, 5.075] |
| `curried_rec(1M)` | `cbpv-br-none` | 69 (63) | 15 | 53 | 34,952 | 152,001,040 | 579 | 34.521 [34.370, 34.699] | 32.582 [32.486, 32.614] |
| `curried_rec(1M)` | `cbpv-br-default` | 3 (2) | 4 | 4 | 3,440 | 24,000,024 | 91 | 8.021 [7.937, 8.383] | 6.218 [6.169, 6.279] |

M2's polarity-directed arity raising ([`uncurry.rs`](../../../lang/stackir/src/high/localize/uncurry.rs))
cuts allocation by **33.3%** on `curried_multi_use` (`64.8 MB → 43.2 MB`) and **50.0%**
on `curried_rec` (`48.0 MB → 24.0 MB`), yet leaves **two** closures per call
in `curried_multi_use` and **one** in `curried_rec`.
Two specific limitations in `uncurry.rs` explain both residuals:

- `try_uncurry_let` peels one outer/inner lambda pair per pass (`k + m`), leaving a 2-argument `letproc`
  that returns the 3rd lambda (`c -> Int`) rather than collapsing all three curried layers.
- `find_saturated_calls` expects `f ! a :: (kont g -> g ! b :: S)` with no intervening computation;
  in `curried_rec`, CBV evaluates `acc + n` between applying `sum_curried (n - 1)` and forcing its returned closure.

In both workloads, Pipeline A runs roughly `1 ms` faster wall time (`10.404 ms` vs `11.388 ms`,
and `6.978 ms` vs `8.021 ms`) because its zero-copy minor collections are cheap relative
to the residual `cbpv-br-default` continuation dispatch.

## 4. Demand-driven pull iterators and state machines

Both pipelines execute the exact same `range 1..1,000,000 -> map (3x + 1) -> filter odd -> fold (+)` computation
and agree on `750002000000`.
Pipeline A uses the idiomatic CBV closure-record encoding (`data Iter = +Iter (Unit -> Step)`),
while Pipeline B uses native CBPV `codata Stream { .next : Ret Step }`.

| Workload | Pipeline | Closures (static) | Joins / conts | Indirect | Object (B) | Alloc (B) | GC | Wall ms [Q1, Q3] | User ms [Q1, Q3] |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `pull_iter_cbv(1M)` | `anf-none` | 10 (7) | 3 | 12 | 5,960 | 344,000,224 | 1,312 | 22.863 [22.696, 23.027] | 20.823 [20.792, 20.905] |
| `pull_iter_cbv(1M)` | `anf-default` | 6 (3) | 1 | 8 | 5,360 | 344,000,224 | 1,312 | 22.526 [22.476, 22.770] | 20.574 [20.520, 20.598] |
| `pull_iter_codata(1M)` | `cbpv-br-none` | 86 (71) | 9 | 65 | 41,656 | 452,001,160 | 1,724 | 49.073 [48.841, 49.108] | 46.984 [46.920, 47.007] |
| `pull_iter_codata(1M)` | `cbpv-br-default` | 2 (2) | 2 | 0 | 2,216 | 0 | 0 | 3.113 [3.019, 3.319] | 1.555 [1.462, 1.606] |
| `pull_iter_codata(1M)` | `cbpv-dup-default` | 2 (2) | 2 | 0 | 2,216 | 0 | 0 | 3.345 [3.268, 3.407] | 1.606 [1.570, 1.636] |

Coinductive call-pattern specialization (`specialize.rs`)
and `CoCase` arm peeling eliminate every intermediate step constructor, closure,
and indirect call (`8 → 0`), reducing `344,000,224 B` (`1,312` collections) to **`0 B`**
and achieving **7.24× faster wall time** (**13.23×** faster user CPU) over `anf-default`.
Because `zydeco-cbv-anf` lacks `codata` and a stream-fusion pass, this comparison measures both IR structure
and the presence of coinductive specialization.

## 5. Layered effectful CBV (`StateExn`)

Both pipelines implement the `guard_step`/`get`/`compute_next`/`put` loop
from [`monadic.zy`](../../../bench/suites/effects-monads/state-exn/monadic.zy)
at `1,000,000` iterations and verify exact stdout `72534927860`.
Pipeline A encodes `StateExn` explicitly as CBV closures over `Int -> Outcome A`;
Pipeline B uses `@[monadic]` relative-monad reinterpretation in Zydeco.

| Workload | Pipeline | Closures (static) | Joins / conts | Indirect | Object (B) | Alloc (B) | GC | Wall ms [Q1, Q3] | User ms [Q1, Q3] |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `state_exn_cbv(1M)` | `anf-none` | 20 (7) | 0 | 19 | 11,336 | 722,285,912 | 2,755 | 54.779 [54.716, 55.023] | 52.745 [52.681, 52.850] |
| `state_exn_cbv(1M)` | `anf-default` | 18 (7) | 1 | 17 | 10,816 | 722,285,864 | 2,755 | 55.046 [54.919, 55.161] | 53.026 [52.945, 53.081] |
| `state_exn_monadic(1M)` | `cbpv-br-none` | 99 (82) | 14 | 82 | 48,752 | 731,429,768 | 2,790 | 96.781 [96.412, 97.010] | 94.345 [94.249, 94.533] |
| `state_exn_monadic(1M)` | `cbpv-br-default` | 2 (2) | 1 | 0 | 2,424 | 0 | 0 | 6.354 [6.278, 6.455] | 4.639 [4.628, 4.705] |
| `state_exn_monadic(1M)` | `cbpv-dup-default` | 2 (2) | 1 | 0 | 2,424 | 0 | 0 | 6.344 [6.259, 6.489] | 4.665 [4.633, 4.701] |

Pipeline B collapses all `18` closure sites, `17` indirect calls, and `722,285,864 B` (`2,755` collections)
into one `LetLabel` loop with `0 B` allocation and `0` indirect calls,
running **8.66× faster wall time** (**11.43×** faster user CPU).
Even on `cbpv-br-none`, the raw unoptimized CBPV translation (`731 MB`) allocates nearly identically
to `state_exn_cbv` (`722 MB`), confirming that the gain comes
from SPS's six-pass pipeline (`normalize, localize, specialize, contify, normalize, localize`) collapsing Case-of-Join
and continuation wrappers rather than from a simpler input encoding.

## 6. Cross-paradigm `@[cbv]` and `@[cbn]` programs

Pipeline A is strictly CBV and does not support `@[cbn]`.
Pipeline B compiles the two M4 patterns—[`thunk-elim.zy`](../../../lib/tests/cbn/thunk-elim.zy)
and [`stream-fusion.zy`](../../../lib/tests/cbn/stream-fusion.zy)—scaled
to `1,000,000` iterations (verified stdout `500000500000`).
`cbpv-br-spec` runs `Custom([Normalize, Localize, Specialize, Normalize])`.

| Workload | Pipeline | Closures (static) | Joins / conts | Indirect | Object (B) | Alloc (B) | GC | Wall ms [Q1, Q3] | User ms [Q1, Q3] |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `cbn_thunk_elim(1M)` | `cbpv-br-none` | 70 (63) | 4 | 43 | 32,392 | 144,001,032 | 549 | 21.876 [21.769, 21.958] | 20.005 [19.955, 20.077] |
| `cbn_thunk_elim(1M)` | `cbpv-br-default` | 2 (2) | 1 | 0 | 2,184 | 0 | 0 | 3.002 [2.895, 3.106] | 1.375 [1.360, 1.399] |
| `cbn_thunk_elim(1M)` | `cbpv-dup-default` | 2 (2) | 1 | 0 | 2,184 | 0 | 0 | 3.140 [2.981, 3.184] | 1.396 [1.371, 1.407] |
| `cbn_stream_fusion(1M)` | `cbpv-br-none` | 78 (67) | 7 | 55 | 37,288 | 304,001,128 | 1,159 | 42.152 [41.957, 42.235] | 40.155 [40.083, 40.194] |
| `cbn_stream_fusion(1M)` | `cbpv-br-spec` | 2 (2) | 2 | 1 | 2,440 | 0 | 0 | 3.117 [2.946, 3.168] | 1.394 [1.368, 1.402] |
| `cbn_stream_fusion(1M)` | `cbpv-br-default` | 2 (2) | 1 | 0 | 2,184 | 0 | 0 | 3.124 [2.992, 3.157] | 1.403 [1.371, 1.456] |
| `cbn_stream_fusion(1M)` | `cbpv-dup-default` | 2 (2) | 1 | 0 | 2,184 | 0 | 0 | 3.015 [2.882, 3.147] | 1.385 [1.368, 1.408] |

Without optimization (`cbpv-br-none`), passing `{ ret i }` into `@[cbn]` allocates `144 MB` across `549` collections,
and the `@[cbn]` `codata` cell feeding a pull stream allocates `304 MB` across `1,159` collections.
`cbpv-br-default` eliminates every thunk, step constructor, and indirect call (`0 B`,
`0` indirect), running **7.29× faster wall** (`14.55×` user CPU) on `cbn_thunk_elim`
and **13.49× faster wall** (`28.62×` user CPU) on `cbn_stream_fusion`.
Notice `cbpv-br-spec` already reaches `0 B` allocation (`2.44 KB` object, `1` indirect call),
matching the default plan on wall and user time.

### Known `specialize.rs` preconditions for pure `@[cbn]` streams

As documented in [`stream-fusion.zy`](../../../lib/tests/cbn/stream-fusion.zy),
the adapter holds an unthunked `Int` parameter because three checks
in [`specialize.rs`](../../../lang/stackir/src/high/specialize.rs) currently prevent pure recursive 0-parameter
or thunk-argument `@[cbn]` streams from triggering Stage S2 directly:

1. `is_simple_discardable` (`specialize.rs:593`) accepts only `Var | Literal | Triv` wrapper arguments,
   rejecting thunked `{ ret ... }` closures emitted for pure `@[cbn]` parameters.
2. `match_closure_wrapper` (`specialize.rs:624`) rejects 0-parameter recursive wrappers (`args.is_empty()`).
3. `validate_producer_arm` (`specialize.rs:709`) requires `SReturn` directly to ambient `•`,
   whereas recursive `@[cbn]` `def` calls install a continuation frame around the call.

## Caveats and limits

- **Baseline scope**: Pipeline A (`zydeco-cbv-anf`) implements shrinking β/η reduction,
  dead-let elimination, constant/constructor folding, small-function inlining (`MAX_INLINE_COST = 12`),
  tail-function contification, and single-call-of-join commuting (`MAX_COMMUTE_ARMS = 4`,
  requiring the call to lead the join body with all direct closure arms).
  It does not implement stream fusion, multi-pass CPS/monad inlining, uncurrying, or `@[cbn]`.
  Where Pipelines A and B share identical `TypedCbvProgram` inputs (Families 1–3),
  the comparison isolates IR and optimizer differences directly; in Families 4–6,
  the workloads also reflect language/pass capabilities (`codata` specialization, `@[monadic]`, `@[cbn]`).
- **Process startup floor**: Every binary incurs `~1.5–2.0 ms` of macOS process launch and runtime teardown overhead,
  visible as `wall_ms - user_ms`.
- **Single-platform sample**: Data reflects one Apple M5 Pro (`aarch64` macOS) machine;
  `x86_64` Linux and WebAssembly timings were not measured here.
- **Residual SPS costs**: Pipeline B still trails Pipeline A in wall time
  on non-tail `fib(34)` (`sps_storage` save/restore), `stage_dispatch_k` (dynamic-arm continuation overhead
  despite `0 B` allocation), and `curried_multi_use`/`curried_rec` (single-layer `try_uncurry_let`
  and intervening-effect guard in `find_saturated_calls`).
  `tree_sum_i64` still boxes `Ret Int64` return values (`50.3 MB` at depth 20).

## Reproduction

From the repository root:

```sh
python3 docs/evaluations/2026-12-23-cbv-anf-vs-cbpv-sps/measure.py \
  --target-dir target --warmups 2 --samples 11
```

To verify the saved CSV schema, workload family coverage, and cross-pipeline stdout agreement without recompiling:

```sh
python3 docs/evaluations/2026-12-23-cbv-anf-vs-cbpv-sps/measure.py --verify-only
```

To invoke the harness directly on one workload family (for example, `ho-branch`):

```sh
cargo run --release -p zydeco-cbv-anf --example compare_pipelines -- \
  --filter ho-branch --warmups 2 --samples 11
```
