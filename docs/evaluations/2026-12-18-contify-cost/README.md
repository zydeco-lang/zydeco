# Contification after the recursive exit fix

Did the stricter return check in `32febd61` cost any optimizations relative to `40d83f65`?
On the [nine workloads](../../../bench/suites) and their 12 Zydeco implementations, every successful rewrite survived.
The two revisions produced byte-identical executable pairs for every implementation and fragment.
There is no runtime regression attributable to the fix in this suite.
The [nested-return reproducer](../2026-12-18-sps-compiler-audit/README.md#a-return-that-misses-its-caller)
is outside the suite and changes output across revisions, so it cannot supply a speed comparison.

## Correctness before timing

For each revision we built the default six-pass plan with `--verify-passes` and `--representation local`.
We checked exit status zero and exact stdout including the newline against each workload manifest
on `smoke`, `standard` and `large` before timing.
The [preflight table](verified.tsv) records the outcomes and SHA-256 of each native object and Wasm module.

| Backend | Passing runs per revision | Failures per revision |
| --- | ---: | ---: |
| Native | 108 / 108 | 0 |
| Wasm | 103 / 108 | 5 |

The same five `large` Wasm runs exited with status 134 and `memory allocation of 65536 bytes failed` on both sides.
They were `codata-pipeline` and `retained-stream-query` in `full` and the `codata` variant
of `collatz-parity` in all three fragments.
These runs yielded no usable results. The [Wasm runtime](../../references/compiler/src/webassembly.md) allocates
in linear memory and [does not collect](../../references/compiler/src/native-runtime.md).
Every timing uses `standard`, where both revisions passed every check.

## What the pass changed

Each row sums one `standard` run of each implementation.
Both revisions gave the same values.
A hit counts one successful call-site rewrite, including calls that dispatch directly to constructor arms.
Sites count printed `pack-continuation` occurrences after the full pipeline.

| Fragment | Implementations hit | Rewrites | Sites | Native pushes | Native words pushed | Wasm package bytes |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `br` | 10 / 12 | 12 | 36 | 3,163,708 | 12,424,848 | 175,327,752 |
| `dup` | 10 / 12 | 13 | 145 | 3,163,708 | 12,424,848 | 175,327,752 |
| `full` | 0 / 12 | 0 | 76 | 14,176,771 | 28,750,084 | 556,868,344 |

`full` skips [contification](../../../lang/stackir/src/high/contify.rs) by design.
`functor-stencil` and `typed-array-view` had no hits in either of the other fragments.
The extra `dup` rewrite was a second `lookup` call in `avl-map`.
That implementation had 13 sites in `br` and 67 in `dup`, yet both executed 548,031 pushes.
A site count alone cannot predict allocation volume.

[Native counts](counts.tsv) cover all 108 input pairs.
The [counter patch](counters.patch) logs successful rewrites and counts the code
and environment words actually pushed onto the SPS stack after capture flattening.
These are cumulative writes. No continuation environment required a separate heap product in this configuration.
The whole-process heap and GC metrics matched between the clean and counted executables and between revisions.

[Wasm counts](wasm.tsv) cover the 103 passing input pairs.
The [Wasm patch](wasm-counters.patch) brackets each continuation package and its environment
in the emitter and counts the bytes requested from the allocator.
This excludes unrelated allocations and allocator slack.
Every completed Wasm run built as many packages as native pushed, and all per-input counts matched across revisions.

## Runtime comparison

We timed clean binaries, with counters and exit telemetry disabled.
Each [sample](samples.tsv) measures wall time from process launch through exit, including Wasmtime startup for Wasm.
Compilation and linking of the Zydeco programs happened before sampling.
Each invocation had to pass its output check.

Each block used two warmup pairs and ten recorded pairs per cell, alternating which revision went first.
The second block reversed the order of cells. For each implementation we took the median of the 20 paired ratios,
then the geometric mean across all 12 implementations per fragment and backend.
The 95% intervals use 5,000 bootstrap draws, resampling adjacent AB/BA pairs together
within each block and implementation.
They describe variation on this host with the selected workloads held fixed.

The ratio is `32febd61 / 40d83f65`.
A value above one means a longer wall time on the fixed build.

| Fragment | Native ratio (95% interval) | Wasm ratio (95% interval) |
| --- | ---: | ---: |
| `br` | 0.9967 [0.9805, 1.0112] | 0.9998 [0.9967, 1.0037] |
| `dup` | 1.0047 [0.9862, 1.0147] | 1.0009 [0.9968, 1.0049] |
| `full` | 1.0068 [0.9954, 1.0148] | 1.0022 [0.9973, 1.0072] |

All six intervals include one. The byte comparison covered all 36 native executables and all 36 Wasm modules.
The two map benchmarks below illustrate the variation for identical code in `br`.
Each time column reports a median over 20 runs.
The ratios use paired samples, so they can differ from the ratio of the two medians.
The [summary script](summarize.py) prints the same breakdown for every implementation.

| Workload | Backend | `40d83f65` (ms) | `32febd61` (ms) | Paired ratio |
| --- | --- | ---: | ---: | ---: |
| `avl-map` | Native | 14.791 | 14.791 | 1.0034 |
| `avl-map` | Wasm | 134.573 | 133.784 | 1.0015 |
| `persistent-map-churn` | Native | 118.037 | 117.248 | 0.9897 |
| `persistent-map-churn` | Wasm | 1,004.844 | 984.494 | 0.9966 |

The native `br` ratio on `persistent-map-churn` was 0.9549 in the first block and 1.0309 in the second.
This study covers program execution on the selected workloads.
Compiler latency and programs with other recursive exits remain unmeasured.

## Sensitivity check on the two map workloads

The checks above compare the two commits.
As a separate experiment we kept `32febd61` fixed and removed only `contify` from the default pass sequence
on the two `br` programs with the most continuation pushes.
All four native and Wasm [controls](control.tsv) passed the `standard` oracle before timing.
The table reports savings from enabling the pass, which both commits retain.

| Workload | Fewer packages per backend | Fewer native stack words | Fewer native heap bytes | Fewer Wasm package bytes |
| --- | ---: | ---: | ---: | ---: |
| `avl-map` | 40,000 | 200,000 | 0 | 2,560,000 |
| `persistent-map-churn` | 480,001 | 3,360,002 | 5,450,688 | 38,400,032 |

The [AVL query loop](../../../bench/suites/data-gc/avl-map/main.zy) does 40,000 lookups.
With the pass enabled it saves one stack continuation per lookup.
Its native heap usage stays at 30,689,768 bytes.
The [churn loop](../../../bench/suites/data-gc/persistent-map-churn/main.zy) does `4 × 120,000`
lookups plus one last query against the original tree.
Its two `lookup_opt` calls dispatch directly to constructor arms.
Replaying the key sequence gives 227,112 successful lookups.
The [native emitter](../../../lang/cranelift/src/lower.rs) uses two words
and an eight-byte header for `Some`, while `None` is immediate.
Avoiding those `Some` allocations explains the entire native heap difference (`227,112 × 24` bytes).
The native collector ran 544 times with the pass enabled, down from 565.

The timings below come from a separate paired run of `32febd61` in `br`, toggling only `contify`.
The time columns and ratios use the same method as the revision comparison.

| Workload | Backend | Off (ms) | On (ms) | On / off (95% interval) |
| --- | --- | ---: | ---: | ---: |
| `avl-map` | Native | 15.370 | 14.997 | 0.9829 [0.9596, 0.9901] |
| `avl-map` | Wasm | 135.991 | 133.950 | 0.9911 [0.9816, 0.9996] |
| `persistent-map-churn` | Native | 132.956 | 122.392 | 0.9390 [0.8915, 0.9469] |
| `persistent-map-churn` | Wasm | 962.774 | 943.118 | 0.9848 [0.9809, 0.9960] |

The clearest control was native `persistent-map-churn`, with paired ratios of 0.9361 and 0.9396 in the two blocks.
Its Wasm ratio changed direction (1.0057 then 0.9826),
so the large allocation saving there did not yield a consistent speedup across blocks.
The smaller AVL effects are specific to this host and input.

## Reproduction

Measured on Apple M5 Pro (arm64, 48 GiB), macOS 27.2.1, Rust 1.100.0, Wasmtime 51.0.1 and Python 3.15.2.
The two snapshots share Git trees `f0d3e94135a2` (bench/suites), `69d7c51921b4` (lib/std) and `92d28a11da85` (runtime).
Run [the summary](summarize.py) directly against the archived tables with Python 3.11 or later.

```sh
study=docs/evaluations/2026-12-18-contify-cost
python3 "$study/summarize.py"
```

To regenerate the tables in a fresh scratch directory, start at the repository root in Bash
with the [native and Wasm toolchains](../../../cli/README.md#build-artifacts) available.
The [driver](measure.py) uses the [benchmark manifests](../../../bench/README.md) and the same Wasmtime invocation.
The patches affect only the unpacked compiler snapshots.
Timing uses the original binaries and a clean control.

```bash
set -euo pipefail
study=docs/evaluations/2026-12-18-contify-cost
mkdir -p target
root=$(mktemp -d "$PWD/target/contify-eval.XXXXXXXX")
build_snapshot() {
  (cd "$1" && cargo build --release --locked --bin zydeco)
}
for rev in 40d83f65 32febd61 clean; do
  mkdir "$root/$rev"
  ref=$rev
  if [[ $rev = clean ]]; then ref=32febd61; fi
  git archive "$ref" | tar -xf - -C "$root/$rev"
  build_snapshot "$root/$rev"
done
python3 "$study/measure.py" verify "$root"
for stage in counters wasm; do
  probe=counters.patch
  if [[ $stage = wasm ]]; then probe=wasm-counters.patch; fi
  for rev in 40d83f65 32febd61; do
    patch -p1 -d "$root/$rev" < "$study/$probe"
    build_snapshot "$root/$rev"
  done
  python3 "$study/measure.py" "$stage" "$root"
done
python3 "$study/measure.py" control "$root"
python3 "$study/measure.py" timing "$root"
python3 "$study/summarize.py" "$root"
```
