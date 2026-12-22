# Native performance and stream specialization

On December 16, 2026 we compared nine native workloads before and after changes to nursery collection,
continuation and constructor layouts, SPS optimization and scalar emission.
Across 12 `zydeco-exe` implementations at `large` scale, the geometric mean of baseline time divided
by optimized time was **6.22× for wall time** and **7.19× for user CPU time**.
These ratios use each implementation’s median.
The comparison measures the combined changes.

| Selected implementation | Wall time (ms), baseline → optimized | Allocated bytes, baseline → optimized |
| --- | ---: | ---: |
| Retained stream query | 1,263.128 → 28.181 | 4,186,191,776 → 11,012,416 |
| Codata pipeline | 499.361 → 13.630 | 4,050,002,304 → 192 |
| Typed array view | 61.842 → 4.318 | 516,006,168 → 1,896 |
| Persistent AVL map | 259.810 → 69.498 | 1,012,459,592 → 169,875,968 |

## Evidence and reproduction

The [baseline](baseline-large.json) and [optimized](optimized-large.json) snapshots record one warm-up
and seven samples on an Apple M5 Pro running macOS arm64 with Rust 1.100.0 and Apple Clang 21.
All 21 workload, implementation and toolchain combinations have matching workload source hashes across snapshots.
Both record `34afb763` with `git_dirty: true`.
The baseline used that compiler with four additional benchmark suites.
The optimized run included uncommitted changes.
The snapshots cannot identify its exact compiler tree.
Commit `26f626cf` contains the nine suites and the optimizations committed that day.
The original report includes the standard-scale and compiler phase tables.

From the repository root, compare the saved samples with the [benchmark harness](../../../bench/README.md).
Its table reports optimized time divided by baseline time, and its overall mean includes Rust and C.

```sh
study=docs/evaluations/2026-12-16-native-performance
cargo bench-zydeco compare "$study/baseline-large.json" "$study/optimized-large.json"
git show "b009ddc9:$study/README.md"
```

For a fresh measurement on the current checkout, run one workload as follows.
Omit `--workload memory-functors/typed-array-view` to measure the current suite.
Check workload sources and inputs before comparing across revisions.

```sh
set -eu
mkdir -p target
out=$(mktemp -d "$PWD/target/native-bench.XXXXXXXX")
cargo bench-zydeco run --scale large --toolchains zydeco-exe,rustc,cc \
  --workload memory-functors/typed-array-view --warmup 1 --samples 7 --save "$out/current.json"
printf 'New sample in %s/current.json\n' "$out"
```

## Stream allocation by SPS fragment

On December 18 we held the `local` representation
and [pull stream](../../../bench/suites/control-codata/codata-streams/codata.zy) input `500` fixed.
Adding only `specialize` between two rounds of `normalize,localize` reproduced the default allocation reduction
for `br` and `dup`.
Neither middle pass changed `full` on this input.
Comparing fragments under the default plan alone therefore mixes stack placement with eligibility for
[specialization](../../references/compiler/src/sps/normalization-and-demand.md#coinductive-call-pattern-specialization).

Each cell counts allocated bytes for one native process.
All 18 runs printed `188500` with zero collections.

| SPS plan | Branch join (`br`) | Duplicating (`dup`) | Full (`full`) |
| --- | ---: | ---: | ---: |
| `none` | 240,864 | 240,864 | 240,864 |
| `normalize` | 146,312 | 146,312 | 146,312 |
| Two rounds of `normalize,localize` | 82,216 | 82,216 | 82,216 |
| Insert `specialize` between rounds | 144 | 144 | 82,216 |
| Insert `contify` between rounds | 82,216 | 82,216 | 82,216 |
| `default` (insert both, in that order) | 144 | 144 | 82,216 |

Commit `54830175` matches all five recorded trees (`lang`, `cli/src`, `runtime`, `lib/std` and the workload).
From the repository root, run the debug CLI with verification in a temporary archive using Bash.
Inspect `allocated_bytes` and `collections` in the resulting JSON files.

```sh
set -eo pipefail
mkdir -p target
work=$(mktemp -d "$PWD/target/codata.XXXXXXXX")
git archive 54830175 | tar -xf - -C "$work"
(
  cd "$work"
  cargo build --locked --bin zydeco --target-dir target
  src=bench/suites/control-codata/codata-streams/codata.zy
  out="$work/target"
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
)
printf 'Metrics in %s/target\n' "$work"
```
