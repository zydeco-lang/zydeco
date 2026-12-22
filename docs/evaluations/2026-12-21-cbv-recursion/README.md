# Checking recursive CBV bindings and programs

On December 21, 2026 we compared `f1292809` with `a6c2ac51` on generated bindings
and [repository programs](../../../lib/tests/cbv).
Reusing the [checked function signature](../../../lang/statics/src/check/term/cbv/terms.rs#L440-L457)
saved one `Thk` application per recursive binding in every isolated block.
The complete programs showed little evidence of a repeatable speedup.

| Recursive inputs | Type nodes before → after | Paired time change, median [Q1, Q3] |
| --- | ---: | ---: |
| 18 generated cases | 26,460 → 24,984 (5.58% fewer) | −1.19% [−3.72%, +0.80%] |
| 7 complete programs | 31,059 → 31,028 (0.10% fewer) | −0.22% [−2.36%, +3.06%] |
| 24 isolated blocks | 2,768 → 2,740 (1.01% fewer) | −0.14% [−0.90%, +0.61%] |

For `N` generated functions that call themselves with two swapped integer arguments,
the counts fit `26 + 17N` → `26 + 16N` for both `let fix` and explicit `let !` under `in` and `that`.
Scaling the [polymorphically recursive example](../../../lib/tests/cbv/recursion.zy#L289)
separately gave `56 + 44N` → `56 + 43N`.
Ordinary function controls kept the same node counts.

Node totals count one check per input. The two repository rows overlap.
Each complete program includes its own imports.
The three isolated walks in [effects-on-data](../../../lib/tests/cbv/effects-on-data.zy) saved three nodes together,
while the whole program saved six.
The counts do not isolate individual steps of monadic translation.

The middle half of paired changes included zero for all seven programs.
The pooled median was −0.67% with the older binary first and +0.41% with the newer one first.
The revisions also changed binding lowering and continuation checking.

## Measurement and reproduction

The [block probe](probe.rs) and [program probe](programs/programs.rs) time `Tycker::new`
and `check_source` with fresh storage after resolution.
The latter rechecks the whole import graph.
Neither measures incremental CLI latency or program execution.
`types_pre.len()` counts allocated type IDs including intrinsics.
It does not measure heap bytes. Across 20 rounds we rotated input order and alternated
which release binary ran first on an Apple M5 Pro (macOS 27.2.1 arm64, Rust 1.100.0, Python 3.15.2).
Each pair contributes `100 × (new / old − 1)` using batch medians after five warm-ups.

From the repository root, use Bash and Python 3.10+ to verify [400 generated pairs](pairs.csv)
and [800 program, block and scaling pairs](programs/pairs.csv).
The [program driver](programs/measure.py) selects blocks by line number, so use the original sources.

```sh
set -eo pipefail
study="$PWD/docs/evaluations/2026-12-21-cbv-recursion"
mkdir -p target
work=$(mktemp -d "$PWD/target/cbv-check.XXXXXX")
git archive f1292809 lib/tests/cbv | tar -xf - -C "$work"
python3 "$study/measure.py" < "$study/pairs.csv"
(cd "$work" && python3 "$study/programs/measure.py" < "$study/programs/pairs.csv")
```

To collect fresh samples, build both probes for each revision and run both [generated](measure.py)
and repository inputs.
The original reports and data are also available at `bfb1eca0`.

```sh
set -eo pipefail
study="$PWD/docs/evaluations/2026-12-21-cbv-recursion"
mkdir -p target
work=$(mktemp -d "$PWD/target/cbv-check.XXXXXX")
for rev in f1292809 a6c2ac51; do
    src="$work/$rev"
    mkdir "$src"
    git archive "$rev" | tar -xf - -C "$src"
    mkdir -p "$src/lang/statics/examples" "$src/lang/session/src/bin"
    cp "$study/probe.rs" "$src/lang/statics/examples/probe.rs"
    cp "$study/programs/programs.rs" "$src/lang/session/src/bin/programs.rs"
    cargo build --locked --release --manifest-path "$src/Cargo.toml" \
        --target-dir "$src/target" -p zydeco-statics --example probe
    cargo build --locked --release --manifest-path "$src/Cargo.toml" \
        --target-dir "$src/target" -p zydeco-session --bin programs
done
python3 "$study/measure.py" "$work/f1292809/target/release/examples/probe" \
    "$work/a6c2ac51/target/release/examples/probe" > "$work/bindings.csv"
python3 "$study/measure.py" < "$work/bindings.csv"
(
    cd "$work/f1292809"
    python3 "$study/programs/measure.py" "$work" > "$work/programs.csv"
    python3 "$study/programs/measure.py" < "$work/programs.csv"
)
```
