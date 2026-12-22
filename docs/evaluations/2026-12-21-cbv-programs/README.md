# Checking recursive CBV programs

On 2026-12-21 we repeated the [signature reuse experiment](../2026-12-21-cbv-recursion/README.md)
from `3b5d4110` on the [CBV test programs](../../../lib/tests/cbv).
We compared `f1292809` → `a6c2ac51` at two boundaries, the complete program
with its imports and each closed `@[cbv]` block in isolation.
The newer revision consistently allocated fewer type nodes.
The timings give little evidence of a repeatable speedup for these programs.

| Recursive inputs | Type nodes | Reduction | Faster pairs | Median paired time change [Q1, Q3] |
| --- | ---: | ---: | ---: | ---: |
| 7 complete programs | 31,059 → 31,028 | 0.10% | 71/140 | −0.22% [−2.36%, +3.06%] |
| 24 isolated blocks | 2,768 → 2,740 | 1.01% | 254/480 | −0.14% [−0.90%, +0.61%] |

Each total sums one check per input, counting shared imports again for each program.
The two rows measure overlapping code and should be read separately.
Each isolated block saved exactly one type node per `let fix`, including nested bindings and polymorphic recursion.
In all 40 cases the node difference equaled the difference in normalized `Thk` applications.

The middle half of paired changes included zero for 7 of 7 programs and 22 of 24 blocks.
In the program group the median was −0.67% when the older revision ran first and +0.41% when the newer ran first.
Even the two ordinary function controls had a pooled median of −1.61% with unchanged allocation counts.
For isolated recursive blocks the corresponding order split was −0.13% and −0.14%,
with a pooled control median of +0.04%.
These quartiles describe observed variation.
The rounds shared a machine and cases shared a process.

## Complete programs

The first seven programs contain recursive calls, including a divergent branch in a codata observation.
The final three provide comparisons. `effects` declares a fixed function whose body never calls itself,
while `apply` and `polymorphism` use ordinary functions.
The Bindings column counts source `let fix` declarations.
The Fix column counts `Computation::Fix` nodes after checking.
Time columns show the two medians of batch medians.
The final column summarizes within-round changes, so its sign can differ from the change between those two medians.
Negative means faster.

| Program | Bindings | Fix | Type nodes | Thk applications | Check (µs) | Paired % [Q1, Q3] |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| [breadth-first](../../../lib/tests/cbv/breadth-first.zy) | 2 | 2 | 3475 → 3473 | 603 → 601 | 4847.9 → 4829.1 | -0.9 [-2.2, +1.4] |
| [interpreter](../../../lib/tests/cbv/interpreter.zy) | 4 | 4 | 2724 → 2720 | 497 → 493 | 4071.0 → 4222.4 | +2.3 [-2.8, +5.7] |
| [recursion](../../../lib/tests/cbv/recursion.zy) | 13 | 13 | 3256 → 3243 | 588 → 575 | 4852.8 → 4833.7 | -0.8 [-2.4, +3.0] |
| [data](../../../lib/tests/cbv/data.zy) | 4 | 4 | 2784 → 2780 | 532 → 528 | 4161.3 → 4166.6 | +0.4 [-3.5, +2.6] |
| [multi-argument](../../../lib/tests/cbv/multi-argument.zy) | 1 | 1 | 2667 → 2666 | 536 → 535 | 3886.2 → 3970.6 | +0.8 [-1.0, +5.7] |
| [codata](../../../lib/tests/cbv/codata.zy) | 1 | 1 | 2556 → 2555 | 511 → 510 | 3750.1 → 3698.0 | -0.6 [-3.1, +1.3] |
| [effects-on-data](../../../lib/tests/cbv/effects-on-data.zy) | 3 | 9 | 13597 → 13591 | 2230 → 2224 | 12275.4 → 12315.9 | -0.2 [-0.8, +1.3] |
| [effects](../../../lib/tests/cbv/effects.zy) | 1 | 2 | 21080 → 21078 | 4046 → 4044 | 16565.8 → 16516.5 | -0.3 [-1.1, +1.2] |
| [apply](../../../lib/tests/cbv/apply.zy) | 0 | 0 | 2523 → 2523 | 511 → 511 | 3839.7 → 3690.6 | -0.9 [-3.3, +0.7] |
| [polymorphism](../../../lib/tests/cbv/polymorphism.zy) | 0 | 0 | 2725 → 2725 | 547 → 547 | 4049.2 → 4034.6 | -2.2 [-3.3, +0.9] |

The three walks in `effects-on-data` together saved six nodes, compared with three when isolated. The surrounding
monadic translation [lifts fixed computations](../../../lang/statics/src/elaborate/monadic/terms.rs#L594)
and can [build recursive dictionaries](../../../lang/statics/src/elaborate/monadic/nominal.rs#L455).
It also [memoizes type lifts by type ID](../../../lang/statics/src/elaborate/monadic/types.rs#L45).
The measured difference is consistent with reuse carrying through translation.
The counts alone cannot attribute the six saved nodes to individual translation steps.

## Isolated blocks

The links identify the opening line of each `do` statement.
The first 24 blocks contain recursive calls.
They include a queue-based tree traversal, two closure interpreter examples,
a nested pair of functions that call each other, and a function that recurs at `X * X` given `X`.
The last three rows use the same comparison programs as above.

| Block | Bindings | Fix | Type nodes | Thk applications | Check (µs) | Paired % [Q1, Q3] |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| [breadth-first:18](../../../lib/tests/cbv/breadth-first.zy#L18) | 2 | 2 | 999 → 997 | 88 → 86 | 801.6 → 805.9 | +0.6 [+0.2, +0.9] |
| [interpreter:19](../../../lib/tests/cbv/interpreter.zy#L19) | 2 | 2 | 153 → 151 | 4 → 2 | 192.7 → 192.0 | -0.3 [-0.7, +0.1] |
| [interpreter:86](../../../lib/tests/cbv/interpreter.zy#L86) | 2 | 2 | 161 → 159 | 4 → 2 | 203.7 → 203.6 | -0.2 [-0.3, +0.4] |
| [recursion:19](../../../lib/tests/cbv/recursion.zy#L19) | 1 | 1 | 116 → 115 | 2 → 1 | 95.7 → 95.8 | +0.1 [-0.3, +0.8] |
| [recursion:55](../../../lib/tests/cbv/recursion.zy#L55) | 1 | 1 | 71 → 70 | 5 → 4 | 68.4 → 68.1 | -0.3 [-0.8, +0.6] |
| [recursion:76](../../../lib/tests/cbv/recursion.zy#L76) | 1 | 1 | 68 → 67 | 2 → 1 | 62.3 → 62.1 | -0.3 [-1.4, +0.1] |
| [recursion:98](../../../lib/tests/cbv/recursion.zy#L98) | 1 | 1 | 78 → 77 | 2 → 1 | 74.3 → 73.6 | -0.6 [-1.5, -0.5] |
| [recursion:124](../../../lib/tests/cbv/recursion.zy#L124) | 1 | 1 | 70 → 69 | 7 → 6 | 77.3 → 77.2 | -0.2 [-1.2, +0.5] |
| [recursion:145](../../../lib/tests/cbv/recursion.zy#L145) | 1 | 1 | 74 → 73 | 5 → 4 | 71.7 → 71.2 | -0.5 [-1.8, +0.2] |
| [recursion:167](../../../lib/tests/cbv/recursion.zy#L167) | 2 | 2 | 64 → 62 | 4 → 2 | 61.0 → 60.8 | -0.3 [-0.7, +0.2] |
| [recursion:195](../../../lib/tests/cbv/recursion.zy#L195) | 1 | 1 | 68 → 67 | 4 → 3 | 68.2 → 67.9 | -0.3 [-0.9, +0.4] |
| [recursion:219](../../../lib/tests/cbv/recursion.zy#L219) | 1 | 1 | 74 → 73 | 8 → 7 | 65.4 → 65.2 | -0.0 [-1.1, +0.7] |
| [recursion:240](../../../lib/tests/cbv/recursion.zy#L240) | 1 | 1 | 54 → 53 | 2 → 1 | 56.2 → 56.0 | +0.0 [-0.9, +0.6] |
| [recursion:265](../../../lib/tests/cbv/recursion.zy#L265) | 1 | 1 | 69 → 68 | 6 → 5 | 66.6 → 66.3 | -0.3 [-0.9, +0.1] |
| [recursion:289](../../../lib/tests/cbv/recursion.zy#L289) | 1 | 1 | 100 → 99 | 2 → 1 | 76.3 → 76.3 | +0.2 [-1.1, +0.7] |
| [data:57](../../../lib/tests/cbv/data.zy#L57) | 1 | 1 | 51 → 50 | 2 → 1 | 47.1 → 47.1 | -0.0 [-0.6, +0.8] |
| [data:80](../../../lib/tests/cbv/data.zy#L80) | 1 | 1 | 51 → 50 | 2 → 1 | 47.5 → 47.5 | +0.2 [-0.4, +0.6] |
| [data:106](../../../lib/tests/cbv/data.zy#L106) | 1 | 1 | 98 → 97 | 2 → 1 | 77.8 → 77.6 | -0.5 [-1.1, +0.8] |
| [data:160](../../../lib/tests/cbv/data.zy#L160) | 1 | 1 | 60 → 59 | 2 → 1 | 56.6 → 56.4 | -0.8 [-1.1, +0.6] |
| [multi-argument:53](../../../lib/tests/cbv/multi-argument.zy#L53) | 1 | 1 | 52 → 51 | 2 → 1 | 48.6 → 48.5 | +0.0 [-1.3, +0.3] |
| [codata:73](../../../lib/tests/cbv/codata.zy#L73) | 1 | 1 | 49 → 48 | 4 → 3 | 40.6 → 40.5 | -0.1 [-1.0, +0.8] |
| [effects-on-data:26](../../../lib/tests/cbv/effects-on-data.zy#L26) | 1 | 1 | 61 → 60 | 4 → 3 | 60.7 → 60.8 | +0.4 [-0.9, +1.2] |
| [effects-on-data:56](../../../lib/tests/cbv/effects-on-data.zy#L56) | 1 | 1 | 61 → 60 | 4 → 3 | 60.7 → 60.6 | +0.1 [-0.5, +1.1] |
| [effects-on-data:86](../../../lib/tests/cbv/effects-on-data.zy#L86) | 1 | 1 | 66 → 65 | 4 → 3 | 70.9 → 70.8 | +0.0 [-1.7, +0.6] |
| [effects:262](../../../lib/tests/cbv/effects.zy#L262) | 1 | 1 | 42 → 41 | 4 → 3 | 36.1 → 36.0 | -0.1 [-1.6, +1.0] |
| [apply:29](../../../lib/tests/cbv/apply.zy#L29) | 0 | 0 | 35 → 35 | 3 → 3 | 23.5 → 23.6 | +0.3 [-1.2, +1.1] |
| [polymorphism:21](../../../lib/tests/cbv/polymorphism.zy#L21) | 0 | 0 | 66 → 66 | 8 → 8 | 47.4 → 47.3 | -0.1 [-1.2, +1.2] |

## Scaling polymorphic recursion

We extended [the nested data example](../../../lib/tests/cbv/recursion.zy#L289)
to vary the number of checked definitions independently of the input depth.
Each source declares `Nest` once, binds N copies of `pick` with distinct self references,
then calls only the last copy on the original input.
Together with the original N = 1 block, the measured counts fit `56 + 44N` → `56 + 43N`.
At N = 256 this saves 2.26%.
The three generated sizes had a pooled time change of −0.70% [−1.51%, +0.25%] over 60 pairs.
They are excluded from both repository summaries.

| Sample | Bindings | Fix | Type nodes | Thk applications | Check (µs) | Paired % [Q1, Q3] |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| pick-16 | 16 | 16 | 760 → 744 | 32 → 16 | 690.9 → 688.4 | -0.2 [-1.1, +1.0] |
| pick-64 | 64 | 64 | 2872 → 2808 | 128 → 64 | 2692.0 → 2662.4 | -0.9 [-1.6, -0.5] |
| pick-256 | 256 | 256 | 11320 → 11064 | 512 → 256 | 11073.0 → 11007.3 | -0.8 [-1.8, +1.0] |

## Measurement and reproduction

Both probes time `Tycker::new` and `check_source` with fresh static storage,
excluding parsing, resolution, inspection, result destruction and I/O.
The [original probe](../2026-12-21-cbv-recursion/probe.rs) checks each isolated block
after removing its host wrapper, line comments and line breaks.
The [program probe](programs.rs) uses `CompilerSession::analyze` once outside the timer to obtain the resolved graph.
It finds the unique prelude binding for the root file, then rechecks that entire graph, including imported definitions.
This measures a fresh whole-graph check. The CLI can reuse separately checked units.
Neither probe executes the programs or measures CLI latency.

For every successful check the probes verify `statics.types_pre.len()` against the first warm-up.
This counts allocated type IDs, including intrinsics, without measuring heap bytes.
The first warm-up also supplies the `Fix` and `Thk` counts.
All counts were constant across rounds.
The revisions also differ in binding lowering and continuation checking, so changes
in time cannot be attributed solely to [signature reuse](../../../lang/statics/src/check/term/cbv/terms.rs#L456).

The [driver](measure.py) runs three panels separately in table order.
The file panel has 10 programs, the block panel has the first 20 isolated blocks,
and the extra panel has the last seven blocks and three scaled cases.
Each panel runs 20 rounds. The two release binaries run sequentially, alternating which runs first,
with the same input order rotated one place per round.
Each batch starts with five warm-ups, then 9 timed checks for files,
101 for individual blocks and 31, 15 or 9 for 16, 64 or 256 copies.
This gives 57,440 timed checks per revision.
The [800 paired records](pairs.csv) store batch medians in nanoseconds.
Each pair contributes `100 × (new / old − 1)` with equal weight within its group.
Quartiles use inclusive interpolation.

We used an Apple M5 Pro on macOS 27.2.1 (arm64), Rust 1.100.0 (0ef1bc386), LLVM 23.1.5 and Python 3.15.2.
CPU scheduling and frequency were uncontrolled.
The two revisions and `3b5d4110` have identical library sources.
From the repository root with those sources, verify the counts and recompute the tables using Python 3.10 or later.

```sh
study="$PWD/docs/evaluations/2026-12-21-cbv-programs"
python3 "$study/measure.py" < "$study/pairs.csv"
```

To repeat the measurements, build both probes in each archive.
Use the older archive as the working directory for both binaries so the input files and line numbers stay fixed
as the checkout evolves.

```sh
set -eo pipefail
mkdir -p target
work=$(mktemp -d "$PWD/target/cbv-programs.XXXXXX")
for rev in f1292809 a6c2ac51; do
    src="$work/$rev"
    mkdir "$src"
    git archive "$rev" | tar -xf - -C "$src"
    mkdir -p "$src/lang/statics/examples" "$src/lang/session/src/bin"
    cp "$study/../2026-12-21-cbv-recursion/probe.rs" "$src/lang/statics/examples/probe.rs"
    cp "$study/programs.rs" "$src/lang/session/src/bin/programs.rs"
    cargo build --locked --release --manifest-path "$src/Cargo.toml" \
        --target-dir "$src/target" -p zydeco-statics --example probe
    cargo build --locked --release --manifest-path "$src/Cargo.toml" \
        --target-dir "$src/target" -p zydeco-session --bin programs
done
(
    cd "$work/f1292809"
    python3 "$study/measure.py" "$work" > "$work/pairs.csv"
    python3 "$study/measure.py" < "$work/pairs.csv"
)
```
