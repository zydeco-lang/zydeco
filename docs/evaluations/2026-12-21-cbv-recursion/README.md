# Checking recursive CBV bindings

On 2026-12-21, `a6c2ac51` allocated exactly one fewer type node per recursive binding
than `f1292809` in all 18 recursive cases.
The two ordinary function controls had identical node counts across revisions.
For 256 two-argument recursive bindings, the count fell from 4,378 to 4,122 (5.85%).

The median paired time change across 360 recursive pairs was −1.19% (middle half −3.72% to +0.80%).
The newer revision was faster in 243 pairs.
The median paired change was negative in 17 of 18 cases.
The middle half of the changes spanned zero in 13 cases.
The 40 control pairs had a median change of +0.58%.
These measurements suggest a small reduction in checking time on this machine.
They give little basis for predicting a speedup for a particular program.

## Samples

The [generator](measure.py) places N sequential bindings in one `@[cbv]` block.
Each has a fresh outer name, from `f0` to `f(N−1)`.
Each recursive body calls its own recursive name. The final expression calls the last function.
We checked the programs without executing them. `I` denotes the intrinsic integer type.
Each row uses either local `in` or lifted `that` throughout.

| Form | First binding before `in` or `that` |
| --- | --- |
| `fix` | `let fix f0 (x : I) (y : I) : I = f0 y x` |
| `explicit` | `let ! f0 : pi (_ : I) (_ : I) . I = fix g => fn x y => g y x` |
| `nat` | `let fix f0 (n : Nat) (x : I) : I = match n \| +Z(_) => x \| +S(k) => f0 k x end` |
| `plain` | `let f0 = fn (x : I) (y : I) => x` |

The two main forms isolate self-application with a single parameter group and no base case.
The `nat` sample adds a recursive data type, pattern matching and a terminating base case.
The `plain` control exercises ordinary function bindings without `fix`.

## Results per complete source

Each arrow runs from `f1292809` to `a6c2ac51`.
Times are medians of 20 batch medians, in microseconds per check.
The last column reports the median and quartiles of `100 × (new / old − 1)` computed within each round.
These paired changes can differ from the change between the two independently calculated time medians.
Negative values indicate faster checks.
Quartiles describe the spread of observations.

| Form | Placement | N | Type nodes | `Thk` applications | Check (µs) | Paired % [Q1, Q3] |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `fix` | `in` | 1 | 43 → 42 | 2 → 1 | 34.5 → 34.1 | -0.4 [-1.4, +0.6] |
| `fix` | `in` | 16 | 298 → 282 | 32 → 16 | 332.7 → 328.5 | -0.6 [-2.8, +0.0] |
| `fix` | `in` | 64 | 1114 → 1050 | 128 → 64 | 1344.7 → 1327.5 | -0.2 [-4.3, +3.1] |
| `fix` | `in` | 256 | 4378 → 4122 | 512 → 256 | 5900.9 → 5960.3 | +0.6 [-2.5, +2.2] |
| `fix` | `that` | 1 | 43 → 42 | 2 → 1 | 35.0 → 34.5 | -2.4 [-3.4, -0.7] |
| `fix` | `that` | 16 | 298 → 282 | 32 → 16 | 337.0 → 332.2 | -1.3 [-3.7, +0.0] |
| `fix` | `that` | 64 | 1114 → 1050 | 128 → 64 | 1347.6 → 1321.2 | -1.4 [-4.0, +0.4] |
| `fix` | `that` | 256 | 4378 → 4122 | 512 → 256 | 6042.4 → 6045.3 | -0.5 [-3.6, +1.8] |
| `explicit` | `in` | 1 | 43 → 42 | 2 → 1 | 32.8 → 32.4 | -1.3 [-2.4, -0.1] |
| `explicit` | `in` | 16 | 298 → 282 | 32 → 16 | 308.6 → 304.3 | -0.7 [-2.9, +0.1] |
| `explicit` | `in` | 64 | 1114 → 1050 | 128 → 64 | 1181.7 → 1179.6 | -1.0 [-2.4, +2.5] |
| `explicit` | `in` | 256 | 4378 → 4122 | 512 → 256 | 5346.6 → 5309.6 | -2.3 [-5.7, +1.8] |
| `explicit` | `that` | 1 | 43 → 42 | 2 → 1 | 33.0 → 32.6 | -1.8 [-2.7, -0.9] |
| `explicit` | `that` | 16 | 298 → 282 | 32 → 16 | 312.5 → 308.3 | -1.6 [-3.8, -0.3] |
| `explicit` | `that` | 64 | 1114 → 1050 | 128 → 64 | 1280.2 → 1232.0 | -3.0 [-5.4, -1.0] |
| `explicit` | `that` | 256 | 4378 → 4122 | 512 → 256 | 5600.0 → 5530.8 | -0.7 [-3.3, +0.8] |
| `nat` | `in` | 64 | 1564 → 1500 | 128 → 64 | 1813.1 → 1812.5 | -1.3 [-4.7, +3.5] |
| `nat` | `that` | 64 | 1564 → 1500 | 128 → 64 | 1871.4 → 1822.6 | -3.1 [-5.8, +2.9] |
| `plain` | `in` | 64 | 474 → 474 | 64 → 64 | 537.9 → 538.8 | +1.5 [-0.5, +2.5] |
| `plain` | `that` | 64 | 474 → 474 | 64 → 64 | 550.0 → 551.5 | +0.3 [-0.5, +1.5] |

For both `fix` and `explicit`, the baseline allocated `26 + 17N` nodes at every sampled size.
The newer revision allocated `26 + 16N` nodes.
The entire difference matches the drop in `Thk` applications. In `f1292809`,
`cbv_fix_continue` built the outer thunk through the [generic constructor](../../../lang/statics/src/construct.rs),
which applies the intrinsic `Thk` to the computation type again.
In `a6c2ac51`, [cbv_fixed_function](../../../lang/statics/src/check/term/cbv/terms.rs)
passes the checked signature directly to the thunk allocator.
The revisions also differ in continuation checking and binding lowering, so the time comparison cannot isolate the cost
of this single allocation.

## Measurement boundary

The [probe](probe.rs) parses and resolves each source once per process,
then times `Tycker::new` and `check_source` together with `Instant`.
Every check starts with fresh static storage.
This includes intrinsic setup, context collection, judgments, normalization, validation and static elaboration.
The timer excludes parsing, resolution, desugaring, inspecting and dropping the returned result, and all I/O.
There is no incremental query reuse.
No compiler pass was modified.

Each check counts `statics.types_pre.len()` in the successful result.
The [type arena](../../../lang/statics/src/arena.rs) appends one slot per allocated `TypeId`
and updates existing slots in place.
The count includes intrinsics and the source prelude.
It measures neither reserved capacity nor heap bytes.
On the first warm-up the probe also counts IDs whose normalized form is an application headed by `Thk`,
and checks that the number of `Fix` computations matches the resolved binding headers and the intended sample.
Type counts were constant across checks and rounds for each source and revision.

We built separate `--release --locked` binaries on an Apple M5 Pro running macOS 27.2.1 (arm64),
using Rust 1.100.0 (0ef1bc386), LLVM 23.1.5 and Python 3.15.2.
Each of 20 rounds ran the two binaries sequentially, alternating which revision ran first.
Both processed the same 20 sources in the same order, rotating by one position per round.
Each source had five warm-ups followed by 101, 31, 15 or 9 timed checks for N = 1, 16, 64 or 256 respectively.
This gives 13,680 timed checks per revision.
The [400 paired records](pairs.csv) store batch medians in nanoseconds.
The pooled summary gives each case and round equal weight.
The samples share a host and process within each batch, and system scheduling and CPU frequency were uncontrolled.

## Reproduction

From the repository root, recompute the tables and verify the allocation differences with Python 3.10 or later.

```sh
study=docs/evaluations/2026-12-21-cbv-recursion
python3 "$study/measure.py" < "$study/pairs.csv"
```

To collect fresh data, run the following in the same shell.
The two Git archives use separate build directories.

```sh
mkdir -p target
work=$(mktemp -d "$PWD/target/cbv-check.XXXXXX")
for rev in f1292809 a6c2ac51; do
    src="$work/$rev"
    mkdir "$src"
    git archive "$rev" | tar -xf - -C "$src"
    mkdir -p "$src/lang/statics/examples"
    cp "$study/probe.rs" "$src/lang/statics/examples/probe.rs"
    cargo build --locked --release --manifest-path "$src/Cargo.toml" \
        --target-dir "$src/target" -p zydeco-statics --example probe
done
python3 "$study/measure.py" "$work/f1292809/target/release/examples/probe" \
    "$work/a6c2ac51/target/release/examples/probe" > "$work/pairs.csv"
python3 "$study/measure.py" < "$work/pairs.csv"
```
