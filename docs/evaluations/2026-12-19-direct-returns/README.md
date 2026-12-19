# Direct returns to a single matching continuation

The [prior experiment](../2026-12-19-return-costs/README.md) replaced an indirect return
when all producers resume one known continuation.
This study compares the production implementation (`0a804eb0`) with its parent (`3518089a`).
Both compilers split the same eligible constructor results into a tag and a payload.
Only the way to reach the receiving code changes.

## Which transfers change

Both backends rely on a
[shared proof](../../references/compiler/src/representation-and-scalar-regions.md#constructor-results-from-callbacks).
It counts literal continuation packages across all calls to a nonrecursive wrapper or at a single host call.
A selected group with one package and one binding of its block label associates each returned constructor occurrence
with that label.
The opened code is a variable whose only use is the transfer.
Native and Wasm still consume the code word and preserve the entire residual stack, including the environment.
The direct tail call replaces the final indirect dispatch.
The original callback still runs.

A second call site keeps dynamic dispatch even when both callers can receive a split constructor.
Recursive wrappers, forwarded code variables and escaping results supply no static destination.
`Boxed` and `Direct` keep the original single-word protocol.
`Local` and `Shared` can select this optimization.

The [source test](../../../lib/tests/core/callback-constructor-return.zy) checks both effect traces
and distinguishes the environments of two callers by subtraction.
It also unwinds a recursive computation and invokes two dynamically selected thunks.
Interpreter, Native and Wasm agreed on the result.
The [multiple caller test](../../../lang/tests/tests/suite/core.rs) checks that two split exits have no direct target.
The [Wasm emitter tests](../../../lang/wasm-sps/src/emit.rs) validate the destination index of both success
and failure exits and the indirect fallback for recursive wrappers and repackaged receivers.
Partial match failure
and managed argument payloads retain their [runtime checks](../../../lang/tests/tests/suite/partial.rs).

## Emitted transfers

The following counts cover whole clock artifacts. They are static instruction counts.
On macOS arm64, `otool -tvV` provides `b` and `br` counts in generated objects, including unrelated branches.
For Wasm, `wasmparser` 0.259.0 counts `ReturnCall` and `ReturnCallIndirect` in every code body of each linked module.
The scanner and the string operations compile as two separate programs.
Both splits and append use the same string program.

| Program | Native `b` | Native `br` | Wasm `return_call` | Wasm `return_call_indirect` |
| --- | ---: | ---: | ---: | ---: |
| scan | 560 → 562 | 219 → 217 | 60 → 62 | 192 → 190 |
| strings | 622 → 626 | 236 → 232 | 64 → 68 | 187 → 183 |

Both baseline objects and both linked baseline modules matched the prior clock artifacts byte for byte.
The production Native objects also matched the experimental direct variant.
The production Wasm emitter skips reading the target variable on the direct path.
The prototype emitted that read and a drop.
The [previous event counts](../2026-12-19-return-costs/events.tsv) predict 45,056 direct transfers per scan,
32,768 per `split_at`, and 12,544 per `split_once` at 256 B. Append never took these edges in that census.
These are prior dynamic measurements.
The fresh static counts above verify that the changes reached the binaries.

## Paired intervals

Both release builds use branch-join SPS, local representation, the default pass sequence and pass verification.
The [same harness](../2026-12-19-whole-string/measure.py) builds an input of 65,536 bytes
for each scan, split or append batch.
All arguments and standard output are checked. Wasmtime enables tail calls.
After one discarded round, 36 rounds shuffle workloads, backends and modes.
Revision order alternates.
Each variant runs with zero work first in half of the rounds and active work first in the other half.

The clock interval runs from the first argument lookup to the first integer write.
Each active interval is adjusted by its own zero-work control before pairing.
The percentage compares the two net medians.
Savings are the median of within-round differences (indirect minus direct),
with a two-sided order-statistic interval of at least 95% nominal coverage for independent pairs.
Positive savings favor direct returns. Wins count positive paired savings.
Process medians are independent clean active runs including startup.
The [durations](times.tsv) describe one host.
Serial dependence and multiple comparisons limit inference.

| Backend | Operation | Width (B) | Net µs, before → after | Reduction | Paired saving µs [interval] | Wins / 36 | Clean ms, before → after |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Native | `append` | 64 | 140.04 → 134.85 | +3.70% | +2.17 [-0.08, +5.62] | 23 | 2.975 → 3.027 |
| Native | `append` | 256 | 60.27 → 62.90 | -4.35% | -0.60 [-3.83, +2.46] | 17 | 2.968 → 2.977 |
| Native | `split_at` | 64 | 623.56 → 610.15 | +2.15% | +11.75 [+2.88, +19.79] | 24 | 3.536 → 3.486 |
| Native | `split_at` | 256 | 436.79 → 427.35 | +2.16% | +10.00 [+6.88, +15.54] | 28 | 3.413 → 3.304 |
| Native | `split_once` | 64 | 1176.88 → 1169.44 | +0.63% | +6.23 [-4.54, +15.00] | 22 | 4.036 → 4.138 |
| Native | `split_once` | 256 | 935.29 → 939.35 | -0.43% | -2.77 [-9.75, +7.75] | 17 | 3.887 → 3.884 |
| Native | `scan` | 8 | 1984.21 → 1953.33 | +1.56% | +26.13 [+13.00, +36.92] | 30 | 5.164 → 5.057 |
| Native | `scan` | 128 | 1663.36 → 1647.10 | +0.98% | +12.94 [+0.67, +28.75] | 24 | 4.803 → 4.811 |
| Native | `scan` | 800 | 1643.67 → 1619.08 | +1.50% | +29.58 [+12.25, +41.54] | 26 | 4.742 → 4.825 |
| Wasm | `append` | 64 | 899.46 → 901.40 | -0.22% | -3.58 [-8.71, +5.92] | 16 | 25.076 → 25.278 |
| Wasm | `append` | 256 | 245.48 → 248.90 | -1.39% | -2.69 [-8.17, -0.25] | 12 | 24.582 → 24.527 |
| Wasm | `split_at` | 64 | 5491.88 → 5429.94 | +1.13% | +41.15 [+26.79, +91.46] | 28 | 29.747 → 29.965 |
| Wasm | `split_at` | 256 | 4176.94 → 4125.10 | +1.24% | +43.62 [-4.71, +100.92] | 22 | 28.365 → 28.504 |
| Wasm | `split_once` | 64 | 9466.17 → 9478.81 | -0.13% | +0.65 [-24.42, +25.33] | 18 | 34.084 → 34.203 |
| Wasm | `split_once` | 256 | 7905.52 → 7876.06 | +0.37% | +30.75 [-4.96, +57.46] | 23 | 32.292 → 32.435 |
| Wasm | `scan` | 8 | 17613.83 → 17614.04 | <0.01% slower | -5.02 [-40.21, +61.71] | 17 | 42.348 → 42.477 |
| Wasm | `scan` | 128 | 15440.46 → 15466.50 | -0.17% | -26.69 [-100.33, +58.92] | 16 | 39.926 → 40.041 |
| Wasm | `scan` | 800 | 15323.52 → 15313.60 | +0.06% | +22.27 [-21.21, +77.96] | 21 | 39.803 → 40.236 |

The [72 counter rows](counters.tsv) match the archived split counters field by field, excluding only revision names.
This includes managed allocation, collections, copied bytes, stack growth,
host operation counts and published output sizes.
Native heap measurements also agree with the clean binaries.

Native `split_at` improved by about 2.2% at both widths.
Native scan savings were positive across all windows, with the lower endpoint at 128 B close to zero.
Both backends’ `split_once` intervals and all Wasm scan intervals include zero.
These data do not establish a uniform latency reduction.
Startup and process creation can dominate the clean runs.
For example, the 128 B Native scan improved in net time while its process median changed from 4.803 to 4.811 ms.

## Wasm follow-up

In the main comparison Wasm `append` at 256 B slowed by 1.39%, with a paired interval just below zero.
The 256 B `split_at` interval also crossed zero despite a positive median.
We chose an independent follow-up after seeing these results.
The [confirmation run](confirm.tsv) uses the same binaries, a separate random schedule,
three blocks of 32 timed rounds, and a warm-up before each block.
Each round shuffles both split widths, the 256 B append comparison
and the direct append binary paired with itself (A/A).
Slot order and active-first order are balanced.
We retain both experiments separately.

| Wasm case | Width (B) | Net µs, first → second | Paired saving µs [interval] | Block medians (µs) | Wins / 96 |
| --- | ---: | ---: | ---: | ---: | ---: |
| `append` | 256 | 246.42 → 247.06 | -0.63 [-5.04, 2.92] | 0.10, 1.15, -3.58 | 46 |
| `append` A/A | 256 | 248.27 → 247.10 | 1.31 [-1.38, 4.12] | -2.17, 5.17, 2.48 | 51 |
| `split_at` | 64 | 5483.65 → 5441.06 | 38.06 [24.33, 58.75] | 29.87, 29.54, 49.71 | 68 |
| `split_at` | 256 | 4187.35 → 4132.63 | 50.85 [33.58, 63.38] | 43.27, 53.52, 53.81 | 71 |

Both split widths improved in each block.
The direct build won 68/96 and 71/96 paired comparisons, respectively.
For 256 B append, the estimated saving was −0.63 µs.
Its interval and the A/A interval both include zero.
These data support a reproducible split gain.
The initial append slowdown did not recur consistently.
A small effect of code layout or the host environment remains possible.

## Reproduction

The host was an Apple M5 Pro with 48 GiB on macOS 27.2.1 arm64.
Versions were Rust 1.100.0, Wasmtime 51.0.1 and Python 3.15.2.
Python 3.11 or newer suffices for the offline check.
For fresh builds use the repository toolchain, `wasm32-wasip1`, Wasmtime and both Git revisions.
Run the [driver](paired.py) from the repository root.

```sh
driver=docs/evaluations/2026-12-19-direct-returns/paired.py
python3 -B "$driver" check
mkdir -p target
export STUDY_DIR="$(mktemp -d "$PWD/target/direct.XXXXXXXX")"
python3 -B "$driver" build
python3 -B "$driver" measure
python3 -B "$driver" check --results "$STUDY_DIR/results"
python3 -B docs/evaluations/2026-12-19-direct-returns/confirm.py measure
python3 -B docs/evaluations/2026-12-19-direct-returns/confirm.py check --results "$STUDY_DIR/results"
```

For the archived follow-up run `python3 -B docs/evaluations/2026-12-19-direct-returns/confirm.py check`.
The [follow-up script](confirm.py) verifies the recorded order against the seeded schedule.
