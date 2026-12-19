# Return stack costs and the Wasm append control

[The callback experiment](../2026-12-19-callback-returns/README.md) at `4f481c8a` measured the net effect
of eliminating constructor allocations.
This follow-up separates the extra stack traffic from the cost of reaching a continuation.
All variants live in disposable archives.
The production compiler and ABI are unchanged.

## Dynamic counts

The [event table](events.tsv) covers both targets and every original input.
Each row below describes either backend per 65,536 input bytes after subtracting the zero-work run.
Counts cover only selected constructor returns between the callback or early exit and its receiving match.
Calls into callbacks, later calls in an arm, and ordinary unmatched continuations are outside this boundary.

| Operation | Width (B) | Added pushes | Added pops | Indirect returns before and after | Single destination |
| --- | ---: | ---: | ---: | ---: | ---: |
| `scan` | 8, 128, 800 | 110,592 | 110,592 | 110,592 | 45,056 |
| `split_at` | 64 | 33,792 | 33,792 | 33,792 | 32,768 |
| `split_at` | 256 | 33,024 | 33,024 | 33,024 | 32,768 |
| `split_once` | 64 | 49,152 | 49,152 | 49,152 | 13,312 |
| `split_once` | 256 | 46,080 | 46,080 | 46,080 | 12,544 |
| `append` | 64, 256 | 0 | 0 | 0 | 0 |

The previous single-word layout passes an object pointer or an immediate.
The split layout passes a tagged index and one payload word.
The scanner therefore adds 884,736 bytes in each direction (1.6875 MiB together).
These are logical stack accesses.
Cache behavior, instruction fusion and stack reuse determine physical traffic.
Native checks capacity once for the entire prefix.
Wasm issues a push and pop helper call per extra word.

The [isolated emitter patch](transport.patch) marks tag sends, continuation entries,
tag reads, matches and tail transfers.
The event variants share the same eligibility analysis.
`one` forces ordinary heap construction and matching at those exact sites.
`split` uses the current layout. `direct` changes only transfers with a unique receiving label.
The probe counts code paths using the prior study’s integer output hook.
The hook and its atomic counters are removed before building timed programs.
All 108 executions checked output.
The number of entries equals the number of matches and the sum of direct and indirect transfers.
Multiplying entries by 24 Native or 16 Wasm bytes exactly recovers the original allocation deltas.

## Time per selected return

Each of 36 measured rounds runs six Native and nine Wasm clock-only variants with the same output oracle.
A warm-up round precedes them. The order of targets and inputs is shuffled.
Variants rotate through all positions, each with equal numbers of active-first and control-first pairs.
The baseline Native objects and linked Wasm modules for both programs were byte-identical to the original split build.
The [raw intervals](transport.tsv) start at argument lookup and end before the first integer write.
The analysis subtracts the empty run within each variant and round before taking paired differences.

| Contrast | Estimate | Included work |
| --- | --- | --- |
| `storeN − base` | Added push | Push N duplicate tags and skip those words by adjusting the receiving stack depth once. |
| `readN − storeN` | Added pop and use | Replace that skip with N ordinary pops and bitwise OR each duplicate into the tag to keep the loads live. |
| `loadN − split` | Combined | Push, pop and consume N extra words per selected return. |
| `split − direct` | Indirect dispatch premium | Keep both words and change only a proven single-destination tail transfer to a direct tail call. |

All duplicate tags are identical. Their OR preserves the tag.
The destination receives exactly the original payload, environment and suffix.
The first three contrasts divide by N times the return count.
The last divides by the number of changed transfers.
On Wasm the last contrast includes case table lookup and indirect call checks.
On Native it includes any changes in target preparation and branch prediction.
It measures the difference from a direct transfer, with the cost of the direct transfer still present.

A transfer becomes direct in the experiment only when the entire group
of returns has exactly one visible continuation package.
This tests 40.7% of the scan returns, 99.2% of `split_at` returns and 27.2% of `split_once` returns at the timed widths.
The callback still executes. Its captured environment and the receiver’s entry sequence are unchanged.

Native uses `split` as the base and `loadN` as `readN`.
Wasm maintains a checked vector length in addition to the depth in the generated code.
A warm-up rejected an initial attempt to adjust only the local depth.
No time samples from that attempt were used.
The [Wasm batch helper](batch.patch) checks the incoming depth, returns the top tag and truncates the vector
by the number of redundant tags encoded in the high half of the depth.
Only the diagnostic variants `batch` (base), `storeN` and `readN` use this helper.
Its handling of skipped slots and stack depth is included in the push estimate.
We also record `readN − batch` to measure the full pair under that same helper.
The ordinary `loadN − split` and `split − direct` comparisons both use the original runtime.

The estimates below are medians in ns per changed operation.
Brackets give two-sided order-statistic intervals with at least 95% nominal coverage
for independent pairs, using the binomial sign distribution.
All timings come from one host. Serial correlation and code layout can affect these intervals.
They are descriptive and uncorrected for multiple comparisons.
A negative estimate means the more elaborate version ran faster.
The push contrast includes skipping slots, the pop contrast includes an OR,
and code generation can combine adjacent operations.
Medians of differences need not add. These estimates are marginal costs in the tested programs.
Individual instructions can overlap.

### Stack accesses

Widths are 128 B for scan and 256 B for both splits.
N indicates the number of duplicates added to the real tag.
N = 1 is the nearest marginal experiment. N = 4 amplifies small changes and can expose nonlinearity.
The last column uses the ordinary runtime on both backends.

| Backend | Operation | N | Push + skip (ns) | Pop + OR (ns) | Pair, same helper (ns) | Pair, ordinary (ns) |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| Native | `scan` | 1 | 0.081 [0.014, 0.179] | 0.221 [0.052, 0.276] | 0.293 [0.190, 0.390] | 0.293 [0.190, 0.390] |
| Native | `scan` | 4 | 0.007 [-0.022, 0.031] | 0.160 [0.139, 0.182] | 0.154 [0.124, 0.189] | 0.154 [0.124, 0.189] |
| Native | `split_at` | 1 | 0.048 [-0.028, 0.172] | 0.116 [0.008, 0.256] | 0.214 [0.103, 0.404] | 0.214 [0.103, 0.404] |
| Native | `split_at` | 4 | 0.057 [0.028, 0.079] | 0.055 [0.030, 0.106] | 0.121 [0.101, 0.139] | 0.121 [0.101, 0.139] |
| Native | `split_once` | 1 | 0.312 [0.115, 0.386] | 0.190 [0.048, 0.335] | 0.434 [0.353, 0.609] | 0.434 [0.353, 0.609] |
| Native | `split_once` | 4 | 0.112 [0.073, 0.141] | 0.143 [0.116, 0.198] | 0.239 [0.214, 0.273] | 0.239 [0.214, 0.273] |
| Wasm | `scan` | 1 | 2.254 [1.857, 2.683] | 1.822 [1.572, 2.111] | 4.172 [3.797, 4.360] | 5.049 [4.492, 5.439] |
| Wasm | `scan` | 4 | 2.472 [2.417, 2.549] | 1.412 [1.338, 1.467] | 3.877 [3.793, 3.916] | 4.143 [4.063, 4.316] |
| Wasm | `split_at` | 1 | 1.474 [0.896, 2.007] | 1.917 [1.559, 2.199] | 3.428 [2.764, 3.909] | 3.672 [3.263, 4.299] |
| Wasm | `split_at` | 4 | 2.097 [1.952, 2.262] | 1.434 [1.344, 1.514] | 3.574 [3.421, 3.667] | 3.433 [3.301, 3.538] |
| Wasm | `split_once` | 1 | 3.163 [2.781, 3.777] | 1.516 [0.947, 1.835] | 4.694 [4.310, 5.307] | 5.225 [4.544, 5.630] |
| Wasm | `split_once` | 4 | 2.467 [2.407, 2.608] | 1.457 [1.324, 1.528] | 3.941 [3.791, 4.119] | 4.042 [3.970, 4.136] |

For scan, one more tag in the ordinary runtime cost 32.4 µs on Native and 558.4 µs on Wasm per batch.
These are 1.95% and 3.63% of the same run’s split medians (1,662.1 and 15,394.8 µs).
The Wasm helper measures 4.172 ns for the pair versus 5.049 ns with the ordinary runtime.
Treat the individual push and pop estimates as approximate.
The four-word results also show that per-word costs depend on the prefix width.
The experiment adds a word to an already split return.
It cannot measure the original tag in isolation by deleting it, since doing
so would also change the representation available to the match.

### Indirect transfers

Positive values indicate how much time direct transfers save.
Only proven single destinations contribute to the denominator.
Other indirect transfers continue to run in both versions.

| Backend | Operation | Changed transfers | Premium per transfer (ns) | Saved per batch (µs) |
| --- | --- | ---: | ---: | ---: |
| Native | `scan` | 45,056 | 0.499 [0.227, 0.792] | 22.500 [10.249, 35.668] |
| Native | `split_at` | 32,768 | 0.358 [0.122, 0.430] | 11.729 [4.001, 14.085] |
| Native | `split_once` | 12,544 | 0.071 [-0.631, 0.578] | 0.896 [-7.917, 7.249] |
| Wasm | `scan` | 45,056 | -0.675 [-2.153, 1.727] | -30.396 [-97.001, 77.791] |
| Wasm | `split_at` | 32,768 | 1.628 [1.424, 2.068] | 53.354 [46.667, 67.751] |
| Wasm | `split_once` | 12,544 | 1.550 [-0.003, 2.375] | 19.439 [-0.041, 29.791] |

The clearest common gain is `split_at`. Direct transfers won 28/36 rounds on Native and 34/36 on Wasm.
For scan, the direct path won 29/36 rounds on Native and 16/36 on Wasm.
The Wasm scan interval spans both losses and gains.
Both `split_once` intervals include zero.
These observations give no basis for charging an extra indirect branch to constructor elimination
or predicting a universal gain from direct calls.

## Wasm append control

The original `strings` modules were rerun in three independent schedules
of 32 measured rounds with one warm-up per schedule.
Both widths use the same inputs and the same Wasmtime clock interval as the original study.
The [new intervals](append.tsv) include an A/A test running the split module
in both slots and a longer run of 2,048 appends instead of 256.
The longer run processes 512 KiB. Order alternates across variants and between active and empty runs.
The four comparisons are shuffled within each round.

| Width, workload | First median (µs) | Second median (µs) | Paired second − first (µs) | Second faster |
| --- | ---: | ---: | ---: | ---: |
| 256 B, original K vs split | 248.000 | 257.104 | +8.145 [1.708, 17.417] | 2/12 |
| 256 B, K vs split | 247.084 | 246.604 | −0.292 [−2.874, 2.375] | 51/96 |
| 256 B, split vs itself | 245.479 | 247.688 | +0.812 [−2.541, 6.042] | 46/96 |
| 256 B, K vs split, 8× work | 1,945.271 | 1,939.792 | −7.749 [−23.126, 1.876] | 54/96 |
| 64 B, K vs split | 900.958 | 902.709 | −1.500 [−5.541, 3.875] | 51/96 |

The first two numeric columns are medians of net times.
The paired column takes the median after subtraction, so the values need not coincide.
At 256 B the three new block medians were −2.666, −0.396 and +1.416 µs.
With K first the paired median was +0.229 µs, and with split first it was −1.271 µs.
The original 3.7% increase in the ratio of medians did not recur.
Both the A/A and longer workload intervals span zero.
The event counts also exclude a direct cost from these selected returns on the append path.
Layout effects elsewhere in the same binary and execution noise remain possible.
These measurements do not identify a cause for the original change.

## Reproduction

Run at the repository root with Python 3.11 or newer.
Checking the saved data needs only the repository and Python.
Rebuilding additionally requires the toolchain for the [baseline](../2026-12-19-callback-returns/README.md),
the `wasm32-wasip1` target and Wasmtime with tail calls.
Measurements used the same Apple M5 Pro, 48 GiB, macOS 27.2.1 arm64, Rust 1.100.0, Python 3.15.2 and Wasmtime 51.0.1.

```sh
study=docs/evaluations/2026-12-19-return-costs
python3 -B "$study/summarize.py"
mkdir -p target
export STUDY_DIR="$(mktemp -d "$PWD/target/pairs.XXXXXXXX")"
export RETURN_DIR="$(mktemp -d "$PWD/target/returns.XXXXXXXX")"
python3 -B docs/evaluations/2026-12-19-callback-returns/study.py build
python3 -B "$study/experiment.py" append
python3 -B "$study/experiment.py" build
python3 -B "$study/experiment.py" census
python3 -B "$study/experiment.py" transport
python3 -B "$study/summarize.py" "$RETURN_DIR/results"
```

The [driver](experiment.py) accepts `PAIR_DIR` to reuse an existing baseline artifact tree for `append`, as in this run.
When reusing a pair, omit its build command.
Use fresh directories for new builds. The [checker](summarize.py) verifies completeness,
ordering fields and dynamic counts against the original allocation counters.
It recomputes all contrasts, including the original 12 append rounds.
