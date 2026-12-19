# Constructor returns across callback boundaries

[Stage K](../2026-12-19-allocation-sites/README.md) removed repeated callback allocations.
A successful callback still allocated an object for a constructor such as `Some(byte)`,
even when the receiving continuation immediately took it apart.
We tested whether the two emitters can carry its tag and payload separately across this boundary.

## Selection and controls

Both backends use the same
[layout analysis](../../references/compiler/src/representation-and-scalar-regions.md#constructor-results-from-callbacks).
It checks the quantified result of the host operation and all concrete callback exits. For a shared nonrecursive
procedure it also checks the early returns and every call site. The choice applies to a whole group. It uses neither
constructor names nor a list of text primitives.

The implementation retains the callback call and the continuation.
A selected return pushes one more tagged word. The continuation pops that tag
before consuming the ordinary result slot as the payload and restoring the saved environment.
A nullary failure supplies unit, so both arms have the same physical width.
This trades heap traffic for stack traffic.
A valid zero, a negative integer and a managed pointer all remain available as payloads.
No extra scalar value is reserved for failure.

The [source regression](../../../lib/tests/core/callback-constructor-return.zy) composes integer narrowing
with scalar validation, reverses the match order, and checks the effect trace `1123456789`.
It exercises zero, a supplementary scalar, a surrogate, overflow, whole-value capture and effectful callbacks.
The [shared procedure test](../../../lang/tests/tests/suite/core.rs) changes one of two callers to reuse the result.
Both callers then keep the old layout.
The [partial match test](../../../lang/tests/tests/suite/partial.rs) checks the selected layout
with a string from the argument vector.
Missing input must produce no output, report `pattern match failed` and exit with status 1.
Both compiled backends satisfy these checks.

## Allocation predictions

The old [site census](../2026-12-19-allocation-sites/sites.tsv) counts the constructor occurrences
that survived K. IDs below refer to the I + J rows of the respective program.
K changed closure storage without renumbering these SPSLow occurrences.
We identified the selected producers before collecting the new runtime counters.

| Program | Operation | SPSLow constructor IDs | Objects removed per 64 KiB batch |
| --- | --- | --- | ---: |
| Scanner | `scan` | 320, 905 | 110,592 at every width |
| Strings | `split_at` | 499, 1580 | 33,792 at 64 B and 33,024 at 256 B |
| Strings | `split_once` | 499, 1801 | 49,152 at 64 B and 46,080 at 256 B |
| Strings | `append` | None in the measured loop | 0 |

For scanning, these are 65,536 byte reads and 45,056 scalar validations.
Each success formerly required a two-word object, plus one header word on Native.
The prediction is a reduction of 2,654,208 Native bytes or 1,769,472 Wasm bytes at each width.
Nullary failures already used immediate tags.

## Paired measurements

K (`81463ddb`) and split returns (`0e42fe06`) use `--sps-fragment br --representation local`,
the default pass sequence and pass verification.
All rows subtract the matching zero-work control. Arrows compare the two builds in this run.
We interleaved each pair, varied variant and control order, and shuffled cases after one warm-up round.
For each of 12 measured rounds, the interval starts at the first argument lookup and ends at the first integer write.
Net time is the median of active minus control intervals.
The ratio divides these medians. Wins count the rounds in which split returns were faster.

| Backend | Operation | Width (B) | Managed B per batch | Saved | Net µs per batch | Ratio | Wins / 12 |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Native | `append` | 64 | 819,200 → 819,200 | 0.0% | 138.7 → 136.6 | 1.02× | 8 |
| Native | `append` | 256 | 253,952 → 253,952 | 0.0% | 62.6 → 61.4 | 1.02× | 6 |
| Native | `split_at` | 64 | 2,883,584 → 2,072,576 | 28.1% | 668.8 → 637.3 | 1.05× | 9 |
| Native | `split_at` | 256 | 1,581,056 → 788,480 | 50.1% | 482.6 → 448.9 | 1.08× | 11 |
| Native | `split_once` | 64 | 4,235,264 → 3,055,616 | 27.9% | 1224.7 → 1201.9 | 1.02× | 6 |
| Native | `split_once` | 256 | 2,877,440 → 1,771,520 | 38.4% | 977.0 → 942.5 | 1.04× | 10 |
| Native | `scan` | 8 | 7,274,496 → 4,620,288 | 36.5% | 2063.2 → 2016.3 | 1.02× | 10 |
| Native | `scan` | 128 | 4,018,176 → 1,363,968 | 66.1% | 1728.8 → 1690.3 | 1.02× | 11 |
| Native | `scan` | 800 | 3,835,856 → 1,181,648 | 69.2% | 1759.3 → 1665.6 | 1.06× | 12 |
| Wasm | `append` | 64 | 614,400 → 614,400 | 0.0% | 907.4 → 903.2 | 1.00× | 5 |
| Wasm | `append` | 256 | 202,752 → 202,752 | 0.0% | 248.0 → 257.1 | 0.96× | 2 |
| Wasm | `split_at` | 64 | 1,990,656 → 1,449,984 | 27.2% | 5608.9 → 5484.6 | 1.02× | 10 |
| Wasm | `split_at` | 256 | 1,087,488 → 559,104 | 48.6% | 4344.3 → 4227.8 | 1.03× | 11 |
| Wasm | `split_once` | 64 | 2,940,928 → 2,154,496 | 26.7% | 9754.2 → 9539.6 | 1.02× | 12 |
| Wasm | `split_once` | 256 | 1,988,608 → 1,251,328 | 37.1% | 8088.1 → 7969.9 | 1.01× | 11 |
| Wasm | `scan` | 8 | 5,177,344 → 3,407,872 | 34.2% | 18096.5 → 17851.1 | 1.01× | 10 |
| Wasm | `scan` | 128 | 2,719,744 → 950,272 | 65.1% | 16012.1 → 15631.5 | 1.02× | 12 |
| Wasm | `scan` | 800 | 2,582,144 → 812,672 | 68.5% | 15910.0 → 15474.2 | 1.03× | 12 |

All 18 allocation differences match the predictions exactly.
Native counts include the GC header, while Wasm counts requests to its linear-memory arena.
Each scan checks 45,056 scalars, checksum 247160772 and zero errors.
Host call counts, scratch traffic and published lengths match K. A second collection
of counters reproduced the entire table byte for byte.
The measurements are cumulative allocations per batch.

For a 128-byte window, Native collections fell from 15 to 5 and bytes moved from 3,288 to 1,152.
No measured Native run needed to grow the explicit stack.
The extra tag still requires a push and a pop.
The 45,056 updates to `(next, hash)` cost 1,081,344 Native bytes and 720,896 Wasm bytes,
about 79% and 76% of the remaining allocation respectively.
The separate tuple materialization in `split_once` remains.

Scan and split medians improved by factors of 1.01 to 1.08.
Some changes were small compared with the variation in the controls.
For Native `split_once` at 64 bytes, only six rounds favored the new layout.
Wasm `append` at 256 bytes took 3.7% longer and won two rounds despite unchanged net allocation.
The measurements do not isolate a cause for that regression.
In clean processes including startup, median time for the 128-byte scan changed from 4.83
to 4.87 ms on Native and from 41.63 to 40.89 ms on Wasm.
The strongest evidence is for lower heap traffic, with no guarantee of lower end-to-end latency.

## Reproduction

The [driver](study.py) uses the [previous build harness](../2026-12-19-allocation-sites/profile_sites.py)
and the [same input generator, control and output oracle](../2026-12-19-whole-string/measure.py).
The host was an Apple M5 Pro with 48 GiB, macOS 27.2.1 arm64, Rust 1.100.0, Wasmtime 51.0.1 and Python 3.15.2.
Use Python 3.11 or newer for offline checking.
A rebuild additionally requires the repository toolchain, the `wasm32-wasip1` target and Wasmtime with tail calls.

```sh
study=docs/evaluations/2026-12-19-callback-returns/study.py
python3 -B "$study" check
mkdir -p target
export STUDY_DIR="$(mktemp -d "$PWD/target/callback.XXXXXXXX")"
python3 -B "$study" build
python3 -B "$study" measure
python3 -B "$study" check --results "$STUDY_DIR/results"
```

Run at the repository root. `check` without a results path verifies the archived tables.
`count` repeats only the counter collection. `build` uses fresh source archives.
The recorded run reused the clean, instrumented and clocked K executables from the prior experiment
and ran them again alongside freshly built candidates.
The [counters](counters.tsv) and [timings](times.tsv) use the same release settings on each side.
