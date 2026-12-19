# Allocation sites in UTF-8 scans and string splits

[The four earlier configurations](../2026-12-19-text-lowering/README.md) left the same allocation volume
in the scanner even when direct lowering removed almost all host calls.
We counted the executed SPSLow construction sites on both backends to identify the remaining work.
The largest common opportunity was the repeated construction of closed callbacks.
Stage K shares their immutable records across invocations.

## Where the bytes went

The following rows break down the I + J baseline in managed bytes per 65,536 input bytes.
The input column gives the window or string width.
All numbers subtract the matching empty run. Native charges an eight-byte GC header per object.
Wasm counts aligned arena requests. Results include string headers and alignment.
GC relocation and the size of the explicit stack are separate.

| Backend | Operation | B | Closed | Other closures and environments | Constructors | Products | Reified | Results |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Native | `scan` | 8 | 5,308,416 | 2,686,976 | 2,654,208 | 1,736,704 | 0 | 196,608 |
| Native | `scan` | 128 | 5,308,416 | 167,936 | 2,654,208 | 1,122,304 | 0 | 73,728 |
| Native | `scan` | 800 | 5,308,416 | 26,896 | 2,654,208 | 1,087,904 | 0 | 66,848 |
| Native | `split_at` | 64 | 1,818,624 | 1,015,808 | 1,597,440 | 81,920 | 90,112 | 98,304 |
| Native | `split_at` | 256 | 1,634,304 | 253,952 | 1,210,368 | 20,480 | 22,528 | 73,728 |
| Native | `split_once` | 64 | 2,555,904 | 1,015,808 | 2,580,480 | 81,920 | 458,752 | 98,304 |
| Native | `split_once` | 256 | 2,260,992 | 253,952 | 2,119,680 | 20,480 | 409,600 | 73,728 |
| Wasm | `scan` | 8 | 3,538,944 | 2,097,152 | 1,769,472 | 1,179,648 | 0 | 131,072 |
| Wasm | `scan` | 128 | 3,538,944 | 131,072 | 1,769,472 | 749,568 | 0 | 69,632 |
| Wasm | `scan` | 800 | 3,538,944 | 20,992 | 1,769,472 | 725,488 | 0 | 66,192 |
| Wasm | `split_at` | 64 | 1,212,416 | 737,280 | 1,032,192 | 139,264 | 0 | 81,920 |
| Wasm | `split_at` | 256 | 1,089,536 | 184,320 | 798,720 | 34,816 | 0 | 69,632 |
| Wasm | `split_once` | 64 | 1,703,936 | 737,280 | 1,490,944 | 630,784 | 0 | 81,920 |
| Wasm | `split_once` | 256 | 1,507,328 | 184,320 | 1,208,320 | 526,336 | 0 | 69,632 |

### Scanner

For a 128-byte window, the scanner visits 65,536 bytes and decodes 45,056 scalars across 512 windows.
The following identifiers refer to the I + J scanner in the [site counts](sites.tsv).
An identifier is local to its program and revision.

| SPSLow values | What executes | Events per batch | Native B | Wasm B |
| --- | --- | ---: | ---: | ---: |
| 305, 324 | Failure and success callbacks for [byte access](../../../lib/std/data/byte-slice.zy) | 2 × 65,536 | 3,145,728 | 2,097,152 |
| 903, 909 | Failure and success callbacks for [scalar construction](../../../lib/std/text/str.zy) | 2 × 45,056 | 2,162,688 | 1,441,792 |
| 320, 905 | Successful `Some` values returned to the caller | 110,592 | 2,654,208 | 1,769,472 |
| 929 | Updated `(next, hash)` [accumulator](../../../bench/suites/memory-functors/utf8-scanner/scan.zy) | 45,056 | 1,081,344 | 720,896 |

The four callback packages are created before the branch selects a single arm.
At 24 Native bytes or 16 Wasm bytes each, the 221,184 allocations cost more
than all constructors and products combined for this window.
Changing the window count changes setup costs but leaves these four frequencies fixed.
The other 2,560 closure records and 2,048 separate environments cost 167,936 Native bytes or 131,072 Wasm bytes.
These include captured window state and cannot use the unit-environment rule.

The return path is a separate mechanism.
We observed 353,792 evaluations of continuation code values per batch at width 128.
The [call layout](../../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout)
already carries their saved values on the explicit stack.
None of these runs allocated a separate saved tuple.
This leaves stack traffic, branches and calls.
It gives no timing estimate for those instructions.

### Splits

In the 256-byte `split_once` batch, the repeated byte callbacks (484 and 503) execute 33,536 times each.
The scalar callbacks (1799 and 1805) execute 12,544 times each.
Another 2,048 closed records occur outside these four sites.
The search also creates `Some` values for the byte, character, suffix and uncons result.
Native packs multi-field payloads inline. When a consumer needs a standalone pointer,
[the runtime](../../../runtime/clif.rs) copies the fields into a fresh managed tuple.
For this case, 12,800 reifications of three fields account for 409,600 bytes.
Wasm already stores the product separately, so those bytes appear under products.

Under Base and I, the same Native split allocates 4,835,328 bytes of other closure records
and 5,888,000 bytes of separate environments.
J and I + J reduce these to 122,880 and 131,072 bytes by replacing the per-byte output writer.
I alone changes no heap category in any case.
The same holds for J compared with I + J. This isolates the remaining read-side callback cost.

## A general representation change

The [representation rule](../../references/compiler/src/representation-and-scalar-regions.md#static-closure-records)
applies to any residual literal unit-environment closure with a literal closure entry.
No text operation, host function name or callback use pattern participates in the decision.
The same two tagged words work for synchronous calls, escaping values and closures stored in other objects.
Only the allocation moves out of the loop.
This is independent of the [direct publication experiment](../2026-12-19-managed-init/README.md).

The selection criterion was the largest recurring allocation class removable
by a single local representation change across scanning and both splits.
The scanner already avoids saved continuation tuples.
Eliminating `Some` would require a new producer and consumer agreement across branch callbacks.
Splitting the accumulator would affect fewer sites.
Closed records require neither change. The results below compare this choice with the current compiler.
They do not rank unimplemented alternatives by time.

The [mixed closure chain](../../../lib/tests/core/static-closure.zy) stores 12,000 pairs
of closed and capturing callbacks, then invokes each pair.
All four representation policies passed on both targets.
The default Native run performed two collections and moved 524,288 bytes.
The captured integers remained distinct. The interpreter also passed.
Native object tests cover Mach-O and ELF on AArch64 and x86-64.
Native execution was tested on AArch64 macOS.
Wasm object tests cover case references with and without string data.

Static data occupies space even when a branch is cold.
Native emitted 29 records for `main` and 38 for `strings` in the clean objects.
Each is 16 bytes plus relocation metadata. The files shrank by 4,992 and 7,456 bytes respectively.
The linked Wasm modules grew by 242 and 309 bytes.
These are artifact sizes on this host.

## Paired results

K is `81463ddb0a05a36349454b951a78971911b636fa`.
Arrows show I + J → K. The [counter runs](counters.tsv) match the allocation reduction predicted
by the closed column byte for byte in all 18 comparisons.
Host calls, scratch allocation, payload writes and published lengths stayed constant.
Native GC traffic changed separately.
At width 128, scanning went from 35 to 15 collections and from 9,344 to 3,288 bytes moved.

| Backend | Operation | B | Managed B per batch | Saved | Net µs per batch | Ratio | Wins / 12 |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Native | `append` | 64 | 917,504 → 819,200 | 10.7% | 140.4 → 138.6 | 1.01× | 8 |
| Native | `append` | 256 | 278,528 → 253,952 | 8.8% | 58.6 → 59.0 | 0.99× | 6 |
| Native | `split_at` | 64 | 4,702,208 → 2,883,584 | 38.7% | 724.0 → 656.6 | 1.10× | 11 |
| Native | `split_at` | 256 | 3,215,360 → 1,581,056 | 50.8% | 515.4 → 475.6 | 1.08× | 11 |
| Native | `split_once` | 64 | 6,791,168 → 4,235,264 | 37.6% | 1328.2 → 1206.7 | 1.10× | 12 |
| Native | `split_once` | 256 | 5,138,432 → 2,877,440 | 44.0% | 1084.5 → 971.3 | 1.12× | 12 |
| Native | `scan` | 8 | 12,582,912 → 7,274,496 | 42.2% | 2280.0 → 2053.8 | 1.11× | 12 |
| Native | `scan` | 128 | 9,326,592 → 4,018,176 | 56.9% | 1927.5 → 1753.4 | 1.10× | 12 |
| Native | `scan` | 800 | 9,144,272 → 3,835,856 | 58.1% | 1908.5 → 1730.8 | 1.10× | 12 |
| Wasm | `append` | 64 | 679,936 → 614,400 | 9.6% | 927.7 → 903.9 | 1.03× | 9 |
| Wasm | `append` | 256 | 219,136 → 202,752 | 7.5% | 252.6 → 245.1 | 1.03× | 9 |
| Wasm | `split_at` | 64 | 3,203,072 → 1,990,656 | 37.9% | 6190.8 → 5634.8 | 1.10× | 12 |
| Wasm | `split_at` | 256 | 2,177,024 → 1,087,488 | 50.0% | 4788.9 → 4323.7 | 1.11× | 12 |
| Wasm | `split_once` | 64 | 4,644,864 → 2,940,928 | 36.7% | 10519.9 → 9746.0 | 1.08× | 12 |
| Wasm | `split_once` | 256 | 3,495,936 → 1,988,608 | 43.1% | 8807.2 → 8082.1 | 1.09× | 12 |
| Wasm | `scan` | 8 | 8,716,288 → 5,177,344 | 40.6% | 19554.6 → 18093.5 | 1.08× | 12 |
| Wasm | `scan` | 128 | 6,258,688 → 2,719,744 | 56.5% | 17476.0 → 16042.7 | 1.09× | 12 |
| Wasm | `scan` | 800 | 6,121,088 → 2,582,144 | 57.8% | 17455.8 → 15974.5 | 1.09× | 11 |

The [timings](times.tsv) use release builds, `--sps-fragment br --representation local --sps-passes default`
and `--verify-passes`.
Each round randomizes case order and counterbalances variant and control order.
We discarded one warm-up round, then recorded 12 rounds.
Net time is the median of paired active minus control intervals between the first argument lookup
and the first integer write.
Ratio divides the two medians. Wins count rounds with lower net time for K. Clean process timings include startup.
For example, the 128-byte scan changed from 5.15 to 4.98 ms on Native and 42.51 to 41.03 ms on Wasm end to end.

All scan and split cases won at least 11 rounds.
The append control saved fewer bytes and showed little consistent time improvement.
Native 256-byte append won six rounds and its median increased by 0.4 µs.
The remaining 128-byte scanner budget includes 2,654,208 Native bytes of `Some` values
and 1,081,344 bytes of accumulator pairs.
Together they account for 93% of its remaining allocation.
These are candidates for further study.
The measurements do not establish the fraction of elapsed time spent on either.

The host was an Apple M5 Pro with 48 GiB, macOS 27.2.1 arm64, Rust 1.100.0,
Python 3.15.2 and Wasmtime 51.0.1 with tail calls.
The scanner uses the same half-multibyte input and verifies 45,056 scalars, checksum 247160772 and zero errors.
The string microbenchmarks verify aggregate byte lengths and operation counts.
[Content assertions](../../../lib/tests/std/whole-string.zy) run separately on all three engines.

## How to reproduce

The [driver](profile_sites.py) uses the original [workloads and oracle](../2026-12-19-whole-string/measure.py)
and [four-way variant builder](../2026-12-19-text-lowering/run.py).
Use Python 3.11 or newer, the [repository prerequisites](../../../CONTRIBUTING.md),
the `wasm32-wasip1` target and Wasmtime.
Run these commands at the repository root.

```sh
study=docs/evaluations/2026-12-19-allocation-sites
python3 -B "$study/check.py"
mkdir -p target
export STUDY_DIR="$(mktemp -d "$PWD/target/sites.XXXXXXXX")"
python3 -B "$study/profile_sites.py" sites
python3 -B "$study/profile_sites.py" build
python3 -B "$study/profile_sites.py" measure
python3 -B "$study/check.py" "$STUDY_DIR/results"
```

The offline check needs no archived executables. For rebuilding, use a fresh `STUDY_DIR`.
The `sites` action instruments isolated Base (`b6eb0f7e`), I (`76ed043f`),
J (the prior `bulk-only` recipe) and I + J (`542d0d1a`) archives.
`build` creates a separate pair of timing trees for I + J
and K. The recorded comparison reused the existing I + J executables at `40b3d678` and sampled them again.
Only documentation changed between that revision and `542d0d1a`.
The `count` action repeats just the counters.

### Accounting

The [diagnostic patch](sites.patch) records an ID and size for each emitted product,
non-immediate constructor, boxed closure and continuation code value.
Its private copies of the benchmarks use the existing integer-output import with a reserved null continuation
to increment a fixed counter without allocating managed memory.
Only the diagnostics use this convention.
The normal output path and all timed executables are independent.
Runtime reification has its own counters by field count.
The instrumented programs check the same outputs as the timing runs.
Subtract the zero-iteration counters at each site before computing bytes.

`value` is the compiled SPSLow occurrence and `source` its core term provenance when available.
`details` holds constructor names, capture or product variables, an environment ID,
or the environment expansion flag followed by captured variables for a continuation.
The `words` column counts payload words for heap events.
A `continuation` event records code evaluation only.
It carries zero heap words. Separate `saved` events would charge allocated continuation tuples.
Captured values already counted as products retain that classification.
`closed` means the literal unit and code pair. `closure` covers other packages, `environment` their product storage,
and `reified` counts the Native runtime helper independently of the original constructor.

The [checker](check.py) adds the runtime output allocations using successful import counts and published bytes.
All windows are aligned, including the 736-byte final window at width 800.
In `split_once` one byte of padding replaces the omitted delimiter per suffix.
The resulting totals match every historical counter delta.
All 3,544 nonzero site rows reproduced exactly.
Neither the probe nor the tables attribute elapsed time to individual sites.
