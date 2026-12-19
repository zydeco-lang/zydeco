# Lowering text queries and copying managed ranges

Bulk copies accounted for most of the improvement in construction.
At 64 bytes, enabling both changes sped up append by **7.03× on Native and 8.36× on Wasm** compared with `b6eb0f7e`.
The two splits improved by 1.66–2.28× at that width.
Removing the read calls alone left allocation unchanged.
Even after eliminating nearly all scan calls, Wasm scanning took about the same time.

## Findings and hypotheses

The [migration measurements](../2026-12-19-whole-string/README.md) isolated three costs.
One 64-byte append caused 74 host operations, including 64 checked reads.
Its result required 128 payload bytes of writes through scratch and 11,288 bytes of Native managed allocation.
Eliminating one copy alone cannot explain or remove that allocation.
The old direct append allocated 80 managed bytes.

Windowed scanning exercises another path. The one-pass scanner beat indexed access
on Native at an 800-byte window, yet used more managed bytes at every measured width.
Counting a single scan as one logical pass does not establish low overhead for its individual scalar operations.

This study keeps the whole-string algorithms in source and tests two changes separately.
Each comparison uses the same scanner algorithm as `b6eb0f7e` and the same input bytes, successful splits, output checks
and zero-work controls as the [original experiment](../2026-12-19-whole-string/README.md#measurement-design).

1. **I — Lower six read operations directly.** The compiled targets can use the existing immutable payload layout
   for byte lengths, byte projection and checked byte lookup.
   Scalar conversion needs tagged-value handling and a full-width validity check.
   Expect fewer host calls for all four workloads. Measure retained allocation costs independently,
   since crossing a continuation boundary can still require an environment.
2. **J — Copy checked byte ranges in bulk.** The library can hand a managed owner,
   offset and length to a synchronous memory operation.
   The destination stays private to the existing builder.
   Expect append to use two range copies regardless of length, and split to copy just its selected ranges.
   This keeps scratch and the checked final import.
   A scan that only consumes a view should see no extra bulk copies after setup.

The safety checks include negative and oversized indices, surrogate code points,
empty ranges, exact endpoints, and failure before any destination write.
Native reads must not carry an interior managed pointer across a collection.
Wasm must reject oversized inputs before converting offsets to 32 bits.

Remaining questions include per-iteration continuation allocation, shared parser input,
direct initialization of managed results, and ownership for growable builders.
Allocation-site measurements are needed before attributing the remaining managed bytes
to a particular compiler transformation.

## Elapsed time

Each cell is the median net **microseconds per 64 KiB batch**.
Width is the combined input size per operation or the scanner window in bytes.
Base is `b6eb0f7e`. I uses [direct text instructions](../../references/compiler/src/builtins-and-foreign-calls.md),
J only uses [bulk copies](../../../lib/std/text/materialize.zy) with the old emitters, and I + J enables both.
Speedup divides the Base time by the I + J time.
Each build uses the same one-pass scanner.

### Native

| Operation and width | Base | I | J only | I + J | Speedup |
| --- | ---: | ---: | ---: | ---: | ---: |
| `append` 64 | 963.1 | 891.7 | 142.5 | 137.1 | 7.03× |
| `append` 256 | 843.0 | 767.9 | 59.9 | 58.1 | 14.50× |
| `split_at` 64 | 1,630.2 | 1,520.6 | 751.7 | 714.2 | 2.28× |
| `split_at` 256 | 1,359.5 | 1,273.5 | 550.8 | 508.2 | 2.68× |
| `split_once` 64 | 2,229.6 | 2,102.2 | 1,380.5 | 1,310.1 | 1.70× |
| `split_once` 256 | 1,950.1 | 1,823.9 | 1,129.2 | 1,067.0 | 1.83× |
| `scan` 8 | 2,366.5 | 2,239.7 | 2,368.2 | 2,293.0 | 1.03× |
| `scan` 128 | 2,069.9 | 1,951.8 | 2,087.7 | 1,931.7 | 1.07× |
| `scan` 800 | 2,046.7 | 1,900.0 | 2,066.3 | 1,899.1 | 1.08× |

### Wasm

| Operation and width | Base | I | J only | I + J | Speedup |
| --- | ---: | ---: | ---: | ---: | ---: |
| `append` 64 | 7,761.8 | 7,662.1 | 942.8 | 928.6 | 8.36× |
| `append` 256 | 7,018.7 | 6,840.1 | 258.1 | 254.5 | 27.58× |
| `split_at` 64 | 13,084.1 | 12,865.2 | 6,177.0 | 6,147.6 | 2.13× |
| `split_at` 256 | 11,665.3 | 11,429.5 | 4,781.6 | 4,798.0 | 2.43× |
| `split_once` 64 | 17,360.1 | 17,126.7 | 10,521.4 | 10,440.3 | 1.66× |
| `split_once` 256 | 15,688.0 | 15,435.5 | 8,846.9 | 8,760.5 | 1.79× |
| `scan` 8 | 19,806.4 | 19,649.9 | 19,788.0 | 19,653.6 | 1.01× |
| `scan` 128 | 17,619.5 | 17,506.9 | 17,692.7 | 17,508.3 | 1.01× |
| `scan` 800 | 17,447.4 | 17,299.1 | 17,544.6 | 17,440.1 | 1.00× |

For 64-byte append on Native, the middle half of paired times fell from 957.1–967.6 µs to 132.5–142.8 µs.
The full-process median fell from 3.95 to 3.02 ms on Native and from 33.54 to 26.61 ms on Wasm.
The older `2fcaf9a2` direct host implementation measured 19.27 µs and 177.65 µs of loop work
in the [earlier run](../2026-12-19-whole-string/README.md#workload-time).
That remains a performance gap. The historical numbers were collected separately and do not enter the speedup ratios.

For 128-byte scans, Native went from 2,069.9 to 1,931.7 µs.
On Wasm the difference was 0.6%, with quartiles of 17,571.7–17,775.5 µs and 17,357.5–17,524.8 µs.
At 800 bytes the Wasm intervals overlap and the medians differ by less than 0.1%.
These data give little reason to expect further large scanning gains from reducing host entries alone.
Locating allocations and measuring the continuation and scalar decoding paths would help decide where to optimize.

## Allocation and copying

Direct lowering alone left managed bytes unchanged in every case.
The J-only and I + J builds also matched each other exactly.
Arrows below compare **without → with bulk copies**, in cumulative managed bytes per batch.
The payload column is constant across all four builds.
It includes both scratch writes and publication.

| Operation and width | Native B | Wasm B | Payload written B | Bulk bytes in J |
| --- | ---: | ---: | ---: | ---: |
| `append` 64 | 11,558,912 → 917,504 | 8,658,944 → 679,936 | 131,072 | 65,536 |
| `append` 256 | 10,803,200 → 278,528 | 8,112,128 → 219,136 | 131,072 | 65,536 |
| `split_at` 64 | 15,171,584 → 4,702,208 | 11,083,776 → 3,203,072 | 131,072 | 65,536 |
| `split_at` 256 | 13,697,024 → 3,215,360 | 10,045,440 → 2,177,024 | 131,072 | 65,536 |
| `split_once` 64 | 17,096,704 → 6,791,168 | 12,402,688 → 4,644,864 | 129,024 | 64,512 |
| `split_once` 256 | 15,579,136 → 5,138,432 | 11,333,632 → 3,495,936 | 130,560 | 65,280 |
| `scan` 8 | 12,582,912 → 12,582,912 | 8,716,288 → 8,716,288 | 65,536 | 0 |
| `scan` 128 | 9,326,592 → 9,326,592 | 6,258,688 → 6,258,688 | 65,536 | 0 |
| `scan` 800 | 9,144,272 → 9,144,272 | 6,121,088 → 6,121,088 | 65,536 | 0 |

A 64-byte append now allocates 896 managed bytes on Native and 664 on Wasm, down from 11,288 and 8,456.
The historical Native direct append used 80 managed bytes.
The remaining 816-byte gap per result includes source-level control flow.
These aggregate counters cannot assign it to a particular closure or object.
The new path still writes two payloads.
Dropping the second write requires a separate initialization and publication design
that preserves observable allocation and failure behavior.

Splitting still finds a scalar boundary or delimiter before copying the two ranges.
Bulk movement only addresses the writing phase.
A 128-byte scan allocates the same 9,326,592 Native and 6,258,688 Wasm bytes in all four builds.
The scanner imports its windows once and does no additional range copying after setup.

## Runtime calls per batch

Both targets have the same counts.
The calls include consumption of the output lengths.

| Operation and width | Base | I | J only | I + J |
| --- | ---: | ---: | ---: | ---: |
| `append` 64 | 75,776 | 3,072 | 10,240 | 5,120 |
| `append` 256 | 68,096 | 768 | 2,560 | 1,280 |
| `split_at` 64 | 109,568 | 6,144 | 46,080 | 8,192 |
| `split_at` 256 | 101,120 | 1,536 | 36,096 | 2,048 |
| `split_once` 64 | 138,240 | 6,144 | 75,776 | 8,192 |
| `split_once` 256 | 126,720 | 1,536 | 61,952 | 2,048 |
| `scan` 8 | 180,224 | 8,192 | 180,224 | 8,192 |
| `scan` 128 | 157,184 | 512 | 157,184 | 512 |
| `scan` 800 | 155,894 | 82 | 155,894 | 82 |

One 64-byte append goes from 74 calls to 3 with I alone.
Its loop still visits every byte and threads the result through continuations.
With both changes it makes 5 calls, one each to allocate, import and free, plus two bulk writes.
Host call count alone misses the cost of the loop.
At 128 bytes a scan drops from 157,184 entries to 512, exactly the number of window imports.

`nm -u` on each of the eight clean Native program objects found all six old read symbols in Base and J only,
and none in I and I + J. Only the two builds with J referenced `memory_copy_from_byte_array`.
The test suite also exercised success and failure captures, invalid scalar values, full-width out-of-range indices,
a null zero-length destination, nested windows, and a failed second copy followed by a failed free.

## Reproduction and interpretation

All programs used the [same workload and oracle](../2026-12-19-whole-string/measure.py).
Each row of the results covers 65,536 input bytes.
The microbenchmark checks the sum of result lengths and the operation count.
For content and errors, the [whole-string](../../../lib/tests/std/whole-string.zy),
[byte array](../../../lib/tests/std/byte-array.zy)
and [fault injection](../../../lib/tests/std/str-to-string.zy) tests check observable results separately.
The scanner always checks scalar count, hash and error position.

The [runner](run.py) builds a two-by-two comparison from the same snapshots.

| Label | Direct operations | Bulk copies | Source |
| --- | --- | --- | --- |
| Base | No | No | `b6eb0f7eef0746fb8b82f9a4cb8da4fedeffaa25` |
| I | Yes | No | `76ed043ff07d2d4641b5208c5f66fbf28c800d05` |
| J only | No | Yes | J archive with the original emitters and six runtime functions restored |
| I + J | Yes | Yes | `40b3d678b07850a209c8e6ff6399f160f89a0152` |

`bulk-only` is a generated experimental control.
The script restores the Native and Wasm emitters and Native runtime file from Base.
It reuses the original Wasm runtime with the new copy entry and import.
The unused role classifier stays in the ABI crate.
The J change includes the source writer and the range operation together.
The experiment measures their combined effect.

Each build uses [separate clean, clock and probe programs](../2026-12-19-whole-string/build.py).
The host and toolchain match the [original run](../2026-12-19-whole-string/README.md#reproduction).
We reused its Base binaries and collected fresh samples for all four builds.
For each case, the measurement order follows a balanced Latin square over four rounds.
Each build runs first, second, third and fourth once per cycle and precedes each other build once.
Three cycles balance the order of active and empty runs.
A seeded shuffle changes the order of cases within each round.
The warm-up is excluded.

[times.tsv](times.tsv) contains 3,456 durations in nanoseconds.
The primary metric is the median of 12 within-round active minus control differences,
timed from first argument to first integer output.
This includes loop and result consumption.
Small differences can also include cache, GC and scheduling variation.
The [checker](check.py) prints quartiles and separate clean-process times including startup and Wasmtime loading.

[counters.tsv](counters.tsv) contains 144 diagnostic rows.
The checker verifies invocation arguments and output, cross-target host counts,
scratch sizes, managed publication and the new range bytes.
Counts refer to entries in the Zydeco runtime.
A direct instruction or a continuation jump contributes no host call.
Native bytes count cumulative managed allocation.
Wasm uses aligned arena bytes. Neither measures peak memory.
`array_copy_bytes` counts bytes requested on successful benchmark paths and is already included in scratch.
Blank fields mark operations or metrics absent from a build.
Native collector copying is reported separately.

With Python 3.11 or newer, validate the archived results from the repository root or run the entire comparison
in a fresh directory with the [original prerequisites](../2026-12-19-whole-string/README.md#reproduction).

```sh
set -eu
study=docs/evaluations/2026-12-19-text-lowering
python3 -B "$study/check.py"
mkdir -p target
export STUDY_DIR=$(mktemp -d "$PWD/target/text-lowering.XXXXXXXX")
python3 -B "$study/run.py" build b6eb0f7e
python3 -B "$study/run.py" build 76ed043f
python3 -B "$study/run.py" build 40b3d678 --bulk-only
python3 -B "$study/run.py" build 40b3d678
python3 -B "$study/run.py" count 76ed043f 40b3d678
python3 -B "$study/check.py" "$STUDY_DIR/results" --counts-only
python3 -B "$study/run.py" time 76ed043f 40b3d678
python3 -B "$study/check.py" "$STUDY_DIR/results"
```
