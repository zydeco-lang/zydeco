# Whole-string migration costs on Native and Wasm

What changed
when [whole-string operations](../../references/library/src/memory/views-and-buffers.md#whole-string-operations) moved
from host functions into Zydeco?
On this machine the new append and split loops took much longer and allocated more on both targets.
A 64-byte append added **64 checked byte reads** per result.
During scanning, avoiding repeated indexed access won back enough time
to beat the previous Native implementation at an 800-byte window.
Wasm took longer at all three measured widths.

Throughout, arrows run from `2fcaf9a2` to `b6eb0f7e`.
Each side uses its own archived compiler, runtime and standard library.
The [driver](run.sh) pins the full commit IDs. All entries describe a 65,536-byte batch.
Width is the combined input size per operation or the scanner window in bytes.

## Workload time

Each time is the median of 12 paired differences in **microseconds per batch**.
The clock runs from the first argument lookup to the first integer output.
Each pair subtracts a zero-work process with the same setup and equal-length arguments.
A ratio above one means the later revision took longer.

| Workload and width | Native µs | Ratio | Wasm µs | Ratio |
| --- | ---: | ---: | ---: | ---: |
| `append` 64 | 19.27 → 967.27 | 50.20× | 177.65 → 7,776.69 | 43.78× |
| `append` 256 | 7.56 → 835.48 | 110.47× | 49.42 → 6,987.15 | 141.39× |
| `split_at` 64 | 62.46 → 1,613.33 | 25.83× | 278.60 → 12,883.52 | 46.24× |
| `split_at` 256 | 40.81 → 1,340.19 | 32.84× | 84.90 → 11,524.29 | 135.75× |
| `split_once` 64 | 41.77 → 2,236.29 | 53.54× | 280.69 → 17,273.85 | 61.54× |
| `split_once` 256 | 14.37 → 1,943.38 | 135.20× | 79.54 → 15,540.35 | 195.37× |
| `scan` 8 | 829.56 → 2,358.92 | 2.84× | 6,077.75 → 19,541.96 | 3.22× |
| `scan` 128 | 1,547.87 → 2,071.10 | 1.34× | 6,452.31 → 17,437.56 | 2.70× |
| `scan` 800 | 3,965.27 → 2,041.00 | 0.51× | 11,781.87 → 17,350.21 | 1.47× |

The [raw times](times.tsv) include both sides of every pair.
The [checker](check.py) reports the 25th and 75th percentiles of the paired differences.
For 64-byte append, the middle half of Native times was 18.71–20.23 µs before and 958.44–972.92 µs after.
At a scan width of 800 bytes, those intervals were 3,932.55–4,034.55 µs and 2,025.85–2,055.98 µs.
The fastest older batches take only a few microseconds, so use the absolute numbers alongside the ratios.
A ratio compares the same width and operation across revisions.

## Allocation, copies and host operations

Each number below subtracts a matched empty run.
The first two columns count cumulative managed allocation in bytes, including runtime objects.
The other two columns agree across targets. Calls count entries to language host operations.
Copies count logical payload bytes written, including scratch.

| Workload and width | Native heap B | Wasm arena B | Calls | Payload B |
| --- | ---: | ---: | ---: | ---: |
| `append` 64 | 81,920 → 11,558,912 | 73,728 → 8,658,944 | 2,048 → 75,776 | 65,536 → 131,072 |
| `append` 256 | 69,632 → 10,803,200 | 67,584 → 8,112,128 | 512 → 68,096 | 65,536 → 131,072 |
| `split_at` 64 | 172,032 → 15,171,584 | 131,072 → 11,083,776 | 3,072 → 109,568 | 65,536 → 131,072 |
| `split_at` 256 | 92,160 → 13,697,024 | 81,920 → 10,045,440 | 768 → 101,120 | 65,536 → 131,072 |
| `split_once` 64 | 172,032 → 17,096,704 | 131,072 → 12,402,688 | 3,072 → 138,240 | 64,512 → 129,024 |
| `split_once` 256 | 92,160 → 15,579,136 | 81,920 → 11,333,632 | 768 → 126,720 | 65,280 → 130,560 |
| `scan` 8 | 7,045,120 → 12,582,912 | 5,242,880 → 8,716,288 | 106,496 → 180,224 | 65,536 → 65,536 |
| `scan` 128 | 4,218,880 → 9,326,592 | 3,092,480 → 6,258,688 | 91,136 → 157,184 | 65,536 → 65,536 |
| `scan` 800 | 4,060,640 → 9,144,272 | 2,972,080 → 6,121,088 | 90,276 → 155,894 | 65,536 → 65,536 |

### Where append and split spend work

The [microbenchmark](strings.zy) consumes both resulting widths for a split and the combined width for an append.
One 64-byte append previously called `str_append` and `str_byte_length` once each.
It now makes 74 calls. There are 64 checked byte reads, two byte projections, two array lengths,
three string byte lengths and one call each for allocation, import and release.
With 1,024 appends this raises Native allocation from 80 KiB to 11,288 KiB.
Increasing the width to 256 bytes cuts the operation count by four.
The new loop still reads 65,536 bytes individually.

The new [split routines](../../../lib/std/text/operations.zy) copy both selected ranges.
The 64-byte `split_at` workload makes 99,328 checked byte reads including boundary lookup.
`split_once` makes 100,352 and also constructs and compares scalar values while searching for the colon.
Two positive-length outputs require two allocations and releases per split, versus one per append.
The [materializer](../../../lib/std/text/materialize.zy) first fills private scratch and then imports it.
A 64-byte `split_once` omits the delimiter and therefore writes 63 bytes at each step.
The previous host routines filled the managed results directly.

Separating bulk writes from byte-wise reads is a useful optimization experiment.
Eliminating scratch alone saves one output payload per batch.
It leaves the measured allocation for traversal, continuations and other managed values to address separately.
These totals cannot attribute elapsed time to any single allocation or host function.

### Scanner tradeoff

The [scanner](../../../bench/suites/memory-functors/utf8-scanner/scan.zy) changed algorithms too.
The old loop computed the length of each string and fetched each scalar by ordinal from the beginning.
The new loop counts and hashes in one `str/fold_left` traversal.
These measurements compare whole revisions, so they combine that change with the text library migration.

At 128 bytes, both revisions import 512 windows and copy 65,536 payload bytes.
The old loop makes 45,056 indexed lookups, 45,056 code point reads and 512 length calls.
The new loop performs 65,536 checked byte reads, 45,056 validated scalar constructions,
45,056 code point reads and 512 each of byte projection and array length.
Including imports gives 91,136 and 157,184 calls respectively.
At 800 bytes the old implementation revisits longer prefixes.
The new Native loop takes 48.5% less time despite higher allocation.
The Wasm loop still takes 47.3% more time.

The empty control matters. At width 128, Native setup alone rose from 9,552 to 1,216,840 managed bytes,
and Wasm setup rose from 8,512 to 912,312 arena bytes.
The new generator makes 100 scratch allocations totaling 6,976 bytes to build its repeated period.
Both export 1,600 bytes once before scanning.
The [previous window study](../2026-12-18-utf8-scanner/README.md) supplies an independent allocation model
that matches the three older scanner results.

## End-to-end time and GC copying

These are median **milliseconds per full process** on unmodified binaries, including process startup,
Wasmtime loading, argument parsing, setup, output and shutdown.
No control time is subtracted.
The last column separately reports Native collector copying above the empty control in bytes.
For example, 64-byte append rose from 2.87 to 3.79 ms end to end on Native.
The 50.20× ratio in the workload table describes only the additional loop work.

| Workload and width | Native ms | Wasm ms | Native GC copy B |
| --- | ---: | ---: | ---: |
| `append` 64 | 2.87 → 3.79 | 23.36 → 32.97 | 0 → 9,896 |
| `append` 256 | 2.79 → 3.63 | 23.53 → 32.84 | 0 → 9,776 |
| `split_at` 64 | 2.94 → 4.59 | 23.95 → 39.08 | 0 → 12,640 |
| `split_at` 256 | 2.85 → 4.40 | 24.14 → 38.30 | 0 → 15,280 |
| `split_once` 64 | 2.93 → 5.14 | 23.78 → 42.56 | 0 → 13,288 |
| `split_once` 256 | 2.91 → 4.85 | 23.54 → 41.64 | 0 → 15,416 |
| `scan` 8 | 3.91 → 5.52 | 30.03 → 46.07 | 2,992 → 7,296 |
| `scan` 128 | 4.77 → 5.31 | 31.38 → 44.43 | 4,208 → 9,784 |
| `scan` 800 | 6.93 → 5.36 | 36.23 → 43.69 | 13,920 → 33,208 |

## Measurement design

The [harness](measure.py) runs one warm-up round and 12 recorded rounds.
It shuffles workloads, backends and timing modes with seed `20261219`,
alternates revision order and balances control order.
It launches each program in a fresh process, sequentially, after compilation completes.
Every run checks exact stdout and exit status.
The 1,728 timed samples cover 9 workloads, 2 targets, 2 revisions, 2 timing modes and 2 work levels.
The 72 [counter rows](counters.tsv) are separate diagnostic runs.
A second pass reproduced all 72 rows exactly. Timing varies with scheduling, power and cache state.
No CPU affinity or fixed clock was imposed.

For append and split the left half repeats `éλ🙂` and the right half starts
with `:bcdefgh` followed by zero or more `abcdefgh` blocks.
Inputs are constructed once per process, including the control.
The loop repeats 1,024 times at 64 bytes or 256 times at 256 bytes.
`split_at` uses a scalar ordinal of 12 or 48.
`split_once` selects the colon at the same byte boundary.
The program prints accumulated byte lengths and the iteration count.
The test covers successful middle splits and fixed-size appends.
It does not model incremental growth, missing separators or sharing a `Str` instead of requesting strings.

The scanner uses the view variant, 50% multibyte blocks, no injected fault and windows of 8, 128 or 800 bytes.
The independent Python oracle constructs the input and recomputes the rolling hash.
All nonempty runs return 45,056 scalars, checksum `247160772` and error position zero.
The 800-byte case ends with a 736-byte window.
Zero-work arguments use leading zeros so parsing keeps the same digit count.

### What the probes count

[build.py](build.py) uses three builds for each target and revision.
The clean build has no changes.
The clock build adds `Instant` at the two boundaries and prints the first interval to stderr.
The probe build adds event counters only.
Raw diagnostic columns absent from a revision or backend are blank.

- Native uses [heap telemetry](../../../lang/host/src/gc.rs) for allocated bytes, collections and collector copies.
  The harness also checks these fields against clean binaries with exit telemetry enabled.
  Wasm counts the aligned [arena](../../../lang/host/src/wasm.rs) bytes consumed by generated code and host allocations.
  These totals measure cumulative allocation.
  They exclude raw scratch, process RSS, unused capacity and runtime stacks.
- `call_*` records calls to string, character, byte-array and raw memory operations,
  argument lookup, integer and line output, and exit.
  Summing the differences cancels the fixed process operations.
  This definition excludes GC, stack and arena helpers.
  On Wasm these are calls to linked runtime functions, distinct from WASI imports.
  Checked byte access enters the runtime.
  Scalar stores compile into memory operations.
- `published_bytes` measures lengths at heap payload writes.
  `bulk_bytes` and `exported_bytes` measure `memory/copy` and `memory/from_string`.
  Both have zero net contribution here.
  For the new constructors, scratch writes are inferred from the measured allocation sizes.
  The writer fills every byte once and checks the final size before import.
  Allocation and free sizes match and all imports succeed.
  The table sums publication and those inferred scratch writes.
  This counts logical UTF-8 payload movement, excluding object headers, GC relocation,
  validation reads and hardware cache traffic.

## Reproduction

The run used an Apple M5 Pro (18 cores, 48 GiB), macOS 27.2.1 arm64,
Rust and Cargo 1.100.0, Wasmtime 51.0.1 and Python 3.15.2.
Use Python 3.11 or newer, the Rust `wasm32-wasip1` target, a native linker, Git, Bash and tar.
Both release compilers use `br`, `local`, default SPS passes and `--verify-passes`.
Wasmtime runs with `-W tail-call=y`.
The two historical Git objects must be available locally.

From the repository root, validate the archived samples, then build and measure in a fresh directory.

```sh
set -eu
study=docs/evaluations/2026-12-19-whole-string
python3 -B "$study/check.py"
mkdir -p target
export STUDY_DIR=$(mktemp -d "$PWD/target/whole-study.XXXXXXXX")
bash "$study/run.sh"
python3 -B "$study/check.py" "$STUDY_DIR/results"
diff -u "$study/counters.tsv" "$STUDY_DIR/results/counters.tsv"
```

The runner extracts isolated archives, copies the microbenchmark to each root for its relative imports,
and restores temporary runtime edits after linking.
Generated executables and fresh TSVs stay in `STUDY_DIR`.
For repeat timings on those binaries use `python3 -B "$study/measure.py" "$STUDY_DIR"`.
Append `--counts-only` to recheck counters without replacing the timing samples.
Compare counter differences on equivalent toolchains.
The checker prints workload medians and quartiles, full-process medians, byte and call deltas.
Timing samples are expected to vary.
