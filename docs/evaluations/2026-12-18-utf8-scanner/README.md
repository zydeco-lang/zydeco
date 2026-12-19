# UTF-8 allocation by window, scalar and byte

How much of the [scanner’s allocation](../2026-12-18-application-benchmarks/README.md#text-processing)
can a larger window remove?
On the standard 64 KiB stream with 50% multibyte blocks, increasing the window from 8
to 128 bytes reduced native managed allocation for views by 40.1% after setup.
The loop still processed 45,056 Unicode scalars.
At 128 bytes per window, the scalar term accounts for 94.0% of the remaining native allocation.

## Matched inputs

The [scanner](../../../bench/suites/memory-functors/utf8-scanner/scan.zy) groups consecutive eight-byte blocks.
It prepares two copies of the same 800-byte period for every run, including empty inputs.
At a given length and multibyte percentage the bytes stay identical across widths and implementations.
The [Rust reference](../../../bench/suites/memory-functors/utf8-scanner/main.rs) decodes the entire stream at once.
For the standard input every width returned 45,056 scalars, checksum `247160772` and error position zero.
Each percentage has its own reference answer.

The [raw table](measurements.tsv) contains 44 nonempty cases and 39 empty controls for each implementation.
For the main sweep we held the input length at 65,536 bytes and used windows of 8, 16, 32, 64, 128, 256 and 800 bytes.
At each width we selected 0%, 25%, 50%, 75% and 100% multibyte blocks.
Other cases test matched scalar counts, period boundaries and short tails.
Subtract the empty control with the same implementation, width and percentage from every counter.
All controls used 9,552 native managed bytes and 8,512 Wasm arena bytes.

Three differences determine the rates.
Each row below varies one count while holding the other two fixed.

| Count varied | Comparison | Fixed counts | Change in native bytes with views |
| --- | --- | --- | ---: |
| Windows | 8-byte to 128-byte windows at 50% | 65,536 bytes, 45,056 scalars | −2,826,240 for 7,680 fewer windows |
| Scalars | 0% to 100% multibyte blocks at width 64 | 65,536 bytes, 1,024 windows | −3,604,480 for 40,960 fewer scalars |
| Bytes | 24-byte ASCII windows to 64-byte multibyte windows | 1,024 windows, 24,576 scalars | +40,960 for 40,960 more bytes |

In the byte comparison, three ASCII blocks and eight multibyte blocks each contain 24 scalars.
Repeating the comparison at 100 windows gave 4,000 additional bytes on both targets.

## Allocation model

Let `W` be the number of nonempty windows, `S` the number of Unicode scalars and `B` the input byte length.
The decoded payload occupies `P = 8 × ceil(B / 8)` bytes after alignment.
Only the last window can require padding.
The inputs of length 9, 10, 12 and 802 bytes end at valid scalar boundaries and distinguish `P` from `B`.

| Counter after setup | View (`main`) | Aligned copy (`copy`) |
| --- | ---: | ---: |
| Native managed bytes | `368W + 88S + P` | `776W + 88S + P` |
| Wasm allocator calls from generated code | `10W + 3S` | `24W + 3S` |
| Wasm arena bytes from generated code | `272W + 64S` | `568W + 64S` |
| Wasm arena bytes including the host | `280W + 64S + P` | `576W + 64S + P` |

The [checker](check.py) recomputes the answers and derives the coefficients
from five distinct nonempty inputs per implementation.
All 88 nonempty rows match exactly, including the 78 outside those pairs.
The rates describe this generator, compiler and pass plan.
They do not identify individual allocation sites.

The difference between the two Wasm byte counters is `8W + P` in both versions.
Each successful [host decode](../../../lang/host/src/wasm.rs) allocates a string
with an eight-byte length and the padded payload.
The generated allocator call count alone misses this storage. The [native decoder](../../../runtime/clif_memory.rs)
also allocates a [managed string](../../../lang/host/src/string.rs).
The [copy path](../../../lib/std/text/bytes.zy) uses an additional `B` bytes
of retained payload outside both the native managed heap and the Wasm arena.

Copying adds 408 native managed bytes, 14 Wasm allocator calls and 296 Wasm arena bytes per window.
The first two differences agree with the earlier eight-byte comparison.
The new input preparation and loop change the absolute totals, so all rates use controls from this revision.

For views, the probe also observed `W + S` one-argument host transfers after setup,
matching one decode per window and one `string/get` per scalar.
Copies added one such transfer and two zero-argument transfers per window.
Neither implementation added two-argument transfers.

## Effect of changing the window

All rows use the same standard input.
Values exclude setup and separately retained payload.

| Window bytes | Windows | Native bytes, view | Native bytes, copy | Wasm arena bytes, view | Wasm arena bytes, copy |
| ---: | ---: | ---: | ---: | ---: | ---: |
| 8 | 8,192 | 7,045,120 | 10,387,456 | 5,242,880 | 7,667,712 |
| 16 | 4,096 | 5,537,792 | 7,208,960 | 4,096,000 | 5,308,416 |
| 32 | 2,048 | 4,784,128 | 5,619,712 | 3,522,560 | 4,128,768 |
| 64 | 1,024 | 4,407,296 | 4,825,088 | 3,235,840 | 3,538,944 |
| 128 | 512 | 4,218,880 | 4,427,776 | 3,092,480 | 3,244,032 |
| 256 | 256 | 4,124,672 | 4,229,120 | 3,020,800 | 3,096,576 |
| 800 | 82 | 4,060,640 | 4,094,096 | 2,972,080 | 2,996,352 |

The view’s scalar term stays at 3,964,928 native bytes.
The window term falls from 3,014,656 to 188,416 bytes between widths 8 and 128.
Larger windows can increase the work of [indexed character access](../../../lang/host/src/string.rs),
which walks from the start of each string.
These measurements establish allocation changes only.

## Effect of changing the multibyte percentage

At a fixed 65,536 bytes and 1,024 windows of 64 bytes, each multibyte block replaces eight ASCII scalars with three.
The reduction in scalar count accounts for the entire change in each allocation total.

| Multibyte blocks | Scalars | Native bytes, view | Native bytes, copy | Wasm arena bytes, view | Wasm arena bytes, copy |
| ---: | ---: | ---: | ---: | ---: | ---: |
| 0% | 65,536 | 6,209,536 | 6,627,328 | 4,546,560 | 4,849,664 |
| 25% | 55,296 | 5,308,416 | 5,726,208 | 3,891,200 | 4,194,304 |
| 50% | 45,056 | 4,407,296 | 4,825,088 | 3,235,840 | 3,538,944 |
| 75% | 34,816 | 3,506,176 | 3,923,968 | 2,580,480 | 2,883,584 |
| 100% | 24,576 | 2,605,056 | 3,022,848 | 1,925,120 | 2,228,224 |

## Reproduction

We used `504af104` on an Apple M5 Pro running macOS arm64, Rust 1.100.0, Wasmtime 51.0.1 and Python 3.15.2.
The [driver](../../../bench/utf8.py) fixes `br`, `local` and the default SPS passes.
It checks exact stdout on native, ordinary Wasm and [instrumented Wasm](../../../bench/wasm-probe.py) against Rust.
Truncation, injected faults and invalid widths are checked separately from the valid-input sweep.
The [input contract](../../../bench/applications.md#utf-8-scanning) describes those cases.
A fresh diagnostic build reproduced the entire table byte for byte.

From the report revision, with Python 3.11 or newer and the `wasm32-wasip1` target installed, run the following.

```sh
set -eu
study=docs/evaluations/2026-12-18-utf8-scanner
python3 "$study/check.py"
cargo build --locked --release --bin zydeco
probe=$(python3 bench/wasm-probe.py)
out=$(mktemp target/utf8.XXXXXXXX)
python3 bench/utf8.py "$probe" > "$out"
python3 "$study/check.py" "$out"
diff -u "$study/measurements.tsv" "$out"
```
