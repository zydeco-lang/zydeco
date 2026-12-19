# Six applications and four benchmark controls

The [low-cost comparisons](../../ideas/benchmark-coverage.md) expand the suite from nine workloads to fifteen.
The clearest difference in code generation appears in a small state machine.
With the SPS passes disabled, its codata implementation made one more indirect Wasm tail call
per message than its direct counterpart.
The default plan removed that difference.
In union-find, path compression changes the algorithm itself.
The two union-find implementations allocate the same number of managed bytes while doing very different amounts of work.

## Application results

On an Apple M5 Pro running macOS arm64, we built release binaries with Rust 1.100.0 and used Wasmtime 51.0.1.
The [sample table](samples.tsv) contains process wall times, their median and interquartile range,
and native exit telemetry collected separately.
The standard run at `490553cf` used two warmups and seven samples for each of 24 implementations on each target.
The representation experiments at `d86cd535` used the same compiler and workloads.
That revision changes the historical checker only.

Values below are median milliseconds at the standard scale.
Each pair follows the implementation order shown.
The process measurements include startup, input generation and output.
Wasmtime also loads and compiles the module.
Small differences, especially for short processes, need more sampling before they support a performance claim.

| Application | Implementations | Native ms | Wasmtime ms | Native allocated bytes |
| --- | --- | ---: | ---: | ---: |
| Log analysis | Text / decoded | 4.147 / 1.733 | 36.047 / 23.160 | 6,770,016 / 720 |
| Tree traversal | Queue arguments / direct | 2.507 / 2.685 | 26.542 / 27.014 | 4,320,624 / 4,320,624 |
| Mandelbrot | Default | 2.608 | 50.314 | 624 |
| UTF-8 scanning | View / copy | 2.461 / 3.090 | 28.561 / 30.567 | 7,308,656 / 10,650,992 |
| Union-find | Plain / compressed | 4.569 / 1.821 | 39.158 / 22.182 | 99,240 / 99,240 |
| State machine | Codata / direct | 2.006 / 1.999 | 24.203 / 25.633 | 624 / 624 |

See the [input and output contracts](../../../bench/applications.md) for generators and reference algorithms.
The [diagnostic counts](events.tsv) come from separate Wasm runs.
The [event driver](events.py) compares exact outputs with Rust and checks parent reads independently.
The [probe](../../../bench/wasm-probe.py) counts allocator calls from generated code,
excluding allocations inside the host such as strings.
Tail counts cover direct and indirect transfers from generated cases, excluding local branches.

### Text processing

**Log analysis.** The probe counts
[host control transfers](../../references/compiler/src/representation-and-scalar-regions.md#host-control-transfers)
by the number of arguments delivered to the selected closure.
Subtracting the zero-row control leaves 1,538 transfers with zero arguments, 37,693 with one and 19,231 with two.
The [parser](../../../bench/suites/effects-monads/log-analyzer/analyze.zy) attempts one split
per row and two integer parses per successful split.
That accounts for all `20,000 + 2 × 19,231 = 58,462` transfers.
The decoded run adds no transfers over its own empty input.
It also skips rendering, splitting and parsing, so the timing gap cannot isolate the cost of `HostTransfer`.

**UTF-8 scanning.** On 65,536 valid bytes, using views reduced native managed allocation
by 31.4% and Wasm allocator calls from 331,827 to 217,139.
Dividing the differences by 8,192 windows gives 408 fewer native bytes
and 14 fewer Wasm allocator calls per eight-byte window on average.
The copy run also copied 65,536 payload bytes outside the managed totals.
Both [variants](../../../bench/suites/memory-functors/utf8-scanner/scan.zy) still slice each window,
decode it to a string and read each scalar for the checksum.
The totals do not separate those costs.
Both report the sequence starting at byte 29 when the fault is at byte 31.

### Dispatch

**State machine.** With no SPS passes, codata and direct code both made 49 indirect tail calls on empty input.
At 37 and 1,000 messages the codata version made exactly one extra indirect tail call
per message (30,599 versus 29,599 at 1,000).
The default plan made 15 in both versions at all three lengths.
This eliminates the measured per-message difference for a statically known implementation.
Switching the entire plan leaves open which pass removed it.

**Tree traversal.** At 30,000 nodes both versions called the Wasm allocator 240,025 times
and reached a queue length of 22,500.
Both made 30,004 direct and 30,017 indirect tail calls, up from 3 and 16 on empty input.
Passing queue operations as arguments added no measured tail calls over direct invocation,
but the indirect count grew with the tree in both versions.
The totals do not identify the call sites.

### Algorithmic work

**Mandelbrot.** A separate seven-sample comparison held the grid and all 594,946 iterations fixed.
The native median under `boxed` was 3.67 times that under `local` (8.805 ms versus 2.399 ms).
Native allocation fell from 86,807,584 bytes to 624 bytes.
The corresponding Wasmtime medians were 59.645 ms (`keep`) and 51.385 ms (`eliminate`).
These [policy labels](../../../bench/README.md#telemetry-and-reproducibility) name the Wasm scalar modes.
The policies also change how saved environments travel, so the comparison cannot isolate Float64 boxing.

**Union-find.** At standard scale both algorithms allocated 99,240 native managed bytes.
Including the second pass, parent reads fell from 756 to 256 at smoke scale,
from 1,082,624 to 12,020 at standard and from 32,843,490 to 74,938 at large.
The chain and repeated queries deliberately favor compression.
To measure a compiler change, hold the algorithm and read count fixed.

## Existing workload controls

Both [stream comparisons](../../../bench/README.md#controlled-comparisons) held `br`
and `local` fixed and varied only the `specialize` pass.
Their allocation totals do not measure the live heap.

- [Retained tree](retained.tsv). Moving from 300 to 200,000 range items raised native allocation
  by 301,168,448 bytes at both tree sizes without specialization.
  With specialization the increase was zero at both sizes.
- [Native streams](native-streams.tsv) and [Wasm streams](wasm-streams.tsv).
  On 250,000 items, specialization reduced pull allocation from 41,000,216 to 144 bytes
  in native code and from 2,125,009 to six allocator calls in Wasm.
  The CPS control stayed at 144 bytes and six calls.
- [Collatz](captures.tsv).
  At 500,000 under `full`, changing from `boxed` to `local` removed 500,000 capture allocations in both variants.
  Peak live SPS depth rose from six to seven words for `fix` and seven to eight for codata.
  The standard timing run used `br`, so its times describe another configuration.
- [Functor stencil](samples.tsv). The lowered loops both contained the arithmetic directly.
  At smoke scale both allocated 224,352 native bytes under `boxed` and 320 under `local`.
  The single smoke sample checks results and allocation only.

## Reproduction

Run at the report revision from the repository root with Python 3.11 or newer and Rust’s `wasm32-wasip1` target.
The [Wasm matrix](suite.tsv) checks exact stdout for 24 sources, three fragments and three scales.
Each source has three rows, one per fragment.
The smoke check also runs Rust or C controls.

```sh
set -eu
cargo build --release --locked --bin zydeco --bin zydeco-bench
study=docs/evaluations/2026-12-18-application-benchmarks
out=$(mktemp -d target/applications.XXXXXXXX)
bench=target/release/zydeco-bench
"$bench" verify --scale smoke --toolchains zydeco-exe,zydeco-wasm,rustc,cc --require-toolchains
python3 docs/evaluations/2026-12-18-wasm-memory/check.py "$out" target/release/zydeco
diff -u "$study/suite.tsv" "$out/suite.tsv"
"$bench" run --scale standard --toolchains zydeco-exe,zydeco-wasm --require-toolchains \
  --warmup 2 --samples 7 --save "$out/standard.json"
"$bench" ablate --workload memory-functors/mandelbrot --scale standard --representations boxed,local \
  --include-wasm --warmup 2 --samples 7 --save "$out/mandelbrot.json"
"$bench" ablate --workload memory-functors/functor-stencil --scale smoke --representations boxed,local \
  --include-wasm --warmup 0 --samples 1 --save "$out/stencil.json"
python3 bench/streams.py > "$out/retained.tsv"
python3 bench/streams.py --pull-push > "$out/native-streams.tsv"
probe=$(python3 bench/wasm-probe.py)
python3 bench/streams.py --pull-push --wasm-probe "$probe" > "$out/wasm-streams.tsv"
python3 bench/collatz.py "$probe" > "$out/captures.tsv"
python3 "$study/events.py" "$probe" > "$out/events.tsv"
```

The [sample table](samples.tsv) keeps each JSON record’s raw wall seconds in run order.
Median and interquartile range are rounded to 0.001 ms.
A dash marks a metric unavailable for that target or experiment.
