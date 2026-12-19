# Six applications and four benchmark controls

The [low-cost comparisons](../../ideas/benchmark-coverage.md) expand the suite from nine workloads to fifteen.
The clearest difference in code generation appears in a small state machine.
With the SPS passes disabled, its codata implementation makes one more indirect Wasm tail call
per message than its direct counterpart.
The default plan removes that difference. By contrast, path compression changes the algorithm itself.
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
Allocation counts cover generated allocator calls.
Tail counts cover direct and indirect transfers from generated cases, excluding local branches.

- **Log analysis.** Subtracting the zero-row control leaves 1,538 zero-argument,
  37,693 one-argument and 19,231 two-argument returns for 20,000 rows.
  The decoded version removes both rendering and parsing.
- **Tree traversal.** At 30,000 nodes both versions allocated 240,025 times in Wasm
  and reached a queue length of 22,500.
  Both made 30,004 direct and 30,017 indirect tail calls including setup.
- **Mandelbrot.** A separate seven-sample comparison on the same 594,946 iterations put native `boxed`
  at 8.805 ms and 86,807,584 allocated bytes, and `local` at 2.399 ms and 624 bytes.
  The two policies change multiple representation choices.
  This comparison alone cannot attribute every byte to floating-point values.
- **UTF-8 scanning.** Both encodings locate a fault at byte 31 at the start of its invalid sequence, byte 29.
  The standard copy run additionally copies 65,536 payload bytes outside the managed allocation totals.
- **Union-find.** Standard parent reads fell from 1,082,624 to 12,020 including the compression pass.
  The chain and repeated queries deliberately favor compression.
- **State machine.** With 1,000 messages and no SPS passes, codata and direct code made 30,599
  and 29,599 indirect tail calls.
  The default plan made 15 in either case, the same as the empty input.

## Existing workload controls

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
