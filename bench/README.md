# Zydeco Benchmark Framework (`zydeco-bench`)

`zydeco-bench` is the workspace-integrated benchmark harness for measuring Zydeco across external compilers (`ocamlopt`,
`ghc`, `koka`, `chez`, `rustc`, `cc`), internal lowering and representation ablations, and per-phase compiler latencies.

Invoke it from the repository root through the Cargo alias `cargo bench-zydeco` (which builds
and runs `zydeco-bench` in `--release` mode).

## Commands

```sh
# Probe available Zydeco and external toolchains on this host
cargo bench-zydeco toolchains

# List discovered benchmark suites, scale profiles, and implementations
cargo bench-zydeco list

# Compile and verify exact output oracles on fast smoke inputs (CI-friendly)
cargo bench-zydeco verify --scale smoke

# Run cross-compiler runtime benchmarks and save a JSON artifact
cargo bench-zydeco run --scale standard --warmup 3 --samples 10 \
  --save build/bench/standard.json

# Sweep Zydeco representation policies and SPS fragments on a tier or workload
cargo bench-zydeco ablate --workload memory-functors/functor-stencil \
  --representations boxed,direct,local,shared --sps-fragments br,dup,full

# Profile in-process Zydeco compiler phases (check, SPS lowering, Cranelift emission)
cargo bench-zydeco compiler --iterations 10

# Compare two saved JSON artifacts with 95% bootstrap confidence intervals
cargo bench-zydeco compare build/bench/baseline.json build/bench/candidate.json

# Export a saved artifact into a dated docs/evaluations/ snapshot
cargo bench-zydeco export build/bench/standard.json \
  --into docs/evaluations/YYYY-MM-DD-study-name
```

## Suite Organization

The [benchmark research agenda](../docs/ideas/benchmark-coverage.md) maps existing workloads to application domains
and ranks candidates for broader coverage.

Each benchmark workload lives under `bench/suites/<tier>/<name>/` with a `bench.toml` manifest declaring:

- `workload`: canonical `<tier>/<name>` ID, tier discriminant, summary, and primary numeric contract (`tagged-int63`,
  `boxed-int64`, `unboxed-int64`, `ieee-float64`, `mixed`).
- `scales.{smoke,standard,large}`: runtime CLI arguments and exact `expected_stdout` oracle verified
  before and during sampling.
- `implementations`: language (`zydeco`, `ocaml`, `ghc`, `koka`, `chez`, `rust`, `c`), source path,
  and analytical role (`canonical`, `variant`, `hand-specialized`, `reference-ceiling`).

| Tier | Architectural boundary | Initial suite |
| --- | --- | --- |
| `tail-control` | `CallConv::Tail`, `sps_storage`, and 63-bit immediate `Int` loops | `tail-control/collatz-parity` |
| `data-gc` | Non-tail `ContinuationPackage` frames, safepoint spills, and copying GC | `data-gc/avl-map` |
| `control-codata` | Demand-driven codata observation protocols vs. CPS push streams | `control-codata/codata-streams` |
| `effects-monads` | `@[monadic]` relative-monad dispatch vs. hand-specialized CBPV | `effects-monads/state-exn` |
| `memory-functors` | Static `val` functor elimination and raw `Int64` `ScalarKernel` regions | `memory-functors/functor-stencil` |

See [application inputs and checks](applications.md) for the workloads with three integer arguments,
independent Rust references and paired implementations.

## Controlled comparisons

After `cargo build --locked --release --bin zydeco`, run `python3 bench/streams.py` with Python 3.11 or newer.
The [stream experiment](streams.py) crosses the smoke and standard tree sizes and range lengths.
It checks each output against Rust, holds `br` and `local` fixed,
and inserts only `specialize` between two rounds of normalization and localization.
Compare cumulative native allocation across range lengths at fixed tree size.
The totals include tree construction.
They do not measure the live heap.

Use `python3 bench/streams.py --pull-push` for the same comparison on pull codata and push CPS.
To count Wasm calls to `zydeco_wasm_alloc`, build the [diagnostic compiler](wasm-probe.py) in an isolated copy
of `HEAD` with `probe=$(python3 bench/wasm-probe.py)`, then add `--wasm-probe "$probe"` to either command.
This requires Wasmtime and Rust’s `wasm32-wasip1` target.
`ALLOCATIONS` and `GENERATED_BYTES` count calls from generated code and the aligned bytes they consume.
`ARENA_BYTES` also includes host operations such as string allocation.
It excludes unused arena capacity, the SPS stack and separately retained byte buffers.
The [UTF-8 comparison](applications.md#utf-8-scanning) uses all three counters.
Use the normal compiler for timing.

Run `python3 bench/collatz.py "$probe"` for the [Collatz comparison](collatz.py) on both implementations,
all scales and the `boxed` and `local` representations under `full`.
The diagnostic build reuses the [capture probe](../docs/evaluations/2026-12-18-call-layout/README.md#measurements)
to count saved tuples and bytes separately from peak live SPS words.
Rebuild the probe after changing compiler or runtime sources.

## Telemetry and Reproducibility

`ablate` keeps the default SPS pass sequence. Use the
[stream allocation experiment](../docs/evaluations/2026-12-16-native-performance/README.md#stream-allocation-by-sps-fragment)
to vary individual passes independently of the fragment. The
[representation strategies](../docs/references/compiler/src/representation-and-scalar-regions.md#policy-selection)
select four native policies and two effective Wasm configurations. For each SPS fragment, `--include-wasm` runs `keep`
for `boxed` and `eliminate` once for any selection of `direct`, `local` or `shared`. These three policies agree on both
scalar boxing and saved environments. Ablation IDs retain their scalar mode names.

The compile timer stops after linking, before binary inspection and static site counting.
In schema version 2, `sps_low` reports retained product and closure sites separately.
The driver measures `eliminated_cells` and `unboxed_vars` from the decisions each emitter actually applies.
Wasm counts removed capture tuples, keeps ordinary products and closures, and expands zero variable bindings.
Older version 2 Wasm records contain `null` in both fields and count all product cells.
Only the native Zydeco runtime reports allocated bytes through exit telemetry.
Version 1 artifacts remain readable. Their Wasm ablation IDs name the requested native policies
and their local unboxing counts describe native opportunities, so rerun those baselines for Wasm comparisons.

- Child executions run directly under Unix `wait4` without intermediate shell or Python processes,
  recording wall time, user/system CPU time, peak RSS, and page faults.
- An untimed preflight pass verifies exact stdout agreement
  and collects collector/stack metrics (`ZYDECO_BENCH_METRICS_PATH` for `zydeco-exe`, `+RTS -t --machine-readable`
  for `ghc`, and `Gc.quick_stat` for `ocamlopt`) so exit telemetry I/O never perturbs timed samples.
- On macOS, `zydeco-bench` detects Rosetta translation (`sysctl.proc_translated`) and rejects translated runs
  unless `--allow-rosetta` is passed explicitly.
