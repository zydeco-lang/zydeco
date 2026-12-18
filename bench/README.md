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

## Telemetry and Reproducibility

`ablate` keeps the default SPS pass sequence. Use the
[stream allocation experiment](../docs/evaluations/2026-12-16-native-performance/README.md#stream-allocation-by-sps-fragment)
to vary individual passes independently of the fragment. The
[representation strategies](../docs/references/compiler/src/representation-and-scalar-regions.md#policy-selection)
select four native policies and two Wasm scalar boxing modes. For each SPS fragment, `--include-wasm` runs `keep` for
`boxed` and runs `eliminate` once if the selection includes any of `direct`, `local`, or `shared`. Ablation IDs name the
effective mode so equivalent Wasm runs compare under the same ID.

The compile timer stops after linking, before binary inspection and static site counting.
In schema version 2, `sps_low` reports retained product and closure sites separately.
`eliminated_cells` and `unboxed_vars` come from the plan used for native emission.
A measured zero is `0`. Wasm keeps these records in linear memory and reports `null` for both native-only fields.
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
