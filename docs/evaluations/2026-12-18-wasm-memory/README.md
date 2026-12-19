# Wasm memory limits and stack reuse

The five `large` failures in the [contification study](../2026-12-18-contify-cost/README.md) shared one cause.
Every push allocated a 16-byte `[head, tail]` pair from a non-collecting arena.
Popping a frame only read its fields, leaving its storage allocated until process exit.
`584330f4` reuses consumed stack slots and passes [all 108 Wasm runs](suite.tsv), up from 103 in `1a0a684c`.
The workloads, inputs and output oracles are unchanged.

## Input limits

For each named fragment we ran the uninstrumented module in a fresh Wasmtime process and varied one integer.
The retained tree stayed at 196,608 nodes throughout the boundary search.
Its input below is the stream length.
All Collatz cases use the `codata` implementation.

| Workload | Fragment | Original `large` | Last pass before | First failure before | Last pass after | First failure after |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `codata-pipeline` | `full` | 3,000,000 | 2,020,741 | 2,020,742 | 6,374,346 | 6,374,347 |
| `retained-stream-query` | `full` | 1,500,000 | 1,023,454 | 1,023,455 | 3,176,698 | 3,176,699 |
| `collatz-parity` | `br` | 500,000 | 366,518 | 366,519 | ≥ 1,000,000 | Unobserved |
| `collatz-parity` | `dup` | 500,000 | 366,518 | 366,519 | ≥ 1,000,000 | Unobserved |
| `collatz-parity` | `full` | 500,000 | 364,454 | 364,455 | ≥ 1,000,000 | Unobserved |

The [baseline search](limits.tsv) and [fixed stream search](streams.tsv) bisected a passing
and failing input, then rechecked the boundary and its neighbors.
These local thresholds assume monotone exhaustion over the search interval.
A pass required exit status zero and byte-exact stdout against the Rust implementation.
For manifest inputs the Rust output also had to match the manifest.
An allocation failure required exit 134, empty stdout and `memory allocation of 65536 bytes failed`.
The `oracle` column always holds the reference output.

The [fixed modules](fixed.tsv) passed the last good input, its successor and `large` for all five cases.
Each [million-input Collatz run](collatz.tsv) passed under an explicit memory cap,
2 MiB for `br` and `dup` and 32 MiB for `full`.
These caps establish lower bounds on accepted inputs.

## Which allocations filled memory?

The table gives cumulative allocation requests at each [last passing baseline input](edge.tsv).
All five processes obtained 65,487 arena chunks of 64 KiB each, close to the wasm32 limit of 65,536 pages.
Static data, the runtime, allocator overhead and chunk slack also consume space.

| Workload | Fragment | Continuations | Ordinary frames | Other heap | Frame share |
| --- | --- | ---: | ---: | ---: | ---: |
| `codata-pipeline` | `full` | 785.00 MiB | 2,013.89 MiB | 1,294.05 MiB | 49.20% |
| `retained-stream-query` | `full` | 811.20 MiB | 1,983.89 MiB | 1,297.83 MiB | 48.47% |
| `collatz-parity` | `br` | 32 B | 4,092.93 MiB | 112 B | > 99.99% |
| `collatz-parity` | `dup` | 32 B | 4,092.93 MiB | 112 B | > 99.99% |
| `collatz-parity` | `full` | 19.46 MiB | 4,073.21 MiB | 112 B | 99.52% |

The [baseline probe](allocation.patch) brackets each continuation including the code
and residual stack pairs and any capture tuple.
Ordinary frames count every other argument, tag and transfer pair.
Other heap includes closures, constructors, products outside the package,
scalar boxes and dynamic strings, including arguments.
The [smoke and standard probes](probe.tsv) agree exactly with the earlier continuation measurements.

## Live stack and remaining heap

[SPS](../../references/compiler/src/sps.md#correspondence-with-sps) gives each path single use of its stack.
The [Wasm implementation](../../references/compiler/src/webassembly.md) stores the words
in a growable vector, passing its depth across calls.
A returned value can reuse the continuation code slot once the code has been read.
The [bounded-memory regression](../../../cli/tests/execution.rs) exercises the old failure under 8 MiB.
A [second regression](../../../cli/tests/passes.rs) grows, unwinds and reuses the stack in all fragments.

The [fixed probe](depth.patch) measures cumulative pushes and peak live words independently.
At each old boundary, multiplying the push counts by 16 and adding capture bytes
to the continuation category recovers the original per-category byte totals exactly.
The [profiles](profile.tsv) below use the original `large` inputs.
Linear memory is the Wasm page count at exit times 64 KiB.
Pages only grow during the run.

| Workload | Fragment | Ordinary pushes | Peak live words | Capture tuples | Other heap | Linear memory |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `codata-pipeline` | `full` | 196,943,086 | 25 | 0 B | 1,931.19 MiB | 1,933.31 MiB |
| `retained-stream-query` | `full` | 198,981,427 | 40 | 10.50 MiB | 1,989.38 MiB | 2,002.06 MiB |
| `collatz-parity` | `br` | 375,808,791 | 5 | 0 B | 112 B | 1.125 MiB |
| `collatz-parity` | `dup` | 375,808,791 | 5 | 0 B | 112 B | 1.125 MiB |
| `collatz-parity` | `full` | 376,308,791 | 7 | 12,000,000 B | 112 B | 12.56 MiB |

The two stream workloads still fill the heap at about 3.15 and 3.10 times their previous limits.
For larger streams, profile the remaining value allocations and reclaim unreachable objects.
On `full` Collatz each input contributes 24 bytes of capture tuples.
Flattening those captures into stack words would target the remaining linear growth.
The present fix leaves heap object layouts unchanged.

## Reproduction

Measured on Apple M5 Pro, macOS 27.2.1 (arm64), Rust 1.100.0, Wasmtime 51.0.1 and Python 3.15.2.
Use Bash from the repository root with Python 3.11 or newer and the `wasm32-wasip1` target installed.
The [driver](measure.py) selects `--representation local` and `--verify-passes`.
The [checker](check.py) can validate the saved tables without executing any Wasm.

```sh
study=docs/evaluations/2026-12-18-wasm-memory
python3 "$study/check.py"
```

The two clean builds establish thresholds before the probes are applied.
Allow memory for two concurrent Wasm processes approaching 4 GiB each.
Exact limits can vary with toolchain and runtime layout.

```bash
set -euo pipefail
study=docs/evaluations/2026-12-18-wasm-memory
mkdir -p target
root=$(mktemp -d "$PWD/target/wasm-limits.XXXXXXXX")
build_cli() {
  (cd "$1" && cargo build --release --locked --bin zydeco)
}
for rev in 1a0a684c 584330f4; do
  mkdir "$root/$rev"
  git archive "$rev" | tar -xf - -C "$root/$rev"
  build_cli "$root/$rev"
done
old="$root/1a0a684c/target/release/zydeco"
new="$root/584330f4/target/release/zydeco"
python3 "$study/measure.py" limits "$root" "$old"
for mode in fixed streams collatz; do
  python3 "$study/measure.py" "$mode" "$root" "$new"
done
python3 "$study/check.py" "$root" "$new"
patch -p1 -d "$root/1a0a684c" < "$study/allocation.patch"
patch -p1 -d "$root/584330f4" < "$study/depth.patch"
build_cli "$root/1a0a684c"
build_cli "$root/584330f4"
python3 "$study/measure.py" probe "$root" "$old"
python3 "$study/measure.py" edge "$root" "$old"
python3 "$study/measure.py" profile "$root" "$new"
python3 "$study/check.py" "$root"
```

The runtime cache path can affect a linked module’s SHA-256.
As an independent cross-check, we restored the original cache path,
rebuilt all five [previously recorded modules](../2026-12-18-contify-cost/verified.tsv) and matched their digests.
Each [historical module](identity.tsv) reproduced the same adjacent success and failure
as the clean build using the default cache.
