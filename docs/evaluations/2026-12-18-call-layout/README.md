# Saved continuation environments in Wasm

In `e3d14531` the default `local` policy runs
[full Collatz](../../../bench/suites/tail-control/collatz-parity/codata.zy) at 500,000
under 8 MiB of Wasm linear memory.
It exits successfully and prints `62134795` followed by a newline.
The [earlier measurements](../2026-12-18-wasm-memory/README.md#live-stack-and-remaining-heap) found a shallow stack
but 12,000,000 bytes of heap traffic from saving continuations.
The [shared call layout](../../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout)
eliminates those tuples by storing captured fields on the stack.

## Measurements

The unmodified release compiler and runtime passed [108 of 108 executions](suite.tsv)
on arm64 macOS with Rust 1.100.0 and Wasmtime 51.0.1.
The matrix contains 12 sources, three fragments (`full`, `br`, `dup`) and three input scales
with `local` and the default pass plan.
Each run exited successfully and matched the manifest output byte for byte.
Only the additional Collatz experiment capped memory.

All four policies produced the same Collatz output without the cap.
The table combines the capped runs of the unmodified modules with [separate uncapped measurements](captures.tsv)
from a diagnostic build at 500,000.

| Policy | Unmodified run at 8 MiB | Capture tuples | Tuple bytes | Peak live stack words | Linear memory at exit (64 KiB pages) |
| --- | --- | ---: | ---: | ---: | ---: |
| `boxed` | Allocation failure, exit 134 | 500,000 | 12,000,000 | 7 | 201 |
| `direct` | Pass | 0 | 0 | 8 | 18 |
| `local` | Pass | 0 | 0 | 8 | 18 |
| `shared` | Pass | 0 | 0 | 8 | 18 |

At 200,000 the boxed control allocated 200,000 tuples of 24 bytes each.
All three other policies again allocated zero capture tuples.
In this workload the extra live word trades a small increase in stack depth
for the removal of one heap allocation per iteration.
The Wasm value arena still retains ordinary products, closures and strings.
The stream workloads therefore have no bounded-space guarantee.

The [diagnostic patch](captures.patch) scans the original arena before representation selection.
It marks the outer `VCons` at the head of a continuation residual by value ID.
Only the allocator call for that product sets the high bit of its word count.
The instrumented host clears that bit before allocating and counts each successful marked allocation and its size.
Inner products, scalars and other arena calls remain unmarked.
The probe also records the greatest live SPS depth after a push, and linear memory size at process exit.
Page totals include the WASI runtime and can vary by toolchain.
Production objects contain no probe.

## Reproduction

Run from the repository root with the `wasm32-wasip1` Rust target installed.
Use the implementation revision `e3d14531` or the documentation commit that records these results
for the unmodified build.

```sh
set -eu
cargo build --locked --release --bin zydeco
out=$(mktemp -d target/call-layout.XXXXXXXX)
cli=target/release/zydeco
src=bench/suites/tail-control/collatz-parity/codata.zy
for policy in boxed direct local shared; do
  "$cli" build "$src" -t wasm-sps --sps-fragment full --verify-passes \
    --representation "$policy" --build-dir "$out/$policy"
  module="$out/$policy/codata.sps.wasm"
  test "$(wasmtime run -W tail-call=y -- "$module" 500000)" = 62134795
  if [ "$policy" != boxed ]; then
    test "$(wasmtime run -W tail-call=y -W max-memory-size=8388608 -- "$module" 500000)" = 62134795
  fi
done
python3 docs/evaluations/2026-12-18-wasm-memory/check.py "$out" "$cli"
diff -u docs/evaluations/2026-12-18-call-layout/suite.tsv "$out/suite.tsv"
```

The optional control `wasmtime run -W tail-call=y -W max-memory-size=8388608 -- "$out/boxed/codata.sps.wasm" 500000`
failed to allocate another 65,536 bytes on this machine.
Future implementations may also improve this control.
The [8 MiB regression](../../../cli/tests/execution.rs) enforces only the required successful execution.

Run the [allocation probe](captures.sh) from the same repository with `e3d14531` in its history.
It builds a separate copy in a fresh directory under `target`, checks outputs,
allocation counts and bytes, and prints the table on stdout.
The script reports the copy’s location on stderr.

```sh
bash docs/evaluations/2026-12-18-call-layout/captures.sh
```
