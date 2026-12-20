# SPS compiler audit and follow-ups

The final `localize` changed only one of 42 programs in the audit.
A follow-up found it eliminated nearly all heap allocation there.
In the UTF-8 scanner, eliminating two thirds of native allocation saved only 2.2% of loop time.
The December 18–19, 2026 studies measured code shape, allocation and time separately on arm64 macOS
with Rust 1.100.0 and Wasmtime 51.0.1.

## What crosses a branch?

Two programs selected a function and applied it to `7`. Under `br`,
[translated CBV](../../../lang/statics/src/check/term/cbv/mod.rs) shared the receiver `kont f -> f ! arg(7) :: k`.
Hand-written CBPV shared `arg(7) :: k` itself.
Under `dup`, copying the call and print site into each arm let normalization eliminate both closures.
Both routes used SPS,
leaving the [direct CBV comparison](../../ideas/README.md#controlled-cbpv-and-cbv-comparisons) open.

With `br`, `normalize,localize` and `local`, both CBV arms allocated 120 native bytes
at `edd09facecb4`, versus 96 for CBPV.
At `9476f55be46b` the counts were 24 / 48 and 24 / 24 after
[static closure storage](../../references/compiler/src/representation-and-scalar-regions.md#static-closure-records).
Moving the variable capture from right to left moved the extra 24 bytes with it.

## Correctness and pass selection

In [nested-return](../../../lib/tests/core/nested-return.zy), `contify` skipped the caller.
Both backends passed validation and printed `1` instead of `2`.
Checking every returning path (`32febd61`) fixed the [regression](../../../lang/tests/tests/suite/sps_fragments.rs)
while preserving byte-identical native objects and Wasm modules for 12 benchmark implementations
across all three fragments.

In the expanded suite at `9476f55be46b`, the final `localize` changed seven of 54 dumps.
Adding it to `normalize,localize,specialize,contify,normalize` under `br` and `local` turned `run_loop`
and `yes` in [typed-array-view](../../../bench/suites/memory-functors/typed-array-view/main.zy) into labels.
At 300,000 iterations native allocation fell from 40,801,472 to 1,400 bytes and collections from 155 to zero.
Savings were `136n + 72` bytes for every tested iteration count `n`.
Five other programs saw no allocation change.

## Wasm stack and heap

Reusing consumed stack slots (`584330f4`) raised the Wasm pass count from 103/108 to 108/108.
For inputs 1 through 500,000, codata Collatz under `br` made 375,808,791 ordinary pushes with five words live at peak.
Under `full`,
the [shared call layout](../../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout)
at `e3d14531` let `local` trade one extra live word for 500,000 fewer capture tuples than `boxed` (12 MB).

Both `full` stream workloads could still exhaust the value arena.
In a separate `br` pull stream test, `specialize` cut native allocation from 41,000,216 to 144 bytes at 250,000 items,
matching the CPS control.

## Text and callback returns

Moving 64-byte append into Zydeco added 64 checked reads per result.
Native loop time grew 50-fold from `2fcaf9a2` to `b6eb0f7e`.
Direct reads and bulk copies then sped up that loop by 7.03× on Native and 8.36× on Wasm, mostly from bulk copying.
A [single-write prototype](../../proposals/utf8-text.md#direct-publication) helped append
but slowed 256-byte Wasm delimiter splits.

The [scanner](../../../bench/suites/memory-functors/utf8-scanner/scan.zy) read 45,056 scalars
from 64 KiB in 128-byte windows.
Counts subtract a zero-work run (`br`, `local`, default passes).

| Change | Native managed bytes | Wasm arena bytes |
| --- | ---: | ---: |
| Direct reads and bulk copies (`40b3d678`) | 9,326,592 | 6,258,688 |
| Static closed callbacks (`81463ddb`) | 4,018,176 | 2,719,744 |
| Separate tag and payload (`0e42fe06`) | 1,363,968 | 950,272 |

The last step traded 110,592 objects for one extra push and pop per return.
Of those returns, 45,056 had a single [proven receiver](../../../lang/stackir/src/low/layout/returns.rs).
Direct tail calls (`0a804eb0`) kept allocations unchanged and saved 1.0–1.6%
of native scan time across three window sizes.
All three Wasm intervals included zero.

## Original studies

The 13 reports, raw samples, scripts and probes are in `9476f55be46b`.
The branch and final-pass results above include reruns on that checkout.
To browse the originals from the repository root, run

```sh
git ls-tree -d --name-only 9476f55be46b:docs/evaluations
git show 9476f55be46b:docs/evaluations/2026-12-19-direct-returns/README.md
```
