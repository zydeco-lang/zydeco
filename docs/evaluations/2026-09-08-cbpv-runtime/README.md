# CBPV runtime findings and further work

On 2026-09-08 the AMD64 backend ran the same code with different storage for suspended callers.
Delaying copies helped when callers resumed immediately.
Several suspensions sharing one activation could instead make copying more expensive than retaining the frame.
Cranelift later replaced both engines.

## Findings

### Preserve known contexts through lowering

A local entry could reuse bindings.
A return needed the suspended bindings, while an escaping closure needed independent storage.
See [current activation lifetimes](../../references/compiler/src/native-emission.md#activation-lifetime).

### Combine static layouts with dynamic storage

Reusing slots across disjoint lifetimes cut the largest sequential frame from 135 words to four.
A 7,000-level recursion still exceeded both fixed stores.
The growable store completed and kept its capacity.

### Delay preservation work until storage reuse requires it

Deferring snapshots until another entry needed the slots cut capture and restore traffic
from 179,960,000 to 2,680,000 words in `repeated-64`.
Similarly, [root enumeration](../../references/compiler/src/native-runtime.md#managed-allocation) can wait
until collection even when the caller must save live values earlier.

### Retention and compaction favor different workloads

In `sparse-deep-64`, deferred captures used 16,024 bytes against 88,152 for retained frames,
counting reserved words and metadata.
With 32 suspensions sharing eight bindings, deferred snapshots exposed 256 root slots against eight for retention.
Immediate returns exposed eight under either scheme.

### Managed allocation changes the relocation and lifetime contract

In a collector trace, precise roots excluded dead referents but the collector still copied each live frame in full.
Even a failed allocation could move live objects.
The caller had to recover them through updated handles.

### A shared executable Rust contract works

The retained and deferred engines ran byte-identical assembly on all ten timed workloads.
Each activation had at most one pending suspension.
Only the separate layout traces exercised overlapping suspensions.

### WebAssembly memory

After 100,000 tail iterations, exported linear-memory capacity reached 13.9 MB in `wasm-am` and 41.6 MB in `wasm-sps`.
Both accumulated heap objects. SPS also allocated linked stack nodes.
[Stack reuse](../2026-12-18-sps-compiler-audit/README.md#wasm-stack-and-heap) changed this comparison.

## Further work

The [frame proposal](../../proposals/native-frames.md#representative-checks-and-evaluation) separates copying,
root visits and retained capacity.
[Wasm reclamation](../../proposals/wasm-backends.md#open-questions) remains open.

## Evidence and limits

Commit `51d03fd79934` preserves the report, scripts, data and manifests.
To inspect the report and replay the layout traces from the repository root, use Python 3,
Cargo and the project Rust toolchain.

```sh
git show 51d03fd79934:docs/evaluations/2026-09-08-cbpv-runtime/README.md
git ls-tree --name-only 51d03fd79934:docs/evaluations/2026-09-08-cbpv-runtime
study=$(mktemp -d)
git archive 0f0f311f | tar -x -C "$study"
(cd "$study" && python3 docs/evaluations/2026-09-08-cbpv-runtime/layout-traces.py --release --output target/traces)
```

Compare the outputs with `layouts.csv`, `environment-layouts.csv` and `fragments-final-layouts.csv`
in the study directory.
For native timings, build each historical compiler with its own runtime in a separate checkout.
Use `26bc3132` for eager snapshots and `a12d087a` for deferred ones.
Enable `compact-environments` in a separate runtime copy for each compact variant and optimize the linked runtimes.
`environment-study.py --fragments` takes the compiler and runtime pairs recorded
in `fragments-final.json` (scale 10, seven samples).
On an Apple M5 Pro under Rosetta, deferred snapshots ranged from 1% slower to 6% faster than retained frames.
These runs preceded arithmetic normalization (`77ee657f`).

## Literature pointers

See the [frame literature](../../proposals/native-frames.md#literature-pointers) for the cost of sharing,
copying and preserving live state.
