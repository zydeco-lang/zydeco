# Overlapping native suspensions

One Zydeco call can suspend 32 continuations that all need the same eight bindings.
With the default `br` fragment and `local` representation, the collector updated 256 stack slots
while promoting only eight objects (192 bytes).
The saving available from sharing is in capture traffic and root visits.
The collector already preserves object identity.

These results support keeping `br/local` as the default.
Sharing captures could reduce repeated saves when several continuations need the same bindings.
The AVL sample showed no duplicate destinations among updated stack slots,
and the timings do not establish a speedup from sharing.

## Which source programs reach the case?

The [generator](measure.py) nests 32 `do` expressions in `dive`.
Each waiting computation uses eight `Cell` parameters after the inner result arrives.
A rolling checksum depends on their contents and on the order of resumption.
A tail loop at the bottom allocates 12,000 disposable cells before returning.

- In `straight`, nesting the expressions directly leaves one eight-field continuation plus the final caller.
  In `shared`, placing a returning integer comparison with two branches between layers keeps 32 distinct continuations
  in the same invocation.
  The default [branch-join fragment](../../references/compiler/src/sps.md#correspondence-with-sps)
  installs 31 continuations before their splits and the last one at the recursive call.
  Both programs print `803036`.
- In `recursive`, 32 invocations install one continuation each.
  They have separate parameter bindings that point to the same eight objects.
  This produces the same root counts as `shared` with just two static packages.
  In `tail`, 1,024 tail calls leave zero suspended words at collection.
- In `early`, the deepest branch returns immediately.
  In `short`, a recursive call enters the base case with zero loop iterations.
  Both save the 256 fields before returning and neither collects.
  The highest written stack position rises from 289 to 298 words with the nine call arguments.
  With 12,000 iterations (`shared`) it stays at 298.
  These are eager saves.
  The [retired environment](../../proposals/native-frames.md#removed-experiments) had a distinct slot reuse event.
  Current [SSA bindings](../../references/compiler/src/native-emission.md#activation-lifetime) have no such event,
  and source closures cannot detach or replay the ambient stack.

The same `shared` input under `full` also left 289 SPS slots.
Under `dup` the executed path saved just eight fields and left ten slots,
but native text grew from 71,788 to 1,302,280 bytes.
In the existing [AVL benchmark](../../../bench/suites/data-gc/avl-map/main.zy) at 1,024 operations per loop,
`br/local` visited 24 and 40 SPS slots at two collections.
The first collection updated five slots and the second updated eight.
Within each collection all destinations were distinct.
This small sample cannot establish how often large overlaps occur or detect aliases among already tenured objects.

## Capture traffic and collection

The `pool8`, `pool64` and `pool256` runs hold the call depth and the 256 input cells fixed.
Only the choice of eight parameters per layer changes.
Each of the 32 continuations resumes once, innermost first.
Counts are for one minor collection.

| Distinct bindings used | Capture words saved | SPS + active root slots, local | Heap bytes copied, local | SPS + active root slots, boxed | Heap bytes copied, boxed |
| ---: | ---: | ---: | ---: | ---: | ---: |
| 8 | 256 | 289 + 1 | 192 | 66 + 4 | 2,496 |
| 64 | 256 | 289 + 1 | 1,536 | 66 + 4 | 3,840 |
| 256 | 256 | 289 + 1 | 6,144 | 66 + 4 | 8,448 |

The [shared layout](../../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout)
puts 256 fields and 33 code words directly on the stack under `local`.
Each field is saved once and consumed once on resumption (512 logical word transfers).
A shared copy of the eight common fields could avoid at most 248 saves before accounting
for references and lifetime metadata.
In the disjoint case the bound is zero.

`boxed` writes those same fields into 32 heap tuples and pushes 32 tuple pointers.
The final caller also has one environment word. Each tuple adds eight fields and a header,
so the collector copies another 32 × 72 = 2,304 bytes and scans 256 fields inside those tuples.
Reducing stack visits this way moves work into the heap.
The policies also differ in scalar and closure handling.

In `saving`, 10,864 preliminary iterations force the first `boxed` collection
while saving the next tuple after 16 installs (34 SPS and 19 active slots).
It copies 1,344 bytes. Before resumption a second collection copies the remaining 1,152 bytes (66 and 4 slots).
With `local` the saves allocate no tuples.
Both collections visit 289 SPS and four active slots, copying 192 then zero bytes.
The second visit still checks the promoted pointers.

## Capacity after unwinding

The [runtime](../../../runtime/clif.rs) grows the stack by copying the used prefix.
`shared`, `grow` and `deep` install 32 continuations in each of one, four and 32 invocations respectively.
Counts exclude the final caller from the number of suspensions and include its storage in every measurement.
The table counts 8-byte words. Peak includes temporary arguments.
Capacity at the deepest collection remains allocated through process exit, when all runs have zero used slots.
The last column separately models C instance reuse
by calling [the parking reset](../../references/compiler/src/native-runtime.md#runtime-instances)
in the probe after recording exit.
Only capacities above 8,192 shrink.

| Pending continuations | Policy | Peak used | Growth copies | Reserved at GC and exit | After reset |
| ---: | --- | ---: | ---: | ---: | ---: |
| 32 | local | 298 | 0 | 1,024 | 1,024 |
| 32 | boxed | 75 | 0 | 1,024 | 1,024 |
| 128 | local | 1,162 | 1,018 | 2,048 | 2,048 |
| 128 | boxed | 267 | 0 | 1,024 | 1,024 |
| 1,024 | local | 9,226 | 15,349 | 16,384 | 1,024 |
| 1,024 | boxed | 2,059 | 3,072 | 4,096 | 4,096 |

At 1,024 suspensions, `local` reserved 128 KiB and promoted 192 bytes.
`boxed` reserved 32 KiB and promoted 73,920 bytes including 8,192 bytes of tuple headers.
Stack bookkeeping adds 48 bytes per instance (three VM pointers, a boxed slice and a growth counter).
Code words already occupy stack capacity.
These figures exclude allocator overhead, the host stack and heap slack.
Promoted bytes are separate from reserved space.

## Reproduction and limits

Measured at `6a4d033915dc` on an Apple M5 Pro, macOS 27.2.1 arm64, Rust 1.100.0 and Python 3.15.2.
Use the release CLI, the default SPS passes, the cached native runtime and Apple `size`.
Run from the root with the [script](measure.py) from this study.

```sh
cargo build --release --locked --bin zydeco
python3 docs/evaluations/2026-12-19-native-overlap/measure.py > overlap.csv
```

The [measurements](results.csv) compare interpreter output with both native runs.
The original runtime and a temporary instrumented copy produced identical program objects
and benchmark counters for each row.
`packs` counts static SPSLow packages.
`fields` derives logical saves from the optimized environment patterns and known execution counts,
cross-checked against stack depth and relocated slots.
It excludes arguments, result words, compiler spills and physical CPU traffic.
The AVL control has data-dependent call paths, so its field count is left open.

Slash-separated values follow collection order.
A dash means no observation. `stack` and `frame` are the two ranges visited
by [the collector](../../../lang/host/src/gc.rs) on a collecting slow allocation.
These calls have no extra host slots.
`moved` counts rewritten stack slots and `distinct` counts their unique destinations.
The probe checks all collection counts and copied bytes against runtime totals.
All collections were minor. Heap quantities are in bytes and `copied` includes headers.
`survivors` measures tenured occupancy immediately after collection, excluding the triggering allocation.
Its peak can include old garbage.
`allocated` covers the whole run.

`peak` uses the highest overwritten slot in a stack initialized with a spare marker.
`growth_copy` sums the used lengths at growth.
`capacity`, `exit_capacity` and `reset` count reserved words.
`text` counts Mach-O object code bytes.
`us` gives the median of 11 uninstrumented process runs after two warmups, including startup and output.
These short runs do not isolate continuation latency.
