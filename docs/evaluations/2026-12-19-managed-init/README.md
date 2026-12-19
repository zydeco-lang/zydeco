# Single managed initialization from immutable byte ranges

Can we keep the checked bulk-copy path for arbitrary allocators and write each output byte only once
when the runtime owns construction?
This experiment tests a separate, explicit path for one or two ranges.
The [prototype](prototype.patch) applies to an archive.
The installed library, ABI and compiler stay unchanged.

**Append is the strongest candidate.** Across both targets and widths it ran 1.91–2.26× faster
on the measured loop and halved payload writes.
Keep delimiter splitting on the bulk path pending further study.

## Which calls qualify?

The [existing builder](../../../lib/std/text/materialize.zy) accepts a memory provider and an allocator.
For a nonempty result it requests scratch, checks the final cursor, imports and validates the bytes,
then releases scratch before calling the success continuation.
Those steps are observable.
A user can replace the memory provider even when a convenience wrapper passes its own heap allocator.

| Call site | Construction | Reason |
| --- | --- | --- |
| Explicit experiment on two immutable byte ranges | One opaque result after validation | Both sources are traced and no caller supplies storage. |
| Empty result in the experimental wrapper | Reuse the empty literal | No storage request is needed. |
| Any existing `try_*`, including calls with `heap` | Keep the bulk builder | Failure and release continuations can inspect the outcome. |
| Unknown provider, raw input, user callback or arbitrary list of pieces | Keep the existing implementation | Neither a closed set of roots nor exclusive initialization follows from the call type. |

The experiment adds a typed operation only in the archive.
Each input consists of an owner, byte offset and count.
A pair of continuations receives either a memory error code or a complete immutable string.
The Zydeco wrappers select the pieces. Append uses both owners.
Split keeps the original ordinal or delimiter search and publishes a prefix and a suffix separately,
with the second range empty in each request.
The prefix and suffix lengths come from the selected views.
This relies on both views touching the outer edges.
The ABI knows nothing about ordinals, delimiters, `Str` or the library view representation.

## Reservation and publication

1. Check signed offsets and counts before narrowing.
   Check both ends, their sum, the length word, alignment and the Native block limit.
   A valid empty range may start at the end.
   Bad layouts select error 0.
2. Validate the concatenation.
   An incomplete final scalar in the first span may borrow up to three leading bytes from the next.
   Validate that scalar in a four-byte stack buffer, then validate the remainder.
   Reject malformed text with error 2 before reserving a result.
   No byte borrow survives this step.
3. Keep only ranges and the checked length in the plan.
   Native publishes the SPS stack and three mutable root slots for the owners and success continuation.
   Validation has already ruled out the error branch.
   Reserve one opaque block through the normal allocator and reload both updated owners.
   Wasm reserves one aligned arena block and uses linear-memory offsets.
4. Copy the checked spans directly into fresh storage.
   Fill the length word and transfer the completed object.
   There is no managed allocation, callback or safepoint between reservation and transfer.
   Input spans may alias one another.
   The destination is disjoint and never exposed as an address.

The interpreter uses the same validation plan and converts owned bytes through its normal UTF-8 representation.
The one-reservation claim concerns Native and Wasm output storage.
Closures, intermediate values, collector relocation and Wasm arena chunk acquisition have separate costs.

## Safety checks

- The Native test fills a 72-byte nursery with two owners and a stand-in for the success closure.
  An invalid suffix selects error 2 without advancing the bump pointer.
  For valid input, tenured capacities of 128 and 48 bytes force one minor and one major collection in separate runs.
  Both copy 72 bytes, relocate the continuation and return the expected emoji and NUL
  in a single additional 24-byte cell.
  The compiled programs also exercise real continuations.
- Wasm rejects negative, out-of-range, 2³² and malformed inputs without advancing its arena.
  A two-range read from the same owner advances it by 16 bytes for a six-byte output and its length.
- A shared test compares every cut of each prefix of the fixtures with Rust UTF-8 validation,
  including overlong encodings, surrogates, values above U+10FFFF and incomplete scalars.
  The compiled and interpreted source checks exact content, NUL, combining characters, empty outputs,
  absent delimiters, split bounds, a scalar crossing the join and invalid second ranges.
- The unchanged [fault suite](../../../lib/tests/std/str-to-string.zy) passes on all three engines.
  It checks allocation denial, overwrite on release, import failure, second-copy rejection,
  release failure and simultaneous faults.
  A failed second copy still reports `Bounds` to cleanup if release also fails.

The result supports an explicit construction operation.
Automatic substitution would need proof of a known runtime provider, unobservable scratch
and failure behavior, immutable inputs and a closed write sequence.
In particular, a failed manual allocation can currently select `AllocationFailed`
while exhausting the managed heap can terminate the process.
The experiment makes no equivalence claim at resource exhaustion.
It neither injects managed OOM nor changes any existing call site.

## What changed in the benchmark?

Each batch consumes 65,536 input bytes.
Widths of 64 and 256 bytes mean 1,024 and 256 operations respectively.
The delimiter is a single byte. The [timings](times.tsv) include clean process duration
and the interval from the first argument lookup to the first integer write.
The table uses the latter.
Each cell reports the median of 12 active minus matched zero-iteration times in microseconds per batch.
The runner shuffles cases each round and balances variant and active order across rounds.
An initial warm-up round is discarded.
A win means a lower net time for direct in the same round.

| Backend | Operation | Input B | Bulk µs | Direct µs | Bulk / direct | Wins out of 12 |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| Native | `append` | 64 | 140.8 | 62.2 | 2.26× | 12 |
| Native | `append` | 256 | 63.7 | 31.3 | 2.03× | 12 |
| Native | `split_at` | 64 | 722.9 | 591.8 | 1.22× | 12 |
| Native | `split_at` | 256 | 519.8 | 482.2 | 1.08× | 11 |
| Native | `split_once` | 64 | 1332.9 | 1242.0 | 1.07× | 12 |
| Native | `split_once` | 256 | 1072.0 | 1070.9 | 1.00× | 4 |
| Wasm | `append` | 64 | 932.4 | 444.4 | 2.10× | 12 |
| Wasm | `append` | 256 | 255.1 | 133.8 | 1.91× | 12 |
| Wasm | `split_at` | 64 | 6164.8 | 5293.8 | 1.16× | 12 |
| Wasm | `split_at` | 256 | 4760.6 | 4559.8 | 1.04× | 12 |
| Wasm | `split_once` | 64 | 10501.5 | 10398.3 | 1.01× | 8 |
| Wasm | `split_once` | 256 | 8765.3 | 9195.5 | 0.95× | 0 |

The 256-byte Wasm delimiter split took 4.9% longer and lost all 12 paired rounds.
The corresponding Native result was effectively flat.
The measurements do not identify the cause.
The experimental wrappers also change control flow and how the selected ranges are projected.
Treat these as whole-path results. They cannot isolate the cost of the second copy or locate scan overhead.
Startup can dominate these batches.
For example, clean 64-byte append process medians were 3.01 → 2.97 ms on Native and 25.49 → 25.17 ms on Wasm.

## Allocation and writes per operation

The [counter table](counters.tsv) records active and control processes separately.
Subtract the control including setup, then divide by iterations.
Managed bytes include all generated values, using Native cumulative allocation or Wasm aligned arena requests.
Neither measures peak memory. Calls count Zydeco host entries, excluding WASI and GC.
All arrows run from bulk to direct.

| Operation | Input B | Native managed B | Wasm managed B | Payload written B | Calls |
| --- | ---: | ---: | ---: | ---: | ---: |
| `append` | 64 | 896 → 152 | 664 → 120 | 128 → 64 | 5 → 1 |
| `append` | 256 | 1,088 → 344 | 856 → 312 | 512 → 256 | 5 → 1 |
| `split_at` | 64 | 4,592 → 3,168 | 3,128 → 2,120 | 128 → 64 | 8 → 2 |
| `split_at` | 256 | 12,560 → 11,136 | 8,504 → 7,496 | 512 → 256 | 8 → 2 |
| `split_once` | 64 | 6,632 → 5,208 | 4,536 → 3,528 | 126 → 63 | 8 → 2 |
| `split_once` | 256 | 20,072 → 18,648 | 13,656 → 12,648 | 510 → 255 | 8 → 2 |

Each bulk append allocates scratch, copies two ranges, imports one string and frees scratch.
Each split builds two strings with one range each.
`array_copy_bytes` counts scratch writes and `published_bytes` counts the subsequent copies.
Direct writes `direct_bytes` once per output payload, with zero net scratch bytes.
These ASCII cases never need the stack buffer for a partial scalar.
The counters measure successful requested lengths at the copying sites and exclude headers,
padding, validation reads and GC movement.
In the 64-byte Native append batch the collector separately copied 776 bytes in three collections
for bulk and zero for direct.

[The checker](check.py) validates the sample grid, process output totals,
allocation and free sizes, payload accounting and call counts.
The benchmark checks aggregate lengths and iteration counts.
The separate semantic tests check content.
All 48 counter rows reproduced byte for byte on a second run.
Native allocation, collection and relocation totals also match each uninstrumented run.

## Reproduction

Run from the repository root on a machine with the [build prerequisites](../../../CONTRIBUTING.md),
the `wasm32-wasip1` target and Wasmtime.
The recorded host was an Apple M5 Pro with 48 GiB, macOS 27.2.1 arm64, Rust 1.100.0,
Wasmtime 51.0.1 with tail calls and Python 3.15.2.

```sh
study=docs/evaluations/2026-12-19-managed-init
python3 -B "$study/check.py"
mkdir -p target
export STUDY_DIR="$(mktemp -d "$PWD/target/managed-init.XXXXXXXX")"
python3 -B "$study/experiment.py" build
python3 -B "$study/experiment.py" measure
python3 -B "$study/check.py" "$STUDY_DIR/results"
```

[The driver](experiment.py) extracts revision `542d0d1aaecfe23c75faf16e36c8f44648915ccc` twice,
applies the patch only to `direct`, runs the Rust and source tests and builds release programs.
It shares the [workload](../2026-12-19-whole-string/strings.zy),
[measurement driver](../2026-12-19-whole-string/measure.py) and [range-copy probe](../2026-12-19-text-lowering/run.py)
with the previous studies.
Use a fresh directory for each build. The `count` action reruns just the probes after a build.
The recorded run reused the previous `40b3d678` bulk executables and sampled them again.
The intervening commit changes only documentation.
Rebuilding both trees avoids any dependency on that cache.
