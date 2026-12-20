# UTF-8 construction and traversal costs

[Whole-string operations](../references/library/src/memory/views-and-buffers.md#whole-string-operations)
use immutable text and shared views.
The [measurements](../evaluations/2026-12-18-sps-compiler-audit/README.md#text-and-callback-returns) motivate
separate experiments on publishing a result and traversing existing text.

## Direct publication

For an `N`-byte result assembled from pieces, the [materializer](../../lib/std/text/materialize.zy) writes `N` bytes
into scratch and the checked import copies `N` bytes.
Try initializing a single managed result for one or two immutable ranges when the runtime controls allocation.
Check bounds and sizes, root sources and continuations, reload moved sources and fill privately.
Publish only after proving UTF-8 validity or validating unknown bytes.

Keep the original path for observable allocator calls, escaping aliases and arbitrary callbacks.
[Fault tests](../../lib/tests/std/str-to-string.zy) must preserve allocation, copy,
import and release failures, including simultaneous faults.
Check independence by rejecting truncated `C3`, importing `C3 A9`, overwriting and freeing the source, then reading `é`.
Measure append and delimiter splitting separately.

## Ownership and traversal

A growable owner needs an allocator, capacity and release policy. With `View Str | Owned Buffer`, the first edit
of a view copies its selected bytes. Reusing storage requires exclusive access.
The existing [manual buffer](../../lib/std/memory/buffer.zy) allows duplicate handles,
so immutable publication still needs a snapshot or a proof of exclusive transfer.

Compare [backtracking](../../lib/tests/monadic/cbpv-monadic.zy) on saved views with whole-string parsing.
Preserve error locations and effect order on empty input, NUL, combining marks and four-byte scalars.
Keep nested views live across collections.
For [scans](../../bench/suites/memory-functors/utf8-scanner/scan.zy), hold bytes,
windows and checksum fixed while testing whether the accumulator pair can stay unboxed.
Measure copied bytes, reachable storage and elapsed time independently.

Unicode case mapping needs versioned data. Lossy decoding and UTF-16 need explicit error behavior.
Raw access to managed text needs a lifetime guarantee.
