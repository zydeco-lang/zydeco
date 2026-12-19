# Lowering text queries and copying managed ranges

## Findings and hypotheses

The [migration measurements](../2026-12-19-whole-string/README.md) isolated three costs.
One 64-byte append caused 74 host operations, including 64 checked reads.
Its result required 128 payload bytes of writes through scratch and 11,288 bytes of Native managed allocation.
Eliminating one copy alone cannot explain or remove that allocation.
The old direct append allocated 80 managed bytes.

Windowed scanning exercises another path. The one-pass scanner beat indexed access
on Native at an 800-byte window, yet used more managed bytes at every measured width.
Counting a single scan as one logical pass does not establish low overhead for its individual scalar operations.

This study keeps the whole-string algorithms in source and tests two changes separately.
Each comparison uses the same scanner algorithm as `b6eb0f7e` and the same input bytes, successful splits, output checks
and zero-work controls as the [original experiment](../2026-12-19-whole-string/README.md#measurement-design).

1. **I — Lower six read operations directly.** The compiled targets can use the existing immutable payload layout
   for byte lengths, byte projection and checked byte lookup.
   Scalar conversion needs tagged-value handling and a full-width validity check.
   Expect fewer host calls for all four workloads. Measure retained allocation costs independently,
   since crossing a continuation boundary can still require an environment.
2. **J — Copy checked byte ranges in bulk.** The library can hand a managed owner,
   offset and length to a synchronous memory operation.
   The destination stays private to the existing builder.
   Expect append to use two range copies regardless of length, and split to copy just its selected ranges.
   This keeps scratch and the checked final import.
   A scan that only consumes a view should see no extra bulk copies after setup.

The safety checks include negative and oversized indices, surrogate code points,
empty ranges, exact endpoints, and failure before any destination write.
Native reads must not carry an interior managed pointer across a collection.
Wasm must reject oversized inputs before converting offsets to 32 bits.

Remaining questions include per-iteration continuation allocation, shared parser input,
direct initialization of managed results, and ownership for growable builders.
Allocation-site measurements are needed before attributing the remaining managed bytes
to a particular compiler transformation.
