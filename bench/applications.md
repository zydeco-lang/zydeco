# Application inputs and checks

Run `cargo bench-zydeco verify --workload effects-monads/log-analyzer --scale smoke` from the repository root.
Replace the workload and scale to select another case.
Each manifest lists three nonnegative integer arguments, three lines of expected output and a standalone Rust reference.
The reference generates its own inputs.
Compare variants with the same arguments, compiler settings and target.
Timings include setup and output.

For custom inputs, build the selected source with `zydeco build` and pass the three arguments to the executable.
Use the [diagnostic Wasm compiler](README.md#controlled-comparisons) only for event counts.
The `RETURNS` line counts host transfers with zero, one and two arguments in that order, including setup and output.
Zydeco parses the command-line arguments in library code.
A zero-work control includes the cost of parsing `0`, so differences can include the cost of parsing additional digits.

## Log analysis

[effects-monads/log-analyzer](suites/effects-monads/log-analyzer/bench.toml) takes rows,
decimal field width (minimum two) and error interval.
Zero disables errors. Every requested error alternates between a bad second field and a missing separator.
Both variants report valid rows, the sum of `100 * left + right` and the first bad row (one-based, zero for none).
The decoded control consumes the generator’s fields and failure tags directly.
The difference includes rendering the fields, joining them into a string, splitting it and parsing both numbers.
The `RETURNS` counts include the underlying memory operations used to construct strings.
Subtract a zero-row run at the same width before dividing allocated bytes or returns by rows.

## Breadth-first traversal

[data-gc/tree-traversal](suites/data-gc/tree-traversal/bench.toml) takes node count,
branching factor (zero means one) and child order (zero for ascending, otherwise descending).
Node `i` has up to `b` children starting at `b*i + 1`.
Both variants use a front list and a reversed back list.
The first passes queue operations as arguments. The second calls them directly.
For `n > 0`, the traversal requests `n - 1` pushes after seeding the root and `n + 1` pops including the empty check.
Inspect the loop with `zydeco build -t zir` to see which calls remain after lowering.
The result gives visited nodes, an order-sensitive base-257 checksum modulo 1,000,000,007 and peak queue length.

## Mandelbrot escape counts

[memory-functors/mandelbrot](suites/memory-functors/mandelbrot/bench.toml) takes square side length,
viewport and iteration cap.
Zero selects a square of width 3 starting at `(-2, -1.5)`.
Other values select width 1 starting at `(-1.25, -0.5)`.
The fixtures use power-of-two sides, so grid steps are exact binary fractions.
Iterate from zero until squared magnitude exceeds four or the cap is reached.
Both implementations use binary64 without fused arithmetic.
Check pixel count, total iterations and a row-major checksum of each escape count. Compare `boxed` and `local`
with `cargo bench-zydeco ablate --workload memory-functors/mandelbrot --representations boxed,local --include-wasm`.
Wall time divided by total iterations includes startup and grid traversal.

## UTF-8 scanning

[memory-functors/utf8-scanner](suites/memory-functors/utf8-scanner/bench.toml) takes byte length,
percent of multibyte blocks and one-based fault offset (zero disables injection).
An optional fourth argument sets the window size in bytes.
It defaults to eight. Each window groups whole blocks, so the size must be a multiple of eight from 8 through 800.
An invalid size exits with status 2 and empty stdout.

Blocks alternate deterministically between `abcdefgh` and `éλ🙂` according to `(37 * block) % 100 < percent`.
Each block holds eight bytes. Zydeco prepares two copies of the 800-byte period before scanning.
A window starts at the current byte offset modulo 800 and can cross the period boundary.
Only the end of the input can shorten a window. A partial final block can truncate a scalar.
An injected `0xff` can invalidate an earlier lead byte.
Both variants return the valid prefix’s scalar count, code point checksum
and first invalid sequence position (one-based, zero on success).
Rust validates a contiguous byte vector independently.
Zydeco decodes retained slices or copies each window with `bytes/aligned` first.
On a valid input the latter copies exactly the input length in payload bytes.
Both variants use `str/fold_left` to count scalars and update the checksum in one pass over each validated window.
Managed allocation telemetry excludes the retained payload.

Run `python3 bench/utf8.py "$probe"` with the [diagnostic compiler](README.md#controlled-comparisons).
The [driver](utf8.py) checks every width against the same Rust answer for a given input.
It records valid runs and matching zero-length controls.
Subtract the control for the same implementation, percentage and width to exclude construction of the shared period.
Fault recovery retries shorter prefixes and is checked separately.

## Union and find

[data-gc/union-find](suites/data-gc/union-find/bench.toml) takes element count (at most 1,000,000),
percentage of adjacent links (0 to 100) and query rounds.
Join the first `floor((n - 1) * percent / 100)` adjacent pairs in order, attaching the earlier root to its successor.
Each round tests connectivity from zero to every element.
Return link count, total hits and the checksum of the answer sequence.
The plain-label Rust reference checks the partition.
Append `--reads` to either Zydeco executable’s arguments to replace the checksum with parent reads,
including the second pass of path compression.
This chain deliberately favors compression on repeated queries.
Trees balanced by rank would give a different comparison.

## State machine dispatch

[control-codata/state-machine](suites/control-codata/state-machine/bench.toml) takes message count,
state count (at least one) and percentage of advance events.
The bounded counter starts at zero.
Event `i` advances if `(37 * i) % 100` is below the percentage and retreats otherwise.
An out-of-bounds event preserves the state. Both variants return final state,
checksum of all states after processing each event and the first rejection (one-based, zero for none).
Rust interprets a transition table.
Compare codata and direct calls with the default plan and `--sps-passes none`.
The probe’s `TAIL_CALLS` pair counts direct and indirect Wasm tail transfers emitted inside cases,
excluding local branches, startup and host calls.
Subtract the zero-message totals and divide by messages for each build.
The diagnostic copy reserves the two largest unsigned word counts as signals.
These events do not enter the allocation count.
