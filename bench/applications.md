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

## Log analysis

[effects-monads/log-analyzer](suites/effects-monads/log-analyzer/bench.toml) takes rows,
decimal field width (minimum two) and error interval.
Zero disables errors. Every requested error alternates between a bad second field and a missing separator.
Both variants report valid rows, the sum of `100 * left + right` and the first bad row (one-based, zero for none).
The decoded control consumes the generator’s fields and failure tags directly.
The difference includes rendering, splitting and parsing.
Subtract a zero-row run at the same width before dividing allocated bytes or returns by rows.
