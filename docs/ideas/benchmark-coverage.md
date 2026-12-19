# Which applications should Zydeco benchmark next?

When can a program choose an operation at runtime without paying for a new closure on every record?
How does the answer change if the program keeps old results alive?
A stream that discards every intermediate value and a query that retains many versions exercise different parts
of the compiler and runtime, even when both process the same number of records.

Use **log processing and dynamic queries** as a paired experiment.
Both can apply the same rules to the same records.
The log processor introduces strings, parse failures and host calls.
The query can run on already decoded integers, so it can expose the cost of choosing operations
at runtime without parsing in the loop.
A third program, an expression evaluator, tests whether the same conclusions hold for recursive computations.

This agenda covers the [nine original workloads](#current-suite-and-the-next-comparison),
the [first eight applications](#first-eight-applications)
and [33 further candidates](#further-candidates-by-application-domain).
The [first evaluation](../evaluations/2026-12-18-application-benchmarks/README.md) implements
all ten entries marked **Low** below.
Four extend the original comparisons and six add [new applications](../../bench/applications.md).
The tables preserve the original priorities and estimates.
The [follow-up questions](#questions-after-the-first-evaluation) use those results to isolate the remaining costs.
The [archived Wasm check](../evaluations/2026-12-18-call-layout/README.md#measurements) covered 108 executions
of 12 Zydeco implementations across three stack-passing style (SPS) fragments and three input scales.
Those implementations represent nine workloads.
Seven use tagged integers and two use boxed Int64 as their primary numeric contract.
Application domains below describe uses of the language.
The [manifest types](../../bench/src/manifest.rs) still classify workloads by five architectural tiers.

## How to read the priorities

Rank a comparison by the new behavior it exposes, how well it isolates one cause and the work needed to check it.
Give a cheaper experiment precedence when two comparisons answer the same question.

| Priority | Reason to run the experiment |
| --- | --- |
| P1 | Establish a missing control or cover a distinct gap in the first eight applications. |
| P2 | Extend a first comparison to another representation, algorithm or input distribution. |
| P3 | Combine several mechanisms once smaller programs can explain their costs. |

Cost estimates cover a deterministic input generator, a Zydeco implementation,
an independent answer and three manifest scales.
**Low** reuses an existing program or a small kernel with a simple reference.
**Medium** adds a structured generator, a second encoding or a stateful reference.
**High** needs a language subset, an execution model or numerical validation across several stages.
Estimates exclude new runtime instrumentation.

## Current suite and the next comparison

Each workload links to its [benchmark manifest](../../bench/README.md#suite-organization)
with the exact stdout for `smoke`, `standard` and `large`.
The independent checks use existing implementations on those inputs.
Extend the reference alongside the generator for any new input dimension.
The input column describes arguments accepted today.
Priority and cost apply to the proposed experiment only.
A source variant requires a separate implementation.
Changing a constant in a source file can also change what the compiler knows,
so record that distinction when comparing it with a runtime argument.

| Domain and workload | Current input | Independent check | Next comparison and signal | Priority / cost |
| --- | --- | --- | --- | --- |
| Streams and indexing [`retained-stream-query`](../../bench/suites/control-codata/retained-stream-query/bench.toml) | Tree size and range length | Rust fold plus 64 lookups | Cross both inputs. Isolate specialization by tracking bytes per additional item at fixed tree size. | P1 / Low |
| Stream processing [`codata-streams`](../../bench/suites/control-codata/codata-streams/bench.toml) | Range limit | CPS and Rust sums of odd mapped values | Hold the range fixed. Compare pull and push with specialization on and off. Count remaining allocations. | P1 / Low |
| Integer control [`collatz-parity`](../../bench/suites/tail-control/collatz-parity/bench.toml) | Upper bound of starting values | Rust total steps from 1 through the bound | Compare `fix` and codata under `boxed` and `local`. Check capture allocations and stack depth separately. | P1 / Low |
| Effects [`state-exn`](../../bench/suites/effects-monads/state-exn/bench.toml) | Iteration count | Direct and Rust accumulator plus final state | Vary failure frequency at fixed iterations. Compare monadic and direct allocation per step. | P1 / Medium |
| Persistent data [`persistent-map-churn`](../../bench/suites/data-gc/persistent-map-churn/bench.toml) | Build size `n` also sets `4n` probes | Rust lookup sum including the final base lookup | Separate build size, probe count and update interval. Track allocation and GC copying independently. | P1 / Medium |
| Stream composition [`codata-pipeline`](../../bench/suites/control-codata/codata-pipeline/bench.toml) | Range limit | Rust sum after scans and expansion | Vary stage count at fixed range and output count. Compare fusion gains with code growth. | P2 / Medium |
| Ordered maps [`avl-map`](../../bench/suites/data-gc/avl-map/bench.toml) | One count for inserts and queries | OCaml sum of lookup results | Fix the key sequence and vary query count after building. Compare allocation in updates and reads. | P2 / Medium |
| Numerical kernels [`functor-stencil`](../../bench/suites/memory-functors/functor-stencil/bench.toml) | Iterations over two slots | C final signed value of slot zero after wrapping arithmetic | Compare the static functor with the same inlined arithmetic. Inspect residual calls and scalar boxing. | P2 / Low |
| Typed memory [`typed-array-view`](../../bench/suites/memory-functors/typed-array-view/bench.toml) | Iterations over 64 elements | C final signed accumulator with the same index sequence | Vary access stride at fixed size. Compare checked views and equivalent raw loads with the same valid indices. | P2 / Medium |

### A control that needs no new program

The [retained stream](../../bench/suites/control-codata/retained-stream-query/main.zy) builds its tree
before consuming the stream and queries it afterwards.
Cross the first two scales using the existing
[Rust implementation](../../bench/suites/control-codata/retained-stream-query/main.rs)
to check the two additional inputs.
Each cell below is the expected decimal output followed by a newline.

| Tree nodes | 300 range items | 200,000 range items |
| ---: | ---: | ---: |
| 64 | `157329978` | `154121255418` |
| 32,768 | `161930362` | `154125630522` |

Compare columns within a row to test sensitivity to stream length.
Compare rows within a column to measure the additional cost of building and retaining a larger tree.
Allocation during construction contributes to both totals.
To measure retention itself, sample reachable bytes during the fold.

The [retained-tree comparison](../evaluations/2026-12-18-application-benchmarks/README.md#existing-workload-controls)
fixed `br` and `local` and ran `normalize,localize,normalize,localize` with and without `specialize` between rounds.
At both tree sizes, only the specialized run allocated the same number of bytes at both stream lengths.
Use this control when [selecting a stage at runtime](#questions-after-the-first-evaluation) in `dynamic-query`.
The [stream study](../evaluations/2026-12-16-native-performance/README.md#stream-allocation-by-sps-fragment)
explains why switching fragments alone would also change which passes apply.

## First eight applications

The following order favors early comparisons that can change an optimization decision.
Each row lists separate input controls. Sweep one at a time within valid combinations.
A programming style or compiler setting belongs to the comparison, so both variants receive identical logical inputs.

| P1 order and domain | Independent inputs | Correctness check | Comparison and signal | Cost |
| --- | --- | --- | --- | --- |
| 1. Text · `log-analyzer` | Records, field width, malformed fraction | Independent parser gives valid count, sum and first bad row | Compare text with decoded rows. Track bytes per record and host returns with zero, one or two arguments. | Low |
| 2. Queries · `dynamic-query` | Rows, stages, number of runtime choices | Direct loop gives selected count and ordered result | Keep the chosen stages identical. Compare fixed and runtime plans with specialization toggled. | Medium |
| 3. Languages · `expr-evaluator` | Node count, tree shape, environment depth | Reference evaluator gives value or first error with a lookup trace | Compare recursion and explicit frames. Measure non-tail stack depth and capture allocation. | Medium |
| 4. Traversal · `tree-traversal` | Nodes, branching pattern, child order | Independent traversal gives visit order for each strategy | Hold breadth-first order fixed and specialize the abstract queue. Measure calls and peak queue length. | Low |
| 5. Numerics · `mandelbrot` | Grid size, viewport, iteration cap | Reference escape counts per pixel on stable grids | Hold arithmetic order fixed. Compare Float64 boxing and time per iteration. | Low |
| 6. Persistent data · `persistent-history` | Updates, key range, number of retained versions | Replay each sampled prefix in a plain map and check historical reads | Keep updates fixed. Compare allocation and bytes copied by GC as more roots survive. | Medium |
| 7. Search · `n-queens` | Board size, blocked cells, solution limit | Independent enumeration checks counts and first board in a fixed order | Compare direct and continuation-based search with identical pruning. Count allocations per visited node. | Medium |
| 8. Scheduling · `task-scheduler` | Tasks, yields per task, saved fields | Reference FIFO queue gives resume order and final task states | Compare explicit states with suspended closures. Measure bytes per yield and peak queued tasks. | High |

The scheduler earns a place despite its cost.
A queue keeps many suspended computations alive simultaneously.
Neither a deep recursive evaluator nor a stream that immediately consumes its next state exercises this pattern.
Start with deterministic, single-threaded round-robin scheduling.

### Questions after the first evaluation

**What costs remain in text processing?** The
[log comparison](../evaluations/2026-12-18-application-benchmarks/README.md#text-processing) changes both the producer
and the parser.
Generate fixed-width rows from a seed.
Measure rendering separately, then split and parse the same prebuilt rows.
Keep the decoded control with explicit failure tags and the same aggregation.
Vary field width and error frequency independently.
Include a valid pair, a missing separator and an invalid integer to exercise all three return arities
in the [host transfer test](../../cli/tests/runtime_errors.rs).
Subtract the empty run at each width and compare bytes per row with host returns by arity.

The [UTF-8 comparison](../evaluations/2026-12-18-utf8-scanner/README.md#allocation-model) separates allocation
per window, per Unicode scalar and per aligned payload byte.
The original loop indexed each scalar.
How much does allocation change when [the checksum loop](../../bench/suites/memory-functors/utf8-scanner/scan.zy) counts
and hashes scalars in one `str/fold_left` traversal?
Hold the byte stream, window boundaries and checksum fixed, then attribute allocations
to the individual operations inside that loop.
Measure invalid and truncated sequences separately because finding the valid prefix retries decoding.

**When does dispatch survive?** The
[state machine and tree traversal](../evaluations/2026-12-18-application-benchmarks/README.md#dispatch)
give two controls for a known callee.
Compare each with its direct version, subtract empty-input calls,
then inspect the remaining indirect call sites as SPS passes are enabled one at a time.
For `dynamic-query`, run the same predicates on the same decoded rows, choosing one stage at runtime.
Check the lowered program for a surviving indirect call and measure allocation per additional row.
If both plans specialize, repeat with the whole plan supplied at runtime.

**Which allocations depend on representation?** The
[Mandelbrot comparison](../evaluations/2026-12-18-application-benchmarks/README.md#algorithmic-work)
holds the arithmetic fixed while changing several representation decisions together.
The [backend experiments](backend-boundaries.md#order-of-investigation) describe how to isolate scalar boxing
and track any shift from heap allocation to stack space.

**Evaluation and traversal.** Adapt the [expression evaluator](../../lib/tests/monadic/nominal-expression-evaluator.zy)
and [abstract queue](../../lib/tests/cbv/breadth-first.zy).
Compare balanced and skewed inputs of equal size.
A lookup failure in the left operand must prevent effects in the right operand.
For traversal, check breadth-first and depth-first sequences separately.
Comparing queue implementations requires the same traversal order.
For the evaluator, repeat one tree with direct, continuation-passing and monadic code.
Check whether a gap already exists in the lowered program before investigating either emitter.

**Lifetimes and control.** Read old versions after the update loop to keep them reachable.
Include a run that keeps only the latest root.
Compare the update phase separately from the historical reads.
For search, compare first-solution and enumeration modes separately.
Use the [ordered search example](../../lib/tests/effects/nondet-monadic.zy) as a source of operations,
and check the number of visited nodes before attributing a difference to continuation representation.
A scheduler that reorders two yields should fail even if its final totals agree.

## Further candidates by application domain

Each row proposes one comparison. Several vary the algorithm or data layout explicitly.
In those cases, report the change in work separately from the effect of a compiler pass on either implementation.
For example, [union-find](../evaluations/2026-12-18-application-benchmarks/README.md#algorithmic-work)
shows why equal allocation can hide different amounts of work.
Count parent reads including the compression pass and vary the number of repeated queries at fixed chain length.

### Text and parsing

| Priority | Application | Independent inputs | Correctness check | Comparison and signal | Cost |
| --- | --- | --- | --- | --- | --- |
| P2 | `utf8-scanner` | Bytes, multibyte fraction, fault offset | Decoded scalars or first invalid byte | Byte views vs copied slices, bytes allocated | Low |
| P2 | `regex-matcher` | Input length, alternative count, mismatch position | Reference match spans for a shared syntax subset | Direct vs continuation-based backtracking, saved states | Medium |
| P2 | `word-frequency` | Tokens, vocabulary, skew | Sorted word counts from a plain dictionary | Copied vs shared keys, retained bytes | Medium |
| P2 | `csv-query` | Rows, field width, quoted fraction | Reference CSV reader gives projected fields and rejected rows | Eager vs selective decoding, bytes per row | Medium |
| P3 | `json-parser` | Tokens, nesting, escape density | Reference tree or error offset for a defined grammar | Recursive descent vs explicit frames, stack depth | High |

### Interpreters and language tools

| Priority | Application | Independent inputs | Correctness check | Comparison and signal | Cost |
| --- | --- | --- | --- | --- | --- |
| P2 | `bytecode-vm` | Instructions, opcode mix, stack depth | Reference machine gives final stack and instruction count | Opcode dispatch vs specialized blocks, calls per instruction | Medium |
| P2 | `lambda-interpreter` | Applications, lexical depth, captures | Substitution evaluator on terminating closed terms | Linked vs flat environments, bytes per call | High |
| P2 | `term-rewriter` | Term size, redex density, rewrite budget | Reference normal form or residual term at the step limit | Rebuild vs reuse unchanged subtrees, allocated cells | Medium |
| P3 | `small-typechecker` | Bindings, shadowing, first error position | Annotated terms with expected type or error location | Direct vs monadic error propagation, allocations before failure | High |

### Search and backtracking

| Priority | Application | Independent inputs | Correctness check | Comparison and signal | Cost |
| --- | --- | --- | --- | --- | --- |
| P2 | `maze-search` | Grid size, obstacles, target position | Reference search gives reachability and ordered path | Explicit vs suspended alternatives, peak pending states | Medium |
| P2 | `parser-combinators` | Tokens, alternative count, common prefix length | Direct parser gives value and consumed prefix or failure offset | Fixed vs runtime combinators, residual calls | Medium |
| P3 | `sudoku` | Puzzle count, clues, solution limit | Independent solver checks validity and bounded solution count | Undo log vs persistent boards, bytes per search node | High |
| P3 | `logic-search` | Facts, rule depth bound, branching | Bounded enumerator gives ordered substitutions | Shared vs copied substitutions, retained cells | High |

### Graphs and indexes

| Priority | Application | Independent inputs | Correctness check | Comparison and signal | Cost |
| --- | --- | --- | --- | --- | --- |
| P2 | `graph-bfs` | Vertices, edges, frontier shape | Reference distances including unreachable vertices | Queue specialization, time per examined edge | Medium |
| P2 | `graph-dfs` | Vertices, edges, path depth | Discovery and finish order for fixed adjacency lists | Recursive vs explicit stack, peak stack words | Medium |
| P2 | `union-find` | Elements, union fraction, repeated queries | Plain component labels give connectivity answers | Path compression on vs off, parent reads | Low |
| P2 | `persistent-trie` | Keys, key length, shared prefix length | Dictionary gives hits, misses and prefix counts | Packed vs boxed children, allocation per insertion | Medium |
| P3 | `dijkstra` | Vertices, density, nonnegative weights | Small all-pairs solver gives distances and unreachable set | Heap representations, allocation per relaxation | High |
| P3 | `topological-sort` | Vertices, fan-out, cycle placement | Check every dependency or a cycle witness with deterministic tie breaks | Mutable vs persistent indegrees, update cost | Medium |

### Numerics and simulation kernels

| Priority | Application | Independent inputs | Correctness check | Comparison and signal | Cost |
| --- | --- | --- | --- | --- | --- |
| P2 | `matrix-multiply` | Matrix dimensions, tile size | Exact small integer products and sampled dot products | Tiled vs row loops, time per multiply and code size | Medium |
| P2 | `convolution` | Image dimensions, radius, stride | Naive reference with explicit border handling | Checked vs interior loops, residual bounds checks | Medium |
| P2 | `spectral-norm` | Dimension, power iterations | Reference vector and norm within declared error | Generic vs specialized vector operations, scalar boxing | Medium |
| P3 | `n-body` | Bodies, steps, time step | Reference positions after short runs and energy drift bound | Arrays of records vs separate fields, time per interaction | High |
| P3 | `fft` | Power-of-two length, batches, input spectrum | Direct Fourier transform on small inputs and round-trip error | Boxed vs split complex values, allocations per stage | High |

### Events and stateful systems

| Priority | Application | Independent inputs | Correctness check | Comparison and signal | Cost |
| --- | --- | --- | --- | --- | --- |
| P2 | `state-machine` | Messages, states, transition skew | Table interpreter gives state trace and first rejected event | Codata vs direct dispatch, calls per transition | Low |
| P2 | `event-simulator` | Events, pending window, timestamp ties | Time and sequence ordered event log from a sorted list | Queued closures vs event tags, retained bytes | Medium |
| P3 | `actor-simulation` | Actors, messages, fan-out | Serial model gives mailbox order and final states | Specialized vs generic handlers, bytes per message | High |
| P3 | `traffic-simulation` | Vehicles, intersections, ticks | Reference trajectories and vehicle conservation | Batched vs individual transitions, work per tick | High |

### Data processing and storage

| Priority | Application | Independent inputs | Correctness check | Comparison and signal | Cost |
| --- | --- | --- | --- | --- | --- |
| P2 | `group-by` | Rows, groups, skew | Sorted key totals from a dictionary | Fused vs materialized groups, peak storage | Medium |
| P2 | `sort-merge` | Records, run length, duplicate rate | Stable sorted sequence with original positions | Streamed vs materialized merge, temporary bytes | Medium |
| P2 | `transaction-log` | Operations, rollback interval, key range | Reference replay gives commit trace and final map | Snapshots vs undo log, retained history | Medium |
| P3 | `hash-join` | Build rows, probe rows, match multiplicity | Nested loop gives sorted matching pairs including duplicates | Projected vs full payloads, build storage and probe cost | High |
| P3 | `query-engine` | Plan size, row count, repetitions per plan | Reference interpreter gives ordered rows and aggregate | Extend `dynamic-query` to reusable plans. Separate planning cost from execution. | High |

## What would count as evidence?

**Check the answers first.** Generate inputs deterministically and record the generator version, seed and arguments.
Use small cases to compare the entire observable result with an independent implementation and the Zydeco interpreter.
Include empty input, a boundary case and a deliberate failure where the contract admits one.
Check error location, effect order and the absence of later effects.
Keep expected process failures in regression tests.
For timed programs, encode handled errors in the output and verify exact stdout and successful exit at every scale.
For large traces, compare a count and an order-sensitive checksum with the reference.
Keep full traces for small cases.

**Make numeric checks reproducible.** Match integer width and overflow behavior.
For floating-point results, declare operation order, rounding assumptions and absolute
and relative error bounds before comparing runtimes.
Use a separate numerical check against the reference, then select stable fixtures with deterministic stdout
for the [benchmark driver](../../bench/README.md#telemetry-and-reproducibility).
For Mandelbrot, exclude points whose escape counts change under allowed rounding differences from timed grids.
Keep them as sensitivity tests.

**Measure one change at a time.** Keep the three manifest scales as repeatable checkpoints.
Run additional combinations as a separate sweep with their own expected outputs.
Record the compiler revision, target, fragment, pass sequence, representation policy and generated code size.
Use the [controlled comparison notes](README.md#controlled-cbpv-and-cbv-comparisons)
to separate translation costs from runtime behavior.
Measure setup separately where possible.
Otherwise label the whole process time and include identical setup in both variants.
Run native and Wasm correctness checks on the same inputs before timing.
Report repeated samples and uncertainty.

**Check what the target can observe.** Native exit telemetry can report cumulative allocation,
collection count and bytes copied.
Static allocation sites count code locations.
Dynamic counts by object kind, peak live stack words and reachable heap samples need separate probes where unavailable.
Keep instrumented runs separate from timings.
Wasm linear memory can grow while the reachable set stays small.
Follow the [backend investigation](backend-boundaries.md#order-of-investigation) before drawing conclusions
about reclamation.

Record measured results, commands, inputs and raw evidence in a dated [evaluation](../evaluations/README.md).
Revisit priorities when a cheaper comparison reproduces the same effect or an application exposes a new one.
