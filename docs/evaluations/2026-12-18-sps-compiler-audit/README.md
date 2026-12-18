# What can Zydeco shed for a CBV comparison?

On 2026-12-18 we reviewed Zydeco `edd09facecb4` against the *Stack-Passing Style* draft `993c6b725866` (Figure 1,
§§4–5 and §7.3).
The question is what changes when the **same** call-by-value (CBV) program goes through call-by-push-value (CBPV)
and stack-passing style (SPS) instead of a direct CBV compiler.

**Keep all three stack placements. Shorten the experiment first.** Use `none` to inspect placement,
then add `normalize` and `localize` one at a time.
Keep specialized loops and physical layout policies as separate comparisons.
The [maintenance review](maintenance.md) identifies code that could go even if the paper changed direction.
These are recommendations for experiments and cleanup, with no change to defaults.

Two findings limit the conclusions at the measured revision.
The compiler already translates CBV into CBPV during checking, so it supplies only one side of the proposed comparison.
The default `contify` pass changed a program’s output
on both backends [in the original run](#a-return-that-misses-its-caller).
The regression now passes after a conservative fix.

## Where the routes must diverge

Figure 1 relates two normalizing round trips.
The CBV side passes through linear-use continuation-passing style (CPS) to A-normal form (ANF).
The CBPV side makes the waiting stack explicit, normalizes its bindings and reconstructs CBPV.
Zydeco constructs a chosen SPS fragment directly, then proceeds to closure conversion.
The executable path does not implement the diagram’s two inverse translations or measure a speedup between its rows.

```text
today    @[cbv] ── check and elaborate ──► residual CBPV ◄── checked core source
                                               │
                                        full / br / dup
                                               ▼
                                        SPS + chosen passes
                                               │ closure conversion
                                               ▼
                                            SPSLow ──► Cranelift or Wasm
```

The [CBV checker](../../../lang/statics/src/check/term/cbv/mod.rs) gives even a value body a `Ret` classifier.
A source arrow becomes `Thk (A′ -> Ret B′)`.
[Application](../../../lang/statics/src/check/term/cbv/values.rs) evaluates the function first,
sequences its arguments left to right and forces it at the arity selected by its type.
The [residual program](../../../lang/ir/src/syntax.rs) has already lost this source distinction.
[Every compiled selection](../../../cli/src/compile.rs) uses SPS,
and even `none` still runs [closure conversion](../../../lang/stackir/src/pipeline.rs).
Neither `--representation direct` nor the
[hand-specialized `zydeco-direct` workload](../../../bench/suites/effects-monads/state-exn/bench.toml)
supplies a direct CBV compiler.

For a first controlled comparison, use closed, monomorphic functions, sums and `let` with one checked source.
Share the typing and argument-grouping decisions **before** constructing `Ret`, `Bind` and `Force`.
Feed the same decisions to a direct ANF translation with ordinary value-parameter joins
and to the existing [CBV translation](../../references/language/src/translations/call-by-value-and-call-by-name.md).
Let both sides share code across a split.
Forcing ANF to copy every continuation would choose the result in advance.

Compare the two intermediate programs first.
Count copies of the waiting code, residual calls, closure sites and values passed to joins.
For execution, lower both to the same first-order calling convention and backend,
accounting separately for any adapter to SPSLow.
This isolates the middle ends under one application binary interface (ABI).
A conventional machine call/return backend would answer an additional calling-convention question.
Check outputs, effects and failure order before timing.
Include a straight-line tail call, an unknown branch, a returned function, an escaping function
and [curried versus grouped effects](../../../lib/tests/cbv/multi-argument-effects.zy).

## What the branch actually shares

[The CBV program](via-cbv.zy) selects a function and applies it to `7`.
The left arm returns the identity, and the right arm returns a function capturing `11`.
[The hand-written CBPV variant](applied-match.zy) puts the same pure argument on the stack of a function computation.
The argument is already a value.
Moving an effectful argument ahead of function selection would need its own order-preservation argument.

With `br` after `normalize`, the two stacks just above the split have different shapes.
Here `k` prints the answer and exits.

```text
translated CBV     kont f -> f ! arg(7) :: k
hand-written CBPV  arg(7) :: k
```

A direct ANF compiler could also share the first case with a join `apply(f)`
whose body calls `f(7)` and prints the result.
This is a proposed control. The first program here shares that receiver in SPS.
`localize` turns that receiver into a procedure, but each arm still supplies a closure.
The second shares the argument itself and the continuation.
With `dup`, normalization sees the call in each arm and removes both function closures.
There are now two sites for the print operation.
Only one runs.

| Source | Fragment | Closure packs | Continuation packs | Closure opens | Print sites | Native bytes |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| Translated CBV | `br` | 5 | 2 | 1 | 1 | 120 |
| Hand-written CBPV | `br` | 3 | 2 | 0 | 1 | 96 |
| Either | `dup` | 4 | 1 | 0 | 2 | 96 |

These [measurements](probes.tsv) use `normalize,localize` and `local`.
Counts cover the entire printed SPSLow program, including the identical I/O harness.
Bytes are whole-run native heap allocations.
Each input gave the same byte count in its row and triggered no collection.
All three execution modes printed `7` with no argument and `11` with one.
`full` matched the `br` counts here.
With `br` and `normalize` alone, the CBV row has three continuation packs and still allocates 120 bytes.
One fewer static pack need not save heap space.

This example isolates a tradeoff between copying code and exposing a known call.
Both sources use Zydeco. The 24-byte difference cannot establish a cost of CBPV versus direct CBV.
A useful follow-up hypothesis is whether a translation can expose the pending argument
while keeping the output code shared.
The [tag, argument and continuation test](../../../lang/stackir/src/high/lower/tests.rs)
separately checks the stronger CBPV case.
Add nested splits with a fixed body and measure syntax growth before simplification
to test the draft’s scaling argument.
The [constant dispatch example](../../../lib/tests/core/dispatch.zy) alone reduces to `exit 0`
under `br` with `normalize`.

## A return that misses its caller

In [nested-return](../../../lib/tests/core/nested-return.zy), `loop +Use()` calls `helper`,
ignores its result and returns `1`.
Its caller ignores that result and returns `2`.
Supplying an argument bypasses the loop and returns `4`.
Both targets exited successfully and passed `--verify-passes` in every row.
Each cell gives stdout without and with the argument.
The interpreter gave `2 / 4` throughout.
Omitting all pass, fragment, representation and inspection flags also reproduced `1 / 4` on both targets.

| Ordered SPS plan | `br` and `dup`, both targets | `full`, both targets |
| --- | --- | --- |
| `none`, `normalize,localize` or `normalize,localize,specialize` | 2 / 4 | 2 / 4 |
| `normalize,localize,specialize,contify` | **1 / 4** | 2 / 4 |
| `normalize,localize,specialize,normalize,localize` | 2 / 4 | 2 / 4 |
| `default` | **1 / 4** | 2 / 4 |

In the original dump `stack_contains_ambient` stopped at the inner `Kont`.
`validate_tail_rec` admitted the helper call in a loop with a single external caller.
`try_contify_call` removed the caller’s continuation and redirected direct ambient returns to a fresh join,
but its return collector never entered the helper’s continuation.
The `Done` arm reached the join and the `Use` arm still returned `1` to its ambient stack.
[Continuation packaging](../../../lang/stackir/src/low/convert/fold.rs) preserves that residual stack.

The [fragment suite](../../../lang/tests/tests/suite/sps_fragments.rs) runs 16 programs
with `default`, `none` and `localize,normalize`.
That last plan reverses the first two default passes.
Its [harness](../../../lang/tests/src/lib.rs) checks exit status, and some programs check answers internally.

**After the fix.** [Contification](../../../lang/stackir/src/high/contify.rs) now requires direct ambient returns
or tail transfers to the loop or checked local helpers.
Both join rewrites use the exits found by the same analysis on the cloned body.
The [stdout regression](../../../lang/tests/tests/suite/sps_fragments.rs) checks `2`
and `4` before and after `contify` and under the default plan in every fragment.
On rerunning the 42 probe rows, the interpreter, native and Wasm executions agreed on both inputs in every row.
Only the four failing rows changed. Each now retains the fourth continuation package and prints `2 / 4`.
The [recursive CBV control](../../../lib/tests/cbv/recursion.zy) still produces two `join_arm` procedures
for `lastOpt` in `br` and `dup` immediately after the fourth pass.
The tables above retain the original observations.

## Which passes earn a place?

For `br` we compared the printed high-level SPS immediately before and after each occurrence
in the [default plan](../../../lang/stackir/src/passes.rs).
Each cell counts programs whose text changed.

| Inputs | Programs | Normalize 1 | Localize 1 | Specialize | Contify | Normalize 2 | Localize 2 |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| [CBV blocks](../../../lang/tests/tests/suite/cbv_sources.rs) | 14 | 14 | 14 | 1 | 3 | 6 | 0 |
| [Core fragment suite](../../../lang/tests/tests/suite/sps_fragments.rs) | 16 | 16 | 9 | 1 | 0 | 3 | 0 |
| [Benchmark implementations](../../../bench/suites) | 12 | 12 | 12 | 4 | 10 | 12 | 1 |

The [individual comparisons](passes.tsv) include the Builtin package and generated names.
They can count a renaming and miss changes to unprinted evidence.
A change indicates neither correctness nor speed.
Across the 42 programs the last `normalize` changes 21 dumps.
The final `localize` changes only [typed-array-view](../../../bench/suites/memory-functors/typed-array-view/main.zy),
where `letproc` occurrences rise from two to four.
This makes the sixth pass a candidate for a separate ablation.
Check emitted code and cost on that workload before removing it from a general-purpose plan.
The [previous native study](../2026-12-16-native-performance/README.md) varied several layers together.
Its gains cannot be attributed to any single pass.

For the article, separate four questions using the existing flags.

| Question | Selection | Evidence to inspect |
| --- | --- | --- |
| Where do frames go? | `full`, `br`, `dup` with `none` | Count named and copied frames in SPSLow. |
| What contracts locally? | Add `normalize` | Test forwarding versus non-tail calls and known versus unknown branches. |
| What code can stay second-class? | Then add `localize` | Compare escaping and call-only bindings, label placement and capture words. |
| What does tuning contribute? | Add one later pass at a time | Report stream specialization, loop rewrites, cleanup and layout separately, subject to output agreement. |

## Reproduction

Run from the repository root.
The recorded host was macOS AArch64 with Rust 1.100.0, Python 3.15.2 and Wasmtime 51.0.1.
The [script](reproduce.py) uses Python 3.11 or later.
Install the Rust `wasm32-wasip1` target for the WASI runtime.

```sh
cargo build --bin zydeco
cargo test -p zydeco-stackir --lib
cargo test -p zydeco-tests --test suite -- sps_fragments:: cbv_sources::
study=docs/evaluations/2026-12-18-sps-compiler-audit
python3 "$study/reproduce.py" passes
python3 "$study/reproduce.py" probes
target/debug/zydeco build "$study/via-cbv.zy" -t zir --sps-passes normalize --dump-passes --verify-passes
target/debug/zydeco build "$study/applied-match.zy" -t zir --sps-passes normalize --dump-passes --verify-passes
target/debug/zydeco build lib/tests/core/nested-return.zy -t zir --sps-passes default --dump-passes --verify-passes
target/debug/zydeco build "$study/capture.zy" -t zir --sps-passes localize --dump-passes --verify-passes
```

The Rust runs passed 187 and 32 tests respectively.
`-t zir` prints SPSLow. To see high SPS immediately after lowering, inspect the first `before SPS normalize` on stderr.
With `none` there are no optional passes to dump.
`passes` compares trimmed dump bodies without timing headers. `probes` counts printed sites,
runs both inputs on each backend and collects [native telemetry](../../../runtime/clif.rs).
The two entries in each pair follow the no-argument and `marker` runs.
The [archived table](probes.tsv) has four `agreement=NO` rows.
The rerun had none. The script reports differences on stderr and continues to collect controls.
Builds and processes must succeed.
To inspect the [capture controls](capture.zy), read the three `work` bindings after `localize` as described
in the [policy review](maintenance.md#capture-policy-check).
