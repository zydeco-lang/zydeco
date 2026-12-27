# When should a monadic block choose its implementation?

## Research question

A monadic block embeds a Zydeco call-by-push-value (CBPV) program inside another Zydeco program.
The two programs can interpret `ret` and `do` differently, giving the inner program its own effects.
As soon as the checker has typed the block, algebra translation expresses those operations as ordinary Zydeco calls.

**Could keeping the block’s original `do` structure visible to the compiler yield smaller binaries or faster programs?**

- **Compile early.** Could we compile the block once and embed the resulting lower-level program
  in other Zydeco programs?
  Could each caller still supply its own effect implementation and callbacks?
- **Compile late.** Could we keep the typed block intact until code generation and then,
  as with selective monomorphization, choose between sharing one generic implementation
  and specializing it for particular uses?

## What the experiments establish

Both experiments start from the translated program.
They establish a baseline for measuring what the original block structure could add.

In a shared State loop, specializing one common dictionary after algebra translation removed all eight `bind` sends.
Further normalization inlined the callbacks and brought median native time from 25.6 to 4.3 ms.
A separately compiled State worker also ran with callbacks defined by its client.
Across that boundary the compiler had to call them indirectly.

This case favors choosing the implementation in stack-passing style (SPS) before closure conversion.
It needed no access to the original block.
The study leaves the language and default compiler unchanged.

## What survives checking?

For a [monadic block](../../references/language/src/translations/monadic-blocks.md),
the [checker](../../../lang/statics/src/check/monadic.rs) selects the lexical `Monad` and `Algebra`,
synthesizes the payload once, and calls `AlgebraicTranslation::build` during the same judgment.
The [enclosing judgment](../../../lang/statics/src/check/term/boundary.rs) memoizes the wrapper separately.
The typed payload remains in the full [arena](../../../lang/statics/src/arena.rs).

For a computation `e : B`, let `L_M(B)` be the result type translated under carrier `M`.
The ambient caller sees `forall M . Thk (Monad M) -> L_M(B)`.
A type block abstracts over the carrier alone.
A value block abstracts over the carrier and dictionary as a static value function.
All three interfaces must be available when checking the surrounding term.

The executable path follows the wrapper
through [static elimination](../../references/compiler/src/elaboration-and-validation.md#static-elimination)
into [Core](../../../lang/ir/src/syntax.rs).
By then the original block boundary and the reason for each thunk are no longer explicit.
The interpreter and [SPS lowerer](../../../lang/stackir/src/high/lower.rs) both consume this residual program.

Write `L` for translation under `M` and the dictionary thunk `mo`. For `p : Ret A` and `q : B`,
the [term translator](../../../lang/statics/src/elaborate/monadic/terms.rs) generates the following schematic calls.

```text
L(ret v)           = ! mo .return L(A) L(v)                      (v : A)
L(do x <- p; q)    = Str(B) L(A) { L(p) } { fn x => L(q) }
Str(Ret C) L(A)    = ! mo .bind L(A) L(C)                        (after administrative reductions)
```

The [algebra](../../../lang/statics/src/elaborate/monadic/structure.rs) depends on the result `B` of the whole `do`.
An arrow passes its argument through the continuation.
A codata result distributes sequencing over observations.
An abstract `B` can receive its algebra as an argument.

Some simplifications hold across implementations. The left unit law
for the [result algebra](../../references/library/src/effects/relative-monads.md#algebra-laws) allows `do x <- ret v; q`
to run `q` with `x` bound to `v`.
For a general first computation, failure may skip the continuation and search may invoke it several times.

## One `do`, three compilation paths

Take the [benchmark worker](measure.py) with just one step.
When can the compiler replace the body of this block with a single call to `step`?

```zydeco
let (/Monad; /Algebra) = @(import("../../../lib/std/effect/monad.zy")) in
@[monadic] fn (step : Thk (Int -> Ret Int)) (x : Int) =>
  do y <- ! step x;
  ret y
```

The checker assigns `! step x` the type `Ret Int`, so `y : Int`.
The whole `do` also has type `Ret Int`.
Substituting both types in the rule above gives `Str(Ret Int) Int = ! mo .bind Int Int`.

After simplifying the structure applications, the current translation is equivalent to the following function.
The first thunk passed to `.bind` suspends the call to `step`.
The second holds the continuation that binds `y`.

```zydeco
let (/Monad; /Algebra) = @(import("../../../lib/std/effect/monad.zy")) in
fn (M : VType -> CType) (mo : Thk (Monad M)) (step : Thk (Int -> M Int)) (x : Int) =>
  ! mo .bind Int Int { ! step x } { fn y => ! mo .return Int y }
```

All three paths need this function’s type to check the surrounding program.
In particular, the caller must supply a callback returning `M Int`, even if the compiler defers generating the body.

By the [right unit law](../../references/library/src/effects/relative-monads.md#right-unit),
the whole body is equivalent to `! step x` for every lawful `mo`, even before a caller chooses a carrier.
The experiment tests what the compiler can recover from the method bodies alone.

Let `worker` be a thunk containing the original block.
Choose `State A = Int -> Ret (A * Int)` and `swap = { fn x s => ret (s, x) }`.
The callback returns the old state and installs `x` as the new state.
Compare the ordinary State dictionary `plain` with a deliberately unlawful control, `counted`.

```text
! worker State plain   swap 7 3    → (3, 7)
! worker State counted swap 7 3    → (3, 8)
```

With `plain`, `bind` passes the new state directly to the continuation and `return` pairs it with `y`.
The body becomes `do (y, next) <- ! step x s; ret (y, next)`, which has the same effect as `! step x s`.
With `counted`, `bind` increments `next` before resuming.
The extra increment violates right unit since `! swap 7 3` returns `(3, 7)`.
The checker accepts the method types, but `counted` fails the `Monad` contract.

| Stage | Current algebra translation | Compile early and embed a native unit | Defer instantiation (proposed) |
| --- | --- | --- | --- |
| After checking | The executable path follows the generic wrapper above. | The producer applies that wrapper to `State` and `plain`. | Retain the checked `do` with `! step x`, binder `y`, tail `ret y` and the result algebra. |
| Before seeing `swap` | Core erases type arguments. Calls on `mo` and the two thunks can remain, with no explicit `do` boundary. | The client sees the type of `run` with parameters `step`, `x` and `s`. The unit hides the body and fixes the dictionary. | Each use still points to the typed block. The compiler can wait for the actual dictionary before generating calls. |
| At the call with `plain` | Normalization can expose both methods and inline `swap`. | `! api/run swap 7 3` calls `swap` indirectly. | Specialize the `do` to `! step x s`, then inline `swap` if visible. |
| Negative control with `counted` | The translated calls execute the increment. | Testing this control requires a separate export. | Specializing the actual methods preserves the increment. Right unit does not apply. |

The interpreter and native compiler gave both answers above for the block and its hand translation.
The separately compiled unit returned `(3, 7)`.
Its final SPS still calls `step` and rebuilds the result pair.

The two [proposed designs](../../ideas/README.md#specializing-monadic-blocks) leave different decisions open.
An early SPS fragment could take `bind` and `return` as parameters so the embedding program could choose the dictionary.
Deferred instantiation could choose at code generation which uses to specialize and which
to share through the generic wrapper, including calls with an unknown `mo`.
The late SPS experiment below specializes already translated calls without consulting the checked `do`.

## Where is there room to optimize?

The default [SPS normalizer](../../references/compiler/src/sps/normalization-and-demand.md#sharing-and-discardability)
can select known `comatch` arms and inline small shared closures.
Count `tag(.bind)` and `tag(.return)` in the executable part of `--target zir`, after `[root]`.
Protocol declarations can survive dead code elimination.
These counts include explicit dictionary calls written by the programmer and are static sites,
so they give no execution frequencies.

| Existing program | `bind` | `return` |
| --- | ---: | ---: |
| [Ret](../../../lib/tests/monadic/monadic-int.zy) | 0 | 0 |
| [State with value functions](../../../lib/tests/monadic/value-functions.zy) | 0 | 0 |
| [State and exceptions benchmark](../../../bench/suites/effects-monads/state-exn/monadic.zy) | 0 | 0 |
| [State-preserving failure](../../../lib/tests/monadic/nominal-short-circuit.zy) | 4 | 2 |
| [One evaluator under two carriers](../../../lib/tests/monadic/nominal-expression-evaluator.zy) | 6 | 7 |

The narrow experiment below left all five counts unchanged.
In particular, the evaluator shares a recursive body between State and Exception.
The two implementations need distinct treatment.

## A shared worker with two callers

The [generator](measure.py) makes a function with `n` successive `do` bindings,
each calling `step` on the previous result, followed by `ret`.
It instantiates the block at `State A = Int -> Ret (A * Int)`.
Each of 100,000 loop iterations calls that same worker twice.
The first callback adds one to `x`, the second adds two, and both add the new `x` to the state.
Both numbers start at zero. A separate Python loop checks the printed sum of the final pair on every run.

In the shared version, both calls pass `State mo`.
After localization, the worker is a nonrecursive second-class procedure.
Both calls pass the same variable `mo` as their first runtime argument and different callbacks as their second.
The optimizer can use this fact without looking for a particular carrier, destructor spelling or source annotation.

The [experimental patch](propagate.patch) adds a restricted case
to the existing [SPS specializer](../../../lang/stackir/src/high/specialize.rs).
It examines only the first procedure after leading value bindings, requires a nonrecursive procedure
with at least two calls, and checks every call.
The first argument must be the same lexically enclosing variable bound to a `comatch` thunk.
The procedure, formal and actual must each have one binding.
The shared SPS traversal collects these facts before any mutation.

The rewrite replaces the leading argument pop with a local alias, removes that argument from every call,
and shortens the recorded entry protocol past any erased quantifiers.
It moves an existing variable occurrence from one removed argument frame.
No body is cloned and no thunk is forced by the rewrite.
This leaves ordinary SPS normalization to expose the actual method bodies.

```text
before     letproc p = pop mo; body(mo)         calls p(d, one, ...), p(d, two, ...)
after      letproc p = let mo = d in body(mo)   calls p(one, ...), p(two, ...)
```

### Timing the rewrite

The standard plan runs `specialize` between the first localization and contification.
The late plan moves `specialize` past the second localization, then runs three normalizations and one localization.
The stock compiler runs exactly the same plans as the patched compiler.
This controls for extra passes. The [raw measurements](results.csv) include both orders,
all samples, and the two-normalization control.

| Binds | Compiler and schedule | `bind` / `return` sites | Object B | Executable B | Allocated MB | Median ms |
| ---: | --- | ---: | ---: | ---: | ---: | ---: |
| 4 | Stock, default | 0 / 0 | 1,936 | 499,104 | 0 | 3.970 |
| 4 | Probe, default | 0 / 0 | 4,808 | 516,880 | 24 | 8.492 |
| 4 | Stock, late | 0 / 0 | 1,936 | 499,104 | 0 | 4.051 |
| 4 | Probe, late | 0 / 0 | 1,936 | 499,104 | 0 | 3.577 |
| 8 | Stock, late | 8 / 1 | 15,048 | 517,744 | 192 | 25.634 |
| 8 | Probe, late, two normalizations | 0 / 0 | 5,704 | 517,024 | 43.2 | 11.685 |
| 8 | Probe, late | 0 / 0 | 2,064 | 499,104 | 0 | 4.277 |
| 16 | Stock, late | 16 / 1 | 25,672 | 534,800 | 384 | 45.520 |
| 16 | Probe, late | 0 / 0 | 7,496 | 517,296 | 81.6 | 18.589 |

At eight binds the late rewrite made this loop about 6× faster.
The generated object shrank by 86%, while the linked executable shrank by 18,640 B (3.6%).
The Wasm module shrank by 3,014 B, from 2,325,909 to 2,322,895 B. Both modules printed the expected `1920000400000`
under Wasmtime.
The small changes in complete binary size reflect how much code lies outside this worker.

Eliminating dictionary dispatch alone leaves other costs.
With two normalizations the eight-bind worker still has eight `open-closure step` sites.
With three, the callbacks inline too. At sixteen binds, all sixteen calls to `step` remain.
Conversely, the four-bind case already inlines on the default compiler.
Specializing early disturbed that reduction and more than doubled its median time.
The late placement leaves its object size and zero allocation intact.
Small timing differences near process startup are noisy.

In the `mixed` control the second dictionary increments the state once more per `bind`.
As in the [single-step example](#one-do-three-compilation-paths), it violates the `Monad` contract.
Both compilers kept all eight `bind` sites and printed `1920001200000`, an extra 800,000.
This control checks that the probe distinguishes actual dictionary arguments even when their carrier types agree.

## How early can the block be compiled?

On the stock compiler, moving the annotation outside the thunk exposes a static value function.
In the following source sketches `body` stands for the same function in both versions.

```text
let worker = { @[monadic] body } in ... ! worker State mo step x s
let make = @[monadic] { body } in let worker = make State mo in ... ! worker step x s
```

The second form fixes the dictionary once while keeping `step` a runtime argument.
The thunk stays suspended.
This is a useful control for what a compiler might achieve by specializing the first form automatically.
The direct control threads `(x, s)` explicitly with ordinary CBPV `do`.

For a separate compilation test,
a [native unit](../../../cli/README.md#native-zydeco-units) exports the instantiated worker
as `Thk (Thk (Int -> State Int) -> Int -> State Int)`.
The client imports only the generated declaration, forces the initializer once and passes its two callbacks.
The producer source is gone before client compilation.
The generic export fails with `unsupported classifier` before publishing a manifest.
The current [unit interface](../../references/language/src/foreign-interfaces.md#native-zydeco-units) accepts the
concrete arrows, thunks, products and `Ret`, while the generic wrapper requires universal quantification and codata.

| Eight binds, stock compiler | Object B | Executable B | Allocated MB | Median ms |
| --- | ---: | ---: | ---: | ---: |
| Shared worker, default | 15,048 | 517,744 | 192 | 25.684 |
| Static factory, default | 5,704 | 517,024 | 43.2 | 11.801 |
| Static factory, late | 2,064 | 499,104 | 0 | 4.220 |
| Native unit, late | 9,144 | 517,264 | 43.2 | 12.011 |
| Direct State, late | 1,808 | 499,072 | 0 | 4.282 |

The unit fixes the carrier before the callbacks are available.
It enables reuse across programs but prevents the current optimizer
from seeing those callback bodies together with their caller.
The static factory and late probe reach the direct control’s allocation count in this case.
This leaves the potential benefit
of [retaining an explicit block](../../ideas/README.md#specializing-monadic-blocks) open for more complex programs.

## Reproduction and limits

Measured revision `b013288b` on an Apple M5 Pro, macOS 27.2.1, Rust 1.100.0, Python 3.15.3 and Wasmtime 52.0.1.
Use a release CLI, the default branch-join fragment and default representation.
The study uses the [native build tools](../../../cli/README.md#native-executables),
the `wasm32-wasip1` Rust target and Wasmtime.
Run from the checkout containing this study, with compiler and library sources matching `b013288b`.
The patch applies only to the temporary copy.

```sh
set -eu
study=docs/evaluations/2026-12-27-monadic-blocks
cargo build --locked --release --bin zydeco
work=$(mktemp -d target/monadic-blocks.XXXXXX)
git archive b013288b | tar -xf - -C "$work"
git apply --directory="$work" "$study/propagate.patch"
cargo build --locked --release --manifest-path "$work/Cargo.toml" --target-dir "$work/target" --bin zydeco
python3 "$study/measure.py" "$work/target/release/zydeco"
```

For a fixture, run `target/release/zydeco build PATH -t zir --verify-passes` and count the tags described above.
Use `--dump-passes` to see the actual arguments after `localize`.
The [driver](measure.py) records the exact pass sequences.
The `late-2` plan omits just the third normalization after specialization.

Each configuration has one untimed allocation run using `ZYDECO_BENCH_METRICS_PATH`,
two warmups and eleven interleaved timed runs in seeded random order.
Times include process startup and output. MB denotes 1,000,000 cumulatively allocated bytes.
Object sizes exclude runtime support and sum both objects for a separate unit.
Executable and Wasm sizes are whole files.
No compilation time, peak heap or cross-application savings were measured.
The synthetic loop isolates one sharing pattern.
The schedule is an experimental control, and its compile-time cost and effects on other programs still need evaluation.
