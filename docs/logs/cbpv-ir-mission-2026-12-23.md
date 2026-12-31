# CBPV as a Compiler IR: Mission Log

Date: 2026-12-23

This log tracks Zydeco's central research mission: determining what Call-by-Push-Value (CBPV),
lowered through Stack-Passing Style (SPS), buys as an optimizing compiler intermediate representation (IR)
when compared head-to-head against a prior-art Call-by-Value (CBV) compiler starting from the same CBV source language.
It records our candidate arguments, current empirical baselines, open compiler gaps,
proposed push-further directions, experimental design, and milestone checklist.

In keeping with the repository documentation layout, `docs/logs/` is a temporary home for active tracking.
As each claim matures into reproducible measurements, a concrete pass specification, an exploratory question,
or an approved contract, move the durable record into `../evaluations/`, `../proposals/`,
`../ideas/`, or `../references/` and trim this log accordingly.

## 1. Mission Statement and Thesis Framing

Our goal is to move beyond vague assertions that CBPV is "clean" and identify the exact properties
that justify adopting CBPV and SPS in a state-of-the-art optimizing compiler.
To survive scrutiny from builders of GHC Core, OCaml Flambda, MLton, and modern direct-style compilers,
any claim must separate fundamental consequences of the IR from engineering wins
that a strong CBV compiler also achieves.

A naive single-angle claim breaks down immediately.
Arguing that CBPV speeds up plain first-order CBV arithmetic invites an easy refutation:
on straight-line scalar loops and simple tail recursion, both A-normal form (ANF) with SSA and CBPV
with SPS lower to nearly identical Cranelift basic blocks over raw machine registers.
Furthermore, keeping an explicit runtime stack (`sps_storage`) can add save and restore traffic
on non-tail calls unless the compiler flattens environments or contifies local returns.
Conversely, treating CBPV solely as a nicer semantic calculus undersells dramatic,
already measured eliminations of allocation and dispatch across higher-order control, pull-codata pipelines,
and user-defined effect towers.

The table below evaluates five candidate ways to frame the thesis, pairing each claim
with the strongest counter-argument from prior art—specifically ANF with multi-argument join points (Maurer et al.,
PLDI 2017), CPS with contification (Kennedy, ICFP 2007), and Call-by-Unboxed-Value (Downen,
ICFP 2024)—along with the evidence Zydeco currently has and what remains missing.

| Perspective | Core claim | Strongest prior-art counter-argument | Current Zydeco evidence | Needed to prove or push further |
| --- | --- | --- | --- | --- |
| Raw performance | CBPV/SPS produces faster, lower-allocation native code on abstraction-heavy programs | On first-order code, ANF+SSA matches CBPV; backend codegen (LLVM vs Cranelift) dominates tight arithmetic | `state-exn` `@[monadic]` matches `direct` and `rustc` (`192 B`); M2 closed the 24 B branch-closure gap to `0 B` (`2026-12-23` study: `if_fn_app_capture` `48 MB → 0 B`, `wide_dispatch_5` `36 MB → 0 B`); M5 cut `tree_sum_i64` alloc `109.1 MB → 50.3 MB` | Extend `Closed`-label unboxing to `Ret` values; reduce dynamic-arm dispatch cost in `stage_dispatch_k`; add reuse credits for `persistent-map-churn` |
| Optimization simplicity | Polarity and linear stacks make core optimizations local, composable, and directly closed under substitution | GHC Core with join points achieves local control sharing without introducing a separate `Stack` sort or SPS lowering phase | Six-pass default plan plus M2 Force-of-Join, Projection-of-Join, CoCase-of-Join, and `uncurry.rs` give `O(k)` IR/object scaling (`321` vs `1,809` nodes at `k = 5`) with `0 B` allocation | Collapse multi-layer curried chains in `try_uncurry_let`; handle intervening effects in `find_saturated_calls` |
| Correctness and verification | Equational laws orient into passes, and `SPS_l` packages plus linear stack invariants enable mechanical inter-pass checking | Typed ANF/CPS compilers also verify IRs; `nested-return.zy` proved `Ret A` alone does not guarantee exit to the caller's frame | `FragmentValidator`, [word entry contracts](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md#word-entry-contracts), [partial source protocols](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md#partial-source-protocols), release-checked `CallLayout`, and 73-row stdout-verified M3 comparison | Differential fuzzing across interpreter, ANF, and SPS; connect [reachability regions](../proposals/reachability-regions.typ) and representation kinds to `SPSLow` |
| Multi-paradigm and CBN flexibility | One IR compiles strict (`@[cbv]`), non-strict (`@[cbn]`), codata, and effect-reinterpreted (`@[monadic]`) code and optimizes across boundaries | Strict languages rarely need CBN, and Haskell handles strictness via unlifted types plus demand analysis | `@[cbn]` is implemented (`b298437a`); M3 measured `cbn_thunk_elim` (`144 MB → 0 B`, `14.55×` user CPU) and `cbn_stream_fusion` (`304 MB → 0 B`, `28.62×` user CPU) | Lift the 3 `specialize.rs` preconditions (`is_simple_discardable`, non-empty args, direct `SReturn`) for pure recursive `@[cbn]` streams |
| Unified structural-polarity synthesis | Combining polarity (`Value` vs `Computation`), linear evaluation stacks (`Stack`), and typed ABI/control protocols delivers all four benefits in one IR | A combined claim risks seeming unfocused unless controlled experiments isolate what polarity and explicit stacks uniquely contribute | Shared `SpsLowProgram`, `CallLayout`, and `ScalarPlans` already feed both Cranelift (`aarch64`/`x86_64`) and structured WebAssembly | Controlled CBV-ANF vs CBPV-SPS study isolating compile-time IR wins, runtime stack effects, and cross-paradigm fusion |

### Recommended Overarching Thesis

The strongest defensible thesis combines the structural mechanism with the concrete engineering payoffs:
**state-of-the-art compilation through structural polarity and explicit linear stacks**.

Existing functional IRs force an architectural compromise.
ANF with join points preserves direct call/return stacks, yet hides pending argument
and observation frames behind nested calls and conflates inert values with potentially effectful expressions.
Continuation-passing style (CPS) exposes evaluation contexts, yet encodes linear return stacks
as first-class functions that global contification must later recover.

CBPV lowered to SPS avoids both compromises through a three-way syntactic split: inert `Value` nodes (which are pure
and discardable by sort, including suspended recursive thunks), linear `Stack` frames (argument pushes,
codata destructor tags, and return continuations consumed exactly once along every path),
and active `Computation` terms (which drive execution against the ambient stack `•`).
That single split lets a compact, mechanically verified six-pass pipeline accomplish three goals simultaneously:

1. Collapse abstraction-heavy patterns—higher-order branch dispatch, demand-driven codata pipelines,
   and polymorphic `@[monadic]` relative-monad towers—into allocation-free register loops.
2. Express core rewrites as local, polarity-preserving equations with explicit sharing control (`full`,
   `br`, `dup`) and executable inter-pass verifiers.
3. Compile strict (`@[cbv]`), non-strict (`@[cbn]`), effect-reinterpreted (`@[monadic]`),
   native, and structured WebAssembly targets through one shared IR that optimizes across paradigm boundaries.

#### Two-Tier Stack-Passing Architecture and Syntactic Compiler Decisions

Milestone M3's split between compile-time abstraction elimination (`0 B`, `1.34×–28.62×` user CPU)
and run-time software-stack overhead (`fib(34)`, `stage_dispatch_k`, `tree_sum_i64(20)`) sharpens the thesis
into a two-tier IR aligned with the neighboring *Stack-Passing Style* paper: **`SPS` is the algebraic control IR**,
and **`SPSLow` (`zir`) is the structured managed assembly IR** (a C--/STAL analogue for CBPV).
Together they express four orthogonal compiler decisions directly in syntax—stack sharing (`full`,
`br`, `dup`), code escape and scope (`let • = S`, `LabelKind::Local`/`Closed`, existential packages),
physical representation kind (`SlotKind` / `ValueRep`), and physical calling/return convention (`LocalJump`,
`TailSps`, `PinnedTail`, `DirectCallRet`, `ExternC`/`HostControl`)—so each choice is local, composable,
and mechanically verified rather than scattered across backend-private side tables.
See [SPSLow as a structured managed assembly IR](../proposals/spslow-assembly-ir.md) for the canonical design,
Bounded Stack Discipline rules, and paired rejection invariants.

## 2. Current Empirical Baseline in Zydeco

Before proposing new passes or benchmarks, this section records the reproducible measurements already established
in the repository on Apple M5 Pro (`aarch64` macOS).
These results mark our starting baseline, and later milestones must measure deltas against them rather
than conflating past wins with new work.

### Zero-Cost User-Defined Relative Monads (`@[monadic]`)

In the [December 1 baseline evaluation](../evaluations/2026-12-01-baseline-benchmarks/README.md),
[`monadic.zy`](../../bench/suites/effects-monads/state-exn/monadic.zy) allocated `127,372,128` bytes
versus `16,114,496` bytes for [`direct.zy`](../../bench/suites/effects-monads/state-exn/direct.zy),
a `7.9×` gap caused by monad dictionary dispatch and intermediate `+Err`/`+Ok` values.

After adding Case-of-Join contraction in [`branch_joins.rs`](../../lang/stackir/src/high/localize/branch_joins.rs),
CPS combinator inlining (`MAX_CPS_INLINE_COST = 44`), tail-recursive continuation contification
in [`contify.rs`](../../lang/stackir/src/high/contify.rs), and intra-case raw scalar promotion
in [`raw_scalars.rs`](../../lang/cranelift/src/raw_scalars.rs),
`zydeco build --target zir` on the current checkout compiles both `monadic.zy`
and `direct.zy` to the same single local recursive label `run_loop_local`.
The loop peels four `Int` arguments (`i`, `limit`, `state`, `acc`) and eliminates all monad dictionary dispatch
and `+Err`/`+Ok` heap constructors.
In the [December 16 native performance evaluation](../evaluations/2026-12-16-native-performance/README.md)
(`large` scale, `optimized-large.json`), `state-exn` executed in `5.804 ms` (monadic) and `5.817 ms` (direct),
with `192` bytes of total process allocation each, versus `5.405 ms` for `rustc`.

### Demand-Driven Codata and Pull-Stream Specialization

The [December 16 native performance evaluation](../evaluations/2026-12-16-native-performance/README.md)
combines coinductive call-pattern specialization in [`specialize.rs`](../../lang/stackir/src/high/specialize.rs),
nursery collection, flattened call layouts, and `CoCase` arm peeling in [`lower.rs`](../../lang/cranelift/src/lower.rs).
Across 12 `zydeco-exe` implementations at `large` scale,
geometric-mean speedup reached `6.22×` wall time (`7.19×` user CPU time).
Key workloads illustrate the scale of the collapse:

- `codata-pipeline` dropped from `4,050,002,304` allocated bytes to `192` bytes (`499.361 ms → 13.630 ms`,
  `36.6×`), versus `7.208 ms` for `rustc`.
- `typed-array-view` dropped from `516,006,168` bytes to `1,896` bytes (`61.842 ms → 4.318 ms`),
  versus `3.426 ms` for `cc`.
- `codata-streams` matched the hand-written CPS push stream at `2.410 ms` versus `2.510 ms` (`192` bytes each),
  versus `1.620 ms` for `rustc`.
- `collatz-parity` brought codata dispatch to exact parity with `fix` (`81.059 ms` vs `81.046 ms`,
  `192` bytes each), versus `46.282 ms` for `rustc`.
- On persistent recursive data structures, `avl-map` ran in `69.498 ms` (`169,875,968` bytes,
  vs `78.160 ms` for `rustc`) and `persistent-map-churn` ran in `484.703 ms` (`433,033,536` bytes,
  vs `419.549 ms` for `rustc`).

These figures establish two important guardrails. First, Zydeco already matches `rustc` on `state-exn`
and `avl-map` once abstractions disappear and raw scalars stay in registers.
Second, the `1.75×` gap on `collatz-parity` (`81.0 ms` vs `46.3 ms`) occurs identically on both `fix` and `codata`,
pointing to Cranelift backend code generation rather than CBPV dispatch overhead.

### Flattened Continuation Environments Versus Heap Capture Tuples

In the [December 19 native overlap study](../evaluations/2026-12-19-native-overlap/README.md),
the [shared call layout](../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout) placed
continuation capture fields directly on `sps_storage` under the default `br` fragment and `local` representation.
At 1,024 pending suspensions sharing eight live bindings, `local` reserved `128 KiB`
of stack capacity and promoted `192` heap bytes during collection, whereas `boxed` reserved `32 KiB`
and promoted `73,920` bytes (including `8,192` bytes of tuple headers).
However, `local` visited all `289` SPS slots at 32 overlapping suspensions even
when only eight distinct bindings existed, illustrating the real trade-off between heap allocation
and repeated stack saves.

### Exposed Gap on Translated CBV Higher-Order Branches

The [December 18 SPS compiler audit](../evaluations/2026-12-18-sps-compiler-audit/README.md#what-crosses-a-branch)
compared translated `@[cbv]` code against handwritten CBPV on a branch that selects a function and applies it to `7`.
Under the `br` fragment (with `normalize,localize` and `local` representation) after static closure storage,
handwritten CBPV allocated `24` bytes on both arms (zero closure allocation),
while translated `@[cbv]` allocated `24` bytes on the closed arm and `48` bytes
on the capturing arm (`24` bytes for a live closure record).
Inspecting [`branch_joins.rs`](../../lang/stackir/src/high/localize/branch_joins.rs) reveals the exact mechanism
and uncovers a high-leverage optimization discussed in Perspective 1 below.

## 3. Deep Investigation of the Five Perspectives

Each subsection below separates properties already established in Zydeco from hypotheses
and concrete compiler extensions that could push the system further.

### Perspective 1: Performance and Low-Level Representation

Straight-line arithmetic and first-order tail loops tie ANF and CBPV because both lower
to scalar registers and conditional branches inside one backend function.
The structural performance edge of CBPV and SPS appears when control splits sit beneath pending calls,
observations, or polymorphic effect stacks.

#### Sharing Whole Call and Observation Spines Across Branches (Force-of-Join)

Trace Levy's CBV translation on a branch returning a function that is immediately applied
to `7` and passed to a continuation `K` without reusing `f`:

```text
Source CBV:
  let f = (case b of L -> \x. x | R -> \x. c) in let y = f 7 in K(y)

Translated CBPV lowered to branch-join (br) SPS:
  let • = (kont f -> f ! arg(7) :: k) in
  case b
  | L -> • @ { \x -> x }
  | R -> • @ { \x -> c }
```

In [`branch_joins.rs`](../../lang/stackir/src/high/localize/branch_joins.rs),
`try_case_of_join` handles only continuations that immediately match constructors on the returned value.
Consequently, `kont f -> f ! arg(7) :: k` falls through to `try_plain_join`,
which turns the continuation into a one-argument procedure `letproc join(f)`.
Each branch arm then constructs a closure value (allocating `24` bytes on the capturing `R` arm) and passes it
to `join`, which performs an indirect call through the closure record.

Notice the negative dual of Case-of-Join, which we call **Force-of-Join**.
Whenever a branch-join continuation has the form `kont f -> f ! S` with `f` absent from the free variables of `S`,
and at least one branch arm returns a direct or let-bound closure `{ N_i }`,
substituting `{ N_i }` into the continuation gives `N_i[S/•]`.
Contracting the continuation produces:

```text
After Force-of-Join in branch-join (br) SPS:
  let • = arg(7) :: k in
  case b
  | L -> (\x -> x) ! •          -- normalizes to • @ 7
  | R -> (\x -> c) ! •          -- normalizes to • @ c
```

If an additional arm `D` returns an unknown dynamic closure `g`, Force-of-Join wraps only arm `D` locally
as `let • = (kont f -> f ! •) in D` while keeping `let • = arg(7) :: k` shared once above the branch.
Setup of `S` happens once (`O(1)` stack setup, zero duplication of `S` or `K`),
known arms eliminate closure allocation and indirect calls completely, and unknown arms retain the single shared spine.

This transformation pinpoints where `br` SPS pulls ahead of ANF with value join points.
An ANF join point `join j(x1, ..., xn)` abstracts over *values* rather than a pending multi-frame call
and observation spine `S = arg(v1) :: tag(.d) :: arg(v2) :: k`.
Across an `m`-way dispatch or `k` chained stage switches mixing known lambdas or codata objects with dynamic closures,
ANF must choose between duplicating the call spine into every arm or boxing each arm into a uniform heap closure.
Branch-join SPS with Force-of-Join shares `S` once while specializing known arms in place.

#### Polarity-Directed Arity Raising

Under Zydeco's CBV translation documented in
[binders, telescopes, and bidirectional analysis](../references/language/src/translations/call-by-value-and-call-by-name.md#binders-telescopes-and-bidirectional-analysis),
a grouped function `fn (x : A) (y : B) => e` translates to `Thk (A -> B -> Ret C)`, while a curried function
`fn (x : A) => fn (y : B) => e` translates to `{ fn (x : A') => ret { fn (y : B') => e' } }`. The two forms differ
observably when effectful code sits between the parameters, as tested in
[`multi-argument-effects.zy`](../../lib/tests/cbv/multi-argument-effects.zy).

Because CBPV syntactically distinguishes pure `ret { ... }` from effectful `do` prefixes,
the IR carries direct proof that a partial application performs no intermediate effect.
An SPS arity-raising pass can fuse `arg(a) :: (kont g -> g ! arg(b) :: S)`
with a known callee returning `• @ { let arg(y) :: • = • in M }` into a multi-argument stack consumer,
eliminating intermediate closures and continuation frames without a separate side-effect inference pass.

#### Further Native Representation Gains

To push recursive data and allocation-heavy workloads beyond the current baseline (`persistent-map-churn` at `433 MB`),
three open proposals target costs orthogonal to control sharing:

- [Escape and unboxing](../proposals/escape-unboxing.md) extends `RawScalarPlan`
  and representation selection beyond intra-case boundaries to cross-block `CallConv::Tail` calls, frame cells,
  and static allocation-reuse credits for linear constructor updates.
- [Procedure environment sharing](../proposals/procedure-environments.md) eliminates repeated capture pushes
  when a second-class procedure executes in the same dynamic activation as its caller.
- [Native frame alternatives](../proposals/native-frames.md) evaluates retained or heap activation frames
  against the current flattened `sps_storage` layout when many suspensions overlap on shared bindings.

### Perspective 2: Simplicity and Composability of Writing Optimizations

Evaluating optimization simplicity requires comparing the structural mechanics of ANF with join points,
CPS, and CBPV with SPS side by side.

| Engineering property | ANF + join points | CPS | CBPV + SPS |
| --- | --- | --- | --- |
| Closure under β-reduction and inlining | Fails when substituting `let` or `case` into a binding right-hand side; requires re-normalization | Directly closed under substitution | Directly closed under substitution (`{• -> M} ! S ==> M[S/•]`) |
| Stack discipline vs heap closures | Direct calls keep stack structure; multi-frame contexts stay implicit inside nested calls | Every return continuation becomes a first-class lambda; global contification must recover stack returns | `Stack` is syntactically disjoint from `Value`; tail-call elimination (`kont x -> • @ x ==> •`) is a local rewrite |
| Dead-code and field pruning | Needs purity/effect checks before dropping arbitrary `let` bindings | Needs purity checks because bindings and continuations share one term grammar | `Value` is pure and total by sort (including recursive thunks); backward [consumer demands](../references/compiler/src/sps/normalization-and-demand.md#consumer-demands) prune fields locally while preserving trapping primitives and `ExternCall` |
| Sharing vs specialization control | Encoded ad hoc across commuting conversions and join-point heuristics | Controlled implicitly by continuation inlining budgets | Enforced structurally by [the SPS fragment](../references/compiler/src/sps.md#correspondence-with-sps) (`full`, `br`, `dup`) |
| Local context specialization | Value-only joins cannot abstract over pending argument or destructor spines | Commuting happens uniformly, yet risks turning stack paths into closures if not contified | Pending spines stay first-class linear stacks; `specialize` and `contify` act locally on `br` and `dup` |

The repository already demonstrates these mechanics in the default pass sequence. Local reductions in
[normalization and demand](../references/compiler/src/sps/normalization-and-demand.md#local-reductions) orient closure
β, continuation β/η, closure η, and known argument/tag/product/coproduct eliminations.
[Second-class procedures](../references/compiler/src/sps/normalization-and-demand.md#second-class-procedures)
(`letproc`) let `localize` and `contify` share code without heap closure records, while
[coinductive call-pattern specialization](../references/compiler/src/sps/normalization-and-demand.md#coinductive-call-pattern-specialization)
eliminates pull-stream step constructors directly from explicit call stacks.

#### Pushing Further: Unified Polarity-Dual Elimination-of-Join

Right now, Zydeco handles positive sum matches (`Case-of-Join`)
in `branch_joins.rs` and `contify.rs`, while leaving related eliminations
in separate proposals ([join-point optimization](../proposals/join-point-optimization.md)
and [constructor normalization](../proposals/constructor-normalization.md)).
Polarity suggests unifying all four into one elimination-of-join principle:

- **Positive sum (`Case-of-Join`)**: push a constructor match into arms returning known constructors,
  factoring shared arm bodies into `LetProc`s (implemented).
- **Positive product (`Projection-of-Join`)**: push field selection or tuple unpacking into arms returning known tuples,
  avoiding tuple packing across branches (implemented in `dd66e3be`).
- **Negative thunk (`Force-of-Join`)**: hoist the pending stack `S` above the branch and push forcing
  into arms returning known closures (implemented in `dd66e3be`; closes the 24-byte audit gap).
- **Negative codata (`CoCase-of-Join`)**: push a known destructor tag and continuation spine
  into arms returning known `comatch` dictionaries (implemented in `dd66e3be`).

In parallel, we should derive closed-form bounds on static code growth and dynamic argument/capture traffic
for `k` nested splits under ANF with join points, `br` SPS, and `dup` SPS.
Recall from [SPS lowering](../references/compiler/src/sps.md#correspondence-with-sps)
that `dup` can grow `2^k` on `k` nested binary splits (even risking WebAssembly local limits),
whereas `br` keeps `O(k)` stack-let joins while exposing immediate elimination-of-join sites.

### Perspective 3: Correctness, Equational Reasoning, and Mechanical Verification

A compiler IR earns high-assurance credibility when its optimization rules descend
from a calculus with a sound equational theory and when every phase boundary runs an independent verifier.
CBPV and SPS deliver three concrete layers of assurance in Zydeco today:

1. **Equational justification of passes**: Levy's CBPV equations
   and the SPS/`SPS_l` laws directly justify local normalization, procedure localization,
   stack-let placement, and closure conversion.
2. **Typed closure and continuation conversion (`SPS_l`)**: As documented
   in [correspondence with `SPS_l`](../references/compiler/src/closure-conversion.md#correspondence-with-sps_l),
   closure records act as value existentials `Cl_B = ∃X. X × Label(X ⊘ B)` and continuation records act
   as stack existentials `Ko_A = ∃•Y. Label(A ⊘ Y) ⊘ Y`.
   Each block becomes closed over source variables, with explicit capture and residual-stack words.
3. **Multi-layer executable verification (`--verify-passes`)**:
   - `FragmentValidator` checks lexical single-ownership, linear consumption of `•`, non-capture of `•` by values,
     fragment-specific `LetStack` placement, and `LetProc` lexical scope.
   - [Word entry contracts](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md#word-entry-contracts)
     verify administrative entry roles and local provenance tying opened closure or continuation code to its exact
     environment or restored stack.
   - [Partial source protocols](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md#partial-source-protocols)
     retain a finite `ProtocolGraph` across normalization and closure conversion to reject incompatible codata tags,
     payloads, and polymorphic transfers.
   - `CallLayout` and
     [constructor results from callbacks](../references/compiler/src/representation-and-scalar-regions.md#constructor-results-from-callbacks)
     validate paired flattened pushes and entry patterns even in release builds.

#### Crucial Boundary Lesson: What CBPV Types Do Not Prove

A credible correctness argument also names its limits explicitly.
In the [December 18 audit](../evaluations/2026-12-18-sps-compiler-audit/README.md#correctness-and-pass-selection),
[`nested-return.zy`](../../lib/tests/core/nested-return.zy) exposed a bug where `contify` skipped an outer caller
and printed `1` instead of `2` even though both backends passed IR validation.
The root cause reflects a semantic fact documented
in [Ret and stack extent](../references/language/src/computations-and-control.md#ret-and-stack-extent):
`Ret A` classifies an installed continuation rather than a bounded physical frame.
Consequently, `TailRecBody::analyze` in [`contify.rs`](../../lang/stackir/src/high/contify.rs) had
to prove directly that every recursive exit transfers to the ambient `•` without capturing `•` inside a nested `Kont`.

#### Pushing Further on Verification

Two concrete steps strengthen the correctness claim beyond unit tests:

- **Differential testing across four oracles**: Generate random closed CBV programs with ordered effects,
  higher-order branches, recursion, and trapping arithmetic, and assert identical observable output
  and first failure across the `zydeco-dynamics` interpreter, the direct CBV-ANF-Cranelift baseline,
  CBPV-SPS(`none`), and CBPV-SPS(`default`) on both Cranelift and WebAssembly.
- **Lifetime and representation typing in `SPSLow`**: Connect the support-tracking rules
  in [reachability regions](../proposals/reachability-regions.typ) and representation-kind distinctions inspired
  by Call-by-Unboxed-Value to `SPSLow` verification, turning frame-cell residency and cross-block unboxed calls
  from trust assumptions into checked IR invariants.

### Perspective 4: Evaluation-Strategy Flexibility (`@[cbv]`, `@[cbn]`, Codata, and `@[monadic]`)

CBPV was designed to subsume both call-by-value and call-by-name in one calculus. Inside Zydeco,
[`@[cbv]`](../references/language/src/translations/call-by-value-and-call-by-name.md#call-by-value-blocks) is
implemented, [`@[monadic]`](../references/language/src/translations/monadic-blocks.md) composes cleanly around it
([composing with monadic blocks](../references/language/src/translations/call-by-value-and-call-by-name.md#composing-with-monadic-blocks)),
and [`@[cbn]`](../references/language/src/translations/call-by-value-and-call-by-name.md#call-by-name-blocks) is now
implemented (`b298437a`), elaborating call-by-name blocks into `CoreProgram`.

#### Call-by-Name as Native Stack-Passing Computation

Under Levy's call-by-name translation into `CoreProgram`, ground types translate to `Ret P`,
negative products become `codata`, and multi-argument arrows `A -> B -> C` translate
to `Thk [[A]]^n -> Thk [[B]]^n -> [[C]]^n`.
Lowered to SPS, a CBN function pops unevaluated thunks directly off the linear call stack—resembling a compiled Krivine
machine—without constructing intermediate curried closures or wrapping every ground result in extra strictness shifts.

#### Cross-Paradigm Optimization Across `@[cbv]` and `@[cbn]`

Because both `@[cbv]` and `@[cbn]` elaborate into the same `CoreProgram` and `SPS` pipeline,
adapters between strict and non-strict code are ordinary terms (`{ ret v }` and `do x <- ! t; ...`) visible
to the optimizer rather than opaque boundary stubs:

- When strict `@[cbv]` passes an already-evaluated value `v` wrapped as `{ ret v }`
  to a `@[cbn]` parameter `x : Thk (Ret Int)`, SPS `normalize` reduces `! { ret v }` inside the inlined
  or specialized callee directly to `v`, eliminating thunk allocation across the boundary
  without a standalone CBN strictness analyzer.
- When non-strict `@[cbn]` constructs a demand-driven codata stream consumed by a strict `@[cbv]` loop,
  `specialize` fuses producer and consumer into a single allocation-free state loop.

#### Keeping Call-by-Name Distinct from Call-by-Need

Levy's CBN re-evaluates a thunk on every force.
That semantics matches control combinators, short-circuiting predicates, and pull streams cleanly.
By contrast, Haskell-style Call-by-Need memoizes evaluation through update frames so shared thunks run at most once.
If Zydeco later explores memoized laziness, SPS should represent it explicitly via an update-frame stack constructor
or memoizing cell rather than conflating CBN with Call-by-Need.

### Perspective 5: Multi-Target Backend Portability and Universal FFI

One `SpsLowProgram` representation already drives both native Cranelift object emission
([activation lifetime](../references/compiler/src/native-emission.md#activation-lifetime))
and structured WebAssembly ([WebAssembly backend](../references/compiler/src/webassembly.md)),
sharing `CallLayout` and `ScalarPlans` while letting each target choose its physical stack transport
([backend boundaries](../ideas/backend-boundaries.md#benchmark-questions)).

Beyond internal targets, [CBPV as a universal FFI](../ideas/cbpv-universal-ffi.md) explores treating computation types
as explicit foreign control protocols.
Separating returning computations (`Ret A`), non-returning process stacks (`OS`),
polymorphic CPS callbacks (`forall (R : CType) . ... -> R`),
and multi-arity `HostTransfer` returns exposes the exact control agreement across C,
Rust, or managed runtimes rather than hard-coding one machine return convention into the IR.

## 4. Controlled Head-to-Head Experimental Design

Operationalizing [lowering CBV and CBPV to Cranelift](../ideas/README.md#lowering-cbv-and-cbpv-to-cranelift)
requires a bias-free comparison in which both compilers start from identical inputs and use competitive optimizations.

### Shared Typed CBV Front-End Boundary

Today, the `@[cbv]` checker in [`lang/statics/src/check/term/cbv/mod.rs`](../../lang/statics/src/check/term/cbv/mod.rs)
interleaves typing and telescope grouping with CBPV term construction (also noted
in the [December 21 recursive CBV study](../evaluations/2026-12-21-cbv-recursion/README.md)).
Extracting a shared typed CBV AST—initially covering closed, monomorphic programs with functions, products, sums,
`match`, `let`, and recursion—ensures both pipelines receive identical resolved types, grouped arities,
and pattern decisions before introducing `Ret`, `Bind`, `Force`, or join points.

### Two Competitive Pipelines Meeting at Cranelift IR

- **Pipeline A (prior-art CBV baseline: ANF + multi-argument local join points)**: Lower typed CBV directly to ANF
  with explicit local join points (`join j(x1, ..., xn) = ...` and `jump j(...)`, following Maurer et al., PLDI 2017).
  Equip Pipeline A with standard competitive passes: shrinking β/η reduction,
  dead-let elimination, constant and known-constructor folding, small-function inlining,
  non-escaping tail-function contification into local joins, and case-of-join commuting.
  Closure-convert remaining functions and emit Cranelift IR using native calls and returns for functions,
  basic-block parameters for joins, the shared `RawScalarPlan`, and the shared `zydeco-runtime` nursery collector.
- **Pipeline B (CBPV + branch-join SPS)**: Translate the same typed CBV AST to `CoreProgram`, lower to `br` SPS,
  run the SPS pass sequence (including Force-of-Join and polarity-directed uncurrying once built),
  closure-convert to `SpsLowProgram`, apply `CallLayout` and `LocalUnboxing`,
  and emit Cranelift IR (`CallConv::Tail` and `sps_storage`) with the same `RawScalarPlan` and `zydeco-runtime`.

### Isolating IR Effects from Physical Call Transport

To keep conclusions honest, separate two independent variables in every report:

1. **Post-optimization IR structure**: surviving heap closures, continuation packages, indirect calls,
   constructor allocations, and static code size as branch depth `k` grows.
2. **Physical call transport**: native CPU call/return stack (Pipeline A) versus `CallConv::Tail`
   over explicit `sps_storage` (Pipeline B), measuring peak stack capacity, growth copies,
   and GC root visits on deep non-tail recursion separately from hot tail loops.

### Decisive Comparison Workload Families

| Workload family | Primary question tested | Expected signal and falsification check |
| --- | --- | --- |
| First-order arithmetic and recursion (`fib`, `collatz`, `mandelbrot`) | Sanity control isolating native stack vs `sps_storage` transport | Parity on tail loops; quantify any non-tail overhead from `sps_storage` saves and root visits |
| Higher-order branch and stage dispatch (`(case b of ...) args`, chained `k`-stage query filters) | Can `br` SPS + Force-of-Join share multi-frame call spines without duplicating code or allocating closures? | Measure closure allocations, indirect calls, and code size vs `k`; falsified if ANF matches both size and allocation without extra duplication |
| Curried vs grouped higher-order combinators (fold, map, parser combinators with pure and effectful prefixes) | Does syntactic separation of `ret` from `do` simplify safe arity raising? | Eliminate intermediate closures on pure curried chains while matching observable effect order on [`multi-argument-effects.zy`](../../lib/tests/cbv/multi-argument-effects.zy) |
| Pull iterators and state machines (CBV closure iterators vs CBPV `codata`) | What does explicit destructor-tag dispatch enable for `specialize` and `CoCase` peeling? | Zero step allocations and direct arm jumps matching or beating defunctionalized CBV loops |
| Effectful CBV (`@[cbv]` inside `@[monadic]` state/exceptions vs explicit monadic CBV closures) | Does CBPV + SPS collapse layered effect interpreters more cleanly than ANF? | Compare allocations, indirect calls, and pass count needed to reach `state-exn` parity |
| Cross-paradigm `@[cbv]` + `@[cbn]` programs | Does one shared IR optimize seamlessly across strict and non-strict boundaries? | Verify thunk elimination for `{ ret v }` passed to CBN and fusion of CBN streams consumed by CBV |

## 5. Mission Roadmap and Status Checklist

- **M1 — Shared typed CBV boundary and Pipeline A (ANF + join points → Cranelift)**: *Completed (`6fed8612`).*
  - [x] Decouple typed CBV checking and telescope grouping from CBPV term emission
    for the closed monomorphic subset (`zydeco-cbv-anf`).
  - [x] Build ANF + multi-argument join-point lowering, competitive CBV optimizations, closure conversion,
    and Cranelift emission sharing `RawScalarPlan` and `zydeco-runtime`.
  - [x] Validate Pipeline A differentially against `zydeco-dynamics` and `SPS` (`none` and `default`).
- **M2 — Push SPS higher-order CBV optimizations**: *Core passes completed (`dd66e3be`); multi-layer uncurrying open.*
  - [x] Implement Force-of-Join, `Projection-of-Join`, and `CoCase-of-Join` in
    [`branch_joins.rs`](../../lang/stackir/src/high/localize/branch_joins.rs), closing the 24-byte closure gap from the
    [December 18 audit](../evaluations/2026-12-18-sps-compiler-audit/README.md#what-crosses-a-branch) to `0 B` in the
    [December 23 evaluation](../evaluations/2026-12-23-cbv-anf-vs-cbpv-sps/README.md#2-higher-order-branches-and-k-stage-dispatch).
  - [x] Prototype polarity-directed arity raising ([`uncurry.rs`](../../lang/stackir/src/high/localize/uncurry.rs))
    for pure curried functions while preserving effect order
    in [`multi-argument-effects.zy`](../../lib/tests/cbv/multi-argument-effects.zy).
  - [x] Empirically verify static IR/object scaling for `k = 1..5` nested splits across `anf-default` (`22 + 18k`,
    `6 MB × k`), `cbpv-br-default` (`106 + 43k`, `0 B`), and `cbpv-dup-default` (`49 + 55 × 2^k`, `0 B`).
  - [ ] Follow-up: collapse multi-layer curried chains in `try_uncurry_let` and handle intervening pure bindings
    in `find_saturated_calls` (`curried_multi_use` still allocates `43.2 MB`, `curried_rec` `24.0 MB`).
- **M3 — Controlled head-to-head evaluation (Pipeline A vs Pipeline B)**: *Completed (`ab94b4bd`).*
  - [x] Implement the six workload families
    in [`compare_pipelines.rs`](../../lang/cbv-anf/examples/compare_pipelines.rs),
    separating post-optimization IR metrics, allocation and GC root telemetry, code size, and wall/CPU time.
  - [x] Publish reproducible results and artifacts
    under [`docs/evaluations/2026-12-23-cbv-anf-vs-cbpv-sps/`](../evaluations/2026-12-23-cbv-anf-vs-cbpv-sps/README.md).
- **M4 — Multi-paradigm proof (`@[cbn]` + cross-boundary optimization)**:
  *Implemented (`b298437a`); pure recursive specialization follow-up open.*
  - [x] Implement `@[cbn]` elaboration into `CoreProgram` with paired accepted and rejected fixtures.
  - [x] Verify cross-boundary `{ ret v }` thunk elimination (`144 MB → 0 B`)
    and CBN-stream/CBV-consumer fusion (`304 MB → 0 B`) through SPS.
  - [ ] Follow-up: lift the three `specialize.rs` preconditions (`is_simple_discardable`, non-empty wrapper args,
    direct `SReturn` to ambient `•`) that currently prevent pure recursive 0-param/thunk-arg `@[cbn]` streams
    from triggering Stage S2 without an unthunked core adapter.
- **M5 — Interprocedural representation and verification tightening**:
  *`Closed`-label ABI completed (`387c0dda`); returns, reuse, fuzzing, and region typing open.*
  - [x] Implement `ClosedLabelAbi` (`RawScalar`, `Word`, `FlattenedTuple`) for reachable `LabelKind::Closed` labels
    in [`plan.rs`](../../lang/cranelift/src/plan.rs) (cutting `tree_sum_i64(20)` allocations `109.1 MB → 50.3 MB`).
  - [ ] Extend unboxing across `Ret` continuation returns (`tree_sum_i64` still boxes `24 B`
    per call) and implement reuse credits per [escape and unboxing](../proposals/escape-unboxing.md)
    and [procedure environment sharing](../proposals/procedure-environments.md) for `persistent-map-churn`
    and `avl-map`.
  - [x] Run 84-program deterministic differential suite
    in [`m5_differential_cbpv.rs`](../../lang/tests/tests/m5_differential_cbpv.rs) (`387c0dda`)
    across the interpreter and SPS/Cranelift configurations (`504/504` IR validations, `84/84` interpreter,
    `72/72` native, `14/14` `Boxed` vs `Local`).
  - [ ] Extend differential fuzzing to `zydeco-cbv-anf`,
    and connect [reachability regions](../proposals/reachability-regions.typ) to `SPSLow` verification.
- **M6–M9 — `SPSLow` structured managed assembly IR, calling conventions, and paper synthesis**:
  *Proposed in [spslow-assembly-ir.md](../proposals/spslow-assembly-ir.md#staged-implementation-milestones-and-paper-integration-m6m9).*
  - [ ] **M6:** Promote `SlotKind`, `ValueRep`, and `EntryAbi` into verified `zydeco-stackir::low` contracts
    with explicit scalar coercions, root-purity checks, and `zir` printing.
  - [ ] **M7:** Add `PinnedTail` unboxed continuation returns (`RawScalar`, `Tuple`,
    `SplitCtor`) to eliminate the `50.3 MB` return-boxing residual in `tree_sum_i64(20)`.
  - [ ] **M8:** Implement `DirectCallRet` Bounded Stack Discipline inference, `SpsLowValidator` checking,
    and Cranelift/Wasm direct call/return emission with `GcWord`-only shadow-stack roots (`fib(34)`).
  - [ ] **M9:** Evaluate `stage_dispatch_k` dynamic-arm dispatch options,
    and fold the four-axis decision framework plus M3 and M6–M8 evidence into the *Stack-Passing Style* paper.
    `m5_differential_cbpv.rs` already has the executable `SPSLow` abstract-machine oracle.

## 6. Session Log

| Date | Milestone / note | Durable pointer |
| --- | --- | --- |
| 2026-12-23 | Created mission log (`be86fd1a`); audited existing evaluations and source; pinpointed `try_plain_join` vs Force-of-Join as the cause of the 24-byte translated CBV branch closure gap; verified `state-exn` `monadic.zy` and `direct.zy` compile to identical `run_loop_local` IR | This document; [`branch_joins.rs`](../../lang/stackir/src/high/localize/branch_joins.rs) |
| 2026-12-23 | M2 (`dd66e3be`): implemented Force-of-Join, `Projection-of-Join`, `CoCase-of-Join`, and polarity-directed arity raising (`uncurry.rs`) | [`branch_joins.rs`](../../lang/stackir/src/high/localize/branch_joins.rs); [`uncurry.rs`](../../lang/stackir/src/high/localize/uncurry.rs) |
| 2026-12-23 | M4 (`b298437a`): implemented `@[cbn]` elaboration with `thunk-elim.zy` and `stream-fusion.zy`; documented 3 `specialize.rs` preconditions | [`thunk-elim.zy`](../../lib/tests/cbn/thunk-elim.zy); [`stream-fusion.zy`](../../lib/tests/cbn/stream-fusion.zy) |
| 2026-12-23 | M5 (`387c0dda`): added `ClosedLabelAbi` (`RawScalar`, `Word`, `FlattenedTuple`) in `zydeco-cranelift` | [`plan.rs`](../../lang/cranelift/src/plan.rs) |
| 2026-12-23 | M1 (`6fed8612`): added `zydeco-cbv-anf` (Pipeline A: direct CBV → ANF + join points → Cranelift) | [`lib.rs`](../../lang/cbv-anf/src/lib.rs) |
| 2026-12-23 | M3 (`ab94b4bd`): ran 73-row `--release` head-to-head evaluation (2 warmups + 11 samples, stdout-verified) across 6 families. Pipeline A wins `fib(34)` (`46.7 vs 56.9 ms`) and `stage_dispatch_k` wall time (`8.1 vs 13.9 ms` at `k = 5`, `30 MB` zero-copy GC); Pipeline B achieves `0 B` on `if_fn_app_capture` (`48 MB → 0 B`), `wide_dispatch_5` (`36 MB → 0 B`), `stage_dispatch_k` (`O(k)` IR `321` vs `dup` `1,809`), `pull_iter` (`344 MB → 0 B`, `13.23×` user), `state_exn` (`722 MB → 0 B`, `11.43×` user), `cbn_thunk_elim` (`144 MB → 0 B`, `14.55×` user), and `cbn_stream_fusion` (`304 MB → 0 B`, `28.62×` user); M5 cuts `tree_sum_i64` `109.1 → 50.3 MB` | [`2026-12-23-cbv-anf-vs-cbpv-sps`](../evaluations/2026-12-23-cbv-anf-vs-cbpv-sps/README.md) |
| 2026-12-24 | Skimmed neighboring *Stack-Passing Style* paper (`introduction.tex`, `cc.tex`, `conclusion.tex`, `compilation-problems.md`) and wrote the canonical `SPSLow` structured managed assembly IR proposal framing representation kinds (`SlotKind`/`ValueRep`) and calling conventions (`LocalJump`, `TailSps`, `PinnedTail`, `DirectCallRet`, `ExternC`/`HostControl`) as explicit compiler decisions (Milestones M6–M9) | [`spslow-assembly-ir.md`](../proposals/spslow-assembly-ir.md) |
