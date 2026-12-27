# Design ideas

These exploratory questions and research directions do not extend the current language or implementation contract.
Each idea names its implemented starting point in the [references](../references/README.md),
which own approved, implemented contracts.
Develop an idea into a [proposal](../proposals/README.md) when it has a concrete design,
alternatives, and validation criteria.
Keep observed implementation discrepancies in [todos](../todos/README.md).
Dated experimental reports and their evidence live in [evaluations](../evaluations/README.md).

- [CBPV as a universal FFI](cbpv-universal-ffi.md) explores typed adapters for foreign data and control protocols.
- [Where should the backends diverge?](backend-boundaries.md) pairs shared lowering decisions with benchmark questions.

## Language

### Refutable view coverage

The checker currently treats a view with a refutable nested pattern as opaque for exhaustiveness,
even though it may occur in matches and partial computation bindings.
Investigate grouping arms that apply the same resolved function with the same static arguments,
then checking their result patterns together.
Exhaustiveness over the whole codomain is sufficient; exhaustiveness only over the image needs additional evidence.
Define equivalence and conservative fallback before accepting new programs.
Pair collectively exhaustive result arms with a missing-result case and with distinct views that must not be grouped.
Current rules remain in [L7–L8](../references/language/src/value-functions-and-views.md);
[coverage conversion](../../lang/statics/src/validate/coverage.rs) maps refutable view results to `Opaque`.

### Shared view evaluation

Grouping view arms also raises an evaluation question: should grouped arms evaluate the transformation once?
Preserve arm order, bindings, and runtime value sharing; purity alone does not define an equivalence key or cost policy.
[L8](../references/language/src/value-functions-and-views.md) owns current value-function and view rules.

### Broader view heads

Consider arbitrary value terms as view heads instead of the current variable with optional type arguments.
Review parsing, lexical scope, diagnostics, and the static-elimination boundary together.
[L8](../references/language/src/value-functions-and-views.md) owns current value-function and view rules.

### Classifier pattern aliases

Review type and kind pattern aliases separately if pursued: their classification and scope remain unspecified.
Value-pattern usefulness work does not implicitly extend the admitted pattern language.
[L7](../references/language/src/patterns-and-coverage.md) owns current pattern aliases and their rejection boundary.

### Kind-witness introduction

Design introduction of kind witnesses separately from the implemented type-witness `pack` form.
Pair accepted packed values with ill-scoped or mismatched evidence.
[L9](../references/language/src/polymorphism-and-packed-values.md#module-interfaces-and-shared-openings)
owns current module composition.

### Computation witness routes

Extend computation application beyond its leading existential prefix only
with an explicit witness route through preceding products.
Preserve identity and non-escape checks;
value-function projection evidence alone does not implement this computation boundary.
[L9](../references/language/src/polymorphism-and-packed-values.md#module-interfaces-and-shared-openings)
owns current module composition.
The [compiler boundary issue](../todos/compiler-boundaries.md#nested-witness-diagnostic) tracks the current
diagnostic limitation; improving that rejection does not implement broader routes.

### Companion interface generation

Decide whether companion interfaces need generation or synchronization support.
Preserve the distinction between an inferred `typeof` contract and an explicitly authored abstraction boundary.
[L9](../references/language/src/polymorphism-and-packed-values.md#module-interfaces-and-shared-openings)
owns current module composition.

### Package-level parameterization

[Applicative sealing](../references/language/src/polymorphism-and-packed-values.md#applicative-sealing)
now handles capability and invariant diamonds across `val pi` factories, leaving overridable package slots on top
of `Copy → Resolve → Merge → Analyze` as an open design direction for static library swaps without `param val`.
See [source packages](../references/language/src/sources/packages.md#the-opaque-root)
and [standard library organization](../references/library/src/organization.md).

### Recursive admissibility

Specify stronger guardedness or positivity only after identifying the intended accepted recursive values and types,
their rejected cycles, and the property being established: normalization, representation, or logical consistency.
Dependency scheduling is not that proof.
[L3](../references/language/src/bindings-and-scope.md) owns current recursive component acceptance.

### Further storage boundaries

Checked record composition requires aligned, nonoverlapping fields; packed records, unions, runtime field placement,
and target-specific pointer facts currently need custom operations or raw access.
Each would need its own factory, state protocol, and target support: byte packing keeps field offsets
and accesses with alignment one; overlapping storage needs a statically known or tagged active member;
runtime placement must validate extent, offset, alignment, and nonoverlap before exposing a dynamic field;
stack, static, and arena storage need placement, lifetime, and release conventions;
stored managed references need rooting and scanning rules; pointer comparison and conversion need width
and provenance rules; and atomics and volatile access need dedicated primitive semantics.
Two smaller library additions are typed unchecked indexing that states the obligations it transfers
and a no-read discard transition for initialized storage.
None of these introduces source lifetimes without a separate decision.
[Manual Memory](../references/library/src/memory/manual-memory.md#manual-memory) owns the implemented layouts,
fields, arrays, and views; [memory compilation](../proposals/memory-compilation.md) owns the compiler gaps.

### Functional byte updates with allocation reuse

A functional update of immutable bytes must preserve every retained input and slice.
A copying implementation can allocate a private destination, apply validated edits,
and publish one retained result through CPS; reusing the input allocation additionally needs the
[compiler reuse obligations](../proposals/escape-unboxing.md#functional-allocation-reuse-proposed): exclusive access,
compatible layout, valid roots, and a control-flow account that the manual `Ptr` state protocol does not provide.
Start any reuse experiment with a complete, exclusive allocation and a same-length update,
and keep a copying fallback for shared inputs, slices, and escaped raw pointers.
Fallible codecs that cannot preflight completely need staging,
and non-contiguous storage needs a workload that justifies it.
Destination-passing style, OCaml's tail-modulo-constructor transformation,
and MLIR bufferization are the precedents for separating destination placement from ownership evidence.
[Retained bytes](../references/library/src/memory/views-and-buffers.md#immutable-owners-and-source-bytes)
own the current observations.

### Growable byte builders and incremental streams

Repeated immutable append is quadratic. A memory-backed writer could reuse the capability model for amortized pushes and
publish one immutable `Bytes` result through CPS destination construction, with growth reserving capacity before any
observable change and failure preserving committed chunks. A chunk-processing driver could pass each read chunk to its
consumer and request the next read only on completion, distinguishing EOF, read failure, consumer failure, and explicit
stop. Buffered and seekable streams, asynchronous protocols, and native paths are further extensions, each with its own
position, cancellation, or aliasing contract.
[Primitive Values and Capabilities](../references/language/src/primitives-and-capabilities.md#streams-and-process-arguments)
owns the current stream observations; the
[fixed-capacity buffer](../references/library/src/memory/views-and-buffers.md#byte-builders) is the implemented core.

### Further effect libraries

Ret, Reader, Writer, Option, State, Exception, and ordered depth-first NonDet are implemented as relative monads with a
shared transformer derivation. Further families would each need an implementation decision: delimited control, fair
search and pruning, parsers, free monads, validation accumulators, randomness, reader–writer–state bundles, resource
management, and asynchronous tasks. The admission constraint is that a carrier must compose with ambient computations
without changing their observable order; eagerly collecting nondeterministic results into a list is not an unrestricted
relative monad.
[Elementary effects](../references/library/src/effects/transformers-and-instances.md#elementary-effect-instances) and
[derived transformers](../references/library/src/effects/transformers-and-instances.md#derived-relative-monad-transformers)
own the implemented library.

## Compiler

### Lowering CBV and CBPV to Cranelift

The [SPS audit](../evaluations/2026-12-18-sps-compiler-audit/README.md#what-crosses-a-branch) compared translated CBV
with handwritten CBPV.
Both went through stack-passing style (SPS).
Which optimizations become local when the compiler makes a pending call explicit?
Which of those optimizations depend on keeping an explicit stack at run time?

The first priority is to build both lowering paths through to Cranelift IR.
Then derive which rewrites each representation admits, what makes them sound and what code remains.
Distinguish a limit of the representation from a rewrite the compiler has yet to implement.
Leave benchmarking for questions that remain open after this analysis.

Start both paths from the same typed CBV program, initially limited to closed, monomorphic programs with functions,
sums, `match` and `let`. Resolve types and
[argument grouping](../references/language/src/translations/call-by-value-and-call-by-name.md#binders-telescopes-and-bidirectional-analysis)
once, before introducing `Ret`, `Bind` or `Force`. The
[current checker](../../lang/statics/src/check/term/cbv/values.rs) interleaves these decisions with CBPV translation.

- Lower CBV directly to A-normal form (ANF) with local join points.
  After closure conversion, use basic blocks with parameters for joins and native calls and returns for function calls.
- Translate CBV to CBPV and use [branch-join SPS](../references/compiler/src/sps.md#correspondence-with-sps)
  to share the waiting stack.
  Follow the existing route through closure conversion
  and [native emission](../references/compiler/src/native-emission.md#activation-lifetime).

Both paths can share code across branches.
Meeting at **Cranelift IR** lets each choose its internal calling convention.
[SPSLow](../references/compiler/src/closure-conversion.md#correspondence-with-sps_l) already specifies how
to pass a stack and open a continuation on return.

As in the audit, select a function and apply it to `7`.
Let `c` be a captured input value and `K` consume the result without using `f` again.

```text
let f = (case b of L → λx.x | R → λx.c) in let y = f 7 in K(y)
  ≡ let y = (case b of L → 7 | R → c) in K(y)
```

In ANF, move the single call into the arms, reduce both known applications and join on `y`.
In SPS, keep the continuation for `K` above the split and specialize the pending application in each arm.
Both derivations should leave one copy of `K` and no closure for `f`.

If `K` also passes `f` to an unknown consumer, moving the call alone cannot eliminate the function value.
For effectful arguments,
show that each rewrite preserves [grouped and curried evaluation order](../../lib/tests/cbv/multi-argument-effects.zy)
and the first failure.
For nested splits, derive bounds on code growth and on the calls and values passed along one execution path.

### Specializing monadic blocks

How much of an effect-polymorphic CBPV program can we compile once, before a caller chooses its effects?
A [monadic block](../references/language/src/translations/monadic-blocks.md) embeds a program whose `ret`
and `do` can have different meanings from those in the surrounding Zydeco program.
The [checker](../references/compiler/src/elaboration-and-validation.md#monadic-and-copattern-elaboration)
retains the typed block.
The executable path follows its algebra translation, so by the time the compiler reaches stack-passing style (SPS),
`do` looks like an ordinary call.

The goal of staged compilation is to simplify the block for every lawful interpretation,
compile the common control flow once and specialize the remaining operations when their implementations become known.

#### What the laws guarantee

Implementers must satisfy the
[relative monad laws](../references/library/src/effects/relative-monads.md#relative-monad-laws)
and the [algebra laws](../references/library/src/effects/relative-monads.md#algebra-laws) for the same dictionary.
The checker verifies operation types but does not prove these equations.

In the [one-step worker](../evaluations/2026-12-27-monadic-blocks/README.md#one-do-three-compilation-paths),
right unit justifies replacing `do y <- ! step x; ret y` with `! step x` before the caller chooses a carrier.
The whole `do` has type `Ret Int`, so its result algebra uses the monad’s `bind`.
The study’s `counted` dictionary violates right unit and serves only as a negative control.

An arbitrary result algebra has no right unit of its own.
Left unit still lets `do x <- ret v; q` run `q` with `x` bound to `v`, even when the result type is abstract.
Associativity permits regrouping nested binds.
Linearity lets the ambient computation that produces a thunk run before `bind` or inside its first computation argument.
Failure can still skip the continuation and search can invoke it repeatedly.

The carrier alone cannot select an implementation. Two lawful dictionaries
for [`Writer String`](../references/library/src/effects/transformers-and-instances.md#writer-output-contract)
can combine outputs by ordinary or reversed concatenation with the same empty string.
The same callbacks emit `"a"` then `"b"` in both cases, yet the accumulated output is `"ab"` or `"ba"`.
Specialization must account for the dictionary and its captured environment.

#### What the experiments establish

The [State study](../evaluations/2026-12-27-monadic-blocks/README.md) started from translated programs.

- In the [shared loop](../evaluations/2026-12-27-monadic-blocks/README.md#timing-the-rewrite),
  an experimental SPS pass propagated one common dictionary.
  Normalization then eliminated all eight `bind` calls and inlined the callbacks.
  With both compilers using the same late pass schedule, median native time fell from 25.6 to 4.3 ms.
  Moving the experimental pass earlier slowed the four-step case.
- A [separate native unit](../evaluations/2026-12-27-monadic-blocks/README.md#how-early-can-the-block-be-compiled)
  fixed State and its dictionary before the client supplied callbacks.
  The client could reuse the worker, but the worker called the callbacks indirectly.
  The [unit interface](../references/language/src/foreign-interfaces.md#native-zydeco-units) rejected
  the generic export.

A separate manual rewrite used the [same generator](../evaluations/2026-12-27-monadic-blocks/measure.py) at `67db5049`.
To reproduce it, apply right unit only to the last `do` in `program(n, "shared")`
and compare `--target zir --dump-passes` with the original under the default schedule.
At six steps the rewrite removed one `bind` and the second normalization removed the other five.
At eight steps seven `bind` sites remained.
All four native runs gave the expected answers.

The optimizer achieved these results without consulting the original `do` sites.
Whether retaining the typed block would improve on them remains open.

#### Research questions

Keep the [outer classifier](../references/language/src/translations/monadic-blocks.md#outer-interface-and-basis),
nominal identities, structure parameters and rejection checks available during checking.
For computation bodies, explore three decisions independently.

- **When should the compiler simplify?** Start with unit elimination and reassociation on the checked block.
  Can applying the rules during translation avoid building thunks and algebra evidence that later passes discard?
  How does reassociation affect sharing and closure captures?
- **What can we compile early and reuse?** Lower a
  [closed block](../references/language/src/translations/monadic-blocks.md#closed-translation-boundary)
  to a fragment with an entry stack, a result protocol and parameters for operations and algebras.
  Each client could supply its own dictionary. Instantiate the fragment in lexical SPS with fresh binders,
  rebase its protocols and source sites, then normalize it with the caller.
  Compare reuse across executables with the cost of indirect callbacks in a concrete native unit.
  Embedding the fragment in another monadic block would also require its operations and earlier rewrites
  to remain valid under another algebra translation.
- **How long can instantiation wait?** Relate each use to its checked payload,
  lexical basis, substitution and result algebra.
  Compare a shared generic body with a bounded set of versions for known dictionaries and callbacks.
  Specializing in lexical SPS while callbacks are visible could serve both native and Wasm backends.
  Waiting until code generation would require carrying the evidence through closure conversion and layout selection.
  Keep a generic path for unknown or escaping arguments and share code without memoizing effectful results.

For a returning `do`, known State operations could pass the updated state directly to the continuation.
Exception could skip it on the first failure.
An abstract result may still require a separate algebra.

Transformer fusion would need more than the common sequencing laws. Could the
[laws for `lift`](../references/library/src/effects/transformers-and-instances.md#derived-relative-monad-transformers)
help eliminate intermediate pairs and closures? Test both orders of
[State and Exception](../references/library/src/effects/transformers-and-instances.md#state-and-exception-composition).
The handler must see the state at entry to the protected computation in one order and the updated state in the other.

#### How much structure is worth keeping?

Test first whether simplifying `do` makes dictionary specialization more effective.
Compare the stock compiler, law-based simplification alone, enhanced SPS specialization alone and both together.
Hold the remaining passes and the code growth budget fixed.
Include unknown dictionaries to isolate gains available before a caller supplies an implementation.

Then hold the rewrite rules fixed and compare how much information each approach needs.

| Approach | Question to test |
| --- | --- |
| Ordinary translated calls | Which simplifications can the optimizer recover from calls alone? |
| Calls annotated with the block, `do` site and result algebra | Can these annotations match the optimizations on a typed block? |
| Simplification during translation | How much intermediate code can the translator avoid constructing? |
| Deferred typed body | Can a known interpretation yield smaller or faster code under the same budget? |
| Reusable abstract fragment | How much compilation can clients share while still specializing their callbacks? |

For every lawful interpretation, show that simplifying the block or instantiating its fragment agrees
with ordinary algebra translation on results, termination and the order and multiplicity
of observable effects, including ambient ones.
Check traces against the interpreter
for the [recursive evaluator](../../lib/tests/monadic/nominal-expression-evaluator.zy)
under State and Exception, [abstract results](../../lib/tests/monadic/value-functions.zy)
and [repeated resumptions](../../lib/tests/effects/nondet-monadic.zy).

Measure translation work, compile time and peak compiler memory separately from object
and executable size, runtime allocation and execution time.
If annotations match the code generated from the full block, compare the cost of keeping each representation.
Even with identical output, deferring translation could save work by avoiding unused algebras.

### Residual code sharing

Measure code growth from repeated static value-function applications before adding residual-code factoring.
Compare direct block sharing with inlining while preserving captured runtime values and effect multiplicity.
This is an optimization of the residual program, not a new runtime representation for `val pi`.
[C6](../references/compiler/src/elaboration-and-validation.md#static-elimination) owns elimination;
[C8](../references/compiler/src/sps/normalization-and-demand.md#sharing-and-discardability) owns
residual sharing constraints.

### Demand-directed construction

Measure temporary construction of unused SPS nodes before changing demand-directed construction.
Preserve diagnostic and sharing behavior; allocation counts alone do not establish an equivalent replacement.
[C8](../references/compiler/src/sps/normalization-and-demand.md#consumer-demands) owns the current demand schedule.

### Span lookup indexing

Profile the linear `SpanArena` cursor/range lookup before introducing an interval index.
Keep file-local editor coordinates separate from merged global spans.
[C2](../references/compiler/src/compiler-data.md) owns current source coordinates and provenance.

### Source-location column caching

Measure whether cached multibyte column information improves location rendering enough to justify its memory cost.
[C2](../references/compiler/src/compiler-data.md) owns current source coordinates and provenance.

### Source locations in later phases

Compare embedding compact spans in later arenas with following provenance back to the surface map.
Preserve rejected-program diagnostics and revision ownership in either design.
[C2](../references/compiler/src/compiler-data.md) owns the implemented model;
[compiler memory retention](#compiler-memory-retention) owns broader session memory questions.

### Macro source provenance

If macro provenance becomes a concrete requirement, review whether a span interner should add hygiene context
around the compact address-space model.
This conditional question does not select a macro expansion or hygiene design.
[C2](../references/compiler/src/compiler-data.md) owns current source coordinates and provenance.

### Compiler memory retention

A checked root elaborates into many more nodes than its source, so retaining every typed arena in a long-lived session
makes memory depend on root history. Extending reclamation to interactive sessions needs an account of active projects,
overlays, and outstanding snapshots, and must keep keyed facts after arena eviction paired with the right revision.
Measurement targets, none yet measured: judgment-producer query bookkeeping during cold and warm checks,
inference-region fill scans as local binders grow, repeated root switching against full-arena residency, and editor
lookups that still route through the session. The producer-query migration measured on 2026-08-14 reported about 30%
end-to-end checking overhead. Open questions are root-aware reclamation versus bounded generations, sharing retained
classifier annotations, sharing location structure across parsed-source lifetimes, and consumer-driven normalization of
closed types.
[Analysis facts and materialization](../references/compiler/src/sessions-and-queries.md#analysis-facts-and-materialization)
owns the current split.

Compare edits to an ordinary thunk body, an exported classifier, and a dependency used by `@[monadic]`.
Measure syntax and interface hashing, [unit extraction and relocation](../../lang/statics/src/separate/mod.rs),
and whole-program assembly separately.
A body edit can leave an ordinary interface stable while a monadic consumer needs the changed body.
Include shared sources reached through distinct package contexts.

When estimating storage, distinguish four-byte dense indices
from the [keyed identities](../references/compiler/src/compiler-data.md) that survive relocation.
The [arena layout tests](../../lang/foundation/src/arena.rs) measure 12 bytes
for a compact keyed ID, including eight for the key space.
The process-wide name table retains interned text across sessions.
The local `SymbolInterner` appears only in its own implementation, tests, and a public re-export.
Check external use before retiring it, and measure unique spellings across repeated edits
before changing global name storage.

### Stronger typed-arena verification

Tests assert only the
[typed-arena invariants](../references/compiler/src/elaboration-and-validation.md#typed-arena-invariants).
An optional lint that also re-derived annotations was removed on 2026-10-29.
A verifier that re-derives annotations would need use-site instantiations or equivalent derivation witnesses
for parent/child checks, product reconstruction, and definition-reference scope,
and their retention cost must be measured against the retained-fact boundary.
Checking a shared node under every scope needs a scope-sensitive traversal,
and a finer skolem policy must distinguish deliberate export from accidental escape.
Other candidate invariants remain to be established: that every `Type::Label` payload has kind `VType`,
the kinded shapes of `ManifestKind` and `SCons`, whether a finished arena may retain `Type::Var`,
and declaration telescopes for orphan `Data` and `CoData` arms.

## Tooling

### REPL history and replay

Define persistence and replay around immutable numbered sources, including working-directory-relative imports.
An edited historical entry should receive a new identity; replay must state which effects it executes again.
[C15](../references/compiler/src/tooling/interactive-and-docs.md#interactive-engine) owns the current submission
and retry model.

### REPL history pruning

Prune retained history only with a rule that preserves every still-visible numbered import.
Transcript clearing alone is not evidence that a source is unreachable.
[History and replay](#repl-history-and-replay) is a separate persistence question.

### REPL command extensions

Revisit argument-bearing or stateful commands when a concrete interaction needs them.
[C15](../references/compiler/src/tooling/interactive-and-docs.md#interactive-engine) owns the current submission
and retry model.

### An editor action for typeof

Decide whether editors should offer an action constructing `@[typeof]` expressions.
This convenience would not identify the source construct with the REPL's display-only `@[type]` command.
[L4](../references/language/src/classification-and-inference.md) owns classifier extraction;
[C15](../references/compiler/src/tooling/interactive-and-docs.md#interactive-engine) owns REPL inspection.

### Elaborated type layout

Break long quantifier telescopes, consider folding adjacent same-form quantifiers,
and extend source-shaped term labels beyond type operands while preserving grammar and classifier identity.
[C15](../references/compiler/src/tooling/formatting-and-rendering.md#elaborated-type-rendering) owns the
separate renderers and their current layout support.

### Source generation from elaborated terms

Survey which diagnostics need elaborated identities and which interactions need source-shaped output.
Readable names such as `Int` do not reproduce an intrinsic source expression by themselves.
Reassess a typed-to-textual bridge or shared precedence vocabulary when a source-faithful consumer needs it,
such as inserting a reparseable elaborated annotation.
Specify fills, witness names, intrinsic spellings, and synthetic provenance before promising round trips.
A reifier would add another textual AST producer while diagnostic-only forms still need a typed renderer;
a shared precedence layer would add a third vocabulary alongside the two grammars.
Evaluate those costs against the consumer.
[C15](../references/compiler/src/tooling/formatting-and-rendering.md#elaborated-type-rendering) owns the
separate renderers and their current layout support.

### Floating comment anchors

If new syntax admits floating comments, give them an explicit typed boundary and preserve one stored comment record.
The current formatter uses entity anchors, typed arm/delimiter boundaries, and exclusion ranges.
[C15](../references/compiler/src/tooling/formatting-and-rendering.md) owns current textual formatting
and comment retention.

### Source fixture directive extensions

The directive parser accepts `backends`, `input`, `output`, `args`, and `setup`
for the [standard-library directive runner](../../lang/tests/tests/directives.rs).
Those directives require `stage: run`; the inline case runner rejects them.
An inapplicable expectation must continue to fail the trial.
Expected exit codes and stable desugaring-rejection spellings remain deferred;
add them only when a concrete case needs those contracts.
The [fixture guide](../../lang/tests/cases/README.md) owns current directives;
[C16](../references/compiler/src/validation-and-extending.md#source-fixtures-and-runtime-oracles) owns discovery
and runtime oracles.

### Structural completion and last-successful state

Visible definitions, metadata, and source paths are implemented.
Contextual forms, constructors, destructors, and named fields would come from the parser expectation,
the expected or scrutinee type, and product structure respectively, as type-checker queries rather than name lists;
each snippet needs a representative parsing test, and raw LALRPOP diagnostic strings must never reach Cajun.
If last-successful analysis is retained after a failed revision, keep it separate from current-revision state:
source edits and semantic ranges need current facts, and stale results must not claim exact scope.
[Recovering parsing](../references/compiler/src/parsing-and-resolution.md#recovering-parsing)
and [completion](../references/compiler/src/tooling/interactive-and-docs.md#completion) own the implemented behavior.

### Project context inspection

Make the active project context inspectable: selected roots, entry declaration locations,
discovery origins, namespace substitutions, import routes, and resulting bindings.
Define refresh responsibilities for directory membership, disk changes, overlays, and root changes,
a user-facing syntax for project registration, and the scope of relationship validation,
including which tests a relationship-driven suite selection runs.
[Source packages](../references/language/src/sources/packages.md#source-packages) own the implemented resolution model.
