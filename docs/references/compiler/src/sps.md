# C8. SPS Lowering, Normalization, and Demand

[SPS lowering](../../../../lang/stackir/src/high/lower.rs) translates each residual computation together
with the stack waiting for it.
A case split can share the entire waiting call site, including arguments and projections
as well as the continuation that receives the result.
The output `FragmentProgram` records
which [SPS fragment](../../../../lang/stackir/src/fragment.rs) the compiler constructed
for the user program and its Builtin definitions.
The [SPS verifier](../../../../lang/stackir/src/high/check.rs) checks root closure, lexical ownership,
and the placement of stack let-bindings.

The [pass composition contract](architecture.md#built-in-plans-and-phase-boundaries) owns the configurable
stage between SPS checks and closure conversion, including its default normalization and built-in plans.
The [selection and inspection guide](architecture.md#selecting-and-inspecting-passes)
gives the corresponding CLI commands.
These optimizations are optional consequences of known runtime structure;
they do not relax L10's source elimination boundary.
The normalizer preserves definition identities while allocating fresh syntax for the surviving lexical tree.

## Correspondence with SPS

SPS separates values, stacks, and programs.
Each program consumes its ambient stack `•` exactly once on every execution path.
A closure receives a fresh stack when called, so values cannot capture the ambient stack.
An application pushes an argument, a destructor pushes a tag, and a `do` binding installs a continuation.

Full stack-passing compilation names each pushed frame with an administrative stack let.
Substituting a stack for `•` in the body of its binding contracts that let and assembles adjacent frames.
In straight-line code this removes the distinction between different placements
of an evaluation context around a local binding.
At a split, retaining one binding shares the stack across all arms.
Contracting it [copies the stack](../../../../lang/stackir/src/high/copy.rs) into each arm.

`--sps-fragment` selects the result of this choice.
Lowering builds each fragment directly in one pass.
For `br` and `dup` it accumulates frames as it visits the source, so no separate contraction pass is needed.

| SPS fragment | Stack lets | Stack supplied to each arm of a split |
| --- | --- | --- |
| Full (`full`) | One per pushed frame | `•`, with the frames already named |
| Branch-join (`br`, default) | Exactly one immediately above each split, even for `let • = •` | `•` bound to the whole waiting stack |
| Duplicating (`dup`) | None | A separate copy of the waiting stack |

For example, [dispatch](../../../../lib/tests/core/dispatch.zy) selects a function
before supplying `offset` and continuing with a multiplication.
Full SPS names the continuation and argument separately.
Branch-join SPS names `arg(offset) :: (kont z -> …)` once above the split.
Duplicating SPS puts that argument and continuation in both arms.

The same [placement check](../../../../lang/stackir/src/fragment.rs) applies before and after closure conversion.
It examines the guard of a split in `br`, rejects every stack let in `dup`, and checks individual frame shapes
and ambient consumers in `full`.

SPS and SPSLow share one [syntax](../../../../lang/stackir/src/syntax.rs): values, stacks, and computations are generic
over a `Phase` that supplies the node identifiers and the forms it adds, which the shared enums carry under `Ext`.
The table names a form by the [lexical SPS extension](../../../../lang/stackir/src/high/syntax.rs)
where SPS adds it and by the shared enum otherwise.

| SPS form | Syntax node | Printed |
| --- | --- | --- |
| Variable `x`, literal `n` | `Value::Var`, `Value::Literal` | `x`, `n` |
| Closure `λ_c •. M` | `ValueExt::Closure` | `{ • -> M }` |
| Tuple `(V_i)_i` | `Value::Triv`, `Value::VCons` | `()`, `(V, W)` |
| Injection `σ_c(V)` | `Value::Ctor` | `c(V)` |
| Stack variable `•` | `Stack::Var` | `•` |
| Continuation `λ_k x. M` | `StackExt::Kont` | `(kont p -> M)` |
| Argument push `V :: S` | `Stack::Arg` | `arg(V) :: S` |
| Tag push `π_d :: S` | `Stack::Tag` | `tag(d) :: S` |
| Call `V ! S` | `CompuExt::Force` | `V ! S` |
| Return `S @ V` | `CompuExt::Ret` | `S @ V` |
| Argument match `match_⊘ S {x :: • => M}` | `Computation::LetArg` | `let arg(p) :: • = S in M` |
| Tag match `match_⊕ S {π_d :: • => M_d}` | `Computation::CoCase` | `cocase S \| d -> M end` |
| Value let `let x = V in M` | `Computation::LetValue` | `let p = V in M` |
| Stack let `let • = S in M` | `Computation::LetStack` | `let • = S in M` |
| Product match `match_Π V {(x_i)_i => M}` | `Computation::ProductMatch` | `match-product V as p in M` |
| Coproduct match `match_Σ V {σ_c(x_c) => M_c}` | `Computation::CoprodMatch` | `case V \| c(p) -> M end` |
| Fixed point `fix (g : Closure B). M` | `CompuExt::Fix` | `fix g ! S -> M` |
| Procedure `letproc p • = N in M` | `CompuExt::LetProc` | `letproc p • = N in M` |
| Procedure call `p ! S` | `CompuExt::CallProc` | `p ! S` |

The implementation departs from SPS where Zydeco's source language or its backends need more:

- Types are erased;
  [partial source protocols](closure-conversion/word-contracts-and-protocols.md#partial-source-protocols) retain part
  of the SPS types that the paper's type translation assigns.
- Binders are irrefutable value patterns rather than variables, which SPS expresses with product matches;
  refutable source patterns lower to [ordered pattern plans](#residual-lowering-folder) built from one-level matches,
  scalar comparisons, and fallback closures.
- A fixed point carries the stack it runs on and binds a fresh `•` for its body,
  so stack substitution stops at it as it does at closures.
- Primitives, address offsets, scalar comparisons, external calls, memory steps, and holes extend the calculus.
  Each fragment applies the same rule to a scalar comparison as to a value-coproduct match.

Stack duplication can grow exponentially.
`n` nested binary splits can copy a consumer `2ⁿ` times, and structured Wasm declares every local of the program
in every function, so heavily duplicated programs can exceed a WebAssembly engine's limit on locals.

Normalization orients part of the paper's equational theory as rewrites.
The [local reductions](sps/normalization-and-demand.md#local-reductions) orient its β- and η-equations:
closure β is inlining, continuation β is call elimination, continuation η removes a forwarding continuation
as tail-call optimization, closure η forwards a closure that only calls another,
and argument, tag, product, and coproduct β select known components.
[Sharing and discardability](sps/normalization-and-demand.md#sharing-and-discardability) govern
when normalization can substitute a value let or remove a stack guard by selecting a known branch.
The optional normalizer preserves the chosen fragment.
It never unfolds recursion or attempts a full βη normal form.
At an unknown split, branch-join SPS rebuilds the guard once and duplicating SPS rebuilds the consumer in every arm.
In full SPS, normalization delays a movable frame so reductions can see through its binding.
It keeps a frame whose argument may trap at its original evaluation point.
A consumer or an unknown branch then names the delayed frames it receives, deepest first.

## Residual Lowering Folder

Static composition can produce thousands of nested bindings from a small authored program.
The [lowering folder](../../../../lang/stackir/src/high/lower/fold.rs) uses the shared
[resumable folder driver](compiler-data.md#resumable-folder-execution) for patterns, values, computations,
and ordered match decisions together; thunk bodies and branch tails resume through the same driver.
Builtin packed value materialization uses the same driver,
so residual reconstruction depth does not consume the Rust call stack.
`Lowerer` retains allocation, provenance, product layout, protocol extraction, and diagnostic state.

Domain frames retain the next reconstruction operation, while typed result stacks hold completed patterns,
value-binding plans, and computations.
Product cursors and branch iterators request one child at a time.
This retains structural order without constructing a separate list of pending child calls.
Tail calls cover erased wrappers and intermediate transitions that need no additional unfinished parent.

Computation visits inherit the SPS stack that consumes their result.
Reconstruction preserves the semantic child schedule: application arguments precede their function body;
a `do` continuation is lowered before its bindee; value-binding plans wrap their completed continuation
in evaluation order.
Closures and coproduct branches receive fresh ambient-stack nodes.
Definitions retain their identity, and generated patterns and terms retain their typed source sites
and applicable protocols.
Every value, stack, and computation that a later pass builds carries the site
of the node it was made for; patterns that a pass invents have none.
A pass can note with a [`Remark`](../../../../lang/stackir/src/remark.rs) why it changed a node or left it alone.
Erased witnesses and type applications produce no runtime nodes.
Irrefutable constructor bindings left by static value elimination become explicit coproduct matches here,
including when optional normalization is disabled.

Input sharing always expands into fresh output syntax for each occurrence.
Memoizing lowered nodes by typed ID would violate lexical ownership and ignore inherited continuation stacks.
Ordered pattern plans may share flat plan IDs, including fallback decisions,
but each execution of a plan constructs its own syntax.
Constructor fallthrough binds the remaining rows once as a closure and resumes it
from rejected payloads or unmatched tags.
Flat plan storage also avoids recursive cloning and destruction of long decision chains.

Residual static-value failures accumulate in occurrence order; any failure prevents publication of a program.
Successful reconstruction validates lexical ownership and branch joins before returning a `FragmentProgram`.
[Depth regressions](../../../../lang/stackir/src/high/lower/tests.rs) construct and drop residual fixtures
on a 512 KiB worker stack, covering mixed computation and thunk nesting, value lets,
structural aliases, literal fallthrough, and Builtin products.
A mixed reconstruction with ordered literal fallthrough lowers to a valid fragment.
Separate assertions cover fresh ownership and protocols, and independent rejected values accumulate
before any program is published.
This guarantee concerns residual reconstruction; classifier protocol extraction, normalization analyses,
and subsequent conversion have their own traversal contracts.

## SPS Analysis Traversal

Lexical ownership, branch-join placement, and free variables all depend on the same SPS structure.
The [shared traversal](../../../../lang/stackir/src/traverse.rs) enumerates the children of the forms
that SPS and SPSLow share once; each phase enumerates the children of its own forms through `Children`,
so the [lexical SPS instance](../../../../lang/stackir/src/high/traverse.rs) adds only closures,
continuations, fixed points, and procedures.
It exposes borrowed pattern, value, stack, and computation nodes; definitions remain leaves.
An entry event identifies the immediate incoming edge and whether the occurrence is first, shared, or cyclic.
A stack-let tail carries the ID of its owning stack let so placement checks do not need their own recursive descent.

Every incoming edge is observed, including repeated ownership.
Children and exit events are scheduled once per node; repeated edges do not expand the same subtree again,
and active back edges terminate traversal of that edge.
`FragmentValidator` reports repeated owners and stack lets that violate the selected fragment's rule
without stopping independent checks.
`FragmentProgram` is constructed only when its complete `FragmentErrors` collection is empty.
This preserves lexical-tree ownership even though the structural driver can safely inspect a malformed graph.

The shared [`Variables`](../../../../lang/stackir/src/variables.rs) analysis computes bound and free variable summaries
at exit, reading completed child facts; a phase's own forms contribute their rules through `FreeVariables`.
Pattern binders remove names only from their lexical bodies; recursive binders,
continuations, and match arms retain their existing scope rules.
A cyclic graph has no free-variable result. The public `Vars` and `FreeVars` operations use this analyzer,
and closure conversion computes one set of facts for its immutable input, reusing them for every capture list.
Those transient facts are released with conversion; keeping summaries trades temporary memory
for avoiding repeated walks through nested closure bodies.

`Together` delivers the same events to independent analyzers.
SPS verification composes ownership and variable analysis in one traversal
and retains both invariant failures when the graph is acyclic.
The normalizer still owns forward producer propagation and backward consumer demands.
[Traversal regressions](../../../../lang/stackir/src/high/traverse/tests.rs) compare separate and composed results,
count entries and exits on shared syntax, and cover binders and cycles with independent ownership failures.
