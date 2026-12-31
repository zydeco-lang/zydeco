# Normalization and Consumer Demands

## Normalization Reconstruction

After residual lowering, the unoptimized lexical tree can still contain long binding and closure chains.
The [normalization folder](../../../../../lang/stackir/src/high/normalize/fold.rs) reconstructs values, computations,
and stacks through the shared [resumable folder driver](../compiler-data.md#resumable-folder-execution),
which also runs pattern copying and [pattern decisions](operations-and-patterns.md#pattern-decisions-and-validation).
Frames retain unfinished consumers and their producer environments,
while typed result stacks retain completed syntax and its consumer demands.
Product and branch cursors request one child at a time; split-binding iterators resume their components
in the order required by demand propagation.
Tail calls transfer reductions to surviving bodies without retaining the eliminated wrapper.
Pattern-fact distribution uses an explicit stack; discardability and movable-stack checks iterate
through their relevant children.

The folder preserves the [consumer-demand schedule](#consumer-demands).
A binding installs producer facts before visiting its tail, then resumes with the tail's demands
to discard, split, or rebuild the producer.
Split components consume those demands from last to first, so reconstructed bindings execute in their original order.
Unknown branches retain separate scopes and contribute completed demands before their shared scrutinee is rebuilt.
Primitive continuations follow the same schedule, retaining potentially trapping operations even without a value demand.
Suspended bodies return capture demands without executing their code.

Delayed ambient stacks are stored in a flat table whose IDs refer to both the stack node and its original scope.
This preserves substitutions across nested closure and argument reductions while allowing long substitution chains
to be resolved and destroyed without recursive Rust calls.
The existing environment table and occurrence counts retain their distinct roles
in forwarding and exclusive body movement; bindings also carry an output definition identity
so multi-use inlined scopes allocate fresh `DefId`s for every binder without colliding
with enclosing or sibling expansions.
Reconstruction preserves source sites, applicable protocol evidence, and the lexical ownership
and branch-join validation boundary.

The bounded normalization behavior fixtures check generated syntax, source provenance, and protocol evidence.
They cover sharing, branch demands, primitive folding, and preservation of potentially trapping operations,
along with empty and wide product, match, and comatch child sequences.
[Depth tests](../../../../../lang/stackir/src/high/normalize/depth_tests.rs) use a 512 KiB stack for discarded
and retained bindings, suspended bodies, ambient substitutions, argument stacks, alias parameters, and unknown branches.
The [CLI regression](../../../../../cli/tests/source_build.rs) builds the factorial source through the Wasm backend
with dynamic `stacker` growth and no Cargo `RUST_MIN_STACK` override.
These tests cover reconstruction depth; recursively structured semantic facts, demands, and protocol evidence,
as well as later compiler passes, remain separate concerns.

## Local Reductions

The [normalizer](../../../../../lang/stackir/src/high/normalize.rs) records lexical facts
for aliases, literals, products, constructors, and suspended code.
Its principal reductions are:

```text
force (closure • => M) S          ==> M[S/•]
let arg(p) :: • = arg(v) :: S in M ==> let p = v in M[S/•]
return v to (kont p => M)         ==> let p = v in M
kont x => return x to •          ==> •
closure • => force f •           ==> f
```

Forwarding uses a variable `f` or a plain continuation binder.
Known destructor tags select their comatch arm; constructor introductions select their match arm and bind the payload.
When a variable-bound constructor holds a known payload alias (`KnownValue::Constructor { alias_payload, .. }`),
matching that constructor recovers the already-evaluated payload binding directly across aliases; knowing only the tag
of a stored value without an in-scope payload alias still retains the explicit match and its complete constructor table.
Matching product introductions and patterns split into bindings in evaluation order.
A selected value branch can drop its join guard; an unknown branch retains the shared stack.

Substitution preserves the producer's lexical environment and the captured ambient stack.
It stops at stack binders, including closures, recursion, argument consumers, comatch arms, and branch joins.
Moving a remaining stack requires its argument values to be discardable;
tags recurse through the stack, and continuation bodies stay suspended.
A trapping argument retains its evaluation boundary.
The popped head argument is bound before the consumer executes.

## Sharing and Discardability

Before rebuilding the tree, the [normalizer](../../../../../lang/stackir/src/high/normalize.rs) counts variable reads,
procedure calls, and computations reachable from the current root.
This excludes nodes left behind by earlier rewrites while retaining uses in branches
that normalization may later discard.
Each invocation starts with a multi-use inlining budget of `max(6 × reachable computations, 4096)` cost units.

A directly forced closure literal reduces, and a variable-bound general closure moves
into its force when it has one syntactic occurrence.
Recursion (`SFix` and recursive `LetProc`) is never unfolded.
Small non-recursive closures and known-tag comatch arms can inline at multiple force sites.
All three fragments use the same cost limit (`MAX_INLINE_COST = 12`), ignoring administrative `LetStack` frames.
The nesting limit is `MAX_INLINE_DEPTH = 8`. Higher-order CPS combinators such
as checked memory view accessors qualify for a higher limit (`MAX_CPS_INLINE_COST = 44`).
The [cost analysis](../../../../../lang/stackir/src/high/normalize/inline.rs) grants this limit
when it finds a direct force of a leading `LetArg` parameter within `4 × MAX_CPS_INLINE_COST` computation visits.
Bodies containing string literals (`Literal::String`), direct host external calls (`ExternCall`),
or captures resolving to host externals (`KnownValue::External`) or string literals are excluded from multi-use inlining
so shared I/O and error handlers stay bound for localization without duplicating host calls or string data.
Because an inlined body may expand more than once or coexist with a surviving escaping binding,
multi-use inlining constructs a flat, sanitized capture environment—forwarding aliases,
trivial and non-string scalar constants, builtins, small closures (downgrading captured small single-use closures
to `SmallClosure` with a fallback binding), and read-only structural constructor
or product tags while demoting exclusive closures, procedures, strings,
and host externals back to their outer binding—and freshens every `ValuePattern`,
`LetProc`, and `SFix` binder in the inlined scope with fresh `DefId`s from `arena.admin`,
propagating both freshening and inline depth across entered single-use closures and procedures.
A single-use body that such a copy refers to keeps its binding for the copy.
When the original stays as well and the body moves to the use there, it takes fresh `DefId`s too,
since one definition would otherwise be bound in both places and a later pass could capture it.
In `SpsFragment::Duplicating`, each residual arm gets a fresh copy of the delayed continuation chain,
including fresh definition IDs for its binders.
A comatch dictionary inlines at a force site only when the call stack exposes a known destructor tag,
measuring and expanding solely the selected arm; if all uses inline, `Demand::Absent` drops the original binding,
whereas surviving value-position or unknown-tag uses keep it bound once.
Oversized shared closures stay bound, and aliases do not establish exclusive ownership.
Value aliases forward without copying compound values; nontrivial literals substitute only
through singly used bindings, while trivial values can forward freely.
A returned value used repeatedly keeps one binding, and a singly used constructor binding
with a discardable product payload splits directly into its payload binding at a matching `CoprodMatch`.

Discardability determines whether an unused producer may disappear.
Variables, literals, trivial values, and suspended closures are discardable;
products and constructors inherit it from their contents.
Arithmetic is discardable only when total and its operands are discardable.
Integer division, remainder, and holes retain possible traps unless literal folding proves successful evaluation.
Executed external calls and `Fix` remain even if their result is unused.
A dead suspended thunk can disappear without inspecting its recursive body.
These conditions preserve the order and multiplicity of effects while local reductions expose further consumers.

## Second-Class Procedures

Sharing keeps an oversized closure that several calls use bound,
so each call still opens a closure package and copies the environment it captured.
The stack-passing-style paper's second-class procedures share such code without a package.
`letproc p • = N in M` (and recursive `letproc rec p • = N in M`) binds `N` as code over the stack
that each call supplies, bound to its own `•`, and `p ! S` calls it with a stack built over the ambient one.
A procedure is not a value: it can only be called, and every call lies in the tail
of its binding (or in its own body when recursive).
Calls to a lexically bound procedure may also cross a continuation, closure, or fixed-point boundary;
closure conversion lifts any free value variables that the procedure reads so each crossing jump supplies them
on the stack and enclosing blocks capture them directly.

The [fragment validator](../../../../../lang/stackir/src/high/check.rs) checks this scope alongside ownership
and placement.
It rejects a call outside its procedure's lexical scope and any procedure used as a value.
In full SPS, a procedure call receives `•` like any other stack consumer.

The source language has no procedures.
The [`localize` pass](../../../../../lang/stackir/src/high/localize.rs) introduces them across three forms:
branch-guarded continuations, non-escaping `SFix` fixed points, and value-bound closures.

Before escape analysis,
a post-order folder ([`branch_joins.rs`](../../../../../lang/stackir/src/high/localize/branch_joins.rs)) contracts
branch-guarded continuations (`let • = (kont p -> M) in B`, where `B` is a `Compare` or `CoprodMatch`)
under `BranchJoin` and `Full`, removing `Kont` barriers so enclosing closures and fixed points remain local:

- **Case-of-Join contraction** fires when `M` (after any leading `LetProc`s
  that do not mention `p`) matches constructors on `p` and at least one branch arm returns a direct
  or let-bound nullary constructor through a straight-line prefix of `LetValue`, `ProductMatch`, or `MemoryStep` nodes.
  The direct-return scans inspect at most `MAX_PREFIX_STEPS = 16` computations, including the return.
  They recognize nullary constructors by shape and tag, independently of library names.
  Arms reached by a single direct leaf with no residual dispatch consumer inline directly
  at that leaf (binding non-empty payloads via `LetValue`), while arms reached multiple times
  or alongside a residual non-direct arm factor into shared `LetProc`s (0-arg
  when the payload binder binds no variables, and bounded by `MAX_CROSS_CLOSURE_CAPTURES`
  when called across a residual dispatch continuation).
  Under `Full`, leading `LetProc`s above `B` float outside the contracted branch,
  so chained comparisons and boolean wrappers collapse bottom-up without pre-normalization lookahead;
  dead let-bound nullary constructors eliminated by the rewrite are dropped on the way out.
- **Plain branch joins** fire when every ambient `•` use in `B` is a pure `Ret(•, v)` leaf,
  turning `M` into one local `LetProc` (0-arg when `p` binds no variables and every returned value is discardable,
  or 1-arg recording `StackProtocol::Argument(pat_proto, StackProtocol::Unknown)` in `compu_protocols`).

For closures and fixed points, `localize` reads the paper's localize equation,
`let x = λ_c •. N in M = letproc x • = N in M`, from left to right,
and contifies non-escaping `SFix` fixed points into recursive `LetProc` bindings.
A single traversal records first-class value escapes, lexically resolved procedure dependencies
and free value variables, and enclosing closure or fixed-point barriers
for every candidate binding and existing procedure.
The fixed-point analysis excludes binders that escape as first-class values
and `LetValue` candidates with no calls in their tail.
If a call crosses a remaining closure, fixed-point, or continuation boundary, the candidate can still localize
when it captures at most two distinct free values transitively (`MAX_CROSS_CLOSURE_CAPTURES = 2`).
Value-closed and small-capture helper chains and recursive fixed points called from inner closures
therefore localize together, while procedures with large capture sets called under remaining closures stay bound
to avoid duplicating many captured values across escaping environments.
The rewrite replaces eligible bindings and calls in place, preserving the program's fragment.
The [default plan](../architecture.md#built-in-plans-and-phase-boundaries) first exposes second-class procedures
to specialization and contification, then folds the resulting local joins and CPS helpers.
The custom plan `localize,normalize` hands localized procedures directly to the normalizer.

Normalization keeps procedures as it keeps shared closures.
A procedure called exactly once moves its body to that call, the paper's procedure β at a single site.
Small multi-use non-recursive CPS procedures within `MAX_CPS_INLINE_COST`
that force a leading argument also inline into their call sites.
A procedure whose rebuilt tail no longer calls it is dropped, and the others stay bound
with their bodies rebuilt over a fresh `•`.
In full SPS, stack lets name each frame supplied to a call.
Closure conversion lowers procedures to [labels](../closure-conversion.md#correspondence-with-sps_l).

## Coinductive Call-Pattern Specialization

The [`specialize` pass](../../../../../lang/stackir/src/high/specialize.rs) eliminates intermediate closures,
return continuations, and step constructors across multi-stage pull-`codata` pipelines.
Specialization looks for explicit frames on call stacks.
In `SpsFragment::Full` every call receives `•`, so the pass leaves the program unchanged.
In `Duplicating` and `BranchJoin` it runs two resumable stages built on `Explicit` folders.

- **Stage S1 (unwrap and hoist)** removes forwarding wrappers (`letproc p • = letproc rec q • = ... in q ! •`)
  and hoists value-closed `LetProc` chains out of closure wrappers
  so downstream stages observe each producer procedure directly.
  When unwrapping, the implementation keeps the inner definition if only the outer name starts with `__`.
  Otherwise it keeps the outer definition and freshens the inner body.
- **Stage S2 (iterative call-pattern specialization)** specializes recursive consumer procedures
  against argument slots supplied by closure wrappers (`{ • -> q ! arg(...) :: • }`)
  whose `CoCase` arms yield constructor pairs `(elem, { • -> q ! next_args :: • })` or self-pull.
  Self-pulling producers (such as filters) fuse into an inner local `letproc rec pull` inside the specialized consumer.
  Up to `MAX_SPECIALIZATIONS = 24` specialization steps run per program,
  keeping specialized arity within `MAX_SPEC_PARAMS = 16` and freshening copied binders
  through [`FreshenCopy`](../../../../../lang/stackir/src/high/copy.rs).

## Continuation Contification and Case-of-Join

While the [`localize` pass](../../../../../lang/stackir/src/high/localize.rs) handles
intraprocedural branch-guarded continuations and Case-of-Join contraction,
the [`contify` pass](../../../../../lang/stackir/src/high/contify.rs) lowers trailing return continuations (`Kont`)
on tail-recursive procedures into local second-class `LetProc` join points before closure conversion.
In `SpsFragment::Full` every call receives `•`, so there is no trailing continuation on the call to contify.
On `Duplicating` and `BranchJoin` programs, it clones an eligible recursive `LetProc` called
with a trailing `Kont` (either at a single external call site or at up to four call sites
for small value-closed leaf loops) into a local `LetProc` whose ambient `Ret` leaves jump directly
to a hoisted `join` (or, when `Kont` immediately matches constructors returned by every recursive exit,
Case-of-Join `join_arm` procedures).

Before removing the caller’s `Kont`, the pass must prove that it can redirect every returning path
at a direct `Ret` to the ambient stack `•`.
A nested `Kont` saves that stack and can still resume the caller.
In the [nested return regression](../../../../../lib/tests/core/nested-return.zy) without arguments,
the loop resumes after a helper call and returns `1`.
Its [caller must then return `2`](../../../../../lang/tests/tests/suite/sps_fragments.rs).
Skipping the caller exposes `1` as the final result.

`TailRecBody::analyze` follows tail calls to the loop and its checked local helpers only
when the call prefix leaves `•` as the remaining stack.
It requires at least one direct return.
Within the candidate body, the calls it follows must account for all reachable calls to those procedures.
An extra call inside a closure or continuation prevents the rewrite.
The pass also rejects a candidate if another reachable procedure binding shares its `DefId`,
since the two bodies can have different exits.
The pass rechecks the fresh copy and uses its recorded returns for both ordinary joins and Case-of-Join.

The copy of a `CoCase` serves a single call, so before the recheck the pass removes every arm
that this call does not reach, directly or through self-calls.
Such an arm may return another type than the removed `Kont` takes, as `.unit` does
in the [observation regression](../../../../../lib/tests/core/contified-observations.zy).

Eligible procedures match a unified call prefix—either `1..=16` leading `LetArg`s (`Plain`) or a `CoCase` over `•`
whose arms each peel `0..=16` `LetArg`s (`CoCase`)—and may contain nested helper `LetProc`s that forward `•`.
For procedures with several external calls, the pass limits the body to `MAX_CLONE_COMPU_NODES = 24` computation nodes
and spends at most `MAX_CONTIFIED_CLONES = 8` clones across the program.
Single-site rewrites do not consume this budget.
Every 1-arg join procedure records `StackProtocol::Argument(pat_proto, StackProtocol::Unknown)` in `compu_protocols`
from the continuation binder's `pattern_protocols`, preserving source protocol evidence across closure conversion.
The cloned loop runs on the stack below the removed `Kont` and no longer returns to it.
Its nested helpers therefore keep only the arguments of their recorded protocols, above an unknown rest,
and the interface of its `CoCase` becomes unknown.

## Consumer Demands

[Demand analysis](../../../../../lang/stackir/src/high/demand.rs) is the backward component of the same traversal:

| Demand | Observation |
| --- | --- |
| `Absent` | No surviving consumer needs the value. |
| `Fields` | Consumers need specified physical product positions and nested demands. |
| `Used` | An unknown consumer requires the complete value. |

Join unions field positions recursively, and `Used` absorbs other demands.
An empty `Fields` map still observes product shape and differs from `Absent`.
At `let p = V in M`, producer facts first normalize `M`; its free-definition demands are translated
through `p` into a demand on `V`.
The rebuilt producer contributes its own free demands, and demands for bound definitions leave the map.
Independent branches join before the producer is rebuilt.
There is no global demand fixed point or recursive-call specialization.

A known call exposes argument and return bindings before demands are read,
allowing a consumer to prune a passed module value.
Unknown calls observe arguments whole.
Escaping thunk bodies contribute demands on their captures while remaining suspended.
A surviving constructor match observes its scrutinee whole; known selection removes demands from discarded arms.
Forcing a thunk observes that thunk, not a projection of its eventual result.

Logical suffix patterns translate into physical product positions by shifting their nested demands.
A rebuilt suffix spread retains the required product arity even when its individual fields are absent.
Alias members join demands on the same scrutinee; a whole-value use
through one alias defeats selective pruning by another.
Eliminating an unpack can also eliminate its shape demand.
An unobserved field becomes trivial only when its producer is discardable.

Source value and parameter classifiers also contribute the
[partial protocol evidence](../closure-conversion/word-contracts-and-protocols.md#partial-source-protocols) retained
across rebuilding.
Discarded producers lose their evidence; whole retained values and parameters carry it to closure conversion.
Codata tag producers and consumers use the canonical observation numbering defined at that same boundary.
