# Native environment alternatives and evaluation

Retained activation frames (`frames::Environment`) were retired with the ZASM/AMD64 backend
when `zydeco-cranelift` adopted explicit `sps_storage` stacks and safepoint root slots.
[C11](../references/compiler/src/native-emission.md#activation-lifetime) owns the Cranelift execution convention
and activation lifetime;
[C12](../references/compiler/src/native-runtime.md#safepoint-roots-and-control-stack) owns control-stack
and safepoint root collection.
This proposal keeps the historical environment alternatives that remain useful when comparing stack-slot
and frame-cell designs (see [escape unboxing](escape-unboxing.md)).

The remaining work compares storage choices and integrates stronger lifetime or relocation mechanisms.
[Escape analysis](escape-unboxing.md) owns individual value representation selection;
[reachability regions](reachability-regions.typ) proposes support typing and explicit retirement.
[Procedure environment sharing](procedure-environments.md) separately proposes using proven activation ownership
to remove capture transport at second-class procedure calls; it does not select another frame storage scheme.
The [runtime study](../evaluations/2026-09-08-cbpv-runtime/README.md) keeps dated evidence and measurement limits.
No new default or source control restriction follows from these experiments.

## Removed experiments

Two storage experiments ran beside retained frames until 2026-10-29 and were removed without becoming defaults.
Compact suspension fragments reused one active region and, at Enter, copied the captures
of still-active suspensions into a separate snapshot buffer.
They consumed the compiler's descriptors unchanged, so both engines ran byte-identical generated code,
but overlapping snapshots duplicated values and root locations.
A moving-root adapter stored environments as opaque managed cells and restored their live values
through relocated handles around collection.
Generated code would have needed to reload its base after every potentially collecting operation,
and Enter would have needed a collecting boundary that the native action does not provide.
The [runtime evaluation](../evaluations/2026-09-08-cbpv-runtime/README.md#evidence-and-limits)
links the original traces.

## Alternatives to compare

| Scheme | Suspended caller state | Work at suspension and resumption | Main tradeoff |
| --- | --- | --- | --- |
| Previous reusable environment | Heap capture tuple referenced from control stack | Pack captures, then unpack into reused slots | Compact captures, allocation and copying |
| Flattened continuation captures (implemented) | Selected fields on `sps_storage` | Push fields and bind them at entry | Avoids allocating a tuple when the [shared layout](../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout) proves agreement |
| Retained environment frames | Existing slots in a suspended frame | Save and restore frame state | Avoids capture copying, needs lifetime and liveness management |
| Heap activation frames | Heap frame referenced by continuations | Change active frame reference | Flexible lifetimes, collection and retention costs |

## Representative checks and evaluation

The following paired checks guide validation at the compiler and runtime boundaries.

| Accepted behavior | Rejected counterpart or failure invariant |
| --- | --- |
| Resume with the owner's declared frame layout | Reject an incompatible frame or a read of an uninitialized slot before executing the entry |
| Callee overwrites its own locals while caller values survive | Reject slot reuse that overlaps any pending continuation's live bindings |
| Return through several nested activations | No reference to younger reclaimed storage remains usable |
| Long tail recursion under a fixed outer continuation | Environment high-water usage does not grow with the tail-call count |
| Escaping closure owns valid captures after return | Reject an escaping raw reference to a reclaimed activation |
| Collection updates pointers held only by suspended frames | No reachable value is lost and no resumed code observes a stale moved pointer |
| Dead large values become collectible while another local remains live | Reserved or dead slots do not become roots merely through frame retention |
| Checked frame growth and host transitions | Overflow cannot overwrite retained frames; host return restores the declared entry state |

Check source behavior against the interpreter, including effect order and returning C imports.
Start from the [current calling convention](../references/compiler/src/native-emission.md#activation-lifetime)
and [GC regressions](../../lang/tests/tests/suite/native_gc.rs).
Force collection both while saving captures and before resumption.
After a failed allocation, check the values through their updated roots.

Hold the captures fixed and vary whether an intervening call actually reuses their slots. Then hold call depth fixed and
vary how many suspended continuations share the same live bindings. Compare the cost of saving a value with the cost of
retaining it once for several users. Resume the innermost continuation first and check that older bindings survive. The
[overlap experiment](../evaluations/2026-09-08-cbpv-runtime/README.md#retention-and-compaction-favor-different-workloads)
shows how several suspensions can duplicate roots for one activation. The
[Cranelift study](../evaluations/2026-12-19-native-overlap/README.md) reproduces this overlap with nested branch joins
in one source invocation and separates rewritten stack slots from promoted objects.

For each variant, report words copied, distinct live bindings, root slots visited
per collection, peak live heap, time and code size.
Account for reserved words and metadata separately, both at peak depth and after unwinding.

## Literature pointers

These sources provide background and evaluation criteria.
Their results do not establish that the proposed Zydeco representation is correct or faster.

- Andrew W. Appel and Zhong Shao, *An Empirical and Analytic Study of Stack vs. Heap Cost for Languages with Closures*,
  Journal of Functional Programming,
  1996 ([author-hosted preprint](https://www.cs.princeton.edu/~appel/papers/stack2.pdf)).
  Sections 2-5 separate frame creation, access, copying, sharing, and space safety;
  later sections discuss collection and first-class continuations.
  The study motivates measuring total representation cost instead of treating stack allocation
  as an automatic improvement.
  Its historical machine measurements are not predictions for today's AMD64 backend.
- Zhong Shao and Andrew W. Appel, *Space-Efficient Closure Representations*,
  LFP 1994 ([author publication page](https://flint.cs.yale.edu/shao/papers/closure.html)).
  Uses compile-time control and data flow to choose closure representations while preserving space behavior.
  This is relevant to choosing compact captures versus shared retained storage and to the danger
  of keeping dead data reachable through an environment.
- Kavon Farvardin and John Reppy, *From Folklore to Fact: Comparing Implementations of Stacks and Continuations*,
  PLDI 2020 ([author-hosted paper](https://kavon.farvard.in/papers/pldi20-stacks.pdf)).
  Compares fixed, resizing, segmented, hybrid, linked, and immutable CPS strategies in one compiler and runtime.
  Its methodology motivates controlling layout, allocator, and calling convention separately.
  Its call-stack and concurrency measurements do not directly predict Zydeco's separate environment/control stacks.
- Josh Berdine, Peter W. O'Hearn, Uday S. Reddy, and Hayo Thielecke, *Linearly Used Continuations*,
  CW 2001 ([paper](https://www.microsoft.com/en-us/research/wp-content/uploads/2000/12/linuc.pdf)).
  Gives target-language accounts of structured continuation use, including call/return.
  It helps distinguish a justified control discipline from unrestricted first-class continuations.
  Linearity alone is not the frame-nesting proof required by this proposal.
- Luke Maurer, Paul Downen, Zena M. Ariola, and Simon Peyton Jones, *Compiling without Continuations*,
  PLDI 2017 ([paper](https://www.microsoft.com/en-us/research/wp-content/uploads/2016/11/join-points-pldi17.pdf)).
  Makes join points explicit in a functional IR. It is a useful comparison for distinguishing local control entries
  from general function values and preserving surrounding context.
  Join points are not by themselves an implementation of returning activation frames.
- Simon Peyton Jones and Norman Ramsey,
  *Machine-independent support for garbage collection, debugging, exception handling, and concurrency*, MSR-TR-1998-1,
  1998
  ([report](https://www.microsoft.com/en-us/research/publication/machine-independent-support-for-garbage-collection-debugging-exception-handling-and-concurrency/)).
  Its C-- design coordinates compiler metadata, runtime interfaces, safepoints, and alternate continuations. It is
  relevant to the shared contract needed for frame restoration and root discovery, rather than evidence for a particular
  frame layout.

## Remaining decisions

The [runtime study](../evaluations/2026-09-08-cbpv-runtime/README.md) motivates these comparisons
without choosing a new default:

- Remove provably local control transitions when known entry contexts establish
  that no suspension bookkeeping is needed.
  Preserve the full protocol for indirect returns and host callbacks;
  [primitive normalization](../references/compiler/src/sps/operations-and-patterns.md#primitive-calls) is
  the implemented starting point.
- Compare sharing with selective retention using the [overlap checks](#representative-checks-and-evaluation).
- Compare segments, regions and shrinking after a deep computation returns.
  Include metadata in the space budget.
  A suspended frame can occupy several segments if resumption can recover its layout.
- For moving environments or detached control, specify who owns each suspension and how to repair pointers
  across safepoints, host callbacks and allocation failure.
- Measure long-running use
  of [managed strings and byte arrays](../references/compiler/src/native-runtime.md#runtime-instances) separately
  from storage retained by external hosts.

Rerun on representative programs and native hardware after changes to normalization.
