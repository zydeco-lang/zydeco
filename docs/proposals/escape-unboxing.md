# Escape Analysis and Unboxing for Zydeco

## Motivation and boundary

Local product and closure construction can often be eliminated when the value is immediately projected or forced.
[C10](../references/compiler/src/representation-and-scalar-regions.md) owns the implemented pack/unpack fusion
and variable-level projection analysis.
This proposal extends that boundary to constraint-based representation choices over SPSLow:
unboxed fields, a frame-resident cell, or a managed heap cell.
Stack-product allocation and interprocedural escape constraints are not implemented.
The complementary [local CPS experiment](#local-cps-continuations-proposed) would remove eligible callback machinery
before closure conversion.
The [memory compilation proposal](memory-compilation.md) connects these analyses to memory specialization,
primitive lowering, and measurable acceptance targets.

SPSLow has explicit closure captures and a single lexical occurrence per value node; sharing uses named variables.
That makes producer/consumer structure available before ZASM decomposes it into stack operations.
The runtime's [tagged-word and collection contract](../references/compiler/src/native-runtime.md)
constrains boxed fields.
Native [activation lifetime](../references/compiler/src/native-emission.md) constrains frame pointers.
Neither contract by itself proves that a proposed stack cell cannot escape.

The [reachability and regions formalization](reachability-regions.typ) proposes the complementary safety boundary:
typed dependencies of value representations, environments, and residual stacks, with explicit region retirement.
This proposal continues to own representation selection; those lifetime rules are not implemented by the local analysis.

The constraint analysis below is a design for extending local selection.
The historical fixture comparison below motivates further measurement at that local boundary.

## Existing evidence and representation experiments

The [local policy contract](../references/compiler/src/representation-and-scalar-regions.md#policy-selection) separates
validity evidence from a Rust policy's preferences, including optional local closure splitting.
[Stored-call interfaces](../references/library/src/memory/views-and-buffers.md#stored-call-interfaces) share source
carriers over the existing word convention;
[word entries](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md#word-entry-contracts) and
[partial source protocols](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md#partial-source-protocols)
validate complementary call evidence. Their implemented rules are owned by those references. The open question is which
further representations justify their lifetime, entry, and tracing costs.

The [comparison program](../../cli/examples/representations.rs) lowers each source once to SPSLow,
then measures the resulting portable assembly for all policies.
It also composes `Shared` with a const-generic field limit.
The earlier proposal recorded these product/closure allocation **sites**.
Its table does not identify a complete revision/profile baseline and has not been rerun for this consolidation;
reproduce it before selecting a policy:

| Source fixture | Boxed | Direct | Local | Shared | Shared, maximum 1 field | Shared, maximum 4 fields |
| --- | --- | --- | --- | --- | --- | --- |
| `core/representation-policies.zy` | 14 | 14 | 14 | 13 | 14 | 13 |
| `core/local-normalization.zy` | 2 | 2 | 2 | 2 | 2 | 2 |
| `core/gc-stress.zy` | 28 | 28 | 28 | 28 | 28 | 28 |
| `builtin/argument-contract.zy` | 59 | 59 | 59 | 59 | 59 | 59 |
| `std/storage-access.zy` | 85 | 85 | 85 | 85 | 85 | 85 |

These are historical code counts, not runtime allocation or speed measurements.
The `std/storage-access.zy` row refers to the retired checked-memory fixture, not the current manual-memory API.
The first fixture loses one two-word closure cell in its recursive walker;
the maximum-one-field policy declines that expansion.
It retains a runtime-derived wide integer and a second captured scalar across repeated traversal,
with enough environment allocations to exceed the native semispace capacity.
Native and Wasm tests check all four enum policies against the interpreter's result.
Local IR tests separately cover cases that earlier source normalization usually removes,
and block expansion when a value is passed, aliased, captured, or retained by a continuation.

This evidence supports an opt-in closure experiment and a reusable comparison boundary.
It does not establish a general speedup or justify a new default.
Frame-resident products, mixed raw/reference fields, and layout-directed machine calls remain deferred:
they need lifetime or entry evidence that the current policy cannot supply.
The [workflow](../../cli/README.md#representation-experiments) gives reproduction and validation commands.

## Further scalar unboxing

Verified scalar regions, straight-line box elimination, multi-load bounded memory kernels,
and intra-case raw scalar register promotion (`RawScalarPlan`, covering both `OpaqueBox` and `Immediate` scalars
across local joins, peeled loop parameters, comparisons, and `AddrOffset` displacements in Cranelift) are implemented;
[scalar value boundaries](../references/compiler/src/native-runtime.md#scalar-value-boundaries),
[raw memory kernels](../references/compiler/src/native-runtime.md#raw-memory-kernels),
and [native Cranelift emission](../references/compiler/src/native-emission.md#activation-lifetime) own their rules
and validation.
Extensions beyond intra-case raw promotion require additional cross-boundary evidence:

- **Cross-case calls:** caller and callee agree on raw transport across `CallConv::Tail` boundaries,
  and live values have valid storage at every safepoint.
  Unknown and separately compiled entries retain the canonical word ABI until a distinct contract is specified.
- **Captures and fields:** heap and closure layouts distinguish traced references from raw payloads
  and establish their lifetimes.

Add rejected verifier counterparts before enabling each extension, and compare execution,
allocation counts, and collection behavior with the boxed policy.
A source meta annotation can express a preference; it cannot establish representation or lifetime evidence.

## Local CPS continuations (proposed)

The [destination codecs](../references/library/src/memory/views-and-buffers.md#immutable-owners-and-source-bytes)
expose completion as a source thunk.
Under [closure conversion](../references/compiler/src/closure-conversion.md),
remaining thunks use ordinary closure environments; installed return continuations have
separate [native lifetime evidence](../references/compiler/src/native-emission.md#activation-lifetime).
Explicit CPS can therefore introduce callback allocations even when it avoids an intermediate result buffer.
The existing [local reductions](../references/compiler/src/sps/normalization-and-demand.md#local-reductions)
remove some immediate cases.

Local branch-guarded and tail-recursive continuation contification is now implemented in
[`Contifier`](../references/compiler/src/sps/normalization-and-demand.md#continuation-contification-and-case-of-join),
and multi-use CPS combinators within `MAX_CPS_INLINE_COST` inline during normalization.
What remains proposed here is general contification for arbitrary multi-call CPS callbacks with differing
or host-supplied continuations, requiring explicit host-callee non-retention contracts.
The [related work](#cps-compilation) supports this distinction between local control flow and general closures.
It does not replace native frame validation or the separate ownership analysis for destination storage.

[Join-point optimization](join-point-optimization.md) owns the separate transformation
of existing nonescaping procedure calls and shared return dispatches.
It does not establish the host-callback or common-continuation conditions needed by the contification proposed here.

Start by following one small destination encoder through lowering and execution.
Inspect whether its local success and failure paths need callback closures,
and measure executed closure allocations and retained frame storage separately from payload allocations and copies.
Pair the local case with a callback retained in another thunk, an unknown callee,
and valid calls whose different residual stacks prevent contification.
Retain the general path when the proof is unavailable.
Preserve effect order and invocation multiplicity in every case.
This experiment should establish whether existing simplification suffices or contification is needed;
the [Ret/CPS API convention](../references/language/src/computations-and-control.md#ret-and-explicit-cps)
supplies no optimization proof.

## Remaining machine-call boundary

The [local analysis](../../lang/stackir/src/low/unbox.rs) deliberately treats call arguments
and argument-stack uses of a variable as escapes,
and the [Cranelift lowerer](../../lang/cranelift/src/lower.rs) consumes its local pack/unpack decisions.
SPSLow does not retain a source carrier's layout as a shared component contract for indirect calls or returns.
Changing only the caller's packing would therefore change the stack shape expected by existing callees.

Automatic layout-directed calls are deferred.
A modular extension needs the following boundaries in order:

1. **Representation identity from source composition.** The implemented
   [static layout plans](../references/library/src/memory/layouts-and-aggregates.md#static-layout-plans) calculate
   and validate scalar/product byte placement with ordinary value functions,
   expose its shape, and use the same codecs as runtime layout construction.
   They establish the source-calculation part of this prerequisite.
   The stored-call interface supplies a shared nominal carrier for particular source contracts.
   What remains is compiler-consumable placement evidence, including reference-bearing components.
   `Plan A` alone supplies neither: different placements for `A` share its type,
   and a transported plan may have runtime metadata.
   Abstract source carriers currently erase.
   An entry contract needs explicit evidence at the call boundary; a compiler policy cannot infer permission
   to change an ABI from an arbitrary `Int` field.
2. **One entry contract for both ends.** The checked word entry experiment establishes administrative roles
   and closure/continuation record agreement; partial source protocols now preserve known argument/result
   and recursive observation structure.
   Extend that boundary with representation evidence shared by direct calls,
   indirect calls, closures, and return continuations.
   Unknown representations require a uniform transport or a checked adapter;
   separate callers cannot independently infer a different number of stack slots.
3. **Target placement and tracing.** Derive register/stack placement and exact live-reference maps together.
   Raw integer bits cannot enter scanned tagged-word slots merely because they have the same machine width.
   Native stack scanning and frame maps, and the Wasm backend, must consume the same component contract.
4. **Explicit conversion boundaries.** Specify when ordinary values are encoded,
   decoded, boxed, or copied at generic calls and escaped closures.
   A direct specialized call can then remove conversion only when both ends retain the same evidence.
   C aggregate classification remains the separate target ABI question
   in [the foreign-interface design](c-ffi.md#additional-abi-shapes).

The stored-buffer experiment covers the first source agreement tests, including direct and dynamic calls,
polymorphic callers, recursive calls, and logical adapters.
Before accepting another machine transport, its tests must also retain managed fields
across collection and verify that padding or raw scalar bits never become roots.
The current experiment inherits the existing handle/root contract; it does not exercise mixed raw/reference slots.

The accepted recursive protocol experiment retains observation transitions and regular type-family instances,
and rejects incompatible known transfers while accepting dynamic depth.
First-order parameters now retain their binding relationships, while higher-kinded applications,
nonregular recursion, and some finite nested applications still retain opaque components.
A further extension should retain explicit type applications through rewriting
and support fresh instantiation inside recursive observations before attempting broader specialization.
Representation identity and mixed reference layouts still need their own evidence
before a Rust policy can choose another component transport;
partial compatibility involving unknowns cannot justify specialization.
Static layout identity by structural equality, dependent size proofs, raw scalar slots,
mixed reference layouts, and C aggregate classification remain separate open work.
The accepted source library needs none of those mechanisms to express stored interfaces today.

## Proposed constraint analysis

### Analysis site

The analysis runs on SPSLow, before assembly lowering.
SPSLow is the right boundary because:

- it retains explicit product layouts and producer/consumer structure;
- closure conversion is complete, so closure environments are explicit;
- the single-occurrence invariant gives a precise producer/consumer relation;
- a later rewrite can change value representation without fighting a control-flow graph.

The output of the analysis is a side table mapping `ValueId` and `DefId` to a representation.
The assembly lowerer consults that table and emits unboxed values without `PackProduct` / `UnpackProduct`.

### Abstract domain

Each value or variable is assigned an allowed set of representations:

```text
Allowed(v) ⊆ {U, S, R}
```

where:

- `U` means unboxed: the value is represented by its fields directly, with no pointer.
- `S` means stack: the value is non-escaping but needs a stable single-word pointer into the current stack frame.
- `R` means region: the value may escape and must remain a region pointer.

The initial value for a locally constructed value is `{U, S, R}`.
The final choice is the best remaining representation:

```text
rep(v) = U  if U ∈ Allowed(v)
       else S if S ∈ Allowed(v)
       else R
```

### Field representation constraints

A boxed value stores each field as one tagged runtime word.
An unboxed value has no cell, so its fields are independent values.
Define:

```text
fields(U) = {U, S, R}
fields(S) = {S, R}
fields(R) = {R}
```

If a value `w` has a field `v`, propagate the remaining parent representation possibilities to that field:

```text
Allowed(v) := Allowed(v) ∩ ⋃_{ℓ ∈ Allowed(w)} fields(ℓ)
```

This single rule covers products, constructor payloads, and closure environments.

### Projection constraints

When a pattern projects a value, the same field rule applies from the pattern variables back to the scrutinee.
For example, `let (x, y) = v in M` adds:

```text
Allowed(x) := Allowed(x) ∩ ⋃_{ℓ ∈ Allowed(v)} fields(ℓ)
Allowed(y) := Allowed(y) ∩ ⋃_{ℓ ∈ Allowed(v)} fields(ℓ)
```

If a pattern binds the whole value through an alias, the alias needs a stable pointer:

```text
Allowed(alias) := Allowed(alias) ∩ Allowed(v)
Allowed(v)     := Allowed(v) ∩ Allowed(alias)
```

A whole-value use removes `U`:

```text
Allowed(v) := Allowed(v) \ {U}
```

### Escaping sinks

The following uses force a region representation:

- passing a value as an argument to an external call;
- storing a value as a field of a value whose representation is `R`;
- returning a value to a continuation that may store it or pass it to an unknown caller.

For external calls, the rule is:

```text
Allowed(v) := Allowed(v) ∩ {R}
```

For a field of a region value, the `fields(R)` rule already forces `R`.

### Interprocedural blocks

SPSLow blocks are entered by `Jump` with an explicit stack. Use the
[word entry contract](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md#word-entry-contracts)
for administrative parameters and
[partial source protocols](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md#partial-source-protocols)
for known argument components. Argument consumers in the body contribute local constraints; counting them cannot
reconstruct an unknown interface. The analysis needs a worklist over blocks:

1. Compute the constraints inside each block from its entry patterns and argument consumers.
2. For every `Jump` to a block, intersect the allowed sets of the supplied values
   with the block's current entry requirements.
3. Repeat until no allowed set changes.

Because the domain has only three elements, the analysis terminates.

### Rewriting rules

If `rep(v) = U` for a `VCons` value, assembly lowering emits the fields directly and omits `PackProduct`.
If a `VPat::VCons` is unboxed, lowering emits the sub-patterns and omits `UnpackProduct`.
The same rule applies to `ClosurePackage`.

If a variable is unboxed, its binding expands into one field slot per logical element.
Uses of the variable push those slots back in the same order as an unboxed `VCons`.

The proposed `rep(v) = S` representation keeps a single pointer but allocates the cell
in the current stack frame instead of calling `zydeco_alloc_scanned`.
This representation requires the explicit lifetime and reclamation discipline described
in [native activation frames](../references/compiler/src/native-emission.md#activation-lifetime),
including proof that references cannot survive the owning frame.
Native caller environments already survive return continuations; choosing storage
for an individual product remains a decision here.
It is not implemented; current lowering uses unboxed fields or a heap cell.

## Functional allocation reuse (proposed)

Unboxing removes an allocation by representing a value as separate fields.
Allocation reuse answers another question: can a new value occupy a cell
whose previous contents are no longer observable?
This section owns the proposed compiler reuse obligations;
the [byte-update idea](../ideas/README.md#functional-byte-updates-with-allocation-reuse) records how they apply
to retained byte allocations.
General allocation reuse and immutable byte-owner reuse are not implemented yet.

The [related work](#allocation-reuse) suggests treating consumed storage as an explicit compiler resource.
For example, this schematic functional reversal consumes and reconstructs one list cell per step:

```text
reverse_step(Cons(x, rest), accumulator)
    = reverse_step(rest, Cons(x, accumulator))
```

An eligible match supplies a reuse credit for the old cell; the replacement constructor consumes it.
The credit identifies a particular allocation with a compatible physical layout.
It cannot be duplicated, manufactured from an address, or inferred merely from equal source types.
The source operation preserves functional observations regardless of whether reuse succeeds.

### Evidence and lowering

SPSLow provides a useful candidate-analysis boundary because captures, products, and transfers are explicit.
Its single-occurrence syntax invariant does not imply that runtime values are used linearly.
A proposed ownership analysis must distinguish consumed, borrowed, and shared uses,
including aliases retained in heap fields, closures, and saved continuations.
An unknown consumer prevents reuse unless its ownership and escape contract supplies the missing evidence.
The existing `U`, `S`, and `R` choices describe representation placement, not exclusive ownership.

A reusable cell needs both an ownership justification and a target-layout check:

- The old contents cannot be observed through any surviving alias or active borrow.
  Having reached the last textual use of one variable is insufficient.
- The selected destination fits the cell's size and alignment and obeys its scanning and pointer-layout rules.
  Start with equal-size cells of the same allocation kind; a different constructor name is harmless
  when the selected physical layouts agree.
- Replacement fields and the reuse credit remain rooted across any possible collection.
  Lowering must preserve the destination's initialization and tracing invariants while replacing its fields.
- Every credit is consumed at most once along an executed path.
  A captured or repeatedly invocable continuation cannot duplicate exclusive access to that credit.

Candidate discovery can precede representation selection, but the final layout
and native root checks must validate a reuse plan before assembly emission.
Without that evidence, ordinary allocation remains the valid implementation.
This permits a conservative static experiment alongside the existing tracing collector.
Dynamic uniqueness checks would additionally require complete ownership accounting;
the collector's current reachability information does not supply a reference count.
Adopting Perceus for the general heap would be a separate collector and control-runtime change,
including an account of cycles and all retained roots.

The [region proposal](reachability-regions.typ) continues to own lifetime and retirement rules.
A live region, disjoint region support, or a nonescaping value does not
by itself establish exclusive ownership of a particular cell.
Reuse must also preserve the surviving graph's support obligations.

### Predictable costs and acceptance cases

A later checked FIP profile could verify credit balance, allocation-free calls, result transport, and bounded stack use.
This would be a compiler resource contract, with no new kind family selected here.
`Ret A` alone establishes none of those cost or ownership properties.
Payload reuse must be distinguished from allocating retention records, boxes, closure environments,
or call frames; a source callback's allocations also count toward any whole-call guarantee.

The [local CPS experiment](#local-cps-continuations-proposed) separates callback costs from payload construction.
Its completion can still capture the destination or other live values; include those retained roots
in reuse analysis before assigning a FIP guarantee.

Start with list reversal and equal-layout tree-to-zipper rewrites under a closed ownership proof.
Pair each successful reuse with a shared input, a captured alias,
and a pending continuation that later reads the original.
The latter cases must preserve the original values and select allocation when exclusivity is absent.
Reject incompatible cell layouts before mutation, and collect during a permitted rewrite to verify roots.
Runtime counters should distinguish reused cells, fresh allocations, and peak stack use;
static allocation-site counts alone cannot establish an in-place execution claim.

## Worked Example

Consider `let x = (10, 0) in let (y, z) = x in M`.

- The bindee is `VCons(10, 0)` with `Allowed = {U, S, R}`.
- The variable `x` is used only as the scrutinee of a `VCons` projection.
- No external call or region store observes the pair.

The analysis keeps `U` for the bindee and expands `x` into two field slots.
Assembly lowering changes:

```text
push 0
push 10
pack <product:2/2>
...
unpack <product:2/2>
pop y
pop z
```

into:

```text
push 0
push 10
pop x#0
pop x#1
push x#1
push x#0
pop y
pop z
```

An immediately forced closure changes in the same way:

```text
push env
push code
pack <product:2/2>
unpack <product:2/2>
pop env
pop code
jump code
```

becomes:

```text
push env
push code
pop env
pop code
jump code
```

## Validation boundary

Use [C10's implementation map](../references/compiler/src/representation-and-scalar-regions.md)
for current local unboxing.
A stack-cell implementation additionally needs paired checks for operand order, frame cleanup, call alignment,
escaping references, and collection while a retained frame holds managed pointers.
Inspection must show the removed allocation, while unknown consumers retain boxing.
Interprocedural constraints need recursive and indirect-call counterexamples
before their results can select stack storage.

## Alternatives Considered

**Performing the analysis on ZASM instead of SPSLow.** This is possible, but ZASM has already lost the direct value tree
and requires reconstructing producer/consumer relations over a control-flow graph.
SPSLow's single-occurrence invariant makes the analysis simpler and more precise.

**Using a single three-point lattice instead of allowed sets.** A single `{U, S, R}` lattice is simpler
but conflates two independent questions: whether a value escapes and whether it needs a stable pointer.
Allowed sets keep both dimensions explicit.

**Reboxing at escape points.** A more aggressive design would allow a value to be unboxed
on non-escaping paths and boxed again when it reaches an escaping sink.
The proposed conservative choice boxes from the start on such paths, avoiding duplicated representations.

## Open Questions

- How should unboxed values interact with host calls that expect pointer arguments?
  The proposed conservative constraint forces external arguments to `R`.
- How much of the analysis must cross recursive `Fix` blocks before the results are useful?
- How much fixed environment space should one function activation be allowed to use?
  The current [retained-frame model](../references/compiler/src/native-emission.md#activation-lifetime) must account
  for active and suspended activations, packed capacity, and their live data.
  Retention does not authorize a raw frame pointer to escape its activation.

## Related work

### CPS compilation

- Andrew Kennedy.
  [*Compiling with Continuations, Continued*](https://www.microsoft.com/en-us/research/wp-content/uploads/2007/10/compilingwithcontinuationscontinued.pdf).
  ICFP 2007, especially Section 5. SML.NET distinguishes ordinary functions from local continuations and uses
  contification to turn eligible functions into blocks and jumps.
- Luke Maurer, Paul Downen, Zena M. Ariola, and Simon Peyton Jones.
  [*Compiling without Continuations*](https://pauldownen.com/publications/pldi17.pdf).
  PLDI 2017, especially Sections 2, 4, and 7. GHC's join points preserve nonescaping local control flow
  through optimization and compile without heap-allocated callback closures.
  This supports explicitly preserving proven continuation roles, even in a compiler with direct-style constructs.

### Allocation reuse

- Alex Reinking, Ningning Xie, Leonardo de Moura, and Daan Leijen.
  *Perceus: Garbage Free Reference Counting with Reuse*.
  PLDI 2021. [DOI](https://doi.org/10.1145/3453483.3454032), [paper](https://xnning.github.io/papers/perceus.pdf),
  especially Sections 2.4–2.6.
  Precise reference counting exposes runtime uniqueness, allowing constructor reuse
  while preserving persistent behavior for shared inputs.
  Its garbage-free result concerns cycle-free programs.
- Anton Lorenzen, Daan Leijen, and Wouter Swierstra.
  *FP²: Fully in-Place Functional Programming*.
  Proceedings of the ACM on Programming Languages 7 (ICFP), Article 198, 2023.
  [DOI](https://doi.org/10.1145/3607840), [paper](https://webspace.science.uu.nl/~swier004/publications/2023-icfp.pdf),
  especially Sections 1, 2, and 5.
  Its linear calculus accounts for reusable cells and proves no heap allocation
  or deallocation and constant stack space under its ownership assumptions.
  The dynamic embedding allocates when sharing prevents reuse.

These results motivate the proposed reuse analysis above; they do not establish those guarantees
for Zydeco's current representation policies or arbitrary computation protocols.

## Related Documents

- The Stack IR phase boundaries in [`DESIGN.md`](../../DESIGN.md) record the SPSLow invariants this analysis builds on.
- [C11](../references/compiler/src/native-emission.md)
  and [C12](../references/compiler/src/native-runtime.md#safepoint-roots-and-control-stack) own current native lifetime
  and root contracts; [native frame design](native-frames.md) keeps the alternative storage requirements.
- [C10](../references/compiler/src/representation-and-scalar-regions.md) owns current product layouts;
  the older product exploration remains historical.
