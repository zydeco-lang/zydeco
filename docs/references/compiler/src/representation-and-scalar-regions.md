# C10. Local Representations and Scalar Regions

First-order closure-converted SPSLow ([`SpsLowProgram`](../../../../lang/stackir/src/lib.rs)) already makes allocation
candidates, closure captures, and stack frames explicit while retaining lexical scopes and producer-consumer structure.
Both backends share call layouts and scalar regions over `SpsLowProgram`.
Cranelift also uses local representations for ordinary products, closures and constructor payloads.

## Product Layout and Local Unboxing

[`VCons`](../../../../lang/ir/src/syntax.rs) represents flat n-ary products whose physical arity equals `items.len()`.
Closure record layout is derived from [`ClosureField`](../../../../lang/machine/src/closure.rs)
in the shared machine crate rather than a separately maintained field-order convention.
Changing packing must update pattern binding, closure opening, and Cranelift/Wasm emitters together.

[`LocalUnboxing`](../../../../lang/stackir/src/low/unbox.rs) runs in `zydeco-stackir`
over `SpsLowProgram` while producer/consumer relationships remain explicit.
It marks immediate product construction/elimination pairs, direct closure opening,
variable-bound products whose uses are all compatible projections, local closure bindings
whose uses all open the closure, [paired continuation environments](#shared-call-layout),
and direct multi-field constructor product payloads (`inline_ctor_payloads`,
packing the tag and tuple fields into a single `Scanned` heap block when supported by the backend).
Cranelift then omits the corresponding allocation or expands an unboxed variable into SSA field slots.

The collector observes entry events
from the [shared SPSLow traversal](closure-conversion.md#spslow-traversal-and-analyzers).
Its variable-use folder (`Explicit` over `VarUseCollector`) reuses that traversal's structural child enumeration
with a different semantic view: closed blocks and binding patterns are boundaries,
while immediate projection (`ProductMatch`, `LetValue`) and `OpenClosure` children receive their respective use roles.
Other value uses are escapes, including captures carried by closure environments and continuation residuals.
Both walks run through the shared resumable driver so deep nests stay bounded on small stacks.

Bounded tests cover static and dynamic policies, accepted expansions,
escaping counterparts, and stateful policy call ordering.
Small-stack fixtures collect through 16,384 bindings and classify a 16,384-level nested escaping value,
including dropping the arena and results cleanly.
Alias uses and escaping or unknown consumers retain the ordinary boxed representation.
The explicit environment and result arguments of a jump remain escaping uses
under the [word entry contract](closure-conversion/word-contracts-and-protocols.md#word-entry-contracts).

### Static Closure Records

For `Direct`, `Local` and `Shared`, Native and Wasm can give a remaining boxed closure static storage.
The [SPSLow arena](../../../../lang/stackir/src/low/arena.rs) requires a literal unit environment
and a literal block with a closure entry.
A dynamic environment or indirect code value retains the usual path.
The unit word and code reference contain no managed pointers.
Moving collection can leave the record untouched, even when the value escapes through a heap object or a host callback.
`Boxed` retains dynamic allocation.

The record uses the normal environment and code fields.
Native emits an aligned local constant with a function relocation after checking for an unboxed use.
Wasm emits the tagged case index and unit word in a separate aligned data segment.
Opening the closure, tracing roots and invoking the target use the existing conventions.
This choice changes storage duration.
It preserves both the word passed at a call and the two-field layout.

## Shared Call Layout

A continuation can save its captured values directly on the control stack.
If the caller sends two fields while the destination expects a single pointer,
even the caller’s own suffix shifts by a word.
Both module plans therefore use [`CallLayout`](../../../../lang/stackir/src/low/layout.rs)
to choose the saved environment and the receiving patterns together.
The plan borrows one frozen program and owns one analysis for the selected policy.
Rebuild it when the policy changes.
The [entry contract](closure-conversion/word-contracts-and-protocols.md#word-entry-contracts)
and `zir` describe logical words before this choice.

Write the stack top on the left.
Let `k` be the continuation code, `r` the result, `E` the saved words and `S` an arbitrary caller suffix.
Opening saves the code before its slot can be reused.

```text
install(k, E, S)     = [k] ++ E ++ S
open([k] ++ E ++ S)  = (k, E ++ S)
resume(k, r, E ++ S) = enter(k, [r] ++ E ++ S)
```

The entry consumes `1 + len(E)` words and leaves exactly `S`.
In the ordinary case it matches a single environment word.
In the expanded case field `i` meets the pattern that would have projected field `i`.
An empty environment has no bindings.
A closure environment always travels in one word. A result normally does too.
[Constructor results from callbacks](#constructor-results-from-callbacks) can use a second word.

| Saved environment | Words in `E` | Entry bindings after `r` |
| --- | --- | --- |
| Ordinary, including a single capture or any `Boxed` environment | One | Original environment pattern |
| Selected matching `Triv` | Zero | None |
| Selected matching outer `VCons` of width `n ≥ 2` | `v0 … v(n−1)` | The corresponding field patterns in order |

Selection requires a literal continuation `Block` in a `ContinuationPackage`
with a leading `Arg(environment, rest)` in its residual stack.
Single occurrence makes the literal producer unique.
The use traversal records references to active block labels separately from ordinary variable escapes.
If the block names itself it can receive a different environment, so it keeps the ordinary word.
Unknown shapes, mismatched shapes without a known contract violation and policy refusals also keep that word.
Opening, aliasing or repackaging a continuation preserves the entire residual stack.
Nested products remain ordinary field words.

For each eligible pair the collector queries `DirectProduct` once.
The outer value and pattern index the same ordered row of field pairs.
Before emission, `CallLayout::new` checks both indexes, the package, code and field order against the original syntax.
Every row must have its exact producer and consumer.
Extra keys could redirect an unrelated caller word or result pattern,
so the verifier rejects them even when they name an existing row.
It also checks each literal block label against the [use analysis](../../../../lang/stackir/src/low/unbox.rs)
without consulting the policy again.
A self-jump can supply a fresh environment word even when the package and entry agree to omit it.
Such a row would leave that word on the caller’s stack.
In debug and release builds, a broken row produces a `LayoutError` with the package and environment pattern.
Both emitters propagate the error before generating code.
[Logical validation](closure-conversion/word-contracts-and-protocols.md#word-entry-contracts) still owns errors such
as incompatible entry kinds, missing environments and crossed openings.

| Query | Contract |
| --- | --- |
| `stack(id)` | Iterate values and destructor tags in pop order up to the opaque ambient suffix. Starting at a residual omits the already saved code. |
| `entry_abi(parameters).slots()` | Pop every incoming data word in order, including any constructor tag. |
| `jump_abi(argument).slots()` | Evaluate the outgoing tag, if present, then the one value supplied by the jump. |
| `peel_args(id, limit)` | Return consecutive ordinary arguments and the remaining stack ID. Stop before a selected residual, tag, package or ambient stack. |

The stack cursor walks the arena and one field slice iteratively in linear time and constant cursor space.
For `Jump`, evaluate the explicit entry argument, the prefix in order and then the target.
Reverse only the physical pushes. For example, installing `k` with two captures evaluates `k, x, y` once,
pushes `y, x, k`, and on resumption binds `r, x, y`.
A `JumpLabel` supplies no administrative word.
The [layout tests](../../../../lang/stackir/src/low/layout/tests.rs) forge recursive unit
and three-field layouts with intact indexes, then check rejection against the original use facts.
The [focused tests](../../../../CONTRIBUTING.md#verify-continuation-layouts) also cover both emitters.
The [space measurements](../../../evaluations/2026-12-18-sps-compiler-audit/README.md#wasm-stack-and-heap)
separate eliminated tuple allocations from peak live stack depth.

### Physical Block Entries

A jump supplies one closure environment or a continuation result prefix.
Opening a continuation has already consumed its code and exposed its saved environment.
The [physical entry view](../../../../lang/stackir/src/low/layout/entry.rs) combines the result prefix
with that receiver’s own saved words.
It borrows the checked field order and keeps the original environment pattern even when the environment takes no space.

Both emitters pop one word per `EntryAbi` slot.
A split constructor tag names the result but binds no pattern.
The payload binds that result exactly once, including for a unit payload.
Each expanded capture identifies its environment, field position and binding pattern.
Analyses that need only bindings use `bindings()` and skip the tag.

For example, two receivers in one [callback group](#constructor-results-from-callbacks) can save `()`
and `(9, 13)` above the same caller suffix.
The group determines the result prefix.
Each receiver determines how many more words to consume.

| Policy | Jump supplies | Receiver with unit pops | Receiver with pair pops |
| --- | --- | --- | --- |
| `Boxed` | Result | Result, unit | Result, pair |
| `Direct` | Result | Result | Result, 9, 13 |
| `Local` or `Shared` | Encoded tag, payload | Tag, payload | Tag, payload, 9, 13 |

Every slot in this data prefix has kind `SlotKind::GcWord`, an ordinary word admissible in scanned storage.
This includes tagged immediates. `EntrySlot::check_kind` rejects a raw scalar even at the same machine width.
The [native closed-label convention](#closed-label-arguments) also uses `RawScalar(t)` for direct parameters.
Code references, the opaque suffix and liveness across collection lie outside the block data prefix.
The [acceptance checks](../../../../CONTRIBUTING.md#verify-physical-block-entries) exercise both emitters.

### Scalar Agreement Through Labels

A typed subtraction needs the same input encoding whether its argument travels in a register or on the stack.
For example, a jump supplying `7:Int` cannot feed `sub<Int64>` through a label parameter.
Decoding the tagged word as a box would read through the address `15`.

The [protocol walk](../../../../lang/stackir/src/low/protocols.rs) records scalar requirements from arithmetic,
comparisons, memory stores, address displacements and declared contracts.
It follows [argument sources](../../../../lang/stackir/src/low/protocols/flow.rs) backward
through variable copies and the explicit stack prefix at each jump.
Each leading ambient `LetArg` consumes one logical slot, including ignored binders.
An explicit destructor tag selects its own `CoCase` arm.
An unknown suffix or continuation package ends the correspondence.
These rules apply before fusion and independently of either target’s register budgets.

The worklist visits each definition and required type once, including recursive copies.
A contradictory edge identifies the jump, label, arm, slot, supplied value, expected type and original use.
Unknown inputs leave other known predecessors subject to the same check.
An unused parameter can still accept heterogeneous words when the label declares no scalar requirement.

### Closed-Label Arguments

A closed label has one signature for all incoming jumps.
For example, if one caller supplies two arguments and another supplies the second
through the ambient stack, only the first can become a direct parameter.
The [native planner](../../../../lang/cranelift/src/plan.rs) considers reachable closed labels
that have direct callers and no value references.
Every `JumpLabel` in the arena constrains that choice.
Even a case with no callers of its own has a function body that Cranelift must compile.

A pair and two separate arguments can both occupy two `GcWord` slots.
The pair consumes one `LetArg`, while the two arguments consume two.
Even a unary product differs from an ordinary word.
Both take one slot, but flattening the product binds its field directly.
The [shared layout](../../../../lang/stackir/src/low/layout/closed.rs) pairs each promoted pattern ID
with one `ValueRep` so that callers and callees agree on these boundaries.

| `ValueRep` | Direct slots | Required evidence |
| --- | --- | --- |
| `Word` | One `GcWord` | An ordinary runtime word, including a boxed product or an encoded immediate |
| `RawScalar(t)` | One `RawScalar(t)` | The exact scalar type `t` at the binder and every caller |
| `FlattenedTuple { arity }` | One `GcWord` per outer field | A simple product pattern of positive arity and a matching literal product or known unboxed variable at every caller |

Under `Direct`, `Local` and `Shared`, Cranelift can select a `NativePrefix` of up
to eight physical slots after the fixed `vmctx` and stack pointer inputs.
A tuple can still travel as one word when all callers can supply it that way.
The signature and temporary roots for constructor binding follow the same slot order.
Live words, including flattened fields, remain GC roots across allocation.

Each direct group replaces one leading ambient `LetArg`.
The callee resumes at the body after those bindings.
The caller peels one syntactic `Arg` per group and emits the exact remaining stack once.
A destructor tag, continuation package, expanded capture or opaque ambient stack ends the eligible prefix.
Native `Boxed`, unselected native labels and [WebAssembly](webassembly.md) use `StackOnly`.
They keep the original body and the entire incoming stack.
Both targets resolve the label before applying its transport, so a missing label remains an error.

A raw scalar parameter needs a concrete producer of its exact type on every incoming edge.
A pattern suggests a type for selection.
The planner follows each variable to its definition and uses the literal, verified primitive result,
load or entry evidence even when an occurrence carries a stale annotation.
A recursive copy needs a concrete seed. Conflicting, missing or unproved inputs leave ordinary transport available,
including a `Word` slot for an unused parameter.

Before declaring functions,
the [native verifier](../../../../lang/cranelift/src/plan/verify.rs) checks the ordered patterns,
representations, remaining body, physical budget and every incoming argument prefix.
A mismatch yields `EmitError::ClosedLabel` in both profiles.
The [acceptance checks](../../../../CONTRIBUTING.md#verify-closed-label-arguments) cover equal-width groups,
recursive shortfalls, uncalled cases, forged plans and execution with a live stack suffix.

### Constructor Results from Callbacks

A branch operation can pass control to a thunk that returns a constructor to a waiting match.
`Local` and `Shared` can keep the tag and payload separate on this private return path.
Both emitters use [the same proof](../../../../lang/stackir/src/low/layout/returns.rs) for the whole group.
`Boxed` and `Direct` keep the ordinary result word.

The ABI classifier must quantify over the branch result computation.
Every callback must consume its declared arguments and return a constructor with unit
or variable payload to the ambient continuation.
A literal callback or its single-use binding supplies the code.
Self references and indirect targets disqualify it.
A nonrecursive label can wrap the operation if all its paths consume the same argument count
and return this way, including direct constructor exits.
Every call must supply a compatible literal continuation.

The continuation must match the result with constructor patterns.
Stack bindings before the match stay in place.
An empty rematch in a failure arm still fails there.
Any other use of the result, including a capture, rules out the change for every member of the group.
Unit-only groups keep their immediate representation.

The selector asks the policy once per eligible group and retains the accepted groups
until `CallLayout::new` has checked the four indexes.
The producer, result pattern and match indexes must contain exactly the selected occurrences,
including direct exits and empty rematches.
The direct target for each producer must agree with its group, and an unselected producer cannot have a target.
A mismatch returns a `LayoutError` before either backend emits code.
The [regression tests](../../../../lang/stackir/src/low/layout/tests/returns.rs) change one index at a time
while preserving the original groups.

`jump_abi` supplies the constructor index and payload occurrence.
Both emitters use `ConstructorIndex::encode` to obtain the tagged immediate with `RuntimeWord::index`.
The receiver saves this tag locally before binding the payload in the original result slot.
The payload remains a normal GC root.
The match dispatches on the saved tag and binds the payload directly.
Opening and installing continuations still follow the same protocol.

```text
resume(k, C(v), E ++ S) = enter(k, [index(C), v] ++ E ++ S)
```

The receiver consumes `2 + len(E)` words, leaving `S`.
A nullary exit supplies the unit word for `v`.
Neither the callback arguments nor the outer continuation require a new public ABI.

When a selected group has exactly one literal continuation package with a uniquely bound label,
`direct_return` associates every producer with that block label.
Both emitters can tail-call it directly.
The proof covers the opened code variable and its sole use as the jump target.
Opening still consumes the code word, and restoring the residual stack still supplies the saved environment
and caller suffix.
Two or more call sites keep indirect dispatch even if every caller accepts a split result.
Recursive wrappers, self references and dynamic packages supply no direct target.
The proof concerns a return edge.
A callback inside a loop may still have its own literal receiver.

## Host Control Transfers

The [builtin catalog](../../../../lang/abi/src/builtin.rs) supplies the input arity,
any spare box and the [call mode](../../../../lang/abi/src/host.rs) for both declarations and calls.
A returning operation produces one result word and resumes the continuation already on the SPS stack.
A control operation can instead select a closure. For example, parsing an integer can select a failure closure
with no arguments or a success closure with the parsed value.
The number of arguments delivered to that closure is independent of the number of inputs to the host operation.

When control returns this way,
the host writes one reusable [`HostTransfer<W>`](../../../../lang/machine/src/transfer.rs) in the current invocation.
The record uses `#[repr(C)]` and occupies 32 bytes.
`TransferField` derives the byte offsets from the record and orders the arguments.
The host clears unused slots each time it writes the record.

| Field | Byte offset | Meaning |
| --- | ---: | --- |
| `arity` | 0 | Untagged number of arguments for the selected closure, from zero to two |
| `closure` | 8 | Runtime pointer word for the closure containing its environment and code |
| `first` | 16 | First argument if present |
| `second` | 24 | Second argument if present |

The emitter checks `arity` before reading the closure or pushing any arguments.
Values above two trap.
Both targets push the active arguments in reverse order, then the closure environment, and tail-call the code.
For two arguments the callee sees `[environment, first, second] ++ S` in pop order,
with the original caller suffix `S` intact.
Stack growth must preserve the transfer until the emitter consumes it.
The next host control call may reuse the record.

[Cranelift](native-runtime.md#safepoint-roots-and-control-stack) reads the record from the VM context.
[Wasm](webassembly.md#module-and-host-abi) receives its linear-memory address.
The [execution test](../../../../cli/tests/runtime_errors.rs) combines splitting,
successful parsing and failed parsing to exercise all three arities with captured values and a waiting caller.

## Policy Selection

[`RepresentationPolicy`](../../../../lang/stackir/src/low/representation.rs) separates a preference
from the analysis that justifies it.
`LocalUnboxing::with_policy` first establishes a compatible producer/consumer shape and the required local use evidence,
then queries the policy with an `UnboxingOpportunity` (its reason and field-word count).
Accepting every opportunity cannot waive an escape, width, or calling-contract restriction,
and rejecting a closure's expansion also prevents expanding an environment transported inside that boxed closure.
Product fields retain their ordinary tagged-word representation;
[scalar regions](native-runtime.md#scalar-value-boundaries) separately coordinate raw scalar arithmetic
without changing field layouts.

| Policy | Native opportunities |
| --- | --- |
| `Boxed` | Decline local unboxing and raw scalar promotion. Keep individual primitive boundaries. |
| `Direct` | Eliminate immediate products, open syntactic closures, flatten eligible continuation environments, inline constructor tuples, and eliminate internal scalar boxes. |
| `Local` (default) | `Direct`, plus variable-bound products used only through compatible projections. |
| `Shared` (experimental) | `Local`, plus variable-bound closures used only through closure openings. |

Each policy is a Rust type, and `RepresentationStrategy` exposes the same four choices as a runtime enum.
`CommandCompiler::with_representation` and `BackendProgram::with_representation` provide per-compilation enum selection
without re-running frontend analysis or SPS lowering.
Custom Rust policies can restrict unboxing by opportunity reason or field width without modifying the collector
or either backend.

The CLI's `build --representation` applies to `exe`, `wasm-sps`, `object`, `staticlib`, and `sharedlib`;
`zir` rejects an explicit selection because SPSLow text precedes backend physical representation planning.
Both emitters select [`ScalarPlans`](../../../../lang/stackir/src/low/scalar.rs)
through `RepresentationPolicy::scalar_boxing()`.
`Boxed` selects `Keep`, which builds one plan per primitive.
`Direct`, `Local`, and `Shared` select `Eliminate`, enabling region formation.
`Direct`, `Local` and `Shared` also expand eligible saved environments on both targets.
[Wasm](webassembly.md) keeps ordinary products, closures and constructor payloads in linear memory.
On [Cranelift](native-emission.md#activation-lifetime), `Boxed` still permits local label argument peeling
and constant division rewrites.

Local representation selection remains intraprocedural.
Multi-way selection among unboxed fields, frame cells, and region-allocated products,
as well as interprocedural escape propagation, remains in [escape and unboxing](../../../proposals/escape-unboxing.md).
The [policy example](../../../../cli/examples/representations.rs)
and [benchmark driver](../../../../bench/README.md#telemetry-and-reproducibility) use the
same [cell counts](../../../../lang/stackir/src/low/unbox.rs).
Each product or closure site contributes once.
Flattening a continuation tuple or inlining a constructor payload eliminates its separate product cell.
A unit environment has no cell to eliminate.
The example combines retained products and closures in its `product_cells` column and sums their payload words.
The benchmark reports the two kinds separately using the actual plan returned by each emitter.
Wasm retains only the capture decisions when reporting savings.

The [execution fixture](../../../../lib/tests/core/representation-policies.zy) exercises
locally opened recursive closures with live captured values across collection;
see [the CLI guide](../../../../cli/README.md#representation-experiments) for reproducible commands.

## Bounded Scalar Regions and Raw Memory Kernels

With `Eliminate`, [`ScalarPlans`](../../../../lang/stackir/src/low/scalar.rs) groups bounded primitive chains
and closed load-arithmetic-store sequences for both emitters.
The expression builder limits a chain to `MAX_OPERATIONS = 32` operations.
The two region forms have different ordering obligations.

- Ordinary wide arithmetic (`Int64`, `UInt64`, `Float64`) lowers
  through [`ScalarProgram`](../../../../lang/syntax/src/scalar.rs), which inserts explicit `Decode`/`Encode` steps
  around raw operations and cancels redundant internal box pairs while retaining trapping division/remainder order.
- Closed load-arithmetic-store chains compile through [`MemoryCall`](../../../../lang/stackir/src/low/scalar/memory.rs)
  and [`ScalarKernel`](../../../../lang/syntax/src/scalar/kernel.rs), keeping intermediate bits raw
  across up to `MAX_KERNEL_LOADS = 8` unaligned loads and one unaligned store,
  stopping absorption before any trapping `Div` or `Mod` that could precede a later load.

On Cranelift, [`RawScalarPlan`](native-emission.md#activation-lifetime) can further promote `OpaqueBox`
and `Immediate` scalar definitions into raw SSA registers across local bindings, comparisons,
`AddrOffset` displacements, memory steps, and peeled local loop parameters.

[Scalar value boundaries](native-runtime.md#scalar-value-boundaries)
and [raw memory kernels](native-runtime.md#raw-memory-kernels) define the verification rules, error ordering,
and backend lowering invariants.

## Storage Evidence and Machine Calls

Source storage and compiler representation choices provide complementary evidence.
A logical `UInt8 * UInt32` can have an eight-byte natural encoding or a 64-byte aligned stored representation
while crossing ordinary Zydeco calls through the established word convention.
Local unboxing removes cells where justified without interpreting a source dictionary's padding or alignment.

| Description | Established evidence | Limit |
| --- | --- | --- |
| [Source `Representation A`](../../library/src/memory/manual-memory.md#typed-pointers-and-slices) | One layout witness shared by typed pointers and CPS operations | No selected register class or argument width |
| [Source `Plan A`](../../library/src/memory/layouts-and-aggregates.md#static-layout-plans) | Validated byte placement and inspectable field offsets | No type identity for each placement, reference map, or calling convention |
| SPSLow `VCons` | Exact flat arity and producer/consumer structure | No byte padding or scalar register classification |
| [Word entries](closure-conversion/word-contracts-and-protocols.md#word-entry-contracts) | Ordered administrative environment/result words and code/record provenance | No different component transport or complete source stack protocol |
| [Partial source protocols](closure-conversion/word-contracts-and-protocols.md#partial-source-protocols) | Known components, scoped parameters, and regular recursive codata | No nominal storage identity, explicit type-application evidence, or physical stack extent |
| [Cranelift module and liveness plans](native-emission.md) | `CaseLiveness` root maps, `RawScalarPlan` intra-case raw registers, `CallConv::Tail` entry signatures, and raw scalar regions | No layout mixing raw scalar bits with managed references across general calls |

[Stored source calls](../../library/src/memory/views-and-buffers.md#stored-call-interfaces) share a carrier
and its dictionary without changing transport.
Selecting another machine ABI requires the
[remaining call-boundary work](../../../proposals/escape-unboxing.md#remaining-machine-call-boundary)
to establish representation identity, agreement at both ends, target placement, and tracing together.
