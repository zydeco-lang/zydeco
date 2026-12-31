# SPSLow as a structured managed assembly IR

## Motivation and architectural boundary

The [December 23 CBV-ANF versus CBPV-SPS evaluation](../evaluations/2026-12-23-cbv-anf-vs-cbpv-sps/README.md)
exposes a sharp split between compile-time optimization in Stack-Passing Style (`SPS`)
and run-time execution of first-order `SPSLow` (`zir`).
When `SPS` eliminates abstractions statically—across higher-order branches (`if_fn_app_capture`,
`wide_dispatch_5`), pull iterators (`pull_iter`), layered relative monads (`state_exn`),
and cross-paradigm `@[cbv]`/`@[cbn]` boundaries (`cbn_thunk_elim`, `cbn_stream_fusion`)—Zydeco removes `24–722 MB`
of heap allocations down to `0 B` and cuts user CPU time by `1.34×–13.23×` against Pipeline A (`zydeco-cbv-anf`),
and by `14.55×–28.62×` against `cbpv-br-none`.
When continuations or returns survive to run time, however, executing every block uniformly
over software `sps_storage` frames and boxed result words costs `1.22×` wall time (`1.29×` user CPU) on `fib(34)`,
`1.72×` wall time on `stage_dispatch_k` at `k = 5`, and `50.3 MB` (`2,097,151 × 24 B`)
of `Ret Int64` return boxing on `tree_sum_i64(20)`.

That run-time gap reflects where the current `SPSLow` contract stops. As recorded in
[closure conversion](../references/compiler/src/closure-conversion.md#correspondence-with-sps_l) and
[word entry contracts](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md#word-entry-contracts),
`SPSLow` keeps every entry parameter and returned result as one uniform tagged `Word`, emits no `SPSLow`-to-`SPSLow`
optimization passes, and lowers every non-local transfer through a single `CallConv::Tail` signature
`(vmctx, sps_sp) -> ()`. Physical representation and ABI choices therefore scatter across five separate side-tables and
backend-private passes: [`LocalUnboxing`](../../lang/stackir/src/low/unbox.rs),
[`CallLayout`](../../lang/stackir/src/low/layout.rs), `ConstructorReturns`
([`returns.rs`](../../lang/stackir/src/low/layout/returns.rs)), [`ScalarPlans`](../../lang/stackir/src/low/scalar.rs),
and Cranelift-only [`RawScalarPlan`](../../lang/cranelift/src/raw_scalars.rs) plus `ClosedLabelAbi`
([`plan.rs`](../../lang/cranelift/src/plan.rs)).

Separating the compiler's two stack IRs by role turns that scattered machinery into one coherent architecture.
**`SPS` is the algebraic control IR**: it keeps lexical scoping, polarity (`Value`, `Stack`, `Computation`),
local β/η equations, polarity-dual join eliminations, coinductive specialization, and contification.
**`SPSLow` (`zir`) is the structured managed assembly IR**—in the lineage of C--
and Stack-Based Typed Assembly Language (STAL)—which holds closed `Block`s,
`LetLabel` jumps, existential `ClosurePackage` and `ContinuationPackage` records,
explicit physical representation kinds, and explicit calling/return conventions.
Because `SPSLow` retains structured intra-block control (`CoprodMatch`, `CoCase`, scoped `LetLabel`),
both Cranelift SSA and structured WebAssembly consume the same verified assembly representation without CFG relooping,
while gaining a principled home for low-level representation and ABI passes.

## Four axes of compiler decisions in syntax

The neighboring *Stack-Passing Style* paper advances one unifying principle:
a functional compiler IR exists to spell out choices about sharing, binding, and control in syntax so
that optimizations become local, composable, and mechanically checkable rewrites.
Elevating `SPSLow` to a structured managed assembly IR extends that same principle
from algebraic optimization all the way to representation and calling-convention selection,
organizing the pipeline along four orthogonal axes.

```mermaid
flowchart LR
    Core["CoreProgram (typed CBPV)"] --> SPS["SPS: Algebraic Control IR (Axes 1-2)"]
    SPS --> Low["SPSLow: Structured Managed Assembly IR (Axes 3-4)"]
    Low --> CLIF["Cranelift (x86_64 / aarch64)"]
    Low --> Wasm["WebAssembly (structured stack VM)"]
```

| Axis | IR owner | Syntactic compiler decision | Governing law and verifier |
| --- | --- | --- | --- |
| 1. Stack sharing | `SPS` | Stack-let placement (`full`, `br`, `dup`, and partial prefix peeling across splits) | `β_•` and `FragmentValidator` |
| 2. Code escape and scope | `SPS` → `SPSLow` | Inlining (`β_c`, `β_proc`), linear stack joins (`let • = S`), frame-local labels (`LabelKind::Local`, `Δ ⇒ Label(B)`), closed labels (`LabelKind::Closed`, `· ⇒ Label(B)`), and existential packages (`ClosurePackage`, `ContinuationPackage`) | Procedure localization laws and `SpsLowValidator` |
| 3. Physical representation kind | `SPSLow` | Storage layout and GC-tracing class (`SlotKind` and `ValueRep`) plus explicit boxing/tagging coercions | Representation-kind agreement and GC root-map purity |
| 4. Physical calling and return convention | `SPSLow` | Transfer discipline across block and label boundaries (`LocalJump`, `TailSps`, `PinnedTail`, `DirectCallRet`, `ExternC` / `HostControl`) | Generalized package laws (`≡^rep_c`, `≡^rep_k`) and Bounded Stack Discipline |

Framing calling conventions as Axis 4 alongside stack-let placement (Axis 1)
and procedure localization (Axis 2) directly answers the central objection against stack-passing compilation:
whether making the stack explicit in the IR forces software-stack overhead onto ordinary calls at run time.
It does not. `SPS` uses explicit linear stacks at compile time to fuse calls,
observations, and effect towers algebraically, while `SPSLow` selects hardware `DirectCallRet`
and raw machine registers for statically bounded calls, reserving `TailSps` and `PinnedTail` for transfers
that genuinely need unbounded stack extent, polymorphic protocols, or tail trampolining.

## Physical representation kinds in SPSLow

Current [`EntryParameters`](../../lang/stackir/src/low/entry.rs) describe administrative roles (`Environment`,
`Result`) without distinguishing traced references from raw machine bits. Both emitters now consume
[physical block entries](../references/compiler/src/representation-and-scalar-regions.md#physical-block-entries).
`RawScalarPlan` and `ClosedLabelAbi` still live inside `zydeco-cranelift`.
The logical [entry validator](../../lang/stackir/src/low/contracts.rs) has no representation policy,
and verification of all GC-scanned storage remains open.

Inspired by Call-by-Unboxed-Value kinds and STAL register/slot typing,
`SPSLow` should attach an explicit representation kind to every entry parameter,
label parameter, return contract, and value-binding boundary.
Following the repository's naming convention—`Kind` for an intrinsic discriminant and `Role`
for a consumer role—the representation vocabulary consists of two algebraic domain types:

```rust
/// Intrinsic storage and GC-tracing class of one physical register or stack slot.
pub enum SlotKind {
    /// 64-bit tagged RuntimeWord (odd immediate, even managed heap pointer); traced by GC.
    GcWord,
    /// Untraced machine scalar (I64 for 8..=64-bit ints, F32, F64); excluded from GC roots.
    RawScalar(ScalarType),
    /// Untraced code pointer (native) or private function-table index (Wasm).
    CodePtr(EntrySigId),
    /// Untraced constructor or destructor discriminant index.
    TagIndex,
}

/// Physical layout transported by a binding, parameter, or return protocol.
pub enum ValueRep {
    /// One register or stack slot.
    Single(SlotKind),
    /// Zero slots for Triv `()`, or flattened multi-slot fields for tuples and split closures.
    Tuple(Box<[ValueRep]>),
    /// Unallocated constructor transport generalizing ConstructorReturns (including raw payloads).
    SplitCtor {
        tag: SlotKind,
        payload: Box<ValueRep>,
    },
}
```

Each `ValueRep` subsumes an existing ad-hoc representation table without changing logical source types:

- Zero-slot `Tuple([])` and multi-slot `Tuple([...])` subsume `CaptureLayouts`
  ([`layout.rs`](../../lang/stackir/src/low/layout.rs)) for flattened continuation environments,
  `LocalUnboxing` ([`unbox.rs`](../../lang/stackir/src/low/unbox.rs)) for local tuples and split `(env, code)` closures,
  and `ClosedParamAbi::FlattenedTuple` ([`plan.rs`](../../lang/cranelift/src/plan.rs)).
- `SplitCtor { tag, payload }` generalizes `ConstructorReturns`
  ([`returns.rs`](../../lang/stackir/src/low/layout/returns.rs))
  so constructor returns can carry either a traced `GcWord` payload or an unboxed `RawScalar` payload (for example,
  `+Ok(n : Int64)`) with zero heap allocation.
- `Single(SlotKind::CodePtr(sig))` makes closure and continuation code pointers distinct from managed heap words,
  matching `EntrySigId` at every indirect jump site.

Where a `RawScalar` crosses into a polymorphic, heap-stored, or `GcWord` boundary
(or back), `SPSLow` inserts explicit representation-coercion nodes: `BoxScalar`,
`UnboxScalar`, `TagImmediate`, and `UntagImmediate`.
Making those coercions explicit turns GC root collection into a trivial syntactic check:
[`CaseLiveness`](../../lang/cranelift/src/liveness.rs) spills only live definitions
whose slot kind is `SlotKind::GcWord`, while `RawScalar`, `CodePtr`, and `TagIndex` map 1-to-1
onto Cranelift SSA types (`I64`, `F32`, `F64`) and WebAssembly `ValType`s (`i64`, `f32`, `f64`).

## Calling and return conventions as SPSLow decisions

At the source and CBPV level,
[`Ret` and stack extent](../references/language/src/computations-and-control.md#ret-and-stack-extent) establishes
a strict rule: `Ret A` types an installed continuation, not a fixed physical stack frame.
A computation can push a runtime-dependent, unbounded number of arguments before transferring control,
so `Ret A` alone never authorizes a hardware call/return frame.
In `SPSLow`, however, every `Block` is closed over free variables and every stack push and pop is explicit.
That closed visibility makes `SPSLow` the exact boundary where an analysis can prove bounded stack behavior
and assign a concrete `TransferConv` to each `Block`, `LetLabel`, and transfer site:

| Convention | Signature shape | Physical mechanism | When selected |
| --- | --- | --- | --- |
| `LocalJump { params: Box<[ValueRep]> }` | Intra-block CFG jump over ambient `sps_sp` | Cranelift block parameters / Wasm structured branch; peeled per-arm `CoCase` params | `LabelKind::Local` targets within their binding block |
| `TailSps` | `(vmctx, sps_sp) -> !` | All arguments, tags, and continuations on `sps_storage`; `return_call` / `return_call_indirect` | Universal baseline for unknown/escaping closures, dynamic-extent stacks, and `word-initializer-v1` units |
| `PinnedTail { reg_params: Box<[ValueRep]> }` | `(vmctx, sps_sp, reg_params...) -> !` | Agreed prefix passed in registers; opaque residual stack remains on `sps_storage` | `LabelKind::Closed` entries (generalizing `ClosedLabelAbi`) and known `Continuation` blocks receiving unboxed results or split constructors |
| `DirectCallRet { params: Box<[ValueRep]>, ret: ValueRep }` | `(vmctx, params...) -> ret` | Native CPU `call`/`return_` (with `return_call` on tail exits) in Cranelift; direct `call`/`return` in Wasm | Closed blocks/labels statically proven to obey Bounded Stack Discipline (BSD) |
| `ExternC` / `HostControl` | Platform C ABI or `HostTransfer` record | Typed `SPSLow` adapter blocks marshaling raw scalars, root slots, and control transfers | C imports/exports and multi-arity host control operations |

`PinnedTail` directly fixes the `50.3 MB` residual in `tree_sum_i64(20)` even before changing control transfer.
Today, `ClosedLabelAbi` promotes the incoming `seed : Int64` argument to a raw register,
yet every `Ret Int64` continuation still receives a boxed `GcWord`, costing `24 B`
on each of the `2^21 - 1 = 2,097,151` calls.
Promoting a known `Continuation` block's `result` entry parameter to `RawScalar(Int64)`
under `PinnedTail` (alongside any flattened `environment` slots) removes all `50,331,624 B` of return boxing
while keeping tail-jump control intact.

`DirectCallRet` goes one step further and fixes the `1.22×` wall-time (`1.29×` user CPU) gap on `fib(34)`
by allocating statically matched `Ret` call/return pairs onto the hardware call/return stack.
A block or closed label `f` with declared entry `(params, ret)` is legal under **Bounded Stack Discipline (BSD)**
when four inductive conditions hold simultaneously:

1. **Exact prefix consumption.** Every path from `f`'s entry peels exactly `params` from the incoming stack,
   leaving the caller's ambient continuation stack `•_0` intact.
2. **Non-escape of `•_0`.** The caller's handle `•_0` is never stored in a value,
   passed inside an escaping `ClosurePackage` or `ContinuationPackage`, or forwarded to a `TailSps`
   or `PinnedTail` jump that could read or push an unbounded depth beneath `•_0`.
3. **Balanced internal transfers.** Every non-tail transfer inside `f` targets a `DirectCallRet` callee
   or a synchronous returning `ExternCall`, leaving `sps_sp` restored to its pre-call position
   before `f` reaches its own exit.
4. **Canonical exits.** Every leaf exit of `f` either returns a value of representation `ret` directly
   to `•_0` (`OpenContinuation` on `•_0` followed by `Jump` to its opened code),
   tail-calls another `DirectCallRet` entry with matching `ret` over `•_0`,
   jumps to an in-block `LocalJump` satisfying BSD, or traps/aborts.

Under BSD, a caller invoking a `DirectCallRet` target executes a **caller-side GC shadow-root protocol**:
before issuing `call`, it spills only live `SlotKind::GcWord` variables to `[sps_base..sps_sp)` (skipping `RawScalar`,
`CodePtr`, and `TagIndex` values), omits both `sps_sp` updates and `ensure_sps_space` checks completely
when zero `GcWord`s are live across the call, executes the native `call`, reloads any spilled `GcWord`s afterward,
and continues with the caller's continuation body inline.
On `fib(34)`, zero `GcWord`s remain live across either recursive call,
so `DirectCallRet` emits zero `ContinuationPackage` allocations, zero `sps_storage` reads or writes,
and native CPU return-address-stack prediction matching `zydeco-cbv-anf`.

Dynamic higher-order dispatch (`stage_dispatch_k`) reveals a fifth design point worth measuring separately.
When a branch chooses between a known lambda and an unknown closure parameter `dyn_a`,
the unknown arm still forces a generic `TailSps` call through a local continuation wrapper over `sps_storage`.
Two `SPSLow` options address that overhead without altering `SPS`:
allowing protocol-homogeneous `PinnedTail` continuations to avoid re-wrapping residual frames across known stages,
or emitting optional dual-entry `ClosurePackage` records `(env, tail_code, fast_code)` for closures
whose protocol statically satisfies BSD.

## Soundness laws, verification, and paired rejection invariants

In `SPS_l`, closure conversion rests on existential package laws (`≡^rep_c` and `≡^rep_k`) relating packages
that hide different environment types behind a uniform interface.
Generalizing `SPSLow` with `ValueRep` and `TransferConv` extends those same package laws
to hide both concrete environment representations and concrete entry conventions behind `EntrySigId`,
while keeping `SpsLowProgram::validate` (`low/check.rs`, `low/contracts.rs`,
`low/protocols.rs`) as the executable checker across every `SPSLow`-to-`SPSLow` pass.

Three mechanical invariants turn representation and calling-convention selection from trusted backend logic
into verified IR transitions:

1. **Representation-kind agreement.** Every `Jump`, `JumpLabel`, `ClosurePackage`, `ContinuationPackage`,
   and coercion boundary must agree exactly on `ValueRep` and `EntrySigId`.
   No implicit bitcast bridges `RawScalar(Int64)` and `GcWord`.
2. **GC root-map purity.** Only `SlotKind::GcWord` values may enter scanned heap fields
   or the traced `[sps_base..sps_sp)` shadow-root range, and every `GcWord` live across an allocation
   or `DirectCallRet` call must appear in the active root range.
3. **Bounded Stack Discipline.** Any `Block`
   or `LetLabel` annotated `DirectCallRet` must satisfy all four BSD conditions statically;
   rejecting any violation forces the entry back to `TailSps` or fails validation explicitly
   if a pass asserts `DirectCallRet` directly.

| Accepted behavior | Rejected counterpart or failure invariant |
| --- | --- |
| `PinnedTail` caller and callee agree on `RawScalar(Int64)` parameter and continuation result | Mismatched `ValueRep` (`RawScalar(Int64)` vs `GcWord`) fails `EntryValidator` before emission |
| `BoxScalar` / `UnboxScalar` explicitly cross between `RawScalar` and polymorphic `GcWord` slots | Passing `RawScalar`, `CodePtr`, or `TagIndex` directly into a scanned slot or root range is rejected |
| `PinnedTail` continuation returns raw `Int64` in `tree_sum_i64(20)` with `0 B` allocation | Unknown or multi-protocol continuations remain `GcWord` under `TailSps` without changing ABI |
| `DirectCallRet` compiles `fib(34)` and `tree_sum_i64(20)` with native `call`/`return_` and `0` `sps_storage` ops | Any `DirectCallRet` candidate capturing `•_0` or forwarding `•_0` to `TailSps` is rejected by BSD validation |
| `nested-return.zy` and dynamic-depth stack pushers (`stack_protocols.rs`) stay on `TailSps` and print exact results | Marking `nested-return.zy`'s inner return as `DirectCallRet` fails exit condition (4) |
| Live `GcWord` bindings across a `DirectCallRet` call survive forced Cheney GC relocation | Omitting a live `GcWord` across a collecting `DirectCallRet` callee fails root-map verification |
| Separately compiled `word-initializer-v1` units and unknown closures keep `TailSps` interoperability | Cross-unit jumps with mismatched `TransferConv` or `EntrySigId` fail validation |
| Verified `SPSLow` executes identically across the `SPSLow` oracle, Cranelift, and WebAssembly | Any divergence in observable output, first failure, or root-slot kind flags a pass or emitter bug |

## Relationship to existing proposals and references

Keeping one canonical home per rule prevents duplication across Zydeco's compiler design documents:

- **Implemented references (unchanged until implemented):**
  [closure conversion](../references/compiler/src/closure-conversion.md) owns `SPS` → `SPSLow` lowering;
  [word entry contracts and partial source protocols](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md)
  owns current `EntryParameters` and `ProtocolGraph` validation;
  [local representations](../references/compiler/src/representation-and-scalar-regions.md) owns `CallLayout`,
  `LocalUnboxing`, and `ScalarPlans`; [native emission](../references/compiler/src/native-emission.md) and
  [native runtime](../references/compiler/src/native-runtime.md) own Cranelift lowering and GC execution.
- **Sibling proposals:** [escape and unboxing](escape-unboxing.md) owns constraint-based escape analysis,
  frame-resident products, and allocation-reuse credits (`persistent-map-churn`, `avl-map`);
  [native environment alternatives](native-frames.md) owns retained/heap activation frame storage and detached control;
  [procedure environment sharing](procedure-environments.md) owns eliminating capture pushes
  for same-activation second-class procedures;
  [reachability regions](reachability-regions.typ) owns the proposed support typing and region retirement rules
  that can eventually reinforce `DirectCallRet` and frame-cell lifetimes.
- **Research ideas:** [CBPV as a universal FFI](../ideas/cbpv-universal-ffi.md) aligns directly
  with modeling `ExternC` and `HostControl` adapters as typed `SPSLow` blocks;
  [backend boundaries](../ideas/backend-boundaries.md) owns the criterion
  for sharing `SPSLow` evidence whenever Cranelift and WebAssembly must agree.

## Staged implementation milestones and paper integration (M6–M9)

Continuing the numbering in the [CBPV IR mission log](../logs/cbpv-ir-mission-2026-12-23.md),
implementation proceeds in four self-contained milestones:

- **M6 — Verified `SlotKind`, `ValueRep`, and `EntryAbi` in `zydeco-stackir::low`.** Promote `ClosedLabelAbi`,
  `CaptureLayouts`, and `ConstructorReturns` into explicit `SPSLow` entry contracts with explicit scalar coercions,
  `EntryValidator` kind/root-purity checks, paired rejection tests, and `zir` pretty-printing. Keep `TailSps` behavior
  intact for `Boxed` and WebAssembly compatibility while sharing the single verified layout across both emitters.
  `CallLayout::new` now verifies
  [saved continuation environments](../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout)
  (M6.1) and
  [constructor return indexes](../references/compiler/src/representation-and-scalar-regions.md#constructor-results-from-callbacks)
  (M6.2). Constructor payloads still travel as ordinary words. Cranelift also verifies
  [closed-label arguments](../references/compiler/src/representation-and-scalar-regions.md#closed-label-arguments)
  against every incoming jump before declaring functions (M6.3). WebAssembly keeps the explicit stack. The shared
  `EntryAbi` and `JumpAbi` now order block data words, including split constructor tags, and `SlotKind` distinguishes
  these words from native direct scalars (M6.4). Shared `ValueRep` groups now preserve logical arguments across the
  native direct prefix and stack-only closed-label transports (M6.5). SPSLow now checks arithmetic operand protocols,
  and both emitters derive [scalar conversions](../references/compiler/src/native-runtime.md#scalar-value-boundaries)
  from verified regions (M6.6). SPSLow follows
  [scalar requirements through labels](../references/compiler/src/representation-and-scalar-regions.md#scalar-agreement-through-labels),
  and Cranelift checks [raw definitions](../references/compiler/src/native-emission.md#activation-lifetime) before SSA
  binding and root filtering (M6.7). SPSLow now separates label and value identities and checks known code uses,
  environment shapes and
  [continuation positions](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md#partial-source-protocols)
  (M6.8). Native tests check
  [root publication and reloads](../references/compiler/src/native-runtime.md#managed-allocation) during allocation and
  constructor payload reification. General root-map verification remains open.
- **M7 — `PinnedTail` unboxed continuation returns.** Allow known `Continuation` blocks and their callers
  to agree on `RawScalar`, `Tuple`, and `SplitCtor` result representations in `SPSLow`.
  Verify `tree_sum_i64(20)` drops from `50.3 MB` (`191` collections) to `0 B` allocation (`0` collections),
  while unknown or polymorphic continuations retain `GcWord` under `TailSps`.
- **M8 — `DirectCallRet` Bounded Stack Discipline pass, verifier, and emission.** Implement the BSD inference pass
  over `SPSLow`, enforce all four BSD conditions in `SpsLowValidator`, and emit native `call`/`return_`
  (with `GcWord`-only shadow-stack root spills) in Cranelift and direct `call`/`return` in WebAssembly.
  Re-run [`compare_pipelines.rs`](../../lang/cbv-anf/examples/compare_pipelines.rs)
  to measure `fib(34)` and `tree_sum_i64(20)` against `zydeco-cbv-anf`,
  and verify [`nested-return.zy`](../../lib/tests/core/nested-return.zy)
  and [`stack_protocols.rs`](../../lang/tests/tests/suite/stack_protocols.rs) remain conservatively on `TailSps`.
- **M9 — `SPSLow` abstract-machine invariants, dynamic-dispatch tuning, and paper synthesis.** Verify `SlotKind`
  and GC root invariants at every step
  of the [stack machine](../references/compiler/src/reference-interpreter.md#stack-programs),
  which already evaluates `SPSLow` as an oracle
  in [`m5_differential_cbpv.rs`](../../lang/tests/tests/m5_differential_cbpv.rs);
  evaluate `PinnedTail` continuation wrappers and dual-entry closures on `stage_dispatch_k`;
  and fold the four-axis decision framework plus reproducible M3 and M6–M8 measurements
  into the *Stack-Passing Style* paper.
