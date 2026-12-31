# Ongoing Design Proposals

These documents contain unimplemented extensions or unresolved choices
with concrete alternatives and validation criteria.
The [references](../references/README.md) own approved, implemented semantics, invariants, and their rationale.
When a proposal is implemented, transfer its settled account there and remove the superseded sections and links.
Exploratory questions from retired proposals live in [design ideas](../ideas/README.md).

Promotion requires completed behavior within the stated scope, including the claimed rejection cases and target support.
An experimental helper or partially integrated design is insufficient; keep that work here until its scope is complete.
References can identify current limitations and link to extensions without specifying those extensions
as current behavior.

| Proposal | Remaining work | Implemented starting point |
| --- | --- | --- |
| [UTF-8 text](utf8-text.md) | Direct construction, ownership and traversal costs | [Whole-string algorithms](../references/library/src/memory/views-and-buffers.md#whole-string-operations) and [materialization](../references/library/src/memory/views-and-buffers.md#materializing-an-independent-string) |
| [Constructor-aware normalization](constructor-normalization.md) | Producer splitting for non-variable payloads and unobserved-payload dispatch elision | [Local reductions](../references/compiler/src/sps/normalization-and-demand.md#local-reductions) and [sharing](../references/compiler/src/sps/normalization-and-demand.md#sharing-and-discardability) |
| [Join-point optimization](join-point-optimization.md) | General stack abstraction, selective non-stream procedure expansion, and mutually recursive join groups | [Continuation contification and Case-of-Join](../references/compiler/src/sps/normalization-and-demand.md#continuation-contification-and-case-of-join) and the short-circuit fixtures |
| [Early embedding of monadic blocks](early-embedding.md) | Monadic calls, law-based simplification, reusable SPS templates, and generic unit exports | [Monadic blocks](../references/language/src/translations/monadic-blocks.md) and [relative monad laws](../references/library/src/effects/relative-monads.md#relative-monad-laws) |
| [Late instantiation of monadic blocks](late-instantiation.md) | Nested tag selection, dictionary instances, known-dictionary expansion, and code growth limits | [Sharing and discardability](../references/compiler/src/sps/normalization-and-demand.md#sharing-and-discardability) and the [monadic block study](../evaluations/2026-12-27-monadic-blocks/README.md) |
| [Procedure environment sharing](procedure-environments.md) | Proven same-activation native entries without repeated capture transport | [Procedure labels](../references/compiler/src/closure-conversion.md#correspondence-with-sps_l) and [native preparation](../references/compiler/src/native-emission.md) |
| [SPSLow assembly IR](spslow-assembly-ir.md) | Verified physical representation kinds, `PinnedTail` unboxed continuation returns, bounded-stack `DirectCallRet` calling conventions, and `SPSLow` abstract-machine verification | [Closure conversion](../references/compiler/src/closure-conversion.md), [word entry contracts](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md), [local representations](../references/compiler/src/representation-and-scalar-regions.md), and [native emission](../references/compiler/src/native-emission.md) |
| [Foreign interfaces](c-ffi.md) | Code pointers, pointer results/exports, callbacks, and richer ABI shapes | [C imports and exports](../references/language/src/foreign-interfaces.md) |
| [Zydeco ABI](zydeco-abi.md) | Richer unit interfaces, shared initialization, and host bindings including optional UniFFI integration | [Native units](../references/language/src/foreign-interfaces.md#native-zydeco-units) and [unit artifacts](../references/compiler/src/native-emission.md#native-unit-artifacts) |
| [Escape and representation](escape-unboxing.md) | Interprocedural escape constraints, host-callback contification, frame cells, allocation reuse, and layout-directed calls | [Local policies](../references/compiler/src/representation-and-scalar-regions.md#policy-selection), [raw scalar promotion](../references/compiler/src/native-emission.md#activation-lifetime), and [source stored calls](../references/library/src/memory/views-and-buffers.md#stored-call-interfaces) |
| [Coverage](exhaustiveness.md) | Usefulness, refutable conjunctions/projections, and dependent copattern matrices | [Coverage checking](../references/compiler/src/elaboration-and-validation.md#coverage) |
| [Native environments](native-frames.md) | Retained and heap activation frame alternatives, reclamation, and detached control | [Retained activation lifetime](../references/compiler/src/native-emission.md#activation-lifetime) and [safepoint roots](../references/compiler/src/native-runtime.md#safepoint-roots-and-control-stack) |
| [Reachability regions](reachability-regions.typ) | Proposed support typing, region operations, and retirement obligations | [Current local representation](../references/compiler/src/representation-and-scalar-regions.md) |
| [Traversals](traversals.md) | Resumable classifier environments and surface rebuilding, owned semantic facts, remaining execution adapters, diagnostic recovery, performance validation, synthesized results, and independent pruning | [Traversal selection and composition](../references/compiler/src/compiler-data.md#choosing-and-composing-traversals), [resumable execution](../references/compiler/src/compiler-data.md#resumable-folder-execution), and [diagnostic collection](../references/compiler/src/tooling.md#diagnostic-collection) |
| [WebAssembly](wasm-backends.md) | Default-target selection, reclamation, optional features, and host ABI evolution | [The current backend](../references/compiler/src/webassembly.md) |
| [Compiling memory abstractions](memory-compilation.md) | Storage/codec interfaces, explicit allocators, worked layouts, typed memory IR, CPS/component lowering, and cost verification | [Static erasure](../references/language/src/static-elimination.md) and [local representation](../references/compiler/src/representation-and-scalar-regions.md#policy-selection) |

Historical measurements retained by proposals are evidence for their open comparisons, with their original limits.
Their presence does not establish current performance or select a new default.

## Short-circuit status

Case-of-Join arm factoring
in [`Contifier`](../references/compiler/src/sps/normalization-and-demand.md#continuation-contification-and-case-of-join)
and constructor payload alias recovery
in [normalization](../references/compiler/src/sps/normalization-and-demand.md#local-reductions) now lower the
original short-circuit source to one shared direct false target under both `Duplicating`
and `BranchJoin` (verified in [`short_circuit.rs`](../../lang/tests/tests/suite/short_circuit.rs)).
[Procedure environment sharing](procedure-environments.md) remains an independent cost improvement
for captured values at crossing procedure calls.
