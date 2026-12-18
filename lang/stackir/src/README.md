# Stack IR (ZIR)

This crate implements the Zydeco Intermediate Representation (ZIR), a stack-passing IR that makes control flow
and continuations explicit while preserving a close mapping to Zydeco terms.

## Role in the pipeline

```markdown
textual -> bitter -> scoped -> tyck -> ir -> stack
```

The stack IR is lowered by `RootLowerer` from one borrowed `zydeco_ir::CoreProgram`
and an optional `zydeco_ir::BuiltinPackagePlan`.
High-level lowering is indexed by the consuming stack and constructs the fragment of its scheme directly:
under branch-join, stack lets occur exactly around value-coproduct matches and scalar comparisons;
under duplicating, no stack let occurs and every arm consumes its own copy of the stack; under full,
a stack let names every pushed frame and every consumer receives the ambient stack.
Normalization combines local β/η-reductions with field-sensitive demand analysis,
resolving known calls and pruning unused bindings and package fields before allocation.
Localization then turns closures that are only called into second-class procedures,
which closure conversion lowers to labels that calls reach by direct jumps.
Known arithmetic calls become typed primitive values with direct result bindings,
and numeric comparisons have intrinsic branching bodies.
Closure conversion then consumes that lexical tree and produces a distinct `SpsLowProgram` with blocks,
jumps, and explicit closure and continuation packages.
Both representations have one computation root rather than a top-level declaration collection.

## Key components

- `syntax` declares the values, stacks, and computations that both phases share, generic over a `Phase`
  that supplies its node identifiers and its own forms as extension enums; `arena` holds the administrative arena,
  the node builders, and the node-storage and definition-name lookup traits that both phases share.
- `traverse`, `variables`, and `fmt` implement structural traversal, variable summaries,
  and printing once over the shared forms and reach a phase's own forms through its hooks.
- `scheme` defines where stack-passing compilation names the current stack and the placement rule
  of each scheme's fragment, which `high::check` and `low::check` both apply;
  it also classifies each computation's stack use for both phases.
- `high::syntax` and `high::arena` define lexical SPS;
  `high::lower` (`RootLowerer`) constructs a validated `FragmentProgram` directly
  from `&zydeco_ir::CoreProgram` (plus an optional `BuiltinPackagePlan`).
- `high::copy` deep-copies a stack so that every arm of a duplicating branch owns its consumer.
- `high::traverse`, `high::variables`, and `high::fmt` instantiate the shared traversal,
  summaries, and printer for lexical SPS; `high::check` validates closed roots, lexical ownership,
  and placement in the scheme's fragment.
- `high::normalize` rebuilds SPS using local reductions and the consumer demands defined by `high::demand`.
- `high::localize` turns a let-bound closure whose every use is a call outside closures into a procedure.
- `low::syntax` and `low::arena` define first-order SPS with typed package forms; `low::traverse`,
  `low::variables`, and `low::fmt` instantiate the shared analyses and printer for it.
- `low::entry` defines the explicit environment/result word roles consumed by block entries and supplied by jumps.
- `protocol` re-exports `zydeco_ir::protocol` (partial source value/stack protocols extracted
  in `zydeco-statics` and stored on `CoreProgram`).
  A shared graph retains recursive codata observations and owns their canonical tag numbering.
  High rebuilding preserves retained evidence; closure conversion records it at low entries.
  `low::protocols` checks known call components against those partial source protocols,
  keeping continuation stack extent opaque.
- `low::convert` performs fresh structural closure conversion, placing each procedure's label
  as local to its block or closed; `low::check` validates lexical ownership,
  the scheme's stack placement, label scope, and closure of blocks and the root.
  `low::contracts` checks code provenance and package agreement against the word entry roles.
- `SpsLowPipeline` composes lowering, SPS passes, and closure conversion into first-order SPSLow.

SPS and SPSLow implement the stack-passing-style paper's SPS and `SPS_l`.
