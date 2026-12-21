# Binding Headers in Call-by-Value Blocks

**Proposal.** Preserve the origin of recursive and computation bindings during desugaring. The
[CBV binder rules](../references/language/src/translations/call-by-value-and-call-by-name.md#binders-telescopes-and-bidirectional-analysis)
and [pattern judgment](../references/compiler/src/checking-and-inference.md#pattern-judgments-in-call-by-value-blocks)
describe the implemented first two stages. The remaining step concerns how the checker obtains a header.

## Preserving Binding Headers During Desugaring

The resolver already knows which binders belong to a header and when a new block begins.
Preserving these decisions lets the checker refer to the original header through lifting and thunk insertion.
Keep [resolution and block ownership](../references/compiler/src/parsing-and-resolution.md#name-resolution) independent
of types, pattern totality and argument grouping by type.

### Keep the Origin of Recursive Bindings

[Binding lowering](../../lang/surface/src/scoped/resolver/bindings.rs) has the binding flavor, body and classifier
before it inserts the thunk and its type. Today `cbv_fix_header` looks for `Ann`, `Thunk`, `Fix`, `Abs`, `App(Thk, …)`
and `Pi` to recognize a header. The rule loses the distinction between `let fix` and the documented
[explicit `let !` spelling](../references/language/src/translations/call-by-value-and-call-by-name.md#data-codata-and-recursion).

Record a sparse entry in `ScopedArena` for each recursive or computation binding as `lower_binding` constructs it.
Key it by the scoped `TermId` of the final annotated right side.
Both local and lifted bindings retain this ID.
Capture the two handles immediately before wrapping and register them once the final bindee ID exists.

```text
BindingHeader {
    flavor: Recursive | Computation,
    body: TermId,          // before the generated Thunk
    classifier: TermId,    // before the generated Thk application
}
```

The handles reference existing scoped nodes.
Core consumers continue reading the same expanded terms.
Keep the index with the scoped unit through arena assembly and remap its keys and handles together whenever IDs change.
It adds no traversal edges or new definitions.
The [source digest](../../lang/session/src/source/digest.rs) already includes the written flavor.
Test edits to the flavor separately from edits to whitespace.

For `let fix f (x : A) : B = M in N`, `body` points to `Fix(g, Abs([p], M))` and `classifier` to `Pi([q], B)`.
The outer `f` comes from the enclosing binding.
Here `g` denotes the recursive occurrence of the binder spelled `f`.
It has a different `DefId` from the outer `f`.
`p` and `q` have the same textual origin but independent scoped IDs and environments.
The checker reads the header after handling sealed definitions.
Form the signature under `q`, introduce `g` at that signature, check `p` and the body
against it, then bind `f` only in the continuation.
Retain the body and signature groups as written, including the difference between consecutive and nested functions.

Keep `let ! f : Int -> Int = fix g => fn x => x in f 1` as an explicit supported spelling.
For both flavors require a fixed abstraction and a function signature,
whether supplied by header syntax or written separately.
Compare every parameter sort and domain, arity and codomain in order.
A missing classifier gets a source diagnostic.
Preserve the other CBV rejections for unsupported computation bindings.
A plain binding with an authored thunk has no such entry.
Remove the old wrapper recognizer when switching callers.
Keep the scoped nodes for ordinary `let`, `param`, `that`, sealed groups and residuals unchanged.

A flavor tag alone would still leave the checker dependent on the exact encoding of `Thk`.
The two handles expose the signature and body before that encoding,
while the shared scoped tree continues to own blocks, names and dependency edges.
A future direct lowering can consume the same checked patterns.

## Implementation and Acceptance

1. **Implemented.** Preserve the CBV binding boundary and totality even on previously resolved patterns.
2. **Implemented.** Use one position-directed CBV entry and a per-judgment interpretation of annotations.
   Keep the [source facts and witness tests](../../lang/statics/tests/cbv.rs)
   and [language tests](../../lang/tests/tests/suite/cbv.rs) passing when changing the header representation.
3. Introduce the header index with its consumer and remove `cbv_fix_header` in the same change.
   Test local and lifted recursion, separate source spellings, a mismatched later parameter and a non-header thunk.
   Compare the checked signature, parameter groups and execution of accepted programs with the baseline.

Use the [resolver tests](../../lang/surface/src/scoped/resolver/tests.rs) for identities and permissions.
The signature and body copies must keep separate scoped origins, facts and permissions.
Editing a later domain must invalidate the affected judgment.

Once implemented and approved, move the header contract
to [resolution](../references/compiler/src/parsing-and-resolution.md#name-resolution)
and retire this proposal and its index entry.
