# Pattern Checking and Binding Headers in Call-by-Value Blocks

**Proposal.** Keep one pattern judgment for the core and `@[cbv]`.
Give the CBV front end one entry for deciding what a source position permits and interpreting its annotations.
Preserve the information that decision needs when resolving a binding header.
The [CBV reference](../references/language/src/translations/call-by-value-and-call-by-name.md)
describes the implemented language.
This proposal changes two observable behaviors and the source locations recorded by checking.

Consider what happens when a programmer adds `: _` to one component of a parameter.

```zydeco
@[cbv] (
  let VType = @(intrinsic(vtype)) that
  let Int : VType = @(intrinsic(int)) that
  let Unit : VType = @(intrinsic(unit)) that
  ((fn ((x : _), y) => x) : (Int * Int) -> Int) (7, 8)
)
```

Writing `(x, y)` works today. Writing `((x : _), y)` fails at `_` even though the first component is known.
The [value parameter rule](../../lang/statics/src/check/term/cbv/values.rs) strips an outer annotation,
while [nested annotations](../../lang/statics/src/check/term/cbv/mod.rs) go through source type translation.
Under this proposal both versions return `7`.
A concrete `Unit` in place of `_` still conflicts with `Int`.

The second change concerns a program accepted today.

```zydeco
@[partial] @[cbv] (
  let +T() = (+F() : data | +T : @(intrinsic(unit)) | +F : @(intrinsic(unit)) end) in 0
)
```

The outer annotation currently reaches the first binding, so execution can fail with `pattern match failed`.
Putting `@[partial]` directly on that binding inside the block is already rejected.
The proposed resolver stops permission at the CBV boundary, and the checker requires total CBV bindings.
An explicit exhaustive `match` can handle both constructors.

## One Entry for a Source Pattern

The enclosing construct knows where the pattern occurs and may know its classifier.
The core knows how the expected classifier decomposes.
For example, the same pair syntax binds two values at a product and opens a witness and a payload at an existential.
Let the core make that choice at every depth.

```text
check_cbv_pattern(scope, source: PatId, position, expectation) -> Result<CheckedPattern>

expectation = synthesize | check(AnnId)
position    = binding | parameter | arm | signature domain | recursive name
            | type abstraction | package binder | kind domain | declaration name
```

The signature is schematic. Use a position enum and the existing `Switch<AnnId>`.
Derive the shape and totality rules from the position.
Callers cannot request a refutable parameter or supply an independent permission bit.
`source` is the complete scoped pattern, including its outer `Ann`.
In analysis the caller supplies a translated classifier from inside the block.
An enclosing core expectation still stops at `@[cbv]`.

For a function parameter the entry also decides its sort.
Pass the domain of the next expected arrow or quantifier if available.
A concrete kind annotation identifies a type parameter, and a concrete value type identifies a value parameter.
With neither, an expected quantifier selects a type parameter and an arrow selects a value parameter.
In synthesis, a value pattern must determine its own type.
A disagreement is an error at this parameter. Never retry the other sort after binding names.
The caller consumes one parameter from the group and handles the remaining telescope.
For an expected quantifier it substitutes the newly opened witness into the remaining classifier before continuing.
Arity, left-to-right evaluation and the distinction between grouped and curried calls stay with the enclosing rule.

### Positions

A *plain* pattern consists of names, wildcards, unit, products, named fields and projections over plain patterns.
Annotations wrap any permitted pattern without changing its shape.
A *binding* pattern additionally permits constructors recursively, including under products.
These are syntax checks. The core still checks field routes, arity, constructors and the classifier of each component.

| Position | Source rule and classifier | Use of the result |
| --- | --- | --- |
| Value `let`, including a lifted `that` | Binding pattern checked against the value returned by the right side | Require totality and extend the tail |
| Value parameter of `fn`, `param` or a recursive body | Binding pattern with a domain from the expected arrow, an annotation or complete component evidence | Require totality and extend later parameters and the body |
| `match` arm | Plain pattern or one outer constructor over a plain pattern, checked against the unrolled scrutinee type | Each arm gets its own scope. Coverage checks the whole match |
| Value domain in `pi`, an arrow or a copied signature | Binding pattern with a declared domain | Require totality. Value names cannot occur in later classifiers |
| Recursive name and outer name of `let fix` | Plain patterns at the established function type | Require totality. Bind independently in the body and the continuation |
| Type parameter of an abstraction, type operator or quantifier | Name or wildcard with a declared or expected kind | Open a type witness for the remainder of the telescope |
| Existential type binder | Also allow a named field around the type binder | Preserve labels. Use a fresh witness or assign the manifest definition |
| Kind arrow domain | Name or wildcard at a declared kind | Check annotations and record the binder. The codomain cannot depend on it |
| Type or kind alias and sealed declaration name | Bare name or wildcard at the declared kind or `Set` | Keep assignment and sealing in the declaration rule |

`param` uses the parameter rule
after [block lifting](../references/language/src/bindings-and-scope.md#mobile-bindings-and-blocks).
A declaration name still has the narrower grammar of a single name or wildcard.
The placeholder rule applies only where an annotation is legal.
An arm may have annotations around its outer constructor.
A second tag in `+Box (+Box x)` remains legal in a total binding and outside the CBV arm grammar.
Literal, alias and view patterns remain outside this fragment.
Extending it is a separate language decision.

### What `: _` Contributes

A whole placeholder in a pattern annotation contributes no classifier.
At every position admitting annotations, erasing `(p : _)` to `p` must preserve acceptance,
the classifier, the definitions in scope and the order of opened witnesses.
Only source facts and diagnostic ranges may differ.
Leave the `Ann` node in place and forward the incoming judgment to its child, including the current witnesses.
In analysis the child receives the expected classifier at **this component**.
In synthesis the child must synthesize by the rules of its position.
Ignore transparent placeholders when deciding the sort of a parameter, including before selecting `forall`.
Check every concrete annotation in a chain against the incoming classifier in expected/found order.

| Source fragment | Proposed judgment |
| --- | --- |
| `fn (x : _) => x` alone | Reject. A bare variable supplies no domain |
| `fn ((x : Int) : _) => x` | Synthesize the domain `Int` from the inner annotation |
| `fn ((x : _), (y : Int)) => x` alone | Reject. The left component lacks a domain |
| `let (x : _) = 1 in x` | Check the complete pattern at `Int` after synthesizing `1` |
| `fn (X : _) => fn (x : X) => x` at `forall (X : VType) . X -> X` | Open the expected quantifier before checking `x` |
| `pi (x : _) . Int` | Reject. The signature must supply its own domain |

During synthesis, unit and a concrete value annotation supply evidence.
Products require every component, and named wrappers require their payload.
A bare variable, wildcard, projection or constructor needs a domain.
A CBV placeholder never creates a flexible variable.
This restriction applies recursively, before the core can allocate a stand-in for an unannotated variable.
A partial type such as `Int -> _` gains no new meaning.

Preserve the direction of checking.
In `let f : Int -> Int = fn x => x in f 0`, the declaration checks the right side at an arrow.
In `let (f : Int -> Int) = fn x => x in f 0`, the pattern checks the result of the right side,
which already fails to synthesize.
Likewise a function body, a later argument or an application result cannot supply a missing domain.
Keep the pattern wildcard, a typed term hole, an omitted binding classifier inserted by desugaring,
and a [recovery or completion marker](../references/compiler/src/parsing-and-resolution.md#recovering-parsing) distinct
from a written pattern annotation.

## Reusing `CheckedPattern`

Use the existing [pattern dispatcher](../../lang/statics/src/check/pattern/mod.rs) for the entire root.
`CheckedPattern` is `TyEnvT<PatternCheck>`. Its `info` holds the resulting environment,
its annotation is a sorted `PatAnnId`, and `opened` lists existential identities in source order.
These are the complete outputs of the judgment.
The CBV caller can project a typed value, type or kind pattern directly.
The entry constructs no `Bind`, `Abs`, `Match` or `Fix` and needs no target computation as input.

### Preparing and Checking Annotations

1. Inspect the source pattern under a diagnostic frame for the original site.
   Check the position grammar, collect the definitions introduced by this binder and identify annotation sites.
   Reuse the scoped [pattern definition walk](../../lang/statics/src/check/term/cbv/mod.rs)
   and [traversal](../../lang/surface/src/scoped/traverse.rs) for structural queries.
   Keep annotation expressions separate from the pattern children.
2. Before reading any classifier, reject references to definitions introduced by this same pattern.
   Translate concrete source types and kinds in the incoming scope,
   applying the existing closedness, sort and import checks.
   Share the result used to decide parameter sort with annotation checking.
   Preserve the classifier restrictions at each position.
   For example, an explicit value annotation must translate to a value type even on a wildcard.
   A package opening still gets its witness kind from the package.
3. Give `PatternAction` a per-judgment annotation interpretation.
   The core distinguishes `Synthesize` from `Prepared(map)`.
   Only the CBV caller needs to know the source language.
   Share an immutable map from scoped `Ann` pattern IDs to `Known(AnnId)` or `Inherit` within one root check.
   An empty prepared map still uses the prepared interpretation.
   Store no translated classifier under a textual ID shared by the signature and body.
   Drop the map at the end of the judgment, including on failure.
4. Enter `TyEnvT::tyck` on the original root.
   Derive child actions by changing the switch or skolems while forwarding the annotation interpretation
   through products, constructors, projections and named fields.
   At `Known`, the [annotation rule](../../lang/statics/src/check/pattern/atomic.rs) uses the translated classifier
   and the usual `Lub` comparison.
   At `Inherit`, it forwards the switch unchanged.
   Keep the current `PatternSkolems` mapping in both cases.
   A missing entry for a CBV annotation is an internal invariant violation.
   Ordinary synthesis could misread a source arrow.
5. At total value positions, apply `ValuePatternShape::is_irrefutable` to the checked pattern.
   Report `tyck.refutable-binding` on the source pattern and suggest an explicit `match` in CBV.
   Core computation headers retain their own `require_binding` policy and `@[partial]` advice.

For the pair in the opening example, the root action checks a product.
The product rule gives the first component `Int`, the inherited annotation passes `Int` to `x`,
and the second component binds `y` at `Int`.
At an existential, the same recursion can instead deliver a kind to a witness and a type to its payload.
The CBV layer never needs to decompose the scrutinee to locate a placeholder.

### Scope and Witness Lifetime

In `(X, (x : X))`, the annotation on `x` cannot see `X` from the same pattern, even if resolution assigned it an ID.
The core may still open the existential and use its witness internally to check the second component.
Once the whole pattern succeeds, its body may use both `X` and `x`.
A later parameter in a telescope may use a type introduced by an earlier one.
The [signature check](../../lang/statics/src/check/term/cbv/terms.rs) still rejects a term name in a classifier,
including the recursive name inside a parameter annotation.

Extend `CbvScope` from `checked.info` and add only value definitions from the checked value pattern
to the set of callable or readable term names.
Keep the block ownership set fixed. A type binder contributes to the type environment alone.
Its caller opens a quantified binder or assigns a manifest definition using the checked type pattern.
Keep those operations separate from witnesses opened by a value pattern.

Check a `let` tail or parameter body in that scope and call `checked.close_scope`
on the resulting classifier before leaving it.
Close nested parameters in reverse order. Each arm starts from the scrutinee’s outer scope.
Use [the shared arm join](../../lang/statics/src/check/term/data.rs) to close its witnesses
and merge the result at the arm body, even for the first arm.
Sibling arms inherit no local bindings or annotation maps.
For a signature-only value domain, discard the extended environment after checking the domain.
Neither its value definitions nor its opened witnesses can become dependencies of the remaining signature.

### Source Facts and Errors

Preserve the [dispatcher’s task and allocation discipline](../references/compiler/src/checking-and-inference.md).
Run the ordinary pattern postlude on each successful wrapper.
For `(x : Int)` the typed variable pattern has the outer `Ann` as its representative,
while the definition of `x` retains its own annotation.
[Source provenance](../../lang/statics/src/arena.rs) stores one representative per typed pattern.
Nested `Ann` nodes may share that pattern, so the outermost wrapper wins.
Do not allocate duplicate typed nodes to give every wrapper a distinct reverse mapping.

Record concrete classifier terms through the existing CBV source judgments.
After a successful inherited annotation, record the resulting type or kind as a fact
at its authored `_` term via `record_term_annotation`.
Leave the reverse provenance of the borrowed classifier intact.
A synthetic arrow domain keeps its arrow origin.
On failure, publish no invented classifier for the failing site and pass no scope to the caller.
Preserve independent facts already established in children, as ordinary checking does.

Keep the error site local. Use the forbidden pattern node for a shape error, the concrete annotation for a disagreement,
the offending occurrence for a forbidden reference and the unresolved placeholder for missing evidence.
A bare missing domain uses the parameter.
Retain the current codes for sort, type and expressivity errors.
A result escaping the scope of an unpack is diagnosed at the expression that returns it.

## Preserving Binding Headers During Desugaring

The resolver already knows which binders belong to a header and when a new block begins.
Preserving these decisions lets the checker refer to the original header through lifting and thunk insertion.
Keep [resolution and block ownership](../references/compiler/src/parsing-and-resolution.md#name-resolution) independent
of types, pattern totality and argument grouping by type.

### Stop Partial Permission at the Boundary

[Header discovery](../../lang/surface/src/scoped/resolver/meta.rs) currently looks through every meta annotation,
while [mobile binding collection](../../lang/surface/src/scoped/blocks.rs) stops at `@[cbv]`.
Use the same metadata classification to recognize a CBV boundary in both walks.
Keep their other traversal rules separate. When looking for the target of `@[partial]`,
stop before entering `@[cbv]`, even through parentheses, ascriptions and transparent annotations.
Emit `PartialPayloadNotBinding` at the annotated payload and mark no inner binder.
A legitimate outer core header may still contain a CBV body.

Continue rejecting `@[partial]` inside CBV as an unsupported source annotation.
In particular, moving a `that` binding ahead of its residual must never grant permission to its pattern.
The totality test at the CBV entry applies independently of the resolver’s textual permission set.
This also covers direct checking of an already resolved arena. Keep the
[core partial binding rules](../references/language/src/patterns-and-coverage.md#irrefutability-and-partial-binders)
and their failure semantics unchanged.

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

1. Fix permission discovery and CBV totality together.
   Exercise `in`, lifted `that`, annotated and bare parameters, nested transparent wrappers
   and a core header around a CBV body.
   Verify both the rejection site and the absence of a partial mark.
   Run the existing core partial success and runtime failure tests.
2. Introduce the explicit annotation interpretation and the CBV entry.
   Migrate bindings, arms, parameters, signatures, type and kind binders and declarations together.
   Remove `Tycker::settled_pattern_annotations`, bare-root checking and the separate recursive shape guards.
   Keep one position-directed walk, including the synthesis evidence test.
   Preserve the core dispatcher for all recursive checks.
3. Introduce the header index with its consumer and remove `cbv_fix_header` in the same change.
   Test local and lifted recursion, separate source spellings, a mismatched later parameter and a non-header thunk.
   Compare the checked signature, parameter groups and execution of accepted programs with the baseline.

Use the [CBV suite](../../lang/tests/tests/suite/cbv.rs) for paired inputs and exact diagnostic spans,
[resolver tests](../../lang/surface/src/scoped/resolver/tests.rs) for identities and permissions,
and [source fixtures](../../lang/tests/cases/README.md) for single acceptance or rejection checks.
The two complete examples above should change from rejection to acceptance and
from acceptance to resolution failure respectively.
Also check the following invariants.

| Case | Successful control | Rejection or invariant |
| --- | --- | --- |
| Expected domain | Omit the annotation or write `: _` at the root, in a product or in a constructor payload | A conflicting `: Unit` at `Int` reports `tyck.type-mismatch` on that annotation |
| Quantified function | Both `fn X => …` and `fn (X : _) => …` inherit the expected kind | A value annotation cannot consume a quantifier |
| Existential scope | Given `p : exists (X : VType) . X`, check `let (X, x) = p in (fn (z : X) => 0) x` | A same-pattern reference fails at `X`. Returning `x` reports `tyck.escaping-existential` for an abstract witness |
| Data | A single-constructor binding and an exhaustive two-arm `match` succeed | A two-constructor binding fails. An incomplete match still fails coverage |
| Provenance | Compare a typed parameter, an annotated `let` and an annotated arm | Verify the representative, definition annotation and placeholder fact separately. Recheck after editing a sibling |
| Header identity | A signature copy and body copy both check and retain their own origins | Editing a later domain invalidates the affected judgment. No facts or permission leak between copies |

Once implemented and approved, move the source rules to the CBV chapter,
the header contract to [resolution](../references/compiler/src/parsing-and-resolution.md),
and the judgment and recording invariants to [checking](../references/compiler/src/checking-and-inference.md).
Retire this proposal and its index entry.
