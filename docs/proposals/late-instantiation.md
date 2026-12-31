# Late instantiation of monadic blocks

## Status and scope

Nothing in this proposal is implemented. It keeps the `do` structure
of a checked [monadic block](../references/language/src/translations/monadic-blocks.md) visible
until the compiler has simplified the code around each use.
Only then does it decide whether that use shares the block's generic code or gets an **instance**:
a copy of its code specialized to one monad dictionary. This is unrelated to the library's
[packed effect instances](../references/library/src/effects/relative-monads.md#packed-effect-instances).

[Early embedding](early-embedding.md) is the companion design for reusing a compiled block across programs.
It owns [monadic calls](early-embedding.md#monadic-calls)
and the [law-based rewrites](early-embedding.md#rewrites-that-hold-for-every-lawful-dictionary),
which this design also needs.
This proposal owns the decision point, the identity and number of instances,
and the expansion of a block for a known dictionary.

The impact figures are estimates from reading the transformation rules and reducing small programs by hand.
Static call counts come from [the survey](#the-survey) below.
No running time is reported or assumed.

## Motivation

The [nominal evaluator](../../lib/tests/monadic/nominal-expression-evaluator.zy) runs one block
under State and under Exception.
Its addition case sequences two recursive calls:

```zydeco
| +Add(a, b) =>
  do x <- ! eval a;
  do y <- ! eval b;
  ! add x y
```

The compiler emits one generic body, so each addition asks an unknown dictionary to sequence.
It allocates a closure for each computation and each continuation, four in total, and makes two indirect `.bind` calls.
With State and this client's `add` known, the same case is a direct loop over an explicit state:

```text
eval ! a :: s  :: kont (x, s1) ->
eval ! b :: s1 :: kont (y, s2) ->
return (x + y, s2)
```

If only State is known, the last line is the tail call `add ! x :: y :: s2 :: •`.
By hand count, one addition changes as follows, leaving aside the work done inside the recursive calls:

| Version | `.bind` calls | Closures | Result allocation |
| --- | ---: | ---: | --- |
| Generic body today | 2 | 4, about 208 bytes | One pair or constructor |
| Specialized to State | 0 | 0 | One pair |
| Specialized to Exception | 0 | 0 | One constructor, plus one per enclosing frame when a failure propagates |

The [monad laws](early-embedding.md#rewrites-that-hold-for-every-lawful-dictionary) do not help this code,
because it contains nothing they can remove.
The improvement requires the dictionary, and the dictionary becomes visible only after the caller has been simplified.
The compiler therefore has to wait, and the block has to survive the wait in a useful form.

### The survey

How common is this obstacle? An early survey for this proposal compiled the effect,
monad, call-by-name, call-by-value, `delimcc`, `oopsla` and `pack` tests
and the [effects benchmarks](../../bench/suites/effects-monads) once at `92f9bc6a` with the default passes.
Of 51 programs, 25 still contain `.bind` calls in their final SPS, 449 in total:

| What receives the remaining `.bind` | Calls |
| --- | ---: |
| A known library dictionary, through `.core .monad .bind` | 362 |
| Another known dictionary | 8 |
| A parameter or packed field, in code from a monadic block | 11 |
| A parameter or packed field, called explicitly by an effect test | 60 |
| User codata unrelated to monads | 8 |

Two separate problems appear here.
In the first row the compiler already knows the dictionary and fails to reach its method,
which calls for a [better selection rule](#methods-of-library-dictionaries).
In the third row the dictionary is unknown because several callers share the code, which calls for instances.
The evaluator belongs to that row.

These are static sites in programs that are mostly tests.
They show which obstacles occur, not how often a real program meets them.

## What the block keeps

A block remains useful as long as each `do` still identifies its first computation, its continuation, its dictionary,
and the [structure](early-embedding.md#what-is-known-before-the-dictionary) that sequences into its result type.
Several representations could preserve this:

| Retained form | Strength | Obstacle |
| --- | --- | --- |
| The checked payload, translated again for each instance | Types can direct the translation | Whole-program assembly starts a fresh checker without the ownership tables and nominal families that translation reads, and errors would surface after the unit's interface is published |
| The translated body, instantiated during static elimination | A known carrier gives precise stack protocols | Only dictionaries written directly at the use are visible, and nothing measures code growth |
| The translated body with its [monadic calls](early-embedding.md#monadic-calls) marked | Structure lasts through SPS, where dictionaries and callbacks are visible | Every SPS traversal must handle the new form |
| Ordinary calls with a side table | No new syntax | Every pass must carry the entries, and losing one is silent |

Use the third form. Checking and translation stay as they are: the published type,
the legality errors and the generic body all come from the one existing pass.
The interpreter runs that generic body.
The checked payload also remains in the arena for diagnostics, but no later phase has to translate it again.

A new variant is preferable to a side table because the compiler then rejects a pass that forgets it.
Monadic calls also show which procedure parameters are dictionaries, so instantiation needs no separate record
of where each block began.

### An existing special case

Static elimination already instantiates one spelling of a block:

```zydeco
let make = @[monadic] { body } in         -- a static function that returns a thunk
let run = { @[monadic] body } in          -- a thunk that expects the dictionary at run time
```

Each distinct application of `make State mo` produces a specialized body.
Forcing `! run State mo` calls one shared generic body, whatever the arguments.
The two programs differ only in where the braces go, yet they differ substantially in cost.
Late instantiation should remove that difference, so that the choice between them expresses staging rather
than performance.

## When to decide

The candidates differ in what they can see and in what they would have to rebuild.
The table refers to **procedures**: SPS can bind shared code
as a [second-class procedure](../references/compiler/src/sps/normalization-and-demand.md#second-class-procedures),
which can be called but not stored.
The `localize` pass turns a thunk into one when it never escapes, and those procedures are what this proposal copies.

| Decision point | Dictionary | Callbacks | What must be rebuilt |
| --- | --- | --- | --- |
| Static elimination | Visible only when written at the use | The same | Nothing physical |
| Lexical SPS, after the first `normalize` and `localize` | A visible closure, procedure or product field | Visible closures | The procedure's entry protocol |
| SPSLow, after closure conversion | A closure package inside a captured environment | Packages | Captures, environments, labels and entry contracts |
| Native or Wasm emission | A code pointer and an environment | The same | All of the above and the module plan, once per backend |

Lexical SPS is the recommended point. By then normalization has exposed which dictionary reaches each call,
native and Wasm code still share the program, and no layout, label or root map exists yet.
After closure conversion the compiler would have to carry the dictionary's identity separately
and reconstruct what conversion had already computed, with no additional information to justify it.

Types are erased at this point, so anything that needs them has to happen earlier.
The laws do not, since monadic calls record everything they compare.

## Choosing instances

Add an `instantiate` pass. In the default plan it would run here:

```text
normalize, localize, instantiate, specialize, contify, normalize, localize
```

The first `normalize` applies the
[law-based rewrites](early-embedding.md#rewrites-that-hold-for-every-lawful-dictionary)
but selects no method through a monadic call, even when its dictionary is visible.
This gives the laws every match before expansion hides it.
`instantiate` then finds the parameters that carry dictionaries, finds calls that pass a known one,
and creates or reuses an instance for each.
Finally it [expands](#expanding-a-known-dictionary) every monadic call whose dictionary is visible.
That includes code outside any instance, such as a block with one caller or one specialized as `make State mo`.
The last `normalize` treats the remaining monadic calls like any others.

Slots and call sites are collected by independent analyzers
over the shared [SPS traversal](../references/compiler/src/sps.md#sps-analysis-traversal) before anything changes.
Copying and expansion use an `Explicit` folder
under the [resumable execution rules](../references/compiler/src/compiler-data.md#resumable-folder-execution),
so a long chain of `do` does not consume the Rust stack.

### Finding dictionary parameters

A parameter of a procedure is a **dictionary slot** in any of these cases:

- the body uses it as the dictionary or structure of a monadic call;
- the body passes it to another procedure in a dictionary slot;
- it is a product, and one of its fields is used in either way.

The third case matters for ordinary clients
of the [effect library](../references/library/src/effects/relative-monads.md#packed-effect-instances),
which take a packed `(M, operations)` and pass its dictionary to a block.
[`nominal-short-circuit`](../../lib/tests/monadic/nominal-short-circuit.zy) is one example.
Specializing the block alone would achieve nothing there, since inside the client the dictionary is still a field
of a parameter.

Slots are computed as a fixed point over the program's procedures.
The set only grows and is bounded by the number of parameters, so the analysis terminates.

### Identifying an instance

An instance is identified by its procedure and by the definition that each dictionary slot resolves
to after following aliases.

The carrier cannot serve as the key. Two lawful `Writer String` dictionaries can append in opposite orders and share
every type. Protocol agreement is also too weak, because
[unknown parts agree with everything](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md#partial-source-protocols).

Two calls that pass the same dictionary definition share an instance.
Two separately constructed copies of the same dictionary do not, at first.
Comparing closed dictionaries structurally could come later if duplicates turn out to be common.

Callbacks and packed operations are not part of the key.
Calls that share a dictionary may pass different ones, so an instance still receives them as arguments.
An instance with a single call moves to that call under the existing rules, where its callbacks become visible.
One with several calls keeps calling them indirectly unless it is small enough to copy.
Whether known callbacks should extend the key is a [decision for later](#decisions-before-implementation).

### Creating an instance

1. If a slot receives a closure or product literal, bind the literal in front of the call.
   The new definition serves as the key, or for a product the definition of its dictionary field,
   and it limits the instance to the scope of any variables the literal captures.
2. Copy the procedure with fresh binders, using the existing [copy operation](../../lang/stackir/src/high/copy.rs),
   and put the known dictionary in the slot:
   - A slot that is a whole argument disappears.
     Copy the body below the point that pops it, with the parameter renamed to the dictionary.
     Drop the argument from the redirected calls, from the instance's calls to itself, and from its entry protocol.
   - A slot that is a product field keeps its argument, since the other fields carry operations.
     Rename only the variable bound to that field.
     The copy operation freshens every variable that a pattern binds, so it needs a way to replace one instead.
3. Bind the instance where both the original procedure and the dictionary are in scope,
   but never inside the body of the procedure it copies.
4. Redirect only the matching calls.
   Calls with an unknown dictionary keep the generic procedure.

Normalization already drops a procedure that nothing calls, so a fully replaced generic body disappears.
A procedure that also escapes as a value stays a closure today and offers no calls to redirect.
Split it into a procedure and a forwarding closure first,
as [uncurrying](../../lang/stackir/src/high/localize/uncurry.rs) already does.

Renaming the parameter, instead of binding an alias, is important.
The [study's experimental pass](../evaluations/2026-12-27-monadic-blocks/README.md#a-shared-worker-with-two-callers)
bound it to a local alias at the start of the body.
That alias hides the remaining parameters from the rule that grants callback-taking procedures a larger inlining limit,
44 cost units instead of 12.
This probably explains why the pass slowed down the four-step worker when it ran early.

### Recursion

A recursive procedure can be instantiated when every call to itself passes the dictionary slot unchanged.
In the evaluator the dictionary is not even an argument of the loop,
since `eval` captures it from the enclosing function.
The instance must then copy that enclosing function together with its loop.

Some recursive functions pass a larger dictionary at each step, for example `StateT S M` built from the current `M`.
Such a function fails the condition, so it is never instantiated and all its calls keep the generic code.
The condition is what makes the pass terminate.
Inside the body, both the procedure and the larger dictionary are in scope,
so without it each instance could create the next one.

### Limiting code growth

Every instance copies a body, so the pass needs an explicit budget:

- a maximum number of instances for one procedure;
- a total cost for the program,
  measured with the normalizer's [cost model](../../lang/stackir/src/high/normalize/inline.rs);
- a preference for copies that remove the most monadic calls relative to their size.

As starting points, reuse the existing limit of 24 specializations per run
and the normalizer's budget of `max(6 × reachable computations, 4096)`.
A refused instance records a remark that names the limit.
Its calls keep the generic code, so the budget affects speed and size but never meaning.

The largest risk is many dictionaries over one shared body.
The [effect law tests](../../lib/tests/effects/effect-laws.zy) show the possible scale.
Their two shared functions contain 10 `.bind` sites, and they are applied to seven dictionaries
and three pairs of dictionaries, which would give 62 expansions.
Those calls are explicit, so this pass leaves them alone, but a monadic block used the same way would reach that size.

## Expanding a known dictionary

Expansion replaces a monadic call with the selected method body and substitutes the first computation
and the continuation.
For a State dictionary `state_mo`:

```text
monadic(state_mo, Bind) ! m :: k :: S
  ==>  let arg(s) :: • = S in m ! s :: kont (a, s') -> k ! a :: s' :: •
```

The methods of State, Exception and NonDet each mention their continuation once.
Its body therefore moves to that place and duplicates no code.
In NonDet the place is inside another closure, which may run once for each answer, exactly as before.
A method that mentions its continuation several times keeps one closure and shares it.
A method too large for the normalizer's limit of 44 cost units is called directly and not copied.

The normalizer can inline methods too, but each nested bind consumes one of its 8 levels of inlining depth.
In the study, a chain of 8 binds needed extra normalization passes.
Expansion follows the structure of the block instead, visiting each `do` once,
so a long chain costs time and code proportional to its length.
It does not make callbacks known: in the study's chain of 16, every bind disappeared,
but two callers with different callbacks shared the body and all 16 calls to `step` stayed indirect.

The laws must run before this step. Once State's methods are expanded, `do x <- p; ret x` has become code
that takes a pair apart and rebuilds it, and the normalizer has no rule to undo that.
They are also worth running again after a callback inlines, if that callback came
from another monadic block with the same dictionary.
A callback written in the client ends in an explicit `! mo .return`, which the laws leave alone.

### Methods of library dictionaries

Most dictionaries in real programs come
from the [transformer library](../references/library/src/effects/transformers-and-instances.md).
Their methods sit behind several observations, as in `mo ! tag(.core) :: tag(.monad) :: tag(.bind)`.
The normalizer selects a single tag and then asks whether the whole `.core` arm is small enough to copy.
For State that arm costs 33 units against a limit of 12, although the `.bind` method inside it costs 12
and qualifies for the limit of 44.
A dictionary that `localize` has turned into a procedure is never copied into several calls at all.

This accounts for 362 of the 449 calls in [the survey](#the-survey), far more than any missing instance.

The fix is local to the normalizer.
It should follow known tags for as long as the selected arm is itself a `cocase` on the ambient stack,
looking through a leading binding with one use, and measure only the final arm.
It should also offer the same selection for procedures whose body is a `cocase`.

By the current cost rules, 286 of the 362 calls would then inline directly.
Another 32 fall slightly above the limit and should qualify after one inner layer has been inlined.
The remaining 44 are Writer dictionaries, whose `.core` arm contains a string literal and a shared inner procedure;
these need that shared code moved outside the arm first.

This change is useful without either proposal, and both depend on it for library dictionaries.
It should come first.

## Expected benefits

### Optimization

| Program shape | Generic code | Known dictionary |
| --- | --- | --- |
| Evaluator addition | 2 indirect binds, 4 closures | Direct calls, no closures |
| One bind on `StateT` over Exception | 3 calls, 7 tag selections, 4 closures (2 from the block, 2 from `StateT`) and one return frame | One match and one return frame, no closures |
| `do` at a codata result with two destructors | One bind in each arm, with both closures shared | Each arm expands separately, and an arm that is never observed can be dropped |
| Long chain of `do` | One bind per step | Linear expansion with no depth limit |
| A client taking `(M, operations)` | Dictionary loaded from a product | The client itself is specialized |

An instance also gives later passes ordinary loops and calls, which `contify` and the
[call layout](../references/compiler/src/representation-and-scalar-regions.md#shared-call-layout) already optimize.
That further gain depends on the program, and this proposal does not estimate it.

The [effects benchmarks](../../bench/suites/effects-monads) already contain no monadic calls after optimization,
so they cannot show any of these gains.

### Expressivity

Late instantiation accepts exactly the programs that are accepted today.
Its effect is on which of them are practical:

- One evaluator can serve several carriers without a hand-written copy for each.
- Library clients can take packed operations, the style the effect library recommends,
  without calling an unknown dictionary at every step.
- Transformer stacks cost about as much as the combined monad written by hand, once both layers are known.
- Authors can place `@[monadic]` inside or outside a thunk according to meaning.
- A dictionary chosen at run time still works and uses the generic body.

Retaining the block could later support choices that depend on the carrier,
such as returning State's pair in registers across an instance's boundary.
That requires precise protocols, and therefore the carrier's type, so it belongs
with an instantiation step during static elimination.
Consider it only after the SPS design has shown where boxed results remain.

## How the two designs combine

| | Early embedding | Late instantiation |
| --- | --- | --- |
| Compiled when | Before any caller exists | After the caller has been simplified |
| Kept form | A normalized SPS template | A translated body with marked monadic calls |
| What it reuses | Compilation work and source-free code | Instances shared by calls with the same dictionary |
| Best at | Distributing effect-polymorphic libraries | Removing dictionary calls and closures |
| Largest cost | Interfaces, encoding and relocation | Code growth and one more form in every SPS pass |
| Newly accepted programs | Generic exports from native units | None |

The designs meet at monadic calls.
A template can keep them, in which case an embedded block is instantiated like any other procedure in the caller.
The template then becomes the unit of distribution and the instance the unit of specialization.

A template reaches the same run-time code only after its embedded copies are instantiated.
Late instantiation gets there within one program and with less machinery.
The recommended order is therefore:

1. nested tag selection for library dictionaries;
2. monadic calls and the law rewrites;
3. instances and expansion;
4. templates and generic units, if source-free reuse is a goal.

## Acceptance and failure cases

| Accepted case | Required counterpart |
| --- | --- |
| Two calls with the same dictionary share one instance | Two Writer dictionaries with opposite append orders get separate instances and keep different answers |
| State and Exception each get an instance of the evaluator | A dictionary chosen at run time calls the generic body in the same program |
| A loop with an unchanged dictionary is instantiated | A loop that builds a larger dictionary at each step keeps its generic code, and the pass terminates |
| A client with packed operations is specialized through the product | Two calls with one dictionary and different operations keep different answers |
| A worker used directly and as a value is split and specialized | The escaping closure still accepts any dictionary |
| Expansion moves a continuation that the method mentions once, and NonDet still runs it once per answer | A method that mentions its continuation twice keeps one shared closure |
| Nested tags select a small method in a large dictionary | A method with a string literal or host call stays shared |
| A program within budget is specialized | One over budget keeps generic calls, reports the limit and gives the same answer |

The pass must decline under the
[`Full` stack placement](../references/compiler/src/sps/normalization-and-demand.md#coinductive-call-pattern-specialization),
where arguments do not appear on the call, as `specialize` does. SPS verification does not check that binders are
unique, so add that check before relying on copied procedures.

Compare results, termination, and the order and number of effects with the interpreter.
The recursive evaluator, a packed client, a transformer stack in both orders,
and repeated resumptions under NonDet cover the distinct mechanisms.
Tests should inspect the SPS for the intended calls and closures at the pass itself,
and use whole programs only for wiring.

## Alternatives considered

**Specialize every generic function.** Full monomorphization is simple to explain,
but it copies code for dictionaries used once in cold paths and cannot handle a dictionary chosen at run time.

**Propagate one common argument.** The study's experimental pass does this without copying.
It handles one nonrecursive procedure whose calls all pass the same variable,
and it left the `.bind` and `.return` counts of the study's five existing programs unchanged.
The instance rule covers its case with a single instance.

**Raise the inlining limits.** A limit above 38 would admit whole library dictionaries,
but every call would then copy `.return`, `.bind` and `.lift` together,
and localized dictionaries would still be excluded.

**Instantiate during static elimination first.** Extending the existing special case to thunks would keep precise types.
It sees only dictionaries written at the use, so it misses packed clients and anything revealed by inlining.

## Decisions before implementation

- **Contract for unlawful dictionaries.** Expansion follows the actual methods and preserves any dictionary's behavior.
  The law rewrites do not, so this design inherits the
  [decision recorded in early embedding](early-embedding.md#decisions-before-implementation).
- **What counts as a slot.** Instances rely on no law, so explicit calls such
  as `! mo .bind` could also mark a parameter as a slot.
  That would reach the 60 explicit calls in the survey, at the price of many more candidates.
  Start with monadic calls.
- **What belongs in the key.** Known callbacks and packed operations could extend it under the same budget.
  Start with dictionaries alone.
- **Initial budget.** Choose the per-procedure limit.
  Shared blocks in the survey receive one or two dictionaries.
- **Default plan.** Decide whether `instantiate` runs by default at once or first as an opt-in pass.

## Measurements for the end

If a decision still depends on an estimate once the design is implemented, measure it then.
The useful comparison holds passes and budgets fixed and enables four configurations:
the current compiler, laws alone, instances alone, and both.
Include a worker whose dictionary stays unknown, which isolates what the laws gain.
Record code size, compile work and runtime allocation before time.
The [monadic block study](../evaluations/2026-12-27-monadic-blocks/README.md) supplies a harness,
and it needs an added program that uses library dictionaries.
