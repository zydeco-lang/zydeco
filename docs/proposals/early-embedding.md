# Early embedding of monadic blocks

## Status and scope

Nothing in this proposal is implemented.
It compiles a [monadic block](../references/language/src/translations/monadic-blocks.md) once,
before anyone chooses its effects, into a reusable piece of stack-passing style (SPS) called an **SPS template**.
Each caller embeds the template together with its own monad dictionary and callbacks.

[Late instantiation](late-instantiation.md) is the companion design.
It decides, for each use, whether a block shares generic code or gets a specialized version,
and it owns the rules for choosing versions.
This proposal owns the simplifications that hold before a dictionary is known,
the template, and its transport between programs.
[How the two designs combine](late-instantiation.md#how-the-two-designs-combine) compares them.

The impact figures below are estimates from reading the transformation rules and reducing small programs by hand.
Static call counts come from the [survey](late-instantiation.md#the-survey) described in the companion proposal.
No running time is reported or assumed.

## Motivation

A monadic block lets one program run under many effects.
The author below writes a small worker without deciding what `Ret` will mean:

```zydeco
let audit = {
  @[monadic] fn (log : Thk (Int -> Ret Unit)) (step : Thk (Int -> Ret Int)) (x : Int) =>
    do y <- ! step x;
    do _ <- ! log y;
    ret y
} in
```

Algebra translation turns `audit` into a function of a carrier `M`,
a dictionary `mo : Thk (Monad M)`, and translated callbacks.
One client may run it with State, another with Exception, and a third with a carrier the author has never seen.

The author can currently share `audit` in two ways, and each gives something up.
A source import lets every client specialize the body, but it requires the source,
and each program elaborates and lowers the body again.
A [native unit](../references/language/src/foreign-interfaces.md#native-zydeco-units) hides the source,
but its interface has no form for `forall M`, so the author must fix a carrier before publishing.
Even then the unit calls `step` and `log` indirectly, because their bodies arrive after the unit has been compiled.

The question is therefore how much of `audit` can be compiled before the choice of `M`,
and what must travel with the result so that a client can still optimize through it.

## What is known before the dictionary

A `do` whose result is not `Ret A` needs more than the dictionary.
Translation therefore gives every type a **structure**.
For a computation type `B` this is an `Algebra M B`, a function that runs an `M A` and continues into `B`.
The structure of `Ret A` is the dictionary's `.bind`.
The structure of `Int -> B` receives the integer and then uses the structure of `B`.
When `B` is a type parameter of the block, the caller supplies its structure as an extra argument.

Two kinds of simplification are available while `mo` is only a parameter.
The first removes scaffolding that translation creates, such as the structure
of an arrow type that is immediately applied.
Ordinary SPS normalization already does this, for example in the State transformer's `.lift`.

The second uses the [relative monad laws](../references/library/src/effects/relative-monads.md#relative-monad-laws)
and [algebra laws](../references/library/src/effects/relative-monads.md#algebra-laws).
Every lawful dictionary satisfies them, so the compiler may apply them without knowing which one it will get.
Nothing applies them today, because a translated `do` is an ordinary destructor call by the time it reaches SPS.

### Monadic calls

The compiler needs to know which calls came from a block's own `do` and `ret`.
A test for the names `.bind` and `.return` would be wrong in both directions.
It would include calls on unrelated user codata, of which the survey found eight, and the explicit `.bind` calls
with which the [law tests](../../lib/tests/effects/effect-law-suite.zy) compare the two sides of a law.
It would miss a `do` into an abstract computation type, which calls the supplied structure directly and carries no tag.
Source sites cannot carry the information either,
since [passes decide nothing by them](../references/compiler/src/compiler-data.md).

Instead, let the translator emit a distinct head for these calls:

```rust
/// What a call invokes: a value, or a procedure after `localize`.
enum Callee {
    Value(ValueId),
    Procedure(DefId),
}

/// A method that the laws of one block's dictionary govern.
enum MonadicMethod {
    Return(DtorIdx),
    /// Sequencing into `M A`.
    Bind(DtorIdx),
    /// Sequencing into an abstract `B : CType` through the structure bound with it.
    Algebra(Callee),
}

struct MonadicCall {
    dictionary: Callee,
    method: MonadicMethod,
    stack: StackId,
}
```

This is the SPS form. The typed and Core forms are the same head without a stack, applied to the usual arguments.
A monadic call means exactly the call it replaces:

```text
monadic(mo, Return)     ! S   =   mo  ! tag(.return) :: S
monadic(mo, Bind)       ! S   =   mo  ! tag(.bind) :: S
monadic(mo, Algebra(s)) ! S   =   s   ! S
```

Two details keep this meaning available after types are erased.
An SPS tag is a numbered position in its codata type, and a block may select a `Monad` type with extra methods,
so static elimination records the resolved tag in the head.
`localize` can turn a dictionary
into a [procedure](../references/compiler/src/sps/normalization-and-demand.md#second-class-procedures),
which is not a value, so the head can name either.
An `Algebra` call mentions the dictionary only to let the laws compare it.

Four places in the translator create these heads:
[`ret` and the wrapper that lifts a returning intrinsic](../../lang/statics/src/elaborate/monadic/terms.rs), and
[the structure of `Ret` and a structure bound for an abstract computation type](../../lang/statics/src/elaborate/monadic/structure.rs).
Structures for arrows, structural codata and `forall` need no head of their own, because they push sequencing inward
until they reach one of these cases.

Two structures stay ordinary calls, so no law applies to a `do` that uses them.
A codata type declared inside the block gets its structure from a recursive dictionary,
which the normalizer does not unfold.
An abstract constructor such as `F : VType -> CType` gets one by applying a structure that the caller supplied.
[Soundness](#why-these-rewrites-are-sound) is also unsettled for both.

The checker keeps its current types and errors, since translation still builds and checks every structure.
The interpreter and the SPS stack machine run a monadic call through its meaning above.
Closure conversion first replaces each remaining monadic call with the ordinary call it stands for,
so SPSLow and the backends do not change.

### Rewrites that hold for every lawful dictionary

The rules are easiest to read on the source payload, although the normalizer applies them to monadic calls:

| Rewrite | Laws used | Result |
| --- | --- | --- |
| `do x <- ret v; q` becomes `let x = v in q` | Left unit | Any with a marked structure |
| `do x <- p; ret x` becomes `p` | Right unit | `Ret A` only |
| `do y <- (do x <- p; q); r` becomes `do x <- p; do y <- q; r` | Associativity | Any with a marked structure |
| `do x <- ! op v; q` runs the intrinsic `op` in the ambient program and continues with `q` | Linearity, then left unit | Any with a marked structure |

In SPS, left unit matches a sequencing call whose first argument is a closure that runs zero or more ambient steps
and then makes a `Return` call for the same dictionary:

```text
{ • -> let r = a + b in monadic(mo, Return) ! r :: • }
```

The steps stay in place and the returned value goes to the continuation.
This also covers the fourth rule, because the compiler expands arithmetic intrinsics into such steps.
The rule needs no assumption that `op` is pure or total: a trapping division still traps at the same point.

Right unit matches a `Bind` call whose continuation pops one variable and returns that same variable,
again for the same dictionary.

Associativity keeps the method `m` of the outer call, which may sequence into another type than the inner `Bind`:

```text
monadic(mo, m) ! { • -> monadic(mo, Bind) ! t :: f :: • } :: g :: S
  ==>  monadic(mo, m) ! t :: { • -> let arg(x) :: • = • in
                                    monadic(mo, m) ! { • -> f ! x :: • } :: g :: • } :: S
```

It does not remove a call by itself.
It can expose one of the unit rules, but it also moves the captures of `g` under the continuation of `t`.
A search carrier would then rebuild that closure each time it resumes `t`.
Initially apply the rule only when `f` ends in a `Return` call, so that left unit follows immediately.

The normalizer tries these rules at a monadic call before it selects a method of a known dictionary,
because selecting the method hides the match.
A match that appears only after the arguments have been reduced is still lost when the dictionary is already known.
Late instantiation [closes that gap](late-instantiation.md#choosing-instances) by postponing the selection.

Some tempting rewrites are invalid even for lawful dictionaries.
The compiler may not drop `do _ <- p`, reorder independent computations,
merge two equal computations, or assume that a continuation runs exactly once.
Failure can skip a continuation and search can run it many times.

### Why these rewrites are sound

Each rule is an equation from the library contract, instantiated with the algebra that the translation supplies.
The [extended version of the relative monads paper](https://arxiv.org/abs/2502.15031) proves in an appendix
that every algebra generated by the translation satisfies left unit, associativity and linearity when the monad does.
Its semantic theorem covers simply typed computation types and leaves out polymorphism, recursive types and `fix`.

Two obligations remain before the rules can become a compiler contract.
The appendix proves the recursive type case by assuming the structure it is proving lawful,
so codata declared inside a block needs a guarded or step-indexed argument.
The proof also has no case for an abstract type constructor applied to an argument,
which is one reason why those structures remain ordinary calls.

### Nested blocks

An outer block translates the already translated term of an inner block.
The inner dictionary satisfied the laws when its ambient sequencing was Zydeco's own `Ret`.
Under the outer carrier that sequencing changes, and the library does not require the laws to survive the change.
[Writer](../references/library/src/effects/transformers-and-instances.md#writer-output-contract), for example,
relies on an append operation that has no effects.

When the translator copies an inner monadic call, it therefore emits the ordinary call.
Laws then apply only to the outermost block, whose dictionary runs in the ambient program.
A `@[cbv]` block inside a monadic block is unaffected: it elaborates to plain `do` and `ret`,
which the monadic block translates once and marks as its own.

## The SPS template

A template is a closed computation in an arena of its own.
It runs over the stack that a use supplies, which holds the dictionary and then the payload's frames in source order:

```text
body over •     where     • = mo :: payload frames :: rest
```

A value parameter contributes its argument, and a type parameter contributes the structure that translation adds for it.
The type itself has no runtime frame.
A payload `fn (x : Int) (B : CType) (k : Thk B) => ...` therefore starts over `mo :: x :: structure of B :: k :: rest`.

The result `M A` has no known protocol while `M` is abstract, so the bottom of the entry protocol is unknown.
For `audit` the protocol is roughly `Thk(.return | .bind) :: Thk(Int :: ?) :: Thk(Int :: ?) :: Int :: ?`.

```rust
struct SpsTemplate {
    program: FrozenTemplate,
    entry: StackProtocol,
    placement: SpsFragment,
}
```

`SpsFragment` already names the [stack placement discipline](../references/compiler/src/sps.md#correspondence-with-sps)
of a program, hence the different word for the reusable object.
The template records its discipline because lowering depends on it.

### Where to stop compiling

The template should be as finished as possible while its callbacks and dictionary methods can still inline:

| Stop after | What callers no longer repeat | What it costs |
| --- | --- | --- |
| Lowering | Elaboration and lowering | Every caller repeats the same cleanup |
| Laws and one normalization | The above, structure cleanup and law-based simplification | Callers still run their own normalization |
| Localization | The above and procedure selection | Arity and captures are fixed before State or another carrier adds its arguments |
| Object code | Everything | Dictionary methods and callbacks stay indirect, as in today's native units |

The second row is the recommendation.
After [localization](../references/compiler/src/sps/normalization-and-demand.md#second-class-procedures),
a procedure called more than once loses the rule for copying small closures,
which is the rule that inlines simple callbacks.

### Building a template

1. During static elimination, record which residual computations are the translated wrappers of outermost blocks.
   Core keeps no block boundaries today.
   A [value root](../references/language/src/translations/monadic-blocks.md#outer-interface-and-basis) is
   a static function that disappears during elaboration, so it has no closed runtime form to capture.
2. Residualize each wrapper on its own, using the path
   that [checked exports](../../lang/statics/src/check/library.rs) already use,
   and publish its Core beside the program's.
   This step needs the checker, which the command compiler cannot reach later.
3. Confirm that the block is closed.
   Look for outside types in its typed classifiers, since Core erases them, and for free definitions in its Core.
   [Closure validation](../todos/compiler-boundaries.md#monadic-closure-validation) still accepts some blocks
   that mention an outside type, so capture performs its own check, reports a refusal and leaves the block
   in its ordinary form.
4. Lower the wrapper with the existing `RootLowerer`.
   Its ambient stack is the template's entry stack.
5. Normalize once with the law rules enabled.

The ordinary Core body stays in the program for the interpreter.
Both versions come from one translated term, which remains the authority.

## Embedding a template

Lowering replaces each recorded wrapper with an imported copy of its template.
Inside a thunk, the copy becomes the thunk's body.
Where the program applies the block directly, as the standard library does, the copy runs over the current stack.
The compiler already treats [intrinsic operations](../../lang/stackir/src/builtin.rs) this way,
expanding a fresh closed SPS body at each Core leaf that names one.

An import copies nodes from one arena to another.
[`FreshenCopy`](../../lang/stackir/src/high/copy.rs) supplies the scoping rules
but works inside a single arena and finds renamed variables by a linear scan.
A new `import_closed` operation must also:

- give every binder a new `DefId`, since the normalizer counts uses per definition and two copies would
  otherwise share one count;
- append the template's protocol graph and shift its private indices,
  an operation [`ProtocolGraph`](../../lang/ir/src/protocol.rs) does not have;
- replace source sites with the site of the use, because template sites refer to another program's Core;
- carry builtin provenance and the template's protocol facts.

The copy visits each template node once. It should be an `Explicit` folder following the
[resumable execution rules](../references/compiler/src/compiler-data.md#resumable-folder-execution).

### What the caller gains

Importing a template does not specialize it.
A body shared by two calls still receives `mo` as an unknown argument.
The useful cases differ by how many callers there are and what they pass:

| Use | Result |
| --- | --- |
| One call | The closure moves to the call, so its dictionary and callbacks become visible and can inline |
| Several calls with known dictionaries | One imported copy, from which [late instantiation](late-instantiation.md#choosing-instances) makes an instance for each dictionary |
| Unknown or escaping dictionary | Share one generic copy |

Lowering cannot make the second choice itself, because dictionaries become visible only after the caller is simplified.

Consider the smallest worker, `do y <- ! step x; ret y`, embedded with State.
Without the laws, selecting State's methods gives a call that takes a pair apart and rebuilds it:

```text
step ! x :: s :: kont (y, next) -> return (y, next)
```

Right unit applies when the template is built, and the same embedding becomes a tail call:

```text
step ! x :: s :: •
```

The compiler cannot recover the second form from the first with its current rules.
State would need an equation for rebuilt pairs, Exception one for rebuilt constructors,
and NonDet one for forwarded arguments.
This is the main reason to apply the laws before a dictionary is chosen.

## Moving templates between programs

Within one program a template adds little.
Core already shares the generic thunk, so the body is lowered once either way.
The benefit starts when a second program uses the same block.

### Within a session

A session already parses, checks and translates each source file once for all its importers.
Every root program then repeats static elaboration, lowering and SPS passes over the whole program.
A session can cache templates by a digest of the block's residual Core, the placement discipline and the law rules.
The source unit alone is not a safe key.
Translation copies closed definitions from other units into the block, and an edit to one
of those bodies need not change the unit that contains the block.

Lowering runs in the command compiler, and `zydeco-session` depends on `zydeco-stackir` only for tests.
Keep the first cache in the command compiler instead of adding a phase dependency to the session.
This saves the block's share of the repeated work.
The rest of each program, including the Builtin package, is still lowered every time.

### In a native unit

Source-free distribution is where early embedding makes new programs possible.
A generic export currently fails with `unsupported classifier`,
because the [unit classifier](../../lang/statics/src/unit.rs) accepts only first-order values, thunks, arrows and `Ret`.
The runtime is not the obstacle: types are erased, dictionaries are ordinary closures,
and a generic body already runs inside one program.

The [ABI proposal](zydeco-abi.md#where-the-compiler-must-change) schedules general higher-kinded interfaces
as a later extension.
An effect-polymorphic block needs much less.
One new form of exported value, with a single carrier, covers `audit`:

```text
export  ::=  Thk (forall (M : VType -> CType) . Thk (Monad M) -> body)
body    ::=  value -> body  |  M value
value   ::=  the existing unit values  |  Thk body
```

`Monad M` here is a fixed codata shape with `.return` and `.bind`, not a general codata export.
The library defines `Monad` transparently, so producer and consumer can compare its structure.
Type parameters inside the payload, nominal types and packed operations wait for the public type graph
in the ABI proposal.

Such a unit carries two implementations of the same export:

- **Generic object code** takes the dictionary as a runtime argument.
  It accepts any dictionary, including one chosen while the program runs.
- **A serialized template** lets a consumer embed and optimize the body without its source.

The object code alone is enough to accept the program.
The template makes it fast. Implement and validate them in that order.

A template file needs a versioned encoding of nodes, names, literals, host operations,
foreign imports and the protocol subgraph.
It is keyed like a session's template, and the unit manifest records its digest. Linking already
[rejects a unit built by another compiler](../references/language/src/foreign-interfaces.md#native-zydeco-units),
so a template never meets a foreign compiler version.
When the template is absent, or was built for another placement discipline or set of law rules,
the consumer reports that and links the generic code.
A template that does not match its recorded digest is an error.

## Expected benefits

### Optimization

The laws help code that sequences trivial results, which is what elaborators and small helpers produce.
In [`tuple_ab`](../../lib/tests/cbv/effects.zy), a call-by-value block inside a monadic block,
translation emits 11 `.bind` and 10 `.return` calls.
Applying left unit only where it is visible in the source leaves 6 and 5.
Applying the rules during normalization, after ordinary reductions expose more matches,
leaves 2 and 1: the two calls to `put` and the final result.
This holds for every lawful dictionary.

| Program shape | Estimated effect of the laws alone |
| --- | --- |
| Call-by-value or call-by-name code inside a block | In four test programs, at least 110 of 189 remaining `.bind` calls match left unit, and 28 more have a nested bind that associativity can expose |
| `do r <- ! loop ...; ret r` in a loop | Removes one bind, one return and two closures per iteration, and restores the tail call |
| The same loop under NonDet, where each of `N` levels offers one answer and then recurses | Removes the `N(N-1)/2` calls that forward answers outward |
| `eval` in the [nominal evaluator](../../lib/tests/monadic/nominal-expression-evaluator.zy) | None: its binds are already flat and end in a real operation |
| [State and Exception benchmark](../../bench/suites/effects-monads/state-exn/monadic.zy) | None: no rule matches |

The four programs in the first row are [`cbn/effects`](../../lib/tests/cbn/effects.zy),
[`cbv/effects`](../../lib/tests/cbv/effects.zy), [`cbv/effects-on-data`](../../lib/tests/cbv/effects-on-data.zy)
and [`cbv/multi-argument-effects`](../../lib/tests/cbv/multi-argument-effects.zy).

The last two rows set expectations.
Hand-written monadic code is often already in the simplified form, and its remaining cost is the dictionary.
Removing that cost is the subject of [late instantiation](late-instantiation.md).

### Expressivity

| Program | Today | With early embedding |
| --- | --- | --- |
| An effect-polymorphic function published without source | Rejected | Accepted through the generic interface |
| A client that supplies a carrier unknown to the author | Requires source | Works from the unit |
| Small effect-polymorphic helpers, or loops that end in `ret r` | Accepted, with a cost per call | Accepted, and the overhead that the laws cover disappears |
| A dictionary chosen at run time | Accepted | Accepted, using the generic body |
| Runtime captures or outside algebras in a block | Rejected | Still rejected by the [closed translation boundary](../references/language/src/translations/monadic-blocks.md#closed-translation-boundary) |

Only the first two rows change what a user can write, and both depend on the richer unit interface.
The third row changes which programs are reasonable to write.

## Implementation order

The [combined order](late-instantiation.md#how-the-two-designs-combine) starts with a separate normalizer change,
without which the methods of library dictionaries stay out of reach.
The work in this proposal follows it:

1. **Monadic calls.** Add the head to the typed arena, Core and SPS, with its current meaning everywhere.
   Every exhaustive match in the interpreter, printers, traversals and SPS passes gains a case,
   and closure conversion turns what remains into ordinary calls.
   Output stays the same.
2. **Laws.** Add the rewrites to the [normalizer](../../lang/stackir/src/high/normalize.rs),
   each with a remark that names the law.
   This helps ordinary programs before any template exists.
3. **Templates in one process.** Add block records in Core, capture, `import_closed` and the command compiler's cache.
4. **Generic unit interface.** Export and import the single-carrier form with dictionary-passing object code.
5. **Serialized templates.** Add the encoding, digest and fallback report.

Steps 1 and 2 are shared with late instantiation.
Steps 3 to 5 matter only if blocks should be reused across programs, so confirm that goal before starting them.

## Acceptance and failure cases

| Accepted case | Required counterpart |
| --- | --- |
| Left unit fires at `Ret A`, at an arrow and at an abstract `B` with its algebra | An explicit `! mo .bind` in user code and a user codata `.bind` stay unchanged |
| Right unit fires when the continuation returns its own variable | It declines when the continuation returns another value, returns through another dictionary, or sequences into an abstract `B` |
| Nested binds flatten when a unit rule follows | They stay nested when it does not |
| A `do` at structural codata simplifies in each arm | A `do` at codata declared inside the block, or at an abstract `F A`, keeps its ordinary call |
| A block selects a `Monad` type with extra methods | Its `.return` and `.bind` tags still resolve to the right positions |
| An intrinsic operation runs directly | A trapping operation still traps at the same point relative to other effects |
| A call-by-value block inside a monadic block simplifies | An inner monadic block translated by an outer one keeps its ordinary calls |
| One template serves State, Exception and Writer clients | Two Writer dictionaries that append in opposite orders keep different answers |
| Two imports in one program run independently | A template with a free definition or a corrupted protocol index is refused before import |
| A client links a generic unit whose source is absent | A client with a different `Monad` shape is rejected at the interface |

For each program, compare results, termination, and the order and number of effects with the interpreter.
Include [repeated resumptions under NonDet](../../lib/tests/effects/nondet-monadic.zy), where dropping
or duplicating a continuation becomes visible, and [abstract results](../../lib/tests/monadic/value-functions.zy).
Test law rewrites on SPS structure at the normalizer, and reserve whole programs for wiring.

## Alternatives considered

**Rewrite `do` during translation.** The translator could apply the unit laws directly
in its case for `do`, with no new node.
It would miss every match that appears after ordinary reduction, leaving 6 binds instead of 2 in `tuple_ab`.
It also runs before the compiler knows whether another block will translate the result,
so it could not leave inner blocks alone.
Finally, it would have to repeat the structure checks by hand to keep the same programs accepted.

**Translate an SPS template again for an outer block.** Algebra translation follows types, and SPS has erased them.
Nested uses return to the checked term instead.

**Publish one instantiated unit per carrier.** This already works and suits a closed set of carriers.
It cannot serve a client's own carrier, and callbacks remain indirect.

## Decisions before implementation

- **Unlawful dictionaries.** The library contract excludes them, but the checker accepts them,
  and the laws would change their results.
  Because the interpreter runs the translated calls unchanged, it would keep today's answer
  while compiled code gives another.
  [One fixture](../../lang/tests/cases/monadic-roots/value_roots_use_the_runtime_dictionary_without_an_extra_return.zy)
  uses a dictionary whose `.return` increments a counter and expects counts 2 and 4; compiled code would give 1 and 2.
  The `mixed` control in the [monadic block study](../evaluations/2026-12-27-monadic-blocks/README.md) relies
  on the same behavior: right unit would change its answer from 1920001200000
  to 1920001100000, and its harness would stop.
  Decide whether to document this difference or apply the laws in Core so that every backend agrees.
  The study's control needs a lawful dictionary or explicit calls either way.
  The fixture needs the same change if the laws move into Core or if it is ever run as compiled code.
- **Structures supplied from outside.** The reference requires a supplied `Algebra M R` to be lawful.
  State the corresponding obligation for structures of abstract constructors before marking them.
- **Reuse across programs.** Choose whether source-free effect-polymorphic libraries are a goal.
  If they are not, stop after step 2.

## Measurements for the end

If the design is adopted and an estimate still matters to a decision, measure the finished implementation once.
Compare compile work per additional client, template size against source,
and runtime allocation for the shapes in the table above.
The existing [monadic block study](../evaluations/2026-12-27-monadic-blocks/README.md) can serve
as the baseline once its `mixed` control has been changed.
