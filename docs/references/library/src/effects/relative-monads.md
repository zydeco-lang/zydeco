# Relative Monads and Packed Effects

## Relative Monads

A relative monad has carrier `M : VType -> CType`.
The library's [`Monad M`](../../../../../lib/std/effect/monad.zy) is codata
with operations `.return : forall (A : VType) . A -> M A`
and `.bind : forall (A : VType) (B : VType) . Thk (M A) -> Thk (A -> M B) -> M B`.
An `Algebra M R` is the computation type `forall (A : VType) . Thk (M A) -> Thk (A -> R) -> R`.
The [relative monad laws](#relative-monad-laws) govern the two methods.
The [algebra laws](#algebra-laws) govern sequencing into a general result type `R`.
The [`@[monadic]` translation](../../../language/src/translations/monadic-blocks.md) reinterprets core returners
through the lexically visible `Monad` and `Algebra` constructors.

## Relative Monad Laws

Every implementation `mo : Thk (Monad M)` must satisfy all four laws
in [§4.2 of the OOPSLA paper](https://arxiv.org/html/2502.15031v2#S4.SS2),
[*Notions of Stack-Manipulating Computation and Relative Monads*](https://doi.org/10.1145/3720434).
The implementer is responsible for these laws.
Zydeco checks the operation types but does not prove the equations.
A well-typed dictionary that violates any law falls outside the `Monad` contract.

Here `≃` means observational equivalence. Both sides must agree on results, termination and the order
and multiplicity of observable effects, including those of the surrounding CBPV program.
The equations hold for all value types `A`, `B`, `C` and all inputs of the indicated types.

```text
a  : A
t  : Thk (M A)
f  : Thk (A -> M B)
g  : Thk (B -> M C)
tt : Thk (Ret (Thk (M A)))
```

### Left Unit

Returning a value and then binding it is equivalent to calling the continuation directly.

```text
! mo .bind A B { ! mo .return A a } f  ≃  ! f a
```

### Right Unit

Binding a computation to the return operation preserves the computation.
In a monadic block this justifies replacing `do x <- p; ret x` with `p` for `p : Ret A`.

```text
! mo .bind A A t { ! mo .return A }  ≃  ! t
```

### Associativity

Regrouping two binds preserves the result and observable effects of sequencing `t`, `f` and `g`.

```text
! mo .bind B C { ! mo .bind A B t f } g
  ≃ ! mo .bind A C t { fn x => ! mo .bind B C { ! f x } g }
```

### Linearity

The ambient computation `! tt` produces a thunk.
Running it before `.bind` must be equivalent to running it inside the first computation argument of `.bind`.
Here `do` sequences the ambient `Ret` computation.

```text
do t <- ! tt; ! mo .bind A B t  ≃  ! mo .bind A B { do t <- ! tt; ! t }
```

Both sides still await a continuation of type `Thk (A -> M B)`.
If `! tt` prints a marker, moving it inside the thunk must preserve when and how often the marker appears.
This requirement concerns the first argument.
The continuation can still be skipped on failure or invoked for several search results.

The [tests for all four laws](../../../../../lib/tests/effects/effect-law-suite.zy) compare answers and effect traces.
The [counterexamples](../../../../../lib/tests/effects/effect-law-counterexamples.zy) show how duplicating
a computation can preserve its answer while changing its trace.

## Algebra Laws

An algebra sequences an `M` computation into a fixed computation type `R : CType`.
For the same `mo`, every `alg : Thk (Algebra M R)` must satisfy the three laws
in [§5.1 of the paper](https://arxiv.org/html/2502.15031v2#S5.SS1).
Keep the inputs above and take `k : Thk (A -> R)` and `h : Thk (B -> R)`.

```text
-- Left unit
! alg A { ! mo .return A a } k  ≃  ! k a

-- Associativity
! alg B { ! mo .bind A B t f } h
  ≃ ! alg A t { fn x => ! alg B { ! f x } h }

-- Linearity
do t <- ! tt; ! alg A t  ≃  ! alg A { do t <- ! tt; ! t }
```

There is no separate right unit law for an arbitrary `R`.
The monad supplies `.return` into `M A`, whereas the algebra needs a continuation into `R`.
When `R` is `M B`, the free algebra uses `! mo .bind A B` for each `A`.
For that algebra, the monad’s right unit law applies when `A` and `B` coincide.

## Packed Effect Instances

An effect-polymorphic client needs a carrier, its monad dictionary, and operations at that same carrier.
The [effect library](../../../../../lib/std/effect) separates carrier-indexed operations
from existential packing so several effects can share one carrier.
`IState S M` contains `state : Thk (MonadState S M)`; `IException E M` contains `exception : Thk (MonadThrow E M)`
and a `catch` operation at `M`.
Neither operation bundle introduces a carrier or a monad dictionary of its own.

The carrier and its required dictionary form one packed argument.
The shared `MonadInstance` interface carries the dictionary as its unnamed payload,
without additional effect operations:

```zydeco
exists (M : VType -> CType) . Thk (Monad M)
```

`WithMonad I` packs one leading positional witness `M : VType -> CType`,
a named `monad : Thk (Monad M)` dictionary, and an operation payload of type `I M`.
Standalone clients use `WithMonad (IState S)` or `WithMonad (IException E)`.
The combined signature `IStateExn S E` composes the operation bundles before packing them:

```zydeco
WithMonad <| fn (M : VType -> CType) =>
  IState S M * IException E M
```

Both bundles therefore use the same `M` and the surrounding packed value's single monad dictionary.
A product of independently packed interfaces would instead introduce independent witnesses.
Packing enforces carrier agreement.
The packed dictionary must still satisfy the [monad laws](#relative-monad-laws).

A client whose result uses that carrier has a
[witness-dependent signature](../../../language/src/polymorphism-and-packed-values.md#universal-polymorphism-and-dependent-classifiers),
such as `pi ((M, _) : WithMonad (IState Int)) . M Int`. Its parameter pattern opens the carrier and operation payload
once; repacking `(M, ops)` forwards the same witness to other clients. The packed boundary is an ordinary library
interface. An adapter inside the client supplies the carrier, monad dictionary, and operations to the curried interface
generated by [`@[monadic]`](../../../language/src/translations/monadic-blocks.md).

Each concrete `instance` value function exposes a manifest carrier equation.
Open that result and explicitly reconstruct the argument expected by an abstract instance signature:
`let (M, ops) = instance Int in ! client (M, ops)`.
This keeps the concrete equation available to the caller's runner while the client sees only its declared operations.
The generic helpers `modify`, `raise`, and `catch` use these packed boundaries;
the runners observe the concrete carriers and remain outside the effect interfaces.
The [library walkthrough](../../../../tutorial/zydeco-guide.md#10-capability-dictionaries) shows a complete adapter.

The operation interfaces leave effect interaction to the chosen carrier and handlers.
The [State and Exception composition contract](transformers-and-instances.md#state-and-exception-composition)
specifies the standard combined instance and contrasts it with a state-preserving failure stack.
