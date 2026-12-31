# C7. Linking and the Reference Interpreter

Static elaboration in `zydeco-statics` erases types and witnesses, resolves structural projections
and tags, and produces a self-contained [`CoreProgram`](../../../../lang/ir/src/syntax.rs)
alongside any validated `BuiltinPackagePlan`.
Builtins materialize lazily from each `BuiltinPackagePlan` supplied via `Runtime::with_packages`,
while foreign declarations remain checked call plans until their runtime loader is used.
The interpreter depends directly on `zydeco-ir` and `zydeco-syntax` rather than surface or statics arenas.

[Runtime syntax](../../../../lang/dynamics/src/syntax.rs) defines semantic values (`SemValue`),
persistent lexical environments (`env::EvalEnv` keyed by `zydeco_ir::VarId`), suspended thunks, and continuation state.
The [stepper](../../../../lang/dynamics/src/eval.rs) (`Runtime`) borrows `&CoreProgram` directly to evaluate values,
force thunks, consume arguments and destructor observations, match data, and resume return continuations.
A thunk captures its lexical environment; `fix` supplies explicit computation recursion.
No backend-specific demand or frame optimization changes this reference evaluation path.

The interpreter uses Rust representations for values and host resources rather than the native tagged heap.
Its allocation behavior therefore does not predict native or Wasm costs.
The runtime borrows its input, output, error, and argument interfaces from the caller;
CLI runs use process streams, while tests and the REPL supply captured streams.
`ProgKont` distinguishes continuation outcomes, exit status, and runtime errors.
An executable failure is reported at this boundary rather than silently retried on another target.

## Access and Limits

The streams and arguments of an evaluation belong to its [`Host`](../../../../lang/dynamics/src/host.rs),
together with what the program may reach and how much it may take.
By default, a program can do everything that the user who runs it can do, for as long as it wants.
`HostAccess::Isolated` refuses files, raw addresses, and foreign functions before they act,
for a caller that runs programs which nobody asked to run.
`Limits` bounds the steps, one for each computation entered, and the cells: the closures,
constructors, product items, and stack frames that the program makes, and the variables that its patterns bind.
The step that turns bytes into a text checks all of them, so it takes cells for their number as well.
An evaluation that its host stops ends with a `RuntimeError` that names the reason.
It says nothing about how the program would have ended.

## Stack Programs

Passes and closure conversion rewrite SPS and SPSLow, so running Core cannot show whether they preserve behavior.
The [stack machine](../../../../lang/dynamics/src/stack.rs) evaluates both languages directly.
It implements the forms that they share once, and `Executable` supplies the forms of each phase:
SPS closures and continuations keep the environment they were written in, while SPSLow enters closed blocks
with the environment from their package.

The ambient stack `•` is one vector of frames.
A program consumes `•` exactly once on each path, and a closure receives its stack when it is called.
Two terms therefore never share a stack, and evaluating a stack expression can push its frames onto the ambient one.
Semantic values, host operations, and foreign calls are those of the reference interpreter,
so every difference between two evaluations comes from the programs.
[Generated programs](../../../../lang/tests/tests/m5_differential_cbpv.rs)
and [library programs](../../../../lang/tests/tests/suite/stack_machine.rs) must behave the same in all three languages.

The [dynamics guide](../../../../lang/dynamics/src/README.md) maps runtime modules.
[C14](builtins-and-foreign-calls.md) owns shared host roles and call plans;
[L6](../../language/src/computations-and-control.md) owns source dynamics.
Source regressions and runtime parity tests use the interpreter as one observable execution surface.
