# Shared SPSLow call layout

## Decision

Put the sequence of words passed to a block in `zydeco_stackir::low`.
Compute the saved environment and its entry bindings together.
Cranelift and Wasm must consume that same decision for a given program and policy.
The two emitters keep their instruction selectors, storage and calling conventions.
The interpreter remains an independent runtime oracle.

In `67ae970a`, `full` Collatz at 500,000 uses just seven live Wasm stack words yet allocates
[12,000,000 bytes of capture tuples](../evaluations/2026-12-18-wasm-memory/README.md#live-stack-and-remaining-heap).
Cranelift already knows how to pass those fields on the stack.
The [CLI](../../cli/src/compile.rs) only passes the scalar boxing choice to Wasm.
Copying the native optimization into Wasm would leave two implementations of which fields to send,
in which order, and how many words to pop.

The first change covers stack prefixes, entry bindings and continuation captures. Keep SPSLow syntax, its
[logical entry contracts](../references/compiler/src/closure-conversion/word-contracts-and-protocols.md#word-entry-contracts)
and `zir` output unchanged. A read-only view keeps the existing IDs and source locations. A second lowered tree would
duplicate traversal and validation for a choice that only affects word transport. General product and closure unboxing,
constructor inlining and heap reclamation can ship independently.

## Word agreement

Write the top of the stack on the left. Let `S` be an arbitrary caller suffix, `k` the continuation code,
`r` the returned value and `E` the sequence chosen for the saved environment.
Each letter in brackets denotes one machine word.
Captured fields retain their ordinary value representation, including a single pointer for a nested product.

```text
install(k, E, S)      = [k] ++ E ++ S
open([k] ++ E ++ S)   = (k, E ++ S)
resume(k, r, E ++ S)  = enter(k, [r] ++ E ++ S)
```

For every admissible `S`, entering `k` must bind `r` and the original captures in order, leaving exactly `S`.
The proof is local. The ordinary encoding pops one environment word and binds the outer pattern.
The empty encoding has no bindings.
In the expanded encoding, field `i` meets exactly the same pattern as projection `i` of the boxed tuple.
In each case the emitter pops `1 + len(E)` words after resumption.
Opening or forwarding an opaque continuation moves only its code and preserves the entire residual stack.
A returning host call observes the same law.
Save the code before reusing its slot for `r`.

| Boundary | Prefix in pop order | Rule |
| --- | --- | --- |
| Closure call | `[environment]` | Follow with the ordinary argument and tag stack. |
| Continuation with an ordinary environment | `[r, environment]` | This includes a single capture and the `Boxed` unit word. |
| Selected empty environment | `[r]` | Omit the matching `Triv` value and pattern. |
| Selected product of width `n ≥ 2` | `[r, v0, …, v(n−1)]` | Bind field pattern `i` to value `i`. |
| Root or closed procedure label | `[]` | The body consumes its own argument stack. |

For two captures `x, y`, installation evaluates `k, x, y` once in that order and pushes `y, x, k`.
After the return the entry pops `r, x, y`.
A swapped pair would preserve depth but change the program.
For a `Jump`, evaluate the explicit [entry argument](../../lang/stackir/src/low/entry.rs),
then the syntactic stack prefix, then the target.
Reverse only the physical pushes of the prefix and argument.
Keep evaluated words live across later allocations.
`JumpLabel` contributes no administrative word.

## Evidence and failure rules

Reuse [local unboxing](../../lang/stackir/src/low/unbox.rs) at `mark_continuation`.
Allow a change of width only for a literal continuation `Block` in a `ContinuationPackage`
with a leading `Arg(environment, rest)` in its residual.
Require matching `Triv` nodes or matching outer `VCons` arities of at least two,
and acceptance of the existing `DirectProduct` opportunity by the selected policy.
The [converter](../../lang/stackir/src/low/convert.rs) already sends a single capture directly.

The [single-occurrence check](../../lang/stackir/src/low/check.rs) identifies the unique literal producer.
A block can also name itself. Keep an ordinary environment if its label occurs as a value in the body.
A self jump could supply an independent environment.
During the existing [use traversal](../../lang/stackir/src/low/traverse.rs),
record references to active block labels separately before `VarUses` discards them.
Preserve the existing escape classification for variables.
The [converter](../../lang/stackir/src/low/convert/fold.rs) creates a fresh continuation label after lowering the body.
An unknown but valid shape or a policy refusal keeps the existing word.
A reopened code value must carry its original suffix through aliases and repackaging.
Never infer an environment from that suffix.

Store each selected pair in `LocalUnboxing`.
Replace the independent public `continuation_values` and `continuation_patterns` sets with one private table.
Index the same row by environment `ValueId` at the producer and `VPatId` at the consumer.
Keep the package `StackId`, literal code ID, outer value and pattern IDs and ordered pairs of field IDs.
An empty row means zero words. Absence means one word.
`CellCounts` looks up the outer value. Only an eliminated product saves a cell.
Preserve policy query order and query each opportunity once.
The emitter cannot independently select one side or retry a rejected plan with another policy.

## SPSLow interface

Add `CallLayout` in `zydeco_stackir::low::layout`.
Its lifetime ties the frozen program to its analysis. Each [native module plan](../../lang/cranelift/src/plan.rs)
and [Wasm module plan](../../lang/wasm-sps/src/emit.rs) owns one layout.
Rebuild it on policy changes. Construct `LocalUnboxing::with_policy` once per plan.
Keep `ScalarPlans` on `policy.scalar_boxing()`.
The layout contains no target instructions, pointer widths, addresses or runtime state.

```text
enum StackWord { Value(ValueId), Tag(DtorIdx) }

CallLayout::new(&'p SpsLowProgram, &dyn RepresentationPolicy) -> Result<CallLayout<'p>, LayoutError>
layout.stack(StackId)                -> Iterator<StackWord>
layout.entry(EntryParameters)        -> Iterator<(EntryRole, VPatId)>
layout.peel_args(StackId, usize)     -> (Vec<ValueId>, StackId)
layout.unboxing()                    -> &LocalUnboxing
layout.into_unboxing()               -> LocalUnboxing
```

- `stack` follows the explicit prefix to `Stack::Var`, which denotes an opaque suffix.
  Yield one value per ordinary argument, one destructor index per tag and the code before a package’s residual.
  At a selected residual, yield its field values instead of the environment word, then continue with `rest`.
  Starting at the residual itself must work for a direct `OpenContinuation` that already saved the code.
- `entry` starts from `EntryParameters::words()`.
  Only the selected continuation environment expands, yielding one `Environment` binding per field.
  Keep the result, closure environment and all ordinary arguments intact even if their values are products.
  Both views use the same row in the same order.
- `peel_args` returns up to the given limit of consecutive syntactic arguments and the unconsumed stack ID.
  Stop before a tag, package, selected residual or ambient stack.
  A flattened field is never a label argument.
- The two unboxing accessors serve the existing native value emitter and `run_with_unboxing` result.
  Keep the general value decisions available to native lowering.
  Wasm may count savings only for layouts it emits.

Use an iterative cursor over the arena and the current field slice.
A walk takes linear time in the visited nodes and emitted fields, with constant cursor space.
Avoid caching a vector for every suffix. A target may buffer one prefix for reverse stores.
Iterate over the immutable plan separately from mutable emission state.

[Entry validation](../../lang/stackir/src/low/contracts.rs) precedes physical selection.
Wrong kinds, missing environments, incompatible known arities
and mixed openings retain their existing `EntryContractError`s.
Check the selected rows before emission, including in release builds. A duplicate key,
mismatched producer or missing partner yields a `LayoutError` identifying the package and entry pattern.
Propagate it through both `EmitError` types before writing an object.
This check compares IDs and field order with the frozen syntax without invoking the policy again.

## Branches to delete

Switch the consumers and delete the corresponding old paths in the same change.
`Boxed` remains the explicit control policy. Remove `with_scalar_boxing` from the Wasm Rust API
and change its caller to `with_representation(RepresentationStrategy)`, defaulting to `Local` as on native.
No new flag is needed.

| Existing site | Delete | Replacement and retained work |
| --- | --- | --- |
| [Native `emit_case`](../../lang/cranelift/src/lower.rs) | `continuation_patterns` test and `Triv` / `VCons` dispatch | Pop and bind once per `entry` item. |
| [Native `emit_stack` and `emit_jump`](../../lang/cranelift/src/lower.rs) | Private `StackFrame`, `collect_stack_frames` and its `continuation_values` expansion | Evaluate `stack` items with rooted temporaries. Retain capacity checks, reverse stores and indirect calls. |
| [Native `emit_jump_to_block`](../../lang/cranelift/src/lower.rs) and [scalar analysis](../../lang/cranelift/src/raw_scalars.rs) | The two prefix loops, including `peel_syntactic_args` | Use `peel_args` with the same limit. Keep shortfall handling, raw parameter selection and tag dispatch native. |
| [Native liveness](../../lang/cranelift/src/liveness.rs) and [scalar analysis](../../lang/cranelift/src/raw_scalars.rs) | Stack syntax switches in `collect_stack_uses` and `visit_escaping_stack` | Visit the `Value` items. Keep dataflow, raw exclusions and safepoint spills. |
| [Wasm `CaseNodeCollector` and `LocalPlan`](../../lang/wasm-sps/src/emit.rs) | `visit_stack` worklist, stack visited set and logical entry enumeration | Visit `stack` values and `entry` patterns. Reserve locals for fields actually emitted. |
| [Wasm `CaseEncoder`](../../lang/wasm-sps/src/emit.rs) | Recursive four-arm `emit_stack` and one-pop-per-logical-parameter loop in `encode` | Evaluate `stack` items in order, push in reverse and consume `entry` patterns. Keep depth updates, tag encoding and tail calls. |

Both native analyses must read `entry` too. Keep `eval_open_continuation` on the residual view
and retain the `eval_let_arg` shortcut only for a single ordinary argument over the ambient stack.
A Wasm prefix of length `m` can leave the `m` words on the operand stack,
load the current depth once and emit `m` pushes.
This preserves the existing call ABI and avoids recursion in the compiler.

Logical traversal, formatting, validation and free-variable analysis continue to see the original tree.
Escaping values still need general product construction, `emit_pattern`, `emit_open_closure` and constructor handling.
When the implementation lands,
update the [representation](../references/compiler/src/representation-and-scalar-regions.md#policy-selection),
[native](../references/compiler/src/native-emission.md) and [Wasm](../references/compiler/src/webassembly.md) accounts
and retire this part of the proposal.

## Host boundary

A separate mechanical change can remove the duplicate [Wasm `HostCallKind`](../../lang/wasm-sps/src/host.rs)
and its conversion in `ModulePlan::new`.
Use the existing [ABI mode](../../lang/abi/src/host.rs) and [builtin metadata](../../lang/abi/src/builtin.rs)
for both declarations and calls.
Replace [ClifHostTransfer](../../lang/machine/src/clif.rs) and [WasmHostTransfer](../../lang/host/src/wasm.rs)
with one `#[repr(C)] HostTransfer<W>` in `zydeco-machine`.
Use `usize` on 64-bit native targets and `u64` on wasm32.
Name the fields `arity`, `closure`, `first`, `second`.
Derive offsets as for [closures](../../lang/machine/src/closure.rs).
Retain the native VM context base and Wasm’s returned `i32` pointer.
Test relative offsets `0, 8, 16, 24`, control arities zero through two
and the pop order `[closure environment, first?, second?]`.
The [native host call](../../lang/cranelift/src/externs.rs) and Wasm still implement their own loads and branches.
These ABI details do not enter `CallLayout` or gate its adoption.

## Acceptance

Land the discriminating regressions with the shared implementation and both consumers.
Replace the previous implementations outright. Use `67ae970a` for comparison.
No runtime switch or compatibility adapter remains.

| Check | Positive case | Counterexample or failure to detect |
| --- | --- | --- |
| Layout | Compare exact sequences for zero, one and three distinct captures, a nested pair, a tag and a caller sentinel. | Swap two fields, drop the result, or consume the sentinel. Reject a corrupted row before emission. |
| Provenance | Direct package, indirect reopening and forwarding with the same suffix. | Preserve the [existing failures](../../lang/stackir/src/low/contracts/tests.rs) for a different opening, missing environment or wrong entry kind. A self-reference or unknown valid shape keeps the ordinary layout. |
| Policy | Replan the same program under `Boxed`, `Direct`, `Local` and `Shared`. Query a recording policy once per eligible pair. | A refusal keeps both halves boxed. A product in a user argument or result must remain one word. |
| Consumers | Compare collected locals, live definitions and emitted operands. Exercise a peeled label followed by a continuation and a shortfall. | Peeling must never reinterpret an environment field as a raw label parameter. Force collection between field evaluations and check live roots. |
| Execution | Compare exact stdout, exit status and language failure category with fixed expectations and the interpreter. | Use distinct noncommuting captures, failure between effects, a nested return, and stack growth followed by reuse. |

At a minimum, return `r + 10*x + 100*y` with `r = 3`, `x = 4`, `y = 5`.
Feed the values at run time. Require `543` and check a distinct caller value after resumption.
Reversing the fields would yield `453`.
Use `full`, `br` and `dup` with default passes and with `none` on the small execution fixtures.
Exercise both compiled targets under each policy.
Include a 16,384-node spine on a small compiler stack.
Run the [Wasm workload checker](../evaluations/2026-12-18-wasm-memory/check.py) in live mode as shown below.
Require all 108 outputs. The archived allocation probes apply to their original revisions only.
Check capture cells separately from live stack words.
Flattening can increase the latter.
The two stream workloads still allocate ordinary heap values, so this change gives no bounded-space guarantee for them.

### Space regression

At `67ae970a` on Wasmtime 51.0.1 the two unrestricted runs below both print `62134795`.
Their modules are byte-identical. The final run exits 134 with a failed 65,536-byte allocation.
After the change, the final run must exit zero and print the same line under 8 MiB.
In a test build, classify allocations by the original `ContinuationPackage` environment ID before planning.
Count those sites at run time separately from field allocations, including when the policy declines expansion.
Require zero for `local` on this input and a materialized tuple for `boxed`.
A future boxed implementation may fit the budget.

```sh
set -eu
cargo build --locked --release --bin zydeco
mkdir -p target
out=$(mktemp -d "$PWD/target/layout-design.XXXXXXXX")
src=bench/suites/tail-control/collatz-parity/codata.zy
for policy in boxed local; do
  target/release/zydeco build "$src" -t wasm-sps --sps-fragment full --verify-passes \
    --representation "$policy" --build-dir "$out/$policy"
  wasm="$out/$policy/codata.sps.wasm"
  wasmtime run -W tail-call=y -- "$wasm" 500000
done
python3 docs/evaluations/2026-12-18-wasm-memory/check.py "$out" target/release/zydeco
wasmtime run -W tail-call=y -W max-memory-size=8388608 -- "$out/local/codata.sps.wasm" 500000
```

Extend the [portable memory cap test](../../cli/tests/execution.rs) to exercise the same input on either WASI runner.
Keep the [stack growth test](../../cli/tests/passes.rs) independent of the shallow Collatz loop.
The existing focused checks run from the repository root.

```sh
cargo test --locked -p zydeco-stackir --lib low::
cargo test --locked -p zydeco-cranelift --lib
cargo test --locked -p zydeco-cranelift --test native_exec
cargo test --locked -p zydeco-wasm-sps --lib
cargo test --locked -p zydeco-cli --test representation
cargo test --locked -p zydeco-cli --test execution wasm_sps_reuses_consumed_frames
cargo test --locked -p zydeco-cli --test passes wasm_preserves_live_continuations
cargo test --locked -p zydeco-tests --test suite -- representation_policies:: stack_protocols:: native_gc::
```
