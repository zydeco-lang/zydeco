# M6.8 code references and GC root maps

- Status: in-progress
- Reviewed: 2026-12-26 on `boost` at `bc54de0c624401cb7d1d17f5818eaaa202e547b8`
- Scope: identity, numeric operand and closure opening regressions complete.
  Other boundaries remain open.

## Code at data uses after `f13c6824`

The entry verifier now records known code by value occurrence.
Numeric consumers and `OpenClosure` reject bare closure or continuation code even under matching protocol hints.
Explicit label arguments carry the requirement back to known producers through copies and cycles.
Opaque inputs remain admissible.
[Paired regressions](../../lang/stackir/src/low/protocols/tests/arguments/code.rs) cover direct use,
aliases, stack pops, mixed and recursive edges, opened code and recursive self packaging.
The branch-localization test previously forced a fallback integer.
It now forces an ambient argument and still asserts that shadowing prevents copying the captured closure.

Dev and release produce identical traces. Of the 46 original fixtures, 17 are rejected.
`sub-block`, `sub-alias`, `open-bare`, `open-alias` and `forward-bare` now report `CodeAsData`.
`forward-int` and `forward-pair-cont` now report `Value` at the offending argument.
The 29 accepted cases still pass all four policies in both emitters and Wasm validation.
The 36 fixtures unaffected by either repair match the original logs byte for byte.
The three identity diagnostics are unchanged.

Both profiles passed 358 focused tests each, covering StackIR, native and Wasm emission,
GC, stack protocols, callback returns and representation policies.
With `--verify-passes`, all 32 native and Wasm executions of the two recursive fixtures agreed with the interpreter.

## Identity repair after `5d213e77`

The [three regression pairs](../../lang/stackir/src/low/check/identity.rs) reproduced the failures in dev and release.
Public construction and explicit validation now check label declarations across the entire arena,
matching the scope of case collection.
`root-collision` and `collision` return `LabelValueConflict` with the label and binding pattern.
`detached-dup` returns `DuplicateLabel` with the conflicting ID.
Recursive reads of the block label and distinct aliases remain valid.
The release compiler still trusts internal `from_pass` output unless verification is requested.

The 46 saved fixtures now yield ten rejections and 36 successes per profile.
Only the three collision outcomes changed.
The other 43 traces matched the original logs byte for byte.
All 353 focused tests per profile passed, covering the StackIR, Cranelift and Wasm libraries, native execution,
host GC, source GC, stack protocols, representation policies and callback returns.
With `--verify-passes`, 32 native and Wasm runs of the closed-label
and representation-policy fixtures matched the interpreter across both profiles and all four policies.
No malformed program was executed.

## Original findings at `bc54de0c`

A value and label could share a `DefId` in a publicly validated `SpsLowProgram`.
This could suppress a live native root or redirect a call in either backend.
The probes construct `Duplicating` IR by hand. Reachability from well-typed source is unproven.
No malformed artifact was executed.

### Missing native root

`root-ok` binds a pair `x = (7:Int, 7:Int)` around a local label `j`.
The true branch of `7 == 7` allocates an `Int64(88)` box before constructing `(x, ())`.
The other branch jumps to `j`. `root-collision` changes only the label ID to `x`.
`root-dead` keeps distinct IDs and replaces the use with unit.

At the intervening allocation (`CompuId(3)`), all four policies give the same result.

| Fixture | Live bindings + temporary words | Native slow path |
| --- | --- | --- |
| `root-ok` | 1 + 0 | Spills the pair, publishes length 1 and reloads it into the merge block. |
| `root-collision` | 0 + 0 | Passes a null pointer and zero length, then uses the original pair pointer. |
| `root-dead` | 0 + 0 | No subsequent use of the pair requires a root. |

The [validator](../../lang/stackir/src/low/check.rs) tracks label uniqueness separately from value bindings.
In [liveness](../../lang/cranelift/src/liveness.rs) `intern_def` skips local labels
before consulting existing value indices.
Once the local label is seen, the later use of `x` disappears.
The [slow path](../../lang/cranelift/src/lower.rs) spills and reloads only the selected roots.
In the collision trace, `v9` still supplies the next pair after the slow call.
A collection there could leave a stale pointer.
The probe shows an omitted root in pre-codegen IR, without demonstrating a runtime failure.

### Dispatch changes in both backends

- `alias` binds a closure block to a fresh variable and calls it.
  `collision` gives the variable the ID of a separate continuation block.
  The entry check follows the binding. Native and Wasm resolve a case label first.
  Under `Local`, the target changes from closure case 1 to continuation case 2 (`u0:1`
  to `u0:2`, Wasm code word 3 to 5).
  Only the closure environment is supplied.
- `detached-ok` adds an unreachable closed label to the arena.
  `detached-dup` gives it the reachable closure block’s ID.
  Validation walks the root, while the [native planner](../../lang/cranelift/src/plan.rs)
  and [Wasm planner](../../lang/wasm-sps/src/emit.rs) collect cases from the whole arena.
  The duplicate changes the same target numbers, this time selecting the closed label.
  Native sorts equal IDs unstably, so a particular winner cannot be relied on.
- `dup-var` and `distinct-var` both pass.
  The duplicate binder on a sibling branch alone showed no native target change in this fixture.
  Keep it separate from the demonstrated label collisions.

### Code and data at typed uses

The [entry checks](../../lang/stackir/src/low/contracts.rs) track code provenance.
The [protocol checker](../../lang/stackir/src/low/protocols.rs) gives a bare block code evidence
but an unknown value protocol.
It also starts undeclared label bodies with an unknown stack.
The following probes distinguish concrete contradictions from genuinely opaque inputs.

| Control | Also accepted | Observation |
| --- | --- | --- |
| `sub-value` | `sub-block`, `sub-alias` | `Int64` subtraction decodes a code word as a box. Native loads through `func_addr` and Wasm loads through the wrapped code word. |
| `open-good`, `open-alias-ok` | `open-bare`, `open-alias` | Opening a bare block reads closure fields at offsets 0 and 8. |
| `env-product` | `env-int` | A one-field product pattern receives tagged `Int(7)` (word 15). A separate dev trace of the callee shows a field load through that word. |
| `forward-good` | `forward-int`, `forward-bare`, `forward-pair-cont` | A local jump and `LetArg` hide the input to `OpenClosure`, including an ordinary pair containing continuation code. |
| `join-cont` | `join-arg`, `join-tag`, `join-pair` | `OpenContinuation` after a local jump consumes an integer, tag or closure block as return code. `join-pair` supplies a bare block despite its name. |
| `ext-ok` | `ext-unit`, `ext-tag`, `ext-block` | After the character argument, `CharCodepoint` uses the next word as return code. |

`join-unknown` and `ext-opaque` supply an ambient suffix.
Their acceptance alone shows no contradiction.
The [word-entry reference](../../docs/references/compiler/src/closure-conversion/word-contracts-and-protocols.md)
explicitly leaves dynamic shapes and external signatures to upstream checks.
Strengthening these boundaries is a proposal.
Wasm validation establishes instruction typing but cannot distinguish the roles of `i64` words.

### Conservative roots

`alias-live` spills one code binding. `open-live` keeps the environment and code across allocation.
`stored-open` retains one package under `Boxed`, `Direct` and `Local`, and two bindings under `Shared`.
`tag` and `cont-temp` each spill one temporary. The [collector](../../lang/host/src/gc.rs) ignores odd immediates
and addresses outside managed space, including native code.
These extra words alone show no invalid tracing.
`raw-live` retains the box under `Boxed` and excludes the raw scalar under the three optimized policies.
Keep the [root publication and reload rules](../../docs/references/compiler/src/native-runtime.md#managed-allocation).

## Original verification at `bc54de0c`

Rust 1.100.0, `aarch64-apple-darwin`, locked offline builds.
The saved harness calls the public native and Wasm emitters and validates every Wasm module.
Its ten copied native modules matched the reviewed revision after excluding the fixture driver and two print statements.
The harness prints native case 0 under all four policies and selected Wasm instructions under `Local`.
A separate temporary run printed all native cases to confirm the callee identities and `env-int` load.
Original scratch files were preserved.

Each profile ran 46 fixtures. Seven failed at construction as expected.
`direct-cont` and `open-cont` failed entry kind, `direct-data` failed code provenance,
`env-unit` failed environment arity, and `sub-unit`, `open-int` and `open-pair-cont` failed value protocols.
The other 39 passed explicit validation and both emitters under `Boxed`, `Direct`,
`Local` and `Shared` (156 fixture-policy pairs per profile).
Both fresh logs matched both saved logs byte for byte.
SHA-256 was `eaf1b9cf28141a28d8e24cba9edb2c6ae36e6c09d982ba1f0ffd7e3ca801a4cd`.

Replay at `bc54de0c` from the repository root with the original untracked scratch directory.
On the repaired revision, compare the two new logs to each other and expect the ten additional rejections above.
The fixtures and driver occupy lines 220–281 of `scratch/main.rs`.
The two trace points are in `scratch/lower.rs` (`live_root_variables`) and `scratch/module.rs`
(before `define_function`).
Use a copy to preserve the logs.
For a different revision, refresh the instrumented modules before interpreting native traces.

```sh
set -e
src=tasks/2026-12-26-code-reference-root-review/scratch
out=$(mktemp -d)
cp -R "$src"/*.rs "$src/plan" "$src/build.py" "$out/"
python3 "$out/build.py" dev release
for profile in dev release; do cmp "$src/$profile.log" "$out/$profile.log"; done
```

Focused tests passed in both profiles (155 per profile, 310 executions), including forced relocation,
wide captures, closure and string collection, and interpreter/native/Wasm policy comparisons.
The full workspace suite was outside scope.

```sh
set -e
for profile in dev release; do
  review_test() { cargo test --locked --offline --profile "$profile" "$@"; }
  review_test -p zydeco-stackir --lib -- low::check::tests low::contracts::tests low::protocols::tests low::layout::tests
  review_test -p zydeco-cranelift --lib
  review_test -p zydeco-cranelift --test interprocedural_exec --test native_exec
  review_test -p zydeco-wasm-sps --lib
  review_test -p zydeco-host --lib -- gc::tests
  review_test -p zydeco-tests --test suite -- native_gc:: representation_policies::
done
```

## Remaining work

1. Check known environment shapes at entry binding and explicit prefixes at `OpenContinuation`.
   Preserve opening identity, opaque suffixes and existing rejection diagnostics.
   Review returning host calls separately by signature.
2. Independently check live managed bindings and temporaries at allocation and reification, including slow-path reloads.
   Pair a forced moving collection on valid IR with a deliberately incomplete root set in a verifier test.
   Preserve opaque payload exclusion, stack relocation and the existing ABI.
   Keep malformed cases emission-only.
3. Check whether compiler passes can produce these shapes using valid sources and `--verify-passes` in both profiles.
   Public `try_new` and `validate` run in both profiles.
   Internal release `from_pass` trusts its producer.
