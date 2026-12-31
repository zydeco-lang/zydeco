# Contributing

Build the CLI, make a focused change, then test, format, and document it.
Run the commands below from the repository root.
For language and CLI usage, start with the [quick start](README.md#quick-start) and [CLI guide](cli/README.md).

## Build the CLI

Install the Rust toolchain required by [Cargo.toml](Cargo.toml), with `rustfmt` and `clippy`.
On Unix, building the interpreter also requires a C toolchain and `make` for bundled libffi.

```sh
cargo build --bin zydeco
cargo run --bin zydeco -- --help
```

Add `--release` to build `target/release/zydeco`, or install with `cargo install --path cli`.
The [CLI guide](cli/README.md#build-artifacts) lists native and WebAssembly tool requirements.
For editor work, follow the [Cajun guide](editor/README.md)
or [Tree-sitter development workflow](editor/tree-sitter-zydeco/README.md#development).

## Make a Change

Use the [repository map](DESIGN.md#repository-layout) to locate the implementation
and the [references](docs/references/README.md) to find its contract.
Follow the [project guidelines](AGENTS.md) for compiler conventions and the applicable workspace rules.
Compiler pass changes should follow the shared
[traversal](docs/references/compiler/src/compiler-data.md#choosing-and-composing-traversals)
and [resumable execution](docs/references/compiler/src/compiler-data.md#resumable-folder-execution) guidance.

Retain bug reproducers as regression tests.
When changing validation, pair accepted inputs with rejected counterparts and assert the intended error.
Update affected callers and documentation with the implementation.

After changing command-line options, regenerate the tracked [shell completions](cli/completions):

```sh
ZYDECO_UPDATE_COMPLETIONS=1 cargo test -p zydeco-cli --lib completions
```

## Run Tests

While iterating, select the affected crate, integration target, or fixture:

```sh
cargo test -p zydeco-surface --lib
cargo test -p zydeco-statics --test foreign
cargo test -p zydeco-tests --test cases -- literal-pattern/
```

Use [source cases](lang/tests/cases/README.md) for individual language behaviors.
Put whole-program regressions under `lib/tests/` and register them in `lang/tests/tests/suite/`; the
[test harness reference](docs/references/compiler/src/validation-and-extending.md#source-fixtures-and-runtime-oracles)
explains backend coverage, I/O assertions, and source templates.
Native tests need the [native toolchain](cli/README.md#native-executables).
WebAssembly linking needs the `wasm32-wasip1` Rust target (`rustup target add wasm32-wasip1`),
and WASI tests use `wasmtime` (`WASMTIME` selects its executable, falling back to Node.js 24 `node:wasi` via `NODE`).

CI runs the full workspace suite and doctests separately:

```sh
cargo test-all --release
cargo test-doc-all --release
```

[.cargo/config.toml](.cargo/config.toml) defines the aliases;
the [CI workflow](.github/workflows/rust.yml) records tool setup and checks.
[AGENTS.md](AGENTS.md#validation-and-formatting) governs test selection for automated work.

To reproduce the [installation check](.github/scripts/check-installed.py) on Ubuntu,
run `python3 .github/scripts/check-installed.py`.
It installs the CLI and TUI from a temporary copy of `HEAD` and builds the test executables
in the same Cargo target directory using the development profile.
After moving the copy away, it runs the quick start without a project, checks named packages,
and runs a standard library test with the installed CLI.
It also runs the headless TUI suite and selected session and CLI regressions.

### Verify Continuation Layouts

For [shared call layout](docs/references/compiler/src/representation-and-scalar-regions.md#shared-call-layout) changes,
check forged recursive layouts in both profiles.
The backend tests cover native captures across collection, Wasm operand order and execution
under each representation policy.

```sh
cargo test -p zydeco-stackir --lib -- low::layout::tests low::contracts::tests
cargo test --release -p zydeco-stackir --lib -- low::layout::tests
cargo test -p zydeco-cranelift --lib -- peeled_parameters_and_live_captures
cargo test -p zydeco-cranelift --test native_exec -- capture_temporaries_survive_collection_between_fields
cargo test -p zydeco-wasm-sps --lib -- capture_locals_and_emitted_operands
cargo test -p zydeco-tests --test suite -- representation_policies:: instantiated_recursive
```

The layout tests above also check
[constructor returns](docs/references/compiler/src/representation-and-scalar-regions.md#constructor-results-from-callbacks).
Verify callback transfers and runtime failures in both profiles with these additional commands.

```sh
for profile in dev release; do
    cargo test --profile "$profile" -p zydeco-wasm-sps --lib -- callback_constructor_return only_a_nonrecursive_wrapper
    cargo test --profile "$profile" -p zydeco-tests --test suite -- \
        callback_constructor_return shared_callback_returns callback_payload_and_partial_match_failure
    cargo test --profile "$profile" -p zydeco-cranelift --test native_exec -- \
        nullary_and_payload_constructors_and_cocase_dispatch
done
```

### Verify Closed-Label Arguments

Check
[closed-label argument transport](docs/references/compiler/src/representation-and-scalar-regions.md#closed-label-arguments)
with unary products and words, pairs and separate arguments, uncalled and recursive callers, forged plans, forced
collection and live continuation captures.

```sh
set -e
for profile in dev release; do
    cargo test --locked --offline --profile "$profile" -p zydeco-stackir --lib -- low::layout::tests
    cargo test --locked --offline --profile "$profile" -p zydeco-cranelift --lib -- closed_label
    cargo test --locked --offline --profile "$profile" -p zydeco-cranelift --test interprocedural_exec
    cargo test --locked --offline --profile "$profile" -p zydeco-wasm-sps --lib -- closed_label
    cargo test --locked --offline --profile "$profile" -p zydeco-tests --test suite -- \
        dynamic_argument_stacks_and_returned_workers closed_label_calls_preserve_arguments_and_live_suffix
done
```

### Verify Physical Block Entries

Run the [block entry checks](docs/references/compiler/src/representation-and-scalar-regions.md#physical-block-entries)
for both profiles.
They cover mixed receivers, forced native collection, Wasm local writes and callback failure.

```sh
set -e
for profile in dev release; do
    cargo test --locked --offline --profile "$profile" -p zydeco-stackir --lib -- \
        low::contracts::tests low::layout::tests
    cargo test --locked --offline --profile "$profile" -p zydeco-cranelift --lib -- closed_label
    cargo test --locked --offline --profile "$profile" -p zydeco-cranelift --test interprocedural_exec
    cargo test --locked --offline --profile "$profile" -p zydeco-cranelift --test native_exec -- \
        inline_ctor_payload_aliases_and_flattened_continuations_survive_gc callback_constructor_return
    cargo test --locked --offline --profile "$profile" -p zydeco-wasm-sps --lib -- \
        capture_locals callback_constructor_return only_a_nonrecursive_wrapper closed_label
    cargo test --locked --offline --profile "$profile" -p zydeco-tests --test suite -- \
        callback_constructor_return shared_callback_returns callback_payload_and_partial_match_failure \
        closed_label_calls_preserve_arguments_and_live_suffix dynamic_argument_stacks_and_returned_workers
done
```

### Verify Scalar Conversions

Run the [scalar boundary checks](docs/references/compiler/src/native-runtime.md#scalar-value-boundaries)
in both profiles.
These cover operand and jump diagnostics, conversion order, forged raw definitions, ordinary word fallbacks,
native allocations, Wasm instructions, collection and arithmetic failures.
The pass inspection test also enables `--verify-passes`.

```sh
set -e
for profile in dev release; do
    cargo test --locked --offline --profile "$profile" -p zydeco-machine -p zydeco-host --lib -- \
        word::tests opaque_blocks_do_not_trace_payload_words
    cargo test --locked --offline --profile "$profile" -p zydeco-syntax --lib -- scalar::tests word::tests
    cargo test --locked --offline --profile "$profile" -p zydeco-stackir --lib -- \
        low::scalar::tests low::protocols::tests
    cargo test --locked --offline --profile "$profile" -p zydeco-cranelift --lib
    cargo test --locked --offline --profile "$profile" -p zydeco-cranelift --test interprocedural_exec
    cargo test --locked --offline --profile "$profile" -p zydeco-wasm-sps --lib -- scalar_conversions
    cargo test --locked --offline --profile "$profile" -p zydeco-cli --test passes -- \
        scalar_regions_ scalar_memory_ inspection_preserves_the_selected_program_and_pass_order
    cargo test --locked --offline --profile "$profile" -p zydeco-cli --test runtime_errors -- \
        inline_arithmetic_executes_at_every_numeric_width
done
```

### Verify Code References and GC Roots

Check [word entry contracts](docs/references/compiler/src/closure-conversion/word-contracts-and-protocols.md)
and [native roots](docs/references/compiler/src/native-runtime.md#safepoint-roots-and-control-stack) in both profiles.
The validation tests exercise conflicting identities, code used as data, structured environments and return slots.
The native tests inspect root spills and reloads in emitted Cranelift IR and force collections on valid programs.

```sh
set -e
for profile in dev release; do
    cargo test --locked --offline --profile "$profile" -p zydeco-abi -p zydeco-stackir --lib
    cargo test --locked --offline --profile "$profile" -p zydeco-cranelift --lib -- module::roots
    cargo test --locked --offline --profile "$profile" -p zydeco-cranelift --test native_exec -- \
        capture_temporaries_survive_collection_between_fields reified_inline_ctor_payloads
    cargo test --locked --offline --profile "$profile" -p zydeco-host --lib -- gc::tests
    cargo test --locked --offline --profile "$profile" -p zydeco-tests --test suite -- \
        stack_protocols:: representation_policies:: native_gc::
done
```

### Iterate with Resumable Tests

`cargo test-all` always runs every test.
While fixing a failure in the full suite, use the resumable runner instead:

```sh
cargo test-resume
```

It builds the same targets, runs them one by one, and saves each outcome under `target/xtask/test-resume/`.
The next invocation reruns only tests that failed or never ran, so a fix continues from the previous failure.
Cargo options such as `--release` or `-p CRATE`, and test options after `--` such as `--test-threads=2`
or a name filter, are accepted.

- `--force` discards saved results and runs everything.
- `--status` prints the saved results; `--clear` deletes them for the invocation.
- `--dry-run` prints which targets would run without executing any test.

Harness output keeps its colors when the runner's stdout is a terminal.
Pass `--color=never` or `--color=always` after `--` to override that detection,
for example when redirecting a run into a file.

Concurrent invocations that share saved results wait for each other:
the second one prints a waiting notice and continues when the first finishes.
`--status` only reads a snapshot, so it stays available while a run is active,
and runs with different Cargo arguments or test selections use separate saved results and do not wait.
The advisory lock file stays under `target/xtask/test-resume/` after a run,
but the operating system releases the lock when the process exits.

The saved identity covers the workspace, target directory, toolchain, Cargo arguments,
and test selection, but not process environment variables.
Rerunning from a different shell therefore keeps the saved results; rerun with `--force`
after an environment change (a different Wasmtime/Node binary, C toolchain,
or `RUSTFLAGS`) that should invalidate cached passes.
Environment changes that alter compiled code are also visible as changed test executables.

Saved passes are reused even when the build changed.
That keeps the fix-and-rerun loop short but can hide a regression in a test that already passed.
Validate the final state with `cargo test-all --release` (or `cargo test-resume --force`);
doctests remain covered by `cargo test-doc-all`.

## Format and Lint

```sh
cargo fmt --all
cargo clippy-all -- -D warnings
cargo run --bin zydeco -- fmt path/to/source.zy
```

Supply Zydeco files explicitly and format source embedded in Rust strings separately.
See the [formatter reference](docs/references/compiler/src/tooling/formatting-and-rendering.md)
for source-level options and [AGENTS.md](AGENTS.md#validation-and-formatting) for repository-wide formatting.

## Work on Documentation

### Maintain Documentation

Use the [documentation index](docs/README.md) and [rule ownership map](docs/references/README.md#rule-ownership)
to choose the document to update.
Follow the [documentation conventions](AGENTS.md#documentation-structure-and-design-records)
when moving approved designs into the references or consolidating existing material.

Check complete source examples with `zydeco check`, verify links and anchors
with `cargo xtask docs check`, and read the edited document in order.
Reflow Markdown with:

```sh
python3 docs/scripts/reflow-markdown.py path/to/document.md
python3 docs/scripts/reflow-markdown.py --check --changed
```

### Generate Documentation

Validate or build the `mdBook` reference books (published to GitHub Pages
by [`.github/workflows/docs.yml`](.github/workflows/docs.yml)), build Rust API documentation for an affected package,
or regenerate the literate chapters:

```sh
cargo xtask docs check
cargo xtask docs build
cargo xtask docs serve
cargo doc --package zydeco-statics --no-deps
make -C docs/spell build
```

`cargo xtask docs` calls `docs/scripts/build-books.py` via Python (`PYTHON` or `python3`).
`check` and `test` validate book summaries, shared theme assets, and repository links without needing `mdbook`;
`build` and `serve` require `mdbook` (available via `nix develop`, `cargo install mdbook`,
or GitHub Releases) and assemble the combined site under `target/site/`.
Cargo writes Rust API docs to `target/doc/`; the chapter build uses `zsh` and `jq` and writes Markdown
under `docs/spell/`.

## Submit the Change

Review the diff, summarize the change and validation performed,
and use a lowercase `prefix: description` subject with a [recognized prefix](cliff.toml).
The optional formatting and check hooks live in [prek.toml](prek.toml) and run through [prek](https://prek.j178.dev).
Enable them with `prek install`; run them on demand with `prek run --all-files`.

For releases, update the workspace version and lockfile, commit, and push a matching `v*` tag.
The [release workflow](.github/workflows/release.yml) publishes the release and generated notes.
