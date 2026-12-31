# Zydeco project guidelines

In the Zydeco workspace, read `../AGENTS.md` and `../AGENTS.local.md` first.

Zydeco is a call-by-push-value language prototype implemented as a Rust workspace under `lang/`.
Libraries and reusable examples live under `lib/`.
Regression and end-to-end projects live under `lib/tests/`.

Use **runtime metadata** for information carried with a runtime representation, such as lengths or vtable pointers.
Call compiler `@[meta]` forms **meta annotations**, or **compile-time metadata**, to distinguish the two concepts.

## Project References

- [README.md](README.md) for usage and quick start.
- [References](docs/references/README.md) for canonical language and compiler design.
- [DESIGN.md](DESIGN.md) for the project overview and repository layout.
- [CONTRIBUTING.md](CONTRIBUTING.md) for build, formatting, test, and contribution workflows.
- [OOPSLA artifact overview](lib/tests/oopsla/README.md) when working on those examples.

## Compiler Work

- For new or substantially changed compiler passes,
  follow [traversal selection](docs/references/compiler/src/compiler-data.md#choosing-and-composing-traversals)
  and [resumable execution](docs/references/compiler/src/compiler-data.md#resumable-folder-execution).
  Reuse shared traversals, keep analyzers independent, and prefer `Explicit` folders for suitable reconstruction.
  Explain a different execution model when those interfaces do not fit.
- When adding example projects under `lib/`, consider wiring them into `lang/tests`.

## Naming

- Name a value by what it identifies or does.
  A checked handle for one entity is `<Entity>Id`, matching `LayoutId` and `DefId`.
- Give a word one meaning within a module.
  Variants that carry the same payload in different enums share a name.
- Use `Kind` for a type's own discriminant and `Role` for a classification that a particular consumer imposes.
- Name a transitional state after what completes it, such as a label `Reserved` before its definition exists.
- Keep the vocabulary of external protocols and standard idioms verbatim, such as LSP semantic tokens
  or a Rust capability token.

## Validation and Formatting

These checks determine the validation scope for Zydeco.
For documentation-only changes, verify the affected links and examples
and follow the [documentation workflow](CONTRIBUTING.md#maintain-documentation).

While a design is still being drafted, estimate a transformation's impact
by reading the rules and reducing small examples by hand.
Compiling and timing real programs is expensive, so save it for the end, and do it then only if needed.

Run focused tests for the affected crate or test target while iterating.
Run the full workspace suite (`cargo test-all`, including flag variants) only when the user explicitly requests it.
It is CPU-intensive, and native end-to-end tests may fetch runtime dependencies from crates.io.
`--all-targets` excludes doctests.
When changing doctests, run them separately with `cargo test-doc-all`.

During an explicitly requested full run, `cargo test-resume` reruns failed or unrun tests
and reuses passes after a rebuild.
For final validation of that run, use `cargo test-all` or `cargo test-resume --force`.
See [Run Tests](CONTRIBUTING.md#run-tests).

Format Rust with `cargo fmt --all` and lint with `cargo clippy-all`.
For a repository-wide Zydeco formatting pass, supply all tracked source files explicitly.

```sh
git ls-files -z '*.zy' '*.zyi' '*.zydeco' | xargs -0 cargo run --quiet --bin zydeco -- fmt
```

`cargo fmt` does not format Zydeco embedded in Rust string literals.
`zydeco fmt` processes only explicitly supplied files.
After a repository-wide pass, run the affected Rust tests and update embedded source fixtures
and expected output snapshots as needed.

## Documentation Structure and Design Records

Use the [documentation index](docs/README.md) for language semantics and compiler architecture.
Reflow hand-written Markdown with `python3 docs/scripts/reflow-markdown.py path/to/document.md`
and reflow Typst manually.
Preserve the spelling of `SPSLow`, `Ret`, `ZASM`, and `AMD64` in titles.
