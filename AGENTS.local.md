# Zydeco project guidelines

These rules supplement [AGENTS.md](AGENTS.md) and take precedence within this project.
Use English for identifiers, comments, and repository prose unless the user requests localization.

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

Keep documentation examples consistent with the repository's CLI flags and scripts.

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

## Rust Conventions

Register dependencies under `[workspace.dependencies]` in the root [Cargo.toml](Cargo.toml).
Each crate uses `dependency = { workspace = true }`.

Use domain types for states, messages, and errors.
Check whether a string map represents text storage, interning, or data that would be clearer as a struct or trait.
Prefer iterator operations such as `map`, fallible `collect`, `unzip`, and `fold`
when they express the operation clearly.

Group functions on structs as methods or associated functions.
Use free functions only when required by the language, a macro, or an external interface.
Use `self` when consuming a value, `&self` or `&mut self` when borrowing it, and associated functions
when the struct serves as a namespace.

Use a struct literal directly when a constructor would only repackage the fields.
Keep constructors that perform additional work or enforce a visibility boundary.
Use `new` for general constructors and `with_*` for constructors that describe how a value is created.

Start a builder with `fn new(required, ...)`.
Choose the receivers based on ownership at `build` or `finish`.

- Consuming builders use `fn build(self) -> T` and `fn with_*(mut self, ...) -> Self`.
- Reusable builders use `fn build(&self) -> T` and `fn set_*(&mut self, ...) -> &mut Self`.

Use `with_*` or `set_*` consistently for optional configuration.
Prefer `derive` and `derive_more` when they match the required semantics.
Write manual implementations only for additional local invariants.

## Validation and Formatting

These checks determine the validation scope for Zydeco.
For documentation-only changes, verify the affected links and examples
and follow the [documentation workflow](CONTRIBUTING.md#maintain-documentation).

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

Use the [documentation index](docs/README.md) to choose where to record a result.

- `docs/references/` owns approved design decisions about language semantics, compiler architecture, and invariants.
- `docs/proposals/` holds concrete designs for unfinished work.
  Move approved decisions to the references when the corresponding feature is implemented.
- `docs/ideas/` holds research questions and conceptual exploration.
- `docs/evaluations/` holds dated experimental reports and reproducible evidence, with one directory per study.
- `docs/todos/` records urgent discrepancies between code and references.
  Link the governing rule, describe the discrepancy, and address it as soon as possible.
- `docs/logs/` holds temporary notes.
  Move durable results into their proper home, then remove the log.

Use programming-languages terminology where precise.
Reflow hand-written Markdown with `python3 docs/scripts/reflow-markdown.py path/to/document.md`
and reflow Typst manually.
Keep the generated `AGENTS.md` byte-for-byte identical to the shared template.

Use Chicago title case for titles in `docs/references/`.
Capitalize both parts of hyphenated compounds.
Keep short function words (a, an, the, and, or, of, in, to, as, with) lowercase unless first,
and preserve the spelling of code terms such as `SPSLow`, `Ret`, `ZASM`, and `AMD64`.
