# Zydeco Project Guidelines

If `../AGENTS.md` and `../AGENTS.local.md` are present in an enclosing Zydeco workspace, read them as well;
standalone checkouts use this file alone.

Zydeco is a call-by-push-value (CBPV) language prototype implemented as a Rust workspace (`lang/` compiler crates,
`cli/` and `editor/` frontends, `lib/` standard library and reusable examples,
and `lib/tests/` regression and end-to-end projects).

Use **runtime metadata** for information carried with a runtime representation (such as lengths or vtable pointers).
Call compiler `@[meta]` forms **meta annotations** or **compile-time metadata** to keep the two concepts distinct.

## On-Demand References

Open only the document relevant to your task instead of preloading all project guides:

- [DESIGN.md](DESIGN.md#repository-layout): locate compiler crates, runtimes, frontends, and editor integrations.
- [docs/README.md](docs/README.md) and [docs/references/README.md](docs/references/README.md):
  look up canonical implemented language, library, and compiler contracts (read only the chapter governing your change).
- [CONTRIBUTING.md](CONTRIBUTING.md): detailed build, test, formatting, and documentation workflows
  when needed beyond the rules below.
- [README.md](README.md): CLI quick start, package usage, and REPL workflow.
- [lib/tests/oopsla/README.md](lib/tests/oopsla/README.md): only when working on OOPSLA artifact examples.

## Compiler Work and Naming

- For new or substantially changed compiler passes,
  follow [traversal selection](docs/references/compiler/src/compiler-data.md#choosing-and-composing-traversals)
  and [resumable execution](docs/references/compiler/src/compiler-data.md#resumable-folder-execution).
  Reuse shared traversals, keep analyzers independent, prefer `Explicit` folders for suitable reconstruction,
  and explain any alternative execution model when those interfaces do not fit.
- When adding reusable example projects under `lib/`, consider wiring them into `lang/tests`.
- Name values by what they identify or do; a checked handle for one entity is `<Entity>Id` (matching `LayoutId`
  and `DefId`).
- Give each word one meaning within a module, and share variant names across enums when variants carry the same payload.
- Use `Kind` for a type's own discriminant and `Role` for a classification imposed by a particular consumer.
- Name a transitional state after what completes it, such as `Reserved` before a label's definition exists.
- Keep external protocol and standard idiom vocabulary verbatim, such as LSP semantic tokens or a Rust capability token.

## Validation and Formatting

- For documentation-only changes, verify affected links
  and examples following the [documentation workflow](CONTRIBUTING.md#maintain-documentation)
  without running Rust builds.
- While a design is still being drafted, estimate a transformation's impact
  by reading the rules and reducing small examples by hand.
  Compiling and timing real programs is expensive; save it until the design is settled, and run it then only if needed.
- Iterate with focused tests for the affected crate or test target (`cargo test -p <crate>`).
  Run the full workspace suite (`cargo test-all`, including flag variants) only when the user explicitly requests it,
  as it is CPU-intensive and native end-to-end tests may fetch runtime dependencies from crates.io.
  During a requested full run, `cargo test-resume` reruns failed or unrun tests across rebuilds;
  finish with `cargo test-all` or `cargo test-resume --force` (see [Run Tests](CONTRIBUTING.md#run-tests)).
  `--all-targets` excludes doctests; run `cargo test-doc-all` when changing doctests.
- Format Rust with `cargo fmt --all` and lint with `cargo clippy-all`.
  `zydeco fmt` formats only explicitly supplied files and leaves Zydeco inside Rust string literals untouched;
  for a repository-wide Zydeco pass, run:

```sh
git ls-files -z '*.zy' '*.zyi' '*.zydeco' | xargs -0 cargo run --quiet --bin zydeco -- fmt
```

After a repository-wide pass, rerun affected Rust tests and update embedded source fixtures
and output snapshots as needed.

## Documentation Structure and Design Records

Use the [documentation index](docs/README.md) to route updates to the owning language or compiler book.
Reflow handwritten Markdown with `python3 docs/scripts/reflow-markdown.py path/to/document.md`
and reflow Typst manually.
Preserve the exact spelling of `SPSLow`, `Ret`, `ZASM`, and `AMD64` in titles.
