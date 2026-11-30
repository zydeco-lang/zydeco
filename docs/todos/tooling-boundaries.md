# Tooling boundary discrepancies

These bounded CLI and session/tooling issues were retained from the retired 2026-10-21 cleanup audit.
The code paths were rechecked at `815a10bc`.
Each entry names its governing reference, the observed code path, and a bounded repair;
the [reference ownership map](../references/README.md#rule-ownership) locates the owning canonical account.

## Installed binaries and the build checkout

[C3 source loading](../references/compiler/src/sessions-and-queries.md#source-loading-and-package-selection) owns the
default prelude loader, and [C15 interactive tooling](../references/compiler/src/tooling.md) owns the REPL surfaces.
The [prelude loader](../../lang/session/src/source/prelude.rs) computes the standard-library root
from `env!("CARGO_MANIFEST_DIR")` at `prelude.rs:13`, so a CLI installed
with `cargo install --path cli` resolves `lib/std` against the checkout that compiled it.
The [TUI test fixtures](../../tui/src/engine.rs) still point at checkout-relative paths
at `engine.rs:371` and `engine.rs:544`.
The [bundled fallback](../../lang/session/src/source/prelude.rs)
at `prelude.rs:58-70` covers only the opted-out closed bootstrap files and deliberately excludes `builtin.zy`,
as the assertion at `prelude.rs:84` records, so a missing checkout leaves provider packages unresolved.

Repair options: resolve the standard library through an installed data directory or configuration,
or embed the complete standard library, including provider packages, in the binary.
Keep checkout-relative resolution working for development.

- [ ] Choose the installed-layout source: a data directory or configuration, or a complete embedded standard library.
- [ ] Route the prelude root and any affected test fixtures through the chosen resolution, retaining checkout behavior.
