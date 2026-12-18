# C3. Source Loading, Sessions, Queries, and Memory Retention

## Implementation Representations

The language reference defines the [abstraction levels](../../language/src/sources.md#abstraction-levels)
and their responsibilities.
Their current implementation representations are:

| Abstraction | Current representation |
| --- | --- |
| Project | `Project`, `PackageContext`, and project registrations |
| Package | `Package` / `PackageId`, `PackageInstance`, and `ResolvedPackage` |
| Compilation unit | `ExecutableProgram`, `LibraryProgram`, and `UnitProgram` |
| Semantic unit | `UnitSpec`, `UnitInterface`, `ProgramAnalysis` / `CheckedProgram` |

`CompilerSession` manages source revisions, snapshots, and cached queries for these abstractions.
Package instance and analysis identity follow the
[package namespace rules](../../language/src/sources/packages.md#copy-resolve-merge-analyze).

## Source Loading and Package Selection

The [loader](../../../../lang/session/src/source/loader.rs) obtains source text
through session inputs, including editor overlays.
`CompilerSession::project` expands explicit discovery into source inputs;
`Project::with_registration` places another project's root at a package path.
`CompilerSession::load_package` exposes the resolved graph, and `analyze_package` gives its selected root semantics.
The CLI, REPL, and editor share these interfaces.
Operation policy and configuration syntax remain [open ideas](../../../ideas/README.md#project-context-inspection).

### Package Resolution Implementation

[Language-level package resolution](../../language/src/sources/packages.md#copy-resolve-merge-analyze) governs sharing
and identity.
Its [acceptance tests](../../../../lang/session/src/source/package/tests.rs) cover paths, lexical scope,
opaque names, root substitution, equal and distinct copies, conflicting definitions, and retained provenance.

`SourceTemplate` stores a parsed file and its source-analyzer results.
`PackageScope` follows the textual arena's shared child relation with an explicit work stack;
each child receives its lexical package context.
This traversal records definition and import contexts.
Source loading creates candidate `SourceFile` nodes for import routes and resolves their dependencies.
Available project declarations supply names; the selected term establishes code reachability.
Competing claims to a reached name are resolved before that binding is accepted.

The merge pass visits providers before consumers and interns structural syntax shapes.
Shapes retain syntax variants, scalar data, attached text, relevant meta annotations,
companion signatures, the default-prelude dependency, and merged import targets.
Package annotations contribute their typed roles and normalized relationship targets;
names are retained with the namespace bindings and provenance.
`SourceGraph.sources` stores the resulting nodes; `SourceGraph.instances` retains candidate contexts,
original templates, and import edges.
`ResolvedPackage` records names, roles, relationship targets, and declaration origins for these nodes.
Namespace equality and structural equality are compared directly through domain types.

[Per-unit compilation and assembly](../../../../lang/session/src/source/unit.rs) normalizes canonical file paths once
with `SourcePath::identity` and assigns each unique source file a dense `FileId` inside one shared `SourceMap`
without deep-copying provider syntax trees across import sites.
Its source map preserves original file byte offsets for diagnostics and editor queries.

The [default prelude loader](../../../../lang/session/src/source/prelude.rs) records a separate
`SourceFile.prelude` edge for the [language-level default](../../language/src/sources/core-prelude.md),
rather than inventing an authored import site.
Provider ordering, structural merging, cycle checks, and revisioned inputs include that edge.
Leading opt-out inspection follows only the selected root's annotation and grouping spine;
it does not add another whole-source traversal.
The existing source-DAG copier prefixes a closed projection group, or preserves an inherited file opt-out
when copying an independently selected declaration.
This local construction uses the copier's existing schedule and shared textual child relation for provenance.
It does not require a separate reconstruction pass.

Each session fixes one `lib/std` root for the implicit prelude, explicit imports, and completion queries.
The CLI uses its working directory and the REPL uses the directory of its numbered inputs.
Within a Zydeco checkout, both use the checkout root, including when launched from a crate directory.
The [session build script](../../../../lang/session/build.rs) embeds the standard library by relative path.
When a source is missing under that root, the session reads the bundled text at the same file identity.
Overlays take precedence over disk files, and other I/O errors still propagate.
[Explicit library discovery](../../../../lib/std/README.md#using-the-bundled-library) can select bundled sources
when the literal prefix of an include pattern lies at or below the library root.

Source graph and analysis queries include the project and selected entry in their keys.
Every read template remains a tracked source input, including declarations used to establish availability.
A retained analysis preserves its request, graph, and provenance for later materialization.
`CompilerSession::complete_in` accepts the same project and entry package context for recovered completion queries.

Loading collects independent read, parse, directive, and cycle failures in `SourceLoadErrors`.
It publishes a complete source graph after the required inputs have been accepted.
The [loader regressions](../../../../lang/session/src/source/tests.rs) cover independent imports and signatures,
multiple cycles, and correction through overlays.

The CLI's [execution runner](../../../../cli/src/execution.rs) consumes checked `ExecutableProgram` snapshots,
sharing their immutable arenas across targets and lowering once for compiled backends.
It prepares temporary artifacts before execution and owns their cleanup.
The [CLI guide](../../../../cli/README.md#selecting-an-execution-backend) documents command-line backend selection,
and [Execution Profiles](../../language/src/execution-profiles.md) owns backend runtime contracts.

`CompilerSession` is the Salsa database and revision owner.
[Unit compilation](../../../../lang/session/src/source/unit.rs) compiles closed source units separately
through `semantic_source`, `resolve_unit`, `check_unit_internal`, and `unit_interface`,
while `assemble_program` links verified units and delegates whole-program finalization,
coverage, and static elaboration to [`zydeco-statics`](../../../../lang/statics/src/query/source.rs).
Each checking query publishes an `Arc<StaticsArena>` and a checked or rejected outcome once;
splitting finalization and static elaboration across separate arena copies would multiply materialization cost.

## Shared Source Analysis

A parsed file answers several questions before assembly: which sources it imports,
where documentation attaches, which Builtin roles and intrinsic or literal splices need validation,
and which packages and discovery rules it declares.
The [source scan](../../../../lang/surface/src/textual/source/scan.rs) computes requested reachability once,
sweeps allocated terms once, and then visits file text blocks when requested.
Each term or existential parameter annotation event borrows one decoded semantic meta tree,
retaining textual identities for exact argument spans.

`SourceAnalyzer` separates these questions into independent consumers with typed results.
Pairs of analyzers compose statically: their `SourceInterest` values are unioned before scanning,
and both consumers observe the same immutable events.
Import-only queries omit reachability and unrelated decoding; documentation-only queries do not validate imports.
The full `SourceInventory` composes documentation, unattached-text warnings, imports,
Builtin roles, intrinsics, literals, packages, and discovery.
Query entry points use the same analyzers.

Domains preserve the distinction between the returned tree and allocations retained by parsing.
Documentation, packages, and discovery use reachable terms.
Import, intrinsic, and literal validation use every allocated term;
Builtin validation additionally visits existential parameter annotations.
Unattached-text warnings use relevant attachments throughout the arena and file trivia.
Package selection remains downstream of this complete-file inventory.

`SourceAnalysis` retains valid facts and diagnostics from independent sites.
Malformed arguments block only checks that require their decoded values; other sites still run. Package-name resolution
and conflicts follow the [package resolution reference](../../language/src/sources/packages.md#package-hierarchy).
The inventory is keyed by file-local textual identities.
Assembly and desugaring consume syntax at later identity and span boundaries;
reusing decoded inventory facts there would require an explicit remapping
under the [provenance contract](compiler-data.md).
The loader concatenates typed diagnostic collections and publishes a `SourceTemplate` only after every analyzer accepts.
Diagnostic order is a presentation choice, not an API guarantee; strict query facades return the full collection.
Individual malformed directives may stop at their first local error until a further recovery point is justified.

## Query and Checker Ownership

`CompilerSession` tracks per-file and per-unit Salsa queries (`load_source`,
`parse_source`, `semantic_source`, `resolve_unit`, `check_unit_internal`,
and `unit_interface`) alongside whole-program assembly queries (`assemble_program`, `prepare_library_program`,
and `prepare_unit_program`) rather than fine-grained per-AST-node Salsa leaf queries.
Because `semantic_source` compares parsed units using a span-
and comment-insensitive [`SyntaxDigest`](../../../../lang/session/src/source/digest.rs),
edits limited to whitespace or `--` comments backdate downstream resolution and checking.
Because imports and companion signatures form closed lexical terms checked under an empty context,
`unit_interface` publishes an immutable, span-free `UnitInterface` implementing `Eq`: body edits inside a provider
that preserve its exported classifier and residual static interface backdate importers via Salsa early cutoff.
Only units containing `@[monadic]` request dependency bodies directly during unit checking.

For interactive submissions, `CompilerSession::install_repl_entry`, `check_repl_path`,
and `check_repl_entry` check each numbered entry directly against the session graph and return a `ReplEntry`
without writing synthetic wrapper files.

`CompilerSession::check_resolved` checks the supplied root and arenas on every call.
The caller can supply different syntax under the same root ID without changing a file revision.
This path shares the [checker](../../../../lang/statics/src/check/driver.rs) with the tracked `check_source` query
and leaves its memo and the file-backed queries untouched.
Both paths retain partial static facts and diagnostics when checking fails.

`Tycker::new` allocates shared intrinsic singletons directly into a fresh `StaticsArena`
via [`IntrinsicStatics`](../../../../lang/statics/src/check/intrinsics.rs),
and uses a root-keyed `DefGenAllocator` (`KeySpaceRegistry<su::TermId>`) for generated `DefId`s.
Checking, unification, fill resolution, substitutions, opening of packed values, copattern elaboration,
and monadic/static elaboration all execute inside one mutable `Tycker` pass over the resolved syntax.
Unfinished intermediate state (`fill_trail`, `tasks`, `lub_cache`,
`field_materializations`) stays inside `Tycker` without per-node Salsa keys or mirrored arena tables,
and `Tycker::strip_checker_state` releases construction-only kind-interning indexes
before publishing the `Arc<StaticsArena>`.
C5 defines the publication and finalization boundary once inference closes.

## Analysis Facts and Materialization

`analyze_source` retains keyed indexes extracted from `StaticsArena` in `ProgramAnalysis`.
That analysis is a source and fact snapshot, not a complete typed tree.

| Retained keyed information | Transient occurrence payload |
| --- | --- |
| Definition annotations, bodies, alias entry points, and intrinsic roles | Typed values, computations, and patterns |
| Fill sites, solutions, scopes, and abstract identities | Per-occurrence kinds and types |
| Data/codata definitions, term facts, normalized top annotations, and provenance indexes | Checker-only unification state and `TypeArena` kind indexes |

Retained facts support random access by semantic identity where recovery would require a regional recheck.
Occurrence payload is materialized for full traversal; retaining it longer requires a measured consumer benefit.
Keyed `type_sites` and `term_norms` serve current top-annotation queries without replaying arbitrary inner nodes.

Fact queries read those retained indexes. Full-tree consumers call `materialize_arena`, `checked_program`,
or `executable_program`, which recover the arena through the coarse check.
Materialization uses the session's current inputs, so callers must pair an analysis
with the matching session revision or snapshot.
Live consumers share the complete arena through `Arc`; lowerers add phase-local metadata instead of cloning it.
Checker-only indexes (`TypeArena::strip_kind_index`) and transient `Tycker` state are dropped
before full-arena publication.
Cajun does not pin an `Arc<StaticsArena>` on open projects: it materializes `StaticsArena` transiently
during initial semantic highlighting and re-materializes on demand inside `hover` using a disposable Salsa snapshot.

`assemble_program` and the coarse statics queries carry a one-entry LRU configuration,
and `CompilerSession` calls `salsa::Database::trigger_lru_eviction` on source edits (`set_overlay`,
`refresh_disk`, and `clear_overlay`).
Because Cajun drops `StaticsArena` after highlighting, switching open documents allows Salsa's LRU eviction
to reclaim stale typed arenas.
The test session pool likewise triggers eviction between analyses and periodically replaces its database generation.
Coarse queries avoid per-node Salsa memo retention overhead
while deterministic `DefGenAllocator` spaces preserve definition identities across re-materialization.
[Retention questions](../../../ideas/README.md#compiler-memory-retention) concern memo lifetime,
compact facts, and parsed-source storage.
[Session tests](../../../../lang/session/src/source/tests.rs) and query tests check facts after eviction,
re-materialization, source hygiene, and failed revisions.
Compiler cache reclamation is independent of program-value collection in C12.
