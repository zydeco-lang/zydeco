# How little can a build leave behind?

Two different builds fill the disk and take time.
Cargo builds the compiler, and `zydeco build` builds a program by linking its object file against the Rust runtime.
The ideas below shrink either one or avoid writing files at all.

Measurements were taken on 2026-12-31 on an 18-core Apple Silicon Mac with Rust 1.101.
They motivate each idea; repeat them before adopting one.
Anything not described as measured is an estimate.

## Building Zydeco programs

[Native linking](../../cli/README.md#native-executables) compiles the runtime once,
caches it, and links each program against the cached copy.
For a small demo, the first native build took about 1.7 s
and later ones 0.2 s. [`native.rs`](../../cli/src/native.rs) owns both steps.

### A slimmer runtime cache

Each native cache entry measured 21.4 MB, and 19 MB of that is `libzydeco_runtime.a`.
Only C libraries and Zydeco units need this archive; linking an executable uses the `.rlib` files.
Build the archive when the first library build asks for it.

The remaining `.rlib` files carry LLVM bitcode, which the `lto=off` link never reads.
Passing `-C embed-bitcode=no` and omitting the archive reduced an entry to 1 MB,
and the linked program still ran correctly.
WebAssembly output has a similar surplus: `-C strip=debuginfo` reduced a minimal module from 2.36 MB to 0.2 MB,
because the debug information of the Rust standard library dominated it.
Decide first whether anyone debugs these modules with source locations.

### Disposable builds for tests

The test suite builds many programs, runs each once, and deletes them.
Such a build needs neither the runtime sources copied into its directory nor the intermediate archive.
A command-line option, with a matching field in `BuildOptions`, could select this policy: link directly,
strip the result, and keep only the executable.

Linking is the main cost to remove. Running `ar` and then `rustc` took about 143 ms,
while calling `cc` on a prebuilt static runtime took 45 ms and produced a program with the same exit code.
The estimated saving is 0.1 s for each native test build.
Direct linking must still pass foreign libraries and platform link flags, which `rustc` currently supplies.

### Running native code from memory

`zydeco run -t exe` writes an object, an archive, and an executable before starting the program.
Cranelift's JIT could instead place the generated code in memory, with no `ar`, `rustc`, or linker.
The interpreter already runs programs without build files; this would extend that property to native code.

The runtime has a suitable entry point: `run_process_with`
in [`clif.rs`](../../runtime/clif.rs) accepts any compatible entry function.
Three questions remain open.

- The [backend](../../lang/cranelift/src/module.rs) names `ObjectModule` in its signatures.
  Can it be generic over Cranelift's `Module` trait without complicating emission?
- Generated programs end by exiting the process.
  Tests would need a child process for each program, which also isolates crashes.
- The compiler would link the runtime into itself.
  How should `--runtime-dir` behave when the selected sources differ from the built-in copy?

No prototype exists. Compare exit codes, output, and collection behavior with the linked executable
before measuring speed.

### A prebuilt runtime inside the compiler

The compiler already embeds the source of its runtime crates.
Embedding a compiled runtime for the host would remove the delay of the first build, and,
combined with direct linking, native builds would no longer need a Rust toolchain.
The costs are a larger compiler binary and a second path for custom runtimes and cross-compilation.
Compressed, the full static runtime measured 4.5 MB.

### Choosing the output directory

`zydeco build` writes to `build/`, and `--build-dir` selects another directory.
This default stays, and each user decides whether to share Cargo's `target/` directory instead.
The following trade-offs can inform that choice, or a future project-level setting that records it.

Selecting `target/zydeco` suits a project that also contains Rust code.
Existing ignore rules then cover Zydeco output, and `cargo clean` removes it with everything else.
Prefer a subdirectory to `target/` itself, because native linking writes a `Cargo.toml`,
a lock file, and runtime sources beside the executable.

Keep a separate directory when other sources depend on the output.
Programs [import compiled libraries](../../cli/README.md#c-libraries) by paths such
as `build/example.arithmetic.imports.zy`.
If `cargo clean` deletes such a file, its importers stop resolving until the library is rebuilt.
Zydeco also does not follow `CARGO_TARGET_DIR`, so a relocated Cargo directory needs a matching `--build-dir`.

## Building the compiler

A clean development build of the CLI occupies about 1.3 GB with the current profile.
Long-lived target directories grow far beyond that, since Cargo keeps the output of superseded configurations.

### Optimizing only the dependencies that matter

The development profile compiles every dependency at `opt-level = 2`, including those
that only procedural macros and build scripts use.
Compiling all of them at `opt-level = 0` cut a clean CLI build from 39 s to 19 s. All 887 tests of `suite` passed,
but its `demos` subset ran about 13% slower.

A list of dependencies that matter at run time, such as `cranelift-codegen`, might keep both benefits.
Measure a clean build and a full suite run together, because the saving occurs once and the slowdown recurs.

### One feature set for every build

Selecting different packages with `-p` changes which dependency features Cargo enables.
Each combination produces its own copy of the affected crates and their incremental caches;
one target directory held 42 caches for `zydeco-surface`.
Cargo's unstable `resolver.feature-unification = "workspace"` resolves features across all members instead.
Check that it removes the copies, and what it costs to build a single crate with the wider feature set.

### Fewer test binaries

Each file in a crate's `tests/` directory becomes a separate executable.
The CLI has 14 and the type checker 13, and each CLI test executable links most of the compiler, at up to 53 MB.
Merging them into one target per crate, as `lang/tests` does with `suite`, would save space and linking time.
Tests that rely on process isolation, such as those changing the working directory, must stay separate.

### Intermediates in memory

`CARGO_BUILD_BUILD_DIR` separates Cargo's intermediate files from its final artifacts.
Pointing it at a RAM disk kept about 1.27 GB off the SSD and left 94 MB of final artifacts on disk.
Build time was unchanged at about 19.5 s, so this reduces disk writes only.
The next build after a restart starts from scratch.

### Newer toolchain support

Three toolchain features need no changes to the compiler's sources.

- Cargo stores crate metadata once instead of twice by default from Rust 1.103.
  A nightly build shrank from 1,051 MB to 783 MB.
- The unstable `--jobs-frontend=8` compiler option shortened rebuilds after an edit from
  about 8.5 s to 7.2 s. Clean builds did not improve.
- Cargo's unstable `shared-object-storage` removes duplicate files across workspaces.
  It is untested here.
