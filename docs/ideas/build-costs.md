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
For a small demo, the first native build took about 1.5 s
and later ones 0.2 s. [`native.rs`](../../cli/src/native.rs) owns both steps.

### Running native code from memory

`zydeco run -t exe` writes an object and an executable before starting the program,
even with a [disposable build](../../cli/README.md#native-executables).
Cranelift's JIT could instead place the generated code in memory, without running a linker.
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

The compiler already embeds the source of its runtime crates. It could also embed `launcher.o`,
the object that [disposable builds](../../cli/README.md#native-executables) link against, for the host.
That would remove the delay of the first build, and native builds would no longer need a Rust toolchain.
The costs are a compiler binary about 1.8 MB larger and a second path for custom runtimes and cross-compilation.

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
