# C13. WebAssembly Backend and Standalone WASI Executables

The [wasm-sps](../../../../lang/wasm-sps/src/emit.rs) emitter produces relocatable `wasm32` object files (`.o`
with Linking Specification v2 `linking`, `reloc.CODE`, `reloc.DATA`,
and `target_features` `+tail-call`) using the shared WebAssembly contract
in [`lang/wasm-sps`](../../../../lang/wasm-sps/src): relocatable object scaffolding (`WasmObjectBuilder`,
`RelocFunction`), tagged-word encoding, inline scalar/memory helpers, the host-call ABI,
and `.rodata.strings` table packing.
The CLI links the emitted object against cached `wasm32-wasip1` `rlib` builds of `zydeco-machine`,
`zydeco-abi`, and [zydeco-host](../../../../lang/host/src/wasm.rs) (`wasm-runtime` feature) using `rustc`
and `rust-lld` (`-C target-feature=+tail-call -C link-arg=--no-check-features`),
producing a standalone `.sps.wasm` WASI executable whose only import module is `wasi_snapshot_preview1`.

Emission shares closure conversion, [call layout](representation-and-scalar-regions.md#shared-call-layout)
and [scalar-region planning](representation-and-scalar-regions.md#policy-selection) with Cranelift.
The [Wasm module plan](../../../../lang/wasm-sps/src/emit.rs) selects both plans from one representation strategy.
Local collection and emission visit the same argument words, captured fields and entry bindings.
SPSLow retains lexical blocks and closed labels,
so each becomes one WebAssembly case function taking its ambient stack parameter (`(i64) -> ()`),
with structured WebAssembly instructions and per-case locals (`LocalPlan::for_case`) carrying its lexical bindings.
Control transfers use WebAssembly tail calls directly without a dispatcher loop or mutable globals:
a local label wraps its tail in a `block` and branches within the same frame; a closed label emits `return_call`
to its case function; and closure/continuation jumps load linked `__indirect_function_table` slots
from `.rodata.cases` (`R_WASM_TABLE_INDEX_I32`) and emit `return_call_indirect`.
`zydeco_wasm_entry` tail-calls `sps.root`.

The [SPS stack discipline](sps.md#correspondence-with-sps) permits slot reuse.
Each path consumes its ambient stack exactly once, and values cannot capture that stack.
A case receives its depth in words. The host keeps one growable vector of `i64` words per invocation.
Each argument, tag, continuation code or saved field takes one slot.
A selected empty environment takes none. The emitter evaluates the explicit prefix on the Wasm operand stack,
loads the depth once and issues one push per word in reverse order.
This loop uses constant compiler stack space.
Popping a word releases the slot for the next push. The depth remains valid across vector growth,
and a returning host call reads the continuation code before reusing its slot.
Stack capacity therefore follows the maximum live depth.

Closure code handles are tagged case indices.
[Static closure records](representation-and-scalar-regions.md#static-closure-records) live in `.rodata.closures`.
Ordinary products, unexpanded capture tuples, dynamic closures, boxed scalars
and dynamic strings allocate 8-byte-aligned blocks in a non-collecting arena over WASI linear memory.
Manual `Addr` loads and stores use unaligned `i64.load*` and `i64.store*` instructions directly in linear memory.
Products lay out their components contiguously and constructors use `[tag, payload]`.
Emission sorts arena-derived IDs before assigning functions, imports, locals,
and static-data offsets; unsupported forms report typed emission errors.
Native C imports and Zydeco units remain rejected by the emitter.

## Module and Host ABI

Relocatable objects import linear memory (`env.__linear_memory`), the indirect table (`env.__indirect_function_table`),
and host functions from `"env"`, linked statically with `zydeco-host::wasm`:

| Import shape | Contract |
| --- | --- |
| Returning operation | Zydeco arguments as `i64`, one `i64` result |
| Control operation | Zydeco arguments as `i64`, returns an `i32` pointer to the [shared `HostTransfer<u64>`](representation-and-scalar-regions.md#host-control-transfers) |
| Potential full-width scalar result | One trailing `i32` spare-box address allocated with `zydeco_wasm_alloc(1)` |
| `zydeco_wasm_alloc` | Requested 8-byte word count as `i32`, aligned linear-memory pointer as `i32` |
| `zydeco_wasm_stack_push` | Head word and current depth as `i64`, returns the new depth as `i64` |
| `zydeco_wasm_stack_pop` | Current nonzero depth as `i64`, returns the head word as `i64`. The caller subtracts one from the depth. |
| `zydeco_runtime_error` | Fault code (`RuntimeFailure`) as `i32`, never returns |

Static string literals are packed at 8-byte-aligned offsets
in `.rodata.strings` using the same `(byte_len: u64, utf8_bytes...)` header as heap-allocated Wasm strings
and referenced via relocatable `i32.const` (`R_WASM_MEMORY_ADDR_SLEB`) extended with `i64.extend_i32_u`.
`ByteArray` snapshots use the same length prefix in the Wasm arena and permit any byte contents.
Their storage lasts until arena teardown.
Array indexing checks the full signed index before narrowing to `wasm32`.

The transfer pointer is 32 bits wide even though each record field occupies eight bytes.
Stack pushes can grow the host vector while the transfer record stays in the same slot.
Spare boxes belong to the module’s allocation protocol.

[zydeco_host::wasm](../../../../lang/host/src/wasm.rs) reuses shared I/O handles (`HostIoRuntime`),
`RetainedMemory`, string algorithms, `RuntimeFailure`, `HostIoErrorKind`,
and WASI entropy (`random_get`) from `zydeco-host`, `zydeco-abi`, and `zydeco-machine`.
For CLI execution and tests, `WasmRunner` runs the linked `.sps.wasm` binary with `wasmtime` (`WASMTIME`,
with `-W tail-call=y` and `--dir` preopens) and falls back to Node.js `node:wasi` (`NODE`) when `wasmtime` is absent.
`run` inherits terminal streams; `test` captures output with explicit input through the shared execution runner.
Conformance tests verify relocatable object imports, standalone `wasi_snapshot_preview1` imports,
tail recursion under an 8 MiB memory limit, nested continuations across stack growth, memory faults,
and cross-backend numeric/I/O parity.
