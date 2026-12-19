"""Build a diagnostic Wasm compiler in a separate checkout. Never use it for timings."""

from pathlib import Path
import subprocess
import sys
import tempfile


def replace_once(path, before, after):
    source = path.read_text()
    if source.count(before) != 1:
        raise ValueError(f"Expected one probe site for {before!r} in {path}")
    path.write_text(source.replace(before, after))


def instrument(host):
    # Record aligned arena consumption, including strings allocated inside host operations.
    replace_once(host, "struct WasmArena {", "struct WasmArena {\n    allocated: u64,")
    replace_once(host, "Self { cursor: 0,", "Self { allocated: 0, cursor: 0,")
    replace_once(host, "self.cursor += size;", "self.allocated += size as u64;\n        self.cursor += size;")
    replace_once(host, "struct WasmHostState {",
                 "struct WasmHostState {\n    allocations: u64, generated_bytes: u64, returns: [u64; 3],")
    replace_once(host, "arena: WasmArena::new(),",
                 "allocations: 0, generated_bytes: 0, returns: [0; 3], arena: WasmArena::new(),")
    # The capture patch has already removed the tag here. Tail-call signals return before this allocation.
    allocate = "let address = host.arena.alloc(bytes);"
    replace_once(host, allocate, "let before = host.arena.allocated;\n    " + allocate +
                 "\n    host.generated_bytes += host.arena.allocated - before;")
    for label, variant in enumerate(("none", "one", "two")):
        call = f"self.transfer = HostTransfer::{variant}("
        replace_once(host, call, f"self.returns[{label}] += 1;\n        " + call)
    replace_once(host, 'fn zydeco_wasm_alloc(words: u32) -> u32 {',
                 'fn zydeco_wasm_alloc(words: u32) -> u32 {\n    state().allocations += 1;')
    exit_call = "std::process::exit(decode_signed(code) as i32);"
    replace_once(host, exit_call, 'std::eprintln!("ALLOCATIONS {}", state().allocations);\n    '
                 'std::eprintln!("GENERATED_BYTES {}", state().generated_bytes);\n    '
                 'std::eprintln!("ARENA_BYTES {}", state().arena.allocated);\n    '
                 'std::eprintln!("RETURNS {:?}", state().returns);\n    ' + exit_call)


def count_tail_calls(emitter, host):
    # Reserve two impossible wasm32 allocation sizes as counter events in this copy.
    sites = ("self.function\n                                .return_call(self.plan.case_function",
             "self.function.return_call_indirect(CASE_TYPE, TableSymbol);")
    for tag, site in enumerate(sites, start=1):
        instructions = (f"self.function.instruction(&WasmInstruction::I32Const(-{tag}));\n"
                        "self.function.call(HostSections::ALLOC_FUNCTION);\n"
                        "self.function.instruction(&WasmInstruction::Drop);\n")
        replace_once(emitter, site, instructions + site)
    replace_once(host, "allocations: u64,", "allocations: u64, calls: [u64; 2],")
    replace_once(host, "allocations: 0,", "allocations: 0, calls: [0; 2],")
    count = "state().allocations += 1;"
    replace_once(host, count, "if words >= u32::MAX - 1 {\n"
                 "    state().calls[(u32::MAX - words) as usize] += 1;\n"
                 "    return 0;\n}\n" + count)
    exit_call = "std::process::exit(decode_signed(code) as i32);"
    replace_once(host, exit_call, 'std::eprintln!("TAIL_CALLS {:?}", state().calls);\n    ' + exit_call)


def captures(root):
    # Reuse the archived allocator tag and stack probe with the current shared host ABI.
    patch = (root / "docs/evaluations/2026-12-18-call-layout/captures.patch").read_text()
    patch = patch.replace("*const WasmHostTransfer", "*const HostTransfer<u64>")
    subprocess.run(["git", "apply", f"--directory={root.relative_to(Path.cwd())}"],
                   input=patch, text=True, stdout=sys.stderr, check=True)


def main():
    root = Path(tempfile.mkdtemp(prefix="wasm-probe.", dir="target")).resolve()
    print(f"Diagnostic build in {root}", file=sys.stderr)
    with tempfile.TemporaryFile(dir=root) as archive:
        subprocess.run(["git", "archive", "HEAD"], stdout=archive, check=True)
        archive.seek(0)
        subprocess.run(["tar", "-xf", "-"], cwd=root, stdin=archive, check=True)
    captures(root)
    instrument(root / "lang/host/src/wasm.rs")
    count_tail_calls(root / "lang/wasm-sps/src/emit.rs", root / "lang/host/src/wasm.rs")
    subprocess.run(["cargo", "build", "--locked", "--release", "--bin", "zydeco",
                    "--target-dir", root / "target"], cwd=root, check=True, stdout=sys.stderr)
    print(root / "target/release/zydeco")


if __name__ == "__main__":
    main()
