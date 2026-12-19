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
    replace_once(host, "struct WasmHostState {",
                 "struct WasmHostState {\n    allocations: u64, returns: [u64; 3],")
    replace_once(host, "arena: WasmArena::new(),",
                 "allocations: 0, returns: [0; 3], arena: WasmArena::new(),")
    for label, variant in enumerate(("none", "one", "two")):
        call = f"self.transfer = HostTransfer::{variant}("
        replace_once(host, call, f"self.returns[{label}] += 1;\n        " + call)
    replace_once(host, 'fn zydeco_wasm_alloc(words: u32) -> u32 {',
                 'fn zydeco_wasm_alloc(words: u32) -> u32 {\n    state().allocations += 1;')
    exit_call = "std::process::exit(decode_signed(code) as i32);"
    replace_once(host, exit_call, 'std::eprintln!("ALLOCATIONS {}", state().allocations);\n    '
                 'std::eprintln!("RETURNS {:?}", state().returns);\n    ' + exit_call)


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
    subprocess.run(["cargo", "build", "--locked", "--release", "--bin", "zydeco",
                    "--target-dir", root / "target"], cwd=root, check=True, stdout=sys.stderr)
    print(root / "target/release/zydeco")


if __name__ == "__main__":
    main()
