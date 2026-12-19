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
    replace_once(host, "struct WasmHostState {", "struct WasmHostState {\n    allocations: u64,")
    replace_once(host, "arena: WasmArena::new(),", "allocations: 0, arena: WasmArena::new(),")
    replace_once(host, 'fn zydeco_wasm_alloc(words: u32) -> u32 {',
                 'fn zydeco_wasm_alloc(words: u32) -> u32 {\n    state().allocations += 1;')
    exit_call = "std::process::exit(decode_signed(code) as i32);"
    replace_once(host, exit_call, 'std::eprintln!("ALLOCATIONS {}", state().allocations);\n    ' + exit_call)


def main():
    root = Path(tempfile.mkdtemp(prefix="wasm-probe.", dir="target")).resolve()
    print(f"Diagnostic build in {root}", file=sys.stderr)
    with tempfile.TemporaryFile(dir=root) as archive:
        subprocess.run(["git", "archive", "HEAD"], stdout=archive, check=True)
        archive.seek(0)
        subprocess.run(["tar", "-xf", "-"], cwd=root, stdin=archive, check=True)
    instrument(root / "lang/host/src/wasm.rs")
    subprocess.run(["cargo", "build", "--locked", "--release", "--bin", "zydeco",
                    "--target-dir", root / "target"], cwd=root, check=True, stdout=sys.stderr)
    print(root / "target/release/zydeco")


if __name__ == "__main__":
    main()
