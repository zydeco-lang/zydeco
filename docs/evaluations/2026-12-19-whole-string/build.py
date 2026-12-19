"""Build clean, clock-only and counter-only binaries in the two temporary archives."""

from pathlib import Path
import re
import shutil
import subprocess
import sys

HERE = Path(__file__).resolve().parent
SCAN = "bench/suites/memory-functors/utf8-scanner/main.zy"
NATIVE = "runtime/clif.rs"
MEMORY = "runtime/clif_memory.rs"
WASM = "lang/host/src/wasm.rs"
ENTRY = re.compile(r"\bfn zydeco_(?:clif_)?(\w+)\([^{}]*?\)[^{};]*?\{")


def once(src, old, new):
    if src.count(old) != 1:
        raise ValueError(f"Expected one occurrence of {old!r}")
    return src.replace(old, new)


def clock(src):
    # No counters on this path. The first write ends the interval before output.
    def insert(m):
        return m[0] + {
            "arg_at": " START.get_or_init(std::time::Instant::now);",
            "write_int": (' END.get_or_init(|| std::eprintln!("NS {}",'
                          " START.get().unwrap().elapsed().as_nanos()));"),
        }.get(m[1], "")

    return (ENTRY.sub(insert, src) +
            "\nstatic START: std::sync::OnceLock<std::time::Instant> = std::sync::OnceLock::new();"
            "\nstatic END: std::sync::OnceLock<()> = std::sync::OnceLock::new();\n")


def counters(files, wasm):
    main = WASM if wasm else NATIVE
    keys = []

    def bump(key, value="1"):
        if key not in keys:
            keys.append(key)
        return f" hit({keys.index(key)}, ({value}) as u64); "

    def enter(m):
        op = m[1]
        if not op.startswith(("str_", "char_", "byte_array_", "memory_")) and op not in {
            "arg_at", "write_int", "write_line", "exit",
        }:
            return m[0]
        code = m[0] + bump("call_" + op)
        decode = "decode_signed" if wasm else "Immediate::decode_signed"
        if op in ("memory_allocate", "memory_free"):
            code += bump(op + "_bytes", decode + "(size)")
        if op == "memory_copy":
            code += bump("bulk_bytes", decode + "(count)")
        if op == "exit":
            code += " dump(); "
        return code

    src = ENTRY.sub(enter, files[main])
    if wasm:
        src = once(src, "self.cursor += size;", bump("arena_bytes", "size") + "self.cursor += size;")
    else:
        files[MEMORY] = ENTRY.sub(enter, files[MEMORY])
        files[MEMORY] += "\nuse super::clif::hit;\n"
    # Every heap payload write in the native split/append and common import paths.
    writes = re.compile(r"unsafe \{ write_heap_bytes(?:_concat)?\(\w+, ([\w, ]+)\) \};")

    def record(m):
        lengths = " + ".join(x.strip() + ".len()" for x in m[1].split(","))
        return bump("published_bytes", lengths) + m[0]

    src, sites = writes.subn(record, src)
    assert sites == (4 if not wasm and "fn zydeco_clif_str_append" in src else 1)
    path = main if wasm else MEMORY
    if wasm:
        files[main] = src
    marker = "match host.retained.import(bytes)" if wasm else "let imported = instance.memory.borrow_mut().import(bytes);"
    files[path] = once(files[path], marker, bump("exported_bytes", "bytes.len()") + marker)
    if wasm:
        src = files[main]
    src += f"\nstatic COUNTS: [core::sync::atomic::AtomicU64; {len(keys)}] = "
    src += f"[const {{ core::sync::atomic::AtomicU64::new(0) }}; {len(keys)}];\n"
    src += "pub(super) fn hit(i: usize, n: u64) { COUNTS[i].fetch_add(n, core::sync::atomic::Ordering::Relaxed); }\n"
    src += "fn dump() {\n"
    for i, key in enumerate(keys):
        src += f'std::eprintln!("{key} {{}}", COUNTS[{i}].load(core::sync::atomic::Ordering::Relaxed));\n'
    files[main] = src + "}\n"


def build(root, mode):
    print(root.name, mode, flush=True)
    cli = root / "target/release/zydeco"
    shutil.copyfile(HERE / "strings.zy", root / "strings.zy")
    files = {name: (root / name).read_text() for name in (NATIVE, MEMORY, WASM)}
    original = files.copy()
    if mode == "clock":
        for name in (NATIVE, WASM):
            files[name] = clock(files[name])
    elif mode == "probe":
        counters(files, False)
        counters(files, True)
    try:
        for path, data in files.items():
            if data != original[path]:
                (root / path).write_text(data)
        # Wasm runtime sources are embedded by the compiler build.
        subprocess.run(["cargo", "build", "--locked", "--release", "--bin", "zydeco",
                        "--target-dir", "target", "--jobs", "10"], cwd=root, check=True)
        for backend in ("exe", "wasm-sps"):
            for src in ("strings.zy", SCAN):
                dest = root / "artifacts" / mode / backend / Path(src).stem
                subprocess.run([cli, "build", src, "-t", backend, "-b", dest, "-r", root / "runtime",
                                "--sps-fragment", "br", "--representation", "local",
                                "--sps-passes", "default", "--verify-passes"], cwd=root, check=True)
        shutil.copyfile(cli, root / ("zydeco-" + mode))
    finally:
        for path, data in original.items():
            if data != files[path]:
                (root / path).write_text(data)


if __name__ == "__main__":
    for mode in (sys.argv[3:] or ["clean", "clock", "probe"]):
        for root in sys.argv[1:3]:
            build(Path(root).resolve(), mode)
