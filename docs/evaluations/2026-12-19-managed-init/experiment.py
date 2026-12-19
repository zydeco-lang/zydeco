"""Reproduce the isolated managed-initialization experiment with Python 3.11+."""
import argparse
import os
from pathlib import Path
import subprocess
import sys
from unittest.mock import patch

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE.with_name("2026-12-19-text-lowering")))
from run import build, measure, probe

BASE = "542d0d1aaecfe23c75faf16e36c8f44648915ccc"
VARIANTS = ("bulk", "direct")
CASES = [case for case in measure.cases() if case[0] != "scan"]
DEFAULT = ROOT / "target/managed-init"
WORK = Path(os.environ.get("STUDY_DIR", DEFAULT)).resolve()


def run(tree, *args):
    subprocess.run(args, cwd=tree, check=True)


def prepare(tree):
    tree.mkdir(parents=True)
    with subprocess.Popen(["git", "archive", BASE], cwd=ROOT, stdout=subprocess.PIPE) as git:
        subprocess.run(["tar", "-mxf", "-", "-C", tree], stdin=git.stdout, check=True)
        if git.wait():
            raise RuntimeError("git archive failed")
    if tree.name == "direct":
        # Apply in an isolated tree, including when WORK lives outside the checkout.
        run(tree, "git", "init", "-q")
        run(tree, "git", "apply", HERE / "prototype.patch")
    cache = WORK / "cargo"
    cache.mkdir(exist_ok=True)
    (tree / "target").symlink_to(cache, target_is_directory=True)


def instrument(files, wasm, direct):
    probe(files, wasm)
    if not direct:
        return
    path = build.WASM if wasm else build.NATIVE
    code = files[path]
    anchor = "let payload = host.arena.alloc(heap_bytes_words(plan.len)" if wasm else "let payload = unsafe {\n                instance.allocate_opaque("
    code = build.once(code, anchor,
                      "DIRECT.fetch_add(plan.len as u64, core::sync::atomic::Ordering::Relaxed); " + anchor)
    files[path] = build.once(code, "fn dump() {",
        "static DIRECT: core::sync::atomic::AtomicU64 = core::sync::atomic::AtomicU64::new(0);\n"
        'fn dump() { std::eprintln!("direct_bytes {}", DIRECT.load(core::sync::atomic::Ordering::Relaxed));')


def compile_cases(tree):
    direct = tree.name == "direct"
    source = (build.HERE / "strings.zy").read_text()
    if direct:
        source = build.once(source, 'let (/string) = builtin |> (@(import("lib/std/std.zy"))) in',
                            'let string = builtin |> (@(import("lib/std/text/trial.zy"))) in')
    (tree / "strings.zy").write_text(source)
    cli = tree / "target/release/zydeco"
    original = {p: (tree / p).read_text() for p in (build.NATIVE, build.MEMORY, build.WASM)}
    for mode in ("clean", "clock", "probe"):
        print(tree.name, mode, flush=True)
        files = original.copy()
        if mode == "clock":
            for p in (build.NATIVE, build.WASM):
                files[p] = build.clock(files[p])
        if mode == "probe":
            for wasm in (False, True):
                instrument(files, wasm, direct)
        try:
            for p in files:
                if files[p] != original[p]:
                    (tree / p).write_text(files[p])
            run(tree, "cargo", "build", "--release", "--locked", "--bin", "zydeco",
                "--target-dir", "target", "--jobs", "10")
            for target in measure.TARGETS:
                dest = tree / "artifacts" / mode / target / "strings"
                run(tree, cli, "build", "strings.zy", "-t", target, "-b", dest, "-r", tree / "runtime",
                    "--sps-fragment", "br", "--representation", "local",
                    "--sps-passes", "default", "--verify-passes")
            if direct and mode == "clean":
                for case in ("trial", "str-to-string"):
                    for target in ("interpreter", *measure.TARGETS):
                        run(tree, cli, "run", f"lib/tests/std/{case}.zy", "-t", target)
        finally:
            for p in files:
                if files[p] != original[p]:
                    (tree / p).write_text(original[p])


def test(tree):
    run(tree, "cargo", "test", "--manifest-path", "runtime/Cargo.toml", "--lib")
    run(tree, "cargo", "test", "--locked", "-p", "zydeco-host", "-p", "zydeco-abi",
        "-p", "zydeco-dynamics", "--lib")
    with patch.dict(os.environ, CARGO_TARGET_WASM32_WASIP1_RUNNER="wasmtime"):
        run(tree, "cargo", "test", "--locked", "-p", "zydeco-host", "--features", "wasm-runtime",
            "--target", "wasm32-wasip1", "--lib")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=["build", "measure", "count"])
    args = parser.parse_args()
    if args.action == "build":
        for name in VARIANTS:
            tree = WORK / name
            prepare(tree)
            if name == "direct":
                test(tree)
            compile_cases(tree)
    else:
        with patch.object(measure, "REVISIONS", VARIANTS), patch.object(measure, "cases", lambda: iter(CASES)):
            measure.measure(WORK, counts_only=args.action == "count")
