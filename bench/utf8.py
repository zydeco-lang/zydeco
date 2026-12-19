"""Measure the UTF-8 view and copy loops. Run from the repository root with the Wasm probe."""

import argparse
import ast
import itertools
import json
import os
from pathlib import Path
import subprocess
import tempfile
import tomllib


DIRECTORY = Path("bench/suites/memory-functors/utf8-scanner")
CLI = Path("target/release/zydeco")


def inputs():
    # Same byte stream at every width. The Rust reference determines the exact scalar count.
    cases = list(itertools.product([65536], [0, 25, 50, 75, 100], [8, 16, 32, 64, 128, 256, 800]))
    # 24 ASCII bytes and 64 fully multibyte bytes both encode 24 scalars.
    # Pair the first row with (65536, 100, 64), then repeat at 100 windows.
    cases.extend([(24576, 0, 24), (2400, 0, 24), (6400, 100, 64),
                  (1608, 37, 792), (4088, 63, 40)])
    # Stop at scalar boundaries inside the last block to check allocation rounding.
    cases.extend([(9, 0, 8), (10, 100, 8), (12, 100, 64), (802, 100, 24)])
    return sorted(set(cases) | {(0, percent, width) for _, percent, width in cases})


def build(cli, source, target, directory):
    subprocess.run([cli, "build", source, "-t", target, "--build-dir", directory,
                    "--sps-fragment", "br", "--representation", "local", "--sps-passes", "default",
                    "--verify-passes"], check=True, stdout=subprocess.DEVNULL)
    if target == "exe":
        return [directory / source.with_suffix(".exe").name]
    return ["wasmtime", "run", "-W", "tail-call=y", "--", directory / source.with_suffix(".sps.wasm").name]


def checked(command, args, expected, **kwargs):
    result = subprocess.run([*command, *args], capture_output=True, **kwargs)
    if result.returncode or result.stdout != expected:
        raise ValueError(f"{command} {args}: expected {expected!r}, got {result}")
    return result.stderr


def check_boundaries(reference, programs, scales):
    for scale in scales.values():
        for program in [reference, *programs]:
            checked(program, scale["args"], scale["expected_stdout"].encode())
    # Check prefix recovery separately from the valid-input measurements.
    for length, percent, fault in [(9, 0, 0), (9, 100, 0), (48, 50, 31), (807, 100, 0),
                                   (1616, 100, 1), (1616, 100, 800), (1616, 100, 801), (1616, 100, 806)]:
        args = list(map(str, (length, percent, fault)))
        expected = subprocess.check_output([*reference, *args])
        for width in ("8", "24", "792", "800"):
            for program in programs:
                checked(program, [*args, width], expected)
    # The decimal parser accepts a sign and leading zeros. A tagged Int must not wrap 2**63 + 8 to 8.
    args = ["8", "50", "0"]
    expected = subprocess.check_output([*reference, *args])
    for program in [reference, *programs]:
        checked(program, [*args, "+008"], expected)
    for width in ("0", "-8", "7", "12", "808", "bad", "+", str(2**63 + 8)):
        for program in [reference, *programs]:
            result = subprocess.run([*program, *args, width], capture_output=True)
            if result.returncode != 2 or result.stdout:
                raise ValueError(f"Expected exit 2 and empty stdout for invalid width: {result}")


def measure(probe, workspace):
    manifest = tomllib.loads((DIRECTORY / "bench.toml").read_text())
    executable = workspace / "reference"
    subprocess.run(["rustc", "--edition", "2024", "-O", DIRECTORY / "main.rs", "-o", executable], check=True)
    reference = [executable]
    cases = inputs()
    answers = {(n, p): subprocess.check_output([*reference, str(n), str(p), "0"])
               for n, p in sorted({(n, p) for n, p, _ in cases})}
    metrics = workspace / "metrics.json"
    env = dict(os.environ, ZYDECO_BENCH_METRICS_PATH=str(metrics.resolve()))
    print("source", "bytes", "percent", "width", "windows", "scalars", "checksum", "native_bytes",
          "wasm_calls", "wasm_generated_bytes", "wasm_arena_bytes", "returns0", "returns1", "returns2", sep="\t")
    for impl in manifest["implementations"]:
        if impl["language"] != "zydeco":
            continue
        source = DIRECTORY / impl["source"]
        native = build(CLI, source, "exe", workspace / "native")
        wasm = build(CLI, source, "wasm-sps", workspace / "wasm")
        diagnostic = build(probe, source, "wasm-sps", workspace / "diagnostic")
        check_boundaries(reference, [native, wasm, diagnostic], manifest["scales"])
        for length, percent, width in cases:
            args = list(map(str, (length, percent, 0, width)))
            expected = answers[length, percent]
            scalars, checksum, error = map(int, expected.splitlines())
            if error:
                raise ValueError(f"Invalid input in allocation sweep: {args}")
            checked(reference, args, expected)
            checked(native, args, expected, env=env)
            allocated = json.loads(metrics.read_bytes())["allocated_bytes"]
            metrics.unlink()
            checked(wasm, args, expected)
            stderr = checked(diagnostic, args, expected)
            stats = dict(line.split(" ", 1) for line in stderr.decode().splitlines())
            windows = (length + width - 1) // width
            print(source.stem, length, percent, width, windows, scalars, checksum, allocated,
                  stats["ALLOCATIONS"], stats["GENERATED_BYTES"], stats["ARENA_BYTES"],
                  *ast.literal_eval(stats["RETURNS"]), sep="\t")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("probe", type=Path, help="Wasm diagnostic CLI from bench/wasm-probe.py")
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(dir="target") as tmp:
        measure(args.probe, Path(tmp))
