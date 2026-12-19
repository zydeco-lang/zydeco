"""Cross-check application diagnostics against independent Rust answers."""

import ast
from pathlib import Path
import subprocess
import sys
import tempfile


def record(workspace, cli, workload, variant, inputs, plan="default"):
    directory = Path("bench/suites") / workload
    reference = workspace / "reference"
    subprocess.run(["rustc", "--edition", "2024", "-O", directory / "main.rs", "-o", reference], check=True)
    for name in ("main", variant):
        subprocess.run([cli, "build", directory / f"{name}.zy", "-t", "wasm-sps", "--verify-passes",
                        "--sps-passes", plan, "-b", workspace], check=True, stdout=subprocess.DEVNULL)
        module = workspace / f"{name}.sps.wasm"
        for values in inputs:
            args = list(map(str, values))
            expected = subprocess.check_output([reference, *args])
            cmd = ["wasmtime", "run", "-W", "tail-call=y", "--", module, *args]
            result = subprocess.run(cmd, capture_output=True, check=True)
            if result.stdout != expected:
                raise ValueError(f"{workload} {name} {values}: {result.stdout!r} != {expected!r}")
            stats = dict(line.split(" ", 1) for line in result.stderr.decode().splitlines())
            calls = ast.literal_eval(stats["TAIL_CALLS"])
            returns = ast.literal_eval(stats["RETURNS"])
            reads = "-"
            if variant == "compressed":
                diag = subprocess.run([*cmd, "--reads"], capture_output=True, check=True)
                links, hits, reads = map(int, diag.stdout.splitlines())
                n, _, rounds = values
                plain = (n * (links + 2) + links * (links + 1) // 2) * rounds
                # Each later find traverses at most one edge twice after the initial compression.
                short = (4 * n + 2 * links) * rounds + 2 * (links - 1) if links and rounds else plain
                want = plain if name == "main" else short
                if [links, hits] != list(map(int, expected.splitlines()[:2])) or reads != want:
                    raise ValueError(f"unexpected parent reads for {values}")
            print(workload, name, plan, " ".join(args), *returns, *calls, stats["ALLOCATIONS"], reads, sep="\t")


def main(cli):
    print("workload\tsource\tplan\targs\treturns0\treturns1\treturns2\tdirect\tindirect\tallocations\treads")
    with tempfile.TemporaryDirectory(dir="target") as tmp:
        work = Path(tmp)
        record(work, cli, "effects-monads/log-analyzer", "decoded",
               [(0, 6, 13), (8, 4, 1), (20000, 6, 13)])
        record(work, cli, "data-gc/tree-traversal", "direct",
               [(0, 4, 0), (32, 1, 0), (31, 2, 1), (30000, 4, 0)])
        record(work, cli, "memory-functors/utf8-scanner", "copy",
               [(0, 100, 0), (9, 100, 0), (48, 50, 31), (65536, 50, 0)])
        record(work, cli, "data-gc/union-find", "compressed",
               [(0, 100, 1), (8, 0, 3), (8, 100, 0), (24, 50, 2), (512, 75, 4), (2048, 90, 6)])
        for plan in ("default", "none"):
            record(work, cli, "control-codata/state-machine", "direct",
                   [(0, 4, 45), (37, 4, 45), (1000, 4, 45)], plan)


if __name__ == "__main__":
    main(sys.argv[1])
