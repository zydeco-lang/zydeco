"""Compare saved environments and peak SPS depth for both full Collatz programs."""

import argparse
from pathlib import Path
import subprocess
import tempfile
import tomllib


def measure(cli, workspace):
    directory = Path("bench/suites/tail-control/collatz-parity")
    manifest = tomllib.loads((directory / "bench.toml").read_text())
    print("source\tpolicy\tinput\tanswer\ttuples\tbytes\tpeak_words\texit_pages")
    for impl in manifest["implementations"]:
        if impl["language"] != "zydeco":
            continue
        source = directory / impl["source"]
        for policy in ("boxed", "local"):
            build = workspace / source.stem / policy
            subprocess.run([cli, "build", source, "-t", "wasm-sps", "--build-dir", build,
                            "--sps-fragment", "full", "--representation", policy, "--verify-passes"],
                           check=True, stdout=subprocess.DEVNULL)
            module = build / source.with_suffix(".sps.wasm").name
            for scale in manifest["scales"].values():
                run = subprocess.run(["wasmtime", "run", "-W", "tail-call=y", "--", module, *scale["args"]],
                                     capture_output=True, check=True)
                if run.stdout != scale["expected_stdout"].encode():
                    raise ValueError(f"Wrong answer from {module}: {run.stdout!r}")
                line, = [s for s in run.stderr.splitlines() if s.startswith(b"CAPTURES ")]
                count, size, depth, pages = map(int, line.split()[1:])
                print(source.stem, policy, *scale["args"], run.stdout.decode().strip(),
                      count, size, depth, pages, sep="\t")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("probe", type=Path, help="Wasm diagnostic CLI from wasm-probe.py")
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(dir="target") as tmp:
        measure(args.probe, Path(tmp))
