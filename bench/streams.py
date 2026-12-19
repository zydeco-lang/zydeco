"""Isolate stream specialization in native executables. Run from the repository root."""

import itertools
import json
import os
from pathlib import Path
import subprocess
import tempfile
import tomllib


PLANS = {
    "base": "normalize,localize,normalize,localize",
    "specialize": "normalize,localize,specialize,normalize,localize",
}


def output(exe, args, **kwargs):
    return subprocess.check_output([exe, *args], **kwargs)


def measure(workspace, directory, inputs):
    reference = workspace / "reference"
    subprocess.run(["rustc", "-O", directory / "main.rs", "-o", reference], check=True)
    expected = {args: output(reference, args) for args in inputs}
    for args, oracle in inputs.items():
        if oracle is not None and oracle != expected[args]:
            raise ValueError(f"Rust disagrees with manifest for {args}")

    for mode, plan in PLANS.items():
        build = workspace / mode
        subprocess.run([
            "target/release/zydeco", "build", directory / "main.zy", "-t", "exe",
            "--build-dir", build, "--sps-fragment", "br", "--representation", "local",
            "--sps-passes", plan, "--verify-passes",
        ], check=True, stdout=subprocess.DEVNULL)
        for args, answer in expected.items():
            path = build / "metrics.json"
            env = dict(os.environ, ZYDECO_BENCH_METRICS_PATH=str(path.resolve()))
            actual = output(build / "main.exe", args, env=env)
            if actual != answer:
                raise ValueError(f"{mode} {args}: {actual!r} != {answer!r}")
            metrics = json.loads(path.read_bytes())
            path.unlink()
            print(mode, *args, actual.decode().strip(), metrics["allocated_bytes"],
                  metrics["collections"], sep="	")


def main():
    directory = Path("bench/suites/control-codata/retained-stream-query")
    scales = tomllib.loads((directory / "bench.toml").read_text())["scales"]
    oracles = {tuple(s["args"]): s["expected_stdout"].encode() for s in scales.values()}
    axes = zip(scales["smoke"]["args"], scales["standard"]["args"], strict=True)
    inputs = {args: oracles.get(args) for args in itertools.product(*axes)}
    print("plan	nodes	items	answer	allocated_bytes	collections")
    with tempfile.TemporaryDirectory(dir="target") as tmp:
        measure(Path(tmp), directory, inputs)


if __name__ == "__main__":
    main()
