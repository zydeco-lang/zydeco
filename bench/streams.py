"""Isolate stream specialization on native and Wasm. Run from the repository root."""

import argparse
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


def native(build, source, args):
    path = build / "metrics.json"
    env = dict(os.environ, ZYDECO_BENCH_METRICS_PATH=str(path.resolve()))
    actual = output(build / source.with_suffix(".exe").name, args, env=env)
    metrics = json.loads(path.read_bytes())
    path.unlink()
    return actual, metrics["allocated_bytes"], metrics["collections"], "-"


def wasm(build, source, args):
    module = build / source.with_suffix(".sps.wasm").name
    run = subprocess.run(["wasmtime", "run", "-W", "tail-call=y", "--", module, *args],
                         capture_output=True, check=True)
    counts = [line.split()[1] for line in run.stderr.splitlines() if line.startswith(b"ALLOCATIONS ")]
    count, = counts
    return run.stdout, "-", "-", int(count)


def measure(workspace, directory, sources, inputs, probe):
    reference = workspace / "reference"
    subprocess.run(["rustc", "-O", directory / "main.rs", "-o", reference], check=True)
    expected = {args: output(reference, args) for args in inputs}
    for args, oracle in inputs.items():
        if oracle is not None and oracle != expected[args]:
            raise ValueError(f"Rust disagrees with manifest for {args}")

    target = "wasm-sps" if probe else "exe"
    for (mode, plan), source in itertools.product(PLANS.items(), sources):
        build = workspace / mode / source.stem
        subprocess.run([
            probe or "target/release/zydeco", "build", source, "-t", target,
            "--build-dir", build, "--sps-fragment", "br", "--representation", "local",
            "--sps-passes", plan, "--verify-passes",
        ], check=True, stdout=subprocess.DEVNULL)
        for args, answer in expected.items():
            actual, *metrics = (wasm if probe else native)(build, source, args)
            if actual != answer:
                raise ValueError(f"{source} {mode} {args}: {actual!r} != {answer!r}")
            print(mode, source.stem, *args, actual.decode().strip(), *metrics, sep="\t")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--pull-push", action="store_true")
    parser.add_argument("--wasm-probe", type=Path, help="CLI produced by wasm-probe.py")
    args = parser.parse_args()
    name = "codata-streams" if args.pull_push else "retained-stream-query"
    directory = Path("bench/suites/control-codata") / name
    manifest = tomllib.loads((directory / "bench.toml").read_text())
    sources = [directory / i["source"] for i in manifest["implementations"] if i["language"] == "zydeco"]
    scales = manifest["scales"]
    oracles = {tuple(s["args"]): s["expected_stdout"].encode() for s in scales.values()}
    axes = zip(scales["smoke"]["args"], scales["standard"]["args"], strict=True)
    inputs = {args: oracles.get(args) for args in itertools.product(*axes)}
    labels = ["items"] if args.pull_push else ["nodes", "items"]
    print("plan", "source", *labels, "answer", "allocated_bytes", "collections", "wasm_allocations", sep="\t")
    with tempfile.TemporaryDirectory(dir="target") as tmp:
        measure(Path(tmp), directory, sources, inputs, args.wasm_probe)


if __name__ == "__main__":
    main()
