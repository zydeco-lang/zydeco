"""Collect the two tables from the repository root. Requires Python 3.11+ and Wasmtime."""

import csv
import json
import os
import re
import subprocess
import sys
import tempfile
import tomllib
from pathlib import Path


HERE = Path(__file__).resolve().parent
CLI = Path("target/debug/zydeco")
PAIR = "normalize,localize"
PREFIX = PAIR + ",specialize"
EXIT_PLANS = ("none", PAIR, PREFIX, PREFIX + ",contify", PREFIX + "," + PAIR, "default")
ARGUMENTS = ((), ("marker",))


def build(source, fragment, plan, target, *options):
    return subprocess.run(
        [CLI, "build", source, "--target", target, "--sps-fragment", fragment,
         "--sps-passes", plan, "--verify-passes", *options],
        capture_output=True, check=True,
    )


def sources():
    yield from sorted(Path("lib/tests/cbv").glob("*.zy"))
    # The source programs in the sps_fragments integration suite.
    for stem in (
        "codata-order comatch constructor-fallback-sharing constructor-fallthrough dispatch "
        "fact fix-closure fn-cmp-ret kont-clone let-stack literal-pattern local-normalization "
        "nested-constructor-patterns procedures representation-policies tagged-values"
    ).split():
        yield Path("lib/tests/core") / f"{stem}.zy"
    for manifest in sorted(Path("bench/suites").glob("*/*/bench.toml")):
        for impl in tomllib.loads(manifest.read_text())["implementations"]:
            if impl["language"] == "zydeco":
                yield manifest.parent / impl["source"]


def passes(rows):
    plan = (PAIR + ",specialize,contify," + PAIR).split(",")
    rows.writerow(["source", "normalize1", "localize1", "specialize", "contify", "normalize2", "localize2"])
    for source in sources():
        dump = build(source, "br", "default", "zir", "--dump-passes").stderr.decode()
        pattern = r"^(before|after) SPS ([a-z]+)\[([0-9]+)\].*$"
        headers = list(re.finditer(pattern, dump, re.M))
        expected = [(when, name, str(i)) for i, name in enumerate(plan, 1) for when in ("before", "after")]
        if [h.groups() for h in headers] != expected:
            raise ValueError(f"Unexpected pass sequence for {source}")
        ends = [h.start() for h in headers[1:]] + [len(dump)]
        bodies = [dump[h.end():end].strip() for h, end in zip(headers, ends)]
        rows.writerow([source, *(int(a != b) for a, b in zip(bodies[::2], bodies[1::2]))])


def run(*args, **env):
    return subprocess.check_output(args, env={**os.environ, **env}, text=True)


def probes(rows):
    sites = (b"pack-closure(", b"pack-continuation(", b"open-closure ", b"<extern:write_int/")
    rows.writerow(["source", "fragment", "passes", "closures", "konts", "opens", "writes",
                   "interpreter", "native", "wasm", "native_bytes", "collections", "agreement"])
    for name in ("via-cbv", "applied-match", "nested-return"):
        source = Path("lib/tests/core/nested-return.zy") if name == "nested-return" else HERE / f"{name}.zy"
        oracle = [run(CLI, "run", source, "--", *args) for args in ARGUMENTS]
        plans = EXIT_PLANS if name == "nested-return" else ("none", "normalize", PAIR, "default")
        for fragment in ("br", "dup", "full"):
            for plan in plans:
                low = build(source, fragment, plan, "zir").stdout
                with tempfile.TemporaryDirectory(dir="target") as tmp:
                    for target in ("exe", "wasm-sps"):
                        build(source, fragment, plan, target, "--build-dir", tmp, "--representation", "local")
                    native, wasm, sizes, gcs = [], [], [], []
                    for i, args in enumerate(ARGUMENTS):
                        metrics = Path(tmp) / f"{i}.json"
                        native.append(run(Path(tmp) / f"{name}.exe", *args, ZYDECO_BENCH_METRICS_PATH=str(metrics)))
                        wasm.append(run("wasmtime", Path(tmp) / f"{name}.sps.wasm", *args))
                        data = json.loads(metrics.read_text())
                        sizes.append(str(data["allocated_bytes"]))
                        gcs.append(str(data["collections"]))
                    agree = oracle == native == wasm
                    if not agree:
                        print(f"Output mismatch for {name} {fragment} {plan}", file=sys.stderr)
                    rows.writerow([name, fragment, plan, *(low.count(token) for token in sites),
                                   *("/".join(pair) for pair in (oracle, native, wasm, sizes, gcs)),
                                   "yes" if agree else "NO"])


if __name__ == "__main__":
    if sys.argv[1:] not in (["passes"], ["probes"]):
        sys.exit("Use reproduce.py passes or reproduce.py probes")
    try:
        writer = csv.writer(sys.stdout, delimiter="\t", lineterminator="\n")
        {"passes": passes, "probes": probes}[sys.argv[1]](writer)
    except subprocess.CalledProcessError as error:
        if error.stderr:
            sys.stderr.buffer.write(error.stderr)
        raise
