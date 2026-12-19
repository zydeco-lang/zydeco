"""Paired return-path diagnostics. Build in disposable archives only."""
import argparse
import csv
import os
from pathlib import Path
import random
import subprocess
import sys

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
BASE = HERE.with_name("2026-12-19-callback-returns")
sys.path.insert(0, str(BASE))
import study

measure = study.measure
WORK = Path(os.environ.get("RETURN_DIR", ROOT / "target/return-costs")).resolve()
PAIRS = Path(os.environ.get("PAIR_DIR", study.WORK)).resolve()
RESULTS = WORK / "results"
APPEND = [(64, 1, "ab"), (256, 1, "ab"), (256, 1, "aa"), (256, 8, "ab")]


def append():
    """Keep the original subprocess, clock interval, argument padding and oracle."""
    rng = random.Random(410812)
    RESULTS.mkdir(parents=True, exist_ok=True)
    with (RESULTS / "append.tsv").open("w") as f:
        writer = csv.writer(f, delimiter="\t", lineterminator="\n")
        writer.writerow("block trial width scale contrast first active_first slot rev active ns".split())
        for block in range(3):
            for trial in range(-1, 32):
                order = APPEND.copy()
                rng.shuffle(order)
                for width, scale, contrast in order:
                    case = ("append", width, scale * 65536 // width, ["0", None, str(width // 16)])
                    first = trial % 2
                    for slot in (first, 1 - first):
                        name = "split" if slot or contrast == "aa" else "k"
                        start = (trial // 2 + slot) % 2
                        for active in (start, 1 - start):
                            ns, _ = measure.invoke(PAIRS, name, "clock", "wasm-sps", case, active)
                            if trial >= 0:
                                writer.writerow([block, trial, width, scale, contrast, first, start,
                                                 slot, name, active, ns])
                f.flush()
            print("append block", block + 1, flush=True)


PATCH = HERE / "transport.patch"
RUNTIME = BASE.with_name("2026-12-19-allocation-sites") / "sites.patch"
SOURCE = WORK / "source"
FLAGS = {"one": {"ONE_WORD": "1"}, "split": {}, "direct": {"DIRECT_RETURN": "1"}}
for n in (1, 4):
    FLAGS[f"store{n}"] = {"EXTRA_TAGS": str(n), "SKIP_TAGS": "1"}
    FLAGS[f"load{n}"] = {"EXTRA_TAGS": str(n)}


def variants(target):
    names = [v for v in FLAGS if v != "one"]
    if target == "wasm-sps":
        names.extend(("batch", "read1", "read4"))
    return names


def build_variants(mode, batch=False):
    opts = ("one", "split", "direct") if mode == "events" else (n for n in FLAGS if n != "one")
    subprocess.run(["cargo", "build", "--locked", "--release", "--jobs", "10", "--bin", "zydeco",
                    "--target-dir", "target"], cwd=SOURCE, check=True)
    for name in opts:
        if batch and name == "direct":
            continue
        env = os.environ.copy()
        for var in ("COUNT_PATH", "ONE_WORD", "EXTRA_TAGS", "SKIP_TAGS", "DIRECT_RETURN"):
            env.pop(var, None)
        env.update(FLAGS[name])
        if mode == "events":
            env["COUNT_PATH"] = "1"
        for target in measure.TARGETS:
            alias = name
            if batch:
                if target == "exe":
                    continue
                alias = {"split": "batch", "load1": "read1", "load4": "read4"}.get(name, name)
            elif target == "wasm-sps" and name.startswith("store"):
                continue
            for src in (study.build.SCAN, "strings.zy"):
                dest = WORK / alias / "artifacts" / mode / target / Path(src).stem
                subprocess.run([SOURCE / "target/release/zydeco", "build", src, "-t", target,
                                "-b", dest, "-r", SOURCE / "runtime", "--sps-fragment", "br",
                                "--representation", "local", "--sps-passes", "default",
                                "--verify-passes"], cwd=SOURCE, env=env, check=True)


def runtime_probe(reverse=False):
    subprocess.run(["git", "apply", *(["--reverse"] if reverse else []),
                    "--include=runtime/clif.rs", "--include=lang/host/src/wasm.rs", RUNTIME],
                   cwd=SOURCE, check=True)


def build_clock(batch=False):
    paths = [SOURCE / p for p in (study.build.NATIVE, study.build.WASM)]
    originals = {p: p.read_text() for p in paths}
    try:
        for p in paths:
            p.write_text(study.build.clock(originals[p]))
        build_variants("clock", batch)
    finally:
        for p in paths:
            p.write_text(originals[p])


def build():
    study.archive("source", "4f481c8a", root=WORK)
    subprocess.run(["git", "init", "-q"], cwd=SOURCE, check=True)
    subprocess.run(["git", "apply", PATCH], cwd=SOURCE, check=True)
    runtime_probe()
    try:
        build_variants("events")
    finally:
        runtime_probe(reverse=True)
    build_clock()
    subprocess.run(["git", "apply", HERE / "batch.patch"], cwd=SOURCE, check=True)
    build_clock(batch=True)


def census():
    RESULTS.mkdir(parents=True, exist_ok=True)
    with (RESULTS / "events.tsv").open("w") as f:
        writer = csv.writer(f, delimiter="\t", lineterminator="\n")
        writer.writerow("target op width variant active push indirect entry pop match unique direct".split())
        for target in measure.TARGETS:
            for case in measure.cases():
                op, width = case[:2]
                stem = "main" if op == "scan" else "strings"
                for variant in ("one", "split", "direct"):
                    path = WORK / variant / "artifacts/events" / target / stem / stem
                    cmd = ([path.with_suffix(".exe")] if target == "exe" else
                           ["wasmtime", "run", "-W", "tail-call=y", "--", path.with_suffix(".sps.wasm")])
                    for active in (0, 1):
                        args, expected = measure.arguments(case, active)
                        p = subprocess.run([*cmd, *args], capture_output=True)
                        assert p.returncode == 0 and p.stdout == expected, (p, args)
                        counts = {}
                        for line in p.stderr.decode().splitlines():
                            marker, index, count = line.split()
                            assert marker == "COUNT" and int(index) not in counts
                            counts[int(index)] = int(count)
                        writer.writerow([target, op, width, variant, active,
                                         *(counts.get(i, 0) for i in range(1, 8))])


def transport():
    rng = random.Random(4110)
    cases = [case for case in measure.cases() if (case[0], case[1]) in
             {("scan", 128), ("split_at", 256), ("split_once", 256)}]
    RESULTS.mkdir(parents=True, exist_ok=True)
    with (RESULTS / "transport.tsv").open("w") as f:
        writer = csv.writer(f, delimiter="\t", lineterminator="\n")
        writer.writerow("trial target op width position variant active ns".split())
        for trial in range(-1, 36):
            order = [(t, c) for t in measure.TARGETS for c in cases]
            rng.shuffle(order)
            for target, case in order:
                names = variants(target)
                for pos in range(len(names)):
                    variant = names[(pos + trial) % len(names)]
                    first = (trial // len(names) + pos) % 2
                    for active in (first, 1 - first):
                        ns, _ = measure.invoke(WORK, variant, "clock", target, case, active)
                        if trial >= 0:
                            writer.writerow([trial, target, *case[:2], pos, variant, active, ns])
            f.flush()
            if (trial + 1) % 6 == 0:
                print("return rounds", trial + 1, flush=True)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    actions = {f.__name__: f for f in (build, census, append, transport)}
    parser.add_argument("action", choices=actions)
    actions[parser.parse_args().action]()
