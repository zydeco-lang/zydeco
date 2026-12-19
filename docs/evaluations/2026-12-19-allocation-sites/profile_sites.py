"""Build per-site probes in standalone archives, independent of timing programs."""
import argparse
from collections import Counter
import csv
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
IJ = HERE.with_name("2026-12-19-text-lowering")
sys.path.insert(0, str(IJ))
from run import build, bulk_only, measure

WORK = Path(os.environ.get("STUDY_DIR", ROOT / "target/allocation-sites")).resolve()
HISTORY = {"base": "b6eb0f7e", "i": "76ed043f", "j": "bulk-only", "ij": "40b3d678"}


def archive(name, revision, *, root=WORK):
    tree = root / name
    tree.mkdir(parents=True)
    with subprocess.Popen(["git", "archive", revision], cwd=ROOT, stdout=subprocess.PIPE) as git:
        subprocess.run(["tar", "-mxf", "-", "-C", tree], stdin=git.stdout, check=True)
        if git.wait():
            raise RuntimeError("git archive failed")
    if name == "j":
        bulk_only(tree)
    target = Path(os.environ.get("STUDY_CACHE", WORK / "cargo")).resolve()
    target.mkdir(exist_ok=True)
    (tree / "target").symlink_to(target, target_is_directory=True)
    shutil.copyfile(build.HERE / "strings.zy", tree / "strings.zy")
    return tree


def instrument(tree):
    subprocess.run(["git", "init", "-q"], cwd=tree, check=True)
    subprocess.run(["git", "apply", HERE / "sites.patch"], cwd=tree, check=True)


def compile_sites(tree):
    subprocess.run(["cargo", "build", "--locked", "--release", "--bin", "zydeco",
                    "--target-dir", "target", "--jobs", "10"], cwd=tree, check=True)
    for src in (build.SCAN, "strings.zy"):
        for target in measure.TARGETS:
            dest = tree / "sites" / target / Path(src).stem
            with (tree / f"{target}-{Path(src).name}.log").open("w") as log:
                subprocess.run([tree / "target/release/zydeco", "build", src, "-t", target,
                                "--verify-passes", "--representation", "local", "-r", "runtime",
                                "-b", dest], stderr=log, cwd=tree, check=True)


def baseline(name):
    revision = "542d0d1a" if name in ("ij", "j") else HISTORY[name]
    tree = archive(name, revision, root=WORK / "profiles")
    instrument(tree)
    compile_sites(tree)


def metadata(log):
    values, hits, environments, continuations = {}, {}, {}, {}
    for line in log.read_text().splitlines():
        if line.startswith("SITE "):
            key, source, names, value = line[5:].split("\t")
            values[key] = (source, names, value)
        if line.startswith("HIT "):
            _, index, value, words = line.split()
            hits[index] = value, int(words)
        if line.startswith("ENV "):
            _, package, env, code = line.split()
            environments[package] = env, code
        if line.startswith("KONT "):
            _, code, field, expanded = line.split()
            continuations[code] = field, expanded
    envs = {env for env, _ in environments.values()}
    saved = {env for env, _ in continuations.values()}
    for index, (key, words) in hits.items():
        source, fields, value = values[key]
        if key in continuations:
            kind = "continuation"
            env, expanded = continuations[key]
            fields = expanded + ":" + values[env][1]
            assert words == 0
        elif key in environments:
            env, code = environments[key]
            unit = values[env][2].startswith("Triv(")
            literal = "entry: Closure" in values[code][2]
            kind = "closed" if unit and literal else "closure"
            fields = values[env][1] or env
        elif value.startswith("Ctor("):
            kind = "constructor"
            fields = re.search(r'Sym\("([^"]+)"\)', value)[1]
        else:
            assert value.startswith("VCons("), value
            kind = "saved" if key in saved else "environment" if key in envs else "product"
        yield index, (key, source, kind, fields or "-", words)


def census(tree, target, case, active):
    stem = "main" if case[0] == "scan" else "strings"
    program = tree / "sites" / target / stem / stem
    cmd = ([program.with_suffix(".exe")] if target == "exe" else
           ["wasmtime", "run", "-W", "tail-call=y", "--", program.with_suffix(".sps.wasm")])
    args, answer = measure.arguments(case, active)
    out = subprocess.run(cmd + args, capture_output=True, check=True)
    assert out.stdout == answer
    counts = Counter()
    for line in out.stderr.decode().splitlines():
        marker, index, n = line.split()
        assert marker == "COUNT"
        counts[index] += int(n)
    return counts


def collect(names, output, *, root=WORK):
    with output.open("w") as f:
        writer = csv.writer(f, delimiter="\t", lineterminator="\n")
        writer.writerow("rev target op width value source kind details words events bytes".split())
        for name in names:
            tree = root / name
            for target in measure.TARGETS:
                for case in measure.cases():
                    op, width = case[:2]
                    stem = "main" if op == "scan" else "strings"
                    table = dict(metadata(tree / f"{target}-{stem}.zy.log"))
                    counts = census(tree, target, case, 1)
                    counts.subtract(census(tree, target, case, 0))
                    totals = Counter()
                    for i, count in sorted(counts.items(), key=lambda e: int(e[0])):
                        if count == 0:
                            continue
                        if int(i) >= 16000:
                            words = int(i) - 16000
                            value, source, kind, fields = "runtime", "reify_ctor_payload", "reified", str(words)
                        else:
                            value, source, kind, fields, words = table[i]
                        size = 0 if kind == "continuation" else 8 * (words + (target == "exe"))
                        totals[kind] += count * size
                        writer.writerow([name, target, op, width, value, source, kind, fields,
                                         words, count, count * size])
                    print(name, target, op, width, sum(totals.values()), dict(totals))


def build_timed(name):
    from run import probe
    from unittest.mock import patch

    tree = archive(name, "542d0d1a" if name == "ij" else "81463ddb0a05a36349454b951a78971911b636fa")
    with patch.object(build, "counters", probe):
        for mode in ("clean", "clock", "probe"):
            build.build(tree, mode)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("sites", "build", "measure", "count"))
    args = parser.parse_args()
    if args.action == "sites":
        for name in HISTORY:
            baseline(name)
        (WORK / "results").mkdir(exist_ok=True)
        collect(HISTORY, WORK / "results/sites.tsv", root=WORK / "profiles")
    elif args.action == "build":
        for name in ("ij", "k"):
            build_timed(name)
    else:
        measure.REVISIONS = ("ij", "k")
        measure.measure(WORK, counts_only=args.action == "count")
