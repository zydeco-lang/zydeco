"""Build isolated release programs, collect paired measurements, or verify saved tables."""
import argparse
from collections import Counter
import os
from pathlib import Path
from statistics import median
import sys
from unittest.mock import patch

HERE = Path(__file__).resolve().parent
K = HERE.with_name("2026-12-19-allocation-sites")
os.environ.setdefault("STUDY_DIR", str(HERE.parents[2] / "target/callback-study"))
sys.path.insert(0, str(K))
from check import diff, indexed, table
from profile_sites import WORK, archive, build, measure
from run import probe

REVISIONS = {"k": "81463ddb0a05a36349454b951a78971911b636fa",
             "split": "0e42fe0635efda69f703b8489976ecc7b5ed4daf"}


def compile_revision(name):
    tree = archive(name, REVISIONS[name])
    with patch.object(build, "counters", probe):
        for mode in ("clean", "clock", "probe"):
            build.build(tree, mode)


# SPSLow IDs are local to each workload. Only the non-nullary constructors
# selected by the layout appear in the old allocation census.
SITES = {"scan": {320, 905}, "split_at": {499, 1580},
         "split_once": {499, 1801}, "append": set()}


def check(folder):
    old = indexed(K / "counters.tsv")
    counters = indexed(folder / "counters.tsv")
    times = indexed(folder / "times.tsv", timed=True)
    assert len(counters) == 2 * len(REVISIONS) * len(measure.TARGETS) * len(list(measure.cases()))
    assert len(times) == len(counters) * 2 * measure.ROUNDS
    saved = Counter()
    for row in table(K / "sites.tsv"):
        if row["rev"] != "ij" or row["kind"] != "constructor":
            continue
        op = row["op"]
        if row["value"] in {f"ValueId({i})" for i in SITES[op]}:
            assert row["details"] == "+Some" and int(row["words"]) == 2
            saved[row["target"], op, int(row["width"])] += int(row["bytes"])
    for target in measure.TARGETS:
        field = "allocated_bytes" if target == "exe" else "arena_bytes"
        for case in measure.cases():
            op, width = case[:2]
            key = target, op, width
            expected = diff(old, ("k", *key))
            assert (saved[key] > 0) == (op != "append")
            elapsed = []
            for name in REVISIONS:
                for bit in (0, 1):
                    args, stdout = measure.arguments(case, bit)
                    row = counters[name, *key, bit]
                    assert row["args"] == " ".join(args)
                    assert row["stdout"] == " ".join(stdout.decode().split())
                data = diff(counters, (name, *key))
                assert data[field] == expected[field] - (saved[key] if name == "split" else 0), (name, key, data[field], expected[field], saved[key])
                for f in expected.keys() | data.keys():
                    if f.startswith("call_") or f in {"array_copy_bytes", "bulk_bytes", "published_bytes",
                            "memory_allocate_bytes", "memory_free_bytes", "exported_bytes"}:
                        assert expected[f] == data[f], (key, name, f)
                for mode in ("clean", "clock"):
                    pairs = [[times[name, *key, bit, mode, trial] for bit in (0, 1)]
                             for trial in range(measure.ROUNDS)]
                    assert all(min(pair) > 0 for pair in pairs)
                    if mode == "clock":
                        elapsed.append([b - a for a, b in pairs])
            a, b = map(median, elapsed)
            wins = sum(before > after for before, after in zip(*elapsed))
            print(target, op, width, expected[field], data[field], f"{a/1000:.1f} {b/1000:.1f} {a/b:.2f}x", wins)
    print(f"Checked {len(counters)} counters and {len(times)} timings.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("build", "measure", "count", "check"))
    parser.add_argument("--revision", choices=REVISIONS)
    parser.add_argument("--results", type=Path, default=HERE)
    args = parser.parse_args()
    if args.action == "build":
        for name in ([args.revision] if args.revision else REVISIONS):
            compile_revision(name)
    elif args.action == "check":
        check(args.results)
    else:
        measure.REVISIONS = tuple(REVISIONS)
        measure.measure(WORK, counts_only=args.action == "count")


if __name__ == "__main__":
    main()
