"""Build and compare release compilers with indirect and direct constructor returns."""
import argparse
import os
from pathlib import Path
from statistics import median
import sys

HERE = Path(__file__).resolve().parent
COST = HERE.with_name("2026-12-19-return-costs")
os.environ.setdefault("STUDY_DIR", str(HERE.parents[2] / "target/direct-returns"))
sys.path.insert(0, str(COST))
from summarize import interval
from experiment import BASE, measure, study

REVISIONS = {"indirect": "3518089ae71da5538850940d2fef049e88899215",
             "direct": "0a804eb0edc149bf3ce300e39b9eeccb9dafe5e2"}
ROUNDS = 36


def check(folder):
    historical = study.indexed(BASE / "counters.tsv")
    counts = study.indexed(folder / "counters.tsv")
    times = study.indexed(folder / "times.tsv", timed=True)
    assert len(counts) == len(historical) == 72
    assert len(times) == len(counts) * 2 * ROUNDS
    for target in measure.TARGETS:
        for case in measure.cases():
            op, width = case[:2]
            key = target, op, width
            intervals, processes = [], []
            for rev in REVISIONS:
                for bit in (0, 1):
                    args, expected = measure.arguments(case, bit)
                    row = counts[rev, *key, bit]
                    assert row["args"] == " ".join(args)
                    assert row["stdout"] == " ".join(expected.decode().split())
                    old = historical["split", *key, bit]
                    changes = {k: (old[k], row[k]) for k in old if k != "rev" and old[k] != row[k]}
                    assert not changes, (key, rev, bit, changes)
                for mode in ("clean", "clock"):
                    pairs = [[times[rev, *key, bit, mode, i] for bit in (0, 1)] for i in range(ROUNDS)]
                    assert all(min(pair) > 0 for pair in pairs)
                    if mode == "clock":
                        intervals.append([b - a for a, b in pairs])
                    else:
                        processes.append(median(b for _, b in pairs) / 1e6)
            before, after = intervals
            a, b = median(before), median(after)
            saved = [x - y for x, y in zip(before, after)]
            mid, lo, hi = interval(saved)
            print(target, op, width, f"{a/1e3:.2f} {b/1e3:.2f} {100 * (a-b)/a:+.2f}%",
                  f"{mid/1e3:+.2f} {lo/1e3:+.2f} {hi/1e3:+.2f}", sum(x > 0 for x in saved),
                  f"{processes[0]:.3f} {processes[1]:.3f}")
    print(f"Checked {len(counts)} counters and {len(times)} intervals.")


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("Run without -O to verify samples")
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("build", "measure", "check"))
    parser.add_argument("--revision", choices=REVISIONS)
    parser.add_argument("--results", type=Path, default=HERE)
    args = parser.parse_args()
    if args.action == "build":
        study.REVISIONS = REVISIONS
        for rev in ([args.revision] if args.revision else REVISIONS):
            study.compile_revision(rev)
    elif args.action == "measure":
        measure.REVISIONS = tuple(REVISIONS)
        measure.ROUNDS = ROUNDS
        measure.measure(study.WORK)
        check(study.WORK / "results")
    else:
        check(args.results)
