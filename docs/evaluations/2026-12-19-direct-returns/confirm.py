"""Independent follow-up on Wasm split_at and the negative append control."""
import argparse
import csv
from pathlib import Path
import random
from statistics import median

from paired import HERE, interval, measure, study

CASES = [("append", 256, "ab"), ("append", 256, "aa"),
         ("split_at", 64, "ab"), ("split_at", 256, "ab")]


def schedule():
    rng = random.Random(190012)
    for block in range(3):
        for trial in range(-1, 32):
            order = CASES.copy()
            rng.shuffle(order)
            for op, w, contrast in order:
                first = trial % 2
                for slot in (first, 1 - first):
                    rev = "direct" if slot or contrast == "aa" else "indirect"
                    start = (trial // 2 + slot) % 2
                    for bit in (start, 1 - start):
                        yield block, trial, op, w, contrast, slot, rev, bit


def measure_again(folder):
    inputs = {case[:2]: case for case in measure.cases()}
    with (folder / "confirm.tsv").open("w") as f:
        write = csv.writer(f, delimiter="\t", lineterminator="\n").writerow
        write("block trial op width contrast slot rev active ns".split())
        for record in schedule():
            block, trial, op, w, contrast, slot, rev, bit = record
            ns, _ = measure.invoke(study.WORK, rev, "clock", "wasm-sps", inputs[op, w], bit)
            if trial >= 0:
                write([*record, ns])


def check(folder):
    rows = study.table(folder / "confirm.tsv")
    values = {}
    for record in schedule():
        block, trial, op, w, contrast, slot, rev, bit = record
        if trial < 0:
            continue
        row = next(rows)
        assert list(row.values())[:-1] == list(map(str, record))
        ns = int(row["ns"])
        assert ns > 0
        values[op, w, contrast, block * 32 + trial, slot, bit] = ns
    assert next(rows, None) is None and len(values) == 1536
    for key in CASES:
        nets = [[values[*key, i, slot, 1] - values[*key, i, slot, 0] for i in range(96)]
                for slot in (0, 1)]
        saved = [a - b for a, b in zip(*nets)]
        blocks = [median(saved[i:i+32]) for i in range(0, 96, 32)]
        print(*key, *(f"{x/1000:.2f}" for x in [*map(median, nets), *interval(saved), *blocks]),
              sum(x > 0 for x in saved))


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("Run without -O to verify samples")
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("measure", "check"))
    parser.add_argument("--results", type=Path, default=HERE)
    args = parser.parse_args()
    if args.action == "measure":
        out = study.WORK / "results"
        measure_again(out)
        check(out)
    else:
        check(args.results)
