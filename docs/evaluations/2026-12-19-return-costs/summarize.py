"""Validate and summarize raw timing intervals and separate event counts."""
from math import comb
from pathlib import Path
from statistics import median
import sys

from experiment import APPEND, BASE, HERE, measure, study, variants


def interval(xs):
    """Two-sided order-statistic interval for the population median, assuming independent pairs."""
    n = len(xs)
    ordered = sorted(xs)
    tail = 0
    for i in range(n):
        tail += comb(n, i)
        if 40 * tail > 2 ** n:
            return median(xs), ordered[i], ordered[-1 - i]


def table(folder, name, size):
    rows = list(study.table(folder / (name + ".tsv")))
    assert len(rows) == size, (name, len(rows))
    return rows


def events(folder):
    rows = table(folder, "events", 108)
    history = study.indexed(BASE / "counters.tsv")
    seen = set()
    path = {}
    for row in rows:
        target, op, width = row["target"], row["op"], int(row["width"])
        variant, active = row["variant"], int(row["active"])
        key = target, op, width
        assert (*key, variant, active) not in seen
        seen.add((*key, variant, active))
        push, indirect, entry, pop, match, unique, direct = (
            int(row[f]) for f in "push indirect entry pop match unique direct".split())
        field, size = ("allocated_bytes", 24) if target == "exe" else ("arena_bytes", 16)
        saved = study.diff(history, ("k", *key))[field] - study.diff(history, ("split", *key))[field]
        assert entry * size == saved * active and 0 <= unique <= entry
        assert push == pop == (0 if variant == "one" else entry)
        assert entry == match == indirect + direct
        assert direct == (unique if variant == "direct" else 0)
        if active:
            previous = path.setdefault((op, width), (entry, unique))
            assert previous == (entry, unique)
    for t in measure.TARGETS:
        for op, width, *_ in measure.cases():
            for v in ("one", "split", "direct"):
                assert all((t, op, width, v, bit) in seen for bit in (0, 1))
    print("Returns and unique destinations per batch", path)
    return path


def timings(folder, path):
    records = {}
    for index, row in enumerate(table(folder, "transport", 3240)):
        t, op, w = row["target"], row["op"], int(row["width"])
        trial, pos = int(row["trial"]), int(row["position"])
        v, ns = row["variant"], int(row["ns"])
        names = variants(t)
        assert ns > 0 and pos in range(len(names)) and names[(trial + pos) % len(names)] == v
        assert int(row["active"]) == (trial // len(names) + pos + index) % 2
        key = t, op, w, trial, v, int(row["active"])
        assert key not in records
        records[key] = ns
    for target in measure.TARGETS:
        for op, w in (("scan", 128), ("split_at", 256), ("split_once", 256)):
            count, unique = path[op, w]
            def net(v, trial):
                key = target, op, w, trial, v
                return records[*key, 1] - records[*key, 0]
            def contrast(a, b, n):
                delta = [(net(a, i) - net(b, i)) / n for i in range(36)]
                mid, lo, hi = interval(delta)
                return f"{mid:.3f} [{lo:.3f},{hi:.3f}]"
            print(target, op, "ns per event")
            base = "batch" if target == "wasm-sps" else "split"
            for n in (1, 4):
                read = f"read{n}" if target == "wasm-sps" else f"load{n}"
                print(n, "push", contrast(f"store{n}", base, n * count),
                      "pop+OR", contrast(read, f"store{n}", n * count),
                      "pair", contrast(read, base, n * count),
                      "production", contrast(f"load{n}", "split", n * count))
            print("batch", "split us", median(net("split", i) for i in range(36)) / 1000,
                  "one more tag us", contrast("load1", "split", 1000),
                  "direct wins", sum(net("split", i) > net("direct", i) for i in range(36)))
            print("indirect", contrast("split", "direct", unique),
                  "us/batch", contrast("split", "direct", 1000))


def append(folder):
    records = {}
    for index, row in enumerate(table(folder, "append", 1536)):
        b, i, w, s, first, start, slot, active, ns = (int(row[k]) for k in
            "block trial width scale first active_first slot active ns".split())
        assert ns > 0 and first == i % 2 and start == (i // 2 + slot) % 2
        assert slot == (first + index // 2) % 2 and active == (start + index) % 2
        contrast = row["contrast"]
        assert row["rev"] == ("split" if slot or contrast == "aa" else "k")
        key = w, s, contrast, b * 32 + i, slot, active
        assert b in range(3) and i in range(32) and key not in records
        records[key] = ns
    for row in study.table(BASE / "times.tsv"):
        if (row["op"], row["mode"], row["target"], row["width"]) == ("append", "clock", "wasm-sps", "256"):
            records[256, 1, "old", int(row["round"]), int(row["rev"] == "split"), int(row["active"])] = int(row["ns"])
    for key in [(256, 1, "old"), *APPEND]:
        n = 12 if key[-1] == "old" else 96
        def us(slot, bit):
            return [records[*key, i, slot, bit] / 1000 for i in range(n)]
        net = [[a - c for a, c in zip(us(j, 1), us(j, 0))] for j in range(2)]
        diffs = [b - a for a, b in zip(*net)]
        print(*key, "us", *(round(median(series), 3) for series in net),
              "paired", *(round(x, 3) for x in interval(diffs)), "wins", sum(x < 0 for x in diffs))
        if n == 96:
            print("blocks", *(round(median(diffs[i:i+32]), 3) for i in range(0, n, 32)),
                  "first 0/1", *(round(median(diffs[i::2]), 3) for i in (0, 1)))


if __name__ == "__main__":
    folder = Path(sys.argv[1]) if len(sys.argv) > 1 else HERE
    if not __debug__:
        raise RuntimeError("Verification requires Python assertions")
    path = events(folder)
    append(folder)
    timings(folder, path)
