"""Reconcile all four profiles with the archived counters and check the paired K runs."""
from collections import Counter, defaultdict
import csv
from pathlib import Path
from statistics import median
import sys

from profile_sites import HERE, HISTORY, IJ, measure


def table(path):
    with path.open() as f:
        yield from csv.DictReader(f, delimiter="\t")


def indexed(path, timed=False):
    rows = {}
    for row in table(path):
        key = row["rev"], row["target"], row["op"], int(row["width"]), int(row["active"])
        if timed:
            key += row["mode"], int(row["round"])
        assert key not in rows, key
        rows[key] = int(row["ns"]) if timed else row
    return rows


def diff(rows, key):
    active, control = (rows[*key, bit] for bit in (1, 0))
    return Counter({k: int(active[k] or 0) - int(control[k] or 0)
                    for k in list(active)[7:]})


def reconcile(path):
    history = indexed(IJ / "counters.tsv")
    profiles = defaultdict(Counter)
    events = defaultdict(Counter)
    for row in table(path):
        key = row["rev"], row["target"], row["op"], int(row["width"])
        kind = row["kind"]
        words, count, size = (int(row[k]) for k in ("words", "events", "bytes"))
        assert count > 0 and size == count * (0 if kind == "continuation" else
                                                8 * (words + (key[1] == "exe"))), row
        profiles[key][kind] += size
        events[key][kind] += count
    assert len(profiles) * 2 == len(history)
    for target in measure.TARGETS:
        for width in (8, 128, 800):
            scan = events["ij", target, "scan", width]
            assert scan["closed"] == 2 * (65536 + 45056)
            assert scan["constructor"] == 65536 + 45056
        assert events["ij", target, "scan", 128]["continuation"] == 353792
    assert events["ij", "exe", "split_once", 256]["reified"] == 12800
    for (name, target, op, width), groups in profiles.items():
        key = HISTORY[name], target, op, width
        data = diff(history, key)
        n = 65536 // width
        # One managed result per scan window or append and two per split.
        if op == "scan":
            n += int(65536 % width != 0)
        if op.startswith("split"):
            n *= 2
        native = target == "exe"
        published = data["published_bytes"]
        assert data["call_memory_to_string"] == n
        assert published == 65536 - (n // 2 if op == "split_once" else 0)
        # split_once omits one delimiter, leaving its suffix one byte short of alignment.
        output = 65536 + n * (16 if native else 8)
        total = data["allocated_bytes" if native else "arena_bytes"]
        assert groups.total() + output == total, (key, groups, total, output)
        assert groups["saved"] == 0, key
        groups["output"] = output
        if name == "ij":
            print(target, op, width, "total", total, "closed", groups["closed"],
                  "continuations", events[name, target, op, width]["continuation"])
    for target in measure.TARGETS:
        for op, width, *_ in measure.cases():
            key = target, op, width
            assert profiles["base", *key] == profiles["i", *key]
            assert profiles["j", *key] == profiles["ij", *key]
    return profiles, history


def compare(folder, profiles, history):
    rows = indexed(folder / "counters.tsv")
    times = indexed(folder / "times.tsv", timed=True)
    assert len(rows) == 2 * 2 * len(measure.TARGETS) * len(list(measure.cases()))
    assert len(times) == len(rows) * 2 * measure.ROUNDS
    for target in measure.TARGETS:
        field = "allocated_bytes" if target == "exe" else "arena_bytes"
        for case in measure.cases():
            op, width = case[:2]
            key = target, op, width
            old = diff(history, (HISTORY["ij"], *key))
            net = []
            for name in ("ij", "k"):
                data = diff(rows, (name, *key))
                for bit in (0, 1):
                    args, stdout = measure.arguments(case, bit)
                    row = rows[name, *key, bit]
                    assert row["args"] == " ".join(args) and row["stdout"] == " ".join(stdout.decode().split())
                for f in set(data) | set(old):
                    if f.startswith("call_") or f in ("array_copy_bytes", "published_bytes",
                            "memory_allocate_bytes", "memory_free_bytes", "exported_bytes", "bulk_bytes"):
                        assert old[f] == data[f], (name, key, f, old[f], data[f])
                expected = old[field] - (profiles["ij", *key]["closed"] if name == "k" else 0)
                assert data[field] == expected, (name, key, data[field], expected)
                for mode in ("clean", "clock"):
                    pairs = [[times[name, *key, bit, mode, trial] for bit in (0, 1)]
                             for trial in range(measure.ROUNDS)]
                    assert all(min(pair) > 0 for pair in pairs)
                    if mode == "clock":
                        net.append([b - a for a, b in pairs])
            a, b = map(median, net)
            wins = sum(before > after for before, after in zip(*net))
            print(target, op, width, old[field], data[field], f"{a/1000:.1f} {b/1000:.1f} {a/b:.2f}x", wins)
    print(f"Checked {len(profiles)} profiles, {len(rows)} counters and {len(times)} timings.")


if __name__ == "__main__":
    folder = Path(sys.argv[1]) if len(sys.argv) > 1 else HERE
    compare(folder, *reconcile(folder / "sites.tsv"))
