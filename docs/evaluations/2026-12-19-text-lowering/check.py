"""Check raw TSVs offline, then print per-batch deltas and later/earlier time ratios."""

import argparse
import csv
from pathlib import Path
from statistics import median, quantiles

from run import BASELINE, COPY, HERE, PLANS, PREVIOUS, measure

LOWERED = ("byte_array_get_branch", "byte_array_length", "str_as_byte_array", "str_byte_length",
           "char_codepoint", "char_from_codepoint_branch")


def read(path, baseline):
    with path.open() as src:
        for row in csv.DictReader(src, delimiter="\t"):
            if not baseline or row["rev"] == BASELINE:
                yield row


def index(rows, timed=False):
    result = {}
    for row in rows:
        key = row["rev"], row["target"], row["op"], int(row["width"]), int(row["active"])
        if timed:
            key += int(row["round"]), row["mode"]
            if int(row["ns"]) <= 0:
                raise ValueError((key, "invalid duration"))
        if key in result:
            raise ValueError((key, "duplicate sample"))
        result[key] = int(row["ns"]) if timed else row
    return result


def expect(key, name, value, expected):
    if value != expected:
        raise ValueError(f"{key}: {name} was {value!r}, expected {expected!r}")


def counters(data, history, rev, stage, target, case):
    op, width, count, _ = case
    key = rev, target, op, width
    direct = stage in (1, 3)
    bulk = stage in (2, 3)
    rows = [data[*key, active] for active in (0, 1)]
    for active, row in enumerate(rows):
        sample = *key, active
        argv, answer = measure.arguments(case, active)
        expect(sample, "args", row["args"], " ".join(argv))
        expect(sample, "stdout", row["stdout"], " ".join(answer.decode().split()))
        # Check against the archived answers and entry counts independently of the current run.
        ref = history[BASELINE, target, op, width, active]
        expect(sample, "baseline stdout", row["stdout"], ref["stdout"])
        # Startup publishes different argument bytes on Native and Wasm. Compare
        # publication only after subtracting each target's own empty control.
        native = data[rev, "exe", op, width, active]
        for name, value in row.items():
            if name.startswith("call_") or name in ("array_copy_bytes", "exported_bytes",
                                                    "memory_allocate_bytes", "memory_free_bytes", "bulk_bytes"):
                expect(sample, name, value, native[name])
        for name, value in ref.items():
            if name.startswith("call_") and value:
                if name[5:] in LOWERED and bulk and not direct:
                    expect(sample, name + " callable", bool(row[name]), True)
                    continue
                expected = "" if direct and name[5:] in LOWERED else value
                expect(sample, name, row[name], expected)
        expect(sample, "free bytes", row["memory_free_bytes"], row["memory_allocate_bytes"])
        for field in ("call_" + COPY, "array_copy_bytes"):
            expect(sample, field + " present", bool(row.get(field)), bulk)

    def delta(name):
        return int(rows[1].get(name) or 0) - int(rows[0].get(name) or 0)

    calls = sum(delta(name) for name in rows[0] if name.startswith("call_"))
    managed = delta("allocated_bytes" if target == "exe" else "arena_bytes")
    if managed <= 0 or calls <= 0:
        raise ValueError((key, "missing allocations or calls"))
    payload = 65536 - (count if op == "split_once" else 0)
    scratch = payload if op != "scan" else 0
    allocs = 0 if op == "scan" else count * (1 if op == "append" else 2)
    copies = 2 * count if bulk and op != "scan" else 0
    for name, expected in (("published_bytes", payload), ("memory_allocate_bytes", scratch),
                           ("call_memory_allocate", allocs), ("bulk_bytes", 0), ("exported_bytes", 0),
                           ("call_" + COPY, copies), ("array_copy_bytes", scratch if bulk else 0)):
        expect(key, name, delta(name), expected)
    if direct:
        windows = (65536 + width - 1) // width if op == "scan" else 0
        # Each scratch buffer is allocated, imported and freed. Each scanner window
        # needs just its import after the six read operations are lowered directly.
        expect(key, "host calls", calls, 3 * allocs + copies + windows)
    # A bulk copy fills scratch and is already included in the scratch total.
    return dict(calls=calls, managed=managed, raw_allocs=allocs, scratch=scratch, published=payload,
                payload_writes=payload + scratch, array_copies=copies, array_copy_bytes=delta("array_copy_bytes"),
                gc_copied=delta("copied_bytes") if target == "exe" else "-")


def times(samples, key):
    rounds = range(measure.ROUNDS)
    work = [samples[*key, 1, r, "clock"] - samples[*key, 0, r, "clock"] for r in rounds]
    wall = [samples[*key, 1, r, "clean"] for r in rounds]
    control = [samples[*key, 0, r, "clean"] for r in rounds]
    q1, center, q3 = quantiles(work, n=4, method="inclusive")
    return dict(work_us=center / 1000, q1_us=q1 / 1000, q3_us=q3 / 1000,
                wall_us=median(wall) / 1000, control_us=median(control) / 1000)


def check(folder, baseline=False, counts_only=False):
    history = index(read(PREVIOUS / "counters.tsv", True))
    data = index(read(folder / "counters.tsv", baseline))
    samples = {} if counts_only else index(read(folder / "times.tsv", baseline), timed=True)
    revisions = list(dict.fromkeys(k[0] for k in data))
    expect(folder, "revision count", len(revisions), 1 if baseline else 4)
    if not baseline:
        expect(folder, "bulk control", revisions[2], "bulk-only")
    expect(folder, "first revision", revisions[0], BASELINE)
    expect(folder, "counter rows", len(data), 2 * len(PLANS) * len(revisions))
    if not counts_only:
        expect(folder, "timing rows", len(samples), 2 * measure.ROUNDS * len(data))
    if not baseline and not counts_only:
        for target, case in PLANS:
            op, width = case[:2]
            for mode in ("clock", "clean"):
                key = target, op, width, mode
                pairs = [(rev, active) for rev, t, o, w, active, _, m in samples
                         if (t, o, w, m) == key]
                for rev in revisions:
                    expect(key, rev + " active first", pairs[::2].count((rev, 1)), measure.ROUNDS // 2)
                    for pos in range(4):
                        expect(key, rev + f" in position {pos}",
                               sum(r == rev for r, _ in pairs[2 * pos::8]), measure.ROUNDS // 4)
    results = {}
    for target, case in PLANS:
        for stage, rev in enumerate(revisions):
            key = rev, target, *case[:2]
            stats = counters(data, history, rev, stage, target, case)
            if not counts_only:
                timing = times(samples, key)
                base = results[BASELINE, *key[1:]]["work_us"] if stage else timing["work_us"]
                timing["vs_base"] = timing["work_us"] / base if base > 0 else "-"
                stats.update(timing)
            results[key] = stats
    return results


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder", type=Path, nargs="?")
    parser.add_argument("--baseline", action="store_true", help="check only the whole-string baseline")
    parser.add_argument("--counts-only", action="store_true", help="validate probes before collecting times")
    args = parser.parse_args()
    results = check(args.folder or (PREVIOUS if args.baseline else HERE), args.baseline, args.counts_only)
    print("rev target op width", *next(iter(results.values())))
    for key, stats in results.items():
        print(*key, *(round(value, 4) if isinstance(value, float) else value for value in stats.values()))
