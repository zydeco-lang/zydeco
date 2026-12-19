"""Validate the archived evidence and derive the tables without running either toolchain."""

from collections import defaultdict
import csv
from pathlib import Path
from statistics import median, quantiles
import sys

from measure import REVISIONS, ROUNDS, TARGETS, arguments, cases


def read(path):
    with path.open() as src:
        return list(csv.DictReader(src, delimiter="\t"))


def key(row):
    return row["rev"], row["target"], row["op"], int(row["width"])


def check(folder):
    counters = read(folder / "counters.tsv")
    samples = read(folder / "times.tsv")
    groups = defaultdict(dict)
    for row in counters:
        active = int(row["active"])
        groups[key(row)][active] = row
    times = defaultdict(dict)
    for row in samples:
        assert int(row["ns"]) > 0
        times[key(row)][int(row["round"]), row["mode"], int(row["active"])] = int(row["ns"])
    size = len(list(cases())) * len(TARGETS) * len(REVISIONS)
    assert len(counters) == 2 * size and len(samples) == 4 * ROUNDS * size
    result = {}
    for target in TARGETS:
        for case in cases():
            op, width, n, _ = case
            for rev in REVISIONS:
                k = rev, target, op, width
                rows = groups[k]
                for active in (0, 1):
                    argv, answer = arguments(case, active)
                    assert rows[active]["stdout"] == " ".join(answer.decode().split())
                    assert rows[active]["args"] == " ".join(argv)
                    assert int(rows[active]["call_write_int"]) == 3
                    assert int(rows[active]["call_write_line"]) == 3
                    assert int(rows[active]["call_exit"]) == 1
                    assert int(rows[active]["call_arg_at"]) == len(argv)
                    assert rows[active]["memory_allocate_bytes"] == rows[active]["memory_free_bytes"]
                    assert rows[active]["call_memory_allocate"] == rows[active]["call_memory_free"]
                    other = groups[rev, "exe", op, width][active]
                    assert all(rows[active][name] == other[name] for name in other if name.startswith("call_"))
                    assert rows[active]["call_memory_retain"] == "0"

                def diff(field):
                    return int(rows[1][field] or 0) - int(rows[0][field] or 0)

                calls = sum(diff(name) for name in rows[0] if name.startswith("call_"))
                managed = diff("allocated_bytes" if target == "exe" else "arena_bytes")
                scratch = diff("memory_allocate_bytes")
                payload = diff("published_bytes")
                old = rev == REVISIONS[0]
                assert diff("bulk_bytes") == diff("exported_bytes") == 0
                assert payload == 65536 - (n if op == "split_once" else 0), k
                assert scratch == (0 if old or op == "scan" else payload), k
                if op == "scan":
                    windows = (65536 + width - 1) // width
                    assert diff("call_memory_to_string") == windows
                    if old:
                        assert diff("call_str_get_branch") == 45056
                        assert diff("call_str_scalar_length") == windows
                elif old:
                    suffix = "append" if op == "append" else op + "_branch"
                    assert diff("call_str_" + suffix) == n
                    assert calls == n * (2 if op == "append" else 3)
                else:
                    assert diff("call_memory_allocate") == n * (1 if op == "append" else 2)
                    assert diff("call_memory_to_string") == diff("call_memory_allocate")
                assert calls > 0 and managed > 0
                t = times[k]
                assert len(t) == ROUNDS * 4
                work = [t[r, "clock", 1] - t[r, "clock", 0] for r in range(ROUNDS)]
                end = [t[r, "clean", 1] for r in range(ROUNDS)]
                control = [t[r, "clean", 0] for r in range(ROUNDS)]
                q1, _, q3 = quantiles(work, n=4, method="inclusive")
                result[k] = dict(work_us=median(work) / 1000, q1=q1 / 1000, q3=q3 / 1000,
                                 wall_us=median(end) / 1000, control_us=median(control) / 1000,
                                 managed=managed, scratch=scratch, published=payload,
                                 copies=payload + scratch, calls=calls, raw_allocs=diff("call_memory_allocate"),
                                 byte_reads=diff("call_byte_array_get_branch"),
                                 gc_copied=diff("copied_bytes") if target == "exe" else "-")
    print("rev target op width", *next(iter(result.values())))
    for k, values in result.items():
        print(*k, *(round(x, 3) if isinstance(x, float) else x for x in values.values()))
    return result


if __name__ == "__main__":
    check(Path(sys.argv[1]) if len(sys.argv) > 1 else Path(__file__).resolve().parent)
