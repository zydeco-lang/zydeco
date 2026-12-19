"""Check the paired samples and payload accounting without building either compiler."""
import csv
from pathlib import Path
from statistics import median
import sys

from experiment import CASES, HERE, VARIANTS, measure


def records(path, keys):
    table = {}
    with path.open() as f:
        for row in csv.DictReader(f, delimiter="\t"):
            key = tuple(row[field] for field in keys.split())
            assert key not in table, key
            table[key] = row
    return table


def check(folder):
    keys = "target op width rev active"
    counts = records(folder / "counters.tsv", keys)
    times = records(folder / "times.tsv", keys + " mode round")
    size = len(CASES) * len(measure.TARGETS) * len(VARIANTS) * 2
    assert len(counts) == size and len(times) == size * 2 * measure.ROUNDS
    for target in measure.TARGETS:
        for case in CASES:
            op, width, repeats, _ = case
            outputs = 1 if op == "append" else 2
            payload = width - int(op == "split_once")
            net = []
            for rev in VARIANTS:
                key = (target, op, str(width), rev)
                pair = [counts[key + (flag,)] for flag in "01"]
                for active, row in enumerate(pair):
                    args, expected = measure.arguments(case, active)
                    assert row["args"] == " ".join(args)
                    assert row["stdout"] == " ".join(expected.decode().split())
                control, active = pair

                def delta(field):
                    return int(active[field] or 0) - int(control[field] or 0)

                direct = rev == "direct"
                scratch = 0 if direct else repeats * payload
                imports = 0 if direct else outputs * repeats
                assert delta("memory_allocate_bytes") == delta("memory_free_bytes") == scratch
                assert delta("array_copy_bytes") == delta("published_bytes") == scratch
                assert delta("direct_bytes") == repeats * payload - scratch
                assert delta("bulk_bytes") == delta("exported_bytes") == 0
                assert delta("call_memory_allocate") == delta("call_memory_free") == imports
                assert delta("call_memory_to_string") == imports
                assert delta("call_memory_copy_from_byte_array") == (0 if direct else repeats * 2)
                calls = sum(delta(f) for f in active if f.startswith("call_"))
                assert delta("call_memory_init_utf8") == outputs * repeats - imports
                assert calls == (outputs * repeats if direct else 3 * imports + 2 * repeats)
                managed = delta("allocated_bytes" if target == "exe" else "arena_bytes")
                assert managed >= repeats * (payload + outputs * 8)
                for mode in ("clean", "clock"):
                    pairs = [[int(times[key + (a, mode, str(i))]["ns"]) for a in "01"]
                             for i in range(measure.ROUNDS)]
                    assert all(min(pair) > 0 for pair in pairs)
                    if mode == "clock":
                        net.append(median(b - a for a, b in pairs) / 1000)
                        assert net[-1] > 0
                print(f"{target:8} {op:11} {width:3} {rev:6} {net[-1]:8.1f} us   "
                      f"{managed / repeats:7.1f} B   {calls // repeats} calls   "
                      f"{payload + scratch // repeats} B written")
            print(f"speedup {net[0] / net[1]:.2f}x")
    print(f"Verified {len(counts)} counter rows and {len(times)} samples.")


if __name__ == "__main__":
    check(Path(sys.argv[1]) if len(sys.argv) > 1 else HERE)
