"""Summarize paired timings and check coverage of the two snapshots in the saved TSV files."""

from collections import defaultdict
import csv
from pathlib import Path
import random
from statistics import geometric_mean, median
import sys


ROOT = Path(sys.argv[1]) if len(sys.argv) > 1 else Path(__file__).resolve().parent
REVS = ("40d83f65", "32febd61")
FRAGMENTS = ("br", "dup", "full")
SCALES = ("smoke", "standard", "large")
BACKENDS = ("native", "wasm")


def load(name):
    with (ROOT / f"{name}.tsv").open() as source:
        return list(csv.DictReader(source, delimiter="\t"))


def paired(table, keys):
    data = defaultdict(dict)
    for row in load(table):
        group = tuple(row.pop(k) for k in keys)
        rev = row.pop("rev")
        assert rev not in data[group]
        data[group][rev] = row
    diffs = 0
    for key, rows in data.items():
        a, b = (rows[rev] for rev in REVS)
        if a != b:
            print("difference", table, key, {k: (a[k], b[k]) for k in a if a[k] != b[k]})
            diffs += 1
    print(table, len(data), "pairs,", diffs, "different")
    return {k: v[REVS[1]] for k, v in data.items()}


def churn_hits(n):
    # Replay only membership in the base and updated maps, including the final base lookup.
    keys = {(40503 * i + 17) % 262144 for i in range(1, n + 1)}
    hits = int(17 in keys)
    for j in range(1, 4 * n + 1):
        key = (25165 * j + 7) % 262144
        hits += key in keys
        if j % 16 == 0:
            keys.add(key)
    return hits


def check_counts():
    checks = paired("verified", ("source", "fragment"))
    assert len(checks) == 36
    native = paired("counts", ("source", "fragment", "scale"))
    wasm = paired("wasm", ("source", "fragment", "scale"))
    for backend, table in zip(BACKENDS, (native, wasm)):
        expected = set()
        for key, row in checks.items():
            for scale in SCALES:
                status = row[f"{backend}_{scale}"]
                if status == "ok":
                    expected.add((*key, scale))
                else:
                    print("excluded", *key, backend, scale, status)
        assert expected == set(table)
    for frag in FRAGMENTS:
        n = [v for (_, f, s), v in native.items() if f == frag and s == "standard"]
        w = [v for (_, f, s), v in wasm.items() if f == frag and s == "standard"]
        totals = {key: sum(int(r[key]) for r in n) for key in
                  ("hits", "sites", "pushes", "stack_words", "heap_envs", "allocated_bytes")}
        totals["programs_hit"] = sum(int(r["hits"]) > 0 for r in n)
        totals.update({key: sum(int(r[key]) for r in w) for key in ("packages", "package_bytes")})
        print(frag, totals)
    for row in load("control"):
        key = row["source"], "br", "standard"
        n, w = native[key], wasm[key]
        if "persistent-map-churn" in row["source"]:
            hits = churn_hits(120000)
            assert int(row["allocated_bytes"]) - int(n["allocated_bytes"]) == 24 * hits
            print(hits, "successful lookups explain", 24 * hits, "native bytes")
            queries = 4 * 120000 + 1
        else:
            queries = 40000
        assert int(row["pushes"]) - int(n["pushes"]) == queries
        assert int(row["wasm_packages"]) - int(w["packages"]) == queries
        print("off minus on", key[0], {k: int(row[k]) - int(n[k]) for k in row if k in n},
              "Wasm bytes", int(row["wasm_bytes"]) - int(w["package_bytes"]))


def estimates(cells, rng):
    # Keep each consecutive AB/BA pair together and resample within block and implementation.
    def ratio(cell, sample):
        ratios = []
        for block in (1, 2):
            for j in (rng.choices(range(5), k=5) if sample else range(5)):
                for i in (2 * j, 2 * j + 1):
                    a, b = cell[block, i]
                    ratios.append(b / a)
        return median(ratios)

    value = geometric_mean(ratio(c, False) for c in cells)
    draws = sorted(geometric_mean(ratio(c, True) for c in cells) for _ in range(5000))
    return f"{value:.4f} [{draws[125]:.4f}, {draws[4874]:.4f}]"


def check_times():
    groups = defaultdict(dict)
    for r in load("samples"):
        key = r["source"], r["fragment"], r["backend"], r["a"], r["b"]
        block, pair = int(r["block"]), int(r["pair"])
        assert (block, pair) not in groups[key]
        assert r["first"] == key[3 + (block + pair) % 2]
        groups[key][block, pair] = int(r["a_ns"]), int(r["b_ns"])
    assert len(groups) == 76 and all(len(g) == 20 for g in groups.values())
    rng = random.Random(20261218)
    for frag in FRAGMENTS:
        for backend in BACKENDS:
            cells = [g for k, g in groups.items() if k[1:] == (frag, backend, *REVS)]
            assert len(cells) == 12
            print("new / old", frag, backend, estimates(cells, rng))
    for key, cell in groups.items():
        a, b = zip(*cell.values())
        blocks = [median(y / x for (i, _), (x, y) in cell.items() if i == block) for block in (1, 2)]
        if key[3] == "off":
            print("on / off", key[0], key[2], estimates([cell], rng))
        print(*key, f"{median(a)/1e6:.3f} -> {median(b)/1e6:.3f} ms",
              f"paired {median(y/x for x, y in cell.values()):.4f}, blocks {blocks[0]:.4f} {blocks[1]:.4f}")


if __name__ == "__main__":
    check_counts()
    check_times()
