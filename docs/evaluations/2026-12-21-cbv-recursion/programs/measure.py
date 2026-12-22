"""Collect or summarize paired checks of the repository CBV programs."""

import csv
import subprocess
import sys
from pathlib import Path
from statistics import median, quantiles
from typing import NamedTuple


class Case(NamedTuple):
    name: str
    bindings: int
    repeat: int
    source: str


ROUNDS = 20
HEADER = "panel round case bindings repeat fixes old_nodes new_nodes old_thunks new_thunks old_ns new_ns".split()
PROGRAMS = {
    "breadth-first": 2, "interpreter": 4, "recursion": 13, "data": 4, "multi-argument": 1,
    "codata": 1, "effects-on-data": 3, "effects": 1, "apply": 0, "polymorphism": 0,
}


def path(name):
    return Path("lib/tests/cbv") / f"{name}.zy"


def block(name, line, bindings=1):
    # The selected do statements put the closing delimiter on its own line.
    lines = path(name).read_text().splitlines()[line - 1:]
    assert lines[0].endswith("<- @[cbv] (")
    body = []
    for text in lines[1:]:
        if text.strip() == ");":
            break
        body.append(text.partition("--")[0].strip())
    else:
        raise ValueError((name, line))
    source = "@[cbv] (" + " ".join(body) + ")"
    assert source.count("(") == source.count(")")
    assert source.count("let fix ") == bindings
    return Case(f"{name}:{line}", bindings, 101, source)


def scaled(n, repeat):
    # Share Nest, repeat the polymorphically recursive definition, call the final copy.
    source = block("recursion", 289).source
    prefix, definition = source.split("let fix pick ")
    body, args = definition.rsplit(" in pick Int ", 1)
    bindings = "".join(f"let fix pick {body} in ".replace("pick ", f"pick{i} ") for i in range(n))
    return Case(f"pick-{n}", n, repeat, f"{prefix}{bindings}pick{n - 1} Int {args}")


def panels():
    yield "file", "programs", [Case(name, n, 9, str(path(name))) for name, n in PROGRAMS.items()]
    yield "block", "examples/probe", [
        block("breadth-first", 18, 2), block("interpreter", 19, 2), block("interpreter", 86, 2),
        *(block("recursion", line, 2 if line == 167 else 1)
          for line in (19, 55, 76, 98, 124, 145, 167, 195, 219, 240, 265, 289)),
        *(block("data", line) for line in (57, 80, 106, 160)), block("multi-argument", 53),
    ]
    yield "extra", "examples/probe", [
        block("codata", 73), *(block("effects-on-data", line) for line in (26, 56, 86)),
        block("effects", 262), block("apply", 29, 0), block("polymorphism", 21, 0),
        scaled(16, 31), scaled(64, 15), scaled(256, 9),
    ]


def rotation(cases, r):
    i = r % len(cases)
    return cases[i:] + cases[:i]


def measure(work):
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow(HEADER)
    for panel, binary, cases in panels():
        old, new = [Path(work) / rev / "target/release" / binary for rev in ("f1292809", "a6c2ac51")]
        for r in range(ROUNDS):
            order = rotation(cases, r)
            inputs = "".join(f"{c.repeat}\t{c.source}\n" for c in order)
            results = {}
            for exe in ((old, new) if r % 2 == 0 else (new, old)):
                output = subprocess.check_output([exe], input=inputs, text=True)
                results[exe] = csv.reader(output.splitlines())
            for c, a, b in zip(order, results[old], results[new], strict=True):
                assert a[0] == b[0]
                writer.writerow([panel, r, c.name, c.bindings, c.repeat, a[0], a[1], b[1],
                                 a[2], b[2], a[3], b[3]])
            sys.stdout.flush()


def category(panel, case):
    name = case.name.partition(":")[0]
    if name.startswith("pick-"):
        return "scaled"
    scope = "file" if panel == "file" else "block"
    if not case.bindings:
        return f"{scope} control"
    if name == "effects":
        return f"{scope} unused self"
    return f"{scope} recursive"


def spread(ratios, digits):
    q1, mid, q3 = quantiles(ratios, n=4, method="inclusive")
    return f"{mid:+.{digits}f} [{q1:+.{digits}f}, {q3:+.{digits}f}]"


def summarize(stream):
    reader = csv.reader(stream)
    assert next(reader) == HEADER
    groups = {}
    checks = 0
    for panel, _, cases in panels():
        rows = {c: [] for c in cases}
        for r in range(ROUNDS):
            for c in rotation(cases, r):
                label, index, name, bindings, repeat, *data = next(reader)
                assert (label, int(index), name, int(bindings), int(repeat)) == (
                    panel, r, c.name, c.bindings, c.repeat)
                rows[c].append(tuple(map(int, data)))
                checks += c.repeat
        for c, batches in rows.items():
            (counts,) = {row[:5] for row in batches}
            fixes, a, b, ta, tb = counts
            # Monadic elaboration can introduce additional Fix computations.
            expected = {"effects-on-data": (9, 6), "effects": (2, 2)}
            assert (fixes, a - b) == expected.get(c.name, (c.bindings, c.bindings))
            assert a - b == ta - tb
            old, new = zip(*(row[5:] for row in batches))
            assert min(old + new) > 0
            ratios = [100 * (y / x - 1) for x, y in zip(old, new)]
            label = category(panel, c)
            groups.setdefault(label, []).append((a, b, ratios))
            print(f"| {c.name} | {c.bindings} | {fixes} | {a} → {b} | {ta} → {tb} | "
                  f"{median(old)/1000:.1f} → {median(new)/1000:.1f} | {spread(ratios, 1)} |")
    assert next(reader, None) is None
    print(f"{checks} timed checks per revision")
    for label, cases in groups.items():
        ratios = [d for _, _, ds in cases for d in ds]
        faster = sum(d < 0 for d in ratios)
        negative = sum(median(ds) < 0 for _, _, ds in cases)
        old_nodes = sum(a for a, _, _ in cases)
        new_nodes = sum(b for _, b, _ in cases)
        print(f"{label}: {negative}/{len(cases)} negative medians, {faster}/{len(ratios)} faster, "
              f"{spread(ratios, 2)}%, nodes {old_nodes} → {new_nodes}")
        crossing = 0
        for _, _, ds in cases:
            q1, _, q3 = quantiles(ds, n=4, method="inclusive")
            crossing += q1 <= 0 <= q3
        old_first, new_first = [median(d for _, _, ds in cases for d in ds[i::2]) for i in (0, 1)]
        print(f"  {crossing}/{len(cases)} intervals include zero, "
              f"old first {old_first:+.2f}%, new first {new_first:+.2f}%")


if __name__ == "__main__":
    if len(sys.argv) == 1:
        summarize(sys.stdin)
    else:
        measure(*sys.argv[1:])
