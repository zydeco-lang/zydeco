"""Recover each coefficient from a matched pair, then check every archived measurement."""

import argparse
import csv
from fractions import Fraction
from functools import cache
from itertools import product
from pathlib import Path


METRICS = ("native_bytes", "wasm_calls", "wasm_generated_bytes", "wasm_arena_bytes",
           "returns0", "returns1", "returns2")
# Each pair changes one of (windows, scalars, padded payload bytes), in that order.
PAIRS = (
    ((65536, 50, 8), (65536, 50, 128)),
    ((65536, 0, 64), (65536, 100, 64)),
    ((65536, 100, 64), (24576, 0, 24)),
)


@cache
def answer(length, percent):
    wide = "éλ🙂".encode()
    data = b"".join(wide if i * 37 % 100 < percent else b"abcdefgh" for i in range((length + 7) // 8))
    text = data[:length].decode()
    checksum = 0
    for scalar in text:
        checksum = (257 * checksum + ord(scalar)) % 1_000_000_007
    return len(text), checksum


def dimensions(case):
    length, percent, width = case
    scalars, _ = answer(length, percent)
    return (length + width - 1) // width, scalars, 8 * ((length + 7) // 8)


def load(path):
    # Freeze the inputs of this study independently of future driver changes.
    cases = set(product([65536], [0, 25, 50, 75, 100], [8, 16, 32, 64, 128, 256, 800]))
    cases.update([(24576, 0, 24), (2400, 0, 24), (6400, 100, 64), (1608, 37, 792), (4088, 63, 40),
                  (9, 0, 8), (10, 100, 8), (12, 100, 64), (802, 100, 24)])
    cases |= {(0, p, w) for _, p, w in cases}
    rows = {"main": {}, "copy": {}}
    with path.open() as stream:
        for row in csv.DictReader(stream, delimiter="\t"):
            source = row.pop("source")
            case = tuple(int(row[k]) for k in ("bytes", "percent", "width"))
            if source not in rows or case not in cases or case in rows[source]:
                raise ValueError(f"Unexpected or duplicate row: {source} {case}")
            result = int(row["scalars"]), int(row["checksum"])
            if int(row["windows"]) != dimensions(case)[0] or result != answer(*case[:2]):
                raise ValueError(f"Wrong window count or answer: {source} {case}")
            rows[source][case] = {metric: int(row[metric]) for metric in METRICS}
    for source, samples in rows.items():
        if missing := cases - samples.keys():
            raise ValueError(f"Missing rows for {source}: {missing}")
    return rows


def check(source, samples, metric):
    values = {case: row[metric] - samples[0, case[1], case[2]][metric] for case, row in samples.items()}
    coefficients = []
    for axis, (first, second) in enumerate(PAIRS):
        delta = [a - b for a, b in zip(dimensions(first), dimensions(second))]
        if not delta[axis] or sum(d != 0 for d in delta) != 1:
            raise ValueError(f"Confounded pair: {first}, {second}")
        coefficients.append(Fraction(values[first] - values[second], delta[axis]))
    for case, actual in values.items():
        predicted = sum(rate * count for rate, count in zip(coefficients, dimensions(case)))
        if actual != predicted:
            raise ValueError(f"{source} {case} {metric}: observed {actual}, predicted {predicted}")
    print(source, metric, *coefficients, sep="\t")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("table", nargs="?", type=Path, default=Path(__file__).with_name("measurements.tsv"))
    rows = load(parser.parse_args().table)
    print("source", "metric", "per_window", "per_scalar", "per_padded_byte", sep="\t")
    for source, samples in rows.items():
        for metric in METRICS:
            check(source, samples, metric)
