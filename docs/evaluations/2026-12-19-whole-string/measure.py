"""Collect per-process samples and exact runtime counters from the two builds."""

import csv
import json
import os
from pathlib import Path
import random
import subprocess
import sys
from time import perf_counter_ns

REVISIONS = ("2fcaf9a2", "b6eb0f7e")
TARGETS = ("exe", "wasm-sps")
ROUNDS = 12
METRICS = "ZYDECO_BENCH_METRICS_PATH"


def cases():
    # Each sample consumes 64 KiB. The zero-padded controls exercise the same argument parser.
    for kind, op in enumerate(("append", "split_at", "split_once")):
        for width in (64, 256):
            yield op, width, 65536 // width, [str(kind), None, str(width // 16)]
    for width in (8, 128, 800):
        yield "scan", width, 65536, [None, "50", "0", str(width)]


def arguments(case, active):
    op, width, n, argv = case
    count = n if active else 0
    args = [str(count).zfill(len(str(n))) if x is None else x for x in argv]
    if op == "scan":
        data = "".join("éλ🙂" if 37 * i % 100 < 50 else "abcdefgh" for i in range(count // 8))
        checksum = 0
        for c in data:
            checksum = (257 * checksum + ord(c)) % 1_000_000_007
        answer = (len(data), checksum, 0)
    elif op == "append":
        answer = (width * count, 0, count)
    else:
        answer = (width // 2 * count, (width // 2 - (op == "split_once")) * count, count)
    return args, "".join(f"{x}\n" for x in answer).encode()


def invoke(base, rev, mode, target, case, active, metrics=None):
    stem = "main" if case[0] == "scan" else "strings"
    path = base / rev / "artifacts" / mode / target / stem / stem
    cmd = ([path.with_suffix(".exe")] if target == "exe" else
           ["wasmtime", "run", "-W", "tail-call=y", "--", path.with_suffix(".sps.wasm")])
    args, expected = arguments(case, active)
    env = os.environ.copy()
    env.pop(METRICS, None)
    if metrics is not None and target == "exe":
        env[METRICS] = str(metrics)
    start = perf_counter_ns()
    result = subprocess.run([*cmd, *args], capture_output=True, env=env)
    elapsed = perf_counter_ns() - start
    if result.returncode or result.stdout != expected:
        raise ValueError((cmd, args, expected, result))
    stats = {k: int(v) for k, v in (line.split() for line in result.stderr.decode().splitlines())}
    if mode == "probe":
        if stats.get("call_exit") != 1 or stats.get("call_arg_at") != len(args):
            raise ValueError((cmd, stats))
        if target == "exe":
            stats.update(json.loads(metrics.read_text()))
    elif mode == "clock":
        elapsed = stats["NS"]
    elif stats:
        raise ValueError(stats)
    return elapsed, stats


def counters(base, output, plans):
    rows = []
    for target, case in plans:
        for rev in REVISIONS:
            for active in (0, 1):
                metrics = output / "native.json"
                _, stats = invoke(base, rev, "probe", target, case, active, metrics)
                if target == "exe":
                    # Check native counters against the unmodified runtime independently.
                    invoke(base, rev, "clean", target, case, active, metrics)
                    native = json.loads(metrics.read_text())
                    for field in ("allocated_bytes", "copied_bytes", "collections"):
                        assert native[field] == stats[field], (field, stats, native)
                args, answer = arguments(case, active)
                rows.append(dict(rev=rev, target=target, op=case[0], width=case[1], active=active,
                                 args=" ".join(args), stdout=" ".join(answer.decode().split()), **stats))
    fields = list(rows[0])[:7]
    with (output / "counters.tsv").open("w") as f:
        # Finish with a field present on both targets.
        fields += sorted(set().union(*rows) - set(fields) - {"published_bytes"})
        fields.append("published_bytes")
        writer = csv.DictWriter(f, fields, delimiter="\t", lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)
    print("Counters verified", flush=True)


def measure(base, counts_only=False):
    output = base / "results"
    output.mkdir(exist_ok=True)
    plans = [(target, case) for target in TARGETS for case in cases()]
    counters(base, output, plans)
    if counts_only:
        return
    rng = random.Random(20261219)
    with (output / "times.tsv").open("w") as f:
        writer = csv.writer(f, delimiter="\t", lineterminator="\n")
        writer.writerow("round mode rev target op width active ns".split())
        for trial in range(-1, ROUNDS):
            order = [(mode, target, case) for target, case in plans for mode in ("clean", "clock")]
            rng.shuffle(order)
            for mode, target, case in order:
                revisions = REVISIONS if trial % 2 else REVISIONS[::-1]
                for i, rev in enumerate(revisions):
                    for active in ((0, 1) if (trial // 2 + i) % 2 else (1, 0)):
                        ns, _ = invoke(base, rev, mode, target, case, active)
                        if trial >= 0:
                            writer.writerow([trial, mode, rev, target, *case[:2], active, ns])
            f.flush()
            print("warm-up" if trial < 0 else f"round {trial + 1}/{ROUNDS}", flush=True)


if __name__ == "__main__":
    measure(Path(sys.argv[1]).resolve(), sys.argv[2:] == ["--counts-only"])
