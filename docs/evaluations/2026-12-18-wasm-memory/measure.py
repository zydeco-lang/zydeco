"""Reproduce the five Wasm failures and check outputs against independent Rust programs."""

from concurrent.futures import ThreadPoolExecutor
import csv
from functools import cache
from pathlib import Path
import subprocess
import sys
import tomllib


MODE, ROOT, CLI = sys.argv[1], Path(sys.argv[2]).resolve(), Path(sys.argv[3]).resolve()
if MODE not in ("limits", "probe", "edge", "fixed", "profile", "streams", "collatz"):
    raise ValueError(MODE)
CASES = [("control-codata/codata-pipeline", "full"),
         ("control-codata/retained-stream-query", "full"),
         *(("tail-control/collatz-parity", f) for f in ("br", "dup", "full"))]
WASM = ["wasmtime", "run", "-W", "tail-call=y", "--"]
OOM = b"memory allocation of 65536 bytes failed"


@cache
def oracle(program, args):
    return subprocess.check_output([program, *args], timeout=90)


def measure(case):
    workload, fragment = case
    folder = Path("bench/suites") / workload
    spec = tomllib.loads((folder / "bench.toml").read_text())
    scales = spec["scales"]
    source = folder / next(s["source"] for s in spec["implementations"]
                           if s["source"] in ("codata.zy", "main.zy"))
    key = f"{folder.name}-{fragment}"
    out = ROOT / MODE / key
    out.mkdir(parents=True, exist_ok=True)
    reference = out / "reference"
    subprocess.run(["rustc", "--edition=2024", "-O", folder / "main.rs", "-o", reference], check=True)
    subprocess.run([CLI, "build", source, "--target", "wasm-sps", "--sps-fragment", fragment,
                    "--verify-passes", "--representation", "local", "--build-dir", out], check=True)
    module = out / (source.stem + ".sps.wasm")
    large = tuple(scales["large"]["args"])
    records = []

    def check(args):
        expect = oracle(reference, args)
        for scale in scales.values():
            if args == tuple(scale["args"]):
                if expect != scale["expected_stdout"].encode():
                    raise ValueError((key, args, expect, scale))
        r = subprocess.run([*WASM, module, *args], capture_output=True, timeout=120)
        failed = r.returncode == 134 and OOM in r.stderr and not r.stdout
        if not (MODE in ("limits", "streams") and failed) and (r.returncode or r.stdout != expect):
            raise RuntimeError((key, args, r.returncode, r.stdout, expect, r.stderr[:700]))
        fields = [key, " ".join(args), "oom" if failed else "ok", expect.decode().strip()]
        if MODE in ("probe", "edge", "profile"):
            summary, = [s for s in r.stderr.decode().splitlines() if s.startswith("ARENA ")]
            fields.extend(summary.split()[1:])
        records.append(fields)
        print(*fields, flush=True)
        return not failed

    def sized(n):
        return (*large[:-1], str(n))

    if MODE in ("limits", "streams"):
        left, right = (1, int(large[-1])) if MODE == "limits" else (int(large[-1]), 3 * int(large[-1]))
        if check(sized(right)) or not check(sized(left)):
            raise ValueError((key, "expected a successful lower and failing upper endpoint"))
        while right > left + 1:
            mid = (left + right) // 2
            if check(sized(mid)):
                left = mid
            else:
                right = mid
        for size in (left - 1, left, right, right + 1):
            if check(sized(size)) != (size <= left):
                raise ValueError((key, "unstable boundary", size))
        print("boundary", key, left, right, flush=True)
    elif MODE == "probe":
        for scale in ("smoke", "standard"):
            check(tuple(scales[scale]["args"]))
    else:
        with (ROOT / "limits.tsv").open() as f:
            last = max(int(row["args"].split()[-1]) for row in csv.DictReader(f, delimiter="\t")
                       if row["case"] == key and row["result"] == "ok")
        check(sized(last))
        if MODE != "edge":
            check(sized(last + 1))
            check(large)
    return records


def check_collatz():
    n = "1000000"
    expected = subprocess.check_output([ROOT / "fixed/collatz-parity-br/reference", n], timeout=90)
    with (ROOT / "collatz.tsv").open("w") as f:
        writer = csv.writer(f, delimiter="\t", lineterminator="\n")
        writer.writerow(["fragment", "input", "limit_mib", "runner", "result", "stdout"])
        for fragment, limit in (("br", 2), ("dup", 2), ("full", 32)):
            module = ROOT / "fixed" / f"collatz-parity-{fragment}" / "codata.sps.wasm"
            result = subprocess.run([*WASM[:-1], "-W", f"max-memory-size={limit * 2**20}",
                                     "--", module, n], capture_output=True, check=True, timeout=120)
            if result.stdout != expected:
                raise ValueError((module, result.stdout, expected))
            writer.writerow([fragment, n, limit, "wasmtime", "ok", expected.decode().strip()])


if __name__ == "__main__":
    if MODE == "collatz":
        check_collatz()
        sys.exit(0)
    header = ["case", "args", "result", "oracle"]
    if MODE in ("probe", "edge"):
        header.extend(["continuations", "frames", "objects", "strings", "chunks"])
    if MODE == "profile":
        header.extend(["arena_bytes", "capture_bytes", "continuation_pushes", "ordinary_pushes",
                       "peak_stack_words", "capacity_words", "linear_pages"])
    with ThreadPoolExecutor(max_workers=2) as workers, (ROOT / f"{MODE}.tsv").open("w") as output:
        writer = csv.writer(output, delimiter="\t", lineterminator="\n")
        writer.writerow(header)
        for group in workers.map(measure, CASES[:2] if MODE == "streams" else CASES):
            writer.writerows(group)
            output.flush()
