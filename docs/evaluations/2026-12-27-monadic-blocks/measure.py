"""Compare the stock release CLI with the isolated SPS experiment from this directory."""

import csv
from functools import cache
import json
import os
from pathlib import Path
from random import Random
from statistics import median
import subprocess
import sys
from tempfile import TemporaryDirectory
from time import perf_counter_ns


STOCK = Path("target/release/zydeco")
PREFIX = "normalize,localize,contify,normalize,localize,specialize"
LATE_TWO = PREFIX + ",normalize,normalize,localize"
LATE = PREFIX + ",normalize,normalize,normalize,localize"
ROUNDS = 100_000
SAMPLES = 11
STD = Path("lib/std").resolve()
BASIS = f'let (/Monad; /Algebra) = @(import("{STD}/effect/monad.zy")) in'
STATE = "let State (A : VType) = Int -> Ret (A * Int) in"


def dictionary(name, extra=""):
    return f"""let {name} : Thk (Monad State) = {{
  comatch
  | .return A value => fn s => ret (value, s)
  | .bind A B m k => fn s =>
    do (x, s) <- ! m s;
    {extra}! k x s
  end
}} in"""


def block(n):
    steps = "\n".join(f"  do x{i+1} <- ! step x{i};" for i in range(n))
    return f"fn (step : Thk (Int -> Ret Int)) (x0 : Int) =>\n{steps}\n  ret x{n}"


def program(n, kind):
    worker = "worker"
    prefix = [f'param (/process; /stdio) : @(import("{STD}/builtin.zy")) in',
              f'let (/numeric) = @(import("{STD}/primitive/package.zy")) in',
              "let int = numeric/int in", STATE]
    if kind == "direct":
        prefix.append("let worker = { fn (step : Thk (Int -> State Int)) (x0 : Int) (s0 : Int) =>")
        prefix.extend(f"  do (x{i+1}, s{i+1}) <- ! step x{i} s{i};" for i in range(n))
        prefix.append(f"  ret (x{n}, s{n}) }} in")
    elif kind == "unit":
        prefix.extend(['let initialize = @(import("unit/study.block.imports.zy")) in',
                       "do api <- ! initialize;"])
        worker = "api/run"
    else:
        prefix.extend([BASIS, dictionary("mo")])
        if kind == "factory":
            prefix.append(f"let make = @[monadic] {{ {block(n)} }} in\nlet worker = make State mo in")
        else:
            prefix.append(f"let worker = {{ @[monadic] {block(n)} }} in")
            worker = "worker State mo"
        if kind == "mixed":
            prefix.append(dictionary("counted", "do s <- ! int/add s 1; "))
    for name, delta in [("one", 1), ("two", 2)]:
        prefix.append(f"""let {name} : Thk (Int -> State Int) = {{
  fn x s =>
    do y <- ! int/add x {delta};
    do next <- ! int/add s y;
    ret (y, next)
}} in""")
    second = "worker State counted" if kind == "mixed" else worker
    prefix.append(f"""let fix loop (i : Int) (x : Int) (s : Int) : Ret Int =
  ! int/eq (Ret Int) i 0 {{ ! int/add x s }} {{
    do (x, s) <- ! {worker} one x s;
    do (x, s) <- ! {second} two x s;
    do prev <- ! int/sub i 1;
    ! loop prev x s
  }}
in
do result <- ! loop {ROUNDS} 0 0;
! stdio/write_int result {{ ! process/exit 0 }}
""")
    return "\n".join(prefix)


@cache
def oracle(n, mixed):
    x = s = 0
    for _ in range(ROUNDS):
        for delta in (1, 2):
            for _ in range(n):
                x += delta
                s += x
                if mixed and delta == 2:
                    s += 1
    return str(x + s).encode()


def export_unit(directory, n, plan):
    package = "@[package(library(zydeco), name(study/block))]"
    with TemporaryDirectory(dir=directory) as tmp:
        source = Path(tmp) / "producer.zy"
        source.write_text(f"{package}\n{BASIS}\n(#run = {{ @[monadic] {block(n)} }})\n")
        command = [STOCK, "build", source, "-t", "object", "--verify-passes", "--sps-passes", plan]
        bad = directory / "unsupported"
        failure = subprocess.run([*command, "-b", bad], capture_output=True, text=True)
        if (failure.returncode != 1 or "unsupported classifier" not in failure.stderr
                or any(bad.glob("*.unit.json"))):
            raise RuntimeError(f"expected rejection before unit publication: {failure}")
        source.write_text(f"""{package}
{BASIS}
{STATE}
{dictionary("mo")}
(#run = ({{ (@[monadic] {block(n)}) State mo }} : Thk (Thk (Int -> State Int) -> Int -> State Int)))
""")
        subprocess.check_output([*command, "-b", directory / "unit"])
    # The producer source is gone before the consumer is compiled.


def messages(compiler, source, plan):
    ir = subprocess.check_output([compiler, "build", source, "-t", "zir", "--verify-passes",
                                  "--sps-passes", plan], text=True)
    # The header can still declare unused protocols. Count static sends in executable code.
    code = ir.split("[root]", 1)[1]
    return code.count("tag(.bind)"), code.count("tag(.return)")


def check_output(command, expected, env=None):
    start = perf_counter_ns()
    output = subprocess.check_output(command, env=env)
    elapsed = perf_counter_ns() - start
    if output != expected:
        raise ValueError(f"{command}: expected {expected!r}, got {output!r}")
    return elapsed


def build(directory, compiler, plan, n, kind):
    expected = oracle(n, kind == "mixed")
    source = directory / "loop.zy"
    if kind == "unit":
        export_unit(directory, n, plan)
    source.write_text(program(n, kind))
    subprocess.check_output([compiler, "check", source])
    build_dir = directory / "out"
    args = [compiler, "build", source, "--verify-passes", "--sps-passes", plan, "-b", build_dir]
    extra = []
    unit_bytes = 0
    if kind == "unit":
        extra = ["--link-library", directory / "unit/study.block.unit.json"]
        unit_bytes = (directory / "unit/study.block.unit.o").stat().st_size
        sends = (None, None)
    else:
        sends = messages(compiler, source, plan)
    subprocess.check_output([*args, "-t", "exe", *extra])
    exe = build_dir / "loop.exe"
    obj = (build_dir / "loop.o").stat().st_size + unit_bytes
    metrics = directory / "metrics.json"
    check_output([exe], expected, dict(os.environ, ZYDECO_BENCH_METRICS_PATH=str(metrics)))
    allocated = json.loads(metrics.read_text())["allocated_bytes"]
    wasm_bytes = None
    if n == 8 and plan == LATE and kind == "shared":
        subprocess.check_output([*args, "-t", "wasm-sps"])
        wasm = build_dir / "loop.sps.wasm"
        check_output(["wasmtime", wasm], expected)
        wasm_bytes = wasm.stat().st_size
    return exe, expected, (*sends, obj, exe.stat().st_size, allocated, wasm_bytes)


def run(root, probe):
    cases = [("shared", n, compiler, plan) for n in (4, 8, 16)
             for plan in ("default", LATE) for compiler in (STOCK, probe)]
    cases.extend(("shared", 8, compiler, LATE_TWO) for compiler in (STOCK, probe))
    cases.extend((kind, 8, STOCK, plan) for kind in ("factory", "unit", "direct")
                 for plan in ("default", LATE))
    cases.extend(("mixed", 8, compiler, LATE) for compiler in (STOCK, probe))
    runs = []
    for i, (kind, n, compiler, plan) in enumerate(cases):
        directory = root / str(i)
        directory.mkdir()
        exe, expected, facts = build(directory, compiler, plan, n, kind)
        schedule = {LATE: "late", LATE_TWO: "late-2"}.get(plan, plan)
        label = (kind, n, "stock" if compiler == STOCK else "probe", schedule)
        runs.append((exe, expected, (*label, *facts), []))

    rng = Random(42)
    order = runs.copy()
    for i in range(SAMPLES + 2):
        rng.shuffle(order)
        for exe, expected, _, samples in order:
            elapsed = check_output([exe], expected)
            if i >= 2:
                samples.append(round(elapsed / 1e6, 3))
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow(["case", "binds", "compiler", "plan", "bind_sites", "return_sites", "object_B",
                     "exe_B", "allocated_B", "wasm_B", "stdout", "median_ms",
                     *(f"wall_ms_{i+1}" for i in range(SAMPLES))])
    for _, expected, facts, samples in runs:
        writer.writerow([*facts, expected.decode(), median(samples), *samples])


if __name__ == "__main__":
    os.environ.pop("ZYDECO_BENCH_METRICS_PATH", None)
    with TemporaryDirectory(dir="target") as work:
        run(Path(work), Path(sys.argv[1]))
