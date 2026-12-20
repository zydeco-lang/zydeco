"""Run from the checkout root on macOS after building the release CLI."""

import csv
import json
import os
from pathlib import Path
import re
import shutil
from statistics import median
import subprocess
import sys
from tempfile import TemporaryDirectory
from time import perf_counter_ns


CLI = "target/release/zydeco"
METRICS = "ZYDECO_BENCH_METRICS_PATH"
WIDTH = 8


def program(depth=1, layers=32, pool=8, live=8, *, straight=False, early=False,
            turns=12000, prefill=0):
    """Each layer reads eight cells after its inner computation has returned."""
    args = " ".join(f"a{i}" for i in range(pool))
    params = " ".join(f"(a{i} : Cell)" for i in range(pool))
    cells = " ".join(f"+Cell({i+1})" for i in range(pool))
    body = f"! dive j {args}"
    for layer in range(layers):
        if layer or early:
            if straight:
                body = f"begin\n{body}\nend"
            else:
                threshold = int(early and layer == 0)
                body = f"! int/gt (Ret Int) n {threshold} {{\n{body}\n}} {{ ret 1 }}"
        steps = [f"do seed <- {body};", "do s0 <- ! int/mul seed 3;"]
        for i in range(WIDTH):
            index = (layer * WIDTH + i) % live
            steps.extend([f"do v{i} <- match a{index} | +Cell(x) => ret x end;",
                          f"do s{i+1} <- ! int/add s{i} v{i};"])
        # A layer-dependent digit makes order observable even with identical captures.
        steps.extend([f"do t <- ! int/add s{WIDTH} {layer};", "! int/mod t 1000003"])
        body = "\n".join(steps)
    warm = f"do _ <- ! churn {prefill} +Cell(1);" if prefill else ""
    return f"""param (/process; /stdio) : @(import("../../lib/std/builtin.zy")) in
let (/numeric) = @(import("../../lib/std/primitive/package.zy")) in
let (/int) = numeric in
begin
  def Cell : VType = data | +Cell : Int end
  that
  def fix churn (i : Int) (c : Cell) : Ret Int =
    ! int/eq (Ret Int) i 0 {{ match c | +Cell(x) => ret x end }} {{
      do j <- ! int/sub i 1;
      ! churn j +Cell(i)
    }}
  that
  def fix dive (n : Int) {params} : Ret Int =
    ! int/eq (Ret Int) n 0 {{ ! churn {turns} +Cell(1) }} {{
      do j <- ! int/sub n 1;
      {body}
    }}
  in
  {warm}
  do result <- ! dive {depth} {cells};
  ! stdio/write_int result {{ ! process/exit 0 }}
end
"""


def probe(runtime):
    """Observe the existing slow allocation, growth and exit paths in a private copy."""
    shutil.copytree("runtime", runtime)
    path = runtime / "clif.rs"
    text = path.read_text()

    def insert(anchor, code):
        nonlocal text
        assert text.count(anchor) == 1, anchor
        text = text.replace(anchor, code + "\n" + anchor)

    # The probes never push -1. Popping a word leaves its slot untouched.
    for capacity in ["INITIAL_SPS_WORDS", "new_cap"]:
        pattern = f"vec![0_usize; {capacity}]"
        assert pattern in text
        text = text.replace(pattern, f"vec![usize::MAX; {capacity}]")
    insert("    let tag = if kind == AllocationKind::Opaque as usize {", """
    let len = unsafe { stack.end.offset_from(stack.start) } as usize;
    let saved = instance.sps_storage[..len].to_vec();
    let before = instance.heap.stats();
    """)
    insert("    instance.refresh_bump_bounds();\n    payload\n}", """
    let after = instance.heap.stats();
    if after.collections != before.collections {
        assert_eq!(after.collections, before.collections + 1);
        let moved: Vec<_> = saved.iter().zip(&instance.sps_storage[..len])
            .filter(|(old, new)| old != new).map(|(_, new)| *new).collect();
        let distinct = moved.iter().collect::<std::collections::HashSet<_>>().len();
        eprintln!("gc {len} {roots_len} {} {distinct} {} {} {}", moved.len(),
            after.copied_bytes - before.copied_bytes, after.live_bytes - (size_words + 1) * 8,
            instance.sps_storage.len());
    }
    """)
    insert("    instance.sps_storage = new_storage;", '    eprintln!("grow {used_words}");')
    insert("        let sps_capacity_words = self.sps_storage.len();", """
        let used = unsafe { self.header.sps_sp.offset_from(self.header.sps_base) };
        let high = self.sps_storage.iter().rposition(|&w| w != usize::MAX).map_or(0, |i| i + 1);
        eprintln!("exit {used} {} {high}", self.heap.major_collections());
    """)
    insert("        let _ = std::fs::write(path, json);", """
        // Model a reusable instance after recording the actual process exit.
        self.reset_for_park();
        eprintln!("reset {}", self.sps_storage.len());
    """)
    path.write_text(text)


def run(*args, **kwargs):
    return subprocess.check_output(args, text=True, **kwargs).strip()


def measure(tmp, name, options, policy, fragment="br"):
    args = []
    if name == "avl":
        source = Path("bench/suites/data-gc/avl-map/main.zy")
        args = ["1024"]
    else:
        source = tmp / "main.zy"
        source.write_text(program(**options))
    expected = run(CLI, "run", source, "--", *args)
    build = [CLI, "build", source, "--sps-fragment", fragment]
    zir = run(*build, "-t", "zir")
    packages = zir.split("pack-continuation(")[1:]
    # Each non-base invocation installs every seed continuation once on the taken path.
    fields = "-"
    if name != "avl":
        headers = [p.split(" • ->", 1)[0] for p in packages]
        widths = [h.count("#cap[") for h in headers if "result: seed[" in h]
        assert all(w == WIDTH for w in widths)
        assert len(packages) == len(widths) + int(name != "tail")
        fields = sum(widths) * options.get("depth", 1)
    build += ["-t", "exe", "--representation", policy]
    for mode, runtime in [("stock", "runtime"), ("probe", tmp / "runtime")]:
        metrics = tmp / f"{name}-{policy}-{fragment}-{mode}.json"
        env = dict(os.environ, **{METRICS: str(metrics)})
        out = tmp / mode
        run(*build, "-b", out, "-r", runtime)
        exe = out / "main.exe"
        with (tmp / "trace").open("w") as trace:
            assert run(exe, *args, env=env, stderr=trace) == expected, name
        stats = json.loads(metrics.read_text())
        obj = (out / "main.o").read_bytes()
        if mode == "stock":
            stock, code = stats, obj
            size = run("size", "-m", out / "main.o")
            text = int(re.search(r"__TEXT, __text[)]: ([0-9]+)", size)[1])
            times = []
            for _ in range(13):
                start = perf_counter_ns()
                assert run(exe, *args) == expected
                times.append(perf_counter_ns() - start)
        else:
            assert (stats, obj) == (stock, code), name
    events = [s.split() for s in (tmp / "trace").read_text().splitlines()]
    growth = [int(row[1]) for row in events if row[0] == "grow"]
    collections = [row[1:] for row in events if row[0] == "gc"]
    assert events[-2][:3] == ["exit", "0", "0"] and events[-1][0] == "reset", events
    peak, reset = int(events[-2][3]), int(events[-1][1])
    assert len(growth) == stats["sps_grows"]
    assert len(collections) == stats["collections"]
    assert sum(int(row[4]) for row in collections) == stats["copied_bytes"]
    if fields != "-" and fields > 0:
        count = fields // WIDTH
        suspended = fields + count + 1 if policy == "local" else 2 * (count + 1)
        assert peak >= suspended
        if collections:
            assert int(collections[-1][0]) == suspended
            assert sum(int(row[2]) for row in collections) == (fields if policy == "local" else count)
    return [name, fragment, policy, expected, len(packages), fields, stats["allocated_bytes"],
            *(["/".join(column) for column in zip(*collections)] if collections else ["-"] * 7),
            peak, sum(growth), stats["sps_capacity_words"], reset, text, round(median(times[2:]) / 1000)]


def main():
    if not __debug__:
        sys.exit("Run with assertions enabled")
    os.environ.pop(METRICS, None)
    Path("build").mkdir(exist_ok=True)
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow("case fragment policy result packs fields allocated stack frame moved distinct "
                    "copied survivors capacity peak growth_copy exit_capacity reset text us".split())
    with TemporaryDirectory(dir="build") as tmp:
        tmp = Path(tmp)
        probe(tmp / "runtime")
        for name, options in [
            ("tail", dict(depth=1024, layers=0)),
            ("straight", dict(straight=True)),
            ("early", dict(early=True)),
            ("short", dict(turns=0)),
            ("shared", {}),
            ("pool8", dict(pool=256)),
            ("pool64", dict(pool=256, live=64)),
            ("pool256", dict(pool=256, live=256)),
            ("recursive", dict(depth=32, layers=1)),
            ("grow", dict(depth=4)),
            ("deep", dict(depth=32)),
            ("saving", dict(prefill=10864)),
            ("avl", {}),
        ]:
            for policy in ["local", "boxed"]:
                writer.writerow(measure(tmp, name, options, policy))
                sys.stdout.flush()
        for fragment in ["full", "dup"]:
            writer.writerow(measure(tmp, "shared", {}, "local", fragment))


if __name__ == "__main__":
    main()
