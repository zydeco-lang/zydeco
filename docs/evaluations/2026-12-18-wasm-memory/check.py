"""Verify the complete Wasm benchmark matrix or cross-check the archived memory measurements."""

from concurrent.futures import ThreadPoolExecutor
import csv
from pathlib import Path
import subprocess
import sys
import tomllib


HERE = Path(__file__).resolve().parent
SCALES = ("smoke", "standard", "large")


def cases():
    for path in sorted(Path("bench/suites").glob("*/*/bench.toml")):
        spec = tomllib.loads(path.read_text())
        for impl in spec["implementations"]:
            if impl["language"] == "zydeco":
                for fragment in ("br", "dup", "full"):
                    yield path.parent / impl["source"], fragment, spec["scales"]


def check_module(case):
    source, fragment, scales = case
    out = ROOT / "suite" / fragment / source.with_suffix("")
    out.mkdir(parents=True, exist_ok=True)
    subprocess.run([CLI, "build", source, "--target", "wasm-sps", "--sps-fragment", fragment,
                    "--verify-passes", "--representation", "local", "--build-dir", out], check=True)
    module = out / (source.stem + ".sps.wasm")
    for name in SCALES:
        scale = scales[name]
        completed = subprocess.run(["wasmtime", "run", "-W", "tail-call=y", "--", module, *scale["args"]],
                                   capture_output=True, check=True, timeout=120)
        if completed.stdout != scale["expected_stdout"].encode():
            raise ValueError((source, fragment, name, completed.stdout))
    return [source, fragment, *("ok" for _ in SCALES)]


def read(table):
    with (ROOT / f"{table}.tsv").open() as f:
        return list(csv.DictReader(f, delimiter="\t"))


def boundary(table, case):
    rows = [r for r in read(table) if r["case"] == case]
    good = [int(r["args"].split()[-1]) for r in rows if r["result"] == "ok"]
    bad = [int(r["args"].split()[-1]) for r in rows if r["result"] == "oom"]
    assert max(good) + 1 == min(bad)
    assert good.count(max(good)) >= 2 and bad.count(min(bad)) >= 2
    return max(good)


def summarize():
    suite = read("suite")
    if ROOT == HERE:
        # The preceding study recorded the exact programs that established this baseline.
        with (HERE.parent / "2026-12-18-contify-cost/verified.tsv").open() as f:
            baseline = [r for r in csv.DictReader(f, delimiter="\t") if r["rev"] == "32febd61"]
        expected = {(r["source"], r["fragment"]) for r in baseline}
        assert len(expected) == 36
    else:
        expected = {(str(p), fragment) for p, fragment, _ in cases()}
    assert len(suite) == len(expected)
    assert {(r["source"], r["fragment"]) for r in suite} == expected
    assert all(r[s] == "ok" for r in suite for s in SCALES)
    print(len(suite) * len(SCALES), "verified cases")
    profile = read("profile")
    fixed = read("fixed")
    assert len(fixed) == len(profile) == 15
    assert all({k: p[k] for k in f} == f and f["result"] == "ok" for f, p in zip(fixed, profile))
    edges = read("edge")
    assert len(edges) == 5
    if ROOT == HERE:
        hashes = {Path(r["source"]).parent.name + "-" + r["fragment"]: r["wasm_module"]
                  for r in baseline if r["wasm_large"] != "ok"}
        identity = read("identity")
        assert {r["case"]: r["sha256"] for r in identity} == hashes
        for entry in identity:
            assert entry["status_ok"] == "0" and entry["status_oom"] == "134"
            last = boundary("limits", entry["case"])
            assert last == int(entry["last_ok"]) == int(entry["first_oom"]) - 1
    capped = {row["fragment"]: row for row in read("collatz")}
    assert set(capped) == {"br", "dup", "full"}
    assert all(r["result"] == "ok" and r["stdout"] == "131434424" for r in capped.values())
    with (HERE.parent / "2026-12-18-contify-cost/wasm.tsv").open() as f:
        earlier = {(Path(r["source"]).parent.name + "-" + r["fragment"], r["scale"]): r["package_bytes"]
                   for r in csv.DictReader(f, delimiter="\t")
                   if r["rev"] == "32febd61" and not r["source"].endswith("fix.zy")}
    probes = read("probe")
    assert len(probes) == 10
    for row in probes:
        scale = "smoke" if int(row["args"].split()[-1]) < 1000 else "standard"
        assert earlier[row["case"], scale] == row["continuations"]
    for before in edges:
        key = before["case"]
        low = boundary("limits", key)
        assert low == int(before["args"].split()[-1])
        current, following, large = [r for r in profile if r["case"] == key]
        assert int(following["args"].split()[-1]) == low + 1
        assert before["args"] == current["args"] and before["oracle"] == current["oracle"]
        # Originally each push allocated a [head, tail] pair, including residual stack words.
        assert int(before["frames"]) == 16 * int(current["ordinary_pushes"])
        assert int(before["continuations"]) == (16 * int(current["continuation_pushes"])
                                                + int(current["capture_bytes"]))
        other = int(before["objects"]) + int(before["strings"])
        assert other == int(current["arena_bytes"]) - int(current["capture_bytes"])
        if key.startswith("collatz-parity-"):
            high = ">= " + capped[key.rsplit("-", 1)[1]]["input"]
        else:
            high = boundary("streams", key)
        print(key, "last good", low, "->", high, "| old MiB (continuation, frame, other)",
              *(round(n / 2**20, 2) for n in (int(before["continuations"]), int(before["frames"]), other)),
              "| new large peak words", large["peak_stack_words"],
              "| linear MiB", int(large["linear_pages"]) / 16)


if __name__ == "__main__":
    ROOT = Path(sys.argv[1]).resolve() if len(sys.argv) > 1 else HERE
    if len(sys.argv) > 2:
        CLI = Path(sys.argv[2]).resolve()
        with ThreadPoolExecutor(max_workers=2) as workers, (ROOT / "suite.tsv").open("w") as output:
            writer = csv.writer(output, delimiter="\t", lineterminator="\n")
            writer.writerow(["source", "fragment", *SCALES])
            writer.writerows(workers.map(check_module, cases()))
    else:
        summarize()
