"""Compare these two Git snapshots from the repository root. See README.md."""

import csv
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import time
import tomllib


REVS = ("40d83f65", "32febd61")
FRAGMENTS = ("br", "dup", "full")
SCALES = ("smoke", "standard", "large")
METRICS = "ZYDECO_BENCH_METRICS_PATH"
WASMTIME = ["wasmtime", "run", "-W", "tail-call=y", "--"]
CLI = Path("target/release/zydeco")


def cases(root):
    for manifest in sorted((root / REVS[0] / "bench/suites").glob("*/*/bench.toml")):
        spec = tomllib.loads(manifest.read_text())
        for impl in spec["implementations"]:
            if impl["language"] == "zydeco":
                source = manifest.parent.relative_to(root / REVS[0]) / impl["source"]
                for fragment in FRAGMENTS:
                    yield source, fragment, spec["scales"]


def product(root, rev, source, fragment):
    return root / "out" / rev / fragment / source.with_suffix("")


def build(snapshot, source, fragment, dest, target, *extra):
    dest.mkdir(parents=True, exist_ok=True)
    args = [CLI, "build", source, "--target", target,
            "--sps-fragment", fragment, "--verify-passes", "--build-dir", dest, *extra]
    if target != "zir":
        args.extend(["--representation", "local"])
    p = subprocess.run(args, cwd=snapshot, capture_output=True)
    if p.returncode:
        raise RuntimeError(f"{snapshot.name} {args}: {p.stderr.decode()}")
    return p


def run(program, spec, metrics=None, *, preflight=False):
    env = os.environ.copy()
    env.pop(METRICS, None)
    if metrics:
        env[METRICS] = str(metrics)
    args = [*program, *spec["args"]]
    start = time.perf_counter_ns()
    p = subprocess.run(args, capture_output=True, env=env, timeout=120)
    ns = time.perf_counter_ns() - start
    if p.returncode or p.stdout != spec["expected_stdout"].encode():
        if preflight:
            reason = p.stderr.decode(errors="replace").splitlines() or [repr(p.stdout)]
            return f"exit {p.returncode} {reason[0]}"
        raise RuntimeError(f"{args}: {p.returncode} {p.stdout!r} {p.stderr[:500]!r}, expected {spec!r}")
    if preflight:
        return "ok"
    return ns, p.stderr


def digest(data):
    return hashlib.sha256(data).hexdigest()


def verify(root):
    # Complete every oracle check on clean builds before collecting performance data.
    with (root / "verified.tsv").open("w") as out:
        rows = csv.writer(out, delimiter="\t", lineterminator="\n")
        checks = [f"{backend}_{scale}" for backend in ("native", "wasm") for scale in SCALES]
        rows.writerow(["source", "fragment", "rev", "native_object", "wasm_module", *checks])
        for source, frag, scales in cases(root):
            for rev in REVS:
                dest = product(root, rev, source, frag)
                for target in ("exe", "wasm-sps"):
                    build(root / rev, source, frag, dest, target)
                wasm = dest / (source.stem + ".sps.wasm")
                exe = dest / (source.stem + ".exe")
                obj = dest / (source.stem + ".o")
                results = [run(prog, scales[s], preflight=True)
                           for prog in ([exe], [*WASMTIME, wasm]) for s in SCALES]
                for check, status in zip(checks, results):
                    if status != "ok":
                        print("excluded", source, frag, rev, check, status, flush=True)
                rows.writerow([source, frag, rev, digest(obj.read_bytes()), digest(wasm.read_bytes()), *results])
                out.flush()
            print("checked", source, frag, flush=True)


def preflight(root):
    with (root / "verified.tsv").open() as src:
        checks = {(r["source"], r["fragment"], r["rev"]): r for r in csv.DictReader(src, delimiter="\t")}
    expected = {(str(s), f, r) for s, f, _ in cases(root) for r in REVS}
    if checks.keys() != expected:
        raise RuntimeError("Incomplete preflight")
    return checks


def eligible(checks, source, frag, backend, scale):
    return all(checks[str(source), frag, rev][f"{backend}_{scale}"] == "ok" for rev in REVS)


def counters(root):
    checks = preflight(root)
    with (root / "counts.tsv").open("w") as out:
        rows = csv.writer(out, delimiter="\t", lineterminator="\n")
        rows.writerow(["source", "fragment", "rev", "hits", "procedures", "sites", "scale",
                       "pushes", "stack_words", "heap_envs", "allocated_bytes", "collections", "sps_grows"])
        for source, frag, scales in cases(root):
            for rev in REVS:
                clean = product(root, rev, source, frag)
                dest = root / "counted" / clean.relative_to(root / "out")
                low = build(root / rev, source, frag, dest, "zir")
                native = build(root / rev, source, frag, dest, "exe")
                names = re.findall(r"^CONTIFY (.*)$", native.stderr.decode(), re.M)
                if names != re.findall(r"^CONTIFY (.*)$", low.stderr.decode(), re.M):
                    raise RuntimeError("ZIR and native traces differ")
                sites = low.stdout.count(b"pack-continuation(")
                for scale in SCALES:
                    if not eligible(checks, source, frag, "native", scale):
                        continue
                    metrics = dest / f"{scale}.json"
                    exe = source.stem + ".exe"
                    run([clean / exe], scales[scale], metrics)
                    raw = json.loads(metrics.read_text())
                    probe_metrics = dest / f"probe-{scale}.json"
                    _, stderr = run([dest / exe], scales[scale], probe_metrics)
                    if raw != json.loads(probe_metrics.read_text()):
                        raise RuntimeError(f"Telemetry changed with counters: {rev} {source} {frag} {scale}")
                    (counts,) = re.findall(rb"^CONTINUATIONS (\d+) (\d+) (\d+)$", stderr, re.M)
                    rows.writerow([source, frag, rev, len(names), ",".join(names), sites, scale,
                                   *map(int, counts), raw["allocated_bytes"], raw["collections"], raw["sps_grows"]])
                    out.flush()
            print("counted", source, frag, flush=True)


def wasm(root):
    checks = preflight(root)
    with (root / "wasm.tsv").open("w") as out:
        rows = csv.writer(out, delimiter="\t", lineterminator="\n")
        rows.writerow(["source", "fragment", "rev", "scale", "packages", "package_bytes"])
        for source, frag, scales in cases(root):
            for rev in REVS:
                dest = root / "counted" / rev / frag / source.with_suffix("")
                build(root / rev, source, frag, dest, "wasm-sps")
                program = [*WASMTIME, dest / (source.stem + ".sps.wasm")]
                for scale in SCALES:
                    if not eligible(checks, source, frag, "wasm", scale):
                        continue
                    _, stderr = run(program, scales[scale])
                    (counts,) = re.findall(rb"^WASM_KONTS (\d+) (\d+)$", stderr, re.M)
                    rows.writerow([source, frag, rev, scale, *map(int, counts)])
                    out.flush()
            print("counted Wasm", source, frag, flush=True)


def programs(folder, stem):
    return {"native": [folder / (stem + ".exe")], "wasm": [*WASMTIME, folder / (stem + ".sps.wasm")]}


def control(root):
    # Sensitivity check only. Remove just pass 4 from the fixed compiler on the two busiest maps.
    checks = preflight(root)
    omit = ["--sps-passes", "normalize,localize,specialize,normalize,localize"]
    with (root / "control.tsv").open("w") as out:
        rows = csv.writer(out, delimiter="\t", lineterminator="\n")
        rows.writerow(["source", "sites", "pushes", "stack_words", "heap_envs", "allocated_bytes",
                       "collections", "wasm_packages", "wasm_bytes"])
        for source, frag, scales in cases(root):
            if frag != "br" or "data-gc" not in source.parts:
                continue
            spec = scales["standard"]
            clean = root / "off" / source.with_suffix("")
            counted = root / "off-counted" / source.with_suffix("")
            for snap, dest in [("clean", clean), (REVS[1], counted)]:
                for backend, target in [("native", "exe"), ("wasm", "wasm-sps")]:
                    if not eligible(checks, source, frag, backend, "standard"):
                        raise RuntimeError("Control needs a valid baseline")
                    build(root / snap, source, frag, dest, target, *omit)
                    run(programs(dest, source.stem)[backend], spec)
            low = build(root / "clean", source, frag, clean, "zir", *omit)
            observed = programs(counted, source.stem)
            _, native = run(observed["native"], spec, counted / "metrics.json")
            _, wasm_log = run(observed["wasm"], spec)
            run(programs(clean, source.stem)["native"], spec, clean / "metrics.json")
            metrics = json.loads((clean / "metrics.json").read_text())
            if metrics != json.loads((counted / "metrics.json").read_text()):
                raise RuntimeError("Control telemetry changed with counters")
            (counts,) = re.findall(rb"^CONTINUATIONS (\d+) (\d+) (\d+)$", native, re.M)
            (wasm_counts,) = re.findall(rb"^WASM_KONTS (\d+) (\d+)$", wasm_log, re.M)
            rows.writerow([source, low.stdout.count(b"pack-continuation("), *map(int, counts),
                           metrics["allocated_bytes"], metrics["collections"], *map(int, wasm_counts)])


def timing(root):
    checks = preflight(root)
    work = []
    for source, frag, scales in cases(root):
        dirs = [product(root, rev, source, frag) for rev in REVS]
        for backend in ("native", "wasm"):
            if not eligible(checks, source, frag, backend, "standard"):
                continue
            commands = [programs(d, source.stem)[backend] for d in dirs]
            if commands[0][-1].read_bytes() != commands[1][-1].read_bytes():
                print("different binaries", source, frag, backend, flush=True)
            work.append((source, frag, backend, scales["standard"], REVS, commands))
            if frag == "br" and "data-gc" in source.parts:
                off = programs(root / "off" / source.with_suffix(""), source.stem)[backend]
                run(off, scales["standard"])
                work.append((source, frag, backend, scales["standard"], ("off", "on"), [off, commands[1]]))
    with (root / "samples.tsv").open("w") as out:
        rows = csv.writer(out, delimiter="\t", lineterminator="\n")
        rows.writerow(["source", "fragment", "backend", "a", "b", "block", "pair", "first", "a_ns", "b_ns"])
        # Reverse case order in block two. Each cell has equal AB and BA pairs.
        for block in (1, 2):
            for source, frag, backend, spec, labels, commands in work:
                for pair in range(-2, 10):
                    first = (block + pair) % 2
                    ns = [0, 0]
                    for i in (first, 1 - first):
                        ns[i], _ = run(commands[i], spec)
                    if pair >= 0:
                        rows.writerow([source, frag, backend, *labels, block, pair, labels[first], *ns])
                out.flush()
                print("timed", block, source, frag, backend, *labels, flush=True)
            work.reverse()


if __name__ == "__main__":
    action, folder = sys.argv[1:]
    root = Path(folder).resolve()
    os.environ["ZYDECO_RUNTIME_CACHE_DIR"] = str(root / "cache")
    if action == "verify":
        verify(root)
    elif action == "counters":
        counters(root)
    elif action == "wasm":
        wasm(root)
    elif action == "control":
        control(root)
    elif action == "timing":
        timing(root)
    else:
        sys.exit("Use verify, counters, wasm, control or timing followed by the scratch directory")
