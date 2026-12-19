"""Build one archived revision or collect counters and timing samples separately."""

import argparse
import csv
import os
from pathlib import Path
import random
import subprocess
import sys
from unittest.mock import patch

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
PREVIOUS = HERE.with_name("2026-12-19-whole-string")
sys.path.insert(0, str(PREVIOUS))
import build
import measure

BASELINE = measure.REVISIONS[-1]
PLANS = [(target, case) for target in measure.TARGETS for case in measure.cases()]
COPY = "memory_copy_from_byte_array"


def probe(files, wasm, original=build.counters):
    # The existing probe counts every memory_* call. Keep byte-array traffic
    # separate from memory_copy and from the final heap publication.
    original(files, wasm)
    main = build.WASM if wasm else build.NATIVE
    sources = (main,) if wasm else (main, build.MEMORY)
    entries = [(path, m[0]) for path in sources for m in build.ENTRY.finditer(files[path]) if m[1] == COPY]
    if not entries:
        return
    (path, entry), = entries
    counter = "ARRAY_BYTES" if path == main else "super::clif::ARRAY_BYTES"
    decode = "decode_signed" if wasm else "Immediate::decode_signed"
    order = "core::sync::atomic::Ordering::Relaxed"
    bump = f" {counter}.fetch_add({decode}(count) as u64, {order}); "
    files[path] = build.once(files[path], entry, entry + bump)
    files[main] = build.once(
        files[main], "fn dump() {",
        "pub(super) static ARRAY_BYTES: core::sync::atomic::AtomicU64 = "
        "core::sync::atomic::AtomicU64::new(0);\nfn dump() {\n"
        f'std::eprintln!("array_copy_bytes {{}}", ARRAY_BYTES.load({order}));',
    )


def commit(ref):
    return subprocess.check_output(
        ["git", "rev-parse", "--verify", "--end-of-options", ref + "^{commit}"], cwd=ROOT, text=True
    ).strip()


def bulk_only(tree):
    # Keep the J library, host copy entry and ABI, but restore the two emitters and
    # six host implementations from the baseline. DirectTextOp is unused in this build.
    def original(path):
        return subprocess.check_output(["git", "show", f"{BASELINE}:{path}"], cwd=ROOT, text=True)

    for path in ("lang/cranelift/src/externs.rs", "lang/cranelift/src/plan.rs",
                 "lang/wasm-sps/src/emit.rs", "lang/wasm-sps/src/word.rs", build.NATIVE):
        (tree / path).write_text(original(path))
    wasm = tree / build.WASM
    text = wasm.read_text()
    entry = '#[unsafe(no_mangle)]\npub extern "C" fn zydeco_memory_copy'
    body = text[text.index(entry + "_from_byte_array("):text.index(entry + "(")]
    restored = build.once(original(build.WASM), entry + "(", body + entry + "(")
    wasm.write_text(build.once(restored, "byte_at, checked_bytes,",
                               "byte_at, checked_bytes, copy_from_byte_array,"))

def prepare(base, options):
    revision = commit(options.rev)
    tree = base / ("bulk-only" if options.bulk_only else revision[:8])
    if options.reuse_baseline:
        if revision != commit(BASELINE):
            raise ValueError("Only the whole-string baseline can be reused")
        artifacts = ROOT / "target/whole-study" / BASELINE / "artifacts"
        for mode in ("clean", "clock", "probe"):
            for target, suffix in (("exe", ".exe"), ("wasm-sps", ".sps.wasm")):
                for stem in ("strings", "main"):
                    path = artifacts / mode / target / stem / (stem + suffix)
                    if not path.is_file():
                        raise FileNotFoundError(path)
        tree.mkdir(parents=True)
        (tree / "artifacts").symlink_to(artifacts, target_is_directory=True)
    else:
        tree.mkdir(parents=True)
        # Fresh mtimes invalidate path dependencies when sharing a release cache.
        with subprocess.Popen(["git", "archive", revision], cwd=ROOT, stdout=subprocess.PIPE) as archive:
            subprocess.run(["tar", "-mxf", "-", "-C", tree], stdin=archive.stdout, check=True)
            if archive.wait():
                raise RuntimeError(f"git archive failed for {revision}")
        if options.bulk_only:
            bulk_only(tree)
        cache = (options.cargo_target or base / "cargo").resolve()
        cache.mkdir(parents=True, exist_ok=True)
        (tree / "target").symlink_to(cache, target_is_directory=True)
        with patch.object(build, "counters", probe):
            for mode in ("clean", "clock", "probe"):
                build.build(tree, mode)
    (tree / "revision").write_text(revision + "\n")
    print(f"Ready: {revision}", flush=True)


def time_runs(base, output, revisions):
    # A balanced Latin square. Each build occupies each position and precedes
    # every other build once per four rounds. Reverse paired order every cycle.
    orders = [[revisions[(i + j) % 4] for j in (0, 1, 3, 2)] for i in range(4)]
    rng = random.Random(20261219)
    with (output / "times.tsv").open("w") as dst:
        writer = csv.writer(dst, delimiter="\t", lineterminator="\n")
        writer.writerow("round mode rev target op width active ns".split())
        for trial in range(-1, measure.ROUNDS):
            plans = [(mode, target, case) for target, case in PLANS for mode in ("clean", "clock")]
            rng.shuffle(plans)
            cycle, index = divmod(trial, len(orders))
            for mode, target, case in plans:
                for i, rev in enumerate(orders[index]):
                    for active in ((0, 1) if (cycle + i) % 2 else (1, 0)):
                        ns, _ = measure.invoke(base, rev, mode, target, case, active)
                        if trial >= 0:
                            writer.writerow([trial, mode, rev, target, *case[:2], active, ns])
            dst.flush()
            print("warm-up" if trial < 0 else f"round {trial + 1}/{measure.ROUNDS}", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    actions = parser.add_subparsers(dest="action", required=True)
    build_one = actions.add_parser("build", help="build one revision at a time in a fresh archive")
    build_one.add_argument("rev")
    options_group = build_one.add_mutually_exclusive_group()
    options_group.add_argument("--bulk-only", action="store_true", help="restore baseline emitters in the J tree")
    options_group.add_argument("--reuse-baseline", action="store_true", help="link existing whole-study artifacts")
    build_one.add_argument("--cargo-target", type=Path, help="shared Cargo cache (default STUDY_DIR/cargo)")
    for action in ("count", "time"):
        collect = actions.add_parser(action)
        collect.add_argument("inline", help="commit with direct text lowering")
        collect.add_argument("bulk", help="commit with byte-array copies")
    options = parser.parse_args()
    base = Path(os.environ.get("STUDY_DIR", ROOT / "target/text-lowering")).resolve()
    if options.action == "build":
        prepare(base, options)
        return
    commits = [commit(ref) for ref in (BASELINE, options.inline, options.bulk)]
    revisions = tuple(rev[:8] for rev in commits)
    if len(set(revisions)) != 3:
        parser.error("expected three distinct revisions")
    for revision in commits:
        if (base / revision[:8] / "revision").read_text().strip() != revision:
            parser.error(f"archive does not match {revision}")
    if (base / "bulk-only/revision").read_text().strip() != commits[-1]:
        parser.error("bulk-only comparison requires a matching J archive")
    revisions = (*revisions[:2], "bulk-only", revisions[-1])
    output = base / "results"
    output.mkdir(exist_ok=True)
    if options.action == "count":
        with patch.object(measure, "REVISIONS", revisions):
            measure.counters(base, output, PLANS)
    else:
        time_runs(base, output, revisions)


if __name__ == "__main__":
    main()
