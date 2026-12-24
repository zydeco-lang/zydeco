#!/usr/bin/env python3
"""Reproducible driver for the Pipeline A (CBV-ANF) vs Pipeline B (CBPV-SPS) study."""

from __future__ import annotations

import argparse
import csv
import subprocess
import sys
from pathlib import Path

EXPECTED_COLUMNS = [
    "family",
    "workload",
    "pipeline",
    "param",
    "closure_sites",
    "static_closure_sites",
    "join_or_cont_sites",
    "call_or_jump_sites",
    "indirect_calls",
    "ir_nodes",
    "object_bytes",
    "allocated_bytes",
    "copied_bytes",
    "collections",
    "sps_capacity_words",
    "sps_grows",
    "wall_ms_median",
    "wall_ms_q1",
    "wall_ms_q3",
    "user_ms_median",
    "user_ms_q1",
    "user_ms_q3",
    "stdout_verified",
]

EXPECTED_FAMILIES = {
    "first-order",
    "ho-branch",
    "curried",
    "pull-iter",
    "state-exn",
    "cbn-interop",
}


def verify_csv(path: Path) -> None:
    with path.open(newline="", encoding="utf-8") as handle:
        reader = csv.DictReader(handle)
        if reader.fieldnames != EXPECTED_COLUMNS:
            raise SystemExit(f"unexpected CSV columns: {reader.fieldnames}")
        rows = list(reader)

    if not rows:
        raise SystemExit("CSV contains no rows")

    seen_families = {row["family"] for row in rows}
    missing = EXPECTED_FAMILIES - seen_families
    if missing:
        raise SystemExit(f"missing workload families: {sorted(missing)}")

    outputs: dict[tuple[str, str], str] = {}
    for row in rows:
        key = (row["family"], row["param"])
        # Within each (family, workload, param), every pipeline must match.
        wl_key = (row["family"], row["workload"], row["param"])
        out = row["stdout_verified"]
        if wl_key in outputs and outputs[wl_key] != out:
            raise SystemExit(f"stdout mismatch on {wl_key}: {outputs[wl_key]!r} vs {out!r}")
        outputs[wl_key] = out

        # Cross-representation pairs must also agree with each other.
        if row["family"] in {"pull-iter", "state-exn"}:
            if key in outputs and outputs[key] != out:
                raise SystemExit(f"cross-rep stdout mismatch on {key}: {outputs[key]!r} vs {out!r}")
            outputs[key] = out

        # Paired tree_sum_int and tree_sum_i64 must match at the same depth.
        if row["workload"] in {"tree_sum_int", "tree_sum_i64"}:
            tree_key = ("tree_sum", row["param"])
            if tree_key in outputs and outputs[tree_key] != out:
                raise SystemExit(f"tree_sum stdout mismatch on {tree_key}: {outputs[tree_key]!r} vs {out!r}")
            outputs[tree_key] = out

    print(f"Verified {len(rows)} rows across {len(seen_families)} families in {path}")


def main() -> int:
    study_dir = Path(__file__).resolve().parent
    repo_root = study_dir.parents[2]
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, default=study_dir / "results.csv")
    parser.add_argument("--target-dir", type=Path, default=repo_root / "target")
    parser.add_argument("--warmups", type=int, default=2)
    parser.add_argument("--samples", type=int, default=11)
    parser.add_argument("--verify-only", action="store_true")
    args = parser.parse_args()

    if not args.verify_only:
        cmd = [
            "cargo",
            "run",
            "--release",
            "--target-dir",
            str(args.target_dir),
            "-p",
            "zydeco-cbv-anf",
            "--example",
            "compare_pipelines",
            "--",
            "--csv",
            str(args.out),
            "--warmups",
            str(args.warmups),
            "--samples",
            str(args.samples),
        ]
        print("Running:", " ".join(cmd), file=sys.stderr)
        subprocess.run(cmd, cwd=repo_root, check=True)

    verify_csv(args.out)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
