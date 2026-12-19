#!/usr/bin/env bash
set -euo pipefail
study=$(cd "$(dirname "$0")" && pwd)
cd "$(git rev-parse --show-toplevel)"
base=${STUDY_DIR:-"$PWD/target/whole-study"}
case "$base" in /*) ;; *) echo "Use an absolute STUDY_DIR" >&2; exit 2;; esac
revisions=(2fcaf9a24f32dcc083f75c9ee9dbcc447557f426 b6eb0f7eef0746fb8b82f9a4cb8da4fedeffaa25)
mkdir -p "$base"
if [[ ${1:-all} != measure ]]; then
  for rev in "${revisions[@]}"; do
    tree="$base/${rev:0:8}"
    mkdir "$tree"
    git archive "$rev" | tar -xf - -C "$tree"
    (cd "$tree" && cargo build --locked --release --bin zydeco --target-dir target --jobs 10)
  done
fi
if [[ ${1:-all} == prepare ]]; then exit 0; fi
python3 -B "$study/build.py" "$base/${revisions[0]:0:8}" "$base/${revisions[1]:0:8}"
python3 -B "$study/measure.py" "$base"
python3 -B "$study/check.py" "$base/results"
