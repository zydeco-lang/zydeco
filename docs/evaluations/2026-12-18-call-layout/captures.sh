#!/usr/bin/env bash
# Run from the repository root. Apply the allocator tag only in a fresh source copy.
set -euo pipefail
mkdir -p target
out=$(mktemp -d target/call-layout-probe.XXXXXXXX)
printf 'Probe workspace: %s\n' "$out" >&2
mkdir "$out/probe"
git archive e3d14531 | tar -xf - -C "$out/probe"
git apply --directory="$out/probe" "$(dirname "$0")/captures.patch"
cd "$out/probe"
cargo build --locked --release --bin zydeco
cli=target/release/zydeco
src=bench/suites/tail-control/collatz-parity/codata.zy
out="$PWD/target/counts"
printf 'policy\tinput\tstdout\ttuples\tbytes\tpeak_words\texit_pages\n'
for policy in boxed direct local shared; do
  "$cli" build "$src" -t wasm-sps --sps-fragment full --verify-passes \
    --representation "$policy" --build-dir "$out/$policy" >&2
  module="$out/$policy/codata.sps.wasm"
  for n in 200000 500000; do
    stdout=$(wasmtime run -W tail-call=y -- "$module" "$n" 2> "$out/$policy/$n.count")
    read -r key count bytes depth pages < "$out/$policy/$n.count"
    test "$key" = CAPTURES
    printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\n' "$policy" "$n" "$stdout" "$count" "$bytes" "$depth" "$pages"
    if [ "$n" = 500000 ]; then test "$stdout" = 62134795; else test "$stdout" = 22938602; fi
    expected=0
    if [ "$policy" = boxed ]; then expected=$n; fi
    test "$count" = "$expected"
    test "$bytes" = "$((24 * expected))"
  done
done
