"""Generate CBV sources and compare two separately built probe executables."""

import csv
import subprocess
import sys
from statistics import median, quantiles


PRELUDE = "@[cbv] (let V = @(intrinsic(vtype)) that let I : V = @(intrinsic(int)) that "
NAT = "let U : V = @(intrinsic(unit)) that def Nat : V = data | +Z : U | +S : Nat end that "
BATCH = {1: 101, 16: 31, 64: 15, 256: 9}


def source(form, placement, count):
    parts = [PRELUDE]
    if form == "nat":
        parts.append(NAT)
    for i in range(count):
        name = f"f{i}"
        if form == "fix":
            binding = f"let fix {name} (x : I) (y : I) : I = {name} y x"
        elif form == "explicit":
            binding = f"let ! {name} : pi (_ : I) (_ : I) . I = fix g => fn x y => g y x"
        elif form == "nat":
            binding = (f"let fix {name} (n : Nat) (x : I) : I = match n "
                       f"| +Z(_) => x | +S(k) => {name} k x end")
        else:
            assert form == "plain"
            binding = f"let {name} = fn (x : I) (y : I) => x"
        parts.append(f"{binding} {placement} ")
    args = "+S(+Z(())) 0" if form == "nat" else "0 1"
    return "".join(parts) + f"f{count - 1} {args})"


CASES = [(form, placement, n)
         for form in ("fix", "explicit", "nat", "plain")
         for placement in ("in", "that")
         for n in (BATCH if form in ("fix", "explicit") else [64])]


def measure(old, new):
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow(["round", "form", "placement", "count", "fixes", "old_nodes", "new_nodes",
                     "old_thunks", "new_thunks", "old_ns", "new_ns"])
    for r in range(len(CASES)):
        cases = CASES[r:] + CASES[:r]
        inputs = "".join(f"{BATCH[n]}\t{source(f, p, n)}\n" for f, p, n in cases)
        results = {}
        for binary in ((old, new) if r % 2 == 0 else (new, old)):
            output = subprocess.check_output([binary], input=inputs, text=True)
            results[binary] = list(csv.reader(output.splitlines()))
        for case, a, b in zip(cases, results[old], results[new], strict=True):
            assert a[0] == b[0] == str(0 if case[0] == "plain" else case[2])
            writer.writerow([r, *case, a[0], a[1], b[1], a[2], b[2], a[3], b[3]])
        sys.stdout.flush()


def summarize(stream):
    rows = {case: [] for case in CASES}
    for r, form, place, n, *data in list(csv.reader(stream))[1:]:
        group = rows[form, place, int(n)]
        assert int(r) == len(group)
        group.append(tuple(map(int, data)))
    print("form place N | nodes | Thk applications | median us | paired % [Q1, Q3]")
    pooled = {"recursive": [], "plain": []}
    for (form, place, n), group in rows.items():
        assert len(group) == len(CASES)
        (counts,) = {row[:5] for row in group}
        fixes, a, b, ta, tb = counts
        assert fixes == (0 if form == "plain" else n)
        assert a - b == ta - tb == fixes
        old, new = zip(*(row[-2:] for row in group))
        ratios = [100 * (y / x - 1) for x, y in zip(old, new)]
        pooled["recursive" if fixes else "plain"].extend(ratios)
        q1, mid, q3 = quantiles(ratios, n=4, method="inclusive")
        print(f"{form} {place} {n} | {a} → {b} | {ta} → {tb} | "
              f"{median(old)/1000:.1f} → {median(new)/1000:.1f} | "
              f"{mid:+.1f} [{q1:+.1f}, {q3:+.1f}]")
    for label, changes in pooled.items():
        q1, mid, q3 = quantiles(changes, n=4, method="inclusive")
        print(f"{label}: {sum(d < 0 for d in changes)}/{len(changes)} faster, "
              f"{mid:+.2f}% [{q1:+.2f}, {q3:+.2f}]")


if __name__ == "__main__":
    if len(sys.argv) == 1:
        summarize(sys.stdin)
    else:
        measure(*sys.argv[1:])
