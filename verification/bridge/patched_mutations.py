"""Require observable failures of deliberate errors in the executable manual model."""
from pathlib import Path
import subprocess
import sys

work = Path(sys.argv[1]).resolve()
prefix = "namespace LinkOrgsV.Patched\n"
body = Path("LinkOrgsV/PatchedModel.lean").read_text().split(prefix, 1)[1].rsplit(
    "end LinkOrgsV.Patched", 1)[0]
driver = Path("bridge/Patched.lean").read_text().split("open LinkOrgsV\n", 1)[1].split("def main", 1)[0]
expected = (work/"outputs.tsv").read_text().splitlines()
inputs = (work/"inputs.tsv").read_text().splitlines()
if len(inputs) != len(expected):
    raise ValueError("baseline and cases disagree")

cases = [
    ("strict", "M", "Model.accept (candidate q t a b)", "if distance q a b = t then none else Model.accept (candidate q t a b)"),
    ("swap", "M", "Model.restore swap u v", "(u,v)"),
    ("offset", "M", "(s.drop offset).take q", "(s.drop (offset+1)).take q"),
    ("overlap", "M", ".toFinset.card + 1)/2", ".toFinset.card + 3)/2"),
    ("lostTail", "B", "min i (n % k)", "min i (n % k - 1)"),
    ("truth", "C", "truth.card - both", "t.length - both"),
    ("sample", "S", "ys.filterMap (dist i)", "ys.tail.filterMap (dist i)"),
    ("lostLeg", "N", "let y ← closest (right c)", "let y ← closest (left c)"),
    ("oneCommunity", "D", "rows.reverse.dedup.reverse",
     "rows.foldr (fun p (acc : List (κ × γ)) => if acc.any (fun edge => decide (edge.1 = p.1)) then acc else p :: acc) []"),
    ("firstOnly", "N", "communities.filterMap", "(communities.take 1).filterMap"),
    ("whitespace", "T", "spaces white false ((s.map lower).filter fun c => !punct c)",
     "(spaces white false (s.map lower)).filter fun c => !punct c"),
    ("duplicates", "J", "hits xs ys network).dedup", "hits xs ys network)"),
]
# Each isolated namespace is elaborated in a single Lean invocation.
# Run only the relevant fixtures and reject compilation or driver errors.
src = ["import LinkOrgsV.PatchedModel", "open LinkOrgsV"]
main = ["def main (args : List String) : IO Unit := do",
        "  let rows ← IO.FS.lines args[0]!"]
for name, kind, old, new in cases:
    if body.count(old) != 1:
        raise ValueError(f"missing mutation site {name}")
    prefix = f"M_{name}"
    src += [f"namespace {prefix}.Patched", body.replace(old,new), f"end {prefix}.Patched",
            f"namespace {prefix}",driver,f"end {prefix}"]
    main += [f'  IO.println "@{name}"', f'  for row in rows do if row.startsWith "{kind}\\t" then IO.println ({prefix}.process row)']

temp = work/"Countertests.lean"
temp.write_text("\n".join(src+main)+"\n")
proc = subprocess.run(["lake","env","lean","--run",str(temp),str(work/"inputs.tsv")],
                      capture_output=True,text=True)
if proc.returncode:
    raise ValueError(proc.stdout[:2000]+proc.stderr[:1000])
# A mutation may leave an argument unused, generating a compiler warning.
# Require the right number of actual outputs within each explicit section.
if "error:" in proc.stdout or "PANIC" in proc.stderr:
    raise ValueError(proc.stdout[:1000]+proc.stderr[:1000])
actual = proc.stdout.splitlines()
offset = actual.index("@" + cases[0][0])
for name, kind, _, _ in cases:
    if actual[offset] != "@"+name:
        raise ValueError(f"unexpected output before {name}")
    offset += 1
    wanted = [v for t,v in zip(inputs,expected) if t.startswith(kind+"\t")]
    chunk = actual[offset:offset+len(wanted)]
    changed = sum(a!=b for a,b in zip(wanted,chunk))
    if len(chunk) != len(wanted) or not 0 < changed < len(wanted):
        raise ValueError(f"unexpected {name} mutation outcome: {changed}/{len(wanted)}")
    print(f"{name} detected on {changed} of {len(wanted)} cases")
    offset += len(chunk)
if offset != len(actual):
    raise ValueError("unexpected mutation output length")
