"""Run planted defects on copies in an ignored directory. Never modify the project."""
from pathlib import Path
import subprocess
import sys

work = Path(sys.argv[1]).resolve()
root = Path("LinkOrgsV")
model = (root / "Model.lean").read_text().split("namespace LinkOrgsV.Model\n", 1)[1]
model = model.rsplit("end LinkOrgsV.Model", 1)[0]
harness = Path("bridge/Differential.lean").read_text().split("def matchRow", 1)[1].split("def main", 1)[0]
original = (work / "outputs.tsv").read_text().splitlines()
source = Path("bridge/Differential.lean").read_text().split("def matchRow", 1)[0]
cases = [("strict", "d ≤ limit", "d < limit"),
         ("swap", "then (j,i) else (i,j)", "then (i,j) else (i,j)"),
         ("window", "(s.drop i).take 3", "(s.drop (i+1)).take 3")]
for label, old, new in cases:
    if model.count(old) != 1:
        raise ValueError(f"missing mutation site {label}")
    source += f"namespace {label}\n{model.replace(old,new)}\n"
    source += "def matchRow" + harness.replace("Model.", "") + f"end {label}\n"
source += "def main (args : List String) : IO Unit := do\n  let rows ← IO.FS.lines args[0]!\n"
for label, _, _ in cases:
    source += f"  for line in rows do IO.println ({label}.process line)\n"
tmp = work / "Mutations.lean"
tmp.write_text(source)
p = subprocess.run(["lake","env","lean","--run",str(tmp),str(work/"inputs.tsv")],
                   capture_output=True,text=True)
if p.returncode:
    raise ValueError(p.stdout + p.stderr)
rows = p.stdout.splitlines()
if len(rows) != len(cases)*len(original):
    raise ValueError("unexpected mutation output length")
for i,(label,_,_) in enumerate(cases):
    changed = sum(a != b for a,b in zip(original, rows[i*len(original):]))
    if not changed:
        raise ValueError(f"undetected mutation {label}")
    print(f"{label} mutation detected in {changed} cases")
