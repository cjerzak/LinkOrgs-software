"""Run the exported Lean text in double precision and compare it with the program.

    check(fn, text, name, inputs)      worst relative error over the outputs
    mutants(fn, text, name, inputs)    plant one error at a time in the text; report survivors

inputs: [(lean_name, numpy array)], in the order the program takes them.
The program must run in double precision, so enable x64 first. Needs `lean` on PATH,
and ShimFloat.lean beside this file or in ../assets.
"""
import re
import subprocess
import tempfile
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
SHIM = next((p for p in (HERE / "ShimFloat.lean", HERE.parent / "assets" / "ShimFloat.lean") if p.exists()), None)
LET = re.compile(r"^  let (\w+) : (.*?) := (?:fun ([\w ]+) => )?(.*?)(  -- .*)?$")


def tabulate(text):
    """Store each array once. Otherwise nested functions are recomputed at every use.

    Right-hand sides are left exactly as exported.
    """
    out = []
    for line in text.splitlines():
        m = LET.match(line)
        if line.startswith("  let ") and not m: raise ValueError(f"unrecognized line: {line}")
        if not m or not m[3]:
            out.append(line)
            continue
        name, typ, idx, rhs = m[1], m[2], m[3].split(), m[4]
        dims = re.findall(r"Fin (\w+) →", typ)
        table = "".join(f"Array.ofFn fun ({i} : Fin {d}) => " for i, d in zip(idx, dims))
        get = f"{name}_t" + "".join(f"[{i}.val]!" for i in idx)
        out += [f"  let {name}_t := {table}({rhs})", f"  let {name} : {typ} := fun {' '.join(idx)} => {get}"]
    return "\n".join(out) + "\n"


def lean_literal(a):
    a = np.asarray(a)
    if a.dtype == np.bool_: kind, items = "Bool", [str(bool(v)).lower() for v in a.ravel()]
    else: kind, items = "Float", [f"Float.ofBits {b}" for b in a.astype(np.float64).ravel().view(np.uint64)]
    if a.ndim == 0: return f"({items[0]})"
    idx, flat = [f"i{d}" for d in range(a.ndim)], "0"
    for i, k in zip(idx, a.shape): flat = f"({flat} * {k} + {i}.val)"
    return f"(fun {' '.join(idx)} => (#[{', '.join(items)}] : Array {kind})[{flat}]!)"


def runner(name, inputs, shapes, tag):
    call = f"{name} " + " ".join(f"({n} := in_{n})" for n, _ in inputs)
    lines = [f"#eval show IO Unit from do", f"  IO.println \"@{tag}\"", f"  let out := {call}"]
    for k, shape in enumerate(shapes):
        proj = "out" + ".2" * k + (".1" if k < len(shapes) - 1 else "")
        idx = [f"i{d}" for d in range(len(shape))]
        loops = "".join(f"for {i} in List.finRange {s} do " for i, s in zip(idx, shape))
        lines.append(f"  {loops}IO.println (({proj}) {' '.join(idx)} : Float).toBits")
    return "\n".join(lines) + "\n"


def run(fn, texts, name, inputs):
    """texts: {tag: exported text}. Returns {tag: worst relative error, or None if rejected}."""
    ref = fn(*[a for _, a in inputs])
    ref = [np.asarray(r) for r in (ref if isinstance(ref, tuple) else (ref,))]
    if any(r.dtype != np.float64 for r in ref): raise ValueError("run the program in double precision")
    src = SHIM.read_text()
    for n, a in inputs:
        dims = "".join(f"Fin {s} → " for s in np.shape(a))
        src += f"def in_{n} : {dims}{'Bool' if np.asarray(a).dtype == np.bool_ else 'ℝ'} := {lean_literal(a)}\n"
    for tag, text in texts.items():
        src += tabulate(text).replace(f"def {name} ", f"def {name}_{tag} ", 1)
        src += runner(f"{name}_{tag}", inputs, [r.shape for r in ref], tag)
    with tempfile.TemporaryDirectory() as d:
        (Path(d) / "Run.lean").write_text(src)
        proc = subprocess.run(["lean", "Run.lean"], cwd=d, capture_output=True, text=True)
    want, result = np.concatenate([r.ravel() for r in ref]), {}
    blocks = dict(re.findall(r"@(\w+)\n((?:\d+\n)*)", proc.stdout))
    for tag in texts:
        bits = blocks.get(tag, "").split()
        if len(bits) != want.size: result[tag] = None; continue
        got = np.array([int(b) for b in bits], dtype=np.uint64).view(np.float64)
        ok = (got == want) | (np.isnan(got) & np.isnan(want))
        with np.errstate(all="ignore"):
            err = np.where(ok, 0.0, np.abs(got - want) / np.maximum(np.abs(want), 1e-300))
        result[tag] = float(np.nan_to_num(err, nan=np.inf).max()) if want.size else 0.0
    if all(v is None for v in result.values()): raise RuntimeError(f"Lean rejected the text:\n{proc.stdout[:1500]}")
    return result


def check(fn, text, name, inputs):
    return run(fn, {"base": text}, name, inputs)["base"]


SWAPS = [(r" - ", " + "), (r" \+ ", " - "), (r" \* ", " + "), (r" / (?=[(v\w])(?!\d+\))", " * "),
         (r"\bmax ", "min "), (r"\bmin ", "max "), (r" > ", " < "), (r" < ", " > "), (r" ≤ ", " ≥ "),
         (r" ≥ ", " ≤ "), (r"\((\w+) (\w+) (\w+)\)", r"(\1 \3 \2)"),
         (r"then (.*) else (.*)", r"then \2 else \1"),
         (r"\(\((-?\d+) : ℝ\)", lambda m: f"(({int(m[1]) + 1} : ℝ)")]


def mutants(fn, text, name, inputs, tol=1e-11):
    """Returns (rejected by Lean, caught numerically, survivors as (line, mutated line))."""
    lines, texts, where = text.splitlines(), {}, {}
    for n, line in enumerate(lines):
        m = LET.match(line)
        if not m: continue
        start = m.start(4)
        for pattern, new in SWAPS:
            for hit in re.finditer(pattern, line[start:m.end(4)]):
                a, b = start + hit.start(), start + hit.end()
                changed = line[:a] + (new(hit) if callable(new) else hit.expand(new)) + line[b:]
                if changed == line: continue
                tag = f"m{len(texts)}"
                texts[tag] = "\n".join([*lines[:n], changed, *lines[n + 1:]]) + "\n"
                where[tag] = (line.strip(), changed.strip())
    result = run(fn, {"base": text, **texts}, name, inputs)
    if result["base"] is None or result["base"] > tol: raise RuntimeError("the unmutated text already fails")
    rejected = [t for t in texts if result[t] is None]
    survived = [where[t] for t in texts if result[t] is not None and result[t] <= tol]
    return len(rejected), len(texts) - len(rejected) - len(survived), survived
