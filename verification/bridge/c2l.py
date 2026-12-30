"""A deliberately small specialization of computation2lean's JAX exporter.

Validate the *whole* straight-line R kernel, including its operand order,
shape relationships, literal values and precision changes. Only the two
reviewed variants are accepted. Trace samples are evidence, not a proof
of shape polymorphism. This file is a trusted part of the bridge.
"""
from fractions import Fraction
import hashlib
import json
from pathlib import Path

import jax
from jax.extend.core import Literal
import numpy as np

from difftest import check, mutants


class Unsupported(ValueError):
    pass


def require(ok, message):
    if not ok:
        raise Unsupported(message)


def render(closed, d, n, dtype, smooth):
    """Name d from the reduced axis and n from the candidate axis, even for size 1."""
    g = closed.jaxpr
    require(not closed.consts and not g.effects and len(g.invars) == 2 and len(g.outvars) == 1,
            "expected two inputs, one output, no closed constants or effects")
    x, y = g.invars
    shapes = {"d": d, "n": n, "1": 1}
    lines, trace = [], []
    nodes = {}

    def bind(var, name, axes, dt):
        shape = tuple(shapes[t] for t in axes)
        require(var.aval.shape == shape and var.aval.dtype == dt,
                f"{name}: expected {shape} and {dt}, got {var.aval}")
        nodes[var] = (name, axes)

    def at(var, *indices):
        name, axes = nodes[var]
        require(len(axes) == len(indices), f"index rank mismatch for {name}")
        # Singleton broadcast axes always read their sole element. A sampled
        # d or n of one is still an index into a *symbolic* axis.
        ix = ["0" if axis == "1" else i for i, axis in zip(indices, axes)]
        return "(" + " ".join([name, *ix]) + ")"

    def next_op(op, operands, axes, dt, expression=None, literal=None, params=None):
        index = len(trace)
        require(index < len(g.eqns), f"missing {op} at {index}")
        eq = g.eqns[index]
        require(eq.primitive.name == op and len(eq.outvars) == 1 and not eq.effects,
                f"expected {op} at {index}, got {eq}")
        require(len(eq.invars) == len(operands), f"wrong arity in {op}")
        value = None
        for var, wanted in zip(eq.invars, operands):
            if wanted is None:
                require(isinstance(var, Literal) and var.aval.shape == () and var.aval.dtype == dt,
                        f"missing scalar literal in {op}")
                a = np.asarray(var.val)
                require(np.isfinite(a) and a == dt(literal), f"wrong scalar in {op}: {a}")
                value = a[()]
            else:
                require(var is wanted, f"changed data dependency in {op}")
        if params:
            for k, v in params.items():
                require(eq.params[k] == v, f"wrong {k} for {op}")
        out = eq.outvars[0]
        trace.append(dict(op=op, axes=axes, dtype=np.dtype(dt).name,
                          stored=None if value is None else float(value).hex()))
        if expression is None:   # reviewed floating-point cast, identity over reals
            name = nodes[operands[0]][0]
        else:
            name = f"v{len(lines)}"
            typ = "".join(f"Fin {axis} → " for axis in axes) + "ℝ"
            ix = " ".join(("_" if a == "1" else "") + f"i{i}" for i,a in enumerate(axes))
            lines.append(f"  let {name} : {typ} := fun {ix} => {expression(value)}  -- {op}")
        bind(out, name, axes, dt)
        return out

    bind(x, "x", "d", dtype)
    bind(y, "y", "dn", dtype)
    a = next_op("broadcast_in_dim", [x], "d1", dtype, lambda _: at(x,"i0"),
                params={"broadcast_dimensions": (0,)})
    b = next_op("sub", [a,y], "dn", dtype,
                lambda _: at(a,"i0","i1") + " - " + at(y,"i0","i1"))
    sq = next_op("pow", [b,None], "dn", dtype,
                 lambda _: " * ".join([at(b,"i0","i1")]*2), literal=2)
    acc = np.float32 if dtype == np.float16 else dtype
    if acc != dtype:
        sq = next_op("convert_element_type", [sq], "dn", acc, params={"new_dtype": np.dtype(acc)})
    total = next_op("reduce_sum", [sq], "n", acc, lambda _: "∑ k : Fin d, " + at(sq,"k","i0"),
                    params={"axes": (0,)})
    # Only a quotient of the immediately preceding sum by *its* reduction
    # length can be generalized. Other constants must stay literal.
    avg = next_op("div", [total,None], "n", acc,
                  lambda _: at(total,"i0") + " / (d : ℝ)", literal=d)
    if acc != dtype:
        avg = next_op("convert_element_type", [avg], "n", dtype, params={"new_dtype": np.dtype(dtype)})
    if smooth:
        def shift(value):
            q = Fraction(str(value))
            require(q == Fraction(1,10000), "nominal smoothing coefficient changed")
            return f"(({q.numerator} : ℝ) / {q.denominator}) + " + at(avg,"i0")
        avg = next_op("add", [None,avg], "n", dtype, shift, literal=0.0001)
    root = next_op("sqrt", [avg], "n", dtype, lambda _: "Real.sqrt " + at(avg,"i0"))
    require(len(trace) == len(g.eqns) and g.outvars[0] is root, "extra operations or changed return")
    return ("def colDists {d n : ℕ} (x : Fin d → ℝ) (y : Fin d → Fin n → ℝ) :\n"
            "    Fin n → ℝ :=\n" + "\n".join(lines) + f"\n  {nodes[root][0]}\n"), trace


def trace(fn, smooth, folder):
    dest = Path(folder)
    shapes = [(7,11),(5,3),(2,13),(64,9),(1,4),(3,1),(1,1),(3,0)]
    before = jax.config.jax_enable_x64
    seen, records = set(), []
    try:
        for x64 in (False, True):
            jax.config.update("jax_enable_x64", x64)
            for dtype in ([np.float16, np.float32, np.float64] if x64 else [np.float16,np.float32]):
                for d,n in shapes:
                    args = [jax.ShapeDtypeStruct(s,dtype) for s in [(d,), (d,n)]]
                    graph = jax.make_jaxpr(fn)(*args)
                    text, ops = render(graph,d,n,dtype,smooth)
                    seen.add(text)
                    records.append(dict(d=d,n=n,dtype=np.dtype(dtype).name,x64=x64,ops=ops))
        require(len(seen) == 1, "generated model depends on shape or precision mode")
        text, = seen
        (dest/"kernel.lean").write_text(text)
        (dest/"jax.json").write_text(json.dumps(dict(jax=jax.__version__,
            sha256=hashlib.sha256(text.encode()).hexdigest(),traces=records),
            sort_keys=True, separators=(",",":")) + "\n")
        # Distinguish the R --> JAX call at double precision from the public
        # path, which also rounds its inputs and changes dtype.
        rng = np.random.default_rng(148)
        worst = 0.0
        for d,n in [(3,5),(1,4),(3,1),(1,1),(5,5)]:
            inputs = [("x",rng.normal(size=d)),("y",rng.normal(size=(d,n)))]
            err = check(fn,text,"colDists",inputs)
            require(err is not None and err < 1e-12, f"kernel mismatch {err}")
            worst = max(worst,err)
        typed, numerical, alive = mutants(fn,text,"colDists",inputs)
        require(not alive and typed+numerical > 0, f"surviving mutations: {alive}")
        print(f"JAX: {len(records)} traces, worst relative error {worst:.3g}, "
              f"{typed} rejected and {numerical} numerically detected mutations",flush=True)
    finally:
        jax.config.update("jax_enable_x64", before)
