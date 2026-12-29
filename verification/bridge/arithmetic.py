"""Exercise real-valued exported definitions with the same double shim as c2l."""
from pathlib import Path
import sys
import numpy as np
from difftest import run

text = Path(sys.argv[1]).read_text()

def test(name, fn, args, change):
    part = "def " + name + text.split(f"def {name}",1)[1].split("\n\n",1)[0] + "\n"
    old, new = change
    if old not in part:
        raise ValueError(f"missing mutation in {name}")
    result = run(fn, {"ok":part, "bad":part.replace(old,new,1)}, name, args)
    if result["ok"] is None or result["ok"] >= 1e-12 or result["bad"] is None or result["bad"] <= 1e-5:
        raise ValueError(f"{name} arithmetic check failed: {result}")
    print(f"{name} error {result['ok']:.2g}, mutation detected")

test("probability", lambda a,x,y: a/np.sqrt(x*y),
     [("A",np.float64(2)),("nx",np.float64(100)),("ny",np.float64(900))],
     ("targetLog - productLog", "targetLog + productLog"))
test("pathScore",lambda r,x,y: r*max(x,y),
     [("r",np.float64(1.5)),("x",np.float64(.2)),("y",np.float64(.7))],
     ("max ", "min "))
