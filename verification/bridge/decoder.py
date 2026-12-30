"""Cross-check the exact Lean decoder against Python's IEEE binary16 reader."""
import json
import math
from pathlib import Path
import struct
import subprocess
import sys

out = subprocess.run(["lake", "env", "lean", "--run", "bridge/Decode.lean"],
                     text=True, capture_output=True, check=True)
lines = out.stdout.splitlines()
if len(lines) != 65536:
    raise ValueError(f"expected 65536 words, saw {len(lines)}")
for w, lean in enumerate(lines):
    value, = struct.unpack(">e", w.to_bytes(2, "big"))
    expected = "%d/%d" % value.as_integer_ratio() if math.isfinite(value) else "-"
    if lean != expected:
        raise ValueError(f"word 0x{w:04x} differs: {lean} vs {expected}")
print("All 65536 binary16 words agree with the IEEE reader")

# The original platform is recorded. Permit a CPU replay on a different
# architecture only when the actual observations and settings agree.
live = json.loads(Path(sys.argv[1]).read_text())
saved = json.loads(Path("evidence/binary16.json").read_text())
for key in ("platform", "device"):
    if live.pop(key) != saved.pop(key):
        print(f"Replaying on different {key}, checking identical observation bits")
if live != saved:
    raise ValueError("recorded CPU JIT outputs or configuration changed")
print("Recorded binary16 inputs, outputs and JAX configuration reproduced")
