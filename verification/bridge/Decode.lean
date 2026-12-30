import LinkOrgsV.Binary16

/-- Run the decoder used by the observation theorems on every 16-bit word. -/
def main : IO Unit := do
  for w in [:65536] do
    match LinkOrgsV.Binary16.decode w with
    | none => IO.println "-"
    | some q => IO.println s!"{q.num}/{q.den}"
