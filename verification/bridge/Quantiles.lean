import LinkOrgsV.Calibration

open LinkOrgsV

/-- Each line supplies the probability and a nonempty sorted sample in integers. -/
def main (args : List String) : IO Unit := do
  let cases ← IO.FS.lines args[0]!
  for line in cases do
    let [a,b,s] := line.splitOn "\t" | throw (IO.userError "bad quantile input")
    let sample := (s.splitOn ",").toArray.map String.toNat!
    let q := type7Rat (fun i => sample[i]!) (sample.size - 1) ((a.toNat!:Rat) / b.toNat!)
    let accepted := sample.filter fun (x : Nat) => (x:Rat) ≤ q
    IO.println s!"{q.num}\t{q.den}\t{accepted.size}"
