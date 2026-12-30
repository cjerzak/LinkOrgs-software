import LinkOrgsV.Calibration

/- Independent, exhaustive computation from the original ASCII names.
The seed and draws come from R. The set distance, type-7 interpolation,
ranks and inclusive decisions are evaluated here in exact arithmetic. -/
open LinkOrgsV

def fraction (x : Rat) : String := s!"{x.num}/{x.den}"

def main (args : List String) : IO Unit := do
  let dir := System.FilePath.mk args[0]!
  let xs := (← IO.FS.lines (dir / "left.txt")).map fun x => Spec.gramSet 2 x.toList
  let ys := (← IO.FS.lines (dir / "right.txt")).map fun y => Spec.gramSet 2 y.toList
  -- Column-major order gives the same position for each pair as an R matrix.
  let scores := ys.flatMap fun y => xs.map fun x => Spec.jaccard x y
  let m := scores.size
  let root := Nat.sqrt m
  unless root > 0 && root^2 == m do
    throw (IO.userError "expected a positive square sample size")
  let p := min 1 ((2 : Rat) / root)
  let k := ⌊((m-1:Nat):Rat)*p⌋₊
  let sorted := scores.qsort (· < ·)
  let cutoff := max (1/1000000) (type7Rat (fun i => sorted[i]!) (m-1) p)
  let below := (scores.filter (· < cutoff)).size
  let hits := (scores.filter (· ≤ cutoff)).size
  unless 0 < below && below ≤ k && k+1 < hits && hits < m do
    throw (IO.userError "these fixtures require a tie spanning both interpolated ranks")
  let summary := [toString xs.size,toString ys.size,fraction p,toString (k+1),
    fraction sorted[below-1]!,fraction sorted[below]!,fraction sorted[k]!,
    fraction sorted[k+1]!,fraction sorted[hits-1]!,fraction sorted[hits]!,
    fraction cutoff,toString below,toString (hits-below),toString hits]
  IO.FS.writeFile (dir / "ranks-exact.tsv") (String.intercalate "\t" summary ++ "\n")
  let lines := scores.toList.map fun d =>
    s!"{d.num}\t{d.den}\t{if d ≤ cutoff then 1 else 0}\n"
  IO.FS.writeFile (dir / "pairs-exact.tsv") (String.join lines)
