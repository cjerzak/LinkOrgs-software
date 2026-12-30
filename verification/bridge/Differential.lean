import LinkOrgsV.Model
import LinkOrgsV.Spec

/- Execute the very definitions used in the proofs. The tab-separated
test protocol treats #NA as missing and uses half-unit thresholds. -/
open LinkOrgsV

def nums (s : String) : List Nat :=
  if s.isEmpty then [] else (s.splitOn ",").map String.toNat!

def showRows (ns : List Nat) : String :=
  String.intercalate "," (ns.map toString)

def matchRow (swap : Bool) (i j : Nat) (names : List String) (q t : Nat) : String := Id.run do
  let a := names[0]!
  let b := names[1]!
  let (u,v) := if swap then (b,a) else (a,b)
  let (ix,iy) := Model.restore swap (if swap then j else i) (if swap then i else j)
  let d := if a == "#NA" || b == "#NA" then none else
      some (Spec.jaccard (Spec.gramSet q a.toList) (Spec.gramSet q b.toList))
  let candidate := Model.legacyCandidate u.toList v.toList
  let got := Model.accept candidate ((t : Rat) / 2) d
  let dist := match d with
    | none => "NA\tNA"
    | some s => s!"{s.num}\t{s.den}"
  return s!"{ix}\t{iy}\t{dist}\t{if got.isSome then 1 else 0}"

def process (s : String) : String :=
  match s.splitOn "\t" with
  | ["M", sw, i, j, a, b, q, t] =>
    matchRow (sw == "1") i.toNat! j.toNat! [a,b] q.toNat! t.toNat!
  | ["C", n, a, b] =>
    let (tp,fp,fn,tn) := Model.counts n.toNat! (nums a) (nums b)
    showRows [tp,fp,fn,tn]
  | ["B", k, breaks] =>
    let cuts := nums breaks
    showRows (Model.chunks (fun i => cuts[i]!) k.toNat!).flatten
  | _ => panic! s!"bad fixture {s}"

def main (args : List String) : IO Unit := do
  let lines ← IO.FS.lines args[0]!
  for line in lines do IO.println (process line)
