import LinkOrgsV.PatchedModel

/- Executable test driver for the same definitions used in the proofs.
The R fixtures use positive row numbers and quarters for Jaccard cutoffs.
Network integer scores are scaled by two to cover the factor 1.5 exactly. -/
open LinkOrgsV

def nums (s : String) : List Nat :=
  if s.isEmpty || s == "-" then [] else (s.splitOn ",").map String.toNat!

def serialize (ns : List Nat) : String :=
  if ns.isEmpty then "-" else String.intercalate "," (ns.map toString)

def name (s : String) : Option (List Char) := if s == "#NA" then none else some s.toList

def matchRow (swap : Bool) (i j : Nat) (x y : String) (q t : Nat) : String := Id.run do
  let a := name x
  let b := name y
  let d := (Patched.distance q <$> a) <*> b
  let result := Patched.oriented (Patched.matchNames q ((t:Rat)/4)) swap i j a b
  let dist := match d with
    | none => "NA\tNA"
    | some s => s!"{s.num}\t{s.den}"
  match result with
  | none => return s!"{i}\t{j}\t{dist}\t0"
  | some ((u,v),s) =>
    if d != some s then panic! "wrong score"
    return s!"{u}\t{v}\t{dist}\t1"

def network (r direct groups : String) : String := Id.run do
  let dir := (nums direct).head?.map (2 * ·)
  let cs := (groups.splitOn ";").map fun g => ((g.splitOn ":").map nums).toArray
  let ans := Patched.combine (fun x y : Nat => r.toNat! * max x y) dir cs (·[0]!) (·[1]!)
  return (ans.map toString).getD "-"

def fromDirectory (r d edges : String) : String := Id.run do
  let dir := (nums d).head?.map (2 * ·)
  let data := (edges.splitOn ";").map fun row => (row.splitOn ":").toArray
  let keys := data.map fun v => (v[0]!.toNat!,v[1]!.toNat!)
  let find := fun i k => ((data.find? (fun v => v[0]!.toNat! == k)).bind
     fun v => (nums v[i]!).head?)
  let ans := Patched.directoryMatch (fun x y : Nat => r.toNat! * max x y)
    false keys dir (find (2:Nat)) (find (3:Nat))
  return (ans.map toString).getD "-"

def clean (raw lower punct white : String) : String := Id.run do
  let xs := (nums raw).map Char.ofNat
  let table := xs.zip ((nums lower).map Char.ofNat)
  let mapChar := fun c => (table.lookup c).getD c
  let drop := fun (c : Char) => (nums punct).contains c.toNat
  let ws := fun (c : Char) => (nums white).contains c.toNat
  return serialize ((Patched.preprocess mapChar drop ws xs).map Char.toNat)

def joined (m n direct routed xs ys : String) : String := Id.run do
  let ix := List.range' 1 m.toNat!
  let iy := List.range' 1 n.toNat!
  let index := fun (pair : Nat × Nat) => pair.1 + m.toNat! * (pair.2-1)
  let pairs := Patched.joined ix iy (fun ij => (nums direct).contains (index ij))
    (fun ij => (nums routed).contains (index ij))
  let rows := Patched.bindRows (fun i => (nums xs)[i-1]!) (fun j => (nums ys)[j-1]!) pairs
  let data := rows.map fun (ij,x,y) => (index ij, x, y)
  let sorted := data.mergeSort (fun a b => a.1 ≤ b.1)
  return serialize (sorted.flatMap fun (k,x,y) => [k,x,y])

def process (s : String) : String :=
  match s.splitOn "\t" with
  | ["M", sw, i, j, a, b, q, t] =>
    matchRow (sw == "1") i.toNat! j.toNat! a b q.toNat! t.toNat!
  | ["C", n, a, b] =>
    let univ := (List.range' 1 n.toNat!).toFinset
    if Patched.validKeys univ (nums a) (nums b) then
      let (tp,fp,fn,tn,size) := Patched.counts n.toNat! (nums a) (nums b)
      serialize [tp,fp,fn,tn,size]
    else "invalid"
  | ["B", n, req, cap] =>
    let blocks := Patched.blocks n.toNat! req.toNat! (cap == "1")
    String.intercalate ";" (blocks.map serialize)
  | ["N", r, d, cs] => network r d cs
  | ["D", r, d, edges] => fromDirectory r d edges
  | ["T", raw, lower, punct, white] => clean raw lower punct white
  | ["J", m, n, d, v, xs, ys] => joined m n d v xs ys
  | ["S", x, y] =>
    serialize (Patched.sampleScores (nums x) (nums y)
      (fun a b => if a == 0 || b == 0 then none else some (a + b)))
  | _ => panic! s!"bad fixture {s}"

def main (args : List String) : IO Unit := do
  for line in ← IO.FS.lines args[0]! do IO.println (process line)
