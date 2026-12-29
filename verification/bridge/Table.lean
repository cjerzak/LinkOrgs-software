import LinkOrgsV.StringModel

/- Replay the executable definitions proved in StringLinkage.lean.
Each input is a complete table pair plus raw directory, cutoffs and a
character table supplied by R. There are no precomputed matches or scores. -/
open LinkOrgsV.Patched

def codes (s : String) : List Char :=
  if s == "-" then [] else (s.splitOn ",").map fun n => Char.ofNat n.toNat!

def decodeName (s : String) : RawName :=
  if s == "?" then none else some (codes s)

def encodeName (a : RawName) : String :=
  match a with
  | none => "?"
  | some [] => "-"
  | some s => String.intercalate "," (s.map fun c => toString c.toNat)

def edge (s : String) : RawName × Option Nat :=
  match s.splitOn ":" with
  | [a,c] => (decodeName a,c.toNat?)
  | _ => panic! "malformed link"

def render (id : String) (row : ScoredRow) : String :=
  let ((i,j),a,b,v) := row
  match v with
  | none => panic! "returned pair with no score"
  | some d => s!"{id}\t{i}\t{j}\t{encodeName a}\t{encodeName b}\t{d.num}\t{d.den}"

def process (line : String) : List String :=
  match line.splitOn "\t" with
  | [id,q,t,u,r,before,after,punct,white,x,y,dir] =>
    let table := (codes before).zip (codes after)
    let fold := fun c => (table.lookup c).getD c
    let p : StringSearch := ⟨fold,(codes punct).contains,(codes white).contains,
      q.toNat!, (t.toInt!:Rat)/4, (u.toInt!:Rat)/4, (u.toInt!:Rat)/4, (r.toInt!:Rat)/2⟩
    let xs := (x.splitOn ";").map decodeName
    let ys := (y.splitOn ";").map decodeName
    let rows := (dir.splitOn ";").map edge
    let result := p.result rows (List.range' 1 xs.length) (List.range' 1 ys.length)
      (fun i => xs[i-1]!) (fun j => ys[j-1]!)
    s!"{id}\t{result.length}" :: result.map (render id)
  | _ => panic! "malformed example"

def main (args : List String) : IO Unit := do
  for line in ← IO.FS.lines args[0]! do
    for out in process line do IO.println out
