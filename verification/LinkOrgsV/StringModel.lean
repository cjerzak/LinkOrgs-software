module
public import LinkOrgsV.PatchedModel

/-!
TRUSTED composition of the string path in LinkOrgs/R/LinkOrgs_LinkOrgs.R
506–604, ef232a639cc1755827dbf9b1daf633a618b0637b (evidence/fixes.sha256).
Inputs are unprocessed names with one-based row positions, raw directory
links and the three thresholds after any calibration. The executable model
retains the row IDs so that the tests can distinguish repeated names.
-/
@[expose] public section
namespace LinkOrgsV.Patched
abbrev RawName := Option (List Char)
abbrev RawDirectory (γ : Type) := List (RawName × Option γ)
abbrev ScoredRow := (ℕ × ℕ) × RawName × RawName × Option ℚ

/-- LinkOrgs.R 145–151 and 537–563. Character operations are supplied.
Direct and directory cutoff parameters can be different on each search. -/
structure StringSearch where
  lower : Char → Char
  punct : Char → Bool
  white : Char → Bool
  q : ℕ
  direct : ℚ
  left : ℚ
  right : ℚ
  weight : ℚ

namespace StringSearch
variable {γ : Type} (p : StringSearch)

/-- LinkOrgs.R 515–522. Default preprocessing preserves absent names. -/
def clean (a : RawName) : RawName := a.map (preprocess p.lower p.punct p.white)

/-- LinkOrgs.R 524–534. Drop missing IDs and missing or blank aliases.
The trimws test is for emptiness only. It does not trim a retained name. -/
def links (rows : RawDirectory γ) : List (List Char × γ) :=
  rows.filterMap fun pair => do
    let key ← p.clean pair.1
    let c ← pair.2
    if key.any (fun ch => !(" \t\r\n".toList.contains ch)) then some (key,c) else none

/-- LinkOrgs.R 537–551. Direct search on the two normalized tables. -/
def raw (a b : RawName) : Option ℚ := matchNames p.q p.direct (p.clean a) (p.clean b)

/-- LinkOrgs.R 552–584. Apply the two directory searches and take the best
score over these paths and a possibly absent direct match. -/
def score [DecidableEq γ] (edges : List (List Char × γ)) (a b : RawName)
    (d : Option ℚ) : Option ℚ :=
  directoryMatch (fun x y => p.weight * max x y) false edges d
    (fun k => matchNames p.q p.left (p.clean a) (some k))
    (fun k => matchNames p.q p.right (p.clean b) (some k))

/-- LinkOrgs.R 549–551, 578–584. Full join by integer positions. -/
def indices [DecidableEq γ] (edges : List (List Char × γ)) (xs ys : List ℕ)
    (x y : ℕ → RawName) : List (ℕ × ℕ) :=
  joined xs ys (fun ij => (p.raw (x ij.1) (y ij.2)).isSome)
    (fun ij => (p.score edges (x ij.1) (y ij.2) none).isSome)

/-- LinkOrgs.R 587–604. Restore both original names and the combined score.
Recomputing the score is a pure model of the lookup by position. -/
def result [DecidableEq γ] (rows : RawDirectory γ) (xs ys : List ℕ)
    (x y : ℕ → RawName) : List ScoredRow :=
  let edges := p.links rows
  let bound := bindRows x y (p.indices edges xs ys x y)
  bound.map fun (ij,a,b) => (ij,a,b,p.score edges a b (p.raw a b))

end StringSearch
end LinkOrgsV.Patched
