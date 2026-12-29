module
public import LinkOrgsV.Corrected
public import LinkOrgsV.Model
public import LinkOrgsV.Spec

/-!
TRUSTED manual control-flow and collection models for the author-approved
ef232a639cc1755827dbf9b1daf633a618b0637b. Each source reference below is
relative to LinkOrgs/R/LinkOrgs_. The file-to-SHA-256 mapping is checked
against evidence/fixes.sha256. Extracted arithmetic is in Corrected.lean.
-/
@[expose] public section
namespace LinkOrgsV.Patched

/-- CalibrateDistThres.R 60–81. One finite score for every sampled pair.
The input lists here contain positions and can retain identical values. -/
def sampleScores {ι κ α : Type} (xs : List ι) (ys : List κ)
    (dist : ι → κ → Option α) : List α :=
  xs.flatMap fun i => ys.filterMap (dist i)

/-- CalibrateDistThres.R 83–98. Nonempty finite sample, already sorted.
The independent R type-7 convention is trusted and tested separately. -/
noncomputable def calibrated (v : ℕ → ℝ) (n : ℕ) (A nx ny : ℝ) : ℝ :=
  Corrected.threshold (Spec.type7 v n (Corrected.capped A nx ny))

/-- AssessMatches.R 69–88. The elements of the input lists are key pairs.
The Cartesian universe is represented by U for reuse in small executions. -/
def validKeys {α : Type} [DecidableEq α] (U : Finset α) (p t : List α) : Bool :=
  (p ++ t).all (fun a => decide (a ∈ U))

/-- AssessMatches.R 81–95. Unique two-column keys, inner join, two row
count differences, extracted subtraction and distinct prediction count. -/
def counts {α : Type} [DecidableEq α] (total : ℕ) (p t : List α) :
    ℕ × ℕ × ℕ × ℕ × ℕ :=
  let pred := p.toFinset
  let truth := t.toFinset
  let both := (pred ∩ truth).card
  let fp := pred.card - both
  let fn := truth.card - both
  (both,fp,fn,Corrected.negatives total both fp fn,pred.card)

/-- PFuzzyDiscreteInternal.R 84–87, 106–108. The caller supplies a positive
upper bound and the check-mode flag. Empty tables return before scheduling. -/
def workers (n requested : ℕ) (capped : Bool) : ℕ :=
  let available := if capped then min requested 2 else requested
  if n ≤ 50 then 1 else min available ((n+15)/16)

/-- PFuzzyDiscreteInternal.R 109–112. The first n mod k workers each have
one extra row. This is the prefix sum of those block sizes. -/
def boundary (n k i : ℕ) : ℕ := i * (n / k) + min i (n % k)

/-- PFuzzyDiscreteInternal.R 112–119. Each worker gets a consecutive,
one-based interval. parLapply returns the results in input order. -/
def blocks (n requested : ℕ) (capped : Bool) : List (List ℕ) :=
  let k := workers n requested capped
  Model.chunks (boundary n k) k

/-- BuildHelpers.R 192–199. Windows in one candidate, with repeats and
one-based starts converted to zero-based offsets. -/
def windows (q : ℕ) (s : List Char) : List (List Char) :=
  (List.range (s.length + 1 - q)).map fun offset => (s.drop offset).take q

/-- PFuzzyDiscreteInternal.R 135–142, 151–159. Per-row count in tabulate.
The left vocabulary is distinct. Each matching occurrence on the right
contributes one posting, including repeated windows. -/
def postings (q : ℕ) (x y : List Char) : List (List Char) :=
  (windows q y).filter fun g => (windows q x).contains g

/-- PFuzzyDiscreteInternal.R 97–104, 148–160. Candidate predicate for
Jaccard. Other metrics use all pairs. -/
def candidate (q : ℕ) (t : ℚ) (x y : List Char) : Bool :=
  if 1 ≤ t ∨ x.length < q ∨ y.length < q then true
  else
    let required := if t ≤ 1/2 then ((windows q x).toFinset.card + 1)/2 else 1
    decide (required ≤ (postings q x y).length)

/-- BuildHelpers.R 266–271. Explicit short-query case. For the other
queries the external stringdist implementation is modeled by its set rule. -/
def distance (q : ℕ) (x y : List Char) : ℚ :=
  if x.length < q then (if y.length < q then 0 else 1)
  else Spec.jaccard (windows q x).toFinset (windows q y).toFinset

/-- PFuzzyDiscreteInternal.R 145–165. NA is absent, even at a loose cutoff.
The inclusive acceptance helper has identical semantics to Model.accept. -/
def matchNames (q : ℕ) (t : ℚ) (x y : Option (List Char)) : Option ℚ := do
  let a ← x
  let b ← y
  Model.accept (candidate q t a b) t (some (distance q a b))

/-- PFuzzyDiscreteInternal.R 89–95, 120–124. Reorder the smaller table first
and restore the original row numbers. -/
def oriented {α β : Type} (eval : α → α → Option β)
    (swap : Bool) (i j : ℕ) (x y : α) : Option ((ℕ × ℕ) × β) :=
  let (a,b) := if swap then (y,x) else (x,y)
  let (u,v) := if swap then (j,i) else (i,j)
  (eval a b).map (fun d => (Model.restore swap u v,d))

/-- LinkOrgs.R 564–567, 578–579. Interpret ordering by increasing score
and retaining the first row as selecting the least score. Ties are immaterial
to the numerical output. Group keys and nonfinite values are outside this list. -/
def closest {α : Type} [LinearOrder α] (scores : List α) : Option α :=
  scores.foldr (fun s acc => Corrected.choose (some s) acc) none

/-- LinkOrgs.R 557–577. Inner join on community membership after taking
the closest admitted alias on each side. A missing leg omits the path. -/
def routes {γ α : Type} [LinearOrder α] (score : α → α → α)
    (communities : List γ) (left right : γ → List α) : List α :=
  communities.filterMap fun c => do
    let x ← closest (left c)
    let y ← closest (right c)
    return score x y

/-- LinkOrgs.R 550–551, 577–584. Full join of direct matches and the best
network path by row indices. A missing pair is represented by none. -/
def combine {γ α : Type} [LinearOrder α] (score : α → α → α) (direct : Option α)
    (communities : List γ) (left right : γ → List α) : Option α :=
  Corrected.choose direct (closest (routes score communities left right))

/-- BuildHelpers.R 273–279. Whitespace normalization after removing
punctuation. The initial flag describes the immediately preceding output. -/
def spaces (white : Char → Bool) (prev : Bool) : List Char → List Char
  | [] => []
  | c :: cs =>
    if white c then
      if prev then spaces white true cs else ' ' :: spaces white true cs
    else c :: spaces white false cs

/-- BuildHelpers.R 273–279 and LinkOrgs.R 515–523. Default switches.
Case mapping and Unicode character classifications are inputs. -/
def preprocess (lower : Char → Char) (punct white : Char → Bool) (s : List Char) :
    List Char :=
  spaces white false ((s.map lower).filter fun c => !punct c)

/-- LinkOrgs.R 509–511, 549–551, 579–581. Two sequences of integer
row pairs from the raw and directory matchers. -/
def hits (xs ys : List ℕ) (keep : ℕ × ℕ → Bool) : List (ℕ × ℕ) :=
  xs.flatMap fun i => (ys.filter fun j => keep (i,j)).map (Prod.mk i)

/-- LinkOrgs.R 578–604, BuildHelpers.R 283–303. The full join has one row
per pair. Model its key support independently of output sort order. -/
def joined (xs ys : List ℕ) (direct network : ℕ × ℕ → Bool) : List (ℕ × ℕ) :=
  (hits xs ys direct ++ hits xs ys network).dedup

/-- BuildHelpers.R 283–303. Restore each source observation by integer
position. Keep the indices in the model for checking multiplicity. -/
def bindRows {α β : Type} (x : ℕ → α) (y : ℕ → β) (pairs : List (ℕ × ℕ)) :
    List ((ℕ × ℕ) × (α × β)) :=
  pairs.map (fun ij => (ij, x ij.1, y ij.2))

/-- LinkOrgs.R 525–534. In the string path each key is a valid processed
alias. Keep the first occurrence of each alias–community pair. In the ML
path the key denotes the original embedding row, so all valid rows enter. -/
def directory {κ γ : Type} [DecidableEq κ] [DecidableEq γ]
    (useVectors : Bool) (rows : List (κ × γ)) : List (κ × γ) :=
  if useVectors then rows else rows.reverse.dedup.reverse

/-- LinkOrgs.R 557–572. `score` represents the admitted similarity
search for a fixed input row. Group before selecting the least distance. -/
def groupScores {κ γ α : Type} [DecidableEq γ] (rows : List (κ × γ))
    (score : κ → Option α) (community : γ) : List α :=
  rows.filterMap fun edge => if edge.2 = community then score edge.1 else none

/-- LinkOrgs.R 525–534, 557–581. Start at the list of valid links, before
removing duplicate spellings. The community enumeration can have repeats. -/
def directoryMatch {κ γ α : Type} [DecidableEq κ] [DecidableEq γ] [LinearOrder α]
    (path : α → α → α) (useVectors : Bool) (rows : List (κ × γ))
    (direct : Option α) (left right : κ → Option α) : Option α :=
  let kept := directory useVectors rows
  combine path direct (kept.map Prod.snd) (groupScores kept left) (groupScores kept right)

end LinkOrgsV.Patched
