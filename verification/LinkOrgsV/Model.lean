module
public import LinkOrgsV.Generated

/-!
TRUSTED hand translations. Baseline 7e33acddbc1ed84f1bcfd7bb54f1592f5a2dca17.
The complete path-to-SHA-256 mapping is in evidence/baseline.sha256.
File references omit the common LinkOrgs/R/LinkOrgs_ prefix.
-/
@[expose] public section
namespace LinkOrgsV.Model

/-- AssessMatches.R 72–89. Key-pair sets after successful deduplication.
Requires injective encodings and valid dimensions at the baseline. -/
def counts {α : Type} [DecidableEq α] (total : ℕ) (pred truth : List α) :
    ℕ × ℕ × ℕ × ℕ :=
  let p := pred.toFinset
  let t := truth.toFinset
  let tp := (p.filter (· ∈ t)).card
  let fp := (p.filter (· ∉ t)).card
  let fn := (t.filter (· ∉ p)).card
  (tp, fp, fn, Baseline.negatives total tp fp fn)

/-- AssessMatches.R 64 and LinkOrgs.R 178. Nonnegative integer product or NA. -/
def intProduct (x y : ℕ) : Option ℕ :=
  if x*y ≤ 2147483647 then some (x*y) else none

/-- PFuzzyDiscreteInternal.R 121–123. The arithmetic progression before rounding. -/
noncomputable def breakAt (n k j : ℕ) : ℝ :=
  1/2 + (j : ℝ) * ((n : ℝ) - 1/2) / k

/-- PFuzzyDiscreteInternal.R 121–123, 182. Concatenate workers' consecutive
right-closed intervals (break i, break (i+1)] using one-based indices. -/
def chunks (b : ℕ → ℕ) : ℕ → List (List ℕ)
  | 0 => []
  | i+1 => chunks b i ++ [List.range' (b i + 1) (b (i+1) - b i)]

/-- BuildHelpers.R 190–205. Short nonempty names have a truncated first
window, and the starting positions are capped at 100. -/
def legacyGrams (s : List Char) : List (List Char) :=
  if s.isEmpty then []
  else (List.range (min 100 (max 1 (s.length - 2)))).map fun i => (s.drop i).take 3

/-- PFuzzyDiscreteInternal.R 135–139. Repeated trigrams count on the y side. -/
def legacyCandidate (x y : List Char) : Bool :=
  let a := legacyGrams x
  let hits := ((legacyGrams y).filter fun g => a.contains g).length
  decide (0 < hits ∧ a.length ≤ 20 * hits)

/-- PFuzzyDiscreteInternal.R 140–148. Undefined distances are omitted. -/
def accept {α : Type} [LinearOrder α] (candidate : Bool) (limit : α)
    (value : Option α) : Option α :=
  if candidate then value.filter (fun d => decide (d ≤ limit)) else none

/-- PFuzzyDiscreteInternal.R 86–94, 190–195. Restore original row positions. -/
def restore (swapped : Bool) (i j : ℕ) : ℕ × ℕ := if swapped then (j,i) else (i,j)

/-- LinkOrgs.R 720–741. The extracted path score is applied only to
network rows with evidence. A direct row contributes just its direct score. -/
inductive Evidence (α : Type) where
  | direct (d : α)
  | community (x y : α)

noncomputable def score (r : ℝ) : Evidence ℝ → ℝ
  | .direct d => d
  | .community x y => Baseline.pathScore r x y

end LinkOrgsV.Model
