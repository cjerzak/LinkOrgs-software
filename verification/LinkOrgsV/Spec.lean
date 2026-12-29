module

public import Mathlib.Analysis.SpecialFunctions.Pow.Real
public import Mathlib.Data.Finset.Prod
public import Mathlib.Data.Finset.Card
public import Mathlib.Tactic.Linarith
public import Mathlib.Tactic.Ring
public import Mathlib.Tactic.Positivity
public import Mathlib.Tactic.FieldSimp

/-!
Independent contracts from CLAIM.md. References to the published text follow
the identifiers and line numbers in the supplied verification plan. All
positions in this model start at zero. Tables may contain repeated values.
-/
@[expose] public section
namespace LinkOrgsV.Spec

variable {d : ℕ}

/-- D4, appendix_final.tex 437. The squared norm uses all coordinates. -/
noncomputable def squared (x y : Fin d → ℝ) : ℝ := ∑ i, (x i - y i) ^ 2

/-- Ordinary Euclidean distance, also the pre-D4 fallback's units. -/
noncomputable def euclidean (x y : Fin d → ℝ) : ℝ := Real.sqrt (squared x y)

/-- D4. Dimension must be positive for an interpretation as RMS. -/
noncomputable def embedding (x y : Fin d → ℝ) : ℝ := euclidean x y / Real.sqrt d

/-- T1. Historical JAX variant, with the reported nominal additive term. -/
noncomputable def smoothed (x y : Fin d → ℝ) : ℝ :=
  Real.sqrt (1 / 10000 + squared x y / d)

/-- D2. Pre-cap probability of accepting a direct pair. -/
noncomputable def probability (A nx ny : ℝ) : ℝ := A / Real.sqrt (nx * ny)

/-- T2. Type 7 interpolation for n+1 observations sorted in ascending order.
The final rank is repeated at the endpoint. Indices outside [0,n] are immaterial. -/
noncomputable def type7 (v : ℕ → ℝ) (n : ℕ) (p : ℝ) : ℝ :=
  let z := (n : ℝ) * p
  let k := ⌊z⌋₊
  let f := z - k
  (1 - f) * v k + f * v (min (k+1) n)

/-- T3. Positions in the tuple are TP, FP, FN and TN, respectively.
The universe consists of distinct key pairs (AssessMatchPerformance help). -/
def counts {α : Type} [DecidableEq α] (U P T : Finset α) : ℕ × ℕ × ℕ × ℕ :=
  ((P ∩ T).card, (P \ T).card, (T \ P).card, (U \ (P ∪ T)).card)

/-- T3, final.tex 527 and 533. The count and precision-recall forms. -/
noncomputable def fbeta (b tp fp fn : ℝ) : ℝ :=
  (1 + b^2) * tp / ((1 + b^2)*tp + b^2 * fn + fp)

noncomputable def harmonic (b precision sensitivity : ℝ) : ℝ :=
  (1 + b^2) * precision * sensitivity / (b^2 * precision + sensitivity)

/-- D1, appendix_final.tex 541. All overlapping windows, with duplicates removed. -/
def gramSet (q : ℕ) (s : List Char) : Finset (List Char) :=
  ((List.range (s.length + 1 - q)).map fun i => (s.drop i).take q).toFinset

/-- D1. The distance between two empty sets is zero, matching stringdist. -/
def jaccard {α : Type} [DecidableEq α] (a b : Finset α) : ℚ :=
  if (a ∪ b).card = 0 then 0 else 1 - ((a ∩ b).card : ℚ) / (a ∪ b).card

/-- D1. Absent distances do not qualify. Equality at the boundary counts. -/
def qualifies {α : Type} [LE α] (t : α) (score : Option α) : Prop :=
  ∃ s, score = some s ∧ s ≤ t

/-- D5. Each side can have several alias links to a community. -/
def via {α : Type} [LinearOrder α] [Mul α] (r : α) (xs ys : Finset α)
    (hx : xs.Nonempty) (hy : ys.Nonempty) : α :=
  r * max (xs.min' hx) (ys.min' hy)

/-- D5. Minimum over admitted paths, with no fabricated perfect match. -/
def best {α : Type} [LinearOrder α] (scores : Finset α) : Option α :=
  if h : scores.Nonempty then some (scores.min' h) else none

/-- D3. A member of I or J identifies a row, even when several keys agree.
Exactly one copy of each qualifying pair of row indices is required. -/
def rowPairs {ι κ : Type} (I : Finset ι) (J : Finset κ)
    (qualify : ι × κ → Prop) [DecidablePred qualify] : Finset (ι × κ) :=
  (I ×ˢ J).filter qualify

end LinkOrgsV.Spec
