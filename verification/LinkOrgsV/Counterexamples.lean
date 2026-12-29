module
public import LinkOrgsV.Chunks
public import LinkOrgsV.Calibration
public import LinkOrgsV.Transfer

@[expose] public section
namespace LinkOrgsV.Counterexamples
open Spec Model

/-- F2. Identical bigram sets, no common trigram, no returned hit. -/
theorem filter_incomplete_q2 :
    let a := "aba".toList
    let b := "bab".toList
    jaccard (gramSet 2 a) (gramSet 2 b) = 0 ∧
    accept (legacyCandidate a b) (0:ℚ) (some 0) = none := by decide +kernel

/-- F8. Reversing a single pair can change the five-percent candidate rule. -/
theorem asymmetric_filter :
    let a := "ica zz".toList
    let b := "international business machines corporation of america".toList
    legacyCandidate a b = true ∧ legacyCandidate b a = false := by decide +kernel

/-- F11. The cap can discard the only shared window. -/
theorem window_cap :
    let s := List.replicate 100 'a' ++ "xyz".toList
    "xyz".toList ∉ legacyGrams s ∧ "xyz".toList ∈ gramSet 3 s := by decide +kernel

/-- F12. Executing just two of the original four chunks loses 30 rows. -/
theorem cap_after_partition :
    (chunks (fun i => 15*i) 2).flatten.length = 30 := by decide +kernel

/-- F14–F15. The historical machine-integer bound and chunk limit. -/
theorem product_overflows : intProduct 50000 50000 = none := by decide +kernel

theorem too_many_workers (b : ℕ → ℕ) (he : b 62 = 55) :
    ¬ (∀ i < 62, b i < b (i+1)) := excess_workers b 55 62 he (by decide)

/-- F1. Key projection collapses the two distinct years of a panel. -/
theorem panel_projection :
    let rows : List (String × ℕ) := [("apple",2001),("apple",2002),("oracle",2001)]
    rows.length = 3 ∧ (rows.map Prod.fst).toFinset.card = 2 := by decide +kernel

/-- F3. Using the observed candidate count as input sends the rank to 332
instead of 800. The program accepts the entire tie at that rank. -/
theorem filtered_rank_balanced :
    let p := Baseline.probability 2 400 400
    ⌊(66368:ℝ) * p⌋₊ + 1 = 332 ∧ ⌊(159999:ℝ) * p⌋₊ + 1 = 800 := by
  dsimp only
  rw [implied_quantile _ _ _ (by norm_num) (by norm_num) (by norm_num), Spec.probability,
    show (400:ℝ) * 400 = 400^2 by norm_num, Real.sqrt_sq (by norm_num)]
  constructor <;> norm_num <;> rw [Nat.floor_eq_iff (by norm_num)] <;> norm_num

/-- F3–F4. The 100 by 900 example has 36,531 candidates before repair. -/
theorem filtered_rank_unequal :
    let p := Baseline.probability 2 100 900
    ⌊(36530:ℝ) * p⌋₊ + 1 = 244 ∧ ⌊(89999:ℝ) * p⌋₊ + 1 = 600 := by
  dsimp only
  rw [implied_quantile _ _ _ (by norm_num) (by norm_num) (by norm_num), Spec.probability,
    show (100:ℝ) * 900 = 300^2 by norm_num, Real.sqrt_sq (by norm_num)]
  constructor <;> norm_num <;> rw [Nat.floor_eq_iff (by norm_num)] <;> norm_num

/-- T2. An explicit witness with positive inputs for the extracted formula. -/
theorem unequal_target :
    Baseline.probability 2 100 900 * (100 * 900) = 600 := by
  rw [implied_quantile _ _ _ (by norm_num) (by norm_num) (by norm_num), probability,
    show (100:ℝ) * 900 = 300^2 by norm_num, Real.sqrt_sq (by norm_num)]
  norm_num

/-- T1. Positive dimension, attained upper bound for identical vectors. -/
theorem identical_vectors :
    Baseline.colDists (d:=2) (n:=1) (fun _ => 0) (fun _ _ => 0) 0 = 1/100 := by
  rw [colDists_eq_spec]
  simp only [smoothed, squared, sub_self, ne_eq, OfNat.ofNat_ne_zero,
    not_false_eq_true, zero_pow, Finset.sum_const_zero, zero_div, add_zero]
  rw [show (1:ℝ)/10000 = (1/100)^2 by norm_num, Real.sqrt_sq (by norm_num)]

/-- A nonempty model universe with overlapping predictions and truth. -/
theorem valid_counts :
    Spec.counts (α:=ℕ) {1,2,3,4} {1,2} {2,3} = (1,1,1,1) := by decide +kernel

end LinkOrgsV.Counterexamples
