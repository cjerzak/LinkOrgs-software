module
public import LinkOrgsV.Ties

/-!
Conditional certificates for the two D2 examples. Only four order statistics
are inputs besides sortedness. The exact evaluator in bridge/CalibrationCases.lean
gives these observations from the raw names. Their connection to the run
is checked by bridge/corrected.R and remains trusted.
-/
@[expose] public section
namespace LinkOrgsV.Patched

/-- The threshold, number strictly below, and inclusive matched count.
Indices are zero-based on the sorted sample of length n+1. -/
def calibrationResult (v : ℕ → ℝ) (n : ℕ) (A nx ny z : ℝ) (below hits : ℕ) : Prop :=
  let t := calibrated v n A nx ny
  t = z ∧ ((Finset.range (n+1)).filter fun i => v i < t).card = below ∧
    ((Finset.range (n+1)).filter fun i => v i ≤ t).card = hits

/-- Both interpolation ranks lie inside one tie, bounded on each side
by strict inequalities. The threshold floor leaves that tie unchanged. -/
theorem count_tie (v : ℕ → ℝ) (n : ℕ) (A nx ny z : ℝ) (below hits k : ℕ)
    (hv : MonotoneOn v (Set.Iic n)) (hz : 1/1000000 ≤ z)
    (lo : below ≤ k) (hi : k+1 < hits) (inside : hits ≤ n)
    (rank : ⌊(n:ℝ) * Corrected.capped A nx ny⌋₊ = k)
    (before : v (below-1) < z) (first : v below = z)
    (last : v (hits-1) = z) (after : z < v hits) :
    calibrationResult v n A nx ny z below hits := by
  have mono (i j : ℕ) (le : i ≤ j) (hj : j ≤ n) : v i ≤ v j :=
    hv (le.trans hj) hj le
  have tie (i : ℕ) (hl : below ≤ i) (hr : i < hits) : v i = z :=
    le_antisymm ((mono i (hits-1) (by omega) (by omega)).trans_eq last)
      (first.symm.trans_le (mono below i hl (by omega)))
  have cutoff : calibrated v n A nx ny = z := by
    dsimp only [calibrated,Corrected.threshold,Spec.type7]
    rw [rank,min_eq_left (show k+1 ≤ n by omega),tie k lo (by omega),
        tie (k+1) (by omega) hi]
    have eq (x : ℝ) : (1-x)*z+x*z = z := by ring
    rw [eq,abs_of_nonneg (show 0 ≤ z by linarith),max_eq_right hz]
  have closer : ((Finset.range (n+1)).filter fun i => v i < z) = Finset.range below := by
    ext i
    simp only [Finset.mem_filter,Finset.mem_range]
    constructor
    · rintro ⟨hin,h⟩
      by_contra! hle
      exact (first.symm.trans_le (mono below i hle (by omega))).not_gt h
    · intro h
      exact ⟨by omega,(mono i (below-1) (by omega) (by omega)).trans_lt before⟩
  have kept : ((Finset.range (n+1)).filter fun i => v i ≤ z) = Finset.range hits := by
    ext i
    simp only [Finset.mem_filter,Finset.mem_range]
    constructor
    · rintro ⟨hin,h⟩
      by_contra! hle
      exact (after.trans_le (mono hits i hle (by omega))).not_ge h
    · intro h
      exact ⟨by omega,(mono i (hits-1) (by omega) (by omega)).trans_eq last⟩
  simp only [calibrationResult,cutoff,closer,kept,Finset.card_range,and_self]

/-- Exact 400 × 400 case. The observed tie spans positions 773–839. -/
theorem balanced_count (v : ℕ → ℝ) (hv : MonotoneOn v (Set.Iic 159999))
    (a : v 772 = 7/16) (b : v 773 = 11/25) (c : v 839 = 11/25) (d : v 840 = 4/9) :
    calibrationResult v 159999 2 400 400 (11/25) 773 840 := by
  refine count_tie _ _ _ _ _ _ _ _ 799 hv (by norm_num) (by decide) (by decide)
    (by decide) ?_ ?_ b c (by rw [d]; norm_num)
  · rw [Corrected.capped,Corrected.implied_quantile _ _ _ (by norm_num) (by norm_num)
        (by norm_num),Spec.probability,show (400:ℝ)*400 = 400^2 by norm_num,
        Real.sqrt_sq (by norm_num), min_eq_right (by norm_num), Nat.floor_eq_iff (by positivity)]
    norm_num
  · change v 772 < _
    rw [a]
    norm_num

/-- Exact 100 × 900 case. The observed tie spans positions 590–605. -/
theorem unequal_count (v : ℕ → ℝ) (hv : MonotoneOn v (Set.Iic 89999))
    (a : v 589 = 4/9) (b : v 590 = 13/29) (c : v 605 = 13/29) (d : v 606 = 9/20) :
    calibrationResult v 89999 2 100 900 (13/29) 590 606 := by
  refine count_tie _ _ _ _ _ _ _ _ 599 hv (by norm_num) (by decide) (by decide)
    (by decide) ?_ ?_ b c (by rw [d]; norm_num)
  · rw [Corrected.capped,Corrected.implied_quantile _ _ _ (by norm_num) (by norm_num)
        (by norm_num),Spec.probability,show (100:ℝ)*900 = 300^2 by norm_num,
        Real.sqrt_sq (by norm_num),min_eq_right (by norm_num),Nat.floor_eq_iff (by positivity)]
    norm_num
  · change v 589 < _
    rw [a]
    norm_num

end LinkOrgsV.Patched
