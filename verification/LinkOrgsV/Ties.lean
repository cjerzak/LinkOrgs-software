module
public import LinkOrgsV.Threshold

/-!
D2. Relate the inclusive cutoff to individual original pairs and their
multiplicity. Scores can be absent or tied. Non-finite scores are excluded
from the sample. As in CalibrateDistThres.R 83–98 (ef232a6), the nonempty
finite sample is sorted, and the threshold is floored at 10⁻⁶.
-/
@[expose] public section
namespace LinkOrgsV.Patched

variable {ι κ α : Type}

/-- An equivalent cutoff for decisions on the sampled scores. The numerical
value can differ from the interpolated type-7 threshold between two ranks. -/
noncomputable def rankCutoff (v : ℕ → ℝ) (n : ℕ) (A nx ny : ℝ) : ℝ :=
  max (1/1000000) (v ⌊(n:ℝ) * Corrected.capped A nx ny⌋₊)

private theorem rank_iff {scores : List ℝ} (v : ℕ → ℝ) (n : ℕ) (A nx ny : ℝ)
    (sorted : scores.Perm ((List.range (n+1)).map v))
    (hv : MonotoneOn v (Set.Iic n)) (h0 : 0 ≤ v 0) {z : ℝ} (hz : z ∈ scores) :
    z ≤ calibrated v n A nx ny ↔ z ≤ rankCutoff v n A nx ny := by
  obtain ⟨k,hk,rfl⟩ := List.mem_map.mp (sorted.mem_iff.mp hz)
  have hk' : k ∈ Finset.range (n+1) := Finset.mem_range.mpr (List.mem_range.mp hk)
  have eq := Finset.ext_iff.mp (calibrated_hits v n A nx ny hv h0) k
  simpa only [rankCutoff, le_max_iff, Finset.mem_filter, hk', true_and] using eq

/-- T2 with repetitions, missing distances and the floor. For any original
pair, qualification at the actual threshold is equivalent to qualification
at the selected order statistic or the floor. The finite sample must be
nonempty. Below the sampling cap it includes all finite original scores. -/
theorem sample_hit {xs drawnX : List ι} {ys drawnY : List κ}
    (d : ι → κ → Option ℝ) (hx : xs.length ≤ 1000) (hy : ys.length ≤ 1000)
    (px : drawnX.Perm xs) (py : drawnY.Perm ys)
    (v : ℕ → ℝ) (n : ℕ) (A : ℝ)
    (sorted : (sampleScores (drawnX.take 1000) (drawnY.take 1000) d).Perm
      ((List.range (n+1)).map v))
    (hv : MonotoneOn v (Set.Iic n)) (h0 : 0 ≤ v 0)
    (i : ι) (hi : i ∈ xs) (j : κ) (hj : j ∈ ys) :
    Spec.qualifies (calibrated v n A xs.length ys.length) (d i j) ↔
    Spec.qualifies (rankCutoff v n A xs.length ys.length) (d i j) := by
  have full := (full_sample d hx hy px py).symm.trans sorted
  apply exists_congr
  intro z
  apply and_congr_right
  intro eq
  exact rank_iff _ _ _ _ _ full hv h0
    (List.mem_filterMap.mpr ⟨(i,j),List.mem_product.mpr ⟨hi,hj⟩,eq⟩)

/-- Counting an accepted pair once is equivalent to counting each occurrence
of its admitted score, independently of all other pairs with the same score. -/
private theorem count_scores (rows : List α) (d : α → Option ℝ) (p : ℝ → Bool) :
    rows.countP (fun ij => (d ij).any p) = (rows.filterMap d).countP p := by
  induction rows with
  | nil => rfl
  | cons a rows ih => cases eq : d a <;> simp [List.countP_cons,eq,ih]

private theorem count_le (scores : List ℝ) (t : ℝ) :
    scores.countP (fun z => decide (z ≤ t)) =
    scores.countP (fun z => decide (z < t)) + scores.countP (fun z => decide (z = t)) := by
  induction scores with
  | nil => rfl
  | cons a scores ih =>
    rcases lt_trichotomy a t with h|rfl|h
    · simp [h,h.le,h.ne,ih,Nat.add_right_comm]
    · simp [ih,add_assoc]
    · simp [h.not_ge,h.not_gt,h.ne',ih]

/-- The number of admitted row pairs is the number strictly below the
effective rank cutoff plus the entire tie at that value. This counts the
original product, even when sampling permutes the rows or removes NA. -/
theorem sample_tie_count {xs drawnX : List ι} {ys drawnY : List κ}
    (d : ι → κ → Option ℝ) (hx : xs.length ≤ 1000) (hy : ys.length ≤ 1000)
    (px : drawnX.Perm xs) (py : drawnY.Perm ys)
    (v : ℕ → ℝ) (n : ℕ) (A : ℝ)
    (sorted : (sampleScores (drawnX.take 1000) (drawnY.take 1000) d).Perm
      ((List.range (n+1)).map v))
    (hv : MonotoneOn v (Set.Iic n)) (h0 : 0 ≤ v 0) :
    let values := sampleScores xs ys d
    let t := calibrated v n A xs.length ys.length
    let k := rankCutoff v n A xs.length ys.length
    (xs.product ys).countP (fun ij => (d ij.1 ij.2).any (fun s => decide (s ≤ t))) =
      values.countP (fun s => decide (s < k)) + values.countP (fun s => decide (s = k)) := by
  have full := (full_sample d hx hy px py).symm.trans sorted
  dsimp only
  rw [count_scores _ (fun ij : ι × κ => d ij.1 ij.2),sample_product,← count_le]
  apply List.countP_congr
  intro s hs
  simpa only [decide_eq_true_eq] using
    (rank_iff _ _ A xs.length ys.length full hv h0 hs)

private theorem four (v : ℕ → ℝ) :
    calibrated v 3 1 2 2 = max (1/1000000) |1/2 * v 1 + 1/2 * v 2| := by
  have half : Corrected.capped 1 2 2 = 1/2 := by
    rw [Corrected.capped, Corrected.implied_quantile _ _ _ (by norm_num) (by norm_num)
        (by norm_num), Spec.probability,show (2:ℝ)*2 = 2^2 by norm_num,
        Real.sqrt_sq (by norm_num)]
    norm_num [min_def]
  have k : ⌊(3:ℝ) * (1/2)⌋₊ = 1 := by rw [Nat.floor_eq_iff (by norm_num)]; norm_num
  unfold calibrated Corrected.threshold Spec.type7
  rw [half]
  norm_cast
  simp only [k]
  norm_num

/-- A repeated distance at rank two adds a third hit to a target of two. -/
theorem tie_example :
    let v := fun i : ℕ => if i = 0 then (0:ℝ) else if i < 3 then 1/4 else 1/2
    let t := calibrated v 3 1 2 2
    ([0,1/4,1/4,1/2] : List ℝ).countP (fun s => decide (s ≤ t)) = 3 := by
  dsimp only
  rw [four]
  norm_num [List.countP_cons,max_def]

/-- Even distinct distances can produce four hits for a target of two
when they all lie below 10⁻⁶. -/
theorem floor_example :
    let v := fun i : ℕ => (i:ℝ) / 10000000
    let t := calibrated v 3 1 2 2
    ([v 0,v 1,v 2,v 3] : List ℝ).countP (fun s => decide (s ≤ t)) = 4 := by
  dsimp only
  rw [four]
  norm_num [List.countP_cons,max_def]

end LinkOrgsV.Patched
