module
public import LinkOrgsV.Equiv

@[expose] public section
namespace LinkOrgsV
open Spec

/-- T2. Executable rational form of the type-7 interpolation in Spec.lean.
Used to test the quantile convention on actual, sorted sample distances. -/
def type7Rat (v : ℕ → ℚ) (n : ℕ) (p : ℚ) : ℚ :=
  let z := (n:ℚ)*p
  let k := ⌊z⌋₊
  v k + (z-k) * (v (min (k+1) n) - v k)

/-- The evaluator computes the real specification on rational inputs. -/
theorem type7_rat_agrees (v : ℕ → ℚ) (n : ℕ) (p : ℚ) (hp : 0 ≤ p) :
    (type7Rat v n p : ℝ) = type7 (fun i => (v i:ℝ)) n p := by
  have h : ⌊(n:ℝ) * p⌋₊ = ⌊(n:ℚ) * p⌋₊ := by
    rw [Nat.floor_eq_iff (by positivity)]
    constructor
    · exact_mod_cast Nat.floor_le (show 0 ≤ (n:ℚ) * p by positivity)
    · exact_mod_cast Nat.lt_floor_add_one ((n:ℚ) * p)
  unfold type7Rat type7
  dsimp only
  rw [h]
  push_cast
  ring

/-- T2. Type 7 never reaches a strictly higher next value before the next
integer rank. Hence inclusive matching admits the whole tie at the floor rank.
This form also applies to the repeated Jaccard distances in the experiments. -/
theorem accepted_with_ties (v : ℕ → ℝ) (n : ℕ) (p : ℝ) (hp : 0 ≤ p) (hu : p ≤ 1)
    (hv : MonotoneOn v (Set.Iic n)) :
    ((Finset.range (n+1)).filter fun i => v i ≤ type7 v n p) =
      ((Finset.range (n+1)).filter fun i => v i ≤ v ⌊(n:ℝ)*p⌋₊) := by
  let z := (n : ℝ)*p
  let k := ⌊z⌋₊
  have hz : 0 ≤ z := by unfold z; positivity
  have hz' : z ≤ (n:ℝ) := mul_le_of_le_one_right (by positivity) hu
  have hk : (k:ℝ) ≤ z := Nat.floor_le hz
  have hk' : z < (k:ℝ) + 1 := Nat.lt_floor_add_one z
  have hkn : k ≤ n := by exact_mod_cast hk.trans hz'
  have hmin : k ≤ min (k+1) n := le_min (by omega) hkn
  have h₁ := hv (show k ∈ Set.Iic n from hkn)
    (show min (k+1) n ∈ Set.Iic n from min_le_right (k+1) n) hmin
  have hlow : v k ≤ type7 v n p := by
    change _ ≤ (1 - (z - k)) * v k + (z - k) * v (min (k+1) n)
    nlinarith [mul_nonneg (sub_nonneg.mpr hk) (sub_nonneg.mpr h₁)]
  ext i
  simp only [Finset.mem_filter, Finset.mem_range, Nat.lt_succ_iff]
  refine and_congr_right fun hi => ⟨?_, fun h => h.trans hlow⟩
  intro h
  by_contra! above
  have hki : k < i := by
    by_contra! le
    exact above.not_ge (hv hi hkn le)
  have h₂ := hv (show min (k+1) n ∈ Set.Iic n from min_le_right (k+1) n)
    (show i ∈ Set.Iic n from hi) (min_le_of_left_le hki)
  have h₃ := mul_pos (show 0 < 1 - (z - k) by linarith) (show 0 < v i - v k from sub_pos.mpr above)
  have h₄ := mul_nonneg (sub_nonneg.mpr hk) (sub_nonneg.mpr h₂)
  change v i ≤ (1 - (z - k)) * v k + (z - k) * v (min (k+1) n) at h
  linarith only [h,h₃,h₄]

/-- T2. With distinct sorted distances the floor rank itself is the last hit. -/
theorem accepted_count (v : ℕ → ℝ) (n : ℕ) (p : ℝ) (hp : 0 ≤ p) (hu : p ≤ 1)
    (hv : StrictMonoOn v (Set.Iic n)) :
    ((Finset.range (n+1)).filter fun i => v i ≤ type7 v n p).card = ⌊(n:ℝ)*p⌋₊ + 1 := by
  rw [accepted_with_ties v n p hp hu hv.monotoneOn]
  let k := ⌊(n:ℝ)*p⌋₊
  have hkn : k ≤ n := by
    have h := (Nat.floor_le (show 0 ≤ (n:ℝ)*p by positivity)).trans
      (mul_le_of_le_one_right (by positivity) hu)
    exact_mod_cast h
  have hset : ((Finset.range (n+1)).filter fun i => v i ≤ v k) = Finset.range (k+1) := by
    ext i
    simp only [Finset.mem_filter, Finset.mem_range, Nat.lt_succ_iff]
    constructor
    · rintro ⟨hi, le⟩
      by_contra! h
      exact le.not_gt (hv hkn hi h)
    · intro hi
      exact ⟨hi.trans hkn, hv.monotoneOn (show i ∈ Set.Iic n from hi.trans hkn) hkn hi⟩
  rw [hset, Finset.card_range]

/-- T2. With ties the raw quantile can add hits to the rank formula but
cannot subtract any. The same lower bound holds after any threshold increase. -/
theorem accepted_lower_bound (v : ℕ → ℝ) (n : ℕ) (p t : ℝ)
    (hp : 0 ≤ p) (hu : p ≤ 1) (hv : MonotoneOn v (Set.Iic n))
    (ht : type7 v n p ≤ t) :
    ⌊(n:ℝ)*p⌋₊ + 1 ≤ ((Finset.range (n+1)).filter fun i => v i ≤ t).card := by
  let k := ⌊(n:ℝ)*p⌋₊
  have hkn : k ≤ n := by
    have h := (Nat.floor_le (show 0 ≤ (n:ℝ)*p by positivity)).trans
      (mul_le_of_le_one_right (by positivity) hu)
    exact_mod_cast h
  rw [← Finset.card_range (k+1)]
  apply Finset.card_le_card
  intro i hi
  have hik : i ≤ k := Nat.le_of_lt_succ (Finset.mem_range.mp hi)
  have hin := hik.trans hkn
  have mem : i ∈ ((Finset.range (n+1)).filter fun i => v i ≤ type7 v n p) := by
    rw [accepted_with_ties v n p hp hu hv]
    exact Finset.mem_filter.mpr ⟨Finset.mem_range.mpr (by omega), hv hin hkn hik⟩
  obtain ⟨h₁,h₂⟩ := Finset.mem_filter.mp mem
  exact Finset.mem_filter.mpr ⟨h₁,h₂.trans ht⟩

/-- The capped endpoint accepts the entire sample, ties included. -/
theorem accepted_at_one (v : ℕ → ℝ) (n : ℕ) (t : ℝ)
    (hv : MonotoneOn v (Set.Iic n)) (ht : type7 v n 1 ≤ t) :
    ((Finset.range (n+1)).filter fun i => v i ≤ t).card = n+1 := by
  apply le_antisymm
  · exact (Finset.card_filter_le _ _).trans_eq (Finset.card_range _)
  · simpa using accepted_lower_bound v n 1 t (by norm_num) le_rfl hv ht

/-- The count differs from M*p by at most one, with M=n+1. -/
theorem count_error (n : ℕ) (p : ℝ) (hp : 0 ≤ p) (hu : p ≤ 1) :
    |(⌊(n:ℝ)*p⌋₊ : ℝ) + 1 - ((n:ℝ)+1)*p| ≤ 1 := by
  have h := Nat.floor_le (show 0 ≤ (n:ℝ)*p by positivity)
  have h' := Nat.lt_floor_add_one ((n:ℝ)*p)
  apply abs_le.mpr
  constructor <;> linarith

/-- T2. With M candidates, the unclipped target M*p scales by their share.
At M=nx*ny the share is one. This concerns the candidate quantile alone. -/
theorem filtered_target (A nx ny M : ℝ) (hA : 0 < A) (hx : 0 < nx) (hy : 0 < ny) :
    M * Baseline.probability A nx ny = M / (nx*ny) * (A * Real.sqrt (nx*ny)) := by
  rw [implied_quantile _ _ _ hA hx hy, probability]
  have h := Real.sq_sqrt (show 0 ≤ nx * ny by positivity)
  field_simp
  rw [h]
  ring

/-- The count formula requires distinct distances. A tie at zero passes both. -/
theorem tied_example :
    ((Finset.range 2).filter fun _ => (0:ℝ) ≤ type7 (fun _ => 0) 1 0).card = 2 := by
  simp [type7]

/-- A positive threshold floor can admit an extra even for distinct values. -/
theorem floor_example :
    let v := fun i : ℕ => (i:ℝ) / 2000000
    ((Finset.range 2).filter fun i => v i ≤ max (type7 v 1 0) (1/1000000)).card = 2 := by
  dsimp only
  rw [Finset.filter_true_of_mem, Finset.card_range]
  intro i hi
  have h : i ≤ 1 := Nat.le_of_lt_succ (Finset.mem_range.mp hi)
  have hi' : (i:ℝ) ≤ 1 := by exact_mod_cast h
  exact le_max_of_le_right (by linarith)

end LinkOrgsV
