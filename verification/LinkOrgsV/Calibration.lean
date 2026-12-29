module
public import LinkOrgsV.Equiv

@[expose] public section
namespace LinkOrgsV
open Spec

/-- T2. A type-7 quantile of n+1 distinct, sorted distances. The formula
counts inclusive hits at p=0, p=1 and n=0 as well as in the interior. -/
theorem accepted_count (v : ℕ → ℝ) (n : ℕ) (p : ℝ) (hp : 0 ≤ p) (hu : p ≤ 1)
    (hv : StrictMonoOn v (Set.Iic n)) :
    ((Finset.range (n+1)).filter fun i => v i ≤ type7 v n p).card = ⌊(n:ℝ)*p⌋₊ + 1 := by
  let z := (n : ℝ)*p
  let k := ⌊z⌋₊
  have hz : 0 ≤ z := by unfold z; positivity
  have hz' : z ≤ (n:ℝ) := mul_le_of_le_one_right (by positivity) hu
  have hk : (k:ℝ) ≤ z := Nat.floor_le hz
  have hk' : z < (k:ℝ) + 1 := Nat.lt_floor_add_one z
  have hkn : k ≤ n := by exact_mod_cast hk.trans hz'
  have hmin : k ≤ min (k+1) n := le_min (by omega) hkn
  have hlow : v k ≤ type7 v n p := by
    have h := hv.monotoneOn (show k ∈ Set.Iic n from hkn)
      (show min (k+1) n ∈ Set.Iic n from min_le_right (k+1) n) hmin
    change _ ≤ (1 - (z - k)) * v k + (z - k) * v (min (k+1) n)
    nlinarith [mul_nonneg (sub_nonneg.mpr hk) (sub_nonneg.mpr h)]
  have hset : ((Finset.range (n+1)).filter fun i => v i ≤ type7 v n p) =
      Finset.range (k+1) := by
    ext i
    simp only [Finset.mem_filter, Finset.mem_range, Nat.lt_succ_iff]
    constructor
    · rintro ⟨hi, le⟩
      by_contra! lt
      have h₁ := hv (show k ∈ Set.Iic n from hkn)
        (show k+1 ∈ Set.Iic n from lt.trans_le hi) (Nat.lt_succ_self _)
      have h₂ := hv.monotoneOn (show k+1 ∈ Set.Iic n from lt.trans_le hi)
        (show i ∈ Set.Iic n from hi) lt
      change (1 - (z - k)) * v k + (z - k) * v (min (k+1) n) ≥ v i at le
      rw [min_eq_left (show k+1 ≤ n from lt.trans_le hi)] at le
      nlinarith [mul_pos (sub_pos.mpr hk') (sub_pos.mpr h₁)]
    · intro hi
      exact ⟨hi.trans hkn, (hv.monotoneOn (show i ∈ Set.Iic n from hi.trans hkn)
        (show k ∈ Set.Iic n from hkn) hi).trans hlow⟩
  rw [hset, Finset.card_range]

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
