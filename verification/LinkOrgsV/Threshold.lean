module
public import LinkOrgsV.PatchedModel
public import LinkOrgsV.Calibration

@[expose] public section
namespace LinkOrgsV
open Spec
variable {ι κ α : Type}

/-- T2. Every sampled pair is evaluated, with multiplicity. Only absent
(nonfinite) scores are removed. No candidate screen enters this computation. -/
theorem Patched.sample_product (xs : List ι) (ys : List κ) (d : ι → κ → Option α) :
    Patched.sampleScores xs ys d =
      (xs.product ys).filterMap (fun ij => d ij.1 ij.2) := by
  change _ = (xs.flatMap fun i => ys.map (Prod.mk i)).filterMap _
  rw [List.filterMap_flatMap]
  simp only [List.filterMap_map]
  rfl

/-- The random sample is a prefix of a permutation without replacement.
Below the cap, this keeps every finite distance, regardless of draw order. -/
theorem Patched.full_sample {xs drawnX : List ι} {ys drawnY : List κ}
    (d : ι → κ → Option α) (hx : xs.length ≤ 1000) (hy : ys.length ≤ 1000)
    (px : drawnX.Perm xs) (py : drawnY.Perm ys) :
    (Patched.sampleScores (drawnX.take 1000) (drawnY.take 1000) d).Perm
      ((xs.product ys).filterMap (fun ij => d ij.1 ij.2)) := by
  rw [List.take_of_length_le (px.length_eq.trans_le hx),
      List.take_of_length_le (py.length_eq.trans_le hy),Patched.sample_product]
  exact (px.product py).filterMap _

theorem Patched.number_sampled {xs drawnX : List ι} {ys drawnY : List κ}
    (d : ι → κ → α) (hx : xs.length ≤ 1000) (hy : ys.length ≤ 1000)
    (px : drawnX.Perm xs) (py : drawnY.Perm ys) :
    (Patched.sampleScores (drawnX.take 1000) (drawnY.take 1000)
      (fun i j => some (d i j))).length = xs.length * ys.length := by
  rw [(Patched.full_sample (fun i j => some (d i j)) hx hy px py).length_eq]
  change ((xs.product ys).filterMap (some ∘ fun ij => d ij.1 ij.2)).length = _
  rw [List.filterMap_eq_map, List.length_map]
  exact List.length_product xs ys

/-- Agreement uses the regenerated log expression and the historical algebra. -/
theorem Corrected.implied_quantile (A nx ny : ℝ) (ha : 0 < A) (hx : 0 < nx)
    (hy : 0 < ny) : Corrected.probability A nx ny = Spec.probability A nx ny :=
  LinkOrgsV.implied_quantile _ _ _ ha hx hy

theorem Corrected.cap_range (A nx ny : ℝ) :
    0 ≤ Corrected.capped A nx ny ∧ Corrected.capped A nx ny ≤ 1 := by
  unfold Corrected.capped
  exact ⟨le_min zero_le_one (Real.exp_pos _).le,min_le_left _ _⟩

theorem type7_ge_first (v : ℕ → ℝ) (n : ℕ) (p : ℝ)
    (hp : 0 ≤ p) (hu : p ≤ 1) (hv : MonotoneOn v (Set.Iic n)) :
    v 0 ≤ type7 v n p := by
  have hk : ⌊(n:ℝ)*p⌋₊ ≤ n := by
    have h := (Nat.floor_le (show 0 ≤ (n:ℝ)*p by positivity)).trans
      (mul_le_of_le_one_right (by positivity) hu)
    exact_mod_cast h
  have h : 0 ∈ ((Finset.range (n+1)).filter fun i => v i ≤ type7 v n p) := by
    rw [accepted_with_ties v n p hp hu hv]
    exact Finset.mem_filter.mpr ⟨Finset.mem_range.mpr (by omega), hv (Nat.zero_le _) hk (Nat.zero_le _)⟩
  exact (Finset.mem_filter.mp h).2

/-- T2. Inclusive results after the actual cap, absolute value and floor
equal the union of the floor hits and all ties at the selected rank. -/
theorem Patched.calibrated_hits (v : ℕ → ℝ) (n : ℕ) (A nx ny : ℝ)
    (hv : MonotoneOn v (Set.Iic n)) (h0 : 0 ≤ v 0) :
    let p := Corrected.capped A nx ny
    ((Finset.range (n+1)).filter fun i => v i ≤ Patched.calibrated v n A nx ny) =
      ((Finset.range (n+1)).filter fun i => v i ≤ 1/1000000 ∨ v i ≤ v ⌊(n:ℝ)*p⌋₊) := by
  obtain ⟨hp,hu⟩ := Corrected.cap_range A nx ny
  let p := Corrected.capped A nx ny
  have hq := h0.trans (type7_ge_first v n p hp hu hv)
  unfold Patched.calibrated Corrected.threshold
  rw [abs_of_nonneg hq]
  apply Finset.filter_congr
  intro i hi
  rw [le_max_iff]
  apply or_congr Iff.rfl
  have h := Finset.ext_iff.mp (accepted_with_ties v n p hp hu hv) i
  simpa only [Finset.mem_filter,hi,true_and] using h

/-- T2. The floor need not be inactive. It suffices that every distance it
admits is already at or below the quantile. -/
theorem Patched.accepted_count (v : ℕ → ℝ) (n : ℕ) (A nx ny : ℝ)
    (hv : StrictMonoOn v (Set.Iic n)) (h0 : 0 ≤ v 0)
    (floorOK : ∀ i ≤ n, v i ≤ 1/1000000 → v i ≤ type7 v n (Corrected.capped A nx ny)) :
    ((Finset.range (n+1)).filter fun i => v i ≤ Patched.calibrated v n A nx ny).card =
      ⌊(n:ℝ)*Corrected.capped A nx ny⌋₊ + 1 := by
  obtain ⟨hp,hu⟩ := Corrected.cap_range A nx ny
  have hq := h0.trans (type7_ge_first v n _ hp hu hv.monotoneOn)
  rw [← LinkOrgsV.accepted_count v n _ hp hu hv]
  congr 1
  apply Finset.filter_congr
  intro i hi
  rw [Patched.calibrated,Corrected.threshold,abs_of_nonneg hq,le_max_iff]
  exact or_iff_right_of_imp (floorOK i (Nat.le_of_lt_succ (Finset.mem_range.mp hi)))

/-- The probability cap is exactly a cap at the full product size. -/
theorem Corrected.target (A nx ny : ℝ) (ha : 0 < A) (hx : 0 < nx) (hy : 0 < ny) :
    (nx*ny) * Corrected.capped A nx ny = min (nx*ny) (A * Real.sqrt (nx*ny)) := by
  have h : nx*ny * Corrected.probability A nx ny = A * Real.sqrt (nx*ny) := by
    have e := filtered_target A nx ny (nx*ny) ha hx hy
    rw [div_self (by positivity),one_mul] at e
    exact e
  rw [Corrected.capped,mul_min_of_nonneg _ _ (by positivity),mul_one,h]

/-- D2. At full sample size, distinct distances and no extra floor hits,
the actual modeled count differs from the capped geometric target by ≤ 1. -/
theorem Patched.full_target (v : ℕ → ℝ) (n : ℕ) (A nx ny : ℝ)
    (ha : 0 < A) (hx : 0 < nx) (hy : 0 < ny) (size : (n:ℝ)+1 = nx*ny)
    (hv : StrictMonoOn v (Set.Iic n)) (h0 : 0 ≤ v 0)
    (floorOK : ∀ i ≤ n, v i ≤ 1/1000000 → v i ≤ type7 v n (Corrected.capped A nx ny)) :
    |(((Finset.range (n+1)).filter fun i => v i ≤ Patched.calibrated v n A nx ny).card : ℝ)
       - min (nx*ny) (A * Real.sqrt (nx*ny))| ≤ 1 := by
  obtain ⟨hp,hu⟩ := Corrected.cap_range A nx ny
  rw [Patched.accepted_count v n A nx ny hv h0 floorOK,Nat.cast_add,Nat.cast_one,
      ← Corrected.target _ _ _ ha hx hy,← size]
  exact count_error n _ hp hu

/-- T2. Transfer from sorted ranks to the actual full list of direct scores.
The sorted representation must be a permutation of the sampled values.
It need not be the particular sorting algorithm used by R. -/
theorem Patched.sample_target {xs drawnX : List ι} {ys drawnY : List κ}
    (d : ι → κ → ℝ) (hx : xs.length ≤ 1000) (hy : ys.length ≤ 1000)
    (px : drawnX.Perm xs) (py : drawnY.Perm ys)
    (v : ℕ → ℝ) (n : ℕ) (A : ℝ) (ha : 0 < A)
    (sorted : (Patched.sampleScores (drawnX.take 1000) (drawnY.take 1000)
      (fun i j => some (d i j))).Perm ((List.range (n+1)).map v))
    (hv : StrictMonoOn v (Set.Iic n)) (h0 : 0 ≤ v 0)
    (floorOK : ∀ i ≤ n, v i ≤ 1/1000000 →
      v i ≤ type7 v n (Corrected.capped A xs.length ys.length)) :
    let t := Patched.calibrated v n A xs.length ys.length
    let scores := Patched.sampleScores xs ys (fun i j => some (d i j))
    |((scores.filter (fun s => decide (s ≤ t))).length:ℝ) -
      min ((xs.length:ℝ)*ys.length) (A * Real.sqrt ((xs.length:ℝ)*ys.length))| ≤ 1 := by
  have hsize := sorted.length_eq
  rw [Patched.number_sampled d hx hy px py,List.length_map,List.length_range] at hsize
  have hpos : 0 < xs.length * ys.length := by omega
  have hxp : 0 < xs.length := Nat.pos_of_mul_pos_right hpos
  have hyp : 0 < ys.length := Nat.pos_of_mul_pos_left hpos
  have hperm := Patched.full_sample (fun i j => some (d i j)) hx hy px py
  rw [← Patched.sample_product xs ys (fun i j => some (d i j))] at hperm
  have full := hperm.symm.trans sorted
  dsimp only
  rw [(full.filter _).length_eq,List.filter_map,List.length_map,
      ← List.toFinset_card_of_nodup (List.nodup_range.filter _),
      List.toFinset_filter,List.toFinset_range]
  simp only [Function.comp_apply,decide_eq_true_eq]
  exact Patched.full_target v n A _ _ ha (by exact_mod_cast hxp) (by exact_mod_cast hyp)
    (by exact_mod_cast hsize.symm) hv h0 floorOK

/-- A nonvacuous four-distance example with target two and no ties. -/
theorem Patched.target_example :
    let v : ℕ → ℝ := fun i => (i:ℝ) + 1
    ((Finset.range 4).filter fun i => v i ≤ Patched.calibrated v 3 1 2 2).card = 2 := by
  let v : ℕ → ℝ := fun i => (i:ℝ) + 1
  have hv : StrictMonoOn v (Set.Iic 3) := by
    intro i _ j _ h
    exact add_lt_add_left (by exact_mod_cast h) _
  have hf : ∀ i ≤ 3, v i ≤ 1/1000000 → v i ≤ type7 v 3 (Corrected.capped 1 2 2) := by
    intro i _ le
    unfold v at le
    linarith [Nat.cast_nonneg (α:=ℝ) i]
  change ((Finset.range (3+1)).filter fun i => v i ≤ Patched.calibrated v 3 1 2 2).card = 2
  rw [Patched.accepted_count _ _ _ _ _ hv (by simp [v]) hf, Corrected.capped,
      Corrected.implied_quantile _ _ _ (by norm_num) (by norm_num) (by norm_num),
      probability, show (2:ℝ)*2 = 2^2 by norm_num,Real.sqrt_sq (by norm_num)]
  norm_num
  rw [Nat.floor_eq_iff (by norm_num)]
  norm_num

end LinkOrgsV
