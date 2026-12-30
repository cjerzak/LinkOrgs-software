module
public import LinkOrgsV.Corrected
public import LinkOrgsV.Transfer

@[expose] public section
namespace LinkOrgsV
variable {d n : ℕ}

/-- T1, D4. The corrected trace equals ordinary distance divided by √d.
The program requires a positive dimension. The algebraic identity is total. -/
theorem Corrected.colDists_eq_spec (x : Fin d → ℝ) (y : Fin d → Fin n → ℝ) (j : Fin n) :
    Corrected.colDists x y j = Spec.embedding x (fun i => y i j) := by
  rw [Spec.embedding_eq_rms]
  simp only [Corrected.colDists, Spec.squared, pow_two]

theorem Corrected.rDist_eq_spec (x y : Fin d → ℝ) :
    Corrected.rDist x y = Spec.embedding x y := by
  rw [Spec.embedding_eq_rms]
  rfl

/-- F5. Both extracted paths give the same threshold decision. -/
theorem backends_agree (x : Fin d → ℝ) (y : Fin d → Fin n → ℝ) (j : Fin n) (t : ℝ) :
    Corrected.colDists x y j ≤ t ↔ Corrected.rDist x (fun i => y i j) ≤ t := by
  rw [Corrected.colDists_eq_spec, Corrected.rDist_eq_spec]

/-- Migration rule. An unscaled threshold on the original fallback
computed on identical vectors converts by dividing by √d. -/
theorem threshold_conversion (hd : 0 < d) (x y : Fin d → ℝ) (t : ℝ) :
    Corrected.rDist x y ≤ t / Real.sqrt d ↔ Baseline.rDist x y ≤ t := by
  rw [Corrected.rDist_eq_spec,Spec.embedding,div_le_div_iff_of_pos_right (by positivity),
      fallback_eq_euclidean]

theorem Corrected.same_order (hd : 0 < d) (x : Fin d → ℝ)
    (y : Fin d → Fin n → ℝ) (j k : Fin n) :
    Corrected.colDists x y j ≤ Corrected.colDists x y k ↔
    Spec.euclidean x (fun i => y i j) ≤ Spec.euclidean x (fun i => y i k) := by
  rw [Corrected.colDists_eq_spec,Corrected.colDists_eq_spec,Spec.embedding,
      Spec.embedding,div_le_div_iff_of_pos_right (by positivity)]

theorem Corrected.identical (x : Fin d → ℝ) : Corrected.rDist x x = 0 := by
  simp [Corrected.rDist_eq_spec,Spec.embedding,Spec.euclidean,Spec.squared]

theorem Corrected.symmetric (x y : Fin d → ℝ) :
    Corrected.rDist x y = Corrected.rDist y x := by
  simp only [Corrected.rDist,sub_sq_comm (x _) (y _)]

/-- A nontrivial D4 example. The original R distance is 5, giving 5/√2. -/
theorem Corrected.example_distance :
    Corrected.rDist ![(0:ℝ),0] ![3,4] = 5 / Real.sqrt 2 := by
  rw [Corrected.rDist_eq_spec, Spec.embedding, Spec.euclidean, Spec.squared, Fin.sum_univ_two]
  norm_num
  rw [show (25:ℝ) = 5^2 by norm_num, Real.sqrt_sq (by norm_num)]

end LinkOrgsV
