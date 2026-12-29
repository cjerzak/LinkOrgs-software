module

public import LinkOrgsV.Model
public import LinkOrgsV.Spec

@[expose] public section
namespace LinkOrgsV
variable {d n : ℕ}

/-- T1. The exported baseline is the smoothed variant for every column. -/
theorem colDists_eq_spec (x : Fin d → ℝ) (y : Fin d → Fin n → ℝ) (j : Fin n) :
    Baseline.colDists x y j = Spec.smoothed x (fun i => y i j) := by
  simp only [Baseline.colDists, Spec.smoothed, Spec.squared, pow_two]

theorem fallback_eq_euclidean (x y : Fin d → ℝ) :
    Baseline.rDist x y = Spec.euclidean x y := rfl

/-- T2. The uncapped log expression in the parsed R source, on its positive domain. -/
theorem implied_quantile (A nx ny : ℝ) (hA : 0 < A) (hx : 0 < nx) (hy : 0 < ny) :
    Baseline.probability A nx ny = Spec.probability A nx ny := by
  have h : Real.log A + 1/2 * (Real.log nx + Real.log ny)
      - (Real.log ny + Real.log nx) = Real.log (A / Real.sqrt (nx * ny)) := by
    rw [Real.log_div hA.ne' (by positivity), Real.log_sqrt (by positivity),
      Real.log_mul hx.ne' hy.ne']
    ring
  unfold Baseline.probability Spec.probability
  dsimp only
  rw [h, Real.exp_log (by positivity)]

/-- T3. For valid inputs the subtraction in the program loses no mass. -/
theorem counts_correct {α : Type} [DecidableEq α] (U : Finset α) (p t : List α)
    (hp : p.toFinset ⊆ U) (ht : t.toFinset ⊆ U) :
    Model.counts U.card p t = Spec.counts U p.toFinset t.toFinset := by
  have h₁ : (p.toFinset.filter (· ∈ t.toFinset)) = p.toFinset ∩ t.toFinset := by
    ext; simp
  have h₂ : (p.toFinset.filter (· ∉ t.toFinset)) = p.toFinset \ t.toFinset := by
    ext; simp
  have h₃ : (t.toFinset.filter (· ∉ p.toFinset)) = t.toFinset \ p.toFinset := by
    ext; simp
  have h₄ := Finset.card_filter_add_card_filter_not (s := p.toFinset) (· ∈ t.toFinset)
  have h₅ := Finset.card_filter_add_card_filter_not (s := t.toFinset) (· ∈ p.toFinset)
  have h₆ : (t.toFinset.filter (· ∈ p.toFinset)) = p.toFinset ∩ t.toFinset := by
    ext; simp [and_comm]
  have h₇ := Finset.card_union_add_card_inter p.toFinset t.toFinset
  have h₈ := Finset.card_sdiff_add_card_eq_card (Finset.union_subset hp ht)
  rw [h₁,h₂] at h₄
  rw [h₆,h₃] at h₅
  simp only [Model.counts, Spec.counts, Baseline.negatives, h₁, h₂, h₃, Prod.mk.injEq,
    true_and]
  omega

/-- T5. Every successful hit has its actual input distance, including ties. -/
theorem matcher_sound {α : Type} [LinearOrder α] {candidate : Bool} {limit value : α}
    {dist : Option α} (h : Model.accept candidate limit dist = some value) :
    dist = some value ∧ value ≤ limit := by
  cases candidate <;> cases dist <;> simp [Model.accept, Option.filter] at h
  obtain ⟨hle, rfl⟩ := h
  exact ⟨rfl, hle⟩

/-- T6. The extracted path puts the multiplier inside the maximum. -/
theorem path_eq_spec (r x y : ℝ) (hr : 0 ≤ r) :
    Baseline.pathScore r x y = r * max x y := by
  unfold Baseline.pathScore
  rcases le_total x y with h | h
  · rw [max_eq_right h, max_eq_left (mul_le_mul_of_nonneg_left h hr)]
  · rw [max_eq_left h, max_eq_right (mul_le_mul_of_nonneg_left h hr)]

end LinkOrgsV
