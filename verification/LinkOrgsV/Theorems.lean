module
public import LinkOrgsV.Spec

@[expose] public section
namespace LinkOrgsV.Spec
variable {d : ℕ}

theorem squared_nonneg (x y : Fin d → ℝ) : 0 ≤ squared x y :=
  Finset.sum_nonneg fun _ _ => sq_nonneg _

theorem embedding_eq_rms (x y : Fin d → ℝ) :
    embedding x y = Real.sqrt (squared x y / d) :=
  (Real.sqrt_div (squared_nonneg x y) _).symm

/-- T1. A nominal 0.0001 under the square root can move the result by at most 0.01. -/
theorem smoothing_bound (s : ℝ) (hs : 0 ≤ s) :
    |Real.sqrt (1/10000 + s) - Real.sqrt s| ≤ 1/100 := by
  have h₁ : Real.sqrt s ≤ Real.sqrt (1/10000 + s) := Real.sqrt_le_sqrt (by linarith)
  have h₂ : Real.sqrt (1/10000 + s) ≤ 1/100 + Real.sqrt s := by
    apply Real.sqrt_le_iff.mpr
    constructor
    · positivity
    · nlinarith [Real.sq_sqrt hs, Real.sqrt_nonneg s]
  rw [abs_of_nonneg (by linarith)]
  linarith

/-- T1. Comparisons at a common positive dimension, in exact arithmetic. -/
theorem same_order (a b m : ℝ) (_ha : 0 ≤ a) (hb : 0 ≤ b) (hm : 0 < m) :
    Real.sqrt (1/10000 + a / m) ≤ Real.sqrt (1/10000 + b / m) ↔
      Real.sqrt a ≤ Real.sqrt b := by
  rw [Real.sqrt_le_sqrt_iff (by positivity), Real.sqrt_le_sqrt_iff hb,
    add_le_add_iff_left, div_le_div_iff_of_pos_right hm]

private theorem triangle (x y z : Fin d → ℝ) :
    euclidean x z ≤ euclidean x y + euclidean y z := by
  have expand : squared x z =
      squared x y + 2 * (∑ i, (x i - y i) * (y i - z i)) + squared y z := by
    unfold squared
    rw [Finset.mul_sum, ← Finset.sum_add_distrib, ← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    ring
  have cauchy := Real.sum_mul_le_sqrt_mul_sqrt Finset.univ (fun i => x i - y i)
    (fun i => y i - z i)
  change _ ≤ Real.sqrt (squared x y) * Real.sqrt (squared y z) at cauchy
  unfold euclidean
  apply Real.sqrt_le_iff.mpr
  refine ⟨by positivity, ?_⟩
  rw [expand, add_sq, Real.sq_sqrt (squared_nonneg x y), Real.sq_sqrt (squared_nonneg y z)]
  linarith

/-- T1. Conditional on the actual componentwise perturbation, including the
choice of decimal precision. Does not assume a model of R's round(). -/
theorem rounding_bound (x y z : Fin d → ℝ) (k : ℕ)
    (h : ∀ i, |y i - z i| ≤ (1:ℝ) / 10^k / 2) :
    |euclidean x y - euclidean x z| ≤ Real.sqrt d * (1 / 10^k / 2) := by
  let e : ℝ := 1 / 10^k / 2
  have he : 0 ≤ e := by unfold e; positivity
  have bound : squared y z ≤ (d : ℝ) * e^2 := by
    calc
      squared y z ≤ ∑ _i : Fin d, e^2 := by
        apply Finset.sum_le_sum
        intro i _
        rw [← sq_abs]
        exact pow_le_pow_left₀ (abs_nonneg _) (h i) 2
      _ = _ := by simp
  have heuc : euclidean y z ≤ Real.sqrt d * e := by
    have := Real.sqrt_le_sqrt bound
    rwa [Real.sqrt_mul (by positivity), Real.sqrt_sq he] at this
  have sym : euclidean z y = euclidean y z := by
    simp only [euclidean, squared, sub_sq_comm (z _) (y _)]
  have t := triangle x z y
  rw [sym] at t
  change _ ≤ Real.sqrt d * e
  exact abs_sub_le_iff.mpr ⟨by linarith, by linarith [triangle x y z]⟩

/-- T3. The four disjoint classes exhaust the declared universe. -/
theorem counts_partition {α : Type} [DecidableEq α] (U P T : Finset α)
    (hp : P ⊆ U) (ht : T ⊆ U) :
    let c := counts U P T
    c.1 + c.2.1 + c.2.2.1 + c.2.2.2 = U.card := by
  have h₁ := Finset.card_sdiff_add_card_eq_card (Finset.union_subset hp ht)
  have h₂ := Finset.card_union_add_card_inter P T
  have h₃ := Finset.card_sdiff_add_card_eq_card (show P ∩ T ⊆ P from Finset.inter_subset_left)
  have h₄ := Finset.card_sdiff_add_card_eq_card (show P ∩ T ⊆ T from Finset.inter_subset_right)
  have hx : P \ (P ∩ T) = P \ T := by ext; simp
  have hy : T \ (P ∩ T) = T \ P := by ext; simp
  rw [hx] at h₃
  rw [hy] at h₄
  simp only [counts]
  omega

theorem fbeta_eq (b tp fp fn : ℝ) (hb : 0 < b) (ht : 0 < tp)
    (hf : 0 ≤ fp) (hn : 0 ≤ fn) :
    fbeta b tp fp fn = harmonic b (tp / (tp + fp)) (tp / (tp + fn)) := by
  unfold fbeta harmonic
  field_simp
  ring

end LinkOrgsV.Spec
