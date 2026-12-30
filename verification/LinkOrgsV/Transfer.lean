module
public import LinkOrgsV.Equiv
public import LinkOrgsV.Theorems

@[expose] public section
namespace LinkOrgsV
variable {d n : ℕ}

/-- T1. The smoothed variant differs by at most 0.01 in normalized units. -/
theorem exported_smoothing_bound (x : Fin d → ℝ) (y : Fin d → Fin n → ℝ) (j : Fin n) :
    |Baseline.colDists x y j - Spec.embedding x (fun i => y i j)| ≤ 1/100 := by
  rw [colDists_eq_spec, Spec.embedding_eq_rms]
  exact Spec.smoothing_bound _ (div_nonneg (Spec.squared_nonneg _ _) (by positivity))

theorem exported_same_order (hd : 0 < d) (x : Fin d → ℝ)
    (y : Fin d → Fin n → ℝ) (j k : Fin n) :
    Baseline.colDists x y j ≤ Baseline.colDists x y k ↔
    Baseline.rDist x (fun i => y i j) ≤ Baseline.rDist x (fun i => y i k) := by
  rw [colDists_eq_spec, colDists_eq_spec, fallback_eq_euclidean, fallback_eq_euclidean]
  exact Spec.same_order _ _ _ (Spec.squared_nonneg _ _) (Spec.squared_nonneg _ _) (by positivity)

theorem exported_rounding_bound (x y z : Fin d → ℝ) (k : ℕ)
    (h : ∀ i, |y i - z i| ≤ (1:ℝ) / 10^k / 2) :
    |Baseline.rDist x y - Baseline.rDist x z| ≤ Real.sqrt d * (1 / 10^k / 2) :=
  Spec.rounding_bound x y z k h

/-- T3. Summing the model's counts returns the product of distinct-key sizes. -/
theorem counts_total {α β : Type} [DecidableEq α] [DecidableEq β]
    (X : Finset α) (Y : Finset β) (p t : List (α × β))
    (hp : p.toFinset ⊆ X ×ˢ Y) (ht : t.toFinset ⊆ X ×ˢ Y) :
    let c := Model.counts (X.card * Y.card) p t
    c.1 + c.2.1 + c.2.2.1 + c.2.2.2 = X.card * Y.card := by
  rw [← Finset.card_product, counts_correct _ p t hp ht]
  exact Spec.counts_partition _ _ _ hp ht

theorem count_no_overflow (m n : ℕ) :
    Model.intProduct m n = some (m*n) ↔ m*n ≤ 2147483647 := by
  simp [Model.intProduct]

end LinkOrgsV
