module
public import LinkOrgsV.PatchedModel
public import LinkOrgsV.Transfer

@[expose] public section
namespace LinkOrgsV.Patched

variable {α β : Type} [DecidableEq α] [DecidableEq β]

/-- F17. A successful membership check is equivalent to the two subset
hypotheses of the independent count specification. -/
theorem validKeys_iff (U : Finset α) (p t : List α) :
    validKeys U p t = true ↔ p.toFinset ⊆ U ∧ t.toFinset ⊆ U := by
  simp only [validKeys, List.all_eq_true, List.mem_append, decide_eq_true_eq]
  constructor
  · intro h
    exact ⟨fun a ha => h a (.inl (List.mem_toFinset.mp ha)),
           fun a ha => h a (.inr (List.mem_toFinset.mp ha))⟩
  · rintro ⟨hp,ht⟩ a (ha | ha)
    · exact hp (List.mem_toFinset.mpr ha)
    · exact ht (List.mem_toFinset.mpr ha)

/-- T3. The corrected inner join counts and differences agree with all
four disjoint sets. Repetitions, zero predictions and singletons are allowed. -/
theorem counts_correct (U : Finset α) (p t : List α) (h : validKeys U p t = true) :
    let c := Spec.counts U p.toFinset t.toFinset
    counts U.card p t = (c.1,c.2.1,c.2.2.1,c.2.2.2,p.toFinset.card) := by
  obtain ⟨hp,ht⟩ := (validKeys_iff U p t).mp h
  have h₁ := Finset.card_sdiff_of_subset (show p.toFinset ∩ t.toFinset ⊆ p.toFinset
    from Finset.inter_subset_left)
  have h₂ := Finset.card_sdiff_of_subset (show p.toFinset ∩ t.toFinset ⊆ t.toFinset
    from Finset.inter_subset_right)
  have e₁ : p.toFinset \ (p.toFinset ∩ t.toFinset) = p.toFinset \ t.toFinset := by ext; simp
  have e₂ : t.toFinset \ (p.toFinset ∩ t.toFinset) = t.toFinset \ p.toFinset := by ext; simp
  rw [e₁] at h₁
  rw [e₂] at h₂
  have htots := Spec.counts_partition _ _ _ hp ht
  simp only [Spec.counts] at htots
  simp only [counts,Spec.counts,Corrected.negatives,← h₁,← h₂,Prod.mk.injEq,true_and,and_true]
  omega

/-- The extracted product is over unique names. Row-preserving linkage
can produce more rows than the number of unique predicted key pairs. -/
theorem counts_total (x : List α) (y : List β) (p t : List (α × β))
    (h : validKeys (x.toFinset ×ˢ y.toFinset) p t = true) :
    let c := counts (Corrected.product x.toFinset.card y.toFinset.card) p t
    c.1 + c.2.1 + c.2.2.1 + c.2.2.2.1 = x.toFinset.card * y.toFinset.card ∧
    c.2.2.2.2 = p.toFinset.card := by
  have key := (validKeys_iff _ p t).mp h
  rw [Corrected.product,← Finset.card_product,counts_correct _ p t h]
  exact ⟨Spec.counts_partition _ _ _ key.1 key.2,rfl⟩

/-- T3. The membership guard ensures that the actual subtractions never
depend on truncated negative arithmetic. -/
theorem no_underflow (U : Finset α) (p t : List α) (h : validKeys U p t = true) :
    let c := counts U.card p t
    c.1 + c.2.1 + c.2.2.1 ≤ U.card ∧
    (c.2.2.2.1:ℤ) = (U.card:ℤ) - c.1 - c.2.1 - c.2.2.1 := by
  have key := (validKeys_iff _ p t).mp h
  have tot := Spec.counts_partition _ _ _ key.1 key.2
  rw [counts_correct _ p t h]
  dsimp only at tot ⊢
  omega

/-- The precision-recall equivalence on the returned counts. -/
theorem fbeta_eq (U : Finset α) (p t : List α) (b : ℝ) (hb : 0 < b)
    (h : validKeys U p t = true) (hpos : 0 < (p.toFinset ∩ t.toFinset).card) :
    let c := counts U.card p t
    Spec.fbeta b c.1 c.2.1 c.2.2.1 =
      Spec.harmonic b (c.1 / ((c.1:ℝ)+c.2.1)) (c.1 / ((c.1:ℝ)+c.2.2.1)) := by
  rw [counts_correct _ p t h]
  dsimp only [Spec.counts]
  apply Spec.fbeta_eq _ _ _ _ hb <;> positivity

/-- The arithmetic in the former overflow example lies in the exact-integer
range of a binary64 significand. Execution of binary64 operations is trusted. -/
theorem product_example : Corrected.product 50000 50000 = 2500000000 ∧
    Corrected.product 50000 50000 ≤ 2^53 := by decide +kernel

theorem singleton_example :
    counts 4 [1,1] [1] = (1,0,0,3,1) ∧
    counts 4 ([] : List ℕ) [1,1,2] = (0,0,2,2,0) ∧
    validKeys ({1} : Finset ℕ) [1] [1,2,3] = false := by decide +kernel

end LinkOrgsV.Patched
