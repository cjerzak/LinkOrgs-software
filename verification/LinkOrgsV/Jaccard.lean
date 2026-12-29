module
public import LinkOrgsV.Spec

/- T5. Mathematical properties of the D1 set-distance specification,
independent of both the candidate algorithm and the external library. -/
@[expose] public section
namespace LinkOrgsV.Spec
variable {α : Type} [DecidableEq α]

theorem jaccard_symmetric (a b : Finset α) : jaccard a b = jaccard b a := by
  unfold jaccard
  rw [Finset.union_comm a b,Finset.inter_comm a b]

theorem jaccard_range (a b : Finset α) : 0 ≤ jaccard a b ∧ jaccard a b ≤ 1 := by
  unfold jaccard
  split
  · norm_num
  · next h =>
    have pos : (0:ℚ) < (a ∪ b).card := by exact_mod_cast Nat.pos_of_ne_zero h
    have le : ((a ∩ b).card:ℚ) ≤ (a ∪ b).card := by
      exact_mod_cast Finset.card_le_card (show a ∩ b ⊆ a ∪ b from Finset.inter_subset_union)
    exact ⟨sub_nonneg.mpr ((div_le_one pos).mpr le),sub_le_self _ (by positivity)⟩

theorem jaccard_eq_zero_iff (a b : Finset α) : jaccard a b = 0 ↔ a = b := by
  constructor
  · unfold jaccard
    split
    · next h =>
      obtain ⟨ha,hb⟩ := Finset.union_eq_empty.mp (Finset.card_eq_zero.mp h)
      simp [ha,hb]
    · next h =>
      intro he
      have hn : ((a ∪ b).card:ℚ) ≠ 0 := by exact_mod_cast h
      have eq : ((a ∩ b).card:ℚ) / (a ∪ b).card = 1 := by linarith
      have hc : (a ∩ b).card = (a ∪ b).card := by
        exact_mod_cast (div_eq_one_iff_eq hn).mp eq
      have hab : a ∩ b = a ∪ b := Finset.eq_of_subset_of_card_le Finset.inter_subset_union hc.ge
      apply Finset.Subset.antisymm
      · exact (show a ⊆ a ∪ b from Finset.subset_union_left).trans
          (hab ▸ (show a ∩ b ⊆ b from Finset.inter_subset_right))
      · exact (show b ⊆ a ∪ b from Finset.subset_union_right).trans
          (hab ▸ (show a ∩ b ⊆ a from Finset.inter_subset_left))
  · rintro rfl
    simp only [jaccard, Finset.union_self, Finset.inter_self]
    split
    · rfl
    · next h => rw [div_self (by exact_mod_cast h),sub_self]

theorem jaccard_below_one (a b : Finset α) (ha : a.Nonempty)
    (h : jaccard a b < 1) : 0 < (a ∩ b).card := by
  have pos := Finset.card_pos.mpr (ha.mono (show a ⊆ a ∪ b from Finset.subset_union_left))
  by_contra! le
  simp [jaccard,pos.ne',Nat.eq_zero_of_le_zero le] at h

/-- A safe necessary condition for D1 at a cutoff of at most one half.
The union is at least as large as either set individually. -/
theorem half_overlap (a b : Finset α) (h : jaccard a b ≤ 1/2) :
    a.card ≤ 2 * (a ∩ b).card := by
  have ha := Finset.card_le_card (show a ⊆ a ∪ b from Finset.subset_union_left)
  by_cases hz : (a ∪ b).card = 0
  · omega
  have hp : (0:ℚ) < (a ∪ b).card := by exact_mod_cast Nat.pos_of_ne_zero hz
  rw [jaccard,ite_eq_right hz] at h
  have hlo : (1:ℚ)/2 ≤ ((a ∩ b).card:ℚ) / (a ∪ b).card := by linarith
  have hc : ((a ∪ b).card:ℚ) ≤ 2 * (a ∩ b).card := by linarith [(le_div_iff₀ hp).mp hlo]
  exact ha.trans (by exact_mod_cast hc)

theorem empty_grams (s : List Char) (q : ℕ) (h : s.length < q) :
    gramSet q s = ∅ := by
  simp [gramSet,show s.length + 1 - q = 0 by omega]

theorem nonempty_grams (s : List Char) (q : ℕ) (h : q ≤ s.length) :
    (gramSet q s).Nonempty := by
  refine ⟨(s.drop 0).take q, List.mem_toFinset.mpr ?_⟩
  exact List.mem_map.mpr ⟨0,List.mem_range.mpr (by omega),rfl⟩

/-- D1. Optional distance of two possibly missing keys. -/
def nameDistance (q : ℕ) (x y : Option (List Char)) : Option ℚ := do
  let a ← x
  let b ← y
  return jaccard (gramSet q a) (gramSet q b)

theorem name_symmetric (q : ℕ) (x y : Option (List Char)) :
    nameDistance q x y = nameDistance q y x := by
  cases x <;> cases y <;> simp [nameDistance,jaccard_symmetric]

end LinkOrgsV.Spec
