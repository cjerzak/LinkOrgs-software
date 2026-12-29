module
public import LinkOrgsV.Spec

/- D5 is an author-approved package rule. It combines only admitted
distances and makes no claim about learning or inferring the communities. -/
@[expose] public section
namespace LinkOrgsV.Spec
variable {γ α : Type} [LinearOrder α]

/-- Larger of the closest distances to one community, when both exist. -/
def legs (x y : Finset α) : Finset α :=
  if hx : x.Nonempty then
    if hy : y.Nonempty then {max (x.min' hx) (y.min' hy)} else ∅
  else ∅

/-- D5. The set of all possible unweighted community scores. -/
def bottlenecks (cs : Finset γ) (left right : γ → Finset α) : Finset α :=
  cs.biUnion fun c => legs (left c) (right c)

/-- D5. Admitted direct evidence together with every scored community. -/
def evidence [Mul α] (r : α) (direct : Option α) (cs : Finset γ)
    (left right : γ → Finset α) : Finset α :=
  direct.toFinset ∪ (bottlenecks cs left right).image (r * ·)

theorem best_some {s : Finset α} {d : α} :
    best s = some d ↔ d ∈ s ∧ ∀ x ∈ s, d ≤ x := by
  unfold best
  split
  · next h => simpa only [Option.some.injEq] using s.min'_eq_iff h d
  · next h =>
    rw [Finset.not_nonempty_iff_eq_empty.mp h]
    simp

theorem best_none {s : Finset α} : best s = none ↔ s = ∅ := by
  by_cases h : s.Nonempty
  · simp [best,h,h.ne_empty]
  · simp [Finset.not_nonempty_iff_eq_empty.mp h,best]

theorem best_option (d : Option α) : best d.toFinset = d := by
  cases d <;> simp [best]

theorem mem_legs {d : α} {x y : Finset α} :
    d ∈ legs x y ↔ ∃ (hx : x.Nonempty) (hy : y.Nonempty), d = max (x.min' hx) (y.min' hy) := by
  by_cases hx : x.Nonempty <;> by_cases hy : y.Nonempty <;> simp [legs,hx,hy]

theorem mem_evidence [Mul α] {r d : α} {direct : Option α} {cs : Finset γ}
    {left right : γ → Finset α} :
    d ∈ evidence r direct cs left right ↔ direct = some d ∨
      ∃ c ∈ cs, ∃ (hx : (left c).Nonempty) (hy : (right c).Nonempty),
        via r (left c) (right c) hx hy = d := by
  rw [evidence,Finset.mem_union,Option.mem_toFinset,Finset.mem_image]
  apply or_congr Iff.rfl
  constructor
  · rintro ⟨u,hu,rfl⟩
    obtain ⟨c,hc,leg⟩ := Finset.mem_biUnion.mp hu
    obtain ⟨hx,hy,rfl⟩ := mem_legs.mp leg
    exact ⟨c,hc,hx,hy,rfl⟩
  · rintro ⟨c,hc,hx,hy,rfl⟩
    exact ⟨_,Finset.mem_biUnion.mpr ⟨c,hc,mem_legs.mpr ⟨hx,hy,rfl⟩⟩,rfl⟩

/-- There is a result exactly when there is a direct score or a shared
community with two nonempty sets of admitted legs. -/
theorem has_evidence [Mul α] (r : α) (direct : Option α) (cs : Finset γ)
    (left right : γ → Finset α) :
    (best (evidence r direct cs left right)).isSome = true ↔
    direct.isSome = true ∨ ∃ c ∈ cs, (left c).Nonempty ∧ (right c).Nonempty := by
  have hb (s : Finset α) : (best s).isSome = true ↔ s.Nonempty := by
    by_cases h : s.Nonempty <;> simp [best,h]
  rw [hb,Finset.Nonempty]
  constructor
  · rintro ⟨d,hd⟩
    rcases mem_evidence.mp hd with h | ⟨c,hc,hx,hy,_⟩
    · exact .inl (by rw [h]; rfl)
    · exact .inr ⟨c,hc,hx,hy⟩
  · rintro (h | ⟨c,hc,hx,hy⟩)
    · obtain ⟨d,rfl⟩ := Option.isSome_iff_exists.mp h
      exact ⟨d,mem_evidence.mpr (.inl rfl)⟩
    · exact ⟨_,mem_evidence.mpr (.inr ⟨c,hc,hx,hy,rfl⟩)⟩

theorem le_direct [Mul α] {r d v : α} {cs : Finset γ} {left right : γ → Finset α}
    (h : best (evidence r (some d) cs left right) = some v) : v ≤ d :=
  (best_some.mp h).2 d (mem_evidence.mpr (.inl rfl))

/-- The chosen value is at least as good as any pair of admitted links,
including links that did not minimize their separate legs. -/
theorem le_any_path {r d x y : ℝ} {direct : Option ℝ} {cs : Finset γ}
    {left right : γ → Finset ℝ} (hr : 0 ≤ r)
    (h : best (evidence r direct cs left right) = some d)
    (c : γ) (hc : c ∈ cs) (hx : x ∈ left c) (hy : y ∈ right c) :
    d ≤ r * max x y := by
  have h₁ := (best_some.mp h).2 _ (mem_evidence.mpr
    (.inr ⟨c,hc,⟨x,hx⟩,⟨y,hy⟩,rfl⟩))
  exact h₁.trans (mul_le_mul_of_nonneg_left (max_le_max (Finset.min'_le _ _ hx)
    (Finset.min'_le _ _ hy)) hr)

/-- Nonnegative scaling commutes with the network minimum, including
the empty set of possible paths. -/
theorem weighted_minimum (r : ℝ) (hr : 0 ≤ r) (scores : Finset ℝ) :
    best (scores.image (r * ·)) = (best scores).map (r * ·) := by
  by_cases h : scores.Nonempty
  · have hm : Monotone (r * ·) := fun _ _ le => mul_le_mul_of_nonneg_left le hr
    simp only [best,h,h.image (r * ·),dite_true,Option.map_some,
               Finset.min'_image hm]
  · simp [Finset.not_nonempty_iff_eq_empty.mp h,best]

end LinkOrgsV.Spec
