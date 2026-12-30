module
public import LinkOrgsV.Directory

/-!
D5 stated by enumerating *all* alias pairs with a shared community. This
specification uses no deduplication, per-side minimum, grouping, or ordering.
-/
@[expose] public section
namespace LinkOrgsV
variable {κ γ α : Type} [DecidableEq γ] [LinearOrder α]
namespace Spec

theorem mem_admitted {edges : Finset (κ × γ)} {score : κ → Option α} {c : γ} {v : α} :
    v ∈ admitted edges score c ↔ ∃ k, (k,c) ∈ edges ∧ score k = some v := by
  rw [admitted,Finset.mem_biUnion]
  constructor
  · rintro ⟨⟨k,b⟩,hk,hm⟩
    by_cases h : b = c
    · subst b
      exact ⟨k,hk,by simpa using hm⟩
    · simp [h] at hm
  · rintro ⟨k,hk,eq⟩
    exact ⟨(k,c),hk,by simp [eq]⟩

variable [Mul α]

/-- A numerical witness consists of one direct match or a pair of admitted
aliases with a common identifier. They need not be the same alias. -/
def witnessed (r : α) (d : Option α) (edges : Finset (κ × γ))
    (l u : κ → Option α) (v : α) : Prop :=
  d = some v ∨ ∃ c a b x y, (a,c) ∈ edges ∧ (b,c) ∈ edges ∧
    l a = some x ∧ u b = some y ∧ r * max x y = v

/-- Every score under consideration arises on actual input links. -/
private theorem witness_of_mem {r v : α} {d : Option α} {edges : Finset (κ × γ)}
    {l u : κ → Option α}
    (h : v ∈ evidence r d (edges.image Prod.snd) (admitted edges l) (admitted edges u)) :
    witnessed r d edges l u v := by
  rcases mem_evidence.mp h with h | ⟨c,_,hl,hu,eq⟩
  · exact .inl h
  obtain ⟨a,ha,x⟩ := mem_admitted.mp (Finset.min'_mem _ hl)
  obtain ⟨b,hb,y⟩ := mem_admitted.mp (Finset.min'_mem _ hu)
  exact .inr ⟨c,a,b,_,_,ha,hb,x,y,eq⟩

/-- The closest admissible aliases can only improve an arbitrary route. -/
private theorem improve {r v : α} {d : Option α} {edges : Finset (κ × γ)}
    {l u : κ → Option α} (hm : Monotone (r * ·))
    (w : witnessed r d edges l u v) :
    ∃ s ∈ evidence r d (edges.image Prod.snd) (admitted edges l) (admitted edges u),
      s ≤ v := by
  rcases w with h | ⟨c,a,b,x,y,ha,hb,hx,hy,rfl⟩
  · exact ⟨v,mem_evidence.mpr (.inl h),le_rfl⟩
  have h₁ : x ∈ admitted edges l c := mem_admitted.mpr ⟨a,ha,hx⟩
  have h₂ : y ∈ admitted edges u c := mem_admitted.mpr ⟨b,hb,hy⟩
  have hc : c ∈ edges.image Prod.snd := Finset.mem_image.mpr ⟨(a,c),ha,rfl⟩
  exact ⟨_,mem_evidence.mpr (.inr ⟨c,hc,⟨x,h₁⟩,⟨y,h₂⟩,rfl⟩),
    hm (max_le_max (Finset.min'_le _ _ h₁) (Finset.min'_le _ _ h₂))⟩

/-- A minimum among community scores is exactly a minimum over all
individual paths. The score must be attained, even for a zero multiplier. -/
theorem best_witnessed (r : α) (hm : Monotone (r * ·)) (d : Option α)
    (edges : Finset (κ × γ)) (l u : κ → Option α) (v : α) :
    best (evidence r d (edges.image Prod.snd) (admitted edges l) (admitted edges u)) =
      some v ↔ witnessed r d edges l u v ∧ ∀ s, witnessed r d edges l u s → v ≤ s := by
  rw [best_some]
  constructor
  · rintro ⟨hv,least⟩
    refine ⟨witness_of_mem hv,fun s w => ?_⟩
    obtain ⟨z,hz,le⟩ := improve hm w
    exact (least z hz).trans le
  · rintro ⟨w,least⟩
    obtain ⟨z,hz,le⟩ := improve hm w
    have e := le_antisymm le (least z (witness_of_mem hz))
    exact ⟨e ▸ hz,fun s hs => least s (witness_of_mem hs)⟩

/-- A witnessed score always has a least witnessed alternative. -/
theorem witness_minimum (r : α) (hm : Monotone (r * ·)) (d : Option α)
    (edges : Finset (κ × γ)) (l u : κ → Option α) :
    (∃ v, witnessed r d edges l u v ∧ ∀ s, witnessed r d edges l u s → v ≤ s) ↔
      ∃ v, witnessed r d edges l u v := by
  constructor
  · rintro ⟨v,hv,_⟩
    exact ⟨v,hv⟩
  · rintro ⟨v,hv⟩
    obtain ⟨s,hs,_⟩ := improve hm hv
    let values := evidence r d (edges.image Prod.snd) (admitted edges l) (admitted edges u)
    have ne : values.Nonempty := ⟨s,hs⟩
    refine ⟨values.min' ne,(best_witnessed r hm d edges l u _).mp ?_⟩
    change best values = _
    simp only [best,ne,dite_true]

end Spec

namespace Patched
open Spec
variable [DecidableEq κ] [Mul α]

theorem directory_minimum (vectors : Bool) (rows : List (κ × γ)) (r : α)
    (hm : Monotone (r * ·)) (d : Option α) (l u : κ → Option α) (v : α) :
    directoryMatch (fun x y => r * max x y) vectors rows d l u = some v ↔
      witnessed r d rows.toFinset l u v ∧ ∀ s, witnessed r d rows.toFinset l u s → v ≤ s := by
  unfold directoryMatch
  dsimp only
  rw [combine_eq_best,all_communities]
  simp only [all_aliases,best_witnessed r hm]

/-- T6 with the actual real-valued function extracted from LinkOrgs.R.
The score is attained on a direct link or specific aliases in the input.
Both string and embedding keys are covered. -/
theorem score_witness (vectors : Bool) (rows : List (κ × γ)) (r : ℝ)
    (hr : 0 ≤ r) (d : Option ℝ) (l u : κ → Option ℝ) (v : ℝ) :
    directoryMatch (Corrected.pathScore r) vectors rows d l u = some v ↔
      witnessed r d rows.toFinset l u v ∧ ∀ s, witnessed r d rows.toFinset l u s → v ≤ s :=
  directory_minimum vectors rows r (fun _ _ h => mul_le_mul_of_nonneg_left h hr) d l u v

end Patched
end LinkOrgsV
