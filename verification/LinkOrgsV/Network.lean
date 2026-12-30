module
public import LinkOrgsV.NetworkSpec
public import LinkOrgsV.PatchedModel

@[expose] public section
namespace LinkOrgsV
open Spec
variable {α γ : Type} [LinearOrder α]

theorem Corrected.choose_best (s t : Finset α) :
    Corrected.choose (best s) (best t) = best (s ∪ t) := by
  by_cases hs : s.Nonempty
  · by_cases ht : t.Nonempty
    · have hu : (s ∪ t).Nonempty := hs.inl
      simp only [best,hs,ht,hu,dite_true,Corrected.choose,Finset.min'_union hs ht]
    · rw [Finset.not_nonempty_iff_eq_empty.mp ht,Finset.union_empty]
      cases best s <;> simp [best,Corrected.choose]
  · rw [Finset.not_nonempty_iff_eq_empty.mp hs,Finset.empty_union]
    simp [best,Corrected.choose]

/-- The executable reduction agrees with the smallest member of the set.
It ignores order and repetitions and returns none only for an empty group. -/
theorem Patched.closest_is_min (scores : List α) :
    Patched.closest scores = best scores.toFinset := by
  induction scores with
  | nil => simp [Patched.closest,best]
  | cons a l ih =>
    change Corrected.choose (some a) (Patched.closest l) = _
    rw [ih,← best_option (some a),Corrected.choose_best]
    simp

/-- Whichever link occurs first in a sorted nonempty group, selecting
the first score agrees with the reduction. -/
theorem Patched.first_of_sorted (x : α) (xs : List α)
    (h : ∀ y ∈ xs, x ≤ y) : Patched.closest (x::xs) = some x := by
  rw [Patched.closest_is_min,best_some]
  simpa using h

namespace Patched
variable [DecidableEq γ]

/-- The emitted path values are precisely the weighted scores of shared
communities. Empty lists on either side do not create a path. -/
theorem routes_support [Mul α] (r : α) (cs : List γ) (left right : γ → List α) :
    (routes (fun a b => r * max a b) cs left right).toFinset =
    (bottlenecks cs.toFinset (fun c => (left c).toFinset)
      (fun c => (right c).toFinset)).image (r * ·) := by
  ext d
  have h := mem_evidence (d:=d) (r:=r) (direct:=none) (cs:=cs.toFinset)
    (left:=fun c => (left c).toFinset) (right:=fun c => (right c).toFinset)
  simp only [evidence,Option.toFinset_none,Finset.empty_union,reduceCtorEq,false_or,
    List.mem_toFinset] at h
  rw [h,List.mem_toFinset,routes,List.mem_filterMap]
  apply exists_congr
  intro c
  apply and_congr_right
  intro _
  by_cases hx : (left c).toFinset.Nonempty <;> by_cases hy : (right c).toFinset.Nonempty <;>
    simp [closest_is_min,best,hx,hy,via]

/-- T6, D5. Agreement for the executable algorithm over any ordered
score type. The R integer/half-integer fixtures use this same reduction. -/
theorem combine_eq_best [Mul α] (r : α) (d : Option α) (cs : List γ)
    (left right : γ → List α) :
    combine (fun a b => r * max a b) d cs left right =
      best (evidence r d cs.toFinset (fun c => (left c).toFinset)
        (fun c => (right c).toFinset)) := by
  rw [combine,closest_is_min,routes_support,evidence,← Corrected.choose_best,best_option]

/-- Use the arithmetic extracted from LinkOrgs.R 575–576 and 581. -/
theorem minDist_eq_spec (r : ℝ) (d : Option ℝ) (cs : List γ)
    (left right : γ → List ℝ) :
    combine (Corrected.pathScore r) d cs left right =
      best (evidence r d cs.toFinset (fun c => (left c).toFinset)
        (fun c => (right c).toFinset)) :=
  combine_eq_best r d cs left right

/-- The multiplier can equivalently be applied after minimizing across
all communities. In particular this holds at the default r = 3/2. -/
theorem minDist_formula (r : ℝ) (hr : 0 ≤ r) (d : Option ℝ) (cs : List γ)
    (left right : γ → List ℝ) :
    combine (Corrected.pathScore r) d cs left right =
      Corrected.choose d ((best (bottlenecks cs.toFinset
        (fun c => (left c).toFinset) (fun c => (right c).toFinset))).map (r * ·)) := by
  rw [minDist_eq_spec,evidence,← Corrected.choose_best,best_option,weighted_minimum r hr]

/-- A row exists exactly when there is an admitted direct match or the
two rows can both reach a common community. -/
theorem emitted_iff (r : ℝ) (d : Option ℝ) (cs : List γ) (left right : γ → List ℝ) :
    (combine (Corrected.pathScore r) d cs left right).isSome = true ↔
    d.isSome = true ∨ ∃ c ∈ cs, left c ≠ [] ∧ right c ≠ [] := by
  rw [minDist_eq_spec,has_evidence]
  simp [← Finset.ne_empty_iff_nonempty]

theorem minDist_le_direct (r d : ℝ) (cs : List γ) (left right : γ → List ℝ) :
    ∃ v, combine (Corrected.pathScore r) (some d) cs left right = some v ∧ v ≤ d := by
  obtain ⟨v,hv⟩ := Option.isSome_iff_exists.mp ((emitted_iff r (some d) cs left right).mpr
    (.inl rfl))
  refine ⟨v,hv,?_⟩
  rw [minDist_eq_spec] at hv
  exact le_direct hv

theorem minDist_le_path {r x y v : ℝ} {d : Option ℝ} {cs : List γ}
    {left right : γ → List ℝ} (hr : 0 ≤ r)
    (h : combine (Corrected.pathScore r) d cs left right = some v)
    (c : γ) (hc : c ∈ cs) (hx : x ∈ left c) (hy : y ∈ right c) :
    v ≤ r * max x y := by
  rw [minDist_eq_spec] at h
  exact le_any_path hr h c (List.mem_toFinset.mpr hc)
    (List.mem_toFinset.mpr hx) (List.mem_toFinset.mpr hy)

/-- Reordering or repeating alias links cannot alter the numerical score. -/
theorem order_independent (r : ℝ) (d : Option ℝ) (cs ds : List γ)
    (l₁ l₂ r₁ r₂ : γ → List ℝ) (hc : cs.toFinset = ds.toFinset)
    (hl : ∀ c, (l₁ c).toFinset = (l₂ c).toFinset)
    (hr : ∀ c, (r₁ c).toFinset = (r₂ c).toFinset) :
    combine (Corrected.pathScore r) d cs l₁ r₁ =
    combine (Corrected.pathScore r) d ds l₂ r₂ := by
  rw [minDist_eq_spec,minDist_eq_spec,hc]
  simp only [hl,hr]

/-- F21. The two positive 1/8 distances with no direct evidence
yield the weighted value 3/16. A missing side admits no path. -/
theorem positive_example :
    combine (fun a b : ℚ => (3/2)*max a b) none [1] (fun _ => [1/8]) (fun _ => [1/8])
      = some (3/16) ∧
    combine (fun a b : ℚ => (3/2)*max a b) none [1] (fun _ => [1/8]) (fun _ => [])
      = none := by decide +kernel

end Patched
end LinkOrgsV
