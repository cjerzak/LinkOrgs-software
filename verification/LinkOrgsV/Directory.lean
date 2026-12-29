module
public import LinkOrgsV.Network

/- D5 before grouping. The key is a processed alias in string mode and
a position with an aligned vector in embedding mode. A score of none
represents an inadmissible link. The starting rows have valid identifiers. -/
@[expose] public section
namespace LinkOrgsV

variable {κ γ α : Type} [DecidableEq κ] [DecidableEq γ] [LinearOrder α]

/-- D5. Keep the scores of every admissible alias belonging to community c. -/
def Spec.admitted (edges : Finset (κ × γ)) (score : κ → Option α) (c : γ) : Finset α :=
  edges.biUnion (fun edge => if edge.2 = c then (score edge.1).toFinset else ∅)

namespace Patched

/-- F13. Multiple occurrences can be removed without deleting even one
membership of a spelling in a distinct community. -/
theorem directory_preserves (vectors : Bool) (rows : List (κ × γ)) :
    (directory vectors rows).toFinset = rows.toFinset := by
  cases vectors <;> ext p <;> simp [directory]

/-- The search on a fixed row and any grouping gives exactly the scores
on the original, ungrouped valid links. -/
theorem all_aliases (vectors : Bool) (rows : List (κ × γ)) (score : κ → Option α) (c : γ) :
    (groupScores (directory vectors rows) score c).toFinset =
      Spec.admitted rows.toFinset score c := by
  ext v
  rw [Spec.admitted,Finset.mem_biUnion,List.mem_toFinset,groupScores,List.mem_filterMap]
  apply exists_congr
  intro edge
  rw [← List.mem_toFinset (l:=directory vectors rows),directory_preserves]
  by_cases h : edge.2 = c <;> simp [h]

theorem all_communities (vectors : Bool) (rows : List (κ × γ)) :
    ((directory vectors rows).map Prod.snd).toFinset = rows.toFinset.image Prod.snd := by
  rw [← directory_preserves vectors rows]
  ext c
  simp

/-- T6 on the original valid directory. Both score functions may be
different. Each depends only on the key, which includes the row identity
when two embeddings of the same spelling can differ. -/
theorem directory_eq_spec (vectors : Bool) (rows : List (κ × γ)) (r : ℝ)
    (d : Option ℝ) (left right : κ → Option ℝ) :
    directoryMatch (Corrected.pathScore r) vectors rows d left right =
      Spec.best (Spec.evidence r d (rows.toFinset.image Prod.snd)
        (Spec.admitted rows.toFinset left) (Spec.admitted rows.toFinset right)) := by
  unfold directoryMatch
  dsimp only
  rw [minDist_eq_spec,all_communities]
  simp only [all_aliases]

/-- Shuffling or duplicating valid directory links with identical keys
cannot change a score. This covers a single alias listed under several IDs. -/
theorem directory_order (vectors : Bool) (xs ys : List (κ × γ))
    (e : xs.toFinset = ys.toFinset) (r : ℝ) (d : Option ℝ) (l u : κ → Option ℝ) :
    directoryMatch (Corrected.pathScore r) vectors xs d l u =
    directoryMatch (Corrected.pathScore r) vectors ys d l u := by
  rw [directory_eq_spec,directory_eq_spec,e]

/-- Concrete witness. The second link for alias 1 is the only shared path. -/
theorem second_link_example :
    let l := fun k : ℕ => if k = 1 then some (1:ℕ) else none
    let u := fun k : ℕ => if k = 2 then some (2:ℕ) else none
    directoryMatch max false [(1,10),(1,20),(2,20)] none l u = some 2 ∧
    directoryMatch max false [(1,10),(2,20)] none l u = none := by decide +kernel

end Patched
end LinkOrgsV
