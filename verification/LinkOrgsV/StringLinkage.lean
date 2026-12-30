module
public import LinkOrgsV.StringModel
public import LinkOrgsV.Paths
public import LinkOrgsV.Join

/-!
T5–T7 on the original input rows. A score has a witness iff it is an
admitted direct distance or is attained on two original links with a
common community. All comparisons use exact rationals. The character
operations and the threshold choices are parameters of these statements.
-/
@[expose] public section
namespace LinkOrgsV
open Patched
variable {γ : Type} (p : StringSearch)

namespace Spec
/-- D5 on the incoming directory. A processed spelling must come from a
nonmissing row with the given identifier and must not be blank. -/
def originalLink (rows : RawDirectory γ) (k : List Char) (c : γ) : Prop :=
  (∃ a, (some a,some c) ∈ rows ∧ preprocess p.lower p.punct p.white a = k) ∧
    ∃ ch ∈ k, ch ∉ " \t\r\n".toList

/-- D1 and D5. Quantify over raw links without grouping or preselection.
Every leg of a path has its own inclusive threshold. -/
def possible (rows : RawDirectory γ) (a b : RawName) (v : ℚ) : Prop :=
  (nameDistance p.q (p.clean a) (p.clean b) = some v ∧ v ≤ p.direct) ∨
  ∃ c i j s t, originalLink p rows i c ∧ originalLink p rows j c ∧
    (nameDistance p.q (p.clean a) (some i) = some s ∧ s ≤ p.left) ∧
    (nameDistance p.q (p.clean b) (some j) = some t ∧ t ≤ p.right) ∧
    p.weight * max s t = v

end Spec

namespace Patched.StringSearch
open Spec

theorem mem_links (rows : RawDirectory γ) (k : List Char) (c : γ) :
    (k,c) ∈ p.links rows ↔ originalLink p rows k c := by
  rw [links,List.mem_filterMap]
  constructor
  · rintro ⟨⟨a,b⟩,hr,he⟩
    cases a with
    | none => simp [clean] at he
    | some a =>
      cases b with
      | none => simp [clean] at he
      | some b =>
        let key := preprocess p.lower p.punct p.white a
        change (if key.any (fun ch => !(" \t\r\n".toList.contains ch)) then
            some (key,b) else none) = some (k,c) at he
        split at he
        · next nonblank =>
          obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj he)
          exact ⟨⟨a,hr,rfl⟩,by simpa using nonblank⟩
        · contradiction
  · rintro ⟨⟨a,hr,rfl⟩,valid⟩
    refine ⟨(some a,some c),hr,?_⟩
    simpa [clean] using valid

variable [DecidableEq γ]

/-- The executable string score is the least attainable value over the raw
input links. In particular any returned value can be traced to evidence. -/
theorem score_iff (hw : 0 ≤ p.weight) (rows : RawDirectory γ) (a b : RawName) (v : ℚ) :
    p.score (p.links rows) a b (p.raw a b) = some v ↔
      possible p rows a b v ∧ ∀ s, possible p rows a b s → v ≤ s := by
  have h : Monotone (p.weight * ·) := fun _ _ t => mul_le_mul_of_nonneg_left t hw
  rw [score,directory_minimum _ _ _ h]
  simp only [witnessed,raw,matcher_exact,List.mem_toFinset,mem_links,possible]

private theorem present (edges : List (List Char × γ)) (a b : RawName) :
    (p.score edges a b (p.raw a b)).isSome = true ↔ (p.raw a b).isSome = true ∨
      (p.score edges a b none).isSome = true := by
  unfold score directoryMatch combine
  dsimp only
  cases p.raw a b <;> simp [Corrected.choose]
  split <;> first | rfl | contradiction

/-- D3. Each output restores both original keys, has actual evidence and
occurs once by position even if the keys or the alias paths repeat. -/
theorem table_exact (hw : 0 ≤ p.weight) (rows : RawDirectory γ)
    (xs ys : List ℕ) (x y : ℕ → RawName) :
    let out := p.result rows xs ys x y
    (out.map Prod.fst).Nodup ∧ (∀ row ∈ out, row.2.2.2 ≠ none) ∧
    ∀ i j a b v, ((i,j),a,b,some v) ∈ out ↔
      i ∈ xs ∧ j ∈ ys ∧ x i = a ∧ y j = b ∧
      possible p rows a b v ∧ ∀ s, possible p rows a b s → v ≤ s := by
  dsimp only [result]
  refine ⟨?_,?_,?_⟩
  · rw [List.map_map]
    change ((bindRows x y _).map Prod.fst).Nodup
    rw [indices,indices_preserved]
    exact (join_eq_filter _ _ _ _).1
  · intro row hr
    obtain ⟨⟨⟨i,j⟩,a,b⟩,h,rfl⟩ := List.mem_map.mp hr
    rw [indices,bind_eq_source] at h
    obtain ⟨_,_,qual,rfl,rfl⟩ := h
    exact Option.ne_none_iff_isSome.mpr ((p.present _ _ _).mpr qual)
  · intro i j a b v
    constructor
    · intro hr
      obtain ⟨⟨⟨i',j'⟩,a',b'⟩,h,eq⟩ := List.mem_map.mp hr
      simp only [Prod.mk.injEq] at eq
      obtain ⟨⟨rfl,rfl⟩,rfl,rfl,he⟩ := eq
      rw [indices,bind_eq_source] at h
      exact ⟨h.1,h.2.1,h.2.2.2.1,h.2.2.2.2,(p.score_iff hw _ _ _ _).mp he⟩
    · rintro ⟨hi,hj,rfl,rfl,w⟩
      have he := (p.score_iff hw _ _ _ _).mpr w
      refine List.mem_map.mpr ⟨((i,j),x i,y j),?_,by simp [he]⟩
      rw [indices,bind_eq_source]
      exact ⟨hi,hj,(p.present _ _ _).mp (by rw [he]; rfl),rfl,rfl⟩

/-- A pair appears exactly when it has any admissible witness. This
requires no assumption about existence or uniqueness of minimizing paths. -/
theorem table_complete (hw : 0 ≤ p.weight) (rows : RawDirectory γ)
    (xs ys : List ℕ) (x y : ℕ → RawName) (i j : ℕ) :
    (∃ v, ((i,j),x i,y j,some v) ∈ p.result rows xs ys x y) ↔
      i ∈ xs ∧ j ∈ ys ∧ ∃ v, possible p rows (x i) (y j) v := by
  have h : Monotone (p.weight * ·) := fun _ _ t => mul_le_mul_of_nonneg_left t hw
  have e := witness_minimum p.weight h (p.raw (x i) (y j)) (p.links rows).toFinset
    (fun k => matchNames p.q p.left (p.clean (x i)) (some k))
    (fun k => matchNames p.q p.right (p.clean (y j)) (some k))
  simp only [witnessed,raw,matcher_exact,List.mem_toFinset,mem_links] at e
  simp only [(p.table_exact hw rows xs ys x y).2.2, true_and, exists_and_left]
  exact and_congr_right fun _ => and_congr_right fun _ => e

/-- Without the second community listed for "a" the two rows would not
match. The punctuation is deleted for matching and restored on output. -/
theorem second_path :
    let search : StringSearch := ⟨id,(· == '.'),(· == ' '),1,0,0,0,3/2⟩
    let rows : RawDirectory ℕ := [(some ['a'],some 1),(some ['a'],some 2),(some ['b'],some 2)]
    search.result rows [1] [1] (fun _ => some ['a','.']) (fun _ => some ['b']) =
      [((1,1),some ['a','.'],some ['b'],some 0)] := by decide +kernel

end Patched.StringSearch
end LinkOrgsV
