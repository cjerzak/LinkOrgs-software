module
public import LinkOrgsV.PatchedModel
public import LinkOrgsV.Matcher
public import LinkOrgsV.Network
public import LinkOrgsV.Normalize

@[expose] public section
namespace LinkOrgsV.Patched
open Spec
variable {α β γ : Type}

/-- The raw pair enumeration retains the two row positions. -/
theorem mem_hits (xs ys : List ℕ) (keep : ℕ × ℕ → Bool) (i j : ℕ) :
    (i,j) ∈ hits xs ys keep ↔ i ∈ xs ∧ j ∈ ys ∧ keep (i,j) = true := by
  simp [hits,and_assoc]

/-- D3. The full join is the matching subset of the product, with each
row identifier pair appearing once even if it has multiple paths. -/
theorem join_eq_filter (xs ys : List ℕ) (d g : ℕ × ℕ → Bool) :
    (joined xs ys d g).Nodup ∧
    (joined xs ys d g).toFinset =
      rowPairs xs.toFinset ys.toFinset (fun ij => d ij = true ∨ g ij = true) := by
  refine ⟨List.nodup_dedup _,?_⟩
  ext ⟨i,j⟩
  simp only [joined,List.mem_toFinset,List.mem_dedup,List.mem_append,mem_hits,
    rowPairs,Finset.mem_filter,Finset.mem_product]
  tauto

/-- F1, F6, F7 and F19 at the level of source values. The join keeps both
original observations, independently of matching-key equality or type.
Column spelling and rendering of R types are separately tested. -/
theorem bind_eq_source (x : ℕ → α) (y : ℕ → β) (xs ys : List ℕ)
    (d g : ℕ × ℕ → Bool) (i j : ℕ) (a : α) (b : β) :
    ((i,j),a,b) ∈ bindRows x y (joined xs ys d g) ↔
      i ∈ xs ∧ j ∈ ys ∧ (d (i,j) = true ∨ g (i,j) = true) ∧ x i = a ∧ y j = b := by
  simp [bindRows,joined,mem_hits]
  tauto

theorem indices_preserved (x : ℕ → α) (y : ℕ → β) (xs ys : List ℕ)
    (d g : ℕ × ℕ → Bool) :
    (bindRows x y (joined xs ys d g)).map Prod.fst = joined xs ys d g := by
  simp [bindRows,Function.comp_def]

theorem joined_size (x : ℕ → α) (y : ℕ → β) (xs ys : List ℕ)
    (d g : ℕ × ℕ → Bool) :
    (bindRows x y (joined xs ys d g)).length =
      (rowPairs xs.toFinset ys.toFinset (fun ij => d ij = true ∨ g ij = true)).card := by
  obtain ⟨unique,eq⟩ := join_eq_filter xs ys d g
  rw [← eq,List.toFinset_card_of_nodup unique,bindRows,List.length_map]

/-- If all rows in the two groups qualify, an m by n repeated-key group
produces m·n rows. Distinct positions can carry identical values. -/
theorem repeated_rows (x : ℕ → α) (y : ℕ → β) (xs ys : List ℕ)
    (hx : xs.Nodup) (hy : ys.Nodup) (d g : ℕ × ℕ → Bool)
    (all : ∀ i ∈ xs, ∀ j ∈ ys, d (i,j) = true ∨ g (i,j) = true) :
    (bindRows x y (joined xs ys d g)).length = xs.length * ys.length := by
  rw [joined_size,rowPairs,Finset.filter_true_of_mem,Finset.card_product,
      List.toFinset_card_of_nodup hx,List.toFinset_card_of_nodup hy]
  rintro ⟨i,j⟩ h
  rw [Finset.mem_product] at h
  exact all i (List.mem_toFinset.mp h.1) j (List.mem_toFinset.mp h.2)

/-- The six possible pairs survive even if all observed names are the same
and every pair is also a network hit. -/
theorem six_rows :
    (bindRows (fun _ => "apple") (fun _ => "apple")
      (joined [1,2] [1,2,3] (fun _ => true) (fun _ => true))).length = 6 :=
  repeated_rows _ _ _ _ (by decide) (by decide) _ _ (by simp)

theorem returned_iff (q : ℕ) (t : ℚ) (x y : Option (List Char)) :
    (matchNames q t x y).isSome = true ↔ qualifies t (nameDistance q x y) := by
  rw [Option.isSome_iff_exists]
  simp only [matcher_exact,qualifies]

/-- Combined T5–T7 statement. The original observations are indexed by
position. The x and y keys below are the results of preprocessing, and the
directory sides contain admitted distances before community reduction. -/
theorem linkage_eq_filter (xs ys : List ℕ) (x y : ℕ → Option (List Char)) (q : ℕ) (t : ℚ)
    (r : ℝ) (cs : List γ) (l u : ℕ → γ → List ℝ) :
    let direct := fun ij : ℕ × ℕ => (matchNames q t (x ij.1) (y ij.2)).isSome
    let via := fun ij : ℕ × ℕ =>
      (combine (Corrected.pathScore r) none cs (l ij.1) (u ij.2)).isSome
    let rows := joined xs ys direct via
    rows.Nodup ∧ ∀ i j, (i,j) ∈ rows ↔ i ∈ xs ∧ j ∈ ys ∧
      (qualifies t (nameDistance q (x i) (y j)) ∨
       ∃ c ∈ cs, l i c ≠ [] ∧ u j c ≠ []) := by
  classical
  intro direct via rows
  obtain ⟨unique,eq⟩ := join_eq_filter xs ys direct via
  refine ⟨unique,fun i j => ?_⟩
  unfold rows
  rw [← List.mem_toFinset,eq]
  simp [rowPairs,direct,via,returned_iff,emitted_iff,and_assoc]

end LinkOrgsV.Patched
