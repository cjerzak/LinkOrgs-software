module
public import LinkOrgsV.PatchedModel
public import LinkOrgsV.Equiv
public import LinkOrgsV.Jaccard

@[expose] public section
namespace LinkOrgsV.Patched
open Spec

private theorem filter_count {α : Type} [DecidableEq α] [BEq α] [LawfulBEq α] (keys : Finset α) (items : List α) :
    (items.filter fun x => decide (x ∈ keys)).length =
      ∑ k ∈ keys, items.count k := by
  induction items with
  | nil => simp
  | cons a items ih =>
    simp only [List.count_cons,beq_iff_eq,Finset.sum_add_distrib,
      Finset.sum_ite_eq keys a (fun _ => (1:ℕ))]
    by_cases h : a ∈ keys <;> simp [h,ih]

/-- The hand translation of PFuzzyDiscreteInternal.R 151–159 counts the
same occurrences as tabulating the postings of each distinct query key. -/
theorem tabulate_postings (q : ℕ) (x y : List Char) :
    (postings q x y).length = ∑ g ∈ (windows q x).toFinset, (windows q y).count g := by
  rw [← filter_count (windows q x).toFinset (windows q y),postings]
  simp

/-- T5. Even if several occurrences of a window appear in the candidate,
the support of the posting list is exactly the intersection. -/
theorem posting_support (q : ℕ) (x y : List Char) :
    (postings q x y).toFinset = gramSet q x ∩ gramSet q y := by
  ext g
  simp [postings,windows,gramSet,and_comm]

theorem posting_bound (q : ℕ) (x y : List Char) :
    (gramSet q x ∩ gramSet q y).card ≤ (postings q x y).length := by
  rw [← posting_support]
  exact List.toFinset_card_le _

/-- F2, F8 and F11. The optional screen never removes a qualifying pair,
even with repetitions. This covers both overlap tests and both short sides. -/
theorem candidate_complete (q : ℕ) (t : ℚ) (x y : List Char)
    (h : jaccard (gramSet q x) (gramSet q y) ≤ t) : candidate q t x y = true := by
  unfold candidate
  split
  · rfl
  · next branch =>
    push Not at branch
    have hc := posting_bound q x y
    have ha := nonempty_grams x q branch.2.1
    rw [decide_eq_true_eq]
    split
    · next limit =>
      have h₂ := half_overlap _ _ (h.trans limit)
      change ((gramSet q x).card + 1)/2 ≤ _
      omega
    · exact (jaccard_below_one _ _ ha (h.trans_lt branch.1)).trans_le hc

/-- The short-query rule agrees with the set specification. In particular
two empty sets are a zero-distance pair, even when the raw strings differ. -/
theorem distance_eq_spec (q : ℕ) (x y : List Char) :
    distance q x y = jaccard (gramSet q x) (gramSet q y) := by
  unfold distance
  split
  · next hx =>
    rw [empty_grams x q hx]
    split
    · next hy => simp [empty_grams y q hy,jaccard]
    · next hy =>
      have hp := Finset.card_pos.mpr (nonempty_grams y q (Nat.le_of_not_gt hy))
      simp [jaccard,hp.ne']
  · rfl

/-- Soundness and completeness together, including the actual value,
equality at the cutoff, and any missing name. -/
theorem matcher_exact (q : ℕ) (t : ℚ) (x y : Option (List Char)) (v : ℚ) :
    matchNames q t x y = some v ↔ nameDistance q x y = some v ∧ v ≤ t := by
  cases x with
  | none => simp [matchNames,nameDistance]
  | some a =>
    cases y with
    | none => simp [matchNames,nameDistance]
    | some b =>
      change Model.accept (candidate q t a b) t (some (distance q a b)) = some v ↔
        some (jaccard (gramSet q a) (gramSet q b)) = some v ∧ v ≤ t
      rw [distance_eq_spec]
      constructor
      · exact LinkOrgsV.matcher_sound
      · rintro ⟨e,le⟩
        have he := Option.some.inj e
        have hc := candidate_complete q t a b (he.trans_le le)
        simp [Model.accept,hc,he,le]

theorem matcher_complete (q : ℕ) (t : ℚ) (x y : Option (List Char))
    (h : qualifies t (nameDistance q x y)) : (matchNames q t x y).isSome = true := by
  obtain ⟨v,e,le⟩ := h
  rw [(matcher_exact q t x y v).mpr ⟨e,le⟩]
  rfl

theorem matcher_sound (q : ℕ) (t : ℚ) (x y : Option (List Char)) (v : ℚ)
    (h : matchNames q t x y = some v) : nameDistance q x y = some v ∧ v ≤ t :=
  (matcher_exact q t x y v).mp h

/-- F8. Candidate counts can differ by orientation. The final hit and
reported score are symmetric for every fixed Jaccard cutoff. -/
theorem matcher_swap (q : ℕ) (t : ℚ) (x y : Option (List Char)) :
    matchNames q t x y = matchNames q t y x := by
  apply Option.ext
  intro v
  rw [matcher_exact, matcher_exact, name_symmetric q x y]

/-- All other distances use the exhaustive candidate branch. Their
soundness and completeness need no assumption on the metric. -/
theorem exhaustive_exact {α : Type} [LinearOrder α] (t : α) (d : Option α) (v : α) :
    Model.accept true t d = some v ↔ d = some v ∧ v ≤ t := by
  constructor
  · exact LinkOrgsV.matcher_sound
  · rintro ⟨rfl,h⟩
    simp [Model.accept,h]

/-- Reversing the worker orientation is invisible for any symmetric score.
This includes restoration of both original integer row numbers. -/
theorem oriented_eq {α β : Type} (f : α → α → Option β)
    (symm : ∀ x y, f x y = f y x) (swap : Bool) (i j : ℕ) (x y : α) :
    oriented f swap i j x y = (f x y).map (fun v => ((i,j),v)) := by
  cases swap <;> simp [oriented,Model.restore,symm y x]

theorem indexed_exact (q : ℕ) (t : ℚ) (x y : Option (List Char)) (i j : ℕ)
    (swap : Bool) (pair : ℕ × ℕ) (v : ℚ) :
    oriented (matchNames q t) swap i j x y = some (pair,v) ↔
    pair = (i,j) ∧ nameDistance q x y = some v ∧ v ≤ t := by
  rw [oriented_eq _ (matcher_swap q t)]
  simp [matcher_exact,eq_comm (a:=pair),and_comm]

/-- The historical incompleteness witness now passes at the exact cutoff. -/
theorem aba_bab :
    matchNames 2 0 (some "aba".toList) (some "bab".toList) = some 0 ∧
    matchNames 2 0 (some "a".toList) (some []) = some 0 ∧
    matchNames 2 1 none (some []) = none := by decide +kernel

end LinkOrgsV.Patched
