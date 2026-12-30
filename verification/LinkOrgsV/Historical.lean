module
public import LinkOrgsV.Transfer

/-!
TRUSTED historical control flow at 7e33acddbc1ed84f1bcfd7bb54f1592f5a2dca17.
See evidence/baseline.sha256 for all LinkOrgs/R/LinkOrgs_ file hashes.
The earlier models isolate the arithmetic. These definitions record the
branches which determine when the set and score interpretations apply.
-/
@[expose] public section
namespace LinkOrgsV.Historical

/-- AssessMatches.R 72–80. Subsetting a matrix to one surviving row
without drop=FALSE loses a dimension. Truth subsetting needs predictions. -/
def shapeLoss {α : Type} [DecidableEq α] (p t : List α) : Bool :=
  decide ((1 < p.length ∧ p.toFinset.card = 1) ∨
          (0 < p.length ∧ 1 < t.length ∧ t.toFinset.card = 1))

/-- AssessMatches.R 64–89. Model successful conversion of keys into labels
and a representable total. Distinct labels must denote distinct key pairs.
Explicit signed subtraction represents the invalid-universe case as well. -/
def assess {α : Type} [DecidableEq α] (total : ℕ) (p t : List α) :
    Option (ℕ × ℕ × ℕ × ℤ) :=
  if shapeLoss p t then none
  else
    let c := Model.counts total p t
    let fn := if p = [] then t.length else c.2.2.1
    some (c.1,c.2.1,fn,(total:ℤ) - c.1 - c.2.1 - fn)

/-- T3. State the historical shape and empty-prediction preconditions
explicitly. Within this domain the signed subtraction is nonnegative. -/
theorem assess_agrees {α : Type} [DecidableEq α] (U : Finset α) (p t : List α)
    (hp : p.toFinset ⊆ U) (ht : t.toFinset ⊆ U) (hs : shapeLoss p t = false)
    (he : p = [] → t.Nodup) :
    let c := Spec.counts U p.toFinset t.toFinset
    assess U.card p t = some (c.1,c.2.1,c.2.2.1,(c.2.2.2:ℤ)) := by
  let c := Spec.counts U p.toFinset t.toFinset
  have hfn : (if p = [] then t.length else c.2.2.1) = c.2.2.1 := by
    split
    · next h =>
      have hn := he h
      simp [c,Spec.counts,h,List.toFinset_card_of_nodup hn]
    · rfl
  have hsum : c.1 + c.2.1 + c.2.2.1 + c.2.2.2 = U.card :=
    Spec.counts_partition _ _ _ hp ht
  simp only [assess,hs,Bool.false_eq_true,ite_false,counts_correct U p t hp ht]
  change some (c.1,c.2.1,_,_) = some (c.1,c.2.1,c.2.2.1,(c.2.2.2:ℤ))
  rw [hfn]
  have hc : (U.card:ℤ) - c.1 - c.2.1 - c.2.2.1 = (c.2.2.2:ℤ) := by omega
  rw [hc]

theorem singleton_error : assess 4 [1,1] [1] = none := by decide +kernel

theorem empty_predictions :
    assess 4 ([] : List ℕ) [1,1,2] = some (0,0,3,1) ∧
    Spec.counts (α:=ℕ) {1,2,3,4} ∅ {1,2} = (0,0,2,2) := by decide +kernel

theorem negative_count : assess 1 [1] [1,2,3] = some (1,0,2,-2) := by decide +kernel

/-- PFuzzyDiscreteInternal.R 86–94, 135–148 and 190–195. `swapped` is
determined by table sizes, and the two output coordinates are restored. -/
def discrete {α : Type} [LinearOrder α] (metric : List Char → List Char → Option α)
    (limit : α) (swapped : Bool) (i j : ℕ) (x y : List Char) : Option ((ℕ × ℕ) × α) :=
  let (a,b) := if swapped then (y,x) else (x,y)
  let (u,v) := if swapped then (j,i) else (i,j)
  (Model.accept (Model.legacyCandidate a b) limit (metric a b)).map
    (fun d => (Model.restore swapped u v,d))

/-- T5. For a symmetric score this relates the oriented search to the
original query pair. Arbitrary scores satisfy matcher_sound in search order. -/
theorem discrete_sound {α : Type} [LinearOrder α]
    (metric : List Char → List Char → Option α) (symm : ∀ a b, metric a b = metric b a)
    (limit : α) (swapped : Bool) (i j : ℕ) (x y : List Char) (pair : ℕ × ℕ) (v : α)
    (h : discrete metric limit swapped i j x y = some (pair,v)) :
    pair = (i,j) ∧ metric x y = some v ∧ v ≤ limit := by
  cases swapped <;> simp [discrete,Model.restore] at h
  · exact ⟨h.2.symm,matcher_sound h.1⟩
  · rw [symm x y]
    exact ⟨h.2.symm,matcher_sound h.1⟩

/-- LinkOrgs.R 720–736, BuildHelpers.R 208–209. Historical treatment of
absent columns after the cleanup at LinkOrgs.R 663. -/
noncomputable def rawScore (r : ℝ) (direct left right : Option ℝ) : ℝ :=
  let via := do
    let a ← left
    let b ← right
    return Baseline.pathScore r a b
  via.getD 0 + direct.getD 0

/-- F21. Once the two named network columns are gone, the defaulted score
is spuriously perfect. The R fixture establishes that cleanup can do this. -/
theorem absent_columns :
    rawScore (3/2) none none none = 0 ∧
    rawScore (3/2) none (some (1/8)) (some (1/8)) = 3/16 := by
  norm_num [rawScore,Baseline.pathScore]

end LinkOrgsV.Historical
