module
public import LinkOrgsV.PatchedModel

@[expose] public section
namespace LinkOrgsV

/-- T7. The Boolean indicates whether the preceding emitted character
was an ASCII space. Leading and trailing single spaces are permitted. -/
def Spec.singleSpaces (prev : Bool) : List Char → Prop
  | [] => True
  | c :: cs => (c = ' ' → prev = false) ∧ singleSpaces (c == ' ') cs

namespace Patched
variable (lower : Char → Char) (punct white : Char → Bool)

/-- The normalized output has no repeated spaces. This part is independent
of case folding and the punctuation predicate. -/
theorem spaces_single (hw : white ' ' = true) (prev : Bool) (s : List Char) :
    Spec.singleSpaces prev (spaces white prev s) := by
  induction s generalizing prev with
  | nil => simp [spaces,Spec.singleSpaces]
  | cons c cs ih =>
    cases wc : white c with
    | true =>
      cases prev <;> simp [spaces,wc,Spec.singleSpaces,ih]
    | false =>
      have hne : c ≠ ' ' := fun e => by subst c; simp [hw] at wc
      have ne : (c == ' ') = false := by simpa using hne
      simp [spaces,wc,Spec.singleSpaces,hne,ne,ih]

theorem preprocess_no_repeated_spaces (hw : white ' ' = true) (s : List Char) :
    Spec.singleSpaces false (preprocess lower punct white s) :=
  spaces_single white hw _ _

/-- Once every character has been folded and stripped of punctuation, a
second pass only reexamines the canonical single spaces written by the first. -/
private theorem fixed_output (hl : lower ' ' = ' ') (hp : punct ' ' = false)
    (hw : white ' ' = true) (prev : Bool) (s : List Char)
    (hc : ∀ c ∈ s, lower c = c ∧ punct c = false) :
    spaces white prev (((spaces white prev s).map lower).filter fun c => !punct c) =
    spaces white prev s := by
  induction s generalizing prev with
  | nil => simp [spaces]
  | cons c cs ih =>
    obtain ⟨lc,pc⟩ := hc c (by simp)
    have tail (b) := ih b (fun a ha => hc a (List.mem_cons_of_mem c ha))
    cases wc : white c with
    | true => cases prev <;> simp [spaces,wc,hw,hl,hp,tail]
    | false => simp [spaces,wc,lc,pc,tail]

/-- T7. Only idempotent per-character lowercasing and stability of the
space character are required. No general Unicode semantics are asserted. -/
theorem preprocess_idempotent (hid : ∀ c, lower (lower c) = lower c)
    (hl : lower ' ' = ' ') (hp : punct ' ' = false) (hw : white ' ' = true)
    (s : List Char) :
    preprocess lower punct white (preprocess lower punct white s) =
      preprocess lower punct white s := by
  apply fixed_output lower punct white hl hp hw
  intro c h
  obtain ⟨hm,hp⟩ := List.mem_filter.mp h
  obtain ⟨a,_,rfl⟩ := List.mem_map.mp hm
  exact ⟨hid a,by simpa using hp⟩

/-- F10. Historical LinkOrgs.R 543–568 at 7e33acd (evidence/baseline.sha256)
collapsed spaces before deleting punctuation. This witness needs just the
ASCII space and ampersand classes and identity case folding. -/
theorem punctuation_example :
    let w := fun c : Char => c == ' '
    let p := fun c : Char => c == '&'
    let old := fun s => (spaces w false s).filter (fun c => !p c)
    let s := "johnson & johnson".toList
    old s = "johnson  johnson".toList ∧ old (old s) ≠ old s ∧
    preprocess id p w s = "johnson johnson".toList := by decide +kernel

theorem identity_example (s : List Char) :
    let p := fun c : Char => c == '&'
    let w := fun c : Char => c == ' '
    preprocess id p w (preprocess id p w s) = preprocess id p w s ∧
    Spec.singleSpaces false (preprocess id p w s) :=
  ⟨preprocess_idempotent _ _ _ (fun _ => rfl) rfl rfl rfl s,
   preprocess_no_repeated_spaces _ _ _ rfl s⟩

end Patched
end LinkOrgsV
