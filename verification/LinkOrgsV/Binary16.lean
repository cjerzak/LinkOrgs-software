module
public import LinkOrgsV.Equiv

/-! T1 level 3. Exact binary16 decoding, including subnormals. The
link between each bit pattern and the recorded CPU run is trusted. -/
@[expose] public section
namespace LinkOrgsV.Binary16

def decode (bits : ℕ) : Option ℚ :=
  let sign : ℚ := if bits / 32768 = 1 then -1 else 1
  let e := bits / 1024 % 32
  let f := bits % 1024
  if bits ≥ 65536 ∨ e = 31 then none
  else if e = 0 then some (sign * f / 2 ^ 24)
  else if e ≥ 25 then some (sign * (1024 + f) * 2 ^ (e-25))
  else some (sign * (1024 + f) / 2 ^ (25-e))

/-- Exact squared reference for the four recorded input words of a
two-dimensional comparison, before the final square root. -/
def reference (a b c d : ℕ) : Option ℚ := do
  let x ← decode a
  let y ← decode b
  let u ← decode c
  let v ← decode d
  return 1/10000 + ((x-u)^2 + (y-v)^2)/2

def certify (a b c d z : ℕ) (ε : ℚ) : Bool :=
  match reference a b c d, decode z with
  | some r, some q =>
    decide (0 ≤ r ∧ 0 ≤ ε ∧ 0 ≤ q ∧ (q-ε)^2 ≤ r ∧ r ≤ (q+ε)^2)
  | _, _ => false

/-- Interpret a successful rational certificate as an absolute error bound
on the real square root. Squaring the lower endpoint is conservative. -/
theorem certificate_sound (a b c d z : ℕ) (ε : ℚ) (h : certify a b c d z ε = true) :
    ∃ r q, reference a b c d = some r ∧ decode z = some q ∧
      |(q:ℝ) - Real.sqrt (r:ℝ)| ≤ (ε:ℝ) := by
  cases hr : reference a b c d with
  | none => simp [certify, hr] at h
  | some r =>
    cases hq : decode z with
    | none => simp [certify, hr, hq] at h
    | some q =>
      simp only [certify,hr,hq,decide_eq_true_eq] at h
      obtain ⟨hr₀,he,hq₀,hl,hu⟩ := h
      have l : (q:ℝ) - ε ≤ Real.sqrt (r:ℝ) :=
        Real.le_sqrt_of_sq_le (by exact_mod_cast hl)
      have u : Real.sqrt (r:ℝ) ≤ (q:ℝ) + ε :=
        Real.sqrt_le_iff.mpr ⟨by positivity, by exact_mod_cast hu⟩
      exact ⟨r,q,rfl,rfl,abs_le.mpr ⟨by linarith, by linarith⟩⟩

/-- T1. Every successful certificate bounds the discrepancy from the
actual traced real-valued program at these decoded input coordinates. -/
theorem certificate_vs_export (a b c d z : ℕ) (ε : ℚ)
    (h : certify a b c d z ε = true) :
    ∃ x y u v q, decode a = some x ∧ decode b = some y ∧
      decode c = some u ∧ decode d = some v ∧ decode z = some q ∧
      |(q : ℝ) - Baseline.colDists (n := 1) ![(x:ℝ), (y:ℝ)]
        (fun i _ => ![(u:ℝ), (v:ℝ)] i) 0| ≤ (ε:ℝ) := by
  obtain ⟨r,q,hr,hq,he⟩ := certificate_sound _ _ _ _ _ _ h
  cases ha : decode a <;> simp [reference,ha] at hr
  case some x =>
    cases hb : decode b <;> simp [hb] at hr
    case some y =>
      cases hc : decode c <;> simp [hc] at hr
      case some u =>
        cases hd : decode d <;> simp [hd] at hr
        case some v =>
          subst r
          refine ⟨x,y,u,v,q,rfl,rfl,rfl,rfl,hq,?_⟩
          rw [colDists_eq_spec, Spec.smoothed, Spec.squared, Fin.sum_univ_two]
          push_cast at he
          simpa using he

theorem decoder_boundaries :
    decode 0x8000 = some 0 ∧ decode 0x0001 = some (1 / 2^24) ∧
    decode 0x3c00 = some 1 ∧ decode 0xbc00 = some (-1) ∧
    decode 0x7bff = some 65504 ∧ decode 0x7c00 = none ∧ decode 0x7e00 = none := by
  decide +kernel

end LinkOrgsV.Binary16
