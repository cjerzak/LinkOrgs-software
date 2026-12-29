module
public import LinkOrgsV.Embedding

/-! Concrete T1 checks on the returned R doubles from both approved paths.
Sign, exponent and significand follow IEEE binary64 (11 exponent bits,
52 explicit fraction bits, exponent bias 1023). Signed zero maps to zero.
The association between the input/output words and a run remains trusted. -/
@[expose] public section
namespace LinkOrgsV.Binary64

def decode (bits : ℕ) : Option ℚ :=
  let s : ℚ := if bits ≥ 2^63 then -1 else 1
  let e := bits / 2^52 % 2048
  let f : ℕ := bits % 2^52
  if bits ≥ 2^64 ∨ e = 2047 then none
  else if e = 0 then some (s * f / 2^1074)
  else if e ≥ 1075 then some (s * (2^52 + f) * 2^(e-1075))
  else some (s * (2^52 + f) / 2^(1075-e))

/-- Exact arithmetic on the decoded coordinates, before the square root. -/
def meanSquare (x y u v : ℚ) : ℚ := ((x-u)^2 + (y-v)^2)/2

def certify (a b c d z : ℕ) (ε : ℚ) : Bool :=
  match decode a, decode b, decode c, decode d, decode z with
  | some x, some y, some u, some v, some q =>
    let r := meanSquare x y u v
    decide (0 ≤ ε ∧ 0 ≤ q ∧ (q ≤ ε ∨ (q-ε)^2 ≤ r) ∧ r ≤ (q+ε)^2)
  | _, _, _, _, _ => false

private theorem within (q r ε : ℚ) (he : 0 ≤ ε) (hq : 0 ≤ q)
    (lo : q ≤ ε ∨ (q-ε)^2 ≤ r) (hi : r ≤ (q+ε)^2) :
    |(q:ℝ) - Real.sqrt (r:ℝ)| ≤ (ε:ℝ) := by
  have l : (q:ℝ) - ε ≤ Real.sqrt (r:ℝ) := by
    rcases lo with h | h
    · exact (sub_nonpos.mpr (by exact_mod_cast h)).trans (Real.sqrt_nonneg _)
    · exact Real.le_sqrt_of_sq_le (by exact_mod_cast h)
  have u : Real.sqrt (r:ℝ) ≤ (q:ℝ) + ε :=
    Real.sqrt_le_iff.mpr ⟨by positivity, by exact_mod_cast hi⟩
  exact abs_le.mpr ⟨by linarith,by linarith⟩

/-- The error bound applies to either captured real-valued program. No
assumption on the intermediate floating-point operations is needed. -/
theorem certificate_vs_exports (a b c d z : ℕ) (ε : ℚ) (h : certify a b c d z ε = true) :
    ∃ x y u v q, decode a = some x ∧ decode b = some y ∧
      decode c = some u ∧ decode d = some v ∧ decode z = some q ∧
      |(q:ℝ) - Corrected.rDist ![(x:ℝ),(y:ℝ)] ![(u:ℝ),(v:ℝ)]| ≤ (ε:ℝ) ∧
      |(q:ℝ) - Corrected.colDists (n := 1) ![(x:ℝ),(y:ℝ)]
          (fun i _ => ![(u:ℝ),(v:ℝ)] i) 0| ≤ (ε:ℝ) := by
  unfold certify at h
  split at h
  · next x y u v q ha hb hc hd hz =>
    simp only [decide_eq_true_eq] at h
    obtain ⟨he,hq,hl,hu⟩ := h
    have bound := within q (meanSquare x y u v) ε he hq hl hu
    unfold meanSquare at bound
    push_cast at bound
    refine ⟨x,y,u,v,q,ha,hb,hc,hd,hz,?_⟩
    rw [Corrected.rDist_eq_spec,Corrected.colDists_eq_spec,
        Spec.embedding_eq_rms]
    simpa [Spec.squared,Fin.sum_univ_two] using bound
  · contradiction

set_option exponentiation.threshold 2048 in
theorem decoder_boundaries :
    decode 0x8000000000000000 = some 0 ∧
    decode 0x0000000000000001 = some (1/2^1074) ∧
    decode 0x0010000000000000 = some (1/2^1022) ∧
    decode 0x3ff0000000000000 = some 1 ∧
    decode 0xbff0000000000000 = some (-1) ∧
    decode 0x7fefffffffffffff = some ((2^53-1)*2^971) ∧
    decode 0x7ff0000000000000 = none ∧ decode 0x7ff8000000000000 = none := by
  decide +kernel

end LinkOrgsV.Binary64
