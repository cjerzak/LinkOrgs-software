-- Stand-in for the Mathlib header: reads ℝ as double precision so the text can be run.
abbrev ℕ := Nat
abbrev ℝ := Float
def Real.sqrt : ℝ → ℝ := Float.sqrt
def Real.exp : ℝ → ℝ := Float.exp
def Real.log : ℝ → ℝ := Float.log
def finSum {n : Nat} (f : Fin n → ℝ) : ℝ := (List.finRange n).foldl (fun s i => s + f i) 0
macro "∑ " x:ident " : " t:term ", " b:term:67 : term => `(finSum fun ($x : $t) => $b)
instance : NatCast Float where natCast := Float.ofNat
