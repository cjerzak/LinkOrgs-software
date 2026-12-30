module
public import LinkOrgsV.Equiv

@[expose] public section
namespace LinkOrgsV
open Model

/-- The concatenation is an equality of lists, stronger than set coverage. -/
theorem chunks_partition (b : ℕ → ℕ) (k : ℕ) (hz : b 0 = 0)
    (step : ∀ i < k, b i ≤ b (i+1)) :
    (chunks b k).flatten = List.range' 1 (b k) := by
  induction k with
  | zero => simp [chunks, hz]
  | succ k ih =>
    have hm := step k (Nat.lt_succ_self _)
    rw [chunks, List.flatten_append, ih (fun i hi => step i (by omega))]
    simp only [List.flatten_cons, List.flatten_nil, List.append_nil]
    rw [Nat.add_comm (b k), List.range'_append_1, Nat.add_sub_of_le hm]

/-- In the original progression, k ≤ n-1 gives a gap strictly greater
than one. Any nearest-integer rule is then strictly increasing. -/
theorem rounded_step (n k : ℕ) (hk : 0 < k) (hkn : k < n) (b : ℕ → ℕ)
    (rounding : ∀ i ≤ k, |(b i : ℝ) - breakAt n k i| ≤ 1/2) (i : ℕ) (hi : i < k) :
    b i < b (i+1) := by
  have h₁ := (abs_le.mp (rounding i hi.le)).2
  have h₂ := (abs_le.mp (rounding (i+1) hi)).1
  have gap : breakAt n k i + 1 < breakAt n k (i+1) := by
    have h : (k:ℝ) + 1 ≤ (n:ℝ) := by exact_mod_cast hkn
    unfold breakAt
    push_cast
    field_simp
    linarith
  have : (b i:ℝ) < b (i+1) := by linarith
  exact_mod_cast this

/-- T4. The original R split, assuming rounded endpoints 0 and n, nearest
integers and execution of every configured worker. Floating seq is trusted. -/
theorem baseline_chunks (n k : ℕ) (hk : 0 < k) (hkn : k < n) (b : ℕ → ℕ)
    (hz : b 0 = 0) (he : b k = n)
    (rounding : ∀ i ≤ k, |(b i : ℝ) - breakAt n k i| ≤ 1/2) :
    (chunks b k).flatten = List.range' 1 n := by
  rw [chunks_partition b k hz (fun i hi => (rounded_step n k hk hkn b rounding i hi).le), he]

/-- There cannot be k nonempty consecutive chunks for fewer than k rows. -/
theorem excess_workers (b : ℕ → ℕ) (n k : ℕ) (he : b k = n) (h : n < k) :
    ¬ (∀ i < k, b i < b (i+1)) := by
  intro step
  have large (i : ℕ) (hi : i ≤ k) : i ≤ b i := by
    induction i with
    | zero => omega
    | succ i ih => exact Nat.succ_le_of_lt ((ih (by omega)).trans_lt (step i hi))
  have := large k le_rfl
  omega

/-- Concatenating the results of a pure row worker preserves order and
multiplicity, including when a worker emits no pairs for a row. -/
theorem parallel_eq_sequential {α : Type} (work : ℕ → List α) (b : ℕ → ℕ)
    (k : ℕ) (hz : b 0 = 0) (step : ∀ i < k, b i ≤ b (i+1)) :
    ((chunks b k).map (fun rows => rows.flatMap work)).flatten =
    (List.range' 1 (b k)).flatMap work := by
  rw [← chunks_partition b k hz step]
  induction chunks b k with
  | nil => rfl
  | cons a as ih => simp [ih]

end LinkOrgsV
