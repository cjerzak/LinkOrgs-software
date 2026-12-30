module
public import LinkOrgsV.PatchedModel
public import LinkOrgsV.Chunks

@[expose] public section
namespace LinkOrgsV.Patched

/-- T4, F12 and F15. Automatic limits and check mode cannot schedule
more nonempty blocks than available rows. -/
theorem workers_bounds (n request : ℕ) (cap : Bool) (hn : 0 < n) (hr : 0 < request) :
    0 < workers n request cap ∧ workers n request cap ≤ n ∧
    workers n request cap ≤ request ∧ (cap = true → workers n request cap ≤ 2) := by
  cases cap <;> simp [workers] <;> split <;> omega

theorem boundary_zero (n k : ℕ) : boundary n k 0 = 0 := by simp [boundary]

theorem boundary_end (n k : ℕ) (hk : 0 < k) : boundary n k k = n := by
  rw [boundary,min_eq_right (Nat.mod_lt n hk).le,Nat.div_add_mod]

/-- The cumulative boundary grows by exactly the block size assigned by
rep.int, including the initial remainder blocks. -/
theorem block_size (n k i : ℕ) :
    boundary n k (i+1) = boundary n k i + (n/k + if i < n%k then 1 else 0) := by
  unfold boundary
  rw [Nat.succ_mul]
  split <;> omega

theorem boundary_step (n k i : ℕ) : boundary n k i ≤ boundary n k (i+1) := by
  rw [block_size]
  exact Nat.le_add_right _ _

theorem nonempty_blocks (n request : ℕ) (cap : Bool) (hn : 0 < n) (hr : 0 < request) :
    let k := workers n request cap
    ∀ i < k, boundary n k i < boundary n k (i+1) := by
  obtain ⟨hk,hkn,_⟩ := workers_bounds n request cap hn hr
  have := Nat.div_pos hkn hk
  intro k i _
  rw [block_size]
  dsimp only [k]
  omega

/-- Concatenation has exact order, no gaps and no repeated work. -/
theorem chunks_partition (n request : ℕ) (cap : Bool) (hn : 0 < n) (hr : 0 < request) :
    (blocks n request cap).flatten = List.range' 1 n := by
  have hk := (workers_bounds n request cap hn hr).1
  unfold blocks
  dsimp only
  rw [LinkOrgsV.chunks_partition _ _ (boundary_zero _ _) (fun i _ => boundary_step _ _ i),
      boundary_end _ _ hk]

/-- The equality is valid even if each input row emits zero or many pairs.
parLapply and independent deterministic worker execution remain trusted. -/
theorem parallel_eq_sequential {α : Type} (work : ℕ → List α)
    (n request : ℕ) (cap : Bool) (hn : 0 < n) (hr : 0 < request) :
    ((blocks n request cap).map fun rows => rows.flatMap work).flatten =
      (List.range' 1 n).flatMap work := by
  have hk := (workers_bounds n request cap hn hr).1
  unfold blocks
  dsimp only
  rw [LinkOrgsV.parallel_eq_sequential work _ _ (boundary_zero _ _)
      (fun i _ => boundary_step _ _ i),boundary_end _ _ hk]

theorem check_time_example :
    (blocks 60 4 true).map List.length = [30,30] ∧
    (blocks 55 62 false).map List.length = [14,14,14,13] := by decide +kernel

end LinkOrgsV.Patched
