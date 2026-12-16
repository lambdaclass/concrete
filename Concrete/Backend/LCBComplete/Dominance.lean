import LeanCompilerBackend.BoundedDominance

/-!
# The bounded dominance solver succeeds on every graph

The pinned package's solver (`BoundedDominance.oracleWithWork`) iterates a recurrence on one set of
block names per block and fails when its fuel runs out. `oracle_succeeds`: with the validator's
fuel, one more than the square of the number of blocks, it does not fail, whatever the graph. Each
round that is not the last removes a name from one of the sets, and at the start they hold at most
that many.

The package's recurrence is private, so `solve_ok` is stated for any function with its two
equations, and the use checks them by `rfl`.
-/

namespace Concrete.Backend.LCBComplete

open LeanCompilerBackend

/-- A fixed-point iteration whose step shrinks a size until it is stable ends within its fuel. -/
private theorem solve_ok {α : Type} [BEq α] [LawfulBEq α] {solve : Nat → α → Except String α}
    {step : α → α}
    (succ : ∀ fuel old, solve (fuel + 1) old =
      if step old == old then .ok (step old) else solve fuel (step old))
    (size : α → Nat) (Good : α → Prop)
    (down : ∀ a, Good a → Good (step a) ∧ (step a ≠ a → size (step a) < size a)) :
    ∀ fuel a, Good a → size a < fuel → ∃ b, solve fuel a = .ok b
  | 0, _, _, small => absurd small (Nat.not_lt_zero _)
  | fuel + 1, a, good, small => by
    rw [succ]
    by_cases same : step a = a
    · exact ⟨_, ite_eq_left (beq_iff_eq.mpr same)⟩
    · rw [ite_eq_right (by simpa using same)]
      have := down a good
      exact solve_ok succ size Good down fuel _ this.1 (by have := this.2 same; omega)

private theorem mapped_ok {α β : Type} {x : Except String α} {g : α → β} (ok : ∃ a, x = .ok a) :
    ∃ b, (do let a ← x; pure (g a)) = Except.ok b := by
  obtain ⟨a, rfl⟩ := ok
  exact ⟨_, rfl⟩

private def rows (names : List String) (sets : String → List String) : List (String × List String) :=
  names.map fun name => (name, sets name)

private def size (table : List (String × List String)) : Nat := (table.map (·.2.length)).sum

private theorem rows_lookup (names : List String) (sets : String → List String) (name : String) :
    ((rows names sets).lookup name).getD [] = if name ∈ names then sets name else [] := by
  induction names with
  | nil => rfl
  | cons head rest ih =>
    by_cases same : name = head
    · subst same; simp [rows]
    · have : (name == head) = false := beq_eq_false_iff_ne.mpr same
      simp only [rows, List.map_cons, List.lookup, this, List.mem_cons, same, false_or]
      exact ih

private theorem filter_mono {names : List String} {p q : String → Bool} (le : ∀ x, p x = true → q x = true) :
    List.Sublist (names.filter p) (names.filter q) := by
  have : names.filter p = (names.filter q).filter p := by
    rw [List.filter_filter]
    exact List.filter_congr fun x _ => by cases h : p x <;> simp [le x, h]
  rw [this]
  exact List.filter_sublist

/-- Smaller rows are the same rows, or fewer names. -/
private theorem rows_shrink {small big : String → List String} :
    ∀ {names : List String}, (∀ n ∈ names, List.Sublist (small n) (big n)) →
      size (rows names small) ≤ size (rows names big) ∧
        (rows names small ≠ rows names big → size (rows names small) < size (rows names big))
  | [], _ => ⟨Nat.le_refl _, fun ne => absurd rfl ne⟩
  | n :: names, sub => by
    obtain ⟨le, lt⟩ := rows_shrink fun m h => sub m (.tail _ h)
    have here := sub n (.head _)
    have len := here.length_le
    simp only [size, rows, List.map_cons, List.sum_cons] at le lt ⊢
    refine ⟨by omega, fun ne => ?_⟩
    by_cases same : small n = big n
    · have := lt fun eq => ne (by rw [same, eq])
      omega
    · have : (small n).length ≠ (big n).length := fun eq => same (here.eq_of_length eq)
      omega

/-- **The solver succeeds with the validator's fuel**, on any names, entry and predecessor lists. -/
theorem oracle_succeeds (names : List String) (entry : String) (preds : String → List String) :
    ∃ members, BoundedDominance.oracleWithWork names entry preds (names.length * names.length + 1) =
      .ok members := by
  suffices spec : ∃ members, BoundedDominance.oracle names entry preds
      (names.length * names.length + 1) = .ok members by
    obtain ⟨members, ok⟩ := spec
    rw [← BoundedDominance.oracleWithWork_result] at ok
    cases ran : BoundedDominance.oracleWithWork names entry preds (names.length * names.length + 1) with
    | error => rw [ran] at ok; cases ok
    | ok result => exact ⟨result, rfl⟩
  rw [BoundedDominance.oracle_eq_packed, ← BoundedDominance.oracle_eq_packed_spec]
  let next (old : List (String × List String)) (name : String) : List String :=
    if name == entry then [entry] else names.filter fun candidate =>
      candidate == name || (!(preds name).isEmpty &&
        (preds name).all fun pred => ((old.lookup pred).getD []).contains candidate)
  let first (name : String) : List String := if name == entry then [entry] else names
  refine mapped_ok (x := _) ?_
  exact solve_ok (step := fun old => rows names (next old)) (fun _ _ => rfl) size
      (fun old => ∃ sets, old = rows names sets ∧ ∀ n ∈ names, List.Sublist (next old n) (sets n))
      (by
        rintro _ ⟨sets, rfl, sub⟩
        refine ⟨⟨_, rfl, fun n _ => ?_⟩, (rows_shrink sub).2⟩
        simp only [next]
        split
        · exact .refl _
        refine filter_mono fun x h => ?_
        simp only [Bool.or_eq_true, Bool.and_eq_true, List.all_eq_true] at h ⊢
        refine h.imp_right fun ⟨full, all⟩ => ⟨full, fun p m => ?_⟩
        have := all p m
        rw [List.contains_iff_mem, rows_lookup names _ p] at this ⊢
        split at this
        · rename_i known
          rw [ite_eq_left known]
          exact (sub p known).subset this
        · cases this)
      (names.length * names.length + 1) (rows names first)
      ⟨first, rfl, fun n _ => by
        simp only [next, first]
        split
        · exact .refl _
        · exact List.filter_sublist⟩
      (by
        have bound : ∀ some : List String, some ⊆ names →
            size (rows some first) ≤ some.length * names.length := by
          intro some within
          induction some with
          | nil => exact Nat.zero_le _
          | cons n some ih =>
            have rest := ih fun x m => within (.tail _ m)
            have here : (first n).length ≤ names.length := by
              simp only [first]
              split
              · exact List.length_pos_of_mem (within (.head _))
              · exact Nat.le_refl _
            simp only [size, rows, List.map_cons, List.sum_cons, List.length_cons, Nat.succ_mul] at rest ⊢
            omega
        exact Nat.lt_succ_of_le (bound names fun _ m => m))

end Concrete.Backend.LCBComplete
