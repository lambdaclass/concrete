namespace Concrete.Interfaces

theorem eraseDups_nodup {α : Type} [DecidableEq α] (roots : List α) : roots.eraseDups.Nodup := by
  let rec unique (xs : List α) : xs.eraseDups.Nodup := by
    cases xs with
    | nil => simp
    | cons f rest =>
      rw [List.eraseDups_cons, List.nodup_cons]
      refine ⟨?_, unique _⟩
      intro h
      have hm := (List.mem_filter.mp (List.mem_eraseDups.mp h)).2
      simp at hm
  termination_by xs.length
  decreasing_by exact Nat.lt_succ_of_le (List.length_filter_le _ _)
  exact unique roots

end Concrete.Interfaces
