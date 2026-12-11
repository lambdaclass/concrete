import Std.Data.HashMap.Lemmas

/-! Grouping rows by key in one pass.

Compiled forms use `groupTable` where a reference definition filters a whole list once per queried
key: `groupTable_getD` states that each key's group is exactly that filter, in list order. -/

namespace Concrete

/-- The values of `rows` grouped by key, each group in the order of `rows`. One insertion per row,
from the last row to the first, so each group is built by prepending. -/
def groupTable {κ β : Type} [BEq κ] [Hashable κ] (rows : List (κ × β)) : Std.HashMap κ (List β) :=
  rows.foldr (fun row table => table.insert row.1 (row.2 :: table.getD row.1 [])) ∅

/-- A key's group is the filter of `rows` by that key. -/
theorem groupTable_getD {κ β : Type} [BEq κ] [Hashable κ] [LawfulBEq κ]
    (rows : List (κ × β)) (key : κ) :
    (groupTable rows).getD key [] =
      rows.filterMap fun row => if row.1 == key then some row.2 else none := by
  induction rows with
  | nil => simp [groupTable]
  | cons row rows ih =>
    unfold groupTable at ih ⊢
    rw [List.foldr_cons, Std.HashMap.getD_insert, List.filterMap_cons]
    by_cases same : row.1 == key
    · rw [← eq_of_beq same] at ih ⊢
      simp only [beq_self_eq_true, ↓reduceIte, ih]
    · simp only [same, Bool.false_eq_true, ↓reduceIte, ih]

end Concrete
