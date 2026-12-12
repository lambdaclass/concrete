import Concrete.Memory.SSARenamingCheck.Work

/-!
# Constant-stack list comparison in the SSA checker (audit 2026-12-11, B6)

`requireListEqual` compares two lists pair by pair. Written as a structural recursion it kept one
frame per element until the end of the lists, so a long enough list aborted the process with a
stack overflow instead of a result or a refusal. Its loop now makes the recursive call in tail
position. The control compares two lists of two million elements: with the recursive form the
evaluation aborts ("deep recursion was detected"); with the loop it returns, having spent one
tick and one comparison per pair.
-/

namespace ConcreteChecks.SSARenaming.ListEqualStack

open Concrete.Memory.SSARenamingCheck Concrete.Interfaces

private def fn : ConcreteSpec.Core.FnId :=
  ⟨⟨⟨⟨"stack"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"main"⟩], by decide⟩, ⟨"main"⟩⟩

private def site : Occurrence := ⟨fn, ⟨0⟩, .trap⟩

private def rule : ConcreteSpec.Core.RuleId := ⟨`ListEqualStack, 1⟩

private def long : List Nat := List.replicate 2000000 7

/-- The remaining budget after an accepted comparison, or `none` for a refusal. -/
private def remaining (left right : List Nat) (budget : Nat) : Option Nat :=
  match (requireListEqual rule site (requireEq rule site) left right).run budget with
  | .ok (_, rest) => some rest
  | .error _ => none

-- Two million pairs, eight units each: the pair's tick, then `requireEq`'s comparison tick and
-- `chargeNat` for each operand (`Nat.log2 7 + 1 = 3`).
#guard remaining long long 100000000 == some 84000000
-- A difference in the last element is refused, not accepted.
#guard remaining long (List.replicate 1999999 7 ++ [8]) 100000000 == none
-- A shorter right-hand list is refused.
#guard remaining long (List.replicate 1999999 7) 100000000 == none

end ConcreteChecks.SSARenaming.ListEqualStack
