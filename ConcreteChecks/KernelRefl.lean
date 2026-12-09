import Lean.Elab.Tactic
import Lean.Meta.Tactic.AuxLemma

open Lean Meta Elab Tactic

/-- Check closed reflexive equalities in the kernel. This keeps producer
evaluation out of elaborator unification and retains ordinary `Eq.refl`
evidence. -/
elab "kernel_rfl" : tactic => withMainContext do
  let goal ← getMainGoal
  let equality ← instantiateMVars (← goal.getType)
  unless !equality.hasFVar && !equality.hasMVar && !equality.hasLevelParam do
    throwError "kernel_rfl requires a closed equality"
  let some (type, _, expected) ← matchEq? equality
    | throwError "kernel_rfl requires an equality"
  let .sort level ← whnf (← inferType type)
    | throwError "kernel_rfl could not determine the equality's universe"
  let proof := mkApp2 (mkConst ``Eq.refl [level]) type expected
  let lemma ← withOptions (Elab.async.set · false) do
    mkAuxLemma [] equality proof
  goal.assign (mkConst lemma)
  replaceMainGoal []

universe u v in
/-- Extract an `.ok` witness from an `isSome` proof on `Except.toOption`. -/
theorem ConcreteChecks.except_ok_of_isSome {ε : Type u} {α : Type v} {x : Except ε α}
    (h : x.toOption.isSome = true) :
    x = .ok (x.toOption.get h) := by
  cases x with
  | error _ => cases h
  | ok _ => rfl
