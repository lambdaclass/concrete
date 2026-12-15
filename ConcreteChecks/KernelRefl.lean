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

universe u v in
/-- Extract an `.ok` witness from an `isSome` proof on an optional `Except` (an engine that may
stop, then succeeds or refuses). -/
theorem ConcreteChecks.option_ok_of_isSome {ε : Type u} {α : Type v} {x : Option (Except ε α)}
    (h : (x.bind (·.toOption)).isSome = true) :
    x = some (.ok ((x.bind (·.toOption)).get h)) := by
  cases x with
  | none => cases h
  | some result =>
    cases result with
    | error _ => cases h
    | ok _ => rfl

universe u v in
/-- From one closed evaluation `o.map f = some b`: `o` is `some`. A control that needs several
facts about one producer run states them as `f` and evaluates the run once, instead of once per
fact. -/
theorem ConcreteChecks.isSome_of_map_eq_some {α : Type u} {β : Type v} {o : Option α}
    {f : α → β} {b : β} (h : o.map f = some b) : o.isSome = true := by
  cases o with
  | none => cases h
  | some _ => rfl

universe u v in
/-- From one closed evaluation `o.map f = some b`: `f` of `o`'s value is `b`. -/
theorem ConcreteChecks.map_get_of_map_eq_some {α : Type u} {β : Type v} {o : Option α}
    {f : α → β} {b : β} (h : o.map f = some b) :
    f (o.get (ConcreteChecks.isSome_of_map_eq_some h)) = b := by
  cases o with
  | none => cases h
  | some _ => exact Option.some.inj h
