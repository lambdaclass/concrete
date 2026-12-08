import Concrete.PremiseCatalog

namespace Concrete.Native.Publication

/-- The names of the regular files in a generation, sorted for inventory comparison. -/
abbrev Inventory := List String

/-- Shared by the filesystem inventory check and the transaction model. -/
def validate (expected actual : Inventory) : Bool :=
  expected.mergeSort == actual.mergeSort

/-- Complete a transaction that owns a fresh stage. The rename is the last fallible
operation on the success path. A refusal runs cleanup before returning. -/
def complete {m : Type → Type} {ε : Type} [Monad m] (prepare : m (Except ε Inventory)) (flush : m (Except ε Unit))
    (rename : Inventory → m (Except ε Unit)) (cleanup : m (Except ε Unit)) :
    m (Except ε Unit) := do
  let result ← match ← prepare with
    | .error e => pure (.error e)
    | .ok inventory =>
      match ← flush with
      | .error e => pure (.error e)
      | .ok () => rename inventory
  match result with
  | .ok () => pure (.ok ())
  | .error e =>
    match ← cleanup with
    | .ok () => pure (.error e)
    | .error cleanupError => pure (.error cleanupError)

inductive Destination where
  | absent
  | generation (files : Inventory)
  | other
  deriving DecidableEq, Repr

structure State where
  destination : Destination
  stage : Option Inventory
  deriving Repr

/-- The model projects away stale sibling directories. Each transaction starts without an
owned stage, and successful allocation gives it a fresh one. Interference is the change
another process would make to the paths used by this transaction before commit. -/
def model (destination : Destination) (expected : Inventory)
    (build : Except Unit Inventory) (flushed renameSucceeds : Bool)
    (interfere : State → State) : Except Unit Unit × State :=
  match destination with
  | .absent =>
    (complete (m := StateM State) (ε := Unit)
      (match build with
        | .error e => pure (.error e)
        | .ok actual => do
          StateT.modifyGet fun state => ((), { state with stage := some actual })
          pure (if validate expected actual then .ok actual else .error ()))
      (pure (if flushed then .ok () else .error ()))
      (fun _ => do
        StateT.modifyGet fun state => ((), interfere state)
        let state ← StateT.get
        match state.destination, state.stage with
        | .absent, some files =>
          if renameSucceeds then
            StateT.set (State.mk (.generation files) none)
            pure (.ok ())
          else pure (.error ())
        | _, _ => pure (.error ()))
      (do
        StateT.modifyGet fun state => ((), { state with stage := none })
        pure (.ok ()))).run ⟨.absent, some []⟩
  | .generation _ | .other => (.error (), ⟨destination, none⟩)

/-- Under `P_output_directory_exclusive`, the single successful rename moves the
validated inventory into the destination and consumes the stage. -/
theorem model_success (destination : Destination) (expected : Inventory)
    (build : Except Unit Inventory) (flushed renameSucceeds : Bool) (interfere : State → State)
    (exclusive : Premises.P_output_directory_exclusive interfere)
    (success : (model destination expected build flushed renameSucceeds interfere).1 = .ok ()) :
    ∃ actual, build = .ok actual ∧ validate expected actual = true ∧
      (model destination expected build flushed renameSucceeds interfere).2 =
        ⟨.generation actual, none⟩ := by
  have same : interfere = id := funext exclusive
  subst interfere
  cases build with
  | error e =>
    cases destination <;> cases e <;> simp_all [model, complete, StateT.run, Bind.bind, StateT.bind, Pure.pure, StateT.pure, StateT.modifyGet]
  | ok actual =>
    cases hv : validate expected actual <;> cases destination <;> cases flushed <;>
      cases renameSucceeds <;> simp_all [model, complete, StateT.run, Bind.bind, StateT.bind,
        Pure.pure, StateT.pure, StateT.modifyGet, StateT.get, StateT.set]

/-- Under `P_output_directory_exclusive`, a refused or failed transaction preserves the
destination and removes its stage. The model uses the Lean runtime cleanup contract
when removing the owned directory. -/
theorem model_failure (destination : Destination) (expected : Inventory)
    (build : Except Unit Inventory) (flushed renameSucceeds : Bool) (interfere : State → State)
    (exclusive : Premises.P_output_directory_exclusive interfere)
    (failure : (model destination expected build flushed renameSucceeds interfere).1 = .error ()) :
    (model destination expected build flushed renameSucceeds interfere).2 = ⟨destination, none⟩ := by
  have same : interfere = id := funext exclusive
  subst interfere
  cases build with
  | error e =>
    cases destination <;> cases e <;> simp_all [model, complete, StateT.run, Bind.bind, StateT.bind, Pure.pure, StateT.pure, StateT.modifyGet]
  | ok actual =>
    cases hv : validate expected actual <;> cases destination <;> cases flushed <;>
      cases renameSucceeds <;> simp_all [model, complete, StateT.run, Bind.bind, StateT.bind,
        Pure.pure, StateT.pure, StateT.modifyGet, StateT.get, StateT.set]

end Concrete.Native.Publication
