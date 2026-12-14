import Concrete.Interfaces.Carriers
import Concrete.Interfaces.Behavior
import ConcreteSpec.Spec.Slice0Observation

namespace ConcreteSpec.Slice0Source

open Core Core.SourcePathSpan StageInterface
open Concrete.Contracts ConcreteSpec.Transition
open Concrete.Interfaces (ProgramSafe)

private def trace (input : Project × Surface0.Program) (s : State) :
    List (ProcessEvent (sliceLanguage slice0).operands.Event) :=
  ((observe input s).map fun o => o.stderr.data.toList.map .stderr).getD []

def Execution : Semantics (Project × Surface0.Program) (sliceLanguage slice0).operands.Event where
  State := State
  initial input s := s = start input.2
  initialized _ := ⟨_, rfl⟩
  step _ := Step
  result input s o := observe input s = some o
  terminal _ _ _ result _ tick :=
    by simpa only [observe_of_step tick, Option.some_ne_none] using result.symm
  safe input s := (observe input s).isSome = true ∨ (next s).isSome = true
  trace := trace
  permitted input event := ∃ s, Steps Step (start input.2) s ∧ event ∈ trace input s
  resultTrace := by
    intro input s o observed
    change observe input s = some o at observed
    rw [trace, observed]
    change stderrBytes (o.stderr.data.toList.map ProcessEvent.stderr) = _
    generalize o.stderr.data.toList = bytes
    induction bytes with
    | nil => rfl
    | cons byte rest ih => exact congrArg (byte :: ·) ih
  traceGrows := by
    intro input s t step
    refine ⟨trace input t, ?_⟩
    simp [trace, observe_of_step step]

theorem safe_of_observation {input : Project × Surface0.Program} {o : Observation}
    (observed : observe input (.done (eval input.2)) = some o) :
    ProgramSafe Execution input ∧ Execution.observes input o := by
  have progress {s endState : State} (path : Steps Step s endState)
      (last : observe input endState = some o) {q : State} (reached : Steps Step s q) :
      observe input q = some o ∨ ∃ t, Step q t := by
    induction path with
    | nil =>
      cases reached with
      | nil => exact .inl last
      | cons tick _ => exact False.elim (Execution.terminal input _ o last _ tick)
    | cons tick _ ih =>
      cases reached with
      | nil => exact .inr ⟨_, tick⟩
      | cons first more => exact ih last (Option.some.inj (tick.symm.trans first) ▸ more)
  refine ⟨?_, ⟨.done (eval input.2), ⟨start input.2, rfl, eval_reachable input.2⟩, observed⟩⟩
  rintro q ⟨⟨initial, begins, reached⟩, noStep, noResult⟩
  change initial = start input.2 at begins
  subst initial
  rcases progress (eval_reachable input.2) observed reached with finish | ⟨nextState, tick⟩
  · exact noResult _ finish
  · exact noStep nextState tick

theorem observes_iff {input : Project × Surface0.Program} {o : Observation} :
    Execution.observes input o ↔ observe input (.done (eval input.2)) = some o := by
  constructor
  · rintro ⟨s, ⟨initial, begins, path⟩, result⟩
    change initial = start input.2 at begins
    subst initial
    change observe input s = some o at result
    cases s with
    | body | expression | value => cases result
    | done value =>
      change Steps Step (start input.2) (.done value) at path
      rw [(eval_adequate input.2 value).mp path]
      exact result
  · exact fun observed => (safe_of_observation observed).2

theorem terminal_trace {input : Project × Surface0.Program} {s : Execution.State} {o : Observation}
    (observed : Execution.result input s o) :
    Execution.trace input s = o.stderr.data.toList.map .stderr := by
  change observe input s = some o at observed
  change trace input s = _
  simp [trace, observed]

/-- Source execution never diverges: its transitions are a function (`next`), and the evaluation
path from the start ends in a final state, which has no transition. -/
theorem not_diverges (input : Project × Surface0.Program) (run : Nat → Execution.State) :
    ¬ Execution.diverges input run := by
  rintro ⟨begins, steps⟩
  change run 0 = start input.2 at begins
  have ends : ∀ {s d : State}, Steps Step s d → next d = none → ∀ run : Nat → State, run 0 = s →
      (∀ i, Step (run i) (run (i + 1))) → False := by
    intro s d path final
    induction path with
    | nil =>
      intro run first steps
      have tick : next (run 0) = some (run 1) := steps 0
      rw [first, final] at tick
      cases tick
    | cons tick _ ih =>
      intro run first steps
      have tick' : next (run 0) = some (run 1) := steps 0
      rw [first] at tick'
      exact ih final (fun i => run (i + 1)) (Option.some.inj (tick.symm.trans tick')).symm
        fun i => steps (i + 1)
  exact ends (eval_reachable input.2) rfl run begins steps

end ConcreteSpec.Slice0Source
