import Concrete.Interfaces.Carriers
import Concrete.Interfaces.Behavior
import ConcreteSpec.Spec.Slice0Observation

namespace ConcreteSpec.Slice0Source

open Core Core.SourcePathSpan StageInterface
open Concrete.Contracts ConcreteSpec.Transition
open Concrete.Interfaces (ProgramSafe)

private def hostResult : SourceResult → Observation
  | .returned status => .returned status ByteArray.empty
  | .overflow status position path line column =>
    let site : DiagnosticSite := ⟨⟨position⟩, ⟨path, line, column⟩⟩
    .trapped status .overflow site (ConcreteSpec.Transition.renderTrapLine .overflow site).toUTF8

def diagnostic (project : Project) (position : Nat) (span : Surface0.Span) :
    Option Observation :=
  (trapResult project position span).map hostResult

def observe (input : Project × Surface0.Program) (s : State) : Option Observation :=
  (sourceResult input s).map hostResult

theorem observe_trap {input : Project × Surface0.Program} {position : Nat} {span : Surface0.Span}
    (reported : evalBodyWith Prod.mk [] 0 input.2.body =
      .error (position, .trap .arithmeticOverflow span)) :
    observe input (.done (.error (.trap .arithmeticOverflow span))) =
      diagnostic input.1 position span := by
  simp only [observe, sourceResult, reported]
  rfl

private theorem path_iff_steps {s t : State} : Path s t ↔ Steps Step s t := by
  constructor
  · intro path
    induction path with
    | nil => exact .nil _
    | cons tick _ ih => exact .cons tick ih
  · intro steps
    induction steps with
    | nil => exact .nil _
    | cons tick _ ih => exact .cons tick ih

private theorem step_unobserved {input : Project × Surface0.Program} {s t : State}
    (tick : Step s t) : observe input s = none := by
  cases s with
  | done => cases tick
  | body | expression | value => rfl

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
    by simpa only [step_unobserved tick, Option.some_ne_none] using result.symm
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
    simp [trace, step_unobserved step]

theorem safe_of_observation {input : Project × Surface0.Program} {o : Observation}
    (observed : observe input (.done (run input.2)) = some o) :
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
  refine ⟨?_, ⟨.done (run input.2), ⟨start input.2, rfl, path_iff_steps.mp (run_reachable input.2)⟩, observed⟩⟩
  rintro q ⟨⟨initial, begins, reached⟩, noStep, noResult⟩
  change initial = start input.2 at begins
  subst initial
  rcases progress (path_iff_steps.mp (run_reachable input.2)) observed reached with finish | ⟨nextState, tick⟩
  · exact noResult _ finish
  · exact noStep nextState tick

theorem observes_iff {input : Project × Surface0.Program} {o : Observation} :
    Execution.observes input o ↔ observe input (.done (run input.2)) = some o := by
  constructor
  · rintro ⟨s, ⟨initial, begins, path⟩, result⟩
    change initial = start input.2 at begins
    subst initial
    change observe input s = some o at result
    cases s with
    | body | expression | value => cases result
    | done value =>
      change Steps Step (start input.2) (.done value) at path
      rw [(run_adequate input.2 value).mp (path_iff_steps.mpr path)]
      exact result
  · exact fun observed => (safe_of_observation observed).2

theorem terminal_trace {input : Project × Surface0.Program} {s : Execution.State} {o : Observation}
    (observed : Execution.result input s o) :
    Execution.trace input s = o.stderr.data.toList.map .stderr := by
  change observe input s = some o at observed
  change trace input s = _
  simp [trace, observed]

end ConcreteSpec.Slice0Source

#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.observe.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.diagnostic.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.hostResult.eq_2
