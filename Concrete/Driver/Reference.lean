import ConcreteSpec.Admission.Types
import ConcreteSpec.Spec.Basics
import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.Slice1Semantics
import ConcreteSpec.Spec.Slice1Syntax
import ConcreteSpec.Spec.Surface0
import ConcreteSpec.Surface1
import ConcreteSpec.Surface1Elaboration
import ConcreteSpec.Spec.Authority
import ConcreteSpec.Spec.Exec
import ConcreteSpec.Spec.Slice1Checker
import ConcreteSpec.Spec.Observation
import ConcreteSpec.StageInterface

/-! Reference-side driver for the grant-free component. No compiler stage supplies its expected
outcomes. Q8.4–Q8.5 and R-0586. -/

namespace Concrete.Driver.Reference
open ConcreteSpec

/-- A launcher is paired with the component it was admitted against. This is the reference
pairing, with no assertion about a native image. -/
structure Component where
  program : Program
  admitted : check program = true

def Component.ofChecked (program : Program) : Option Component :=
  if h : check program = true then some ⟨program, h⟩ else none

/-- Source-origin diagnostic for an operation rejected by Slice 1 admission.
Only reasons with a complete primary and related-location record can be rendered. -/
def slice1OperationRefusal (out : Surface1.Elaborated) : Option StageInterface.RefusalCause := do
  let .error refusal := checkProgram out.core | none
  let .atPosition position _ reason := refusal | none
  match reason with
  | .additionOverflowUnproven | .movedBinding _ =>
    let span ← out.origins[position]?
    let context := match out.core.ending with
      | .ret _ => StageInterface.CoreContext.returning
      | .abort _ => .aborting
    return .core context (StageInterface.surfaceFileSpan span) [] refusal
  | _ => none

structure Launcher where
  component : Component

structure Run where
  outcome : Outcome
  observation : Option Transition.Observation

/-- The slice has no grant parameters. Its reference runner performs no host I/O. A trap is
observed at the site `resolve` gives it, through the canonical projection.
The driver retains the original outcome so a fuel limit is distinct from a stuck execution. -/
def Launcher.run (launcher : Launcher) (resolve : Core.SiteId → Option Transition.DiagnosticSite)
    (fuel : Nat) : Run :=
  let outcome := ConcreteSpec.run launcher.component.program fuel
  ⟨outcome, Observe.observe resolve true outcome⟩

/-- Generic replay boundary for Core programs with an environment. A refused startup never
enters the evaluator. Admitted runs preserve events, final state and ending classification. -/
inductive Replay (ops : Core.Exec.Operands) where
  | startupRefused
  | executed (report : Core.Exec.Report ops)

def replay {ops : Core.Exec.Operands} (program : Core.Exec.Program ops)
    (startup : Option (Core.Exec.Config ops)) (oracle : Core.Exec.Oracle ops)
    (fuel : Nat) : Replay ops :=
  match startup with
  | none => .startupRefused
  | some config => .executed (Core.Exec.run program oracle fuel config)

/-- The authority evaluator's startup and trace, parameterized by the configured grant types
and the launcher-minted identities. The caller supplies a permitted program. -/
def replayAuthority (program : Authority.Prog) (_admitted : Authority.ProgOk program)
    (configured : List (Authority.GrantTy × Nat)) (fuel : Nat) :
    Except Transition.Observation Authority.Trace := do
  let some entry := Authority.Prog.find program "main"
    | throw (.startupRefused Observe.startupStatus ByteArray.empty)
  unless configured.map Prod.fst == entry.grants do
    throw (.startupRefused Observe.startupStatus ByteArray.empty)
  return Authority.runMain program fuel (configured.map Prod.snd)

end Concrete.Driver.Reference
