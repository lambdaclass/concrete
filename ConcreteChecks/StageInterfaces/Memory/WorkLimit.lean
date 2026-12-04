import Concrete.Memory.ReferenceSSAValidation
import ConcreteChecks.StageInterfaces.Memory.EntryReentrySource
import ConcreteChecks.StageInterfaces.D5Core

namespace StageInterfaceControls.WorkLimit

open Concrete.Memory Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA StageInterfaceControls.EntryReentry

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

private def registeredWork (limit : Nat) :=
  let passes := { ConcreteChecks.StageInterfaces.D5Core.corePasses slice0
    { profile with maxSSAWork := limit } with buildSSA := ReferenceSSA.buildSSA }
  (registry passes).buildSSA.run (workFixture limit)

theorem work_fixture_succeeds_under_budget :
    (registeredWork 4345).isOk = true := by decide +kernel

theorem work_fixture_reports_first_excess_attempt :
    registeredWork 4344 =
      .error (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, 4345, 4344⟩) := by
  let reportsBoundary (result : Except StageFailure (Register.EarlySSA slice0 { profile with maxSSAWork := 4344 })) :=
    match result with
    | .error (.resource refusal) =>
      decide (refusal.rule = (⟨``Profile.maxSSAWork, 1⟩ : RuleId) ∧
        refusal.measured = 4345 ∧ refusal.limit = 4344)
    | _ => false
  have reported : reportsBoundary (registeredWork 4344) = true := by decide +kernel
  generalize registeredWork 4344 = result at reported ⊢
  match result with
  | .error (.resource ⟨rule, measured, limit⟩) =>
    have exactFields : rule = ⟨``Profile.maxSSAWork, 1⟩ ∧ measured = 4345 ∧ limit = 4344 :=
      of_decide_eq_true reported
    obtain ⟨rfl, rfl, rfl⟩ := exactFields
    rfl
  | .ok _ | .error (.admission _) | .error (.unsupportedProfile _)
  | .error (.unsupportedFeature ..) | .error (.invalidInput _) | .error (.validationFailed ..)
  | .error .lcbLinkingUnavailable | .error (.invalidLCBJob _) => contradiction

end StageInterfaceControls.WorkLimit
