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
    (registeredWork 4374).isOk = true := by decide +kernel

theorem work_fixture_reports_first_excess_attempt :
    registeredWork 4373 =
      .error (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, 4374, 4373⟩) := by
  let reportsBoundary (result : Except StageFailure (Register.EarlySSA slice0 { profile with maxSSAWork := 4373 })) :=
    match result with
    | .error (.resource refusal) =>
      decide (refusal.rule = (⟨``Profile.maxSSAWork, 1⟩ : RuleId) ∧
        refusal.measured = 4374 ∧ refusal.limit = 4373)
    | _ => false
  have reported : reportsBoundary (registeredWork 4373) = true := by decide +kernel
  generalize registeredWork 4373 = result at reported ⊢
  match result with
  | .error (.resource ⟨rule, measured, limit⟩) =>
    have exactFields : rule = ⟨``Profile.maxSSAWork, 1⟩ ∧ measured = 4374 ∧ limit = 4373 :=
      of_decide_eq_true reported
    obtain ⟨rfl, rfl, rfl⟩ := exactFields
    rfl
  | .ok _ | .error (.admission _) | .error (.unsupportedProfile _)
  | .error (.unsupportedFeature ..) | .error (.invalidInput _) | .error (.validationFailed ..)
  | .error .lcbLinkingUnavailable | .error (.invalidLCBJob _) => contradiction

end StageInterfaceControls.WorkLimit
