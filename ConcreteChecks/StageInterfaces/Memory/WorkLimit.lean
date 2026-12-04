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
    (registeredWork 12800).isOk = true := by decide +kernel

theorem work_fixture_reports_first_excess_attempt :
    registeredWork 12799 =
      .error (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, 12800, 12799⟩) := by
  let reportsBoundary (result : Except StageFailure (Register.EarlySSA slice0 { profile with maxSSAWork := 12799 })) :=
    match result with
    | .error (.resource refusal) =>
      decide (refusal.rule = (⟨``Profile.maxSSAWork, 1⟩ : RuleId) ∧
        refusal.measured = 12800 ∧ refusal.limit = 12799)
    | _ => false
  have reported : reportsBoundary (registeredWork 12799) = true := by decide +kernel
  generalize registeredWork 12799 = result at reported ⊢
  match result with
  | .error (.resource ⟨rule, measured, limit⟩) =>
    have exactFields : rule = ⟨``Profile.maxSSAWork, 1⟩ ∧ measured = 12800 ∧ limit = 12799 :=
      of_decide_eq_true reported
    obtain ⟨rfl, rfl, rfl⟩ := exactFields
    rfl
  | .ok _ | .error (.admission _) | .error (.unsupportedProfile _)
  | .error (.unsupportedFeature ..) | .error (.invalidInput _) | .error (.validationFailed ..)
  | .error .lcbLinkingUnavailable | .error (.invalidLCBJob _) => contradiction

private def numericHeaderCost (size : Nat) : Option Nat := do
  let limit := 40000
  let memory := workFixture limit
  let output ← (registeredWork limit).toOption
  -- Plant the same size in both headers of the producer pair. The checker is
  -- called directly to exercise its accounting independently of handoff WF.
  let layouts := [(base.entry, []), (helper, [(⟨0⟩, ⟨size, 1, .nil⟩)])]
  let result ← (SSARenamingCheck.checkProducerRenaming (slice := slice0)
    (profile := { profile with maxSSAWork := limit })
    { memory with layouts } { output with layouts }).toOption
  return limit - result.2

/-- Two equal oversized fields add their full bit widths to the same check. -/
theorem oversized_layout_uses_numeric_budget :
    numericHeaderCost 1 = some 12800 ∧
    numericHeaderCost (2 ^ 6000) = some (12800 + 12000) := by
  exact ⟨by decide +kernel, by decide +kernel⟩

end StageInterfaceControls.WorkLimit
