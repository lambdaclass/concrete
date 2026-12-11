import Concrete.Memory.ReferenceSSA
import ConcreteChecks.StageInterfaces.Memory.EntryReentrySource
import ConcreteChecks.StageInterfaces.D5Core

namespace StageInterfaceControls.WorkLimit

open Concrete.Memory Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA StageInterfaceControls.EntryReentry

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

private def registeredWork (limit : Nat) :=
  let passes := { ConcreteChecks.StageInterfaces.D5Core.corePasses slice0
    { profile with maxSSAWork := limit } with buildSSA := ReferenceSSA.buildSSAWithWork }
  (registry passes).buildSSA.run (workFixture limit)

theorem work_fixture_succeeds_under_budget :
    (registeredWork 12949).isOk = true := by decide +kernel

/-- The registered edge hands on the work its renaming check left: none at the exact budget, and
the surplus above it. -/
theorem work_fixture_hands_on_remaining :
    (registeredWork 12949).toOption.map Prod.snd = some 0 ∧
      (registeredWork 13000).toOption.map Prod.snd = some 51 := by
  exact ⟨by decide +kernel, by decide +kernel⟩

theorem work_fixture_reports_first_excess_attempt :
    registeredWork 12948 =
      .error (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, 12949, 12948⟩) := by
  let reportsBoundary (result : Except StageFailure (Register.EarlySSA slice0 { profile with maxSSAWork := 12948 } × Nat)) :=
    match result with
    | .error (.resource refusal) =>
      decide (refusal.rule = (⟨``Profile.maxSSAWork, 1⟩ : RuleId) ∧
        refusal.measured = 12949 ∧ refusal.limit = 12948)
    | _ => false
  have reported : reportsBoundary (registeredWork 12948) = true := by decide +kernel
  generalize registeredWork 12948 = result at reported ⊢
  match result with
  | .error (.resource ⟨rule, measured, limit⟩) =>
    have exactFields : rule = ⟨``Profile.maxSSAWork, 1⟩ ∧ measured = 12949 ∧ limit = 12948 :=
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
    { memory with layouts } { output.1 with layouts }).toOption
  return limit - result.2

/-- Two equal oversized fields add their full bit widths to the same check. -/
theorem oversized_layout_uses_numeric_budget :
    numericHeaderCost 1 = some 12949 ∧
    numericHeaderCost (2 ^ 6000) = some (12949 + 12000) := by
  exact ⟨by decide +kernel, by decide +kernel⟩

end StageInterfaceControls.WorkLimit
