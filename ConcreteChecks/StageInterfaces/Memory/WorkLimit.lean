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
    (registeredWork 12819).isOk = true := by decide +kernel

/-- The registered edge hands on the work its renaming check left: none at the exact budget, and
the surplus above it. -/
theorem work_fixture_hands_on_remaining :
    (registeredWork 12819).toOption.map Prod.snd = some 0 ∧
      (registeredWork 13000).toOption.map Prod.snd = some 181 := by
  exact ⟨by decide +kernel, by decide +kernel⟩

theorem work_fixture_reports_first_excess_attempt :
    registeredWork 12818 =
      .error (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, 12819, 12818⟩) := by
  let reportsBoundary (result : Except StageFailure (Register.EarlySSA slice0 { profile with maxSSAWork := 12818 } × Nat)) :=
    match result with
    | .error (.resource refusal) =>
      decide (refusal.rule = (⟨``Profile.maxSSAWork, 1⟩ : RuleId) ∧
        refusal.measured = 12819 ∧ refusal.limit = 12818)
    | _ => false
  have reported : reportsBoundary (registeredWork 12818) = true := by decide +kernel
  generalize registeredWork 12818 = result at reported ⊢
  match result with
  | .error (.resource ⟨rule, measured, limit⟩) =>
    have exactFields : rule = ⟨``Profile.maxSSAWork, 1⟩ ∧ measured = 12819 ∧ limit = 12818 :=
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
  -- called directly to exercise its accounting independently of handoff WF. The pair shares the
  -- memory carrier's project, as the producer's output does (`Register.candidate`).
  let layouts := [(base.entry, []), (helper, [(⟨0⟩, ⟨size, 1, .nil⟩)])]
  let result ← (SSARenamingCheck.checkProducerRenaming (slice := slice0)
    (profile := { profile with maxSSAWork := limit })
    { memory with layouts } { output.1 with layouts, project := memory.project } rfl).toOption
  return limit - result.2

/-- Two equal oversized fields add their full bit widths to the same check. -/
theorem oversized_layout_uses_numeric_budget :
    numericHeaderCost 1 = some 12819 ∧
    numericHeaderCost (2 ^ 6000) = some (12819 + 12000) := by
  exact ⟨by decide +kernel, by decide +kernel⟩

end StageInterfaceControls.WorkLimit
