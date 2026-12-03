import Concrete.Memory.ReferenceSSAValidation
import ConcreteChecks.StageInterfaces.Memory.WorkLimitProducer
import ConcreteChecks.StageInterfaces.Memory.EntryReentrySource

namespace StageInterfaceControls.WorkLimit

open Concrete.Memory Concrete.Interfaces ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA StageInterfaceControls.EntryReentry

set_option maxRecDepth 8000

/-- Unbounded reference count of the stored promotion work, for proving the
bounded traversal and checking fixtures. -/
def ssaWorkCount {slice : Slice} {profile : Profile} (memory : EarlyMem slice profile) : Nat :=
  (List.map (fun row =>
    1 + (row.2.2.blocks.toList.map fun block => 1 + block.body.length).sum) memory.functions).sum

private theorem foldWork_eq {α : Type} (spend : Nat → α → Except Unit Nat) (count : α → Nat)
    (step : ∀ fuel item, spend fuel item =
      if count item ≤ fuel then .ok (fuel - count item) else .error ())
    (items : List α) (fuel : Nat) :
    items.foldlM spend fuel =
      if (items.map count).sum ≤ fuel then .ok (fuel - (items.map count).sum) else .error () := by
  induction items generalizing fuel with
  | nil => rfl
  | cons item rest ih =>
    simp only [List.foldlM, List.map_cons, List.sum_cons, step]
    by_cases fits : count item ≤ fuel
    · simp only [fits, ite_true, bind, Except.bind, ih]
      split <;> split <;> first | rfl | omega | congr 1 <;> omega
    · have over : ¬ count item + (rest.map count).sum ≤ fuel := by omega
      simp [fits, over, bind, Except.bind]

private theorem spendSSAWork_eq (fuel : Nat) :
    spendSSAWork fuel = if 1 ≤ fuel then .ok (fuel - 1) else .error () := by
  cases fuel <;> simp [spendSSAWork]

private theorem spendBlockWork_eq {slice : Slice} (fuel : Nat) (block : EarlyMemBlock slice) :
    spendBlockWork fuel block =
      if 1 + block.body.length ≤ fuel then .ok (fuel - (1 + block.body.length)) else .error () := by
  have cost (items : List (LocatedOp (MemoryInst (EarlyLowering slice)))) :
      (items.map (fun _ => (1 : Nat))).sum = items.length := by
    induction items with
    | nil => rfl
    | cons _ _ ih => simp [ih, Nat.add_comm]
  unfold spendBlockWork
  rw [spendSSAWork_eq]
  by_cases fits : 1 ≤ fuel
  · simp only [fits, ite_true, bind, Except.bind]
    rw [foldWork_eq _ (fun _ => 1) (fun remaining _ => spendSSAWork_eq remaining), cost]
    split <;> split <;> first | rfl | omega | congr 1 <;> omega
  · have over : ¬ 1 + block.body.length ≤ fuel := by omega
    simp [fits, over, bind, Except.bind]

private theorem spendFunctionWork_eq {slice : Slice} (fuel : Nat) (graph : EarlyMemGraph slice) :
    spendFunctionWork fuel graph =
      let count := 1 + (graph.blocks.toList.map fun block => 1 + block.body.length).sum
      if count ≤ fuel then .ok (fuel - count) else .error () := by
  dsimp only
  unfold spendFunctionWork
  rw [spendSSAWork_eq]
  by_cases fits : 1 ≤ fuel
  · simp only [fits, ite_true, bind, Except.bind]
    rw [← Array.foldlM_toList, foldWork_eq _ (fun block => 1 + block.body.length) spendBlockWork_eq]
    generalize (graph.blocks.toList.map fun block => 1 + block.body.length).sum = count
    split <;> split <;> first | rfl | omega | congr 1 <;> omega
  · have over : ¬ 1 + (graph.blocks.toList.map fun block => 1 + block.body.length).sum ≤ fuel := by omega
    simp [fits, over, bind, Except.bind]

private theorem checkBudget_eq {slice : Slice} {profile : Profile} (memory : EarlyMem slice profile) :
    checkBudget memory =
      if ssaWorkCount memory ≤ profile.maxSSAWork then .ok () else
        .error (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, profile.maxSSAWork + 1, profile.maxSSAWork⟩) := by
  unfold checkBudget ssaWorkCount
  rw [foldWork_eq _ _ (fun fuel row => spendFunctionWork_eq fuel row.2.2)]
  split <;> rename_i verdict h
  all_goals split at h <;> first | contradiction | rename_i fits; simp [fits]

/-- The registered fixture refuses exactly at the first excess attempt. -/
theorem registered_work_resource_iff {profile : Profile} (memory : EarlyMem slice0 profile)
    (bound : ResourceRefusal) :
    (registry (countingPasses profile)).buildSSA.run memory = .error (.resource bound) ↔
      profile.maxSSAWork < ssaWorkCount memory ∧
      bound = ⟨⟨``Profile.maxSSAWork, 1⟩, profile.maxSSAWork + 1, profile.maxSSAWork⟩ := by
  change buildCountingSSA memory = _ ↔ _
  unfold buildCountingSSA
  rw [checkBudget_eq]
  by_cases over : profile.maxSSAWork < ssaWorkCount memory
  · simp [over, Nat.not_le_of_gt over, bind, Except.bind]
    constructor
    · intro refused
      exact (StageFailure.resource.inj (Except.error.inj refused)).symm
    · rintro rfl
      rfl
  · simp [over, Nat.le_of_not_gt over, bind, Except.bind]
    exact buildSSA_ne_resource memory bound

theorem work_fixture_succeeds_under_budget :
    ((registry (countingPasses _)).buildSSA.run (workFixture 12)).toOption.isSome = true := by
  with_unfolding_all rfl

theorem work_fixture_reports_first_excess_attempt :
    (registry (countingPasses _)).buildSSA.run (workFixture 7) =
      .error (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, 8, 7⟩) := by
  with_unfolding_all rfl

theorem work_fixture_count_and_exact_limit :
    ssaWorkCount (workFixture 11) = 11 ∧
      ((registry (countingPasses _)).buildSSA.run (workFixture 11)).toOption.isSome = true := by
  with_unfolding_all exact ⟨rfl, rfl⟩

theorem work_fixture_count_minus_one :
    ssaWorkCount (workFixture 10) = 11 ∧
      (registry (countingPasses _)).buildSSA.run (workFixture 10) =
        .error (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, 11, 10⟩) := by
  with_unfolding_all exact ⟨rfl, rfl⟩

theorem reference_accepts_work_fixture_over_budget :
    let passes := { countingPasses _ with buildSSA := ReferenceSSA.buildSSA }
    ((registry passes).buildSSA.run (workFixture 10)).isOk = true := by
  with_unfolding_all rfl

end StageInterfaceControls.WorkLimit
