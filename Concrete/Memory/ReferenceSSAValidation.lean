import Concrete.Memory.ReferenceSSARegisterTotal
import Concrete.Memory.ReferenceSSAResidualCoverage

namespace Concrete.Memory.ReferenceSSA

open Concrete.Interfaces ConcreteSpec.StageInterface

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

theorem preflightWork_eq {slice : Slice} {profile : Profile} (memory : EarlyMem slice profile) :
    preflightWork memory =
      if ssaWorkCount memory ≤ profile.maxSSAWork then .ok () else
        .error (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, profile.maxSSAWork + 1, profile.maxSSAWork⟩) := by
  unfold preflightWork ssaWorkCount
  rw [foldWork_eq _ _ (fun fuel row => spendFunctionWork_eq fuel row.2.2)]
  split <;> rename_i verdict h
  all_goals split at h <;> first | contradiction | rename_i fits; simp [fits]

/-- The registered producer exhausts work exactly when the reference count exceeds
the limit. Its refusal records the first unbudgeted attempt, not the total charge. -/
theorem buildSSA_resource_iff {slice : Slice} {profile : Profile} (memory : EarlyMem slice profile)
    (bound : ResourceRefusal) :
    buildSSA memory = .error (.resource bound) ↔
      profile.maxSSAWork < ssaWorkCount memory ∧
      bound = ⟨⟨``Profile.maxSSAWork, 1⟩, profile.maxSSAWork + 1, profile.maxSSAWork⟩ := by
  unfold buildSSA
  rw [preflightWork_eq]
  by_cases fits : ssaWorkCount memory ≤ profile.maxSSAWork
  · have notOver : ¬ profile.maxSSAWork < ssaWorkCount memory := by omega
    simp only [fits, ite_true, notOver, false_and, iff_false, bind, Except.bind]
    by_cases supported : memory.SSAResidualChecksSupported
    · by_cases lifetimes : SSALifetimes.check memory
      · simp only [preflightResidualChecks, supported, preflightLifetimes, lifetimes,
          ↓reduceIte]
        cases lowered : Register.lowerFunctions memory.storage memory.functions with
        | error => simp [Except.mapError]
        | ok functions =>
          cases formed : Concrete.SSA.checkHandoff (language := EarlyLang slice)
              (Register.candidate memory functions) <;>
            cases adds : Register.checkAdds memory (Register.candidate memory functions) <;>
            simp [formed, adds, Except.mapError, throw, throwThe, MonadExceptOf.throw, pure, Except.pure]
      · simp [preflightResidualChecks, supported, preflightLifetimes, lifetimes,
          lifetimeRefusal]
    · simp [preflightResidualChecks, supported, residualCheckRefusal]
  · have over : profile.maxSSAWork < ssaWorkCount memory := by omega
    simp [fits, over, bind, Except.bind, eq_comm]

/-- Every result of the reference producer has passed final-carrier handoff validation. -/
theorem buildSSA_wf {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ssa.WF (language := EarlyLang slice) := by
  unfold buildSSA at built
  cases work : preflightWork memory with
  | error => simp [work, bind, Except.bind] at built
  | ok =>
    cases pre : preflightResidualChecks memory with
    | error => simp [work, pre, bind, Except.bind] at built
    | ok ready =>
      cases lifetimes : preflightLifetimes memory with
      | error => simp [work, pre, lifetimes, bind, Except.bind] at built
      | ok =>
        cases lowered : Register.lowerFunctions memory.storage memory.functions with
        | error => simp [work, pre, lifetimes, lowered, Except.mapError, bind, Except.bind] at built
        | ok functions =>
          cases formed : Concrete.SSA.checkHandoff (language := EarlyLang slice)
              (Register.candidate memory functions) with
          | false =>
            simp [work, pre, lifetimes, lowered, formed, Except.mapError, bind, Except.bind, throw] at built
          | true =>
            cases adds : Register.checkAdds memory (Register.candidate memory functions) with
            | false =>
              simp [work, pre, lifetimes, lowered, formed, adds, Except.mapError, bind, Except.bind, throw] at built
            | true =>
              simp [work, pre, lifetimes, lowered, formed, adds, Except.mapError, bind, Except.bind, pure, Except.pure] at built
              cases built
              exact (Concrete.SSA.checkHandoff_iff _).mp formed

/-- A successful build has checked the original Memory body before promotion. -/
theorem buildSSA_checkedLifetime {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    SSALifetimes.check memory = true := by
  cases checked : SSALifetimes.check memory with
  | true => rfl
  | false =>
    have refused := (preflightLifetimes_refuses_iff memory).mpr checked
    cases work : preflightWork memory with
    | error => simp [buildSSA, work, bind, Except.bind] at built
    | ok =>
      cases residual : preflightResidualChecks memory with
      | error => simp [buildSSA, work, residual, bind, Except.bind] at built
      | ok => simp [buildSSA, work, residual, refused, bind, Except.bind] at built

end Concrete.Memory.ReferenceSSA
