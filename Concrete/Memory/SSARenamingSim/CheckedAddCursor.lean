import Concrete.Memory.SSARenamingSim.ControlCursor
import Concrete.Memory.SSARenamingSim.OperandSchedule

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface ReferenceSSA

variable {slice : Slice} {profile : Profile}
variable {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}

/-- A checked addition has a scheduled load prefix, one located add, and
a continuation from the same checked segment. -/
structure CheckedAddSchedule (source : EarlyMem slice profile) (ssa : Register.EarlySSA slice profile)
    (program : SSARenamingCheck.CheckedProgramRenaming source ssa) (p q : MemoryRegisters (sliceLanguage slice) profile)
    (continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)) where
  count : Nat
  loaded : MemoryRegisters (sliceLanguage slice) profile
  plan : OperandSchedule (ssa.regView (language := sliceLanguage slice)) q loaded count
  sourceNext : MemoryRegisters (sliceLanguage slice) profile
  targetNext : MemoryRegisters (sliceLanguage slice) profile
  sourceStep : (Memory.Execution (language := sliceLanguage slice)).step source p sourceNext
  sourceRunning : sourceNext.resourceExhausted = false
  located : ∃ body origin t dst flag lhs rhs,
    (ssa.regView (language := sliceLanguage slice)).bodyAt loaded.frame loaded.block = some body ∧
    body[loaded.instruction]? = some (.located origin (.addWithOverflow t dst flag lhs rhs))
  operation : (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded targetNext false
  unique : ∀ actual mode, (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded actual mode →
    mode = false ∧ actual = targetNext
  resumed : SegmentPoint source ssa program (continuation := continuation) sourceNext targetNext

/-- The checked source instruction and the actual stored operations
determine the schedule, including the unique two-write add outcome. -/
theorem SegmentPoint.prepareCheckedAddOfStep
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q next : MemoryRegisters (sliceLanguage slice) profile}
    {block : EarlyMemBlock slice} {origin t dst flag lhs rhs}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .addWithOverflow t dst flag lhs rhs⟩)
    (formed : ssa.WF (language := sliceLanguage slice))
    (running : p.resourceExhausted = false)
    (raw : source.InstructionStep p next false (.addWithOverflow t dst flag lhs rhs) false) :
    ∃ schedule : CheckedAddSchedule source ssa program (continuation := continuation) p q,
      schedule.sourceNext = next := by
  rcases point.ordinaryOrResidual found fetched with
    ⟨before, after, ops, origins, checked, stacked, rename, fresh, image, resume⟩ |
    ⟨_, _, _, _, plain⟩
  · cases rename with
    | addWithOverflow left right sumRename flagRename apart =>
      rename_i flagDest _ _ _ leftLoads rightLoads sumDest leftArg rightArg
      obtain ⟨_, _, stored, prelude, tail, lookup, targetAt, pc, allOps⟩ := image
      have storedId := eq_of_beq (Array.find?_some
        (p := fun b : Register.EarlySSABlock slice => b.id == q.block) targetAt)
      let op : SSAOp (sliceLoweringLanguage slice) :=
        .located origin (.addWithOverflow t sumDest flagDest leftArg rightArg)
      have atOp : StoredLoadPrefix ssa p.frame stored.id (prelude.length + (leftLoads ++ rightLoads).length)
          (leftLoads ++ rightLoads) op := StoredLoadPrefix.ofBody lookup (storedId ▸ targetAt) allOps
      have start : q.instruction =
          (prelude.length + (leftLoads ++ rightLoads).length) - (leftLoads ++ rightLoads).length :=
        pc.trans (Nat.add_sub_cancel _ _).symm
      obtain ⟨loaded, targetNext, _, ⟨plan⟩, operation, aligned, position, unique⟩ :=
        atOp.checkedAdd left right sumRename flagRename apart fresh checked formed stacked.active.frame.symm
          storedId.symm start stacked raw
      have nextFetch : source.blockAt next = some block := by
        unfold Memory.blockAt at found ⊢
        rw [position.sourceFrame, position.sourceBlock]
        exact found
      have targetPC : targetNext.instruction = q.instruction +
          (List.append (List.append leftLoads rightLoads) [op]).length := by
        have last := List.length_append (as := leftLoads ++ rightLoads) (bs := [op])
        exact position.targetPC.trans ((Nat.add_assoc _ _ _).trans (congrArg (q.instruction + ·) last.symm))
      have atLoaded := plan.frame _ (Nat.le_refl _)
      rw [plan.last] at atLoaded
      have loadedPC := plan.position _ (Nat.le_refl _)
      rw [plan.last] at loadedPC
      have ⟨storedLocals, storedGraph, storedBlock, storedLookup, storedFind, _, storedFetch⟩ := atOp.stored
      have loadedFrame := atLoaded.1.trans stacked.active.frame.symm
      have loadedBlock := atLoaded.2.trans storedId.symm
      obtain ⟨bodyAt, _⟩ := registerBlock (ssa := ssa) (q := loaded)
        (loadedFrame.symm ▸ storedLookup) (loadedBlock.symm ▸ storedFind)
      refine ⟨⟨_, loaded, plan, next, targetNext,
        instructionStep_hosted running (position.sourceRunning.trans running) found fetched raw,
        position.sourceRunning.trans running, ?_, operation, unique, resume next targetNext position.sourceFrame nextFetch position.sourceBlock
          position.sourcePC position.targetBlock targetPC aligned⟩, rfl⟩
      let base := graphBase (language := sliceLanguage slice) storedLocals storedGraph
      refine ⟨_, origin, t, decodeDest base sumDest, decodeDest base flagDest,
        BIR.registerRead base leftArg, BIR.registerRead base rightArg, bodyAt, ?_⟩
      have pcEq : loaded.instruction = prelude.length + (leftLoads ++ rightLoads).length := by
        exact loadedPC.trans (congrArg (· + (leftLoads ++ rightLoads).length) pc)
      rw [pcEq, List.getElem?_map]
      exact congrArg (Option.map (decodeRegOp base)) storedFetch
  · cases plain

theorem SegmentPoint.prepareCheckedAdd
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile}
    {block : EarlyMemBlock slice} {origin t dst flag lhs rhs}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .addWithOverflow t dst flag lhs rhs⟩)
    (formed : ssa.WF (language := sliceLanguage slice))
    (running : p.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    Nonempty (CheckedAddSchedule source ssa program (continuation := continuation) p q) := by
  obtain ⟨_, raw⟩ := addWithOverflow_steppable_of_safe safe reached running found fetched
  obtain ⟨schedule, _⟩ := point.prepareCheckedAddOfStep found fetched formed running raw
  exact ⟨schedule⟩

/-- A related checkpoint is either an instruction boundary or within the
loads of this checked addition. -/
def CheckedAddSchedule.related
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile}
    (schedule : CheckedAddSchedule source ssa program (continuation := continuation) p q)
    (sourceState targetState : MemoryRegisters (sliceLanguage slice) profile) : Prop :=
  SegmentPoint source ssa program (continuation := continuation) sourceState targetState ∨
    (sourceState = p ∧ ∃ index ≤ schedule.count, targetState = schedule.plan.checkpoint index)

/-- Each actual tick of a checked addition either consumes one scheduled
load or pairs the located target add with the whole source instruction. -/
theorem CheckedAddSchedule.decide
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q actual : MemoryRegisters (sliceLanguage slice) profile}
    (schedule : CheckedAddSchedule source ssa program (continuation := continuation) p q) {index}
    (within : index ≤ schedule.count)
    (running : (schedule.plan.checkpoint index).resourceExhausted = false)
    (tick : (ssa.regView (language := sliceLanguage slice)).Step (schedule.plan.checkpoint index) actual) :
    SimStep ((Memory.Execution (language := sliceLanguage slice)).step source)
      schedule.related (fun p _ => sourceSegmentRank source p)
      (fun _ q => schedule.loaded.instruction - q.instruction) p (schedule.plan.checkpoint index) actual := by
  rcases Nat.eq_or_lt_of_le within with equal | inside
  · subst index
    have executed : (ssa.regView (language := sliceLanguage slice)).Step schedule.loaded actual :=
      schedule.plan.last ▸ tick
    have live : schedule.loaded.resourceExhausted = false :=
      congrArg (fun state => state.resourceExhausted) schedule.plan.last ▸ running
    unfold RegView.Step at executed
    rw [live] at executed
    have nextEq : actual = schedule.targetNext := by
      cases mode : actual.resourceExhausted with
      | false =>
        rw [mode] at executed
        exact (schedule.unique actual false executed).2
      | true =>
        rw [mode] at executed
        obtain ⟨_, failed, raw⟩ := executed
        exact Bool.noConfusion (schedule.unique failed true raw).1
    exact nextEq.symm ▸ SimStep.paired schedule.sourceNext schedule.sourceStep (.inl schedule.resumed)
  · exact schedule.plan.rankedTick inside running
      (fun index bound => .inr ⟨rfl, index, bound, rfl⟩) tick

/-- Every running checkpoint of the checked addition has a target step,
including the located operation at the end of the operand interval. -/
theorem CheckedAddSchedule.progress
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile}
    (schedule : CheckedAddSchedule source ssa program (continuation := continuation) p q) {index}
    (within : index ≤ schedule.count)
    (running : (schedule.plan.checkpoint index).resourceExhausted = false) :
    ∃ next, (SSA.Execution (language := sliceLanguage slice)).step ssa
      (schedule.plan.checkpoint index) next := by
  rcases Nat.eq_or_lt_of_le within with equal | inside
  · subst index
    have live : schedule.loaded.resourceExhausted = false :=
      congrArg (fun state => state.resourceExhausted) schedule.plan.last ▸ running
    have result : (ssa.regView (language := sliceLanguage slice)).Step schedule.loaded schedule.targetNext := by
      unfold RegView.Step
      rw [live, normalOutcome_running live schedule.operation]
      exact schedule.operation
    exact ⟨schedule.targetNext, schedule.plan.last.symm ▸ SSA.execution_step_iff.mpr result⟩
  · exact ⟨_, SSA.execution_step_iff.mpr (schedule.plan.hostedTick inside running).1⟩

end Concrete.Memory.SSARenaming
