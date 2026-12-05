import Concrete.Memory.SSARenamingSim.Lifetime
import Concrete.Memory.SSARenamingSim.Rank

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open SSARenamingCheck

/-- The number of source instructions before the checked terminator. The
only erased source operations advance inside the same block. -/
def sourceSegmentRank {slice : Slice} {profile : Profile}
    (source : ReferenceSSA.EarlyMem slice profile) (p : MemoryRegisters (sliceLanguage slice) profile) : Nat :=
  ((source.blockAt p).map fun block => block.body.length - p.instruction).getD 0

private theorem erasedRank {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile}
    {p next : MemoryRegisters (sliceLanguage slice) profile} {block inst}
    (found : source.blockAt p = some block) (fetched : block.body[p.instruction]? = some inst)
    (sameBlock : source.blockAt next = some block) (advance : next.instruction = p.instruction + 1) :
    sourceSegmentRank source next < sourceSegmentRank source p := by
  have taken := (List.getElem?_eq_some_iff.mp fetched).1
  unfold sourceSegmentRank
  rw [found, sameBlock, advance]
  change block.body.length - (p.instruction + 1) < block.body.length - p.instruction
  omega

private theorem hostedInstruction {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile}
    {p next : MemoryRegisters (sliceLanguage slice) profile} {block inst}
    (running : p.resourceExhausted = false) (nextRunning : next.resourceExhausted = false)
    (found : source.blockAt p = some block) (fetched : block.body[p.instruction]? = some inst)
    (step : source.InstructionStep p next false inst.instruction false) :
    (Memory.Execution (language := sliceLanguage slice)).step source p next := by
  apply Memory.execution_step_iff.mpr
  unfold Memory.Step
  rw [running, nextRunning]
  refine ⟨block, found, ?_⟩
  split
  · rename_i op actual
    cases Option.some.inj (actual.symm.trans fetched)
    exact step
  · rename_i actual
    cases actual.symm.trans fetched

/-- Erasing a virtual begin consumes a real source instruction at a strictly
smaller segment rank while leaving the target checkpoint in place. -/
theorem StackedInstructionPoint.skipVirtualBegin {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {p q : MemoryRegisters (sliceLanguage slice) profile} {rho root block origin}
    (point : StackedInstructionPoint source ssa rho p q)
    (running : p.resourceExhausted = false)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .beginLifetime root⟩)
    (virtual : source.classAt p.frame root = some .virtual)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next ∧
      StackedInstructionPoint source ssa rho next q ∧ sourceSegmentRank source next < sourceSegmentRank source p := by
  obtain ⟨next, mode, step⟩ := instructionOutcome_of_safe safe reached running found fetched rfl
  cases mode with
  | true =>
    have unavailable : source.BeginExhausted p root := step
    cases virtual.symm.trans unavailable.materialized
  | false =>
    obtain ⟨opened, began, rfl⟩ := step
    have position := beginsPoint began
    have sourceNext : source.InstructionStep p opened.advance false (.beginLifetime root) false :=
      ⟨opened, began, rfl⟩
    have foundNext : source.blockAt opened.advance = some block := by
      unfold Memory.blockAt at found ⊢
      rw [MemoryRegisters.advance_toMemoryFrame, position.1, position.2.2.1]
      exact found
    have related := (point.active.afterVirtualBegin virtual began).advanceSource
    exact ⟨opened.advance, hostedInstruction running (position.2.2.2.2.2.trans running) found fetched sourceNext,
      ⟨position.2.2.1.symm ▸ related, position.2.2.1.symm ▸ point.coverage,
        position.2.2.1.symm ▸ point.declared, point.handoff,
        position.2.2.2.1.symm ▸ point.callers⟩,
      erasedRank found fetched foundNext (congrArg (· + 1) position.2.1)⟩

/-- Erasing a virtual end removes its source binding at a smaller segment
rank. Target register lifetimes remain available for frame cleanup. -/
theorem StackedInstructionPoint.skipVirtualEnd {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {p q : MemoryRegisters (sliceLanguage slice) profile} {rho root block origin}
    (point : StackedInstructionPoint source ssa rho p q)
    (running : p.resourceExhausted = false)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .endLifetime root⟩)
    (virtual : source.classAt p.frame root = some .virtual)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next ∧
      StackedInstructionPoint source ssa (updateRho rho root none) next q ∧
      sourceSegmentRank source next < sourceSegmentRank source p := by
  obtain ⟨next, mode, step⟩ := instructionOutcome_of_safe safe reached running found fetched rfl
  cases mode with
  | true => cases step
  | false =>
    obtain ⟨ended, release, rfl⟩ := step
    have related := (point.active.afterVirtualEnd virtual release).advanceSource
    refine ⟨ended.advance, ?_⟩
    rcases release.2 with ⟨_, rfl⟩ | ⟨physical, _⟩
    · have good : RhoDeclared source p.frame (updateRho rho root none) := by
        intro name ty operand member
        unfold updateRho at member
        split at member
        · cases member
        · exact point.declared name ty operand member
      refine ⟨?_, ⟨related, point.coverage, good, point.handoff, point.callers⟩, ?_⟩
      · exact hostedInstruction running running found fetched ⟨_, release, rfl⟩
      · exact erasedRank found fetched found rfl
    · cases virtual.symm.trans physical

end Concrete.Memory.SSARenaming
