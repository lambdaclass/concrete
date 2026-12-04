import Concrete.Memory.SSARenamingResidual

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Restore a suspended frame using the runtime state after the callee has
released its locals. Register values belong to the frame. The byte store
and ownership supply belong to the running machine. -/
private theorem InstructionPoint.resume
    {source target : Memory lang profile} {base rho}
    {p q endedP endedQ : MemoryRegisters language profile} {src dst}
    (point : InstructionPoint source target base rho p q)
    (bytes : endedP.bytes = endedQ.bytes)
    (ownership : endedP.ownership = endedQ.ownership)
    (addressSupply : endedP.nextAddressId = endedQ.nextAddressId)
    (bounded : Own.OwnIdsBounded endedQ.ownership) :
    InstructionPoint source target base rho
      (Memory.ReturnAt.resume ⟨p.toMemoryFrame, src⟩ p.callers endedP)
      (Memory.ReturnAt.resume ⟨q.toMemoryFrame, dst⟩ q.callers endedQ) := by
  refine ⟨⟨point.frame, point.metadata, ?_, ?_, ?_, point.sourceUnique, point.targetUnique,
    point.sourceUnaddressed, point.sharedRanges, bytes, point.sourceLiveUnique,
    point.targetLiveUnique, point.sourceVirtualUnallocated, point.targetUnaddressed,
    bounded, point.sourceInitializedLive, ⟨ownership, addressSupply⟩⟩, ?_⟩
  · intro root tracked
    have old := point.backing root tracked
    exact ⟨old.frame, old.live, old.initialized, old.moved, old.materialized,
      old.zeroValues, bytes, old.addressIds, addressSupply, ownership⟩
  · intro root cls
    obtain ⟨zero, addresses, fields⟩ := point.sourceDetached root cls
    exact ⟨zero, addresses, fields⟩
  · intro root cls
    obtain ⟨zero, addresses, fields⟩ := point.targetDetached root cls
    exact ⟨zero, addresses, fields⟩
  · intro root ty operand bound
    cases operand <;> exact point.virtual root ty _ bound

/-- A suspended pair saves the caller's register environment before the
result write, together with the checked destination and the environment
that the write will establish. -/
inductive CallStack (source : Memory lang profile) (ssa : SSA lang profile) :
    List (MemoryContinuation language.operands.Ty language.operands.Val) →
    List (MemoryContinuation language.operands.Ty language.operands.Val) → Prop where
  | nil : CallStack source ssa [] []
  | push {p q : MemoryRegisters language profile} {before after src dest}
      (point : InstructionPoint source (ssa.regView (language := language)).metaView
        (SSA.baseOf (language := language) ssa p.frame) before p q)
      (destination : CallDestRenames (language := language) before src dest after)
      (tail : CallStack source ssa p.callers q.callers) :
      CallStack source ssa
        (⟨p.toMemoryFrame, src⟩ :: p.callers)
        (⟨q.toMemoryFrame, dest.map (fun d =>
          ⟨d.1, decodeDest (SSA.baseOf (language := language) ssa p.frame) d.2⟩)⟩ :: q.callers)

/-- Return recovers the suspended point at the saved continuations, before
writing the result. The resumed states use the callee's final shared store. -/
theorem CallStack.resume
    {source : Memory lang profile} {ssa : SSA lang profile} {caller targetCaller rest targetRest}
    (stack : CallStack (language := language) source ssa (caller :: rest) (targetCaller :: targetRest))
    {endedP endedQ : MemoryRegisters language profile}
    (bytes : endedP.bytes = endedQ.bytes)
    (ownership : endedP.ownership = endedQ.ownership)
    (addressSupply : endedP.nextAddressId = endedQ.nextAddressId)
    (bounded : Own.OwnIdsBounded endedQ.ownership) :
    let base := SSA.baseOf (language := language) ssa caller.caller.frame
    ∃ before after dest, CallDestRenames (language := language) before caller.destination dest after ∧
      targetCaller.destination = dest.map (fun d => ⟨d.1, decodeDest base d.2⟩) ∧
      InstructionPoint source (ssa.regView (language := language)).metaView base before
        (Memory.ReturnAt.resume caller rest endedP) (Memory.ReturnAt.resume targetCaller targetRest endedQ) ∧
      CallStack source ssa rest targetRest := by
  cases stack with
  | push point dest tail =>
    exact ⟨_, _, _, dest, rfl, point.resume bytes ownership addressSupply bounded, tail⟩

end Concrete.Memory.SSARenaming
