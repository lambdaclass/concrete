import Concrete.Memory.SSARenamingSim.Edge
import Concrete.Memory.SSARenamingSim.Frames

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface SSARenamingCheck

def enterCallee {language : CoreLanguage} {profile : Profile}
    (caller : MemoryRegisters language profile) (callee : FnId) (entry : BlockId)
    (destination : Option (Sigma (MemoryPlace language.operands.Ty))) : MemoryRegisters language profile :=
  { toMemoryFrame := ⟨callee, entry, 0, [], [], [], [], [], [], []⟩
    bytes := caller.bytes
    ownership := caller.ownership
    nextAddressId := caller.nextAddressId
    effects := caller.effects
    callers := ⟨caller.advance.toMemoryFrame, destination⟩ :: caller.callers }

private theorem callerAddresses {language : CoreLanguage} {profile : Profile}
    {caller : MemoryRegisters language profile} {callee entry dst}
    (plain : caller.addressIds = [] ∧ ∀ c ∈ caller.callers, c.caller.addressIds = []) :
    ∀ c ∈ (enterCallee caller callee entry dst).callers, c.caller.addressIds = [] := by
  intro c member
  rcases List.mem_cons.mp member with rfl | tail
  · exact plain.1
  · exact plain.2 c tail

private theorem calleeInstructionPoint {slice : Slice} {profile : Profile}
    {source target : ReferenceSSA.EarlyMem slice profile} {base calleeBase rho p q callee srcEntry dstEntry srcDest dstDest}
    (point : InstructionPoint source target base rho p q) :
    InstructionPoint source target calleeBase (ReferenceSSA.Register.Env.empty (slice := slice))
      (enterCallee p callee srcEntry srcDest) (enterCallee q callee dstEntry dstDest) := by
  refine ⟨⟨rfl, point.metadata, ?_, ?_, ?_, .nil, .nil,
    ⟨rfl, callerAddresses point.sourceUnaddressed⟩, rfl, point.sharedBytes, .nil, .nil,
    fun _ _ => rfl, ⟨rfl, callerAddresses point.targetUnaddressed⟩,
    point.targetOwnershipBounded, nofun, point.sharedIdentity⟩, nofun⟩
  · intro _ _
    exact ⟨rfl, rfl, rfl, rfl, rfl, rfl, point.sharedBytes, rfl,
      point.sharedIdentity.2, point.sharedIdentity.1⟩
  · intro _ _
    exact ⟨rfl, rfl, nofun⟩
  · intro _ _
    exact ⟨rfl, rfl, nofun⟩

private theorem emptyOperandsRename {slice : Slice}
    {site index before after loads args}
    (rename : OperandsRename (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
      site index before [] loads args after) :
    loads = [] ∧ args = [] ∧ after = before := by
  cases rename
  exact ⟨rfl, rfl, rfl⟩

/-- A parameterless call saves the checked destination pair and enters the
callee's retained block through the stored prologue. -/
theorem StoredInstRenaming.parameterlessCall {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin callee srcDest checks witness}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .call callee srcDest [] checks⟩)
    (entry : EntryRenames source ssa callee witness)
    (formed : ssa.WF (language := sliceLanguage slice)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start dest,
      CallDestRenames (language := sliceLanguage slice) before srcDest dest after ∧
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa before p q →
        source.InstructionStep p next false (.call callee srcDest [] checks) false →
        ∃ entered targetNext,
          view.StepOutcome q entered false ∧ view.StepOutcome entered targetNext false ∧
          next.callers.head? = some ⟨p.advance.toMemoryFrame, srcDest⟩ ∧
          targetNext.callers.head? = some ⟨q.advance.toMemoryFrame,
            dest.map (fun d => ⟨d.1, decodeDest base d.2⟩)⟩ ∧
          StackedInstructionPoint source ssa (witness.entryRho next.block) next targetNext := by
  obtain ⟨before, middle, after, loads, args, dest, targetBlock, start, renamed, destination, atOp, _⟩ :=
    stored.callParts
  obtain ⟨loadsEq, argsEq, middleEq⟩ := emptyOperandsRename renamed
  subst loads args middle
  refine ⟨before, after, targetBlock, start, dest, destination, ?_⟩
  intro p q next frame block pc stacked step
  have callerFrame := stacked.active.frame.trans frame
  have point := stacked.active
  rw [callerFrame] at point
  obtain ⟨noTrap, values, ps, srcGraph, srcHead, evaluated, sourceFn, sourceFound, types, params⟩ := step
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj evaluated)
  have noParams : srcHead.params = [] := List.map_eq_nil_iff.mp types.symm
  rw [noParams] at params
  change source.WriteParams [] [] _ next false at params
  cases params
  have declared := EntryRenames.declared entry sourceFn
  obtain ⟨locals, graph, targetGraph, sourceEntry, prologue, head, outgoing, updated, dests, values, slots,
    sourceLookup, targetLookup, sourceEntryFound, prologueFound, headFound, _, _, _, _, _,
    plan, prologueBody, _, prologueEnding, slotTypes, outgoingReads, entryRho⟩ := entry
  cases Option.some.inj (sourceLookup.symm.trans sourceFn)
  cases Option.some.inj (sourceEntryFound.symm.trans sourceFound)
  rw [noParams] at plan
  obtain ⟨paramReadsEmpty, rfl, rfl, rfl⟩ := paramsRenameEmpty plan
  have noPrologueParams : prologue.params = [] := List.map_eq_nil_iff.mp paramReadsEmpty
  obtain ⟨noSlots, noOutgoingArgs⟩ := emptySlots outgoingReads
  have noHeadParams : head.params = [] :=
    List.map_eq_nil_iff.mp (slotTypes.symm.trans (congrArg (List.map Prod.snd) noSlots))
  have emptyPrologue : prologue.body = [] := prologueBody
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  let calleeBase := SSA.baseOf (language := sliceLanguage slice) ssa callee
  let view := ssa.regView (language := sliceLanguage slice)
  let targetDest : Option (Sigma (MemoryPlace EarlyTy)) := dest.map (fun d => ⟨d.1, decodeDest (language := sliceLanguage slice) base d.2⟩)
  let entered := enterCallee q callee targetGraph.entry targetDest
  let final := atPoint entered outgoing.target 0
  let decodeBlock := decodedHeader (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
    (graphBase (language := sliceLanguage slice) locals targetGraph)
  have targetAtEntry := registerGraph (language := sliceLanguage slice) targetLookup
  have foundEntry : (targetGraph.blocks.map decodeBlock).find? (·.id == targetGraph.entry) = some (decodeBlock prologue) := by
    exact Array.find?_map.trans (congrArg (Option.map decodeBlock) prologueFound)
  have emptyHeader : (decodeBlock prologue).params = [] := by
    change List.map _ prologue.params = []
    rw [noPrologueParams]
    rfl
  have call : view.StepOutcome q entered false := by
    apply (atOp.atOperation frame block pc).mpr
    refine ⟨noTrap, [], q, _, decodeBlock prologue, rfl, targetAtEntry, foundEntry, ?_, ?_⟩
    · rw [emptyHeader]
      rfl
    · rw [emptyHeader]
      exact .nil _
  have rho : witness.entryRho srcGraph.entry = ReferenceSSA.Register.Env.empty :=
    entryRho.trans (congrArg (fun xs => ReferenceSSA.Register.envFromSlots xs head.params) noSlots)
  have related := calleeInstructionPoint (calleeBase := calleeBase) (callee := callee)
    (srcEntry := srcGraph.entry) (dstEntry := targetGraph.entry) (srcDest := srcDest)
    (dstDest := targetDest) point
  have argsRead : view.metaView.readOperands
      (outgoing.arguments.map (BIR.operand (language := sliceLanguage slice)
        (graphBase (language := sliceLanguage slice) locals targetGraph))) entered = some ([], entered) := by
    rw [noOutgoingArgs]
    rfl
  have untouched : LinearRegisterCoverage (language := sliceLanguage slice) view.metaView
      (graphBase (language := sliceLanguage slice) locals targetGraph) entered := by
    unfold LinearRegisterCoverage
    intros
    rfl
  obtain ⟨saved, prologueTick, ran, _, vacant⟩ := registerJump_of_reads formed targetLookup
    (q := entered) rfl prologueFound (congrArg List.length emptyPrologue.symm) prologueEnding argsRead related.toInstructionBacking untouched
  have atHead := (registerBlock (ssa := ssa) (q := final) targetLookup headFound).2
  have headParams : (decodeBlock head).params = [] := by
    change List.map _ head.params = []
    rw [noHeadParams]
    rfl
  obtain ⟨returned, read, header, evaluated, found, _, writes⟩ := ran
  change view.metaView.readOperands
      (outgoing.arguments.map (BIR.operand (language := sliceLanguage slice)
        (graphBase (language := sliceLanguage slice) locals targetGraph))) entered = some (returned, read) at evaluated
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (argsRead.symm.trans evaluated))
  cases Option.some.inj (found.symm.trans atHead)
  change view.metaView.WriteParams (decodeBlock head).params [] final saved false at writes
  rw [headParams] at writes
  cases writes
  have arrived := related.relocate srcGraph.entry outgoing.target 0 0
  refine ⟨entered, final, call, prologueTick, rfl, rfl, ?_⟩
  refine ⟨rho.symm ▸ arrived, ?_, declared, stacked.handoff, ?_⟩
  · rw [SSA.baseOf_of_lookup targetLookup]
    exact vacant (fun row member => by rw [noOutgoingArgs] at member; cases member)
  · have saved := CallStack.push (p := p.advance) (q := q.advance)
      stacked.active.advanceSource.advanceTarget stacked.coverage stacked.declared destination stacked.callers
    change CallStack source ssa
      (⟨p.advance.toMemoryFrame, srcDest⟩ :: p.callers)
      (⟨q.advance.toMemoryFrame, dest.map (fun d => ⟨d.1, decodeDest base d.2⟩)⟩ :: q.callers)
    change CallStack source ssa
      (⟨p.advance.toMemoryFrame, srcDest⟩ :: p.callers)
      (⟨q.advance.toMemoryFrame, dest.map (fun d =>
        ⟨d.1, decodeDest (SSA.baseOf (language := sliceLanguage slice) ssa p.frame) d.2⟩)⟩ :: q.callers) at saved
    simpa only [callerFrame, base] using saved

def restoredCaller {language : CoreLanguage} {profile : Profile}
    (state : MemoryRegisters language profile) : MemoryRegisters language profile :=
  {state.advance with resourceExhausted := false}

/-- A callee which returns immediately without a value restores the saved
caller and performs the empty destination transfer. -/
theorem StackedInstructionPoint.immediateVoidReturn {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {callee calleeLocals calleeGraph witness sourceBlock before calleeEnv suffix targetBlock}
    {p q : MemoryRegisters (sliceLanguage slice) profile}
    (point : StackedInstructionPoint source ssa before p q)
    (function : AList.lookup ssa.functions callee = some (calleeLocals, calleeGraph))
    (found : calleeGraph.blocks.find? (·.id == targetBlock.id) = some targetBlock)
    (body : targetBlock.body = [])
    (term : TermRenames source callee sourceBlock calleeGraph witness
      calleeEnv suffix (.ret none) targetBlock.ending) :
    let view := ssa.regView (language := sliceLanguage slice)
    source.Return none (enterCallee p callee sourceBlock none) (restoredCaller p) false ∧
    view.StepOutcome (enterCallee q callee targetBlock.id none) (restoredCaller q) false ∧
    StackedInstructionPoint source ssa before (restoredCaller p) (restoredCaller q) := by
  let view := ssa.regView (language := sliceLanguage slice)
  let entered := enterCallee q callee targetBlock.id none
  have returnEmpty : ∀ state : MemoryRegisters (sliceLanguage slice) profile,
      ∀ target : ReferenceSSA.EarlyMem slice profile, ∀ (entryId : BlockId),
      target.Return none (enterCallee state callee entryId none) (restoredCaller state) false := by
    intro state target entryId
    refine ⟨_, _, [], _, _, rfl, rfl, .nil _, rfl, ?_⟩
    exact .nil _
  have advanced := point.active.advanceSource.advanceTarget
  have resumed := advanced.resume (endedP := p) (endedQ := q) (src := none) (dst := none)
    point.active.sharedBytes point.active.sharedIdentity.1 point.active.sharedIdentity.2
    point.active.targetOwnershipBounded
  refine ⟨returnEmpty p source sourceBlock, ?_, ⟨resumed, point.coverage, point.declared, point.handoff, point.callers⟩⟩
  have ending : targetBlock.ending = .ret none := by
    cases h : targetBlock.ending with
    | ret value =>
      cases value with
      | none => rfl
      | some value =>
        rw [h] at term
        exact False.elim term
    | jump _ | branch _ _ _ | trap _ _ | invalid =>
      rw [h] at term
      exact False.elim term
  have fetched := registerBlock (ssa := ssa) (q := entered) function found
  have emptyBody : view.bodyAt entered.frame entered.block = some [] :=
    fetched.1.trans (congrArg (fun ops => some (ops.map (decodeRegOp
      (language := sliceLanguage slice) (graphBase (language := sliceLanguage slice) calleeLocals calleeGraph)))) body)
  apply (viewOutcome emptyBody fetched.2).mpr
  refine ⟨rfl, ?_⟩
  change view.metaView.ControlStep entered (restoredCaller q) (lowerSSATerm
    (graphBase (language := sliceLanguage slice) calleeLocals calleeGraph) targetBlock.ending) false
  rw [ending]
  exact returnEmpty q view.metaView targetBlock.id

end Concrete.Memory.SSARenaming
