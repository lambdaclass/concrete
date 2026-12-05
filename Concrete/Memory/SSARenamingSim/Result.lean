import Concrete.Memory.SSARenamingSim.Call

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)
open SSARenamingCheck

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private def returnObservation (memory : Memory lang profile)
    (q : MemoryRegisters language profile) {ty : language.operands.Ty}
    (operand : MemoryRead _ lang.literal ty) : Option Observation := do
  if !q.callers.isEmpty || q.frame != memory.entry then none else
  let (value, afterRead) ← memory.readValue q operand
  if !(afterRead.live.all (memory.canEnd afterRead)) then none else
  let .returned status ← language.hostedResult (.returned value) | none
  return .returned status ByteArray.empty

private theorem memoryReturnObservation {memory : Memory lang profile}
    {q : MemoryRegisters language profile} {block ty} {operand : MemoryRead _ lang.literal ty}
    (found : memory.blockAt q = some block) (pc : q.instruction = block.body.length)
    (ending : block.ending = .ret (some ⟨ty, operand⟩)) (running : q.resourceExhausted = false) :
    memory.terminalObservation q = returnObservation memory q operand := by
  have absent : block.body[q.instruction]? = none := List.getElem?_eq_none (Nat.le_of_eq pc.symm)
  unfold Memory.terminalObservation
  rw [running, found]
  simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
  rw [absent, pc, ending]
  simp only [bne_self_eq_false, Bool.false_eq_true, ↓reduceIte]
  rfl

private theorem registerReturnObservation {view : RegView lang profile}
    {q : MemoryRegisters language profile} {body block ty} {operand : MemoryRead _ lang.literal ty}
    (fetched : view.bodyAt q.frame q.block = some body)
    (found : view.metaView.blockAt q = some block)
    (pc : q.instruction = body.length) (ending : block.ending = .ret (some ⟨ty, operand⟩))
    (running : q.resourceExhausted = false) :
    view.terminalObservation q = returnObservation view.metaView q operand := by
  have absent : body[q.instruction]? = none := List.getElem?_eq_none (Nat.le_of_eq pc.symm)
  unfold RegView.terminalObservation
  rw [running, fetched, found]
  simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
  rw [absent, pc, ending]
  simp only [bne_self_eq_false, Bool.false_eq_true, ↓reduceIte]
  rfl

private theorem CallStack.nilSource {source : Memory lang profile} {ssa : SSA lang profile} {targetStack}
    (stack : CallStack (language := language) source ssa [] targetStack) : targetStack = [] := by
  cases stack
  rfl

/-- An entry return has the same hosted value after the stored operand
loads. Cleanup permissions include every live target register. -/
theorem TermRenames.entryReturnObservation {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn locals graph witness before suffix ty operand}
    {read : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    {sourceBlock : ReferenceSSA.EarlyMemBlock slice} {parent : ReferenceSSA.Register.EarlySSABlock slice}
    {p q : MemoryRegisters (sliceLanguage slice) profile} {observation}
    (rename : TermRenames source fn sourceBlock.id graph witness before suffix
      (.ret (some ⟨ty, read⟩)) (.ret (some ⟨ty, operand⟩)))
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa)
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (sourceFetch : source.blockAt p = some sourceBlock) (sourcePC : p.instruction = sourceBlock.body.length)
    (sourceEnding : sourceBlock.ending = .ret (some ⟨ty, read⟩))
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (ending : parent.ending = .ret (some ⟨ty, operand⟩))
    (interval : StoredLoadInterval ssa fn q.block parent.body.length suffix)
    (pc : q.instruction = parent.body.length - suffix.length)
    (frame : q.frame = fn)
    (stacked : StackedInstructionPoint source ssa before p q)
    (sourceRunning : p.resourceExhausted = false)
    (targetRunning : q.resourceExhausted = false)
    (observed : source.terminalObservation p = some observation) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ final, Steps ((SSA.Execution (language := sliceLanguage slice)).step ssa) q final ∧
      view.terminalObservation final = some observation := by
  dsimp only
  obtain ⟨same, after, fresh, checked, renamed⟩ := rename
  cases same
  have result := (memoryReturnObservation sourceFetch sourcePC sourceEnding sourceRunning).symm.trans observed
  unfold returnObservation at result
  have entry : p.frame = source.entry := by
    by_cases same : p.frame = source.entry
    · exact same
    · have bne : (p.frame != source.entry) = true := by simp [same]
      simp [bne] at result
  have empty : p.callers = [] := by
    cases stack : p.callers with
    | nil => rfl
    | cons caller tail => simp [stack] at result
  have quiet : q.callers = [] := CallStack.nilSource (empty ▸ stacked.callers)
  simp only [entry, empty, List.isEmpty_nil, Bool.not_true, bne_self_eq_false, Bool.or_self,
    Bool.false_eq_true, ↓reduceIte] at result
  obtain ⟨⟨value, ps⟩, evaluated, rendered⟩ := Option.bind_eq_some_iff.mp result
  have allowed : ps.live.all (source.canEnd ps) = true := by
    cases clean : ps.live.all (source.canEnd ps)
    · simp [clean] at rendered
    · rfl
  have pFrame := stacked.active.frame.trans frame
  obtain ⟨final, qs, ticks, finalFrame, finalBlock, finalPC, replay, related, vacant, _, finalCallers⟩ :=
    interval.readTermOperand formed stacked.handoff renamed checked (pFrame ▸ stacked.declared)
      fresh frame rfl pc (pFrame ▸ stacked.active) (pFrame ▸ stacked.coverage) evaluated
  have qsFrame := (Memory.readValue_frame replay).frame.trans finalFrame
  have targetAllowed : qs.live.all ((ssa.regView (language := sliceLanguage slice)).metaView.canEnd qs) = true :=
    related.toInstructionBacking.canEndAll_of_source
    (qsFrame.symm ▸ lookup) (qsFrame ▸ vacant) allowed
  have finalEntry := finalFrame.trans (frame.symm.trans
    (stacked.active.frame.symm.trans (entry.trans static.header.2.1.symm)))
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  have renderTarget : returnObservation view.metaView final (BIR.registerRead base operand) = some observation := by
    unfold returnObservation
    have noCaller : final.callers = [] := finalCallers.trans quiet
    have atEntry : final.frame = view.metaView.entry := finalEntry
    simp only [atEntry, noCaller, List.isEmpty_nil, Bool.not_true, bne_self_eq_false, Bool.or_self,
      Bool.false_eq_true, ↓reduceIte]
    refine Option.bind_eq_some_iff.mpr ⟨(value, qs), replay, ?_⟩
    have clean : ¬ (!qs.live.all (view.metaView.canEnd qs)) = true := by
      change qs.live.all (view.metaView.canEnd qs) = true at targetAllowed
      simp [targetAllowed]
    exact (ite_eq_right clean).trans (by
      simpa only [allowed, Bool.not_true, Bool.false_eq_true, ↓reduceIte] using rendered)
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := final)
    (finalFrame.symm ▸ lookup) (finalBlock.symm ▸ targetFetch)
  obtain ⟨hosted, finalRunning⟩ := normalOutcomes_hosted targetRunning ticks
  have baseEq := SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
  refine ⟨final, hosted, (registerReturnObservation body header (finalPC.trans (List.length_map ..).symm)
    (operand := BIR.registerRead (graphBase (language := sliceLanguage slice) locals graph) operand)
    (by
      change lowerSSATerm (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) (graphBase (language := sliceLanguage slice) locals graph) parent.ending = _
      with_unfolding_all rw [ending]
      rfl)
    finalRunning).trans (baseEq ▸ renderTarget)⟩

end Concrete.Memory.SSARenaming
