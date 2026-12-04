import Concrete.Memory.SSARenamingSim.Operands

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)

private theorem physicalDestination {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {before after : Rho language.operands.Ty lang.literal} {ty} {place : Place _ ty} {dest}
    (rename : DestRenames before ⟨place, .materialized⟩ dest after) : dest = .place place := by
  cases rename
  rfl

private theorem typedArgs_typeIn {Ty : Type} {Read : Ty → Type} {types}
    (args : Args Read types) : ∀ arg ∈ typedArgs args, arg.1 ∈ types := by
  induction args with
  | nil => intro _ member; cases member
  | cons arg rest ih =>
    intro operand member
    rcases List.mem_cons.mp member with rfl | tail
    · exact .head _
    · exact .tail _ (ih operand tail)

/-- An operation on Copy operands runs its complete checked load prefix
and writes its result through the physical destination. -/
theorem StoredInstRenaming.materializedCopyOperation {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin opcode types ty checks addresses} {dst : Place EarlyTy ty}
    {args : Args (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) types}
    {op : (sliceLoweringLanguage slice).operation opcode types ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, .op ⟨dst, .materialized⟩ op args checks addresses⟩)
    (checked : SSARenamingCheck.InstructionChecked source fn (.op ⟨dst, .materialized⟩ op args checks addresses))
    (formed : ssa.WF (language := sliceLanguage slice))
    (copies : ∀ ty ∈ types, (sliceLanguage slice).operands.isCopy ty = true) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa before p q →
        source.InstructionStep p next false (.op ⟨dst, .materialized⟩ op args checks addresses) false →
        ∃ final targetNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
          view.StepOutcome final targetNext false ∧
          InstructionPoint source view.metaView base after next targetNext := by
  obtain ⟨before, afterReads, _, loads, operands, dest, targetBlock, atIndex, rename, destination, atOp, fresh⟩ :=
    stored.operationParts
  have destinationEq := physicalDestination destination
  subst dest
  refine ⟨before, afterReads, targetBlock, atIndex - loads.length, ?_⟩
  intro p q next frame atBlock pc stacked step
  have callerFrame := stacked.active.frame.trans frame
  have point := stacked.active
  have coverage := stacked.coverage
  rw [callerFrame] at point coverage
  obtain ⟨values, ps, resolved, result, effects, changed, pSaved, evaluated,
    normal, resolution, ran, _, sourceWrite, rfl⟩ := step
  obtain ⟨rfl, computed, rfl, rfl⟩ := ran
  have nilAddresses := mapM_nil_of_result_nil resolution
  subst addresses
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  let view := ssa.regView (language := sliceLanguage slice)
  let target := view.metaView
  have reads : source.readOperands (typedArgs args) p = some (values, ps) :=
    (readArgs_eq_readOperands args p).symm.trans evaluated
  obtain ⟨final, steps, _, run⟩ := atOp.interval.runOperands formed rename.operands frame atBlock pc point fresh
    checked.2.1 coverage reads
  obtain ⟨_, _, _, _, finalFrame, finalBlock, finalIndex, _⟩ :=
    atOp.interval.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨preparedValues, preparedSource, evaluatedSource, agreement, prepared⟩ :=
    atOp.interval.prepareOperands formed rename.operands point fresh run
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (reads.symm.trans evaluatedSource))
  have evaluatedTarget := readCopyOperands_of_values prepared.targetUnaddressed.1 prepared.targetOwnershipBounded
    (fun arg member => copies arg.1 (typedArgs_typeIn operands arg member)) agreement
  have argsRead : target.readArgs (decodeArgs base operands) final = some (values, final) :=
    (readArgs_eq_readOperands (decodeArgs base operands) final).trans
      ((typedArgs_decode base operands).symm ▸ evaluatedTarget)
  have sourceStore := point.toInstructionBacking.noAddressesAfterArgs evaluated
  have targetStore := Memory.operationStore_addressed_nil
    (logical := false) prepared.targetUnaddressed.1 prepared.targetUnaddressed.2
  change source.Writes (Memory.applyOperation ps false (Memory.operationStore ps false)) _ result pSaved at sourceWrite
  rw [Memory.applyOperation_id sourceStore] at sourceWrite
  have tracked := write_tracked sourceWrite
  have destLive := (prepared.backing dst.root tracked).live.symm.trans (write_live sourceWrite)
  have targetCompute : (sliceLanguage slice).operation target.declarations opcode types ty values profile.memoryTarget []
      (Memory.operationStore final false) result [] (Memory.operationStore final false) :=
    ⟨rfl, prepared.metadata.declarations ▸ computed, rfl, rfl⟩
  obtain ⟨targetSaved, targetWrite, resultPoint⟩ := prepared.afterMaterializedWrite sourceWrite
  have advanceEffects (state : MemoryRegisters (sliceLanguage slice) profile) :
      {state.advance with effects := state.effects ++ []} = state.advance := by
    cases state
    simp [MemoryRegisters.advance]
  refine ⟨final, targetSaved.advance, steps, (atOp.atOperation finalFrame finalBlock finalIndex).mpr ?_,
    (advanceEffects pSaved).symm ▸ resultPoint.advanceSource.advanceTarget⟩
  refine ⟨values, final, [], result, [], Memory.operationStore final false, targetSaved,
    argsRead, normal, rfl, targetCompute, rfl, ?_, (advanceEffects targetSaved).symm⟩
  change target.WriteParams [⟨ty, ⟨dst, .materialized⟩⟩] [result]
    (Memory.applyOperation final false (Memory.operationStore final false)) targetSaved false
  rw [Memory.applyOperation_id targetStore]
  exact .cons (by rw [ite_eq_left destLive]) targetWrite (.nil _)

/-- A trapping Copy operation executes the checked load prefix and
observes the source trap at the corresponding located operation. -/
theorem StoredInstRenaming.copyOperationTrap {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin opcode types ty checks addresses} {dst : MemoryPlace EarlyTy ty}
    {args : Args (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) types}
    {op : (sliceLoweringLanguage slice).operation opcode types ty}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .op dst op args checks addresses⟩)
    (checked : SSARenamingCheck.InstructionChecked source fn (.op dst op args checks addresses))
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa)
    (copies : ∀ ty ∈ types, (sliceLanguage slice).operands.isCopy ty = true) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ before targetBlock start,
      ∀ (p q : MemoryRegisters (sliceLanguage slice) profile) sourceBlock kind,
        source.blockAt p = some sourceBlock →
        sourceBlock.body[p.instruction]? = some ⟨origin, .op dst op args checks addresses⟩ →
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        p.resourceExhausted = false → q.resourceExhausted = false →
        StackedInstructionPoint source ssa before p q →
        source.instructionTrap p (.op dst op args checks addresses) = some kind →
        ∃ final, Steps (fun a b => view.StepOutcome a b false) q final ∧
          source.terminalObservation p = view.terminalObservation final := by
  obtain ⟨before, _, _, loads, operands, dest, targetBlock, atIndex, rename, _, atOp, fresh⟩ :=
    stored.operationParts
  refine ⟨before, targetBlock, atIndex - loads.length, ?_⟩
  intro p q sourceBlock kind sourceFound sourceOp frame atBlock pc sourceRunning targetRunning stacked trap
  have callerFrame := stacked.active.frame.trans frame
  have point := stacked.active
  have coverage := stacked.coverage
  rw [callerFrame] at point coverage
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  have trapped :
      (source.readArgs args p).bind (fun out => Memory.firstTrap (.operator opcode) out.1 checks) =
        some kind := trap
  obtain ⟨⟨values, ps⟩, sourceRead, first⟩ := Option.bind_eq_some_iff.mp trapped
  have evaluation : source.readOperands (typedArgs args) p = some (values, ps) :=
    (readArgs_eq_readOperands args p).symm.trans sourceRead
  obtain ⟨final, steps, running, run⟩ := atOp.interval.runOperands formed rename.operands frame atBlock pc
    point fresh checked.2.1 coverage evaluation
  obtain ⟨_, _, _, _, finalFrame, finalBlock, finalIndex, _⟩ := atOp.interval.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨preparedValues, preparedSource, evaluated, agreement, prepared⟩ :=
    atOp.interval.prepareOperands formed rename.operands point fresh run
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluation.symm.trans evaluated))
  have copied := readCopyOperands_of_values prepared.targetUnaddressed.1 prepared.targetOwnershipBounded
    (fun arg member => copies arg.1 (typedArgs_typeIn operands arg member)) agreement
  have targetRead : view.metaView.readArgs (decodeArgs base operands) final = some (values, final) :=
    (readArgs_eq_readOperands (decodeArgs base operands) final).trans
      ((typedArgs_decode base operands).symm ▸ copied)
  let located : SSAOp (sliceLoweringLanguage slice) := .located origin
    (.op dest op operands checks (addresses.map fun p => ⟨p.1, p.2.logical⟩))
  have targetTrap : view.opTrap final (decodeRegOp base located) = some (kind, origin) := by
    have evaluated : (view.metaView.readArgs (decodeArgs base operands) final).bind
        (fun out => Memory.firstTrap (.operator opcode) out.1 checks) = some kind :=
      targetRead.symm ▸ first
    exact congrArg (Option.map (·, origin)) evaluated
  refine ⟨final, steps, ?_⟩
  have targetObs := atOp.observationAtOperation finalFrame finalBlock finalIndex (running.trans targetRunning)
  refine Eq.trans ?_ targetObs.symm
  let render (selected : Option (TrapKind × Origin)) (project : _) : Option Observation := do
    let (kind, site) ← selected
    let .trapped status kind _ ← (sliceLanguage slice).hostedResult (.trapped kind site.operation) | none
    return .trapped status kind site.lexical (trapDiagnostic project kind site.operation site.lexical)
  refine Eq.trans ?_ (Eq.trans (congrArg (render · source.project) targetTrap.symm)
    (congrArg (render _) static.header.1.symm))
  unfold Memory.terminalObservation
  rw [sourceRunning, sourceFound]
  simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
  rw [sourceOp]
  exact congrArg (fun selected => selected.bind fun t => render (some (t, origin)) source.project) trap

end Concrete.Memory.SSARenaming
