import Concrete.Memory.SSARenamingSim.Operands
import Concrete.Memory.SSARenamingResidual

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)

private theorem physicalDestination {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {before after : Rho language.operands.Ty lang.literal} {ty} {place : Place _ ty} {dest}
    (rename : DestRenames before ⟨place, .materialized⟩ dest after) : dest = .place place := by
  cases rename
  rfl

private theorem nullaryArguments {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {site pos before after loads operands}
    (rename : ArgsRename (language := language) (lang := lang) site pos before .nil loads operands after) :
    loads = [] ∧ operands = .nil ∧ after = before := by
  cases rename
  exact ⟨rfl, rfl, rfl⟩

private theorem replayMaterializedNullaryOp {slice : Slice} {profile : Profile}
    {source target : ReferenceSSA.EarlyMem slice profile} {p q next base rho ty opcode checks}
    {dst : Place EarlyTy ty} {op : (sliceLoweringLanguage slice).operation opcode [] ty}
    (point : InstructionPoint source target base rho p q)
    (step : source.InstructionStep p next false (.op ⟨dst, .materialized⟩ op .nil checks []) false) :
    ∃ targetNext, target.InstructionStepWith q targetNext false true
      (.op ⟨dst, .materialized⟩ op .nil checks []) false ∧
      InstructionPoint source target base rho next targetNext := by
  obtain ⟨values, ps, addressed, result, effects, changed, stored, read, trap, resolved, ran, _, write, rfl⟩ := step
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj read)
  have noAddresses : ([] : List _) = addressed := Option.some.inj resolved
  subst addressed
  obtain ⟨_, computed, rfl, rfl⟩ := ran
  have sourceStore := Memory.operationStore_addressed_nil (logical := false)
    point.sourceUnaddressed.1 point.sourceUnaddressed.2
  have targetStore := Memory.operationStore_addressed_nil (logical := false)
    point.targetUnaddressed.1 point.targetUnaddressed.2
  change source.Writes (Memory.applyOperation p false (Memory.operationStore p false)) _ result stored at write
  rw [Memory.applyOperation_id sourceStore] at write
  have tracked := write_tracked write
  have backing := point.backing dst.root tracked
  have targetCompute : (sliceLanguage slice).operation target.declarations opcode [] ty [] profile.memoryTarget []
      (Memory.operationStore q false) result [] (Memory.operationStore q false) :=
    ⟨rfl, point.metadata.declarations ▸ computed, rfl, rfl⟩
  obtain ⟨targetStored, targetWrite, related⟩ := point.afterMaterializedWrite write
  have live : q.live.contains dst.root = true := backing.live.symm.trans (write_live write)
  refine ⟨targetStored.advance, ⟨[], q, [], result, [], Memory.operationStore q false, targetStored,
    rfl, trap, rfl, targetCompute, rfl, ?_, ?_⟩, ?_⟩
  · change target.WriteParams [⟨ty, ⟨dst, .materialized⟩⟩] [result]
      (Memory.applyOperation q false (Memory.operationStore q false)) targetStored false
    rw [Memory.applyOperation_id targetStore]
    exact .cons (by rw [ite_eq_left live]) targetWrite (.nil _)
  · cases targetStored
    simp [MemoryRegisters.advance]
  · have stateEq (state : MemoryRegisters (sliceLanguage slice) profile) :
        {state.advance with effects := state.effects ++ []} = state.advance := by
      cases state
      simp [MemoryRegisters.advance]
    exact (stateEq stored).symm ▸ related.advanceSource.advanceTarget

/-- Replay a nullary operation through its actual store and physical write. -/
theorem StoredInstRenaming.materializedNullaryOperation {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin opcode ty checks} {dst : Place EarlyTy ty}
    {op : (sliceLoweringLanguage slice).operation opcode [] ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, .op ⟨dst, .materialized⟩ op .nil checks []⟩) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ rho targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        InstructionPoint source view.metaView base rho p q →
        source.InstructionStep p next false (.op ⟨dst, .materialized⟩ op .nil checks []) false →
        ∃ targetNext, view.StepOutcome q targetNext false ∧
          InstructionPoint source view.metaView base rho next targetNext := by
  obtain ⟨before, middle, _, loads, operands, dest, targetBlock, start, args, destination, atOp, _⟩ :=
    stored.operationParts
  obtain ⟨loadsEq, operandsEq, _⟩ := nullaryArguments args
  have destEq := physicalDestination destination
  subst loads operands dest
  refine ⟨before, targetBlock, start, ?_⟩
  intro p q next frame atBlock pc point step
  obtain ⟨targetNext, ran, related⟩ := replayMaterializedNullaryOp point step
  exact ⟨targetNext, (atOp.atOperation frame atBlock pc).mpr ran, related⟩

/-- A nullary operation has the same trap selection at its checked
target instruction, with the original operation and lexical sites. -/
theorem StoredInstRenaming.nullaryOperationObservation {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin opcode ty checks addresses} {dst : MemoryPlace EarlyTy ty}
    {op : (sliceLoweringLanguage slice).operation opcode [] ty}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .op dst op .nil checks addresses⟩)
    (static : SSAStaticCheck.StaticFacts source ssa) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ targetBlock start, ∀ (p q : MemoryRegisters (sliceLanguage slice) profile) sourceBlock,
      source.blockAt p = some sourceBlock →
      sourceBlock.body[p.instruction]? = some ⟨origin, .op dst op .nil checks addresses⟩ →
      q.frame = fn → q.block = targetBlock → q.instruction = start →
      p.resourceExhausted = false → q.resourceExhausted = false →
      source.terminalObservation p = view.terminalObservation q := by
  obtain ⟨_, _, _, loads, operands, dest, targetBlock, start, args, _, atOp, _⟩ := stored.operationParts
  obtain ⟨loadEq, operandsEq, _⟩ := nullaryArguments args
  subst loads operands
  refine ⟨targetBlock, start, ?_⟩
  intro p q sourceBlock sourceBlockAt sourceOp frame atBlock pc sourceRunning targetRunning
  have targetObs := atOp.observationAtOperation frame atBlock pc targetRunning
  have project : (ssa.regView (language := sliceLanguage slice)).metaView.project = source.project :=
    static.header.1
  refine Eq.trans ?_ targetObs.symm
  unfold Memory.terminalObservation
  rw [sourceRunning, sourceBlockAt]
  simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
  rw [sourceOp]
  change (do
    let kind ← source.instructionTrap p (.op dst op .nil checks addresses)
    let .trapped status kind _ ← (sliceLanguage slice).hostedResult (.trapped kind origin.operation) | none
    return Observation.trapped status kind origin.lexical (trapDiagnostic source.project kind origin.operation origin.lexical)) = _
  have sourceTrap : source.instructionTrap p (.op dst op .nil checks addresses) =
      Memory.firstTrap (.operator opcode) [] checks := rfl
  have targetTrap : (ssa.regView (language := sliceLanguage slice)).opTrap q
      (decodeRegOp (SSA.baseOf ssa fn) (.located origin
        (.op dest op .nil checks (addresses.map fun p => ⟨p.1, p.2.logical⟩)))) =
        (Memory.firstTrap (.operator opcode) [] checks).map (·, origin) := rfl
  let render (trap : Option (TrapKind × Origin)) (project : _) : Option Observation := do
    let (kind, site) ← trap
    let .trapped status kind _ ← (sliceLanguage slice).hostedResult (.trapped kind site.operation) | none
    return .trapped status kind site.lexical (trapDiagnostic project kind site.operation site.lexical)
  refine Eq.trans ?_ (Eq.trans (congrArg (render · source.project) targetTrap.symm)
    (congrArg (render _) project.symm))
  rw [sourceTrap]
  cases Memory.firstTrap (.operator opcode) [] checks <;> rfl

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
        InstructionPoint source view.metaView base before p q →
        source.InstructionStep p next false (.op ⟨dst, .materialized⟩ op args checks addresses) false →
        ∃ final targetNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
          view.StepOutcome final targetNext false ∧
          InstructionPoint source view.metaView base after next targetNext := by
  obtain ⟨before, afterReads, _, loads, operands, dest, targetBlock, atIndex, rename, destination, atOp, fresh⟩ :=
    stored.operationParts
  have destinationEq := physicalDestination destination
  subst dest
  refine ⟨before, afterReads, targetBlock, atIndex - loads.length, ?_⟩
  intro p q next frame atBlock pc point step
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
  obtain ⟨final, steps, _, run⟩ := atOp.runCopyOperands formed rename.operands frame atBlock pc point fresh
    checked.2.1 (fun arg member => copies arg.1 (typedArgs_typeIn args arg member)) reads
  obtain ⟨_, _, _, _, finalFrame, finalBlock, finalIndex, _⟩ :=
    atOp.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨preparedValues, preparedSource, evaluatedSource, agreement, prepared⟩ :=
    atOp.prepareOperands formed rename.operands point fresh run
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
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before targetBlock start,
      ∀ (p q : MemoryRegisters (sliceLanguage slice) profile) sourceBlock kind,
        source.blockAt p = some sourceBlock →
        sourceBlock.body[p.instruction]? = some ⟨origin, .op dst op args checks addresses⟩ →
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        p.resourceExhausted = false → q.resourceExhausted = false →
        InstructionPoint source view.metaView base before p q →
        source.instructionTrap p (.op dst op args checks addresses) = some kind →
        ∃ final, Steps (fun a b => view.StepOutcome a b false) q final ∧
          source.terminalObservation p = view.terminalObservation final := by
  obtain ⟨before, _, _, loads, operands, dest, targetBlock, atIndex, rename, _, atOp, fresh⟩ :=
    stored.operationParts
  refine ⟨before, targetBlock, atIndex - loads.length, ?_⟩
  intro p q sourceBlock kind sourceFound sourceOp frame atBlock pc sourceRunning targetRunning point trap
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  have trapped :
      (source.readArgs args p).bind (fun out => Memory.firstTrap (.operator opcode) out.1 checks) =
        some kind := trap
  obtain ⟨⟨values, ps⟩, sourceRead, first⟩ := Option.bind_eq_some_iff.mp trapped
  have evaluation : source.readOperands (typedArgs args) p = some (values, ps) :=
    (readArgs_eq_readOperands args p).symm.trans sourceRead
  obtain ⟨final, steps, running, run⟩ := atOp.runCopyOperands formed rename.operands frame atBlock pc
    point fresh checked.2.1 (fun arg member => copies arg.1 (typedArgs_typeIn args arg member)) evaluation
  obtain ⟨_, _, _, _, finalFrame, finalBlock, finalIndex, _⟩ := atOp.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨preparedValues, preparedSource, evaluated, agreement, prepared⟩ :=
    atOp.prepareOperands formed rename.operands point fresh run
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
