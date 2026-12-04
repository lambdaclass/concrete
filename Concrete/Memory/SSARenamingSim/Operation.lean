import Concrete.Memory.SSARenamingResidual

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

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

end Concrete.Memory.SSARenaming
