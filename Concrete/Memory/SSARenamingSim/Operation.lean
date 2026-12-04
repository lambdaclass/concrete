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

end Concrete.Memory.SSARenaming
