import Concrete.Memory.SSARenamingResidual

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

/-- Both source transfer forms emit a located assignment for a physical
literal destination. The assignment writes the same value to shared backing. -/
theorem StoredInstRenaming.materializedLiteralTransfer {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty} {dst : Place EarlyTy ty}
    {literal : (sliceLoweringLanguage slice).literal ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind ⟨dst, .materialized⟩ (.literal literal)⟩) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ rho targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        InstructionPoint source view.metaView base rho p q →
        source.InstructionStep p next false
          (transferInstruction bind ⟨dst, .materialized⟩ (.literal literal)) false →
        ∃ targetNext, view.StepOutcome q targetNext false ∧
          InstructionPoint source view.metaView base rho next targetNext := by
  obtain ⟨before, _, _, _, _, _, _, targetBlock, start, read, dest, _, atOp, _⟩ := stored.transferParts
  cases read
  obtain ⟨ops, _, _⟩ := dest.materializedParts
  refine ⟨before, targetBlock, start, ?_⟩
  intro p q next frame atBlock pc point ran
  obtain ⟨value, read, saved, evaluated, written, rfl⟩ := transfer_read_write ran
  have sourceLiteral := Memory.readLiteral_eq (language := sliceLanguage slice) source p literal
  have evaluated' := sourceLiteral.symm.trans evaluated
  obtain ⟨decoded, codec, equation⟩ := Option.map_eq_some_iff.mp evaluated'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj equation
  obtain ⟨targetSaved, targetWrite, related⟩ := point.afterMaterializedWrite written
  refine ⟨targetSaved.advance, (atOp _ ops).atOperation frame atBlock
    (by simpa using pc) |>.mpr ?_, related.advanceSource.advanceTarget⟩
  refine ⟨decoded, q, targetSaved, ?_, targetWrite, rfl⟩
  exact (Memory.readLiteral_eq (language := sliceLanguage slice)
    (ssa.regView (language := sliceLanguage slice)).metaView q literal).trans
    (congrArg (Option.map (fun v => (v, q))) codec)

/-- A virtual-to-virtual transfer changes the checked environment without
emitting a load, an assignment, or a target step. -/
theorem StoredInstRenaming.virtualRegisterTransfer {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty root operandRoot} {mode : ReadMode}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty)
        (mode.toMemoryRead ⟨⟨operandRoot, []⟩, .virtual⟩)⟩) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        InstructionPoint source view.metaView base before p q →
        source.InstructionStep p next false
          (transferInstruction bind (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty)
            (mode.toMemoryRead ⟨⟨operandRoot, []⟩, .virtual⟩)) false →
        next.instruction = p.instruction + 1 ∧
          InstructionPoint source view.metaView base after next q := by
  obtain ⟨before, _, after, loads, _, _, _, targetBlock, start, read, destination, _, _, _⟩ :=
    stored.transferParts
  have noLoads : loads = [] := read.loads_eq_nil (by
    intro place
    cases mode <;> constructor <;> intro impossible <;> cases impossible)
  subst loads
  refine ⟨before, after, targetBlock, start, ?_⟩
  intro p q next _ _ _ point step
  exact (point.virtualTransferWithoutLoad read destination step).2

end Concrete.Memory.SSARenaming
