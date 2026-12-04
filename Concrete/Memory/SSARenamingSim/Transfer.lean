import Concrete.Memory.SSARenamingSim.Register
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

/-- The located physical assignment can copy a renamed virtual root.
The source copy establishes the Copy class for the target read. -/
theorem StoredInstRenaming.materializedCopyTransfer {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty operandRoot} {dst : Place EarlyTy ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind ⟨dst, .materialized⟩
        (.copy ⟨⟨operandRoot, []⟩, .virtual⟩)⟩) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ rho targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        InstructionPoint source view.metaView base rho p q →
        source.InstructionStep p next false
          (transferInstruction bind ⟨dst, .materialized⟩ (.copy ⟨⟨operandRoot, []⟩, .virtual⟩)) false →
        ∃ targetNext, view.StepOutcome q targetNext false ∧
          InstructionPoint source view.metaView base rho next targetNext := by
  obtain ⟨before, _, _, loads, operand, _, _, targetBlock, start, read, destination, _, atOp, _⟩ :=
    stored.transferParts
  have noLoads : loads = [] := read.loads_eq_nil (by
    intro _
    constructor <;> intro impossible <;> cases impossible)
  subst loads
  obtain ⟨ops, _, _⟩ := destination.materializedParts
  refine ⟨before, targetBlock, start, ?_⟩
  intro p q next frame atBlock pc point step
  obtain ⟨value, readState, saved, evaluated, written, rfl⟩ := transfer_read_write step
  have agree := point.virtualOperand read rfl evaluated
  have copied := (Memory.copyRead_iff (language := sliceLanguage slice) ..).mp evaluated
  have sourceReadSame : readState = p := copied.2.2.2
  subst readState
  obtain ⟨targetRead, ran⟩ := registerRead_of_value point.targetUnaddressed.1
    point.targetOwnershipBounded agree
  have unchanged : targetRead = q := by
    cases operand with
    | literal literal =>
      have model := Memory.readLiteral_eq (language := sliceLanguage slice)
        (ssa.regView (language := sliceLanguage slice)).metaView q literal
      obtain ⟨_, _, equation⟩ := Option.map_eq_some_iff.mp (model.symm.trans ran)
      exact (Prod.mk.inj equation).2.symm
    | value reg =>
      have copiedRegister := (Memory.copyRead_iff (language := sliceLanguage slice) ..).mp
        (by simpa only [BIR.registerRead, copied.1, ite_true] using ran)
      exact copiedRegister.2.2.2
  subst targetRead
  obtain ⟨targetSaved, targetWrite, related⟩ := point.afterMaterializedWrite written
  exact ⟨targetSaved.advance, ((atOp _ ops).atOperation frame atBlock pc).mpr
    ⟨value, q, targetSaved, ran, targetWrite, rfl⟩, related.advanceSource.advanceTarget⟩

/-- A load into a virtual binding executes the assigned temporary
definition and advances the source to its actual stored state. -/
theorem StoredInstRenaming.virtualTransferMaterializedLoad {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty root} {mode : ReadMode} {src : Place EarlyTy ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty)
        (mode.toMemoryRead ⟨src, .materialized⟩)⟩)
    (formed : ssa.WF (language := sliceLanguage slice)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa before p q →
        source.InstructionStep p next false
          (transferInstruction bind (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty)
            (mode.toMemoryRead ⟨src, .materialized⟩)) false →
        ∃ targetNext, view.StepOutcome q targetNext false ∧
          InstructionPoint source view.metaView base after next targetNext := by
  obtain ⟨before, _, after, loads, operand, ops, _, targetBlock, start, read, destination, atLoad, _, fresh⟩ :=
    stored.transferParts
  obtain ⟨reg, loadsEq, operandEq, middleEq⟩ := read.materializedLoad
  obtain ⟨opsEq, _, afterEq⟩ := destination.virtualParts
  subst loads operand ops
  rw [middleEq] at afterEq
  subst after
  refine ⟨before, updateRho before root (some ⟨ty, .value reg⟩), targetBlock, start, ?_⟩
  intro p q next frame atBlock pc stacked step
  have sameFrame := stacked.active.frame.trans frame
  have point := stacked.active
  have coverage := stacked.coverage
  rw [sameFrame] at point coverage
  obtain ⟨value, ps, _, evaluated, _, _⟩ := transfer_read_write step
  let load := atLoad _ rfl
  obtain ⟨targetNext, ran, _⟩ := load.checkedLoadStep formed frame atBlock pc point coverage fresh (.head _) evaluated
  have freshLoad : ReferenceSSA.Register.Env.AvoidsDefs before
      [.synthetic (.instOperand fn block idx 0) (.load mode reg src)] := fresh
  have simulation := point.virtualTransferWithLoad (mode := mode) load freshLoad frame
    ((load.atOperation frame atBlock pc).mp ran) step
  exact ⟨targetNext, ran, simulation.2.2⟩

/-- A physical-to-physical transfer runs the checked load before
the assignment and preserves the point at both actual stores. -/
theorem StoredInstRenaming.materializedTransferWithLoad {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty} {mode : ReadMode} {src dst : Place EarlyTy ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind ⟨dst, .materialized⟩ (mode.toMemoryRead ⟨src, .materialized⟩)⟩)
    (formed : ssa.WF (language := sliceLanguage slice)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ rho targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa rho p q →
        source.InstructionStep p next false
          (transferInstruction bind ⟨dst, .materialized⟩ (mode.toMemoryRead ⟨src, .materialized⟩)) false →
        ∃ afterLoad targetNext, view.StepOutcome q afterLoad false ∧
          view.StepOutcome afterLoad targetNext false ∧
          InstructionPoint source view.metaView base rho next targetNext := by
  obtain ⟨before, _, _, loads, operand, _, _, targetBlock, start, read, dest, atLoad, atAssign, fresh⟩ :=
    stored.transferParts
  obtain ⟨reg, loadsEq, operandEq, _⟩ := read.materializedLoad
  subst loads operand
  obtain ⟨assignEq, _, _⟩ := dest.materializedParts
  refine ⟨before, targetBlock, start, ?_⟩
  intro p q next frame atBlock pc stacked step
  have sameFrame := stacked.active.frame.trans frame
  have point := stacked.active
  have coverage := stacked.coverage
  rw [sameFrame] at point coverage
  obtain ⟨value, ps, saved, evaluated, sourceWrite, rfl⟩ := transfer_read_write step
  let load := atLoad _ rfl
  obtain ⟨loaded, ran, loadedFrame, loadedBlock, loadedPC, _⟩ :=
    load.checkedLoadStep formed frame atBlock pc point coverage fresh (.head _) evaluated
  have tick := (load.atOperation frame atBlock pc).mp ran
  have tracked := read_tracked (mode := mode) evaluated
  have regClass := load.registerClass (reg := reg) (by simp [opDefs])
  have atFrame : (ssa.regView (language := sliceLanguage slice)).metaView.classAt q.frame
      (BIR.register (language := sliceLanguage slice) (SSA.baseOf ssa fn) reg).logical.root = some .virtual :=
    frame.symm ▸ regClass
  have related := point.afterSyntheticLoad (mode := mode) tracked atFrame tick evaluated
    (fun root ty active slot => fresh root ty active slot _
      (.head _) ⟨_, reg⟩ (by simp [opDefs]))
  obtain ⟨_, loadedValue, readFromSource, sourceRead, registerValue, _⟩ :=
    syntheticLoad_simulates (mode := mode) point.metadata (point.frame ▸ tracked)
      (point.backing _ tracked).symm atFrame tick
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluated.symm.trans sourceRead))
  obtain ⟨loadedRead, registerRead⟩ := registerRead_of_value (operand := .value reg)
    related.targetUnaddressed.1 related.targetOwnershipBounded registerValue
  have afterRead : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf ssa fn) before ps loadedRead := by
    refine ⟨related.toInstructionBacking.afterTargetOperand registerRead, ?_⟩
    intro root localTy argument binding
    rw [related.virtual root localTy argument binding]
    cases argument with
    | literal => rfl
    | value other =>
      have distinct := fresh root localTy other binding _ (.head _) ⟨ty, reg⟩ (by simp [opDefs])
      exact (virtualLoad_afterRead (ty := localTy) (fun place isMove => by
        change (if (sliceLanguage slice).operands.isCopy ty then
          .copy (BIR.register (language := sliceLanguage slice) (SSA.baseOf ssa fn) reg) else
          .move (BIR.register (language := sliceLanguage slice) (SSA.baseOf ssa fn) reg)) =
          MemoryRead.move place at isMove
        split at isMove
        · cases isMove
        · cases isMove
          intro same
          have ids := congrArg PlaceId.id same
          exact distinct (Nat.add_left_cancel ids).symm) registerRead).symm
  obtain ⟨targetStored, targetWrite, result⟩ := afterRead.afterMaterializedWrite sourceWrite
  exact ⟨loaded, targetStored.advance, ran,
    ((atAssign _ assignEq).atOperation loadedFrame loadedBlock loadedPC).mpr
      ⟨value, loadedRead, targetStored, registerRead, targetWrite, rfl⟩,
    result.advanceSource.advanceTarget⟩

end Concrete.Memory.SSARenaming
