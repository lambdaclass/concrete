import Concrete.Memory.SSARenamingSim.Operands

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)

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

private theorem ReadRenames.transferLoadShape
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {site} {before middle : Rho language.operands.Ty lang.literal}
    {ty : language.operands.Ty} {src : MemoryRead _ lang.literal ty} {loads operand}
    (read : ReadRenames (language := language) site before src loads operand middle) :
    loads = [] ∨ ∃ (mode : ReadMode) (place : Place _ ty) (reg : SSAValue _ ty),
      src = mode.toMemoryRead ⟨place, .materialized⟩ ∧
      loads = [.synthetic site (.load mode reg place)] ∧
      operand = .value reg ∧ middle = before := by
  cases read with
  | literal | virtualCopy _ | virtualMove _ => exact .inl rfl
  | materializedCopy => exact .inr ⟨.copy, _, _, rfl, rfl, rfl, rfl⟩
  | materializedMove => exact .inr ⟨.move, _, _, rfl, rfl, rfl, rfl⟩

/-- A virtual transfer either reuses a register name or executes its
checked materialized load before binding that name. -/
theorem StoredInstRenaming.virtualTransfer {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty root} {src : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind ⟨⟨root, []⟩, .virtual⟩ src⟩)
    (formed : ssa.WF (language := sliceLanguage slice)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa before p q →
        source.InstructionStep p next false (transferInstruction bind ⟨⟨root, []⟩, .virtual⟩ src) false →
        ∃ targetNext, Steps (fun a b => view.StepOutcome a b false) q targetNext ∧
          InstructionPoint source view.metaView base after next targetNext := by
  obtain ⟨before, middle, after, loads, operand, ops, origins, targetBlock, start, read, destination, atLoad, _, fresh⟩ :=
    stored.transferParts
  refine ⟨before, after, targetBlock, start, ?_⟩
  intro p q next frame atBlock pc stacked step
  have sameFrame := stacked.active.frame.trans frame
  have point := stacked.active
  have coverage := stacked.coverage
  rw [sameFrame] at point coverage
  have reuse (nil : loads = []) : ∃ targetNext,
      Steps (fun a b => (ssa.regView (language := sliceLanguage slice)).StepOutcome a b false) q targetNext ∧
      InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
        (SSA.baseOf ssa fn) after next targetNext :=
    ⟨q, .nil q, (point.virtualTransferWithoutLoad (nil ▸ read) destination step).2.2⟩
  have replay {mode : ReadMode} {place : Place EarlyTy ty} {reg : SSAValue EarlyTy ty}
      (srcEq : src = mode.toMemoryRead ⟨place, .materialized⟩)
      (loadsEq : loads = [.synthetic (.instOperand fn block idx 0) (.load mode reg place)])
      (operandEq : operand = .value reg)
      (envEq : after = updateRho before root (some ⟨ty, .value reg⟩))
      (opsEq : ops = []) : ∃ targetNext,
      Steps (fun a b => (ssa.regView (language := sliceLanguage slice)).StepOutcome a b false) q targetNext ∧
      InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
        (SSA.baseOf ssa fn) after next targetNext := by
    subst src loads operand after ops
    obtain ⟨_, _, _, evaluated, _, _⟩ := transfer_read_write step
    let load := atLoad _ rfl
    obtain ⟨targetNext, ran, _⟩ := load.checkedLoadStep formed frame atBlock pc point coverage fresh (.head _) evaluated
    exact ⟨targetNext, .cons ran (.nil _), (point.virtualTransferWithLoad (mode := mode) load fresh frame
      ((load.atOperation frame atBlock pc).mp ran) step).2.2⟩
  rcases read.transferLoadShape with nil | ⟨mode, place, reg, srcEq, loadsEq, operandEq, middleEq⟩
  · exact reuse nil
  · obtain ⟨opsEq, _, envEq⟩ := destination.virtualParts
    rw [operandEq, middleEq] at envEq
    exact replay srcEq loadsEq operandEq envEq opsEq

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
