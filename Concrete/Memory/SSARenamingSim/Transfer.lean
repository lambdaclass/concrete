import Concrete.Memory.SSARenamingSim.Operands

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)

private theorem transferLoadInterval {slice : Slice}
    (prelude loads ops tail : List (SSAOp (sliceLoweringLanguage slice))) :
    ResidualLoadInterval (prelude ++ (loads ++ ops) ++ tail) loads (prelude.length + loads.length) := by
  rw [List.append_assoc prelude, List.append_assoc loads, ← List.append_assoc prelude]
  exact residualLoadInterval_split prelude loads (ops ++ tail)

private theorem StoredInstRenaming.transferInterval {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty} {dst : MemoryPlace EarlyTy ty} {read}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind dst read⟩) :
    ∃ before afterRead after loads operand ops origins targetBlock start,
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0)
        before read loads operand afterRead ∧
      TransferDestRenames (language := sliceLanguage slice) afterRead origin dst operand ops origins after ∧
      StoredLoadInterval ssa fn targetBlock (start + loads.length) loads ∧
      (∀ op, ops = [op] → StoredLoadPrefix ssa fn targetBlock (start + loads.length) loads op) ∧
      ReferenceSSA.Register.Env.AvoidsDefs before (loads ++ ops) := by
  obtain ⟨locals, graph, image, prelude, _, tail, origins, before, after, lookup, found, body, rename, fresh⟩ := stored
  cases bind <;> cases rename
  all_goals
    rename_i middle loads ops operand readRename destRename
    refine ⟨before, middle, after, loads, operand, ops, origins, image.id, prelude.length,
      readRename, destRename, ?_, ?_, fresh⟩
    · exact ⟨locals, graph, image, lookup, found,
        body.symm ▸ transferLoadInterval (slice := slice) prelude loads ops tail⟩
    · intro op singleton
      subst ops
      exact StoredLoadPrefix.ofBody lookup found body

private theorem TransferDestRenames.shape
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {before after : Rho language.operands.Ty lang.literal}
    {origin ty} {dst : MemoryPlace _ ty} {operand ops origins}
    (rename : TransferDestRenames (language := language) before origin dst operand ops origins after) :
    (∃ place, dst = ⟨place, .materialized⟩ ∧ ops = [.located origin (.assign place operand)] ∧ after = before) ∨
    (∃ root, dst = ⟨⟨root, []⟩, .virtual⟩ ∧ after = updateRho before root (some ⟨ty, operand⟩)) := by
  cases rename with
  | materialized => exact .inl ⟨_, rfl, rfl, rfl⟩
  | virtual => exact .inr ⟨_, rfl, rfl⟩

/-- A checked bind or assignment reads its operand once on each side.
Virtual destinations bind the prepared SSA name. Materialized destinations
consume the prepared operand and perform the checked store. -/
theorem StoredInstRenaming.transfer {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty} {dst : MemoryPlace EarlyTy ty}
    {src : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind dst src⟩)
    (formed : ssa.WF (language := sliceLanguage slice))
    (checked : SSARenamingCheck.ReadChecked source fn src) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa before p q →
        source.InstructionStep p next false (transferInstruction bind dst src) false →
        ∃ targetNext, Steps (fun a b => view.StepOutcome a b false) q targetNext ∧
          InstructionPoint source view.metaView base after next targetNext := by
  obtain ⟨before, middle, after, loads, operand, ops, _, targetBlock, start, rename, dest, interval,
    atAssign, fresh⟩ := stored.transferInterval
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  refine ⟨before, after, targetBlock, start, ?_⟩
  intro p q next frame atBlock pc stacked step
  have point := stacked.active
  have coverage := stacked.coverage
  rw [stacked.active.frame.trans frame] at point coverage
  obtain ⟨value, ps, saved, evaluated, written, rfl⟩ := transfer_read_write step
  let renamed : OperandsRename (language := sliceLanguage slice) (.instOperand fn block idx) 0 before
      [⟨ty, src⟩] loads [⟨ty, operand⟩] middle :=
    (List.append_nil loads) ▸ OperandsRename.cons rename .nil
  have reads : source.readOperands [⟨ty, src⟩] p = some ([value], ps) := by
    change (source.readValue p src >>= _) = _
    rw [evaluated]
    rfl
  have startPC : q.instruction = start + loads.length - loads.length := by omega
  obtain ⟨final, steps, _, run, _⟩ := interval.runOperands formed renamed frame atBlock
    startPC point fresh
    (by intro arg member; cases List.mem_singleton.mp member; exact checked) coverage reads
  obtain ⟨_, _, _, _, finalFrame, finalBlock, finalPC, _⟩ :=
    interval.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨values, read, checkedRead, agreement, prepared⟩ :=
    interval.prepareOperands formed renamed point fresh run
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (reads.symm.trans checkedRead))
  change (operandValue view.metaView base final operand >>= fun v => some [v]) = some [value] at agreement
  obtain ⟨loaded, available, claim⟩ := Option.bind_eq_some_iff.mp agreement
  cases List.cons.inj (Option.some.inj claim) |>.1
  rcases dest.shape with ⟨place, dstEq, opsEq, afterEq⟩ | ⟨root, dstEq, afterEq⟩
  · subst dst ops after
    obtain ⟨targetRead, ran, afterRead⟩ := prepared.consumeOperand available
      (fun bound => rename.moveApart (checkedRead_virtualCopy stacked.handoff checked) (fun {name otherTy other} slot {temp mode place} eq =>
        (fresh name otherTy other slot _ (List.mem_append_left _
          (show .synthetic (.instOperand fn block idx 0) (.load mode temp place) ∈ loads from
            eq.symm ▸ .head _)) ⟨ty, temp⟩ (by simp [opDefs])).symm) bound)
    obtain ⟨targetSaved, targetWrite, related⟩ := afterRead.afterMaterializedWrite written
    have tick : view.StepOutcome final targetSaved.advance false :=
      ((atAssign _ rfl).atOperation finalFrame finalBlock finalPC).mpr
      ⟨value, targetRead, targetSaved, ran, targetWrite, rfl⟩
    exact ⟨targetSaved.advance, steps.append (.cons tick (.nil _)), related.advanceSource.advanceTarget⟩
  · subst dst after
    have savedPoint : InstructionPoint source view.metaView base _ saved final :=
      ⟨prepared.toInstructionBacking.afterVirtualWrite written, prepared.virtual.afterTransfer available written⟩
    exact ⟨final, steps, savedPoint.advanceSource⟩

end Concrete.Memory.SSARenaming
