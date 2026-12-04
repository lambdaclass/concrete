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
    (checked : SSARenamingCheck.InstructionChecked source fn (transferInstruction bind dst src)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa before p q →
        source.InstructionStep p next false (transferInstruction bind dst src) false →
        ∃ targetNext, Steps (fun a b => view.StepOutcome a b false) q targetNext ∧
          InstructionPoint source view.metaView base after next targetNext ∧
          LinearRegisterCoverage (language := sliceLanguage slice) view.metaView base targetNext := by
  have checkedPlaces : SSARenamingCheck.PlaceChecked source fn dst ∧
      SSARenamingCheck.ReadChecked source fn src := by
    cases bind <;> exact checked
  obtain ⟨before, middle, after, loads, operand, ops, _, targetBlock, start, rename, dest, interval,
    atAssign, fresh⟩ := stored.transferInterval
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  refine ⟨before, after, targetBlock, start, ?_⟩
  intro p q next frame atBlock pc stacked step
  have point := stacked.active
  have coverage := stacked.coverage
  have callerFrame := stacked.active.frame.trans frame
  rw [callerFrame] at point coverage
  obtain ⟨value, ps, saved, evaluated, written, rfl⟩ := transfer_read_write step
  let renamed : OperandsRename (language := sliceLanguage slice) (.instOperand fn block idx) 0 before
      [⟨ty, src⟩] loads [⟨ty, operand⟩] middle :=
    (List.append_nil loads) ▸ OperandsRename.cons rename .nil
  have reads : source.readOperands [⟨ty, src⟩] p = some ([value], ps) := by
    change (source.readValue p src >>= _) = _
    rw [evaluated]
    rfl
  have startPC : q.instruction = start + loads.length - loads.length := by omega
  obtain ⟨final, steps, _, run, initializes⟩ := interval.runOperands formed renamed frame atBlock
    startPC point fresh
    (by intro arg member; cases List.mem_singleton.mp member; exact checkedPlaces.2) coverage reads
  obtain ⟨_, _, _, _, finalFrame, finalBlock, finalPC, finalBacking, _⟩ :=
    interval.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨_, _, targetRead, sourceRead, replay, consumed⟩ :=
    interval.consumeOperands formed renamed point stacked.handoff (callerFrame ▸ stacked.declared) fresh run
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (reads.symm.trans sourceRead))
  have afterReadCoverage := interval.coverageAfterOperands formed renamed frame finalFrame
    finalBacking.targetUnique coverage initializes replay
  change (view.metaView.readValue final (BIR.registerRead base operand) >>= fun (v, state) =>
    some ([v], state)) = some ([value], targetRead) at replay
  obtain ⟨⟨loaded, state⟩, ran, outcome⟩ := Option.bind_eq_some_iff.mp replay
  simp only [Option.some.injEq, Prod.mk.injEq, List.cons.injEq, and_true] at outcome
  obtain ⟨loadedEq, stateEq⟩ := outcome
  subst loaded state
  rcases dest.shape with ⟨place, dstEq, opsEq, afterEq⟩ | ⟨root, dstEq, afterEq⟩
  · subst dst ops after
    obtain ⟨targetSaved, targetWrite, related⟩ := consumed.afterMaterializedWrite written
    have inserted := atAssign _ rfl
    have tick : view.StepOutcome final targetSaved.advance false :=
      (inserted.atOperation finalFrame finalBlock finalPC).mpr
      ⟨value, targetRead, targetSaved, ran, targetWrite, rfl⟩
    have live := write_live targetWrite
    have params : view.metaView.WriteParams [⟨ty, ⟨place, .materialized⟩⟩] [value]
        targetRead targetSaved false := .cons (by rw [ite_eq_left live]) targetWrite (.nil _)
    obtain ⟨locals, graph, _, lookup, _, _, _⟩ := inserted.stored
    have readFrame := (Memory.readValue_frame ran).frame.trans finalFrame
    have below := materialized_lt_graphBase lookup (readFrame ▸ (write_tracked targetWrite).choose_spec.2)
    have vacant := afterReadCoverage.afterWrites params (by
      intro row member
      cases List.mem_singleton.mp member
      exact .inl ((SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup).symm ▸ below))
    exact ⟨targetSaved.advance, steps.append (.cons tick (.nil _)),
      related.advanceSource.advanceTarget, vacant⟩
  · subst dst after
    have copy : (sliceLanguage slice).operands.isCopy ty = true := by
      obtain ⟨_, declared, cls, typed, _⟩ := checkedPlaces.1
      have copied := Concrete.Memory.virtualRootType_copy stacked.handoff cls declared
      exact typed rfl ▸ copied
    have unchanged : targetRead = final := by
      cases operand with
      | literal literal =>
        change view.metaView.readValue final (.literal literal) = some (value, targetRead) at ran
        have eval := (Memory.readLiteral_eq (language := sliceLanguage slice)
          (lang := sliceLoweringLanguage slice) view.metaView final literal).symm.trans ran
        obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp eval
        exact (Prod.mk.inj eq).2.symm
      | value reg =>
        simp only [BIR.registerRead, copy, ↓reduceIte] at ran
        exact (Memory.copyRead_iff ..).mp ran |>.2.2.2
    have available := operandValue_read ran
    subst targetRead
    have savedPoint : InstructionPoint source view.metaView base _ saved final :=
      ⟨consumed.toInstructionBacking.afterVirtualWrite written, consumed.virtual.afterTransfer available written⟩
    exact ⟨final, steps, savedPoint.advanceSource, afterReadCoverage⟩

end Concrete.Memory.SSARenaming
