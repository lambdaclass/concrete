import Concrete.Memory.SSARenamingSim.Register
import Concrete.Contracts

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)

private theorem materializedLoadFresh {slice : Slice}
    {rho : ReferenceSSA.Register.Env slice}
    {site ty place mode tail}
    {reg : SSAValue EarlyTy ty}
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs rho (.synthetic site (.load mode reg place) :: tail)) :
    ∀ root ty' (other : SSAValue EarlyTy ty'), rho root = some ⟨ty', .value other⟩ → other.id ≠ reg.id :=
  fun root ty' other binding => fresh root ty' other binding _ (.head _) ⟨_, reg⟩ (by simp [opDefs])

private theorem moveRead_cannot_copy {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {memory : Memory lang profile} {p next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : MemoryPlace _ ty} {value}
    (copy : language.operands.isCopy ty = true)
    (read : memory.readValue p (.move place) = some (value, next)) : False := by
  have permitted := ((Memory.moveRead_iff memory p place).mp (by rw [read]; rfl)).1
  simp [Memory.ownerView, Own.move, Own.slot, copy] at permitted

private theorem prependCopyLoads {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx fullLoads op} (stored : StoredLoadPrefix ssa fn block idx fullLoads op)
    (formed : ssa.WF (language := sliceLanguage slice))
    {site position before after reads loads operands}
    (rename : OperandsRename (language := sliceLanguage slice) site position before reads loads operands after)
    {p q : MemoryRegisters (sliceLanguage slice) profile} {values ps done}
    (interval : fullLoads = done ++ loads)
    (frame : q.frame = fn) (atBlock : q.block = block)
    (pc : q.instruction = idx - fullLoads.length + done.length)
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs before (List.append loads [op]))
    (checked : ∀ arg ∈ reads, SSARenamingCheck.ReadChecked source fn arg.2)
    (copies : ∀ read ∈ reads, (sliceLanguage slice).operands.isCopy read.1 = true)
    (evaluated : source.readOperands reads p = some (values, ps)) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ final, Steps (fun a b => view.StepOutcome a b false) q final ∧
      final.resourceExhausted = q.resourceExhausted ∧
      OperandLoadRun source ssa fn block fullLoads idx done.length
        (indexedOperandReads done.length reads) p q final := by
  dsimp only
  induction rename generalizing p q values ps done with
  | nil =>
    have length : done.length = fullLoads.length := congrArg List.length
      ((interval.trans (List.append_nil done)).symm)
    obtain ⟨_, _, _, _, _, ⟨inside, _⟩, _⟩ := stored.stored
    rw [length] at pc ⊢
    exact ⟨q, .nil q, rfl, .nil frame atBlock (pc.trans (Nat.sub_add_cancel inside))⟩
  | @cons n before middle after loads tail reads operands ty read operand first rest ih =>
    obtain ⟨⟨value, sourceRead⟩, evaluatedFirst, pending⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨tailValues, finalRead⟩, evaluatedRest, equation⟩ := Option.bind_eq_some_iff.mp pending
    have checkedRest : ∀ arg ∈ reads, SSARenamingCheck.ReadChecked source fn arg.2 :=
      fun arg member => checked arg (.tail _ member)
    have copyTail : ∀ arg ∈ reads, (sliceLanguage slice).operands.isCopy arg.1 = true :=
      fun arg member => copies arg (.tail _ member)
    have skip (noLoads : loads = []) :
        ∃ final, Steps (fun a b => (ssa.regView (language := sliceLanguage slice)).StepOutcome a b false) q final ∧
          final.resourceExhausted = q.resourceExhausted ∧
          OperandLoadRun source ssa fn block fullLoads idx done.length
            (indexedOperandReads done.length (⟨ty, read⟩ :: reads)) p q final := by
      have logical : ReadRenames (language := sliceLanguage slice) (site n) before read [] operand middle :=
        noLoads ▸ first
      have intervalTail : fullLoads = done ++ tail :=
        interval.trans (congrArg (done ++ ·) ((congrArg (· ++ tail) noLoads).trans (List.nil_append tail)))
      have freshTail : ReferenceSSA.Register.Env.AvoidsDefs middle (List.append tail [op]) := by
        intro root ty reg binding operation member defined inDefs
        exact fresh root ty reg (logical.lookupBefore binding) operation
          (by simpa [noLoads] using member) defined inDefs
      obtain ⟨final, steps, running, ran⟩ := ih intervalTail frame atBlock pc
        (point.afterVirtualRead logical evaluatedFirst) freshTail checkedRest copyTail evaluatedRest
      have tag : operandReadIndex done.length ⟨ty, read⟩ = none := logical.loadIndex.1
      exact ⟨final, steps, running, by
        change OperandLoadRun source ssa fn block fullLoads idx done.length
          ((⟨ty, read⟩, operandReadIndex done.length ⟨ty, read⟩) ::
            indexedOperandReads (if (operandReadIndex done.length ⟨ty, read⟩).isSome then
              done.length + 1 else done.length) reads) p q final
        rw [tag]
        exact .skip logical evaluatedFirst ran⟩
    cases first with
    | literal | virtualCopy _ | virtualMove _ => exact skip rfl
    | materializedMove =>
      exact (moveRead_cannot_copy (copies _ (.head _)) evaluatedFirst).elim
    | @materializedCopy place reg =>
      let load : SSAOp (sliceLoweringLanguage slice) := RegOp.synthetic (site n) (SyntheticInst.load .copy reg place)
      have singleton : fullLoads[done.length]? = some load :=
        (congrArg (fun (body : List (SSAOp (sliceLoweringLanguage slice))) => body[done.length]?) interval).trans
          ((List.getElem?_append_right (l₁ := done) (l₂ := load :: tail) (Nat.le_refl _)).trans
            (by rw [Nat.sub_self]; rfl))
      let checkedLoad := stored.atLoad singleton
      obtain ⟨loaded, step, loadedFrame, loadedBlock, loadedPC, loadRunning⟩ :=
        checkedLoad.copyLoadStep formed frame atBlock pc point evaluatedFirst
      have tick := (checkedLoad.atOperation frame atBlock pc).mp step
      have registerClass := checkedLoad.registerClass (reg := reg) (show ⟨ty, reg⟩ ∈ opDefs load from .head _)
      have placeChecked : SSARenamingCheck.PlaceChecked source fn ⟨place, .materialized⟩ :=
        checked ⟨ty, .copy ⟨place, .materialized⟩⟩ (.head _)
      obtain ⟨rootTy, declared, classified, _⟩ := placeChecked
      have tracked : ∃ rootTy, source.rootType (language := sliceLanguage slice) p.frame place.root = some rootTy ∧
          source.classAt (language := sliceLanguage slice) p.frame place.root = some .materialized := by
        rw [point.frame, frame]
        exact ⟨rootTy, declared, classified⟩
      have afterLoad := point.afterSyntheticLoad (mode := .copy) tracked
        (frame.symm ▸ registerClass) tick evaluatedFirst (materializedLoadFresh fresh)
      have targetInterval : fullLoads = List.append (List.append done [load]) tail :=
        interval.trans (List.append_assoc done [load] tail).symm
      have freshTail : ReferenceSSA.Register.Env.AvoidsDefs before (List.append tail [op]) := by
        intro root ty current binding operation member defined inDefs
        exact fresh root ty current binding operation (.tail _ member) defined inDefs
      have lengthEq : (List.append done [load]).length = done.length + 1 := List.length_append
      have atPC : loaded.instruction = idx - fullLoads.length + (List.append done [load]).length :=
        loadedPC.trans ((Nat.add_assoc _ _ _).trans (congrArg (idx - fullLoads.length + ·) lengthEq.symm))
      obtain ⟨final, steps, running, ran⟩ := ih (done := List.append done [load]) targetInterval loadedFrame loadedBlock atPC afterLoad
        freshTail checkedRest copyTail evaluatedRest
      have tailRun : OperandLoadRun source ssa fn block fullLoads idx (done.length + 1)
          (indexedOperandReads (done.length + 1) reads) sourceRead loaded final := by
        exact lengthEq ▸ ran
      refine ⟨final, .cons step steps, running.trans loadRunning, ?_⟩
      change OperandLoadRun source ssa fn block fullLoads idx done.length
        ((⟨ty, .copy ⟨place, .materialized⟩⟩, some done.length) ::
          indexedOperandReads (done.length + 1) reads) p q final
      refine .cons frame atBlock pc singleton tracked step ?_
      intro v read alternate
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluatedFirst.symm.trans alternate))
      exact tailRun

/-- Materialized Copy operands produce their checked sequence of synthetic
loads. Virtual and literal reads advance only the source operand state. -/
theorem StoredLoadPrefix.runCopyOperands {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx loads op} (stored : StoredLoadPrefix ssa fn block idx loads op)
    (formed : ssa.WF (language := sliceLanguage slice))
    {site position before after reads operands}
    (rename : OperandsRename (language := sliceLanguage slice) site position before reads loads operands after)
    {p q : MemoryRegisters (sliceLanguage slice) profile} {values ps}
    (frame : q.frame = fn) (atBlock : q.block = block) (pc : q.instruction = idx - loads.length)
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs before (List.append loads [op]))
    (checked : ∀ arg ∈ reads, SSARenamingCheck.ReadChecked source fn arg.2)
    (copies : ∀ read ∈ reads, (sliceLanguage slice).operands.isCopy read.1 = true)
    (evaluated : source.readOperands reads p = some (values, ps)) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ final, Steps (fun a b => view.StepOutcome a b false) q final ∧
      final.resourceExhausted = q.resourceExhausted ∧
      OperandLoadRun source ssa fn block loads idx 0 (indexedOperandReads 0 reads) p q final :=
  prependCopyLoads stored formed rename (done := []) rfl frame atBlock
    (by simpa only [List.length_nil, Nat.add_zero] using pc) point fresh checked copies evaluated

/-- Copying operands that agree with a value list leaves the register
state untouched, including in the presence of the earlier load prefix. -/
theorem readCopyOperands_of_values {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {target : Memory lang profile} {base q} {values}
    {operands : List (Sigma (SSARead language.operands.Ty lang.literal))}
    (plain : q.addressIds = []) (bounded : Own.OwnIdsBounded q.ownership)
    (copies : ∀ operand ∈ operands, language.operands.isCopy operand.1 = true)
    (agreement : operands.mapM (fun arg => operandValue target base q arg.2) = some values) :
    target.readOperands (operands.map (BIR.operand base)) q = some (values, q) := by
  induction operands generalizing values with
  | nil =>
    cases Option.some.inj agreement
    rfl
  | cons operand operands ih =>
    obtain ⟨ty, operand⟩ := operand
    rw [List.mapM_cons] at agreement
    obtain ⟨value, ready, finish⟩ := Option.bind_eq_some_iff.mp agreement
    obtain ⟨rest, agreeRest, equation⟩ := Option.bind_eq_some_iff.mp finish
    cases Option.some.inj equation
    obtain ⟨next, read⟩ := registerRead_of_value plain bounded ready
    have copy := copies ⟨ty, operand⟩ (.head _)
    have same : next = q := by
      cases operand with
      | literal literal =>
        have model := Memory.readLiteral_eq target q literal
        obtain ⟨_, _, equality⟩ := Option.map_eq_some_iff.mp (model.symm.trans read)
        exact (Prod.mk.inj equality).2.symm
      | value reg =>
        have copied := (Memory.copyRead_iff ..).mp
          (by simpa only [BIR.registerRead, copy, ite_true] using read)
        exact copied.2.2.2
    subst next
    have tail := ih (fun arg member => copies arg (.tail _ member)) agreeRest
    simp [Memory.readOperands, BIR.operand, read, tail, bind, Option.bind]

end Concrete.Memory.SSARenaming
