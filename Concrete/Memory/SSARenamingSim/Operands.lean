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

private def LoadAvailability {slice : Slice} {profile : Profile}
    (target : ReferenceSSA.EarlyMem slice profile) (base : Nat)
    (q : MemoryRegisters (sliceLanguage slice) profile)
    (loads : List (SSAOp (sliceLoweringLanguage slice))) : Prop :=
  ∀ {ty site mode place} (reg : SSAValue EarlyTy ty),
    .synthetic site (.load mode reg place) ∈ loads →
    let root := (BIR.register (language := sliceLanguage slice) base reg).logical.root
    target.rootType q.frame root = some ty → q.initialized.contains root = true →
      (sliceLanguage slice).operands.isCopy ty = true

private theorem prependLoads {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx fullLoads} (stored : StoredLoadInterval ssa fn block idx fullLoads)
    {tailOps : List (SSAOp (sliceLoweringLanguage slice))}
    (formed : ssa.WF (language := sliceLanguage slice))
    {site position before after reads loads operands}
    (rename : OperandsRename (language := sliceLanguage slice) site position before reads loads operands after)
    {p q : MemoryRegisters (sliceLanguage slice) profile} {values ps done}
    (interval : fullLoads = done ++ loads)
    (frame : q.frame = fn) (atBlock : q.block = block)
    (pc : q.instruction = idx - fullLoads.length + done.length)
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs before (List.append loads tailOps))
    (checked : ∀ arg ∈ reads, SSARenamingCheck.ReadChecked source fn arg.2)
    (available : LoadAvailability (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf ssa fn) q loads)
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
    obtain ⟨_, _, _, _, _, ⟨inside, _⟩⟩ := stored
    rw [length] at pc ⊢
    exact ⟨q, .nil q, rfl, .nil frame atBlock (pc.trans (Nat.sub_add_cancel inside))⟩
  | @cons n before middle after loads tail reads operands ty read operand first rest ih =>
    obtain ⟨⟨value, sourceRead⟩, evaluatedFirst, pending⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨tailValues, finalRead⟩, evaluatedRest, equation⟩ := Option.bind_eq_some_iff.mp pending
    have checkedRest : ∀ arg ∈ reads, SSARenamingCheck.ReadChecked source fn arg.2 :=
      fun arg member => checked arg (.tail _ member)
    have skip (noLoads : loads = []) :
        ∃ final, Steps (fun a b => (ssa.regView (language := sliceLanguage slice)).StepOutcome a b false) q final ∧
          final.resourceExhausted = q.resourceExhausted ∧
          OperandLoadRun source ssa fn block fullLoads idx done.length
            (indexedOperandReads done.length (⟨ty, read⟩ :: reads)) p q final := by
      have logical : ReadRenames (language := sliceLanguage slice) (site n) before read [] operand middle :=
        noLoads ▸ first
      have intervalTail : fullLoads = done ++ tail :=
        interval.trans (congrArg (done ++ ·) ((congrArg (· ++ tail) noLoads).trans (List.nil_append tail)))
      have freshTail : ReferenceSSA.Register.Env.AvoidsDefs middle (List.append tail tailOps) := by
        intro root ty reg binding operation member defined inDefs
        exact fresh root ty reg (logical.lookupBefore binding) operation
          (by simpa [noLoads] using member) defined inDefs
      obtain ⟨final, steps, running, ran⟩ := ih intervalTail frame atBlock pc
        (point.afterVirtualRead logical evaluatedFirst) freshTail checkedRest
          (fun reg member => available reg (by simpa [noLoads] using member)) evaluatedRest
      have tag : operandReadIndex done.length ⟨ty, read⟩ = none := logical.loadIndex.1
      exact ⟨final, steps, running, by
        change OperandLoadRun source ssa fn block fullLoads idx done.length
          ((⟨ty, read⟩, operandReadIndex done.length ⟨ty, read⟩) ::
            indexedOperandReads (if (operandReadIndex done.length ⟨ty, read⟩).isSome then
              done.length + 1 else done.length) reads) p q final
        rw [tag]
        exact .skip logical evaluatedFirst ran⟩
    have materialized {mode : ReadMode} {place : Place EarlyTy ty} {reg : SSAValue EarlyTy ty}
        (readEq : read = mode.toMemoryRead ⟨place, .materialized⟩)
        (loadEq : loads = [.synthetic (site n) (.load mode reg place)])
        (envEq : middle = before) :
        ∃ final, Steps (fun a b => (ssa.regView (language := sliceLanguage slice)).StepOutcome a b false) q final ∧
          final.resourceExhausted = q.resourceExhausted ∧
          OperandLoadRun source ssa fn block fullLoads idx done.length
            (indexedOperandReads done.length (⟨ty, read⟩ :: reads)) p q final := by
      subst read loads middle
      let load : SSAOp (sliceLoweringLanguage slice) := RegOp.synthetic (site n) (SyntheticInst.load mode reg place)
      have singleton : fullLoads[done.length]? = some load :=
        (congrArg (fun (body : List (SSAOp (sliceLoweringLanguage slice))) => body[done.length]?) interval).trans
          ((List.getElem?_append_right (l₁ := done) (l₂ := load :: tail) (Nat.le_refl _)).trans
            (by rw [Nat.sub_self]; rfl))
      let checkedLoad := stored.atLoad singleton
      obtain ⟨loaded, step, loadedFrame, loadedBlock, loadedPC, loadRunning, initialized⟩ :=
        checkedLoad.stepLoad formed frame atBlock pc point
          (available reg (.head _)) evaluatedFirst
      have tick := (checkedLoad.atOperation frame atBlock pc).mp step
      have registerClass := checkedLoad.registerClass (reg := reg) (show ⟨ty, reg⟩ ∈ opDefs load from .head _)
      have placeChecked : SSARenamingCheck.PlaceChecked source fn ⟨place, .materialized⟩ :=
        by
          have evidence := checked ⟨ty, mode.toMemoryRead ⟨place, .materialized⟩⟩ (.head _)
          cases mode <;> exact evidence
      obtain ⟨rootTy, declared, classified, _⟩ := placeChecked
      have tracked : ∃ rootTy, source.rootType (language := sliceLanguage slice) p.frame place.root = some rootTy ∧
          source.classAt (language := sliceLanguage slice) p.frame place.root = some .materialized := by
        rw [point.frame, frame]
        exact ⟨rootTy, declared, classified⟩
      have afterLoad := point.afterSyntheticLoad (mode := mode) tracked
        (frame.symm ▸ registerClass) tick evaluatedFirst (materializedLoadFresh fresh)
      have targetInterval : fullLoads = List.append (List.append done [load]) tail :=
        interval.trans (List.append_assoc done [load] tail).symm
      have freshTail : ReferenceSSA.Register.Env.AvoidsDefs before (List.append tail tailOps) := by
        intro root ty current binding operation member defined inDefs
        exact fresh root ty current binding operation (.tail _ member) defined inDefs
      have lengthEq : (List.append done [load]).length = done.length + 1 := List.length_append
      have atPC : loaded.instruction = idx - fullLoads.length + (List.append done [load]).length :=
        loadedPC.trans ((Nat.add_assoc _ _ _).trans (congrArg (idx - fullLoads.length + ·) lengthEq.symm))
      have remaining : LoadAvailability (ssa.regView (language := sliceLanguage slice)).metaView
          (SSA.baseOf ssa fn) loaded tail := by
        dsimp only [LoadAvailability]
        intro argTy loadSite loadMode loadPlace other later declared present
        apply available other (.tail _ later) ((loadedFrame.trans frame.symm) ▸ declared)
        rcases initialized _ (List.contains_iff_mem.mp present) with same | already
        · obtain ⟨j, position⟩ := List.mem_iff_getElem?.mp later
          have offset := Nat.le_add_right (done.length + 1) j
          have storedLater : fullLoads[done.length + 1 + j]? =
              some (.synthetic loadSite (.load loadMode other loadPlace)) := by
            refine (congrArg (fun (body : List (SSAOp (sliceLoweringLanguage slice))) =>
              body[done.length + 1 + j]?) targetInterval).trans ?_
            refine (List.getElem?_append_right (l₁ := List.append done [load]) (l₂ := tail)
              (by rw [lengthEq]; exact offset)).trans ?_
            rw [lengthEq, Nat.add_sub_cancel_left]
            exact position
          have ordered : done.length < done.length + 1 + j := by omega
          have distinct := stored.loadDefinitionsDistinct formed ordered singleton storedLater
          have ids := congrArg PlaceId.id same
          exact (distinct (by
            change _ + other.id = _ + reg.id at ids
            omega)).elim
        · exact List.contains_iff_mem.mpr already
      obtain ⟨final, steps, running, ran⟩ := ih (done := List.append done [load]) targetInterval
        loadedFrame loadedBlock atPC afterLoad freshTail checkedRest remaining evaluatedRest
      have tailRun : OperandLoadRun source ssa fn block fullLoads idx (done.length + 1)
          (indexedOperandReads (done.length + 1) reads) sourceRead loaded final := by
        exact lengthEq ▸ ran
      refine ⟨final, .cons step steps, running.trans loadRunning, ?_⟩
      have indexEq : operandReadIndex (Literal := (sliceLoweringLanguage slice).literal) done.length ⟨ty, mode.toMemoryRead ⟨place, .materialized⟩⟩ =
          some done.length := by cases mode <;> rfl
      change OperandLoadRun source ssa fn block fullLoads idx done.length
        ((⟨ty, mode.toMemoryRead ⟨place, .materialized⟩⟩,
          operandReadIndex (Literal := (sliceLoweringLanguage slice).literal) done.length ⟨ty, mode.toMemoryRead ⟨place, .materialized⟩⟩) ::
          indexedOperandReads (if (operandReadIndex (Literal := (sliceLoweringLanguage slice).literal) done.length
            ⟨ty, mode.toMemoryRead ⟨place, .materialized⟩⟩).isSome then done.length + 1 else done.length)
            reads) p q final
      rw [indexEq]
      change OperandLoadRun source ssa fn block fullLoads idx done.length
        ((⟨ty, mode.toMemoryRead ⟨place, .materialized⟩⟩, some done.length) ::
          indexedOperandReads (done.length + 1) reads) p q final
      refine .cons frame atBlock pc singleton tracked step ?_
      intro v read alternate
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluatedFirst.symm.trans alternate))
      exact tailRun

    cases first with
    | literal | virtualCopy _ | virtualMove _ => exact skip rfl
    | materializedCopy => exact materialized (mode := .copy) rfl rfl rfl
    | materializedMove => exact materialized (mode := .move) rfl rfl rfl

/-- Replay the checked prefix in source operand order, including moves. -/
theorem StoredLoadInterval.runOperands {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx loads} (stored : StoredLoadInterval ssa fn block idx loads)
    {tailOps : List (SSAOp (sliceLoweringLanguage slice))}
    (formed : ssa.WF (language := sliceLanguage slice))
    {site position before after reads operands}
    (rename : OperandsRename (language := sliceLanguage slice) site position before reads loads operands after)
    {p q : MemoryRegisters (sliceLanguage slice) profile} {values ps}
    (frame : q.frame = fn) (atBlock : q.block = block) (pc : q.instruction = idx - loads.length)
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs before (List.append loads tailOps))
    (checked : ∀ arg ∈ reads, SSARenamingCheck.ReadChecked source fn arg.2)
    (coverage : LinearRegisterCoverage (language := sliceLanguage slice)
      (ssa.regView (language := sliceLanguage slice)).metaView (SSA.baseOf ssa fn) before q)
    (evaluated : source.readOperands reads p = some (values, ps)) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ final, Steps (fun a b => view.StepOutcome a b false) q final ∧
      final.resourceExhausted = q.resourceExhausted ∧
      OperandLoadRun source ssa fn block loads idx 0 (indexedOperandReads 0 reads) p q final :=
  prependLoads stored formed rename (done := []) rfl frame atBlock
    (by simpa only [List.length_nil, Nat.add_zero] using pc) point fresh checked
    (fun reg member => coverage.available fresh (List.mem_append_left _ member) (by simp [opDefs])) evaluated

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

theorem ReadRenames.consumePreservesNames
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {source : Memory lang profile} {p read : MemoryRegisters language profile}
    {site ty} {before after : Rho language.operands.Ty lang.literal}
    {src : MemoryRead _ lang.literal ty} {operand loads value}
    (rename : ReadRenames (language := language) site before src loads operand after)
    (evaluated : source.readValue p src = some (value, read))
    (unique : LinearRegisterNames (language := language) before)
    (fresh : ∀ {root otherTy} {other : SSAValue _ otherTy},
      before root = some ⟨otherTy, .value other⟩ →
      ∀ {reg mode place}, loads = [.synthetic site (.load mode (ty := ty) reg place)] → reg.id ≠ other.id)
    {base root argTy} {reg : SSAValue _ argTy}
    (bound : after root = some ⟨argTy, .value reg⟩) :
    ∀ place, BIR.registerRead (lang := lang) base operand = .move place →
      place.logical.root ≠ (BIR.register (language := language) base reg).logical.root := by
  intro place moved same
  cases operand with
  | literal _ => cases moved
  | value used =>
    by_cases copy : language.operands.isCopy ty = true
    · simp only [BIR.registerRead, copy, ↓reduceIte] at moved
      cases moved
    · simp only [BIR.registerRead, Bool.eq_false_iff.mpr copy, Bool.false_eq_true, ↓reduceIte] at moved
      cases moved
      have sameId := Nat.add_left_cancel (congrArg PlaceId.id same)
      cases rename with
      | virtualCopy _ => exact copy ((Memory.copyRead_iff ..).mp evaluated).1
      | virtualMove binding =>
        have equal := unique (Bool.eq_false_iff.mpr copy) binding (by
          unfold updateRho at bound
          split at bound
          · cases bound
          · exact bound) sameId
        simp [updateRho, equal] at bound
      | materializedCopy => exact fresh bound rfl sameId
      | materializedMove => exact fresh bound rfl sameId

/-- Consume a prepared operand through the decoded register view. A move
must leave every name in the remaining environment readable as before. -/
theorem InstructionPoint.consumeOperand
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {source target : Memory lang profile} {base p q ty value}
    {rho : Rho language.operands.Ty lang.literal} {operand : SSARead _ lang.literal ty}
    (point : InstructionPoint source target base rho p q)
    (available : operandValue target base q operand = some value)
    (apart : ∀ {root argTy} {reg : SSAValue _ argTy}, rho root = some ⟨argTy, .value reg⟩ →
      ∀ place, BIR.registerRead (lang := lang) base operand = .move place →
        place.logical.root ≠ (BIR.register (language := language) base reg).logical.root) :
    ∃ next, target.readValue q (BIR.registerRead base operand) = some (value, next) ∧
      InstructionPoint source target base rho p next := by
  obtain ⟨next, read⟩ := registerRead_of_value point.targetUnaddressed.1 point.targetOwnershipBounded available
  refine ⟨next, read, ⟨point.toInstructionBacking.afterTargetOperand read, ?_⟩⟩
  intro root argTy arg bound
  refine (point.virtual root argTy arg bound).trans ?_
  cases arg with
  | literal => rfl
  | value reg => exact (virtualLoad_afterRead (ty := argTy) (apart bound) read).symm

end Concrete.Memory.SSARenaming
