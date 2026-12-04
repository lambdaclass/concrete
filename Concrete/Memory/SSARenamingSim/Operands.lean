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

/-- The only newly initialized roots in an operand interval are its register
definitions. -/
def OperandLoadInitializes {slice : Slice}
    (base : Nat) (loads : List (SSAOp (sliceLoweringLanguage slice))) (root : PlaceId) : Prop :=
  ∃ op ∈ loads, ∃ reg ∈ opDefs op, root.id = base + reg.2.id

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
        (indexedOperandReads done.length reads) p q final ∧
      ∀ root ∈ final.initialized, root ∈ q.initialized ∨ OperandLoadInitializes (SSA.baseOf ssa fn) loads root := by
  dsimp only
  induction rename generalizing p q values ps done with
  | nil =>
    have length : done.length = fullLoads.length := congrArg List.length
      ((interval.trans (List.append_nil done)).symm)
    obtain ⟨_, _, _, _, _, ⟨inside, _⟩⟩ := stored
    rw [length] at pc ⊢
    exact ⟨q, .nil q, rfl, .nil frame atBlock (pc.trans (Nat.sub_add_cancel inside)), fun _ => Or.inl⟩
  | @cons n before middle after loads tail reads operands ty read operand first rest ih =>
    obtain ⟨⟨value, sourceRead⟩, evaluatedFirst, pending⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨tailValues, finalRead⟩, evaluatedRest, equation⟩ := Option.bind_eq_some_iff.mp pending
    have checkedRest : ∀ arg ∈ reads, SSARenamingCheck.ReadChecked source fn arg.2 :=
      fun arg member => checked arg (.tail _ member)
    have skip (noLoads : loads = []) :
        ∃ final, Steps (fun a b => (ssa.regView (language := sliceLanguage slice)).StepOutcome a b false) q final ∧
          final.resourceExhausted = q.resourceExhausted ∧
          OperandLoadRun source ssa fn block fullLoads idx done.length
            (indexedOperandReads done.length (⟨ty, read⟩ :: reads)) p q final ∧
          ∀ root ∈ final.initialized, root ∈ q.initialized ∨ OperandLoadInitializes (SSA.baseOf ssa fn) (loads ++ tail) root := by
      have logical : ReadRenames (language := sliceLanguage slice) (site n) before read [] operand middle :=
        noLoads ▸ first
      have intervalTail : fullLoads = done ++ tail :=
        interval.trans (congrArg (done ++ ·) ((congrArg (· ++ tail) noLoads).trans (List.nil_append tail)))
      have freshTail : ReferenceSSA.Register.Env.AvoidsDefs middle (List.append tail tailOps) := by
        intro root ty reg binding operation member defined inDefs
        exact fresh root ty reg (logical.lookupBefore binding) operation
          (by simpa [noLoads] using member) defined inDefs
      obtain ⟨final, steps, running, ran, initializes⟩ := ih intervalTail frame atBlock pc
        (point.afterVirtualRead logical evaluatedFirst) freshTail checkedRest
          (fun reg member => available reg (by simpa [noLoads] using member)) evaluatedRest
      have tag : operandReadIndex done.length ⟨ty, read⟩ = none := logical.loadIndex.1
      refine ⟨final, steps, running, ?_, ?_⟩
      ·
        change OperandLoadRun source ssa fn block fullLoads idx done.length
          ((⟨ty, read⟩, operandReadIndex done.length ⟨ty, read⟩) ::
            indexedOperandReads (if (operandReadIndex done.length ⟨ty, read⟩).isSome then
              done.length + 1 else done.length) reads) p q final
        rw [tag]
        exact .skip logical evaluatedFirst ran
      · simpa only [noLoads, List.nil_append] using initializes
    have materialized {mode : ReadMode} {place : Place EarlyTy ty} {reg : SSAValue EarlyTy ty}
        (readEq : read = mode.toMemoryRead ⟨place, .materialized⟩)
        (loadEq : loads = [.synthetic (site n) (.load mode reg place)])
        (envEq : middle = before) :
        ∃ final, Steps (fun a b => (ssa.regView (language := sliceLanguage slice)).StepOutcome a b false) q final ∧
          final.resourceExhausted = q.resourceExhausted ∧
          OperandLoadRun source ssa fn block fullLoads idx done.length
            (indexedOperandReads done.length (⟨ty, read⟩ :: reads)) p q final ∧
          ∀ root ∈ final.initialized, root ∈ q.initialized ∨ OperandLoadInitializes (SSA.baseOf ssa fn) (loads ++ tail) root := by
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
      obtain ⟨final, steps, running, ran, initializes⟩ := ih (done := List.append done [load]) targetInterval
        loadedFrame loadedBlock atPC afterLoad freshTail checkedRest remaining evaluatedRest
      have tailRun : OperandLoadRun source ssa fn block fullLoads idx (done.length + 1)
          (indexedOperandReads (done.length + 1) reads) sourceRead loaded final := by
        exact lengthEq ▸ ran
      refine ⟨final, .cons step steps, running.trans loadRunning, ?_, ?_⟩
      · have indexEq : operandReadIndex (Literal := (sliceLoweringLanguage slice).literal) done.length ⟨ty, mode.toMemoryRead ⟨place, .materialized⟩⟩ =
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
      · intro root present
        rcases initializes root present with earlier | ⟨op, member, defn, defined, id⟩
        · rcases initialized root earlier with rfl | old
          · exact .inr ⟨load, .head _, ⟨ty, reg⟩, .head _, rfl⟩
          · exact .inl old
        · exact .inr ⟨op, .tail _ member, defn, defined, id⟩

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
      OperandLoadRun source ssa fn block loads idx 0 (indexedOperandReads 0 reads) p q final ∧
      ∀ root ∈ final.initialized, root ∈ q.initialized ∨ OperandLoadInitializes (SSA.baseOf ssa fn) loads root :=
  prependLoads stored formed rename (done := []) rfl frame atBlock
    (by simpa only [List.length_nil, Nat.add_zero] using pc) point fresh checked
    (fun reg member => coverage.available fresh (List.mem_append_left _ member) (by simp [opDefs])) evaluated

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

open ReferenceSSA ReferenceSSA.Register

section
variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}

private theorem ReadRenames.registerOrigin
    {site ty} {before after : Rho language.operands.Ty lang.literal} {read loads operand}
    (rename : ReadRenames (language := language) site before (ty := ty) read loads operand after)
    {reg : SSAValue _ ty} (same : operand = .value reg) :
    (∃ root, before root = some ⟨ty, .value reg⟩) ∨
      ∃ op ∈ loads, ⟨ty, reg⟩ ∈ opDefs op := by
  cases rename with
  | literal => cases same
  | virtualCopy bound | virtualMove bound =>
    cases same
    exact .inl ⟨_, bound⟩
  | materializedCopy | materializedMove =>
    cases same
    exact .inr ⟨_, .head _, .head _⟩

private theorem OperandsRename.registerOrigin
    {site i} {before after : Rho language.operands.Ty lang.literal} {reads loads operands}
    (rename : OperandsRename (language := language) site i before reads loads operands after)
    {ty} {reg : SSAValue _ ty} (member : ⟨ty, .value reg⟩ ∈ operands) :
    (∃ root, before root = some ⟨ty, .value reg⟩) ∨
      ∃ op ∈ loads, ⟨ty, reg⟩ ∈ opDefs op := by
  induction rename with
  | nil => cases member
  | cons head tail ih =>
    rcases List.mem_cons.mp member with same | later
    · cases same
      exact (head.registerOrigin rfl).imp id (fun ⟨op, mem, defs⟩ => ⟨op, List.mem_append_left _ mem, defs⟩)
    · exact (ih later).imp (fun ⟨root, bound⟩ => ⟨root, head.lookupBefore bound⟩)
        (fun ⟨op, mem, defs⟩ => ⟨op, List.mem_append_right _ mem, defs⟩)

theorem OperandsRename.lookupBefore
    {site i} {before after : Rho language.operands.Ty lang.literal} {reads loads operands}
    (rename : OperandsRename (language := language) site i before reads loads operands after)
    {root binding} (bound : after root = some binding) : before root = some binding := by
  induction rename with
  | nil => exact bound
  | cons head _ ih => exact head.lookupBefore (ih bound)

/-- A consuming operand cannot refer to a register read later in its batch. -/
def OrderedRegisterReads (a b : Sigma (SSARead language.operands.Ty lang.literal)) : Prop :=
  ∀ {ra : SSAValue _ a.1} {rb : SSAValue _ b.1},
    a.2 = .value ra → b.2 = .value rb →
    language.operands.isCopy a.1 = false → ra.id ≠ rb.id

private theorem OrderedRegisterReads.apart
    {a : Sigma (SSARead language.operands.Ty lang.literal)} {ty} {reg : SSAValue _ ty}
    (separate : OrderedRegisterReads (language := language) a ⟨ty, .value reg⟩)
    {base} {place : MemoryPlace _ a.1}
    (move : BIR.registerRead (lang := lang) base a.2 = .move place) :
    place.logical.root ≠ (BIR.register (language := language) base reg).logical.root := by
  obtain ⟨ty, operand⟩ := a
  cases operand with
  | literal => cases move
  | value used =>
    by_cases copy : language.operands.isCopy ty = true
    · simp only [BIR.registerRead, copy, ↓reduceIte] at move
      cases move
    · have linear := Bool.eq_false_iff.mpr copy
      simp only [BIR.registerRead, linear, Bool.false_eq_true, ↓reduceIte] at move
      cases move
      exact fun eq => separate rfl rfl linear (Nat.add_left_cancel (congrArg PlaceId.id eq))

end

section
variable {slice : Slice} {profile : Profile}

private theorem ReadRenames.orderedWithName
    {source : EarlyMem slice profile} {p read : MemoryRegisters (sliceLanguage slice) profile}
    {site ty before after loads value operand}
    {src : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    (rename : ReadRenames (language := sliceLanguage slice) site before src loads operand after)
    (evaluated : source.readValue p src = some (value, read))
    (unique : LinearRegisterNames (language := sliceLanguage slice) before)
    (fresh : Env.AvoidsDefs (slice := slice) before loads)
    {root otherTy} {other : SSAValue EarlyTy otherTy}
    (bound : after root = some ⟨otherTy, .value other⟩) :
    OrderedRegisterReads (language := sliceLanguage slice) ⟨ty, operand⟩ ⟨otherTy, .value other⟩ := by
  intro used actual asReg same linear eq
  change operand = .value used at asReg
  change _ = false at linear
  cases SSARead.value.inj same
  have moves : BIR.registerRead (language := sliceLanguage slice)
      (lang := sliceLoweringLanguage slice) 0 operand = .move (BIR.register 0 used) := by
    rw [asReg]
    simp only [BIR.registerRead, linear, Bool.false_eq_true, ↓reduceIte]
  exact rename.consumePreservesNames evaluated unique (fun {name tp reg} slot {temp mode place} load =>
    (fresh name tp reg slot _ (show .synthetic site (.load mode temp place) ∈ loads from load.symm ▸ .head _)
      ⟨ty, temp⟩ (.head _)).symm) bound _ moves
      (congrArg PlaceId.mk (by simpa using eq))

private theorem OperandsRename.checkedTargetReads
    {source : EarlyMem slice profile} {p read : MemoryRegisters (sliceLanguage slice) profile}
    {site i before after reads loads operands values}
    (rename : OperandsRename (language := sliceLanguage slice) site i before reads loads operands after)
    (evaluated : source.readOperands reads p = some (values, read))
    (unique : LinearRegisterNames (language := sliceLanguage slice) before)
    (fresh : Env.AvoidsDefs (slice := slice) before loads)
    (distinct : (loads.flatMap fun op => (opDefs op).map fun reg => reg.2.id).Nodup) :
    operands.Pairwise (OrderedRegisterReads (language := sliceLanguage slice)) ∧
      ∀ arg ∈ operands, ∀ {root ty} {reg : SSAValue EarlyTy ty},
        after root = some ⟨ty, .value reg⟩ →
        OrderedRegisterReads (language := sliceLanguage slice) arg ⟨ty, .value reg⟩ := by
  induction rename generalizing p values with
  | nil => exact ⟨.nil, fun _ h => nomatch h⟩
  | @cons position before middle after firstLoads tailLoads reads operands ty read operand head tail ih =>
    obtain ⟨⟨value, ps⟩, first, pending⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨values, final⟩, rest, equal⟩ := Option.bind_eq_some_iff.mp pending
    cases (Prod.mk.inj (Option.some.inj equal)).2
    have headFresh : Env.AvoidsDefs (slice := slice) before firstLoads :=
      fun root ty r slot op mem => fresh root ty r slot op (List.mem_append_left _ mem)
    have tailFresh : Env.AvoidsDefs (slice := slice) middle tailLoads := fun root ty r slot op mem =>
      fresh root ty r (head.lookupBefore slot) op (List.mem_append_right _ mem)
    have middleUnique : LinearRegisterNames (language := sliceLanguage slice) middle :=
      fun copy a b => unique copy (head.lookupBefore a) (head.lookupBefore b)
    rw [List.flatMap_append, List.nodup_append] at distinct
    obtain ⟨validTail, preservedTail⟩ := ih rest middleUnique tailFresh distinct.2.1
    refine ⟨.cons ?_ validTail, ?_⟩
    · rintro ⟨argTy, arg⟩ member used other same renamed copy collision
      change arg = .value other at renamed
      change operand = .value used at same
      have refers : ⟨argTy, .value other⟩ ∈ operands := (congrArg (Sigma.mk argTy) renamed) ▸ member
      rcases tail.registerOrigin refers with ⟨root, bound⟩ | ⟨op, found, defined⟩
      · exact head.orderedWithName first unique headFresh bound same rfl copy collision
      · rcases head.registerOrigin same with ⟨root, bound⟩ | ⟨headOp, usedAt, usedDef⟩
        · exact fresh root ty used bound op (List.mem_append_right _ found) ⟨_, other⟩ defined collision
        · exact distinct.2.2 _ (List.mem_flatMap.mpr ⟨headOp, usedAt, List.mem_map_of_mem usedDef⟩)
            _ (List.mem_flatMap.mpr ⟨op, found, List.mem_map_of_mem defined⟩) collision
    · intro arg member root ty reg binding
      rcases List.mem_cons.mp member with rfl | later
      · exact head.orderedWithName first unique headFresh (tail.lookupBefore binding)
      · exact preservedTail _ later binding

end

section
variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem InstructionPoint.consumeOrdered
    {source target : Memory lang profile} {base p q}
    {rho : Rho language.operands.Ty lang.literal} {operands : List (Sigma (SSARead _ lang.literal))} {values}
    (point : InstructionPoint source target base rho p q)
    (available : operands.mapM (fun arg => operandValue target base q arg.2) = some values)
    (ordered : operands.Pairwise (OrderedRegisterReads (language := language)))
    (names : ∀ arg ∈ operands, ∀ {root ty} {reg : SSAValue _ ty}, rho root = some ⟨ty, .value reg⟩ →
      OrderedRegisterReads (language := language) arg ⟨ty, .value reg⟩) :
    ∃ next, target.readOperands (operands.map (BIR.operand base)) q = some (values, next) ∧
      InstructionPoint source target base rho p next := by
  induction ordered generalizing q values with
  | nil =>
    cases Option.some.inj available
    exact ⟨q, rfl, point⟩
  | @cons first rest separate ordered ih =>
    rw [List.mapM_cons] at available
    obtain ⟨value, head, pending⟩ := Option.bind_eq_some_iff.mp available
    obtain ⟨values, tail, same⟩ := Option.bind_eq_some_iff.mp pending
    cases Option.some.inj same
    obtain ⟨read, evaluated, related⟩ := point.consumeOperand head (fun slot _ move =>
      OrderedRegisterReads.apart (names first (.head _) slot) move)
    have remains : ∀ arg ∈ rest, operandValue target base read arg.2 = operandValue target base q arg.2 := by
      intro arg member
      obtain ⟨ty, operand⟩ := arg
      cases operand with
      | literal => rfl
      | value reg => exact virtualLoad_afterRead (ty := ty) (fun _ move => OrderedRegisterReads.apart (separate _ member) move) evaluated
    have valuesAfter : rest.mapM (fun arg => operandValue target base read arg.2) = some values := by
      have equal : rest.map (fun arg => operandValue target base read arg.2) =
          rest.map (fun arg => operandValue target base q arg.2) := List.map_congr_left remains
      exact List.mapM_map.symm.trans ((congrArg (List.mapM id) equal).trans (List.mapM_map.trans tail))
    obtain ⟨next, replayed, final⟩ := ih related valuesAfter (fun arg member => names arg (.tail _ member))
    refine ⟨next, ?_, final⟩
    change (do
      let (v, mid) ← target.readValue q (BIR.registerRead base first.2)
      let (vs, finish) ← target.readOperands (rest.map (BIR.operand base)) mid
      some (v :: vs, finish)) = _
    rw [evaluated]
    change (do let (vs, finish) ← target.readOperands (rest.map (BIR.operand base)) read
               some (value :: vs, finish)) = _
    rw [replayed]
    rfl

end

/-- Replay target reads after the loads and keep the point at the actual
post-read state. Ordered use and surviving names follow from the checked
renaming, the source reads and the distinct definitions in the stored body. -/
theorem StoredLoadInterval.consumeOperands {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn block idx loads}
    (stored : StoredLoadInterval ssa fn block idx loads)
    (formed : ssa.WF (language := sliceLanguage slice))
    {tail : List (SSAOp (sliceLoweringLanguage slice))}
    {site position before after reads operands}
    (rename : OperandsRename (language := sliceLanguage slice) site position before reads loads operands after)
    {p q final : MemoryRegisters (sliceLanguage slice) profile}
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (unique : LinearRegisterNames (language := sliceLanguage slice) before)
    (fresh : Env.AvoidsDefs before (loads ++ tail))
    (run : OperandLoadRun source ssa fn block loads idx 0 (indexedOperandReads 0 reads) p q final) :
    let target := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ values sourceRead targetRead, source.readOperands reads p = some (values, sourceRead) ∧
      target.readOperands (operands.map (BIR.operand base)) final = some (values, targetRead) ∧
      InstructionPoint source target base after sourceRead targetRead := by
  obtain ⟨values, sourceRead, evaluated, available, related⟩ := stored.prepareOperands formed rename point fresh run
  have loadFresh : Env.AvoidsDefs before loads :=
    fun root ty reg slot op mem => fresh root ty reg slot op (List.mem_append_left _ mem)
  obtain ⟨ordered, names⟩ := rename.checkedTargetReads evaluated unique loadFresh (stored.loadDefinitionsNodup formed)
  obtain ⟨targetRead, replay, consumed⟩ := related.consumeOrdered available ordered names
  exact ⟨values, sourceRead, targetRead, evaluated, replay, consumed⟩

end Concrete.Memory.SSARenaming
