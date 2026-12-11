import Concrete.Memory.SSARenamingSim.Register
import Concrete.Contracts

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ConcreteSpec.Transition (Steps)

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
      (ssa.regView (language := sliceLanguage slice)).metaView (SSA.baseOf ssa fn) q)
    (evaluated : source.readOperands reads p = some (values, ps)) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ final, Steps (fun a b => view.StepOutcome a b false) q final ∧
      final.resourceExhausted = q.resourceExhausted ∧
      OperandLoadRun source ssa fn block loads idx 0 (indexedOperandReads 0 reads) p q final ∧
      ∀ root ∈ final.initialized, root ∈ q.initialized ∨ OperandLoadInitializes (SSA.baseOf ssa fn) loads root :=
  prependLoads stored formed rename (done := []) rfl frame atBlock
    (by simpa only [List.length_nil, Nat.add_zero] using pc) point fresh checked
    (fun _ _ => coverage.available) evaluated

theorem ReadRenames.moveApart
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {site ty} {before after : Rho language.operands.Ty lang.literal}
    {src : MemoryRead _ lang.literal ty} {operand loads}
    (rename : ReadRenames (language := language) site before src loads operand after)
    (copyBindings : ∀ {root tp read}, before root = some ⟨tp, read⟩ →
      language.operands.isCopy tp = true)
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
      | virtualCopy binding | virtualMove binding => exact copy (copyBindings binding)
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
    {site ty before after loads operand}
    {src : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    (rename : ReadRenames (language := sliceLanguage slice) site before src loads operand after)
    (copyBindings : ∀ {root tp read}, before root = some ⟨tp, read⟩ →
      (sliceLanguage slice).operands.isCopy tp = true)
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
  exact rename.moveApart copyBindings (fun {name tp reg} slot {temp mode place} load =>
    (fresh name tp reg slot _ (show .synthetic site (.load mode temp place) ∈ loads from load.symm ▸ .head _)
      ⟨ty, temp⟩ (.head _)).symm) bound _ moves
      (congrArg PlaceId.mk (by simpa using eq))

private theorem OperandsRename.checkedTargetReads
    {site i before after reads loads operands}
    (rename : OperandsRename (language := sliceLanguage slice) site i before reads loads operands after)
    (copyBindings : ∀ {root tp read}, before root = some ⟨tp, read⟩ →
      (sliceLanguage slice).operands.isCopy tp = true)
    (fresh : Env.AvoidsDefs (slice := slice) before loads)
    (distinct : (loads.flatMap fun op => (opDefs op).map fun reg => reg.2.id).Nodup) :
    operands.Pairwise (OrderedRegisterReads (language := sliceLanguage slice)) ∧
      ∀ arg ∈ operands, ∀ {root ty} {reg : SSAValue EarlyTy ty},
        after root = some ⟨ty, .value reg⟩ →
        OrderedRegisterReads (language := sliceLanguage slice) arg ⟨ty, .value reg⟩ := by
  induction rename with
  | nil => exact ⟨.nil, fun _ h => nomatch h⟩
  | @cons position before middle after firstLoads tailLoads reads operands ty read operand head tail ih =>
    have headFresh : Env.AvoidsDefs (slice := slice) before firstLoads :=
      fun root ty r slot op mem => fresh root ty r slot op (List.mem_append_left _ mem)
    have tailFresh : Env.AvoidsDefs (slice := slice) middle tailLoads := fun root ty r slot op mem =>
      fresh root ty r (head.lookupBefore slot) op (List.mem_append_right _ mem)
    rw [List.flatMap_append, List.nodup_append] at distinct
    obtain ⟨validTail, preservedTail⟩ := ih (fun bound => copyBindings (head.lookupBefore bound)) tailFresh distinct.2.1
    refine ⟨.cons ?_ validTail, ?_⟩
    · rintro ⟨argTy, arg⟩ member used other same renamed copy collision
      change arg = .value other at renamed
      change operand = .value used at same
      have refers : ⟨argTy, .value other⟩ ∈ operands := (congrArg (Sigma.mk argTy) renamed) ▸ member
      rcases tail.registerOrigin refers with ⟨root, bound⟩ | ⟨op, found, defined⟩
      · exact head.orderedWithName copyBindings headFresh bound same rfl copy collision
      · rcases head.registerOrigin same with ⟨root, bound⟩ | ⟨headOp, usedAt, usedDef⟩
        · exact fresh root ty used bound op (List.mem_append_right _ found) ⟨_, other⟩ defined collision
        · exact distinct.2.2 _ (List.mem_flatMap.mpr ⟨headOp, usedAt, List.mem_map_of_mem usedDef⟩)
            _ (List.mem_flatMap.mpr ⟨op, found, List.mem_map_of_mem defined⟩) collision
    · intro arg member root ty reg binding
      rcases List.mem_cons.mp member with rfl | later
      · exact head.orderedWithName copyBindings headFresh (tail.lookupBefore binding)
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

theorem readOperands_initialized_subset {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {memory : Memory lang profile} {p next : MemoryRegisters language profile}
    {reads : List (Sigma (MemoryRead _ lang.literal))} {values}
    (evaluated : memory.readOperands reads p = some (values, next)) :
    ∀ root ∈ next.initialized, root ∈ p.initialized := by
  induction reads generalizing p values with
  | nil =>
    cases evaluated
    exact fun _ h => h
  | cons head tail ih =>
    obtain ⟨⟨_, mid⟩, first, pending⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨_, done⟩, rest, finish⟩ := Option.bind_eq_some_iff.mp pending
    cases (Prod.mk.inj (Option.some.inj finish)).2
    exact fun root mem => readValue_initialized_subset first root (ih rest root mem)

/-- A whole-place move removes the initialized root, and subsequent reads
cannot initialize it again. -/
theorem readOperands_move_vacant {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {memory : Memory lang profile} {p next : MemoryRegisters language profile}
    {reads : List (Sigma (MemoryRead _ lang.literal))} {values ty}
    {place : MemoryPlace _ ty} (whole : place.logical.path = [])
    (unique : p.initialized.Nodup) (member : ⟨ty, .move place⟩ ∈ reads)
    (evaluated : memory.readOperands reads p = some (values, next)) :
    place.logical.root ∉ next.initialized := by
  induction reads generalizing p values with
  | nil => cases member
  | cons head tail ih =>
    obtain ⟨⟨_, mid⟩, first, pending⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨_, done⟩, rest, finish⟩ := Option.bind_eq_some_iff.mp pending
    cases (Prod.mk.inj (Option.some.inj finish)).2
    rcases List.mem_cons.mp member with rfl | later
    · intro initialized
      have still := readOperands_initialized_subset rest _ initialized
      simp only [Memory.readValue] at first
      obtain ⟨_, _, pending⟩ := Option.bind_eq_some_iff.mp first
      obtain ⟨_, _, saved⟩ := Option.bind_eq_some_iff.mp pending
      simp only [whole, List.isEmpty_nil, Bool.not_true, Bool.false_eq_true, ↓reduceIte] at saved
      cases (Prod.mk.inj (Option.some.inj saved)).2
      exact unique.not_mem_erase still
    · exact ih (read_preserves_initialized_unique unique first) later rest

private theorem OperandsRename.operandOfLoad {slice : Slice}
    {site position before after reads loads operands}
    (rename : OperandsRename (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
      site position before reads loads operands after)
    {op} (member : op ∈ loads) :
    ∃ ty, ∃ reg : SSAValue EarlyTy ty,
      opDefs op = [⟨ty, reg⟩] ∧ ⟨ty, .value reg⟩ ∈ operands := by
  induction rename with
  | nil => cases member
  | cons head tail ih =>
    rcases List.mem_append.mp member with first | later
    · cases head <;> simp only [List.mem_nil_iff, List.mem_singleton] at first
      all_goals cases first
      all_goals exact ⟨_, _, rfl, .head _⟩
    · obtain ⟨ty, reg, defs, used⟩ := ih later
      exact ⟨ty, reg, defs, .tail _ used⟩

/-- Operand loads define only registers read by this batch. Each non-Copy
definition is a whole-register move in the decoded operand list. -/
theorem StoredLoadInterval.coverageAfterOperands {slice : Slice} {profile : Profile}
    {ssa : EarlySSA slice profile} {fn block idx loads}
    (stored : StoredLoadInterval ssa fn block idx loads)
    (formed : ssa.WF (language := sliceLanguage slice))
    {site position before after reads operands}
    (rename : OperandsRename (language := sliceLanguage slice) site position before reads loads operands after)
    {q loaded next : MemoryRegisters (sliceLanguage slice) profile} {values}
    (frame : q.frame = fn) (loadedFrame : loaded.frame = fn)
    (unique : loaded.initialized.Nodup)
    (coverage : LinearRegisterCoverage (language := sliceLanguage slice)
      (ssa.regView (language := sliceLanguage slice)).metaView (SSA.baseOf ssa fn) q)
    (initializes : ∀ root ∈ loaded.initialized,
      root ∈ q.initialized ∨ OperandLoadInitializes (SSA.baseOf ssa fn) loads root)
    (evaluated : (ssa.regView (language := sliceLanguage slice)).metaView.readOperands
      (operands.map (BIR.operand (SSA.baseOf ssa fn))) loaded = some (values, next)) :
    LinearRegisterCoverage (language := sliceLanguage slice)
      (ssa.regView (language := sliceLanguage slice)).metaView (SSA.baseOf ssa fn) next := by
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  have nextFrame := (Memory.readOperands_frame evaluated).frame.trans loadedFrame
  unfold LinearRegisterCoverage
  intro ty reg declared linear
  apply Bool.eq_false_iff.mpr
  intro occupied
  have present := List.contains_iff_mem.mp occupied
  rcases initializes _ (readOperands_initialized_subset evaluated _ present) with old | new
  · have vacant := coverage ty reg (nextFrame.trans frame.symm ▸ declared) linear
    have impossible := (List.contains_iff_mem.mpr old).symm.trans vacant
    cases impossible
  · obtain ⟨op, member, definition, defined, rootEq⟩ := new
    obtain ⟨loadTy, loadedReg, defs, used⟩ := rename.operandOfLoad member
    rw [defs] at defined
    cases List.mem_singleton.mp defined
    obtain ⟨index, fetched⟩ := List.mem_iff_getElem?.mp member
    obtain ⟨loadType, _, _⟩ := (stored.atLoad fetched).definitionReady formed
      (show ⟨loadTy, loadedReg⟩ ∈ opDefs op from defs.symm ▸ .head _)
    have sameRoot : (BIR.register (language := sliceLanguage slice) base reg).logical.root =
        (BIR.register (language := sliceLanguage slice) base loadedReg).logical.root :=
      congrArg PlaceId.mk rootEq
    have sameType : ty = loadTy := Option.some.inj
      (declared.symm.trans (nextFrame.symm ▸ (sameRoot.symm ▸ loadType)))
    subst loadTy
    have moved : ⟨ty, .move (BIR.register (language := sliceLanguage slice) base loadedReg)⟩ ∈
        operands.map (BIR.operand base) := by
      have decoded := List.mem_map_of_mem (f := BIR.operand (language := sliceLanguage slice) base) used
      simpa only [BIR.operand, BIR.registerRead, linear, Bool.false_eq_true, ↓reduceIte] using decoded
    exact readOperands_move_vacant rfl unique moved evaluated (sameRoot ▸ present)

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
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (declared : RhoDeclared (language := sliceLanguage slice) source fn before)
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
  obtain ⟨ordered, names⟩ := rename.checkedTargetReads (declared.copy handoff) loadFresh (stored.loadDefinitionsNodup formed)
  obtain ⟨targetRead, replay, consumed⟩ := related.consumeOrdered available ordered names
  exact ⟨values, sourceRead, targetRead, evaluated, replay, consumed⟩

/-- Replay one checked terminator operand through its stored load interval,
then consume the decoded register read at the actual terminator cursor. -/
theorem StoredLoadInterval.readTermOperand {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile}
    {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block stop loads before after site ty}
    {read : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty} {operand}
    {p q ps : MemoryRegisters (sliceLanguage slice) profile} {value}
    (stored : StoredLoadInterval ssa fn block stop loads)
    (formed : ssa.WF (language := sliceLanguage slice))
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (rename : ReadRenames (language := sliceLanguage slice) site before read loads operand after)
    (checked : SSARenamingCheck.ReadChecked source fn read)
    (declared : RhoDeclared source fn before)
    (fresh : Env.AvoidsDefs before loads)
    (frame : q.frame = fn) (atBlock : q.block = block)
    (pc : q.instruction = stop - loads.length)
    (point : InstructionPoint source ssa.regView.metaView (SSA.baseOf ssa fn) before p q)
    (coverage : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf ssa fn) q)
    (evaluated : source.readValue p read = some (value, ps)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ final tested, Steps (fun a b => view.StepOutcome a b false) q final ∧
      final.frame = fn ∧ final.block = block ∧ final.instruction = stop ∧
      view.metaView.readValue final (BIR.registerRead base operand) = some (value, tested) ∧
      InstructionPoint source view.metaView base after ps tested ∧
      LinearRegisterCoverage view.metaView base tested ∧ RhoDeclared source fn after ∧
      final.callers = q.callers ∧
      OperandLoadRun source ssa fn block loads stop 0 (indexedOperandReads 0 [⟨ty, read⟩]) p q final := by
  dsimp only
  let renamed : OperandsRename (language := sliceLanguage slice) (fun _ => site) 0 before
      [⟨ty, read⟩] loads [⟨ty, operand⟩] after :=
    (List.append_nil loads) ▸ OperandsRename.cons rename .nil
  have reads : source.readOperands [⟨ty, read⟩] p = some ([value], ps) := by
    change (source.readValue p read >>= _) = _
    rw [evaluated]
    rfl
  have checkReads : ∀ arg ∈ [Sigma.mk ty read], SSARenamingCheck.ReadChecked source fn arg.2 := by
    intro arg member
    cases List.mem_singleton.mp member
    exact checked
  have fresh' : Env.AvoidsDefs before (loads ++ []) := by
    exact (List.append_nil loads).symm ▸ fresh
  obtain ⟨final, steps, _, run, initializes⟩ := stored.runOperands formed renamed frame atBlock
    pc point fresh' checkReads coverage reads
  obtain ⟨_, _, _, indexedRead, finalFrame, finalBlock, finalPC, backing, _⟩ :=
    stored.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨_, _, tested, sourceRead, replay, consumed⟩ :=
    stored.consumeOperands formed renamed point handoff declared fresh' run
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (reads.symm.trans sourceRead))
  have vacant := stored.coverageAfterOperands formed renamed frame finalFrame
    backing.targetUnique coverage initializes replay
  change (ssa.regView.metaView.readValue final (BIR.registerRead (SSA.baseOf ssa fn) operand) >>=
    fun (v, state) => some ([v], state)) = some ([value], tested) at replay
  obtain ⟨⟨loaded, state⟩, ran, outcome⟩ := Option.bind_eq_some_iff.mp replay
  simp only [Option.some.injEq, Prod.mk.injEq, List.cons.injEq, and_true] at outcome
  obtain ⟨rfl, rfl⟩ := outcome
  refine ⟨final, _, steps, finalFrame, finalBlock, finalPC, ran, consumed, vacant,
    (fun root ty operand bound => declared root ty operand (rename.lookupBefore bound)), ?_, run⟩
  exact run.callers stored indexedRead

/-- A synthetic operand load consumes one operation in the stored interval.
Its reflected source read is an internal state of the source instruction. -/
theorem StoredLoadInterval.reflectOperandLoad
    {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block stop loads i ty site mode place} {reg : SSAValue EarlyTy ty}
    {p q next : MemoryRegisters (sliceLanguage slice) profile} {exhausting}
    (interval : StoredLoadInterval ssa fn block stop loads)
    (formed : ssa.WF (language := sliceLanguage slice))
    (frame : q.frame = fn) (atBlock : q.block = block)
    (pc : q.instruction = stop - loads.length + i)
    (load : loads[i]? = some (.synthetic site (.load mode reg place)))
    (point : InstructionBacking source (ssa.regView (language := sliceLanguage slice)).metaView p q)
    (checked : SSARenamingCheck.PlaceChecked source fn (⟨place, .materialized⟩ : MemoryPlace EarlyTy ty))
    (tick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q next exhausting) :
    exhausting = false ∧ ∃ value read,
      source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, read) ∧
      InstructionBacking source (ssa.regView (language := sliceLanguage slice)).metaView read next ∧
      next.frame = fn ∧ next.block = block ∧ next.instruction = stop - loads.length + (i + 1) ∧
      stop - next.instruction < stop - q.instruction := by
  have fetched := interval.atLoad load
  have op := (fetched.atOperation frame atBlock pc).mp tick
  obtain ⟨_, regClass, _⟩ := fetched.definitionReady formed (show ⟨ty, reg⟩ ∈
    opDefs (.synthetic site (.load mode reg place) : SSAOp (sliceLoweringLanguage slice)) from .head _)
  obtain ⟨rootTy, typed, clas, _⟩ := checked
  have sourceFrame := point.frame.trans frame
  have tracked : ∃ rootTy,
      source.rootType (language := sliceLanguage slice) p.frame place.root = some rootTy ∧
      source.classAt p.frame place.root = some .materialized :=
    ⟨rootTy, sourceFrame.symm ▸ typed, sourceFrame.symm ▸ clas⟩
  obtain ⟨normal, value, read, sourceRead, aligned⟩ :=
    point.afterSyntheticLoad tracked (frame.symm ▸ regClass) op
  subst exhausting
  obtain ⟨_, afterRead, saved, targetRead, writes, rfl⟩ := op
  have readFrame := Memory.readValue_frame targetRead
  have savedFrame := paramOutcomePoint writes
  have nextPC : saved.advance.instruction = stop - loads.length + (i + 1) := by
    change saved.instruction + 1 = _
    rw [savedFrame.2.1, readFrame.instruction, pc]
    omega
  have inside := (List.getElem?_eq_some_iff.mp load).1
  obtain ⟨_, _, _, _, _, intervalFits, _⟩ := interval
  refine ⟨rfl, value, read, sourceRead, aligned,
    savedFrame.2.2.1.trans (readFrame.frame.trans frame),
    savedFrame.1.trans (readFrame.block.trans atBlock), nextPC, ?_⟩
  omega

end Concrete.Memory.SSARenaming
