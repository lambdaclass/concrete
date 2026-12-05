import Concrete.Memory.SSARenamingSim.Parameters
import Concrete.Memory.SSARenamingSim.Operands
import Concrete.Memory.SSARenamingSim.Lifetime

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenamingCheck

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem registerLoad_type {target : Memory lang profile} {q : MemoryRegisters language profile}
    {base ty} {reg : SSAValue _ ty} {value}
    (loaded : target.loadValue q (BIR.register base reg) = some value) :
    target.rootType q.frame (BIR.register (language := language) base reg).logical.root = some ty := by
  letI := language.typeDecidableEq
  unfold Memory.loadValue at loaded
  split at loaded
  · unfold Memory.loadBacking at loaded
    split at loaded
    · contradiction
    · rename_i valid
      have correct : target.validPlace q (BIR.register base reg) = true := by simpa using valid
      unfold Memory.validPlace at correct
      have typed := (of_decide_eq_true correct).2
      cases found : target.rootType q.frame (BIR.register (language := language) base reg).logical.root <;>
        simp_all [BIR.register]
  · contradiction

private theorem operandValue_afterCopy {target : Memory lang profile}
    {q read : MemoryRegisters language profile} {base ty readTy value otherValue}
    {operand : SSARead _ lang.literal ty} {other : SSARead _ lang.literal readTy}
    (copy : language.operands.isCopy ty = true)
    (got : operandValue target base q operand = some value)
    (eval : target.readValue q (BIR.registerRead base other) = some (otherValue, read)) :
    operandValue target base read operand = some value := by
  cases operand with
  | literal => exact got
  | value reg =>
    change target.loadValue read (BIR.register base reg) = _
    apply Eq.trans (virtualLoad_afterRead (ty := ty) ?_ eval) got
    intro place moved equal
    cases other with
    | literal => cases moved
    | value used =>
      unfold BIR.registerRead at moved
      split at moved
      · cases moved
      · rename_i notCopy
        cases moved
        have movedRead : target.readValue q (.move (BIR.register base used)) = some (otherValue, read) := by
          simpa only [BIR.registerRead, ite_eq_right notCopy] using eval
        simp only [Memory.readValue] at movedRead
        obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp movedRead
        obtain ⟨_, usedLoad, _⟩ := Option.bind_eq_some_iff.mp rest
        have usedType := registerLoad_type usedLoad
        have regType := registerLoad_type got
        rw [equal] at usedType
        have same := Option.some.inj (usedType.symm.trans regType)
        exact notCopy (same.symm ▸ copy)

inductive CopyArgumentValues (target : Memory lang profile) (base : Nat)
    (read : MemoryRegisters language profile) :
    List (Sigma (SSARead _ lang.literal)) → List language.operands.Val → Prop where
  | nil : CopyArgumentValues target base read [] []
  | cons {arg value args values} :
      (language.operands.isCopy arg.1 = true → operandValue target base read arg.2 = some value) →
      CopyArgumentValues target base read args values →
      CopyArgumentValues target base read (arg :: args) (value :: values)

/-- Copy operands remain available after the entire register read batch. -/
theorem readOperands_copyValues {target : Memory lang profile}
    {q read : MemoryRegisters language profile} {base values}
    {args : List (Sigma (SSARead _ lang.literal))}
    (eval : target.readOperands (args.map (BIR.operand base)) q = some (values, read)) :
    CopyArgumentValues target base read args values := by
  have keep {q read : MemoryRegisters language profile} {ty value values}
      {arg : SSARead _ lang.literal ty} {args : List (Sigma (SSARead _ lang.literal))}
      (copy : language.operands.isCopy ty = true)
      (loaded : operandValue target base q arg = some value)
      (run : target.readOperands (args.map (BIR.operand base)) q = some (values, read)) :
      operandValue target base read arg = some value := by
    induction args generalizing q values with
    | nil => cases run; exact loaded
    | cons other rest ih =>
      obtain ⟨⟨_, mid⟩, head, pending⟩ := Option.bind_eq_some_iff.mp run
      obtain ⟨⟨_, _⟩, tail, eq⟩ := Option.bind_eq_some_iff.mp pending
      cases Option.some.inj eq
      exact ih (operandValue_afterCopy copy loaded head) tail
  induction args generalizing q values with
  | nil => cases eval; exact .nil
  | cons arg rest ih =>
    obtain ⟨⟨v, mid⟩, head, pending⟩ := Option.bind_eq_some_iff.mp eval
    obtain ⟨⟨vs, _⟩, tail, eq⟩ := Option.bind_eq_some_iff.mp pending
    cases Option.some.inj eq
    refine .cons (fun copy => ?_) (ih tail)
    exact keep copy (operandValue_afterCopy copy (operandValue_read head) head) tail

/-- Pair each source parameter with the actual value read for it, retaining
the renamed operand for virtual parameters and projecting physical values. -/
inductive ParameterValues {slice : Slice} {profile : Profile}
    (target : EarlyMem slice profile) (base : Nat) (q : MemoryRegisters (sliceLanguage slice) profile) :
    List (Sigma (MemoryPlace EarlyTy)) → List (TypedRead slice) →
    List (sliceLanguage slice).operands.Val → List (sliceLanguage slice).operands.Val → Prop where
  | nil : ParameterValues target base q [] [] [] []
  | virtual {ty root operand params args value values physical} :
      operandValue (language := sliceLanguage slice) target base q operand = some value →
      ParameterValues target base q params args values physical →
      ParameterValues target base q (⟨ty, ⟨⟨root, []⟩, .virtual⟩⟩ :: params)
        (⟨ty, operand⟩ :: args) (value :: values) physical
  | materialized {ty place operand params args value values physical} :
      ParameterValues target base q params args values physical →
      ParameterValues target base q (⟨ty, ⟨place, .materialized⟩⟩ :: params)
        (⟨ty, operand⟩ :: args) (value :: values) (value :: physical)

private theorem copyArgumentValues_cons {target : Memory lang profile}
    {q : MemoryRegisters language profile} {base arg value args values}
    (both : CopyArgumentValues target base q (arg :: args) (value :: values)) :
    (language.operands.isCopy arg.1 = true → operandValue target base q arg.2 = some value) ∧
    CopyArgumentValues target base q args values := by
  cases both with
  | cons head tail => exact ⟨head, tail⟩

/-- Erasing virtual parameter copies from a decoded operand batch preserves
its final state and projects the values needed by the physical transfer. -/
theorem ParamsRename.projectReads {slice : Slice} {profile : Profile}
    {source target : EarlyMem slice profile} {fn base before after params args dests operands}
    {q read : MemoryRegisters (sliceLanguage slice) profile} {values}
    (rename : ParamsRename (slice := slice) before params args after dests operands)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (checked : ∀ param ∈ params, PlaceChecked source fn param.2)
    (eval : target.readOperands (language := sliceLanguage slice) (args.map (BIR.operand base)) q =
      some (values, read)) :
    ∃ physical, target.readOperands (language := sliceLanguage slice) (operands.map (BIR.operand base)) q =
      some (physical, read) ∧ ParameterValues target base read params args values physical := by
  have copies := readOperands_copyValues (language := sliceLanguage slice) eval
  induction rename generalizing q values with
  | nil =>
    cases eval
    exact ⟨[], rfl, .nil⟩
  | @virtual params args after dests operands ty root operand tail ih =>
    obtain ⟨⟨value, mid⟩, first, pending⟩ := Option.bind_eq_some_iff.mp eval
    obtain ⟨⟨suffix, _⟩, later, eq⟩ := Option.bind_eq_some_iff.mp pending
    cases Option.some.inj eq
    obtain ⟨available, rest⟩ := copyArgumentValues_cons copies
    obtain ⟨_, declared, cls, typed, _⟩ := checked _ (.head _)
    have copy := Concrete.Memory.virtualRootType_copy handoff cls declared
    rw [typed rfl] at copy
    have same : mid = q := by
      cases operand with
      | literal literal =>
        have mapped := (Memory.readLiteral_eq (language := sliceLanguage slice) target q literal).symm.trans first
        obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp mapped
        exact (Prod.mk.inj eq).2.symm
      | value reg =>
        have decoded : target.readValue (language := sliceLanguage slice) q
            (.copy (BIR.register (language := sliceLanguage slice) base reg)) = some (value, mid) := by
          change target.readValue (language := sliceLanguage slice) q
            (if (sliceLanguage slice).operands.isCopy ty then .copy (BIR.register base reg)
              else .move (BIR.register base reg)) = _ at first
          rwa [ite_eq_left copy] at first
        exact ((Memory.copyRead_iff ..).mp decoded).2.2.2
    subst mid
    obtain ⟨physical, replay, vals⟩ := ih (fun p member => checked p (.tail _ member)) later rest
    exact ⟨physical, replay, .virtual (available copy) vals⟩
  | @materialized params args after dests operands ty place operand tail ih =>
    obtain ⟨⟨value, mid⟩, first, pending⟩ := Option.bind_eq_some_iff.mp eval
    obtain ⟨⟨suffix, _⟩, later, eq⟩ := Option.bind_eq_some_iff.mp pending
    cases Option.some.inj eq
    obtain ⟨available, rest⟩ := copyArgumentValues_cons copies
    obtain ⟨physical, replay, vals⟩ := ih (fun p member => checked p (.tail _ member)) later rest
    refine ⟨value :: physical, ?_, .materialized vals⟩
    change (do
      let (v, mid) ← target.readValue (language := sliceLanguage slice) q (BIR.registerRead base operand)
      let (vs, last) ← target.readOperands (language := sliceLanguage slice) (operands.map (BIR.operand base)) mid
      pure (v :: vs, last)) = _
    with_unfolding_all rw [first]
    change (do
      let (vs, last) ← target.readOperands (language := sliceLanguage slice) (operands.map (BIR.operand base)) mid
      pure (value :: vs, last)) = _
    with_unfolding_all rw [replay]
    rfl

private theorem ParameterValues.preserve {slice : Slice} {profile : Profile}
    {target : EarlyMem slice profile} {base q next params args values physical}
    (read : ParameterValues target base q params args values physical)
    (keep : ∀ {ty} (operand : SSARead EarlyTy (sliceLoweringLanguage slice).literal ty) value,
      operandValue (language := sliceLanguage slice) target base q operand = some value →
      operandValue (language := sliceLanguage slice) target base next operand = some value) :
    ParameterValues target base next params args values physical := by
  induction read with
  | nil => exact .nil
  | virtual value _ ih => exact .virtual (keep _ _ value) ih
  | materialized _ ih => exact .materialized ih

private theorem ParamsRename.updateOther {slice : Slice} {env params args after dests values}
    (plan : ParamsRename (slice := slice) env params args after dests values)
    (root : PlaceId) (entry : TypedRead slice)
    (outside : ∀ param ∈ params, param.2.storage = .virtual → param.2.logical.root ≠ root) :
    ParamsRename (updateRho env root (some entry)) params args
      (updateRho after root (some entry)) dests values := by
  induction plan with
  | nil => exact .nil
  | @virtual params args after dests values ty written operand tail ih =>
    have separate := outside _ (.head _) rfl
    have commute : updateRho (updateRho after root (some entry)) written (some ⟨ty, operand⟩) =
        updateRho (updateRho after written (some ⟨ty, operand⟩)) root (some entry) := by
      funext key
      by_cases a : key = written <;> by_cases b : key = root <;>
        simp_all [updateRho]
    rw [← commute]
    exact .virtual (ih fun param member => outside param (.tail _ member))
  | materialized tail ih =>
    exact .materialized (ih fun param member => outside param (.tail _ member))

private theorem initialParamFrame {memory : Memory lang profile}
    {q opened : MemoryRegisters language profile} {root ceiling}
    (began : if q.live.contains root then opened = q else memory.Begins q root opened ceiling) :
    opened.frame = q.frame := by
  split at began
  · exact congrArg (fun state : MemoryRegisters language profile => state.frame) began
  · exact (beginsPoint began).2.2.1

private theorem openedPhysicalOperand {target : Memory lang profile}
    {q opened : MemoryRegisters language profile} {base ty root ceiling}
    (physical : target.classAt q.frame root = some .materialized)
    (began : if q.live.contains root then opened = q else target.Begins q root opened ceiling)
    (operand : SSARead _ lang.literal ty) :
    operandValue target base opened operand = operandValue target base q operand := by
  split at began
  · cases began; rfl
  · cases operand with
    | literal => rfl
    | value reg =>
      let other := (BIR.register (language := language) base reg).logical.root
      change target.loadValue opened (BIR.register base reg) = target.loadValue q (BIR.register base reg)
      have live (state : MemoryRegisters language profile)
          (same : state.frame = q.frame) (equal : other = root) :
          target.loadValue state (BIR.register base reg) = none := by
        letI := language.typeDecidableEq
        have cls : target.classAt state.frame other = some .materialized := by rw [same, equal, physical]
        change target.classAt state.frame ⟨base + reg.id⟩ = some .materialized at cls
        simp [Memory.loadValue, Memory.loadBacking, Memory.validPlace, BIR.register, cls]
      by_cases equal : other = root
      · rw [live _ (beginsPoint began).2.2.1 equal, live _ rfl equal]
      · obtain ⟨_, ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩⟩ := began
        all_goals
          have different : (BIR.register (language := language) base reg).logical.root ≠ root := equal
          simp [Memory.loadValue, Memory.loadBacking, Memory.validPlace, List.contains_eq_mem,
            List.mem_cons, different] <;> rfl

private theorem virtualParam_tail {ty root params}
    (unique : VirtualParamDestinations
      ((⟨ty, ⟨⟨root, []⟩, .virtual⟩⟩ : Sigma (MemoryPlace EarlyTy)) :: params)) :
    VirtualParamDestinations params ∧
      ∀ param ∈ params, param.2.storage = .virtual → param.2.logical.root ≠ root := by
  have distinct := List.nodup_cons.mp (show
    (root :: ((params.filter fun p => p.2.storage == .virtual).map (·.2.logical.root))).Nodup from unique)
  refine ⟨distinct.2, ?_⟩
  intro param member cls same
  exact distinct.1 (List.mem_map.mpr ⟨param, List.mem_filter.mpr ⟨member, by simp [cls]⟩, same⟩)

theorem normalParameterCons {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty} {place : MemoryPlace _ ty}
    {params value values ceiling}
    (writes : memory.WriteParams (⟨ty, place⟩ :: params) (value :: values) q next false ceiling) :
    ∃ started stored, (if q.live.contains place.logical.root then started = q else
      memory.Begins q place.logical.root started ceiling) ∧
      memory.Writes started place value stored ceiling ∧ memory.WriteParams params values stored next false ceiling := by
  cases writes with
  | cons began wrote later => exact ⟨_, _, began, wrote, later⟩

theorem normalParameterNil {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ceiling}
    (writes : memory.WriteParams [] [] q next false ceiling) : next = q := by
  cases writes
  rfl

private theorem virtualBeginsUnique {memory : Memory lang profile}
    {q a b : MemoryRegisters language profile} {root ceiling}
    (virtual : memory.classAt q.frame root = some .virtual)
    (left : memory.Begins q root a ceiling) (right : memory.Begins q root b ceiling) : a = b := by
  rcases left.2 with ⟨_, rfl⟩ | ⟨physical, _⟩
  · rcases right.2 with ⟨_, rfl⟩ | ⟨physical, _⟩
    · rfl
    · cases virtual.symm.trans physical
  · cases virtual.symm.trans physical

/-- A batch that only opens virtual roots has a unique outcome, including
batches that update already-live materialized roots. -/
theorem liveOrVirtualWriteParams_unique {memory : Memory lang profile}
    {q a b : MemoryRegisters language profile} {params values ceiling}
    (available : ∀ row ∈ params,
      q.live.contains row.2.logical.root = true ∨ memory.classAt q.frame row.2.logical.root = some .virtual)
    (left : memory.WriteParams params values q a false ceiling)
    (right : memory.WriteParams params values q b false ceiling) : a = b := by
  induction params generalizing q a b values with
  | nil =>
    cases left
    cases right
    rfl
  | cons row rest ih =>
    cases values with
    | nil => cases left
    | cons value values =>
      obtain ⟨leftBegin, leftStore, leftOpen, leftWrite, leftTail⟩ := normalParameterCons left
      obtain ⟨rightBegin, rightStore, rightOpen, rightWrite, rightTail⟩ := normalParameterCons right
      have sameBegin : leftBegin = rightBegin := by
        split at leftOpen
        · rename_i live
          rw [ite_eq_left live] at rightOpen
          exact leftOpen.trans rightOpen.symm
        · rename_i absent
          rw [ite_eq_right absent] at rightOpen
          exact virtualBeginsUnique ((available row (.head _)).resolve_left absent) leftOpen rightOpen
      cases sameBegin
      have sameWrite := Option.some.inj (leftWrite.2.2.1.symm.trans rightWrite.2.2.1)
      cases sameWrite
      have frame : leftBegin.frame = q.frame := by
        split at leftOpen
        · exact congrArg (fun (p : MemoryRegisters language profile) => p.frame) leftOpen
        · exact (beginsPoint leftOpen).2.2.1
      have atTail := (writesPoint leftWrite).2.2.1.trans frame
      have preservesLive : ∀ root ∈ q.live, root ∈ leftBegin.live := by
        intro root live
        split at leftOpen
        · exact leftOpen.symm ▸ live
        · rcases leftOpen.2 with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩
          all_goals exact .tail _ live
      have previous : ∀ next ∈ rest,
          leftStore.live.contains next.2.logical.root = true ∨
          memory.classAt leftStore.frame next.2.logical.root = some .virtual := by
        intro next member
        rcases available next (.tail _ member) with live | virtual
        · exact .inl (List.contains_iff_mem.mpr ((writes_preserve_live leftWrite).symm ▸
            preservesLive _ (List.contains_iff_mem.mp live)))
        · exact .inr (atTail.symm ▸ virtual)
      exact ih previous leftTail rightTail

theorem liveOrVirtualParamOutcome_unique {memory : Memory lang profile}
    {q a b : MemoryRegisters language profile} {params values mode}
    (available : ∀ row ∈ params,
      q.live.contains row.2.logical.root = true ∨ memory.classAt q.frame row.2.logical.root = some .virtual)
    (left : memory.ParamOutcome params values q a false)
    (right : memory.ParamOutcome params values q b mode) : mode = false ∧ a = b := by
  cases mode with
  | false => exact ⟨rfl, liveOrVirtualWriteParams_unique available left right⟩
  | true =>
    have fits := paramSpace_of_live_or_virtual (target := memory) (q := q) (params := params)
      (fun row member => (available row member).imp List.contains_iff_mem.mp id)
    exact (fits.not_exhausted right).elim

theorem virtualParamOutcome_unique {memory : Memory lang profile}
    {q a b : MemoryRegisters language profile} {params values mode}
    (virtual : ∀ row ∈ params, memory.classAt q.frame row.2.logical.root = some .virtual)
    (left : memory.ParamOutcome params values q a false)
    (right : memory.ParamOutcome params values q b mode) : mode = false ∧ a = b :=
  liveOrVirtualParamOutcome_unique (fun row member => .inr (virtual row member)) left right

/-- Replay a committed mixed parameter batch, leaving virtual parameters
represented by their copied argument operands at the actual stored target state. -/
theorem ParamsRename.writeNormal {slice : Slice} {profile : Profile}
    {source target : EarlyMem slice profile} {base before after params args dests operands values physical ceiling}
    {p q next : MemoryRegisters (sliceLanguage slice) profile}
    (rename : ParamsRename (slice := slice) before params args after dests operands)
    (unique : VirtualParamDestinations params)
    (point : InstructionPoint (language := sliceLanguage slice) source target base before p q)
    (read : ParameterValues target base q params args values physical)
    (writes : source.WriteParams (language := sliceLanguage slice) params values p next false ceiling) :
    ∃ done, target.WriteParams (language := sliceLanguage slice)
      (dests.map fun dst => ⟨dst.1, ⟨dst.2, .materialized⟩⟩) physical q done false ceiling ∧
      InstructionPoint (language := sliceLanguage slice) source target base after next done := by
  induction params generalizing before after args dests operands values physical p q with
  | nil =>
    cases rename
    cases read
    cases normalParameterNil writes
    exact ⟨q, .nil _, point⟩
  | cons param params ih =>
    cases rename with
    | @virtual _ _ _ _ _ ty root operand tail =>
      cases read with
      | virtual loaded rest =>
        obtain ⟨started, stored, began, wrote, later⟩ := normalParameterCons writes
        have cls := (write_tracked wrote).choose_spec.2
        have openFrame := initialParamFrame began
        have virtual : source.classAt (language := sliceLanguage slice) p.frame root = some .virtual :=
          openFrame ▸ cls
        have opened : InstructionPoint (language := sliceLanguage slice) source target base before started q := by
          split at began
          · exact began.symm ▸ point
          · exact point.afterVirtualBegin virtual began
        have updated : InstructionPoint (language := sliceLanguage slice) source target base
            (updateRho before root (some ⟨ty, operand⟩)) stored q :=
          ⟨opened.toInstructionBacking.afterVirtualWrite wrote, opened.virtual.afterTransfer loaded wrote⟩
        obtain ⟨distinct, outside⟩ := virtualParam_tail unique
        exact ih (ParamsRename.updateOther tail root ⟨ty, operand⟩ outside) distinct updated rest later
    | @materialized _ _ _ _ _ ty place operand tail =>
      cases read with
      | materialized rest =>
        obtain ⟨started, stored, began, wrote, later⟩ := normalParameterCons writes
        have openFrame := initialParamFrame began
        obtain ⟨rootTy, declared, cls⟩ := write_tracked wrote
        have tracked : ∃ t, source.rootType (language := sliceLanguage slice) p.frame place.root = some t ∧
            source.classAt (language := sliceLanguage slice) p.frame place.root = some .materialized :=
          ⟨rootTy, openFrame ▸ declared, openFrame ▸ cls⟩
        have targetClass := (point.metadata.classes q.frame place.root (point.frame ▸ tracked)).trans
          (point.frame ▸ tracked.choose_spec.2)
        obtain ⟨opened, opens, current⟩ : ∃ opened,
            (if q.live.contains place.root then opened = q else target.Begins q place.root opened ceiling) ∧
            InstructionPoint (language := sliceLanguage slice) source target base before started opened := by
          have live := (point.backing _ tracked).live
          by_cases present : q.live.contains place.root = true
          · rw [live, ite_eq_left present] at began
            exact ⟨q, ite_eq_left present |>.symm ▸ rfl, began.symm ▸ point⟩
          · rw [live, ite_eq_right present] at began
            obtain ⟨opened, opens, related⟩ := point.afterMaterializedBegin tracked began
            exact ⟨opened, ite_eq_right present |>.symm ▸ opens, related⟩
        obtain ⟨saved, targetWrite, related⟩ := current.afterMaterializedWrite wrote
        have keep {t} (op : SSARead EarlyTy (sliceLoweringLanguage slice).literal t) (v)
            (loaded : operandValue (language := sliceLanguage slice) target base q op = some v) :
            operandValue (language := sliceLanguage slice) target base saved op = some v := by
          have openedValue := (openedPhysicalOperand (base := base) targetClass opens op).trans loaded
          cases op with
          | literal => exact openedValue
          | value reg =>
            change target.loadValue (language := sliceLanguage slice) opened (BIR.register base reg) = _ at openedValue
            exact (virtualLoad_afterMaterializedWrite (language := sliceLanguage slice) (readTy := t)
              (root := (BIR.register (language := sliceLanguage slice) base reg).logical.root) targetWrite).trans openedValue
        obtain ⟨done, targetTail, final⟩ := ih tail (show VirtualParamDestinations params from unique)
          related (rest.preserve keep) later
        exact ⟨done, .cons opens targetWrite targetTail, final⟩

/-- Source parameter runs with different physical placements agree on
the state used to authorize virtual parameter writes. -/
private structure ParamReplay (original actual : MemoryRegisters language profile) : Prop where
  frame : original.frame = actual.frame
  live : original.live = actual.live
  initialized : original.initialized = actual.initialized
  fields : original.movedFields = actual.movedFields
  originalAddress : original.addressIds = []
  actualAddress : actual.addressIds = []
  owners : original.ownership = actual.ownership
  supply : original.nextAddressId = actual.nextAddressId

private theorem ParamReplay.afterOpen {memory : Memory lang profile}
    {p q opened opened' : MemoryRegisters language profile} {root ceiling ceiling'}
    (same : ParamReplay p q)
    (left : if p.live.contains root then opened = p else memory.Begins p root opened ceiling)
    (right : if q.live.contains root then opened' = q else memory.Begins q root opened' ceiling') :
    ParamReplay opened opened' := by
  rw [← same.live] at right
  split at left
  · rename_i present
    rw [ite_eq_left present] at right
    subst opened
    subst opened'
    exact same
  · rename_i absent
    rw [ite_eq_right absent] at right
    rw [begins_shape left, begins_shape right]
    exact ⟨same.frame, congrArg (root :: ·) same.live, same.initialized, same.fields,
      same.originalAddress, same.actualAddress, same.owners, same.supply⟩

private theorem ParamReplay.afterWrite {memory : Memory lang profile}
    {p q saved saved' : MemoryRegisters language profile} {ty} {dst : MemoryPlace _ ty}
    {value ceiling ceiling'}
    (same : ParamReplay p q)
    (whole : dst.storage = .virtual → dst.logical.path = [])
    (left : memory.Writes p dst value saved ceiling)
    (right : memory.Writes q dst value saved' ceiling') :
    ParamReplay saved saved' := by
  obtain ⟨leftAddr, leftSupply, leftOwn, leftFields⟩ :=
    Writes.parameterBookkeeping left whole same.originalAddress
  obtain ⟨rightAddr, rightSupply, rightOwn, rightFields⟩ :=
    Writes.parameterBookkeeping right whole same.actualAddress
  refine ⟨(writesPoint left).2.2.1.trans (same.frame.trans (writesPoint right).2.2.1.symm),
    (writes_preserve_live left).trans (same.live.trans (writes_preserve_live right).symm),
    ?_, ?_, leftAddr, rightAddr, leftOwn.trans (same.owners.trans rightOwn.symm),
    leftSupply.trans (same.supply.trans rightSupply.symm)⟩
  · rw [write_initialized left, write_initialized right, same.initialized]
  · rw [leftFields, rightFields, same.fields]

private theorem reflectNormalAux {slice : Slice} {profile : Profile}
    {source target : EarlyMem slice profile} {base before after params args dests operands values physical
      originalCeiling ceiling}
    {reference p q template done : MemoryRegisters (sliceLanguage slice) profile}
    (rename : ParamsRename (slice := slice) before params args after dests operands)
    (unique : VirtualParamDestinations params)
    (checked : ∀ row ∈ params, PlaceChecked source p.frame row.2)
    (point : InstructionPoint source target base before p q)
    (read : ParameterValues target base q params args values physical)
    (same : ParamReplay reference p)
    (valid : source.WriteParams params values reference template false originalCeiling)
    (writes : target.WriteParams
      (dests.map fun dst => ⟨dst.1, ⟨dst.2, .materialized⟩⟩) physical q done false ceiling) :
    ∃ next, source.WriteParams params values p next false ceiling ∧
      InstructionPoint source target base after next done := by
  induction params generalizing before after args dests operands values physical reference p q template done with
  | nil =>
    cases rename
    cases read
    cases normalParameterNil writes
    exact ⟨p, .nil _, point⟩
  | cons param params ih =>
    cases rename with
    | @virtual _ _ _ _ _ ty root operand tail =>
      cases read with
      | virtual loaded rest =>
        rename_i value _
        obtain ⟨originalOpen, originalSaved, originalBegin, originalWrite, originalTail⟩ :=
          normalParameterCons valid
        have cls : source.classAt p.frame root = some .virtual := (checked _ (.head _)).choose_spec.2.1
        obtain ⟨opened, begins, aligned⟩ :
          ∃ opened, (if p.live.contains root then opened = p else source.Begins p root opened ceiling) ∧
            InstructionPoint source target base before opened q := by
          by_cases live : p.live.contains root = true
          · exact ⟨p, by rw [ite_eq_left live], point⟩
          · have step : source.Begins p root {p with live := root :: p.live} ceiling :=
              ⟨fun member => live (List.contains_iff_mem.mpr member), .inl ⟨cls, rfl⟩⟩
            exact ⟨_, by rw [ite_eq_right live]; exact step, point.afterVirtualBegin cls step⟩
        have openSame := same.afterOpen originalBegin begins
        obtain ⟨owners, ready⟩ := VirtualRootReady.ofWrites originalWrite
        have openFrame := initialParamFrame begins
        have ready' := ready.relocateHeap (ceiling := ceiling) openSame.originalAddress openSame.actualAddress
          openSame.fields (aligned.sourceDetached root (openFrame.symm ▸ cls)) openSame.frame
          openSame.owners openSame.supply (congrArg (fun xs : List PlaceId => xs.contains root)
            openSame.initialized) (openSame.live ▸ write_live originalWrite)
        have wrote := ready'.writes value
        have updated : InstructionPoint source target base
            (updateRho before root (some ⟨ty, operand⟩)) (storeVirtualRoot opened root ty value owners) q :=
          ⟨aligned.toInstructionBacking.afterVirtualWrite wrote, aligned.virtual.afterTransfer loaded wrote⟩
        have storedFrame := (writesPoint wrote).2.2.1.trans openFrame
        obtain ⟨distinct, outside⟩ := virtualParam_tail unique
        obtain ⟨next, later, final⟩ := ih (ParamsRename.updateOther tail root ⟨ty, operand⟩ outside)
          distinct (fun row member => storedFrame.symm ▸ checked row (.tail _ member)) updated rest
          (openSame.afterWrite (fun _ => rfl) originalWrite wrote) originalTail writes
        exact ⟨next, .cons begins wrote later, final⟩
    | @materialized _ _ _ _ _ ty place operand tail =>
      cases read with
      | materialized rest =>
        obtain ⟨originalOpen, originalSaved, originalBegin, originalWrite, originalTail⟩ :=
          normalParameterCons valid
        obtain ⟨targetOpen, targetSaved, targetBegin, targetWrite, targetTail⟩ :=
          normalParameterCons writes
        obtain ⟨rootTy, typed, cls, _, _⟩ := checked _ (.head _)
        have tracked : ∃ t, source.rootType p.frame place.root = some t ∧
            source.classAt p.frame place.root = some .materialized := ⟨rootTy, typed, cls⟩
        change (if q.live.contains place.root then targetOpen = q
          else target.Begins q place.root targetOpen ceiling) at targetBegin
        have live := (point.backing place.root tracked).live
        obtain ⟨opened, begins, aligned⟩ :
          ∃ opened, (if p.live.contains place.root then opened = p else source.Begins p place.root opened ceiling) ∧
            InstructionPoint source target base before opened targetOpen := by
          by_cases present : p.live.contains place.root = true
          · rw [← live, ite_eq_left present] at targetBegin
            subst targetOpen
            exact ⟨p, by rw [ite_eq_left present], point⟩
          · rw [← live, ite_eq_right present] at targetBegin
            obtain ⟨opened, actual, related⟩ := point.reflectMaterializedBegin tracked targetBegin
            exact ⟨opened, by rw [ite_eq_right present]; exact actual, related⟩
        have openFrame := initialParamFrame begins
        obtain ⟨saved, actualWrite, related⟩ := aligned.reflectMaterializedWrite
          (openFrame.symm ▸ tracked) targetWrite
        have targetClass := (point.metadata.classes q.frame place.root (point.frame ▸ tracked)).trans
          (point.frame ▸ cls)
        have keep {t} (op : SSARead EarlyTy (sliceLoweringLanguage slice).literal t) (v)
            (loaded : operandValue (language := sliceLanguage slice) target base q op = some v) :
            operandValue (language := sliceLanguage slice) target base targetSaved op = some v := by
          have openedValue := (openedPhysicalOperand (base := base) targetClass targetBegin op).trans loaded
          cases op with
          | literal => exact openedValue
          | value reg =>
            change target.loadValue (language := sliceLanguage slice) targetOpen (BIR.register base reg) =
              _ at openedValue
            exact (virtualLoad_afterMaterializedWrite (language := sliceLanguage slice) (readTy := t)
              (root := (BIR.register (language := sliceLanguage slice) base reg).logical.root) targetWrite).trans openedValue
        have storedFrame := (writesPoint actualWrite).2.2.1.trans openFrame
        obtain ⟨next, later, final⟩ := ih tail (show VirtualParamDestinations params from unique)
          (fun row member => storedFrame.symm ▸ checked row (.tail _ member)) related (rest.preserve keep)
          ((same.afterOpen originalBegin begins).afterWrite (fun impossible => StorageClass.noConfusion impossible) originalWrite actualWrite) originalTail targetTail
        exact ⟨next, .cons begins actualWrite later, final⟩

/-- Replay a source batch at the actual target placements. A source batch
at any ceiling supplies virtual write authorization, including when the
whole source step provided its validation path via an exhausted outcome. -/
theorem ParamsRename.reflectNormal {slice : Slice} {profile : Profile}
    {source target : EarlyMem slice profile} {base before after params args dests operands values physical
      originalCeiling ceiling}
    {p q template done : MemoryRegisters (sliceLanguage slice) profile}
    (rename : ParamsRename (slice := slice) before params args after dests operands)
    (unique : VirtualParamDestinations params)
    (checked : ∀ row ∈ params, PlaceChecked source p.frame row.2)
    (point : InstructionPoint source target base before p q)
    (read : ParameterValues target base q params args values physical)
    (valid : source.WriteParams params values p template false originalCeiling)
    (writes : target.WriteParams
      (dests.map fun dst => ⟨dst.1, ⟨dst.2, .materialized⟩⟩) physical q done false ceiling) :
    ∃ next, source.WriteParams params values p next false ceiling ∧
      InstructionPoint source target base after next done :=
  reflectNormalAux rename unique checked point read
    ⟨rfl, rfl, rfl, rfl, point.sourceUnaddressed.1, point.sourceUnaddressed.1, rfl, rfl⟩ valid writes

private theorem ParamsRename.freshLayouts {slice : Slice} {profile : Profile}
    {source target : EarlyMem slice profile} {fn before params args after dests operands}
    (rename : ParamsRename (slice := slice) before params args after dests operands)
    (metadata : PlacementMetadata (language := sliceLanguage slice) target source (fun f root =>
      ∃ ty, source.rootType (language := sliceLanguage slice) f root = some ty ∧
      source.classAt (language := sliceLanguage slice) f root = some .materialized))
    (checked : ∀ p ∈ params, PlaceChecked source fn p.2)
    {left right : List PlaceId}
    (agree : ∀ root, (∃ ty, source.rootType (language := sliceLanguage slice) fn root = some ty ∧
      source.classAt (language := sliceLanguage slice) fn root = some .materialized) →
      (root ∈ left ↔ root ∈ right)) :
    source.freshLayoutsFrom (language := sliceLanguage slice) fn left (params.map (·.2.logical.root)) =
      target.freshLayoutsFrom (language := sliceLanguage slice) fn right (dests.map (·.2.root)) := by
  induction rename generalizing left right with
  | nil => rfl
  | @virtual params args after dests operands ty root operand tail ih =>
    obtain ⟨_, _, virtual, _, _⟩ := checked _ (.head _)
    have rest := fun p member => checked p (.tail _ member)
    change source.freshLayoutsFrom (language := sliceLanguage slice) fn left
      (root :: params.map (·.2.logical.root)) = _
    simp only [Memory.freshLayoutsFrom]
    split
    · exact ih rest agree
    · rw [ite_eq_right (fun cls => by cases virtual.symm.trans cls)]
      exact ih rest (fun other cls => by
        have apart : other ≠ root := fun eq => by cases eq; cases virtual.symm.trans cls.choose_spec.2
        simpa only [List.mem_cons, apart, false_or] using agree other cls)
  | @materialized params args after dests operands ty place operand tail ih =>
    obtain ⟨rootTy, declared, physical, _, _⟩ := checked _ (.head _)
    change source.classAt (language := sliceLanguage slice) fn place.root = some .materialized at physical
    have sameClass := (metadata.classes fn place.root ⟨rootTy, declared, physical⟩).trans physical
    have rest := fun p member => checked p (.tail _ member)
    have live := agree _ ⟨rootTy, declared, physical⟩
    change source.freshLayoutsFrom (language := sliceLanguage slice) fn left
      (place.root :: params.map (·.2.logical.root)) =
      target.freshLayoutsFrom (language := sliceLanguage slice) fn right
        (place.root :: dests.map (·.2.root))
    simp only [Memory.freshLayoutsFrom, physical, sameClass, ite_true, metadata.layoutAt]
    by_cases member : place.root ∈ left
    · simp only [member, live.mp member, ite_true]
      exact ih rest agree
    · have absent : place.root ∉ right := fun present => member (live.mpr present)
      simp only [member, absent, ite_false]
      have sameTail := ih rest (left := place.root :: left) (right := place.root :: right)
        (fun r cls => by simp only [List.mem_cons, agree r cls])
      rw [sameTail]

private theorem ParamsRename.paramSpaceFits_iff {slice : Slice} {profile : Profile}
    {source target : EarlyMem slice profile} {base before after params args dests operands}
    {p q : MemoryRegisters (sliceLanguage slice) profile}
    (rename : ParamsRename (slice := slice) before params args after dests operands)
    (checked : ∀ row ∈ params, PlaceChecked source p.frame row.2)
    (point : InstructionPoint source target base before p q) :
    source.ParamSpaceFits params p ↔ target.ParamSpaceFits
      (dests.map fun dst => ⟨dst.1, ⟨dst.2, .materialized⟩⟩) q := by
  unfold Memory.ParamSpaceFits Memory.freshLayouts
  rw [← point.frame, ← point.sharedBytes]
  have layouts := ParamsRename.freshLayouts (left := p.live) (right := q.live)
    rename point.metadata checked fun root tracked => by
    have live := (point.backing root tracked).live
    rw [← List.contains_iff_mem, ← List.contains_iff_mem, live]
  simp only [List.map_map]
  exact Iff.of_eq (congrArg (fun ls => Memory.ReservationsFit profile.memoryTarget
    profile.memoryTarget.addressCeiling ls p.bytes) layouts)

/-- Reflect an actual physical parameter phase, using the source's whole
transfer outcome to obtain the authorization path for virtual parameters. -/
theorem ParamsRename.reflectOutcome {slice : Slice} {profile : Profile}
    {source target : EarlyMem slice profile} {base before after params args dests operands values physical}
    {p q template done : MemoryRegisters (sliceLanguage slice) profile} {mode actualMode}
    (rename : ParamsRename (slice := slice) before params args after dests operands)
    (unique : VirtualParamDestinations params)
    (checked : ∀ row ∈ params, PlaceChecked source p.frame row.2)
    (point : InstructionPoint source target base before p q)
    (read : ParameterValues target base q params args values physical)
    (layouts : source.LayoutsWF)
    (progress : source.ParamOutcome params values p template mode)
    (actual : target.ParamOutcome
      (dests.map fun dst => ⟨dst.1, ⟨dst.2, .materialized⟩⟩) physical q done actualMode) :
    ∃ next, source.ParamOutcome params values p next actualMode ∧
      (actualMode = false → InstructionPoint source target base after next done) := by
  cases actualMode with
  | false =>
    obtain ⟨ceiling, original, valid⟩ : ∃ ceiling original, source.WriteParams params values
        p original false ceiling := by
      cases mode with
      | false => exact ⟨_, template, progress⟩
      | true => exact ⟨_, progress.2.1.2.choose, progress.2.1.2.choose_spec⟩
    obtain ⟨next, wrote, matched⟩ := ParamsRename.reflectNormal rename unique checked point read valid actual
    exact ⟨next, wrote, fun _ => matched⟩
  | true =>
    have noSpace := fun fits => actual.2.2 ((ParamsRename.paramSpaceFits_iff rename checked point).mp fits)
    have valid : source.ParamsValid params values p := by
      cases mode with
      | true => exact progress.2.1
      | false =>
        have checkpoint := (point.metadata.symm.sharedCheckpoint point.frame point.sharedRanges
          point.sharedBytes).mpr actual.2.1.1
        have physical : source.TransferCheckpoint p profile.memoryTarget.addressCeiling :=
          checkpoint.atCeiling (Nat.min_le_left ..)
        exact Memory.ParamsValid.at_bound layouts ⟨physical, template, progress⟩
    exact ⟨p, valid.exhausted_of_no_space noSpace, nofun⟩

/-- A rejected mixed transfer yields the same physical reservation failure
after virtual parameters are erased. Validation is replayed at the common
widened ceiling before constructing the target exhaustion outcome. -/
theorem ParamsRename.writeExhausted {slice : Slice} {profile : Profile}
    {source target : EarlyMem slice profile} {base before after params args dests operands values physical}
    {p q failed : MemoryRegisters (sliceLanguage slice) profile}
    (rename : ParamsRename (slice := slice) before params args after dests operands)
    (unique : VirtualParamDestinations params)
    (checked : ∀ row ∈ params, PlaceChecked source p.frame row.2)
    (point : InstructionPoint (language := sliceLanguage slice) source target base before p q)
    (read : ParameterValues target base q params args values physical)
    (sourceFailure : source.ParamOutcome (language := sliceLanguage slice) params values p failed true) :
    target.ParamOutcome (language := sliceLanguage slice)
      (dests.map fun dst => ⟨dst.1, ⟨dst.2, .materialized⟩⟩) physical q q true := by
  let writes := dests.map fun dst => (⟨dst.1, ⟨dst.2, .materialized⟩⟩ : Sigma (MemoryPlace EarlyTy))
  have roots : (writes.map (·.2.logical.root)) = dests.map (·.2.root) := List.map_map
  have layoutEq : source.freshLayouts (language := sliceLanguage slice) p (params.map (·.2.logical.root)) =
      target.freshLayouts (language := sliceLanguage slice) q (writes.map (·.2.logical.root)) := by
    unfold Memory.freshLayouts
    rw [← point.frame, roots]
    exact ParamsRename.freshLayouts rename point.metadata checked fun root tracked => by
      have live := (point.backing root tracked).live
      rw [← List.contains_iff_mem, ← List.contains_iff_mem, live]
  have unavailable : ¬ target.ParamSpaceFits (language := sliceLanguage slice) writes q := by
    intro fits
    apply sourceFailure.2.2
    let reserve := Memory.ReservationsFit profile.memoryTarget profile.memoryTarget.addressCeiling
    exact ((congrArg (fun ls => reserve ls p.bytes) layoutEq).trans
      (congrArg (reserve _) point.sharedBytes)).mpr fits
  obtain ⟨checkpoint, hypothetical, valid⟩ := sourceFailure.2.1
  obtain ⟨saved, successful, _⟩ := ParamsRename.writeNormal rename unique point read valid
  have targetCheckpoint := (point.metadata.symm.sharedCheckpoint point.frame point.sharedRanges
    point.sharedBytes).mp checkpoint
  have ceiling : source.transferCeiling (language := sliceLanguage slice) p (params.map (·.2.logical.root)) =
      target.transferCeiling (language := sliceLanguage slice) q (writes.map (·.2.logical.root)) := by
    unfold Memory.transferCeiling
    exact congrArg (fun ls => profile.memoryTarget.addressCeiling + 1 +
      (ls.map fun l : Layout => (l.align - 1) + l.size).sum) layoutEq
  exact Memory.ParamsValid.exhausted_of_no_space ⟨ceiling ▸ targetCheckpoint, saved, ceiling ▸ successful⟩ unavailable

end Concrete.Memory.SSARenaming
