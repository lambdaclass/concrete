import Concrete.Memory.SSARenamingSim.Frames
import ConcreteSpec.Proofs.Own

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem freshOwnerView {memory : Memory lang profile}
    {q : MemoryRegisters language profile} {root : PlaceId} {ty : language.operands.Ty} {status}
    (detached : AList.lookup q.addressIds root = none) (bounded : Own.OwnIdsBounded q.ownership) :
    let view := memory.ownerView q root ty status
    ∃ x, Own.slot view.1 view.2 = some x ∧ x.status = status ∧
      x.desc.copy = language.operands.isCopy ty ∧
      x.desc.mutable = ((AList.lookup memory.mutableLocals q.frame).getD []).contains root ∧
      ∀ loan ∈ view.1.loans, loan.root ≠ view.2 := by
  let id : Hybrid.Place := ⟨max q.nextAddressId q.ownership.nextPlace⟩
  have fresh : Own.slot q.ownership id = none := by
    apply List.find?_eq_none.mpr
    intro x member
    intro equal
    have eq := eq_of_beq equal
    have lt := bounded.1 x member
    rw [eq] at lt
    exact (Nat.not_lt_of_ge (Nat.le_max_right _ _)) lt
  dsimp only
  unfold Memory.ownerView
  rw [detached]
  dsimp only [Option.getD_none]
  rw [show Own.slot q.ownership ⟨max q.nextAddressId q.ownership.nextPlace⟩ = none from fresh]
  change ∃ x, Own.slot _ id = some x ∧ _
  let x : Own.Slot := ⟨id, 0, ⟨(language.scalarType ty).getD .unit,
    language.operands.isCopy ty, ((AList.lookup memory.mutableLocals q.frame).getD []).contains root⟩,
    status⟩
  refine ⟨x, ?_, rfl, rfl, rfl, ?_⟩
  · simp [Own.slot, x, id]
  · intro loan member eq
    have lt := bounded.2 loan member
    rw [eq] at lt
    exact (Nat.not_lt_of_ge (Nat.le_max_right _ _)) lt

/-- A value at a virtual, unaddressed register can be read using its
implicit owner slot. The owner identity comes from the bounded supply. -/
theorem registerRead_of_value {target : Memory lang profile} {base q ty value}
    {operand : SSARead language.operands.Ty lang.literal ty}
    (plain : q.addressIds = []) (bounded : Own.OwnIdsBounded q.ownership)
    (haveValue : operandValue target base q operand = some value) :
    ∃ next, target.readValue q (BIR.registerRead base operand) = some (value, next) := by
  cases operand with
  | literal literal =>
    exact ⟨q, (Memory.readLiteral_eq target q literal).trans
      (congrArg (Option.map (fun v => (v, q))) haveValue)⟩
  | value reg =>
    let dst := BIR.register (language := language) base reg
    let view := target.ownerView q dst.logical.root ty .owned
    obtain ⟨slot, existsSlot, status, copyType, _, noLoans⟩ :=
      freshOwnerView (memory := target) (q := q) (root := dst.logical.root) (ty := ty)
        (status := .owned) (by rw [plain]; rfl) bounded
    change target.loadValue q dst = some value at haveValue
    unfold BIR.registerRead
    split
    · rename_i copy
      have access : Own.ownerAccess view.1 view.2 .shared = true := by
        unfold Own.ownerAccess
        change (Own.slot view.1 view.2).any _ = true
        rw [existsSlot]
        simp only [Option.any_some, status, beq_self_eq_true, Bool.true_or, Bool.true_and]
        apply List.all_eq_true.mpr
        intro loan member
        exact by
          have different : loan.root ≠ view.2 := noLoans loan member
          simp [different]
      exact ⟨q, (Memory.copyRead_iff ..).mpr ⟨copy, access, haveValue, rfl⟩⟩
    · rename_i noncopy
      have loans : view.1.loans.any (·.root == view.2) = false := by
        apply List.any_eq_false.mpr
        intro loan member
        exact fun equal => noLoans loan member (eq_of_beq equal)
      have move : (Own.move view.1 view.2).isSome = true := by
        unfold Own.move
        change ((Own.slot view.1 view.2).bind _).isSome = true
        rw [existsSlot]
        simp [status, copyType, noncopy, loans]
      obtain ⟨⟨actual, next⟩, read⟩ := Option.isSome_iff_exists.mp
        ((Memory.moveRead_iff target q dst).mpr ⟨move, by rw [haveValue]; rfl⟩)
      have actualValue := operandValue_read (m := target) (base := base)
        (arg := .value reg) (show target.readValue q (BIR.registerRead base (.value reg)) =
          some (actual, next) from by simpa [BIR.registerRead, noncopy] using read)
      exact ⟨next, (Option.some.inj (actualValue.symm.trans (show operandValue target base q (.value reg) = some value from haveValue))) ▸ read⟩

/-- A virtual definition needs an existing declared register at the write,
and any previous value must have been consumed or be Copy. -/
theorem virtualRootReady_of_register {target : Memory lang profile}
    {q : MemoryRegisters language profile} {ty : language.operands.Ty} {root : PlaceId}
    (declared : target.rootType q.frame root = some ty)
    (classified : target.classAt q.frame root = some .virtual)
    (mutable : ((AList.lookup target.mutableLocals q.frame).getD []).contains root = true)
    (live : q.live.contains root = true)
    (detached : VirtualRootDetached q root)
    (bounded : Own.OwnIdsBounded q.ownership)
    (available : q.initialized.contains root = true → language.operands.isCopy ty = true) :
    ∃ owners, VirtualRootReady target q (ty := ty) root owners := by
  let place : MemoryPlace language.operands.Ty ty := ⟨⟨root, []⟩, .virtual⟩
  have noMoved : ∀ predicate : List FieldId → Bool,
      (q.movedFields.any fun row => row.1 == root && predicate row.2) = false := by
    intro predicate
    apply List.any_eq_false.mpr
    intro row member
    simp [beq_false_of_ne (detached.fields row member)]
  have unmarked : Memory.initializedAt q root [] = q.initialized.contains root := by
    simp only [Memory.initializedAt, noMoved, Bool.not_false, Bool.and_true]
  have noRemainder (allowCopy : Bool) :
      target.discardRemainder q place allowCopy profile.memoryTarget.addressCeiling = false := by
    unfold Memory.discardRemainder
    have empty : (q.movedFields.filterMap fun row =>
        if row.1 == root && ([] : List FieldId).isPrefixOf row.2 then some row.2 else none) = [] := by
      apply List.filterMap_eq_nil_iff.mpr
      intro row member
      simp [beq_false_of_ne (detached.fields row member)]
    change Bool.and (!(q.movedFields.filterMap fun row =>
      if row.1 == root && ([] : List FieldId).isPrefixOf row.2 then some row.2 else none).isEmpty) _ = false
    rw [empty]
    rfl
  let status := if !q.initialized.contains root then Own.Status.moved else Own.Status.owned
  have viewEq : target.writeOwnerView q place = target.ownerView q root ty status := by
    unfold Memory.writeOwnerView
    rw [noRemainder false]
    change target.ownerView q root ty
      (if (!q.initialized.contains root || (q.movedFields.any fun row => row.1 == root && row.2.isPrefixOf []) ||
        false) then .moved else .owned) = _
    rw [noMoved (fun path => path.isPrefixOf []), Bool.or_false, Bool.or_false]
  obtain ⟨slot, selected, stat, copy, writable, noLoans⟩ :=
    freshOwnerView (memory := target) (ty := ty) (status := status) detached.address bounded
  have accept : slot.status = .moved ∨ (slot.desc.copy = true ∧ slot.desc.mutable = true) := by
    rw [stat, copy, writable, mutable]
    by_cases initialized : q.initialized.contains root = true
    · exact .inr ⟨available initialized, rfl⟩
    · left
      simp only [status, Bool.eq_false_iff.mpr initialized, Bool.not_false, ite_true]
  obtain ⟨owners, authorization⟩ := Own.reinitialize_progress _ _ slot selected accept noLoans
  refine ⟨owners, ⟨?_, live, ?_, ?_, ?_⟩⟩
  · simp [Memory.validPlace, classified, declared]
  · unfold Memory.mayInitialize
    change (if !q.initialized.contains root then true else if Memory.initializedAt q root [] then true else _) = true
    rw [unmarked]
    cases q.initialized.contains root <;> rfl
  · unfold Memory.authorizeWrite
    rw [viewEq, noRemainder]
    exact authorization
  · rw [unmarked]
    exact available

theorem registerType_of_def {ssa : SSA lang profile} {fn locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    (unique : ((graphDefs graph).map (·.2.id)).Nodup)
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) :
    (ssa.regView (language := language)).metaView.rootType fn
      (BIR.register (graphBase locals graph) reg).logical.root = some ty := by
  let base := graphBase locals graph
  let root := (BIR.register (language := language) base reg).logical.root
  have keyUnique : (List.map Prod.fst (registerDecls base graph)).Nodup := by
    have other : (((graphDefs graph).map (·.2.id)).map (fun i => (⟨base + i⟩ : PlaceId))).Nodup :=
      List.Pairwise.map (fun i => (⟨base + i⟩ : PlaceId))
      (fun a b neq eq => neq (Nat.add_left_cancel (PlaceId.mk.inj eq))) unique
    rw [List.map_map] at other
    rw [registerDecls, List.map_map]
    exact other
  rw [registerType_at found, AList.lookup_append]
  have noLocal : AList.lookup locals root = none := by
    cases e : AList.lookup locals root with
    | none => rfl
    | some t =>
      have lt := local_lt_graphBase (g := graph) (AList.lookup_mem e)
      change base + reg.id < base at lt
      omega
  rw [noLocal]
  exact AList.lookup_of_mem keyUnique (List.mem_map_of_mem defined)

private def extendMutable (table : AList FnId (List PlaceId)) (fn : FnId)
    (registers : LocalTypes language.operands.Ty) : AList FnId (List PlaceId) :=
  if registers.isEmpty then table
  else (fn, List.map Prod.fst registers ++ (AList.lookup table fn).getD []) :: AList.erase table fn

private theorem mem_extendMutable {table : AList FnId (List PlaceId)}
    {fn entry : FnId} {registers : LocalTypes language.operands.Ty} {root : PlaceId}
    (existing : root ∈ (AList.lookup table fn).getD [] ∨
      (entry = fn ∧ root ∈ List.map Prod.fst registers)) :
    root ∈ (AList.lookup (extendMutable table entry registers) fn).getD [] := by
  rcases existing with old | ⟨rfl, added⟩
  · unfold extendMutable
    split
    · exact old
    · by_cases same : entry = fn
      · subst entry
        simp [AList.lookup_cons, old]
      · simpa [AList.lookup_cons, AList.lookup_erase, same, Ne.symm same] using old
  · have nonempty : registers.isEmpty = false := by
      cases registers with
      | nil => cases added
      | cons => rfl
    simp [extendMutable, nonempty, AList.lookup_cons, added]

theorem registerMutable_of_def {ssa : SSA lang profile} {fn locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) :
    (((ssa.regView (language := language)).metaView.mutableLocals.lookup fn).getD []).contains
      (BIR.register (graphBase locals graph) reg).logical.root = true := by
  let root := (BIR.register (language := language) (graphBase locals graph) reg).logical.root
  let registerRow (row : FnId × (LocalTypes language.operands.Ty × SSAGraph lang)) :=
    (row.1, registerDecls (graphBase row.2.1 row.2.2) row.2.2)
  let step := fun (table : AList FnId (List PlaceId)) (entry : FnId × LocalTypes language.operands.Ty) =>
    extendMutable table entry.1 entry.2
  have preserves (entries : List (FnId × LocalTypes language.operands.Ty))
      (table : AList FnId (List PlaceId)) (old : root ∈ (AList.lookup table fn).getD []) :
      root ∈ (AList.lookup (entries.foldl step table) fn).getD [] := by
    induction entries generalizing table with
    | nil => exact old
    | cons row rest ih => exact ih _ (mem_extendMutable (.inl old))
  have inserted (entries : List (FnId × LocalTypes language.operands.Ty))
      (table : AList FnId (List PlaceId)) (registers : LocalTypes language.operands.Ty)
      (entry : (fn, registers) ∈ entries) (member : root ∈ List.map Prod.fst registers) :
      root ∈ (AList.lookup (entries.foldl step table) fn).getD [] := by
    induction entries generalizing table with
    | nil => cases entry
    | cons row rest ih =>
      rcases List.mem_cons.mp entry with rfl | inRest
      · exact preserves rest _ (mem_extendMutable (.inr ⟨rfl, member⟩))
      · exact ih _ inRest
  have row : (fn, registerDecls (graphBase locals graph) graph) ∈ List.map registerRow ssa.functions :=
    List.mem_map_of_mem (f := registerRow) (AList.lookup_mem found)
  have member : root ∈ List.map Prod.fst (registerDecls (graphBase locals graph) graph) :=
    List.mem_map.mpr ⟨(root, ty), List.mem_map_of_mem defined, rfl⟩
  have same : (ssa.regView (language := language)).metaView.mutableLocals =
      ssa.functions.foldl (fun table entry => step table (registerRow entry)) ssa.mutableLocals := by
    change List.foldl _ _ _ = _
    rw [List.foldl_map]
    congr 1
  apply List.contains_iff_mem.mpr
  rw [same, ← List.foldl_map]
  exact inserted (List.map registerRow ssa.functions) ssa.mutableLocals _ row member

/-- Writing a register requires no byte reservation, whether its virtual
lifetime began earlier or is opened by this definition. -/
theorem registerParam_of_available {target : Memory lang profile}
    {q : MemoryRegisters language profile} {ty : language.operands.Ty} {root : PlaceId} {value}
    (declared : target.rootType q.frame root = some ty)
    (classified : target.classAt q.frame root = some .virtual)
    (mutable : ((AList.lookup target.mutableLocals q.frame).getD []).contains root = true)
    (detached : VirtualRootDetached q root)
    (bounded : Own.OwnIdsBounded q.ownership)
    (available : q.initialized.contains root = true → language.operands.isCopy ty = true) :
    ∃ stored, target.WriteParams [⟨ty, ⟨⟨root, []⟩, .virtual⟩⟩] [value] q stored false := by
  have save (opened : MemoryRegisters language profile)
      (frame : opened.frame = q.frame) (initialized : opened.initialized = q.initialized)
      (unique : VirtualRootDetached opened root) (own : Own.OwnIdsBounded opened.ownership)
      (live : opened.live.contains root = true)
      (started : if q.live.contains root then opened = q else target.Begins q root opened) :
      ∃ stored, target.WriteParams [⟨ty, ⟨⟨root, []⟩, .virtual⟩⟩] [value] q stored false := by
    obtain ⟨owners, ready⟩ := virtualRootReady_of_register
      (frame.symm ▸ declared) (frame.symm ▸ classified) (frame.symm ▸ mutable)
      live unique own (fun h => available (initialized ▸ h))
    exact ⟨_, .cons started (ready.writes value) (.nil _)⟩
  by_cases openAlready : q.live.contains root = true
  · exact save q rfl rfl detached bounded openAlready (by rw [ite_eq_left openAlready])
  · let opened : MemoryRegisters language profile := {q with live := root :: q.live}
    have fresh : root ∉ q.live := fun h => openAlready (List.contains_iff_mem.mpr h)
    have begun : target.Begins q root opened := ⟨fresh, .inl ⟨classified, rfl⟩⟩
    exact save opened rfl rfl ⟨detached.zero, detached.address, detached.fields⟩ bounded
      (by simp [opened]) (by rw [ite_eq_right openAlready]; exact begun)

theorem readValue_initialized_subset {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {memory : Memory lang profile} {p next : MemoryRegisters language profile}
    {ty value} {read : MemoryRead _ lang.literal ty}
    (evaluated : memory.readValue p read = some (value, next)) :
    ∀ root ∈ next.initialized, root ∈ p.initialized := by
  cases read with
  | literal value =>
    rw [Memory.readLiteral_eq] at evaluated
    obtain ⟨_, _, equation⟩ := Option.map_eq_some_iff.mp evaluated
    cases (Prod.mk.inj equation).2
    exact fun _ h => h
  | copy place =>
    cases (Memory.copyRead_iff ..).mp evaluated |>.2.2.2
    exact fun _ h => h
  | move place =>
    simp only [Memory.readValue] at evaluated
    obtain ⟨_, _, pending⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨_, _, finish⟩ := Option.bind_eq_some_iff.mp pending
    split at finish
    · cases (Prod.mk.inj (Option.some.inj finish)).2
      exact fun _ h => h
    · cases (Prod.mk.inj (Option.some.inj finish)).2
      exact fun _ h => List.mem_of_mem_erase h

theorem StoredLoadPrefix.definitionReady {slice : Slice} {profile : Profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile} {fn block idx loads op ty} {reg : SSAValue EarlyTy ty}
    (stored : StoredLoadPrefix ssa fn block idx loads op)
    (formed : ssa.WF (language := sliceLanguage slice))
    (defined : ⟨ty, reg⟩ ∈ opDefs op) :
    let root := (BIR.register (language := sliceLanguage slice) (SSA.baseOf ssa fn) reg).logical.root
    let target := (ssa.regView (language := sliceLanguage slice)).metaView
    target.rootType fn root = some ty ∧ target.classAt fn root = some .virtual ∧
      ((AList.lookup target.mutableLocals fn).getD []).contains root = true := by
  obtain ⟨locals, graph, image, lookup, found, _, fetched⟩ := stored.stored
  have defs : ⟨ty, reg⟩ ∈ graphDefs graph :=
    List.mem_flatMap.mpr ⟨image, by simpa using Array.mem_of_find?_eq_some found,
      List.mem_append_right _ (List.mem_flatMap.mpr ⟨_, List.mem_of_getElem? fetched, defined⟩)⟩
  have unique := formed.1.formed.defsNodup _ (AList.lookup_mem lookup)
  dsimp only
  rw [SSA.baseOf_of_lookup lookup]
  exact ⟨registerType_of_def lookup unique defs, registerClass_of_def lookup defs, registerMutable_of_def lookup defs⟩

theorem writeParams_initialized_origins {target : Memory lang profile}
    {q done : MemoryRegisters language profile} {params values mode ceiling}
    (writes : target.WriteParams params values q done mode ceiling) :
    ∀ root ∈ done.initialized, root ∈ q.initialized ∨
      ∃ row ∈ params, root = row.2.logical.root := by
  induction writes with
  | nil => exact fun _ member => .inl member
  | exhausted => exact fun _ member => .inl member
  | @cons ty dst params value values before opened saved last mode ceiling start wrote rest ih =>
    have openedInitialized : opened.initialized = before.initialized := by
      split at start
      · cases start
        rfl
      · rcases start.2 with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩
        all_goals rfl
    intro root member
    rcases ih root member with fromWrite | ⟨row, later, eq⟩
    · rw [write_initialized wrote, openedInitialized] at fromWrite
      split at fromWrite
      · exact .inl fromWrite
      · rcases List.mem_cons.mp fromWrite with rfl | old
        · exact .inr ⟨_, .head _, rfl⟩
        · exact .inl old
    · exact .inr ⟨row, .tail _ later, eq⟩

theorem LinearRegisterCoverage.afterWrites
    {target : Memory lang profile} {base q done params values mode ceiling}
    (coverage : LinearRegisterCoverage (language := language) target base q)
    (writes : target.WriteParams params values q done mode ceiling)
    (safe : ∀ row ∈ params, row.2.logical.root.id < base ∨
      target.rootType q.frame row.2.logical.root = some row.1 ∧ language.operands.isCopy row.1 = true) :
    LinearRegisterCoverage (language := language) target base done := by
  intro ty reg declared linear
  apply Bool.eq_false_iff.mpr
  intro occupied
  have frame := (writeParamsPoint writes).2.2.1
  rcases writeParams_initialized_origins writes _ (List.contains_iff_mem.mp occupied) with old | ⟨row, atRow, same⟩
  · have vacant := coverage ty reg (frame ▸ declared) linear
    cases (List.contains_iff_mem.mpr old).symm.trans vacant
  · rcases safe row atRow with below | ⟨actual, copy⟩
    · have rootId := congrArg PlaceId.id same
      change base + reg.id = row.2.logical.root.id at rootId
      omega
    · rw [frame, same] at declared
      cases Option.some.inj (declared.symm.trans actual)
      cases linear.symm.trans copy

theorem StoredLoadPrefix.stepLoad {slice : Slice}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx site p q ps value ty rho mode} {place : Place EarlyTy ty} {reg : SSAValue EarlyTy ty}
    (stored : StoredLoadPrefix ssa fn block idx [] (.synthetic site (.load mode reg place)))
    (formed : ssa.WF (language := sliceLanguage slice))
    (frame : q.frame = fn) (atBlock : q.block = block) (pc : q.instruction = idx)
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) rho p q)
    (available : let target := (ssa.regView (language := sliceLanguage slice)).metaView
      let root := (BIR.register (language := sliceLanguage slice) (SSA.baseOf ssa fn) reg).logical.root
      target.rootType q.frame root = some ty → q.initialized.contains root = true →
        (sliceLanguage slice).operands.isCopy ty = true)
    (read : source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, ps)) :
    ∃ next, (ssa.regView (language := sliceLanguage slice)).StepOutcome q next false ∧
      next.frame = fn ∧ next.block = block ∧ next.instruction = idx + 1 ∧
      next.resourceExhausted = q.resourceExhausted ∧
      ∀ r ∈ next.initialized,
        r = (BIR.register (language := sliceLanguage slice) (SSA.baseOf ssa fn) reg).logical.root ∨
        r ∈ q.initialized := by
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  let target := (ssa.regView (language := sliceLanguage slice)).metaView
  let root := (BIR.register (language := sliceLanguage slice) base reg).logical.root
  have defined : ⟨ty, reg⟩ ∈ opDefs (lang := sliceLoweringLanguage slice) (.synthetic site (.load mode reg place)) := .head _
  obtain ⟨declared, cls, mutable⟩ := stored.definitionReady formed defined
  have cls : target.classAt q.frame root = some .virtual := frame.symm ▸ cls
  have declared : target.rootType q.frame root = some ty := frame.symm ▸ declared
  have mutable : ((AList.lookup target.mutableLocals q.frame).getD []).contains root = true := frame.symm ▸ mutable
  obtain ⟨readTarget, evaluated, related⟩ := point.afterMaterializedRead (mode := mode) read
  have control := Memory.readValue_frame evaluated
  have initialized := readValue_initialized_subset evaluated
  have cls' := control.frame.symm ▸ cls
  obtain ⟨saved, writes⟩ := registerParam_of_available (control.frame.symm ▸ declared) cls'
    (control.frame.symm ▸ mutable) (related.targetDetached root cls') related.targetOwnershipBounded
    (fun present => available declared (List.contains_iff_mem.mpr
      (initialized _ (List.contains_iff_mem.mp present))))
  have afterWrite := writeParams_initialized_origins writes
  refine ⟨saved.advance, (stored.atOperation frame atBlock pc).mpr
    ⟨value, readTarget, saved, evaluated, writes, rfl⟩, ?_⟩
  cases writes with
  | cons begin write tail =>
    cases tail
    rename_i opened
    have started : opened.block = readTarget.block ∧ opened.instruction = readTarget.instruction ∧
        opened.frame = readTarget.frame ∧ opened.resourceExhausted = readTarget.resourceExhausted := by
      split at begin
      · cases begin
        exact ⟨rfl, rfl, rfl, rfl⟩
      · obtain ⟨blockEq, pcEq, frameEq, _, _, resource⟩ := beginsPoint begin
        exact ⟨blockEq, pcEq, frameEq, resource⟩
    obtain ⟨blockEq, pcEq, frameEq, _, _, resource⟩ := writesPoint write
    refine ⟨frameEq.trans (started.2.2.1.trans (control.frame.trans frame)),
      blockEq.trans (started.1.trans (control.block.trans atBlock)),
      congrArg (· + 1) (pcEq.trans (started.2.1.trans (control.instruction.trans pc))),
      resource.trans (started.2.2.2.trans control.resourceExhausted), ?_⟩
    intro r member
    rcases afterWrite r member with old | ⟨row, only, eq⟩
    · exact .inr (initialized r old)
    · cases List.mem_singleton.mp only
      exact .inl eq

/-- Execute a checked materialized operand load in either read mode.
Boundary coverage rules out a stale non-Copy
value in the destination register. -/
theorem StoredLoadPrefix.checkedLoadStep {slice : Slice}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx site p q ps value ty rho mode} {place : Place EarlyTy ty} {reg : SSAValue EarlyTy ty}
    (stored : StoredLoadPrefix ssa fn block idx [] (.synthetic site (.load mode reg place)))
    (formed : ssa.WF (language := sliceLanguage slice))
    (frame : q.frame = fn) (atBlock : q.block = block) (pc : q.instruction = idx)
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) rho p q)
    (coverage : LinearRegisterCoverage (language := sliceLanguage slice)
      (ssa.regView (language := sliceLanguage slice)).metaView (SSA.baseOf ssa fn) q)
    (read : source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, ps)) :
    ∃ next, (ssa.regView (language := sliceLanguage slice)).StepOutcome q next false ∧
      next.frame = fn ∧ next.block = block ∧ next.instruction = idx + 1 ∧
      next.resourceExhausted = q.resourceExhausted := by
  obtain ⟨next, step, frame, block, pc, resource, _⟩ :=
    stored.stepLoad formed frame atBlock pc point
      coverage.available read
  exact ⟨next, step, frame, block, pc, resource⟩

end Concrete.Memory.SSARenaming
