import Concrete.SSA.ZSTErasure.ProjectedFrame

import Concrete.Memory.SSARenamingSim.Register

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem erased_definition {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {fn : FnId} {locals graph}
    (functionFound : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (blockFound : block ∈ graph.blocks.toList)
    {op : SSAOp lang} (opFound : op ∈ block.body) {component : ZSTComponent}
    (selected : owner certificate fn op = some component)
    {definition : Sigma (SSAValue language.operands.Ty)} (defined : definition ∈ opDefs op) :
    definition.2.id ∈ erasedRegisters certificate fn := by
  obtain ⟨member, frame, nominal, action⟩ :=
    checked_action valid functionFound blockFound opFound selected
  cases op with
  | synthetic site inst =>
    cases inst with
    | transfer => simp [opDefs] at defined
    | load mode reg place =>
      obtain ⟨root, path⟩ := place
      cases mode <;> cases path <;> simp [zstAction] at action
      have included : reg.id ∈ component.values := by
        by_cases included : reg.id ∈ component.values
        · exact included
        · simp [included] at action
      have eq := List.mem_singleton.mp defined
      subst definition
      exact List.mem_flatMap.mpr ⟨component, List.mem_filter.mpr ⟨member, beq_iff_eq.mpr frame.symm⟩, included⟩
  | located origin inst =>
    cases inst with
    | beginLifetime | endLifetime | assign => simp [opDefs] at defined
    | addWithOverflow | call => simp [zstAction] at action
    | destructure src bindings =>
      cases bindings with
      | nil => simp [opDefs] at defined
      | cons => cases src <;> simp [zstAction] at action
    | op destination operator args checks addresses =>
      cases destination with
      | reg => simp [zstAction] at action
      | place => simp [opDefs, destDefs] at defined

private theorem flatMap_filter_sublist {A B : Type} (rows : List A) (select : A → Bool)
    (fields : A → List B) : ((rows.filter select).flatMap fields).Sublist (rows.flatMap fields) := by
  induction rows with
  | nil => exact .slnil
  | cons head tail ih =>
    cases selected : select head
    · simpa only [List.filter_cons, selected, Bool.false_eq_true, ↓reduceIte, List.flatMap_cons]
        using ih.trans (List.sublist_append_right (fields head) (tail.flatMap fields))
    · simpa only [List.filter_cons, selected, ↓reduceIte, List.flatMap_cons]
        using (List.Sublist.refl (fields head)).append ih

private theorem projected_definitions_sublist {certificate : List ZSTComponent} {fn : FnId}
    (graph : SSAGraph lang) :
    (graphDefs {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}).Sublist (graphDefs graph) := by
  unfold graphDefs
  simp only [Array.toList_map, List.flatMap_map]
  induction graph.blocks.toList with
  | nil => exact .slnil
  | cons block rest ih =>
    apply List.Sublist.append _ ih
    exact (List.Sublist.refl block.params).append (flatMap_filter_sublist block.body _ opDefs)

/-- Every surviving definition keeps its nominal type, register class and
mutability through the real decoding of both functions. -/
theorem erase_keptRegister_metadata {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {fn : FnId} {locals graph} (functionFound : AList.lookup ssa.functions fn = some (locals, graph))
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) (kept : reg.id ∉ erasedRegisters certificate fn) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate fn).contains row.1)
    let base := graphBase projectedLocals projected
    let root := (BIR.register base reg).logical.root
    let view := (erase certificate ssa).regView.metaView
    view.rootType fn root = some ty ∧ view.classAt fn root = some .virtual ∧
      ((view.mutableLocals.lookup fn).getD []).contains root = true := by
  dsimp only
  have sourceUnique := formed.formed.defsNodup _ (AList.lookup_mem functionFound)
  have targetUnique := (((projected_definitions_sublist (certificate := certificate) (fn := fn) graph).map
    (·.2.id)).nodup sourceUnique)
  have targetDef : ⟨ty, reg⟩ ∈ graphDefs {graph with blocks := graph.blocks.map (eraseBlock certificate fn)} := by
    obtain ⟨block, inGraph, inBlock⟩ := List.mem_flatMap.mp defined
    apply List.mem_flatMap.mpr
    refine ⟨eraseBlock certificate fn block, ?_, ?_⟩
    · simpa only [Array.toList_map] using List.mem_map_of_mem inGraph
    · rcases List.mem_append.mp inBlock with parameter | operation
      · exact List.mem_append_left _ parameter
      · obtain ⟨op, inBody, defines⟩ := List.mem_flatMap.mp operation
        have retained : owner certificate fn op = none := by
          cases selected : owner certificate fn op with
          | none => rfl
          | some component => exact False.elim (kept
              (erased_definition valid functionFound inGraph inBody selected defines))
        exact List.mem_append_right _ (List.mem_flatMap.mpr
          ⟨op, List.mem_filter.mpr ⟨inBody, by simp [retained]⟩, defines⟩)
  exact ⟨Concrete.Memory.SSARenaming.registerType_of_def (erase_function_lookup functionFound) targetUnique targetDef,
    Concrete.Memory.SSARenaming.registerClass_of_def (erase_function_lookup functionFound) targetDef,
    Concrete.Memory.SSARenaming.registerMutable_of_def (erase_function_lookup functionFound) targetDef⟩

/-- A retained instruction use cannot refer to a removed register. -/
theorem keptOperation_register_kept {certificate : List ZSTComponent} {fn : FnId}
    {op : SSAOp lang} (retained : owner certificate fn op = none) {use : Nat × language.operands.Ty}
    (referenced : use ∈ op.regUses) : use.1 ∉ erasedRegisters certificate fn := by
  intro erased
  obtain ⟨component, filtered, belongs⟩ := List.mem_flatMap.mp erased
  obtain ⟨included, js⟩ := List.mem_filter.mp filtered
  have mentions : op.mentionsZST component = true := by
    unfold SSAOp.mentionsZST
    exact Bool.or_eq_true_iff.mpr (.inr (List.any_eq_true.mpr
      ⟨use, List.mem_append_right _ referenced, List.contains_iff_mem.mpr belongs⟩))
  exact List.find?_eq_none.mp retained component included (Bool.and_eq_true_iff.mpr ⟨js, mentions⟩)

/-- Branch tests, edge arguments and return operands use only surviving
registers, by the certificate check of the original block terminator. -/
theorem terminator_register_kept {certificate : List ZSTComponent} {ssa : SSA lang profile} {fn : FnId}
    (valid : ZSTValid language ssa certificate) {locals graph}
    (functionFound : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (blockFound : block ∈ graph.blocks.toList)
    {use : Nat × language.operands.Ty} (referenced : use ∈ (RegTerminator.ofSSA block.ending).regUses) :
    use.1 ∉ erasedRegisters certificate fn := by
  intro erased
  obtain ⟨component, filtered, belongs⟩ := List.mem_flatMap.mp erased
  obtain ⟨included, frame⟩ := List.mem_filter.mp filtered
  obtain ⟨oldLocals, oldGraph, _, found, _, checked⟩ := valid.1 component included
  rw [eq_of_beq frame, functionFound] at found
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found)
  exact ((checked.2.2.2.2.1 block blockFound).2.2 use referenced) belongs

private theorem materialized_lookup_local {ssa : SSA lang profile} {fn : FnId} {locals graph}
    (functionFound : AList.lookup ssa.functions fn = some (locals, graph)) {root : PlaceId}
    (materialized : ssa.regView.metaView.classAt fn root = some .materialized) :
    ∃ ty, AList.lookup locals root = some ty := by
  rw [Concrete.Memory.SSARenaming.registerClass_at functionFound, AList.lookup_append,
    AList.lookup_map, AList.lookup_map] at materialized
  cases localType : AList.lookup locals root with
  | none => cases AList.lookup (registerDecls (graphBase locals graph) graph) root <;>
      simp [localType] at materialized
  | some ty => exact ⟨ty, rfl⟩

private theorem projectRows_preserved {V : Type} (renumber : PlaceId → Option PlaceId)
    (table : AList PlaceId V) (kept : ∀ row ∈ table, renumber row.1 = some row.1) :
    projectRows renumber table = table := by
  induction table with
  | nil => rfl
  | cons row tail ih =>
    have head := kept row List.mem_cons_self
    have rest := ih (fun other member => kept other (List.mem_cons_of_mem _ member))
    obtain ⟨root, value⟩ := row
    change renumber root = some root at head
    unfold projectRows at rest ⊢
    simp only [List.filterMap_cons, head, Option.map_some, rest]

private theorem project_address_table {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (frame : MemoryFrame language.operands.Val) {locals graph} {block : SSABlock lang}
    (functionFound : AList.lookup ssa.functions frame.frame = some (locals, graph))
    (materialized : ∀ {root id}, AList.lookup frame.addressIds root = some id →
      ssa.regView.metaView.classAt frame.frame root = some .materialized)
    (omitted : ∀ {root}, root ∈ erasedRoots certificate frame.frame → AList.lookup frame.addressIds root = none) :
    (frameImage certificate locals graph block frame).addressIds = frame.addressIds := by
  apply projectRows_preserved
  rintro ⟨root, id⟩ member
  obtain ⟨address, found⟩ := AList.lookup_isSome_of_mem member
  obtain ⟨ty, declared⟩ := materialized_lookup_local functionFound (materialized found)
  have kept : root ∉ erasedRoots certificate frame.frame := fun erased => by
    have absent := omitted erased
    rw [found] at absent
    contradiction
  exact placeImage_of_local _ _ _ _ _ (local_lt_graphBase (AList.lookup_mem declared)) kept

/-- Projection preserves the exact address table, in order, of the reachable active
frame. No register key can occur in this table. -/
theorem frameImage_active_addresses {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q) {locals graph} {block : SSABlock lang}
    (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph)) :
    (frameImage certificate locals graph block q.toMemoryFrame).addressIds = q.addressIds :=
  project_address_table q.toMemoryFrame functionFound
    (address_materialized (show registerExecution.finite ssa.regView q from reached))
    (component_root_not_addressed valid reached)

/-- Projection also preserves the exact address table of a suspended activation. -/
theorem frameImage_caller_addresses {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    {continuation : MemoryContinuation language.operands.Ty language.operands.Val}
    (member : continuation ∈ q.callers) {locals graph} {block : SSABlock lang}
    (functionFound : AList.lookup ssa.functions continuation.caller.frame = some (locals, graph)) :
    (frameImage certificate locals graph block continuation.caller).addressIds = continuation.caller.addressIds :=
  project_address_table continuation.caller functionFound
    (caller_address_materialized (show registerExecution.finite ssa.regView q from reached) member)
    (caller_root_not_addressed valid reached member)

/-- The target frame uses the source function's declaration, translating register
keys between the two bases and counting retained instructions at its cursor. -/
structure FrameRenaming (certificate : List ZSTComponent) (ssa : SSA lang profile)
    (source target : MemoryFrame language.operands.Val) : Prop where
  image : ∃ locals graph block,
    AList.lookup ssa.functions source.frame = some (locals, graph) ∧
    graph.blocks.toList.find? (·.id == source.block) = some block ∧
    target = frameImage certificate locals graph block source
  addresses : ∀ row ∈ source.addressIds, ∃ locals graph ty,
    AList.lookup ssa.functions source.frame = some (locals, graph) ∧
    AList.lookup locals row.1 = some ty ∧ row.1 ∉ erasedRoots certificate source.frame

/-- A suspended destination is decoded in the caller's register namespace.
The place has the same type, storage class, and field path on both sides. -/
def DestinationRenaming (renumber : PlaceId → Option PlaceId) :
    Option (Sigma (MemoryPlace language.operands.Ty)) →
    Option (Sigma (MemoryPlace language.operands.Ty)) → Prop
  | none, none => True
  | some source, some target =>
    target = ⟨source.1, {source.2 with logical := {source.2.logical with root := target.2.logical.root}}⟩ ∧
    renumber source.2.logical.root = some target.2.logical.root
  | _, _ => False

structure ContinuationRenaming (certificate : List ZSTComponent) (ssa : SSA lang profile)
    (source target : MemoryContinuation language.operands.Ty language.operands.Val) : Prop where
  frame : FrameRenaming certificate ssa source.caller target.caller
  destination : ∀ locals graph, AList.lookup ssa.functions source.caller.frame = some (locals, graph) →
    DestinationRenaming (framePlaceImage certificate source.caller.frame locals graph)
      source.destination target.destination

inductive CallerRenaming {α β : Type} (related : α → β → Prop) : List α → List β → Prop
  | nil : CallerRenaming related [] []
  | cons {source : α} {target : β} {sources : List α} {targets : List β} : related source target → CallerRenaming related sources targets →
      CallerRenaming related (source :: sources) (target :: targets)

/-- All activations share the same physical store, ownership state and address
supply. Each activation uses the same frame relation, including suspended callers. -/
structure RegisterRenaming (certificate : List ZSTComponent) (ssa : SSA lang profile)
    (source target : MemoryRegisters language profile) : Prop where
  frame : FrameRenaming certificate ssa source.toMemoryFrame target.toMemoryFrame
  callers : CallerRenaming (ContinuationRenaming certificate ssa) source.callers target.callers
  bytes : target.bytes = source.bytes
  ownership : target.ownership = source.ownership
  nextAddressId : target.nextAddressId = source.nextAddressId
  effects : target.effects = source.effects
  exhausted : target.resourceExhausted = source.resourceExhausted

private theorem FrameRenaming.addressKey {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryFrame language.operands.Val}
    (related : FrameRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {row : PlaceId × Hybrid.Place} (member : row ∈ source.addressIds) :
    framePlaceImage certificate source.frame locals graph row.1 = some row.1 ∧
    ∀ key, framePlaceImage certificate source.frame locals graph key = some row.1 → key = row.1 := by
  obtain ⟨otherLocals, otherGraph, ty, other, declared, kept⟩ := related.addresses row member
  rw [found] at other
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj other)
  have image : framePlaceImage certificate source.frame locals graph row.1 = some row.1 :=
    placeImage_of_local certificate source.frame _ _ row.1
      (local_lt_graphBase (g := graph) (AList.lookup_mem declared)) kept
  refine ⟨image, fun key hit => ?_⟩
  by_cases low : key.id < graphBase locals graph
  · unfold framePlaceImage placeImage at hit
    simp only [low, ite_true] at hit
    split at hit
    · contradiction
    · exact Option.some.inj hit
  · have mapped := placeImage_virtual_key certificate source.frame _ _ key (Nat.le_of_not_gt low) hit
    have member' : (row.1, ty) ∈
        locals.filter (fun item => !(erasedRoots certificate source.frame).contains item.1) :=
      List.mem_filter.mpr ⟨AList.lookup_mem declared, by
        simp only [List.contains_eq_mem, Bool.not_eq_true', decide_eq_false_iff_not]
        exact kept⟩
    have bound := local_lt_graphBase
      (g := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}) member'
    rw [mapped] at bound
    exact (Nat.not_lt_of_ge (Nat.le_add_right _ _) bound).elim

private theorem FrameRenaming.addressTable {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryFrame language.operands.Val}
    (related : FrameRenaming certificate ssa source target) : target.addressIds = source.addressIds := by
  obtain ⟨locals, graph, block, found, _, image⟩ := related.image
  rw [image]
  exact projectRows_preserved _ _ fun _ member => (related.addressKey found member).1

private theorem filterMap_congrOn {A B : Type} {left right : A → Option B} (rows : List A)
    (equal : ∀ row ∈ rows, left row = right row) :
    rows.filterMap left = rows.filterMap right := by
  induction rows with
  | nil => rfl
  | cons row rest ih =>
    rw [List.filterMap_cons, List.filterMap_cons, equal row List.mem_cons_self,
      ih (fun item member => equal item (List.mem_cons_of_mem _ member))]

/-- Both frames publish the same values at their stable address identities. -/
theorem FrameRenaming.addressedValues {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryFrame language.operands.Val}
    (related : FrameRenaming certificate ssa source target) (logical : Bool) :
    Memory.addressedValues logical target = Memory.addressedValues logical source := by
  obtain ⟨locals, graph, block, found, _, image⟩ := related.image
  unfold Memory.addressedValues
  rw [related.addressTable]
  have lookup (row : PlaceId × Hybrid.Place) (member : row ∈ source.addressIds)
      (table : AList PlaceId language.operands.Val) :=
    lookup_projectRows _ table (related.addressKey found member).1
      fun item _ hit => (related.addressKey found member).2 item.1 hit
  apply filterMap_congrOn
  rintro ⟨root, id⟩ member
  cases logical <;> simp [image, frameImage, lookup (root, id) member]

private theorem projectRows_mapValues {V : Type} (renumber : PlaceId → Option PlaceId)
    (source target : PlaceId → V → V) (rows : AList PlaceId V)
    (equal : ∀ key image, renumber key = some image → ∀ value, target image value = source key value) :
    projectRows renumber (List.map (fun row => (row.1, source row.1 row.2)) rows) =
      List.map (fun row => (row.1, target row.1 row.2)) (projectRows renumber rows) := by
  induction rows with
  | nil => rfl
  | cons row tail ih =>
    obtain ⟨key, value⟩ := row
    cases mapped : renumber key with
    | none => simpa [projectRows, mapped] using ih
    | some image =>
      simp only [projectRows, List.map_cons, List.filterMap_cons, mapped, Option.map_some,
        equal key image mapped]
      exact congrArg ((image, source key value) :: ·) ih

/-- Installing a store updates each surviving addressed value in its own
activation. Register keys may move, but cannot alias an address-table key. -/
theorem FrameRenaming.updateAddressed {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryFrame language.operands.Val}
    (related : FrameRenaming certificate ssa source target) (logical : Bool)
    (values : AList Hybrid.Place language.operands.Val) :
    FrameRenaming certificate ssa (Memory.updateAddressed logical values source)
      (Memory.updateAddressed logical values target) := by
  obtain ⟨locals, graph, block, found, blockFound, image⟩ := related.image
  let renumber := framePlaceImage certificate source.frame locals graph
  have lookup (key new : PlaceId) (mapped : renumber key = some new) :
      AList.lookup target.addressIds new = AList.lookup source.addressIds key := by
    rw [related.addressTable]
    cases hit : AList.lookup source.addressIds new with
    | some address =>
      have member := AList.lookup_mem hit
      have same : key = new := (related.addressKey found member).2 key mapped
      rw [same, hit]
    | none =>
      cases old : AList.lookup source.addressIds key with
      | none => rfl
      | some address =>
        have member := AList.lookup_mem old
        have same : key = new := Option.some.inj ((related.addressKey found member).1.symm.trans mapped)
        rw [same, hit] at old
        contradiction
  have commute (rows : AList PlaceId language.operands.Val) :=
    projectRows_mapValues renumber
      (fun root value => ((AList.lookup source.addressIds root).bind (AList.lookup values)).getD value)
      (fun root value => ((AList.lookup target.addressIds root).bind (AList.lookup values)).getD value)
      rows (fun key new mapped value => by rw [lookup key new mapped])
  cases logical <;> refine ⟨⟨locals, graph, block, found, blockFound, ?_⟩, related.addresses⟩
  · simp only [Memory.updateAddressed, Bool.false_eq_true, ↓reduceIte, frameImage]
    have table : target.zeroValues = projectRows renumber source.zeroValues :=
      congrArg MemoryFrame.zeroValues image
    rw [table, ← commute source.zeroValues]
    simp [image, frameImage, renumber]
  · simp only [Memory.updateAddressed, ↓reduceIte, frameImage]
    have table : target.virtualValues = projectRows renumber source.virtualValues :=
      congrArg MemoryFrame.virtualValues image
    rw [table, ← commute source.virtualValues]
    simp [image, frameImage, renumber]

/-- The evaluator receives exactly the same store, including values held by
suspended activations and the ordering of their addresses. -/
theorem RegisterRenaming.operationStore {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) (logical : Bool) :
    Memory.operationStore target logical = Memory.operationStore source logical := by
  have callers : target.callers.flatMap (fun c => Memory.addressedValues logical c.caller) =
      source.callers.flatMap (fun c => Memory.addressedValues logical c.caller) := by
    have stack := related.callers
    generalize source.callers = sources at stack ⊢
    generalize target.callers = targets at stack ⊢
    induction stack with
    | nil => rfl
    | cons head _ ih => simp only [List.flatMap_cons, head.frame.addressedValues logical, ih]
  simp only [Memory.operationStore, related.bytes, related.ownership,
    related.frame.addressedValues logical, callers]

/-- The evaluator's resulting store is installed in both active and suspended
frames, leaving their continuation destinations related. -/
theorem RegisterRenaming.applyOperation {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) (logical : Bool)
    (store : OperationStore language.operands.Val) :
    RegisterRenaming certificate ssa (Memory.applyOperation source logical store)
      (Memory.applyOperation target logical store) := by
  refine ⟨related.frame.updateAddressed logical store.addressedValues, ?_, rfl, rfl,
    related.nextAddressId, related.effects, related.exhausted⟩
  change CallerRenaming _ (List.map _ source.callers) (List.map _ target.callers)
  have stack := related.callers
  generalize source.callers = sources at stack ⊢
  generalize target.callers = targets at stack ⊢
  induction stack with
  | nil => exact .nil
  | cons head _ ih =>
    exact .cons ⟨head.frame.updateAddressed logical store.addressedValues, by
      cases logical <;> exact head.destination⟩ ih

end Concrete.SSA.ZSTErasure
