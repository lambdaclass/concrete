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

theorem materialized_lookup_local {ssa : SSA lang profile} {fn : FnId} {locals graph}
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
    (frame : MemoryFrame language.operands.Val) {locals graph}
    (functionFound : AList.lookup ssa.functions frame.frame = some (locals, graph))
    (materialized : ∀ {root id}, AList.lookup frame.addressIds root = some id →
      ssa.regView.metaView.classAt frame.frame root = some .materialized)
    (omitted : ∀ {root}, root ∈ erasedRoots certificate frame.frame → AList.lookup frame.addressIds root = none) :
    projectRows (framePlaceImage certificate frame.frame locals graph) frame.addressIds = frame.addressIds := by
  apply projectRows_preserved
  rintro ⟨root, id⟩ member
  obtain ⟨address, found⟩ := AList.lookup_isSome_of_mem member
  obtain ⟨ty, declared⟩ := materialized_lookup_local functionFound (materialized found)
  have kept : root ∉ erasedRoots certificate frame.frame := fun erased => by
    have absent := omitted erased
    rw [found] at absent
    contradiction
  exact framePlaceImage_of_local declared kept

/-- Projection preserves the exact address table, in order, of the reachable active
frame. No register key can occur in this table. -/
theorem frameImage_active_addresses {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q) {locals graph}
    (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph)) :
    projectRows (framePlaceImage certificate q.frame locals graph) q.addressIds = q.addressIds :=
  project_address_table q.toMemoryFrame functionFound
    (address_materialized (show registerExecution.finite ssa.regView q from reached))
    (component_root_not_addressed valid reached)

/-- Projection also preserves the exact address table of a suspended activation. -/
theorem frameImage_caller_addresses {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    {continuation : MemoryContinuation language.operands.Ty language.operands.Val}
    (member : continuation ∈ q.callers) {locals graph}
    (functionFound : AList.lookup ssa.functions continuation.caller.frame = some (locals, graph)) :
    projectRows (framePlaceImage certificate continuation.caller.frame locals graph) continuation.caller.addressIds = continuation.caller.addressIds :=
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
  /-- Every backing handle names a declared retained root. An erased root has an
  empty layout, so it never receives one. -/
  materialized : ∀ row ∈ source.materialized, ∃ locals graph ty,
    AList.lookup ssa.functions source.frame = some (locals, graph) ∧
    AList.lookup locals row.1 = some ty ∧ row.1 ∉ erasedRoots certificate source.frame

/-- A destination survives the erasure: a register keeps its definition and
a place has a declared retained root. -/
def DestRetained (certificate : List ZSTComponent) (fn : FnId) (locals : LocalTypes language.operands.Ty)
    (graph : SSAGraph lang) : Sigma (SSADest language.operands.Ty) → Prop
  | ⟨ty, .reg v⟩ => ⟨ty, v⟩ ∈ graphDefs graph ∧ v.id ∉ erasedRegisters certificate fn
  | ⟨_, .place p⟩ => (∃ nominal, AList.lookup locals p.root = some nominal) ∧ p.root ∉ erasedRoots certificate fn

/-- The decoded destinations at one frame base. -/
def destParamsAt (base : Nat) (dests : List (Sigma (SSADest language.operands.Ty))) :
    List (Sigma (MemoryPlace language.operands.Ty)) :=
  dests.map fun d => ⟨d.1, decodeDest base d.2⟩

theorem destParamsAt_eq (base : Nat) (dests : List (Sigma (SSADest language.operands.Ty))) :
    destParamsAt base dests = dests.map fun d => ⟨d.1, decodeDest base d.2⟩ := rfl

/-- A suspended destination is the decoded image, at the caller's two register
bases, of the retained SSA destination of its call. -/
def DestinationRenaming (certificate : List ZSTComponent) (fn : FnId)
    (locals : LocalTypes language.operands.Ty) (graph : SSAGraph lang)
    (source target : Option (Sigma (MemoryPlace language.operands.Ty))) : Prop :=
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate fn).contains row.1)
  ∃ dest : Option (Sigma (SSADest language.operands.Ty)),
    (∀ d ∈ dest.toList, DestRetained certificate fn locals graph d) ∧
    source.toList = destParamsAt (graphBase locals graph) dest.toList ∧
    target.toList = destParamsAt (graphBase projectedLocals projected) dest.toList

structure ContinuationRenaming (certificate : List ZSTComponent) (ssa : SSA lang profile)
    (source target : MemoryContinuation language.operands.Ty language.operands.Val) : Prop where
  frame : FrameRenaming certificate ssa source.caller target.caller
  destination : ∀ locals graph, AList.lookup ssa.functions source.caller.frame = some (locals, graph) →
    DestinationRenaming certificate source.caller.frame locals graph source.destination target.destination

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

/-- On exhaustion the interpreter commits only the exhaustion bit on the
original state, even if its partial outcome performed reads or writes. -/
theorem RegisterRenaming.step_of_outcomes {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target)
    (normal :
      (∀ after, ssa.regView.StepOutcome source after false →
        ∃ after', (erase certificate ssa).regView.StepOutcome target after' false ∧
          RegisterRenaming certificate ssa after after') ∧
      (∀ after', (erase certificate ssa).regView.StepOutcome target after' false →
        ∃ after, ssa.regView.StepOutcome source after false ∧
          RegisterRenaming certificate ssa after after'))
    (exhaustion : (∃ partialState, (erase certificate ssa).regView.StepOutcome target partialState true) ↔
      (∃ partialState, ssa.regView.StepOutcome source partialState true)) :
    (∀ after, ssa.regView.Step source after →
      ∃ after', (erase certificate ssa).regView.Step target after' ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.Step target after' →
      ∃ after, ssa.regView.Step source after ∧ RegisterRenaming certificate ssa after after') := by
  have marked : RegisterRenaming certificate ssa
      {source with resourceExhausted := true} {target with resourceExhausted := true} :=
    ⟨related.frame, related.callers, related.bytes, related.ownership,
      related.nextAddressId, related.effects, rfl⟩
  cases running : source.resourceExhausted with
  | true => simp [RegView.Step, related.exhausted, running]
  | false =>
    have running' := related.exhausted.trans running
    constructor
    · intro after step
      cases exhausted : after.resourceExhausted with
      | false =>
        have ran := (show ssa.regView.StepOutcome source after false from
          by simpa [RegView.Step, running, exhausted] using step)
        obtain ⟨after', ran', image⟩ := normal.1 after ran
        exact ⟨after', by simpa [RegView.Step, running', image.exhausted, exhausted] using ran', image⟩
      | true =>
        simp only [RegView.Step, running, exhausted, Bool.false_eq_true, ↓reduceIte] at step
        obtain ⟨rfl, partialState, ran⟩ := step
        exact ⟨_, by simpa [RegView.Step, running'] using exhaustion.mpr ⟨partialState, ran⟩, marked⟩
    · intro after' step
      cases exhausted : after'.resourceExhausted with
      | false =>
        have ran' := (show (erase certificate ssa).regView.StepOutcome target after' false from
          by simpa [RegView.Step, running', exhausted] using step)
        obtain ⟨after, ran, image⟩ := normal.2 after' ran'
        exact ⟨after, by simpa [RegView.Step, running, ← image.exhausted, exhausted] using ran, image⟩
      | true =>
        simp only [RegView.Step, running', exhausted, Bool.false_eq_true, ↓reduceIte] at step
        obtain ⟨rfl, partialState', ran'⟩ := step
        exact ⟨_, by simpa [RegView.Step, running] using exhaustion.mp ⟨partialState', ran'⟩, marked⟩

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
    framePlaceImage_of_local declared kept
  exact ⟨image, fun _ hit => framePlaceImage_kept_injective hit image⟩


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
  cases logical <;> refine ⟨⟨locals, graph, block, found, blockFound, ?_⟩, related.addresses, related.materialized⟩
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

/-- A retained fetch advances both program counters, even when earlier
instructions in the source block were erased. -/
theorem RegisterRenaming.advance {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph} {block : SSABlock lang}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {op : SSAOp lang} (fetch : block.body[source.instruction]? = some op)
    (retained : owner certificate source.frame op = none) :
    RegisterRenaming certificate ssa source.advance target.advance := by
  obtain ⟨ls, cfg, body, found', blockFound', image⟩ := related.frame.image
  change AList.lookup ssa.functions source.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  change graph.blocks.toList.find? (·.id == source.block) = some body at blockFound'
  rw [blockFound] at blockFound'
  cases Option.some.inj blockFound'
  refine ⟨⟨⟨locals, graph, block, found, blockFound, ?_⟩, related.frame.addresses, related.frame.materialized⟩,
    related.callers, related.bytes, related.ownership, related.nextAddressId, related.effects,
    related.exhausted⟩
  have pc := projectedPC_advance (kept := fun ins => (owner certificate source.frame ins).isNone) fetch
  simp only [retained, Option.isNone_none, ↓reduceIte] at pc
  rw [MemoryRegisters.advance_toMemoryFrame, MemoryRegisters.advance_toMemoryFrame, image]
  simp only [frameImage, pc]

/-- At the call's parameter-placement checkpoint, the freshly entered frame
has no contents, and the suspended frame retains its projected resume cursor
and its destination in its own register namespace. -/
theorem RegisterRenaming.callCheckpoint {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target)
    {srcDst dstDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    (saved : ContinuationRenaming certificate ssa
      ⟨source.advance.toMemoryFrame, srcDst⟩ ⟨target.advance.toMemoryFrame, dstDst⟩)
    {callee : FnId} {locals graph} {entry : SSABlock lang}
    (found : AList.lookup ssa.functions callee = some (locals, graph))
    (entryFound : graph.blocks.toList.find? (·.id == graph.entry) = some entry) :
    RegisterRenaming certificate ssa
      (Memory.CallAt.arrive callee graph.entry srcDst source) (Memory.CallAt.arrive callee graph.entry dstDst target) := by
  refine ⟨⟨⟨locals, graph, entry, found, entryFound, rfl⟩, ?_, ?_⟩, .cons saved related.callers,
    related.bytes, related.ownership, related.nextAddressId, related.effects, rfl⟩ <;>
  · intro row member
    cases member

/-- Restoring the caller before parameter placement restores its register base
and pairs the two return destinations in that base. -/
theorem CallerRenaming.returnCheckpoint {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryContinuation language.operands.Ty language.operands.Val}
    {sources targets : List (MemoryContinuation language.operands.Ty language.operands.Val)}
    (stack : CallerRenaming (ContinuationRenaming certificate ssa) (source :: sources) (target :: targets))
    {ended ended' : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa ended ended') :
    (∀ locals graph, AList.lookup ssa.functions source.caller.frame = some (locals, graph) →
      DestinationRenaming certificate source.caller.frame locals graph source.destination target.destination) ∧
    RegisterRenaming certificate ssa
      { toMemoryFrame := source.caller, bytes := ended.bytes, callers := sources, effects := ended.effects,
        ownership := ended.ownership, nextAddressId := ended.nextAddressId }
      { toMemoryFrame := target.caller, bytes := ended'.bytes, callers := targets, effects := ended'.effects,
        ownership := ended'.ownership, nextAddressId := ended'.nextAddressId } := by
  cases stack with
  | cons head rest =>
    exact ⟨head.destination, head.frame, rest, related.bytes, related.ownership, related.nextAddressId,
      related.effects, rfl⟩

/-- Preserve both successful operand reads and refusal at the same operand.
A successful pair has the same value and related post-read states. -/
def ReadRenaming {V : Type} (certificate : List ZSTComponent) (ssa : SSA lang profile) :
    Option (V × MemoryRegisters language profile) →
    Option (V × MemoryRegisters language profile) → Prop
  | none, none => True
  | some (value, state), some (value', state') =>
    value = value' ∧ RegisterRenaming certificate ssa state state'
  | _, _ => False

theorem ReadRenaming.forward {V : Type} {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {a b : Option (V × MemoryRegisters language profile)}
    (related : ReadRenaming certificate ssa a b)
    {vs state} (ran : a = some (vs, state)) :
    ∃ state', b = some (vs, state') ∧ RegisterRenaming certificate ssa state state' := by
  rw [ran] at related
  cases b with
  | none => exact (show False from related).elim
  | some other =>
    obtain ⟨vs', state'⟩ := other
    obtain ⟨rfl, after⟩ := (show vs = vs' ∧ RegisterRenaming certificate ssa state state' from related)
    exact ⟨state', rfl, after⟩

theorem ReadRenaming.backward {V : Type} {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {a b : Option (V × MemoryRegisters language profile)}
    (related : ReadRenaming certificate ssa a b)
    {vs state} (ran : b = some (vs, state)) :
    ∃ state', a = some (vs, state') ∧ RegisterRenaming certificate ssa state' state := by
  rw [ran] at related
  cases a with
  | none => exact (show False from related).elim
  | some other =>
    obtain ⟨vs', state'⟩ := other
    obtain ⟨rfl, after⟩ := (show vs' = vs ∧ RegisterRenaming certificate ssa state' state from related)
    exact ⟨state', rfl, after⟩

theorem RegisterRenaming.readLiteral {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {ty : language.operands.Ty}
    (literal : lang.literal ty) :
    ReadRenaming certificate ssa (ssa.regView.metaView.readValue source (.literal literal))
      ((erase certificate ssa).regView.metaView.readValue target (.literal literal)) := by
  simp only [Memory.readLiteral_eq]
  cases language.literal ty literal.encoding
  · exact trivial
  · exact ⟨rfl, related⟩

/-- Transport the ordered absolute operand reads using the per-operand rule.
Each read consumes the endpoint of its predecessor, including a move. -/
theorem RegisterRenaming.readOperands {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (args : List (Sigma (SSARead language.operands.Ty lang.literal))) (sourceBase targetBase : Nat)
    {fn : FnId}
    (read : ∀ arg ∈ args, ∀ {p q : MemoryRegisters language profile}, p.frame = fn →
      RegisterRenaming certificate ssa p q →
      ReadRenaming certificate ssa (ssa.regView.metaView.readValue p (BIR.operand sourceBase arg).2)
        ((erase certificate ssa).regView.metaView.readValue q (BIR.operand targetBase arg).2))
    {source target : MemoryRegisters language profile}
    (atFunction : source.frame = fn) (related : RegisterRenaming certificate ssa source target) :
    ReadRenaming certificate ssa
      (ssa.regView.metaView.readOperands (args.map (BIR.operand sourceBase)) source)
      ((erase certificate ssa).regView.metaView.readOperands (args.map (BIR.operand targetBase)) target) := by
  induction args generalizing source target with
  | nil => exact ⟨rfl, related⟩
  | cons arg args ih =>
    have head := read arg List.mem_cons_self atFunction related
    rcases h : ssa.regView.metaView.readValue source (BIR.operand sourceBase arg).2 with _ | ⟨v, p⟩ <;>
      rcases h' : (erase certificate ssa).regView.metaView.readValue target (BIR.operand targetBase arg).2
        with _ | ⟨v', q⟩
    · simp [List.map_cons, Memory.readOperands, h, h', ReadRenaming]
    · simp only [h, h', ReadRenaming] at head
    · simp only [h, h', ReadRenaming] at head
    · have same : v = v' ∧ RegisterRenaming certificate ssa p q := by
        simpa only [h, h', ReadRenaming] using head
      obtain ⟨rfl, afterRead⟩ := same
      have sameFrame := (Memory.readValue_frame h).frame.trans atFunction
      have rest := ih (fun item member => read item (List.mem_cons_of_mem _ member)) sameFrame afterRead
      rcases hs : ssa.regView.metaView.readOperands (List.map (BIR.operand sourceBase) args) p
        with _ | ⟨vs, p'⟩ <;>
        rcases ht : (erase certificate ssa).regView.metaView.readOperands (List.map (BIR.operand targetBase) args) q
          with _ | ⟨vs', q'⟩
      · simp [List.map_cons, Memory.readOperands, h, h', hs, ht, ReadRenaming]
      · simp only [hs, ht, ReadRenaming] at rest
      · simp only [hs, ht, ReadRenaming] at rest
      · have same : vs = vs' ∧ RegisterRenaming certificate ssa p' q' := by
          simpa only [hs, ht, ReadRenaming] using rest
        obtain ⟨rfl, final⟩ := same
        simpa [List.map_cons, Memory.readOperands, h, h', hs, ht, ReadRenaming] using final

/-- Evaluating the same decoded operation on related prepared states has the
same relation of results, effects and stores. Installing any resulting store
preserves the renaming before the destination write. -/
theorem RegisterRenaming.operation {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target)
    {opcode types ty values operands result effects changed} :
    (language.operation (erase certificate ssa).regView.metaView.declarations opcode types ty
      values profile.memoryTarget operands (Memory.operationStore target false) result effects changed ↔
    language.operation ssa.regView.metaView.declarations opcode types ty
      values profile.memoryTarget operands (Memory.operationStore source false) result effects changed) ∧
    RegisterRenaming certificate ssa (Memory.applyOperation source false changed)
      (Memory.applyOperation target false changed) := by
  refine ⟨?_, related.applyOperation false changed⟩
  rw [related.operationStore false]
  rfl

/-- Load and owner checks for a retained register agree across the decoded
bases. The compiler's register definition provides both views' metadata. -/
theorem RegisterRenaming.registerAccess {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) (kept : reg.id ∉ erasedRegisters certificate source.frame) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let src := BIR.register (graphBase locals graph) reg
    let dst := BIR.register (graphBase projectedLocals projected) reg
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    new.loadValue target dst = old.loadValue source src ∧
    new.ownerView target dst.logical.root ty .owned = old.ownerView source src.logical.root ty .owned := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let src := BIR.register (graphBase locals graph) reg
  let dst := BIR.register (graphBase projectedLocals projected) reg
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  change new.loadValue target dst = old.loadValue source src ∧
    new.ownerView target dst.logical.root ty .owned = old.ownerView source src.logical.root ty .owned
  obtain ⟨ls, cfg, block, found', _, image⟩ := related.frame.image
  change AList.lookup ssa.functions source.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have fr : target.frame = source.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame image
  have renames : framePlaceImage certificate source.frame locals graph src.logical.root = some dst.logical.root :=
    placeImage_of_register certificate source.frame _ _ reg kept
  let renumber := framePlaceImage certificate source.frame locals graph
  have unique (key) (hit : renumber key = some dst.logical.root) : key = src.logical.root :=
    framePlaceImage_kept_injective hit renames
  have live : target.live.contains dst.logical.root = source.live.contains src.logical.root := by
    rw [show target.live = source.live.filterMap renumber from congrArg MemoryFrame.live image]
    exact projectNames_contains _ _ renames unique
  have init : Memory.initializedAt target dst.logical.root [] =
      Memory.initializedAt source src.logical.root [] := by
    unfold Memory.initializedAt
    rw [show target.initialized = source.initialized.filterMap renumber from congrArg MemoryFrame.initialized image,
      show target.movedFields = projectRows renumber source.movedFields from congrArg MemoryFrame.movedFields image,
      projectNames_contains _ _ renames unique,
      projectRows_any _ _ (fun moved => pathsOverlap [] moved) renames unique]
  have slots : AList.lookup target.virtualValues dst.logical.root =
      AList.lookup source.virtualValues src.logical.root := by
    rw [show target.virtualValues = projectRows renumber source.virtualValues from
      congrArg MemoryFrame.virtualValues image]
    exact framePlaceImage_lookup _ renames
  have addresses : AList.lookup target.addressIds dst.logical.root =
      AList.lookup source.addressIds src.logical.root := by
    rw [show target.addressIds = projectRows renumber source.addressIds from
      congrArg MemoryFrame.addressIds image]
    exact framePlaceImage_lookup _ renames
  have typed : old.rootType source.frame src.logical.root = some ty :=
    Concrete.Memory.SSARenaming.registerType_of_def found
      (formed.formed.defsNodup _ (AList.lookup_mem found)) defined
  have cls : old.classAt source.frame src.logical.root = some .virtual :=
    Concrete.Memory.SSARenaming.registerClass_of_def found defined
  have mutableRoot : ((old.mutableLocals.lookup source.frame).getD []).contains src.logical.root = true :=
    Concrete.Memory.SSARenaming.registerMutable_of_def found defined
  obtain ⟨typed', cls', mut'⟩ := erase_keptRegister_metadata valid formed found defined kept
  letI := language.typeDecidableEq
  have validOld : old.validPlace source src = true := by
    unfold Memory.validPlace
    change decide (old.classAt source.frame src.logical.root = some .virtual ∧
      (old.rootType source.frame src.logical.root >>= (fun root => List.foldlM language.fieldType root [])) = some ty) = true
    simp [cls, typed]
  have validNew : new.validPlace target dst = true := by
    unfold Memory.validPlace
    change decide (new.classAt target.frame dst.logical.root = some .virtual ∧
      (new.rootType target.frame dst.logical.root >>= (fun root => List.foldlM language.fieldType root [])) = some ty) = true
    rw [fr]
    simp [show new.classAt source.frame dst.logical.root = some .virtual from cls',
      show new.rootType source.frame dst.logical.root = some ty from typed']
  constructor
  · unfold Memory.loadValue
    change (if Memory.initializedAt target dst.logical.root [] then new.loadBacking target dst _ else none) =
      (if Memory.initializedAt source src.logical.root [] then old.loadBacking source src _ else none)
    rw [init]
    congr 1
    unfold Memory.loadBacking
    rw [validNew, validOld, live]
    simp [dst, src, BIR.register] at slots ⊢
    rw [slots]
  · unfold Memory.ownerView
    rw [addresses, related.nextAddressId, related.ownership, fr, mutableRoot,
      show ((new.mutableLocals.lookup source.frame).getD []).contains dst.logical.root = true from mut']

/-- A retained register copy has the same success or refusal in the two views.
The successful read leaves both frames at the same related checkpoint. -/
theorem RegisterRenaming.readRegisterCopy {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) (kept : reg.id ∉ erasedRegisters certificate source.frame) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    ReadRenaming certificate ssa
      (ssa.regView.metaView.readValue source (.copy (BIR.register (graphBase locals graph) reg)))
      ((erase certificate ssa).regView.metaView.readValue target
        (.copy (BIR.register (graphBase projectedLocals projected) reg))) := by
  obtain ⟨load, owners⟩ := related.registerAccess valid formed found defined kept
  dsimp only at load owners ⊢
  simp only [Memory.readValue, load, owners]
  split
  · exact trivial
  · cases ssa.regView.metaView.loadValue source (BIR.register (graphBase locals graph) reg)
    · exact trivial
    · exact ⟨rfl, related⟩

/-- Removing a whole value and its initialization entry preserves the relation
at the actual post-move checkpoint. -/
theorem RegisterRenaming.forget {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {old new : PlaceId} (mapped : framePlaceImage certificate source.frame locals graph old = some new) :
    RegisterRenaming certificate ssa (forgetWholeRead source old) (forgetWholeRead target new) := by
  obtain ⟨ls, cfg, block, found', blockFound, image⟩ := related.frame.image
  change AList.lookup ssa.functions source.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  refine ⟨⟨⟨locals, graph, block, found, blockFound, ?_⟩, related.frame.addresses, related.frame.materialized⟩,
    related.callers, related.bytes, related.ownership, related.nextAddressId, related.effects,
    related.exhausted⟩
  let renumber := framePlaceImage certificate source.frame locals graph
  have unique (key) (hit : renumber key = some new) : key = old :=
    framePlaceImage_kept_injective hit mapped
  change ({target.toMemoryFrame with
    initialized := target.initialized.erase new
    virtualValues := AList.erase target.virtualValues new
    zeroValues := AList.erase target.zeroValues new}) =
    frameImage certificate locals graph block {source.toMemoryFrame with
      initialized := source.initialized.erase old
      virtualValues := AList.erase source.virtualValues old
      zeroValues := AList.erase source.zeroValues old}
  simp only [frameImage]
  rw [projectNames_erase_kept _ _ mapped unique, projectRows_erase_kept _ _ mapped unique,
    projectRows_erase_kept _ _ mapped unique]
  simp only [image, frameImage]

theorem FrameRenaming.registerAddressAbsent
    {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryFrame language.operands.Val}
    (related : FrameRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {root : PlaceId} (virtual : graphBase locals graph ≤ root.id) :
    AList.lookup source.addressIds root = none := by
  cases hit : AList.lookup source.addressIds root with
  | none => rfl
  | some id =>
    obtain ⟨ls, cfg, rootTy, found', declared, _⟩ :=
      related.addresses _ (AList.lookup_mem hit)
    rw [found] at found'
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
    exact (Nat.not_lt_of_ge virtual (local_lt_graphBase (g := graph) (AList.lookup_mem declared))).elim

/-- A retained register move checks the same owner and operand value and
consumes that value at the translated key. Registers are detached by the
address provenance invariant of the frame relation. -/
theorem RegisterRenaming.readRegisterMove {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) (kept : reg.id ∉ erasedRegisters certificate source.frame) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    ReadRenaming certificate ssa
      (ssa.regView.metaView.readValue source (.move (BIR.register (graphBase locals graph) reg)))
      ((erase certificate ssa).regView.metaView.readValue target
        (.move (BIR.register (graphBase projectedLocals projected) reg))) := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let src := BIR.register (graphBase locals graph) reg
  let dst := BIR.register (graphBase projectedLocals projected) reg
  change ReadRenaming certificate ssa (ssa.regView.metaView.readValue source (.move src))
    ((erase certificate ssa).regView.metaView.readValue target (.move dst))
  have renames : framePlaceImage certificate source.frame locals graph src.logical.root = some dst.logical.root :=
    placeImage_of_register certificate source.frame _ _ reg kept
  have detached : AList.lookup source.addressIds src.logical.root = none :=
    related.frame.registerAddressAbsent found (Nat.le_add_right _ _)
  have detached' : AList.lookup target.addressIds dst.logical.root = none := by
    obtain ⟨ls, cfg, block, found', _, image⟩ := related.frame.image
    change AList.lookup ssa.functions source.frame = some (ls, cfg) at found'
    rw [found] at found'
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
    have table := congrArg MemoryFrame.addressIds image
    change target.addressIds = projectRows (framePlaceImage certificate source.frame locals graph)
      source.addressIds at table
    rw [table, framePlaceImage_lookup _ renames, detached]
  obtain ⟨load, owners⟩ := related.registerAccess valid formed found defined kept
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  let srcOwner := old.ownerView source src.logical.root ty .owned
  let dstOwner := new.ownerView target dst.logical.root ty .owned
  rw [show old.readValue source (.move src) = _ from
    readWholeMove (ty := ty) (storage := .virtual) detached,
    show new.readValue target (.move dst) = _ from
    readWholeMove (ty := ty) (storage := .virtual) detached']
  change ReadRenaming certificate ssa
    (do
      let _ ← Own.move srcOwner.1 srcOwner.2
      let value ← old.loadValue source src
      return (value, forgetWholeRead source src.logical.root))
    (do
      let _ ← Own.move dstOwner.1 dstOwner.2
      let value ← new.loadValue target dst
      return (value, forgetWholeRead target dst.logical.root))
  rw [show new.loadValue target dst = old.loadValue source src from load,
    show dstOwner = srcOwner from owners]
  cases Own.move srcOwner.1 srcOwner.2 with
  | none => exact trivial
  | some permission =>
    cases old.loadValue source src with
    | none => exact trivial
    | some value => exact ⟨rfl, related.forget found renames⟩

/-- The real register-view decoder selects the literal, copy, or move rule.
A well-formed surviving definition supplies the metadata for either register rule. -/
theorem RegisterRenaming.readSSA {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {ty : language.operands.Ty} (operand : SSARead _ lang.literal ty)
    (declared : ∀ reg, operand = .value reg →
      ⟨ty, reg⟩ ∈ graphDefs graph ∧ reg.id ∉ erasedRegisters certificate source.frame) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    ReadRenaming certificate ssa
      (ssa.regView.metaView.readValue source (BIR.registerRead (graphBase locals graph) operand))
      ((erase certificate ssa).regView.metaView.readValue target
        (BIR.registerRead (graphBase projectedLocals projected) operand)) := by
  cases operand with
  | literal literal => exact related.readLiteral literal
  | value reg =>
    obtain ⟨defined, kept⟩ := declared reg rfl
    dsimp only [BIR.registerRead]
    split
    · exact related.readRegisterCopy valid formed found defined kept
    · exact related.readRegisterMove valid formed found defined kept

/-- Operand batches use the declaration of the starting activation throughout.
Individual reads preserve that activation, so subsequent reads need no
intermediate declaration witnesses. -/
theorem RegisterRenaming.readSSAOperands {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    (args : List (Sigma (SSARead language.operands.Ty lang.literal)))
    (declared : ∀ arg ∈ args, ∀ reg, arg.2 = .value reg →
      ⟨arg.1, reg⟩ ∈ graphDefs graph ∧ reg.id ∉ erasedRegisters certificate source.frame) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    ReadRenaming certificate ssa
      (ssa.regView.metaView.readOperands (args.map (BIR.operand (graphBase locals graph))) source)
      ((erase certificate ssa).regView.metaView.readOperands
        (args.map (BIR.operand (graphBase projectedLocals projected))) target) := by
  apply RegisterRenaming.readOperands args _ _ (fn := source.frame) _ rfl related
  intro arg member p q same relation
  have reads := relation.readSSA valid formed (same.symm ▸ found) arg.2
    (fun reg operand => same.symm ▸ declared arg member reg operand)
  simpa only [BIR.operand, same] using reads

private theorem definition_of_lookup {graph : SSAGraph lang} {ty : language.operands.Ty}
    {reg : SSAValue _ ty} {site : DefSite}
    (found : AList.lookup (registerFunctionDefTable (normalizeSSAGraph graph)) reg.id = some (ty, site)) :
    ⟨ty, reg⟩ ∈ graphDefs graph := by
  have member := AList.lookup_mem found
  obtain ⟨normalized, inGraph, entry⟩ := List.mem_flatMap.mp member
  simp only [normalizeSSAGraph] at inGraph
  obtain ⟨block, originalMember, eq⟩ := List.mem_map.mp inGraph
  subst normalized
  apply List.mem_flatMap.mpr
  refine ⟨block, originalMember, ?_⟩
  rcases List.mem_append.mp entry with param | op
  · apply List.mem_append_left
    obtain ⟨⟨actualTy, actual⟩, present, same⟩ := List.mem_map.mp param
    have tyEq : actualTy = ty := congrArg (fun row : Nat × (language.operands.Ty × DefSite) => row.2.1) same
    subst actualTy
    have idEq : actual.id = reg.id := congrArg Prod.fst same
    have regEq : actual = reg := by cases actual; cases reg; exact congrArg SSAValue.mk idEq
    exact regEq ▸ present
  · apply List.mem_append_right
    obtain ⟨⟨instr, pc⟩, inBody, defs⟩ := List.mem_flatMap.mp op
    refine List.mem_flatMap.mpr ⟨instr, List.fst_mem_of_mem_zipIdx inBody, ?_⟩
    obtain ⟨⟨id, declTy⟩, member, same⟩ := List.mem_map.mp defs
    have idStored : id = reg.id := congrArg Prod.fst same
    have tyStored : declTy = ty := congrArg (fun row : Nat × (language.operands.Ty × DefSite) => row.2.1) same
    subst id
    subst declTy
    obtain ⟨⟨actualTy, actual⟩, present, same⟩ := List.mem_map.mp member
    have tyEq : actualTy = ty := congrArg Prod.snd same
    subst actualTy
    have idEq : actual.id = reg.id := congrArg Prod.fst same
    have regEq : actual = reg := by cases actual; cases reg; exact congrArg SSAValue.mk idEq
    exact regEq ▸ present

private theorem source_function_formation {ssa : SSA lang profile} {fn : FnId} {locals graph}
    (formed : ssa.RegisterFormation (language := language))
    (found : AList.lookup ssa.functions fn = some (locals, graph)) :
    FunctionRegisterFormed language (RegisterIR.ssa ssa).normalize fn locals (normalizeSSAGraph graph) := by
  have checked : (RegisterIR.ssa ssa).normalize.Formed language := formed
  exact checked.2.2.2.2.2.2.2.2.2.2 (fn, locals, normalizeSSAGraph graph)
    (List.mem_map_of_mem (AList.lookup_mem found))

/-- The fetched instruction supplies both the declaration and retention of
each of its decoded register destinations. -/
theorem retained_instruction_definition {certificate : List ZSTComponent} {fn : FnId}
    {graph : SSAGraph lang} {block : SSABlock lang} (inGraph : block ∈ graph.blocks.toList)
    {pc : Nat} {op : SSAOp lang} (fetch : block.body[pc]? = some op)
    (retained : owner certificate fn op = none) {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ opDefs op) :
    ⟨ty, reg⟩ ∈ graphDefs graph ∧ reg.id ∉ erasedRegisters certificate fn := by
  constructor
  · exact List.mem_flatMap.mpr ⟨block, inGraph, List.mem_append_right _ (List.mem_flatMap.mpr
      ⟨op, List.mem_of_getElem? fetch, defined⟩)⟩
  · intro erased
    obtain ⟨component, member, used⟩ := List.mem_flatMap.mp erased
    obtain ⟨included, fnEq⟩ := List.mem_filter.mp member
    have mentions : SSAOp.mentionsZST component op = true := by
      unfold SSAOp.mentionsZST
      exact Bool.or_eq_true_iff.mpr (.inr (List.any_eq_true.mpr
        ⟨(reg.id, ty), List.mem_append_left _
          (List.mem_map.mpr ⟨⟨ty, reg⟩, defined, rfl⟩), List.contains_iff_mem.mpr used⟩))
    exact List.find?_eq_none.mp retained component included (Bool.and_eq_true_iff.mpr ⟨fnEq, mentions⟩)

/-- Formation validates the local places at the actual fetch. -/
theorem retained_instruction_localOk {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {fn : FnId} {locals graph} (found : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (inGraph : block ∈ graph.blocks.toList)
    {pc : Nat} {op : SSAOp lang} (fetch : block.body[pc]? = some op) :
    ssaOpLocalOk language ssa.declarations profile.memoryTarget ssa.signatures locals op = true := by
  obtain ⟨_, _, _, _, _, _, _, _, blocks⟩ := source_function_formation formed found
  have blockCheck := blocks _ (List.mem_map_of_mem inGraph)
  exact (blockCheck.2.2.2.2 (op, pc) (List.mk_mem_zipIdx_iff_getElem?.mpr fetch)).1

/-- Each destination of a retained fetched instruction survives the erasure.
A register destination is a retained definition; a place destination names a
root that formation declares and the certificate keeps. -/
theorem retained_destination {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {fn : FnId} {locals graph} (found : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (inGraph : block ∈ graph.blocks.toList)
    {pc : Nat} {origin : Origin} {inst : SSAInst lang}
    (fetch : block.body[pc]? = some (.located origin inst))
    (retained : owner certificate fn (.located origin inst : SSAOp lang) = none)
    {dest : Sigma (SSADest language.operands.Ty)}
    (defines : ∀ v ∈ destDefs dest.2, v ∈ opDefs (.located origin inst : SSAOp lang))
    (names : ∀ root ∈ dest.2.roots, root ∈ SSAOp.placeRoots (.located origin inst : SSAOp lang))
    (checked : ∀ fact ∈ dest.2.formationOperands, fact ∈ inst.formationFacts.operands) :
    DestRetained certificate fn locals graph dest := by
  obtain ⟨ty, dest⟩ := dest
  cases dest with
  | reg v => exact retained_instruction_definition inGraph fetch retained (defines _ (by simp [destDefs]))
  | place place =>
    have kept := keptOperation_root_kept retained (names place.root (by simp [SSADest.roots]))
    have localOk := retained_instruction_localOk formed found inGraph fetch
    simp only [ssaOpLocalOk, Bool.and_eq_true, InstructionFacts.check, List.all_eq_true] at localOk
    have placeOk := localOk.1.2.1 _ (checked (.place place) (by simp [SSADest.formationOperands]))
    cases declared : AList.lookup locals place.root with
    | none => simp [OperandFact.check, placeValid, declared] at placeOk
    | some nominal => exact ⟨⟨nominal, declared⟩, kept⟩

/-- Every register used at a retained fetched instruction has a surviving
definition of the type of that use. -/
theorem retained_instruction_use {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {fn : FnId} {locals graph} (found : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (inGraph : block ∈ graph.blocks.toList)
    {pc : Nat} {op : SSAOp lang} (fetch : block.body[pc]? = some op)
    (retained : owner certificate fn op = none) {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (use : (reg.id, ty) ∈ op.regUses) :
    ⟨ty, reg⟩ ∈ graphDefs graph ∧ reg.id ∉ erasedRegisters certificate fn := by
  have checked := source_function_formation formed found
  obtain ⟨_, _, _, _, _, _, _, _, blocks⟩ := checked
  have blockCheck := blocks _ (List.mem_map_of_mem inGraph)
  obtain ⟨site, definition, _⟩ := (blockCheck.2.2.2.2 (op, pc)
    (List.mk_mem_zipIdx_iff_getElem?.mpr fetch)).2 _ use
  exact ⟨definition_of_lookup definition, keptOperation_register_kept retained use⟩

/-- The terminator's test, branch arguments and return operands likewise
obtain their retained declaration from the validator and the certificate. -/
theorem retained_terminator_use {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {fn : FnId} {locals graph} (found : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (inGraph : block ∈ graph.blocks.toList)
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (use : (reg.id, ty) ∈ (RegTerminator.ofSSA block.ending).regUses) :
    ⟨ty, reg⟩ ∈ graphDefs graph ∧ reg.id ∉ erasedRegisters certificate fn := by
  have checked := source_function_formation formed found
  obtain ⟨_, _, _, _, _, _, _, _, blocks⟩ := checked
  have blockCheck := blocks _ (List.mem_map_of_mem inGraph)
  obtain ⟨site, definition, _⟩ := blockCheck.2.2.2.1 _ use
  exact ⟨definition_of_lookup definition, terminator_register_kept valid found inGraph use⟩

/-- The actual decoder saves a retained call destination as the decoded image
of one retained SSA destination at the caller's two register bases. -/
theorem retained_call_destination {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {fn : FnId} {locals graph} (found : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (inGraph : block ∈ graph.blocks.toList)
    {pc : Nat} {origin : Origin} {callee : FnId}
    {destination : Option (Sigma (SSADest language.operands.Ty))} {args checks}
    (fetch : block.body[pc]? = some (.located origin (.call callee destination args checks)))
    (retained : owner certificate fn (.located origin (.call callee destination args checks) : SSAOp lang) = none) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}
    let projectedLocals := locals.filter (fun (root, _) => !(erasedRoots certificate fn).contains root)
    DestinationRenaming certificate fn locals graph
      (destination.map (fun d => ⟨d.1, decodeDest (graphBase locals graph) d.2⟩))
      (destination.map (fun d => ⟨d.1, decodeDest (graphBase projectedLocals projected) d.2⟩)) := by
  refine ⟨destination, ?_, by cases destination <;> rfl, by cases destination <;> rfl⟩
  intro d member
  apply retained_destination formed found inGraph fetch retained
  · intro v defined
    cases destination with
    | none => cases member
    | some dest =>
      obtain rfl := List.mem_singleton.mp member
      exact defined
  · intro root named
    simp only [SSAOp.placeRoots]
    exact List.mem_flatMap.mpr ⟨d, member, named⟩
  · intro fact listed
    simp only [SSAInst.formationFacts]
    exact List.mem_append_right _ (List.mem_flatMap.mpr ⟨d, member, listed⟩)

/-- A retained call reads the same arguments in order, including moves.
After the reads, the actual continuation saves the advanced caller frame
and the destination decoded at the caller's register base. -/
theorem RegisterRenaming.retainedCallEntry {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target)
    {locals graph} (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {origin : Origin} {callee : FnId} {destination : Option (Sigma (SSADest language.operands.Ty))}
    {args checks}
    (fetch : block.body[source.instruction]? = some (.located origin (.call callee destination args checks)))
    (retained : owner certificate source.frame (.located origin (.call callee destination args checks) : SSAOp lang) = none)
    {calleeLocals calleeGraph} {entry : SSABlock lang}
    (calleeFound : AList.lookup ssa.functions callee = some (calleeLocals, calleeGraph))
    (entryFound : calleeGraph.blocks.toList.find? (·.id == calleeGraph.entry) = some entry) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let leftBase := graphBase locals graph
    let rightBase := graphBase projectedLocals projected
    let leftDst := destination.map (fun d => ⟨d.1, decodeDest leftBase d.2⟩)
    let rightDst := destination.map (fun d => ⟨d.1, decodeDest rightBase d.2⟩)
    ReadRenaming certificate ssa
      ((ssa.regView.metaView.readOperands (args.map (BIR.operand leftBase)) source).map
        (fun (values, afterRead) => (values, Memory.CallAt.arrive callee calleeGraph.entry leftDst afterRead)))
      (((erase certificate ssa).regView.metaView.readOperands (args.map (BIR.operand rightBase)) target).map
        (fun (values, afterRead) => (values, Memory.CallAt.arrive callee calleeGraph.entry rightDst afterRead))) := by
  dsimp only
  have inGraph := List.mem_of_find?_eq_some blockFound
  have reads := related.readSSAOperands valid formed found args (by
    rintro ⟨ty, operand⟩ member reg eq
    change operand = .value reg at eq
    rw [eq] at member
    exact retained_instruction_use formed found inGraph fetch retained
      (List.mem_filterMap.mpr ⟨⟨ty, .value reg⟩, member, rfl⟩))
  dsimp only at reads
  generalize leftRun : ssa.regView.metaView.readOperands _ source = left at reads ⊢
  generalize rightRun : (erase certificate ssa).regView.metaView.readOperands _ target = right at reads ⊢
  rcases left with _ | ⟨value, afterRead⟩ <;> rcases right with _ | ⟨value', afterRead'⟩
  · exact trivial
  · exact False.elim reads
  · exact False.elim reads
  · obtain ⟨rfl, after⟩ := reads
    have point := Memory.readOperands_frame leftRun
    have advanced := after.advance (point.frame.symm ▸ found) (point.block.symm ▸ blockFound)
      (point.instruction.symm ▸ fetch) (point.frame.symm ▸ retained)
    refine ⟨rfl, after.callCheckpoint ⟨advanced.frame, ?_⟩ calleeFound entryFound⟩
    intro callerLocals callerGraph callerFound
    change AList.lookup ssa.functions afterRead.frame = some (callerLocals, callerGraph) at callerFound
    rw [point.frame, found] at callerFound
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj callerFound)
    change DestinationRenaming certificate afterRead.frame locals graph _ _
    rw [point.frame]
    exact retained_call_destination formed found inGraph fetch retained

end Concrete.SSA.ZSTErasure
