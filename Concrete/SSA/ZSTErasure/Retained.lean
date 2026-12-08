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

end Concrete.SSA.ZSTErasure
