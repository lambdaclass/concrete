import Concrete.SSA.ZSTErasure.Projection
import Concrete.Memory.SSARenamingPlacement

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem lookup_mapOnKeys {K A B : Type} [DecidableEq K] (xs : AList K A)
    (f : K → A → B) (key : K) :
    AList.lookup (List.map (fun row => (row.1, f row.1 row.2)) xs) key =
      (AList.lookup xs key).map (f key) := by
  induction xs with
  | nil => rfl
  | cons row rest ih =>
    obtain ⟨k, a⟩ := row
    simp only [List.map_cons, AList.lookup]
    split
    · rename_i same
      subst k
      rfl
    · exact ih

private theorem lookup_filterOnKeys {K A : Type} [DecidableEq K] (xs : AList K A)
    (kept : K → Bool) (key : K) (keep : kept key = true) :
    AList.lookup (xs.filter fun row => kept row.1) key = AList.lookup xs key := by
  induction xs with
  | nil => rfl
  | cons row rest ih =>
    obtain ⟨k, a⟩ := row
    by_cases equal : k = key
    · subst k
      simp [keep, AList.lookup]
    · cases test : kept k <;> simp [AList.lookup, equal, test, ih]

/-- The projected view retains every layout used by a kept materialized root. -/
theorem erase_layoutAt_kept (certificate : List ZSTComponent) (ssa : SSA lang profile)
    (fn : FnId) (root : PlaceId) (kept : root ∉ erasedRoots certificate fn) :
    (erase certificate ssa).regView.metaView.layoutAt fn root =
      ssa.regView.metaView.layoutAt fn root := by
  let project (owner : FnId) (layouts : AList PlaceId Layout) :=
    layouts.filter fun entry => !(erasedRoots certificate owner).contains entry.1
  change (AList.lookup (List.map (fun row => (row.1, project row.1 row.2)) ssa.layouts) fn).bind
      (AList.lookup · root) =
    (AList.lookup ssa.layouts fn).bind (AList.lookup · root)
  rw [lookup_mapOnKeys ssa.layouts project fn]
  cases found : AList.lookup ssa.layouts fn with
  | none => rfl
  | some layouts =>
    simpa only [Option.map_some, Option.bind_some] using
      lookup_filterOnKeys layouts (fun key => !(erasedRoots certificate fn).contains key) root (by
        simpa [List.contains_eq_mem] using kept)

/-- Lookup of a stored function follows the deterministic projection of that same function. -/
theorem erase_function_lookup {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {fn : FnId} {locals graph} (found : AList.lookup ssa.functions fn = some (locals, graph)) :
    AList.lookup (erase certificate ssa).functions fn = some
      (locals.filter (fun row => !(erasedRoots certificate fn).contains row.1),
        {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}) := by
  let project (owner : FnId) (row : LocalTypes language.operands.Ty × SSAGraph lang) :=
    (row.1.filter fun item => !(erasedRoots certificate owner).contains item.1,
      {row.2 with blocks := row.2.blocks.map (eraseBlock certificate owner)})
  change AList.lookup (List.map (fun row => (row.1, project row.1 row.2)) ssa.functions) fn = _
  rw [lookup_mapOnKeys ssa.functions project fn, found]
  rfl

/-- The original materialized root keeps its nominal type and class in the projected frame. -/
theorem erase_keptLocal_metadata {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {fn : FnId} {locals graph} (functionFound : AList.lookup ssa.functions fn = some (locals, graph))
    {root : PlaceId} {ty : language.operands.Ty} (declared : AList.lookup locals root = some ty)
    (kept : root ∉ erasedRoots certificate fn) :
    (erase certificate ssa).regView.metaView.rootType fn root = some ty ∧
      (erase certificate ssa).regView.metaView.classAt fn root = some .materialized := by
  have located := erase_function_lookup (certificate := certificate) functionFound
  let retain (r : PlaceId) := !(erasedRoots certificate fn).contains r
  have keep : retain root = true := by simpa [retain, List.contains_eq_mem] using kept
  have target : AList.lookup (locals.filter (fun row => retain row.1)) root = some ty :=
    (lookup_filterOnKeys locals retain root keep).trans declared
  exact ⟨Concrete.Memory.SSARenaming.registerType_of_local located target,
    Concrete.Memory.SSARenaming.registerClass_of_local located target⟩

/-- Filtering the body keeps a retained register definition with its original type.
The decoded register root changes by the difference between the two frame bases. -/
theorem erase_keptRegister_class
    {certificate : List ZSTComponent} {ssa : SSA lang profile} {fn : FnId} {locals graph}
    (functionFound : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (blockFound : block ∈ graph.blocks.toList)
    {op : SSAOp lang} (opFound : op ∈ block.body) (retained : owner certificate fn op = none)
    {ty : language.operands.Ty} {reg : SSAValue _ ty} (defined : ⟨ty, reg⟩ ∈ opDefs op) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate fn).contains row.1)
    let base := graphBase projectedLocals projected
    (erase certificate ssa).regView.metaView.classAt fn (BIR.register base reg).logical.root =
      some .virtual := by
  apply Concrete.Memory.SSARenaming.registerClass_of_def (erase_function_lookup functionFound)
  unfold graphDefs
  apply List.mem_flatMap.mpr
  refine ⟨eraseBlock certificate fn block, ?_, ?_⟩
  · simpa only [Array.toList_map] using List.mem_map_of_mem blockFound
  · apply List.mem_append_right
    exact List.mem_flatMap.mpr ⟨op, List.mem_filter.mpr ⟨opFound, by simp [retained]⟩, defined⟩

/-- A retained instruction cannot read, write, or address the root of an erased component. -/
theorem keptOperation_root_kept {certificate : List ZSTComponent} {fn : FnId} {op : SSAOp lang}
    (retained : owner certificate fn op = none) {root : PlaceId} (referenced : root ∈ op.placeRoots) :
    root ∉ erasedRoots certificate fn := by
  intro erased
  obtain ⟨component, included, member⟩ := List.mem_flatMap.mp erased
  obtain ⟨certified, frame⟩ := List.mem_filter.mp included
  have mentions : op.mentionsZST component = true := by
    unfold SSAOp.mentionsZST
    exact Bool.or_eq_true_iff.mpr (.inl (List.any_eq_true.mpr
      ⟨root, referenced, List.contains_iff_mem.mpr member⟩))
  exact List.find?_eq_none.mp retained component certified (Bool.and_eq_true_iff.mpr ⟨frame, mentions⟩)

end Concrete.SSA.ZSTErasure
