import Concrete.Memory.SSARenamingComplete.Keys
import Concrete.Memory.SSAStaticCheck
import Concrete.Memory.Slice0Form

/-!
# The static checks accept the producer's output

The program-wide tables of the producer's candidate for a scoped slice-0 program: the header is
copied, the one function is defined in both, every local is virtual, so no frame obligation is left,
and the two programs have the same origins.
-/

namespace Concrete.Memory.SSAStaticCheck

open Concrete.Interfaces ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.SSARenamingCheck Concrete.Memory.Slice0Shape
open ReferenceSSA ReferenceSSA.Register
open Concrete.Core.LowerMIR (byteTy)

variable {slice : Slice} {profile : Profile} (site : Occurrence)

/-! ## The header -/

mutual
theorem passes_equalLayout : (a : Layout) → Passes (equalLayout site a a)
  | ⟨_, _, fields⟩ => (passes_requireEq site rfl).seq fun _ => (passes_requireEq site rfl).seq fun _ =>
      (passes_equalFields fields).seq fun _ => .pure trivial

theorem passes_equalFields : (a : LayoutFields) → Passes (equalFields site a a)
  | .nil => .pure trivial
  | .cons _ _ child rest => (passes_requireEq site rfl).seq fun _ => (passes_requireEq site rfl).seq fun _ =>
      (passes_equalLayout child).seq fun _ => (passes_equalFields rest).seq fun _ => .pure trivial
end

theorem passes_checkHeaderMetered {m : Mem slice profile} {s : Reg slice profile} (project)
    (entry : s.entry = m.entry) (layouts : s.layouts = m.layouts) (signatures : s.signatures = m.signatures)
    (declarations : s.declarations = m.declarations) : Passes (checkHeaderMetered m s site project) :=
  (passes_requireEq site entry).seq fun _ =>
  (passes_requireListEqual site layouts fun _ _ => passes_requireRowEqual (passes_requireEq site rfl)
    (passes_requireListEqual site rfl fun _ _ => passes_requireRowEqual (passes_requireEq site rfl)
      (passes_equalLayout site _))).seq fun _ =>
  (passes_requireListEqual site signatures fun _ _ => passes_requireRowEqual (passes_requireEq site rfl)
    ((passes_requireListEqual site rfl fun _ _ => passes_requireEq site rfl).seq fun _ =>
      (passes_requireEq (α := Option EarlyTy) site rfl).seq fun _ => .pure trivial)).seq fun _ =>
  (passes_requireListEqual site declarations fun _ _ => passes_requireRowEqual (passes_requireEq site rfl)
    ((passes_requireEq site rfl).seq fun _ => (passes_requireEq site rfl).seq fun _ =>
      (passes_requireListEqual site rfl fun _ _ => passes_requireRowEqual (passes_requireEq site rfl)
        (passes_requireEq site rfl)).seq fun _ => .pure trivial)).seq fun _ => .pure trivial

/-! ## Definitions, frames and mutable locals -/

theorem passes_checkDefinedMetered {m : Mem slice profile} {s : Reg slice profile} (sourceIndex : KeyIndex m.functions)
    (targetIndex : KeyIndex s.functions)
    (same : ∀ fn, (AList.lookup m.functions fn).isSome = (AList.lookup s.functions fn).isSome) :
    Passes (checkDefinedMetered m s site sourceIndex targetIndex) :=
  (passes_meteredMap site fun _ _ => .pure trivial).seq fun _ => (passes_meteredMap site
      fun _ _ => .pure trivial).seq fun _ =>
  (passes_meteredAppend site _ _).seq fun _ => (passes_requireEach site fun fn _ =>
    (passes_indexFind site sourceIndex fn).seq fun ⟨_, source⟩ => (passes_indexFind site targetIndex fn).seq
        fun ⟨_, target⟩ =>
    (passes_require site ((congrArg _ source).trans ((same fn).trans (congrArg _ target.symm)))).seq
        fun _ => .pure trivial).seq fun _ => .pure trivial

theorem passes_checkMutableMetered {m : Mem slice profile} {s : Reg slice profile} (storageIndex : KeyIndex m.storage)
    (source : m.mutableLocals = []) (target : s.mutableLocals = []) :
    Passes (checkMutableMetered m s site storageIndex) := by
  refine Passes.seq (passes_meteredMap site fun row member => by rw [source] at member; cases member)
    fun ⟨_, same⟩ => ?_
  exact (passes_requireListEqual site (target.trans (by rw [source] at same; exact same.symm)) fun _ member => by
    rw [target] at member; cases member).seq fun _ => .pure trivial

/-- No local is materialized, so there is no frame to compare. -/
theorem passes_checkFrameRows {locals physical : LocalTypes EarlyTy} {classes : AList PlaceId StorageClass}
    {sourceMutable targetMutable : List PlaceId} (localIndex : KeyIndex locals) (physicalIndex : KeyIndex physical)
    (classIndex : KeyIndex classes) (sourceSet : KeySet sourceMutable) (targetSet : KeySet targetMutable) :
    {rows : LocalTypes EarlyTy} → (∀ row ∈ rows, AList.lookup classes row.1 ≠ some .materialized) →
    Passes (checkFrameRows site localIndex physicalIndex classIndex sourceSet targetSet rows)
  | [], _ => .pure trivial
  | (root, ty) :: _, virtual => by
    refine (passes_indexFind site localIndex root).seq fun declared =>
        (passes_indexFind site classIndex root).seq fun classified =>
      (passes_meteredEq site _ _).seq fun _ => ?_
    dsimp only
    rw [dite_eq_right fun both => virtual _ (.head _) (classified.property.symm.trans both.2)]
    exact Passes.seq (.pure trivial) fun _ => (passes_checkFrameRows localIndex physicalIndex classIndex sourceSet targetSet
      fun row member => virtual row (.tail _ member)).seq fun _ => .pure trivial

theorem passes_checkFrameMetered {m : Mem slice profile} {s : Reg slice profile} {locals graph}
    (found : AList.lookup m.functions site.fn = some (locals, graph)) (header) (unique)
    (targetIndex : KeyIndex s.functions) (storageIndex : KeyIndex m.storage)
        (sourceMutability : KeyIndex m.mutableLocals)
    (targetMutability : KeyIndex s.mutableLocals) {target} (defined : AList.lookup s.functions site.fn = some target)
    (virtual : ∀ row ∈ locals, AList.lookup ((AList.lookup m.storage site.fn).getD []) row.1 ≠ some .materialized) :
    Passes (checkFrameMetered m s site found header unique targetIndex storageIndex sourceMutability targetMutability) :=
  (passes_indexFind site targetIndex site.fn).seq fun hit => (passes_requireSome site hit defined).total.seq fun _ =>
  (passes_indexFind site storageIndex site.fn).seq fun ⟨_, classes⟩ =>
  (passes_indexFind site sourceMutability site.fn).seq fun _ =>
      (passes_indexFind site targetMutability site.fn).seq fun _ =>
  (passes_indexBuild site _).seq fun localIndex => (passes_indexBuild site _).seq fun physicalIndex =>
  (passes_indexBuild site _).seq fun classIndex => (passes_setBuild site _).seq fun sourceSet =>
  (passes_setBuild site _).seq fun targetSet =>
  (passes_checkFrameRows site localIndex physicalIndex classIndex sourceSet targetSet
    (classes ▸ virtual)).seq fun _ => .pure trivial

/-! ## Origins -/

theorem passes_originRows {I P T : Type} (functions : AList FnId (LocalTypes EarlyTy × CFG P I T))
    (origin : I → Option Origin) (ending : T → List Origin) : Passes (originRows site functions origin ending) :=
  (passes_meteredFlatMap site fun row _ => (passes_meteredArrayRows site row.2.2.blocks).seq fun _ =>
    (passes_meteredFlatMap site fun _ _ => (passes_meteredFilterMap site _ _).seq fun _ =>
      (passes_meteredAppend site _ _).seq fun _ => (passes_meteredAppend site _ _).seq fun _ => .pure trivial).seq
      fun _ => .pure trivial).total

theorem passes_checkOriginsMetered {m : Mem slice profile} {s : Reg slice profile}
    (same : ∀ o, o ∈ m.origins ↔ o ∈ s.origins) :
    Passes (checkOriginsMetered m s site) := by
  refine (passes_originRows site _ _ _).seq fun ⟨source, isSource⟩ => (passes_originRows site _ _ _).seq
      fun ⟨target, isTarget⟩ =>
    (passes_setBuild site _).seq fun sourceIndex => (passes_setBuild site _).seq fun targetIndex => ?_
  obtain rfl : source = m.origins := isSource.trans (by simp only [List.filterMap_eq_map]; rfl)
  obtain rfl : target = s.origins := isTarget.trans (by
    unfold SSA.origins CFG.registerOrigins
    congr 1; funext row; congr 1; funext block; congr 2
    apply congrArg (List.filterMap · block.body)
    funext op; cases op <;> rfl)
  exact (passes_requireEach site fun o member => passes_requireMember site _
      ((same o).mpr ((targetIndex.mem_keys o).mp member))).seq fun _ =>
    (passes_requireEach site fun o member => passes_requireMember site _
      ((same o).mp ((sourceIndex.mem_keys o).mp member))).seq fun _ => .pure trivial

/-- Each row's origin is on an operation or a boundary of its segment. -/
theorem lowers_origins {all rows : List Row} {ret : Slice0.Atom} {env : Env slice} {nr nb : Nat}
    {seg : LoweredSegment slice}
    (lowers : Lowers all ret rows env nr nb seg) : ∀ o ∈ rows.map (·.origin),
      o ∈ bodyOrigins seg.body ++ seg.boundaryOrigins ++ seg.extraBlocks.flatMap blockOrigins := by
  induction lowers with
  | ret => exact nofun
  | atom _ _ _ ih =>
    intro o member
    rcases List.mem_cons.mp member with rfl | member
    · simp
    · have := ih o member
      simp only [List.mem_append, List.mem_cons] at this ⊢
      grind
  | discharged _ _ _ _ ih =>
    intro o member
    rcases List.mem_cons.mp member with rfl | member
    · simp
    · have := ih o member
      simp only [bodyOrigins, List.filterMap_cons, List.mem_append, List.mem_cons] at this ⊢
      grind
  | residual _ _ _ _ ih =>
    intro o member
    rcases List.mem_cons.mp member with rfl | member
    · simp
    · have := ih o member
      simp only [residualBlocks, List.flatMap_cons, blockOrigins, List.mem_append] at this ⊢
      grind

theorem passes_checkOrigins_producer (project : SourcePathSpan.Project) {rows : List Row} {ret : Slice0.Atom}
    (last : Origin)
    {seg : LoweredSegment slice} (lowers : Lowers rows ret rows Env.empty 0 1 seg)
    (ok : SegOk [] 0 1 (rows.map (·.origin)) seg) :
    Passes (checkOriginsMetered (memoryOf (profile := profile) project rows ret last)
      (candidate (memoryOf project rows ret last) (ssaFunctions seg last)) site) := by
  have sources (o : Origin) : o ∈ (memoryOf (slice := slice) (profile := profile) project rows ret last).origins ↔
      o ∈ last :: rows.map (·.origin) := by
    simp only [Memory.origins, CFG.origins, memoryOf, memBlock, memBody, List.flatMap_cons, List.flatMap_nil, List.append_nil,
      List.map_flatMap, List.mem_append, List.mem_flatMap, List.mem_cons, List.mem_map, Terminator.origins]
    grind
  have targets (o : Origin) : o ∈ (ssaBlocks seg last).flatMap blockOrigins ↔ o ∈ last :: rows.map (·.origin) := by
    refine ⟨fun member => ?_, fun member => ?_⟩
    · obtain ⟨_, inside, here⟩ := List.mem_flatMap.mp member
      exact ssaBlocks_origins ok inside here
    · have := lowers_origins lowers o
      simp only [ssaBlocks, List.flatMap_cons, blockOrigins, List.mem_append, List.mem_cons] at this member ⊢
      grind
  have ssa : (candidate (memoryOf (slice := slice) (profile := profile) project rows ret last)
      (ssaFunctions seg last)).origins =
      (ssaBlocks seg last).flatMap blockOrigins := by
    refine (List.append_nil _).trans ?_
    change (ssaBlocks seg last).flatMap (fun block => _ ++ block.boundaryOrigins ++ block.ending.origins) = _
    congr 1; funext block; unfold blockOrigins bodyOrigins; congr 2
    apply congrArg (List.filterMap · block.body)
    funext op; cases op <;> rfl
  exact passes_checkOriginsMetered site fun o => (sources o).trans (ssa ▸ (targets o).symm)

end Concrete.Memory.SSAStaticCheck
