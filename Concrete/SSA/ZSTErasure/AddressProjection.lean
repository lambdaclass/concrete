import Concrete.SSA.ZSTErasure.ProjectedFrame

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem materialized_key_preimage {certificate : List ZSTComponent} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang} {root : PlaceId}
    (below : root.id < graphBase (locals.filter (fun row => !(erasedRoots certificate fn).contains row.1))
      {graph with blocks := graph.blocks.map (eraseBlock certificate fn)})
    {key : PlaceId} (image : framePlaceImage certificate fn locals graph key = some root) : key = root := by
  by_cases localKey : key.id < graphBase locals graph
  · unfold framePlaceImage placeImage at image
    simp only [localKey, ↓reduceIte] at image
    split at image
    · contradiction
    · exact Option.some.inj image
  · have keyId := placeImage_virtual_key certificate fn _ _ key (Nat.le_of_not_gt localKey) image
    change root.id = graphBase (locals.filter (fun row => !(erasedRoots certificate fn).contains row.1))
      {graph with blocks := graph.blocks.map (eraseBlock certificate fn)} +
        (key.id - graphBase locals graph) at keyId
    omega

private theorem projectRows_any {V : Type} (renumber : PlaceId → Option PlaceId)
    (table : AList PlaceId V) (root : PlaceId) (predicate : V → Bool)
    (fixed : renumber root = some root) (preimage : ∀ name, renumber name = some root → name = root) :
    (projectRows renumber table).any (fun (owner, value) => owner == root && predicate value) =
      table.any (fun (owner, value) => owner == root && predicate value) := by
  induction table with
  | nil => rfl
  | cons row tail ih =>
    obtain ⟨owner, value⟩ := row
    by_cases equal : owner = root
    · subst owner
      unfold projectRows at ih ⊢
      simp only [List.filterMap_cons, fixed, Option.map_some, List.any_cons, ih]
    · have unequal : (owner == root) = false := beq_eq_false_iff_ne.mpr equal
      cases image : renumber owner with
      | none =>
        unfold projectRows at ih ⊢
        simp only [List.filterMap_cons, image, Option.map_none, List.any_cons, unequal,
          Bool.false_and, Bool.false_or, ih]
      | some renamed =>
        have distinct : renamed ≠ root := fun same => equal (preimage owner (same ▸ image))
        have different : (renamed == root) = false := beq_eq_false_iff_ne.mpr distinct
        unfold projectRows at ih ⊢
        simp only [List.filterMap_cons, image, Option.map_some, List.any_cons, unequal, different,
          Bool.false_and, Bool.false_or, ih]

private theorem projectNames_contains (renumber : PlaceId → Option PlaceId)
    (keys : List PlaceId) (root : PlaceId)
    (fixed : renumber root = some root) (preimage : ∀ name, renumber name = some root → name = root) :
    (keys.filterMap renumber).contains root = keys.contains root := by
  apply Bool.eq_iff_iff.mpr
  simp only [List.contains_iff_mem, List.mem_filterMap]
  constructor
  · rintro ⟨key, member, image⟩
    exact preimage key image ▸ member
  · exact fun member => ⟨root, member, fixed⟩

private theorem kept_local_image {certificate : List ZSTComponent} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang} {root : PlaceId} {ty : language.operands.Ty}
    (declared : AList.lookup locals root = some ty) (kept : root ∉ erasedRoots certificate fn) :
    framePlaceImage certificate fn locals graph root = some root ∧
      ∀ key, framePlaceImage certificate fn locals graph key = some root → key = root := by
  have original := local_lt_graphBase (g := graph) (AList.lookup_mem declared)
  have retained : (root, ty) ∈ locals.filter (fun row => !(erasedRoots certificate fn).contains row.1) :=
    List.mem_filter.mpr ⟨AList.lookup_mem declared, by simpa [List.contains_eq_mem] using kept⟩
  have projected := local_lt_graphBase
    (g := {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}) retained
  exact ⟨placeImage_of_local _ _ _ _ _ original kept, fun _ => materialized_key_preimage projected⟩

/-- A retained materialized address resolves identically once the actual source
checkpoint has been projected. This includes liveness, partial moves, address
identity, layout and byte-range checks. -/
theorem erase_resolve_materialized {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} {locals graph} {block : SSABlock lang}
    (functionFound : AList.lookup ssa.functions p.frame = some (locals, graph))
    (frame : q.toMemoryFrame = frameImage certificate locals graph block p.toMemoryFrame)
    (bytes : q.bytes = p.bytes) {ty : language.operands.Ty} {place : Place _ ty} {nominal : language.operands.Ty}
    (declared : AList.lookup locals place.root = some nominal)
    (kept : place.root ∉ erasedRoots certificate p.frame) :
    (erase certificate ssa).regView.metaView.resolveAddress q false ⟨ty, ⟨place, .materialized⟩⟩ =
      ssa.regView.metaView.resolveAddress p false ⟨ty, ⟨place, .materialized⟩⟩ := by
  let source := ssa.regView.metaView
  let target := (erase certificate ssa).regView.metaView
  let root := place.root
  let renumber := framePlaceImage certificate p.frame locals graph
  obtain ⟨fixed, preimage⟩ := kept_local_image (graph := graph) declared kept
  have frameFn : q.frame = p.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame frame
  have live : q.live.contains root = p.live.contains root := by
    simpa only [frameImage] using
      (congrArg (fun f : MemoryFrame _ => f.live.contains root) frame).trans
        (projectNames_contains renumber p.live root fixed preimage)
  have initialized : q.initialized.contains root = p.initialized.contains root := by
    simpa only [frameImage] using
      (congrArg (fun f : MemoryFrame _ => f.initialized.contains root) frame).trans
        (projectNames_contains renumber p.initialized root fixed preimage)
  have moved : q.movedFields.any (fun (owner, suffix) => owner == root && pathsOverlap place.path suffix) =
      p.movedFields.any (fun (owner, suffix) => owner == root && pathsOverlap place.path suffix) := by
    simpa only [frameImage] using (congrArg (fun f : MemoryFrame _ =>
      f.movedFields.any (fun (owner, suffix) => owner == root && pathsOverlap place.path suffix)) frame).trans
        (projectRows_any renumber p.movedFields root _ fixed preimage)
  have provenance : AList.lookup q.addressIds root = AList.lookup p.addressIds root := by
    simpa only [frameImage] using (congrArg (fun f : MemoryFrame _ => AList.lookup f.addressIds root) frame).trans
      (lookup_projectRows renumber p.addressIds fixed (fun row _ hit => preimage row.1 hit))
  have rangeRoot : AList.lookup q.materialized root = AList.lookup p.materialized root := by
    simpa only [frameImage] using (congrArg (fun f : MemoryFrame _ => AList.lookup f.materialized root) frame).trans
      (lookup_projectRows renumber p.materialized fixed (fun row _ hit => preimage row.1 hit))
  have layout : target.layoutAt q.frame root = source.layoutAt p.frame root :=
    frameFn.symm ▸ erase_layoutAt_kept certificate ssa p.frame root kept
  have range : target.rangeAt q place = source.rangeAt p place := by
    unfold Memory.rangeAt
    rw [rangeRoot, layout]
  have zero : target.zeroRoot q.frame root = source.zeroRoot p.frame root := by
    unfold Memory.zeroRoot
    rw [layout]
  have init : Memory.initializedAt q root place.path = Memory.initializedAt p root place.path := by
    unfold Memory.initializedAt
    rw [initialized, moved]
  obtain ⟨targetTy, targetClass⟩ := erase_keptLocal_metadata functionFound declared kept
  have sourceTy := Concrete.Memory.SSARenaming.registerType_of_local functionFound declared
  have sourceClass := Concrete.Memory.SSARenaming.registerClass_of_local functionFound declared
  have valid : target.validPlace q ⟨place, .materialized⟩ = source.validPlace p ⟨place, .materialized⟩ := by
    letI := language.typeDecidableEq
    unfold Memory.validPlace
    rw [frameFn]
    change decide (target.classAt p.frame root = some .materialized ∧ _) =
      decide (source.classAt p.frame root = some .materialized ∧ _)
    rw [targetClass, sourceClass, targetTy, sourceTy]
  change target.resolveAddress q false ⟨ty, ⟨place, .materialized⟩⟩ =
    source.resolveAddress p false ⟨ty, ⟨place, .materialized⟩⟩
  unfold Memory.resolveAddress
  dsimp only
  rw [valid, live, init, provenance, zero, layout, range, bytes]

/-- The preparation pass installs exactly the same identities for a retained
address list, in order, and preserves the relation at the prepared checkpoint. -/
theorem erase_prepare_addresses {certificate : List ZSTComponent}
    {p q : MemoryRegisters language profile} {locals : LocalTypes language.operands.Ty}
    {graph : SSAGraph lang} {block : SSABlock lang}
    (operands : List (Sigma (MemoryPlace language.operands.Ty)))
    (frame : q.toMemoryFrame = frameImage certificate locals graph block p.toMemoryFrame)
    (supply : q.nextAddressId = p.nextAddressId) (bytes : q.bytes = p.bytes)
    (kept : ∀ operand ∈ operands, ∃ ty,
      AList.lookup locals operand.2.logical.root = some ty ∧
      operand.2.logical.root ∉ erasedRoots certificate p.frame) :
    (Memory.prepareAddresses q operands).toMemoryFrame =
      frameImage certificate locals graph block (Memory.prepareAddresses p operands).toMemoryFrame ∧
    (Memory.prepareAddresses q operands).nextAddressId = (Memory.prepareAddresses p operands).nextAddressId ∧
    (Memory.prepareAddresses q operands).bytes = (Memory.prepareAddresses p operands).bytes := by
  induction operands generalizing p q with
  | nil => exact ⟨frame, supply, bytes⟩
  | cons operand rest recur =>
    unfold Memory.prepareAddresses
    rw [List.foldl_cons, List.foldl_cons]
    let key := operand.2.logical.root
    let renumber := framePlaceImage certificate p.frame locals graph
    obtain ⟨ty, declared, retained⟩ := kept operand List.mem_cons_self
    obtain ⟨fixed, preimage⟩ := kept_local_image (graph := graph) declared retained
    have found : AList.lookup q.addressIds key = AList.lookup p.addressIds key := by
      simpa only [frameImage] using (congrArg (fun f : MemoryFrame _ => AList.lookup f.addressIds key) frame).trans
        (lookup_projectRows renumber p.addressIds fixed (fun row _ hit => preimage row.1 hit))
    dsimp only [key] at found
    dsimp only
    rw [found]
    by_cases issued : (AList.lookup p.addressIds operand.2.logical.root).isSome = true
    · simpa only [issued, ↓reduceIte, Memory.prepareAddresses] using
        recur frame supply bytes (fun elt member => kept elt (List.mem_cons_of_mem _ member))
    · simp only [issued, Bool.false_eq_true, ↓reduceIte]
      let p' : MemoryRegisters language profile :=
        {p with addressIds := (key, ⟨p.nextAddressId⟩) :: p.addressIds, nextAddressId := p.nextAddressId + 1}
      let q' : MemoryRegisters language profile :=
        {q with addressIds := (key, ⟨q.nextAddressId⟩) :: q.addressIds, nextAddressId := q.nextAddressId + 1}
      have projected : q'.toMemoryFrame = frameImage certificate locals graph block p'.toMemoryFrame := by
        change {q.toMemoryFrame with addressIds := (key, ⟨q.nextAddressId⟩) :: q.addressIds} =
          frameImage certificate locals graph block
            {p.toMemoryFrame with addressIds := (key, ⟨p.nextAddressId⟩) :: p.addressIds}
        have qIds : q.addressIds = (frameImage certificate locals graph block p.toMemoryFrame).addressIds :=
          congrArg MemoryFrame.addressIds frame
        rw [qIds, frame]
        change framePlaceImage certificate p.frame locals graph key = some key at fixed
        simp [frameImage, projectRows, fixed, supply]
      have tail := recur (p := p') (q := q') projected (congrArg (· + 1) supply) bytes
        (fun elt member => kept elt (List.mem_cons_of_mem _ member))
      simpa only [Memory.prepareAddresses, q', p', key] using tail

private theorem option_mapM_eq {A B : Type} (left right : A → Option B) (xs : List A)
    (each : ∀ x ∈ xs, left x = right x) : xs.mapM left = xs.mapM right := by
  induction xs with
  | nil => rfl
  | cons first rest recur =>
    simp only [List.mapM_cons, each first List.mem_cons_self,
      recur (fun x member => each x (List.mem_cons_of_mem _ member))]

/-- With the actual address list of a retained operation, the projected
interpreter publishes the same prepared address supply and observes the
same resolution, including refusal of an unavailable address. -/
theorem erase_prepare_and_resolve {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} {locals graph} {block : SSABlock lang}
    (functionFound : AList.lookup ssa.functions p.frame = some (locals, graph))
    (operands : List (Sigma (Place language.operands.Ty)))
    (frame : q.toMemoryFrame = frameImage certificate locals graph block p.toMemoryFrame)
    (supply : q.nextAddressId = p.nextAddressId) (bytes : q.bytes = p.bytes)
    (kept : ∀ operand ∈ operands, ∃ ty, AList.lookup locals operand.2.root = some ty ∧
      operand.2.root ∉ erasedRoots certificate p.frame) :
    let decode (operand : Sigma (Place language.operands.Ty)) : Sigma (MemoryPlace language.operands.Ty) :=
      ⟨operand.1, ⟨operand.2, .materialized⟩⟩
    let source := Memory.prepareAddresses p (operands.map decode)
    let target := Memory.prepareAddresses q (operands.map decode)
    target.toMemoryFrame = frameImage certificate locals graph block source.toMemoryFrame ∧
    target.nextAddressId = source.nextAddressId ∧
    ((operands.map decode).mapM ((erase certificate ssa).regView.metaView.resolveAddress target false)) =
      ((operands.map decode).mapM (ssa.regView.metaView.resolveAddress source false)) := by
  dsimp only
  let decode (operand : Sigma (Place language.operands.Ty)) : Sigma (MemoryPlace language.operands.Ty) :=
    ⟨operand.1, ⟨operand.2, .materialized⟩⟩
  let addresses := operands.map decode
  obtain ⟨image, issued, heap⟩ := erase_prepare_addresses addresses frame supply bytes (by
    intro operand member
    obtain ⟨actual, included, rfl⟩ := List.mem_map.mp member
    exact kept actual included)
  refine ⟨image, issued, option_mapM_eq _ _ addresses ?_⟩
  intro operand member
  obtain ⟨actual, included, rfl⟩ := List.mem_map.mp member
  obtain ⟨ty, declared, retain⟩ := kept actual included
  have sourceFn := prepareAddresses_frame p addresses
  exact erase_resolve_materialized (sourceFn.symm ▸ functionFound) image heap declared (sourceFn.symm ▸ retain)

end Concrete.SSA.ZSTErasure
