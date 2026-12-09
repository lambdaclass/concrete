import Concrete.SSA.ZSTErasure.Retained

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem kept_local_image {certificate : List ZSTComponent} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang} {root : PlaceId} {ty : language.operands.Ty}
    (declared : AList.lookup locals root = some ty) (kept : root ∉ erasedRoots certificate fn) :
    framePlaceImage certificate fn locals graph root = some root ∧
      ∀ key, framePlaceImage certificate fn locals graph key = some root → key = root := by
  have image : framePlaceImage certificate fn locals graph root = some root :=
    framePlaceImage_of_local declared kept
  exact ⟨image, fun _ hit => framePlaceImage_kept_injective hit image⟩

/-- Checks that depend on the declared key, layout and contents of a kept place. -/
structure MaterializedAccess (old new : Memory lang profile)
    (p q : MemoryRegisters language profile) {ty : language.operands.Ty} (place : Place _ ty) : Prop where
  live : q.live.contains place.root = p.live.contains place.root
  initialized : Memory.initializedAt q place.root place.path = Memory.initializedAt p place.root place.path
  provenance : AList.lookup q.addressIds place.root = AList.lookup p.addressIds place.root
  layout : new.layoutAt q.frame place.root = old.layoutAt p.frame place.root
  range : new.rangeAt q place = old.rangeAt p place
  zero : new.zeroRoot q.frame place.root = old.zeroRoot p.frame place.root
  zeroValue : AList.lookup q.zeroValues place.root = AList.lookup p.zeroValues place.root
  valid : new.validPlace q ⟨place, .materialized⟩ = old.validPlace p ⟨place, .materialized⟩

theorem erase_materialized_access {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} {locals graph} {block : SSABlock lang}
    (functionFound : AList.lookup ssa.functions p.frame = some (locals, graph))
    (frame : q.toMemoryFrame = frameImage certificate locals graph block p.toMemoryFrame)
    {ty : language.operands.Ty} {place : Place _ ty} {nominal : language.operands.Ty}
    (declared : AList.lookup locals place.root = some nominal)
    (kept : place.root ∉ erasedRoots certificate p.frame) :
    MaterializedAccess ssa.regView.metaView (erase certificate ssa).regView.metaView p q place := by
  let source := ssa.regView.metaView
  let target := (erase certificate ssa).regView.metaView
  let root := place.root
  let renumber := framePlaceImage certificate p.frame locals graph
  obtain ⟨fixed, preimage⟩ := kept_local_image (graph := graph) declared kept
  have frameFn : q.frame = p.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame frame
  have live : q.live.contains root = p.live.contains root := by
    simpa only [frameImage] using
      (congrArg (fun f : MemoryFrame _ => f.live.contains root) frame).trans
        (projectNames_contains renumber p.live fixed preimage)
  have initialized : q.initialized.contains root = p.initialized.contains root := by
    simpa only [frameImage] using
      (congrArg (fun f : MemoryFrame _ => f.initialized.contains root) frame).trans
        (projectNames_contains renumber p.initialized fixed preimage)
  have moved : q.movedFields.any (fun (owner, suffix) => owner == root && pathsOverlap place.path suffix) =
      p.movedFields.any (fun (owner, suffix) => owner == root && pathsOverlap place.path suffix) := by
    simpa only [frameImage] using (congrArg (fun f : MemoryFrame _ =>
      f.movedFields.any (fun (owner, suffix) => owner == root && pathsOverlap place.path suffix)) frame).trans
        (projectRows_any renumber p.movedFields _ fixed preimage)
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
  have zeroValue : AList.lookup q.zeroValues root = AList.lookup p.zeroValues root := by
    simpa only [frameImage] using (congrArg (fun f : MemoryFrame _ => AList.lookup f.zeroValues root) frame).trans
      (framePlaceImage_lookup p.zeroValues fixed)
  exact ⟨live, init, provenance, layout, range, zero, zeroValue, valid⟩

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
  have access := erase_materialized_access (place := place) functionFound frame declared kept
  unfold Memory.resolveAddress
  dsimp only
  rw [access.valid, access.live, access.initialized, access.provenance, access.zero, access.layout, access.range, bytes]

theorem MaterializedAccess.loadBacking_eq {old new : Memory lang profile}
    {p q : MemoryRegisters language profile} {ty : language.operands.Ty} {place : Place _ ty}
    (access : MaterializedAccess old new p q place) (bytes : q.bytes = p.bytes) (ceiling : Nat) :
    new.loadBacking q ⟨place, .materialized⟩ ceiling = old.loadBacking p ⟨place, .materialized⟩ ceiling := by
  unfold Memory.loadBacking
  dsimp only
  rw [access.valid, access.live, access.zero, access.zeroValue]
  unfold Memory.loadMaterialized
  rw [access.range, bytes]

/-- Loading a kept materialized place agrees at every byte ceiling, including
field projection from a zero-sized root and decoding a physical byte range. -/
theorem RegisterRenaming.loadMaterializedValue {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (functionFound : AList.lookup ssa.functions p.frame = some (locals, graph))
    {ty nominal : language.operands.Ty} {place : Place _ ty}
    (declared : AList.lookup locals place.root = some nominal)
    (kept : place.root ∉ erasedRoots certificate p.frame) (ceiling : Nat) :
    (erase certificate ssa).regView.metaView.loadValue q ⟨place, .materialized⟩ ceiling =
      ssa.regView.metaView.loadValue p ⟨place, .materialized⟩ ceiling := by
  obtain ⟨ls, cfg, block, found, _, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found
  rw [functionFound] at found
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found)
  have access := erase_materialized_access (place := place) functionFound frame declared kept
  unfold Memory.loadValue
  rw [access.initialized, access.loadBacking_eq related.bytes ceiling]

/-- A materialized move either adds the same moved field to both frames or
forgets a whole value and commits the same ownership transition. -/
private theorem RegisterRenaming.moveMaterializedState
    {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (functionFound : AList.lookup ssa.functions p.frame = some (locals, graph))
    {root : PlaceId} {nominal : language.operands.Ty}
    (declared : AList.lookup locals root = some nominal)
    (kept : root ∉ erasedRoots certificate p.frame)
    (path : List FieldId) (owners : Own.State) :
    RegisterRenaming certificate ssa
      (if !path.isEmpty then {p with movedFields := (root, path) :: p.movedFields}
        else {forgetWholeRead p root with ownership := Memory.commitOwner p root owners})
      (if !path.isEmpty then {q with movedFields := (root, path) :: q.movedFields}
        else {forgetWholeRead q root with ownership := Memory.commitOwner q root owners}) := by
  obtain ⟨ls, cfg, block, found, blockFound, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found
  rw [functionFound] at found
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found)
  obtain ⟨mapped, _⟩ := kept_local_image (graph := graph) declared kept
  split
  · refine ⟨⟨⟨locals, graph, block, functionFound, blockFound, ?_⟩, related.frame.addresses, related.frame.materialized⟩,
      related.callers, related.bytes, related.ownership, related.nextAddressId, related.effects,
      related.exhausted⟩
    change {q.toMemoryFrame with movedFields := (root, path) :: q.movedFields} =
      frameImage certificate locals graph block {p.toMemoryFrame with movedFields := (root, path) :: p.movedFields}
    simp only [frame, frameImage, projectRows, List.filterMap_cons, mapped, Option.map_some]
  · have forgotten := related.forget functionFound mapped
    have address : AList.lookup q.addressIds root = AList.lookup p.addressIds root :=
      (congrArg (fun f : MemoryFrame _ => f.addressIds.lookup root) frame).trans
        (framePlaceImage_lookup _ mapped)
    refine ⟨forgotten.frame, forgotten.callers, forgotten.bytes, ?_, forgotten.nextAddressId,
      forgotten.effects, forgotten.exhausted⟩
    change Memory.commitOwner q root owners = Memory.commitOwner p root owners
    unfold Memory.commitOwner
    rw [address, related.ownership]

/-- A retained materialized key has the same address identity, owner status,
and declared mutability in both views. -/
theorem RegisterRenaming.materializedOwnerView {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (functionFound : AList.lookup ssa.functions p.frame = some (locals, graph))
    {root : PlaceId} {nominal : language.operands.Ty}
    (declared : AList.lookup locals root = some nominal)
    (kept : root ∉ erasedRoots certificate p.frame) (ty : language.operands.Ty) (status : Own.Status) :
    (erase certificate ssa).regView.metaView.ownerView q root ty status =
      ssa.regView.metaView.ownerView p root ty status := by
  obtain ⟨ls, cfg, block, found, _, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found
  rw [functionFound] at found
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found)
  have maps := framePlaceImage_of_local (graph := graph) declared kept
  have address : AList.lookup q.addressIds root = AList.lookup p.addressIds root :=
    (congrArg (fun f : MemoryFrame _ => f.addressIds.lookup root) frame).trans (framePlaceImage_lookup _ maps)
  have fn : q.frame = p.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame frame
  unfold Memory.ownerView
  rw [address, related.nextAddressId, related.ownership, fn,
    erase_keptLocal_mutable formed functionFound declared kept]

/-- The actual materialized copy or move checks the same ownership permission
and loads the same value. A move relates its two post-read checkpoints. -/
theorem RegisterRenaming.readMaterialized {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (functionFound : AList.lookup ssa.functions p.frame = some (locals, graph))
    {ty nominal : language.operands.Ty} {place : Place _ ty}
    (declared : AList.lookup locals place.root = some nominal)
    (kept : place.root ∉ erasedRoots certificate p.frame) (mode : ReadMode) :
    let read : MemoryRead _ lang.literal ty := mode.toMemoryRead ⟨place, .materialized⟩
    ReadRenaming certificate ssa (ssa.regView.metaView.readValue p read)
      ((erase certificate ssa).regView.metaView.readValue q read) := by
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  let slot : MemoryPlace _ ty := ⟨place, .materialized⟩
  have owner : new.ownerView q place.root ty .owned = old.ownerView p place.root ty .owned :=
    related.materializedOwnerView formed functionFound declared kept ty .owned
  have load : new.loadValue q slot = old.loadValue p slot :=
    related.loadMaterializedValue functionFound declared kept _
  cases mode with
  | copy =>
    change ReadRenaming certificate ssa (old.readValue p (.copy slot)) (new.readValue q (.copy slot))
    simp only [Memory.readValue, show slot.logical.root = place.root from rfl, load, owner]
    split
    · exact trivial
    · cases old.loadValue p slot
      · exact trivial
      · exact ⟨rfl, related⟩
  | move =>
    change ReadRenaming certificate ssa (old.readValue p (.move slot)) (new.readValue q (.move slot))
    simp only [Memory.readValue, show slot.logical.root = place.root from rfl, load, owner]
    cases Own.move (old.ownerView p place.root ty .owned).1 (old.ownerView p place.root ty .owned).2 with
    | none => exact trivial
    | some owners =>
      cases old.loadValue p slot with
      | none => exact trivial
      | some value =>
        have moved := related.moveMaterializedState functionFound declared kept place.path owners
        by_cases field : !place.path.isEmpty
        · simp only [slot, field, ↓reduceIte] at moved ⊢
          exact ⟨rfl, moved⟩
        · simp only [slot, field] at moved ⊢
          exact ⟨rfl, moved⟩

/-- The preparation pass installs exactly the same identities for a retained
address list, in order, and preserves the relation at the prepared checkpoint. -/
theorem RegisterRenaming.prepareAddresses {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (operands : List (Sigma (MemoryPlace language.operands.Ty)))
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (functionFound : AList.lookup ssa.functions p.frame = some (locals, graph))
    (kept : ∀ operand ∈ operands, ∃ ty,
      AList.lookup locals operand.2.logical.root = some ty ∧
      operand.2.logical.root ∉ erasedRoots certificate p.frame) :
    RegisterRenaming certificate ssa (Memory.prepareAddresses p operands)
      (Memory.prepareAddresses q operands) := by
  induction operands generalizing p q with
  | nil => exact related
  | cons operand rest recur =>
    unfold Memory.prepareAddresses
    rw [List.foldl_cons, List.foldl_cons]
    obtain ⟨otherLocals, otherGraph, block, functionFound', blockFound, frame⟩ := related.frame.image
    change AList.lookup ssa.functions p.frame = some (otherLocals, otherGraph) at functionFound'
    rw [functionFound] at functionFound'
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj functionFound')
    let key := operand.2.logical.root
    obtain ⟨ty, declared, retained⟩ := kept operand List.mem_cons_self
    obtain ⟨fixed, _⟩ := kept_local_image (graph := graph) declared retained
    have found : AList.lookup q.addressIds key = AList.lookup p.addressIds key := by
      simpa only [frameImage] using (congrArg (fun f : MemoryFrame _ => AList.lookup f.addressIds key) frame).trans
        (framePlaceImage_lookup p.addressIds fixed)
    dsimp only [key] at found
    dsimp only
    rw [found]
    by_cases issued : (AList.lookup p.addressIds operand.2.logical.root).isSome = true
    · simpa only [issued, ↓reduceIte, Memory.prepareAddresses] using
        recur related functionFound (fun elt member => kept elt (List.mem_cons_of_mem _ member))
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
        simp [frameImage, projectRows, fixed, related.nextAddressId]
      have newAddresses : ∀ row ∈ p'.addressIds, ∃ ls cfg t,
          AList.lookup ssa.functions p'.frame = some (ls, cfg) ∧
          AList.lookup ls row.1 = some t ∧ row.1 ∉ erasedRoots certificate p'.frame := by
        intro row member
        rcases List.mem_cons.mp member with rfl | older
        · exact ⟨locals, graph, ty, functionFound, declared, retained⟩
        · exact related.frame.addresses row older
      have prepared : RegisterRenaming certificate ssa p' q' :=
        ⟨⟨⟨locals, graph, block, functionFound, blockFound, projected⟩, newAddresses,
          related.frame.materialized⟩,
          related.callers, related.bytes, related.ownership, congrArg (· + 1) related.nextAddressId,
          related.effects, related.exhausted⟩
      exact recur prepared functionFound (fun elt member => kept elt (List.mem_cons_of_mem _ member))

private theorem option_mapM_eq {A B : Type} (left right : A → Option B) (xs : List A)
    (each : ∀ x ∈ xs, left x = right x) : xs.mapM left = xs.mapM right := by
  induction xs with
  | nil => rfl
  | cons first rest recur =>
    simp only [List.mapM_cons, each first List.mem_cons_self,
      recur (fun x member => each x (List.mem_cons_of_mem _ member))]

/-- Formation declares every address root of the fetched operation. The
certificate's retained-operation condition keeps those roots in the projection. -/
theorem retained_operation_addresses {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language)) {fn : FnId} {locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (inGraph : block ∈ graph.blocks.toList)
    {pc : Nat} {origin : Origin} {ty : language.operands.Ty}
    {destination : SSADest _ ty} {opcode types} {impl : lang.operation opcode types ty}
    {args : Args (SSARead _ lang.literal) types} {checks : List OperationCheck}
    {addresses : List (Sigma (Place language.operands.Ty))}
    (fetch : block.body[pc]? = some (.located origin (.op destination impl args checks addresses)))
    (retained : owner certificate fn (.located origin (.op destination impl args checks addresses) : SSAOp lang) = none) :
    ∀ operand ∈ addresses, ∃ rootTy, AList.lookup locals operand.2.root = some rootTy ∧
      operand.2.root ∉ erasedRoots certificate fn := by
  let op : SSAOp lang := .located origin (.op destination impl args checks addresses)
  have opCheck := retained_instruction_localOk formed found inGraph fetch
  have places : addresses.all (fun p => placeValid language locals p.2) = true := by
    simp only [ssaOpLocalOk, SSAInst.formationFacts, InstructionFacts.check, InstructionAction.check,
      Bool.and_true, Bool.and_eq_true] at opCheck
    exact opCheck.2.2.2
  intro operand member
  have place := List.all_eq_true.mp places operand member
  have surviving := keptOperation_root_kept retained (by
    change operand.2.root ∈ destination.roots ++ addresses.map (·.2.root)
    exact List.mem_append_right _ (List.mem_map_of_mem member))
  cases atRoot : AList.lookup locals operand.2.root with
  | none => simp [placeValid, atRoot] at place
  | some rootTy => exact ⟨rootTy, rfl, surviving⟩

/-- With the actual address list of a retained operation, the projected
interpreter publishes the same prepared address supply and observes the
same resolution, including refusal of an unavailable address. -/
theorem RegisterRenaming.prepareAndResolve {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} {locals graph}
    (related : RegisterRenaming certificate ssa p q)
    (functionFound : AList.lookup ssa.functions p.frame = some (locals, graph))
    (operands : List (Sigma (Place language.operands.Ty)))
    (kept : ∀ operand ∈ operands, ∃ ty, AList.lookup locals operand.2.root = some ty ∧
      operand.2.root ∉ erasedRoots certificate p.frame) :
    let decode (operand : Sigma (Place language.operands.Ty)) : Sigma (MemoryPlace language.operands.Ty) :=
      ⟨operand.1, ⟨operand.2, .materialized⟩⟩
    let source := Memory.prepareAddresses p (operands.map decode)
    let target := Memory.prepareAddresses q (operands.map decode)
    RegisterRenaming certificate ssa source target ∧
    ((operands.map decode).mapM ((erase certificate ssa).regView.metaView.resolveAddress target false)) =
      ((operands.map decode).mapM (ssa.regView.metaView.resolveAddress source false)) := by
  dsimp only
  let decode (operand : Sigma (Place language.operands.Ty)) : Sigma (MemoryPlace language.operands.Ty) :=
    ⟨operand.1, ⟨operand.2, .materialized⟩⟩
  let addresses := operands.map decode
  have prepared := related.prepareAddresses addresses functionFound (by
    intro operand member
    obtain ⟨actual, included, rfl⟩ := List.mem_map.mp member
    exact kept actual included)
  refine ⟨prepared, option_mapM_eq _ _ addresses ?_⟩
  have sourceFn := prepareAddresses_frame p addresses
  have found := sourceFn.symm ▸ functionFound
  obtain ⟨ls, cfg, _, found', _, image⟩ := prepared.frame.image
  change AList.lookup ssa.functions (Memory.prepareAddresses p addresses).frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  intro operand member
  obtain ⟨actual, included, rfl⟩ := List.mem_map.mp member
  obtain ⟨ty, declared, retain⟩ := kept actual included
  exact erase_resolve_materialized found image prepared.bytes declared (sourceFn.symm ▸ retain)

private def openedMaterialized (p : MemoryRegisters language profile) (root : PlaceId)
    (range : Option Hybrid.Range) (bytes : Mem.Memory) : MemoryRegisters language profile :=
  {p with live := root :: p.live, bytes, materialized :=
    match range with
    | none => p.materialized
    | some handle => (root, handle) :: p.materialized}

private theorem RegisterRenaming.installLive {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {root : PlaceId} {ty : language.operands.Ty} (declared : AList.lookup locals root = some ty)
    (kept : root ∉ erasedRoots certificate p.frame)
    (range : Option Hybrid.Range) {bytes bytes'} (sameBytes : bytes' = bytes) :
    RegisterRenaming certificate ssa (openedMaterialized p root range bytes) (openedMaterialized q root range bytes') := by
  obtain ⟨ls, cfg, block, found', blockFound, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have maps := framePlaceImage_of_local (graph := graph) declared kept
  refine ⟨⟨⟨locals, graph, block, found, blockFound, ?_⟩, related.frame.addresses, ?_⟩,
    related.callers, sameBytes, related.ownership, related.nextAddressId, related.effects, related.exhausted⟩
  rotate_left
  · intro row member
    cases range with
    | none => exact related.frame.materialized row member
    | some handle =>
      rcases List.mem_cons.mp member with rfl | older
      · exact ⟨locals, graph, ty, found, declared, kept⟩
      · exact related.frame.materialized row older
  unfold openedMaterialized
  cases range <;> dsimp only <;> simp only [frame, frameImage, projectRows,
    List.filterMap_cons, maps, Option.map_some]

/-- Starting a retained materialized lifetime installs the same handle and
bytes, or only publishes liveness for a zero-sized allocation. -/
theorem RegisterRenaming.beginMaterialized {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {root : PlaceId} {ty : language.operands.Ty}
    (declared : AList.lookup locals root = some ty) (kept : root ∉ erasedRoots certificate p.frame)
    (ceiling : Nat) :
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ done, old.Begins p root done ceiling →
      ∃ done', new.Begins q root done' ceiling ∧ RegisterRenaming certificate ssa done done') ∧
    (∀ done', new.Begins q root done' ceiling →
      ∃ done, old.Begins p root done ceiling ∧ RegisterRenaming certificate ssa done done') := by
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  obtain ⟨ls, cfg, block, found', _, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have maps := framePlaceImage_of_local (graph := graph) declared kept
  have fn : q.frame = p.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame frame
  have live : q.live.contains root = p.live.contains root :=
    (congrArg (fun f : MemoryFrame _ => f.live.contains root) frame).trans
      (projectNames_contains _ _ maps (fun _ hit => framePlaceImage_kept_injective hit maps))
  have absent : root ∉ q.live ↔ root ∉ p.live := by simp only [← List.contains_iff_mem, live]
  have oldClass : old.classAt p.frame root = some .materialized :=
    Concrete.Memory.SSARenaming.registerClass_of_local found declared
  have newClass : new.classAt q.frame root = some .materialized :=
    fn.symm ▸ (erase_keptLocal_metadata found declared kept).2
  have layout : new.layoutAt q.frame root = old.layoutAt p.frame root :=
    fn.symm ▸ erase_layoutAt_kept certificate ssa p.frame root kept
  constructor
  · intro done ran
    rcases ran with ⟨fresh, ⟨virtual, _⟩ | ⟨_, shape, foundShape, zero | nonempty⟩⟩
    · cases oldClass.symm.trans virtual
    · obtain ⟨size, rfl⟩ := zero
      exact ⟨_, ⟨absent.mpr fresh, .inr ⟨newClass, shape, layout.trans foundShape, .inl ⟨size, rfl⟩⟩⟩,
        related.installLive found declared kept none related.bytes⟩
    · obtain ⟨size, space, base, blockId, bytes, alloc, rfl⟩ := nonempty
      exact ⟨_, ⟨absent.mpr fresh, .inr ⟨newClass, shape, layout.trans foundShape,
        .inr ⟨size, space, base, blockId, bytes, related.bytes.symm ▸ alloc, rfl⟩⟩⟩,
        related.installLive found declared kept (some ⟨⟨space, base, some blockId⟩, shape.size, shape.align⟩) rfl⟩
  · intro done ran
    rcases ran with ⟨fresh, ⟨virtual, _⟩ | ⟨_, shape, foundShape, zero | nonempty⟩⟩
    · cases newClass.symm.trans virtual
    · obtain ⟨size, rfl⟩ := zero
      exact ⟨_, ⟨absent.mp fresh, .inr ⟨oldClass, shape, layout.symm.trans foundShape, .inl ⟨size, rfl⟩⟩⟩,
        related.installLive found declared kept none related.bytes⟩
    · obtain ⟨size, space, base, blockId, bytes, alloc, rfl⟩ := nonempty
      exact ⟨_, ⟨absent.mp fresh, .inr ⟨oldClass, shape, layout.symm.trans foundShape,
        .inr ⟨size, space, base, blockId, bytes, related.bytes ▸ alloc, rfl⟩⟩⟩,
        related.installLive found declared kept (some ⟨⟨space, base, some blockId⟩, shape.size, shape.align⟩) rfl⟩

/-- The widened probe and the ordinary allocation test agree on both sides.
The exhausted outcome is therefore preserved even when the ordinary begin
cannot construct an endpoint. -/
theorem RegisterRenaming.beginMaterializedExhausted {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {root : PlaceId} {ty : language.operands.Ty}
    (declared : AList.lookup locals root = some ty) (kept : root ∉ erasedRoots certificate p.frame) :
    (erase certificate ssa).regView.metaView.BeginExhausted q root ↔
      ssa.regView.metaView.BeginExhausted p root := by
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  obtain ⟨ls, cfg, block, found', _, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have maps := framePlaceImage_of_local (graph := graph) declared kept
  have fn : q.frame = p.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame frame
  have live : q.live.contains root = p.live.contains root :=
    (congrArg (fun f : MemoryFrame _ => f.live.contains root) frame).trans
      (projectNames_contains _ _ maps (fun _ hit => framePlaceImage_kept_injective hit maps))
  have membership : (root ∈ q.live) = (root ∈ p.live) :=
    propext (by simp only [← List.contains_iff_mem, live])
  have oldClass : old.classAt p.frame root = some .materialized :=
    Concrete.Memory.SSARenaming.registerClass_of_local found declared
  have newClass : new.classAt q.frame root = some .materialized :=
    fn.symm ▸ (erase_keptLocal_metadata found declared kept).2
  have layout : new.layoutAt q.frame root = old.layoutAt p.frame root :=
    fn.symm ▸ erase_layoutAt_kept certificate ssa p.frame root kept
  have layouts : new.freshLayoutsFrom q.frame q.live [root] = old.freshLayoutsFrom p.frame p.live [root] := by
    simp only [Memory.freshLayoutsFrom, membership, layout, oldClass, newClass]
  have ceiling : new.transferCeiling q [root] = old.transferCeiling p [root] :=
    congrArg (fun fresh => profile.memoryTarget.addressCeiling + 1 +
      (fresh.map fun l : Layout => (l.align - 1) + l.size).sum) layouts
  have possible (limit : Nat) :
      (∃ after, new.Begins q root after limit) ↔ (∃ after, old.Begins p root after limit) := by
    obtain ⟨forward, backward⟩ := related.beginMaterialized found declared kept limit
    exact ⟨fun ⟨done, ran⟩ => let ⟨other, ran', _⟩ := backward done ran; ⟨other, ran'⟩,
      fun ⟨done, ran⟩ => let ⟨other, ran', _⟩ := forward done ran; ⟨other, ran'⟩⟩
  change new.BeginExhausted q root ↔ old.BeginExhausted p root
  have valid : new.BeginValid q root ↔ old.BeginValid p root := by
    unfold Memory.BeginValid
    rw [ceiling]
    exact possible _
  exact ⟨fun ran => ⟨valid.mp ran.valid, fun h => ran.unavailable ((possible _).mpr h)⟩,
    fun ran => ⟨valid.mpr ran.valid, fun h => ran.unavailable ((possible _).mp h)⟩⟩

end Concrete.SSA.ZSTErasure
