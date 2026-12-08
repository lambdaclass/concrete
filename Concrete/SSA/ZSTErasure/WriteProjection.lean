import Concrete.SSA.ZSTErasure.Retained

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.SSARenaming (storeVirtualRoot VirtualRootReady paramSpace_of_live_or_virtual)

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem erase_eq_filter {V : Type} (rows : AList PlaceId V) (root : PlaceId) :
    rows.erase root = rows.filter (fun row => row.1 != root) := by
  induction rows with
  | nil => rfl
  | cons row rest ih =>
    obtain ⟨key, value⟩ := row
    by_cases same : key = root <;> simp [AList.erase, same, ih]

/-- Installing a retained virtual destination changes the same initialization,
value and moved-path entries on both sides. Its virtual identity has no
address slot, so the owner view is never committed to the shared store. -/
theorem RegisterRenaming.storeRegister {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {ty : language.operands.Ty} (reg : SSAValue _ ty)
    (kept : reg.id ∉ erasedRegisters certificate source.frame)
    (value : language.operands.Val) (owners : Own.State) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    RegisterRenaming certificate ssa
      (storeVirtualRoot source (BIR.register (graphBase locals graph) reg).logical.root ty value owners)
      (storeVirtualRoot target (BIR.register (graphBase projectedLocals projected) reg).logical.root ty value owners) := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let src := (BIR.register (graphBase locals graph) reg).logical.root
  let dst := (BIR.register (graphBase projectedLocals projected) reg).logical.root
  change RegisterRenaming certificate ssa (storeVirtualRoot source src ty value owners)
    (storeVirtualRoot target dst ty value owners)
  obtain ⟨ls, cfg, block, found', blockFound, image⟩ := related.frame.image
  change AList.lookup ssa.functions source.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  let renumber := framePlaceImage certificate source.frame locals graph
  have maps : renumber src = some dst := placeImage_of_register certificate source.frame _ _ reg kept
  have unique (key) (hit : renumber key = some dst) : key = src :=
    framePlaceImage_kept_injective hit maps
  have detached : AList.lookup source.addressIds src = none :=
    related.frame.registerAddressAbsent found (Nat.le_add_right _ _)
  have detached' : AList.lookup target.addressIds dst = none := by
    rw [show target.addressIds = projectRows renumber source.addressIds from congrArg MemoryFrame.addressIds image,
      framePlaceImage_lookup _ maps, detached]
  have own (q : MemoryRegisters language profile) (key : PlaceId)
      (noAddress : AList.lookup q.addressIds key = none) :
      (storeVirtualRoot q key ty value owners).ownership = q.ownership := by
    change (match AList.lookup q.addressIds key with | none => q.ownership | some id => _) = _
    rw [noAddress]
  refine ⟨⟨⟨locals, graph, block, found, blockFound, ?_⟩, related.frame.addresses⟩,
    related.callers, related.bytes, (own target dst detached').trans
      (related.ownership.trans (own source src detached).symm), related.nextAddressId,
    related.effects, related.exhausted⟩
  have init : target.initialized = source.initialized.filterMap renumber := congrArg MemoryFrame.initialized image
  have liveBit : target.initialized.contains dst = source.initialized.contains src :=
    init ▸ projectNames_contains renumber source.initialized maps unique
  have removeFields (rows : List (PlaceId × List FieldId)) (root : PlaceId) :
      (rows.filter (fun row => row.1 != root || !([].isPrefixOf row.2))) = AList.erase rows root := by
    simp [erase_eq_filter]
  simp only [storeVirtualRoot, Memory.markWritten, frameImage, List.isEmpty_nil, ite_true, removeFields]
  rw [projectRows_erase_kept _ _ maps unique]
  have table : projectRows renumber ((src, value) :: AList.erase source.virtualValues src) =
      (dst, value) :: AList.erase (projectRows renumber source.virtualValues) dst := by
    simpa only [projectRows, List.filterMap_cons, maps, Option.map_some] using
      congrArg ((dst, value) :: ·) (projectRows_erase_kept _ source.virtualValues maps unique)
  change _ = ({
    frame := source.frame
    block := source.block
    instruction := projectedPC _ block.body source.instruction
    virtualValues := projectRows renumber ((src, value) :: source.virtualValues.erase src)
    materialized := projectRows renumber source.materialized
    live := source.live.filterMap renumber
    initialized := (if source.initialized.contains src then source.initialized else src :: source.initialized).filterMap renumber
    zeroValues := projectRows renumber source.zeroValues
    addressIds := projectRows renumber source.addressIds
    movedFields := (projectRows renumber source.movedFields).erase dst } : MemoryFrame language.operands.Val)
  rw [table]
  have init' : (if target.initialized.contains dst then target.initialized else dst :: target.initialized) =
      (if source.initialized.contains src then source.initialized else src :: source.initialized).filterMap renumber := by
    rw [liveBit, init]
    split <;> simp [maps]
  rw [init']
  simp only [image, frameImage, renumber]

private theorem projected_paths {renumber : PlaceId → Option PlaceId}
    (rows : AList PlaceId (List FieldId)) {src dst : PlaceId}
    (maps : renumber src = some dst)
    (unique : ∀ key, renumber key = some dst → key = src) :
    (projectRows renumber rows).filterMap (fun (root, path) => if root == dst then some path else none) =
      rows.filterMap (fun (root, path) => if root == src then some path else none) := by
  unfold projectRows
  rw [List.filterMap_filterMap]
  induction rows with
  | nil => rfl
  | cons row tail ih =>
    obtain ⟨root, path⟩ := row
    by_cases same : root = src
    · subst root
      simpa [List.filterMap_cons, maps] using congrArg (path :: ·) ih
    · cases mapped : renumber root with
      | none => simpa [List.filterMap_cons, same, mapped] using ih
      | some translated =>
        have distinct : translated ≠ dst := fun eq => same (unique root (eq ▸ mapped))
        simpa [List.filterMap_cons, same, distinct, mapped] using ih

/-- A virtual register write performs the same checks at either base.
This covers overwrites, including the check of a partially moved remainder. -/
theorem RegisterRenaming.registerWriteReady {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) (kept : reg.id ∉ erasedRegisters certificate source.frame)
    (owners : Own.State) (ceiling : Nat) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    VirtualRootReady (erase certificate ssa).regView.metaView target (ty := ty)
      (BIR.register (graphBase projectedLocals projected) reg).logical.root owners ceiling ↔
    VirtualRootReady ssa.regView.metaView source (ty := ty)
      (BIR.register (graphBase locals graph) reg).logical.root owners ceiling := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let src := BIR.register (graphBase locals graph) reg
  let dst := BIR.register (graphBase projectedLocals projected) reg
  let x := src.logical.root
  let y := dst.logical.root
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  change VirtualRootReady new target (ty := ty) y owners ceiling ↔
    VirtualRootReady old source (ty := ty) x owners ceiling
  obtain ⟨ls, cfg, block, found', _, image⟩ := related.frame.image
  change AList.lookup ssa.functions source.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have fr : target.frame = source.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame image
  let renumber := framePlaceImage certificate source.frame locals graph
  have maps : renumber x = some y := placeImage_of_register certificate source.frame _ _ reg kept
  have unique (key) (hit : renumber key = some y) : key = x :=
    framePlaceImage_kept_injective hit maps
  have live : target.live.contains y = source.live.contains x := by
    rw [show target.live = source.live.filterMap renumber from congrArg MemoryFrame.live image]
    exact projectNames_contains _ _ maps unique
  have initBit : target.initialized.contains y = source.initialized.contains x := by
    rw [show target.initialized = source.initialized.filterMap renumber from congrArg MemoryFrame.initialized image]
    exact projectNames_contains _ _ maps unique
  have moved : target.movedFields = projectRows renumber source.movedFields :=
    congrArg MemoryFrame.movedFields image
  have anyMoved (predicate : List FieldId → Bool) :
      target.movedFields.any (fun row => row.1 == y && predicate row.2) =
        source.movedFields.any (fun row => row.1 == x && predicate row.2) := by
    rw [moved]
    exact projectRows_any _ _ predicate maps unique
  have init : Memory.initializedAt target y [] = Memory.initializedAt source x [] := by
    unfold Memory.initializedAt
    rw [initBit, anyMoved]
  have paths : (target.movedFields.filterMap fun row => if row.1 == y then some row.2 else none) =
      (source.movedFields.filterMap fun row => if row.1 == x then some row.2 else none) := by
    rw [moved]
    exact projected_paths _ maps unique
  have slots : AList.lookup target.virtualValues y = AList.lookup source.virtualValues x := by
    rw [show target.virtualValues = projectRows renumber source.virtualValues from
      congrArg MemoryFrame.virtualValues image]
    exact framePlaceImage_lookup _ maps
  have addresses : AList.lookup target.addressIds y = AList.lookup source.addressIds x := by
    rw [show target.addressIds = projectRows renumber source.addressIds from
      congrArg MemoryFrame.addressIds image]
    exact framePlaceImage_lookup _ maps
  have typed : old.rootType source.frame x = some ty :=
    Concrete.Memory.SSARenaming.registerType_of_def found
      (formed.formed.defsNodup _ (AList.lookup_mem found)) defined
  have cls : old.classAt source.frame x = some .virtual :=
    Concrete.Memory.SSARenaming.registerClass_of_def found defined
  have writable : ((old.mutableLocals.lookup source.frame).getD []).contains x = true :=
    Concrete.Memory.SSARenaming.registerMutable_of_def found defined
  obtain ⟨typed', cls', writable'⟩ := erase_keptRegister_metadata valid formed found defined kept
  have validOld : old.validPlace source src = true := by
    simp [Memory.validPlace, show src.storage = .virtual from rfl, show src.logical.path = [] from rfl, cls, typed, ← show x = src.logical.root from rfl]
  have validNew : new.validPlace target dst = true := by
    simp [Memory.validPlace, show dst.storage = .virtual from rfl, show dst.logical.path = [] from rfl,
      fr, show new.classAt source.frame y = some .virtual from cls',
      show new.rootType source.frame y = some ty from typed', ← show y = dst.logical.root from rfl]
  have backing : new.loadBacking target dst ceiling = old.loadBacking source src ceiling := by
    unfold Memory.loadBacking
    rw [validOld, validNew]
    change (if !target.live.contains y then none else AList.lookup target.virtualValues y >>= some) =
      (if !source.live.contains x then none else AList.lookup source.virtualValues x >>= some)
    rw [live, slots]
  have discard (allow : Bool) :
      new.discardRemainder target dst allow ceiling = old.discardRemainder source src allow ceiling := by
    unfold Memory.discardRemainder
    dsimp only
    rw [backing]
    have below : (target.movedFields.filterMap fun row => if row.1 == y && [].isPrefixOf row.2 then
        some (row.2.drop 0) else none) =
        (source.movedFields.filterMap fun row => if row.1 == x && [].isPrefixOf row.2 then
        some (row.2.drop 0) else none) := by simpa using paths
    congr 2
    · exact congrArg List.isEmpty below
    · funext value
      congr 1
      · exact congrArg (List.foldl (fun depth (suffix : List FieldId) => max depth suffix.length) 0) below
  have contains : target.movedFields.contains (y, []) = source.movedFields.contains (x, []) := by
    simp only [List.contains_eq_any_beq]
    change target.movedFields.any (fun row => (y == row.1) && ([] == row.2)) =
      source.movedFields.any (fun row => (x == row.1) && ([] == row.2))
    have swap (a b : PlaceId) : (a == b) = (b == a) := by
      by_cases h : a = b
      · simp [h]
      · rw [beq_false_of_ne h, beq_false_of_ne (Ne.symm h)]
    simp only [swap y, swap x]
    exact anyMoved (fun path => [] == path)
  have canInitialize : new.mayInitialize target dst ceiling = old.mayInitialize source src ceiling := by
    unfold Memory.mayInitialize
    change (if !target.initialized.contains y then true else
      if Memory.initializedAt target y [] then true else
      if target.movedFields.any (fun row => row.1 == y && row.2 != [] && row.2.isPrefixOf []) then false else
      if target.movedFields.contains (y, []) then true else new.discardRemainder target dst true ceiling) =
      (if !source.initialized.contains x then true else
      if Memory.initializedAt source x [] then true else
      if source.movedFields.any (fun row => row.1 == x && row.2 != [] && row.2.isPrefixOf []) then false else
      if source.movedFields.contains (x, []) then true else old.discardRemainder source src true ceiling)
    rw [initBit, init]
    simp only [Bool.and_assoc]
    rw [anyMoved (fun path => path != [] && path.isPrefixOf []), contains, discard]
  have owner (status : Own.Status) :
      new.ownerView target y ty status = old.ownerView source x ty status := by
    unfold Memory.ownerView
    rw [addresses, related.nextAddressId, related.ownership, fr, writable,
      show ((new.mutableLocals.lookup source.frame).getD []).contains y = true from writable']
  have writeOwner : new.writeOwnerView target dst ceiling = old.writeOwnerView source src ceiling := by
    unfold Memory.writeOwnerView
    change new.ownerView target y ty (if !target.initialized.contains y ||
      target.movedFields.any (fun row => row.1 == y && row.2.isPrefixOf []) ||
      new.discardRemainder target dst false ceiling then .moved else .owned) =
      old.ownerView source x ty (if !source.initialized.contains x ||
      source.movedFields.any (fun row => row.1 == x && row.2.isPrefixOf []) ||
      old.discardRemainder source src false ceiling then .moved else .owned)
    rw [initBit, anyMoved (fun path => path.isPrefixOf []), discard, owner]
  have authorize : new.authorizeWrite target dst ceiling = old.authorizeWrite source src ceiling := by
    unfold Memory.authorizeWrite
    rw [writeOwner, discard]
  exact ⟨fun h => ⟨validOld, live ▸ h.live, canInitialize ▸ h.initializes, authorize ▸ h.authorized, init ▸ h.copy⟩,
    fun h => ⟨validNew, live.symm ▸ h.live, canInitialize.symm ▸ h.initializes, authorize.symm ▸ h.authorized, init.symm ▸ h.copy⟩⟩


/-- The destination write and its storage postcondition transport in both
directions. Each endpoint is the actual result of the interpreter's write. -/
theorem RegisterRenaming.writeRegister {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) (kept : reg.id ∉ erasedRegisters certificate source.frame)
    (value : language.operands.Val) (ceiling : Nat) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let srcPlace := BIR.register (graphBase locals graph) reg
    let dstPlace := BIR.register (graphBase projectedLocals projected) reg
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ saved, old.Writes source srcPlace value saved ceiling →
      ∃ saved', new.Writes target dstPlace value saved' ceiling ∧
        RegisterRenaming certificate ssa saved saved') ∧
    (∀ saved', new.Writes target dstPlace value saved' ceiling →
      ∃ saved, old.Writes source srcPlace value saved ceiling ∧
        RegisterRenaming certificate ssa saved saved') := by
  dsimp only
  constructor
  · intro saved wrote
    obtain ⟨owners, ready⟩ := VirtualRootReady.ofWrites wrote
    have step := ready.writes value
    have endpoint := Option.some.inj (wrote.2.2.1.symm.trans step.2.2.1)
    subst saved
    exact ⟨_, ((related.registerWriteReady valid formed found defined kept owners ceiling).mpr ready).writes value,
      related.storeRegister found reg kept value owners⟩
  · intro saved wrote
    obtain ⟨owners, ready⟩ := VirtualRootReady.ofWrites wrote
    have step := ready.writes value
    have endpoint := Option.some.inj (wrote.2.2.1.symm.trans step.2.2.1)
    subst saved
    exact ⟨_, ((related.registerWriteReady valid formed found defined kept owners ceiling).mp ready).writes value,
      related.storeRegister found reg kept value owners⟩

private def openVirtual (state : MemoryRegisters language profile) (root : PlaceId) :
    MemoryRegisters language profile :=
  if state.live.contains root then state else {state with live := root :: state.live}

private theorem beginVirtual_iff {memory : Memory lang profile} {state opened : MemoryRegisters language profile}
    {root : PlaceId} (classified : memory.classAt state.frame root = some .virtual) {ceiling : Nat} :
    (if state.live.contains root then opened = state else memory.Begins state root opened ceiling) ↔
      opened = openVirtual state root := by
  by_cases live : root ∈ state.live
  · simp [openVirtual, live]
  · simp [openVirtual, live, Memory.Begins, classified]

private theorem openVirtual_frame (state : MemoryRegisters language profile) (root : PlaceId) :
    (openVirtual state root).frame = state.frame := by
  unfold openVirtual
  split <;> rfl

private theorem RegisterRenaming.openRegister {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {src dst : PlaceId} (maps : framePlaceImage certificate source.frame locals graph src = some dst) :
    RegisterRenaming certificate ssa (openVirtual source src) (openVirtual target dst) := by
  obtain ⟨ls, cfg, block, found', blockFound, image⟩ := related.frame.image
  change AList.lookup ssa.functions source.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  let renumber := framePlaceImage certificate source.frame locals graph
  have live : target.live.contains dst = source.live.contains src := by
    rw [show target.live = source.live.filterMap renumber from congrArg MemoryFrame.live image]
    exact projectNames_contains _ _ maps (fun _ hit => framePlaceImage_kept_injective hit maps)
  unfold openVirtual
  rw [live]
  split
  · exact related
  · refine ⟨⟨⟨locals, graph, block, found, blockFound, ?_⟩, related.frame.addresses⟩,
      related.callers, related.bytes, related.ownership, related.nextAddressId, related.effects, related.exhausted⟩
    change {target.toMemoryFrame with live := dst :: target.live} =
      frameImage certificate locals graph block {source.toMemoryFrame with live := src :: source.live}
    simp only [image, frameImage, List.filterMap_cons, maps]

/-- A retained register parameter may open a virtual lifetime before its
write. Both steps transport and the singleton never exhausts byte storage. -/
theorem RegisterRenaming.registerParam {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) (kept : reg.id ∉ erasedRegisters certificate source.frame)
    (value : language.operands.Val) (exhausting : Bool) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let src := BIR.register (graphBase locals graph) reg
    let dst := BIR.register (graphBase projectedLocals projected) reg
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ saved, old.ParamOutcome [⟨ty, src⟩] [value] source saved exhausting →
      ∃ saved', new.ParamOutcome [⟨ty, dst⟩] [value] target saved' exhausting ∧
        RegisterRenaming certificate ssa saved saved') ∧
    (∀ saved', new.ParamOutcome [⟨ty, dst⟩] [value] target saved' exhausting →
      ∃ saved, old.ParamOutcome [⟨ty, src⟩] [value] source saved exhausting ∧
        RegisterRenaming certificate ssa saved saved') := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let src := BIR.register (graphBase locals graph) reg
  let dst := BIR.register (graphBase projectedLocals projected) reg
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  have fr : target.frame = source.frame := by
    obtain ⟨_, _, _, _, _, image⟩ := related.frame.image
    simpa only [frameImage] using congrArg MemoryFrame.frame image
  have sourceClass : old.classAt source.frame src.logical.root = some .virtual :=
    Concrete.Memory.SSARenaming.registerClass_of_def found defined
  have targetClass : new.classAt target.frame dst.logical.root = some .virtual :=
    fr.symm ▸ (erase_keptRegister_metadata valid formed found defined kept).2.1
  cases exhausting with
  | true =>
    have fits₁ : old.ParamSpaceFits [⟨ty, src⟩] source := by
      apply paramSpace_of_live_or_virtual
      intro p member
      obtain rfl := List.mem_singleton.mp member
      exact .inr sourceClass
    have fits₂ : new.ParamSpaceFits [⟨ty, dst⟩] target := by
      apply paramSpace_of_live_or_virtual
      intro p member
      obtain rfl := List.mem_singleton.mp member
      exact .inr targetClass
    exact ⟨fun _ ran => (fits₁.not_exhausted ran).elim, fun _ ran => (fits₂.not_exhausted ran).elim⟩
  | false =>
    have maps : framePlaceImage certificate source.frame locals graph src.logical.root = some dst.logical.root :=
      placeImage_of_register certificate source.frame _ _ reg kept
    have opened := related.openRegister found maps
    have openedFn := openVirtual_frame source src.logical.root
    have writes := opened.writeRegister valid formed (openedFn.symm ▸ found) defined
      (openedFn.symm ▸ kept) value profile.memoryTarget.addressCeiling
    dsimp only at writes
    simp only [openedFn] at writes
    constructor
    · intro saved ran
      change old.WriteParams [⟨ty, src⟩] [value] source saved false at ran
      cases ran with
      | cons started write more =>
        cases more with
        | nil =>
          have eq := (beginVirtual_iff sourceClass).mp started
          subst eq
          obtain ⟨saved', wrote, related⟩ := writes.1 _ write
          exact ⟨saved', .cons ((beginVirtual_iff targetClass).mpr rfl) wrote (.nil _), related⟩
    · intro saved ran
      change new.WriteParams [⟨ty, dst⟩] [value] target saved false at ran
      cases ran with
      | cons started write more =>
        cases more with
        | nil =>
          have eq := (beginVirtual_iff targetClass).mp started
          subst eq
          obtain ⟨saved', wrote, related⟩ := writes.2 _ write
          exact ⟨saved', .cons ((beginVirtual_iff sourceClass).mpr rfl) wrote (.nil _), related⟩


end Concrete.SSA.ZSTErasure
