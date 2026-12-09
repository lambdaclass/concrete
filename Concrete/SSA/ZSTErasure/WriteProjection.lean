import Concrete.SSA.ZSTErasure.AddressProjection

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
  refine ⟨⟨⟨locals, graph, block, found, blockFound, ?_⟩, related.frame.addresses, related.frame.materialized⟩,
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
  · refine ⟨⟨⟨locals, graph, block, found, blockFound, ?_⟩, related.frame.addresses, related.frame.materialized⟩,
      related.callers, related.bytes, related.ownership, related.nextAddressId, related.effects, related.exhausted⟩
    change {target.toMemoryFrame with live := dst :: target.live} =
      frameImage certificate locals graph block {source.toMemoryFrame with live := src :: source.live}
    simp only [image, frameImage, List.filterMap_cons, maps]

/-- One retained register parameter opens its virtual lifetime, if needed, and
is written, at any ceiling. -/
theorem RegisterRenaming.registerWriteParams {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) (kept : reg.id ∉ erasedRegisters certificate source.frame)
    (value : language.operands.Val) (ceiling : Nat) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let src := BIR.register (graphBase locals graph) reg
    let dst := BIR.register (graphBase projectedLocals projected) reg
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ saved, old.WriteParams [⟨ty, src⟩] [value] source saved false ceiling →
      ∃ saved', new.WriteParams [⟨ty, dst⟩] [value] target saved' false ceiling ∧
        RegisterRenaming certificate ssa saved saved') ∧
    (∀ saved', new.WriteParams [⟨ty, dst⟩] [value] target saved' false ceiling →
      ∃ saved, old.WriteParams [⟨ty, src⟩] [value] source saved false ceiling ∧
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
  have maps : framePlaceImage certificate source.frame locals graph src.logical.root = some dst.logical.root :=
    placeImage_of_register certificate source.frame _ _ reg kept
  have opened := related.openRegister found maps
  have openedFn := openVirtual_frame source src.logical.root
  have writes := opened.writeRegister valid formed (openedFn.symm ▸ found) defined
    (openedFn.symm ▸ kept) value ceiling
  dsimp only at writes
  simp only [openedFn] at writes
  constructor
  · intro saved ran
    change old.WriteParams [⟨ty, src⟩] [value] source saved false ceiling at ran
    cases ran with
    | cons started write more =>
      cases more with
      | nil =>
        have eq := (beginVirtual_iff sourceClass).mp started
        subst eq
        obtain ⟨saved', wrote, related⟩ := writes.1 _ write
        exact ⟨saved', .cons ((beginVirtual_iff targetClass).mpr rfl) wrote (.nil _), related⟩
  · intro saved ran
    change new.WriteParams [⟨ty, dst⟩] [value] target saved false ceiling at ran
    cases ran with
    | cons started write more =>
      cases more with
      | nil =>
        have eq := (beginVirtual_iff targetClass).mp started
        subst eq
        obtain ⟨saved', wrote, related⟩ := writes.2 _ write
        exact ⟨saved', .cons ((beginVirtual_iff sourceClass).mpr rfl) wrote (.nil _), related⟩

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
    exact related.registerWriteParams valid formed found defined kept value _

private theorem projectRows_selectedPaths (renumber : PlaceId → Option PlaceId)
    (rows : AList PlaceId (List FieldId)) {root root' : PlaceId}
    (maps : renumber root = some root') (unique : ∀ key, renumber key = some root' → key = root)
    (select : List FieldId → Option (List FieldId)) :
    (projectRows renumber rows).filterMap (fun (key, path) => if key == root' then select path else none) =
      rows.filterMap (fun (key, path) => if key == root then select path else none) := by
  induction rows with
  | nil => rfl
  | cons row tail ih =>
    obtain ⟨key, path⟩ := row
    by_cases same : key = root
    · subst key
      cases picked : select path with
      | none => simpa [projectRows, maps, List.filterMap_cons, picked] using ih
      | some value => simpa [projectRows, maps, List.filterMap_cons, picked] using congrArg (value :: ·) ih
    · cases hit : renumber key with
      | none => simpa [projectRows, same, hit] using ih
      | some translated =>
        have distinct : translated ≠ root' := fun eq => same (unique key (eq ▸ hit))
        simpa [projectRows, same, distinct, hit] using ih

private theorem projectRows_filterPaths (renumber : PlaceId → Option PlaceId)
    (rows : AList PlaceId (List FieldId)) {root : PlaceId}
    (maps : renumber root = some root) (unique : ∀ key, renumber key = some root → key = root)
    (discard : List FieldId → Bool) :
    projectRows renumber (rows.filter (fun (key, path) => key != root || !discard path)) =
      (projectRows renumber rows).filter (fun (key, path) => key != root || !discard path) := by
  induction rows with
  | nil => rfl
  | cons row tail ih =>
    obtain ⟨key, path⟩ := row
    by_cases same : key = root
    · subst key
      cases test : discard path <;> simpa [projectRows, maps, test] using ih
    · cases hit : renumber key with
      | none => simpa [projectRows, same, hit] using ih
      | some translated =>
        have distinct : translated ≠ root := fun eq => same (unique key (eq ▸ hit))
        simpa [projectRows, same, distinct, hit] using congrArg ((translated, path) :: ·) ih

private theorem RegisterRenaming.markMaterializedWritten {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {ty nominal : language.operands.Ty} (place : Place _ ty)
    (declared : AList.lookup locals place.root = some nominal)
    (kept : place.root ∉ erasedRoots certificate p.frame) (owners : Own.State) :
    RegisterRenaming certificate ssa (Memory.markWritten p ⟨place, .materialized⟩ owners)
      (Memory.markWritten q ⟨place, .materialized⟩ owners) := by
  obtain ⟨ls, cfg, block, found', blockFound, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have maps := framePlaceImage_of_local (graph := graph) declared kept
  have unique (key : PlaceId) (hit : framePlaceImage certificate p.frame locals graph key = some place.root) :=
    framePlaceImage_kept_injective hit maps
  let renumber := framePlaceImage certificate p.frame locals graph
  change renumber place.root = some place.root at maps
  have init : q.initialized = p.initialized.filterMap renumber := congrArg MemoryFrame.initialized frame
  have initBit := (congrArg (List.contains · place.root) init).trans
    (projectNames_contains renumber p.initialized maps unique)
  have init' : (if q.initialized.contains place.root then q.initialized else place.root :: q.initialized) =
      (if p.initialized.contains place.root then p.initialized else place.root :: p.initialized).filterMap renumber := by
    rw [initBit, init]
    split
    · rfl
    · simp only [List.filterMap_cons, maps]
  have addresses : AList.lookup q.addressIds place.root = AList.lookup p.addressIds place.root :=
    (congrArg (fun f : MemoryFrame _ => f.addressIds.lookup place.root) frame).trans
      (framePlaceImage_lookup _ maps)
  refine ⟨⟨⟨locals, graph, block, found, blockFound, ?_⟩, related.frame.addresses, related.frame.materialized⟩,
    related.callers, related.bytes, ?_, related.nextAddressId, related.effects, related.exhausted⟩
  · unfold Memory.markWritten
    dsimp only
    rw [init']
    rw [show q.movedFields = projectRows renumber p.movedFields from congrArg MemoryFrame.movedFields frame,
      ← projectRows_filterPaths renumber p.movedFields maps unique place.path.isPrefixOf]
    simp only [frameImage, frame, renumber]
  · unfold Memory.markWritten Memory.commitOwner
    dsimp only
    rw [addresses, related.ownership]

private theorem RegisterRenaming.materializedAuthorization {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {ty nominal : language.operands.Ty} (place : Place _ ty)
    (declared : AList.lookup locals place.root = some nominal)
    (kept : place.root ∉ erasedRoots certificate p.frame) (ceiling : Nat) :
    let slot : MemoryPlace _ ty := ⟨place, .materialized⟩
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    new.mayInitialize q slot ceiling = old.mayInitialize p slot ceiling ∧
      new.authorizeWrite q slot ceiling = old.authorizeWrite p slot ceiling := by
  let slot : MemoryPlace _ ty := ⟨place, .materialized⟩
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  obtain ⟨ls, cfg, block, found', _, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have maps := framePlaceImage_of_local (graph := graph) declared kept
  have unique (key : PlaceId) (hit : framePlaceImage certificate p.frame locals graph key = some place.root) :=
    framePlaceImage_kept_injective hit maps
  let renumber := framePlaceImage certificate p.frame locals graph
  have access := erase_materialized_access (place := place) found frame declared kept
  have initBit : q.initialized.contains place.root = p.initialized.contains place.root :=
    (congrArg (fun f : MemoryFrame _ => f.initialized.contains place.root) frame).trans
      (projectNames_contains renumber p.initialized maps unique)
  have paths : q.movedFields = projectRows renumber p.movedFields := congrArg MemoryFrame.movedFields frame
  have anyMoved (predicate : List FieldId → Bool) :
      q.movedFields.any (fun row => row.1 == place.root && predicate row.2) =
        p.movedFields.any (fun row => row.1 == place.root && predicate row.2) := by
    rw [paths, projectRows_any _ _ _ maps unique]
  have exactPath : q.movedFields.contains (place.root, place.path) =
      p.movedFields.contains (place.root, place.path) := by
    simp only [List.contains_eq_any_beq]
    change q.movedFields.any (fun row => (place.root == row.1) && (place.path == row.2)) =
      p.movedFields.any (fun row => (place.root == row.1) && (place.path == row.2))
    have swap (key : PlaceId) : (place.root == key) = (key == place.root) := by
      by_cases same : place.root = key
      · simp [same]
      · rw [beq_false_of_ne same, beq_false_of_ne (Ne.symm same)]
    simpa only [swap] using anyMoved (fun path => place.path == path)
  have remainder (allow : Bool) : new.discardRemainder q slot allow ceiling =
      old.discardRemainder p slot allow ceiling := by
    have below : (q.movedFields.filterMap fun (key, path) => if key == place.root then
        (if place.path.isPrefixOf path then some (path.drop place.path.length) else none) else none) =
        (p.movedFields.filterMap fun (key, path) => if key == place.root then
        (if place.path.isPrefixOf path then some (path.drop place.path.length) else none) else none) := by
      rw [paths]
      exact projectRows_selectedPaths _ _ maps unique
        (fun path => if place.path.isPrefixOf path then some (path.drop place.path.length) else none)
    unfold Memory.discardRemainder
    dsimp only
    rw [show new.loadBacking q slot ceiling = old.loadBacking p slot ceiling from
      access.loadBacking_eq related.bytes ceiling]
    have below' : (q.movedFields.filterMap fun (key, path) => if key == place.root &&
        place.path.isPrefixOf path then some (path.drop place.path.length) else none) =
        (p.movedFields.filterMap fun (key, path) => if key == place.root &&
        place.path.isPrefixOf path then some (path.drop place.path.length) else none) := by
      have combine (key : PlaceId) (path : List FieldId) :
          (if key == place.root then
            (if place.path.isPrefixOf path then some (path.drop place.path.length) else none) else none) =
          (if key == place.root && place.path.isPrefixOf path then some (path.drop place.path.length) else none) := by
        cases key == place.root <;> rfl
      simpa only [combine] using below
    congr 2
    · exact congrArg List.isEmpty below'
    · funext value
      congr 1
      exact congrArg (List.foldl (fun depth (suffix : List FieldId) => max depth suffix.length) 0) below'
  have owners (status : Own.Status) :
      new.ownerView q place.root ty status = old.ownerView p place.root ty status :=
    related.materializedOwnerView formed found declared kept ty status
  constructor
  · unfold Memory.mayInitialize
    dsimp only [slot]
    simp only [Bool.and_assoc]
    rw [initBit, access.initialized, anyMoved (fun path => path != place.path && path.isPrefixOf place.path),
      exactPath, remainder true]
  · unfold Memory.authorizeWrite Memory.writeOwnerView
    dsimp only [slot]
    rw [initBit, anyMoved (fun path => path.isPrefixOf place.path), remainder false,
      owners, remainder true]

private theorem RegisterRenaming.storesMaterialized {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {ty nominal : language.operands.Ty} (place : Place _ ty)
    (declared : AList.lookup locals place.root = some nominal)
    (kept : place.root ∉ erasedRoots certificate p.frame) (value : language.operands.Val) (ceiling : Nat) :
    (erase certificate ssa).regView.metaView.StoresValue q ⟨place, .materialized⟩ value ceiling ↔
      ssa.regView.metaView.StoresValue p ⟨place, .materialized⟩ value ceiling := by
  obtain ⟨ls, cfg, block, found', _, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have access := erase_materialized_access (place := place) found frame declared kept
  unfold Memory.StoresValue
  dsimp only
  rw [related.loadMaterializedValue found declared kept, access.zero, access.range, related.bytes]

private theorem RegisterRenaming.installMaterializedValue {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {root : PlaceId} {ty : language.operands.Ty} (declared : AList.lookup locals root = some ty)
    (kept : root ∉ erasedRoots certificate p.frame) (value : language.operands.Val) :
    RegisterRenaming certificate ssa
      {p with zeroValues := (root, value) :: p.zeroValues.erase root}
      {q with zeroValues := (root, value) :: q.zeroValues.erase root} := by
  obtain ⟨ls, cfg, block, found', blockFound, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have maps := framePlaceImage_of_local (graph := graph) declared kept
  have unique (key : PlaceId) (hit : framePlaceImage certificate p.frame locals graph key = some root) :=
    framePlaceImage_kept_injective hit maps
  refine ⟨⟨⟨locals, graph, block, found, blockFound, ?_⟩, related.frame.addresses, related.frame.materialized⟩,
    related.callers, related.bytes, related.ownership, related.nextAddressId, related.effects, related.exhausted⟩
  change {q.toMemoryFrame with zeroValues := (root, value) :: q.zeroValues.erase root} =
    frameImage certificate locals graph block
      {p.toMemoryFrame with zeroValues := (root, value) :: p.zeroValues.erase root}
  have erased := projectRows_erase_kept _ p.zeroValues maps unique
  simp only [frameImage, frame, projectRows, List.filterMap_cons, maps, Option.map_some]
  exact congrArg (fun rows => { frameImage certificate locals graph block p.toMemoryFrame with
    zeroValues := (root, value) :: rows }) erased.symm

private theorem RegisterRenaming.writeMaterializedValue {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {ty nominal : language.operands.Ty} (place : Place _ ty)
    (declared : AList.lookup locals place.root = some nominal)
    (kept : place.root ∉ erasedRoots certificate p.frame) (value : language.operands.Val) (ceiling : Nat) :
    Option.Rel (RegisterRenaming certificate ssa)
      (ssa.regView.metaView.writeValue p ⟨place, .materialized⟩ value ceiling)
      ((erase certificate ssa).regView.metaView.writeValue q ⟨place, .materialized⟩ value ceiling) := by
  let slot : MemoryPlace _ ty := ⟨place, .materialized⟩
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  obtain ⟨ls, cfg, block, found', _, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have access := erase_materialized_access (place := place) found frame declared kept
  obtain ⟨canInitialize, authorize⟩ := related.materializedAuthorization formed found place declared kept ceiling
  change Option.Rel _ (old.writeValue p slot value ceiling) (new.writeValue q slot value ceiling)
  unfold Memory.writeValue
  dsimp only [slot] at canInitialize authorize ⊢
  rw [access.live, canInitialize, authorize]
  split
  · exact .none
  · cases permission : old.authorizeWrite p slot ceiling with
    | none => exact .none
    | some owners =>
      let left := Memory.markWritten p slot owners
      let right := Memory.markWritten q slot owners
      have marked := related.markMaterializedWritten found place declared kept owners
      change Option.Rel _
        (if old.zeroRoot left.frame place.root then _ else _)
        (if new.zeroRoot right.frame place.root then _ else _)
      rw [show new.zeroRoot right.frame place.root = old.zeroRoot left.frame place.root from access.zero]
      split
      · unfold Memory.replaceLocal
        rw [show AList.lookup right.zeroValues place.root = AList.lookup left.zeroValues place.root from access.zeroValue]
        split
        · exact .some (marked.installMaterializedValue found declared kept value)
        · simp only [bind_assoc, pure_bind]
          change Option.Rel _
            (do
              let base ← AList.lookup left.zeroValues place.root
              let stored ← language.replaceField base place.path value
              some {left with zeroValues := (place.root, stored) :: left.zeroValues.erase place.root})
            (do
              let base ← AList.lookup left.zeroValues place.root
              let stored ← language.replaceField base place.path value
              some {right with zeroValues := (place.root, stored) :: right.zeroValues.erase place.root})
          cases AList.lookup left.zeroValues place.root with
          | none => exact .none
          | some base =>
            change Option.Rel _
              (language.replaceField base place.path value >>= fun stored =>
                some {left with zeroValues := (place.root, stored) :: left.zeroValues.erase place.root})
              (language.replaceField base place.path value >>= fun stored =>
                some {right with zeroValues := (place.root, stored) :: right.zeroValues.erase place.root})
            cases language.replaceField base place.path value with
            | none => exact .none
            | some stored => exact .some (marked.installMaterializedValue found declared kept stored)
      · rw [show new.rangeAt right place = old.rangeAt left place from access.range,
          show right.bytes = left.bytes from related.bytes]
        cases old.rangeAt left place with
        | none => exact .none
        | some range =>
          cases Memory.byteRuns profile.memoryTarget ty value with
          | none => exact .none
          | some runs =>
            change Option.Rel _
              (Memory.storeRuns profile.memoryTarget ceiling range runs left.bytes >>= fun bytes => some {left with bytes})
              (Memory.storeRuns profile.memoryTarget ceiling range runs left.bytes >>= fun bytes => some {right with bytes})
            cases Memory.storeRuns profile.memoryTarget ceiling range runs left.bytes with
            | none => exact .none
            | some bytes =>
              exact .some ⟨marked.frame, marked.callers, rfl, marked.ownership, marked.nextAddressId,
                marked.effects, marked.exhausted⟩

/-- A retained materialized write checks the same authorization, writes to the
same projected key or byte range, and meets the complete storage postcondition. -/
theorem RegisterRenaming.writeMaterialized {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {ty nominal : language.operands.Ty} {place : Place _ ty}
    (declared : AList.lookup locals place.root = some nominal)
    (kept : place.root ∉ erasedRoots certificate p.frame) (value : language.operands.Val) (ceiling : Nat) :
    let slot : MemoryPlace _ ty := ⟨place, .materialized⟩
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ saved, old.Writes p slot value saved ceiling →
      ∃ saved', new.Writes q slot value saved' ceiling ∧ RegisterRenaming certificate ssa saved saved') ∧
    (∀ saved', new.Writes q slot value saved' ceiling →
      ∃ saved, old.Writes p slot value saved ceiling ∧ RegisterRenaming certificate ssa saved saved') := by
  dsimp only
  obtain ⟨ls, cfg, block, found', _, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have access := erase_materialized_access (place := place) found frame declared kept
  have fn : q.frame = p.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame frame
  have maps := framePlaceImage_of_local (graph := graph) declared kept
  have backing : AList.lookup q.materialized place.root = AList.lookup p.materialized place.root :=
    (congrArg (fun f : MemoryFrame _ => f.materialized.lookup place.root) frame).trans
      (framePlaceImage_lookup _ maps)
  have stored {left right : MemoryRegisters language profile}
      (image : RegisterRenaming certificate ssa left right) (sameFn : left.frame = p.frame) :=
    image.storesMaterialized (sameFn.symm ▸ found) place declared (sameFn.symm ▸ kept) value ceiling
  have writes := related.writeMaterializedValue formed found place declared kept value ceiling
  constructor
  · intro saved ran
    have sameFn := (Concrete.Memory.SSARenaming.writesPoint ran).2.2.1
    rw [ran.2.2.1] at writes
    cases writeEq : (erase certificate ssa).regView.metaView.writeValue q ⟨place, .materialized⟩ value ceiling with
    | none => rw [writeEq] at writes; cases writes
    | some saved' =>
      rw [writeEq] at writes
      cases writes with
      | some image =>
        refine ⟨saved', ⟨⟨access.valid.trans ran.1.1, access.initialized.symm ▸ ran.1.2⟩,
          ?_, writeEq, (stored image sameFn).mpr ran.2.2.2⟩, image⟩
        intro physical
        obtain ⟨layout, layoutAt, zero⟩ := ran.2.1 physical
        exact ⟨layout, access.layout.trans layoutAt, backing.symm ▸ zero⟩
  · intro saved' ran
    rw [ran.2.2.1] at writes
    cases writeEq : ssa.regView.metaView.writeValue p ⟨place, .materialized⟩ value ceiling with
    | none => rw [writeEq] at writes; cases writes
    | some saved =>
      rw [writeEq] at writes
      cases writes with
      | some image =>
        obtain ⟨_, _, _, _, _, nextFrame⟩ := image.frame.image
        have sameFn : saved'.frame = saved.frame := by
          simpa only [frameImage] using congrArg MemoryFrame.frame nextFrame
        have sourceFn := sameFn.symm.trans ((Concrete.Memory.SSARenaming.writesPoint ran).2.2.1.trans fn)
        refine ⟨saved, ⟨⟨access.valid.symm.trans ran.1.1, access.initialized ▸ ran.1.2⟩,
          ?_, writeEq, (stored image sourceFn).mp ran.2.2.2⟩, image⟩
        intro physical
        obtain ⟨layout, layoutAt, zero⟩ := ran.2.1 physical
        exact ⟨layout, access.layout.symm.trans layoutAt, backing ▸ zero⟩
/-- Ending a kept materialized root uses the same owner view, including the
discharge check for any live remainder after field moves. -/
theorem RegisterRenaming.canEndMaterialized {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {root : PlaceId} {ty : language.operands.Ty} (declared : AList.lookup locals root = some ty)
    (kept : root ∉ erasedRoots certificate p.frame) :
    (erase certificate ssa).regView.metaView.canEnd q root = ssa.regView.metaView.canEnd p root := by
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  obtain ⟨ls, cfg, block, found', _, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  let place : Place _ ty := ⟨root, []⟩
  have access := erase_materialized_access (place := place) found frame declared kept
  have maps := framePlaceImage_of_local (graph := graph) declared kept
  let renumber := framePlaceImage certificate p.frame locals graph
  have fn : q.frame = p.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame frame
  have initBit : q.initialized.contains root = p.initialized.contains root :=
    (congrArg (fun f : MemoryFrame _ => f.initialized.contains root) frame).trans
      (projectNames_contains renumber p.initialized maps (fun _ hit => framePlaceImage_kept_injective hit maps))
  have paths : q.movedFields = projectRows renumber p.movedFields := congrArg MemoryFrame.movedFields frame
  have moved : (q.movedFields.filterMap fun (key, path) => if key == root then some path else none) =
      p.movedFields.filterMap (fun (key, path) => if key == root then some path else none) := by
    rw [paths]
    exact projectRows_selectedPaths renumber _ maps (fun _ hit => framePlaceImage_kept_injective hit maps) some
  have owners (status : Own.Status) : new.ownerView q root ty status = old.ownerView p root ty status :=
    related.materializedOwnerView formed found declared kept ty status
  have oldTy : old.rootType p.frame root = some ty :=
    Concrete.Memory.SSARenaming.registerType_of_local found declared
  have oldClass : old.classAt p.frame root = some .materialized :=
    Concrete.Memory.SSARenaming.registerClass_of_local found declared
  obtain ⟨typed, classified⟩ := erase_keptLocal_metadata (certificate := certificate) found declared kept
  have newTy : new.rootType q.frame root = some ty := fn.symm ▸ typed
  have newClass : new.classAt q.frame root = some .materialized := fn.symm ▸ classified
  change new.canEnd q root = old.canEnd p root
  unfold Memory.canEnd Memory.endOwnerView
  have backing : new.loadBacking q (ty := ty) ⟨⟨root, []⟩, .materialized⟩ =
      old.loadBacking p (ty := ty) ⟨⟨root, []⟩, .materialized⟩ := access.loadBacking_eq related.bytes _
  simp only [newTy, oldTy, Option.map_some, initBit, moved, newClass, oldClass, Option.any_some, backing, owners]
  rfl

/-- Retiring a surviving key on both sides preserves the relation, with the
same released bytes. -/
theorem RegisterRenaming.retire {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {root root' : PlaceId} (maps : framePlaceImage certificate p.frame locals graph root = some root')
    {bytes bytes' : Mem.Memory} (sameBytes : bytes' = bytes) :
    RegisterRenaming certificate ssa {endedRoot p root with bytes} {endedRoot q root' with bytes := bytes'} := by
  obtain ⟨ls, cfg, block, found', blockFound, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  let renumber := framePlaceImage certificate p.frame locals graph
  have unique (key : PlaceId) (hit : renumber key = some root') := framePlaceImage_kept_injective hit maps
  have addresses : AList.lookup q.addressIds root' = AList.lookup p.addressIds root :=
    (congrArg (fun f : MemoryFrame _ => f.addressIds.lookup root') frame).trans
      (framePlaceImage_lookup _ maps)
  have provenance : ∀ row ∈ (endedRoot p root).addressIds, ∃ locals graph ty,
      AList.lookup ssa.functions p.frame = some (locals, graph) ∧
      AList.lookup locals row.1 = some ty ∧ row.1 ∉ erasedRoots certificate p.frame :=
    fun row member => related.frame.addresses row (AList.mem_of_mem_erase root member)
  have handles : ∀ row ∈ (endedRoot p root).materialized, ∃ locals graph ty,
      AList.lookup ssa.functions p.frame = some (locals, graph) ∧
      AList.lookup locals row.1 = some ty ∧ row.1 ∉ erasedRoots certificate p.frame :=
    fun row member => related.frame.materialized row (AList.mem_of_mem_erase root member)
  refine ⟨⟨⟨locals, graph, block, found, blockFound, ?_⟩, provenance, handles⟩,
    related.callers, sameBytes, ?_, related.nextAddressId, related.effects, related.exhausted⟩
  · change (endedRoot q root').toMemoryFrame = frameImage certificate locals graph block (endedRoot p root).toMemoryFrame
    unfold endedRoot
    dsimp only
    simp only [← erase_eq_filter]
    unfold frameImage
    dsimp only
    rw [projectNames_erase_kept _ _ maps unique, projectNames_erase_kept _ _ maps unique,
      projectRows_erase_kept _ _ maps unique, projectRows_erase_kept _ _ maps unique,
      projectRows_erase_kept _ _ maps unique, projectRows_erase_kept _ _ maps unique,
      projectRows_erase_kept _ _ maps unique]
    simp only [frame, frameImage]
  · change (endedRoot q root').ownership = (endedRoot p root).ownership
    unfold endedRoot
    dsimp only
    rw [addresses, related.ownership]

/-- The actual end of a retained lifetime retires the projected key and, for
backed storage, frees the same physical block in both executions. -/
theorem RegisterRenaming.endMaterialized {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {root : PlaceId} {ty : language.operands.Ty} (declared : AList.lookup locals root = some ty)
    (kept : root ∉ erasedRoots certificate p.frame) :
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ done, old.Ends p root done →
      ∃ done', new.Ends q root done' ∧ RegisterRenaming certificate ssa done done') ∧
    (∀ done', new.Ends q root done' →
      ∃ done, old.Ends p root done ∧ RegisterRenaming certificate ssa done done') := by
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
  have liveIff : root ∈ q.live ↔ root ∈ p.live := by simp only [← List.contains_iff_mem, live]
  have oldClass : old.classAt p.frame root = some .materialized :=
    Concrete.Memory.SSARenaming.registerClass_of_local found declared
  have newClass : new.classAt q.frame root = some .materialized :=
    fn.symm ▸ (erase_keptLocal_metadata found declared kept).2
  have layout : new.layoutAt q.frame root = old.layoutAt p.frame root :=
    fn.symm ▸ erase_layoutAt_kept certificate ssa p.frame root kept
  have handles : AList.lookup q.materialized root = AList.lookup p.materialized root :=
    (congrArg (fun f : MemoryFrame _ => f.materialized.lookup root) frame).trans
      (framePlaceImage_lookup _ maps)
  have canEnd := related.canEndMaterialized formed found declared kept
  constructor
  · intro done ran
    obtain ⟨live, ready⟩ := ran.1
    rcases ran.2 with ⟨virtual, _⟩ | ⟨_, ⟨shape, foundShape, zero, rfl⟩ | backed⟩
    · cases oldClass.symm.trans virtual
    · exact ⟨endedRoot q root, ⟨⟨liveIff.mpr live, canEnd.symm ▸ ready⟩,
        .inr ⟨newClass, .inl ⟨shape, layout.trans foundShape, zero, rfl⟩⟩⟩,
        related.retire found maps related.bytes⟩
    · obtain ⟨range, blockId, bytes, handle, id, free, rfl⟩ := backed
      exact ⟨_, ⟨⟨liveIff.mpr live, canEnd.symm ▸ ready⟩,
        .inr ⟨newClass, .inr ⟨range, blockId, bytes, handles.trans handle, id, related.bytes.symm ▸ free, rfl⟩⟩⟩,
        related.retire found maps rfl⟩
  · intro done ran
    obtain ⟨live, ready⟩ := ran.1
    rcases ran.2 with ⟨virtual, _⟩ | ⟨_, ⟨shape, foundShape, zero, rfl⟩ | backed⟩
    · cases newClass.symm.trans virtual
    · exact ⟨endedRoot p root, ⟨⟨liveIff.mp live, canEnd ▸ ready⟩,
        .inr ⟨oldClass, .inl ⟨shape, layout.symm.trans foundShape, zero, rfl⟩⟩⟩,
        related.retire found maps related.bytes⟩
    · obtain ⟨range, blockId, bytes, handle, id, free, rfl⟩ := backed
      exact ⟨_, ⟨⟨liveIff.mp live, canEnd ▸ ready⟩,
        .inr ⟨oldClass, .inr ⟨range, blockId, bytes, handles.symm.trans handle, id, related.bytes ▸ free, rfl⟩⟩⟩,
        related.retire found maps rfl⟩

/-- Opening a retained materialized parameter either reuses a live slot or
starts the same allocation, and the write lands at the related checkpoint.
This is one non-exhausting step of `Memory.WriteParams` at any ceiling. -/
theorem RegisterRenaming.materializedParam {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {ty nominal : language.operands.Ty} {place : Place _ ty}
    (declared : AList.lookup locals place.root = some nominal)
    (kept : place.root ∉ erasedRoots certificate p.frame) (value : language.operands.Val) (ceiling : Nat) :
    let slot : MemoryPlace _ ty := ⟨place, .materialized⟩
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ started stored, (if p.live.contains place.root then started = p
        else old.Begins p place.root started ceiling) → old.Writes started slot value stored ceiling →
      ∃ started' stored', (if q.live.contains place.root then started' = q
        else new.Begins q place.root started' ceiling) ∧ new.Writes started' slot value stored' ceiling ∧
        RegisterRenaming certificate ssa stored stored') ∧
    (∀ started' stored', (if q.live.contains place.root then started' = q
        else new.Begins q place.root started' ceiling) → new.Writes started' slot value stored' ceiling →
      ∃ started stored, (if p.live.contains place.root then started = p
        else old.Begins p place.root started ceiling) ∧ old.Writes started slot value stored ceiling ∧
        RegisterRenaming certificate ssa stored stored') := by
  obtain ⟨ls, cfg, block, found', _, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have maps := framePlaceImage_of_local (graph := graph) declared kept
  have live : q.live.contains place.root = p.live.contains place.root :=
    (congrArg (fun f : MemoryFrame _ => f.live.contains place.root) frame).trans
      (projectNames_contains _ _ maps (fun _ hit => framePlaceImage_kept_injective hit maps))
  obtain ⟨beginForward, beginBackward⟩ := related.beginMaterialized found declared kept ceiling
  have writeAt {left right : MemoryRegisters language profile}
      (image : RegisterRenaming certificate ssa left right) (frameEq : left.frame = p.frame) :=
    image.writeMaterialized formed (frameEq.symm ▸ found) (place := place) declared (frameEq.symm ▸ kept)
      value ceiling
  rw [live]
  constructor
  · intro started stored opened wrote
    by_cases isLive : p.live.contains place.root = true
    · simp only [isLive, ↓reduceIte] at opened ⊢
      subst opened
      obtain ⟨stored', wrote', image⟩ := (writeAt related rfl).1 _ wrote
      exact ⟨q, stored', rfl, wrote', image⟩
    · simp only [isLive, Bool.false_eq_true, ↓reduceIte] at opened ⊢
      obtain ⟨started', opened', image⟩ := beginForward started opened
      obtain ⟨stored', wrote', image'⟩ :=
        (writeAt image (Concrete.Memory.SSARenaming.beginsPoint opened).2.2.1).1 _ wrote
      exact ⟨started', stored', opened', wrote', image'⟩
  · intro started' stored' opened' wrote'
    by_cases isLive : p.live.contains place.root = true
    · simp only [isLive, ↓reduceIte] at opened' ⊢
      subst opened'
      obtain ⟨stored, wrote, image⟩ := (writeAt related rfl).2 _ wrote'
      exact ⟨p, stored, rfl, wrote, image⟩
    · simp only [isLive, Bool.false_eq_true, ↓reduceIte] at opened' ⊢
      obtain ⟨started, opened, image⟩ := beginBackward started' opened'
      obtain ⟨stored, wrote, image'⟩ :=
        (writeAt image (Concrete.Memory.SSARenaming.beginsPoint opened).2.2.1).2 _ wrote'
      exact ⟨started, stored, opened, wrote, image'⟩

/-- A retained register has the same owner view at every status: it has the
same address identity, shared ownership store and mutability on both sides. -/
theorem RegisterRenaming.registerOwnerView {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) (kept : reg.id ∉ erasedRegisters certificate source.frame)
    (nominal : language.operands.Ty) (status : Own.Status) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    (erase certificate ssa).regView.metaView.ownerView target
        (BIR.register (graphBase projectedLocals projected) reg).logical.root nominal status =
      ssa.regView.metaView.ownerView source (BIR.register (graphBase locals graph) reg).logical.root nominal status := by
  obtain ⟨ls, cfg, block, found', _, image⟩ := related.frame.image
  change AList.lookup ssa.functions source.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have fr : target.frame = source.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame image
  have renames := placeImage_of_register certificate source.frame (graphBase locals graph)
    (graphBase (locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1))
      {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}) reg kept
  have addresses := (congrArg (fun f : MemoryFrame _ => AList.lookup f.addressIds
      (BIR.register (graphBase (locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1))
        {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}) reg).logical.root) image).trans
    (framePlaceImage_lookup (certificate := certificate) (fn := source.frame) (locals := locals) (graph := graph)
      source.addressIds renames)
  have mutableRoot := Concrete.Memory.SSARenaming.registerMutable_of_def found defined
  obtain ⟨_, _, mut'⟩ := erase_keptRegister_metadata valid formed found defined kept
  dsimp only at addresses mut' ⊢
  unfold Memory.ownerView
  rw [addresses, related.nextAddressId, related.ownership, fr, mutableRoot, mut']

/-- The return-time permission test of a retained register agrees on both sides. -/
theorem RegisterRenaming.canEndRegister {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) (kept : reg.id ∉ erasedRegisters certificate source.frame) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    (erase certificate ssa).regView.metaView.canEnd target
        (BIR.register (graphBase projectedLocals projected) reg).logical.root =
      ssa.regView.metaView.canEnd source (BIR.register (graphBase locals graph) reg).logical.root := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let src := BIR.register (graphBase locals graph) reg
  let dst := BIR.register (graphBase projectedLocals projected) reg
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  change new.canEnd target dst.logical.root = old.canEnd source src.logical.root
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
  have initBit : target.initialized.contains dst.logical.root = source.initialized.contains src.logical.root := by
    rw [show target.initialized = source.initialized.filterMap renumber from congrArg MemoryFrame.initialized image]
    exact projectNames_contains _ _ renames unique
  have moved : (target.movedFields.filterMap fun (key, path) => if key == dst.logical.root then some path else none) =
      source.movedFields.filterMap (fun (key, path) => if key == src.logical.root then some path else none) := by
    rw [show target.movedFields = projectRows renumber source.movedFields from congrArg MemoryFrame.movedFields image]
    exact projectRows_selectedPaths renumber _ renames unique some
  have typed : old.rootType source.frame src.logical.root = some ty :=
    Concrete.Memory.SSARenaming.registerType_of_def found
      (formed.formed.defsNodup _ (AList.lookup_mem found)) defined
  have cls : old.classAt source.frame src.logical.root = some .virtual :=
    Concrete.Memory.SSARenaming.registerClass_of_def found defined
  obtain ⟨typed', cls', _⟩ := erase_keptRegister_metadata valid formed found defined kept
  have newTy : new.rootType target.frame dst.logical.root = some ty := fr.symm ▸ typed'
  have newClass : new.classAt target.frame dst.logical.root = some .virtual := fr.symm ▸ cls'
  have live : target.live.contains dst.logical.root = source.live.contains src.logical.root := by
    rw [show target.live = source.live.filterMap renumber from congrArg MemoryFrame.live image]
    exact projectNames_contains _ _ renames unique
  have slots : AList.lookup target.virtualValues dst.logical.root =
      AList.lookup source.virtualValues src.logical.root := by
    rw [show target.virtualValues = projectRows renumber source.virtualValues from
      congrArg MemoryFrame.virtualValues image]
    exact framePlaceImage_lookup _ renames
  letI := language.typeDecidableEq
  have backing : new.loadBacking target (ty := ty) ⟨⟨dst.logical.root, []⟩, .virtual⟩ =
      old.loadBacking source (ty := ty) ⟨⟨src.logical.root, []⟩, .virtual⟩ := by
    unfold Memory.loadBacking Memory.validPlace
    simp only [newClass, cls, newTy, typed, live, slots]
  have owners (status : Own.Status) : new.ownerView target dst.logical.root ty status =
      old.ownerView source src.logical.root ty status :=
    related.registerOwnerView valid formed found defined kept ty status
  unfold Memory.canEnd Memory.endOwnerView
  simp only [newTy, typed, Option.map_some, initBit, moved, newClass, cls, Option.any_some, backing, owners]
  rfl

/-- The actual end of a retained register retires its translated key in both
executions. A virtual lifetime has no backing storage. -/
theorem RegisterRenaming.endRegister {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) (kept : reg.id ∉ erasedRegisters certificate source.frame) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let src := (BIR.register (graphBase locals graph) reg).logical.root
    let dst := (BIR.register (graphBase projectedLocals projected) reg).logical.root
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ done, old.Ends source src done →
      ∃ done', new.Ends target dst done' ∧ RegisterRenaming certificate ssa done done') ∧
    (∀ done', new.Ends target dst done' →
      ∃ done, old.Ends source src done ∧ RegisterRenaming certificate ssa done done') := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let src := (BIR.register (graphBase locals graph) reg).logical.root
  let dst := (BIR.register (graphBase projectedLocals projected) reg).logical.root
  obtain ⟨ls, cfg, block, found', _, image⟩ := related.frame.image
  change AList.lookup ssa.functions source.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have fr : target.frame = source.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame image
  have renames : framePlaceImage certificate source.frame locals graph src = some dst :=
    placeImage_of_register certificate source.frame _ _ reg kept
  have live : target.live.contains dst = source.live.contains src := by
    rw [show target.live = source.live.filterMap (framePlaceImage certificate source.frame locals graph) from
      congrArg MemoryFrame.live image]
    exact projectNames_contains _ _ renames (fun _ hit => framePlaceImage_kept_injective hit renames)
  have liveIff : dst ∈ target.live ↔ src ∈ source.live := by simp only [← List.contains_iff_mem, live]
  have cls : ssa.regView.metaView.classAt source.frame src = some .virtual :=
    Concrete.Memory.SSARenaming.registerClass_of_def found defined
  have cls' : (erase certificate ssa).regView.metaView.classAt target.frame dst = some .virtual :=
    fr.symm ▸ (erase_keptRegister_metadata valid formed found defined kept).2.1
  have canEnd := related.canEndRegister valid formed found defined kept
  have retired := related.retire found renames (bytes := source.bytes) related.bytes
  dsimp only at canEnd
  constructor
  · intro done ran
    obtain ⟨⟨isLive, ready⟩, rest⟩ := ran
    rcases rest with ⟨_, rfl⟩ | ⟨materialized, _⟩
    · exact ⟨_, ⟨⟨liveIff.mpr isLive, canEnd ▸ ready⟩, .inl ⟨cls', rfl⟩⟩, retired⟩
    · cases cls.symm.trans materialized
  · intro done' ran
    obtain ⟨⟨isLive, ready⟩, rest⟩ := ran
    rcases rest with ⟨_, rfl⟩ | ⟨materialized, _⟩
    · exact ⟨_, ⟨⟨liveIff.mp isLive, canEnd ▸ ready⟩, .inl ⟨cls, rfl⟩⟩, retired⟩
    · cases cls'.symm.trans materialized

end Concrete.SSA.ZSTErasure
