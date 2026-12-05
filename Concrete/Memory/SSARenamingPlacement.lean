import Concrete.Memory.ReferenceSSAValidation
import Concrete.Memory.Execution

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

def atPoint (q : (MemoryRegisters language profile)) (block : BlockId) (instruction : Nat) : (MemoryRegisters language profile) :=
  {q with block, instruction}

private theorem registerClass_at {ssa : SSA lang profile} {fn locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph)) (root : PlaceId) :
    (ssa.regView (language := language)).metaView.classAt fn root =
      AList.lookup (AList.map (fun _ => StorageClass.materialized) locals ++
        AList.map (fun _ => StorageClass.virtual) (registerDecls (graphBase locals graph) graph)) root := by
  unfold Memory.classAt SSA.regView registerView
  dsimp only
  rw [List.map_map]
  change ((AList.lookup (AList.map (fun (locals, graph) =>
    AList.map (fun _ => StorageClass.materialized) locals ++
      AList.map (fun _ => StorageClass.virtual) (registerDecls (graphBase locals graph) graph))
    ssa.functions) fn).bind fun table => AList.lookup table root) = _
  rw [AList.lookup_map, found]
  rfl

/-- A definition in a stored SSA function decodes to a virtual root.
The register base places all such definitions beyond the physical locals. -/
theorem registerClass_of_def {ssa : SSA lang profile} {fn locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (defined : ⟨ty, reg⟩ ∈ graphDefs graph) :
    let base := graphBase locals graph
    (ssa.regView (language := language)).metaView.classAt fn (BIR.register base reg).logical.root =
      some .virtual := by
  dsimp only
  let base := graphBase locals graph
  let root := (BIR.register base reg).logical.root
  change (ssa.regView (language := language)).metaView.classAt fn root = some .virtual
  rw [registerClass_at found, AList.lookup_append]
  have noPhysical : AList.lookup (AList.map (fun _ => StorageClass.materialized) locals) root = none := by
    rw [AList.lookup_map]
    cases h : AList.lookup locals root with
    | none => rfl
    | some foundTy =>
      have below := local_lt_graphBase (g := graph) (AList.lookup_mem h)
      change base + reg.id < base at below
      omega
  rw [noPhysical]
  change AList.lookup (AList.map (fun _ => StorageClass.virtual) (registerDecls base graph)) root = some .virtual
  rw [AList.lookup_map]
  have member : (root, ty) ∈ registerDecls base graph :=
    List.mem_map_of_mem defined
  obtain ⟨_, registerType⟩ := AList.lookup_isSome_of_mem member
  rw [registerType]
  rfl

theorem registerClass_of_local {ssa : SSA lang profile} {fn locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    {root ty} (localType : AList.lookup locals root = some ty) :
    (ssa.regView (language := language)).metaView.classAt fn root = some .materialized := by
  rw [registerClass_at found, AList.lookup_append, AList.lookup_map, localType]
  rfl

/-- Every virtual root of the register view is a decoded stored definition. -/
theorem registerRoot_of_virtual {ssa : SSA lang profile} {fn locals graph root}
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (virtual : (ssa.regView (language := language)).metaView.classAt fn root = some .virtual) :
    ∃ ty, ∃ reg : SSAValue _ ty, (BIR.register (language := language) (graphBase locals graph) reg).logical.root = root := by
  rw [registerClass_at lookup, AList.lookup_append, AList.lookup_map, AList.lookup_map] at virtual
  cases localType : AList.lookup locals root with
  | some ty => simp [localType] at virtual
  | none =>
    cases regType : AList.lookup (registerDecls (language := language) (graphBase locals graph) graph) root with
    | none => simp [localType, regType] at virtual
    | some ty =>
      obtain ⟨⟨actual, reg⟩, _, eq⟩ := List.mem_map.mp (AList.lookup_mem regType)
      exact ⟨actual, reg, (congrArg Prod.fst eq)⟩

theorem materialized_lt_graphBase {ssa : SSA lang profile} {fn locals graph root}
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    (physical : (ssa.regView (language := language)).metaView.classAt fn root = some .materialized) :
    root.id < graphBase (language := language) locals graph := by
  rw [registerClass_at found, AList.lookup_append, AList.lookup_map, AList.lookup_map] at physical
  cases localType : AList.lookup locals root with
  | none =>
    cases missing : AList.lookup (registerDecls (graphBase (language := language) locals graph) graph) root <;>
      simp [localType, missing] at physical
  | some ty => exact local_lt_graphBase (AList.lookup_mem localType)

theorem registerType_at {ssa : SSA lang profile} {fn locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    (root : PlaceId) :
    (ssa.regView (language := language)).metaView.rootType fn root =
      AList.lookup (locals ++ registerDecls (graphBase locals graph) graph) root := by
  unfold Memory.rootType SSA.regView registerView
  dsimp only
  rw [List.map_map]
  change ((AList.lookup (AList.map (fun (entry : LocalTypes _ × SSAGraph lang) =>
    let (locals, graph) := entry
    let base := graphBase locals graph
    (locals ++ registerDecls base graph,
      (⟨graph.entry, graph.blocks.map fun (block : SSABlock lang) =>
        ⟨block.id, block.params.map (fun (p : Sigma (SSAValue language.operands.Ty)) => ⟨p.1, BIR.register (language := language) base p.2⟩),
          [], lowerSSATerm base block.ending, block.boundaryOrigins⟩⟩ : MemoryGraph lang)))
    ssa.functions) fn).bind fun (locals, _) => AList.lookup locals root) = _
  rw [AList.lookup_map, found]
  rfl

theorem registerType_of_local {ssa : SSA lang profile} {fn locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    {root ty} (localType : AList.lookup locals root = some ty) :
    (ssa.regView (language := language)).metaView.rootType fn root = some ty :=
  (registerType_at found root).trans (AList.lookup_append_some localType)

open ReferenceSSA ReferenceSSA.Register in
theorem buildSSA_destructureRenaming {slice : Slice}
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    (built : buildSSA memory = .ok ssa)
    {fn locals graph} (source : AList.lookup memory.functions fn = some (locals, graph))
    {block : EarlyMemBlock slice} (member : block ∈ graph.blocks.toList)
    {idx origin ty} {place : MemoryPlace EarlyTy ty} {fields}
    (fetched : block.body[idx]? = some ⟨origin, .destructure place fields⟩) :
    StoredInstRenaming memory ssa fn block.id idx ⟨origin, .destructure place fields⟩ := by
  have graphAt : memory.graphAt fn = some graph := congrArg (Option.map Prod.snd) source
  cases (buildSSA_instruction built graphAt member fetched).2 with
  | ordinary stored => exact stored
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

open ReferenceSSA ReferenceSSA.Register in
theorem buildSSA_checkedRenaming {slice : Slice}
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    (built : buildSSA memory = .ok ssa)
    {fn locals graph} (source : AList.lookup memory.functions fn = some (locals, graph))
    {block : EarlyMemBlock slice} (member : block ∈ graph.blocks.toList)
    {idx origin t} {dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t)}
    {flag : MemoryPlace EarlyTy (EarlyLowering slice).bool} {lhs rhs}
    (fetched : block.body[idx]? = some ⟨origin, .addWithOverflow t dst flag lhs rhs⟩)
    : StoredInstRenaming memory ssa fn block.id idx ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ := by
  have graphAt : memory.graphAt fn = some graph := congrArg (Option.map Prod.snd) source
  cases (buildSSA_instruction built graphAt member fetched).2 with
  | ordinary stored => exact stored
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

/-- Placement and writes consult frame metadata but do not consult CFG bodies
or the program counter. -/
structure PlacementMetadata (source target : Memory lang profile)
    (scope : FnId → PlaceId → Prop) : Prop where
  types : ∀ fn root, scope fn root → source.rootType fn root = target.rootType fn root
  classes : ∀ fn root, scope fn root → source.classAt fn root = target.classAt fn root
  layouts : source.layouts = target.layouts
  mutable : ∀ fn root, scope fn root →
    ((AList.lookup source.mutableLocals fn).getD []).contains root =
      ((AList.lookup target.mutableLocals fn).getD []).contains root
  declarations : source.declarations = target.declarations

theorem PlacementMetadata.restrict {m s : Memory lang profile} {large small : FnId → PlaceId → Prop}
    (metadata : PlacementMetadata m s large) (included : ∀ fn root, small fn root → large fn root) :
    PlacementMetadata m s small :=
  ⟨fun fn root tracked => metadata.types fn root (included fn root tracked),
    fun fn root tracked => metadata.classes fn root (included fn root tracked), metadata.layouts,
    fun fn root tracked => metadata.mutable fn root (included fn root tracked), metadata.declarations⟩

open ReferenceSSA in
theorem placementMetadata_of_static {slice : Slice}
    {memory : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    (static : SSAStaticCheck.StaticFacts memory ssa) :
    PlacementMetadata (ssa.regView (language := sliceLanguage slice)).metaView memory
      (fun fn root => ∃ ty, memory.rootType (language := sliceLanguage slice) fn root = some ty ∧
        memory.classAt (language := sliceLanguage slice) fn root = some .materialized) := by
  have frame fn root ty (declared : memory.rootType (language := sliceLanguage slice) fn root = some ty) :=
    static.compat fn (by
      change ((AList.lookup memory.functions fn).bind (fun row => AList.lookup row.1 root)) =
        some ty at declared
      change ((AList.lookup memory.functions fn).map Prod.snd).isSome = true
      cases found : AList.lookup memory.functions fn with
      | none => simp [found] at declared
      | some _ => rfl)
  refine ⟨?_, ?_, static.header.2.2.1, ?_, static.header.2.2.2.2⟩
  · rintro fn root ⟨ty, declared, materialized⟩
    exact ((frame fn root ty declared).types root ty declared materialized).trans declared.symm
  · rintro fn root ⟨ty, declared, materialized⟩
    exact ((frame fn root ty declared).classes root ty declared materialized).trans materialized.symm
  · rintro fn root ⟨ty, declared, materialized⟩
    exact (frame fn root ty declared).mutable root ty declared materialized

open ReferenceSSA in
theorem buildSSA_placementMetadata {slice : Slice}
    {memory : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    (built : buildSSA memory = .ok ssa) :
    PlacementMetadata (ssa.regView (language := sliceLanguage slice)).metaView memory
      (fun fn root => ∃ ty, memory.rootType (language := sliceLanguage slice) fn root = some ty ∧
        memory.classAt (language := sliceLanguage slice) fn root = some .materialized) :=
  placementMetadata_of_static (buildSSA_static built)

variable {scope : FnId → PlaceId → Prop}

theorem PlacementMetadata.layoutAt {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (fn root) : m.layoutAt fn root = s.layoutAt fn root := by
  unfold Memory.layoutAt
  rw [h.layouts]

private theorem PlacementMetadata.validPlace {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (tracked : scope q.frame dst.logical.root) :
    m.validPlace q dst = s.validPlace (atPoint q block pc) dst := by
  unfold Memory.validPlace
  rw [h.classes _ _ tracked, h.types _ _ tracked]
  rfl

private theorem PlacementMetadata.zeroRoot {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (fn root) : m.zeroRoot fn root = s.zeroRoot fn root := by
  unfold Memory.zeroRoot
  rw [h.layoutAt]

private theorem PlacementMetadata.rangeAt {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : Place _ ty) :
    m.rangeAt q dst = s.rangeAt (atPoint q block pc) dst := by
  unfold Memory.rangeAt
  rw [h.layoutAt]
  rfl

private theorem PlacementMetadata.loadBacking {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (ceiling) (tracked : scope q.frame dst.logical.root) :
    m.loadBacking q dst ceiling = s.loadBacking (atPoint q block pc) dst ceiling := by
  unfold Memory.loadBacking
  rw [h.validPlace q block pc dst tracked]
  change (if _ then none else _) = _
  simp only [atPoint, h.zeroRoot]
  unfold Memory.loadMaterialized
  rw [h.rangeAt q block pc]
  rfl

theorem PlacementMetadata.loadValue {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (ceiling) (tracked : scope q.frame dst.logical.root) :
    m.loadValue q dst ceiling = s.loadValue (atPoint q block pc) dst ceiling := by
  unfold Memory.loadValue
  rw [h.loadBacking q block pc dst ceiling tracked]
  rfl

theorem loadValue_advance {m : Memory lang profile} (q : MemoryRegisters language profile)
    {ty : language.operands.Ty} (place : MemoryPlace _ ty) :
    m.loadValue q.advance place = m.loadValue q place :=
  (PlacementMetadata.loadValue (m := m) (s := m) (scope := fun _ _ => True)
    ⟨fun _ _ _ => rfl, fun _ _ _ => rfl, rfl, fun _ _ _ => rfl, rfl⟩
    q q.block (q.instruction + 1) place _ trivial).symm

private theorem PlacementMetadata.discardRemainder {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (copy ceiling) (tracked : scope q.frame dst.logical.root) :
    m.discardRemainder q dst copy ceiling =
      s.discardRemainder (atPoint q block pc) dst copy ceiling := by
  unfold Memory.discardRemainder
  rw [h.loadBacking q block pc dst ceiling tracked, h.declarations]
  rfl

private theorem PlacementMetadata.mayInitialize {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (ceiling) (tracked : scope q.frame dst.logical.root) :
    m.mayInitialize q dst ceiling = s.mayInitialize (atPoint q block pc) dst ceiling := by
  unfold Memory.mayInitialize
  rw [h.discardRemainder q block pc dst _ _ tracked]
  rfl

private theorem PlacementMetadata.ownerView {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    (root : PlaceId) (ty : language.operands.Ty) (status) (tracked : scope q.frame root) :
    m.ownerView q root ty status = s.ownerView (atPoint q block pc) root ty status := by
  unfold Memory.ownerView
  rw [h.mutable _ _ tracked]
  rfl

theorem PlacementMetadata.readValue {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : MemoryRegisters language profile) (block pc)
    {ty : language.operands.Ty} (read : MemoryRead _ lang.literal ty)
    (tracked : match read with | .literal _ => True | .copy p | .move p => scope q.frame p.logical.root) :
    (m.readValue q read).map (fun (v, next) => (v, atPoint next block pc)) =
      s.readValue (atPoint q block pc) read := by
  cases read with
  | literal lit =>
    rw [Memory.readLiteral_eq, Memory.readLiteral_eq, Option.map_map]
    rfl
  | copy place =>
    simp only [Memory.readValue]
    rw [h.ownerView q block pc _ _ _ tracked, h.loadValue q block pc place _ tracked]
    split
    · rfl
    · cases s.loadValue (atPoint q block pc) place <;> rfl
  | move place =>
    simp only [Memory.readValue]
    rw [h.ownerView q block pc _ _ _ tracked, h.loadValue q block pc place _ tracked]
    cases Own.move (s.ownerView (atPoint q block pc) place.logical.root ty .owned).1
        (s.ownerView (atPoint q block pc) place.logical.root ty .owned).2 <;>
      cases s.loadValue (atPoint q block pc) place <;> first | rfl | split <;> rfl

private theorem PlacementMetadata.authorizeWrite {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (ceiling) (tracked : scope q.frame dst.logical.root) :
    m.authorizeWrite q dst ceiling = s.authorizeWrite (atPoint q block pc) dst ceiling := by
  unfold Memory.authorizeWrite Memory.writeOwnerView
  rw [h.discardRemainder q block pc dst _ _ tracked, h.discardRemainder q block pc dst _ _ tracked, h.ownerView q block pc _ _ _ tracked]
  rfl

private theorem PlacementMetadata.writeValue {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (q : (MemoryRegisters language profile)) (block pc)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (value : language.operands.Val) (ceiling)
    (tracked : scope q.frame dst.logical.root) :
    (m.writeValue q dst value ceiling).map (fun n => atPoint n block pc) =
      s.writeValue (atPoint q block pc) dst value ceiling := by
  unfold Memory.writeValue
  dsimp only
  rw [h.mayInitialize q block pc dst ceiling tracked]
  have live : (atPoint q block pc).live = q.live := rfl
  rw [live]
  by_cases allowed : (!q.live.contains dst.logical.root ||
      !s.mayInitialize (atPoint q block pc) dst ceiling) = true
  · simp only [allowed, ite_true, Option.map_none]
  · simp only [allowed]
    rw [h.authorizeWrite q block pc dst ceiling tracked]
    cases auth : s.authorizeWrite (atPoint q block pc) dst ceiling with
    | none => rfl
    | some owners =>
      let wrote := Memory.markWritten q dst owners
      have moved : Memory.markWritten (atPoint q block pc) dst owners = atPoint wrote block pc := rfl
      simp only [bind, Option.bind, moved]
      have fr : (atPoint wrote block pc).frame = (Memory.markWritten q dst owners).frame := rfl
      have vv : (atPoint wrote block pc).virtualValues = (Memory.markWritten q dst owners).virtualValues := rfl
      have zv : (atPoint wrote block pc).zeroValues = (Memory.markWritten q dst owners).zeroValues := rfl
      have heap : (atPoint wrote block pc).bytes = (Memory.markWritten q dst owners).bytes := rfl
      cases storage : dst.storage
      · simp only [vv, Bool.false_eq_true, ite_false]
        cases Memory.replaceLocal (language := language) (Memory.markWritten q dst owners).virtualValues dst.logical value <;> rfl
      · simp only [fr, h.zeroRoot, zv, heap, Bool.false_eq_true, ite_false]
        by_cases zero : s.zeroRoot (Memory.markWritten q dst owners).frame dst.logical.root = true
        · simp only [zero, ite_true]
          cases Memory.replaceLocal (language := language) (Memory.markWritten q dst owners).zeroValues dst.logical value <;> rfl
        · simp only [zero]
          rw [h.rangeAt (Memory.markWritten q dst owners) block pc]
          change Option.map _ (Option.bind (s.rangeAt (atPoint wrote block pc) dst.logical) _) = _
          cases s.rangeAt (atPoint wrote block pc) dst.logical with
          | none => rfl
          | some range =>
            cases Memory.byteRuns (language := language) profile.memoryTarget ty value with
            | none => rfl
            | some runs =>
              dsimp only [Option.bind]
              cases Memory.storeRuns profile.memoryTarget ceiling range runs (Memory.markWritten q dst owners).bytes <;> rfl


theorem writesPoint {m : Memory lang profile} {q n : (MemoryRegisters language profile)} {ty : language.operands.Ty}
    {dst : MemoryPlace _ ty} {value ceiling} (tick : m.Writes q dst value n ceiling) :
    n.block = q.block ∧ n.instruction = q.instruction ∧ n.frame = q.frame ∧ n.callers = q.callers ∧
      n.effects = q.effects ∧ n.resourceExhausted = q.resourceExhausted := by
  have write := tick.2.2.1
  unfold Memory.writeValue at write
  dsimp only at write
  split at write
  · cases write
  cases auth : m.authorizeWrite q dst ceiling with
  | none => rw [auth] at write; cases write
  | some own =>
    rw [auth] at write
    simp only [bind, Option.bind] at write
    split at write
    · cases z : Memory.replaceLocal (language := language) (Memory.markWritten q dst own).virtualValues dst.logical value <;> rw [z] at write
      · cases write
      · cases Option.some.inj write
        exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩
    · split at write
      · cases z : Memory.replaceLocal (language := language) (Memory.markWritten q dst own).zeroValues dst.logical value <;> rw [z] at write
        · cases write
        · cases Option.some.inj write
          exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩
      · cases range : m.rangeAt (Memory.markWritten q dst own) dst.logical <;> rw [range] at write
        · cases write
        · rename_i physical
          dsimp only at write
          cases valueRuns : Memory.byteRuns (language := language) profile.memoryTarget ty value <;> rw [valueRuns] at write
          · cases write
          · rename_i runs
            dsimp only at write
            cases store : Memory.storeRuns profile.memoryTarget ceiling physical runs (Memory.markWritten q dst own).bytes <;> rw [store] at write
            · cases write
            · cases Option.some.inj write
              exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩

theorem PlacementMetadata.writes {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    {q n : (MemoryRegisters language profile)} {ty : language.operands.Ty} {dst : MemoryPlace _ ty} {value} {ceiling}
    (tick : m.Writes q dst value n ceiling) (block pc)
    (tracked : scope q.frame dst.logical.root) :
    s.Writes (atPoint q block pc) dst value (atPoint n block pc) ceiling := by
  have sameFrame : n.frame = q.frame := (writesPoint tick).2.2.1
  obtain ⟨⟨valid, copy⟩, layout, write, load, backing⟩ := tick
  refine ⟨⟨(h.validPlace q block pc dst tracked).symm ▸ valid, copy⟩, ?_, ?_, ?_, ?_⟩
  · intro materialized
    obtain ⟨l, found, size⟩ := layout materialized
    exact ⟨l, (h.layoutAt _ _).symm ▸ found, size⟩
  · rw [← h.writeValue q block pc dst value ceiling tracked, write]
    rfl
  · rw [← h.loadValue n block pc dst ceiling (sameFrame.symm ▸ tracked)]
    exact load
  · intro materialized
    rcases backing materialized with zero | ⟨range, runs, loc, bytes, nonempty, extent⟩
    · exact .inl ((h.zeroRoot _ _).symm ▸ zero)
    · exact .inr ⟨range, runs, (h.rangeAt n block pc dst.logical).symm ▸ loc, bytes, nonempty, extent⟩

/-- The inputs to a materialized operation at one root. Virtual slots may
have different values, initialization, and lifetimes in the two executions. -/
structure MaterializedState (p q : MemoryRegisters language profile) (root : PlaceId) : Prop where
  frame : p.frame = q.frame
  live : p.live.contains root = q.live.contains root
  initialized : p.initialized.contains root = q.initialized.contains root
  moved : p.movedFields = q.movedFields
  materialized : p.materialized = q.materialized
  zeroValues : p.zeroValues = q.zeroValues
  bytes : p.bytes = q.bytes
  addressIds : p.addressIds = q.addressIds
  nextAddressId : p.nextAddressId = q.nextAddressId
  ownership : p.ownership = q.ownership

theorem MaterializedState.symm {p q : MemoryRegisters language profile} {root}
    (h : MaterializedState p q root) : MaterializedState q p root :=
  ⟨h.frame.symm, h.live.symm, h.initialized.symm, h.moved.symm, h.materialized.symm,
    h.zeroValues.symm, h.bytes.symm, h.addressIds.symm, h.nextAddressId.symm, h.ownership.symm⟩

variable {m s : Memory lang profile} {p q : MemoryRegisters language profile}
  {ty : language.operands.Ty} {place : Place _ ty}

private theorem MaterializedState.validPlace (h : MaterializedState p q place.root)
    (metadata : PlacementMetadata m s scope) (tracked : scope p.frame place.root) :
    m.validPlace p ⟨place, .materialized⟩ = s.validPlace q ⟨place, .materialized⟩ := by
  unfold Memory.validPlace
  rw [metadata.classes _ _ tracked, metadata.types _ _ tracked, h.frame]

private theorem MaterializedState.initializedAt (h : MaterializedState p q place.root) :
    Memory.initializedAt p place.root place.path = Memory.initializedAt q place.root place.path := by
  unfold Memory.initializedAt
  rw [h.initialized, h.moved]

private theorem MaterializedState.rangeAt (h : MaterializedState p q place.root)
    (metadata : PlacementMetadata m s scope) : m.rangeAt p place = s.rangeAt q place := by
  unfold Memory.rangeAt
  rw [h.materialized, h.frame, metadata.layoutAt]

private theorem MaterializedState.zeroRoot (h : MaterializedState p q place.root)
    (metadata : PlacementMetadata m s scope) : m.zeroRoot p.frame place.root = s.zeroRoot q.frame place.root := by
  rw [h.frame, metadata.zeroRoot]

private theorem MaterializedState.loadBacking (h : MaterializedState p q place.root)
    (metadata : PlacementMetadata m s scope) (tracked : scope p.frame place.root) (ceiling : Nat) :
    m.loadBacking p ⟨place, .materialized⟩ ceiling = s.loadBacking q ⟨place, .materialized⟩ ceiling := by
  unfold Memory.loadBacking
  rw [h.validPlace metadata tracked]
  change (if _ then none else _) = _
  simp only [h.live, h.zeroRoot metadata, h.zeroValues, Memory.loadMaterialized, h.rangeAt metadata, h.bytes]

theorem MaterializedState.loadValue (h : MaterializedState p q place.root)
    (metadata : PlacementMetadata m s scope) (tracked : scope p.frame place.root) (ceiling : Nat) :
    m.loadValue p ⟨place, .materialized⟩ ceiling = s.loadValue q ⟨place, .materialized⟩ ceiling := by
  unfold Memory.loadValue
  rw [h.initializedAt, h.loadBacking metadata tracked]

theorem MaterializedState.ownerView {root : PlaceId} (h : MaterializedState p q root)
    (metadata : PlacementMetadata m s scope) (tracked : scope p.frame root)
    (ty : language.operands.Ty) (status : Own.Status) :
    m.ownerView p root ty status = s.ownerView q root ty status := by
  unfold Memory.ownerView
  rw [metadata.mutable _ _ tracked, h.frame, h.addressIds, h.nextAddressId, h.ownership]

/-- Synchronized reads of a materialized place preserve shared backing at
all observed materialized roots, including the consumed root. -/
theorem MaterializedState.afterSharedRead {source target : Memory lang profile}
    {p q ps qs : MemoryRegisters language profile} {ty : language.operands.Ty} {place : Place _ ty}
    {root : PlaceId} {value scope} {mode : ReadMode}
    (readRoot : MaterializedState p q place.root) (other : MaterializedState p q root)
    (metadata : PlacementMetadata source target scope) (tracked : scope p.frame place.root)
    (uniqueSource : p.initialized.Nodup) (uniqueTarget : q.initialized.Nodup)
    (left : source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, ps))
    (right : target.readValue q (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, qs)) :
    MaterializedState ps qs root ∧ ps.initialized.Nodup ∧ qs.initialized.Nodup := by
  cases mode with
  | copy =>
    obtain rfl := ((Memory.copyRead_iff ..).mp left).2.2.2
    obtain rfl := ((Memory.copyRead_iff ..).mp right).2.2.2
    exact ⟨other, uniqueSource, uniqueTarget⟩
  | move =>
    simp only [ReadMode.toMemoryRead, Memory.readValue] at left right
    rw [readRoot.ownerView metadata tracked, readRoot.loadValue metadata tracked] at left
    obtain ⟨owners, moved, lrest⟩ := Option.bind_eq_some_iff.mp left
    obtain ⟨found, loaded, lend⟩ := Option.bind_eq_some_iff.mp lrest
    rw [moved] at right
    dsimp only [bind, Option.bind] at right
    rw [loaded] at right
    dsimp only [bind, Option.bind] at right
    split at lend <;> rename_i path
    · rw [ite_eq_left path] at right
      cases (Prod.mk.inj (Option.some.inj lend)).2
      cases (Prod.mk.inj (Option.some.inj right)).2
      exact ⟨{other with moved := congrArg ((place.root, place.path) :: ·) other.moved},
        uniqueSource, uniqueTarget⟩
    · rw [ite_eq_right path] at right
      cases (Prod.mk.inj (Option.some.inj lend)).2
      cases (Prod.mk.inj (Option.some.inj right)).2
      refine ⟨⟨other.frame, other.live, ?_, other.moved, other.materialized, ?_, other.bytes,
        other.addressIds, other.nextAddressId, ?_⟩, uniqueSource.erase _, uniqueTarget.erase _⟩
      · change (p.initialized.erase place.root).contains root = (q.initialized.erase place.root).contains root
        by_cases eq : root = place.root
        · subst root
          simp [List.contains_eq_mem, uniqueSource.not_mem_erase, uniqueTarget.not_mem_erase]
        · simpa only [List.contains_eq_mem, List.mem_erase_of_ne eq] using other.initialized
      · change AList.erase p.zeroValues place.root = AList.erase q.zeroValues place.root
        rw [other.zeroValues]
      · change (match AList.lookup p.addressIds place.root with | none => p.ownership | some id => _) =
          (match AList.lookup q.addressIds place.root with | none => q.ownership | some id => _)
        rw [other.addressIds, other.ownership]

private theorem MaterializedState.discardRemainder (h : MaterializedState p q place.root)
    (metadata : PlacementMetadata m s scope) (tracked : scope p.frame place.root) (copy : Bool) (ceiling : Nat) :
    m.discardRemainder p ⟨place, .materialized⟩ copy ceiling =
      s.discardRemainder q ⟨place, .materialized⟩ copy ceiling := by
  unfold Memory.discardRemainder
  rw [h.loadBacking metadata tracked, metadata.declarations]
  have moved : (p.movedFields.filterMap fun (owner, path) =>
      if owner == place.root && place.path.isPrefixOf path then some (path.drop place.path.length) else none) =
      q.movedFields.filterMap (fun (owner, path) =>
        if owner == place.root && place.path.isPrefixOf path then some (path.drop place.path.length) else none) :=
    congrArg (List.filterMap _) h.moved
  dsimp only
  congr 1
  · congr 1
    exact congrArg List.isEmpty moved
  · congr 1
    funext value
    congr 1
    · exact congrArg (List.foldl (fun depth (path : List FieldId) => max depth path.length) 0) moved

private theorem MaterializedState.mayInitialize (h : MaterializedState p q place.root)
    (metadata : PlacementMetadata m s scope) (tracked : scope p.frame place.root) (ceiling : Nat) :
    m.mayInitialize p ⟨place, .materialized⟩ ceiling = s.mayInitialize q ⟨place, .materialized⟩ ceiling := by
  unfold Memory.mayInitialize
  dsimp only
  rw [h.initialized, h.initializedAt, h.moved, h.discardRemainder metadata tracked]

private theorem MaterializedState.authorizeWrite (h : MaterializedState p q place.root)
    (metadata : PlacementMetadata m s scope) (tracked : scope p.frame place.root) (ceiling : Nat) :
    m.authorizeWrite p ⟨place, .materialized⟩ ceiling = s.authorizeWrite q ⟨place, .materialized⟩ ceiling := by
  unfold Memory.authorizeWrite Memory.writeOwnerView
  dsimp only
  rw [h.initialized, h.moved, h.discardRemainder metadata tracked, h.discardRemainder metadata tracked,
    h.ownerView metadata tracked]

private theorem MaterializedState.markWritten (h : MaterializedState p q place.root) (owners : Own.State) :
    MaterializedState (Memory.markWritten p ⟨place, .materialized⟩ owners)
      (Memory.markWritten q ⟨place, .materialized⟩ owners) place.root := by
  refine ⟨h.frame, h.live, ?_, ?_, h.materialized, h.zeroValues, h.bytes, h.addressIds, h.nextAddressId, ?_⟩
  · change (if p.initialized.contains place.root then p.initialized else place.root :: p.initialized).contains _ =
      (if q.initialized.contains place.root then q.initialized else place.root :: q.initialized).contains _
    rw [← h.initialized]
    split
    · exact h.initialized
    · simp
  · change List.filter _ p.movedFields = List.filter _ q.movedFields
    rw [h.moved]
  · unfold Memory.markWritten
    dsimp only
    split
    · change (match AList.lookup p.addressIds place.root with | none => p.ownership | some id => _) =
        (match AList.lookup q.addressIds place.root with | none => q.ownership | some id => _)
      rw [h.addressIds, h.ownership]
    · exact h.ownership

theorem MaterializedState.writes (h : MaterializedState p q place.root)
    (metadata : PlacementMetadata m s scope) (tracked : scope p.frame place.root)
    {value ceiling n} (tick : m.Writes p ⟨place, .materialized⟩ value n ceiling) :
    ∃ next, s.Writes q ⟨place, .materialized⟩ value next ceiling ∧
      MaterializedState n next place.root := by
  have ⟨⟨valid, copy⟩, layout, write, stores⟩ := tick
  have nextFrame : n.frame = p.frame := (writesPoint tick).2.2.1
  have running : ∃ next, s.writeValue q ⟨place, .materialized⟩ value ceiling = some next ∧
      MaterializedState n next place.root := by
    unfold Memory.writeValue at write ⊢
    dsimp only at write ⊢
    rw [← h.live, ← h.mayInitialize metadata tracked, ← h.authorizeWrite metadata tracked]
    split at write
    · cases write
    · rename_i allowed
      rw [ite_eq_right allowed]
      cases auth : m.authorizeWrite p ⟨place, .materialized⟩ ceiling with
      | none => simp [auth, Option.bind] at write
      | some owners =>
        simp only [auth, bind, Option.bind] at write ⊢
        have marked := h.markWritten (place := place) owners
        rw [← marked.zeroRoot metadata]
        split at write
        · rename_i zero
          rw [ite_eq_left zero, ← marked.zeroValues]
          cases replaced : Memory.replaceLocal (language := language)
              (Memory.markWritten p ⟨place, .materialized⟩ owners).zeroValues place value with
          | none => rw [replaced] at write; cases write
          | some values =>
            rw [replaced] at write
            cases Option.some.inj write
            exact ⟨_, rfl, { marked with zeroValues := rfl }⟩
        · rename_i zero
          rw [ite_eq_right zero, ← marked.rangeAt metadata, ← marked.bytes]
          cases range : m.rangeAt (Memory.markWritten p ⟨place, .materialized⟩ owners) place with
          | none => rw [range] at write; cases write
          | some span =>
            rw [range] at write
            dsimp only [Option.bind] at write ⊢
            cases encode : Memory.byteRuns (language := language) profile.memoryTarget ty value with
            | none => rw [encode] at write; cases write
            | some runs =>
              rw [encode] at write
              dsimp only [Option.bind] at write ⊢
              cases store : Memory.storeRuns profile.memoryTarget ceiling span runs
                  (Memory.markWritten p ⟨place, .materialized⟩ owners).bytes with
              | none => rw [store] at write; cases write
              | some bytes =>
                rw [store] at write
                cases Option.some.inj write
                exact ⟨_, rfl, { marked with bytes := rfl }⟩
  obtain ⟨next, written, after⟩ := running
  refine ⟨next, ⟨⟨(h.validPlace metadata tracked).symm ▸ valid,
    fun init => copy (h.initializedAt.trans init)⟩, ?_, written, ?_⟩, after⟩
  · intro materialized
    obtain ⟨l, found, extent⟩ := layout materialized
    exact ⟨l, by rw [← h.frame, ← metadata.layoutAt]; exact found,
      by rw [← h.materialized]; exact extent⟩
  · obtain ⟨loaded, backing⟩ := stores
    refine ⟨(after.loadValue metadata (nextFrame.symm ▸ tracked) ceiling).symm ▸ loaded, ?_⟩
    intro materialized
    rcases backing materialized with zero | ⟨range, runs, found, encode, nonempty, stored⟩
    · exact .inl ((after.zeroRoot metadata).symm ▸ zero)
    · exact .inr ⟨range, runs, (after.rangeAt metadata).symm ▸ found, encode, nonempty,
        fun offset bytes member => after.bytes ▸ stored offset bytes member⟩

theorem PlacementMetadata.begins {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    {q n : (MemoryRegisters language profile)} {root ceiling} (tick : m.Begins q root n ceiling) (block pc)
    (tracked : scope q.frame root) :
    s.Begins (atPoint q block pc) root (atPoint n block pc) ceiling := by
  obtain ⟨fresh, ⟨cls, rfl⟩ | ⟨cls, layout, found, zero | alloc⟩⟩ := tick
  · exact ⟨fresh, .inl ⟨(h.classes _ _ tracked).symm ▸ cls, rfl⟩⟩
  · obtain ⟨size, rfl⟩ := zero
    exact ⟨fresh, .inr ⟨(h.classes _ _ tracked).symm ▸ cls, layout, (h.layoutAt _ _).symm ▸ found, .inl ⟨size, rfl⟩⟩⟩
  · obtain ⟨size, space, base, id, bytes, placed, rfl⟩ := alloc
    exact ⟨fresh, .inr ⟨(h.classes _ _ tracked).symm ▸ cls, layout, (h.layoutAt _ _).symm ▸ found,
      .inr ⟨size, space, base, id, bytes, placed, rfl⟩⟩⟩

theorem PlacementMetadata.symm {m s : Memory lang profile} (h : PlacementMetadata m s scope) :
    PlacementMetadata s m scope :=
  ⟨fun fn root tracked => (h.types fn root tracked).symm,
    fun fn root tracked => (h.classes fn root tracked).symm, h.layouts.symm,
    fun fn root tracked => (h.mutable fn root tracked).symm, h.declarations.symm⟩

theorem beginsPoint {m : Memory lang profile} {q n : (MemoryRegisters language profile)} {root ceiling}
    (tick : m.Begins q root n ceiling) :
    n.block = q.block ∧ n.instruction = q.instruction ∧ n.frame = q.frame ∧ n.callers = q.callers ∧
      n.effects = q.effects ∧ n.resourceExhausted = q.resourceExhausted := by
  rcases tick.2 with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩

private theorem PlacementMetadata.freshLayoutsFrom {m s : Memory lang profile}
    (h : PlacementMetadata m s scope) (fn : FnId) (live roots : List PlaceId)
    (tracked : ∀ root ∈ roots, scope fn root) :
    m.freshLayoutsFrom fn live roots = s.freshLayoutsFrom fn live roots := by
  induction roots generalizing live with
  | nil => rfl
  | cons root rest ih =>
    have tail := fun live => ih live (fun root member => tracked root (.tail _ member))
    simp only [Memory.freshLayoutsFrom, h.classes _ _ (tracked root (.head _)), h.layoutAt, tail]

theorem PlacementMetadata.fits {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    (q : (MemoryRegisters language profile)) (block pc) (params : List (Sigma (MemoryPlace language.operands.Ty)))
    (tracked : ∀ p ∈ params, scope q.frame p.2.logical.root) :
    m.ParamSpaceFits params q ↔ s.ParamSpaceFits params (atPoint q block pc) := by
  unfold Memory.ParamSpaceFits Memory.freshLayouts
  rw [h.freshLayoutsFrom _ _ _ (fun root member => by
    obtain ⟨param, inParams, eq⟩ := List.mem_map.mp member
    exact eq ▸ tracked param inParams)]
  rfl

theorem PlacementMetadata.writeParams {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    {params values} {q n : (MemoryRegisters language profile)} {mode ceiling} (tick : m.WriteParams params values q n mode ceiling)
    (block pc) (tracked : ∀ p ∈ params, scope q.frame p.2.logical.root) :
    s.WriteParams params values (atPoint q block pc) (atPoint n block pc) mode ceiling := by
  induction tick with
  | nil => exact .nil _
  | @cons ty p params value values start opened saved n mode ceiling beginTick writeTick _ ih =>
    have trackHead := tracked ⟨ty, p⟩ (.head _)
    have frameOpen : opened.frame = start.frame := by
      split at beginTick
      · cases beginTick
        rfl
      · exact (beginsPoint beginTick).2.2.1
    have frameSaved := (writesPoint writeTick).2.2.1.trans frameOpen
    refine .cons ?_ (h.writes writeTick block pc (frameOpen.symm ▸ trackHead))
      (ih fun param member => frameSaved.symm ▸ tracked param (.tail _ member))
    change (if start.live.contains p.logical.root then atPoint opened block pc = atPoint start block pc
      else s.Begins (atPoint start block pc) p.logical.root (atPoint opened block pc) ceiling)
    by_cases live : start.live.contains p.logical.root = true
    · simp only [live, ite_true] at beginTick ⊢
      exact congrArg (fun q => atPoint q block pc) beginTick
    · simp only [live] at beginTick ⊢
      exact h.begins beginTick block pc trackHead
  | exhausted absent =>
    exact .exhausted (fun fit => absent ((h.fits _ block pc _ tracked).mpr fit))

private theorem PlacementMetadata.resident {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    (q : (MemoryRegisters language profile)) (block pc) (root : PlaceId) (range : Hybrid.Range) :
    m.resident q root range = s.resident (atPoint q block pc) root range := by
  unfold Memory.resident
  rw [h.layoutAt]
  rfl

theorem PlacementMetadata.checkpoint {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    (q : (MemoryRegisters language profile)) (block pc ceiling) :
    m.TransferCheckpoint q ceiling ↔ s.TransferCheckpoint (atPoint q block pc) ceiling := by
  unfold Memory.TransferCheckpoint
  simp only [h.resident q block pc]
  rfl

theorem PlacementMetadata.sharedCheckpoint {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    {p q : MemoryRegisters language profile} {ceiling}
    (frame : p.frame = q.frame) (ranges : p.materialized = q.materialized) (bytes : p.bytes = q.bytes) :
    m.TransferCheckpoint p ceiling ↔ s.TransferCheckpoint q ceiling := by
  unfold Memory.TransferCheckpoint Memory.resident Memory.layoutAt
  rw [frame, ranges, bytes, h.layouts]

private theorem PlacementMetadata.ceiling {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    (q : (MemoryRegisters language profile)) (block pc) (roots : List PlaceId)
    (tracked : ∀ root ∈ roots, scope q.frame root) :
    m.transferCeiling q roots = s.transferCeiling (atPoint q block pc) roots := by
  unfold Memory.transferCeiling Memory.freshLayouts
  rw [h.freshLayoutsFrom _ _ _ tracked]
  rfl

theorem PlacementMetadata.paramOutcome {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    {params values} {q n : (MemoryRegisters language profile)} {mode} (tick : m.ParamOutcome params values q n mode)
    (block pc) (tracked : ∀ p ∈ params, scope q.frame p.2.logical.root) :
    s.ParamOutcome params values (atPoint q block pc) (atPoint n block pc) mode := by
  cases mode
  · exact h.writeParams tick block pc tracked
  · obtain ⟨failed, ⟨fits, next, path⟩, unavailable⟩ := tick
    refine ⟨h.writeParams failed block pc tracked, ⟨?_, atPoint next block pc, ?_⟩,
      fun existsSpace => unavailable ((h.fits _ block pc _ tracked).mpr existsSpace)⟩
    · rw [← h.ceiling _ _ _ _ (fun root member => by
        obtain ⟨param, inParams, eq⟩ := List.mem_map.mp member
        exact eq ▸ tracked param inParams)]
      exact (h.checkpoint q block pc _).mp fits
    · rw [← h.ceiling _ _ _ _ (fun root member => by
        obtain ⟨param, inParams, eq⟩ := List.mem_map.mp member
        exact eq ▸ tracked param inParams)]
      exact h.writeParams path block pc tracked

theorem writeParamsPoint {m : Memory lang profile} {q n : (MemoryRegisters language profile)} {params values mode ceiling}
    (step : m.WriteParams params values q n mode ceiling) :
    n.block = q.block ∧ n.instruction = q.instruction ∧ n.frame = q.frame ∧ n.callers = q.callers ∧
      n.effects = q.effects ∧ n.resourceExhausted = q.resourceExhausted := by
  induction step with
  | nil | exhausted => exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩
  | @cons ty dst params value values before opened saved last mode ceiling start tick rest ih =>
    have startPoint : opened.block = before.block ∧ opened.instruction = before.instruction ∧
        opened.frame = before.frame ∧ opened.callers = before.callers ∧
        opened.effects = before.effects ∧ opened.resourceExhausted = before.resourceExhausted := by
      split at start
      · subst_vars
        exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩
      · exact beginsPoint start
    obtain ⟨b, i, f, c, e, flag⟩ := startPoint
    obtain ⟨b', i', f', c', e', flag'⟩ := writesPoint tick
    exact ⟨ih.1.trans (b'.trans b), ih.2.1.trans (i'.trans i),
      ih.2.2.1.trans (f'.trans f), ih.2.2.2.1.trans (c'.trans c),
      ih.2.2.2.2.1.trans (e'.trans e), ih.2.2.2.2.2.trans (flag'.trans flag)⟩

theorem paramOutcomePoint {m : Memory lang profile} {q n : (MemoryRegisters language profile)} {params values mode}
    (tick : m.ParamOutcome params values q n mode) :
    n.block = q.block ∧ n.instruction = q.instruction ∧ n.frame = q.frame ∧ n.callers = q.callers ∧
      n.effects = q.effects ∧ n.resourceExhausted = q.resourceExhausted := by
  cases mode
  · exact writeParamsPoint tick
  · exact writeParamsPoint tick.1

theorem atPoint_twice (q : (MemoryRegisters language profile)) (b b' : BlockId) (i i' : Nat) :
    atPoint (atPoint q b i) b' i' = atPoint q b' i' := rfl

theorem atPoint_self (q : (MemoryRegisters language profile)) : atPoint q q.block q.instruction = q := by
  rcases q with ⟨⟨_, _, _, _, _, _, _, _, _, _⟩, _, _, _, _, _, _⟩
  rfl

theorem PlacementMetadata.begins_same {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    {q n : (MemoryRegisters language profile)} {root ceiling} (step : m.Begins q root n ceiling)
    (tracked : scope q.frame root) :
    s.Begins q root n ceiling := by
  have ⟨blk, pc, _⟩ := beginsPoint step
  have tick := h.begins step q.block q.instruction tracked
  have same : atPoint n q.block q.instruction = n := by rw [← blk, ← pc, atPoint_self]
  simpa only [atPoint_self, same] using tick

theorem PlacementMetadata.beginExhausted_same {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    {q : (MemoryRegisters language profile)} {root} (tick : m.BeginExhausted q root)
    (tracked : scope q.frame root) : s.BeginExhausted q root := by
  refine ⟨?_, fun ⟨next, normal⟩ => tick.unavailable ⟨next, h.symm.begins_same normal tracked⟩⟩
  obtain ⟨next, widened⟩ := tick.valid
  have bound : m.transferCeiling q [root] = s.transferCeiling q [root] := by
    simpa only [atPoint_self] using h.ceiling q q.block q.instruction [root] (by
      intro key member
      cases List.mem_singleton.mp member
      exact tracked)
  exact ⟨next, bound ▸ h.begins_same widened tracked⟩

theorem PlacementMetadata.canEnd {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    (q : (MemoryRegisters language profile)) (block pc) (root : PlaceId) (tracked : scope q.frame root) :
    m.canEnd q root = s.canEnd (atPoint q block pc) root := by
  have load (ty : language.operands.Ty) (storage : StorageClass) :=
    h.loadBacking q block pc (⟨⟨root, []⟩, storage⟩ : MemoryPlace _ ty) profile.memoryTarget.addressCeiling tracked
  unfold Memory.canEnd Memory.endOwnerView
  simp only [h.types _ _ tracked, h.classes _ _ tracked, load,
    h.ownerView q block pc _ _ _ tracked, h.declarations]
  rfl

theorem PlacementMetadata.canEnd_same {m s : Memory lang profile} (h : PlacementMetadata m s scope)
    (q : (MemoryRegisters language profile)) (root : PlaceId) (tracked : scope q.frame root) : m.canEnd q root = s.canEnd q root := by
  simpa only [atPoint_self] using h.canEnd q q.block q.instruction root tracked

theorem MaterializedState.begins {source target : Memory lang profile}
    {p q pNext : MemoryRegisters language profile} {root ceiling scope}
    (backing : MaterializedState p q root)
    (metadata : PlacementMetadata source target scope)
    (tracked : scope p.frame root)
    (step : source.Begins p root pNext ceiling) :
    ∃ qNext, target.Begins q root qNext ceiling ∧ MaterializedState pNext qNext root := by
  have fresh : root ∉ q.live := by
    intro live
    exact step.1 (List.contains_iff_mem.mp (backing.live.trans (List.contains_iff_mem.mpr live)))
  have classEq := (metadata.classes _ _ tracked).trans (congrArg (fun fn => target.classAt fn root) backing.frame)
  obtain ⟨_, ⟨storageClass, rfl⟩ | ⟨storageClass, layout, found, zero | positive⟩⟩ := step
  · exact ⟨_, ⟨fresh, .inl ⟨classEq ▸ storageClass, rfl⟩⟩, {backing with live := by simp}⟩
  · obtain ⟨size, rfl⟩ := zero
    have targetLayout : target.layoutAt q.frame root = some layout := by
      rw [← backing.frame, ← metadata.layoutAt p.frame root]
      exact found
    exact ⟨_, ⟨fresh, .inr ⟨classEq ▸ storageClass, layout, targetLayout, .inl ⟨size, rfl⟩⟩⟩,
      {backing with live := by simp}⟩
  · obtain ⟨size, space, base, block, bytes, allocated, rfl⟩ := positive
    have targetLayout : target.layoutAt q.frame root = some layout := by
      rw [← backing.frame, ← metadata.layoutAt p.frame root]
      exact found
    exact ⟨_, ⟨fresh, .inr ⟨classEq ▸ storageClass, layout, targetLayout,
      .inr ⟨size, space, base, block, bytes, backing.bytes ▸ allocated, rfl⟩⟩⟩,
      {backing with live := by simp, materialized := by simp [backing.materialized], bytes := rfl}⟩

theorem MaterializedState.canEnd {source target : Memory lang profile}
    {p q : MemoryRegisters language profile} {root scope}
    (backing : MaterializedState p q root)
    (metadata : PlacementMetadata source target scope)
    (tracked : scope p.frame root)
    (classified : source.classAt p.frame root = some .materialized) :
    source.canEnd p root = target.canEnd q root := by
  have targetClass : target.classAt q.frame root = some .materialized := by
    rw [← backing.frame, ← metadata.classes _ _ tracked]
    exact classified
  unfold Memory.canEnd Memory.endOwnerView
  rw [classified, targetClass]
  have types : source.rootType p.frame root = target.rootType q.frame root := by
    rw [← backing.frame, metadata.types _ _ tracked]
  rw [types]
  congr 1
  apply congrArg (Option.map · (target.rootType q.frame root))
  funext ty
  have sameLoad := backing.loadBacking (place := (⟨root, []⟩ : Place _ ty))
    metadata tracked profile.memoryTarget.addressCeiling
  simp only [Option.any_some, backing.initialized, backing.moved, metadata.declarations,
    sameLoad, backing.ownerView metadata tracked]

theorem MaterializedState.ends {source target : Memory lang profile}
    {p q pNext : MemoryRegisters language profile} {root scope}
    (backing : MaterializedState p q root)
    (metadata : PlacementMetadata source target scope)
    (tracked : scope p.frame root)
    (classified : source.classAt p.frame root = some .materialized)
    (step : source.Ends p root pNext) :
    ∃ qNext, target.Ends q root qNext := by
  have live := List.contains_iff_mem.mp (backing.live.symm.trans (List.contains_iff_mem.mpr step.1.1))
  have canEnd := (backing.canEnd metadata tracked classified) ▸ step.1.2
  have targetClass : target.classAt q.frame root = some .materialized := by
    rw [← backing.frame, ← metadata.classes _ _ tracked]
    exact classified
  rcases step.2 with ⟨virtual, _⟩ | ⟨_, zero | allocated⟩
  · cases classified.symm.trans virtual
  · obtain ⟨layout, found, empty, _⟩ := zero
    have targetLayout : target.layoutAt q.frame root = some layout := by
      rw [← backing.frame, ← metadata.layoutAt p.frame root]
      exact found
    exact ⟨_, ⟨⟨live, canEnd⟩, .inr ⟨targetClass, .inl ⟨layout, targetLayout, empty, rfl⟩⟩⟩⟩
  · obtain ⟨range, block, bytes, found, provenance, freed, _⟩ := allocated
    exact ⟨_, ⟨⟨live, canEnd⟩, .inr ⟨targetClass,
      .inr ⟨range, block, bytes, backing.materialized ▸ found, provenance, backing.bytes ▸ freed, rfl⟩⟩⟩⟩

end Concrete.Memory.SSARenaming
