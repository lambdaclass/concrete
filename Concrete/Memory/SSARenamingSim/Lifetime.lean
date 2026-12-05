import Concrete.Memory.SSARenamingSim.Frames

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

section Backing

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private def endedState (p : MemoryRegisters language profile) (root : PlaceId)
    (bytes : Mem.Memory) : MemoryRegisters language profile :=
  {p with
    ownership := match AList.lookup p.addressIds root with
      | none => p.ownership
      | some id => Own.erasePlaces p.ownership [id]
    live := p.live.erase root
    initialized := p.initialized.erase root
    zeroValues := AList.erase p.zeroValues root
    virtualValues := AList.erase p.virtualValues root
    materialized := AList.erase p.materialized root
    addressIds := AList.erase p.addressIds root
    movedFields := p.movedFields.filter (fun (owner, _) => owner != root)
    bytes }

private theorem initializedLive_endedState {source target : Memory lang profile}
    {base rho p q root bytes} (point : InstructionPoint source target base rho p q) :
    ∀ other ∈ (endedState p root bytes).initialized, other ∈ (endedState p root bytes).live := by
  intro other member
  have different : other ≠ root := by
    intro eq
    subst other
    exact point.sourceUnique.not_mem_erase member
  exact (List.mem_erase_of_ne different).mpr
    (point.sourceInitializedLive other (List.mem_of_mem_erase member))

private theorem virtualLoad_otherEndedState {memory : Memory lang profile}
    {p : MemoryRegisters language profile} {root other : PlaceId} {bytes}
    {ty : language.operands.Ty}
    (different : other ≠ root) :
    memory.loadValue (ty := ty) (endedState p root bytes) ⟨⟨other, []⟩, .virtual⟩ =
      memory.loadValue (ty := ty) p ⟨⟨other, []⟩, .virtual⟩ := by
  have moved :
      ((p.movedFields.filter fun row => row.1 != root).any fun row =>
        row.1 == other && pathsOverlap [] row.2) =
      (p.movedFields.any fun row => row.1 == other && pathsOverlap [] row.2) := by
    rw [List.any_filter]
    congr 1
    funext row
    by_cases eq : row.1 = other
    · simp [eq, different]
    · simp [beq_false_of_ne eq]
  have initialized : (p.initialized.erase root).contains other = p.initialized.contains other := by
    simp only [List.contains_eq_mem, List.mem_erase_of_ne different]
  simp only [Memory.loadValue, Memory.initializedAt, Memory.loadBacking, endedState, moved, initialized]
  simp [Memory.validPlace, List.contains_eq_mem, List.mem_erase_of_ne different,
    AList.lookup_erase, different]

private theorem virtualLoad_materializedEndedState {memory : Memory lang profile}
    {p : MemoryRegisters language profile} {root other : PlaceId} {bytes}
    {ty : language.operands.Ty}
    (physical : memory.classAt p.frame root = some .materialized) :
    memory.loadValue (ty := ty) (endedState p root bytes) ⟨⟨other, []⟩, .virtual⟩ =
      memory.loadValue (ty := ty) p ⟨⟨other, []⟩, .virtual⟩ := by
  by_cases same : other = root
  · subst other
    simp [endedState, Memory.loadValue, Memory.loadBacking, Memory.validPlace, physical]
  · exact virtualLoad_otherEndedState same

private theorem endPoint {source target : Memory lang profile}
    {base rho p q root bytes bytes'}
    (point : InstructionPoint source target base rho p q)
    (targetClass : target.classAt q.frame root = some .materialized)
    (heaps : bytes = bytes') :
    InstructionPoint source target base (updateRho rho root none)
      (endedState p root bytes) (endedState q root bytes') := by
  have detach {s : MemoryRegisters language profile} {other : PlaceId} {heap}
      (old : VirtualRootDetached s other) : VirtualRootDetached (endedState s root heap) other :=
    ⟨by simp [endedState, AList.lookup_erase, old.zero],
      by simp [endedState, AList.lookup_erase, old.address],
      fun row member => old.fields row (List.mem_filter.mp member).1⟩
  refine ⟨⟨point.frame, point.metadata, ?_, fun other cls => detach (point.sourceDetached other cls),
    fun other cls => detach (point.targetDetached other cls), point.sourceUnique.erase _, point.targetUnique.erase _,
    ?_, ?_, heaps, point.sourceLiveUnique.erase _, point.targetLiveUnique.erase _, ?_, ?_, ?_, initializedLive_endedState point, ?_, ?_, ?_⟩, ?_⟩
  · intro other tracked
    have old := point.backing other tracked
    refine ⟨old.frame, ?_, ?_, ?_, ?_, ?_, heaps, ?_, old.nextAddressId, ?_⟩
    · by_cases eq : other = root
      · subst other
        simp [endedState, List.contains_eq_mem, point.sourceLiveUnique.not_mem_erase,
          point.targetLiveUnique.not_mem_erase]
      · simpa only [endedState, List.contains_eq_mem, List.mem_erase_of_ne eq] using old.live
    · by_cases eq : other = root
      · subst other
        simp [endedState, List.contains_eq_mem, point.sourceUnique.not_mem_erase,
          point.targetUnique.not_mem_erase]
      · simpa only [endedState, List.contains_eq_mem, List.mem_erase_of_ne eq] using old.initialized
    · simp [endedState, old.moved]
    · simp [endedState, old.materialized]
    · simp [endedState, old.zeroValues]
    · simp [endedState, old.addressIds]
    · simp [endedState, old.addressIds, old.ownership]
  · exact ⟨by simp [endedState, point.sourceUnaddressed.1, AList.erase], point.sourceUnaddressed.2⟩
  · simp [endedState, point.sharedRanges]
  · intro other cls
    simp [endedState, AList.lookup_erase, point.sourceVirtualUnallocated other cls]
  · exact ⟨by simp [endedState, point.targetUnaddressed.1, AList.erase], point.targetUnaddressed.2⟩
  · simpa only [endedState, point.targetUnaddressed.1, AList.lookup] using point.targetOwnershipBounded
  · refine ⟨?_, point.sharedIdentity.2⟩
    simpa only [endedState, point.sourceUnaddressed.1, point.targetUnaddressed.1, AList.lookup] using point.sharedIdentity.1
  · exact List.erase_filter.symm.trans ((congrArg (List.erase · root) point.sharedLiveOrder).trans List.erase_filter)
  · exact fun other member => point.targetLiveDeclared other (List.mem_of_mem_erase member)
  · intro other ty operand binding
    have distinct : other ≠ root := by
      intro eq
      simp [updateRho, eq] at binding
    have original : rho other = some ⟨ty, operand⟩ := by simpa [updateRho, distinct] using binding
    rw [virtualLoad_otherEndedState distinct, point.virtual _ _ _ original]
    cases operand with
    | literal => rfl
    | value reg => exact (virtualLoad_materializedEndedState targetClass).symm

theorem InstructionPoint.afterMaterializedEnd {source target : Memory lang profile}
    {base rho p q root ps}
    (point : InstructionPoint source target base rho p q)
    (tracked : ∃ ty, source.rootType p.frame root = some ty ∧
      source.classAt p.frame root = some .materialized)
    (ends : source.Ends p root ps) :
    ∃ qs, target.Ends q root qs ∧
      InstructionPoint source target base (updateRho rho root none) ps qs := by
  have old := point.backing root tracked
  have sourceClass := tracked.choose_spec.2
  have targetClass : target.classAt q.frame root = some .materialized := by
    rw [← point.frame, point.metadata.classes _ _ tracked]
    exact sourceClass
  have live := List.contains_iff_mem.mp (old.live.symm.trans (List.contains_iff_mem.mpr ends.1.1))
  have allowed := (old.canEnd point.metadata.symm tracked sourceClass) ▸ ends.1.2
  rcases ends.2 with ⟨virtual, _⟩ | ⟨_, zero | allocated⟩
  · cases sourceClass.symm.trans virtual
  · obtain ⟨layout, found, empty, rfl⟩ := zero
    have targetLayout : target.layoutAt q.frame root = some layout := by
      rw [← point.frame, point.metadata.layoutAt]
      exact found
    exact ⟨endedState q root q.bytes, ⟨⟨live, allowed⟩, .inr ⟨targetClass,
      .inl ⟨layout, targetLayout, empty, rfl⟩⟩⟩,
      endPoint point targetClass old.bytes⟩
  · obtain ⟨range, block, bytes, found, provenance, freed, rfl⟩ := allocated
    exact ⟨endedState q root bytes, ⟨⟨live, allowed⟩, .inr ⟨targetClass,
      .inr ⟨range, block, bytes, old.materialized ▸ found, provenance, old.bytes ▸ freed, rfl⟩⟩⟩,
      endPoint point targetClass rfl⟩

/-- A virtual lifetime end erases only source bindings. It has no physical
reservation or corresponding operation in the register view. -/
theorem InstructionPoint.afterVirtualEnd {source target : Memory lang profile}
    {base rho p q root ps}
    (point : InstructionPoint source target base rho p q)
    (classified : source.classAt p.frame root = some .virtual)
    (ends : source.Ends p root ps) :
    InstructionPoint source target base (updateRho rho root none) ps q := by
  rcases ends.2 with ⟨_, rfl⟩ | ⟨materialized, _⟩
  · change InstructionPoint source target base (updateRho rho root none) (endedState p root p.bytes) q
    have old := point.sourceDetached root classified
    have range := erase_of_lookup_none p.materialized root (point.sourceVirtualUnallocated root classified)
    have zeroTable := erase_of_lookup_none p.zeroValues root old.zero
    have moved : (p.movedFields.filter fun row => row.1 != root) = p.movedFields :=
      List.filter_eq_self.mpr fun row member => by simp [old.fields row member]
    have addresses : AList.erase p.addressIds root = p.addressIds := by
      rw [point.sourceUnaddressed.1]
      rfl
    refine ⟨⟨point.frame, point.metadata, ?_, ?_, point.targetDetached, point.sourceUnique.erase _,
      point.targetUnique, ?_, ?_, point.sharedBytes, point.sourceLiveUnique.erase _,
      point.targetLiveUnique, ?_, point.targetUnaddressed, point.targetOwnershipBounded, initializedLive_endedState point, ?_, ?_, ?_⟩, ?_⟩
    · intro other tracked
      have different : other ≠ root := by
        intro eq
        subst other
        cases tracked.choose_spec.2.symm.trans classified
      have before := point.backing other tracked
      refine ⟨point.frame, ?_, ?_, ?_, ?_, ?_, before.bytes, ?_, before.nextAddressId, ?_⟩
      · simpa only [endedState, List.contains_eq_mem, List.mem_erase_of_ne different] using before.live
      · simpa only [endedState, List.contains_eq_mem, List.mem_erase_of_ne different] using before.initialized
      · simpa only [endedState, moved] using before.moved
      · simpa only [endedState, range] using before.materialized
      · simpa only [endedState, zeroTable] using before.zeroValues
      · simpa only [endedState, addresses] using before.addressIds
      · simpa only [endedState, old.address] using before.ownership
    · intro other cls
      have earlier := point.sourceDetached other cls
      exact ⟨by simpa only [endedState, zeroTable] using earlier.zero,
        by simpa only [endedState, addresses] using earlier.address,
        fun row member => earlier.fields row (List.mem_filter.mp member).1⟩
    · exact ⟨by simpa only [endedState, addresses] using point.sourceUnaddressed.1,
        point.sourceUnaddressed.2⟩
    · simpa only [endedState, range] using point.sharedRanges
    · intro other cls
      simpa only [endedState, range] using point.sourceVirtualUnallocated other cls
    · exact ⟨by simpa only [endedState, old.address] using point.sharedIdentity.1, point.sharedIdentity.2⟩
    · change (p.live.erase root).filter (fun other => source.classAt p.frame other == some .materialized) =
        q.live.filter (fun other => target.classAt q.frame other == some .materialized)
      rw [← List.erase_filter, ← point.sharedLiveOrder, List.erase_eq_self_iff]
      intro member
      have physical := (List.mem_filter.mp member).2
      simp [classified] at physical
    · exact point.targetLiveDeclared
    · intro other ty operand binding
      have different : other ≠ root := by
        intro eq
        simp [updateRho, eq] at binding
      exact (virtualLoad_otherEndedState different).trans
        (point.virtual other ty operand (by simpa [updateRho, different] using binding))
  · cases classified.symm.trans materialized

/-- A virtual start adds a live, uninitialized source root. Since the
old initialized list was contained in the old live list, no value appears. -/
theorem InstructionPoint.afterVirtualBegin {source target : Memory lang profile}
    {base rho p q root ps ceiling}
    (point : InstructionPoint source target base rho p q)
    (classified : source.classAt p.frame root = some .virtual)
    (begins : source.Begins p root ps ceiling) :
    InstructionPoint source target base rho ps q := by
  rcases begins.2 with ⟨_, rfl⟩ | ⟨physical, _⟩
  · refine ⟨⟨point.frame, point.metadata, ?_, ?_, point.targetDetached,
      point.sourceUnique, point.targetUnique, point.sourceUnaddressed, point.sharedRanges,
      point.sharedBytes, List.nodup_cons.mpr ⟨begins.1, point.sourceLiveUnique⟩,
      point.targetLiveUnique, point.sourceVirtualUnallocated, point.targetUnaddressed,
      point.targetOwnershipBounded,
      (fun other member => List.mem_cons_of_mem _ (point.sourceInitializedLive other member)), point.sharedIdentity,
      by simpa [List.filter_cons, classified] using point.sharedLiveOrder, point.targetLiveDeclared⟩, ?_⟩
    · intro other tracked
      have different : other ≠ root := by
        intro eq
        subst other
        cases tracked.choose_spec.2.symm.trans classified
      have old := point.backing other tracked
      refine ⟨old.frame, ?_, old.initialized, old.moved, old.materialized, old.zeroValues,
        old.bytes, old.addressIds, old.nextAddressId, old.ownership⟩
      change (root :: p.live).contains other = q.live.contains other
      rw [List.contains_cons, beq_false_of_ne different, Bool.false_or]
      exact old.live
    · intro other cls
      obtain ⟨zero, address, fields⟩ := point.sourceDetached other cls
      exact ⟨zero, address, fields⟩
    · intro other ty operand binding
      refine Eq.trans ?_ (point.virtual other ty operand binding)
      by_cases same : other = root
      · subst other
        have absent : p.initialized.contains root = false :=
          Bool.eq_false_iff.mpr fun present =>
            begins.1 (point.sourceInitializedLive root (List.contains_iff_mem.mp present))
        have uninitialized : Memory.initializedAt p root [] = false := by
          unfold Memory.initializedAt
          rw [absent]
          rfl
        change (if Memory.initializedAt p root [] then _ else none) =
          (if Memory.initializedAt p root [] then _ else none)
        simp only [uninitialized, Bool.false_eq_true, ↓reduceIte]
      · simp [Memory.loadValue, Memory.initializedAt, Memory.loadBacking, Memory.validPlace,
          List.mem_cons, same] <;> rfl
  · cases classified.symm.trans physical

/-- An unaddressed lifetime uses a fresh implicit owner. It can be retired
when its value is Copy or the root is already uninitialized. -/
private theorem canEnd_unaddressed {target : Memory lang profile}
    {q : MemoryRegisters language profile} {root ty}
    (typed : target.rootType q.frame root = some ty) (plain : q.addressIds = [])
    (bounded : Own.OwnIdsBounded q.ownership)
    (available : q.initialized.contains root = true → language.operands.isCopy ty = true) :
    target.canEnd q root = true := by
  let id : Hybrid.Place := ⟨max q.nextAddressId q.ownership.nextPlace⟩
  have slotApart (slot : Own.Slot) (member : slot ∈ q.ownership.slots) : slot.place ≠ id := by
    intro eq
    have small := bounded.1 slot member
    rw [eq] at small
    exact (Nat.not_lt_of_ge (Nat.le_max_right _ _)) small
  have loanApart (loan) (member : loan ∈ q.ownership.loans) : loan.root ≠ id := by
    intro eq
    have small := bounded.2 loan member
    rw [eq] at small
    exact (Nat.not_lt_of_ge (Nat.le_max_right _ _)) small
  have fresh : Own.slot q.ownership id = none :=
    List.find?_eq_none.mpr fun slot member eq => slotApart slot member (eq_of_beq eq)
  have drops (status : Own.Status)
      (ready : language.operands.isCopy ty = true ∨ status = .moved) :
      Own.canDropPlaces (target.ownerView q root ty status).1
        [(target.ownerView q root ty status).2] = true := by
    unfold Memory.ownerView
    rw [plain]
    dsimp only [AList.lookup, Option.getD_none]
    rw [show Own.slot q.ownership ⟨max q.nextAddressId q.ownership.nextPlace⟩ = none from fresh]
    rcases ready with copy | rfl <;> simp [Own.canDropPlaces, ← show id = ⟨max q.nextAddressId q.ownership.nextPlace⟩ from rfl,
      *]
    all_goals
      exact ⟨fun slot member => .inr (.inl (.inl (slotApart slot member))), loanApart⟩
  unfold Memory.canEnd Memory.endOwnerView
  rw [typed]
  simp only [Option.map_some, Option.any_some]
  cases h : q.initialized.contains root
  · simp only [Bool.not_false, Bool.true_or, ite_true]
    exact drops .moved (.inr rfl)
  · split
    · exact drops .moved (.inr rfl)
    · exact drops .owned (.inl (available h))

private def VirtualCleanupReady (target : Memory lang profile)
    (q : MemoryRegisters language profile) : Prop :=
  ∀ root ty, target.rootType q.frame root = some ty →
    target.classAt q.frame root = some .virtual →
    q.initialized.contains root = true → language.operands.isCopy ty = true

private theorem VirtualCleanupReady.ofCoverage {ssa : SSA lang profile}
    {q : MemoryRegisters language profile} {locals graph}
    (lookup : AList.lookup ssa.functions q.frame = some (locals, graph))
    (coverage : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf (language := language) ssa q.frame) q) :
    VirtualCleanupReady ssa.regView.metaView q := by
  intro root ty typed virtual initialized
  obtain ⟨regTy, reg, rootEq⟩ := registerRoot_of_virtual lookup virtual
  let sameReg : SSAValue language.operands.Ty ty := ⟨reg.id⟩
  have sameRoot : (BIR.register (language := language) (SSA.baseOf ssa q.frame) sameReg).logical.root = root := by
    rw [SSA.baseOf_of_lookup (language := language) lookup]
    exact rootEq
  exact coverage.available (sameRoot.symm ▸ typed) (sameRoot.symm ▸ initialized)

theorem InstructionBacking.canEndAll_of_source {source : Memory lang profile} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} {locals graph}
    (point : InstructionBacking source ssa.regView.metaView p q)
    (lookup : AList.lookup ssa.functions q.frame = some (locals, graph))
    (coverage : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf (language := language) ssa q.frame) q)
    (sourceCanEnd : p.live.all (source.canEnd p) = true) :
    q.live.all (ssa.regView.metaView.canEnd q) = true := by
  have ready := VirtualCleanupReady.ofCoverage lookup coverage
  apply List.all_eq_true.mpr
  intro root member
  rcases point.targetLiveDeclared root member with ⟨ty, typed, virtual⟩ | tracked
  · exact canEnd_unaddressed typed point.targetUnaddressed.1 point.targetOwnershipBounded
      (ready root ty typed virtual)
  · have backing := point.backing root tracked
    have live := List.contains_iff_mem.mp (backing.live.trans (List.contains_iff_mem.mpr member))
    exact (backing.canEnd point.metadata.symm tracked tracked.choose_spec.2) ▸
      List.all_eq_true.mp sourceCanEnd root live

private theorem VirtualCleanupReady.afterErase {target : Memory lang profile} {q : MemoryRegisters language profile}
    {root bytes} (ready : VirtualCleanupReady target q) :
    VirtualCleanupReady target (endedState q root bytes) := by
  intro other ty typed classified live
  exact ready other ty typed classified (List.contains_iff_mem.mpr
    (List.mem_of_mem_erase (List.contains_iff_mem.mp live)))

private theorem ends_endedState {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {root} (step : memory.Ends q root next) : next = endedState q root next.bytes := by
  obtain ⟨_, ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩⟩ := step
  all_goals rfl

private theorem ends_class {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {root} (step : memory.Ends q root next) :
    memory.classAt q.frame root = some .virtual ∨ memory.classAt q.frame root = some .materialized :=
  step.2.imp And.left And.left

private theorem InstructionBacking.afterTargetVirtualEnd {source target : Memory lang profile}
    {p q root}
    (point : InstructionBacking source target p q)
    (virtual : target.classAt q.frame root = some .virtual)
    (unallocated : AList.lookup q.materialized root = none) :
    InstructionBacking source target p (endedState q root q.bytes) := by
  have ranges := erase_of_lookup_none q.materialized root unallocated
  have address := point.targetUnaddressed.1
  have detached := point.targetDetached root virtual
  have zero := erase_of_lookup_none q.zeroValues root detached.zero
  have fields : q.movedFields.filter (fun row => row.1 != root) = q.movedFields :=
    List.filter_eq_self.mpr fun row member => by simp [detached.fields row member]
  have deadOwnership : (endedState q root q.bytes).ownership = q.ownership := by
    simp [endedState, address, AList.lookup]
  refine ⟨point.frame, point.metadata, ?_, point.sourceDetached, ?_,
    point.sourceUnique, point.targetUnique.erase _, point.sourceUnaddressed,
    point.sharedRanges.trans ranges.symm, point.sharedBytes, point.sourceLiveUnique,
    point.targetLiveUnique.erase _, point.sourceVirtualUnallocated, ?_,
    deadOwnership.symm ▸ point.targetOwnershipBounded, point.sourceInitializedLive,
    ⟨point.sharedIdentity.1.trans deadOwnership.symm, point.sharedIdentity.2⟩, ?_,
    fun other member => point.targetLiveDeclared other (List.mem_of_mem_erase member)⟩
  · intro other tracked
    have different : other ≠ root := by
      intro same
      subst other
      have targetPhysical := (point.metadata.classes _ _ tracked).trans tracked.choose_spec.2
      cases virtual.symm.trans (point.frame ▸ targetPhysical)
    have old := point.backing other tracked
    exact ⟨old.frame,
      by simpa only [endedState, List.contains_eq_mem, List.mem_erase_of_ne different] using old.live,
      by simpa only [endedState, List.contains_eq_mem, List.mem_erase_of_ne different] using old.initialized,
      by simpa only [endedState, fields] using old.moved, old.materialized.trans ranges.symm,
      by simpa only [endedState, zero] using old.zeroValues,
      old.bytes, by simpa [endedState, address, AList.erase] using old.addressIds,
      old.nextAddressId, old.ownership.trans deadOwnership.symm⟩
  · intro other classified
    have detached := point.targetDetached other classified
    exact ⟨by simp [endedState, AList.lookup_erase, detached.zero],
      by simp [endedState, AList.lookup_erase, detached.address],
      fun row member => detached.fields row (List.mem_filter.mp member).1⟩
  · exact ⟨by simp [endedState, address, AList.erase], point.targetUnaddressed.2⟩
  · change _ = (q.live.erase root).filter (fun other => target.classAt q.frame other == some .materialized)
    rw [← List.erase_filter, point.sharedLiveOrder, eq_comm, List.erase_eq_self_iff]
    intro member
    have physical := (List.mem_filter.mp member).2
    simp [virtual] at physical

private theorem targetCleanup_aux (fuel : Nat) {source target : Memory lang profile}
    {p q endedP : MemoryRegisters language profile}
    {left right : List PlaceId}
    (point : InstructionBacking source target p q)
    (release : source.EndLocals left p endedP)
    (sourceRoots : p.live = left) (targetRoots : q.live = right)
    (bound : left.length + right.length ≤ fuel)
    (ready : VirtualCleanupReady target q)
    (physical : ∀ row ∈ q.materialized, target.classAt q.frame row.1 = some .materialized) :
    ∃ endedQ, target.EndLocals right q endedQ := by
  cases fuel with
  | zero =>
    have empty : right = [] := List.length_eq_zero_iff.mp (by omega)
    cases empty
    exact ⟨q, .nil _⟩
  | succ fuel =>
    have order := point.sharedLiveOrder
    rw [sourceRoots, targetRoots] at order
    cases right with
    | nil => exact ⟨q, .nil _⟩
    | cons root rest =>
      have member : root ∈ q.live := targetRoots.symm ▸ List.Mem.head _
      rcases point.targetLiveDeclared root member with ⟨ty, typed, virtual⟩ | tracked
      · let mid := endedState q root q.bytes
        have step : target.Ends q root mid :=
          ⟨⟨member, canEnd_unaddressed typed point.targetUnaddressed.1 point.targetOwnershipBounded
            (ready root ty typed virtual)⟩, .inl ⟨virtual, rfl⟩⟩
        have unallocated : AList.lookup q.materialized root = none := by
          cases found : AList.lookup q.materialized root with
          | none => rfl
          | some range => cases virtual.symm.trans (physical _ (AList.lookup_mem found))
        have remaining : mid.live = rest := by simp [mid, endedState, targetRoots]
        obtain ⟨ended, tail⟩ := targetCleanup_aux fuel (point.afterTargetVirtualEnd virtual unallocated)
          release sourceRoots remaining (by simp at bound; omega) ready.afterErase
          (fun row member => physical row (AList.mem_of_mem_erase _ member))
        exact ⟨ended, .cons step tail⟩
      · have classQ : target.classAt q.frame root = some .materialized :=
          point.frame ▸ (point.metadata.classes _ _ tracked).trans tracked.choose_spec.2
        cases release with
        | nil =>
          simp [classQ] at order
        | @cons first tail _ ps _ step more =>
          have remaining : ps.live = tail := by rw [ends_endedState step]; simp [endedState, sourceRoots]
          rcases ends_class step with virtual | materialized
          · let forget : InstructionPoint source target 0 (fun _ => none) p q := ⟨point, nofun⟩
            exact targetCleanup_aux fuel (forget.afterVirtualEnd virtual step).toInstructionBacking
              more remaining targetRoots (by simp at bound ⊢; omega) ready physical
          · simp [materialized, classQ] at order
            obtain ⟨rfl, _⟩ := order
            let forget : InstructionPoint source target 0 (fun _ => none) p q := ⟨point, nofun⟩
            obtain ⟨mid, stepQ, related⟩ := forget.afterMaterializedEnd tracked step
            have targetRemaining : mid.live = rest := by
              rw [ends_endedState stepQ]
              simp [endedState, targetRoots]
            have nextReady : VirtualCleanupReady target mid := by
              rw [ends_endedState stepQ]
              exact ready.afterErase
            have nextPhysical : ∀ row ∈ mid.materialized, target.classAt mid.frame row.1 = some .materialized := by
              intro row member
              rw [ends_endedState stepQ] at member ⊢
              exact physical row (AList.mem_of_mem_erase _ member)
            obtain ⟨ended, tailQ⟩ := targetCleanup_aux fuel related.toInstructionBacking more remaining
              targetRemaining (by simp at bound; omega) nextReady nextPhysical
            exact ⟨ended, .cons stepQ tailQ⟩
termination_by fuel

/-- Replay the source's actual physical releases at the corresponding
positions in the target live list, retiring the intervening registers. -/
theorem CallStack.targetCleanup {source : Memory lang profile} {ssa : SSA lang profile}
    {p q endedP : MemoryRegisters language profile} {locals graph}
    (stack : CallStack (language := language) source ssa p.callers q.callers)
    (point : InstructionBacking source ssa.regView.metaView p q)
    (handoff : source.HandoffWF (language := language))
    (resident : ResidentHandles source p)
    (lookup : AList.lookup ssa.functions q.frame = some (locals, graph))
    (coverage : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf (language := language) ssa q.frame) q)
    (release : source.EndLocals p.live p endedP) :
    ∃ endedQ, ssa.regView.metaView.EndLocals q.live q endedQ := by
  have targetResident := stack.residentHandles point handoff resident
  exact targetCleanup_aux _ point release rfl rfl (Nat.le_refl _)
    (VirtualCleanupReady.ofCoverage lookup coverage)
    (fun row member => (targetResident.active.physical row.1 row.2 member).1)

private theorem begins_shape {memory : Memory lang profile} {q next : MemoryRegisters language profile} {root ceiling}
    (started : memory.Begins q root next ceiling) :
    next = {q with live := root :: q.live, bytes := next.bytes, materialized := next.materialized} := by
  obtain ⟨_, ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩⟩ := started
  all_goals rfl

/-- Reflect the target's chosen allocation. The allocation is shared by the
two witnesses even when several target addresses would have been available. -/
theorem InstructionPoint.reflectMaterializedBegin {source target : Memory lang profile}
    {base rho p q next root ceiling}
    (point : InstructionPoint source target base rho p q)
    (tracked : ∃ ty, source.rootType p.frame root = some ty ∧
      source.classAt p.frame root = some .materialized)
    (started : target.Begins q root next ceiling) :
    ∃ before, source.Begins p root before ceiling ∧ InstructionPoint source target base rho before next := by
  have atTarget : ∃ ty, source.rootType q.frame root = some ty ∧
      source.classAt q.frame root = some .materialized := point.frame ▸ tracked
  obtain ⟨before, began, matchActual⟩ := (point.backing root tracked).symm.begins point.metadata atTarget started
  obtain ⟨replica, generated, matchReplica⟩ := point.afterMaterializedBegin tracked began
  have bytes := matchReplica.sharedBytes.symm.trans matchActual.bytes.symm
  have ranges := matchReplica.sharedRanges.symm.trans matchActual.materialized.symm
  have same : replica = next := by
    rw [begins_shape generated, begins_shape started, bytes, ranges]
  exact ⟨before, began, same ▸ matchReplica⟩

/-- Allocation feasibility is independent of which of the two related
frames makes the request. -/
theorem InstructionPoint.materializedBeginExhausted_iff {source target : Memory lang profile}
    {base rho p q root}
    (point : InstructionPoint source target base rho p q)
    (tracked : ∃ ty, source.rootType p.frame root = some ty ∧
      source.classAt p.frame root = some .materialized) :
    source.BeginExhausted p root ↔ target.BeginExhausted q root := by
  refine ⟨point.materializedBeginExhausted ⟨tracked.choose, tracked.choose_spec.1⟩, ?_⟩
  intro step
  have backing := point.backing root tracked
  have atTarget : ∃ ty, source.rootType q.frame root = some ty ∧
      source.classAt q.frame root = some .materialized := point.frame ▸ tracked
  have pFresh : root ∉ p.live := fun member =>
    step.fresh (List.contains_iff_mem.mp (backing.live.symm.trans (List.contains_iff_mem.mpr member)))
  have layout : target.layoutAt q.frame root = source.layoutAt p.frame root := by
    rw [← point.frame, point.metadata.layoutAt]
  have ceiling : target.transferCeiling q [root] = source.transferCeiling p [root] := by
    unfold Memory.transferCeiling Memory.freshLayouts
    simp [Memory.freshLayoutsFrom, step.fresh, pFresh, step.materialized, tracked.choose_spec.2, layout]
  refine ⟨?_, ?_⟩
  · obtain ⟨opened, hypothetical⟩ := step.valid
    obtain ⟨before, began, _⟩ := backing.symm.begins point.metadata atTarget hypothetical
    exact ⟨before, ceiling ▸ began⟩
  · rintro ⟨opened, actual⟩
    obtain ⟨after, began, _⟩ := backing.begins point.metadata.symm tracked actual
    exact step.unavailable ⟨after, began⟩

theorem InstructionPoint.reflectMaterializedEnd {source target : Memory lang profile}
    {base rho p q root next}
    (point : InstructionPoint source target base rho p q)
    (tracked : ∃ ty, source.rootType p.frame root = some ty ∧
      source.classAt p.frame root = some .materialized)
    (resident : FrameResident target q.toMemoryFrame q.bytes)
    (ended : target.Ends q root next) :
    ∃ before, source.Ends p root before ∧
      InstructionPoint source target base (updateRho rho root none) before next := by
  have targetClass : target.classAt q.frame root = some .materialized := by
    rw [← point.frame, point.metadata.classes _ _ tracked]
    exact tracked.choose_spec.2
  have trackedAtQ : ∃ ty, source.rootType q.frame root = some ty ∧
      source.classAt q.frame root = some .materialized := point.frame ▸ tracked
  obtain ⟨before, released⟩ := (point.backing root tracked).symm.ends point.metadata trackedAtQ targetClass ended
  obtain ⟨replica, equivalent, restored⟩ := point.afterMaterializedEnd tracked released
  have zero : target.ZeroUnbacked q := by
    intro place layout found empty
    cases backing : AList.lookup q.materialized place with
    | none => rfl
    | some range =>
      have member := AList.lookup_mem backing
      obtain ⟨actual, _, _, actualLayout, _, _, _, extent, _⟩ :=
        resident_iff.mp (resident.resident place range member)
      cases Option.some.inj (found.symm.trans actualLayout)
      have positive := (resident.physical place range member).2
      omega
  exact ⟨before, released, (Memory.Ends.unique zero equivalent ended) ▸ restored⟩

end Backing

/-- A checked lifetime start either advances through the stored operation or
stutters on the target when the root has no target storage. -/
theorem StoredInstRenaming.beginStep {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin root}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .beginLifetime root⟩)
    (checked : SSARenamingCheck.InstructionChecked source fn (.beginLifetime root)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before targetBlock start,
      ∀ p q : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        InstructionPoint source view.metaView base before p q →
        (∀ next, source.InstructionStep p next false (.beginLifetime root) false →
          ∃ targetNext, ((source.classAt (language := sliceLanguage slice) fn root = some .virtual ∧ targetNext = q) ∨
            (source.classAt (language := sliceLanguage slice) fn root = some .materialized ∧
              view.StepOutcome q targetNext false)) ∧
          next.instruction = p.instruction + 1 ∧
          InstructionPoint source view.metaView base before next targetNext) ∧
        (∀ next, source.InstructionStep p next false (.beginLifetime root) true →
          view.StepOutcome q q true) := by
  obtain ⟨_, _, image, prelude, _, _, _, before, _, lookup, found, body, rename, _⟩ := stored
  refine ⟨before, image.id, prelude.length, ?_⟩
  intro p q frame atBlock pc point
  have sourceFrame := point.frame.trans frame
  cases rename with
  | beginVirtual virtual =>
    have classAtP : source.classAt (language := sliceLanguage slice) p.frame root = some .virtual :=
      sourceFrame.symm ▸ virtual
    constructor
    · intro next step
      obtain ⟨opened, begins, rfl⟩ := step
      exact ⟨q, .inl ⟨virtual, rfl⟩, congrArg (· + 1) (beginsPoint begins).2.1,
        (point.afterVirtualBegin classAtP begins).advanceSource⟩
    · intro next exhausted
      change source.BeginExhausted p root at exhausted
      cases classAtP.symm.trans exhausted.materialized
  | beginMaterialized physical =>
    have atOp : StoredLoadPrefix ssa fn image.id (prelude.length + [].length) []
        (.located origin (.beginLifetime root)) := StoredLoadPrefix.ofBody lookup found body
    have tracked : ∃ ty, source.rootType (language := sliceLanguage slice) p.frame root = some ty ∧
        source.classAt (language := sliceLanguage slice) p.frame root = some .materialized := by
      rw [sourceFrame]
      exact ⟨checked.1.choose, checked.1.choose_spec, physical⟩
    constructor
    · intro next step
      obtain ⟨opened, begins, rfl⟩ := step
      obtain ⟨saved, targetBegin, related⟩ := point.afterMaterializedBegin tracked begins
      have tick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q saved.advance false :=
        (atOp.atOperation frame atBlock pc).mpr ⟨saved, targetBegin, rfl⟩
      exact ⟨saved.advance, .inr ⟨physical, tick⟩, congrArg (· + 1) (beginsPoint begins).2.1,
        related.advanceSource.advanceTarget⟩
    · intro _ exhausted
      exact (atOp.atOperation frame atBlock pc).mpr
        (point.materializedBeginExhausted ⟨tracked.choose, tracked.choose_spec.1⟩ exhausted)

/-- A checked lifetime end erases the source binding. Materialized roots
also end in the target at the checked operation. -/
theorem StoredInstRenaming.endStep {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin root}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .endLifetime root⟩)
    (checked : SSARenamingCheck.InstructionChecked source fn (.endLifetime root)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        InstructionPoint source view.metaView base before p q →
        source.InstructionStep p next false (.endLifetime root) false →
        ∃ targetNext, ((source.classAt (language := sliceLanguage slice) fn root = some .virtual ∧ targetNext = q) ∨
          (source.classAt (language := sliceLanguage slice) fn root = some .materialized ∧
            view.StepOutcome q targetNext false)) ∧ next.instruction = p.instruction + 1 ∧
          InstructionPoint source view.metaView base (updateRho before root none) next targetNext := by
  obtain ⟨_, _, image, prelude, _, _, _, before, _, lookup, found, body, rename, _⟩ := stored
  refine ⟨before, image.id, prelude.length, ?_⟩
  intro p q next frame atBlock pc point step
  have sourceFrame := point.frame.trans frame
  obtain ⟨ended, ends, rfl⟩ := step
  have sourcePC : ended.advance.instruction = p.instruction + 1 := by
    rcases ends.2 with ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> rfl
  cases rename with
  | endVirtual virtual =>
    have classAtP : source.classAt (language := sliceLanguage slice) p.frame root = some .virtual :=
      sourceFrame.symm ▸ virtual
    exact ⟨q, .inl ⟨virtual, rfl⟩, sourcePC, (point.afterVirtualEnd classAtP ends).advanceSource⟩
  | endMaterialized physical =>
    have atOp : StoredLoadPrefix ssa fn image.id (prelude.length + [].length) []
        (.located origin (.endLifetime root)) := StoredLoadPrefix.ofBody lookup found body
    have tracked : ∃ ty, source.rootType (language := sliceLanguage slice) p.frame root = some ty ∧
        source.classAt (language := sliceLanguage slice) p.frame root = some .materialized := by
      rw [sourceFrame]
      exact ⟨checked.1.choose, checked.1.choose_spec, physical⟩
    obtain ⟨saved, targetEnd, related⟩ := point.afterMaterializedEnd tracked ends
    have tick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q saved.advance false :=
      (atOp.atOperation frame atBlock pc).mpr ⟨saved, targetEnd, rfl⟩
    exact ⟨saved.advance, .inr ⟨physical, tick⟩, sourcePC, related.advanceSource.advanceTarget⟩

end Concrete.Memory.SSARenaming
