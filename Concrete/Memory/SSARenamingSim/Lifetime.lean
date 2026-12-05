import Concrete.Memory.SSARenamingResidual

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
    ?_, ?_, heaps, point.sourceLiveUnique.erase _, point.targetLiveUnique.erase _, ?_, ?_, ?_, initializedLive_endedState point, ?_, ?_⟩, ?_⟩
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
      point.targetLiveUnique, ?_, point.targetUnaddressed, point.targetOwnershipBounded, initializedLive_endedState point, ?_, ?_⟩, ?_⟩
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
      (fun other member => List.mem_cons_of_mem _ (point.sourceInitializedLive other member)), point.sharedIdentity, point.targetLiveDeclared⟩, ?_⟩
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
