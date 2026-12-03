import Concrete.Memory.SSARenamingPlacement

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Preconditions for writing an existing virtual root. The stored state
is computed by the machine's ownership and value updates. -/
structure VirtualRootReady (memory : Memory lang profile) (q : MemoryRegisters language profile)
    {ty : language.operands.Ty} (root : PlaceId) (owners : Own.State)
    (ceiling : Nat := profile.memoryTarget.addressCeiling) : Prop where
  valid : memory.validPlace q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) = true
  live : q.live.contains root = true
  initializes : memory.mayInitialize q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) ceiling = true
  authorized : memory.authorizeWrite q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) ceiling = some owners
  copy : Memory.initializedAt q root [] = true → language.operands.isCopy ty = true

def storeVirtualRoot (q : MemoryRegisters language profile) (root : PlaceId) (ty : language.operands.Ty)
    (value : language.operands.Val) (owners : Own.State) : MemoryRegisters language profile :=
  let marked := Memory.markWritten q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) owners
  {marked with virtualValues := (root, value) :: AList.erase q.virtualValues root}

#guard_msgs (drop info) in #print axioms storeVirtualRoot.eq_1

theorem VirtualRootReady.writes {memory : Memory lang profile} {q : MemoryRegisters language profile}
    {ty : language.operands.Ty} {root owners ceiling}
    (ready : VirtualRootReady memory q (ty := ty) root owners ceiling) (value : language.operands.Val) :
    memory.Writes q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) value
      (storeVirtualRoot q root ty value owners) ceiling := by
  refine ⟨⟨ready.valid, ready.copy⟩, nofun, ?_, ?_, nofun⟩
  · simp only [Memory.writeValue, ready.live, ready.initializes, Bool.not_true, Bool.or_self,
      Bool.false_eq_true, ite_false, ready.authorized, bind, Option.bind]
    rfl
  · have marked : Memory.initializedAt (storeVirtualRoot q root ty value owners) root [] = true := by
      change ((if q.initialized.contains root then q.initialized else root :: q.initialized).contains root &&
        !((q.movedFields.filter fun x => x.fst != root || !([].isPrefixOf x.snd)).any
          fun x => x.fst == root && pathsOverlap [] x.snd)) = true
      have initialized : (if q.initialized.contains root then q.initialized else root :: q.initialized).contains root = true := by
        split
        · assumption
        · simp
      rw [initialized, List.any_filter]
      suffices (q.movedFields.any fun x =>
          (x.fst != root || !([].isPrefixOf x.snd)) && (x.fst == root && pathsOverlap [] x.snd)) = false by
        rw [this]
        rfl
      apply List.any_eq_false.mpr
      intro x _
      by_cases eq : x.fst = root <;> simp [eq]
    have valid : memory.validPlace (storeVirtualRoot q root ty value owners)
        (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) = true := ready.valid
    have live : (storeVirtualRoot q root ty value owners).live.contains root = true := ready.live
    rw [Memory.loadValue, marked]
    simp only [ite_true]
    unfold Memory.loadBacking
    rw [ite_eq_right (by rw [valid]; decide), ite_eq_right (by rw [live]; decide)]
    change (AList.lookup ((root, value) :: AList.erase q.virtualValues root) root >>= some) = some value
    simp [AList.lookup_cons]

theorem VirtualRootReady.ofWrites {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {root value ceiling}
    (write : memory.Writes q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) value next ceiling) :
    ∃ owners, VirtualRootReady memory q (ty := ty) root owners ceiling := by
  let dst : MemoryPlace _ ty := ⟨⟨root, []⟩, .virtual⟩
  have ran := write.2.2.1
  unfold Memory.writeValue at ran
  dsimp only at ran
  split at ran
  · cases ran
  · rename_i accepted
    have checks : q.live.contains root = true ∧ memory.mayInitialize q dst ceiling = true := by
      cases live : q.live.contains root <;> cases init : memory.mayInitialize q dst ceiling <;>
        simp_all [dst]
    cases auth : memory.authorizeWrite q dst ceiling with
    | none => rw [auth] at ran; cases ran
    | some owners => exact ⟨owners, write.1.1, checks.1, checks.2, auth, write.1.2⟩

/-- The table update performed by any successful write to a virtual root. -/
theorem virtualWriteTable {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {root value ceiling}
    (write : memory.Writes q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) value next ceiling) :
    next.virtualValues = (root, value) :: AList.erase q.virtualValues root := by
  have tick := write.2.2.1
  simp only [Memory.writeValue] at tick
  split at tick
  · cases tick
  cases auth : memory.authorizeWrite q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) ceiling with
  | none => rw [auth] at tick; cases tick
  | some owners =>
    rw [auth] at tick
    change some (storeVirtualRoot q root ty value owners) = some next at tick
    cases Option.some.inj tick
    rfl

theorem materializedWriteTable {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : Place _ ty} {value ceiling}
    (write : memory.Writes q ⟨place, .materialized⟩ value next ceiling) :
    next.virtualValues = q.virtualValues := by
  have tick := write.2.2.1
  simp only [Memory.writeValue] at tick
  split at tick
  · cases tick
  let dest : MemoryPlace _ ty := ⟨place, .materialized⟩
  cases auth : memory.authorizeWrite q dest ceiling with
  | none => rw [auth] at tick; cases tick
  | some owners =>
    rw [auth] at tick
    simp only [bind, Option.bind] at tick
    split at tick
    · cases update : Memory.replaceLocal (language := language) (Memory.markWritten q dest owners).zeroValues place value <;> rw [update] at tick
      · cases tick
      · cases Option.some.inj tick
        rfl
    · cases rangeEq : memory.rangeAt (Memory.markWritten q dest owners) place <;> rw [rangeEq] at tick
      · cases tick
      · rename_i range
        dsimp only at tick
        cases valueRuns : Memory.byteRuns (language := language) profile.memoryTarget ty value <;> rw [valueRuns] at tick
        · cases tick
        · rename_i runs
          dsimp only at tick
          cases store : Memory.storeRuns profile.memoryTarget ceiling range runs (Memory.markWritten q dest owners).bytes <;> rw [store] at tick
          · cases tick
          · cases Option.some.inj tick
            rfl

private theorem beginTable {memory : Memory lang profile} {q opened : MemoryRegisters language profile}
    {root ceiling}
    (beginning : if q.live.contains root then opened = q else memory.Begins q root opened ceiling) :
    opened.virtualValues = q.virtualValues := by
  split at beginning
  · rw [beginning]
  · rcases beginning.2 with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> rfl

/-- Distinct parameter roots make the ordered register writes observable at
the continuation entry, even when there are additional carried values. -/
theorem virtualParamLookup {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {params values ceiling}
    (writes : memory.WriteParams params values q next false ceiling)
    (virtual : ∀ p ∈ params, p.2.storage = .virtual ∧ p.2.logical.path = [])
    (distinct : (params.map fun p => p.2.logical.root).Nodup) (root : PlaceId) :
    AList.lookup next.virtualValues root =
      (AList.lookup ((params.map fun p => p.2.logical.root).zip values) root).or
        (AList.lookup q.virtualValues root) := by
  generalize modeEq : false = mode at writes
  induction writes with
  | nil => rfl
  | exhausted => cases modeEq
  | @cons ty place params value values start opened stored next _ ceiling beginning write rest ih =>
    have shape := virtual _ (.head _)
    have table : stored.virtualValues =
        (place.logical.root, value) :: AList.erase start.virtualValues place.logical.root := by
      rw [← beginTable beginning]
      obtain ⟨⟨r, path⟩, cls⟩ := place
      cases shape.1
      cases shape.2
      exact virtualWriteTable write
    have fresh : place.logical.root ∉ params.map (fun p => p.2.logical.root) :=
      (List.nodup_cons.mp distinct).1
    have tailDistinct := (List.nodup_cons.mp distinct).2
    rw [ih (fun p member => virtual p (.tail _ member)) tailDistinct modeEq]
    change (AList.lookup _ root).or (AList.lookup stored.virtualValues root) =
      (AList.lookup ((place.logical.root, value) :: _) root).or _
    rw [table, AList.lookup_cons, AList.lookup_cons]
    by_cases eq : place.logical.root = root
    · subst root
      have absent : AList.lookup ((params.map fun p => p.2.logical.root).zip values) place.logical.root = none := by
        cases found : AList.lookup ((params.map fun p => p.2.logical.root).zip values) place.logical.root with
        | none => rfl
        | some val => exact (fresh (List.of_mem_zip (AList.lookup_mem found)).1).elim
      simp [absent]
    · rw [ite_eq_right eq, ite_eq_right eq, AList.lookup_erase]
      rw [ite_eq_right (Ne.symm eq)]
      rfl

theorem virtualParamValues {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {params values ceiling}
    (writes : memory.WriteParams params values q next false ceiling)
    (virtual : ∀ p ∈ params, p.2.storage = .virtual ∧ p.2.logical.path = [])
    (distinct : (params.map fun p => p.2.logical.root).Nodup) :
    (params.map fun p => p.2.logical.root).mapM (AList.lookup next.virtualValues) = some values := by
  generalize modeEq : false = mode at writes
  induction writes with
  | nil => rfl
  | exhausted => cases modeEq
  | @cons ty place params value values start opened stored next mode ceiling beginning write rest ih =>
    subst mode
    have head := virtualParamLookup (.cons beginning write rest) virtual distinct place.logical.root
    change AList.lookup next.virtualValues place.logical.root =
      (AList.lookup ((place.logical.root, value) :: _) place.logical.root).or _ at head
    rw [AList.lookup_cons, ite_eq_left rfl] at head
    have tail := ih (fun p member => virtual p (.tail _ member)) (List.nodup_cons.mp distinct).2 rfl
    simp only [List.map_cons, List.mapM_cons, head, tail]
    rfl

theorem mapVirtualLookup {α : Type} (entries : List α) (key : α → PlaceId)
    (table : AList PlaceId language.operands.Val) (root : PlaceId) (value : language.operands.Val)
    (different : ∀ entry ∈ entries, key entry ≠ root) :
    entries.mapM (fun entry => AList.lookup ((root, value) :: AList.erase table root) (key entry)) =
      entries.mapM (fun entry => AList.lookup table (key entry)) := by
  induction entries with
  | nil => rfl
  | cons first rest ih =>
    have notRoot := different first (.head _)
    rw [List.mapM_cons, List.mapM_cons, ih (fun entry member => different entry (.tail _ member))]
    simp only [AList.lookup_cons, AList.lookup_erase, ite_eq_right notRoot, ite_eq_right (Ne.symm notRoot)]

/-- An observed load from a whole virtual root returns exactly the value
in its virtual table. -/
theorem virtualLoad_lookup {memory : Memory lang profile} {q : MemoryRegisters language profile}
    {ty : language.operands.Ty} {root value}
    (loaded : memory.loadValue q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) = some value) :
    AList.lookup q.virtualValues root = some value := by
  unfold Memory.loadValue at loaded
  split at loaded
  · unfold Memory.loadBacking at loaded
    dsimp only at loaded
    split at loaded
    · cases loaded
    · split at loaded
      · cases loaded
      · change (AList.lookup q.virtualValues root >>= some) = some value at loaded
        cases valueAt : AList.lookup q.virtualValues root with
        | none => rw [valueAt] at loaded; cases loaded
        | some found => rw [valueAt] at loaded; exact loaded
  · cases loaded

/-- A copy from a live and initialized virtual root reads its table entry. -/
structure VirtualCopyReady (memory : Memory lang profile) (q : MemoryRegisters language profile)
    {ty : language.operands.Ty} (root : PlaceId) : Prop where
  valid : memory.validPlace q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) = true
  live : q.live.contains root = true
  initialized : Memory.initializedAt q root [] = true
  shared : let view := memory.ownerView q root ty .owned
    Own.ownerAccess view.1 view.2 .shared = true

theorem VirtualCopyReady.copyRead {memory : Memory lang profile} {q : MemoryRegisters language profile}
    {ty : language.operands.Ty} {root value}
    (ready : VirtualCopyReady memory q (ty := ty) root)
    (copy : language.operands.isCopy ty = true)
    (lookup : AList.lookup q.virtualValues root = some value) :
    memory.readValue q (.copy (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty)) = some (value, q) := by
  apply (Memory.copyRead_iff ..).mpr
  refine ⟨copy, ready.shared, ?_, rfl⟩
  have valid := ready.valid
  have live := ready.live
  change (if Memory.initializedAt q root [] then _ else none) = _
  rw [ite_eq_left ready.initialized]
  simp only [Memory.loadBacking, valid, live, Bool.not_true, Bool.false_eq_true, ite_false]
  change (AList.lookup q.virtualValues root >>= some) = _
  rw [lookup]
  rfl

end Concrete.Memory.SSARenaming
