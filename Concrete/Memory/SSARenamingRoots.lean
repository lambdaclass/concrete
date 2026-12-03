import Concrete.Memory.SSARenamingPlacement

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Preconditions for writing an existing virtual root. The stored state
is computed by the machine's ownership and value updates. -/
structure VirtualRootReady (memory : Memory lang profile) (q : MemoryRegisters language profile)
    {ty : language.operands.Ty} (root : PlaceId) (owners : Own.State) : Prop where
  valid : memory.validPlace q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) = true
  live : q.live.contains root = true
  initializes : memory.mayInitialize q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) = true
  authorized : memory.authorizeWrite q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) = some owners
  copy : Memory.initializedAt q root [] = true → language.operands.isCopy ty = true

def storeVirtualRoot (q : MemoryRegisters language profile) (root : PlaceId) (ty : language.operands.Ty)
    (value : language.operands.Val) (owners : Own.State) : MemoryRegisters language profile :=
  let marked := Memory.markWritten q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) owners
  {marked with virtualValues := (root, value) :: AList.erase q.virtualValues root}

theorem VirtualRootReady.writes {memory : Memory lang profile} {q : MemoryRegisters language profile}
    {ty : language.operands.Ty} {root owners}
    (ready : VirtualRootReady memory q (ty := ty) root owners) (value : language.operands.Val) :
    memory.Writes q (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty) value
      (storeVirtualRoot q root ty value owners) := by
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

end Concrete.Memory.SSARenaming
