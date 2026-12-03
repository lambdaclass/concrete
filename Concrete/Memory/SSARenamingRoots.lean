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

end Concrete.Memory.SSARenaming
