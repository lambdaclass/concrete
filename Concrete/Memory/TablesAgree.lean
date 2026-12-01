import Concrete.Interfaces.Contracts
import Concrete.SealedEquations.Interfaces.Contracts

/-!
# The place accessors read only a `Memory`'s tables (unsealed; ISS rd60 follow-up 2)

`Memory.validPlace`, `layoutAt`, `loadValue`, `writeValue` and the accessors between them read a
`Memory` through five of its fields only: `storage` (`classAt`), `layouts` (`layoutAt`),
`mutableLocals` (`ownerView`), `declarations` (`discardRemainder`) and each function's locals
(`rootType`). They never read a function's control-flow graph, so never a block body or an origin.

`TablesAgree m1 m2` says two memories agree on those five; every accessor then agrees on every
state (`TablesAgree.writes_iff` and the lemmas before it). A fixture whose program is parametric
in data the accessors never read (an origin in its block bodies) therefore evaluates its accessor
facts once, on a closed memory with the same tables, and transports them here.

Reseal decision: these are lemmas about sealed `Contracts` definitions; they stay here until a
reseal moves them next to their definitions.
-/

namespace Concrete.Interfaces.Memory

open ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **Two memories with the same accessor tables**: storage classes, layouts, mutable locals,
declarations and every function's locals (its inventory, without its graph). -/
structure TablesAgree (m1 m2 : Memory lang profile) : Prop where
  storage : m1.storage = m2.storage
  layouts : m1.layouts = m2.layouts
  mutableLocals : m1.mutableLocals = m2.mutableLocals
  declarations : m1.declarations = m2.declarations
  inventories : List.map (fun e => (e.1, e.2.1)) m1.functions =
    List.map (fun e => (e.1, e.2.1)) m2.functions

namespace TablesAgree

variable {m1 m2 : Memory lang profile}

theorem symm (h : TablesAgree m1 m2) : TablesAgree m2 m1 :=
  ⟨h.storage.symm, h.layouts.symm, h.mutableLocals.symm, h.declarations.symm, h.inventories.symm⟩

/-- A function's locals, looked up in a table without graphs, are its locals in the full table. -/
theorem lookup_inventory {α β γ : Type} [DecidableEq α] (xs : List (α × β × γ)) (k : α) :
    AList.lookup (List.map (fun e => (e.1, e.2.1)) xs) k = (AList.lookup xs k).map Prod.fst := by
  induction xs with
  | nil => rfl
  | cons a rest ih =>
    simp only [List.map_cons, AList.lookup]
    split <;> simp_all

theorem rootType_eq (h : TablesAgree m1 m2) (fn : FnId) (root : PlaceId) :
    m1.rootType fn root = m2.rootType fn root := by
  have hLu : (AList.lookup m1.functions fn).map Prod.fst = (AList.lookup m2.functions fn).map Prod.fst := by
    rw [← lookup_inventory, ← lookup_inventory, h.inventories]
  unfold Memory.rootType
  cases h1 : AList.lookup m1.functions fn <;> cases h2 : AList.lookup m2.functions fn <;>
    simp [h1, h2] at hLu ⊢
  rw [hLu]

theorem classAt_eq (h : TablesAgree m1 m2) (fn : FnId) (root : PlaceId) :
    m1.classAt fn root = m2.classAt fn root := by
  unfold Memory.classAt; rw [h.storage]

theorem layoutAt_eq (h : TablesAgree m1 m2) (fn : FnId) (root : PlaceId) :
    m1.layoutAt fn root = m2.layoutAt fn root := by
  unfold Memory.layoutAt; rw [h.layouts]

theorem zeroRoot_eq (h : TablesAgree m1 m2) (fn : FnId) (root : PlaceId) :
    m1.zeroRoot fn root = m2.zeroRoot fn root := by
  unfold Memory.zeroRoot; rw [h.layoutAt_eq]

variable (s : MemoryRegisters language profile) {ty : language.operands.Ty}

theorem validPlace_eq (h : TablesAgree m1 m2) (p : MemoryPlace _ ty) :
    m1.validPlace s p = m2.validPlace s p := by
  unfold Memory.validPlace
  rw [h.classAt_eq, h.rootType_eq]

theorem rangeAt_eq (h : TablesAgree m1 m2) (p : Place _ ty) : m1.rangeAt s p = m2.rangeAt s p := by
  unfold Memory.rangeAt
  rw [h.layoutAt_eq]

theorem ownerView_eq (h : TablesAgree m1 m2) (r : PlaceId) (t : language.operands.Ty) (st : Own.Status) :
    m1.ownerView s r t st = m2.ownerView s r t st := by
  unfold Memory.ownerView
  rw [h.mutableLocals]

theorem loadMaterialized_eq (h : TablesAgree m1 m2) (p : MemoryPlace _ ty) (tgt : Target) (c : Nat) :
    m1.loadMaterialized s p tgt c = m2.loadMaterialized s p tgt c := by
  unfold Memory.loadMaterialized
  rw [h.rangeAt_eq]

theorem loadBacking_eq (h : TablesAgree m1 m2) (p : MemoryPlace _ ty) (c : Nat) :
    m1.loadBacking s p c = m2.loadBacking s p c := by
  unfold Memory.loadBacking
  rw [h.validPlace_eq, h.zeroRoot_eq, h.loadMaterialized_eq]

theorem loadValue_eq (h : TablesAgree m1 m2) (p : MemoryPlace _ ty) (c : Nat) :
    m1.loadValue s p c = m2.loadValue s p c := by
  unfold Memory.loadValue
  rw [h.loadBacking_eq]

theorem storesValue_iff (h : TablesAgree m1 m2) (p : MemoryPlace _ ty) (v : language.operands.Val) (c : Nat) :
    m1.StoresValue s p v c ↔ m2.StoresValue s p v c := by
  unfold Memory.StoresValue
  rw [h.loadValue_eq, h.zeroRoot_eq, h.rangeAt_eq]

theorem discardRemainder_eq (h : TablesAgree m1 m2) (p : MemoryPlace _ ty) (allowCopy : Bool) (c : Nat) :
    m1.discardRemainder s p allowCopy c = m2.discardRemainder s p allowCopy c := by
  unfold Memory.discardRemainder
  rw [h.loadBacking_eq, h.declarations]

theorem mayInitialize_eq (h : TablesAgree m1 m2) (p : MemoryPlace _ ty) (c : Nat) :
    m1.mayInitialize s p c = m2.mayInitialize s p c := by
  unfold Memory.mayInitialize
  rw [h.discardRemainder_eq]

theorem writeOwnerView_eq (h : TablesAgree m1 m2) (p : MemoryPlace _ ty) (c : Nat) :
    m1.writeOwnerView s p c = m2.writeOwnerView s p c := by
  unfold Memory.writeOwnerView
  rw [h.discardRemainder_eq, h.ownerView_eq]

theorem authorizeWrite_eq (h : TablesAgree m1 m2) (p : MemoryPlace _ ty) (c : Nat) :
    m1.authorizeWrite s p c = m2.authorizeWrite s p c := by
  unfold Memory.authorizeWrite
  rw [h.writeOwnerView_eq, h.discardRemainder_eq]

theorem writeValue_eq (h : TablesAgree m1 m2) (p : MemoryPlace _ ty) (v : language.operands.Val) (c : Nat) :
    m1.writeValue s p v c = m2.writeValue s p v c := by
  have hZ : m1.zeroRoot = m2.zeroRoot := funext fun fn => funext (h.zeroRoot_eq fn)
  have hR : @Memory.rangeAt language lang profile m1 = @Memory.rangeAt language lang profile m2 := by
    funext st _ q; exact h.rangeAt_eq st q
  unfold Memory.writeValue
  rw [h.mayInitialize_eq, h.authorizeWrite_eq, hZ, hR]

theorem readValue_eq (h : TablesAgree m1 m2) (r : MemoryRead _ lang.literal ty) :
    m1.readValue s r = m2.readValue s r := by
  have hO : @Memory.ownerView language lang profile m1 = @Memory.ownerView language lang profile m2 := by
    funext st root t status; exact h.ownerView_eq st root t status
  have hL : @Memory.loadValue language lang profile m1 = @Memory.loadValue language lang profile m2 := by
    funext st _ q c; exact h.loadValue_eq st q c
  unfold Memory.readValue
  rw [hO, hL]

theorem endOwnerView_eq (h : TablesAgree m1 m2) (place : PlaceId) :
    m1.endOwnerView s place = m2.endOwnerView s place := by
  have hC : m1.classAt = m2.classAt := funext fun fn => funext (h.classAt_eq fn)
  have hT : m1.rootType = m2.rootType := funext fun fn => funext (h.rootType_eq fn)
  have hB : @Memory.loadBacking language lang profile m1 = @Memory.loadBacking language lang profile m2 := by
    funext st _ q c; exact h.loadBacking_eq st q c
  have hO : @Memory.ownerView language lang profile m1 = @Memory.ownerView language lang profile m2 := by
    funext st root t status; exact h.ownerView_eq st root t status
  unfold Memory.endOwnerView
  rw [hC, hT, hB, hO, h.declarations]

theorem canEnd_eq (h : TablesAgree m1 m2) (place : PlaceId) : m1.canEnd s place = m2.canEnd s place := by
  unfold Memory.canEnd
  rw [h.endOwnerView_eq]

/-- **The write relation reads only the tables.** -/
theorem writes_iff (h : TablesAgree m1 m2) (p : MemoryPlace _ ty) (v : language.operands.Val)
    (n : MemoryRegisters language profile) (c : Nat) :
    m1.Writes s p v n c ↔ m2.Writes s p v n c := by
  unfold Memory.Writes
  rw [h.validPlace_eq, h.layoutAt_eq, h.writeValue_eq, h.storesValue_iff]

end TablesAgree

/-- **The range of a root place** is the root's own range: `rangeAt` reads the layout only below
a root. -/
theorem rangeAt_root (m : Memory lang profile) (s : MemoryRegisters language profile)
    {ty : language.operands.Ty} (r : PlaceId) :
    m.rangeAt s (⟨r, []⟩ : Place _ ty) = AList.lookup s.materialized r := by
  unfold Memory.rangeAt
  cases AList.lookup s.materialized r <;> rfl

/-- **An operation with no residual check never traps**, whatever its arguments read:
`Memory.firstTrap` searches the checks. -/
theorem instructionTrap_op_noChecks (m : Memory lang profile) (s : MemoryRegisters language profile)
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {op : lang.operation opcode types ty}
    {args : Args (MemoryRead language.operands.Ty lang.literal) types}
    {addrs : List (Sigma (MemoryPlace language.operands.Ty))} :
    m.instructionTrap s (.op dst op args [] addrs) = none := by
  unfold Memory.instructionTrap
  cases m.readArgs args s <;> rfl

end Concrete.Interfaces.Memory
