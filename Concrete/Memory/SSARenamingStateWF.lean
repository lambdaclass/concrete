import Concrete.Interfaces.Contracts

/-!
# The `Memory` state invariant (IR1 spike, unsealed)

`Memory.StateWF memory q` is the reachable-state invariant of `Memory` registers: every
activation (the running one and each saved caller) is well formed (`Memory.FrameWF`), and the
ownership state's identities are bounded. It is generic in `memory`, so the same invariant (and
the same preservation proofs, `SSARenamingStateWFStep`) serves a `Memory` program and the
register view's metadata `rv.metaView`.

`Memory.FrameWF memory f next`, for one activation `f` under the address counter `next`:
duplicate-free live and initialized lists with every initialized root live, backing handles only
for materialized roots, no address identity, moved field or zero-size value for a virtual root,
and address identities that are distinct and below `next`.

`Memory.VirtualRootsFieldless` is a static fact of a program (a virtual root has a scalar type,
which has no fields). It is the one static fact the invariant needs: without it a field move out
of a virtual root would record a moved field for that root.

These definitions move into `Concrete.Interfaces.Memory` (`Contracts`) at the landing reseal.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- `NoVirtualAddressIds` over a frame: no virtual root of the frame has an address identity. -/
def NoVirtualAddressIdsF (memory : Memory lang profile) (f : MemoryFrame language.operands.Val) : Prop :=
  ∀ root, memory.classAt f.frame root = some .virtual → AList.lookup f.addressIds root = none

/-- Distinct roots of a frame have distinct address identities. -/
def AddressIdsDistinctF {Value : Type} (f : MemoryFrame Value) : Prop :=
  ∀ x y i, AList.lookup f.addressIds x = some i → AList.lookup f.addressIds y = some i → x = y

/-- **Distinct roots have distinct address identities** (in the running frame). A reachable
invariant of `Memory` (`Memory.StateWF.addressIdsDistinct`): an identity is drawn fresh from
`nextAddressId` and erased with its root. -/
def AddressIdsDistinct (q : MemoryRegisters language profile) : Prop :=
  AddressIdsDistinctF q.toMemoryFrame

end Concrete.Memory.SSARenamingSpike

namespace Concrete.Interfaces.Memory

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface
open Concrete.Memory.SSARenamingSpike (NoVirtualAddressIdsF AddressIdsDistinctF AddressIdsDistinct)

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Static: a virtual root has no fields. Promotion makes only scalar roots virtual, and a scalar
type has no fields. -/
def VirtualRootsFieldless (memory : Memory lang profile) : Prop :=
  ∀ fn root rt, memory.classAt fn root = some .virtual → memory.rootType fn root = some rt →
    ∀ field, language.fieldType rt field = none

/-- **One well-formed activation** under the address counter `next`. -/
structure FrameWF (memory : Memory lang profile) (f : MemoryFrame language.operands.Val) (next : Nat) :
    Prop where
  liveNodup : f.live.Nodup
  initNodup : f.initialized.Nodup
  initLive : ∀ p ∈ f.initialized, p ∈ f.live
  matKeysMat : ∀ e ∈ f.materialized, memory.classAt f.frame e.1 = some .materialized
  noVirtAddr : NoVirtualAddressIdsF memory f
  noVirtMoved : ∀ root path, memory.classAt f.frame root = some .virtual → (root, path) ∉ f.movedFields
  noVirtZero : ∀ root val, (root, val) ∈ f.zeroValues → memory.classAt f.frame root ≠ some .virtual
  addrDistinct : AddressIdsDistinctF f
  addrFresh : ∀ x i, AList.lookup f.addressIds x = some i → i.id < next

/-- **The reachable-state invariant of `Memory` registers.** -/
structure StateWF (memory : Memory lang profile) (q : MemoryRegisters language profile) : Prop where
  current : memory.FrameWF q.toMemoryFrame q.nextAddressId
  callers : ∀ c ∈ q.callers, memory.FrameWF c.caller q.nextAddressId
  ownBounded : Own.OwnIdsBounded q.ownership

theorem StateWF.addressIdsDistinct {memory : Memory lang profile} {q : MemoryRegisters language profile}
    (h : memory.StateWF q) : AddressIdsDistinct q :=
  h.current.addrDistinct

theorem StateWF.noVirtualAddressIdsF {memory : Memory lang profile} {q : MemoryRegisters language profile}
    (h : memory.StateWF q) : NoVirtualAddressIdsF memory q.toMemoryFrame :=
  h.current.noVirtAddr

/-- The list part of `MemoryState.BytesWF`. -/
theorem StateWF.bytesWF_lists {memory : Memory lang profile} {q : MemoryRegisters language profile}
    (h : memory.StateWF q) :
    q.live.Nodup ∧ q.initialized.Nodup ∧ ∀ p ∈ q.initialized, p ∈ q.live :=
  ⟨h.current.liveNodup, h.current.initNodup, h.current.initLive⟩

/-- A larger address counter keeps a frame well formed. -/
theorem FrameWF.mono {memory : Memory lang profile} {f : MemoryFrame language.operands.Val} {n n' : Nat}
    (h : memory.FrameWF f n) (hn : n ≤ n') : memory.FrameWF f n' :=
  { h with addrFresh := fun x i hx => Nat.lt_of_lt_of_le (h.addrFresh x i hx) hn }

end Concrete.Interfaces.Memory
