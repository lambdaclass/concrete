import Concrete.Interfaces.Contracts
import Concrete.Memory.FrameCore

/-!
# The `Memory` state invariant (IR1 spike, unsealed)

`Memory.StateWF memory q` is the reachable-state invariant of `Memory` registers: every
activation (the running one and each saved caller) is well formed (`Memory.FrameWF`), and the
ownership state's identities are bounded. It is generic in `memory`, so the same invariant (and
the same preservation proofs, `SSARenamingStateWFStep`) serves a `Memory` program and the
register view's metadata `rv.metaView`.

`Memory.FrameWF memory f next`, for one activation `f` under the address counter `next`, extends
the hypothesis-free core `Memory.FrameCore` (`Concrete.Memory.FrameCore`: duplicate-free live list
and materialized keys, every materialized root live) with: a duplicate-free initialized list with
every initialized root live, backing handles only
for materialized roots with a nonempty layout, no address identity, moved field or zero-size value for a virtual root,
and address identities that are distinct and below `next`.

Wholeness of the read is the one static fact the invariant needs (`StateWF.readValue` takes
`ReadWhole`): a field move out of a virtual root would record a moved field for that root. It is
per read, from the read's own place, and holds for every place a program names when
`Memory.VirtualPlacesWhole` does (from the handoff's `PromotionPlacesWF`,
`VirtualPlacesWhole.of_promotionPlacesWF`; for the register view by construction).

The relational invariants of the renaming proof (`StateRel`, `EndRel`) carry no unary facts:
every fact about one state alone (duplicate-free lists, materialized keys, no address identity,
moved field or zero-size value for a virtual root, distinct address identities, bounded
ownership identities) is read from that state's `StateWF`, and every heap fact (residency of the
handles, the transfer checkpoint) from that state's own `ResidentHandles`
(`reachable_residentHandles`, `SpikeRegView.residentHandles_steps`). The frame transports at the end of
this file let the preservation lemmas rebuild a `StateWF` after a primitive changes some lists.

These definitions move into `Concrete.Interfaces.Memory` (`Contracts`) at the landing reseal.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## Whole virtual places

A `.virtual`-tagged place is a register or a promoted scalar root: it names its whole root. The
static fact `Memory.VirtualPlacesWhole` says so for every place a program names; it is checked per
place, so a program satisfies it by construction when every place it names is either
materialized or a whole root (the register view, `SpikeSSA.regView_virtualPlacesWhole`). -/

/-- A `.virtual`-tagged place names a whole root (empty path). -/
def PlaceWhole {ty : language.operands.Ty} (pl : MemoryPlace language.operands.Ty ty) : Prop :=
  pl.storage = .virtual → pl.logical.path = []

/-- The read's own place is whole when it is `.virtual`-tagged. -/
def ReadWhole {ty : language.operands.Ty} : MemoryRead language.operands.Ty lang.literal ty → Prop
  | .literal _ => True
  | .copy pl => PlaceWhole pl
  | .move pl => PlaceWhole pl

/-- Every read of a list is whole. -/
def ReadsWhole (reads : List (Sigma (MemoryRead language.operands.Ty lang.literal))) : Prop :=
  ∀ r ∈ reads, ReadWhole (lang := lang) r.2

/-- Every read of a typed argument list is whole. -/
def ArgsWhole : {types : List language.operands.Ty} →
    Args (MemoryRead language.operands.Ty lang.literal) types → Prop
  | _, .nil => True
  | _, .cons arg rest => ReadWhole arg ∧ ArgsWhole rest

/-- Every place an instruction names (destinations, reads, addresses, bindings) is whole. -/
def InstWhole : MemoryInst lang → Prop
  | .bind dst src => PlaceWhole dst ∧ ReadWhole src
  | .assign dst src => PlaceWhole dst ∧ ReadWhole src
  | .op dst _ args _ addresses => PlaceWhole dst ∧ ArgsWhole args ∧ ∀ a ∈ addresses, PlaceWhole a.2
  | .addWithOverflow _ dst flag lhs rhs => PlaceWhole dst ∧ PlaceWhole flag ∧ ReadWhole lhs ∧ ReadWhole rhs
  | .beginLifetime _ => True
  | .endLifetime _ => True
  | .destructure src bindings => PlaceWhole src ∧ ∀ b ∈ bindings, PlaceWhole b.2.2
  | .call _ dst args _ => (∀ d ∈ dst, PlaceWhole d.2) ∧ ∀ a ∈ args, ReadWhole a.2

/-- Every read of an edge's arguments is whole. -/
def EdgeWhole (edge : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))) : Prop :=
  ∀ a ∈ edge.arguments, ReadWhole a.2

/-- An edge without arguments reads nothing, so its reads are whole. -/
theorem EdgeWhole.nil (target : BlockId) :
    EdgeWhole (lang := lang) (⟨target, []⟩ : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))) :=
  fun _ h => nomatch h

/-- An edge whose argument reads are whole. -/
theorem EdgeWhole.of_readsWhole {target : BlockId}
    {reads : List (Sigma (MemoryRead language.operands.Ty lang.literal))} (h : ReadsWhole (lang := lang) reads) :
    EdgeWhole (lang := lang) (⟨target, reads⟩ : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))) :=
  h

/-- Every read a terminator names is whole. -/
def TermWhole : MemoryTerm lang → Prop
  | .jump edge => EdgeWhole edge
  | .branch test yes no => ReadWhole test ∧ EdgeWhole yes ∧ EdgeWhole no
  | .ret value => ∀ a ∈ value, ReadWhole a.2
  | .trap _ _ => True
  | .invalid => True

/-- Every place a block names (parameters, instructions, terminator) is whole. -/
def BlockWhole (block : MemoryBlock lang) : Prop :=
  (∀ p ∈ block.params, PlaceWhole p.2) ∧ (∀ op ∈ block.body, InstWhole op.instruction) ∧
    TermWhole block.ending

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

/-- **Static: every `.virtual`-tagged place a program names is whole** (empty path), in every
block of every function. It replaced `VirtualRootsFieldless` (rd21 gap 1, deleted in rd28). -/
def VirtualPlacesWhole (memory : Memory lang profile) : Prop :=
  ∀ e ∈ memory.functions, ∀ b ∈ e.2.2.blocks.toList, Concrete.Memory.SSARenamingSpike.BlockWhole b

open Concrete.Memory.SSARenamingSpike (PlaceWhole ReadWhole ArgsWhole InstWhole TermWhole BlockWhole EdgeWhole) in
/-- **`VirtualPlacesWhole` from the handoff's `PromotionPlacesWF`**: every place a block names
(parameters, instruction places and reads, terminator reads) is a promotion place, and
`PromotionPlacesWF` makes every `.virtual` promotion place whole. -/
theorem VirtualPlacesWhole.of_promotionPlacesWF {memory : Memory lang profile}
    (h : memory.PromotionPlacesWF language) : memory.VirtualPlacesWhole := by
  have hRead : ∀ {ty} (r : MemoryRead language.operands.Ty lang.literal ty),
      (∀ p ∈ r.promotionPlaces, PlaceWhole p.2) → ReadWhole r := by
    intro ty r hr
    cases r with
    | literal _ => trivial
    | copy p => exact hr ⟨_, p⟩ (List.mem_singleton_self _)
    | move p => exact hr ⟨_, p⟩ (List.mem_singleton_self _)
  have hReads : ∀ (l : List (Sigma (MemoryRead language.operands.Ty lang.literal))),
      (∀ p ∈ l.flatMap (fun a => a.2.promotionPlaces), PlaceWhole p.2) → ∀ a ∈ l, ReadWhole a.2 :=
    fun l hl a ha => hRead a.2 fun p hp => hl p (List.mem_flatMap.mpr ⟨a, ha, hp⟩)
  have hArgs : ∀ {tys} (args : Args (MemoryRead language.operands.Ty lang.literal) tys),
      (∀ p ∈ args.promotionPlaces, PlaceWhole p.2) → ArgsWhole args := by
    intro tys args
    induction args with
    | nil => intro _; trivial
    | cons r rest ih =>
      intro hl
      exact ⟨hRead r fun p hp => hl p (List.mem_append_left _ hp),
        ih fun p hp => hl p (List.mem_append_right _ hp)⟩
  intro e he b hb
  have hP : ∀ p ∈ MemoryBlock.promotionPlaces b, PlaceWhole p.2 := fun p hp => (h e he b hb p hp).2.1
  unfold MemoryBlock.promotionPlaces at hP
  refine ⟨fun p hp => hP p (List.mem_append_left _ (List.mem_append_left _ hp)), fun op hop => ?_, ?_⟩
  · have hI : ∀ p ∈ op.instruction.promotionPlaces, PlaceWhole p.2 := fun p hp =>
      hP p (List.mem_append_left _ (List.mem_append_right _ (List.mem_flatMap.mpr ⟨op, hop, hp⟩)))
    generalize op.instruction = i at hI
    cases i with
    | bind d r | assign d r =>
      exact ⟨hI ⟨_, d⟩ List.mem_cons_self, hRead r fun p hp => hI p (List.mem_cons_of_mem _ hp)⟩
    | op d _ args _ addrs =>
      exact ⟨hI ⟨_, d⟩ List.mem_cons_self,
        hArgs args fun p hp => hI p (List.mem_cons_of_mem _ (List.mem_append_left _ hp)),
        fun a ha => hI a (List.mem_cons_of_mem _ (List.mem_append_right _ ha))⟩
    | addWithOverflow _ d f l r =>
      exact ⟨hI ⟨_, d⟩ List.mem_cons_self, hI ⟨_, f⟩ (List.mem_cons_of_mem _ List.mem_cons_self),
        hRead l fun p hp => hI p (List.mem_cons_of_mem _ (List.mem_cons_of_mem _ (List.mem_append_left _ hp))),
        hRead r fun p hp => hI p (List.mem_cons_of_mem _ (List.mem_cons_of_mem _ (List.mem_append_right _ hp)))⟩
    | beginLifetime _ => trivial
    | endLifetime _ => trivial
    | destructure src bindings =>
      exact ⟨hI ⟨_, src⟩ List.mem_cons_self,
        fun bd hbd => hI bd.2 (List.mem_cons_of_mem _ (List.mem_map_of_mem hbd))⟩
    | call _ dst args _ =>
      exact ⟨fun d hd => hI d (List.mem_append_left _ (Option.mem_toList.mpr hd)),
        hReads args fun p hp => hI p (List.mem_append_right _ hp)⟩
  · have hT : ∀ p ∈ b.ending.promotionPlaces, PlaceWhole p.2 := fun p hp => hP p (List.mem_append_right _ hp)
    generalize b.ending = t at hT
    cases t with
    | ret arg => exact fun a ha => hReads arg.toList hT a (by simpa using ha)
    | jump edge => exact hReads edge.arguments hT
    | branch test yes no =>
      exact ⟨hRead test fun p hp => hT p (List.mem_append_left _ hp),
        hReads yes.arguments fun p hp => hT p (List.mem_append_right _ (by
          obtain ⟨a, ha, hp'⟩ := List.mem_flatMap.mp hp
          exact List.mem_flatMap.mpr ⟨a, List.mem_append_left _ ha, hp'⟩)),
        hReads no.arguments fun p hp => hT p (List.mem_append_right _ (by
          obtain ⟨a, ha, hp'⟩ := List.mem_flatMap.mp hp
          exact List.mem_flatMap.mpr ⟨a, List.mem_append_right _ ha, hp'⟩))⟩
    | trap _ _ => trivial
    | invalid => trivial

/-- **One well-formed activation** under the address counter `next`. It extends the
hypothesis-free core `FrameCore` (`Concrete.Memory.FrameCore`); its own fields are the facts
whose preservation needs a hypothesis (per-read `ReadWhole`, `PreservesOwnIdsBounded`).

`FrameWF` holds at any allocator ceiling: `StateWF.writeParams` runs at an arbitrary `c`, and
the exhaustion proofs use it on hypothetical parameter writes at the transfer ceiling, above the
physical address ceiling (`Memory.transferCeiling`). The heap facts (`ResidentHandles`:
well-formed bytes, residency of every handle, distinct backing blocks) hold only at the physical
ceiling (`residentHandles_of_writeParams` needs `c = addressCeiling`), so they stay in a separate
layer that takes `StateCore` as a premise and is invoked only on physical steps. -/
structure FrameWF (memory : Memory lang profile) (f : MemoryFrame language.operands.Val) (next : Nat) :
    Prop extends FrameCore f where
  initNodup : f.initialized.Nodup
  initLive : ∀ p ∈ f.initialized, p ∈ f.live
  matKeysMat : ∀ e ∈ f.materialized, memory.classAt f.frame e.1 = some .materialized
  /-- A backing handle belongs to a nonempty layout: `Begins` backs only nonempty roots. -/
  matNonempty : ∀ e ∈ f.materialized, ∃ l, memory.layoutAt f.frame e.1 = some l ∧ 0 < l.size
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

/-- The ceiling-free core of a well-formed state. -/
theorem StateWF.core {memory : Memory lang profile} {q : MemoryRegisters language profile}
    (h : memory.StateWF q) : StateCore q :=
  ⟨h.current.toFrameCore, fun c hc => (h.callers c hc).toFrameCore⟩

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

/-! ## Transport of a frame and of a state -/

/-- A frame stays well formed when its lists only shrink, except for entries the new frame
justifies itself. -/
theorem FrameWF.transport {memory : Memory lang profile}
    {f f' : MemoryFrame language.operands.Val} {n n' : Nat} (h : memory.FrameWF f n)
    (hF : f'.frame = f.frame) (hCore : FrameCore f') (hIN : f'.initialized.Nodup)
    (hIL : ∀ p ∈ f'.initialized, p ∈ f'.live)
    (hMat : ∀ e ∈ f'.materialized, e ∈ f.materialized ∨ (memory.classAt f.frame e.1 = some .materialized ∧
      ∃ l, memory.layoutAt f.frame e.1 = some l ∧ 0 < l.size))
    (hAddr : ∀ x i, AList.lookup f'.addressIds x = some i → AList.lookup f.addressIds x = some i)
    (hMoved : ∀ e ∈ f'.movedFields, e ∈ f.movedFields ∨ memory.classAt f.frame e.1 ≠ some .virtual)
    (hZero : ∀ r v, (r, v) ∈ f'.zeroValues →
      (∃ v', (r, v') ∈ f.zeroValues) ∨ memory.classAt f.frame r ≠ some .virtual)
    (hn : n ≤ n') : memory.FrameWF f' n' where
  toFrameCore := hCore
  initNodup := hIN
  initLive := hIL
  matKeysMat := fun e he => by
    rw [hF]
    rcases hMat e he with h1 | h1
    · exact h.matKeysMat e h1
    · exact h1.1
  matNonempty := fun e he => by
    rw [hF]
    rcases hMat e he with h1 | h1
    · exact h.matNonempty e h1
    · exact h1.2
  noVirtAddr := fun root hv => by
    rw [hF] at hv
    cases hl : AList.lookup f'.addressIds root with
    | none => rfl
    | some i =>
      have := hAddr root i hl
      rw [h.noVirtAddr root hv] at this
      cases this
  noVirtMoved := fun root path hv hm => by
    rw [hF] at hv
    rcases hMoved _ hm with h1 | h1
    · exact h.noVirtMoved root path hv h1
    · exact h1 hv
  noVirtZero := fun root val hm hv => by
    rw [hF] at hv
    rcases hZero root val hm with ⟨v', h1⟩ | h1
    · exact h.noVirtZero root v' h1 hv
    · exact h1 hv
  addrDistinct := fun x y i hx hy => h.addrDistinct x y i (hAddr x i hx) (hAddr y i hy)
  addrFresh := fun x i hx => Nat.lt_of_lt_of_le (h.addrFresh x i (hAddr x i hx)) hn

/-- A frame with the same lists (zero-size values up to their values) is well formed. -/
theorem FrameWF.congr {memory : Memory lang profile}
    {f f' : MemoryFrame language.operands.Val} {n n' : Nat} (h : memory.FrameWF f n)
    (hF : f'.frame = f.frame := by rfl) (hL : f'.live = f.live := by rfl)
    (hI : f'.initialized = f.initialized := by rfl) (hM : f'.materialized = f.materialized := by rfl)
    (hA : f'.addressIds = f.addressIds := by rfl) (hMv : f'.movedFields = f.movedFields := by rfl)
    (hZ : List.map Prod.fst f'.zeroValues = List.map Prod.fst f.zeroValues := by rfl)
    (hn : n ≤ n' := by first | exact Nat.le_refl _ | omega) :
    memory.FrameWF f' n' :=
  h.transport hF (h.toFrameCore.congr hL hM) (hI ▸ h.initNodup)
    (fun p hp => hL ▸ h.initLive p (hI ▸ hp)) (fun e he => .inl (hM ▸ he))
    (fun x i hx => hA ▸ hx) (fun e he => .inl (hMv ▸ he))
    (fun r v hm => by
      have hk : r ∈ List.map Prod.fst f'.zeroValues := List.mem_map_of_mem (f := Prod.fst) hm
      rw [hZ] at hk
      obtain ⟨⟨r', v'⟩, hm', hr⟩ := List.mem_map.mp hk
      cases hr
      exact .inl ⟨v', hm'⟩) hn

/-- The fresh frame of a callee is well formed. -/
theorem FrameWF.empty (memory : Memory lang profile) (fn : FnId)
    (b : BlockId) (i n : Nat) :
    memory.FrameWF (⟨fn, b, i, [], [], [], [], [], [], []⟩ : MemoryFrame language.operands.Val) n where
  toFrameCore := FrameCore.empty fn b i
  initNodup := List.nodup_nil
  initLive := fun _ h => nomatch h
  matKeysMat := fun _ h => nomatch h
  matNonempty := fun _ h => nomatch h
  noVirtAddr := fun _ _ => rfl
  noVirtMoved := fun _ _ _ h => nomatch h
  noVirtZero := fun _ _ h => nomatch h
  addrDistinct := fun _ _ _ h => nomatch h
  addrFresh := fun _ _ h => nomatch h

theorem StateWF.of_frame {memory : Memory lang profile}
    {q q' : MemoryRegisters language profile} (h : memory.StateWF q)
    (hF : memory.FrameWF q'.toMemoryFrame q'.nextAddressId) (hO : Own.OwnIdsBounded q'.ownership)
    (hC : q'.callers = q.callers := by rfl)
    (hN : q.nextAddressId ≤ q'.nextAddressId := by first | exact Nat.le_refl _ | omega) :
    memory.StateWF q' :=
  ⟨hF, fun c hc => (h.callers c (hC ▸ hc)).mono hN, hO⟩

/-- A state with the same frame lists, callers, counter and ownership is well formed. -/
theorem StateWF.congr {memory : Memory lang profile}
    {q q' : MemoryRegisters language profile} (h : memory.StateWF q)
    (hF : q'.frame = q.frame := by rfl) (hL : q'.live = q.live := by rfl)
    (hI : q'.initialized = q.initialized := by rfl) (hM : q'.materialized = q.materialized := by rfl)
    (hA : q'.addressIds = q.addressIds := by rfl) (hMv : q'.movedFields = q.movedFields := by rfl)
    (hZ : List.map Prod.fst q'.zeroValues = List.map Prod.fst q.zeroValues := by rfl)
    (hC : q'.callers = q.callers := by rfl) (hN : q'.nextAddressId = q.nextAddressId := by rfl)
    (hO : q'.ownership = q.ownership := by rfl) : memory.StateWF q' :=
  h.of_frame (h.current.congr hF hL hI hM hA hMv hZ (by omega)) (hO ▸ h.ownBounded) hC (by omega)

/-- A state without callers, address identities or moved fields is well formed when its lists
are: the usual shape of a witness state. -/
theorem StateWF.of_unaddressed {memory : Memory lang profile} {q : MemoryRegisters language profile}
    (hCore : FrameCore q.toMemoryFrame) (hIN : q.initialized.Nodup) (hIL : ∀ p ∈ q.initialized, p ∈ q.live)
    (hMat : ∀ e ∈ q.materialized, memory.classAt q.frame e.1 = some .materialized)
    (hMatNE : ∀ e ∈ q.materialized, ∃ l, memory.layoutAt q.frame e.1 = some l ∧ 0 < l.size)
    (hZ : ∀ root val, (root, val) ∈ q.zeroValues → memory.classAt q.frame root ≠ some .virtual)
    (hA : q.addressIds = []) (hMv : q.movedFields = []) (hC : q.callers = [])
    (hO : Own.OwnIdsBounded q.ownership) : memory.StateWF q where
  current :=
    { toFrameCore := hCore
      initNodup := hIN
      initLive := hIL
      matKeysMat := hMat
      matNonempty := hMatNE
      noVirtAddr := fun _ _ => by
        change AList.lookup q.addressIds _ = none
        rw [hA]; rfl
      noVirtMoved := fun _ _ _ h => by
        change _ ∈ q.movedFields at h
        rw [hMv] at h; nomatch h
      noVirtZero := hZ
      addrDistinct := fun _ _ _ hx => by
        change AList.lookup q.addressIds _ = some _ at hx
        rw [hA] at hx; cases hx
      addrFresh := fun _ _ hx => by
        change AList.lookup q.addressIds _ = some _ at hx
        rw [hA] at hx; cases hx }
  callers := fun _ h => by rw [hC] at h; nomatch h
  ownBounded := hO

end Concrete.Interfaces.Memory
