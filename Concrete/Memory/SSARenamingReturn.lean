import Concrete.Memory.SSARenamingCallStep
import Concrete.SealedEquations.Interfaces.Contracts

/-!
# The return step (IR1 spike, unsealed)

`Memory.Return` reads the return operand, ends every live root of the callee (`EndLocals`, in the
order of `live`), and writes the value into the caller's destination. The register view does the
same over its own `live` list. The two lists differ:

- `Memory`'s holds the callee's virtual roots, the register view's holds header and defined
  registers instead;
- the materialized roots are the same set (`matLiveAgree`), but their order is not related.

So the register view's `EndLocals` is not `Memory`'s replayed. This file proves:

- **`Ends` commutation for distinct roots** (`Ends.comm`): ending `p` then `r` can be reordered
  to `r` then `p`, reaching the same state. The `canEnd` of each root survives the other root's
  end, the byte releases commute (`Mem.Memory.free` on distinct blocks), and every erased table
  commutes. The one fact not derivable from the two `Ends` steps is that distinct live roots have
  distinct address identities (`AddressIdsDistinct`, a reachable invariant of `Memory`).
- **pulling a root forward** (`EndLocals.pull`): a successful `EndLocals` can end any of its roots
  first.
- **the register view's `EndLocals`** (`endLocals_progress`): walking the register view's `live`
  list, a register is ended on its own (it is uninitialized or `Copy`, so it can always end), and a
  materialized root is pulled forward in `Memory`'s run and ended on both sides with the same
  effect on the shared fields. When the register view's list is empty, `Memory`'s rest ends only
  virtual roots, which change no shared field.
- **`EndRel` at a return** (`EndRel.of_stateRel`): since `Memory`'s `EndLocals` succeeds, it has no
  initialized linear virtual root, so by `linearOwned` the register view has no initialized linear
  register, and every register can end (`canEnd_uninitialized_or_copy_virtual_true`). The core
  (`EndRel.of_stateRel_noLin`) takes the absence of initialized linear virtual roots directly;
  `EndRel.of_stateRel_canEnd` gets it from every live root passing `canEnd` (the top-level return
  observation), and `EndRel.all_canEnd` then gives the same for the register view's live roots
  (`MatRel.canEnd_mat` for materialized roots).
- **the destination write** (`dest_write_progress`): the caller's destination is written as a
  one-slot `entry_params_progress` under the saved `OptDestRenames` (from `s.rho1` to `s.rho2`).
- **return progress** (`return_progress`): from `ProgRel` under `s :: stk` at a returning block end,
  the register view returns in one step and `ProgRel` holds under `stk` at the caller's resume
  point, with `CallerRel.point` giving the point relation. `return_site_run` is the shared part
  (operand read and ends, up to the caller state `ReturnAt.resume`).
- **return exhaustion** (`return_exhaustion_progress`): when `Memory`'s destination write exhausts,
  the register view's return exhausts too, and the two land in `ExhaustedRel` (equal effects).

`EndRel` is purely relational. The unary facts the ends need (duplicate-free lists, distinct
address identities, unaddressed virtual roots, bounded ownership) come from `Memory.StateWF` of
each side, and through the ends from `StateWF.ends`/`StateWF.endLocals` (proved here, before
their first use). That the register view's virtual roots are typed is the static
`SpikeSSA.regView_virtTyped`.

Side conditions of `return_progress`: `StateWF` of both states at the return (reachable
invariants, `Memory.StateWF.step` and `SpikeRegView.stateWF_step`); the return operand is ready (`VirtualReadReady`, as for
the branch test). The destination's `DestOK` is derived from `Memory`'s own destination write
(`DestOK.of_writeParams`), and the register destination's type from the lowered call
(`CallerRel.lowered`, `CallLowered.regType`).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open Concrete.Contracts (Steps)
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

/-! ## Byte releases on distinct blocks -/

section Bytes

open ConcreteSpec.Core.Mem

private theorem alist_update_comm {κ α : Type} [DecidableEq κ] {b c : κ} (hbc : b ≠ c)
    (f g : α → α) : ∀ l : AList κ α,
      AList.update (AList.update l b f) c g = AList.update (AList.update l c g) b f
  | [] => rfl
  | (k, a) :: l => by
    by_cases hb : k = b
    · subst hb
      have hc : k ≠ c := hbc
      simp [AList.update, hc]
    · by_cases hc : k = c
      · subst hc
        simp [AList.update, hb]
      · simp [AList.update, hb, hc, alist_update_comm hbc f g l]

theorem free_block_ne {m m' : Memory} {b c : BlockId} (h : m.free b = some m') (hc : c ≠ b) :
    m'.block c = m.block c := by
  unfold Memory.free at h
  split at h
  · split at h
    · cases h
      simp [hc]
    · cases h
  · cases h

theorem free_block_dead {m m' : Memory} {b : BlockId} (h : m.free b = some m') :
    ∃ x, m'.block b = some x ∧ x.live = false := by
  unfold Memory.free at h
  split at h
  · rename_i x hx
    split at h
    · cases h
      exact ⟨{ x with live := false, exposed := false }, by simp [hx], rfl⟩
    · cases h
  · cases h

/-- A block freed once cannot be freed again: two successive releases name distinct blocks. -/
theorem free_free_ne {m m1 m2 : Memory} {b c : BlockId} (h1 : m.free b = some m1)
    (h2 : m1.free c = some m2) : c ≠ b := by
  intro hcb
  subst hcb
  obtain ⟨x, hx, hl⟩ := free_block_dead h1
  unfold Memory.free at h2
  rw [hx] at h2
  simp [hl] at h2

/-- **Releases of distinct blocks commute.** -/
theorem free_comm {m m1 m12 : Memory} {b c : BlockId} (h1 : m.free b = some m1)
    (h2 : m1.free c = some m12) :
    ∃ m2, m.free c = some m2 ∧ m2.free b = some m12 := by
  have hcb := free_free_ne h1 h2
  unfold Memory.free at h1 h2
  split at h1
  · rename_i x hx
    split at h1
    · rename_i hxl
      cases h1
      rw [show (m.modify b fun x => { x with live := false, exposed := false }).block c = m.block c by
        simp [hcb]] at h2
      split at h2
      · rename_i y hy
        split at h2
        · rename_i hyl
          cases h2
          refine ⟨m.modify c fun x => { x with live := false, exposed := false }, ?_, ?_⟩
          · simp [Memory.free, hy, hyl]
          · have hbc : b ≠ c := fun h => hcb h.symm
            simp only [Memory.free, block_modify, hbc, ↓reduceIte, hx, hxl]
            simp only [Memory.modify, Option.some.injEq]
            rw [alist_update_comm hbc]
        · cases h2
      · cases h2
    · cases h1
  · cases h1

/-- A load reads only the block of its pointer's provenance, and an empty load none. -/
theorem load_congr {m m' : Memory} {tgt : Target} {p : Ptr} {n : Nat}
    (hb : n ≠ 0 → ∀ b, p.prov = some b → m'.block b = m.block b) (a c : Nat) :
    m'.load tgt p n a c = m.load tgt p n a c := by
  unfold Memory.load Memory.access
  by_cases hn : n = 0
  · subst hn
    by_cases hc : p.addr % a = 0 ∧ p.addr ≠ tgt.null ∧ Ptr.Valid tgt p c <;> simp [hc]
  · cases hpp : p.prov with
    | none => simp [hn]
    | some c' =>
      have e := hb hn c' hpp
      cases hx : m.block c' with
      | none => simp [hn, e, hx]
      | some x =>
        by_cases hc : x.live = true ∧ x.space = p.space ∧ x.base ≤ p.addr ∧ p.addr + n ≤ x.base + x.size ∧
            p.addr % a = 0
        · simp only [hn, e, hx, hc, and_self, ↓reduceIte]
        · simp only [hn, e, hx, hc, ↓reduceIte]

theorem free_load_eq {m m' : Memory} {b : BlockId} (h : m.free b = some m') {tgt : Target}
    {p : Ptr} (hp : p.prov ≠ some b) (n a c : Nat) :
    m'.load tgt p n a c = m.load tgt p n a c :=
  load_congr (fun _ c' hc' => free_block_ne h (fun e => hp (by rw [hc', e]))) a c

end Bytes

/-! ## `Ends` in parts -/

section EndsParts

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- The state `Ends` leaves, before its byte release. -/
def endedState (q : MemoryRegisters language profile) (place : PlaceId) : MemoryRegisters language profile :=
  {q with
    ownership := match AList.lookup q.addressIds place with
      | none => q.ownership
      | some id => Own.erasePlaces q.ownership [id]
    live := q.live.erase place
    initialized := q.initialized.erase place
    zeroValues := AList.erase q.zeroValues place
    virtualValues := AList.erase q.virtualValues place
    materialized := AList.erase q.materialized place
    addressIds := AList.erase q.addressIds place
    movedFields := q.movedFields.filter (fun (owner, _) => owner != place)}

/-- `endedState` with the bytes after the release. -/
def endedWith (q : MemoryRegisters language profile) (place : PlaceId) (bytes : Mem.Memory) :
    MemoryRegisters language profile :=
  {endedState q place with bytes}

/-! The fields of `endedWith`, each by `rfl`: a goal about an ended state rewrites to its fields
without evaluating the state. -/

theorem endedWith_toMemoryFrame (q : MemoryRegisters language profile) (place : PlaceId)
    (bytes : Mem.Memory) :
    (endedWith q place bytes).toMemoryFrame =
      {q.toMemoryFrame with
        live := q.live.erase place
        initialized := q.initialized.erase place
        zeroValues := AList.erase q.zeroValues place
        virtualValues := AList.erase q.virtualValues place
        materialized := AList.erase q.materialized place
        addressIds := AList.erase q.addressIds place
        movedFields := q.movedFields.filter (fun (owner, _) => owner != place)} := rfl

theorem endedWith_bytes (q : MemoryRegisters language profile) (place : PlaceId) (bytes : Mem.Memory) :
    (endedWith q place bytes).bytes = bytes := rfl

theorem endedWith_ownership (q : MemoryRegisters language profile) (place : PlaceId)
    (bytes : Mem.Memory) :
    (endedWith q place bytes).ownership = match AList.lookup q.addressIds place with
      | none => q.ownership
      | some id => Own.erasePlaces q.ownership [id] := rfl

theorem endedWith_callers (q : MemoryRegisters language profile) (place : PlaceId) (bytes : Mem.Memory) :
    (endedWith q place bytes).callers = q.callers := rfl

theorem endedWith_effects (q : MemoryRegisters language profile) (place : PlaceId) (bytes : Mem.Memory) :
    (endedWith q place bytes).effects = q.effects := rfl

theorem endedWith_nextAddressId (q : MemoryRegisters language profile) (place : PlaceId)
    (bytes : Mem.Memory) :
    (endedWith q place bytes).nextAddressId = q.nextAddressId := rfl

theorem endedWith_resourceExhausted (q : MemoryRegisters language profile) (place : PlaceId)
    (bytes : Mem.Memory) :
    (endedWith q place bytes).resourceExhausted = q.resourceExhausted := rfl

/-- The bytes after `Ends`: unchanged for a virtual or zero-sized root, the backing block released
for a byte-backed one. -/
def EndsBytes (memory : Memory lang profile) (q : MemoryRegisters language profile) (place : PlaceId)
    (bytes : Mem.Memory) : Prop :=
  (memory.classAt q.frame place = some .virtual ∧ bytes = q.bytes) ∨
  (memory.classAt q.frame place = some .materialized ∧
    ((∃ layout, memory.layoutAt q.frame place = some layout ∧ layout.size = 0) ∧ bytes = q.bytes ∨
     ∃ range block, AList.lookup q.materialized place = some range ∧ range.ptr.prov = some block ∧
       q.bytes.free block = some bytes))

theorem ends_iff {memory : Memory lang profile} {q next : MemoryRegisters language profile} {place : PlaceId} :
    memory.Ends q place next ↔ (place ∈ q.live ∧ memory.canEnd q place = true) ∧
      ∃ bytes, EndsBytes memory q place bytes ∧ next = endedWith q place bytes := by
  constructor
  · rintro ⟨h1, h2⟩
    refine ⟨h1, ?_⟩
    rcases h2 with ⟨hv, rfl⟩ | ⟨hm, ⟨l, hl, hz, rfl⟩ | ⟨r, b, by', hr, hp, hf, rfl⟩⟩
    · exact ⟨q.bytes, .inl ⟨hv, rfl⟩, rfl⟩
    · exact ⟨q.bytes, .inr ⟨hm, .inl ⟨⟨l, hl, hz⟩, rfl⟩⟩, rfl⟩
    · exact ⟨by', .inr ⟨hm, .inr ⟨r, b, hr, hp, hf⟩⟩, rfl⟩
  · rintro ⟨h1, bytes, hB, rfl⟩
    refine ⟨h1, ?_⟩
    rcases hB with ⟨hv, rfl⟩ | ⟨hm, ⟨⟨l, hl, hz⟩, rfl⟩ | ⟨r, b, hr, hp, hf⟩⟩
    · exact .inl ⟨hv, rfl⟩
    · exact .inr ⟨hm, .inl ⟨l, hl, hz, rfl⟩⟩
    · exact .inr ⟨hm, .inr ⟨r, b, bytes, hr, hp, hf, rfl⟩⟩

/-- **A virtual root ends** without touching the bytes. -/
theorem Ends.virtual_at {memory : Memory lang profile} {q : MemoryRegisters language profile} {place : PlaceId}
    (hL : place ∈ q.live) (hC : memory.canEnd q place = true)
    (hV : memory.classAt q.frame place = some .virtual) :
    memory.Ends q place (endedWith q place q.bytes) :=
  ends_iff.mpr ⟨⟨hL, hC⟩, _, .inl ⟨hV, rfl⟩, rfl⟩

/-- **A byte-backed root ends** by releasing its block. -/
theorem Ends.freed_at {memory : Memory lang profile} {q : MemoryRegisters language profile} {place : PlaceId}
    {range : Hybrid.Range} {block} {bytes : Mem.Memory}
    (hL : place ∈ q.live) (hC : memory.canEnd q place = true)
    (hM : memory.classAt q.frame place = some .materialized)
    (hR : AList.lookup q.materialized place = some range) (hP : range.ptr.prov = some block)
    (hF : q.bytes.free block = some bytes) :
    memory.Ends q place (endedWith q place bytes) :=
  ends_iff.mpr ⟨⟨hL, hC⟩, _, .inr ⟨hM, .inr ⟨range, block, hR, hP, hF⟩⟩, rfl⟩

/-- The owner identity `canEnd` checks. -/
def endId (q : MemoryRegisters language profile) (place : PlaceId) : Hybrid.Place :=
  (AList.lookup q.addressIds place).getD ⟨max q.nextAddressId q.ownership.nextPlace⟩

theorem slot_erasePlaces (O : Own.State) (i j : Hybrid.Place) :
    Own.slot (Own.erasePlaces O [i]) j = if j = i then none else Own.slot O j := by
  unfold Own.slot Own.erasePlaces
  simp only [List.find?_filter]
  split
  · rename_i h
    subst h
    apply List.find?_eq_none.mpr
    intro x _
    simp
  · rename_i h
    congr 1
    funext x
    by_cases hx : x.place = j
    · subst hx; simp [h]
    · simp [hx]

private theorem canDrop_rest (l : List Own.Slot) (id : Hybrid.Place) :
    (List.filter (fun x => x.place != id) l).all
      (fun x => decide ¬x.place = id || x.desc.copy || x.status == Own.Status.moved) = true := by
  apply List.all_eq_true.mpr
  intro x hx
  have hNe : x.place ≠ id := by simpa [bne_iff_ne] using (List.mem_filter.mp hx).2
  simp [hNe]

/-- The moved paths of a root, as `endOwnerView` lists them. -/
def movedOf (q : MemoryRegisters language profile) (place : PlaceId) : List (List FieldId) :=
  q.movedFields.filterMap fun x => if (x.fst == place) = true then some x.snd else none

/-- **`canEnd` depends only on these parts of the state and the metadata**, here across two
memories (the same `Memory` on two states, or `Memory` and the register view's metadata). -/
theorem canEnd_congr {m1 m2 : Memory lang profile} {a q : MemoryRegisters language profile} {place : PlaceId}
    (hRT : m2.rootType a.frame place = m1.rootType q.frame place)
    (hCls : m2.classAt a.frame place = m1.classAt q.frame place)
    (hDecl : m2.declarations = m1.declarations)
    (hMut : ((AList.lookup m2.mutableLocals a.frame).getD []).contains place =
      ((AList.lookup m1.mutableLocals q.frame).getD []).contains place)
    (hId : endId a place = endId q place)
    (hSlot : Own.slot a.ownership (endId q place) = Own.slot q.ownership (endId q place))
    (hLoans : a.ownership.loans = q.ownership.loans)
    (hInit : a.initialized.contains place = q.initialized.contains place)
    (hMoved : movedOf a place = movedOf q place)
    (hLB : ∀ (ty : language.operands.Ty) st,
      m2.loadBacking a (ty := ty) ⟨⟨place, []⟩, st⟩ = m1.loadBacking q (ty := ty) ⟨⟨place, []⟩, st⟩) :
    m2.canEnd a place = m1.canEnd q place := by
  unfold endId at hId hSlot
  unfold movedOf at hMoved
  unfold Memory.canEnd Memory.endOwnerView
  rw [hRT]
  cases m1.rootType q.frame place with
  | none => rfl
  | some ty =>
    simp only [Option.map, Option.any, Memory.ownerView, Own.canDropPlaces, List.all_cons,
      List.mem_singleton, not_true_eq_false, decide_false, Bool.false_or, canDrop_rest,
      hId, hSlot, hLoans, hInit, hMoved, hLB, hCls, hDecl, hMut]

/-- **`loadBacking` of a whole root depends only on these parts of the state and the metadata.** -/
theorem loadBacking_root_congr {m1 m2 : Memory lang profile} {a q : MemoryRegisters language profile}
    {place : PlaceId}
    (hRT : m2.rootType a.frame place = m1.rootType q.frame place)
    (hCls : m2.classAt a.frame place = m1.classAt q.frame place)
    (hLay : m2.layoutAt a.frame place = m1.layoutAt q.frame place)
    (hLive : a.live.contains place = q.live.contains place)
    (hVV : m1.classAt q.frame place = some .virtual →
      AList.lookup a.virtualValues place = AList.lookup q.virtualValues place)
    (hZV : AList.lookup a.zeroValues place = AList.lookup q.zeroValues place)
    (hMat : AList.lookup a.materialized place = AList.lookup q.materialized place)
    (hBytes : m1.classAt q.frame place = some .materialized → m1.zeroRoot q.frame place = false →
      ∀ range, AList.lookup q.materialized place = some range →
      ∀ n al c, a.bytes.load profile.memoryTarget range.ptr n al c = q.bytes.load profile.memoryTarget range.ptr n al c)
    (ty : language.operands.Ty) (st : StorageClass) :
    m2.loadBacking a (ty := ty) ⟨⟨place, []⟩, st⟩ = m1.loadBacking q (ty := ty) ⟨⟨place, []⟩, st⟩ := by
  have hZ : m2.zeroRoot a.frame place = m1.zeroRoot q.frame place := by
    simp only [Memory.zeroRoot, hLay]
  unfold Memory.loadBacking Memory.validPlace
  rw [hCls, hRT]
  simp only [hLive]
  cases st with
  | virtual =>
    by_cases hc : m1.classAt q.frame place = some .virtual
    · simp only [hVV hc]
    · simp [hc]
  | materialized =>
    rw [hZ]
    cases hz : m1.zeroRoot q.frame place with
    | true => simp only [hZV, ite_true]
    | false =>
      simp only [Bool.false_eq_true, ↓reduceIte, Memory.loadMaterialized, Memory.rangeAt, hMat, hLay]
      cases hr : AList.lookup q.materialized place with
      | none => rfl
      | some range =>
        by_cases hc : m1.classAt q.frame place = some .materialized
        · simp [hBytes hc hz range hr]
        · simp [hc]

/-! ## `Ends` commutation -/

/- `AddressIdsDistinct` (distinct roots have distinct address identities) is defined in
`SSARenamingStateWF` and is a projection of `Memory.StateWF`. It is the one fact the commutation
needs that the two `Ends` steps do not give. -/

private theorem lookup_erase_ne {κ α : Type} [DecidableEq κ] {k q : κ} (l : AList κ α) (h : q ≠ k) :
    AList.lookup (AList.erase l k) q = AList.lookup l q := by
  rw [AList.lookup_erase]; simp [h]

private theorem erasePlaces_comm (O : Own.State) (i j : Hybrid.Place) :
    Own.erasePlaces (Own.erasePlaces O [i]) [j] = Own.erasePlaces (Own.erasePlaces O [j]) [i] := by
  simp only [Own.erasePlaces, List.filter_filter, List.map_map]
  congr 1
  · congr 1; funext x; exact Bool.and_comm _ _
  · congr 1; funext f; simp only [Function.comp, List.filter_filter]
    congr 1; congr 1; funext e; exact Bool.and_comm _ _

private theorem erasePlaces_nextPlace (O : Own.State) (ps : List Hybrid.Place) :
    (Own.erasePlaces O ps).nextPlace = O.nextPlace := rfl

private theorem erasePlaces_loans (O : Own.State) (ps : List Hybrid.Place) :
    (Own.erasePlaces O ps).loans = O.loans := rfl

theorem endedState_ownership_loans (q : MemoryRegisters language profile) (y : PlaceId) :
    (endedState q y).ownership.loans = q.ownership.loans := by
  unfold endedState; dsimp only; split <;> rfl

theorem endedState_ownership_nextPlace (q : MemoryRegisters language profile) (y : PlaceId) :
    (endedState q y).ownership.nextPlace = q.ownership.nextPlace := by
  unfold endedState; dsimp only; split <;> rfl

theorem endId_endedState {q : MemoryRegisters language profile} {x y : PlaceId} (h : x ≠ y) (B : Mem.Memory) :
    endId (endedWith q y B) x = endId q x := by
  unfold endId
  show (AList.lookup (AList.erase q.addressIds y) x).getD ⟨max q.nextAddressId (endedState q y).ownership.nextPlace⟩ = _
  rw [lookup_erase_ne _ h, endedState_ownership_nextPlace]

theorem slot_endedState {q : MemoryRegisters language profile} {x y : PlaceId} (h : x ≠ y)
    (hInj : AddressIdsDistinct q) (hB : Own.OwnIdsBounded q.ownership) :
    Own.slot (endedState q y).ownership (endId q x) = Own.slot q.ownership (endId q x) := by
  unfold endedState
  dsimp only
  cases hy : AList.lookup q.addressIds y with
  | none => rfl
  | some i =>
    dsimp only
    rw [slot_erasePlaces]
    split
    · rename_i he
      unfold endId at he
      cases hx : AList.lookup q.addressIds x with
      | some j =>
        rw [hx] at he
        exact absurd (hInj x y i (by rw [hx]; exact congrArg some he) hy) h
      | none =>
        rw [hx] at he
        unfold endId; rw [hx]
        refine (List.find?_eq_none.mpr fun s hs hBeq => ?_).symm
        have hLt := Nat.lt_of_lt_of_le (hB.1 s hs) (Nat.le_max_right q.nextAddressId _)
        rw [beq_iff_eq.mp hBeq] at hLt
        exact Nat.lt_irrefl _ hLt
    · rfl

theorem contains_erase_ne {l : List PlaceId} {x y : PlaceId} (h : x ≠ y) :
    (l.erase y).contains x = l.contains x := by
  rw [Bool.eq_iff_iff, List.contains_iff_mem, List.contains_iff_mem, List.mem_erase_of_ne h]

theorem movedOf_endedState {q : MemoryRegisters language profile} {x y : PlaceId} (h : x ≠ y) (B : Mem.Memory) :
    movedOf (endedWith q y B) x = movedOf q x := by
  unfold movedOf endedWith endedState
  dsimp only
  rw [List.filterMap_filter]
  congr 1
  funext e
  obtain ⟨o, path⟩ := e
  by_cases ho : o = x
  · subst ho; simp [h]
  · simp [ho]

/-- **`canEnd` of another root survives an end**, provided the loads of a byte-backed root read the
same bytes. -/
theorem canEnd_endedState {memory : Memory lang profile} {q : MemoryRegisters language profile} {x y : PlaceId}
    (h : x ≠ y) (hInj : AddressIdsDistinct q) (hB : Own.OwnIdsBounded q.ownership) {B : Mem.Memory}
    (hBytes : memory.classAt q.frame x = some .materialized → memory.zeroRoot q.frame x = false →
      ∀ range, AList.lookup q.materialized x = some range →
      ∀ n al c, B.load profile.memoryTarget range.ptr n al c = q.bytes.load profile.memoryTarget range.ptr n al c) :
    memory.canEnd (endedWith q y B) x = memory.canEnd q x := by
  have hId := endId_endedState (q := q) h B
  apply canEnd_congr (a := endedWith q y B) (q := q) rfl rfl rfl rfl hId
  · exact slot_endedState h hInj hB
  · exact endedState_ownership_loans q y
  · exact contains_erase_ne h
  · exact movedOf_endedState h B
  · intro ty st
    exact loadBacking_root_congr (a := endedWith q y B) (q := q) rfl rfl rfl (contains_erase_ne h) (fun _ => lookup_erase_ne _ h) (lookup_erase_ne _ h)
      (lookup_erase_ne _ h) hBytes ty st

theorem endedWith_comm {q : MemoryRegisters language profile} {p r : PlaceId} (h : p ≠ r)
    (B1 B2 B : Mem.Memory) :
    endedWith (endedWith q p B1) r B = endedWith (endedWith q r B2) p B := by
  have hrp : r ≠ p := fun e => h e.symm
  unfold endedWith endedState
  dsimp only
  rw [lookup_erase_ne _ hrp, lookup_erase_ne _ h, List.erase_comm p r, List.erase_comm p r,
    alist_erase_comm q.zeroValues, alist_erase_comm q.virtualValues, alist_erase_comm q.materialized,
    alist_erase_comm q.addressIds, List.filter_filter, List.filter_filter]
  have hOwn : (match AList.lookup q.addressIds r with
      | none => match AList.lookup q.addressIds p with
        | none => q.ownership
        | some id => Own.erasePlaces q.ownership [id]
      | some id => Own.erasePlaces (match AList.lookup q.addressIds p with
        | none => q.ownership
        | some id => Own.erasePlaces q.ownership [id]) [id]) =
      (match AList.lookup q.addressIds p with
      | none => match AList.lookup q.addressIds r with
        | none => q.ownership
        | some id => Own.erasePlaces q.ownership [id]
      | some id => Own.erasePlaces (match AList.lookup q.addressIds r with
        | none => q.ownership
        | some id => Own.erasePlaces q.ownership [id]) [id]) := by
    cases AList.lookup q.addressIds r <;> cases AList.lookup q.addressIds p <;> simp [erasePlaces_comm]
  rw [hOwn]
  congr 2
  congr 1
  funext e
  exact Bool.and_comm _ _

theorem zeroRoot_of_layout {memory : Memory lang profile} {fn : FnId} {x : PlaceId} {l : Layout}
    (hl : memory.layoutAt fn x = some l) (hz : l.size = 0) : memory.zeroRoot fn x = true := by
  simp [Memory.zeroRoot, hl, hz]

/-- **`Ends` on distinct roots commute.** Ending `p` then `r` reaches the same state as ending `r`
then `p`. -/
theorem Ends.comm {memory : Memory lang profile} {q a b : MemoryRegisters language profile} {p r : PlaceId}
    (hne : p ≠ r) (hInj : AddressIdsDistinct q) (hB : Own.OwnIdsBounded q.ownership)
    (h1 : memory.Ends q p a) (h2 : memory.Ends a r b) :
    ∃ a', memory.Ends q r a' ∧ memory.Ends a' p b := by
  have hrp : r ≠ p := fun e => hne e.symm
  obtain ⟨⟨hpL, hpC⟩, Bp, hBp, rfl⟩ := ends_iff.mp h1
  obtain ⟨⟨hrL, hrC⟩, Br, hBr, rfl⟩ := ends_iff.mp h2
  have hrL' : r ∈ q.live := List.mem_of_mem_erase hrL
  have hMatR : AList.lookup (endedWith q p Bp).materialized r = AList.lookup q.materialized r :=
    lookup_erase_ne _ hrp
  -- the bytes after ending `r` first, and the release facts
  have hBytes : ∃ Br', EndsBytes memory q r Br' ∧ EndsBytes memory (endedWith q r Br') p Br ∧
      (memory.classAt q.frame r = some .materialized → memory.zeroRoot q.frame r = false →
        ∀ range, AList.lookup q.materialized r = some range →
        ∀ n al c, Bp.load profile.memoryTarget range.ptr n al c = q.bytes.load profile.memoryTarget range.ptr n al c) ∧
      (memory.classAt q.frame p = some .materialized → memory.zeroRoot q.frame p = false →
        ∀ range, AList.lookup q.materialized p = some range →
        ∀ n al c, Br'.load profile.memoryTarget range.ptr n al c = q.bytes.load profile.memoryTarget range.ptr n al c) := by
    have hMatP' : ∀ B', AList.lookup (endedWith q r B').materialized p = AList.lookup q.materialized p :=
      fun _ => lookup_erase_ne _ hne
    rcases hBp with ⟨hpv, rfl⟩ | ⟨hpm, ⟨hpz, rfl⟩ | ⟨rp, bp, hrp', hpp, hfp⟩⟩
    · -- `p` releases no bytes
      refine ⟨Br, ?_, .inl ⟨hpv, rfl⟩, fun _ _ _ _ _ _ _ => rfl,
        fun (hm : memory.classAt q.frame p = some .materialized) => (by rw [hpv] at hm; cases hm)⟩
      rcases hBr with ⟨hrv, e⟩ | ⟨hrm, ⟨hrz, e⟩ | ⟨rr, br, hrr, hpr, hfr⟩⟩
      · exact .inl ⟨hrv, e⟩
      · exact .inr ⟨hrm, .inl ⟨hrz, e⟩⟩
      · exact .inr ⟨hrm, .inr ⟨rr, br, hMatR ▸ hrr, hpr, hfr⟩⟩
    · refine ⟨Br, ?_, .inr ⟨hpm, .inl ⟨hpz, rfl⟩⟩, fun _ _ _ _ _ _ _ => rfl, fun _ hz => ?_⟩
      · rcases hBr with ⟨hrv, e⟩ | ⟨hrm, ⟨hrz, e⟩ | ⟨rr, br, hrr, hpr, hfr⟩⟩
        · exact .inl ⟨hrv, e⟩
        · exact .inr ⟨hrm, .inl ⟨hrz, e⟩⟩
        · exact .inr ⟨hrm, .inr ⟨rr, br, hMatR ▸ hrr, hpr, hfr⟩⟩
      · obtain ⟨l, hl, hl0⟩ := hpz
        rw [zeroRoot_of_layout (fn := q.frame) hl hl0] at hz; cases hz
    · -- `p` releases block `bp`
      rcases hBr with ⟨hrv, e⟩ | ⟨hrm, ⟨hrz, e⟩ | ⟨rr, br, hrr, hpr, hfr⟩⟩
      · subst e
        refine ⟨q.bytes, .inl ⟨hrv, rfl⟩, .inr ⟨hpm, .inr ⟨rp, bp, (hMatP' _).trans hrp', hpp, hfp⟩⟩,
          fun (hm : memory.classAt q.frame r = some .materialized) => (by
            rw [show memory.classAt q.frame r = _ from hrv] at hm; cases hm),
          fun _ _ _ _ _ _ _ => rfl⟩
      · subst e
        refine ⟨q.bytes, .inr ⟨hrm, .inl ⟨hrz, rfl⟩⟩, .inr ⟨hpm, .inr ⟨rp, bp, (hMatP' _).trans hrp', hpp, hfp⟩⟩,
          fun _ hz => ?_, fun _ _ _ _ _ _ _ => rfl⟩
        obtain ⟨l, hl, hl0⟩ := hrz
        rw [zeroRoot_of_layout (fn := q.frame) hl hl0] at hz; cases hz
      · have hbr : br ≠ bp := free_free_ne hfp hfr
        obtain ⟨m2, hf2, hf21⟩ := free_comm hfp hfr
        refine ⟨m2, .inr ⟨hrm, .inr ⟨rr, br, hMatR ▸ hrr, hpr, hf2⟩⟩,
          .inr ⟨hpm, .inr ⟨rp, bp, (hMatP' _).trans hrp', hpp, hf21⟩⟩, ?_, ?_⟩
        · intro _ _ range hrange n al c
          rw [← hMatR, hrr] at hrange
          cases hrange
          exact free_load_eq hfp (by rw [hpr]; exact fun e => hbr (Option.some.inj e)) n al c
        · intro _ _ range hrange n al c
          rw [hrp'] at hrange
          cases hrange
          exact free_load_eq hf2 (by rw [hpp]; exact fun e => hbr (Option.some.inj e).symm) n al c
  obtain ⟨Br', hBr', hBp', hLoadR, hLoadP⟩ := hBytes
  have hCanR : memory.canEnd q r = true := by
    rw [← canEnd_endedState hrp hInj hB hLoadR]; exact hrC
  have hCanP : memory.canEnd (endedWith q r Br') p = true := by
    rw [canEnd_endedState hne hInj hB hLoadP]; exact hpC
  refine ⟨endedWith q r Br', ends_iff.mpr ⟨⟨hrL', hCanR⟩, Br', hBr', rfl⟩,
    ends_iff.mpr ⟨⟨(List.mem_erase_of_ne hne).mpr hpL, hCanP⟩, Br, hBp', endedWith_comm hne Bp Br' Br⟩⟩

theorem Ends.addressIdsDistinct {memory : Memory lang profile} {q a : MemoryRegisters language profile}
    {p : PlaceId} (h : memory.Ends q p a) (hInj : AddressIdsDistinct q) : AddressIdsDistinct a := by
  obtain ⟨-, B, -, rfl⟩ := ends_iff.mp h
  intro x y i hx hy
  show x = y
  change AList.lookup (AList.erase q.addressIds p) x = some i at hx
  change AList.lookup (AList.erase q.addressIds p) y = some i at hy
  rw [AList.lookup_erase] at hx hy
  split at hx
  · cases hx
  · split at hy
    · cases hy
    · exact hInj x y i hx hy

theorem Ends.ownBounded {memory : Memory lang profile} {q a : MemoryRegisters language profile}
    {p : PlaceId} (h : memory.Ends q p a) (hB : Own.OwnIdsBounded q.ownership) : Own.OwnIdsBounded a.ownership := by
  obtain ⟨-, B, -, rfl⟩ := ends_iff.mp h
  show Own.OwnIdsBounded (endedState q p).ownership
  unfold endedState
  dsimp only
  split
  · exact hB
  · exact ⟨fun x hx => hB.1 x (List.mem_filter.mp hx).1, hB.2⟩

/-- **Pulling a root forward.** A successful `EndLocals` can end any of its roots first. -/
theorem EndLocals.pull {memory : Memory lang profile} {L : List PlaceId} {q e : MemoryRegisters language profile}
    (h : memory.EndLocals L q e) {r : PlaceId} (hr : r ∈ L) (hInj : AddressIdsDistinct q)
    (hB : Own.OwnIdsBounded q.ownership) :
    ∃ a, memory.Ends q r a ∧ memory.EndLocals (L.erase r) a e := by
  induction h with
  | nil => cases hr
  | @cons p rest s a1 fin hEnd hRest ih =>
    by_cases hpr : p = r
    · subst hpr
      exact ⟨a1, hEnd, by rw [List.erase_cons_head]; exact hRest⟩
    · have hr' : r ∈ rest := (List.mem_cons.mp hr).resolve_left (fun e => hpr e.symm)
      obtain ⟨a2, hE2, hR2⟩ := ih hr' (Ends.addressIdsDistinct hEnd hInj) (Ends.ownBounded hEnd hB)
      obtain ⟨a', hE', hE''⟩ := Ends.comm hpr hInj hB hEnd hE2
      refine ⟨a', hE', ?_⟩
      rw [List.erase_cons_tail (by simpa using fun e => hpr e)]
      exact .cons hE'' hR2

/-! ### `Memory.StateWF` under lifetime ends -/

private theorem lookup_erase_some {κ α : Type} [DecidableEq κ] {l : AList κ α} {k x : κ} {i : α}
    (h : AList.lookup (AList.erase l k) x = some i) : AList.lookup l x = some i := by
  rw [AList.lookup_erase] at h
  split at h
  · cases h
  · exact h

theorem _root_.Concrete.Interfaces.Memory.StateWF.ends {memory : Memory lang profile}
    {s s' : MemoryRegisters language profile} {root : PlaceId}
    (h : memory.StateWF s) (hE : memory.Ends s root s') : memory.StateWF s' := by
  have hO := Ends.ownBounded hE h.ownBounded
  have hC := (h.core.ends hE).current
  obtain ⟨-, B, -, rfl⟩ := ends_iff.mp hE
  refine h.of_frame (h.current.transport rfl hC
    (h.current.initNodup.erase _) (fun x hx => ?_)
    (fun e he => .inl (alist_mem_erase_of_mem he)) (fun _ _ hx => lookup_erase_some hx)
    (fun e he => .inl ((List.mem_filter.mp he).1))
    (fun r v hm => .inl ⟨v, alist_mem_erase_of_mem hm⟩) (Nat.le_refl _)) hO
  have hne : x ≠ root := fun e => by
    subst e; exact cf_nodup_not_mem_erase h.current.initNodup hx
  exact (cf_mem_erase_of_ne hne).mpr (h.current.initLive x (List.mem_of_mem_erase hx))

theorem ends_next {memory : Memory lang profile} {s s' : MemoryRegisters language profile}
    {root : PlaceId} (hE : memory.Ends s root s') : s'.nextAddressId = s.nextAddressId := by
  obtain ⟨-, B, -, rfl⟩ := ends_iff.mp hE
  rfl

theorem _root_.Concrete.Interfaces.Memory.StateWF.endLocals {memory : Memory lang profile}
    {L : List PlaceId} {s s' : MemoryRegisters language profile}
    (h : memory.StateWF s) (hE : memory.EndLocals L s s') :
    memory.StateWF s' ∧ s'.nextAddressId = s.nextAddressId := by
  induction hE with
  | nil => exact ⟨h, rfl⟩
  | cons hEnd _ ih =>
    obtain ⟨hw, hn⟩ := ih (h.ends hEnd)
    exact ⟨hw, hn.trans (ends_next hEnd)⟩

end EndsParts

/-! ## The two `EndLocals` runs -/

section EndsCross

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

theorem alist_erase_of_absent {κ α : Type} [DecidableEq κ] {k : κ} :
    ∀ {l : AList κ α}, (∀ v, (k, v) ∉ l) → AList.erase l k = l
  | [], _ => rfl
  | (k', v') :: l, h => by
    have hk : k' ≠ k := fun e => h v' (by rw [e]; exact List.mem_cons_self)
    simp only [AList.erase, hk, ↓reduceIte]
    rw [alist_erase_of_absent (fun v hv => h v (List.mem_cons_of_mem _ hv))]

theorem alist_absent_of_lookup {κ α : Type} [DecidableEq κ] {k : κ} {l : AList κ α}
    (h : AList.lookup l k = none) : ∀ v, (k, v) ∉ l := fun v hv => by
  obtain ⟨b, hb⟩ := AList.lookup_isSome_of_mem hv
  rw [h] at hb; cases hb

/-- **The materialized agreement**: the shared fields and the materialized tables are equal, and
the materialized roots are live and initialized on both sides alike. It is the part of the state
relation a materialized `Ends` needs and keeps (`MatRel.ends_mat`); both the `EndLocals` relation
(`EndRel`) and the instruction-level `StateRel` (`StateRel.toMatRel`) contain it. Each field
relates the two states; the lemmas over it take the unary facts from `StateWF` of each side. -/
structure MatRel (mem : Memory lang profile) (q q' : MemoryRegisters language profile) : Prop where
  frameEq : q'.frame = q.frame
  bytesEq : q'.bytes = q.bytes
  ownershipEq : q'.ownership = q.ownership
  nextAddressIdEq : q'.nextAddressId = q.nextAddressId
  effectsEq : q'.effects = q.effects
  materializedEq : q'.materialized = q.materialized
  addressIdsEq : q'.addressIds = q.addressIds
  zeroValuesEq : q'.zeroValues = q.zeroValues
  movedFieldsEq : q'.movedFields = q.movedFields
  matLiveAgree : ∀ p, mem.classAt q.frame p = some .materialized → (p ∈ q'.live ↔ p ∈ q.live)
  matInitAgree : ∀ p, mem.classAt q.frame p = some .materialized → (p ∈ q'.initialized ↔ p ∈ q.initialized)

/-- **The relation the two `EndLocals` runs keep**: the materialized agreement, and every other
live entry of the register view is a register that can always end. -/
structure EndRel (mem : Memory lang profile) (rv : SpikeRegView lang profile) (base : Nat)
    (q q' : MemoryRegisters language profile) : Prop extends MatRel mem q q' where
  regLive : ∀ p ∈ q'.live, mem.classAt q.frame p = some .materialized ∨
    (rv.metaView.classAt q'.frame p = some .virtual ∧ base ≤ p.id ∧
      ∃ ty, rv.metaView.rootType q'.frame p = some ty ∧ (p ∉ q'.initialized ∨ language.operands.isCopy ty = true))

/-- **A materialized root can end on both sides alike**: its type, class, mutability, identity,
ownership slot, initialization, moved fields and backing bytes agree. -/
theorem MatRel.canEnd_mat {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hHdr : HeaderAgree mem ssa) {base : Nat}
    {q q' : MemoryRegisters language profile} (hE : MatRel mem q q')
    (hCompat : FrameCompat mem ssa q.frame base) {r : PlaceId}
    (hMat : mem.classAt q.frame r = some .materialized) :
    ssa.regView.metaView.canEnd q' r = mem.canEnd q r := by
  have hF := hE.frameEq
  have hCls' : ssa.regView.metaView.classAt q'.frame r = some .materialized := by rw [hF]; exact hCompat.matClass r hMat
  have hLay : ssa.regView.metaView.layoutAt q'.frame r = mem.layoutAt q.frame r := by rw [hF]; exact hCompat.matLayout r hMat
  apply canEnd_congr (by rw [hF]; exact hCompat.matRootType r hMat) (by rw [hCls', hMat])
    hHdr.viewDeclsEq (by rw [hF]; exact hCompat.matMutable r hMat)
    (by unfold endId; rw [hE.addressIdsEq, hE.nextAddressIdEq, hE.ownershipEq])
    (by rw [hE.ownershipEq]) (by rw [hE.ownershipEq])
    (contains_agree (hE.matInitAgree r hMat))
    (by unfold movedOf; rw [hE.movedFieldsEq])
  intro ty st
  exact loadBacking_root_congr (by rw [hF]; exact hCompat.matRootType r hMat) (by rw [hCls', hMat]) hLay
    (contains_agree (hE.matLiveAgree r hMat)) (fun hv => by rw [hMat] at hv; cases hv)
    (by rw [hE.zeroValuesEq]) (by rw [hE.materializedEq])
    (fun _ _ _ _ _ _ _ => by rw [hE.bytesEq]) ty st

/-- **Every register-view live root can end** when every `Memory` live root can: materialized
roots by `canEnd_mat`, registers by `regLive` (dead or `Copy`). -/
theorem EndRel.all_canEnd {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hHdr : HeaderAgree mem ssa) {base : Nat}
    {q q' : MemoryRegisters language profile} (hE : EndRel mem ssa.regView base q q')
    (hWF' : ssa.regView.metaView.StateWF q')
    (hCompat : FrameCompat mem ssa q.frame base) (h : q.live.all (mem.canEnd q) = true) :
    q'.live.all (ssa.regView.metaView.canEnd q') = true := by
  rw [List.all_eq_true] at h ⊢
  intro p hp
  rcases hE.regLive p hp with hMat | ⟨hv, -, ty, hTy, hOk⟩
  · rw [hE.toMatRel.canEnd_mat hHdr hCompat hMat]
    exact h p ((hE.matLiveAgree p hMat).mp hp)
  · exact canEnd_uninitialized_or_copy_virtual_true hTy (hWF'.current.noVirtAddr p hv)
      hWF'.ownBounded hOk

/-- **A materialized root ends on both sides alike**, at the same released bytes: the source's
`Ends` at bytes `B` is matched by the register view's at `B`, and the two ended states keep the
materialized agreement. -/
theorem MatRel.ends_mat {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hHdr : HeaderAgree mem ssa) {base : Nat}
    {q q' a : MemoryRegisters language profile} (hCompat : FrameCompat mem ssa q.frame base)
    (hE : MatRel mem q q') (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q') {r : PlaceId}
    (hMat : mem.classAt q.frame r = some .materialized) (h : mem.Ends q r a) :
    ∃ B, a = endedWith q r B ∧ ssa.regView.metaView.Ends q' r (endedWith q' r B) ∧
      MatRel mem a (endedWith q' r B) := by
  obtain ⟨⟨hL, hC⟩, B, hB, rfl⟩ := ends_iff.mp h
  have hF := hE.frameEq
  have hCls' : ssa.regView.metaView.classAt q'.frame r = some .materialized := by rw [hF]; exact hCompat.matClass r hMat
  have hLay : ssa.regView.metaView.layoutAt q'.frame r = mem.layoutAt q.frame r := by rw [hF]; exact hCompat.matLayout r hMat
  have hCan : ssa.regView.metaView.canEnd q' r = mem.canEnd q r := hE.canEnd_mat hHdr hCompat hMat
  have hB' : EndsBytes ssa.regView.metaView q' r B := by
    rcases hB with ⟨hv, _⟩ | ⟨_, ⟨⟨l, hl, hl0⟩, e⟩ | ⟨rr, br, hrr, hpr, hfr⟩⟩
    · rw [hMat] at hv; cases hv
    · exact .inr ⟨hCls', .inl ⟨⟨l, hLay ▸ hl, hl0⟩, by rw [e, hE.bytesEq]⟩⟩
    · exact .inr ⟨hCls', .inr ⟨rr, br, by rw [hE.materializedEq]; exact hrr, hpr, by rw [hE.bytesEq]; exact hfr⟩⟩
  refine ⟨B, rfl, ends_iff.mpr ⟨⟨(hE.matLiveAgree r hMat).mpr hL, hCan ▸ hC⟩, B, hB', rfl⟩, ?_⟩
  have hO : (endedWith q' r B).ownership = (endedWith q r B).ownership := by
    show (endedState q' r).ownership = (endedState q r).ownership
    unfold endedState; dsimp only; rw [hE.addressIdsEq, hE.ownershipEq]
  exact {
    frameEq := hF
    bytesEq := rfl
    ownershipEq := hO
    nextAddressIdEq := hE.nextAddressIdEq
    effectsEq := hE.effectsEq
    materializedEq := by show AList.erase q'.materialized r = AList.erase q.materialized r; rw [hE.materializedEq]
    addressIdsEq := by show AList.erase q'.addressIds r = AList.erase q.addressIds r; rw [hE.addressIdsEq]
    zeroValuesEq := by show AList.erase q'.zeroValues r = AList.erase q.zeroValues r; rw [hE.zeroValuesEq]
    movedFieldsEq := by
      show q'.movedFields.filter _ = q.movedFields.filter _; rw [hE.movedFieldsEq]
    matLiveAgree := fun p hp => by
      show p ∈ q'.live.erase r ↔ p ∈ q.live.erase r
      rw [List.Nodup.mem_erase_iff hWF'.current.liveNodup, List.Nodup.mem_erase_iff hWF.current.liveNodup, hE.matLiveAgree p hp]
    matInitAgree := fun p hp => by
      show p ∈ q'.initialized.erase r ↔ p ∈ q.initialized.erase r
      rw [List.Nodup.mem_erase_iff hWF'.current.initNodup, List.Nodup.mem_erase_iff hWF.current.initNodup, hE.matInitAgree p hp] }

/-- **A materialized root ends on both sides alike**, keeping `EndRel` (`MatRel.ends_mat`, and the
registers the register view keeps live are the same ones, minus nothing). -/
theorem EndRel.ends_mat {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hHdr : HeaderAgree mem ssa) {base : Nat}
    {q q' a : MemoryRegisters language profile} (hCompat : FrameCompat mem ssa q.frame base)
    (hE : EndRel mem ssa.regView base q q') (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q') {r : PlaceId} (hMat : mem.classAt q.frame r = some .materialized)
    (h : mem.Ends q r a) :
    ∃ a', ssa.regView.metaView.Ends q' r a' ∧ EndRel mem ssa.regView base a a' ∧
      a'.callers = q'.callers ∧ a'.resourceExhausted = q'.resourceExhausted := by
  obtain ⟨B, rfl, hEnd', hM⟩ := hE.toMatRel.ends_mat hHdr hCompat hWF hWF' hMat h
  refine ⟨endedWith q' r B, hEnd', { hM with regLive := fun p hp => ?_ }, rfl, rfl⟩
  have hF : (endedWith q r B).frame = q.frame := rfl
  rw [hF]
  rcases hE.regLive p (List.mem_of_mem_erase hp) with h1 | ⟨h1, h2, ty, h3, h4⟩
  · exact .inl h1
  · refine .inr ⟨h1, h2, ty, h3, ?_⟩
    rcases h4 with h4 | h4
    · exact .inl fun hm => h4 (List.mem_of_mem_erase hm)
    · exact .inr h4

/-- **A register ends on the register view alone**, keeping `EndRel`. -/
theorem EndRel.ends_reg {mem : Memory lang profile} {ssa : SpikeSSA lang profile} {base : Nat}
    {q q' : MemoryRegisters language profile} (hCompat : FrameCompat mem ssa q.frame base)
    (hE : EndRel mem ssa.regView base q q') (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q') {v : PlaceId} (hvL : v ∈ q'.live)
    (hv : ssa.regView.metaView.classAt q'.frame v = some .virtual) (hBase : base ≤ v.id)
    {ty : language.operands.Ty} (hTy : ssa.regView.metaView.rootType q'.frame v = some ty)
    (hOk : v ∉ q'.initialized ∨ language.operands.isCopy ty = true) :
    ∃ a', ssa.regView.metaView.Ends q' v a' ∧ EndRel mem ssa.regView base q a' ∧ a'.live = q'.live.erase v ∧
      a'.callers = q'.callers ∧ a'.resourceExhausted = q'.resourceExhausted := by
  have hNoAddr := hWF'.current.noVirtAddr v hv
  have hCan := canEnd_uninitialized_or_copy_virtual_true (memory := ssa.regView.metaView) hTy hNoAddr
    hWF'.ownBounded hOk
  have hNotMat : ∀ p, mem.classAt q.frame p = some .materialized → p ≠ v := fun p hp e => by
    have := hCompat.matBelowBase p hp
    rw [e] at this; omega
  refine ⟨endedWith q' v q'.bytes, ends_iff.mpr ⟨⟨hvL, hCan⟩, q'.bytes, .inl ⟨hv, rfl⟩, rfl⟩, ?_, rfl, rfl, rfl⟩
  have hMatE : AList.erase q'.materialized v = q.materialized := by
    rw [hE.materializedEq]
    exact alist_erase_of_absent fun val hm => hNotMat v (hWF.current.matKeysMat _ hm) rfl
  have hAddrE : AList.erase q'.addressIds v = q.addressIds := by
    rw [alist_erase_of_absent (alist_absent_of_lookup hNoAddr), hE.addressIdsEq]
  have hZeroE : AList.erase q'.zeroValues v = q.zeroValues := by
    rw [alist_erase_of_absent (fun val hm => hWF'.current.noVirtZero v val hm hv), hE.zeroValuesEq]
  have hMovE : q'.movedFields.filter (fun (owner, _) => owner != v) = q.movedFields := by
    rw [List.filter_eq_self.mpr, hE.movedFieldsEq]
    intro e he
    obtain ⟨o, path⟩ := e
    have : o ≠ v := fun eo => hWF'.current.noVirtMoved v path hv (eo ▸ he)
    simpa using this
  have hO : (endedWith q' v q'.bytes).ownership = q.ownership := by
    show (endedState q' v).ownership = _
    unfold endedState; dsimp only; rw [hNoAddr]; exact hE.ownershipEq
  exact {
    frameEq := hE.frameEq
    bytesEq := hE.bytesEq
    ownershipEq := hO
    nextAddressIdEq := hE.nextAddressIdEq
    effectsEq := hE.effectsEq
    materializedEq := hMatE
    addressIdsEq := hAddrE
    zeroValuesEq := hZeroE
    movedFieldsEq := hMovE
    matLiveAgree := fun p hp => by
      show p ∈ q'.live.erase v ↔ _
      rw [List.mem_erase_of_ne (hNotMat p hp)]; exact hE.matLiveAgree p hp
    matInitAgree := fun p hp => by
      show p ∈ q'.initialized.erase v ↔ _
      rw [List.mem_erase_of_ne (hNotMat p hp)]; exact hE.matInitAgree p hp
    regLive := fun p hp => by
      rcases hE.regLive p (List.mem_of_mem_erase hp) with h1 | ⟨h1, h2, ty, h3, h4⟩
      · exact .inl h1
      · refine .inr ⟨h1, h2, ty, h3, ?_⟩
        rcases h4 with h4 | h4
        · exact .inl fun hm => h4 (List.mem_of_mem_erase hm)
        · exact .inr h4 }

/-- **`Memory`'s ends of virtual roots change no shared field.** -/
theorem endLocals_virtual_shared {mem : Memory lang profile} {L : List PlaceId}
    {q e : MemoryRegisters language profile} (h : mem.EndLocals L q e)
    (hV : ∀ p ∈ L, mem.classAt q.frame p ≠ some .materialized)
    (hNA : NoVirtualAddressIdsF mem q.toMemoryFrame) :
    e.bytes = q.bytes ∧ e.ownership = q.ownership ∧ e.nextAddressId = q.nextAddressId := by
  induction h with
  | nil => exact ⟨rfl, rfl, rfl⟩
  | @cons p rest s a fin hEnd _ ih =>
    obtain ⟨-, B, hB, rfl⟩ := ends_iff.mp hEnd
    have hpv : mem.classAt s.frame p = some .virtual ∧ B = s.bytes := by
      rcases hB with hB | ⟨hm, _⟩
      · exact hB
      · exact absurd hm (hV p List.mem_cons_self)
    have hNA' : NoVirtualAddressIdsF mem (endedWith s p B).toMemoryFrame := fun x hx => by
      show AList.lookup (AList.erase s.addressIds p) x = none
      rw [AList.lookup_erase]; split
      · rfl
      · exact hNA x hx
    obtain ⟨h1, h2, h3⟩ := ih (fun x hx => hV x (List.mem_cons_of_mem _ hx)) hNA'
    refine ⟨h1.trans hpv.2, h2.trans ?_, h3⟩
    show (endedState s p).ownership = s.ownership
    unfold endedState; dsimp only; rw [hNA p hpv.1]

/-- **The register view's `EndLocals`.** Under `EndRel`, when `Memory` ends its live roots, the
register view ends its own live roots, reaching the same bytes, ownership and address counter.
A register ends on its own; a materialized root is pulled forward in `Memory`'s run
(`EndLocals.pull`, by `Ends.comm`) and ended on both sides. -/
theorem endLocals_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hHdr : HeaderAgree mem ssa) {base : Nat} :
    ∀ (L' : List PlaceId) {q q' e : MemoryRegisters language profile},
      FrameCompat mem ssa q.frame base → q'.live = L' → EndRel mem ssa.regView base q q' →
      mem.StateWF q → ssa.regView.metaView.StateWF q' →
      mem.EndLocals q.live q e →
      ∃ e', ssa.regView.metaView.EndLocals q'.live q' e' ∧ e'.bytes = e.bytes ∧ e'.ownership = e.ownership ∧
        e'.nextAddressId = e.nextAddressId
  | [], q, q', e, _, hL', hE, hWF, _, hM => by
    have hV : ∀ p ∈ q.live, mem.classAt q.frame p ≠ some .materialized := fun p hp hm => by
      have := (hE.matLiveAgree p hm).mpr hp
      rw [hL'] at this; cases this
    obtain ⟨h1, h2, h3⟩ := endLocals_virtual_shared hM hV hWF.current.noVirtAddr
    refine ⟨q', by rw [hL']; exact .nil q', ?_, ?_, ?_⟩
    · rw [h1, hE.bytesEq]
    · rw [h2, hE.ownershipEq]
    · rw [h3, hE.nextAddressIdEq]
  | x :: rest, q, q', e, hCompat, hL', hE, hWF, hWF', hM => by
    have hxL : x ∈ q'.live := by rw [hL']; exact List.mem_cons_self
    have hEr : q'.live.erase x = rest := by rw [hL', List.erase_cons_head]
    rcases hE.regLive x hxL with hMat | ⟨hv, hBase, ty, hTy, hOk⟩
    · obtain ⟨a, hEa, hRa⟩ := EndLocals.pull hM ((hE.matLiveAgree x hMat).mp hxL) hWF.current.addrDistinct hWF.ownBounded
      obtain ⟨a', hEa', hE', -, -⟩ := hE.ends_mat hHdr hCompat hWF hWF' hMat hEa
      have hFa : a.frame = q.frame := by obtain ⟨-, B, -, rfl⟩ := ends_iff.mp hEa; rfl
      have hLa : a.live = q.live.erase x := by obtain ⟨-, B, -, rfl⟩ := ends_iff.mp hEa; rfl
      have hLa' : a'.live = rest := by obtain ⟨-, B, -, rfl⟩ := ends_iff.mp hEa'; exact hEr
      obtain ⟨e', hR', h1, h2, h3⟩ := endLocals_progress hHdr rest (hFa ▸ hCompat) hLa' hE' (hWF.ends hEa) (hWF'.ends hEa')
        (hLa ▸ hRa)
      exact ⟨e', by rw [hL']; exact .cons hEa' (hLa' ▸ hR'), h1, h2, h3⟩
    · obtain ⟨a', hEa', hE', hLa', -, -⟩ := hE.ends_reg hCompat hWF hWF' hxL hv hBase hTy hOk
      obtain ⟨e', hR', h1, h2, h3⟩ := endLocals_progress hHdr rest hCompat (hLa'.trans hEr) hE' hWF (hWF'.ends hEa') hM
      exact ⟨e', by rw [hL']; exact .cons hEa' ((hLa'.trans hEr) ▸ hR'), h1, h2, h3⟩

/-- **`EndRel` at a return**, from `StateRel` with no pending loads; the register view's virtual
roots are typed (`SpikeSSA.regView_virtTyped`). Because `Memory`'s `EndLocals` succeeds, it has no initialized linear virtual root (such a root cannot end), so by
`linearOwned` the register view has no initialized linear register: every register can end. -/
theorem EndRel.of_stateRel_noLin {mem : Memory lang profile} {ssa : SpikeSSA lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem ssa.regView base rho [] q q')
    (hNoLin : ∀ x ty, mem.classAt q.frame x = some .virtual → mem.rootType q.frame x = some ty →
      language.operands.isCopy ty = false → x ∉ q.initialized) :
    EndRel mem ssa.regView base q q' :=
  {
    frameEq := hRel.frameEq
    bytesEq := hRel.bytesEq
    ownershipEq := hRel.ownershipEq
    nextAddressIdEq := hRel.nextAddressIdEq
    effectsEq := hRel.effectsEq
    materializedEq := hRel.materializedEq
    addressIdsEq := hRel.addressIdsEq
    zeroValuesEq := hRel.zeroValuesEq
    movedFieldsEq := hRel.movedFieldsEq
    matLiveAgree := hRel.matLiveAgree
    matInitAgree := hRel.matInitAgree
    regLive := fun p hp => by
      rcases hRel.regLiveValid p hp with ⟨h1, -⟩ | ⟨hB, hV⟩
      · exact .inl h1
      · obtain ⟨ty, hTy⟩ := SpikeSSA.regView_virtTyped (ssa := ssa) q.frame p (by rw [← hRel.frameEq]; exact hV)
        rw [← hRel.frameEq] at hTy
        refine .inr ⟨hV, hB, ty, hTy, ?_⟩
        cases hC : language.operands.isCopy ty with
        | true => exact .inr rfl
        | false =>
          refine .inl fun hI => ?_
          have hp' : (⟨base + (p.id - base)⟩ : PlaceId) = p := by
            cases p; simp only [PlaceId.mk.injEq]; simp only at hB; omega
          rw [← hp'] at hTy hI
          rcases hRel.linearOwned (p.id - base) ty hTy hC hI with ⟨_, hpd⟩ | ⟨x, hxC, hxT, hxI, -⟩
          · cases hpd
          · exact hNoLin x ty hxC hxT hC hxI }

/-- **The ends relation before a successful `EndLocals`**: no initialized linear virtual root
survives to the return (`EndLocals` would have to end it). -/
theorem EndRel.of_stateRel {mem : Memory lang profile} {ssa : SpikeSSA lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {q q' e : MemoryRegisters language profile}
    (hRel : StateRel mem ssa.regView base rho [] q q')
    (hWF : mem.StateWF q)
    (hM : mem.EndLocals q.live q e) :
    EndRel mem ssa.regView base q q' :=
  EndRel.of_stateRel_noLin hRel fun x ty hC hT hL hI => by
    obtain ⟨a, hEa, -⟩ := EndLocals.pull hM (hWF.current.initLive x hI) hWF.current.addrDistinct hWF.ownBounded
    exact ends_initialized_linear_virtual_impossible hT hL hI (fun path => hWF.current.noVirtMoved x path hC)
      (hWF.current.noVirtAddr x hC) hWF.ownBounded hEa

/-- **The ends relation when every live root can end** (the top-level return observation): no
initialized linear virtual root is live (`canEnd` refuses it). -/
theorem EndRel.of_stateRel_canEnd {mem : Memory lang profile} {ssa : SpikeSSA lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem ssa.regView base rho [] q q')
    (hWF : mem.StateWF q)
    (hAll : q.live.all (mem.canEnd q) = true) :
    EndRel mem ssa.regView base q q' :=
  EndRel.of_stateRel_noLin hRel fun x ty hC hT hL hI => by
    have hCan := List.all_eq_true.mp hAll x (hWF.current.initLive x hI)
    rw [canEnd_initialized_linear_virtual_false hT hL hI (fun path => hWF.current.noVirtMoved x path hC)
      (hWF.current.noVirtAddr x hC) hWF.ownBounded] at hCan
    cases hCan

end EndsCross

/-! ## The return step -/

section ReturnStep

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- The program-level `Memory` step at the end of a block is the terminator's control step. -/
theorem Memory.step_ctrl {mem : Memory lang profile} {q n : MemoryRegisters language profile}
    {mBlk : MemoryBlock lang} (hBlk : blockOf mem q.frame q.block = some mBlk)
    (hPC : q.instruction = mBlk.body.length) (hStep : mem.Step q n) (hNX : n.resourceExhausted = false) :
    q.resourceExhausted = false ∧ mem.ControlStep q n mBlk.ending false := by
  unfold Memory.Step at hStep
  cases hQ : q.resourceExhausted
  · rw [hQ, hNX] at hStep
    simp only [Bool.false_eq_true, ↓reduceIte] at hStep
    obtain ⟨blk, hB, hM⟩ := hStep
    rw [blockAt_eq_blockOf, hBlk] at hB
    cases Option.some.inj hB
    rw [hPC, List.getElem?_eq_none (Nat.le_refl _)] at hM
    exact ⟨rfl, hM.2⟩
  · rw [hQ] at hStep; simp at hStep

/-- An exhausted `Memory` step at the end of a block: the state only sets its exhaustion flag, and
the terminator has an exhausting outcome. -/
theorem Memory.step_ctrl_exhausted {mem : Memory lang profile} {q n : MemoryRegisters language profile}
    {mBlk : MemoryBlock lang} (hBlk : blockOf mem q.frame q.block = some mBlk)
    (hPC : q.instruction = mBlk.body.length) (hStep : mem.Step q n) (hNX : n.resourceExhausted = true) :
    q.resourceExhausted = false ∧ n = {q with resourceExhausted := true} ∧
      ∃ p, mem.ControlStep q p mBlk.ending true := by
  unfold Memory.Step at hStep
  cases hQ : q.resourceExhausted
  · rw [hQ, hNX] at hStep
    simp only [Bool.false_eq_true, ↓reduceIte] at hStep
    obtain ⟨hN, p, blk, hB, hM⟩ := hStep
    rw [blockAt_eq_blockOf, hBlk] at hB
    cases Option.some.inj hB
    rw [hPC, List.getElem?_eq_none (Nat.le_refl _)] at hM
    exact ⟨rfl, hN, p, hM.2⟩
  · rw [hQ] at hStep; simp at hStep

/-- The point relation reads only the frame, block and instruction of the two frames. -/
theorem PointRel.of_eq {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal} {k : Nat}
    {f f' g g' : MemoryFrame language.operands.Val} (h : PointRel mem ssa P rho k f f')
    (hF : g.frame = f.frame) (hB : g.block = f.block) (hI : g.instruction = f.instruction)
    (hF' : g'.frame = f'.frame) (hB' : g'.block = f'.block) (hI' : g'.instruction = f'.instruction) :
    PointRel mem ssa P rho k g g' := by
  unfold PointRel at h ⊢
  rw [hF, hB, hI, hF', hB', hI']
  exact h

theorem EndLocals.keeps {memory : Memory lang profile} {L : List PlaceId}
    {q e : MemoryRegisters language profile} (h : memory.EndLocals L q e) :
    e.effects = q.effects ∧ e.callers = q.callers ∧ e.resourceExhausted = q.resourceExhausted := by
  induction h with
  | nil => exact ⟨rfl, rfl, rfl⟩
  | cons hEnd _ ih =>
    obtain ⟨-, B, -, rfl⟩ := ends_iff.mp hEnd
    exact ih

/-- The entry slot a renamed destination writes: a virtual destination is a virtual parameter
written into its register, a materialized one a materialized parameter. -/
inductive DestSlot :
    Option (Sigma (MemoryPlace language.operands.Ty)) → Option (Sigma (SSADest language.operands.Ty)) →
    List (EntrySlot language.operands.Ty) → Prop where
  | none : DestSlot none none []
  | virt {ty : language.operands.Ty} (x : PlaceId) (v : SSAValue language.operands.Ty ty) :
      DestSlot (some ⟨ty, ⟨⟨x, []⟩, .virtual⟩⟩) (some ⟨ty, .reg v⟩) [.virt ty x v]
  | mat {ty : language.operands.Ty} (p : Place language.operands.Ty ty) :
      DestSlot (some ⟨ty, ⟨p, .materialized⟩⟩) (some ⟨ty, .place p⟩) [.mat ty p]

/-! ## Write permission of a virtual destination -/

/-- The converse of `unaddressed_own_reinitialize_some` at `.owned`: reinitializing the fresh
slot of an unaddressed owned root needs a mutable root. -/
theorem unaddressed_own_reinitialize_mutable {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {root : PlaceId} {ty : language.operands.Ty}
    (hNoAddr : AList.lookup state.addressIds root = none)
    (hBound : Own.OwnIdsBounded state.ownership) {owners : Own.State}
    (h : Own.reinitialize (memory.ownerView state root ty .owned).1
      (memory.ownerView state root ty .owned).2 = some owners) :
    ((AList.lookup memory.mutableLocals state.frame).getD []).contains root = true := by
  have hFresh := ownerView_unaddressed_fresh (memory := memory) (state := state)
    (root := root) (ty := ty) (status := .owned) hNoAddr hBound
  have hSlotNone : Own.slot state.ownership ⟨max state.nextAddressId state.ownership.nextPlace⟩ = none := by
    simpa [Memory.ownerView, hNoAddr] using hFresh.1
  unfold Own.reinitialize Memory.ownerView at h
  simp only [hNoAddr, Option.getD, hSlotNone, Option.map] at h
  simp only [Own.slot, List.find?_cons, beq_self_eq_true, bind, Option.bind] at h
  cases hM : ((AList.lookup memory.mutableLocals state.frame).getD []).contains root with
  | true => rfl
  | false =>
    exfalso
    simp at h
    have hc := List.contains_iff_mem.mpr h.1.1.2
    simp only [Option.getD] at hM
    rw [hM] at hc; cases hc

/-- **An initialized virtual destination that `Memory` writes is mutable.** -/
theorem virtual_write_mutable {mem : Memory lang profile} {s n : MemoryRegisters language profile}
    {ty : language.operands.Ty} {x : PlaceId} {v : language.operands.Val} {c : Nat}
    (hWF : mem.StateWF s) (hCls : mem.classAt s.frame x = some .virtual) (hInit : x ∈ s.initialized)
    (h : mem.writeValue s (ty := ty) ⟨⟨x, []⟩, .virtual⟩ v c = some n) :
    ((AList.lookup mem.mutableLocals s.frame).getD []).contains x = true := by
  have hNoAddr : AList.lookup s.addressIds x = none := hWF.current.noVirtAddr x hCls
  have hNoMoved : ∀ path, (x, path) ∉ s.movedFields := fun path => hWF.current.noVirtMoved x path hCls
  have hDiscFalse : ∀ allowCopy, mem.discardRemainder s (ty := ty) ⟨⟨x, []⟩, .virtual⟩ allowCopy c = false := by
    intro allowCopy
    unfold Memory.discardRemainder
    have hEmpty : (s.movedFields.filterMap fun (owner, moved) =>
        if owner == x && [].isPrefixOf moved then some (moved.drop 0) else none) = [] := by
      apply List.filterMap_eq_nil_iff.mpr
      intro e he
      obtain ⟨o, mp⟩ := e
      by_cases ho : o = x
      · subst ho; exact absurd he (hNoMoved mp)
      · simp [ho]
    change (!((s.movedFields.filterMap fun (owner, moved) =>
        if owner == x && [].isPrefixOf moved then some (moved.drop 0) else none).isEmpty) && _) = false
    rw [hEmpty]; rfl
  have hAnyFalse : (s.movedFields.any fun (owner, moved) => owner == x && moved.isPrefixOf []) = false := by
    apply List.any_eq_false.mpr
    intro e he
    obtain ⟨o, mp⟩ := e
    by_cases ho : o = x
    · subst ho; exact absurd he (hNoMoved mp)
    · simp [ho]
  unfold Memory.writeValue at h
  dsimp only at h
  by_cases hG : (!s.live.contains x || !mem.mayInitialize s (ty := ty) ⟨⟨x, []⟩, .virtual⟩ c) = true
  · simp only [hG, ↓reduceIte] at h; cases h
  simp only [Bool.eq_false_iff.mpr hG, Bool.false_eq_true, ↓reduceIte] at h
  cases hA : mem.authorizeWrite s (ty := ty) ⟨⟨x, []⟩, .virtual⟩ c with
  | none => rw [hA] at h; cases h
  | some owners =>
    unfold Memory.authorizeWrite Memory.writeOwnerView at hA
    rw [hDiscFalse true, hDiscFalse false] at hA
    simp only [Bool.false_and, Bool.false_eq_true, ↓reduceIte, Bool.or_false] at hA
    rw [hAnyFalse, Bool.or_false, List.contains_iff_mem.mpr hInit] at hA
    simp only [Bool.not_true, Bool.false_eq_true, ↓reduceIte] at hA
    exact unaddressed_own_reinitialize_mutable hNoAddr hWF.ownBounded hA

/-- The head write of a non-exhausting parameter write, with its frame and growth facts. -/
theorem writeParams_head {mem : Memory lang profile} {c : Nat} {ty : language.operands.Ty}
    {place : MemoryPlace language.operands.Ty ty} {ps : List (Sigma (MemoryPlace language.operands.Ty))}
    {v : language.operands.Val} {vs : List language.operands.Val} {q n : MemoryRegisters language profile}
    (h : mem.WriteParams (⟨ty, place⟩ :: ps) (v :: vs) q n false c) (hWF : mem.StateWF q) :
    ∃ started stored, started.frame = q.frame ∧ stored.frame = q.frame ∧
      (∀ r, r ∈ q.initialized → r ∈ started.initialized) ∧
      (∀ r, r ∈ q.initialized → r ∈ stored.initialized) ∧
      mem.StateWF started ∧ mem.Writes started place v stored c ∧ mem.StateWF stored ∧
      mem.WriteParams ps vs stored n false c := by
  obtain ⟨started, stored, hStart, hW, hRest⟩ := WriteParams.cons_inv h
  have hS : Ctx q started ∧ Grows q.toMemoryFrame started.toMemoryFrame := by
    split at hStart
    · subst hStart; exact ⟨Ctx.refl _, GrowsBut.refl _ _⟩
    · exact begins_grows hStart
  have hWFs : mem.StateWF started := hWF.start hStart
  obtain ⟨⟨hC1, -⟩, hG1, -⟩ := writes_evStep hW
  exact ⟨started, stored, hS.1.1, hC1.1.trans hS.1.1, fun r hr => (hS.2.2 r id).2.1 hr,
    fun r hr => (hG1.2 r id).2.1 ((hS.2.2 r id).2.1 hr), hWFs, hW, hWFs.writes hW, hRest⟩

/-- **The runtime conditions of a return's destination write** in the caller frame `f`: the
destination root has its class (a virtual one its type and a write permission when already
initialized). They are `Memory`-side facts only: the register a virtual destination is renamed to
is typed by the lowered program (`CallerRel.lowered`, `CallLowered.regType`). -/
def DestOK (mem : Memory lang profile) (f : MemoryFrame language.operands.Val) (s : SavedFrame lang) : Prop :=
  (∀ ty x (v : SSAValue language.operands.Ty ty), s.mDst = some ⟨ty, ⟨⟨x, []⟩, .virtual⟩⟩ →
      s.sDst = some ⟨ty, .reg v⟩ →
      mem.classAt f.frame x = some .virtual ∧ mem.rootType f.frame x = some ty ∧
      (x ∈ f.initialized → language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals f.frame).getD []).contains x = true)) ∧
  (∀ ty (p : Place language.operands.Ty ty), s.mDst = some ⟨ty, ⟨p, .materialized⟩⟩ →
      mem.classAt f.frame p.root = some .materialized)

/-- **The facts a virtual head write establishes** at the state `q` it starts from (`started` is
`q` or its `Begins`): the root's class and type (`validPlace`), and, when already initialized, the
Copy requirement (`Writes`) and mutability (`authorizeWrite`, `virtual_write_mutable`). Shared by
`DestOK.of_writeParams` and `SlotsOK.of_writeParams`. -/
theorem virtual_head_write_ok {mem : Memory lang profile} {q started stored : MemoryRegisters language profile}
    {ty : language.operands.Ty} {x : PlaceId} {v : language.operands.Val} {c : Nat}
    (hFs : started.frame = q.frame) (hIs : ∀ r, r ∈ q.initialized → r ∈ started.initialized)
    (hWFs : mem.StateWF started) (hW : mem.Writes started (⟨⟨x, []⟩, .virtual⟩ : MemoryPlace _ ty) v stored c) :
    mem.classAt q.frame x = some .virtual ∧ mem.rootType q.frame x = some ty ∧
      (x ∈ q.initialized → language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true) := by
  letI := language.typeDecidableEq
  have hDec := of_decide_eq_true hW.1.1
  rw [hFs] at hDec
  obtain ⟨hCls, hTy⟩ := hDec
  have hTy' : mem.rootType q.frame x = some ty := by
    simp only [bind, List.foldlM_nil] at hTy
    cases hr : mem.rootType q.frame x with
    | none => rw [hr] at hTy; cases hTy
    | some rt => rw [hr] at hTy; simpa using hTy
  refine ⟨hCls, hTy', fun hI => ?_⟩
  have hIs' : x ∈ started.initialized := hIs x hI
  have hClsS : mem.classAt started.frame x = some .virtual := by rw [hFs]; exact hCls
  refine ⟨hW.1.2 (initializedAt_of_no_moved hIs' fun path => hWFs.current.noVirtMoved x path hClsS), ?_⟩
  have := virtual_write_mutable hWFs hClsS hIs' hW.2.2.1
  rwa [hFs] at this

/-- The class of a materialized head write's root, at the state it starts from (`validPlace`). -/
theorem mat_head_write_class {mem : Memory lang profile} {q started stored : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : Place language.operands.Ty ty} {v : language.operands.Val} {c : Nat}
    (hFs : started.frame = q.frame) (hW : mem.Writes started (⟨p, .materialized⟩ : MemoryPlace _ ty) v stored c) :
    mem.classAt q.frame p.root = some .materialized := by
  letI := language.typeDecidableEq
  have hDec := of_decide_eq_true hW.1.1
  rw [hFs] at hDec
  exact hDec.1

/-- **The `DestOK` producer**: a successful non-exhausting write of the destination (at any
ceiling) from a `StateWF` caller state meets `DestOK` (`virtual_head_write_ok`,
`mat_head_write_class`). -/
theorem DestOK.of_writeParams {mem : Memory lang profile} {s : SavedFrame lang}
    {values : List language.operands.Val} {cs n : MemoryRegisters language profile} {c : Nat}
    (hWF : mem.StateWF cs) (hW : mem.WriteParams s.mDst.toList values cs n false c) :
    DestOK mem cs.toMemoryFrame s := by
  have hHead : ∀ {ty : language.operands.Ty} {place : MemoryPlace language.operands.Ty ty},
      s.mDst = some ⟨ty, place⟩ → ∃ started v,
        started.frame = cs.frame ∧ (∀ r, r ∈ cs.initialized → r ∈ started.initialized) ∧
        mem.StateWF started ∧ ∃ stored, mem.Writes started place v stored c := by
    intro ty place hM
    rw [hM] at hW
    cases values with
    | nil => cases hW
    | cons v vs =>
      obtain ⟨started, stored, hFs, -, hIs, -, hWFs, hW1, -, -⟩ := writeParams_head hW hWF
      exact ⟨started, v, hFs, hIs, hWFs, stored, hW1⟩
  refine ⟨fun ty x v hM _ => ?_, fun ty p hM => ?_⟩
  · obtain ⟨started, val, hFs, hIs, hWFs, stored, hW1⟩ := hHead hM
    exact virtual_head_write_ok hFs hIs hWFs hW1
  · obtain ⟨started, val, hFs, -, -, stored, hW1⟩ := hHead hM
    exact mat_head_write_class hFs hW1

/-- `DestOK.of_writeParams` from either outcome of the destination write: an exhausted outcome is
still a valid write at the transfer ceiling (`ParamsValid`). -/
theorem DestOK.of_paramOutcome {mem : Memory lang profile} {s : SavedFrame lang}
    {values : List language.operands.Val} {cs n : MemoryRegisters language profile} {ex : Bool}
    (hWF : mem.StateWF cs) (hPO : mem.ParamOutcome s.mDst.toList values cs n ex) :
    DestOK mem cs.toMemoryFrame s := by
  cases ex with
  | false => exact DestOK.of_writeParams hWF hPO
  | true =>
    obtain ⟨-, ⟨-, next, hWV⟩, -⟩ := hPO
    exact DestOK.of_writeParams hWF hWV

theorem OptDestRenames.slot {rho rho' : Rho language.operands.Ty lang.literal}
    {mDst : Option (Sigma (MemoryPlace language.operands.Ty))} {sDst : Option (Sigma (SSADest language.operands.Ty))}
    (h : OptDestRenames rho mDst sDst rho') :
    ∃ slots, DestSlot mDst sDst slots ∧ rho' = rhoAfterEntry rho slots ∧
      (match slots with
        | [.virt _ x v] => DefNonInterfering rho x v.id
        | _ => True) := by
  cases h with
  | none => exact ⟨[], .none, rfl, trivial⟩
  | some hD =>
    cases hD with
    | virtual x v hNI => exact ⟨_, .virt x v, rfl, hNI⟩
    | materialized p => exact ⟨_, .mat p, rfl, trivial⟩

theorem DestSlot.params {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {sDst : Option (Sigma (SSADest language.operands.Ty))} {slots : List (EntrySlot language.operands.Ty)}
    (h : DestSlot mDst sDst slots) (base : Nat) :
    mDst.toList = slots.map EntrySlot.memParam ∧
      (decodeOptDest (language := language) base sDst).toList = slots.map (EntrySlot.regParam base) := by
  cases h <;> exact ⟨rfl, rfl⟩

theorem OptDestRenames.tys {rho rho' : Rho language.operands.Ty lang.literal}
    {mDst : Option (Sigma (MemoryPlace language.operands.Ty))} {sDst : Option (Sigma (SSADest language.operands.Ty))}
    (h : OptDestRenames rho mDst sDst rho') (base : Nat) :
    (decodeOptDest base sDst).toList.map Sigma.fst = mDst.toList.map Sigma.fst := by
  cases h <;> rfl

/-- **The destination write of a return.** -/
theorem dest_write_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {s : SavedFrame lang} {cs cs' n : MemoryRegisters language profile} {values : List language.operands.Val}
    (hCompat : FrameCompat mem ssa cs.frame base) (hRel : StateRel mem ssa.regView base s.rho1 [] cs cs')
    (hWF : mem.StateWF cs) (hWF' : ssa.regView.metaView.StateWF cs')
    (hOD : OptDestRenames s.rho1 s.mDst s.sDst s.rho2) (hOK : DestOK mem cs.toMemoryFrame s)
    (hLow : CallLowered ssa cs.frame s.sDst) {ceiling : Nat} (hW : mem.WriteParams s.mDst.toList values cs n false ceiling) :
    ∃ n', ssa.regView.metaView.WriteParams (decodeOptDest base s.sDst).toList values cs' n' false ceiling ∧
      StateRel mem ssa.regView base s.rho2 [] n n' := by
  obtain ⟨blk, idx, rho1, mDst, sDst, rho2⟩ := s
  obtain ⟨slots, hSl, hRho, hNI⟩ := hOD.slot
  obtain ⟨hM, hR⟩ := hSl.params base
  rw [hM] at hW
  rw [hR, hRho]
  have hEOK : EntryOK mem ssa.regView base cs rho1 slots := by
    cases hSl with
    | none => trivial
    | @virt ty x v =>
      obtain ⟨h1, h2, h3⟩ := hOK.1 ty x v rfl rfl
      exact ⟨h1, h2, h3, hCompat.baseEq ▸ hLow.regType hForm, hNI, fun _ h => (List.not_mem_nil h).elim, trivial⟩
    | @mat ty p =>
      exact ⟨hOK.2 ty p rfl, fun _ h => (List.not_mem_nil h).elim, trivial⟩
  exact entry_params_progress hForm hHdr slots hCompat hRel hWF hWF' hEOK hW

/-- **The return operand read.** `Memory` reads the optional return operand; the register view reads
the renamed one (`TermRenames` for `.ret`: no loads, a literal or a virtual root) to the same
values, and `StateRel` holds after the reads under the read's `rho`. -/
theorem ret_read_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {fn : FnId} {w : RenamingWitness language.operands.Ty lang.literal} {src : BlockId}
    {rho : Rho language.operands.Ty lang.literal} {blkB : MemoryBlock lang}
    {op : Option (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hTerm : TermRenames mem ssa.regView base fn w src rho blkB (.ret op))
    {q q' aR : MemoryRegisters language profile} {values : List language.operands.Val}
    (hCompat : FrameCompat mem ssa q.frame base) (hRel : StateRel mem ssa.regView base rho [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hReady : ∀ ty (rd : MemoryRead language.operands.Ty lang.literal ty), op = some ⟨ty, rd⟩ → VirtualReadReady mem q rd)
    (hRead : mem.readOperands op.toList q = some (values, aR)) :
    ∃ (opR : Option (Sigma (MemoryRead language.operands.Ty lang.literal))) (rho1 : Rho language.operands.Ty lang.literal)
      (aR' : MemoryRegisters language profile),
      blkB.ending = .ret opR ∧ opR.toList.map Sigma.fst = op.toList.map Sigma.fst ∧
      ssa.regView.metaView.readOperands opR.toList q' = some (values, aR') ∧ StateRel mem ssa.regView base rho1 [] aR aR' ∧
      ReadsWhole op.toList ∧ ReadsWhole opR.toList := by
  cases op with
  | none =>
    simp only [Option.toList, Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hRead
    obtain ⟨rfl, rfl⟩ := hRead
    refine ⟨none, rho, q', hTerm, rfl, rfl, hRel, ?_, ?_⟩ <;> intro _ h <;> cases h
  | some pr =>
    obtain ⟨ty, rd⟩ := pr
    obtain ⟨sOp, rho1, hRR, hEndB⟩ := hTerm
    obtain ⟨⟨v, a⟩, h1, h2⟩ := Option.bind_eq_some_iff.mp hRead
    simp only [Memory.readOperands] at h2
    obtain ⟨⟨_, b⟩, h3, h4⟩ := Option.bind_eq_some_iff.mp h2
    simp only [Option.some.injEq, Prod.mk.injEq] at h3
    obtain ⟨rfl, rfl⟩ := h3
    simp only [pure, Option.some.injEq, Prod.mk.injEq] at h4
    obtain ⟨rfl, rfl⟩ := h4
    obtain ⟨aR', hRV, hRelA⟩ := readValue_virtual_forward hForm hCompat hRel hWF hWF' hRR (hReady ty rd rfl) h1
    refine ⟨some ⟨ty, BIR.registerRead base sOp⟩, rho1, aR', hEndB, rfl, ?_, hRelA,
      fun r hr => by rcases List.mem_singleton.mp hr with rfl; exact hRR.whole,
      fun r hr => by rcases List.mem_singleton.mp hr with rfl; exact registerRead_whole base sOp⟩
    simp [Memory.readOperands, hRV]

/-- **The return site, up to the destination write.** At the end of a block that returns, related
by `ProgRel` under `s :: stk`, given `Memory`'s return operand read and ends, the register view
reads its renamed operand to the same values and ends its locals; the two caller states after the
ends (`ReturnAt.resume`) are related by `StateRel` under the saved `s.rho1`, and both are `StateWF`. Shared
by `return_progress` and `return_exhaustion_progress`. -/
theorem return_site_run {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {s : SavedFrame lang} {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] (s :: stk) q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {op : Option (Sigma (MemoryRead language.operands.Ty lang.literal))} (hEnd : srcM.ending = .ret op)
    (hReady : ∀ ty (rd : MemoryRead language.operands.Ty lang.literal ty), op = some ⟨ty, rd⟩ → VirtualReadReady mem q rd)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    {c : MemoryContinuation language.operands.Ty language.operands.Val}
    {rest : List (MemoryContinuation language.operands.Ty language.operands.Val)}
    {values : List language.operands.Val} {aR e : MemoryRegisters language profile}
    (hCq : q.callers = c :: rest) (hRead : mem.readOperands op.toList q = some (values, aR))
    (hEL : mem.EndLocals aR.live aR e) :
    ∃ (bodyB : List (MemoryViewOp lang)) (blkB : MemoryBlock lang)
      (opR : Option (Sigma (MemoryRead language.operands.Ty lang.literal)))
      (c' : MemoryContinuation language.operands.Ty language.operands.Val)
      (rest' : List (MemoryContinuation language.operands.Ty language.operands.Val))
      (aR' e' : MemoryRegisters language profile),
      ssa.regView.bodyAt q'.frame q'.block = some bodyB ∧ q'.instruction = bodyB.length ∧
      ssa.regView.metaView.blockAt q' = some blkB ∧ blkB.ending = .ret opR ∧
      opR.toList.map Sigma.fst = op.toList.map Sigma.fst ∧
      q'.callers = c' :: rest' ∧ ssa.regView.metaView.readOperands opR.toList q' = some (values, aR') ∧
      ssa.regView.metaView.EndLocals aR'.live aR' e' ∧
      CallerRel mem ssa P s c c' ∧ CallersRel mem ssa P stk rest rest' ∧
      StateRel mem ssa.regView (ssa.baseOf c.caller.frame) s.rho1 [] (Memory.ReturnAt.resume c rest e) (Memory.ReturnAt.resume c' rest' e') ∧
      mem.StateWF (Memory.ReturnAt.resume c rest e) ∧ ssa.regView.metaView.StateWF (Memory.ReturnAt.resume c' rest' e') := by
  obtain ⟨⟨hR, hPt⟩, hCallers⟩ := hPR
  have hRel := R.to_checkpoint hR
  obtain ⟨bodyB, blkB, hBodyB, hPCB, hBlkB, hTerm⟩ := hPt.at_end hBlk hPC
  rw [hEnd] at hTerm
  rw [hCq] at hCallers
  obtain ⟨c', rest', hC, hRest, hCq'⟩ : ∃ c' rest', CallerRel mem ssa P s c c' ∧ CallersRel mem ssa P stk rest rest' ∧
      q'.callers = c' :: rest' := by
    generalize hL : q'.callers = L at hCallers
    cases hCallers with
    | cons hc hr => exact ⟨_, _, hc, hr, rfl⟩
  obtain ⟨gq, hgq, -, -⟩ := blockOf_mem hBlk
  have hCompat : FrameCompat mem ssa q.frame (ssa.baseOf q.frame) := P.frameCompat hgq
  -- the return operand
  obtain ⟨opR, rho1, aR', hEndB, hTysR, hRead', hRelA, hOW, hOW'⟩ := ret_read_progress hForm hTerm hCompat hRel hWF hWF' hReady hRead
  have hCtxA := (readOperands_evStep (mem := mem) hRead).1
  obtain ⟨hWFA, hNA⟩ := hWF.readOperands hOW hRead
  have hWFA' : ssa.regView.metaView.StateWF aR' := (hWF'.readOperands hOW' hRead').1
  have hFA : aR.frame = q.frame := hCtxA.1
  -- the ends
  have hE : EndRel mem ssa.regView (ssa.baseOf q.frame) aR aR' := EndRel.of_stateRel hRelA hWFA hEL
  obtain ⟨e', hEL', hBy, hOw, hNa⟩ := endLocals_progress P.header aR'.live (hFA ▸ hCompat) rfl hE hWFA hWFA' hEL
  obtain ⟨hWFE, hNE⟩ := hWFA.endLocals hEL
  obtain ⟨hWFE', hNE'⟩ := hWFA'.endLocals hEL'
  have hEf := EndLocals.keeps hEL
  have hEf' := EndLocals.keeps hEL'
  -- the saved frames are well formed under the counter after the ends
  have hWFC : mem.StateWF (Memory.ReturnAt.resume c rest e) := by
    have hN : q.nextAddressId ≤ e.nextAddressId := by omega
    exact ⟨(hWF.callers c (hCq ▸ List.mem_cons_self)).mono hN,
      fun c0 hc0 => (hWF.callers c0 (hCq ▸ List.mem_cons_of_mem _ hc0)).mono hN, hWFE.ownBounded⟩
  have hWFC' : ssa.regView.metaView.StateWF (Memory.ReturnAt.resume c' rest' e') := by
    have hN : q'.nextAddressId ≤ e'.nextAddressId := by
      have := (hWF'.readOperands hOW' hRead').2; omega
    exact ⟨(hWF'.callers c' (hCq' ▸ List.mem_cons_self)).mono hN,
      fun c0 hc0 => (hWF'.callers c0 (hCq' ▸ List.mem_cons_of_mem _ hc0)).mono hN, hWFE'.ownBounded⟩
  have hRelC : StateRel mem ssa.regView (ssa.baseOf c.caller.frame) s.rho1 [] (Memory.ReturnAt.resume c rest e) (Memory.ReturnAt.resume c' rest' e') :=
    { toShared := ⟨hBy, hNa, hOw, by
        show e'.effects = e.effects
        rw [hEf'.1, hEf.1, hRelA.effectsEq], rfl⟩
      toFrameRel := hC.frame
      callersAddressedEq := CallersRel.addressedEq hRest }
  exact ⟨bodyB, blkB, opR, c', rest', aR', e', hBodyB, hPCB, hBlkB q' hRel.frameEq, hEndB, hTysR, hCq',
    hRead', hEL', hC, hRest, hRelC, hWFC, hWFC'⟩

/-- `Memory.step_ctrl` at a choice. -/
theorem Memory.step_ctrl_at {mem : Memory lang profile} {ch : StepChoice language}
    {q n : MemoryRegisters language profile}
    {mBlk : MemoryBlock lang} (hBlk : blockOf mem q.frame q.block = some mBlk)
    (hPC : q.instruction = mBlk.body.length) (hStep : mem.StepWith ch q n) (hNX : n.resourceExhausted = false) :
    q.resourceExhausted = false ∧ mem.ControlStepChoice ch q n mBlk.ending false := by
  unfold Memory.StepWith at hStep
  cases hQ : q.resourceExhausted
  · rw [hQ, hNX] at hStep
    simp only [Bool.false_eq_true, ↓reduceIte] at hStep
    obtain ⟨blk, hB, hM⟩ := hStep
    rw [blockAt_eq_blockOf, hBlk] at hB
    cases Option.some.inj hB
    rw [hPC, List.getElem?_eq_none (Nat.le_refl _)] at hM
    exact ⟨rfl, hM.2⟩
  · rw [hQ] at hStep; simp at hStep

/-- `SpikeRegView.step_ctrl` at a choice. -/
theorem SpikeRegView.step_ctrl_at {rv : SpikeRegView lang profile} {ch : StepChoice language}
    {s n : MemoryRegisters language profile}
    {body : List (MemoryViewOp lang)} {blk : MemoryBlock lang}
    (hBody : rv.bodyAt s.frame s.block = some body) (hBlk : rv.metaView.blockAt s = some blk)
    (hLen : s.instruction = body.length) (hEx : s.resourceExhausted = false)
    (hEx' : n.resourceExhausted = false) (h : rv.metaView.ControlStepChoice ch s n blk.ending false) :
    rv.StepWith ch s n := by
  unfold SpikeRegView.StepWith
  rw [hEx, hEx']
  simp only [Bool.false_eq_true, ↓reduceIte]
  refine ⟨body, blk, hBody, hBlk, ?_⟩
  rw [hLen, List.getElem?_eq_none (Nat.le_refl _)]
  exact ⟨rfl, h⟩

/-- **Return progress at the program level.** At the end of a block that returns, related by
`ProgRel` under the ghost stack `s :: stk`, when `Memory` returns to its caller the register view
returns too (one `SpikeRegView.Step`), and `ProgRel` holds afterwards under `stk`, at the caller's
resume point `(s.blk, s.idx + 1)` with the `rho` after the destination write (`s.rho2`).

Side conditions: `StateWF` of both states at the return (reachable invariants of `Memory` and of
the register view); the return operand is
ready (`VirtualReadReady`, as for the branch test); the destination's `DestOK` comes from
`Memory`'s destination write (`DestOK.of_writeParams`). The
register view's virtual roots are typed by `SpikeSSA.regView_virtTyped`. The `StateWF` of the
states after the return comes from `Memory.StateWF.step` and `SpikeRegView.stateWF_step`.

Stated at `Memory`'s choice `ch`: the register view's return consumes the same placements
(matching allocation requests, `WriteParamsWith.placements_eq`, over the equal backing handles
before and after the destination write). -/
theorem return_progress_at {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {s : SavedFrame lang} {stk : List (SavedFrame lang)} {q q' n : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] (s :: stk) q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {op : Option (Sigma (MemoryRead language.operands.Ty lang.literal))} (hEnd : srcM.ending = .ret op)
    (hReady : ∀ ty (rd : MemoryRead language.operands.Ty lang.literal ty), op = some ⟨ty, rd⟩ → VirtualReadReady mem q rd)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (ch : StepChoice language) (hStep : mem.StepWith ch q n) (hNX : n.resourceExhausted = false) :
    ∃ n', ssa.regView.StepWith ch q' n' ∧ ProgRel mem ssa P s.rho2 [] [] stk n n' := by
  have hRel := R.to_checkpoint hPR.1.1
  obtain ⟨hEx, hCtl⟩ := Memory.step_ctrl_at hBlk hPC hStep hNX
  rw [hEnd] at hCtl
  obtain ⟨hAns, c, rest, values, aR, e, hCq, hRead, hEL, hTys, hPOW⟩ := hCtl
  have hPO := Memory.paramOutcome_iff.mpr ⟨_, hPOW⟩
  obtain ⟨bodyB, blkB, opR, c', rest', aR', e', hBodyB, hPCB, hBlkB', hEndB, hTysR, hCq', hRead', hEL',
    hC, hRest, hRelC, hWFC, hWFC'⟩ := return_site_run P hForm hPR hBlk hPC hEnd hReady hWF hWF' hCq hRead hEL
  -- the destination write
  obtain ⟨mBlkS, orig, callee, mArgs, checks, hBlkS, hOpS, hOD⟩ := hC.site
  have hPOw : mem.WriteParams s.mDst.toList values (Memory.ReturnAt.resume c rest e) n false := by
    rw [← hC.destM]; exact paramOutcome_false hPO
  obtain ⟨gc, hgc, -, -⟩ := blockOf_mem hBlkS
  have hCompatC : FrameCompat mem ssa (Memory.ReturnAt.resume c rest e).frame (ssa.baseOf c.caller.frame) :=
    P.frameCompat hgc
  obtain ⟨n', hW', hRelN⟩ := dest_write_progress hForm P.header hCompatC hRelC hWFC hWFC' hOD (DestOK.of_writeParams hWFC hPOw) hC.lowered hPOw
  -- the register view's return step
  have hTysD : opR.toList.map Sigma.fst = c'.destination.toList.map Sigma.fst := by
    rw [hTysR, hTys, hC.destM, hC.destR, hOD.tys]
  have hW'' : ssa.regView.metaView.WriteParams c'.destination.toList values (Memory.ReturnAt.resume c' rest' e') n' false := by
    rw [hC.destR]; exact hW'
  have hCtxW := (writeParams_grows hPOw rfl).1
  have hCtxW' := (writeParams_grows hW'' rfl).1
  have hNX' : n'.resourceExhausted = false := hCtxW'.2.2.2.1
  -- matching allocation requests: the register view's write consumes the same placements
  obtain ⟨pls, hWW⟩ := Memory.writeParams_iff.mp hW''
  have hPOW' : mem.WriteParamsWith s.mDst.toList values ch.placements (Memory.ReturnAt.resume c rest e) n := by
    rw [← hC.destM]; exact hPOW
  have hPl : ch.placements = pls :=
    Memory.WriteParamsWith.placements_eq hPOW' hWW hRelC.materializedEq.symm hRelN.materializedEq.symm
  subst hPl
  have hRet : ssa.regView.metaView.ControlStepChoice ch q' n' blkB.ending false := by
    rw [hEndB]
    exact ⟨hAns, c', rest', values, aR', e', hCq', hRead', hEL', hTysD, hWW⟩
  have hStepR : ssa.regView.StepWith ch q' n' :=
    ssa.regView.step_ctrl_at hBodyB hBlkB' hPCB (hRel.exhaustedEq.trans hEx) hNX' hRet
  have hFN : n.frame = c.caller.frame := hCtxW.1
  refine ⟨n', hStepR, ⟨?_, ?_⟩, ?_⟩
  · rw [hFN]; exact R.of_stateRel hRelN
  · exact hC.point.of_eq hCtxW.1 hCtxW.2.1 hCtxW.2.2.1 hCtxW'.1 hCtxW'.2.1 hCtxW'.2.2.1
  · rw [WriteParams.callers hPOw, WriteParams.callers hW'']; exact hRest

/-- `return_progress_at` at some choice (the unindexed steps). -/
theorem return_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {s : SavedFrame lang} {stk : List (SavedFrame lang)} {q q' n : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] (s :: stk) q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {op : Option (Sigma (MemoryRead language.operands.Ty lang.literal))} (hEnd : srcM.ending = .ret op)
    (hReady : ∀ ty (rd : MemoryRead language.operands.Ty lang.literal ty), op = some ⟨ty, rd⟩ → VirtualReadReady mem q rd)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hStep : mem.Step q n) (hNX : n.resourceExhausted = false) :
    ∃ n', Steps ssa.regView.Step q' n' ∧ ProgRel mem ssa P s.rho2 [] [] stk n n' := by
  obtain ⟨ch, hc⟩ := Memory.step_iff_stepWith.mp hStep
  obtain ⟨n', hS, hR⟩ := return_progress_at P hForm hPR hBlk hPC hEnd hReady hWF hWF' ch hc hNX
  exact ⟨n', .cons (SpikeRegView.step_iff_stepWith.mpr ⟨ch, hS⟩) (.nil _), hR⟩

/-- **Request agreement, return destination.** On the caller states after the ends, the register
view's destination write requests what the source's does: the same fresh layouts
(`freshLayouts_entry` over the destination slot) on the same heap. -/
theorem dest_request_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {s : SavedFrame lang} {cs cs' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa cs.frame base) (hRel : StateRel mem ssa.regView base s.rho1 [] cs cs')
    (hOD : OptDestRenames s.rho1 s.mDst s.sDst s.rho2) (hOK : DestOK mem cs.toMemoryFrame s)
    (hLow : CallLowered ssa cs.frame s.sDst) :
    mem.writeRequest cs s.mDst.toList = ssa.regView.metaView.writeRequest cs' (decodeOptDest base s.sDst).toList := by
  obtain ⟨slots, hSl, -, -⟩ := hOD.slot
  obtain ⟨hM, hR⟩ := hSl.params base
  have hCls : ∀ sl ∈ slots, match sl with
      | .virt ty x p => mem.classAt cs.frame x = some .virtual ∧ mem.rootType cs.frame x = some ty ∧
          ssa.regView.metaView.rootType cs.frame ⟨base + p.id⟩ = some ty
      | .mat _ pl => mem.classAt cs.frame pl.root = some .materialized := by
    obtain ⟨blk0, idx0, rho10, mDst0, sDst0, rho20⟩ := s
    cases hSl with
    | none => exact fun _ h => nomatch h
    | @virt ty x v =>
      obtain ⟨h1, h2, -⟩ := hOK.1 ty x v rfl rfl
      intro sl hsl
      rw [List.mem_singleton] at hsl; subst hsl
      exact ⟨h1, h2, hCompat.baseEq ▸ hLow.regType hForm⟩
    | @mat ty p =>
      intro sl hsl
      rw [List.mem_singleton] at hsl; subst hsl
      exact hOK.2 ty p rfl
  unfold Memory.writeRequest Memory.freshLayouts
  rw [hM, hR, hRel.bytesEq, hRel.frameEq]
  congr 1
  exact freshLayouts_entry hForm hCompat slots cs.live cs'.live hCls (fun r hr => (hRel.matLiveAgree r hr).symm)

/-- **Return exhaustion, `Memory` to register view.** At the end of a block that returns, related
by `ProgRel` under `s :: stk`, when `Memory`'s return exhausts (the destination write is a valid
transfer with no joint placement), the register view's return exhausts too: the reservations
coincide (`freshLayouts_entry` over the destination slot), the register view's checkpoint comes
from its own `ResidentHandles`, and validity through `dest_write_progress` at the common transfer ceiling.
Both sides land in `ExhaustedRel`. Side conditions as for `return_progress`. -/
theorem return_exhaustion_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {s : SavedFrame lang} {stk : List (SavedFrame lang)} {q q' n : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] (s :: stk) q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {op : Option (Sigma (MemoryRead language.operands.Ty lang.literal))} (hEnd : srcM.ending = .ret op)
    (hReady : ∀ ty (rd : MemoryRead language.operands.Ty lang.literal ty), op = some ⟨ty, rd⟩ → VirtualReadReady mem q rd)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hStep : mem.Step q n) (hNX : n.resourceExhausted = true)
    (rh' : ResidentHandles ssa.regView.metaView q') :
    ∃ n', Steps ssa.regView.Step q' n' ∧ ExhaustedRel n n' := by
  have hRel := R.to_checkpoint hPR.1.1
  obtain ⟨hEx, rfl, pX, hCtl⟩ := Memory.step_ctrl_exhausted hBlk hPC hStep hNX
  rw [hEnd] at hCtl
  obtain ⟨c, rest, values, aR, e, hCq, hRead, hEL, hTys, hPO⟩ := hCtl
  obtain ⟨bodyB, blkB, opR, c', rest', aR', e', hBodyB, hPCB, hBlkB', hEndB, hTysR, hCq', hRead', hEL',
    hC, hRest, hRelC, hWFC, hWFC'⟩ := return_site_run P hForm hPR hBlk hPC hEnd hReady hWF hWF' hCq hRead hEL
  obtain ⟨mBlkS, orig, callee, mArgs, checks, hBlkS, hOpS, hOD⟩ := hC.site
  obtain ⟨gc, hgc, -, -⟩ := blockOf_mem hBlkS
  let base := ssa.baseOf c.caller.frame
  let cs := Memory.ReturnAt.resume c rest e
  let cs' := Memory.ReturnAt.resume c' rest' e'
  have hCompatC : FrameCompat mem ssa cs.frame base := P.frameCompat hgc
  -- `Memory`'s destination outcome: a valid write with no joint placement
  have hPO' : mem.ParamOutcome s.mDst.toList values cs pX true := by rw [← hC.destM]; exact hPO
  obtain ⟨-, ⟨-, next, hWV⟩, hNoFit⟩ := hPO'
  have hOK : DestOK mem cs.toMemoryFrame s := DestOK.of_writeParams hWFC hWV
  have hFresh : mem.freshLayouts cs (s.mDst.toList.map fun p => p.2.logical.root) =
      ssa.regView.metaView.freshLayouts cs' (c'.destination.toList.map fun p => p.2.logical.root) := by
    rw [hC.destR]
    exact congrArg Memory.Request.layouts (dest_request_agree hForm hCompatC hRelC hOD hOK hC.lowered)
  have hCeil : mem.transferCeiling cs (s.mDst.toList.map fun p => p.2.logical.root) =
      ssa.regView.metaView.transferCeiling cs' (c'.destination.toList.map fun p => p.2.logical.root) := by
    unfold Memory.transferCeiling; rw [hFresh]
  rw [hCeil] at hWV
  -- the register view's destination outcome: valid (same write, same checkpoint), no joint placement
  have hWVd : mem.WriteParams s.mDst.toList values cs next false
      (ssa.regView.metaView.transferCeiling cs' (c'.destination.toList.map fun p => p.2.logical.root)) := hWV
  obtain ⟨next', hWV', -⟩ := dest_write_progress hForm P.header hCompatC hRelC hWFC hWFC' hOD hOK hC.lowered hWVd
  -- the register view's checkpoint comes from its own reachable invariant
  have hCk' : ssa.regView.metaView.TransferCheckpoint cs'
      (ssa.regView.metaView.transferCeiling cs' (c'.destination.toList.map fun p => p.2.logical.root)) :=
    (rh'.resume_transferCheckpoint hWF'.core hCq' hRead' hEL' (transferCeiling_ge _ _ _)).2
  have hValid' : ssa.regView.metaView.ParamsValid c'.destination.toList values cs' :=
    ⟨hCk', next', by have h := hWV'; rw [← hC.destR] at h; exact h⟩
  have hNoFit' : ¬ ssa.regView.metaView.ParamSpaceFits c'.destination.toList cs' := by
    intro h; apply hNoFit
    unfold Memory.ParamSpaceFits at h ⊢
    rw [hFresh, ← hRelC.bytesEq]; exact h
  have hTysD : opR.toList.map Sigma.fst = c'.destination.toList.map Sigma.fst := by
    rw [hTysR, hTys, hC.destM, hC.destR, hOD.tys]
  have hRet : ssa.regView.metaView.ControlStep q' cs' blkB.ending true := by
    rw [hEndB]
    exact ⟨c', rest', values, aR', e', hCq', hRead', hEL', hTysD, hValid'.exhausted_of_no_space hNoFit'⟩
  have hEx' : q'.resourceExhausted = false := hRel.exhaustedEq.trans hEx
  refine ⟨_, .cons (ssa.regView.step_ctrl_exhausted hBodyB hBlkB' hPCB hEx' hRet) (.nil _), rfl, rfl, hRel.effectsEq⟩

end ReturnStep

end Concrete.Memory.SSARenamingSpike
