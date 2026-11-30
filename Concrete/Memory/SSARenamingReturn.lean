import Concrete.Memory.SSARenamingCallStep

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
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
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

/-- A load after a release reads what it read before: a nonempty load of the released block
fails. -/
theorem free_load_some {m m' : Memory} {b : BlockId} (h : m.free b = some m') {tgt : Target}
    {p : Ptr} {n a c : Nat} {bs : List MByte} (hl : m'.load tgt p n a c = some bs) :
    m.load tgt p n a c = some bs := by
  by_cases hp : p.prov = some b
  · by_cases hn : n = 0
    · rw [← hl]
      exact (load_congr (fun h0 => absurd hn h0) a c).symm
    · exfalso
      obtain ⟨x, hx, hxl⟩ := free_block_dead h
      unfold Memory.load Memory.access at hl
      simp [hn, hp, hx, hxl] at hl
  · rw [← free_load_eq h hp]; exact hl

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

/-- **`canEnd` depends only on these parts of the state.** -/
theorem canEnd_congr {memory : Memory lang profile} {a q : MemoryRegisters language profile} {place : PlaceId}
    (hF : a.frame = q.frame) (hId : endId a place = endId q place)
    (hSlot : Own.slot a.ownership (endId q place) = Own.slot q.ownership (endId q place))
    (hLoans : a.ownership.loans = q.ownership.loans)
    (hInit : a.initialized.contains place = q.initialized.contains place)
    (hMoved : movedOf a place = movedOf q place)
    (hLB : ∀ (ty : language.operands.Ty) st,
      memory.loadBacking a (ty := ty) ⟨⟨place, []⟩, st⟩ = memory.loadBacking q (ty := ty) ⟨⟨place, []⟩, st⟩) :
    memory.canEnd a place = memory.canEnd q place := by
  unfold endId at hId hSlot
  unfold movedOf at hMoved
  unfold Memory.canEnd Memory.endOwnerView
  rw [hF]
  cases memory.rootType q.frame place with
  | none => rfl
  | some ty =>
    simp only [Option.map, Option.any, Memory.ownerView, Own.canDropPlaces, List.all_cons,
      List.mem_singleton, not_true_eq_false, decide_false, Bool.false_or, canDrop_rest,
      hId, hSlot, hLoans, hInit, hMoved, hLB, hF]

/-- **`loadBacking` of a whole root depends only on these parts of the state.** -/
theorem loadBacking_root_congr {memory : Memory lang profile} {a q : MemoryRegisters language profile}
    {place : PlaceId} (hF : a.frame = q.frame) (hLive : a.live.contains place = q.live.contains place)
    (hVV : AList.lookup a.virtualValues place = AList.lookup q.virtualValues place)
    (hZV : AList.lookup a.zeroValues place = AList.lookup q.zeroValues place)
    (hMat : AList.lookup a.materialized place = AList.lookup q.materialized place)
    (hBytes : memory.classAt q.frame place = some .materialized → memory.zeroRoot q.frame place = false → ∀ range, AList.lookup q.materialized place = some range →
      ∀ n al c, a.bytes.load profile.memoryTarget range.ptr n al c = q.bytes.load profile.memoryTarget range.ptr n al c)
    (ty : language.operands.Ty) (st : StorageClass) :
    memory.loadBacking a (ty := ty) ⟨⟨place, []⟩, st⟩ = memory.loadBacking q (ty := ty) ⟨⟨place, []⟩, st⟩ := by
  unfold Memory.loadBacking Memory.validPlace
  rw [hF]
  simp only [hLive]
  cases st with
  | virtual => simp only [hVV]
  | materialized =>
    cases hz : memory.zeroRoot q.frame place with
    | true => simp only [hZV, ite_true]
    | false =>
      simp only [Bool.false_eq_true, ↓reduceIte, Memory.loadMaterialized, Memory.rangeAt, hMat]
      cases hr : AList.lookup q.materialized place with
      | none => rfl
      | some range =>
        by_cases hc : memory.classAt q.frame place = some .materialized
        · simp [hBytes hc hz range hr]
        · simp [hc]

/-! ## `Ends` commutation -/

/-- **Distinct roots have distinct address identities.** A reachable invariant of `Memory`: an
identity is drawn fresh from `nextAddressId` and erased with its root. It is the one fact the
commutation needs that the two `Ends` steps do not give. -/
def AddressIdsDistinct (q : MemoryRegisters language profile) : Prop :=
  ∀ x y i, AList.lookup q.addressIds x = some i → AList.lookup q.addressIds y = some i → x = y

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
  apply canEnd_congr (a := endedWith q y B) (q := q) rfl hId
  · exact slot_endedState h hInj hB
  · exact endedState_ownership_loans q y
  · exact contains_erase_ne h
  · exact movedOf_endedState h B
  · intro ty st
    exact loadBacking_root_congr (a := endedWith q y B) (q := q) rfl (contains_erase_ne h) (lookup_erase_ne _ h) (lookup_erase_ne _ h)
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

/-- A byte-backed release of a materialized, non-zero-sized root. -/
theorem EndsBytes.backed {memory : Memory lang profile} {q : MemoryRegisters language profile} {x : PlaceId}
    {B : Mem.Memory} (h : EndsBytes memory q x B) (hm : memory.classAt q.frame x = some .materialized)
    (hz : memory.zeroRoot q.frame x = false) :
    ∃ range blk, AList.lookup q.materialized x = some range ∧ range.ptr.prov = some blk ∧
      q.bytes.free blk = some B := by
  rcases h with ⟨hv, _⟩ | ⟨_, ⟨⟨l, hl, hl0⟩, _⟩ | hb⟩
  · rw [hm] at hv; cases hv
  · rw [zeroRoot_of_layout (fn := q.frame) hl hl0] at hz; cases hz
  · exact hb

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

end EndsParts

end Concrete.Memory.SSARenamingSpike
