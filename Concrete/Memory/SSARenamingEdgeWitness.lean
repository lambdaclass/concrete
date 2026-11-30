import Concrete.Memory.SSARenamingEdgeSpike
import Concrete.Memory.SSARenamingRegView

/-!
# Concrete mixed-edge witness (IR1 spike, unsealed)

A concrete instance of `mixed_edge_simulates` and `mixed_edge_exhaustion`: one source edge
`B → T(m, x)` with `T`'s parameters a byte-backed materialized `m : u8` (not live before the
edge, so the `Memory` parameter write allocates a one-byte block and stores into it) and a
virtual `x : u8`. The source arguments are `copy u` (a virtual root aliased to a register)
and the literal `7`.

The `RegView` lowering follows the decided split shape: `B` jumps to the split block `S`
without arguments; `S` has no loads here (no materialized source argument) and the capture
jump `S → C(c0, c1)` reads only registers and literals; `C`'s `transfer` writes `m` from `c0`,
and the register jump `C → T(p)` writes `x`'s parameter register `p` from `c1`.

- `concrete_mixed_edge`: from checkpoint `R` before the edge back to `R` after it, with `x`
  re-pointed to `p` and `u` still aliased to its register.
- `concrete_mixed_edge_exhaustion`: the same edge when the address space below the ceiling is
  occupied (one live block over `[1, 2^64 - 1)`): `Memory` takes the exhausting `Transfer`
  (valid under the transfer ceiling, no joint placement under the physical one), and the
  `RegView` split run reaches its `transfer`, which exhausts too. The occupying block is not
  owned by this frame (as if allocated by a caller); no lemma used needs a reachable heap.
-/

namespace Concrete.Memory.SSARenamingSpike
namespace EdgeWitness
open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

abbrev u8 : EarlyTy := witnessU8Ty
def v5 : r2Language.operands.Val := .scalar (.int .u8 5)

def eTerm : MemoryTerm witnessLowering := .ret (some ⟨u8, .literal ⟨[0]⟩⟩)

def eMem : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some u8⟩)]
  functions := [(witnessFn,
    [(⟨0⟩, u8), (⟨1⟩, u8), (⟨2⟩, u8)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], [], eTerm, []⟩,
      ⟨⟨1⟩, [⟨u8, ⟨⟨⟨1⟩, []⟩, .materialized⟩⟩, ⟨u8, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩], [], eTerm, []⟩]⟩)]
  layouts := [(witnessFn, [(⟨1⟩, ⟨1, 1, .nil⟩)])]
  storage := [(witnessFn, [(⟨0⟩, .virtual), (⟨1⟩, .materialized), (⟨2⟩, .virtual)])]
  mutableLocals := [(witnessFn, [])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

def eQ : MemoryRegisters r2Language witnessProfile :=
  ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨0⟩, v5)], [], [⟨0⟩], [⟨0⟩], [], [], []⟩,
    Mem.Memory.empty, [], [], {}, 0, false⟩


def eQT : MemoryRegisters r2Language witnessProfile := { eQ with block := ⟨1⟩, instruction := 0 }
def eHeap1 : Mem.Memory := ⟨[(⟨0⟩, Mem.candidate ⟨0⟩ 16 1 1)], 1⟩
def eStarted : MemoryRegisters r2Language witnessProfile :=
  { eQT with
    live := ⟨1⟩ :: eQT.live
    bytes := eHeap1
    materialized := [(⟨1⟩, ⟨⟨⟨0⟩, 16, some ⟨0⟩⟩, 1, 1⟩)] }

def v7 : r2Language.operands.Val := .scalar (.int .u8 7)
def eHeap2 : Mem.Memory :=
  ⟨[(⟨0⟩, { Mem.candidate ⟨0⟩ 16 1 1 with bytes := [.init 5 none] })], 1⟩
def eStored : MemoryRegisters r2Language witnessProfile :=
  { eStarted with
    initialized := [⟨1⟩, ⟨0⟩]
    bytes := eHeap2 }
def eStarted2 : MemoryRegisters r2Language witnessProfile :=
  { eStored with live := ⟨2⟩ :: eStored.live }
def eN : MemoryRegisters r2Language witnessProfile :=
  { eStarted2 with
    initialized := ⟨2⟩ :: eStarted2.initialized
    virtualValues := (⟨2⟩, v7) :: AList.erase eStarted2.virtualValues ⟨2⟩ }

theorem eBegins1 : eMem.Begins (language := r2Language) eQT ⟨1⟩ eStarted := by
  refine ⟨by decide, Or.inr ⟨by with_unfolding_all rfl, ⟨1, 1, .nil⟩, by with_unfolding_all rfl,
    Or.inr ⟨by decide, ⟨0⟩, 16, ⟨0⟩, eHeap1, by with_unfolding_all rfl, rfl⟩⟩⟩

theorem eWrites1 : eMem.Writes (language := r2Language) eStarted (ty := u8) ⟨⟨⟨1⟩, []⟩, .materialized⟩ v5 eStored := by
  refine ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all rfl⟩,
    fun _ => ⟨⟨1, 1, .nil⟩, by with_unfolding_all rfl, by with_unfolding_all decide⟩,
    by with_unfolding_all rfl, by with_unfolding_all rfl, fun _ => Or.inr ?_⟩
  refine ⟨⟨⟨⟨0⟩, 16, some ⟨0⟩⟩, 1, 1⟩, [(0, [.init 5 none])], by with_unfolding_all rfl,
    by with_unfolding_all rfl, fun _ => ⟨0, [.init 5 none], by simp, by simp⟩, ?_⟩
  intro offset bytes h
  simp only [List.mem_singleton, Prod.mk.injEq] at h
  obtain ⟨rfl, rfl⟩ := h
  exact ⟨by decide, by decide, by with_unfolding_all rfl⟩

theorem eTransfer : eMem.Transfer (language := r2Language)
    ⟨⟨1⟩, [⟨u8, .copy ⟨⟨⟨0⟩, []⟩, .virtual⟩⟩, ⟨u8, .literal ⟨[7]⟩⟩]⟩ eQ eN false := by
  refine ⟨[v5, v7], eQ, _, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, ?_⟩
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  refine .cons (started := eStarted) (by
      show (if eQT.live.contains ⟨1⟩ then _ else _)
      rw [show eQT.live.contains ⟨1⟩ = false by decide]; exact eBegins1) eWrites1 ?_
  refine .cons (started := eStarted2) (by
      show (if eStored.live.contains ⟨2⟩ then _ else _)
      rw [show eStored.live.contains ⟨2⟩ = false by decide]
      exact ⟨by decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩) ?_ (.nil eN)
  exact mem_write_virtual_only (mem := eMem) (q := eStarted2) (ty := u8) (x := ⟨2⟩) (val := v7)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by decide) rfl
    (fun _ h => nomatch h) (by with_unfolding_all decide) (fun h => absurd h (by decide)) _

def eReg (i : Nat) : Sigma (MemoryPlace EarlyTy) := ⟨u8, ⟨⟨⟨i⟩, []⟩, .virtual⟩⟩

def eSTerm : SpikeTerm witnessLowering := .ret (some ⟨u8, .literal ⟨[0]⟩⟩)

/-- The lowered program. Its one materialized local is `m = ⟨1⟩`, so the computed register base
is `2` and register `v` lives at root `2 + v`: the capture registers `c0, c1` are `⟨8⟩, ⟨9⟩`
(roots 10, 11), `T`'s parameter `p` is `⟨10⟩` (root 12) and `u`'s register is `⟨11⟩` (root 13).
`u`'s register is `B`'s parameter, written by the entry block `⟨4⟩`. -/
def eSSA : SpikeSSA witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some u8⟩)]
  functions := [(witnessFn, [(⟨1⟩, u8)],
    ⟨⟨4⟩, #[⟨⟨0⟩, [⟨u8, ⟨11⟩⟩], [], eSTerm, []⟩, ⟨⟨1⟩, [⟨u8, ⟨10⟩⟩], [], eSTerm, []⟩,
      ⟨⟨2⟩, [], [], eSTerm, []⟩, ⟨⟨3⟩, [⟨u8, ⟨8⟩⟩, ⟨u8, ⟨9⟩⟩], [], eSTerm, []⟩,
      ⟨⟨4⟩, [], [], .jump ⟨⟨0⟩, [⟨u8, .literal ⟨[5]⟩⟩]⟩, []⟩]⟩)]
  layouts := [(witnessFn, [(⟨1⟩, ⟨1, 1, .nil⟩)])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

theorem eFormed : eSSA.Formed := SpikeSSA.Formed.of_decide eSSA (by decide)

abbrev eRV : SpikeRegView witnessLowering witnessProfile := eSSA.regView

/-- The computed register base. -/
abbrev eBase : Nat := eSSA.baseOf witnessFn

theorem eBase_eq : eBase = 2 := by decide

theorem eCompat : FrameCompat (language := r2Language) eMem eRV witnessFn eBase where
  declsEq := rfl
  matClass := fun p hp => by
    unfold Memory.classAt eMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 => decide
    | n + 3 => cases hp
  matRootType := fun p hp => by
    unfold Memory.classAt eMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 => with_unfolding_all rfl
    | n + 3 => cases hp
  matLayout := fun p hp => by
    unfold Memory.classAt eMem at hp
    unfold Memory.layoutAt eMem
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 => decide
    | n + 3 => cases hp
  matMutable := fun p hp => by
    unfold Memory.classAt eMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 => decide
    | n + 3 => cases hp
  virtNoLayout := fun p hp => by
    unfold Memory.classAt eMem at hp
    unfold Memory.layoutAt eMem
    simp only [AList.lookup] at hp ⊢
    cases p with | mk n =>
    match n with
    | 0 | 2 => rfl
    | 1 => cases hp
    | n + 3 => cases hp
  memMatRootsBelowBase := fun p ty hp _ => by
    unfold Memory.classAt eMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 => rw [eBase_eq]; decide
    | n + 3 => cases hp
  memMatClassBelowBase := fun p hp => by
    unfold Memory.classAt eMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 => rw [eBase_eq]; decide
    | n + 3 => cases hp
  regVirtual := eSSA.regView_regVirtual eFormed witnessFn
  regVirtTyped := eSSA.regView_virtTyped witnessFn
  regClassAboveBase := eSSA.regView_classAboveBase witnessFn

def eQ' : MemoryRegisters r2Language witnessProfile :=
  ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨13⟩, v5)], [], [⟨13⟩], [⟨13⟩], [], [], []⟩,
    Mem.Memory.empty, [], [], {}, 0, false⟩

/-- The edge source states are well formed: no addresses, moves, callers or ownership. -/
theorem eQ_wf (bytes : Mem.Memory) :
    Memory.StateWF (language := r2Language) eMem { eQ with bytes := bytes } :=
  Memory.StateWF.of_unaddressed (language := r2Language) (show Memory.FrameCore eQ.toMemoryFrame by decide)
    (show eQ.initialized.Nodup by decide) (show ∀ p ∈ eQ.initialized, p ∈ eQ.live by decide)
    (fun _ h => nomatch h) (fun _ h => nomatch h) (fun _ _ h => nomatch h) rfl rfl rfl .empty

theorem eQ'_wf (bytes : Mem.Memory) :
    Memory.StateWF (language := r2Language) eRV.metaView { eQ' with bytes := bytes } :=
  Memory.StateWF.of_unaddressed (language := r2Language) (show Memory.FrameCore eQ'.toMemoryFrame by decide)
    (show eQ'.initialized.Nodup by decide) (show ∀ p ∈ eQ'.initialized, p ∈ eQ'.live by decide)
    (fun _ h => nomatch h) (fun _ h => nomatch h) (fun _ _ h => nomatch h) rfl rfl rfl .empty

def eRho0 : Rho EarlyTy witnessLowering.literal :=
  fun p => if p = ⟨0⟩ then some ⟨u8, .value ⟨11⟩⟩ else none

theorem eR0 : R (language := r2Language) eMem eRV eBase eRho0 [] [] eQ eQ' :=
  R.of_checkpoint {
    frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
    addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
    effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
    matLiveAgree := fun p hp => by
      cases p with | mk n => match n with | 0 | 2 => cases hp | 1 => decide | n + 3 => cases hp
    matInitAgree := fun p hp => by
      cases p with | mk n => match n with | 0 | 2 => cases hp | 1 => decide | n + 3 => cases hp
    regLiveValid := fun p hp => by
      simp only [eQ', List.mem_cons, List.not_mem_nil, or_false] at hp
      subst hp
      exact Or.inr ⟨by decide, rfl⟩
    virtAgree := fun x xTy hx hTy hxInit hTrk => by
      simp only [eQ, List.mem_cons, List.not_mem_nil, or_false] at hxInit
      subst hxInit
      have hEq : u8 = xTy := Option.some.inj hTy
      subst hEq
      exact ⟨.value ⟨11⟩, rfl, rfl, by decide, by decide, rfl⟩
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := fun w wTy hwTy hwLin hwInit => by
      simp only [eQ', List.mem_cons, List.not_mem_nil, or_false] at hwInit
      have hw0 : w = 11 := by
        have := PlaceId.mk.inj hwInit; rw [eBase_eq] at this; omega
      subst hw0
      have hEqTy : u8 = wTy := Option.some.inj hwTy
      subst hEqTy; cases hwLin
    linearRhoUnique := fun x _ xTy _ _ _ _ _ hTy _ hLin _ _ _ hRho _ _ => by
      by_cases h1 : x = ⟨0⟩
      · subst h1
        have hEqTy : u8 = xTy := Option.some.inj hTy
        subst hEqTy; cases hLin
      · simp [eRho0, h1] at hRho }

def eArgs : Args (MemoryRead EarlyTy witnessLowering.literal) [u8, u8] :=
  .cons (.copy ⟨⟨⟨0⟩, []⟩, .virtual⟩) (.cons (.literal ⟨[7]⟩) .nil)
def eSArgs : Args (SSARead EarlyTy witnessLowering.literal) [u8, u8] :=
  .cons (.value ⟨11⟩) (.cons (.literal ⟨[7]⟩) .nil)
def eSlots : List (EdgeSlot EarlyTy r2Language.operands.Val) :=
  [.mat u8 ⟨⟨1⟩, []⟩ ⟨8⟩ v5, .virt u8 ⟨2⟩ ⟨9⟩ v7]
def eJs : List (JumpSlot EarlyTy r2Language.operands.Val) := [⟨u8, ⟨2⟩, ⟨9⟩, ⟨10⟩, v7⟩]
def eSite : Nat → CFGSite := fun i => .jumpArg witnessFn ⟨0⟩ ⟨1⟩ i

theorem eRV_blockAt (b : BlockId) (s : MemoryRegisters r2Language witnessProfile)
    (hs : s.frame = witnessFn) :
    eRV.metaView.blockAt (language := r2Language) { s with block := b } =
      eRV.metaView.blockAt (language := r2Language) { eQ with block := b } := by
  unfold Memory.blockAt
  rw [show ({ s with block := b } : MemoryRegisters r2Language witnessProfile).frame = witnessFn from hs]
  rfl

/-- **Concrete mixed edge (item 5).** -/
theorem concrete_mixed_edge :
    ∃ qS' qL' qC' qa qt n'' vs,
      eRV.metaView.Transfer (language := r2Language) ⟨⟨2⟩, []⟩ eQ' qS' false ∧
      ExecSyntheticLoads (language := r2Language) eRV eBase [] qS' qL' ∧
      eRV.metaView.Transfer (language := r2Language)
        ⟨⟨3⟩, (decodeArgs eBase eSArgs).memoryReads⟩ qL' qC' false ∧
      eRV.metaView.readOperands (language := r2Language)
        (EdgeSlot.capReads (lang := witnessLowering) eBase eSlots) qC' = some (vs, qa) ∧
      eRV.metaView.ParamOutcome (language := r2Language)
        ((EdgeSlot.matDests eSlots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs qa qt false ∧
      eRV.metaView.Transfer (language := r2Language)
        ⟨⟨1⟩, jumpReads (lang := witnessLowering) eBase eJs⟩ qt n'' false ∧
      ∃ rho' : Rho EarlyTy witnessLowering.literal,
        R (language := r2Language) eMem eRV eBase rho' [] [] eN n'' ∧
        rho' ⟨2⟩ = some ⟨u8, .value ⟨10⟩⟩ ∧
        rho' ⟨0⟩ = some ⟨u8, .value ⟨11⟩⟩ := by
  obtain ⟨qS', qL', qC', qa, qt, n'', vs, h1, h2, h3, h4, h5, h6, rho', hR, hAt, hOther⟩ :=
    mixed_edge_simulates (language := r2Language) (mem := eMem) (rv := eRV) (base := eBase) (rho0 := eRho0) (rho1 := eRho0)
      (q := eQ) (q' := eQ') (qMid := eQ) (n := eN) (siteOf := eSite) (.jumpEdge witnessFn ⟨3⟩ ⟨1⟩)
      (S := ⟨2⟩) (C := ⟨3⟩) (T := ⟨1⟩) (mArgs := eArgs) (loads := []) (sArgs := eSArgs)
      (vals := [v5, v7])
      (blkS := ⟨⟨2⟩, [], [], eTerm, []⟩) (blkC := ⟨⟨3⟩, [eReg 10, eReg 11], [], eTerm, []⟩)
      (blkT := ⟨⟨1⟩, [eReg 12], [], eTerm, []⟩)
      (blkM := ⟨⟨1⟩, [⟨u8, ⟨⟨⟨1⟩, []⟩, .materialized⟩⟩, ⟨u8, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩], [], eTerm, []⟩)
      eSlots eJs (fun _ _ _ _ _ _ => rfl) (fun _ _ _ _ _ _ => rfl) eCompat eR0 (eQ_wf eQ.bytes)
      (eQ'_wf eQ'.bytes) trivial
      (.cons (ReadRenames.virtualCopy ⟨0⟩ (.value ⟨11⟩) rfl) (.cons (.literal _) .nil))
      ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, fun _ q1 h => ⟨trivial, fun _ _ _ => trivial⟩⟩
      (by
        intro e he
        simp only [eSlots, EdgeSlot.allCaps, List.mem_cons, List.not_mem_nil, or_false] at he
        rcases he with rfl | rfl <;> with_unfolding_all rfl)
      (by
        intro e he x sr hx
        unfold eRho0 at hx
        split at hx
        · cases hx
          simp only [eSlots, EdgeSlot.allCaps, List.mem_cons, List.not_mem_nil, or_false] at he
          rcases he with rfl | rfl <;> decide
        · cases hx)
      (by decide)
      (fun s hs => (eRV_blockAt _ s hs).trans (by with_unfolding_all rfl)) rfl
      (fun s hs => (eRV_blockAt _ s hs).trans (by with_unfolding_all rfl)) rfl rfl
      (by with_unfolding_all rfl) rfl (by with_unfolding_all rfl) rfl
      ⟨by with_unfolding_all rfl,
        ⟨by with_unfolding_all rfl, by with_unfolding_all rfl, fun h => absurd h (by decide),
          fun _ h => (nomatch h), trivial⟩⟩
      eTransfer
      (by intro j hj; rw [show j = _ from List.mem_singleton.mp hj]; exact List.mem_cons_of_mem _ List.mem_cons_self)
      (by decide)
      (by intro j hj; rw [show j = _ from List.mem_singleton.mp hj]; with_unfolding_all rfl)
      (by decide)
      (by
        intro j hj j' hj'
        rw [show j = _ from List.mem_singleton.mp hj, show j' = _ from List.mem_singleton.mp hj']
        decide)
      (by
        intro j hj z hz hzC tz r hr hid
        rw [show j = _ from List.mem_singleton.mp hj] at hid
        simp only [eN, eStarted2, eStored, List.mem_cons, List.not_mem_nil, or_false] at hz
        rcases hz with rfl | rfl | rfl
        · decide
        · cases hzC
        · have h0 : EdgeSlot.rhoAfter eRho0 eSlots ⟨0⟩ = some ⟨u8, .value ⟨11⟩⟩ := by
            simp [EdgeSlot.rhoAfter, eSlots, updateRho, eRho0]
          cases Option.some.inj (h0.symm.trans hr)
          exact absurd hid (by decide))
      (fun s hs => (eRV_blockAt _ s hs).trans (by with_unfolding_all rfl)) rfl
  refine ⟨qS', qL', qC', qa, qt, n'', vs, h1, h2, h3, h4, h5, h6, rho', hR,
    hAt _ List.mem_cons_self, ?_⟩
  rw [hOther ⟨0⟩ (by with_unfolding_all rfl) (by decide) (by decide)]
  simp [EdgeSlot.rhoAfter, eSlots, updateRho, eRho0]

/-! Exhaustion: the address space below the ceiling is occupied, except the null address. -/

def bigSize : Nat := 2 ^ 64 - 2
def eBig : Mem.Block := ⟨⟨0⟩, 1, bigSize, 1, true, false, List.replicate bigSize .uninit⟩
def eHeapX : Mem.Memory := ⟨[(⟨0⟩, eBig)], 1⟩
def xCeil : Nat := 2 ^ 64 + 2

def eQX : MemoryRegisters r2Language witnessProfile := { eQ with bytes := eHeapX }
def eQX' : MemoryRegisters r2Language witnessProfile := { eQ' with bytes := eHeapX }
def eQXT : MemoryRegisters r2Language witnessProfile := { eQX with block := ⟨1⟩, instruction := 0 }

theorem eHeapX_block {b : BlockId} {x : Mem.Block} (h : eHeapX.block b = some x) : b = ⟨0⟩ ∧ x = eBig := by
  change (if (⟨0⟩ : BlockId) = b then some eBig else none) = some x at h
  split at h
  · next hb => exact ⟨hb.symm, (Option.some.inj h).symm⟩
  · cases h

/-- The occupied heap is well formed: one live block below the ceiling. -/
theorem eHeapX_wf : eHeapX.WellFormed witnessProfile.memoryTarget where
  canonical := fun e he => by
    cases List.mem_singleton.mp he
    change (if (⟨0⟩ : BlockId) = ⟨0⟩ then some eBig else none) = some eBig
    simp
  unique := show ([⟨0⟩] : List BlockId).Nodup from List.nodup_cons.mpr ⟨nofun, List.nodup_nil⟩
  fresh := fun b x h => by obtain ⟨rfl, rfl⟩ := eHeapX_block h; decide
  sized := fun b x h => by obtain ⟨rfl, rfl⟩ := eHeapX_block h; exact List.length_replicate
  fits := fun b x h => by obtain ⟨rfl, rfl⟩ := eHeapX_block h; decide
  spaces := fun b x h => by obtain ⟨rfl, rfl⟩ := eHeapX_block h; decide
  aligned := fun b x h => by obtain ⟨rfl, rfl⟩ := eHeapX_block h; decide
  disjoint := fun b x c y hb hc hne _ _ => by
    obtain ⟨rfl, -⟩ := eHeapX_block hb
    obtain ⟨rfl, -⟩ := eHeapX_block hc
    exact (hne rfl).elim

/-- The register view's exhaustion state has its heap facts: a well-formed heap and no handle. -/
theorem eQX'_resident : ResidentHandles (language := r2Language) eRV.metaView eQX' where
  bytesWF := eHeapX_wf
  active := ⟨fun _ _ h => nomatch h⟩
  callers := fun _ h => nomatch h
  provsNodup := List.nodup_nil
def eHeapX1 : Mem.Memory := ⟨[(⟨1⟩, Mem.candidate ⟨0⟩ (2 ^ 64 - 1) 1 1), (⟨0⟩, eBig)], 2⟩
def eStartedX : MemoryRegisters r2Language witnessProfile :=
  { eQXT with
    live := ⟨1⟩ :: eQXT.live
    bytes := eHeapX1
    materialized := [(⟨1⟩, ⟨⟨⟨0⟩, 2 ^ 64 - 1, some ⟨1⟩⟩, 1, 1⟩)] }
def eHeapX2 : Mem.Memory :=
  ⟨[(⟨1⟩, { Mem.candidate ⟨0⟩ (2 ^ 64 - 1) 1 1 with bytes := [.init 5 none] }), (⟨0⟩, eBig)], 2⟩
def eStoredX : MemoryRegisters r2Language witnessProfile :=
  { eStartedX with
    initialized := [⟨1⟩, ⟨0⟩]
    bytes := eHeapX2 }
def eStartedX2 : MemoryRegisters r2Language witnessProfile :=
  { eStoredX with live := ⟨2⟩ :: eStoredX.live }
def eNX : MemoryRegisters r2Language witnessProfile :=
  { eStartedX2 with
    initialized := ⟨2⟩ :: eStartedX2.initialized
    virtualValues := (⟨2⟩, v7) :: AList.erase eStartedX2.virtualValues ⟨2⟩ }

def eParams : List (Sigma (MemoryPlace EarlyTy)) :=
  [⟨u8, ⟨⟨⟨1⟩, []⟩, .materialized⟩⟩, ⟨u8, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩]

theorem eNoSpace : ¬ eMem.ParamSpaceFits (language := r2Language) eParams eQXT := by
  intro h
  unfold Memory.ParamSpaceFits at h
  change Memory.ReservationsFit _ _ [⟨1, 1, .nil⟩] eHeapX at h
  obtain ⟨space, base, block, reserved, hAlloc, -⟩ := h
  unfold Mem.Memory.alloc at hAlloc
  dsimp only at hAlloc
  by_cases hFits : Mem.Memory.Fits witnessProfile.memoryTarget eHeapX (Mem.candidate space base 1 1)
  · obtain ⟨-, -, hLt, -, hNull, hDisj, hSp⟩ := hFits
    have hO := hDisj (⟨0⟩, eBig) List.mem_cons_self rfl
    have hNull' : base ≠ 0 := hNull Nat.one_pos
    have hLt' : base + 1 < 2 ^ 64 := hLt
    have hSp' : space = ⟨0⟩ := by
      have h : space ∈ ([⟨0⟩] : List AddrSpace) := hSp
      exact List.mem_singleton.mp h
    apply hO
    refine ⟨hSp'.symm, show 0 < bigSize by unfold bigSize; omega, Nat.one_pos, ?_, ?_⟩
    · show 1 < base + 1; omega
    · show base < 1 + bigSize; unfold bigSize; omega
  · rw [ite_eq_right hFits] at hAlloc; cases hAlloc

theorem eBeginsX : eMem.Begins (language := r2Language) eQXT ⟨1⟩ eStartedX xCeil := by
  refine ⟨by decide, Or.inr ⟨by with_unfolding_all rfl, ⟨1, 1, .nil⟩, by with_unfolding_all rfl,
    Or.inr ⟨by decide, ⟨0⟩, 2 ^ 64 - 1, ⟨1⟩, eHeapX1, by with_unfolding_all rfl, rfl⟩⟩⟩

theorem eWritesX : eMem.Writes (language := r2Language) eStartedX (ty := u8)
    ⟨⟨⟨1⟩, []⟩, .materialized⟩ v5 eStoredX xCeil := by
  refine ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all rfl⟩,
    fun _ => ⟨⟨1, 1, .nil⟩, by with_unfolding_all rfl, by with_unfolding_all decide⟩,
    by with_unfolding_all rfl, by with_unfolding_all rfl, fun _ => Or.inr ?_⟩
  refine ⟨⟨⟨⟨0⟩, 2 ^ 64 - 1, some ⟨1⟩⟩, 1, 1⟩, [(0, [.init 5 none])], by with_unfolding_all rfl,
    by with_unfolding_all rfl, fun _ => ⟨0, [.init 5 none], by simp, by simp⟩, ?_⟩
  intro offset bytes h
  simp only [List.mem_singleton, Prod.mk.injEq] at h
  obtain ⟨rfl, rfl⟩ := h
  exact ⟨by decide, by decide, by with_unfolding_all rfl⟩

theorem eWPX : eMem.WriteParams (language := r2Language) eParams [v5, v7] eQXT eNX false xCeil := by
  refine .cons (started := eStartedX) (by
      show (if eQXT.live.contains ⟨1⟩ then _ else _)
      rw [show eQXT.live.contains ⟨1⟩ = false by decide]; exact eBeginsX) eWritesX ?_
  refine .cons (started := eStartedX2) (by
      show (if eStoredX.live.contains ⟨2⟩ then _ else _)
      rw [show eStoredX.live.contains ⟨2⟩ = false by decide]
      exact ⟨by decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩) ?_ (.nil eNX)
  exact mem_write_virtual_only (mem := eMem) (q := eStartedX2) (ty := u8) (x := ⟨2⟩) (val := v7)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by decide) rfl
    (fun _ h => nomatch h) (by with_unfolding_all decide) (fun h => absurd h (by decide)) _

theorem eTransferX : eMem.Transfer (language := r2Language)
    ⟨⟨1⟩, [⟨u8, .copy ⟨⟨⟨0⟩, []⟩, .virtual⟩⟩, ⟨u8, .literal ⟨[7]⟩⟩]⟩ eQX eQXT true := by
  refine ⟨[v5, v7], eQX, _, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, ?_⟩
  simp only [Memory.ParamOutcome, ↓reduceIte]
  refine ⟨.exhausted eNoSpace, ?_, eNoSpace⟩
  show eMem.ParamsValid (language := r2Language) eParams [v5, v7] eQXT xCeil
  refine ⟨⟨fun e he => (nomatch he), fun e he _ => ?_⟩, eNX, eWPX⟩
  have he' : e = (⟨0⟩, eBig) := List.mem_singleton.mp he
  subst he'
  show 1 + bigSize < min (2 ^ 64) xCeil
  unfold bigSize xCeil; omega

theorem eRX : R (language := r2Language) eMem eRV eBase eRho0 [] [] eQX eQX' :=
  R.of_checkpoint {
    frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
    addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
    effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
    matLiveAgree := fun p hp => by
      cases p with | mk n => match n with | 0 | 2 => cases hp | 1 => decide | n + 3 => cases hp
    matInitAgree := fun p hp => by
      cases p with | mk n => match n with | 0 | 2 => cases hp | 1 => decide | n + 3 => cases hp
    regLiveValid := fun p hp => by
      simp only [eQX', eQ', List.mem_cons, List.not_mem_nil, or_false] at hp
      subst hp
      exact Or.inr ⟨by decide, rfl⟩
    virtAgree := fun x xTy hx hTy hxInit hTrk => by
      simp only [eQX, eQ, List.mem_cons, List.not_mem_nil, or_false] at hxInit
      subst hxInit
      have hEq : u8 = xTy := Option.some.inj hTy
      subst hEq
      exact ⟨.value ⟨11⟩, rfl, rfl, by decide, by decide, rfl⟩
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := fun w wTy hwTy hwLin hwInit => by
      simp only [eQX', eQ', List.mem_cons, List.not_mem_nil, or_false] at hwInit
      have hw0 : w = 11 := by
        have := PlaceId.mk.inj hwInit; rw [eBase_eq] at this; omega
      subst hw0
      have hEqTy : u8 = wTy := Option.some.inj hwTy
      subst hEqTy; cases hwLin
    linearRhoUnique := fun x _ xTy _ _ _ _ _ hTy _ hLin _ _ _ hRho _ _ => by
      by_cases h1 : x = ⟨0⟩
      · subst h1
        have hEqTy : u8 = xTy := Option.some.inj hTy
        subst hEqTy; cases hLin
      · simp [eRho0, h1] at hRho }


/-- **Concrete mixed edge under exhaustion (item 5).** -/
theorem concrete_mixed_edge_exhaustion :
    eMem.Transfer (language := r2Language)
      ⟨⟨1⟩, [⟨u8, .copy ⟨⟨⟨0⟩, []⟩, .virtual⟩⟩, ⟨u8, .literal ⟨[7]⟩⟩]⟩ eQX eQXT true ∧
    ∃ qS' qL' qC' qa vs,
      eRV.metaView.Transfer (language := r2Language) ⟨⟨2⟩, []⟩ eQX' qS' false ∧
      ExecSyntheticLoads (language := r2Language) eRV eBase [] qS' qL' ∧
      eRV.metaView.Transfer (language := r2Language)
        ⟨⟨3⟩, (decodeArgs eBase eSArgs).memoryReads⟩ qL' qC' false ∧
      eRV.metaView.readOperands (language := r2Language)
        (EdgeSlot.capReads (lang := witnessLowering) eBase eSlots) qC' = some (vs, qa) ∧
      eRV.metaView.ParamOutcome (language := r2Language)
        ((EdgeSlot.matDests eSlots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs qa qa true := by
  refine ⟨eTransferX, ?_⟩
  exact mixed_edge_exhaustion (language := r2Language) (mem := eMem) (rv := eRV) (base := eBase)
      (rh' := eQX'_resident)
      (rho0 := eRho0) (rho1 := eRho0)
      (q := eQX) (q' := eQX') (qMid := eQX) (nX := eQXT) (siteOf := eSite)
      (S := ⟨2⟩) (C := ⟨3⟩) (T := ⟨1⟩) (mArgs := eArgs) (loads := []) (sArgs := eSArgs)
      (vals := [v5, v7])
      (blkS := ⟨⟨2⟩, [], [], eTerm, []⟩) (blkC := ⟨⟨3⟩, [eReg 10, eReg 11], [], eTerm, []⟩)
      (blkM := ⟨⟨1⟩, [⟨u8, ⟨⟨⟨1⟩, []⟩, .materialized⟩⟩, ⟨u8, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩], [], eTerm, []⟩)
      eSlots (fun _ _ _ _ _ _ => rfl) (fun _ _ _ _ _ _ => rfl) eCompat eRX (eQ_wf eHeapX)
      (eQ'_wf eHeapX) trivial
      (.cons (ReadRenames.virtualCopy ⟨0⟩ (.value ⟨11⟩) rfl) (.cons (.literal _) .nil))
      ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, fun _ q1 h => ⟨trivial, fun _ _ _ => trivial⟩⟩
      (by
        intro e he
        simp only [eSlots, EdgeSlot.allCaps, List.mem_cons, List.not_mem_nil, or_false] at he
        rcases he with rfl | rfl <;> with_unfolding_all rfl)
      (by
        intro e he x sr hx
        unfold eRho0 at hx
        split at hx
        · cases hx
          simp only [eSlots, EdgeSlot.allCaps, List.mem_cons, List.not_mem_nil, or_false] at he
          rcases he with rfl | rfl <;> decide
        · cases hx)
      (by decide)
      (fun s hs => (eRV_blockAt _ s hs).trans (by with_unfolding_all rfl)) rfl
      (fun s hs => (eRV_blockAt _ s hs).trans (by with_unfolding_all rfl)) rfl rfl
      (by with_unfolding_all rfl) rfl (by with_unfolding_all rfl) rfl
      ⟨by with_unfolding_all rfl,
        ⟨by with_unfolding_all rfl, by with_unfolding_all rfl, fun h => absurd h (by decide),
          fun _ h => (nomatch h), trivial⟩⟩
      eTransferX

end EdgeWitness
end Concrete.Memory.SSARenamingSpike
