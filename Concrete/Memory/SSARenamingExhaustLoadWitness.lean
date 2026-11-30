import Concrete.Memory.SSARenamingEdgeLoadWitness

/-!
# A split-block load before exhaustion (IR1 spike, unsealed; gap 7)

The edge of `SSARenamingEdgeLoadWitness` (first source argument the materialized root `s`,
loaded in the split block `S`), with the address space below the ceiling occupied, so the
edge's materialized parameter `m` does not fit.

- **`Memory`** aborts the whole edge atomically. `Memory.Step` commits
  `{q with resourceExhausted := true}`, the state before the edge
  (`Memory.step_exhausted_eq`).
- **`RegView`** has already taken the split block's `jumpArg` load step
  (`v3 ← load copy s`) and the capture jump as ordinary steps. Only its synthetic `transfer`
  exhausts, so its state at exhaustion is not related to `Memory`'s by `R`.
- **Observation.** An exhausted state observes `.resourceExhausted` whatever else it holds
  (`terminalObservation_exhausted`). So the terminal observations agree: after exhaustion the
  simulation relates the two runs by their observation, not by `R` (`exhaust_after_load`).

**Gap (the `.move` form).** `Own.move` refuses a `Copy` owner (OD60), so a `.move` load needs a
non-`Copy` materialized root. The witness programs have none, so this file uses the copy load.
The observation argument does not depend on the read mode, since `terminalObservation_exhausted`
holds for every state. A concrete `.move` instance needs a program with a linear materialized
root, which is a next step.
-/

namespace Concrete.Memory.SSARenamingSpike
namespace ExhaustLoadWitness
open EdgeWitness (u8 v5 v7 eTerm eReg eHeapX eBig bigSize xCeil eHeapX1 eHeapX2 eParams)
open EdgeLoadWitness (eMem eRV eCompat eQ eQ' eRho0 eSlots eSite eRV_blockAt)
open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

/-- **An exhausted state observes `.resourceExhausted`**, for any program and any other state
content. -/
theorem terminalObservation_exhausted {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (memory : Memory lang profile)
    (s : MemoryRegisters language profile) (h : s.resourceExhausted = true) :
    memory.terminalObservation s = some .resourceExhausted := by
  unfold Memory.terminalObservation
  simp [h]

/-- **An exhausting `Memory` step commits the pre-step state.** -/
theorem Memory.step_exhausted_eq {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {memory : Memory lang profile}
    {s n : MemoryRegisters language profile} (h : memory.Step s n) (hn : n.resourceExhausted = true) :
    n = { s with resourceExhausted := true } := by
  unfold Memory.Step at h
  split at h
  · exact h.elim
  · first | exact h.1 | (simp only [hn, ↓reduceIte] at h; exact h.1)

/-- Inverting the first load of a load prefix. -/
theorem ExecSyntheticLoads.cons_inv {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {rv : SpikeRegView lang profile}
    {base : Nat} {site : CFGSite} {mode : ReadMode} {ty : language.operands.Ty}
    {dst : SSAValue language.operands.Ty ty} {src : Place language.operands.Ty ty}
    {rest : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {q0 q2 : MemoryRegisters language profile}
    (h : ExecSyntheticLoads rv base (.synthetic site (.load mode dst src) :: rest) q0 q2) :
    ∃ q1, rv.opStep q0 q1 (.synthetic site (.load mode (BIR.register base dst) ⟨src, .materialized⟩)) false ∧
      ExecSyntheticLoads rv base rest q1 q2 := by
  cases h with
  | load hStep hRest => exact ⟨_, hStep, hRest⟩

def eArgsM : Args (MemoryRead EarlyTy witnessLowering.literal) [u8, u8] :=
  .cons (.copy ⟨⟨⟨3⟩, []⟩, .materialized⟩) (.cons (.literal ⟨[7]⟩) .nil)
def eSArgs : Args (SSARead EarlyTy witnessLowering.literal) [u8, u8] :=
  .cons (.value ⟨3⟩) (.cons (.literal ⟨[7]⟩) .nil)
/-- The split block's one load: `v3 ← load copy s` (register `13`). -/
def eLoadsM : List (RegOp (SpikeSSAInst witnessLowering) (SyntheticInst witnessLowering)) :=
  [.synthetic (eSite 0) (.load .copy (⟨3⟩ : SSAValue EarlyTy u8) ⟨⟨3⟩, []⟩)]

def eQX : MemoryRegisters r2Language witnessProfile := { eQ with bytes := eHeapX }
def eQX' : MemoryRegisters r2Language witnessProfile := { eQ' with bytes := eHeapX }
def eQXT : MemoryRegisters r2Language witnessProfile := { eQX with block := ⟨1⟩, instruction := 0 }
def eStartedX : MemoryRegisters r2Language witnessProfile :=
  { eQXT with
    live := ⟨1⟩ :: eQXT.live
    bytes := eHeapX1
    materialized := (⟨1⟩, ⟨⟨⟨0⟩, 2 ^ 64 - 1, some ⟨1⟩⟩, 1, 1⟩) :: eQXT.materialized }
def eStoredX : MemoryRegisters r2Language witnessProfile :=
  { eStartedX with
    initialized := ⟨1⟩ :: eStartedX.initialized
    bytes := eHeapX2 }
def eStartedX2 : MemoryRegisters r2Language witnessProfile :=
  { eStoredX with live := ⟨2⟩ :: eStoredX.live }
def eNX : MemoryRegisters r2Language witnessProfile :=
  { eStartedX2 with
    initialized := ⟨2⟩ :: eStartedX2.initialized
    virtualValues := (⟨2⟩, v7) :: AList.erase eStartedX2.virtualValues ⟨2⟩ }

theorem eReadM : eMem.readOperands (language := r2Language) eArgsM.memoryReads eQX =
    some ([v5, v7], eQX) := by with_unfolding_all rfl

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
  refine ⟨by with_unfolding_all decide, Or.inr ⟨by with_unfolding_all rfl, ⟨1, 1, .nil⟩,
    by with_unfolding_all rfl,
    Or.inr ⟨by with_unfolding_all decide, ⟨0⟩, 2 ^ 64 - 1, ⟨1⟩, eHeapX1, by with_unfolding_all rfl,
      rfl⟩⟩⟩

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
      rw [show eQXT.live.contains ⟨1⟩ = false by with_unfolding_all decide]; exact eBeginsX) eWritesX ?_
  refine .cons (started := eStartedX2) (by
      show (if eStoredX.live.contains ⟨2⟩ then _ else _)
      rw [show eStoredX.live.contains ⟨2⟩ = false by with_unfolding_all decide]
      exact ⟨by with_unfolding_all decide, Or.inl ⟨by with_unfolding_all rfl, rfl⟩⟩) ?_ (.nil eNX)
  exact mem_write_virtual_only (mem := eMem) (q := eStartedX2) (ty := u8) (x := ⟨2⟩) (val := v7)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all decide) rfl
    (fun _ h => nomatch h)
    (by with_unfolding_all decide) (fun h => absurd h (by with_unfolding_all decide)) _

/-- **The `Memory` edge exhausts.** -/
theorem eTransferXM : eMem.Transfer (language := r2Language) ⟨⟨1⟩, eArgsM.memoryReads⟩ eQX eQXT true := by
  refine ⟨[v5, v7], eQX, _, eReadM, by with_unfolding_all rfl, rfl, ?_⟩
  simp only [Memory.ParamOutcome, ↓reduceIte]
  refine ⟨.exhausted eNoSpace, ?_, eNoSpace⟩
  show eMem.ParamsValid (language := r2Language) eParams [v5, v7] eQXT xCeil
  refine ⟨⟨fun e he => (nomatch he), fun e he _ => ?_⟩,
    eNX, eWPX⟩
  have he' : e = (⟨0⟩, eBig) := List.mem_singleton.mp he
  subst he'
  show 1 + bigSize < min (2 ^ 64) xCeil
  unfold bigSize xCeil; omega

theorem eRX : R (language := r2Language) eMem eRV r2Base eRho0 [] [] eQX eQX' :=
  R.of_checkpoint {
    frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
    addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
    effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
    matKeysMat := (fun _ he => by cases he),
    initNodupMem := by decide, initNodupReg := by decide,
    ownBounded := Own.OwnIdsBounded.empty,
    noVirtAddrMem := fun _ _ => rfl, noVirtAddrReg := fun _ _ => rfl,
    noVirtMovedMem := (fun _ _ _ h => nomatch h),
    noVirtMovedReg := (fun _ _ _ h => nomatch h),
    noVirtZeroMem := fun root val hm => by
      simp only [eQX, eQ, List.mem_cons, List.not_mem_nil, or_false] at hm
      have hR := (Prod.mk.inj hm).1; subst hR; decide
    noVirtZeroReg := fun root val hm => by
      simp only [eQX', eQ', List.mem_cons, List.not_mem_nil, or_false] at hm
      have hR := (Prod.mk.inj hm).1; subst hR; decide
    matLiveAgree := fun p hp => by
      cases p with | mk n => match n with | 0 | 2 => cases hp | 1 | 3 => decide | n + 4 => cases hp
    matInitAgree := fun p hp => by
      cases p with | mk n => match n with | 0 | 2 => cases hp | 1 | 3 => decide | n + 4 => cases hp
    regLiveValid := fun p hp => by
      simp only [eQX', eQ', List.mem_cons, List.not_mem_nil, or_false] at hp
      subst hp
      exact Or.inl ⟨rfl, by decide⟩
    virtAgree := fun x xTy hx hTy hxInit hTrk => by
      simp only [eQX, eQ, List.mem_cons, List.not_mem_nil, or_false] at hxInit
      subst hxInit
      cases hx
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := fun w wTy hwTy hwLin hwInit => by
      simp only [eQX', eQ', List.mem_cons, List.not_mem_nil, or_false] at hwInit
      have := PlaceId.mk.inj hwInit; dsimp [r2Base] at this; omega
    linearRhoUnique := fun _ _ _ _ _ _ _ _ _ _ _ _ _ _ hRho _ _ => by
      simp [eRho0] at hRho }

/-- **A split-block load before exhaustion (gap 7).**
- `Memory` takes the edge exhausting: its step commits the pre-edge state with the flag set.
- The `RegView` enters `S`, takes the `jumpArg` load step (`opStep` of the synthetic load) and
  the capture jump as ordinary steps, and only its synthetic `transfer` exhausts.
- Both exhausted states observe `.resourceExhausted`. -/
theorem exhaust_after_load :
    eMem.Transfer (language := r2Language) ⟨⟨1⟩, eArgsM.memoryReads⟩ eQX eQXT true ∧
    ∃ qS' qL' qC' qa vs,
      eRV.metaView.Transfer (language := r2Language) ⟨⟨2⟩, []⟩ eQX' qS' false ∧
      ExecSyntheticLoads (language := r2Language) eRV r2Base eLoadsM qS' qL' ∧
      (∃ q1, eRV.opStep (language := r2Language) qS' q1
        (.synthetic (eSite 0) (.load .copy (BIR.register r2Base (⟨3⟩ : SSAValue EarlyTy u8))
          ⟨⟨⟨3⟩, []⟩, .materialized⟩)) false) ∧
      eRV.metaView.Transfer (language := r2Language)
        ⟨⟨3⟩, (decodeArgs r2Base eSArgs).memoryReads⟩ qL' qC' false ∧
      eRV.metaView.readOperands (language := r2Language)
        (EdgeSlot.capReads (lang := witnessLowering) r2Base eSlots) qC' = some (vs, qa) ∧
      eRV.metaView.ParamOutcome (language := r2Language)
        ((EdgeSlot.matDests eSlots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs qa qa true ∧
      eMem.terminalObservation (language := r2Language) { eQX with resourceExhausted := true } =
        some .resourceExhausted ∧
      eRV.metaView.terminalObservation (language := r2Language) { qa with resourceExhausted := true } =
        some .resourceExhausted := by
  obtain ⟨qS', qL', qC', qa, vs, h1, h2, h3, h4, h5⟩ :=
    mixed_edge_exhaustion (language := r2Language) (mem := eMem) (rv := eRV) (base := r2Base)
      (rho0 := eRho0) (rho1 := eRho0)
      (q := eQX) (q' := eQX') (qMid := eQX) (nX := eQXT) (siteOf := eSite)
      (S := ⟨2⟩) (C := ⟨3⟩) (T := ⟨1⟩) (mArgs := eArgsM) (loads := eLoadsM) (sArgs := eSArgs)
      (vals := [v5, v7])
      (blkS := ⟨⟨2⟩, [], [], eTerm, []⟩) (blkC := ⟨⟨3⟩, [eReg 10, eReg 11], [], eTerm, []⟩)
      (blkM := ⟨⟨1⟩, [⟨u8, ⟨⟨⟨1⟩, []⟩, .materialized⟩⟩, ⟨u8, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩], [], eTerm, []⟩)
      eSlots eCompat eRX
      ⟨rfl, rfl, rfl, fun _ _ h => by simp [eRho0] at h, by decide, trivial⟩
      (.cons (ReadRenames.materializedLoad .copy ⟨⟨3⟩, []⟩ ⟨3⟩ fun _ _ h => by simp [eRho0] at h)
        (.cons (.literal _) .nil))
      ⟨rfl, fun _ _ _ => ⟨trivial, fun _ _ _ => trivial⟩⟩
      (by
        intro e he
        simp only [eSlots, EdgeSlot.allCaps, List.mem_cons, List.not_mem_nil, or_false] at he
        rcases he with rfl | rfl <;> with_unfolding_all rfl)
      (fun _ _ _ _ hx => by simp [eRho0] at hx)
      (by decide)
      (fun s hs => (eRV_blockAt _ s hs).trans (by with_unfolding_all rfl)) rfl
      (fun s hs => (eRV_blockAt _ s hs).trans (by with_unfolding_all rfl)) rfl rfl
      eReadM rfl (by with_unfolding_all rfl) rfl
      ⟨by with_unfolding_all rfl,
        (by intro s hs; rw [List.mem_singleton.mp hs]; decide),
        ⟨by with_unfolding_all rfl, by with_unfolding_all rfl, fun h => absurd h (by decide),
          fun _ h => (nomatch h), trivial⟩⟩
      eTransferXM
  have hLoad : ∃ q1, eRV.opStep (language := r2Language) qS' q1
      (.synthetic (eSite 0) (.load .copy (BIR.register r2Base (⟨3⟩ : SSAValue EarlyTy u8))
        ⟨⟨⟨3⟩, []⟩, .materialized⟩)) false := by
    obtain ⟨q1, hStep, -⟩ := ExecSyntheticLoads.cons_inv h2
    exact ⟨q1, hStep⟩
  exact ⟨eTransferXM, qS', qL', qC', qa, vs, h1, h2, hLoad, h3, h4, h5,
    terminalObservation_exhausted _ _ rfl, terminalObservation_exhausted _ _ rfl⟩

end ExhaustLoadWitness
end Concrete.Memory.SSARenamingSpike
