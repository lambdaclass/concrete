import Concrete.Memory.SSARenamingEdgeWitness
import Concrete.Memory.SSARenamingReady

/-!
# Repeated materialized parameter root witness (IR1 spike, unsealed)

The sealed `VirtualParamDestinations` (Formation.lean) requires distinct virtual parameter
roots only: "materialized destinations are written in order and may overlap". This witness
is an edge `B → T(m, m)` whose target has two materialized parameters on the same root `m : u8`.
The source arguments are `copy u` (5) and the literal `7`; `Memory` begins `m`, writes 5, skips
the second `Begins` (the root is live) and writes 7, so the last write wins.

- `repeat_slotsOK`: the slots are accepted. `SlotsOK` is derived by `SlotsOK.of_writeParams` from
  the `Memory` parameter write and the sealed `VirtualParamDestinations` of the block's
  parameters; no distinctness of materialized roots is asked for.
- `concrete_repeat_edge`: the edge is simulated (`mixed_edge_simulates`). The `RegView`
  `transfer` writes `m` twice in the same order on the same heap, and `R` holds again.
-/

namespace Concrete.Memory.SSARenamingSpike
namespace RepeatParamWitness
open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface
open EdgeWitness

def rMem : Memory witnessLowering witnessProfile :=
  { eMem with
    functions := [(witnessFn,
      [(⟨0⟩, u8), (⟨1⟩, u8), (⟨2⟩, u8)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], [], eTerm, []⟩,
        ⟨⟨1⟩, [⟨u8, ⟨⟨⟨1⟩, []⟩, .materialized⟩⟩, ⟨u8, ⟨⟨⟨1⟩, []⟩, .materialized⟩⟩], [], eTerm, []⟩]⟩)]
    mutableLocals := [(witnessFn, [⟨1⟩])] }

/-- The lowered program: as `eSSA`, except that `T` has no register parameter (both its
parameters are materialized) and `m` is mutable. The base is `2`: the capture registers are
`⟨8⟩, ⟨9⟩` (roots 10, 11) and `u`'s register is `⟨11⟩` (root 13). -/
def rSSA : SpikeSSA witnessLowering witnessProfile :=
  { eSSA with
    functions := [(witnessFn, [(⟨1⟩, u8)],
      ⟨⟨4⟩, #[⟨⟨0⟩, [⟨u8, ⟨11⟩⟩], [], eSTerm, []⟩, ⟨⟨1⟩, [], [], eSTerm, []⟩,
        ⟨⟨2⟩, [], [], eSTerm, []⟩, ⟨⟨3⟩, [⟨u8, ⟨8⟩⟩, ⟨u8, ⟨9⟩⟩], [], eSTerm, []⟩,
        ⟨⟨4⟩, [], [], .jump ⟨⟨0⟩, [⟨u8, .literal ⟨[5]⟩⟩]⟩, []⟩]⟩)]
    mutableLocals := [(witnessFn, [⟨1⟩])] }

theorem rFormed : rSSA.Formed := SpikeSSA.Formed.of_decide rSSA (by decide)

abbrev rRV : SpikeRegView witnessLowering witnessProfile := rSSA.regView

/-- The computed register base. -/
abbrev rBase : Nat := rSSA.baseOf witnessFn

theorem rBase_eq : rBase = 2 := by decide

/-- The block parameters satisfy the sealed `VirtualParamsWF` (no virtual parameter at all). -/
theorem rMem_virtualParamsWF : rMem.VirtualParamsWF := by
  rw [← Memory.checkVirtualParams_iff]; with_unfolding_all decide

theorem rCompat : FrameCompat (language := r2Language) rMem rRV witnessFn rBase where
  declsEq := rfl
  matClass := fun p hp => by
    unfold Memory.classAt rMem eMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 => decide
    | n + 3 => cases hp
  matRootType := fun p hp => by
    unfold Memory.classAt rMem eMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 => with_unfolding_all rfl
    | n + 3 => cases hp
  matLayout := fun p hp => by
    unfold Memory.classAt rMem eMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 => decide
    | n + 3 => cases hp
  matMutable := fun p hp => by
    unfold Memory.classAt rMem eMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 => decide
    | n + 3 => cases hp
  virtNoLayout := eCompat.virtNoLayout
  memMatRootsBelowBase := fun p ty hp _ => by
    unfold Memory.classAt rMem eMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 => rw [rBase_eq]; decide
    | n + 3 => cases hp
  memMatClassBelowBase := fun p hp => by
    unfold Memory.classAt rMem eMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 => rw [rBase_eq]; decide
    | n + 3 => cases hp
  regVirtual := rSSA.regView_regVirtual rFormed witnessFn
  regVirtTyped := rSSA.regView_virtTyped witnessFn
  regClassAboveBase := rSSA.regView_classAboveBase witnessFn

def rHeap3 : Mem.Memory :=
  ⟨[(⟨0⟩, { Mem.candidate ⟨0⟩ 16 1 1 with bytes := [.init 7 none] })], 1⟩
def rN : MemoryRegisters r2Language witnessProfile := { eStored with bytes := rHeap3 }

theorem rBegins1 : rMem.Begins (language := r2Language) eQT ⟨1⟩ eStarted := by
  refine ⟨by decide, Or.inr ⟨by with_unfolding_all rfl, ⟨1, 1, .nil⟩, by with_unfolding_all rfl,
    Or.inr ⟨by decide, ⟨0⟩, 16, ⟨0⟩, eHeap1, by with_unfolding_all rfl, rfl⟩⟩⟩

theorem rWrites1 : rMem.Writes (language := r2Language) eStarted (ty := u8) ⟨⟨⟨1⟩, []⟩, .materialized⟩ v5 eStored := by
  refine ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all rfl⟩,
    fun _ => ⟨⟨1, 1, .nil⟩, by with_unfolding_all rfl, by with_unfolding_all decide⟩,
    by with_unfolding_all rfl, by with_unfolding_all rfl, fun _ => Or.inr ?_⟩
  refine ⟨⟨⟨⟨0⟩, 16, some ⟨0⟩⟩, 1, 1⟩, [(0, [.init 5 none])], by with_unfolding_all rfl,
    by with_unfolding_all rfl, fun _ => ⟨0, [.init 5 none], by simp, by simp⟩, ?_⟩
  intro offset bytes h
  simp only [List.mem_singleton, Prod.mk.injEq] at h
  obtain ⟨rfl, rfl⟩ := h
  exact ⟨by decide, by decide, by with_unfolding_all rfl⟩

/-- The second write to the same (live, initialized) root overwrites its byte. -/
theorem rWrites2 : rMem.Writes (language := r2Language) eStored (ty := u8) ⟨⟨⟨1⟩, []⟩, .materialized⟩ v7 rN := by
  refine ⟨⟨by with_unfolding_all decide, fun h => by with_unfolding_all rfl⟩,
    fun _ => ⟨⟨1, 1, .nil⟩, by with_unfolding_all rfl, by with_unfolding_all decide⟩,
    by with_unfolding_all rfl, by with_unfolding_all rfl, fun _ => Or.inr ?_⟩
  refine ⟨⟨⟨⟨0⟩, 16, some ⟨0⟩⟩, 1, 1⟩, [(0, [.init 7 none])], by with_unfolding_all rfl,
    by with_unfolding_all rfl, fun _ => ⟨0, [.init 7 none], by simp, by simp⟩, ?_⟩
  intro offset bytes h
  simp only [List.mem_singleton, Prod.mk.injEq] at h
  obtain ⟨rfl, rfl⟩ := h
  exact ⟨by decide, by decide, by with_unfolding_all rfl⟩

def rParams : List (Sigma (MemoryPlace EarlyTy)) :=
  [⟨u8, ⟨⟨⟨1⟩, []⟩, .materialized⟩⟩, ⟨u8, ⟨⟨⟨1⟩, []⟩, .materialized⟩⟩]

theorem rWP : rMem.WriteParams (language := r2Language) rParams [v5, v7] eQT rN false := by
  refine .cons (started := eStarted) (by
      show (if eQT.live.contains ⟨1⟩ then _ else _)
      rw [show eQT.live.contains ⟨1⟩ = false by decide]; exact rBegins1) rWrites1 ?_
  refine .cons (started := eStored) (by
      show (if eStored.live.contains ⟨1⟩ then _ else _)
      rw [show eStored.live.contains ⟨1⟩ = true by decide]; simp only [↓reduceIte]) rWrites2 (.nil rN)

theorem rTransfer : rMem.Transfer (language := r2Language)
    ⟨⟨1⟩, [⟨u8, .copy ⟨⟨⟨0⟩, []⟩, .virtual⟩⟩, ⟨u8, .literal ⟨[7]⟩⟩]⟩ eQ rN false := by
  refine ⟨[v5, v7], eQ, _, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, ?_⟩
  simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  exact rWP


theorem rQ_wf (bytes : Mem.Memory) :
    Memory.StateWF (language := r2Language) rMem { eQ with bytes := bytes } :=
  Memory.StateWF.of_unaddressed (language := r2Language) (show Memory.FrameCore eQ.toMemoryFrame by decide)
    (show eQ.initialized.Nodup by decide) (show ∀ p ∈ eQ.initialized, p ∈ eQ.live by decide)
    (fun _ h => nomatch h) (fun _ h => nomatch h) (fun _ _ h => nomatch h) rfl rfl rfl .empty

theorem rQ'_wf (bytes : Mem.Memory) :
    Memory.StateWF (language := r2Language) rRV.metaView { eQ' with bytes := bytes } :=
  Memory.StateWF.of_unaddressed (language := r2Language) (show Memory.FrameCore eQ'.toMemoryFrame by decide)
    (show eQ'.initialized.Nodup by decide) (show ∀ p ∈ eQ'.initialized, p ∈ eQ'.live by decide)
    (fun _ h => nomatch h) (fun _ h => nomatch h) (fun _ _ h => nomatch h) rfl rfl rfl .empty

theorem rR0 : R (language := r2Language) rMem rRV rBase eRho0 [] [] eQ eQ' :=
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
        have := PlaceId.mk.inj hwInit; rw [rBase_eq] at this; omega
      subst hw0
      have hEqTy : u8 = wTy := Option.some.inj hwTy
      subst hEqTy; cases hwLin
    linearRhoUnique := fun x _ xTy _ _ _ _ _ hTy _ hLin _ _ _ hRho _ _ => by
      by_cases h1 : x = ⟨0⟩
      · subst h1
        have hEqTy : u8 = xTy := Option.some.inj hTy
        subst hEqTy; cases hLin
      · simp [eRho0, h1] at hRho }

/-- Both parameters name the materialized root `1`. -/
def rSlots : List (EdgeSlot EarlyTy r2Language.operands.Val) :=
  [.mat u8 ⟨⟨1⟩, []⟩ ⟨8⟩ v5, .mat u8 ⟨⟨1⟩, []⟩ ⟨9⟩ v7]

/-- **The repeated materialized root is accepted.** `SlotsOK` is derived from the `Memory`
parameter write and the sealed `VirtualParamDestinations` of the target block, though the two
slots share their root. -/
theorem repeat_slotsOK : SlotsOK (language := r2Language) rMem eQ rSlots := by
  have hVP : VirtualParamDestinations (rSlots.map EdgeSlot.memParam) := by
    simp only [VirtualParamDestinations]; decide
  have hW : rMem.WriteParams (language := r2Language) (rSlots.map EdgeSlot.memParam)
      [v5, v7] eQT rN false := rWP
  exact SlotsOK.mono_sub (q := eQT) (n := eQ) rfl (fun _ h => h)
    (SlotsOK.of_writeParams (language := r2Language) (mem := rMem) rSlots hVP (q := eQT)
      (Memory.StateWF.congr (q := eQ) (q' := eQT) (rQ_wf eQ.bytes)) hW)

theorem rRV_blockAt (b : BlockId) (s : MemoryRegisters r2Language witnessProfile)
    (hs : s.frame = witnessFn) :
    rRV.metaView.blockAt (language := r2Language) { s with block := b } =
      rRV.metaView.blockAt (language := r2Language) { eQ with block := b } := by
  unfold Memory.blockAt
  rw [show ({ s with block := b } : MemoryRegisters r2Language witnessProfile).frame = witnessFn from hs]
  rfl

/-- **The repeated materialized root is simulated.** From checkpoint `R` before the edge, the
`RegView` split run writes the root twice in the source order, and `R` holds again after it. -/
theorem concrete_repeat_edge :
    ∃ qS' qL' qC' qa qt n'' vs,
      rRV.metaView.Transfer (language := r2Language) ⟨⟨2⟩, []⟩ eQ' qS' false ∧
      ExecSyntheticLoads (language := r2Language) rRV rBase [] qS' qL' ∧
      rRV.metaView.Transfer (language := r2Language)
        ⟨⟨3⟩, (decodeArgs rBase eSArgs).memoryReads⟩ qL' qC' false ∧
      rRV.metaView.readOperands (language := r2Language)
        (EdgeSlot.capReads (lang := witnessLowering) rBase rSlots) qC' = some (vs, qa) ∧
      rRV.metaView.ParamOutcome (language := r2Language)
        ((EdgeSlot.matDests rSlots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs qa qt false ∧
      rRV.metaView.Transfer (language := r2Language) ⟨⟨1⟩, []⟩ qt n'' false ∧
      ∃ rho' : Rho EarlyTy witnessLowering.literal,
        R (language := r2Language) rMem rRV rBase rho' [] [] rN n'' := by
  obtain ⟨qS', qL', qC', qa, qt, n'', vs, h1, h2, h3, h4, h5, h6, rho', hR, -, -⟩ :=
    mixed_edge_simulates (language := r2Language) (mem := rMem) (rv := rRV) (base := rBase)
      (rho0 := eRho0) (rho1 := eRho0)
      (q := eQ) (q' := eQ') (qMid := eQ) (n := rN) (siteOf := eSite) (.jumpEdge witnessFn ⟨3⟩ ⟨1⟩)
      (S := ⟨2⟩) (C := ⟨3⟩) (T := ⟨1⟩) (mArgs := eArgs) (loads := []) (sArgs := eSArgs)
      (vals := [v5, v7])
      (blkS := ⟨⟨2⟩, [], [], eTerm, []⟩) (blkC := ⟨⟨3⟩, [eReg 10, eReg 11], [], eTerm, []⟩)
      (blkT := ⟨⟨1⟩, [], [], eTerm, []⟩)
      (blkM := ⟨⟨1⟩, rParams, [], eTerm, []⟩)
      rSlots [] (fun _ _ _ _ _ _ => rfl) (fun _ _ _ _ _ _ => rfl) rCompat rR0 (rQ_wf eQ.bytes)
      (rQ'_wf eQ'.bytes) trivial
      (.cons (ReadRenames.virtualCopy ⟨0⟩ (.value ⟨11⟩) rfl) (.cons (.literal _) .nil))
      ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, fun _ q1 h => ⟨trivial, fun _ _ _ => trivial⟩⟩
      (by
        intro e he
        simp only [rSlots, EdgeSlot.allCaps, List.mem_cons, List.not_mem_nil, or_false] at he
        rcases he with rfl | rfl <;> with_unfolding_all rfl)
      (by
        intro e he x sr hx
        unfold eRho0 at hx
        split at hx
        · cases hx
          simp only [rSlots, EdgeSlot.allCaps, List.mem_cons, List.not_mem_nil, or_false] at he
          rcases he with rfl | rfl <;> decide
        · cases hx)
      (by decide)
      (fun s hs => (rRV_blockAt _ s hs).trans (by with_unfolding_all rfl)) rfl
      (fun s hs => (rRV_blockAt _ s hs).trans (by with_unfolding_all rfl)) rfl rfl
      (by with_unfolding_all rfl) rfl (by with_unfolding_all rfl) rfl
      repeat_slotsOK
      rTransfer
      (fun _ h => nomatch h) List.nodup_nil (fun _ h => nomatch h) List.nodup_nil
      (fun _ h => nomatch h) (fun _ h => nomatch h)
      (fun s hs => (rRV_blockAt _ s hs).trans (by with_unfolding_all rfl)) rfl
  exact ⟨qS', qL', qC', qa, qt, n'', vs, h1, h2, h3, h4, h5, h6, rho', hR⟩

end RepeatParamWitness
end Concrete.Memory.SSARenamingSpike
