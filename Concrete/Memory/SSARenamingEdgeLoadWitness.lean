import Concrete.Memory.SSARenamingEdgeWitness

/-!
# Concrete mixed edge with a split-block load (IR1 spike, unsealed)

Condition A of the edge theorem with `loads ≠ []`: the edge `B → T(m, x)` of
`SSARenamingEdgeWitness`, but its first source argument is `copy s` for a materialized root
`s : u8` (zero-sized layout, value held in `zeroValues`), not a virtual root. The split block
`S` therefore runs one `jumpArg` load `v ← load copy s` before the capture jump, and the
capture jump reads `v`'s register and the literal `7`.

- `concrete_mixed_edge_load`: `mixed_edge_simulates` instantiated with a one-element load list;
  the `RegView` run executes the load (`ExecSyntheticLoads`), and `R` holds after the edge with
  `x` re-pointed to its parameter register.
-/

namespace Concrete.Memory.SSARenamingSpike
namespace EdgeLoadWitness
open EdgeWitness (u8 v5 v7 eTerm eReg eHeap1 eHeap2)
open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface



def eMem : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], some u8⟩)]
  functions := [(witnessFn,
    [(⟨0⟩, u8), (⟨1⟩, u8), (⟨2⟩, u8), (⟨3⟩, u8)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], [], eTerm, []⟩,
      ⟨⟨1⟩, [⟨u8, ⟨⟨⟨1⟩, []⟩, .materialized⟩⟩, ⟨u8, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩], [], eTerm, []⟩]⟩)]
  layouts := [(witnessFn, [(⟨1⟩, ⟨1, 1, .nil⟩), (⟨3⟩, ⟨0, 1, .nil⟩)])]
  storage := [(witnessFn,
    [(⟨0⟩, .virtual), (⟨1⟩, .materialized), (⟨2⟩, .virtual), (⟨3⟩, .materialized)])]
  mutableLocals := [(witnessFn, [])]
  declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)]

def eQ : MemoryRegisters r2Language witnessProfile :=
  ⟨⟨witnessFn, ⟨0⟩, 0, [], [], [⟨3⟩], [⟨3⟩], [(⟨3⟩, v5)], [], []⟩,
    Mem.Memory.empty, [], [], {}, 0, false⟩


def eQT : MemoryRegisters r2Language witnessProfile := { eQ with block := ⟨1⟩, instruction := 0 }
def eStarted : MemoryRegisters r2Language witnessProfile :=
  { eQT with
    live := ⟨1⟩ :: eQT.live
    bytes := eHeap1
    materialized := [(⟨1⟩, ⟨⟨⟨0⟩, 16, some ⟨0⟩⟩, 1, 1⟩)] }

def eStored : MemoryRegisters r2Language witnessProfile :=
  { eStarted with
    initialized := ⟨1⟩ :: eStarted.initialized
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
    ⟨⟨1⟩, [⟨u8, .copy ⟨⟨⟨3⟩, []⟩, .materialized⟩⟩, ⟨u8, .literal ⟨[7]⟩⟩]⟩ eQ eN false := by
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


def eRV : SpikeRegView witnessLowering witnessProfile where
  metaView := {
    project := witnessProject
    entry := witnessFn
    signatures := [(witnessFn, ⟨[], some u8⟩)]
    functions := [(witnessFn,
      [(⟨1⟩, u8), (⟨3⟩, u8), (⟨10⟩, u8), (⟨11⟩, u8), (⟨12⟩, u8), (⟨13⟩, u8)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], [], eTerm, []⟩, ⟨⟨1⟩, [eReg 12], [], eTerm, []⟩,
        ⟨⟨2⟩, [], [], eTerm, []⟩, ⟨⟨3⟩, [eReg 10, eReg 11], [], eTerm, []⟩]⟩)]
    layouts := [(witnessFn, [(⟨1⟩, ⟨1, 1, .nil⟩), (⟨3⟩, ⟨0, 1, .nil⟩)])]
    storage := [(witnessFn,
      [(⟨1⟩, .materialized), (⟨3⟩, .materialized), (⟨10⟩, .virtual), (⟨11⟩, .virtual), (⟨12⟩, .virtual), (⟨13⟩, .virtual)])]
    mutableLocals := [(witnessFn, [⟨10⟩, ⟨11⟩, ⟨12⟩, ⟨13⟩])]
    declarations := [(witnessLinDecl, ⟨witnessLinDecl.name, false, []⟩)] }
  bodies := []

theorem eCompat : FrameCompat (language := r2Language) eMem eRV witnessFn r2Base where
  declsEq := rfl
  matClass := fun p hp => by
    unfold Memory.classAt eMem at hp
    unfold Memory.classAt eRV
    simp only [AList.lookup] at hp ⊢
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 | 3 => rfl
    | n + 4 => cases hp
  matRootType := fun p hp => by
    unfold Memory.classAt eMem at hp
    unfold Memory.rootType eMem eRV
    simp only [AList.lookup] at hp ⊢
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 | 3 => rfl
    | n + 4 => cases hp
  matLayout := fun p hp => by
    unfold Memory.classAt eMem at hp
    unfold Memory.layoutAt eMem eRV
    simp only [AList.lookup] at hp ⊢
  matMutable := fun p hp => by
    unfold Memory.classAt eMem at hp
    simp only [AList.lookup, eMem, eRV] at hp ⊢
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 | 3 => rfl
    | n + 4 => cases hp
  virtNoLayout := fun p hp => by
    unfold Memory.classAt eMem at hp
    unfold Memory.layoutAt eMem
    simp only [AList.lookup] at hp ⊢
    cases p with | mk n =>
    match n with
    | 0 | 2 => rfl
    | 1 | 3 => cases hp
    | n + 4 => cases hp
  memMatRootsBelowBase := fun p ty hp _ => by
    unfold Memory.classAt eMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 | 3 => decide
    | n + 4 => cases hp
  memMatClassBelowBase := fun p hp => by
    unfold Memory.classAt eMem at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 2 => cases hp
    | 1 | 3 => decide
    | n + 4 => cases hp
  regVirtual := fun v ty hTy => by
    unfold Memory.rootType eRV at hTy
    unfold Memory.classAt Memory.layoutAt eRV
    simp only [AList.lookup, r2Base] at hTy ⊢
    match v with
    | 0 | 1 | 2 | 3 => exact ⟨rfl, rfl, rfl⟩
    | v + 4 =>
      have hne : ∀ k, k < 14 → (({ id := k } : PlaceId) ≠ { id := 10 + (v + 4) }) := by
        intro k hk h; cases h; omega
      simp [Option.bind, AList.lookup, hne 1 (by omega), hne 3 (by omega), hne 10 (by omega),
        hne 11 (by omega), hne 12 (by omega), hne 13 (by omega)] at hTy
  regVirtTyped := fun p hp => by
    unfold Memory.classAt eRV at hp
    unfold Memory.rootType eRV
    simp only [AList.lookup] at hp ⊢
    cases p with | mk n =>
    match n with
    | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 => cases hp
    | 10 | 11 | 12 | 13 => exact ⟨_, rfl⟩
    | n + 14 => cases hp
  regClassAboveBase := fun p hp => by
    unfold Memory.classAt eRV at hp
    simp only [AList.lookup] at hp
    cases p with | mk n =>
    match n with
    | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 => cases hp
    | n + 10 => dsimp [r2Base]; omega

def eQ' : MemoryRegisters r2Language witnessProfile :=
  ⟨⟨witnessFn, ⟨0⟩, 0, [], [], [⟨3⟩], [⟨3⟩], [(⟨3⟩, v5)], [], []⟩,
    Mem.Memory.empty, [], [], {}, 0, false⟩

/-- The edge source states are well formed: their one zero value sits on a materialized root, and
they have no addresses, moves, callers or ownership. -/
theorem eQ_wf (bytes : Mem.Memory) :
    Memory.StateWF (language := r2Language) eMem { eQ with bytes := bytes } :=
  Memory.StateWF.of_unaddressed (language := r2Language) (show eQ.live.Nodup by decide)
    (show eQ.initialized.Nodup by decide) (show ∀ p ∈ eQ.initialized, p ∈ eQ.live by decide)
    (fun _ h => nomatch h) (fun _ h => nomatch h) (fun root val h => by
      have h' : (root, val) ∈ [((⟨3⟩ : PlaceId), v5)] := h
      simp only [List.mem_singleton, Prod.mk.injEq] at h'
      obtain ⟨rfl, -⟩ := h'
      exact (show eMem.classAt witnessFn ⟨3⟩ ≠ some .virtual by with_unfolding_all decide)) rfl rfl rfl .empty

theorem eQ'_wf (bytes : Mem.Memory) :
    Memory.StateWF (language := r2Language) eRV.metaView { eQ' with bytes := bytes } :=
  Memory.StateWF.of_unaddressed (language := r2Language) (show eQ'.live.Nodup by decide)
    (show eQ'.initialized.Nodup by decide) (show ∀ p ∈ eQ'.initialized, p ∈ eQ'.live by decide)
    (fun _ h => nomatch h) (fun _ h => nomatch h) (fun root val h => by
      have h' : (root, val) ∈ [((⟨3⟩ : PlaceId), v5)] := h
      simp only [List.mem_singleton, Prod.mk.injEq] at h'
      obtain ⟨rfl, -⟩ := h'
      exact (show eRV.metaView.classAt witnessFn ⟨3⟩ ≠ some .virtual by with_unfolding_all decide)) rfl rfl rfl .empty

def eRho0 : Rho EarlyTy witnessLowering.literal :=
  fun _ => none

theorem eR0 : R (language := r2Language) eMem eRV r2Base eRho0 [] [] eQ eQ' :=
  R.of_checkpoint {
    frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
    addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
    effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
    matLiveAgree := fun p hp => by
      cases p with | mk n => match n with | 0 | 2 => cases hp | 1 | 3 => decide | n + 4 => cases hp
    matInitAgree := fun p hp => by
      cases p with | mk n => match n with | 0 | 2 => cases hp | 1 | 3 => decide | n + 4 => cases hp
    regLiveValid := fun p hp => by
      simp only [eQ', List.mem_cons, List.not_mem_nil, or_false] at hp
      subst hp
      exact Or.inl ⟨rfl, by decide⟩
    virtAgree := fun x xTy hx hTy hxInit hTrk => by
      simp only [eQ, List.mem_cons, List.not_mem_nil, or_false] at hxInit
      subst hxInit
      cases hx
    pendingAgree := fun _ h => nomatch h
    pendingNodup := List.nodup_nil
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := fun w wTy hwTy hwLin hwInit => by
      simp only [eQ', List.mem_cons, List.not_mem_nil, or_false] at hwInit
      have := PlaceId.mk.inj hwInit; dsimp [r2Base] at this; omega
    linearRhoUnique := fun _ _ _ _ _ _ _ _ _ _ _ _ _ _ hRho _ _ => by
      simp [eRho0] at hRho }

def eArgs : Args (MemoryRead EarlyTy witnessLowering.literal) [u8, u8] :=
  .cons (.copy ⟨⟨⟨3⟩, []⟩, .materialized⟩) (.cons (.literal ⟨[7]⟩) .nil)
def eSArgs : Args (SSARead EarlyTy witnessLowering.literal) [u8, u8] :=
  .cons (.value ⟨3⟩) (.cons (.literal ⟨[7]⟩) .nil)
def eSlots : List (EdgeSlot EarlyTy r2Language.operands.Val) :=
  [.mat u8 ⟨⟨1⟩, []⟩ ⟨0⟩ v5, .virt u8 ⟨2⟩ ⟨1⟩ v7]
def eJs : List (JumpSlot EarlyTy r2Language.operands.Val) := [⟨u8, ⟨2⟩, ⟨1⟩, ⟨2⟩, v7⟩]
def eSite : Nat → CFGSite := fun i => .jumpArg witnessFn ⟨0⟩ ⟨1⟩ i
/-- The split block's one load: `v3 ← load copy s` (register `13`). -/
def eLoads : List (RegOp (SpikeSSAInst witnessLowering) (SyntheticInst witnessLowering)) :=
  [.synthetic (eSite 0) (.load .copy (⟨3⟩ : SSAValue EarlyTy u8) ⟨⟨3⟩, []⟩)]

theorem eRV_blockAt (b : BlockId) (s : MemoryRegisters r2Language witnessProfile)
    (hs : s.frame = witnessFn) :
    eRV.metaView.blockAt (language := r2Language) { s with block := b } =
      eRV.metaView.blockAt (language := r2Language) { eQ with block := b } := by
  unfold Memory.blockAt
  rw [show ({ s with block := b } : MemoryRegisters r2Language witnessProfile).frame = witnessFn from hs]
  rfl

/-- **Concrete mixed edge with a load (condition A, `loads ≠ []`).** -/
theorem concrete_mixed_edge_load :
    eLoads ≠ [] ∧
    ∃ qS' qL' qC' qa qt n'' vs,
      eRV.metaView.Transfer (language := r2Language) ⟨⟨2⟩, []⟩ eQ' qS' false ∧
      ExecSyntheticLoads (language := r2Language) eRV r2Base eLoads qS' qL' ∧
      eRV.metaView.Transfer (language := r2Language)
        ⟨⟨3⟩, (decodeArgs r2Base eSArgs).memoryReads⟩ qL' qC' false ∧
      eRV.metaView.readOperands (language := r2Language)
        (EdgeSlot.capReads (lang := witnessLowering) r2Base eSlots) qC' = some (vs, qa) ∧
      eRV.metaView.ParamOutcome (language := r2Language)
        ((EdgeSlot.matDests eSlots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs qa qt false ∧
      eRV.metaView.Transfer (language := r2Language)
        ⟨⟨1⟩, jumpReads (lang := witnessLowering) r2Base eJs⟩ qt n'' false ∧
      ∃ rho' : Rho EarlyTy witnessLowering.literal,
        R (language := r2Language) eMem eRV r2Base rho' [] [] eN n'' ∧
        rho' ⟨2⟩ = some ⟨u8, .value ⟨2⟩⟩ := by
  obtain ⟨qS', qL', qC', qa, qt, n'', vs, h1, h2, h3, h4, h5, h6, rho', hR, hAt, _⟩ :=
    mixed_edge_simulates (language := r2Language) (mem := eMem) (rv := eRV) (base := r2Base) (rho0 := eRho0) (rho1 := eRho0)
      (q := eQ) (q' := eQ') (qMid := eQ) (n := eN) (siteOf := eSite) (.jumpEdge witnessFn ⟨3⟩ ⟨1⟩)
      (S := ⟨2⟩) (C := ⟨3⟩) (T := ⟨1⟩) (mArgs := eArgs) (loads := eLoads) (sArgs := eSArgs)
      (vals := [v5, v7])
      (blkS := ⟨⟨2⟩, [], [], eTerm, []⟩) (blkC := ⟨⟨3⟩, [eReg 10, eReg 11], [], eTerm, []⟩)
      (blkT := ⟨⟨1⟩, [eReg 12], [], eTerm, []⟩)
      (blkM := ⟨⟨1⟩, [⟨u8, ⟨⟨⟨1⟩, []⟩, .materialized⟩⟩, ⟨u8, ⟨⟨⟨2⟩, []⟩, .virtual⟩⟩], [], eTerm, []⟩)
      eSlots eJs (fun _ _ _ _ _ _ => rfl) (fun _ _ _ _ _ _ => rfl) eCompat eR0 (eQ_wf eQ.bytes)
      (eQ'_wf eQ'.bytes)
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
      (by with_unfolding_all rfl) rfl (by with_unfolding_all rfl) rfl
      ⟨by with_unfolding_all rfl,
        (by intro s hs; rw [List.mem_singleton.mp hs]; decide),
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
        simp only [eN, eStarted2, eStored, eStarted, eQT, eQ, List.mem_cons, List.not_mem_nil, or_false] at hz
        rcases hz with rfl | rfl | rfl
        · decide
        · cases hzC
        · cases hzC)
      (fun s hs => (eRV_blockAt _ s hs).trans (by with_unfolding_all rfl)) rfl
  exact ⟨List.cons_ne_nil _ _, qS', qL', qC', qa, qt, n'', vs, h1, h2, h3, h4, h5, h6, rho', hR,
    hAt _ List.mem_cons_self⟩


end EdgeLoadWitness
end Concrete.Memory.SSARenamingSpike
