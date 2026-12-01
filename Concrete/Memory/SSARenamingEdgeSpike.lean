import Concrete.Memory.SSARenamingSpike

/-!
# IR1 proof spike, item 3: one CFG edge with block parameters and a materialized `transfer`

Unsealed. Builds on `Concrete.Memory.SSARenamingSpike` (the `StateRel` invariant).

The lowering of a source edge `jump T(args)` whose target parameters mix materialized and
virtual roots is the *capture split*:

1. the source arguments are read in source order into fresh capture registers (the `R`
   relation keeps them as `pending`, exactly as for loads);
2. a synthetic `transfer` writes the materialized target parameters from their captures;
3. a register-only jump writes the virtual target parameters (registers) from their captures.

`Memory` performs one `Transfer`: read all arguments, then write every parameter in
parameter order (interleaving materialized and virtual writes), with one joint
`ParamOutcome`. This file proves the step-2 correspondence: the `RegView` transfer over the
materialized parameters (any liveness, any number, any ceiling) is matched by the `Memory`
parameter writes over the interleaved list, and the joint exhaustion outcome corresponds.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section Edge

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Transport of `StateRel` across a change that touches one materialized root `p` only:
virtual values, frames and address tables are unchanged on both sides, the shared
materialized fields stay equal, and `live`/`initialized` change only at `p` (in agreement). -/
theorem StateRel.mat_root_update {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' n n' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    (p : PlaceId) (hMatP : mem.classAt q.frame p = some .materialized)
    (hFrame : n.frame = q.frame) (hFrame' : n'.frame = q'.frame)
    (hVV : n.virtualValues = q.virtualValues) (hVV' : n'.virtualValues = q'.virtualValues)
    (hAddr : n.addressIds = q.addressIds) (hAddr' : n'.addressIds = q'.addressIds)
    (hBytes : n'.bytes = n.bytes) (hZero : n'.zeroValues = n.zeroValues)
    (hMatT : n'.materialized = n.materialized) (hNext : n'.nextAddressId = n.nextAddressId)
    (hOwn : n'.ownership = n.ownership)
    (hMoved : n'.movedFields = n.movedFields)
    (hEff : n'.effects = n.effects) (hExh : n'.resourceExhausted = n.resourceExhausted)
    (hCallers : n'.callers.map (fun c => (c.caller.addressIds, c.caller.zeroValues)) =
      n.callers.map (fun c => (c.caller.addressIds, c.caller.zeroValues)))
    (hLive : ∀ r, r ≠ p → (r ∈ n.live ↔ r ∈ q.live))
    (hLive' : ∀ r, r ≠ p → (r ∈ n'.live ↔ r ∈ q'.live))
    (hInit : ∀ r, r ≠ p → (r ∈ n.initialized ↔ r ∈ q.initialized))
    (hInit' : ∀ r, r ≠ p → (r ∈ n'.initialized ↔ r ∈ q'.initialized))
    (hPLive : p ∈ n'.live ↔ p ∈ n.live) (hPInit : p ∈ n'.initialized ↔ p ∈ n.initialized) :
    StateRel mem ssa.regView base rho pending n n' := by
  have hPNeVirt : ∀ x, mem.classAt q.frame x = some .virtual → x ≠ p := by
    intro x hx hEq; rw [hEq, hMatP] at hx; cases hx
  have hPNeReg : ∀ r, ssa.regView.metaView.classAt q'.frame r = some .virtual → r ≠ p := by
    intro r hr hEq
    have hGe := hCompat.regClassAboveBase r (hRel.frameEq ▸ hr)
    have hLt := hCompat.matBelowBase p hMatP
    rw [hEq] at hGe; omega
  have hRegNe : ∀ (v : Nat) ty, ssa.regView.metaView.rootType q'.frame ⟨base + v⟩ = some ty →
      (⟨base + v⟩ : PlaceId) ≠ p := fun v ty h =>
    hPNeReg _ (hRel.frameEq ▸ (hCompat.regVirtual hForm v ty (hRel.frameEq ▸ h)).1)
  have hFr : n'.frame = n.frame := by rw [hFrame', hFrame, hRel.frameEq]
  refine {
    frameEq := hFr
    bytesEq := hBytes
    zeroValuesEq := hZero
    materializedEq := hMatT
    addressIdsEq := by rw [hAddr', hAddr, hRel.addressIdsEq]
    nextAddressIdEq := hNext
    ownershipEq := hOwn
    movedFieldsEq := hMoved
    effectsEq := hEff
    exhaustedEq := hExh
    callersAddressedEq := hCallers
    matLiveAgree := fun r hr => by
      rw [hFrame] at hr
      by_cases hEq : r = p
      · subst hEq; exact hPLive
      · rw [hLive r hEq, hLive' r hEq]; exact hRel.matLiveAgree r hr
    matInitAgree := fun r hr => by
      rw [hFrame] at hr
      by_cases hEq : r = p
      · subst hEq; exact hPInit
      · rw [hInit r hEq, hInit' r hEq]; exact hRel.matInitAgree r hr
    regLiveValid := fun r hr => by
      by_cases hEq : r = p
      · subst hEq; exact Or.inl ⟨hFrame ▸ hMatP, hPLive.mp hr⟩
      · rcases hRel.regLiveValid r ((hLive' r hEq).mp hr) with ⟨hM, hL⟩ | ⟨hB, hV⟩
        · exact Or.inl ⟨hFrame ▸ hM, (hLive r hEq).mpr hL⟩
        · exact Or.inr ⟨hB, hFrame' ▸ hV⟩
    virtAgree := fun x xTy hx hTy hxInit hTrk => by
      rw [hFrame] at hx hTy
      have hNe := hPNeVirt x hx
      obtain ⟨sr, hRho, hMatch⟩ := hRel.virtAgree x xTy hx hTy ((hInit x hNe).mp hxInit) hTrk
      refine ⟨sr, hRho, ?_⟩
      cases sr with
      | literal lit => rw [hVV]; exact hMatch
      | value reg =>
        obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hMatch
        have hRN := hRegNe reg.id xTy hRTy
        exact ⟨hFrame' ▸ hRTy, (hLive' _ hRN).mpr hRLive, (hInit' _ hRN).mpr hRInit,
          by rw [hVV, hVV']; exact hRVal⟩
    pendingAgree := fun e he => by
      obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hRel.pendingAgree e he
      have hRN := hRegNe e.2.1.id e.1 hRTy
      exact ⟨hFrame' ▸ hRTy, (hLive' _ hRN).mpr hRLive, (hInit' _ hRN).mpr hRInit,
        by rw [hVV']; exact hRVal⟩
    pendingNodup := hRel.pendingNodup
    pendingDisjointRho := hRel.pendingDisjointRho
    linearOwned := fun w wTy hwTy hwLin hwInit => by
      rw [hFrame'] at hwTy
      have hRN := hRegNe w wTy hwTy
      rcases hRel.linearOwned w wTy hwTy hwLin ((hInit' _ hRN).mp hwInit) with hP |
          ⟨x, hXCls, hXTy, hXInit, hXRho⟩
      · exact Or.inl hP
      · exact Or.inr ⟨x, hFrame ▸ hXCls, hFrame ▸ hXTy,
          (hInit x (hPNeVirt x hXCls)).mpr hXInit, hXRho⟩
    linearRhoUnique := by
      rw [hFrame]
      exact hRel.linearRhoUnique.mono fun x hX hXI => (hInit x (hPNeVirt x hX)).mp hXI }

/-- `Begins` of a materialized root on the `RegView` side is matched by the same `Begins`
(same layout, same allocation) on the `Memory` side. -/
theorem begins_mat_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' n' : MemoryRegisters language profile} {ceiling : Nat}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    (p : PlaceId) (hMatP : mem.classAt q.frame p = some .materialized)
    (hBeg : ssa.regView.metaView.Begins q' p n' ceiling) :
    ∃ n, mem.Begins q p n ceiling ∧ StateRel mem ssa.regView base rho pending n n' ∧
      n.frame = q.frame ∧ n.block = q.block ∧ n.instruction = q.instruction ∧
      n'.block = q'.block ∧ n'.instruction = q'.instruction := by
  obtain ⟨hNL', hCase⟩ := hBeg
  have hNL : p ∉ q.live := fun h => hNL' ((hRel.matLiveAgree p hMatP).mpr h)
  have hClsR : ssa.regView.metaView.classAt q'.frame p = some .materialized := by
    rw [hRel.frameEq]; exact hCompat.matClass p hMatP
  rcases hCase with ⟨hV, _⟩ | ⟨_, layout, hLay, hSz⟩
  · rw [hClsR] at hV; cases hV
  · rw [hRel.frameEq, hCompat.matLayout p hMatP] at hLay
    rcases hSz with ⟨hZ, rfl⟩ | ⟨hPos, space, b0, block, bytes, hAlloc, rfl⟩
    · refine ⟨{ q with live := p :: q.live }, ⟨hNL, Or.inr ⟨hMatP, layout, hLay, Or.inl ⟨hZ, rfl⟩⟩⟩,
        ?_, rfl, rfl, rfl, rfl, rfl⟩
      exact StateRel.mat_root_update hForm hCompat hRel p hMatP rfl rfl rfl rfl rfl rfl
        hRel.bytesEq hRel.zeroValuesEq hRel.materializedEq hRel.nextAddressIdEq hRel.ownershipEq
        hRel.movedFieldsEq hRel.effectsEq hRel.exhaustedEq hRel.callersAddressedEq
        (fun r hr => by simp [hr]) (fun r hr => by simp [hr]) (fun _ _ => Iff.rfl) (fun _ _ => Iff.rfl)
        (by simp) (hRel.matInitAgree p hMatP)
    · rw [hRel.bytesEq] at hAlloc
      refine ⟨{ q with live := p :: q.live, bytes := bytes, materialized :=
          (p, ⟨⟨space, b0, some block⟩, layout.size, layout.align⟩) :: q.materialized },
        ⟨hNL, Or.inr ⟨hMatP, layout, hLay, Or.inr ⟨hPos, space, b0, block, bytes, hAlloc, rfl⟩⟩⟩,
        ?_, rfl, rfl, rfl, rfl, rfl⟩
      exact StateRel.mat_root_update hForm hCompat hRel p hMatP rfl rfl rfl rfl rfl rfl
        rfl hRel.zeroValuesEq (by simp [hRel.materializedEq]) hRel.nextAddressIdEq hRel.ownershipEq
        hRel.movedFieldsEq hRel.effectsEq hRel.exhaustedEq hRel.callersAddressedEq
        (fun r hr => by simp [hr]) (fun r hr => by simp [hr]) (fun _ _ => Iff.rfl) (fun _ _ => Iff.rfl)
        (by simp) (hRel.matInitAgree p hMatP)

/-- **Reverse begin (target progress).** If `Memory` begins a materialized root, the
`RegView` begins it too, with the same allocation, and `StateRel` holds afterwards. -/
theorem begins_mat_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' n : MemoryRegisters language profile} {ceiling : Nat}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    (p : PlaceId) (hMatP : mem.classAt q.frame p = some .materialized)
    (hBeg : mem.Begins q p n ceiling) :
    ∃ n', ssa.regView.metaView.Begins q' p n' ceiling ∧ StateRel mem ssa.regView base rho pending n n' ∧
      n.frame = q.frame ∧ n.block = q.block ∧ n.instruction = q.instruction ∧
      n'.block = q'.block ∧ n'.instruction = q'.instruction := by
  obtain ⟨hNL, hCase⟩ := hBeg
  have hNL' : p ∉ q'.live := fun h => hNL ((hRel.matLiveAgree p hMatP).mp h)
  have hClsR : ssa.regView.metaView.classAt q'.frame p = some .materialized := by
    rw [hRel.frameEq]; exact hCompat.matClass p hMatP
  rcases hCase with ⟨hV, _⟩ | ⟨_, layout, hLay, hSz⟩
  · rw [hMatP] at hV; cases hV
  · have hLay' : ssa.regView.metaView.layoutAt q'.frame p = some layout := by
      rw [hRel.frameEq, hCompat.matLayout p hMatP]; exact hLay
    rcases hSz with ⟨hZ, rfl⟩ | ⟨hPos, space, b0, block, bytes, hAlloc, rfl⟩
    · refine ⟨{ q' with live := p :: q'.live },
        ⟨hNL', Or.inr ⟨hClsR, layout, hLay', Or.inl ⟨hZ, rfl⟩⟩⟩, ?_, rfl, rfl, rfl, rfl, rfl⟩
      exact StateRel.mat_root_update hForm hCompat hRel p hMatP rfl rfl rfl rfl rfl rfl
        hRel.bytesEq hRel.zeroValuesEq hRel.materializedEq hRel.nextAddressIdEq hRel.ownershipEq
        hRel.movedFieldsEq hRel.effectsEq hRel.exhaustedEq hRel.callersAddressedEq
        (fun r hr => by simp [hr]) (fun r hr => by simp [hr]) (fun _ _ => Iff.rfl) (fun _ _ => Iff.rfl)
        (by simp) (hRel.matInitAgree p hMatP)
    · have hAlloc' : q'.bytes.alloc profile.memoryTarget space b0 layout.size layout.align ceiling =
          .ok (block, bytes) := by rw [hRel.bytesEq]; exact hAlloc
      refine ⟨{ q' with live := p :: q'.live, bytes := bytes, materialized :=
          (p, ⟨⟨space, b0, some block⟩, layout.size, layout.align⟩) :: q'.materialized },
        ⟨hNL', Or.inr ⟨hClsR, layout, hLay', Or.inr ⟨hPos, space, b0, block, bytes, hAlloc', rfl⟩⟩⟩,
        ?_, rfl, rfl, rfl, rfl, rfl⟩
      exact StateRel.mat_root_update hForm hCompat hRel p hMatP rfl rfl rfl rfl rfl rfl
        rfl hRel.zeroValuesEq (by simp [hRel.materializedEq]) hRel.nextAddressIdEq hRel.ownershipEq
        hRel.movedFieldsEq hRel.effectsEq hRel.exhaustedEq hRel.callersAddressedEq
        (fun r hr => by simp [hr]) (fun r hr => by simp [hr]) (fun _ _ => Iff.rfl) (fun _ _ => Iff.rfl)
        (by simp) (hRel.matInitAgree p hMatP)

theorem contains_agree {l l' : List PlaceId} {x : PlaceId} (h : x ∈ l' ↔ x ∈ l) :
    l'.contains x = l.contains x := by
  rw [Bool.eq_iff_iff, List.contains_iff_mem, List.contains_iff_mem]; exact h

section MatAgree

variable {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}

theorem initializedAt_mat_agree (hRel : StateRel mem rv base rho pending q q')
    {root : PlaceId} (path : List FieldId) (hMat : mem.classAt q.frame root = some .materialized) :
    Memory.initializedAt q' root path = Memory.initializedAt q root path := by
  unfold Memory.initializedAt
  rw [contains_agree (hRel.matInitAgree root hMat), hRel.movedFieldsEq]

theorem loadBacking_mat_agree {ssa : SpikeSSA lang profile} (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized) (ceiling : Nat) :
    ssa.regView.metaView.loadBacking q' ⟨p, .materialized⟩ ceiling =
      mem.loadBacking q ⟨p, .materialized⟩ ceiling := by
  unfold Memory.loadBacking Memory.zeroRoot Memory.loadMaterialized Memory.rangeAt
  rw [validPlace_mat_agree hCompat hRel p hMat, contains_agree (hRel.matLiveAgree p.root hMat),
    hRel.frameEq, hCompat.matLayout p.root hMat, hRel.zeroValuesEq, hRel.materializedEq,
    hRel.bytesEq]

theorem discardRemainder_mat_agree {ssa : SpikeSSA lang profile} (hHdr : HeaderAgree mem ssa) (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized) (allowCopy : Bool) (ceiling : Nat) :
    ssa.regView.metaView.discardRemainder q' ⟨p, .materialized⟩ allowCopy ceiling =
      mem.discardRemainder q ⟨p, .materialized⟩ allowCopy ceiling := by
  unfold Memory.discardRemainder
  change (!((q'.movedFields.filterMap fun (owner, moved) =>
      if owner == p.root && p.path.isPrefixOf moved then some (moved.drop p.path.length) else none).isEmpty) &&
      (ssa.regView.metaView.loadBacking q' ⟨p, .materialized⟩ ceiling).any _) =
    (!((q.movedFields.filterMap fun (owner, moved) =>
      if owner == p.root && p.path.isPrefixOf moved then some (moved.drop p.path.length) else none).isEmpty) &&
      (mem.loadBacking q ⟨p, .materialized⟩ ceiling).any _)
  rw [hRel.movedFieldsEq, loadBacking_mat_agree hCompat hRel p hMat, hHdr.viewDeclsEq]
  -- `movedBelow` (private) reads only `movedFields`.
  congr 1
  congr 1
  funext value
  congr 1
  all_goals first
    | (change List.filterMap _ q'.movedFields = List.filterMap _ q.movedFields
       rw [hRel.movedFieldsEq])
    | (congr 1
       change List.filterMap _ q'.movedFields = List.filterMap _ q.movedFields
       rw [hRel.movedFieldsEq])

theorem mayInitialize_mat_agree {ssa : SpikeSSA lang profile} (hHdr : HeaderAgree mem ssa) (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized) (ceiling : Nat) :
    ssa.regView.metaView.mayInitialize q' ⟨p, .materialized⟩ ceiling =
      mem.mayInitialize q ⟨p, .materialized⟩ ceiling := by
  unfold Memory.mayInitialize
  dsimp only
  rw [contains_agree (hRel.matInitAgree p.root hMat), initializedAt_mat_agree hRel p.path hMat,
    hRel.movedFieldsEq, discardRemainder_mat_agree hHdr hCompat hRel p hMat]

theorem authorizeWrite_mat_agree {ssa : SpikeSSA lang profile} (hHdr : HeaderAgree mem ssa) (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized) (ceiling : Nat) :
    ssa.regView.metaView.authorizeWrite q' ⟨p, .materialized⟩ ceiling =
      mem.authorizeWrite q ⟨p, .materialized⟩ ceiling := by
  unfold Memory.authorizeWrite Memory.writeOwnerView
  dsimp only
  rw [contains_agree (hRel.matInitAgree p.root hMat), hRel.movedFieldsEq,
    discardRemainder_mat_agree hHdr hCompat hRel p hMat, discardRemainder_mat_agree hHdr hCompat hRel p hMat,
    ownerView_mat_agree hCompat hRel p.root ty _ hMat]

theorem zeroRoot_mat_agree {ssa : SpikeSSA lang profile} (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    {root : PlaceId} (hMat : mem.classAt q.frame root = some .materialized) :
    ssa.regView.metaView.zeroRoot q'.frame root = mem.zeroRoot q.frame root := by
  unfold Memory.zeroRoot
  rw [hRel.frameEq, hCompat.matLayout root hMat]

end MatAgree

/-- `markWritten` of a materialized place on related states: shared fields stay equal and
`initialized` changes only at the written root, as `StateRel.mat_root_update` needs. -/
theorem markWritten_mat_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pending q q')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty) (owners : Own.State) :
    let M := Memory.markWritten q ⟨p, .materialized⟩ owners
    let M' := Memory.markWritten q' ⟨p, .materialized⟩ owners
    M'.ownership = M.ownership ∧ M'.movedFields = M.movedFields ∧
      p.root ∈ M.initialized ∧ p.root ∈ M'.initialized ∧
      (∀ r, r ≠ p.root → (r ∈ M.initialized ↔ r ∈ q.initialized)) ∧
      (∀ r, r ≠ p.root → (r ∈ M'.initialized ↔ r ∈ q'.initialized)) := by
  intro M M'
  have hConsIf : ∀ (l : List PlaceId) (x : PlaceId),
      let l2 := if l.contains x then l else x :: l
      x ∈ l2 ∧ (∀ r, r ≠ x → (r ∈ l2 ↔ r ∈ l)) := by
    intro l x
    dsimp only
    split
    · rename_i hc
      exact ⟨List.contains_iff_mem.mp hc, fun _ _ => Iff.rfl⟩
    · exact ⟨List.mem_cons_self, fun r hr => by simp [hr]⟩
  obtain ⟨h1, h2⟩ := hConsIf q.initialized p.root
  obtain ⟨h1', h2'⟩ := hConsIf q'.initialized p.root
  refine ⟨?_, ?_, h1, h1', h2, h2'⟩
  · show (if p.path.isEmpty then _ else q'.ownership) = (if p.path.isEmpty then _ else q.ownership)
    split
    · change (match AList.lookup q'.addressIds p.root with | none => q'.ownership | some id => _) =
        (match AList.lookup q.addressIds p.root with | none => q.ownership | some id => _)
      rw [hRel.addressIdsEq, hRel.ownershipEq]
    · exact hRel.ownershipEq
  · show List.filter _ q'.movedFields = List.filter _ q.movedFields
    rw [hRel.movedFieldsEq]

theorem writeValue_mat_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' n' : MemoryRegisters language profile} {ceiling : Nat}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized) {val : language.operands.Val}
    (hW' : ssa.regView.metaView.writeValue q' ⟨p, .materialized⟩ val ceiling = some n') :
    ∃ n, mem.writeValue q ⟨p, .materialized⟩ val ceiling = some n ∧
      StateRel mem ssa.regView base rho pending n n' ∧
      n.frame = q.frame ∧ n.block = q.block ∧ n.instruction = q.instruction ∧ n.live = q.live ∧
      n'.block = q'.block ∧ n'.instruction = q'.instruction ∧ n'.live = q'.live ∧
      (∀ r, r ≠ p.root → (r ∈ n.initialized ↔ r ∈ q.initialized)) := by
  have eL := contains_agree (hRel.matLiveAgree p.root hMat)
  have eM := mayInitialize_mat_agree hHdr hCompat hRel p hMat ceiling
  have eA := authorizeWrite_mat_agree hHdr hCompat hRel p hMat ceiling
  have eZ := zeroRoot_mat_agree hCompat hRel hMat
  have eI := contains_agree (hRel.matInitAgree p.root hMat)
  unfold Memory.writeValue at hW' ⊢
  dsimp only at hW' ⊢
  rw [eL, eM, eA] at hW'
  by_cases hG : (!q.live.contains p.root || !mem.mayInitialize q ⟨p, .materialized⟩ ceiling) = true
  · simp only [hG, ↓reduceIte] at hW'; cases hW'
  have hG' := Bool.eq_false_iff.mpr hG
  simp only [hG', Bool.false_eq_true, ↓reduceIte] at hW' ⊢
  cases hA : mem.authorizeWrite q ⟨p, .materialized⟩ ceiling with
  | none => rw [hA] at hW'; cases hW'
  | some owners =>
    rw [hA] at hW'
    simp only [bind, Option.bind] at hW' ⊢
    obtain ⟨hOwnEq, hMovEq, hPI, hPI', hIn, hIn'⟩ :=
      markWritten_mat_agree hRel p owners
    generalize hMdef : Memory.markWritten q ⟨p, .materialized⟩ owners = M at *
    generalize hM'def : Memory.markWritten q' ⟨p, .materialized⟩ owners = M' at *
    have hMF : M.frame = q.frame := by rw [← hMdef]; rfl
    have hMF' : M'.frame = q'.frame := by rw [← hM'def]; rfl
    have hMB : M.block = q.block := by rw [← hMdef]; rfl
    have hMB' : M'.block = q'.block := by rw [← hM'def]; rfl
    have hMI : M.instruction = q.instruction := by rw [← hMdef]; rfl
    have hMI' : M'.instruction = q'.instruction := by rw [← hM'def]; rfl
    have hML : M.live = q.live := by rw [← hMdef]; rfl
    have hML' : M'.live = q'.live := by rw [← hM'def]; rfl
    have hMV : M.virtualValues = q.virtualValues := by rw [← hMdef]; rfl
    have hMV' : M'.virtualValues = q'.virtualValues := by rw [← hM'def]; rfl
    have hMA : M.addressIds = q.addressIds := by rw [← hMdef]; rfl
    have hMA' : M'.addressIds = q'.addressIds := by rw [← hM'def]; rfl
    have hMZ : M'.zeroValues = M.zeroValues := by rw [← hMdef, ← hM'def]; exact hRel.zeroValuesEq
    have hMT : M'.materialized = M.materialized := by
      rw [← hMdef, ← hM'def]; exact hRel.materializedEq
    have hMBy : M'.bytes = M.bytes := by rw [← hMdef, ← hM'def]; exact hRel.bytesEq
    have hMN : M'.nextAddressId = M.nextAddressId := by
      rw [← hMdef, ← hM'def]; exact hRel.nextAddressIdEq
    have hME : M'.effects = M.effects := by rw [← hMdef, ← hM'def]; exact hRel.effectsEq
    have hMX : M'.resourceExhausted = M.resourceExhausted := by
      rw [← hMdef, ← hM'def]; exact hRel.exhaustedEq
    have hMC : M'.callers.map (fun c => (c.caller.addressIds, c.caller.zeroValues)) =
        M.callers.map (fun c => (c.caller.addressIds, c.caller.zeroValues)) := by
      rw [← hMdef, ← hM'def]; exact hRel.callersAddressedEq
    have hRange : ssa.regView.metaView.rangeAt M' p = mem.rangeAt M p := by
      unfold Memory.rangeAt
      rw [hMT, hMF', hMF, hRel.frameEq, hCompat.matLayout p.root hMat]
    rw [hMF', eZ, ← hMF, hMZ, hRange, hMBy] at hW'
    have hPInit : p.root ∈ M'.initialized ↔ p.root ∈ M.initialized := ⟨fun _ => hPI, fun _ => hPI'⟩
    have hMatM : mem.classAt q.frame p.root = some .materialized := hMat
    cases hz : mem.zeroRoot M.frame p.root
    · simp only [hz, Bool.false_eq_true, ↓reduceIte] at hW' ⊢
      cases hRg : mem.rangeAt M p with
      | none => simp [hRg] at hW'
      | some range =>
        simp only [hRg] at hW' ⊢
        cases hRuns : Memory.byteRuns (language := language) profile.memoryTarget ty val with
        | none => simp [hRuns] at hW'
        | some runs =>
          simp only [hRuns] at hW' ⊢
          cases hSt : Memory.storeRuns profile.memoryTarget ceiling range runs M.bytes with
          | none => simp [hSt] at hW'
          | some bytes =>
            simp only [hSt, pure, Option.some.injEq] at hW' ⊢
            subst hW'
            refine ⟨_, rfl, ?_, hMF, hMB, hMI, hML, hMB', hMI', hML', hIn⟩
            exact StateRel.mat_root_update hForm hCompat hRel p.root hMat hMF hMF' hMV hMV' hMA hMA'
              rfl hMZ hMT hMN hOwnEq hMovEq hME hMX hMC
              (fun r _ => by rw [hML]) (fun r _ => by rw [hML']) hIn hIn'
              (by rw [hML, hML']; exact hRel.matLiveAgree p.root hMat) hPInit
    · simp only [hz, ↓reduceIte] at hW' ⊢
      cases hRL : Memory.replaceLocal (language := language) M.zeroValues p val with
      | none => simp [hRL] at hW'
      | some table =>
        simp only [hRL, pure, Option.some.injEq] at hW' ⊢
        subst hW'
        refine ⟨_, rfl, ?_, hMF, hMB, hMI, hML, hMB', hMI', hML', hIn⟩
        exact StateRel.mat_root_update hForm hCompat hRel p.root hMat hMF rfl hMV hMV' hMA hMA'
          rfl rfl hMT hMN hOwnEq hMovEq hME hMX hMC
          (fun r _ => by rw [hML]) (fun r _ => by rw [hML']) hIn hIn'
          (by rw [hML, hML']; exact hRel.matLiveAgree p.root hMat) hPInit

theorem loadValue_mat_agree_at {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized) (ceiling : Nat) :
    ssa.regView.metaView.loadValue q' ⟨p, .materialized⟩ ceiling = mem.loadValue q ⟨p, .materialized⟩ ceiling := by
  unfold Memory.loadValue
  rw [initializedAt_mat_agree hRel p.path hMat, loadBacking_mat_agree hCompat hRel p hMat]

theorem rangeAt_mat_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {fn : FnId} {s s' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa fn base) (hF : s.frame = fn) (hF' : s'.frame = fn)
    (hMatT : s'.materialized = s.materialized)
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt fn p.root = some .materialized) :
    ssa.regView.metaView.rangeAt s' p = mem.rangeAt s p := by
  unfold Memory.rangeAt
  rw [hMatT, hF', hF, hCompat.matLayout p.root hMat]

theorem storesValue_mat_transfer {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {n n' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa n.frame base)
    (hRel : StateRel mem ssa.regView base rho pending n n')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt n.frame p.root = some .materialized) {val : language.operands.Val}
    {ceiling : Nat}
    (hS : ssa.regView.metaView.StoresValue n' ⟨p, .materialized⟩ val ceiling) :
    mem.StoresValue n ⟨p, .materialized⟩ val ceiling := by
  obtain ⟨hLoad, hBack⟩ := hS
  refine ⟨by rw [← loadValue_mat_agree_at hCompat hRel p hMat]; exact hLoad, fun hSt => ?_⟩
  rcases hBack hSt with hZ | ⟨range, runs, hRg, hRuns, hNonempty, hAll⟩
  · left; rw [← zeroRoot_mat_agree hCompat hRel hMat]; exact hZ
  · right
    refine ⟨range, runs, ?_, hRuns, hNonempty, fun off bs hm => ?_⟩
    · rw [← rangeAt_mat_agree hCompat rfl hRel.frameEq hRel.materializedEq p hMat]; exact hRg
    · obtain ⟨h1, h2, h3⟩ := hAll off bs hm
      exact ⟨h1, h2, by rw [← hRel.bytesEq]; exact h3⟩

/-- A materialized `Writes` on the `RegView` side is matched by the same `Writes` on the
`Memory` side (any path, any ceiling, initialized or not). -/
theorem writes_mat_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' n' : MemoryRegisters language profile} {ceiling : Nat}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized) {val : language.operands.Val}
    (hW : ssa.regView.metaView.Writes q' ⟨p, .materialized⟩ val n' ceiling) :
    ∃ n, mem.Writes q ⟨p, .materialized⟩ val n ceiling ∧
      StateRel mem ssa.regView base rho pending n n' ∧
      n.frame = q.frame ∧ n.block = q.block ∧ n.instruction = q.instruction ∧ n.live = q.live ∧
      n'.block = q'.block ∧ n'.instruction = q'.instruction ∧ n'.live = q'.live ∧
      (∀ r, r ≠ p.root → (r ∈ n.initialized ↔ r ∈ q.initialized)) := by
  obtain ⟨⟨hValid, hCopy⟩, hLay, hWV, hStores⟩ := hW
  obtain ⟨n, hWV', hRel', hF, hB, hI, hL, hB', hI', hL', hIn⟩ :=
    writeValue_mat_simulates hForm hHdr hCompat hRel p hMat hWV
  refine ⟨n, ⟨⟨?_, ?_⟩, ?_, hWV', ?_⟩, hRel', hF, hB, hI, hL, hB', hI', hL', hIn⟩
  · rw [← validPlace_mat_agree hCompat hRel p hMat]; exact hValid
  · intro hInit
    exact hCopy (by rw [initializedAt_mat_agree hRel p.path hMat]; exact hInit)
  · intro hSt
    obtain ⟨layout, hL1, hL2⟩ := hLay hSt
    refine ⟨layout, ?_, ?_⟩
    · rw [hRel.frameEq, hCompat.matLayout p.root hMat] at hL1; exact hL1
    · rw [hRel.materializedEq] at hL2; exact hL2
  · exact storesValue_mat_transfer (hF ▸ hCompat) hRel' p (hF ▸ hMat) hStores

/-- Reverse of `storesValue_mat_transfer`. -/
theorem storesValue_mat_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {n n' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa n.frame base)
    (hRel : StateRel mem ssa.regView base rho pending n n')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt n.frame p.root = some .materialized) {val : language.operands.Val}
    {ceiling : Nat}
    (hS : mem.StoresValue n ⟨p, .materialized⟩ val ceiling) :
    ssa.regView.metaView.StoresValue n' ⟨p, .materialized⟩ val ceiling := by
  obtain ⟨hLoad, hBack⟩ := hS
  refine ⟨by rw [loadValue_mat_agree_at hCompat hRel p hMat]; exact hLoad, fun hSt => ?_⟩
  rcases hBack hSt with hZ | ⟨range, runs, hRg, hRuns, hNonempty, hAll⟩
  · left; rw [zeroRoot_mat_agree hCompat hRel hMat]; exact hZ
  · right
    refine ⟨range, runs, ?_, hRuns, hNonempty, fun off bs hm => ?_⟩
    · rw [rangeAt_mat_agree hCompat rfl hRel.frameEq hRel.materializedEq p hMat]; exact hRg
    · obtain ⟨h1, h2, h3⟩ := hAll off bs hm
      exact ⟨h1, h2, by rw [hRel.bytesEq]; exact h3⟩

/-- **Reverse materialized write (target progress).** If `Memory` writes a materialized
place, the `RegView` write succeeds too; by determinism the forward simulation then relates
the two results. -/
theorem writeValue_mat_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' n : MemoryRegisters language profile} {ceiling : Nat}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized) {val : language.operands.Val}
    (hW : mem.writeValue q ⟨p, .materialized⟩ val ceiling = some n) :
    ∃ n', ssa.regView.metaView.writeValue q' ⟨p, .materialized⟩ val ceiling = some n' ∧
      StateRel mem ssa.regView base rho pending n n' ∧
      n.frame = q.frame ∧ n.block = q.block ∧ n.instruction = q.instruction ∧ n.live = q.live ∧
      n'.block = q'.block ∧ n'.instruction = q'.instruction ∧ n'.live = q'.live ∧
      (∀ r, r ≠ p.root → (r ∈ n.initialized ↔ r ∈ q.initialized)) := by
  cases hW' : ssa.regView.metaView.writeValue q' ⟨p, .materialized⟩ val ceiling with
  | some n' =>
    obtain ⟨n0, hW0, hRest⟩ := writeValue_mat_simulates hForm hHdr hCompat hRel p hMat hW'
    obtain rfl : n0 = n := Option.some.inj (hW0.symm.trans hW)
    exact ⟨n', rfl, hRest⟩
  | none =>
    exfalso
    have eL := contains_agree (hRel.matLiveAgree p.root hMat)
    have eM := mayInitialize_mat_agree hHdr hCompat hRel p hMat ceiling
    have eA := authorizeWrite_mat_agree hHdr hCompat hRel p hMat ceiling
    have eZ := zeroRoot_mat_agree hCompat hRel hMat
    unfold Memory.writeValue at hW' hW
    dsimp only at hW' hW
    rw [eL, eM, eA] at hW'
    by_cases hG : (!q.live.contains p.root || !mem.mayInitialize q ⟨p, .materialized⟩ ceiling) = true
    · simp only [hG, ↓reduceIte] at hW; cases hW
    have hG' := Bool.eq_false_iff.mpr hG
    simp only [hG', Bool.false_eq_true, ↓reduceIte] at hW' hW
    cases hA : mem.authorizeWrite q ⟨p, .materialized⟩ ceiling with
    | none => rw [hA] at hW; cases hW
    | some owners =>
      rw [hA] at hW' hW
      simp only [bind, Option.bind] at hW' hW
      generalize hMdef : Memory.markWritten q ⟨p, .materialized⟩ owners = M at *
      generalize hM'def : Memory.markWritten q' ⟨p, .materialized⟩ owners = M' at *
      have hMF : M.frame = q.frame := by rw [← hMdef]; rfl
      have hMF' : M'.frame = q'.frame := by rw [← hM'def]; rfl
      have hMZ : M'.zeroValues = M.zeroValues := by rw [← hMdef, ← hM'def]; exact hRel.zeroValuesEq
      have hMT : M'.materialized = M.materialized := by
        rw [← hMdef, ← hM'def]; exact hRel.materializedEq
      have hMBy : M'.bytes = M.bytes := by rw [← hMdef, ← hM'def]; exact hRel.bytesEq
      have hRange : ssa.regView.metaView.rangeAt M' p = mem.rangeAt M p := by
        unfold Memory.rangeAt
        rw [hMT, hMF', hMF, hRel.frameEq, hCompat.matLayout p.root hMat]
      rw [hMF', eZ, ← hMF, hMZ, hRange, hMBy] at hW'
      cases hz : mem.zeroRoot M.frame p.root
      · simp only [hz, Bool.false_eq_true, ↓reduceIte] at hW' hW
        cases hRg : mem.rangeAt M p with
        | none => simp [hRg] at hW
        | some range =>
          simp only [hRg] at hW' hW
          cases hRuns : Memory.byteRuns (language := language) profile.memoryTarget ty val with
          | none => simp [hRuns] at hW
          | some runs =>
            simp only [hRuns] at hW' hW
            cases hSt : Memory.storeRuns profile.memoryTarget ceiling range runs M.bytes with
            | none => simp [hSt] at hW
            | some bytes => simp [hSt] at hW'
      · simp only [hz, ↓reduceIte] at hW' hW
        cases hRL : Memory.replaceLocal (language := language) M.zeroValues p val with
        | none => simp [hRL] at hW
        | some table => simp [hRL] at hW'

/-- Reverse of `writes_mat_simulates`. -/
theorem writes_mat_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' n : MemoryRegisters language profile} {ceiling : Nat}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized) {val : language.operands.Val}
    (hW : mem.Writes q ⟨p, .materialized⟩ val n ceiling) :
    ∃ n', ssa.regView.metaView.Writes q' ⟨p, .materialized⟩ val n' ceiling ∧
      StateRel mem ssa.regView base rho pending n n' ∧
      n.frame = q.frame ∧ n.block = q.block ∧ n.instruction = q.instruction ∧ n.live = q.live ∧
      n'.block = q'.block ∧ n'.instruction = q'.instruction ∧ n'.live = q'.live ∧
      (∀ r, r ≠ p.root → (r ∈ n.initialized ↔ r ∈ q.initialized)) := by
  obtain ⟨⟨hValid, hCopy⟩, hLay, hWV, hStores⟩ := hW
  obtain ⟨n', hWV', hRel', hF, hB, hI, hL, hB', hI', hL', hIn⟩ :=
    writeValue_mat_progress hForm hHdr hCompat hRel p hMat hWV
  refine ⟨n', ⟨⟨?_, ?_⟩, ?_, hWV', ?_⟩, hRel', hF, hB, hI, hL, hB', hI', hL', hIn⟩
  · rw [validPlace_mat_agree hCompat hRel p hMat]; exact hValid
  · intro hInit
    exact hCopy (by rw [← initializedAt_mat_agree hRel p.path hMat]; exact hInit)
  · intro hSt
    obtain ⟨layout, hL1, hL2⟩ := hLay hSt
    refine ⟨layout, ?_, ?_⟩
    · rw [hRel.frameEq, hCompat.matLayout p.root hMat]; exact hL1
    · rw [hRel.materializedEq]; exact hL2
  · exact storesValue_mat_progress (hF ▸ hCompat) hRel' p (hF ▸ hMat) hStores

/-- Beginning a virtual source root on the `Memory` side only (the register already exists). -/
theorem StateRel.mem_live_virtual {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pending q q')
    {x : PlaceId} (hXCls : mem.classAt q.frame x = some .virtual) :
    StateRel mem rv base rho pending { q with live := x :: q.live } q' := by
  have hNe : ∀ p, mem.classAt q.frame p = some .materialized → p ≠ x := by
    intro p hp hEq; rw [hEq, hXCls] at hp; cases hp
  exact {
    frameEq := hRel.frameEq, bytesEq := hRel.bytesEq, zeroValuesEq := hRel.zeroValuesEq
    materializedEq := hRel.materializedEq, addressIdsEq := hRel.addressIdsEq
    nextAddressIdEq := hRel.nextAddressIdEq, ownershipEq := hRel.ownershipEq
    movedFieldsEq := hRel.movedFieldsEq, effectsEq := hRel.effectsEq
    exhaustedEq := hRel.exhaustedEq, callersAddressedEq := hRel.callersAddressedEq
    matLiveAgree := fun p hp => by
      have := hRel.matLiveAgree p hp
      simp only [List.mem_cons, hNe p hp, false_or]; exact this
    matInitAgree := hRel.matInitAgree
    regLiveValid := fun p hp => by
      rcases hRel.regLiveValid p hp with ⟨h1, h2⟩ | h
      · exact Or.inl ⟨h1, List.mem_cons_of_mem _ h2⟩
      · exact Or.inr h
    virtAgree := hRel.virtAgree, pendingAgree := hRel.pendingAgree
    pendingNodup := hRel.pendingNodup, pendingDisjointRho := hRel.pendingDisjointRho
    linearOwned := hRel.linearOwned, linearRhoUnique := hRel.linearRhoUnique }

/-- A virtual target parameter `x` written on the `Memory` side from the value captured in
the pending register `c`: no `RegView` instruction; `rho x := c` (so `x` owns `c`). -/
theorem virtual_param_from_pending {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {rest : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {c : SSAValue language.operands.Ty ty} {val : language.operands.Val}
    (hRel : StateRel mem rv base rho (⟨ty, c, val⟩ :: rest) q q')
    (hWF : mem.StateWF q)
    {x : PlaceId}
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : x ∈ q.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (ceiling : Nat) :
    let stored : MemoryRegisters language profile := { q with
      initialized := if q.initialized.contains x then q.initialized else x :: q.initialized
      virtualValues := (x, val) :: AList.erase q.virtualValues x }
    mem.Writes q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val stored ceiling ∧
      StateRel mem rv base (updateRho rho x (some ⟨ty, .value c⟩)) rest stored q' := by
  intro stored
  have hWrites := mem_write_virtual_only (mem := mem) (val := val) hXCls hXTy hXLive
    (hWF.current.noVirtAddr x hXCls) (hWF.current.noVirtMoved x · hXCls) hWF.ownBounded hXWritePerm ceiling
  refine ⟨hWrites, ?_⟩
  have hXNotMat : ∀ p, mem.classAt q.frame p = some .materialized → p ≠ x := by
    intro p hp hEq; rw [hEq, hXCls] at hp; cases hp
  have hHead := hRel.pendingAgree _ List.mem_cons_self
  obtain ⟨hCTy, hCLive, hCInit, hCVal⟩ := hHead
  have hNodupP := hRel.pendingNodup
  simp only [List.map_cons, List.nodup_cons] at hNodupP
  obtain ⟨hCNotRest, hRestNodup⟩ := hNodupP
  have hDisjC : ∀ z sr, rho z = some sr → match sr.2 with
      | .value v => v.id ≠ c.id | .literal _ => True :=
    hRel.pendingDisjointRho _ List.mem_cons_self
  have hInitStored : ∀ z, z ∈ stored.initialized ↔ z = x ∨ z ∈ q.initialized := by
    intro z
    show z ∈ (if q.initialized.contains x then q.initialized else x :: q.initialized) ↔ _
    split
    · rename_i hc
      constructor
      · exact Or.inr
      · rintro (rfl | h)
        · exact List.contains_iff_mem.mp hc
        · exact h
    · simp
  have hXInitStored : x ∈ stored.initialized := (hInitStored x).mpr (Or.inl rfl)
  exact {
    frameEq := hRel.frameEq
    bytesEq := hRel.bytesEq
    zeroValuesEq := hRel.zeroValuesEq
    materializedEq := hRel.materializedEq
    addressIdsEq := hRel.addressIdsEq
    nextAddressIdEq := hRel.nextAddressIdEq
    ownershipEq := hRel.ownershipEq
    movedFieldsEq := hRel.movedFieldsEq
    effectsEq := hRel.effectsEq
    exhaustedEq := hRel.exhaustedEq
    callersAddressedEq := hRel.callersAddressedEq
    matLiveAgree := hRel.matLiveAgree
    matInitAgree := fun p hp => by
      rw [hInitStored p]
      simp only [hXNotMat p hp, false_or]
      exact hRel.matInitAgree p hp
    regLiveValid := hRel.regLiveValid
    virtAgree := fun z zTy hz hTy hzInit hTrk => by
      by_cases hZX : z = x
      · subst hZX
        have hTyEq : ty = zTy := Option.some.inj (hXTy.symm.trans hTy)
        subst hTyEq
        refine ⟨.value c, by simp [updateRho], hCTy, hCLive, hCInit, ?_⟩
        show AList.lookup q'.virtualValues _ = AList.lookup ((z, val) :: AList.erase q.virtualValues z) z
        rw [alist_lookup_cons_eq]; exact hCVal
      · have hzInit0 : z ∈ q.initialized := ((hInitStored z).mp hzInit).resolve_left hZX
        obtain ⟨srZ, hRhoZ, hMatchZ⟩ := hRel.virtAgree z zTy hz hTy hzInit0 (fun hc hn => hTrk hc (by simp [updateRho, hZX, hn]))
        refine ⟨srZ, by simp [updateRho, hZX, hRhoZ], ?_⟩
        cases srZ with
        | literal l =>
          obtain ⟨v, h1, h2⟩ := hMatchZ
          refine ⟨v, h1, ?_⟩
          show AList.lookup ((x, val) :: AList.erase q.virtualValues x) z = _
          rw [alist_lookup_cons_ne (Ne.symm hZX), alist_lookup_erase_ne (Ne.symm hZX)]
          exact h2
        | value reg =>
          obtain ⟨h1, h2, h3, h4⟩ := hMatchZ
          refine ⟨h1, h2, h3, ?_⟩
          show _ = AList.lookup ((x, val) :: AList.erase q.virtualValues x) z
          rw [alist_lookup_cons_ne (Ne.symm hZX), alist_lookup_erase_ne (Ne.symm hZX)]
          exact h4
    pendingAgree := fun e he => hRel.pendingAgree e (List.mem_cons_of_mem _ he)
    pendingNodup := hRestNodup
    pendingDisjointRho := fun e he z sr hz => by
      by_cases hZX : z = x
      · subst hZX
        simp only [updateRho, ↓reduceIte, Option.some.injEq] at hz
        subst hz
        intro hEq
        exact hCNotRest (hEq ▸ List.mem_map_of_mem he)
      · simp only [updateRho, hZX, ↓reduceIte] at hz
        exact hRel.pendingDisjointRho e (List.mem_cons_of_mem _ he) z sr hz
    linearOwned := fun w wTy hwTy hwLin hwInit => by
      rcases hRel.linearOwned w wTy hwTy hwLin hwInit with ⟨pv, hp⟩ | ⟨z, hZCls, hZTy, hZInit, hZRho⟩
      · rcases List.mem_cons.mp hp with hEq | hTail
        · -- the captured register itself: now owned by `x`
          have h1 := (Sigma.mk.inj hEq).1
          subst h1
          have h2 := (Prod.mk.inj (eq_of_heq (Sigma.mk.inj hEq).2)).1
          subst h2
          refine Or.inr ⟨x, hXCls, hXTy, hXInitStored, by simp [updateRho]⟩
        · exact Or.inl ⟨pv, hTail⟩
      · have hZNeX : z ≠ x := by
          intro hEq; subst hEq
          have hTyEq : ty = wTy := Option.some.inj (hXTy.symm.trans hZTy)
          subst hTyEq
          rw [(hXWritePerm hZInit).1] at hwLin; cases hwLin
        exact Or.inr ⟨z, hZCls, hZTy,
          (hInitStored z).mpr (Or.inr hZInit), by simp [updateRho, hZNeX, hZRho]⟩
    linearRhoUnique := hRel.linearRhoUnique.update
      (fun z _ hZInit hZX => ((hInitStored z).mp hZInit).resolve_left hZX)
      (fun _ _ hEq z tz r _ _ _ _ _ hZRho => by
        obtain ⟨rfl, hV⟩ := Sigma.mk.inj (Option.some.inj hEq)
        cases SSARead.value.inj (eq_of_heq hV)
        exact hDisjC z ⟨tz, .value r⟩ hZRho) }

/-! ## The interleaved parameter writes of one edge -/

/-- One target parameter of a mixed edge: a materialized parameter (written by the `RegView`
`transfer`) or a virtual parameter (its value already captured in a pending register). -/
inductive EdgeSlot (Ty Val : Type) where
  | mat (ty : Ty) (place : Place Ty ty) (cap : SSAValue Ty ty) (val : Val)
  | virt (ty : Ty) (x : PlaceId) (cap : SSAValue Ty ty) (val : Val)

namespace EdgeSlot

variable {Ty Val : Type}

def root : EdgeSlot Ty Val → PlaceId
  | .mat _ p _ _ => p.root
  | .virt _ x _ _ => x

def value : EdgeSlot Ty Val → Val
  | .mat _ _ _ v => v
  | .virt _ _ _ v => v

/-- The `Memory` block parameter of the slot. -/
def memParam : EdgeSlot Ty Val → Sigma (MemoryPlace Ty)
  | .mat ty p _ _ => ⟨ty, ⟨p, .materialized⟩⟩
  | .virt ty x _ _ => ⟨ty, ⟨⟨x, []⟩, .virtual⟩⟩

/-- The `transfer` destinations (materialized slots, in parameter order). -/
def matDests : List (EdgeSlot Ty Val) → List (Sigma (Place Ty))
  | [] => []
  | .mat ty p _ _ :: rest => ⟨ty, p⟩ :: matDests rest
  | .virt .. :: rest => matDests rest

def matVals : List (EdgeSlot Ty Val) → List Val
  | [] => []
  | .mat _ _ _ v :: rest => v :: matVals rest
  | .virt .. :: rest => matVals rest

/-- The pending captures still unread when `transfer` has consumed the materialized ones. -/
def captures : List (EdgeSlot Ty Val) → List (Sigma fun ty : Ty => SSAValue Ty ty × Val)
  | [] => []
  | .mat .. :: rest => captures rest
  | .virt ty _ c v :: rest => ⟨ty, c, v⟩ :: captures rest

def rhoAfter {Literal : Ty → Type} (rho : Rho Ty Literal) : List (EdgeSlot Ty Val) → Rho Ty Literal
  | [] => rho
  | .mat .. :: rest => rhoAfter rho rest
  | .virt ty x c _ :: rest => rhoAfter (updateRho rho x (some ⟨ty, .value c⟩)) rest

/-- Every capture register, in parameter order (the `pending` list after the capture jump). -/
def allCaps : List (EdgeSlot Ty Val) → List (Sigma fun ty : Ty => SSAValue Ty ty × Val)
  | [] => []
  | .mat ty _ c v :: rest => ⟨ty, c, v⟩ :: allCaps rest
  | .virt ty _ c v :: rest => ⟨ty, c, v⟩ :: allCaps rest

theorem allCaps_values : ∀ (slots : List (EdgeSlot Ty Val)),
    (allCaps slots).map (fun e => e.2.2) = slots.map value
  | [] => rfl
  | .mat .. :: rest => by simp [allCaps, value, allCaps_values rest]
  | .virt .. :: rest => by simp [allCaps, value, allCaps_values rest]

theorem memParam_types : ∀ (slots : List (EdgeSlot Ty Val)),
    (slots.map memParam).map Sigma.fst = (allCaps slots).map Sigma.fst
  | [] => rfl
  | .mat .. :: rest => by simp [allCaps, memParam, memParam_types rest]
  | .virt .. :: rest => by simp [allCaps, memParam, memParam_types rest]

end EdgeSlot

/-- A virtual slot's root `x` differs from the root of every slot in `rest`: the one statement of
virtual-slot distinctness, used by `SlotsOK` (at a state) and `EdgeSlot.VirtDistinct` (on the list). -/
abbrev EdgeSlot.VirtFresh {Ty Val : Type} (x : PlaceId) (rest : List (EdgeSlot Ty Val)) : Prop :=
  ∀ s ∈ rest, s.root ≠ x

/-- Static and write-permission side conditions of the slots, on the state at the write.
A virtual slot's root differs from every later slot's root; materialized slots may share a root
(the sealed `VirtualParamDestinations`: materialized destinations are written in order and may
overlap), and both sides write them in the same order on the same heap. -/
def SlotsOK (mem : Memory lang profile) (q : MemoryRegisters language profile) :
    List (EdgeSlot language.operands.Ty language.operands.Val) → Prop
  | [] => True
  | .mat _ p _ _ :: rest => mem.classAt q.frame p.root = some .materialized ∧ SlotsOK mem q rest
  | .virt ty x _ _ :: rest => mem.classAt q.frame x = some .virtual ∧
      mem.rootType q.frame x = some ty ∧
      (x ∈ q.initialized → language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true) ∧
      EdgeSlot.VirtFresh x rest ∧ SlotsOK mem q rest

theorem SlotsOK.virt_mem {mem : Memory lang profile} {q : MemoryRegisters language profile} :
    ∀ (slots : List (EdgeSlot language.operands.Ty language.operands.Val)),
      SlotsOK mem q slots →
      ∀ ty x (c : SSAValue language.operands.Ty ty) v, EdgeSlot.virt ty x c v ∈ slots →
        mem.classAt q.frame x = some .virtual ∧ mem.rootType q.frame x = some ty
  | [], _, _, _, _, _, h => nomatch h
  | .mat .. :: rest, ⟨_, hOK⟩, ty, x, c, v, h => by
    rcases List.mem_cons.mp h with h | h
    · cases h
    · exact SlotsOK.virt_mem rest hOK ty x c v h
  | .virt .. :: rest, ⟨hC, hT, _, _, hOK⟩, ty, x, c, v, h => by
    rcases List.mem_cons.mp h with h | h
    · cases h; exact ⟨hC, hT⟩
    · exact SlotsOK.virt_mem rest hOK ty x c v h

theorem SlotsOK.mat_mem {mem : Memory lang profile} {q : MemoryRegisters language profile} :
    ∀ (slots : List (EdgeSlot language.operands.Ty language.operands.Val)),
      SlotsOK mem q slots →
      ∀ ty (p : Place language.operands.Ty ty) (c : SSAValue language.operands.Ty ty) v,
        EdgeSlot.mat ty p c v ∈ slots → mem.classAt q.frame p.root = some .materialized
  | [], _, _, _, _, _, h => nomatch h
  | .mat .. :: rest, ⟨hC, hOK⟩, ty, p, c, v, h => by
    rcases List.mem_cons.mp h with h | h
    · cases h; exact hC
    · exact SlotsOK.mat_mem rest hOK ty p c v h
  | .virt .. :: rest, ⟨_, _, _, _, hOK⟩, ty, p, c, v, h => by
    rcases List.mem_cons.mp h with h | h
    · cases h
    · exact SlotsOK.mat_mem rest hOK ty p c v h

/-- A virtual slot's root is not a materialized root: `classAt` is a function. -/
theorem SlotsOK.virt_ne_mat {mem : Memory lang profile} {q : MemoryRegisters language profile}
    {slots : List (EdgeSlot language.operands.Ty language.operands.Val)} (hOK : SlotsOK mem q slots)
    {r : PlaceId} (hr : mem.classAt q.frame r = some .materialized) :
    ∀ ty x (c : SSAValue language.operands.Ty ty) v, EdgeSlot.virt ty x c v ∈ slots → x ≠ r := by
  intro ty x c v hm hx
  have := (SlotsOK.virt_mem slots hOK ty x c v hm).1
  rw [hx, hr] at this; cases this

/-- The write permission of a virtual slot depends on its root's initialization only, so `SlotsOK`
survives any change of `initialized` away from `root0` when no virtual slot names `root0`. -/
theorem SlotsOK.mono {mem : Memory lang profile} {q n : MemoryRegisters language profile}
    {root0 : PlaceId} (hF : n.frame = q.frame)
    (hI : ∀ r, r ≠ root0 → r ∈ n.initialized → r ∈ q.initialized) :
    ∀ {slots : List (EdgeSlot language.operands.Ty language.operands.Val)},
      (∀ ty x (c : SSAValue language.operands.Ty ty) v, EdgeSlot.virt ty x c v ∈ slots → x ≠ root0) →
      SlotsOK mem q slots → SlotsOK mem n slots
  | [], _, _ => trivial
  | .mat _ _ _ _ :: _, hNot, ⟨h1, h3⟩ =>
    ⟨hF ▸ h1, SlotsOK.mono hF hI (fun ty x c v hs => hNot ty x c v (List.mem_cons_of_mem _ hs)) h3⟩
  | .virt _ x _ _ :: _, hNot, ⟨h1, h2, h3, h4, h5⟩ =>
    ⟨hF ▸ h1, hF ▸ h2, fun hx => hF ▸ h3 (hI x (hNot _ _ _ _ List.mem_cons_self) hx), h4,
      SlotsOK.mono hF hI (fun ty x c v hs => hNot ty x c v (List.mem_cons_of_mem _ hs)) h5⟩

/-- **Virtual distinctness** of a slot list: each virtual slot is `VirtFresh` against the later
slots (the clause `SlotsOK` carries, read off by `SlotsOK.virtDistinct`). Materialized slots may
repeat a root. -/
def EdgeSlot.VirtDistinct {Ty Val : Type} : List (EdgeSlot Ty Val) → Prop
  | [] => True
  | .mat .. :: rest => EdgeSlot.VirtDistinct rest
  | .virt _ x _ _ :: rest => EdgeSlot.VirtFresh x rest ∧ EdgeSlot.VirtDistinct rest

theorem SlotsOK.virtDistinct {mem : Memory lang profile} {q : MemoryRegisters language profile} :
    ∀ {slots : List (EdgeSlot language.operands.Ty language.operands.Val)},
      SlotsOK mem q slots → EdgeSlot.VirtDistinct slots
  | [], _ => trivial
  | .mat _ _ _ _ :: rest, ⟨_, h⟩ => SlotsOK.virtDistinct (slots := rest) h
  | .virt _ _ _ _ :: rest, ⟨_, _, _, hNot, h⟩ => ⟨hNot, SlotsOK.virtDistinct (slots := rest) h⟩

theorem SlotsOK.mono_sub {mem : Memory lang profile} {q n : MemoryRegisters language profile}
    (hF : n.frame = q.frame) (hI : ∀ r, r ∈ n.initialized → r ∈ q.initialized) :
    ∀ {slots : List (EdgeSlot language.operands.Ty language.operands.Val)},
      SlotsOK mem q slots → SlotsOK mem n slots
  | [], _ => trivial
  | .mat _ _ _ _ :: _, ⟨h1, h3⟩ => ⟨hF ▸ h1, SlotsOK.mono_sub hF hI h3⟩
  | .virt _ x _ _ :: _, ⟨h1, h2, h3, h4, h5⟩ =>
    ⟨hF ▸ h1, hF ▸ h2, fun hx => hF ▸ h3 (hI x hx), h4, SlotsOK.mono_sub hF hI h5⟩

/-- **Edge parameter writes.** The `RegView` `transfer` writes the materialized parameters
(`matDests`, in order, each begun if not live); the virtual parameters are already captured
in pending registers. Then `Memory` writes the complete interleaved parameter list in its
own order, at the same ceiling, and `StateRel` holds afterwards with `rho`
re-pointed from each virtual parameter to its capture register. Generic in the number,
order and liveness of the parameters and in the ceiling. -/
theorem writeParams_edge_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {ceiling : Nat} :
    ∀ (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
      {rho : Rho language.operands.Ty lang.literal}
      {q q' n' : MemoryRegisters language profile},
      FrameCompat mem ssa q.frame base →
      StateRel mem ssa.regView base rho (EdgeSlot.captures slots) q q' →
      mem.StateWF q →
      SlotsOK mem q slots →
      ssa.regView.metaView.WriteParams ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩)
        (EdgeSlot.matVals slots) q' n' false ceiling →
      ∃ n, mem.WriteParams (slots.map EdgeSlot.memParam) (slots.map EdgeSlot.value) q n false ceiling ∧
        StateRel mem ssa.regView base (EdgeSlot.rhoAfter rho slots) [] n n' ∧
        n.frame = q.frame ∧ n.block = q.block ∧ n.instruction = q.instruction
  | [], rho, q, q', n', _, hRel, _, _, hW' => by
    cases hW'
    exact ⟨q, .nil q, hRel, rfl, rfl, rfl⟩
  | .mat ty p _ v :: rest, rho, q, q', n', hCompat, hRel, hWF, ⟨hMat, hOK⟩, hW' => by
    obtain ⟨started', stored', hBeg', hWr', hRest'⟩ := WriteParams.cons_inv hW'
    have hBegin : ∃ started, (if q.live.contains p.root then started = q
          else mem.Begins q p.root started ceiling) ∧
        StateRel mem ssa.regView base rho (EdgeSlot.captures rest) started started' ∧
        started.frame = q.frame ∧ started.block = q.block ∧ started.instruction = q.instruction ∧
        started.initialized = q.initialized := by
      have eL := contains_agree (hRel.matLiveAgree p.root hMat)
      dsimp only at hBeg'
      rw [eL] at hBeg'
      split at hBeg'
      · rename_i hc
        subst hBeg'
        exact ⟨q, by simp only [hc, ↓reduceIte], hRel, rfl, rfl, rfl, rfl⟩
      · rename_i hc
        obtain ⟨started, hB, hR, hF, hBl, hI, -, -⟩ := begins_mat_simulates hForm hCompat hRel p.root hMat hBeg'
        refine ⟨started, by simp only [hc, Bool.false_eq_true, ↓reduceIte]; exact hB, hR, hF, hBl, hI, ?_⟩
        obtain ⟨-, hCase⟩ := hB
        rcases hCase with ⟨hV, _⟩ | ⟨_, layout, _, hSz⟩
        · rw [hMat] at hV; cases hV
        · rcases hSz with ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩ <;> rfl
    obtain ⟨started, hBeg, hRelS, hFS, hBS, hIS, hInitS⟩ := hBegin
    obtain ⟨stored, hWr, hRelW, hFW, hBW, hIW, -, -, -, -, hInW⟩ :=
      writes_mat_simulates hForm hHdr (hFS ▸ hCompat) hRelS p (hFS ▸ hMat) hWr'
    have hOK' : SlotsOK mem stored rest :=
      SlotsOK.mono (root0 := p.root) (hFW.trans hFS)
        (fun r hr hm => hInitS ▸ (hInW r hr).mp hm) (hOK.virt_ne_mat hMat) hOK
    obtain ⟨n, hWP, hRelN, hFN, hBN, hIN⟩ :=
      writeParams_edge_simulates hForm hHdr rest (((hFW.trans hFS)).symm ▸ hCompat) hRelW
        ((hWF.start hBeg).writes hWr) hOK' hRest'
    exact ⟨n, .cons hBeg hWr hWP, hRelN, hFN.trans (hFW.trans hFS), hBN.trans (hBW.trans hBS),
      hIN.trans (hIW.trans hIS)⟩
  | .virt ty x c v :: rest, rho, q, q', n', hCompat, hRel, hWF, ⟨hXCls, hXTy, hPerm, hNot, hOK⟩, hW' => by
    have hBegin : ∃ started, (if q.live.contains x then started = q
          else mem.Begins q x started ceiling) ∧
        StateRel mem ssa.regView base rho (EdgeSlot.captures (.virt ty x c v :: rest)) started q' ∧
        started.frame = q.frame ∧ started.block = q.block ∧ started.instruction = q.instruction ∧
        started.initialized = q.initialized ∧ x ∈ started.live := by
      by_cases hc : q.live.contains x = true
      · exact ⟨q, by simp only [hc, ↓reduceIte], hRel, rfl, rfl, rfl, rfl, List.contains_iff_mem.mp hc⟩
      · refine ⟨{ q with live := x :: q.live }, ?_, StateRel.mem_live_virtual hRel hXCls,
          rfl, rfl, rfl, rfl, List.mem_cons_self⟩
        simp only [hc, Bool.false_eq_true, ↓reduceIte]
        exact ⟨fun h => hc (List.contains_iff_mem.mpr h), Or.inl ⟨hXCls, rfl⟩⟩
    obtain ⟨started, hBeg, hRelS, hFS, hBS, hIS, hInitS, hXLive⟩ := hBegin
    have hW := virtual_param_from_pending (c := c) (val := v) hRelS (hWF.start hBeg) (x := x) (hFS ▸ hXCls)
      (hFS ▸ hXTy) hXLive (fun h => hFS ▸ hPerm (hInitS ▸ h)) ceiling
    dsimp only at hW
    obtain ⟨hWr, hRelW⟩ := hW
    let stored : MemoryRegisters language profile := { started with
        initialized := if started.initialized.contains x then started.initialized else x :: started.initialized
        virtualValues := (x, v) :: AList.erase started.virtualValues x }
    have hFSt : stored.frame = q.frame := hFS
    have hOK' : SlotsOK mem stored rest := by
      refine SlotsOK.mono (root0 := x) hFSt (fun r hr hm => ?_) (fun _ _ _ _ hs => hNot _ hs) hOK
      rw [← hInitS]
      dsimp only [stored] at hm
      split at hm
      · exact hm
      · exact (List.mem_cons.mp hm).resolve_left hr
    obtain ⟨n, hWP, hRelN, hFN, hBN, hIN⟩ :=
      writeParams_edge_simulates hForm hHdr rest (hFS.symm ▸ hCompat) hRelW ((hWF.start hBeg).writes hWr) hOK' hW'
    exact ⟨n, .cons hBeg hWr hWP, hRelN, hFN.trans hFS, hBN.trans hBS, hIN.trans hIS⟩

/-- **Reverse edge parameter writes (edge-transfer progress).** If `Memory` writes the
complete interleaved parameter list, the `RegView` `transfer` writes the materialized
parameters, and `StateRel` relates the results with the re-pointed `rho`. -/
theorem writeParams_edge_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {ceiling : Nat} :
    ∀ (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
      {rho : Rho language.operands.Ty lang.literal}
      {q q' n : MemoryRegisters language profile},
      FrameCompat mem ssa q.frame base →
      StateRel mem ssa.regView base rho (EdgeSlot.captures slots) q q' →
      mem.StateWF q →
      SlotsOK mem q slots →
      mem.WriteParams (slots.map EdgeSlot.memParam) (slots.map EdgeSlot.value) q n false ceiling →
      ∃ n', ssa.regView.metaView.WriteParams
          ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩)
          (EdgeSlot.matVals slots) q' n' false ceiling ∧
        StateRel mem ssa.regView base (EdgeSlot.rhoAfter rho slots) [] n n' ∧
        n.frame = q.frame ∧ n.block = q.block ∧ n.instruction = q.instruction
  | [], rho, q, q', n, _, hRel, _, _, hW => by
    cases hW
    exact ⟨q', .nil q', hRel, rfl, rfl, rfl⟩
  | .mat ty p _ v :: rest, rho, q, q', n, hCompat, hRel, hWF, ⟨hMat, hOK⟩, hW => by
    obtain ⟨started, stored, hBeg, hWr, hRest⟩ := WriteParams.cons_inv hW
    have eL := contains_agree (hRel.matLiveAgree p.root hMat)
    have hBegin : ∃ started', (if q'.live.contains p.root then started' = q'
          else ssa.regView.metaView.Begins q' p.root started' ceiling) ∧
        StateRel mem ssa.regView base rho (EdgeSlot.captures rest) started started' ∧
        started.frame = q.frame ∧ started.block = q.block ∧ started.instruction = q.instruction ∧
        started.initialized = q.initialized := by
      dsimp only at hBeg
      rw [eL]
      split at hBeg
      · rename_i hc
        subst hBeg
        exact ⟨q', by simp only [hc, ↓reduceIte], hRel, rfl, rfl, rfl, rfl⟩
      · rename_i hc
        obtain ⟨started', hB, hR, hF, hBl, hI, -, -⟩ := begins_mat_progress hForm hCompat hRel p.root hMat hBeg
        refine ⟨started', by simp only [hc, Bool.false_eq_true, ↓reduceIte]; exact hB, hR, hF, hBl, hI, ?_⟩
        obtain ⟨-, hCase⟩ := hBeg
        rcases hCase with ⟨hV, _⟩ | ⟨_, layout, _, hSz⟩
        · rw [hMat] at hV; cases hV
        · rcases hSz with ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩ <;> rfl
    obtain ⟨started', hBeg', hRelS, hFS, hBS, hIS, hInitS⟩ := hBegin
    obtain ⟨stored', hWr', hRelW, hFW, hBW, hIW, -, -, -, -, hInW⟩ :=
      writes_mat_progress hForm hHdr (hFS ▸ hCompat) hRelS p (hFS ▸ hMat) hWr
    have hOK' : SlotsOK mem stored rest :=
      SlotsOK.mono (root0 := p.root) (hFW.trans hFS)
        (fun r hr hm => hInitS ▸ (hInW r hr).mp hm) (hOK.virt_ne_mat hMat) hOK
    obtain ⟨n', hWP', hRelN, hFN, hBN, hIN⟩ :=
      writeParams_edge_progress hForm hHdr rest (((hFW.trans hFS)).symm ▸ hCompat) hRelW
        ((hWF.start hBeg).writes hWr) hOK' hRest
    exact ⟨n', .cons hBeg' hWr' hWP', hRelN, hFN.trans (hFW.trans hFS), hBN.trans (hBW.trans hBS),
      hIN.trans (hIW.trans hIS)⟩
  | .virt ty x c v :: rest, rho, q, q', n, hCompat, hRel, hWF, ⟨hXCls, hXTy, hPerm, hNot, hOK⟩, hW => by
    obtain ⟨started, stored, hBeg, hWr, hRest⟩ := WriteParams.cons_inv hW
    have hBegin : StateRel mem ssa.regView base rho (EdgeSlot.captures (.virt ty x c v :: rest)) started q' ∧
        started.frame = q.frame ∧ started.block = q.block ∧ started.instruction = q.instruction ∧
        started.initialized = q.initialized ∧ x ∈ started.live := by
      dsimp only [EdgeSlot.memParam] at hBeg
      split at hBeg
      · rename_i hc
        subst hBeg
        exact ⟨hRel, rfl, rfl, rfl, rfl, List.contains_iff_mem.mp hc⟩
      · obtain ⟨-, hCase⟩ := hBeg
        rcases hCase with ⟨_, rfl⟩ | ⟨hM, _⟩
        · exact ⟨StateRel.mem_live_virtual hRel hXCls, rfl, rfl, rfl, rfl, List.mem_cons_self⟩
        · rw [hXCls] at hM; cases hM
    obtain ⟨hRelS, hFS, hBS, hIS, hInitS, hXLive⟩ := hBegin
    have hW0 := virtual_param_from_pending (c := c) (val := v) hRelS (hWF.start hBeg) (x := x) (hFS ▸ hXCls)
      (hFS ▸ hXTy) hXLive (fun h => hFS ▸ hPerm (hInitS ▸ h)) ceiling
    dsimp only at hW0
    obtain ⟨hWr0, hRelW⟩ := hW0
    let stored0 : MemoryRegisters language profile := { started with
        initialized := if started.initialized.contains x then started.initialized else x :: started.initialized
        virtualValues := (x, v) :: AList.erase started.virtualValues x }
    have hSt : stored = stored0 := Option.some.inj (hWr.2.2.1.symm.trans hWr0.2.2.1)
    subst hSt
    have hFSt : stored0.frame = q.frame := hFS
    have hOK' : SlotsOK mem stored0 rest := by
      refine SlotsOK.mono (root0 := x) hFSt (fun r hr hm => ?_) (fun _ _ _ _ hs => hNot _ hs) hOK
      rw [← hInitS]
      dsimp only [stored0] at hm
      split at hm
      · exact hm
      · exact (List.mem_cons.mp hm).resolve_left hr
    obtain ⟨n', hWP', hRelN, hFN, hBN, hIN⟩ :=
      writeParams_edge_progress hForm hHdr rest (hFS.symm ▸ hCompat) hRelW ((hWF.start hBeg).writes hWr) hOK' hRest
    exact ⟨n', hWP', hRelN, hFN.trans hFS, hBN.trans hBS, hIN.trans hIS⟩

/-- The `transfer` source operands: the capture registers of the materialized slots. They depend
only on the slots' shape (`EdgeSlot.capReads_eq`), so the lowered code reads them off value-free
slots. -/
def EdgeSlot.capReads (base : Nat) {Val : Type} :
    List (EdgeSlot language.operands.Ty Val) →
      List (Sigma (MemoryRead language.operands.Ty lang.literal))
  | [] => []
  | .mat ty _ c _ :: rest => ⟨ty, BIR.registerRead (lang := lang) base (.value c)⟩ :: capReads base rest
  | .virt .. :: rest => capReads base rest

theorem EdgeSlot.capReads_whole (base : Nat) :
    ∀ slots : List (EdgeSlot language.operands.Ty language.operands.Val),
      ReadsWhole (lang := lang) (EdgeSlot.capReads (lang := lang) base slots)
  | [] => fun _ h => nomatch h
  | .mat _ _ c _ :: rest => by
    intro r hr
    rcases List.mem_cons.mp hr with rfl | hr
    · exact registerRead_whole (lang := lang) base (SSARead.value c)
    · exact EdgeSlot.capReads_whole base rest r hr
  | .virt .. :: rest => EdgeSlot.capReads_whole base rest

/-- The `transfer` reads of the materialized captures are `RegView`-only: they consume the
materialized entries of `pending` and return exactly the materialized parameter values. -/
theorem transfer_reads_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa q.frame base) :
    ∀ (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
      (pendL : Pending language.operands.Ty language.operands.Val)
      {q' q'a : MemoryRegisters language profile} {vs : List language.operands.Val},
      StateRel mem ssa.regView base rho (pendL ++ EdgeSlot.allCaps slots) q q' →
      ssa.regView.metaView.StateWF q' →
      ssa.regView.metaView.readOperands (EdgeSlot.capReads (lang := lang) base slots) q' = some (vs, q'a) →
      vs = EdgeSlot.matVals slots ∧
        StateRel mem ssa.regView base rho (pendL ++ EdgeSlot.captures slots) q q'a
  | [], pendL, q', q'a, vs, hRel, hWF', h => by
    simp only [EdgeSlot.capReads, Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨rfl, rfl⟩ := h
    exact ⟨rfl, hRel⟩
  | .mat ty pl c v :: rest, pendL, q', q'a, vs, hRel, hWF', h => by
    simp only [EdgeSlot.capReads, Memory.readOperands, bind, Option.bind] at h
    cases hr : ssa.regView.metaView.readValue q' (BIR.registerRead (lang := lang) base (.value c)) with
    | none => simp [hr] at h
    | some pr =>
      obtain ⟨val', s1⟩ := pr
      simp only [hr] at h
      cases ht : ssa.regView.metaView.readOperands (EdgeSlot.capReads (lang := lang) base rest) s1 with
      | none => simp [ht] at h
      | some pr2 =>
        obtain ⟨vt, sEnd⟩ := pr2
        simp only [ht, pure, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl⟩ := h
        obtain ⟨hv, hRel1, -⟩ := readValue_pending_simulates hForm (pendL := pendL)
          (pendR := EdgeSlot.allCaps rest) hCompat hRel hWF' hr
        obtain ⟨hvt, hRel2⟩ := transfer_reads_simulates hForm hCompat rest pendL hRel1
          (hWF'.readValue (registerRead_whole base (SSARead.value c)) hr) ht
        exact ⟨by rw [hv, hvt]; rfl, hRel2⟩
  | .virt ty x c v :: rest, pendL, q', q'a, vs, hRel, hWF', h => by
    simp only [EdgeSlot.capReads] at h
    have hRel' : StateRel mem ssa.regView base rho ((pendL ++ [⟨ty, c, v⟩]) ++ EdgeSlot.allCaps rest) q q' := by
      simpa [EdgeSlot.allCaps] using hRel
    obtain ⟨hv, hRel2⟩ := transfer_reads_simulates hForm hCompat rest (pendL ++ [⟨ty, c, v⟩]) hRel' hWF' h
    exact ⟨hv, by simpa [EdgeSlot.captures] using hRel2⟩

/-- **Register read progress (core).** A virtual register that is typed, live, initialized
and holds a value in the `RegView` state is read (copy or move by type) to that value. -/
theorem readValue_register_progress {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {v : SSAValue language.operands.Ty ty}
    {val : language.operands.Val}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    (hWF' : ssa.regView.metaView.StateWF q')
    (hRTy : ssa.regView.metaView.rootType q'.frame ⟨base + v.id⟩ = some ty)
    (hRLive : (⟨base + v.id⟩ : PlaceId) ∈ q'.live)
    (hRInit : (⟨base + v.id⟩ : PlaceId) ∈ q'.initialized)
    (hRVal : AList.lookup q'.virtualValues ⟨base + v.id⟩ = some val) :
    ∃ afterRead', ssa.regView.metaView.readValue q' (BIR.registerRead base (.value v)) =
      some (val, afterRead') := by
  let r : PlaceId := ⟨base + v.id⟩
  have hRVirt : ssa.regView.metaView.classAt q'.frame r = some .virtual :=
    hRel.frameEq ▸ (hCompat.regVirtual hForm v.id ty (hRel.frameEq ▸ hRTy)).1
  have hNoAddrR : AList.lookup q'.addressIds r = none := hWF'.current.noVirtAddr r hRVirt
  have hOwnB' : Own.OwnIdsBounded q'.ownership := hWF'.ownBounded
  have hLoadR := virtual_loadValue_eq (memory := ssa.regView.metaView) hRVirt hRTy hRLive hRInit
    (hWF'.current.noVirtMoved r · hRVirt)
  cases hCopy : language.operands.isCopy ty with
  | true =>
    simp only [BIR.registerRead, hCopy, ↓reduceIte]
    refine ⟨q', (Memory.copyRead_iff ..).mpr ⟨hCopy, ?_, ?_, rfl⟩⟩
    · exact unaddressed_ownerAccess_shared hNoAddrR hOwnB'
    · rw [BIR.register, hLoadR, hRVal]
  | false =>
    obtain ⟨oR, hOwnR⟩ := unaddressed_own_move_some (memory := ssa.regView.metaView) (ty := ty) hCopy
      hNoAddrR hOwnB'
    simp only [BIR.registerRead, hCopy, Bool.false_eq_true, ↓reduceIte, BIR.register]
    unfold Memory.readValue
    simp only [bind, Option.bind]
    rw [hOwnR, hLoadR, hRVal]
    simp only [List.isEmpty_nil, Bool.not_true, Bool.false_eq_true, ↓reduceIte, pure,
      Option.some.injEq, Prod.mk.injEq, true_and, exists_eq']

/-- **Pending register read progress.** A pending capture register is live, initialized
and holds its value, so the `RegView` read of it (copy or move by type) succeeds. -/
theorem readValue_pending_progress {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {v : SSAValue language.operands.Ty ty}
    {val : language.operands.Val}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q') (hWF' : ssa.regView.metaView.StateWF q')
    (hIn : (⟨ty, v, val⟩ : Sigma fun t => SSAValue _ t × _) ∈ pending) :
    ∃ afterRead', ssa.regView.metaView.readValue q' (BIR.registerRead base (.value v)) =
      some (val, afterRead') := by
  obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hRel.pendingAgree _ hIn
  exact readValue_register_progress hForm hCompat hRel hWF' hRTy hRLive hRInit hRVal

/-- **Materialized pre-reads leave virtual roots alone.** Reading the materialized load
prefix keeps every virtual root's initialization and `virtualValues` entry unchanged. -/
theorem readOperands_mat_virtual_eq {mem : Memory lang profile}
    {preOps : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s0 sMid : MemoryRegisters language profile} {vs : List language.operands.Val}
    (hInv0 : MemMicroInv mem s0)
    (hMatAll : ∀ op ∈ preOps, IsMatRead mem s0.frame op)
    (hPre : mem.readOperands preOps s0 = some (vs, sMid)) :
    ∀ x, mem.classAt s0.frame x = some .virtual →
      (x ∈ sMid.initialized ↔ x ∈ s0.initialized) ∧
      AList.lookup sMid.virtualValues x = AList.lookup s0.virtualValues x := by
  induction preOps generalizing s0 vs with
  | nil =>
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hPre
    obtain ⟨_, rfl⟩ := hPre
    exact fun _ _ => ⟨Iff.rfl, rfl⟩
  | cons hd tl ih =>
    simp only [Memory.readOperands, bind, Option.bind] at hPre
    cases h1 : mem.readValue s0 hd.2 with
    | none => simp [h1] at hPre
    | some p1 =>
      obtain ⟨v1, s1⟩ := p1
      simp only [h1] at hPre
      cases h2 : mem.readOperands tl s1 with
      | none => simp [h2] at hPre
      | some p2 =>
        obtain ⟨vt, sEnd⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at hPre
        obtain ⟨_, rfl⟩ := hPre
        obtain ⟨hInv1, hF1, _, hVirt1⟩ := hInv0.of_mat_read (hMatAll hd List.mem_cons_self) h1
        intro x hx
        obtain ⟨hI, hV⟩ := ih hInv1 (fun op hop => hF1 ▸ hMatAll op (List.mem_cons_of_mem _ hop))
          h2 x (hF1 ▸ hx)
        exact ⟨hI.trans (hVirt1 x hx).1, hV.trans (hVirt1 x hx).2⟩

/-- A successful `Memory` copy or move read of a ready virtual root reads a defined
`virtualValues` entry. -/
theorem virtual_read_value_defined {mem : Memory lang profile}
    {q q1 : MemoryRegisters language profile}
    {ty : language.operands.Ty} {mRead : MemoryRead language.operands.Ty lang.literal ty}
    {x : PlaceId} {val : language.operands.Val}
    (hInv : MemMicroInv mem q)
    (hX : mRead = .copy ⟨⟨x, []⟩, .virtual⟩ ∨ mRead = .move ⟨⟨x, []⟩, .virtual⟩)
    (hReady : VirtualReadReady mem q mRead)
    (hRead : mem.readValue q mRead = some (val, q1)) :
    (AList.lookup q.virtualValues x).isSome = true := by
  rcases hX with rfl | rfl
  · obtain ⟨hCls, hTy, hLive, hInit, _⟩ := hReady
    have hLoad := ((Memory.copyRead_iff ..).mp hRead).2.2.1
    rw [virtual_loadValue_eq hCls hTy hLive hInit (hInv.noVirtMoved x · hCls)] at hLoad
    simp [hLoad]
  · obtain ⟨hCls, hTy, hLive, hInit, _⟩ := hReady
    have hSome : (mem.readValue q (ty := ty) (.move ⟨⟨x, []⟩, .virtual⟩)).isSome = true := by
      rw [hRead]; rfl
    have hLoad := ((Memory.moveRead_iff ..).mp hSome).2
    rwa [virtual_loadValue_eq hCls hTy hLive hInit (hInv.noVirtMoved x · hCls)] at hLoad

/-- **Head-operand read progress.** If `Memory` reads the source head operand (from the
pre-read state `q`), the `RegView` reads the renamed head operand to the same value: a
literal decodes identically, a pending materialized load register is readable
(`readValue_pending_progress`), and a virtual root's `rho` image is readable because the
materialized pre-reads leave its `virtualValues` entry unchanged
(`readOperands_mat_virtual_eq`) and `virtAgree` transports it to the register or literal. -/
theorem readArgs_head_progress {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {site : CFGSite}
    {ty : language.operands.Ty}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {mArg : MemoryRead language.operands.Ty lang.literal ty}
    {lHead lTail : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArg : SSARead language.operands.Ty lang.literal ty}
    {pHead pTail : Pending language.operands.Ty language.operands.Val}
    {q q' q1 : MemoryRegisters language profile}
    {v : language.operands.Val}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hMatLoads : ∀ op ∈ extractLoadPreOps lHead ++ extractLoadPreOps lTail,
      IsMatRead mem q.frame op)
    (hR : R mem ssa.regView base rho0 (extractLoadPreOps lHead ++ extractLoadPreOps lTail)
      (pHead ++ pTail) q q')
    (hPMHead : PendingMatchesLoads lHead pHead)
    (hHead : ReadRenames site rho0 mArg lHead sArg rho1)
    (hReady : OperandReady mem q mArg)
    (hRead : mem.readValue q mArg = some (v, q1)) :
    ∃ s1', ssa.regView.metaView.readValue q' (BIR.registerRead base sArg) = some (v, s1') := by
  have hMatTail : ∀ op ∈ extractLoadPreOps lTail, IsMatRead mem q.frame op :=
    fun op hop => hMatLoads op (List.mem_append_right _ hop)
  have hInv0 : MemMicroInv mem q := hWF.memMicroInv
  -- Some value is read on the `RegView` side; the simulation step then fixes it to `v`.
  have hSome : ∃ v' s1', ssa.regView.metaView.readValue q' (BIR.registerRead base sArg) = some (v', s1') := by
    -- A virtual root `x` read by `Memory` is readable through its `rho` image.
    have hVirt : ∀ (x : PlaceId) (sr : SSARead language.operands.Ty lang.literal ty),
        rho0 x = some ⟨ty, sr⟩ → pHead = [] → lHead = [] →
        (mArg = .copy ⟨⟨x, []⟩, .virtual⟩ ∨ mArg = .move ⟨⟨x, []⟩, .virtual⟩) →
        VirtualReadReady mem q mArg →
        ∃ v' s1', ssa.regView.metaView.readValue q' (BIR.registerRead base sr) = some (v', s1') := by
      intro x sr hRho hPNil hLNil hX hReadyX
      subst hPNil hLNil
      obtain ⟨qMid, preVals, hPre, _, hRel⟩ := hR
      simp only [extractLoadPreOps, List.nil_append] at hPre hRel
      have hFMid : qMid.frame = q.frame := readOperands_frame hPre
      have hDefined := virtual_read_value_defined hInv0 hX hReadyX hRead
      have hReadyMid := readOperands_mat_preserves_virtReady hInv0 hMatTail hPre hReadyX
      obtain ⟨hXCls, hXTy, _, hXInit, _⟩ : mem.classAt qMid.frame x = some .virtual ∧
          mem.rootType qMid.frame x = some ty ∧ x ∈ qMid.live ∧ x ∈ qMid.initialized ∧ True := by
        rcases hX with rfl | rfl
        · obtain ⟨a, b, c, d, _⟩ := hReadyMid; exact ⟨a, b, c, d, trivial⟩
        · obtain ⟨a, b, c, d, _⟩ := hReadyMid; exact ⟨a, b, c, d, trivial⟩
      have hValEq := (readOperands_mat_virtual_eq hInv0 hMatTail hPre x (hFMid ▸ hXCls)).2
      obtain ⟨val0, hVal0⟩ := Option.isSome_iff_exists.mp hDefined
      rw [hVal0] at hValEq
      obtain ⟨sr', hRho', hMatch⟩ := hRel.virtAgree x ty hXCls hXTy hXInit (fun _ h => by rw [hRho] at h; cases h)
      have hSrEq : sr = sr' := eq_of_heq (Sigma.mk.inj (Option.some.inj (hRho.symm.trans hRho'))).2
      subst hSrEq
      cases sr with
      | literal lit =>
        obtain ⟨v, hL, hV⟩ := hMatch
        rw [hValEq] at hV
        cases Option.some.inj hV
        refine ⟨val0, q', ?_⟩
        simp [BIR.registerRead, Memory.readLiteral_eq, hL]
      | value w =>
        obtain ⟨hRTy, hRLive, hRInit, hRVal⟩ := hMatch
        rw [hValEq] at hRVal
        obtain ⟨s1', hr⟩ := readValue_register_progress hForm (hFMid ▸ hCompat) hRel hWF' hRTy hRLive hRInit hRVal
        exact ⟨val0, s1', hr⟩
    cases hHead with
    | literal lit =>
      have hLit := Memory.readLiteral_eq mem q lit
      rw [hRead] at hLit
      cases hL : language.literal ty lit.encoding with
      | none => rw [hL] at hLit; cases hLit
      | some d => exact ⟨d, q', by simp [BIR.registerRead, Memory.readLiteral_eq, hL]⟩
    | virtualCopy x sr hRho =>
      cases pHead with
      | cons _ _ => cases hPMHead
      | nil => exact hVirt x sArg hRho rfl rfl (Or.inl rfl) hReady
    | virtualMove x sr hRho =>
      cases pHead with
      | cons _ _ => cases hPMHead
      | nil => exact hVirt x sArg hRho rfl rfl (Or.inr rfl) hReady
    | materializedLoad mode pSrc vTmp =>
      cases pHead with
      | nil => cases hPMHead
      | cons e pHeadRest =>
        cases pHeadRest with
        | cons _ _ => cases hPMHead.2.2
        | nil =>
          obtain ⟨rfl, rfl, _⟩ := hPMHead
          obtain ⟨qMid, _, hPre, _, hRel⟩ := hR
          have hFMid : qMid.frame = q.frame := readOperands_frame hPre
          obtain ⟨s1', hr⟩ := readValue_pending_progress hForm (hFMid ▸ hCompat) hRel hWF'
            (List.mem_cons_self (a := e) (l := pTail))
          exact ⟨_, s1', hr⟩
  obtain ⟨v', s1', hr⟩ := hSome
  obtain ⟨q1', hRead1', -⟩ := readArgs_head_simulates hForm hCompat hWF hWF' hMatLoads hR hPMHead hHead hReady hr
  rw [hRead] at hRead1'
  obtain ⟨rfl, -⟩ := Prod.mk.inj (Option.some.inj hRead1')
  exact ⟨s1', hr⟩

/-- **Argument-read progress.** Under `R` after the synthetic load prefix, whenever
`Memory` reads the source operands, the `RegView` reads the renamed operands to the same
values (`readArgs_mixed_simulates` then relates the results). By induction on
`ArgsRename`, one `readArgs_head_progress` step per operand. -/
theorem readArgs_mixed_progress {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {siteOf : Nat → CFGSite} {opIdx : Nat}
    {tys : List language.operands.Ty}
    {rho0 rhoEnd : Rho language.operands.Ty lang.literal}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' afterReads : MemoryRegisters language profile}
    {values : List language.operands.Val}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hMatLoads : ∀ op ∈ extractLoadPreOps loads, IsMatRead mem q.frame op)
    (hR : R mem ssa.regView base rho0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hRen : ArgsRename siteOf opIdx rho0 mArgs loads sArgs rhoEnd)
    (hReady : MixedArgsReady mem q mArgs)
    (hRead : mem.readArgs mArgs q = some (values, afterReads)) :
    ∃ afterReads', ssa.regView.metaView.readArgs (decodeArgs base sArgs) q' = some (values, afterReads') := by
  induction hRen generalizing q q' pending values afterReads with
  | nil =>
    simp only [Memory.readArgs, Option.some.injEq, Prod.mk.injEq] at hRead
    obtain ⟨rfl, -⟩ := hRead
    exact ⟨q', by simp [decodeArgs, Memory.readArgs]⟩
  | @cons opIdx ty tys rho0 rho1 rho2 mArg mRest lHead lTail sArg sRest hHead hTail ih =>
    obtain ⟨pHead, pTail, rfl, hPMHead, hPMTail⟩ := PendingMatchesLoads.split_append hPendMatch
    rw [extractLoadPreOps_append] at hMatLoads hR
    simp only [Memory.readArgs, bind, Option.bind] at hRead
    cases h1 : mem.readValue q mArg with
    | none => simp [h1] at hRead
    | some p1 =>
      obtain ⟨v, q1⟩ := p1
      simp only [h1] at hRead
      cases h2 : mem.readArgs mRest q1 with
      | none => simp [h2] at hRead
      | some p2 =>
        obtain ⟨vs, qEnd⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at hRead
        obtain ⟨rfl, -⟩ := hRead
        obtain ⟨s1', hr⟩ :=
          readArgs_head_progress hForm hCompat hWF hWF' hMatLoads hR hPMHead hHead hReady.1 h1
        obtain ⟨q1', hRead1', hR1, hF1, -, -⟩ :=
          readArgs_head_simulates hForm hCompat hWF hWF' hMatLoads hR hPMHead hHead hReady.1 hr
        rw [h1] at hRead1'
        obtain ⟨-, rfl⟩ := Prod.mk.inj (Option.some.inj hRead1')
        obtain ⟨sEnd', ht⟩ :=
          ih (hF1 ▸ hCompat) (hWF.readValue (ReadRenames.whole hHead) h1) (hWF'.readValue (registerRead_whole base sArg) hr)
            (fun op hop => hF1 ▸ hMatLoads op (List.mem_append_right _ hop))
            hR1 hPMTail (hReady.2 v q1 h1) h2
        exact ⟨sEnd', by simp [decodeArgs, Memory.readArgs, hr, ht]⟩

/-- Progress of the `transfer` capture reads: they all succeed. -/
theorem transfer_reads_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa q.frame base) :
    ∀ (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
      (pendL : Pending language.operands.Ty language.operands.Val)
      {q' : MemoryRegisters language profile},
      StateRel mem ssa.regView base rho (pendL ++ EdgeSlot.allCaps slots) q q' →
      ssa.regView.metaView.StateWF q' →
      ∃ vs q'a, ssa.regView.metaView.readOperands (EdgeSlot.capReads (lang := lang) base slots) q' =
        some (vs, q'a)
  | [], _, q', _, _ => ⟨[], q', by simp [EdgeSlot.capReads, Memory.readOperands]⟩
  | .mat ty pl c v :: rest, pendL, q', hRel, hWF' => by
    have hIn : (⟨ty, c, v⟩ : Sigma fun t => SSAValue _ t × _) ∈
        pendL ++ EdgeSlot.allCaps (.mat ty pl c v :: rest) := by
      simp [EdgeSlot.allCaps]
    obtain ⟨s1, hr⟩ := readValue_pending_progress hForm hCompat hRel hWF' hIn
    obtain ⟨-, hRel1, -⟩ := readValue_pending_simulates hForm (pendL := pendL)
      (pendR := EdgeSlot.allCaps rest) hCompat (by simpa [EdgeSlot.allCaps] using hRel) hWF' hr
    obtain ⟨vt, sEnd, ht⟩ := transfer_reads_progress hForm hCompat rest pendL hRel1
      (hWF'.readValue (registerRead_whole base (SSARead.value c)) hr)
    exact ⟨v :: vt, sEnd, by simp [EdgeSlot.capReads, Memory.readOperands, bind, Option.bind, hr, ht]⟩
  | .virt ty x c v :: rest, pendL, q', hRel, hWF' => by
    have hRel' : StateRel mem ssa.regView base rho ((pendL ++ [⟨ty, c, v⟩]) ++ EdgeSlot.allCaps rest) q q' := by
      simpa [EdgeSlot.allCaps] using hRel
    simpa [EdgeSlot.capReads] using transfer_reads_progress hForm hCompat rest (pendL ++ [⟨ty, c, v⟩]) hRel' hWF'

/-- `StateRel` ignores the `Memory` program point (block and instruction). -/
theorem StateRel.at_point {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pending q q') (b : BlockId) (i : Nat) :
    StateRel mem rv base rho pending { q with block := b, instruction := i } q' :=
  { hRel with }

/-- **The `Memory` edge step from the split `transfer`.** At the `transfer` of the split
block, every source argument has been read into a capture register (`R` with
`pending = allCaps slots` and `preOps = edge.arguments`, unpacked here as `qMid`). When the
`RegView` `transfer` reads the materialized captures and writes the materialized parameters
(without exhaustion), `Memory` performs its whole `Transfer` along the source edge, and
`StateRel` holds afterwards with each virtual parameter renamed to its capture register. -/
theorem edge_transfer_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q qMid q' q'a n' : MemoryRegisters language profile}
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (edge : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal)))
    {blk : MemoryBlock lang} {vals : List language.operands.Val} {vs : List language.operands.Val}
    (hCompat : FrameCompat mem ssa q.frame base) (hEW : EdgeWhole edge)
    (hRead : mem.readOperands edge.arguments q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hRel : StateRel mem ssa.regView base rho (EdgeSlot.allCaps slots) qMid q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlock : mem.blockAt { q with block := edge.target } = some blk)
    (hParams : blk.params = slots.map EdgeSlot.memParam)
    (hArgTys : edge.arguments.map Sigma.fst = (EdgeSlot.allCaps slots).map Sigma.fst)
    (hOK : SlotsOK mem qMid slots)
    (hRead' : ssa.regView.metaView.readOperands (EdgeSlot.capReads (lang := lang) base slots) q' = some (vs, q'a))
    (hW' : ssa.regView.metaView.ParamOutcome
      ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs q'a n' false) :
    ∃ n, mem.Transfer edge q n false ∧
      StateRel mem ssa.regView base (EdgeSlot.rhoAfter rho slots) [] n n' ∧
      n.frame = q.frame ∧ n.block = edge.target ∧ n.instruction = 0 := by
  have hFM := readOperands_frame hRead
  have hCompatM : FrameCompat mem ssa qMid.frame base := hFM ▸ hCompat
  obtain ⟨hvs, hRelA⟩ := transfer_reads_simulates hForm hCompatM slots [] (by simpa using hRel) hWF' hRead'
  subst hvs
  let qT : MemoryRegisters language profile := { qMid with block := edge.target, instruction := 0 }
  have hRelA0 : StateRel mem ssa.regView base rho (EdgeSlot.captures slots) qMid q'a := by
    simpa using hRelA
  have hRelT : StateRel mem ssa.regView base rho (EdgeSlot.captures slots) qT q'a :=
    hRelA0.at_point _ _
  have hFT : qT.frame = q.frame := hFM
  have hCompatT : FrameCompat mem ssa qT.frame base := hCompatM
  have hOKT : SlotsOK mem qT slots :=
    SlotsOK.mono_sub (q := qMid) (n := qT) rfl (fun _ hr => hr) hOK
  obtain ⟨n, hWP, hRelN, hFN, hBN, hIN⟩ :=
    writeParams_edge_simulates hForm hHdr (q := qT) slots hCompatT hRelT
      (hWF.readOperands hEW hRead).1.congr hOKT hW'
  refine ⟨n, ⟨vals, qMid, blk, hRead, hBlock, ?_, ?_⟩, hRelN, hFN.trans hFT, hBN, hIN⟩
  · rw [hParams, hArgTys, EdgeSlot.memParam_types]
  · show mem.WriteParams blk.params vals _ n false
    rw [hParams, ← hVals, EdgeSlot.allCaps_values]
    exact hWP

/-- **Edge-transfer progress.** If `Memory` takes the edge, the `RegView` `transfer` reads
its capture registers and writes the materialized parameters, and `StateRel` relates the
results with the re-pointed `rho`. -/
theorem edge_transfer_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q qMid q' n : MemoryRegisters language profile}
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (edge : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal)))
    {blk : MemoryBlock lang} {vals : List language.operands.Val}
    (hCompat : FrameCompat mem ssa q.frame base) (hEW : EdgeWhole edge)
    (hRead : mem.readOperands edge.arguments q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hRel : StateRel mem ssa.regView base rho (EdgeSlot.allCaps slots) qMid q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlock : mem.blockAt { q with block := edge.target } = some blk)
    (hParams : blk.params = slots.map EdgeSlot.memParam)
    (hOK : SlotsOK mem qMid slots)
    (hT : mem.Transfer edge q n false) :
    ∃ vs q'a n', ssa.regView.metaView.readOperands (EdgeSlot.capReads (lang := lang) base slots) q' =
        some (vs, q'a) ∧
      ssa.regView.metaView.ParamOutcome
        ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs q'a n' false ∧
      StateRel mem ssa.regView base (EdgeSlot.rhoAfter rho slots) [] n n' ∧
      n.frame = q.frame ∧ n.block = edge.target ∧ n.instruction = 0 := by
  obtain ⟨vals2, qMid2, blk2, hRead2, hBlock2, _, hWP⟩ := hT
  rw [hRead] at hRead2
  obtain ⟨h1, h2⟩ := Prod.mk.inj (Option.some.inj hRead2)
  rw [hBlock] at hBlock2
  have h3 := Option.some.inj hBlock2
  subst vals2 qMid2 blk2
  have hFM := readOperands_frame hRead
  have hCompatM : FrameCompat mem ssa qMid.frame base := hFM ▸ hCompat
  obtain ⟨vs, q'a, hRead'⟩ := transfer_reads_progress hForm hCompatM slots [] (by simpa using hRel) hWF'
  obtain ⟨hvs, hRelA⟩ := transfer_reads_simulates hForm hCompatM slots [] (by simpa using hRel) hWF' hRead'
  subst hvs
  let qT : MemoryRegisters language profile := { qMid with block := edge.target, instruction := 0 }
  have hRelT : StateRel mem ssa.regView base rho (EdgeSlot.captures slots) qT q'a :=
    (by simpa using hRelA : StateRel mem ssa.regView base rho (EdgeSlot.captures slots) qMid q'a).at_point _ _
  have hFT : qT.frame = q.frame := hFM
  have hOKT : SlotsOK mem qT slots :=
    SlotsOK.mono_sub (q := qMid) (n := qT) rfl (fun _ hr => hr) hOK
  have hWP' : mem.WriteParams (slots.map EdgeSlot.memParam) (slots.map EdgeSlot.value) qT n false := by
    have h : mem.WriteParams blk.params vals qT n false := hWP
    rw [hParams, ← hVals, EdgeSlot.allCaps_values] at h
    exact h
  obtain ⟨n', hW', hRelN, hFN, hBN, hIN⟩ :=
    writeParams_edge_progress hForm hHdr (q := qT) slots (hFT ▸ hCompat) hRelT
      (hWF.readOperands hEW hRead).1.congr hOKT hWP'
  exact ⟨_, q'a, n', hRead', hW', hRelN, hFN.trans hFT, hBN, hIN⟩

/-! ## Joint exhaustion of the edge -/

theorem freshLayouts_edge {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {q : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa q.frame base) :
    ∀ (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
      (liveA liveB : List PlaceId),
      SlotsOK mem q slots →
      (∀ r, mem.classAt q.frame r = some .materialized → (r ∈ liveA ↔ r ∈ liveB)) →
      mem.freshLayoutsFrom q.frame liveA ((slots.map EdgeSlot.memParam).map fun p => p.2.logical.root) =
        ssa.regView.metaView.freshLayoutsFrom q.frame liveB
          (((EdgeSlot.matDests slots).map fun d =>
            (⟨d.1, ⟨d.2, .materialized⟩⟩ : Sigma (MemoryPlace language.operands.Ty))).map
              fun p => p.2.logical.root)
  | [], _, _, _, _ => rfl
  | .mat ty p _ _ :: rest, liveA, liveB, ⟨hMat, hOK⟩, hAgree => by
    simp only [List.map_cons, EdgeSlot.memParam, EdgeSlot.matDests, Memory.freshLayoutsFrom]
    by_cases hIn : p.root ∈ liveA
    · have hIn' := (hAgree p.root hMat).mp hIn
      simp only [hIn, hIn', ↓reduceIte]
      exact freshLayouts_edge hCompat rest liveA liveB hOK hAgree
    · have hIn' : p.root ∉ liveB := fun h => hIn ((hAgree p.root hMat).mpr h)
      have hAgree' : ∀ r, mem.classAt q.frame r = some .materialized →
          (r ∈ p.root :: liveA ↔ r ∈ p.root :: liveB) := by
        intro r hr; simp only [List.mem_cons, hAgree r hr]
      simp only [hIn, hIn', ↓reduceIte, hMat, hCompat.matClass p.root hMat,
        hCompat.matLayout p.root hMat, freshLayouts_edge hCompat rest _ _ hOK hAgree']
  | .virt ty x _ _ :: rest, liveA, liveB, ⟨hXCls, _, _, _, hOK⟩, hAgree => by
    simp only [List.map_cons, EdgeSlot.memParam, EdgeSlot.matDests, Memory.freshLayoutsFrom]
    have hNe : ∀ r, mem.classAt q.frame r = some .materialized → r ≠ x := by
      intro r hr hEq; rw [hEq, hXCls] at hr; cases hr
    by_cases hIn : x ∈ liveA
    · simp only [hIn, ↓reduceIte]
      exact freshLayouts_edge hCompat rest liveA liveB hOK hAgree
    · have hAgree' : ∀ r, mem.classAt q.frame r = some .materialized →
          (r ∈ x :: liveA ↔ r ∈ liveB) := by
        intro r hr; simp only [List.mem_cons, hNe r hr, false_or, hAgree r hr]
      simp only [hIn, ↓reduceIte, hXCls]
      exact freshLayouts_edge hCompat rest _ _ hOK hAgree'

/-- **Request agreement, edge.** At the synthetic transfer, the register view's request (its
materialized destinations, after the capture reads) is the source transfer's request (the target
block's parameters): the same fresh layouts (`freshLayouts_edge`) on the same heap. -/
theorem edge_request_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {qT q'a : MemoryRegisters language profile}
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (hCompat : FrameCompat mem ssa qT.frame base) (hRel : StateRel mem ssa.regView base rho pending qT q'a)
    (hOK : SlotsOK mem qT slots) :
    mem.writeRequest qT (slots.map EdgeSlot.memParam) =
      ssa.regView.metaView.writeRequest q'a ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) := by
  unfold Memory.writeRequest Memory.freshLayouts
  rw [hRel.bytesEq, hRel.frameEq,
    freshLayouts_edge hCompat slots qT.live q'a.live hOK (fun r hr => (hRel.matLiveAgree r hr).symm)]

/-- **Joint exhaustion of the edge.** If the `RegView` `transfer` exhausts (its parameter
space has no joint placement although the transfer is valid), the `Memory` `Transfer`
exhausts at the same checkpoint. The reservations coincide because virtual parameters
have no layout (`freshLayouts_edge`); validity transfers through the generic interleaved
write simulation at the transfer ceiling. -/
theorem edge_transfer_exhaustion_simulates {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q qMid q' q'a n' : MemoryRegisters language profile}
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (edge : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal)))
    {blk : MemoryBlock lang} {vals : List language.operands.Val} {vs : List language.operands.Val}
    (hCompat : FrameCompat mem ssa q.frame base) (hEW : EdgeWhole edge)
    (hRead : mem.readOperands edge.arguments q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hRel : StateRel mem ssa.regView base rho (EdgeSlot.allCaps slots) qMid q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlock : mem.blockAt { q with block := edge.target } = some blk)
    (hParams : blk.params = slots.map EdgeSlot.memParam)
    (hArgTys : edge.arguments.map Sigma.fst = (EdgeSlot.allCaps slots).map Sigma.fst)
    (hOK : SlotsOK mem qMid slots)
    (hRead' : ssa.regView.metaView.readOperands (EdgeSlot.capReads (lang := lang) base slots) q' = some (vs, q'a))
    (hW' : ssa.regView.metaView.ParamOutcome
      ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs q'a n' true)
    (rh : ResidentHandles mem q) :
    mem.Transfer edge q { qMid with block := edge.target, instruction := 0 } true := by
  have hFM := readOperands_frame hRead
  have hCompatM : FrameCompat mem ssa qMid.frame base := hFM ▸ hCompat
  obtain ⟨hvs, hRelA⟩ := transfer_reads_simulates hForm hCompatM slots [] (by simpa using hRel) hWF' hRead'
  subst hvs
  let qT : MemoryRegisters language profile := { qMid with block := edge.target, instruction := 0 }
  have hRelA0 : StateRel mem ssa.regView base rho (EdgeSlot.captures slots) qMid q'a := by
    simpa using hRelA
  have hRelT : StateRel mem ssa.regView base rho (EdgeSlot.captures slots) qT q'a :=
    hRelA0.at_point _ _
  have hFT : qT.frame = q.frame := hFM
  have hWFT : mem.StateWF qT := (hWF.readOperands hEW hRead).1.congr
  have hCompatT : FrameCompat mem ssa qT.frame base := hCompatM
  have hOKT : SlotsOK mem qT slots :=
    SlotsOK.mono_sub (q := qMid) (n := qT) rfl (fun _ hr => hr) hOK
  obtain ⟨hWEx, ⟨-, next', hWV'⟩, hNoFit'⟩ := hW'
  -- Reservations coincide.
  have hFresh : mem.freshLayouts qT ((slots.map EdgeSlot.memParam).map fun p => p.2.logical.root) =
      ssa.regView.metaView.freshLayouts q'a
        (((EdgeSlot.matDests slots).map fun d =>
          (⟨d.1, ⟨d.2, .materialized⟩⟩ : Sigma (MemoryPlace language.operands.Ty))).map
            fun p => p.2.logical.root) := by
    exact congrArg Memory.Request.layouts (edge_request_agree slots hCompatT hRelT hOKT)
  have hFits : ∀ c, mem.ParamSpaceFits (slots.map EdgeSlot.memParam) qT c ↔
      ssa.regView.metaView.ParamSpaceFits ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) q'a c := by
    intro c
    unfold Memory.ParamSpaceFits
    rw [hFresh, hRelT.bytesEq]
  have hCeil : mem.transferCeiling qT ((slots.map EdgeSlot.memParam).map fun p => p.2.logical.root) =
      ssa.regView.metaView.transferCeiling q'a
        (((EdgeSlot.matDests slots).map fun d =>
          (⟨d.1, ⟨d.2, .materialized⟩⟩ : Sigma (MemoryPlace language.operands.Ty))).map
            fun p => p.2.logical.root) := by
    unfold Memory.transferCeiling
    rw [hFresh]
  -- the source's checkpoint comes from its own reachable invariant
  have rhT : ResidentHandles mem qT := residentHandles_of_same_layout (residentHandles_of_readOperands rh hRead)
  -- Validity at the common transfer ceiling.
  obtain ⟨n, hWP, -⟩ := writeParams_edge_simulates hForm hHdr (q := qT) slots hCompatT hRelT hWFT hOKT hWV'
  have hValid : mem.ParamsValid (slots.map EdgeSlot.memParam) (slots.map EdgeSlot.value) qT := by
    unfold Memory.ParamsValid
    rw [hCeil]
    exact ⟨rhT.transferCheckpoint (Nat.le_trans (transferCeiling_ge mem qT _) (Nat.le_of_eq hCeil)), n, hWP⟩
  have hNoFit : ¬ mem.ParamSpaceFits (slots.map EdgeSlot.memParam) qT :=
    fun h => hNoFit' ((hFits _).mp h)
  refine ⟨vals, qMid, blk, hRead, hBlock, ?_, ?_⟩
  · rw [hParams, hArgTys, EdgeSlot.memParam_types]
  · show mem.ParamOutcome blk.params vals qT qT true
    rw [hParams, ← hVals, EdgeSlot.allCaps_values]
    exact hValid.exhausted_of_no_space hNoFit

/-- **Exhaustion progress.** If `Memory`'s `Transfer` exhausts, the `RegView` `transfer`
reads its captures and exhausts too (it rolls back to the post-read state): the reverse of
`edge_transfer_exhaustion_simulates`. -/
theorem edge_transfer_exhaustion_progress {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q qMid q' nX : MemoryRegisters language profile}
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (edge : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal)))
    {blk : MemoryBlock lang} {vals : List language.operands.Val}
    (hCompat : FrameCompat mem ssa q.frame base) (hEW : EdgeWhole edge)
    (hRead : mem.readOperands edge.arguments q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hRel : StateRel mem ssa.regView base rho (EdgeSlot.allCaps slots) qMid q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlock : mem.blockAt { q with block := edge.target } = some blk)
    (hParams : blk.params = slots.map EdgeSlot.memParam)
    (hOK : SlotsOK mem qMid slots)
    (hT : mem.Transfer edge q nX true) (rh' : ResidentHandles ssa.regView.metaView q') :
    ∃ vs q'a, ssa.regView.metaView.readOperands (EdgeSlot.capReads (lang := lang) base slots) q' =
        some (vs, q'a) ∧
      ssa.regView.metaView.ParamOutcome
        ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs q'a q'a true := by
  obtain ⟨vals2, qMid2, blk2, hRead2, hBlock2, _, hPO⟩ := hT
  rw [hRead] at hRead2
  obtain ⟨h1, h2⟩ := Prod.mk.inj (Option.some.inj hRead2)
  rw [hBlock] at hBlock2
  have h3 := Option.some.inj hBlock2
  subst vals2 qMid2 blk2
  have hFM := readOperands_frame hRead
  have hCompatM : FrameCompat mem ssa qMid.frame base := hFM ▸ hCompat
  obtain ⟨vs, q'a, hRead'⟩ := transfer_reads_progress hForm hCompatM slots [] (by simpa using hRel) hWF'
  obtain ⟨hvs, hRelA⟩ := transfer_reads_simulates hForm hCompatM slots [] (by simpa using hRel) hWF' hRead'
  subst hvs
  let qT : MemoryRegisters language profile := { qMid with block := edge.target, instruction := 0 }
  have hRelT : StateRel mem ssa.regView base rho (EdgeSlot.captures slots) qT q'a :=
    (by simpa using hRelA : StateRel mem ssa.regView base rho (EdgeSlot.captures slots) qMid q'a).at_point _ _
  have hFT : qT.frame = q.frame := hFM
  have hWFT : mem.StateWF qT := (hWF.readOperands hEW hRead).1.congr
  have hCompatT : FrameCompat mem ssa qT.frame base := hCompatM
  have hOKT : SlotsOK mem qT slots :=
    SlotsOK.mono_sub (q := qMid) (n := qT) rfl (fun _ hr => hr) hOK
  have hPO' : mem.ParamOutcome (slots.map EdgeSlot.memParam) (slots.map EdgeSlot.value) qT nX true := by
    have h : mem.ParamOutcome blk.params vals qT nX true := hPO
    rw [hParams, ← hVals, EdgeSlot.allCaps_values] at h
    exact h
  obtain ⟨-, ⟨-, next, hWV⟩, hNoFit⟩ := hPO'
  have hFresh : mem.freshLayouts qT ((slots.map EdgeSlot.memParam).map fun p => p.2.logical.root) =
      ssa.regView.metaView.freshLayouts q'a
        (((EdgeSlot.matDests slots).map fun d =>
          (⟨d.1, ⟨d.2, .materialized⟩⟩ : Sigma (MemoryPlace language.operands.Ty))).map
            fun p => p.2.logical.root) := by
    exact congrArg Memory.Request.layouts (edge_request_agree slots hCompatT hRelT hOKT)
  have hCeil : mem.transferCeiling qT ((slots.map EdgeSlot.memParam).map fun p => p.2.logical.root) =
      ssa.regView.metaView.transferCeiling q'a
        (((EdgeSlot.matDests slots).map fun d =>
          (⟨d.1, ⟨d.2, .materialized⟩⟩ : Sigma (MemoryPlace language.operands.Ty))).map
            fun p => p.2.logical.root) := by
    unfold Memory.transferCeiling
    rw [hFresh]
  have hWVC : mem.WriteParams (slots.map EdgeSlot.memParam) (slots.map EdgeSlot.value) qT next false
      (ssa.regView.metaView.transferCeiling q'a
        (((EdgeSlot.matDests slots).map fun d =>
          (⟨d.1, ⟨d.2, .materialized⟩⟩ : Sigma (MemoryPlace language.operands.Ty))).map
            fun p => p.2.logical.root)) := hCeil ▸ hWV
  obtain ⟨next', hWP', -⟩ := writeParams_edge_progress hForm hHdr (q := qT) slots hCompatT hRelT hWFT hOKT hWVC
  have hValid' : ssa.regView.metaView.ParamsValid
      ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩)
      (EdgeSlot.matVals slots) q'a :=
    -- the register view's checkpoint comes from its own reachable invariant
    ⟨(residentHandles_of_readOperands rh' hRead').transferCheckpoint (transferCeiling_ge _ _ _), next', hWP'⟩
  have hNoFit' : ¬ ssa.regView.metaView.ParamSpaceFits
      ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) q'a := by
    intro h
    apply hNoFit
    unfold Memory.ParamSpaceFits at h ⊢
    rw [hFresh, ← hRelT.bytesEq]
    exact h
  exact ⟨_, q'a, hRead', hValid'.exhausted_of_no_space hNoFit'⟩

/-! ## Target progress: the synthetic load never gets stuck -/

/-- `Memory` and `RegView` reads of a materialized place on related states agree (the
reverse direction of `readValue_materialized_simulates`): if `Memory` can read, `RegView`
can read the same value. -/
theorem readValue_materialized_progress {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' afterRead : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q')
    {ty : language.operands.Ty} (mode : ReadMode) (p : Place language.operands.Ty ty)
    (hMat : mem.classAt q.frame p.root = some .materialized)
    {val : language.operands.Val}
    (hRead : mem.readValue q (mode.toMemoryRead ⟨p, .materialized⟩) = some (val, afterRead)) :
    ∃ afterRead', ssa.regView.metaView.readValue q' (mode.toMemoryRead ⟨p, .materialized⟩) = some (val, afterRead') := by
  cases mode with
  | copy =>
    simp only [ReadMode.toMemoryRead, Memory.readValue] at hRead ⊢
    rw [ownerView_mat_agree hCompat hRel p.root ty .owned hMat,
      loadValue_mat_agree hCompat hRel p hMat]
    split at hRead
    · cases hRead
    · rename_i hNotFail
      simp only [hNotFail, Bool.false_eq_true, ↓reduceIte]
      simp only [bind, Option.bind, pure] at hRead ⊢
      cases hLoad : mem.loadValue q ⟨p, .materialized⟩ with
      | none => simp [hLoad] at hRead
      | some v =>
        simp only [hLoad, Option.some.injEq, Prod.mk.injEq] at hRead ⊢
        exact ⟨q', hRead.1, rfl⟩
  | move =>
    simp only [ReadMode.toMemoryRead, Memory.readValue] at hRead ⊢
    rw [ownerView_mat_agree hCompat hRel p.root ty .owned hMat,
      loadValue_mat_agree hCompat hRel p hMat]
    simp only [bind, Option.bind] at hRead ⊢
    cases hOwn : Own.move (mem.ownerView q p.root ty .owned).1 (mem.ownerView q p.root ty .owned).2 with
    | none => simp [hOwn] at hRead
    | some owners =>
      simp only [hOwn] at hRead ⊢
      cases hLoad : mem.loadValue q ⟨p, .materialized⟩ with
      | none => simp [hLoad] at hRead
      | some v =>
        simp only [hLoad] at hRead ⊢
        have hv : v = val := by
          split at hRead <;> simp only [pure, Option.some.injEq, Prod.mk.injEq] at hRead <;>
            exact hRead.1
        subst hv
        split <;> exact ⟨_, rfl⟩

/-- **Progress for the synthetic load.** Under `R`, if `Memory` can perform the source read
that the load mirrors (from the pre-read state `qMid`), then `RegView` can execute the
synthetic `load` into its register, including on loop re-entry when the register is still
initialized (registers are never ended in the SSA view; re-writing requires Copy, exactly
as `Memory` does for an initialized destination): the target is never stuck at a load. -/
theorem synthetic_load_progress {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {qMid q' afterRead : MemoryRegisters language profile}
    {site : CFGSite} {mode : ReadMode} {ty : language.operands.Ty}
    {dst : SSAValue language.operands.Ty ty} {src : Place language.operands.Ty ty}
    (hCompat : FrameCompat mem ssa qMid.frame base)
    (hRel : StateRel mem ssa.regView base rho pending qMid q')
    (hWF' : ssa.regView.metaView.StateWF q')
    (hMat : mem.classAt qMid.frame src.root = some .materialized)
    (hRegVirt : ssa.regView.metaView.classAt q'.frame ⟨base + dst.id⟩ = some .virtual)
    (hRegTy : ssa.regView.metaView.rootType q'.frame ⟨base + dst.id⟩ = some ty)
    (hReInit : (⟨base + dst.id⟩ : PlaceId) ∈ q'.initialized → language.operands.isCopy ty = true)
    {val : language.operands.Val}
    (hRead : mem.readValue qMid (mode.toMemoryRead ⟨src, .materialized⟩) = some (val, afterRead)) :
    ∃ q'', ssa.regView.opStep q' q''
      (.synthetic site (.load mode (BIR.register base dst) ⟨src, .materialized⟩)) false := by
  obtain ⟨afterRead', hRead'⟩ := readValue_materialized_progress hCompat hRel mode src hMat hRead
  have hWFA' : ssa.regView.metaView.StateWF afterRead' := hWF'.readValue (toMemoryRead_whole mode src) hRead'
  have hOps : ssa.regView.metaView.readOperands [⟨ty, mode.toMemoryRead ⟨src, .materialized⟩⟩] q' =
      some ([val], afterRead') := by
    simp [Memory.readOperands, hRead', bind, Option.bind, pure]
  have hFA : afterRead'.frame = q'.frame := readOperands_frame hOps
  have hInitA := (readOperands_initialized_subset hOps).1
  let r : PlaceId := ⟨base + dst.id⟩
  have hRVirtA : ssa.regView.metaView.classAt afterRead'.frame r = some .virtual := hFA ▸ hRegVirt
  have hRTyA : ssa.regView.metaView.rootType afterRead'.frame r = some ty := hFA ▸ hRegTy
  have hPermA : r ∈ afterRead'.initialized → language.operands.isCopy ty = true ∧
      ((AList.lookup ssa.regView.metaView.mutableLocals afterRead'.frame).getD []).contains r = true :=
    fun h => ⟨hReInit (hInitA r h), by
      rw [hFA, hRel.frameEq]
      exact (hCompat.regVirtual hForm dst.id ty (by rw [← hRel.frameEq]; exact hRegTy)).2.2⟩
  -- begin the register if needed
  have hBegin : ∃ started, (if afterRead'.live.contains r then started = afterRead'
        else ssa.regView.metaView.Begins afterRead' r started) ∧
      started.frame = afterRead'.frame ∧ started.initialized = afterRead'.initialized ∧
      started.addressIds = afterRead'.addressIds ∧ started.movedFields = afterRead'.movedFields ∧
      started.ownership = afterRead'.ownership ∧ r ∈ started.live := by
    by_cases hc : afterRead'.live.contains r = true
    · exact ⟨afterRead', by simp only [hc, ↓reduceIte], rfl, rfl, rfl, rfl, rfl,
        List.contains_iff_mem.mp hc⟩
    · refine ⟨{ afterRead' with live := r :: afterRead'.live }, ?_, rfl, rfl, rfl, rfl, rfl,
        List.mem_cons_self⟩
      simp only [hc, Bool.false_eq_true, ↓reduceIte]
      exact ⟨fun h => hc (List.contains_iff_mem.mpr h), Or.inl ⟨hRVirtA, rfl⟩⟩
  obtain ⟨started, hBeg, hFS, hIS, hAS, hMS, hOS, hLS⟩ := hBegin
  have hW := mem_write_virtual_only (mem := ssa.regView.metaView) (q := started) (x := r) (val := val)
    (hFS ▸ hRVirtA) (hFS ▸ hRTyA) hLS
    (by rw [hAS]; exact hWFA'.current.noVirtAddr r hRVirtA)
    (fun path h => hWFA'.current.noVirtMoved r path hRVirtA (hMS ▸ h))
    (by rw [hOS]; exact hWFA'.ownBounded)
    (fun h => hFS ▸ hPermA (hIS ▸ h))
  exact ⟨_, val, afterRead', _, hRead', .cons hBeg hW (.nil _), rfl⟩

/-- **Load re-entry is safe (derives `hReInit`).** A synthetic load register that is fresh
from `rho` (`LoadsWellFormed`, from the per-instruction `LoadsFresh`) and from
the pending loads is never an initialized linear register: `linearOwned` would make it a
pending load or the value of a `rho` alias. -/
theorem load_register_reinit_copy {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pending q q')
    {ty : language.operands.Ty} {dst : SSAValue language.operands.Ty ty}
    (hFreshRho : ∀ x sr, rho x = some sr →
      match sr.2 with | .value v => v.id ≠ dst.id | .literal _ => True)
    (hFreshPend : ∀ e ∈ pending, e.2.1.id ≠ dst.id)
    (hRegTy : rv.metaView.rootType q'.frame ⟨base + dst.id⟩ = some ty) :
    (⟨base + dst.id⟩ : PlaceId) ∈ q'.initialized → language.operands.isCopy ty = true := by
  intro hInit
  cases hC : language.operands.isCopy ty with
  | true => rfl
  | false =>
    rcases hRel.linearOwned dst.id ty hRegTy hC hInit with ⟨val, hp⟩ | ⟨z, _, _, _, hZRho⟩
    · exact absurd rfl (hFreshPend _ hp)
    · exact absurd rfl (hFreshRho z _ hZRho)

/-- `synthetic_load_progress` with `hReInit` discharged by the renaming side conditions. -/
theorem synthetic_load_progress_fresh {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {qMid q' afterRead : MemoryRegisters language profile}
    {site : CFGSite} {mode : ReadMode} {ty : language.operands.Ty}
    {dst : SSAValue language.operands.Ty ty} {src : Place language.operands.Ty ty}
    (hCompat : FrameCompat mem ssa qMid.frame base)
    (hRel : StateRel mem ssa.regView base rho pending qMid q')
    (hWF' : ssa.regView.metaView.StateWF q')
    (hMat : mem.classAt qMid.frame src.root = some .materialized)
    (hRegVirt : ssa.regView.metaView.classAt q'.frame ⟨base + dst.id⟩ = some .virtual)
    (hRegTy : ssa.regView.metaView.rootType q'.frame ⟨base + dst.id⟩ = some ty)
    (hFreshRho : ∀ x sr, rho x = some sr →
      match sr.2 with | .value v => v.id ≠ dst.id | .literal _ => True)
    (hFreshPend : ∀ e ∈ pending, e.2.1.id ≠ dst.id)
    {val : language.operands.Val}
    (hRead : mem.readValue qMid (mode.toMemoryRead ⟨src, .materialized⟩) = some (val, afterRead)) :
    ∃ q'', ssa.regView.opStep q' q''
      (.synthetic site (.load mode (BIR.register base dst) ⟨src, .materialized⟩)) false :=
  synthetic_load_progress hForm hCompat hRel hWF' hMat hRegVirt hRegTy
    (load_register_reinit_copy hRel hFreshRho hFreshPend hRegTy) hRead

/-! ## Load-prefix progress: `Memory`'s interleaved reads license the hoisted loads

`Memory.readArgs` reads operands left to right, interleaving virtual and materialized
reads; the lowering hoists every materialized read into the synthetic load prefix. A
virtual or literal read never changes what a materialized read sees, so the hoisted reads
succeed whenever the interleaved ones do (`readValue_commute_virt_mat`, the reverse of
`readValue_commute_mat_virt`). -/

/-- The state after a virtual root `x` is moved out: it is no longer initialized and its
`virtualValues` entry is gone. -/
def eraseVirtual (s : MemoryRegisters language profile) (x : PlaceId) :
    MemoryRegisters language profile :=
  { s with initialized := s.initialized.erase x, virtualValues := AList.erase s.virtualValues x }

/-- Moving a virtual root out (`eraseVirtual`, also the ghost move of a jump) keeps `StateWF`:
only the initialized list shrinks. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.eraseVirtual {memory : Memory lang profile}
    {s : MemoryRegisters language profile} (h : memory.StateWF s) (x : PlaceId) :
    memory.StateWF (eraseVirtual s x) :=
  h.of_frame (h.current.transport rfl h.current.toFrameCore.congr (h.current.initNodup.erase x)
    (fun p hp => h.current.initLive p (List.mem_of_mem_erase hp)) (fun e he => .inl he)
    (fun _ _ hx => hx) (fun e he => .inl he) (fun r v hm => .inl ⟨v, hm⟩) (Nat.le_refl _))
    h.ownBounded

theorem MemMicroInv.eraseVirtual {mem : Memory lang profile} {s : MemoryRegisters language profile}
    (hInv : MemMicroInv mem s) (x : PlaceId) : MemMicroInv mem (eraseVirtual s x) :=
  ⟨hInv.initNodup.erase x, hInv.ownBounded, hInv.noVirtAddr, hInv.noVirtMoved, hInv.noVirtZero⟩

/-- A ready linear virtual root is moved out to its `virtualValues` entry, leaving exactly
`eraseVirtual`. -/
theorem virtual_move_read_eq {mem : Memory lang profile} {s : MemoryRegisters language profile}
    {ty : language.operands.Ty} {x : PlaceId} {val : language.operands.Val}
    (hInv : MemMicroInv mem s)
    (hReady : VirtualReadReady mem s (ty := ty) (.move ⟨⟨x, []⟩, .virtual⟩))
    (hVal : AList.lookup s.virtualValues x = some val) :
    mem.readValue s (ty := ty) (.move ⟨⟨x, []⟩, .virtual⟩) = some (val, eraseVirtual s x) := by
  obtain ⟨hCls, hTy, hLive, hInit, hLin⟩ := hReady
  have hNoAddr : AList.lookup s.addressIds x = none := hInv.noVirtAddr x hCls
  have hZero : AList.erase s.zeroValues x = s.zeroValues :=
    alist_erase_eq_self (fun v0 hm => hInv.noVirtZero x v0 hm hCls)
  obtain ⟨o, hOwn⟩ := unaddressed_own_move_some (memory := mem) hLin hNoAddr hInv.ownBounded
  have hLoad := virtual_loadValue_eq hCls hTy hLive hInit (hInv.noVirtMoved x · hCls)
  unfold Memory.readValue
  simp only [hOwn, hLoad, hVal, List.isEmpty_nil, Bool.not_true, Bool.false_eq_true,
    ↓reduceIte, bind, Option.bind, pure, Option.some.injEq, Prod.mk.injEq, true_and]
  cases s with
  | mk frame bytes callers effects ownership nextAddr exh =>
    cases frame with
    | mk fr blk pc vv mat lv init zv aIds mf =>
      simp only [eraseVirtual, MemoryFrame.mk.injEq, MemoryState.mk.injEq, true_and, and_true]
      refine ⟨by simpa using hZero, ?_⟩
      change (match AList.lookup aIds x with | none => ownership | some _ => _) = ownership
      rw [hNoAddr]

/-- A materialized read does not see whether a virtual root was moved out: reading after
`eraseVirtual` is reading before it, then erasing. -/
theorem readValue_mat_eraseVirtual {mem : Memory lang profile}
    {s : MemoryRegisters language profile} {x : PlaceId}
    {op : Sigma (MemoryRead language.operands.Ty lang.literal)}
    (hX : mem.classAt s.frame x = some .virtual) (hMat : IsMatRead mem s.frame op) :
    mem.readValue (eraseVirtual s x) op.2 =
      (mem.readValue s op.2).map fun p => (p.1, eraseVirtual p.2 x) := by
  obtain ⟨mTy, mR⟩ := op
  have hNe : ∀ (mp : MemoryPlace language.operands.Ty mTy),
      mem.classAt s.frame mp.logical.root = some .materialized → mp.logical.root ≠ x := by
    intro mp hMCls hEq; rw [hEq, hX] at hMCls; cases hMCls
  have hInitEq : ∀ r, r ≠ x →
      (eraseVirtual s x).initialized.contains r = s.initialized.contains r := by
    intro r hNeR
    cases h1 : (eraseVirtual s x).initialized.contains r <;>
    cases h2 : s.initialized.contains r
    · rfl
    · have hm : r ∈ (eraseVirtual s x).initialized :=
        (cf_mem_erase_of_ne hNeR).mpr (List.contains_iff_mem.mp h2)
      rw [List.contains_iff_mem.mpr hm] at h1; cases h1
    · have hm : r ∈ s.initialized :=
        (cf_mem_erase_of_ne hNeR).mp (List.contains_iff_mem.mp h1)
      rw [List.contains_iff_mem.mpr hm] at h2; cases h2
    · rfl
  have hLoadEq : ∀ (mp : MemoryPlace language.operands.Ty mTy), mp.storage = .materialized →
      mem.classAt s.frame mp.logical.root = some .materialized →
      mem.loadValue (eraseVirtual s x) mp = mem.loadValue s mp := by
    intro mp hMStor hMCls
    have hIE := hInitEq _ (hNe mp hMCls)
    cases mp with
    | mk pl st =>
      dsimp only at hMStor hIE ⊢
      subst hMStor
      unfold Memory.loadValue Memory.initializedAt Memory.loadBacking Memory.validPlace
        Memory.zeroRoot Memory.loadMaterialized Memory.rangeAt
      simp only [eraseVirtual] at hIE ⊢
      first | (simp only [hIE]; done) | (simp only [hIE]; rfl)
  cases mR with
  | literal _ => cases hMat
  | copy mp =>
    obtain ⟨hMStor, hMCls⟩ := hMat
    have hOwnEq : mem.ownerView (eraseVirtual s x) mp.logical.root mTy .owned =
        mem.ownerView s mp.logical.root mTy .owned := rfl
    simp only [Memory.readValue, bind, Option.bind, pure]
    rw [hOwnEq, hLoadEq mp hMStor hMCls]
    split
    · rfl
    · cases mem.loadValue s mp <;> rfl
  | move mp =>
    obtain ⟨hMStor, hMCls⟩ := hMat
    have hNeMP := hNe mp hMCls
    have hOwnEq : mem.ownerView (eraseVirtual s x) mp.logical.root mTy .owned =
        mem.ownerView s mp.logical.root mTy .owned := rfl
    simp only [Memory.readValue, bind, Option.bind, pure]
    rw [hOwnEq, hLoadEq mp hMStor hMCls]
    cases Own.move (mem.ownerView s mp.logical.root mTy .owned).1
        (mem.ownerView s mp.logical.root mTy .owned).2 with
    | none => rfl
    | some om =>
      cases mem.loadValue s mp with
      | none => rfl
      | some vm =>
        simp only
        by_cases hPEmpty : mp.logical.path.isEmpty
        · simp only [hPEmpty, Bool.not_true, Bool.false_eq_true, ↓reduceIte, Option.map_some,
            Option.some.injEq, Prod.mk.injEq, true_and]
          cases s with
          | mk frame bytes callers effects ownership nextAddr exh =>
            cases frame with
            | mk fr blk pc vv mat lv init zv aIds mf =>
              simp only [eraseVirtual, MemoryFrame.mk.injEq, MemoryState.mk.injEq, true_and,
                and_true]
              exact ⟨⟨(alist_erase_comm vv).symm, list_erase_comm init hNeMP.symm⟩, rfl⟩
        · simp only [hPEmpty, Bool.not_false, ↓reduceIte, Option.map_some]
          rfl

/-- **Reverse commutation of one virtual/literal read past a materialized read.** If
`Memory` reads a ready virtual (or literal) operand and then a materialized one, it can
read the materialized one first and then the virtual one, reaching the same state. -/
theorem readValue_commute_virt_mat {mem : Memory lang profile}
    {s0 s1 s2 : MemoryRegisters language profile}
    {mOp : Sigma (MemoryRead language.operands.Ty lang.literal)}
    {vTy : language.operands.Ty} {vRead : MemoryRead language.operands.Ty lang.literal vTy}
    {vMat vVirt : language.operands.Val}
    (hInv0 : MemMicroInv mem s0)
    (hMat : IsMatRead mem s0.frame mOp)
    (hVirt : IsVirtOrLitRead mem s0.frame vRead)
    (hReady : VirtualReadReady mem s0 vRead)
    (hReadV : mem.readValue s0 vRead = some (vVirt, s1))
    (hReadM : mem.readValue s1 mOp.2 = some (vMat, s2)) :
    ∃ s1',
      mem.readValue s0 mOp.2 = some (vMat, s1') ∧
      mem.readValue s1' vRead = some (vVirt, s2) ∧
      MemMicroInv mem s1' ∧ s1'.frame = s0.frame ∧ VirtualReadReady mem s1' vRead := by
  cases vRead with
  | literal lit =>
    have hL := Memory.readLiteral_eq mem s0 lit
    rw [hReadV] at hL
    cases hLit : language.literal vTy lit.encoding with
    | none => rw [hLit] at hL; cases hL
    | some d =>
      rw [hLit] at hL
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hL).symm
      obtain ⟨hInv2, hF2, _, _⟩ := hInv0.of_mat_read hMat hReadM
      exact ⟨s2, hReadM, by simp [Memory.readLiteral_eq, hLit], hInv2, hF2, trivial⟩
  | copy vp =>
    obtain ⟨hStor, hPath, hXCls⟩ := hVirt
    cases vp with
    | mk pl st =>
      cases pl with
      | mk x path =>
        dsimp only at hStor hPath hXCls hReady
        subst hStor hPath
        obtain ⟨hCopy, _, hLoad0, rfl⟩ := (Memory.copyRead_iff ..).mp hReadV
        obtain ⟨hCls, hTy, hLive, hInit, _⟩ := hReady
        obtain ⟨hInv2, hF2, hL2, hVirt2⟩ := hInv0.of_mat_read hMat hReadM
        have hReady2 : VirtualReadReady mem s2 (ty := vTy) (.copy ⟨⟨x, []⟩, .virtual⟩) :=
          ⟨hF2 ▸ hCls, hF2 ▸ hTy, hL2 ▸ hLive, (hVirt2 x hCls).1.mpr hInit, hCopy⟩
        have hLoad2 : mem.loadValue s2 (ty := vTy) ⟨⟨x, []⟩, .virtual⟩ = some vVirt := by
          rw [virtual_loadValue_eq (hF2 ▸ hCls) (hF2 ▸ hTy) (hL2 ▸ hLive)
              ((hVirt2 x hCls).1.mpr hInit) (hInv2.noVirtMoved x · (hF2 ▸ hCls)),
            (hVirt2 x hCls).2,
            ← virtual_loadValue_eq hCls hTy hLive hInit (hInv0.noVirtMoved x · hCls)]
          exact hLoad0
        refine ⟨s2, hReadM, (Memory.copyRead_iff ..).mpr ⟨hCopy, ?_, hLoad2, rfl⟩, hInv2, hF2,
          hReady2⟩
        exact unaddressed_ownerAccess_shared (hInv2.noVirtAddr x (hF2 ▸ hCls)) hInv2.ownBounded
  | move vp =>
    obtain ⟨hStor, hPath, hXCls⟩ := hVirt
    cases vp with
    | mk pl st =>
      cases pl with
      | mk x path =>
        dsimp only at hStor hPath hXCls hReady
        subst hStor hPath
        have hDef := virtual_read_value_defined hInv0 (Or.inr rfl) hReady hReadV
        obtain ⟨val0, hVal0⟩ := Option.isSome_iff_exists.mp hDef
        rw [virtual_move_read_eq hInv0 hReady hVal0] at hReadV
        obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hReadV)
        rw [readValue_mat_eraseVirtual hXCls hMat] at hReadM
        cases hM0 : mem.readValue s0 mOp.2 with
        | none => rw [hM0] at hReadM; cases hReadM
        | some p =>
          obtain ⟨vm, s1'⟩ := p
          rw [hM0] at hReadM
          obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hReadM)
          obtain ⟨hCls, hTy, hLive, hInit, hLin⟩ := hReady
          obtain ⟨hInv1, hF1, hL1, hVirt1⟩ := hInv0.of_mat_read hMat hM0
          have hReady1 : VirtualReadReady mem s1' (ty := vTy) (.move ⟨⟨x, []⟩, .virtual⟩) :=
            ⟨hF1 ▸ hCls, hF1 ▸ hTy, hL1 ▸ hLive, (hVirt1 x hCls).1.mpr hInit, hLin⟩
          exact ⟨s1', rfl, virtual_move_read_eq hInv1 hReady1 ((hVirt1 x hCls).2.trans hVal0),
            hInv1, hF1, hReady1⟩

/-- Reverse commutation of a virtual/literal read past a whole materialized prefix. -/
theorem readOperands_commute_virt_rev {mem : Memory lang profile}
    {vTy : language.operands.Ty} {vRead : MemoryRead language.operands.Ty lang.literal vTy}
    {vVirt : language.operands.Val} :
    ∀ (mats : List (Sigma (MemoryRead language.operands.Ty lang.literal)))
      {s0 s1 s2 : MemoryRegisters language profile} {vs : List language.operands.Val},
      MemMicroInv mem s0 →
      (∀ op ∈ mats, IsMatRead mem s0.frame op) →
      IsVirtOrLitRead mem s0.frame vRead →
      VirtualReadReady mem s0 vRead →
      mem.readValue s0 vRead = some (vVirt, s1) →
      mem.readOperands mats s1 = some (vs, s2) →
      ∃ s0', mem.readOperands mats s0 = some (vs, s0') ∧
        mem.readValue s0' vRead = some (vVirt, s2)
  | [], s0, s1, s2, vs, _, _, _, _, hReadV, hPre => by
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hPre
    obtain ⟨rfl, rfl⟩ := hPre
    exact ⟨s0, rfl, hReadV⟩
  | hd :: tl, s0, s1, s2, vs, hInv0, hMatAll, hVirt, hReady, hReadV, hPre => by
    simp only [Memory.readOperands, bind, Option.bind] at hPre
    cases h1 : mem.readValue s1 hd.2 with
    | none => simp [h1] at hPre
    | some p1 =>
      obtain ⟨v1, t1⟩ := p1
      simp only [h1] at hPre
      cases h2 : mem.readOperands tl t1 with
      | none => simp [h2] at hPre
      | some p2 =>
        obtain ⟨vt, sEnd⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at hPre
        obtain ⟨rfl, rfl⟩ := hPre
        obtain ⟨u1, hM0, hV1, hInv1, hF1, hReady1⟩ :=
          readValue_commute_virt_mat hInv0 (hMatAll hd List.mem_cons_self) hVirt hReady hReadV h1
        have hVirt1 : IsVirtOrLitRead mem u1.frame vRead := by
          cases vRead with
          | literal _ => trivial
          | copy _ => obtain ⟨a, b, c⟩ := hVirt; exact ⟨a, b, hF1 ▸ c⟩
          | move _ => obtain ⟨a, b, c⟩ := hVirt; exact ⟨a, b, hF1 ▸ c⟩
        obtain ⟨s0', hPreT, hVEnd⟩ := readOperands_commute_virt_rev tl hInv1
          (fun op hop => hF1 ▸ hMatAll op (List.mem_cons_of_mem _ hop)) hVirt1 hReady1 hV1 h2
        exact ⟨s0', by simp [Memory.readOperands, hM0, hPreT], hVEnd⟩

/-- `MemMicroInv` survives a ready virtual or literal read. -/
theorem MemMicroInv.of_virt_read {mem : Memory lang profile}
    {s0 s1 : MemoryRegisters language profile}
    {ty : language.operands.Ty} {r : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val}
    (hInv : MemMicroInv mem s0) (hVirt : IsVirtOrLitRead mem s0.frame r)
    (hReady : VirtualReadReady mem s0 r)
    (hRead : mem.readValue s0 r = some (v, s1)) :
    MemMicroInv mem s1 ∧ s1.frame = s0.frame := by
  cases r with
  | literal lit =>
    have hL := Memory.readLiteral_eq mem s0 lit
    rw [hRead] at hL
    cases hLit : language.literal ty lit.encoding with
    | none => rw [hLit] at hL; cases hL
    | some d =>
      rw [hLit] at hL
      obtain ⟨-, rfl⟩ := Prod.mk.inj (Option.some.inj hL).symm
      exact ⟨hInv, rfl⟩
  | copy _ =>
    obtain rfl := ((Memory.copyRead_iff ..).mp hRead).2.2.2
    exact ⟨hInv, rfl⟩
  | move vp =>
    obtain ⟨hStor, hPath, _⟩ := hVirt
    cases vp with
    | mk pl st =>
      cases pl with
      | mk x path =>
        dsimp only at hStor hPath hReady
        subst hStor hPath
        obtain ⟨val0, hVal0⟩ := Option.isSome_iff_exists.mp
          (virtual_read_value_defined hInv (Or.inr rfl) hReady hRead)
        rw [virtual_move_read_eq hInv hReady hVal0] at hRead
        obtain ⟨-, rfl⟩ := Prod.mk.inj (Option.some.inj hRead)
        exact ⟨hInv.eraseVirtual x, rfl⟩

/-- Split a `readOperands` over an append. -/
theorem readOperands_append_split {memory : Memory lang profile}
    {xs ys : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s0 s2 : MemoryRegisters language profile} {vs : List language.operands.Val}
    (h : memory.readOperands (xs ++ ys) s0 = some (vs, s2)) :
    ∃ vs1 s1 vs2, memory.readOperands xs s0 = some (vs1, s1) ∧
      memory.readOperands ys s1 = some (vs2, s2) := by
  induction xs generalizing s0 vs with
  | nil => exact ⟨[], s0, vs, rfl, h⟩
  | cons a rest ih =>
    simp only [List.cons_append, Memory.readOperands, bind, Option.bind] at h ⊢
    cases hr : memory.readValue s0 a.2 with
    | none => simp [hr] at h
    | some p =>
      obtain ⟨v, s'⟩ := p
      simp only [hr] at h ⊢
      cases ht : memory.readOperands (rest ++ ys) s' with
      | none => simp [ht] at h
      | some p2 =>
        obtain ⟨vt, sEnd⟩ := p2
        simp only [ht, pure, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨-, rfl⟩ := h
        obtain ⟨vs1, s1, vs2, h1, h2⟩ := ih ht
        exact ⟨v :: vs1, s1, vs2, by simp [h1], h2⟩

/-- **The hoisted materialized reads succeed.** If `Memory` reads the source operands left
to right, the materialized reads that the renaming hoists into the load prefix succeed
when read first, from the same state. -/
theorem readArgs_loads_readable {mem : Memory lang profile}
    {siteOf : Nat → CFGSite} {opIdx : Nat}
    {tys : List language.operands.Ty}
    {rho0 rhoEnd : Rho language.operands.Ty lang.literal}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {q afterReads : MemoryRegisters language profile}
    {values : List language.operands.Val}
    (hInv0 : MemMicroInv mem q)
    (hMatLoads : ∀ op ∈ extractLoadPreOps loads, IsMatRead mem q.frame op)
    (hRen : ArgsRename siteOf opIdx rho0 mArgs loads sArgs rhoEnd)
    (hReady : MixedArgsReady mem q mArgs)
    (hRead : mem.readArgs mArgs q = some (values, afterReads)) :
    ∃ vs qL, mem.readOperands (extractLoadPreOps loads) q = some (vs, qL) := by
  induction hRen generalizing q values afterReads with
  | nil => exact ⟨[], q, rfl⟩
  | @cons opIdx ty tys rho0 rho1 rho2 mArg mRest lHead lTail sArg sRest hHead hTail ih =>
    rw [extractLoadPreOps_append] at hMatLoads ⊢
    have hMatTail : ∀ op ∈ extractLoadPreOps lTail, IsMatRead mem q.frame op :=
      fun op hop => hMatLoads op (List.mem_append_right _ hop)
    simp only [Memory.readArgs, bind, Option.bind] at hRead
    cases h1 : mem.readValue q mArg with
    | none => simp [h1] at hRead
    | some p1 =>
      obtain ⟨v, q1⟩ := p1
      simp only [h1] at hRead
      cases h2 : mem.readArgs mRest q1 with
      | none => simp [h2] at hRead
      | some p2 =>
        obtain ⟨vs, qEnd⟩ := p2
        -- the virtual/literal heads: commute the hoisted tail reads before the head read
        have hVirtHead : IsVirtOrLitRead mem q.frame mArg → VirtualReadReady mem q mArg →
            lHead = [] →
            ∃ vs qL, mem.readOperands (extractLoadPreOps lHead ++ extractLoadPreOps lTail) q =
              some (vs, qL) := by
          intro hVirt hVReady hNil
          subst hNil
          obtain ⟨hInv1, hF1⟩ := hInv0.of_virt_read hVirt hVReady h1
          obtain ⟨vsT, qT, hT⟩ := ih hInv1 (fun op hop => hF1 ▸ hMatTail op hop)
            (hReady.2 v q1 h1) h2
          obtain ⟨s0', hPre0, -⟩ :=
            readOperands_commute_virt_rev _ hInv0 hMatTail hVirt hVReady h1 hT
          exact ⟨vsT, s0', by simpa [extractLoadPreOps] using hPre0⟩
        cases hHead with
        | literal lit => exact hVirtHead trivial trivial rfl
        | virtualCopy x _ _ =>
          have hR : VirtualReadReady mem q (ty := ty) (.copy ⟨⟨x, []⟩, .virtual⟩) := hReady.1
          exact hVirtHead ⟨rfl, rfl, hR.1⟩ hR rfl
        | virtualMove x _ _ =>
          have hR : VirtualReadReady mem q (ty := ty) (.move ⟨⟨x, []⟩, .virtual⟩) := hReady.1
          exact hVirtHead ⟨rfl, rfl, hR.1⟩ hR rfl
        | materializedLoad mode pSrc vTmp =>
          have hMatHead : IsMatRead mem q.frame ⟨ty, mode.toMemoryRead ⟨pSrc, .materialized⟩⟩ :=
            hMatLoads _ (List.mem_append_left _ (by simp [extractLoadPreOps]))
          obtain ⟨hInv1, hF1, _, _⟩ := hInv0.of_mat_read hMatHead h1
          obtain ⟨vsT, qT, hT⟩ := ih hInv1 (fun op hop => hF1 ▸ hMatTail op hop)
            (hReady.2 v q1 h1) h2
          exact ⟨v :: vsT, qT, by simp [extractLoadPreOps, Memory.readOperands, h1, hT]⟩

/-- **Load-prefix progress.** Under `R`, if `Memory` can read the pending pre-reads followed
by the hoisted reads of `loads`, the `RegView` executes the whole synthetic load prefix:
each load is a `synthetic_load_progress_fresh` step (its register fresh from `rho` and,
by `LoadsWellFormed`'s `seen` list, from the pending loads), followed by
`synthetic_load_stutter_simulates` to re-establish `R`. -/
theorem synthetic_loads_prefix_progress {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} :
    ∀ (loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)))
      {preOps : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
      {pending : Pending language.operands.Ty language.operands.Val}
      {q q' : MemoryRegisters language profile} {vs : List language.operands.Val}
      {qL : MemoryRegisters language profile},
      FrameCompat mem ssa q.frame base → ReadsWhole preOps →
      R mem ssa.regView base rho preOps pending q q' →
      mem.StateWF q → ssa.regView.metaView.StateWF q' →
      LoadsWellFormed mem ssa.regView q.frame base rho loads (pending.map fun e => e.2.1.id) →
      mem.readOperands (preOps ++ extractLoadPreOps loads) q = some (vs, qL) →
      ∃ q'', ExecSyntheticLoads ssa.regView base loads q' q''
  | [], _, _, q, q', _, _, _, _, _, _, _, _, _ => ⟨q', .nil⟩
  | .located _ _ :: _, _, _, _, _, _, _, _, _, _, _, _, hLWF, _ => by cases hLWF
  | .synthetic _ (.transfer _ _) :: _, _, _, _, _, _, _, _, _, _, _, _, hLWF, _ => by cases hLWF
  | .synthetic site (.load (ty := ty) mode dst src) :: rest, preOps, pending, q, q', vs, qL,
      hCompat, hPreW, hR, hWF, hWF', hLWF, hReads => by
    obtain ⟨hMat, hRegVirt, hRegTy, hFreshRho, hFreshSeen, hWFRest⟩ := hLWF
    obtain ⟨qMid, preVals, hPre, hVals, hRel⟩ := hR
    have hFMid : qMid.frame = q.frame := readOperands_frame hPre
    have hF' : q'.frame = q.frame := hRel.frameEq.trans hFMid
    obtain ⟨vs1, s1, vs2, hPre1, hRest⟩ := readOperands_append_split hReads
    rw [hPre] at hPre1
    obtain ⟨-, rfl⟩ := Prod.mk.inj (Option.some.inj hPre1)
    simp only [extractLoadPreOps, Memory.readOperands, bind, Option.bind] at hRest
    cases h1 : mem.readValue qMid (mode.toMemoryRead ⟨src, .materialized⟩) with
    | none => simp [h1] at hRest
    | some p1 =>
      obtain ⟨val, qMid1⟩ := p1
      have hFreshPend : ∀ e ∈ pending, e.2.1.id ≠ dst.id := fun e he hEq =>
        hFreshSeen (hEq ▸ List.mem_map.mpr ⟨e, he, rfl⟩)
      obtain ⟨q1', hStep⟩ := synthetic_load_progress_fresh hForm (site := site) (hFMid ▸ hCompat) hRel hWF'
        (hFMid ▸ hMat) (hF' ▸ hRegVirt) (hF' ▸ hRegTy) hFreshRho hFreshPend h1
      obtain ⟨val', hR1, -, -, -⟩ := synthetic_load_stutter_simulates hForm hCompat hPreW
        ⟨qMid, preVals, hPre, hVals, hRel⟩ hWF hWF' hMat (hF' ▸ hRegVirt) hFreshRho hFreshPend hStep
      have hWFRest' : LoadsWellFormed mem ssa.regView q.frame base rho rest
          ((pending ++ ([⟨ty, dst, val'⟩] : Pending language.operands.Ty language.operands.Val)).map fun e => e.2.1.id) :=
        LoadsWellFormed.mono (fun w hw => by
          rw [List.map_append, List.mem_append] at hw
          rcases hw with h | h
          · exact List.mem_cons_of_mem _ h
          · simp only [List.map_cons, List.map_nil, List.mem_singleton] at h
            subst h; exact List.mem_cons_self) hWFRest
      have hReads' : mem.readOperands
          ((preOps ++ [⟨ty, mode.toMemoryRead ⟨src, .materialized⟩⟩]) ++ extractLoadPreOps rest) q =
            some (vs, qL) := by
        simpa [extractLoadPreOps, List.append_assoc] using hReads
      obtain ⟨q'', hExec⟩ := synthetic_loads_prefix_progress hForm rest hCompat
        (fun r hr => (List.mem_append.mp hr).elim (hPreW r) fun h => by
          rcases List.mem_singleton.mp h with rfl; exact toMemoryRead_whole _ _) hR1 hWF
        (SpikeRegView.stateWF_load (materialized_whole src) hWF' hStep) hWFRest' hReads'
      exact ⟨q'', .load hStep hExec⟩

/-- **Definition re-entry is safe.** At a checkpoint, if a virtual root `x` is defined
non-interferingly as register `v` and `Memory` may write `x`, then whenever `v` is still
initialized in the `RegView` its type is `Copy`: a linear `v` would be owned by its unique
`rho` alias, which `DefNonInterfering` forces to be `x`, and `x` initialized and linear
is refused by `Memory`. -/
theorem def_register_reinit_copy {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho [] q q')
    {ty : language.operands.Ty} {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    (hXWritePerm : x ∈ q.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hNonInt : DefNonInterfering rho x v.id)
    (hRegTy : rv.metaView.rootType q'.frame ⟨base + v.id⟩ = some ty) :
    (⟨base + v.id⟩ : PlaceId) ∈ q'.initialized → language.operands.isCopy ty = true := by
  intro hInit
  cases hC : language.operands.isCopy ty with
  | true => rfl
  | false =>
    rcases hRel.linearOwned v.id ty hRegTy hC hInit with ⟨_, hp⟩ | ⟨z, _, _, hZInit, hZRho⟩
    · cases hp
    · by_cases hZX : z = x
      · subst hZX
        rw [(hXWritePerm hZInit).1] at hC; cases hC
      · exact absurd rfl (hNonInt.apply z _ hZX hZRho)

/-- **Virtual definition write progress.** The `RegView` write of the defining register
succeeds whenever `Memory` may write the virtual destination, and `StateRel` relates the
results (via `write_virtual_simulates`). -/
theorem write_virtual_progress {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    {ty : language.operands.Ty} {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {val : language.operands.Val}
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : x ∈ q.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hRegTy : ssa.regView.metaView.rootType q'.frame ⟨base + v.id⟩ = some ty)
    (hNonInt : DefNonInterfering rho x v.id) :
    ∃ stored stored',
      ssa.regView.metaView.ParamOutcome [⟨ty, BIR.register base v⟩] [val] q' stored' false ∧
      mem.Writes q (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val stored ∧
      StateRel mem ssa.regView base (updateRho rho x (some ⟨ty, .value v⟩)) [] stored stored' := by
  let r : PlaceId := ⟨base + v.id⟩
  have hRegVirt : ssa.regView.metaView.classAt q'.frame r = some .virtual :=
    hRel.frameEq ▸ (hCompat.regVirtual hForm v.id ty (hRel.frameEq ▸ hRegTy)).1
  have hPerm : r ∈ q'.initialized → language.operands.isCopy ty = true ∧
      ((AList.lookup ssa.regView.metaView.mutableLocals q'.frame).getD []).contains r = true :=
    fun h => ⟨def_register_reinit_copy hRel hXWritePerm hNonInt hRegTy h, by
      rw [hRel.frameEq]
      exact (hCompat.regVirtual hForm v.id ty (by rw [← hRel.frameEq]; exact hRegTy)).2.2⟩
  have hBegin : ∃ started, (if q'.live.contains r then started = q'
        else ssa.regView.metaView.Begins q' r started) ∧
      started.frame = q'.frame ∧ started.initialized = q'.initialized ∧
      started.addressIds = q'.addressIds ∧ started.movedFields = q'.movedFields ∧
      started.ownership = q'.ownership ∧ r ∈ started.live := by
    by_cases hc : q'.live.contains r = true
    · exact ⟨q', by simp only [hc, ↓reduceIte], rfl, rfl, rfl, rfl, rfl,
        List.contains_iff_mem.mp hc⟩
    · refine ⟨{ q' with live := r :: q'.live }, ?_, rfl, rfl, rfl, rfl, rfl, List.mem_cons_self⟩
      simp only [hc, Bool.false_eq_true, ↓reduceIte]
      exact ⟨fun h => hc (List.contains_iff_mem.mpr h), Or.inl ⟨hRegVirt, rfl⟩⟩
  obtain ⟨started, hBeg, hFS, hIS, hAS, hMS, hOS, hLS⟩ := hBegin
  have hW := mem_write_virtual_only (mem := ssa.regView.metaView) (q := started) (x := r) (val := val)
    (hFS ▸ hRegVirt) (hFS ▸ hRegTy) hLS
    (by rw [hAS]; exact hWF'.current.noVirtAddr r hRegVirt)
    (fun path h => hWF'.current.noVirtMoved r path hRegVirt (hMS ▸ h))
    (by rw [hOS, ]; exact hWF'.ownBounded)
    (fun h => hFS ▸ hPerm (hIS ▸ h))
  have hParam : ssa.regView.metaView.ParamOutcome [⟨ty, BIR.register base v⟩] [val] q' _ false :=
    .cons hBeg hW (.nil _)
  obtain ⟨stored, hWrites, hRelS, -, -⟩ :=
    write_virtual_simulates hCompat hRel hWF hWF' hXCls hXTy hXLive hXWritePerm hRegVirt hNonInt hParam
  exact ⟨stored, _, hParam, hWrites, hRelS⟩

/-! ## Composed `.op` progress -/

/-- **An `.op` up to its destination write, forward** (shared by every destination class; the
converse of `op_apply_simulates`). The source's argument reads, address preparation and operation
at `q` are matched by the register view's at `q'`: the same values, operands and operation on an
equal store. -/
theorem op_apply_progress {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' afterReads : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {pending : Pending language.operands.Ty language.operands.Val}
    {addrs : List (Sigma (Place language.operands.Ty))}
    {values : List language.operands.Val} {operands result effects changed}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hMatLoads : ∀ op ∈ extractLoadPreOps loads, IsMatRead mem q.frame op)
    (hR : R mem ssa.regView base rho0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hReadMem : mem.readArgs mArgs q = some (values, afterReads))
    (hResolveMem : (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩).mapM
      (mem.resolveAddress (Memory.prepareAddresses afterReads (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) = some operands)
    (hOp : language.operation mem.declarations opcode types ty values profile.memoryTarget
      operands (Memory.operationStore (Memory.prepareAddresses afterReads (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) result effects changed)
    (hAddrKeys : List.map Prod.fst changed.addressedValues =
      List.map Prod.fst (Memory.operationStore (Memory.prepareAddresses afterReads (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false).addressedValues) :
    ∃ afterReads', ssa.regView.metaView.readArgs (decodeArgs base sArgs) q' = some (values, afterReads') ∧
      (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩).mapM (ssa.regView.metaView.resolveAddress (Memory.prepareAddresses afterReads' (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) =
        some operands ∧
      language.operation ssa.regView.metaView.declarations opcode types ty values profile.memoryTarget operands
        (Memory.operationStore (Memory.prepareAddresses afterReads' (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) result effects changed ∧
      List.map Prod.fst changed.addressedValues =
        List.map Prod.fst (Memory.operationStore (Memory.prepareAddresses afterReads' (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false).addressedValues := by
  obtain ⟨afterReads', hRead'⟩ :=
    readArgs_mixed_progress hForm hCompat hWF hWF' hMatLoads hR hPendMatch hArgsRen hArgsReady hReadMem
  obtain ⟨afterReads2, hReadMem2, hRelReads, hFReads, -, -⟩ :=
    readArgs_mixed_simulates hForm hCompat hWF hWF' hMatLoads hR hPendMatch hArgsRen hArgsReady hRead'
  rw [hReadMem] at hReadMem2
  obtain ⟨-, rfl⟩ := Prod.mk.inj (Option.some.inj hReadMem2)
  have hMatReads : ∀ p ∈ addrs, mem.classAt afterReads.frame p.2.root = some .materialized :=
    fun p hp => hFReads ▸ hMatAddrs p hp
  obtain ⟨hRelPrep, hFPrep, -, -, -⟩ := prepareAddresses_preserves_stateRel hRelReads addrs
  have hCompatPrep : FrameCompat mem ssa (Memory.prepareAddresses afterReads (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)).frame base :=
    hFPrep ▸ hFReads ▸ hCompat
  have hStoreEq := operationStore_eq_of_stateRel hRelPrep
  refine ⟨afterReads', hRead', ?_, ?_, ?_⟩
  · rw [mapM_resolveAddress_agree hCompatPrep hRelPrep addrs (fun p hp => hFPrep ▸ hMatReads p hp)]
    exact hResolveMem
  · rw [hHdr.viewDeclsEq, hStoreEq]; exact hOp
  · rw [hStoreEq]; exact hAddrKeys


/-- **Op progress from every post-load state.** For EVERY `RegView` state `q'_loaded`
reached from an `R` checkpoint by running the synthetic load prefix (not only one built
here), if `Memory` performs the `.op` step then the `RegView` performs the consuming `.op`
with `Memory`'s own operation outcome, and the run is related by `R` to a `Memory` `.op`
step.

Stated at `Memory`'s choice `c`: the register view's `.op` takes the same operation answer (equal
arguments, equal operation store) and no placement (virtual destinations). -/
theorem op_progress_after_loads_at {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded q₁ : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck}
    {addrs : List (Sigma (Place language.operands.Ty))}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : ∀ vs a, mem.readArgs mArgs q = some (vs, a) → x ∈ a.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hRegTy : ssa.regView.metaView.rootType q'.frame ⟨base + v.id⟩ = some ty)
    (hNonInt : DefNonInterfering rho1 x v.id)
    (hExec : ExecSyntheticLoads ssa.regView base loads q' q'_loaded)
    (c : StepChoice language)
    (hMemStep : mem.InstructionStepChoice c q q₁ false false
        (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) :
    ∃ q'',
      ssa.regView.metaView.InstructionStepChoice c q'_loaded q'' false true
        (.op (BIR.register base v) fop (decodeArgs base sArgs) checks
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
      ∃ q₁',
        mem.InstructionStepChoice c q q₁' false false
          (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
            (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
        R mem ssa.regView base (updateRho rho1 x (some ⟨ty, .value v⟩)) [] [] q₁' q'' ∧
        q₁'.effects = q''.effects := by
  have hRel0 := R.to_checkpoint hR0
  have hMatLoads := loadsWellFormed_isMatRead hLoadsWF
  obtain ⟨values, afterReads, operands, result, effects, changed, stored, hAns,
    hReadMem, hNoTrap, hResolveMem, hOp, hAddrKeys, hWrites, -⟩ := hMemStep
  have hPl : c.placements = [] := hWrites.1
  -- 1. the given run of the hoisted loads
  obtain ⟨pendNew, hRLoaded, hPM, _, hFLoaded⟩ :=
    synthetic_loads_prefix_simulates hForm (preOps := []) (pending := []) hCompat (fun _ h => nomatch h) hR0 hWF hWF'
      hLoadsWF hExec
  simp only [List.nil_append] at hRLoaded
  have hWFL' : ssa.regView.metaView.StateWF q'_loaded := hExec.stateWF hWF'
  -- 2. the reads, addresses and operation, on both sides
  obtain ⟨afterReads', hRead', hResolve', hOp', hAddrKeys'⟩ :=
    op_apply_progress hForm hHdr hCompat hWF hWFL' hMatLoads hRLoaded hPM hArgsRen hArgsReady hMatAddrs
      hReadMem hResolveMem hOp hAddrKeys
  obtain ⟨afterReads2, hReadMem2, -, -, -, hRelApply, hFApply, hFApply0, hLiveA, hInitA, hWFA, hWFA'⟩ :=
    op_apply_simulates hForm hHdr hPresOwn hCompat hWF hWFL' hMatLoads hRLoaded hPM hArgsRen hArgsReady
      hMatAddrs hRead' hResolve' hOp' hAddrKeys'
  rw [hReadMem] at hReadMem2
  have hEq := (Prod.mk.inj (Option.some.inj hReadMem2)).2
  subst hEq
  have hFApply' : (Memory.applyOperation (Memory.prepareAddresses afterReads' (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).frame =
      q'.frame := hFApply0.trans hFLoaded
  have hCompatApply : FrameCompat mem ssa _ base := hFApply ▸ hCompat
  have hXWritePermApply :
      x ∈ (Memory.applyOperation (Memory.prepareAddresses afterReads (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).initialized →
        language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals
          (Memory.applyOperation (Memory.prepareAddresses afterReads (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).frame).getD []).contains
            x = true := by
    intro hIn
    rw [hFApply]; rw [hInitA] at hIn
    exact hXWritePerm _ _ hReadMem hIn
  -- 4. the defining register write
  obtain ⟨_, stored', hParam, -, -⟩ :=
    write_virtual_progress hForm (v := v) (val := result) hCompatApply hRelApply
      hWFA hWFA' (hFApply ▸ hXCls) (hFApply ▸ hXTy) ((hLiveA x).mpr hXLive)
      hXWritePermApply (hFApply' ▸ hRegTy) hNonInt
  have hRegVirt : ssa.regView.metaView.classAt q'.frame ⟨base + v.id⟩ = some .virtual :=
    hRel0.frameEq ▸ (hCompat.regVirtual hForm v.id ty (hRel0.frameEq ▸ hRegTy)).1
  have hDest : ssa.regView.metaView.DestOutcomeWith (BIR.register base v) result c.placements
      (Memory.applyOperation (Memory.prepareAddresses afterReads'
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed) stored' (false || true) false := by
    obtain ⟨pls, hw0⟩ := Memory.paramOutcome_iff.mp hParam
    have hw : ssa.regView.metaView.DestOutcomeWith (BIR.register base v) result pls
      (Memory.applyOperation (Memory.prepareAddresses afterReads'
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed) stored' (false || true) false := hw0
    have h0 := Memory.DestOutcomeWith.nil_of_live_or_virtual hw (.inr (hFApply' ▸ hFLoaded ▸ hRegVirt))
    subst h0
    rw [hPl]; exact hw
  have hOpStep : ssa.regView.metaView.InstructionStepChoice c q'_loaded {stored'.advance with effects := stored'.effects ++ effects}
      false true (.op (BIR.register base v) fop (decodeArgs base sArgs) checks
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false :=
    ⟨values, afterReads', operands, result, effects, changed, stored', hAns,
      hRead', hNoTrap, hResolve', hOp', hAddrKeys', hDest, rfl⟩
  exact ⟨_, hOpStep,
    op_with_loads_simulates_at hForm hHdr hPresOwn hCompat hR0 hWF hWF' hLoadsWF hArgsRen hArgsReady hMatAddrs
      hXCls hXTy hXLive hXWritePerm hRegVirt hNonInt hExec c hOpStep⟩

/-- `op_progress_after_loads_at` at some choice (the unindexed step). -/
theorem op_progress_after_loads {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded q₁ : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat} {orig : Origin}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck}
    {addrs : List (Sigma (Place language.operands.Ty))}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : ∀ vs a, mem.readArgs mArgs q = some (vs, a) → x ∈ a.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hRegTy : ssa.regView.metaView.rootType q'.frame ⟨base + v.id⟩ = some ty)
    (hNonInt : DefNonInterfering rho1 x v.id)
    (hExec : ExecSyntheticLoads ssa.regView base loads q' q'_loaded)
    (hMemStep : mem.InstructionStepWith q q₁ false false
        (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) :
    ∃ q'',
      ssa.regView.opStep q'_loaded q''
        (.located orig (.op (BIR.register base v) fop (decodeArgs base sArgs) checks
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩))) false ∧
      ∃ q₁',
        mem.InstructionStepWith q q₁' false false
          (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
            (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
        R mem ssa.regView base (updateRho rho1 x (some ⟨ty, .value v⟩)) [] [] q₁' q'' ∧
        q₁'.effects = q''.effects := by
  obtain ⟨c, hc⟩ := Memory.instructionStepWith_iff.mp hMemStep
  obtain ⟨q'', hOp, q₁', hM, rest⟩ := op_progress_after_loads_at hForm hHdr hPresOwn hCompat hR0 hWF hWF'
    hLoadsWF hArgsRen hArgsReady hMatAddrs hXCls hXTy hXLive hXWritePerm hRegTy hNonInt hExec c hc
  exact ⟨q'', Memory.instructionStepWith_iff.mpr ⟨c, hOp⟩, q₁', Memory.instructionStepWith_iff.mpr ⟨c, hM⟩, rest⟩

/-- **Theorem 3b progress (the target is not stuck at an `.op`).** From a checkpoint, if
`Memory` performs the `.op` step (any non-trapping, non-exhausting run of the operation
relation), the `RegView` executes the whole synthetic load prefix and then the consuming
`.op`, with the same operation outcome: the hoisted loads are readable
(`readArgs_loads_readable`, `synthetic_loads_prefix_progress`), the renamed operands read
to the same values (`readArgs_mixed_progress`), address preparation and resolution agree,
the operation relation is instantiated with `Memory`'s own result and store, and the
defining register write succeeds (`write_virtual_progress`). The resulting `RegView` run is
related by `R` to a `Memory` `.op` step (`op_with_loads_simulates`). -/
theorem op_with_loads_progress_at {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q₁ : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck}
    {addrs : List (Sigma (Place language.operands.Ty))}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : ∀ vs a, mem.readArgs mArgs q = some (vs, a) → x ∈ a.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hRegTy : ssa.regView.metaView.rootType q'.frame ⟨base + v.id⟩ = some ty)
    (hNonInt : DefNonInterfering rho1 x v.id)
    (c : StepChoice language)
    (hMemStep : mem.InstructionStepChoice c q q₁ false false
        (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) :
    ∃ q'_loaded q'',
      ExecSyntheticLoads ssa.regView base loads q' q'_loaded ∧
      ssa.regView.metaView.InstructionStepChoice c q'_loaded q'' false true
        (.op (BIR.register base v) fop (decodeArgs base sArgs) checks
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
      ∃ q₁',
        mem.InstructionStepChoice c q q₁' false false
          (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
            (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
        R mem ssa.regView base (updateRho rho1 x (some ⟨ty, .value v⟩)) [] [] q₁' q'' ∧
        q₁'.effects = q''.effects := by
  obtain ⟨values, afterReads, operands, result, effects, changed, stored, -,
    hReadMem, -⟩ := id hMemStep
  obtain ⟨vsL, qL, hLoadReads⟩ :=
    readArgs_loads_readable hWF.memMicroInv (loadsWellFormed_isMatRead hLoadsWF) hArgsRen hArgsReady hReadMem
  obtain ⟨q'_loaded, hExec⟩ := synthetic_loads_prefix_progress hForm loads (preOps := []) (pending := [])
    hCompat (fun _ h => nomatch h) hR0 hWF hWF' hLoadsWF (by simpa using hLoadReads)
  obtain ⟨q'', hOp, hSim⟩ := op_progress_after_loads_at hForm hHdr hPresOwn hCompat hR0 hWF hWF' hLoadsWF
    hArgsRen hArgsReady hMatAddrs hXCls hXTy hXLive hXWritePerm hRegTy hNonInt hExec c hMemStep
  exact ⟨q'_loaded, q'', hExec, hOp, hSim⟩

/-- `op_with_loads_progress_at` at some choice (the unindexed step). -/
theorem op_with_loads_progress {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q₁ : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat} {orig : Origin}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck}
    {addrs : List (Sigma (Place language.operands.Ty))}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hXTy : mem.rootType q.frame x = some ty)
    (hXLive : x ∈ q.live)
    (hXWritePerm : ∀ vs a, mem.readArgs mArgs q = some (vs, a) → x ∈ a.initialized →
      language.operands.isCopy ty = true ∧
      ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true)
    (hRegTy : ssa.regView.metaView.rootType q'.frame ⟨base + v.id⟩ = some ty)
    (hNonInt : DefNonInterfering rho1 x v.id)
    (hMemStep : mem.InstructionStepWith q q₁ false false
        (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) :
    ∃ q'_loaded q'',
      ExecSyntheticLoads ssa.regView base loads q' q'_loaded ∧
      ssa.regView.opStep q'_loaded q''
        (.located orig (.op (BIR.register base v) fop (decodeArgs base sArgs) checks
          (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩))) false ∧
      ∃ q₁',
        mem.InstructionStepWith q q₁' false false
          (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
            (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
        R mem ssa.regView base (updateRho rho1 x (some ⟨ty, .value v⟩)) [] [] q₁' q'' ∧
        q₁'.effects = q''.effects := by
  obtain ⟨c, hc⟩ := Memory.instructionStepWith_iff.mp hMemStep
  obtain ⟨q'_loaded, q'', hExec, hOp, q₁', hM, rest⟩ := op_with_loads_progress_at hForm hHdr hPresOwn hCompat
    hR0 hWF hWF' hLoadsWF hArgsRen hArgsReady hMatAddrs hXCls hXTy hXLive hXWritePerm hRegTy hNonInt c hc
  exact ⟨q'_loaded, q'', hExec, Memory.instructionStepWith_iff.mpr ⟨c, hOp⟩, q₁',
    Memory.instructionStepWith_iff.mpr ⟨c, hM⟩, rest⟩

/-! ## Register jump `S → T`: re-pointing a parameter alias to the target register -/

/-- **Copy re-point (zero `Memory` instructions).** A pending register `p` that holds the
value of an initialized `Copy` virtual root `x` becomes `x`'s alias: `rho x := p`, and `p`
leaves `pending`. A `Copy` root never owns a register, so linear ownership is unaffected. -/
theorem StateRel.repoint_copy {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {rest : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : SSAValue language.operands.Ty ty} {val : language.operands.Val}
    (hRel : StateRel mem rv base rho (⟨ty, p, val⟩ :: rest) q q')
    {x : PlaceId}
    (hXTy : mem.rootType q.frame x = some ty)
    (hCopy : language.operands.isCopy ty = true)
    (hXVal : AList.lookup q.virtualValues x = some val) :
    StateRel mem rv base (updateRho rho x (some ⟨ty, .value p⟩)) rest q q' := by
  obtain ⟨hPTy, hPLive, hPInit, hPVal⟩ := hRel.pendingAgree _ List.mem_cons_self
  have hNodupP := hRel.pendingNodup
  simp only [List.map_cons, List.nodup_cons] at hNodupP
  obtain ⟨hPNotRest, hRestNodup⟩ := hNodupP
  refine { hRel with
    virtAgree := fun y yTy hy hTy hyInit hTrk => ?_
    pendingAgree := fun e he => hRel.pendingAgree e (List.mem_cons_of_mem _ he)
    pendingNodup := hRestNodup
    pendingDisjointRho := fun e he z sr hZ => ?_
    linearOwned := fun w wTy hwTy hwLin hwInit => ?_
    linearRhoUnique := hRel.linearRhoUnique.update_copy hXTy hCopy (fun _ _ h _ => h) }
  · by_cases hEq : y = x
    · subst hEq
      cases Option.some.inj (hXTy.symm.trans hTy)
      exact ⟨.value p, by simp [updateRho], hPTy, hPLive, hPInit, by rw [hPVal, hXVal]⟩
    · obtain ⟨sr, hRho, hMatch⟩ := hRel.virtAgree y yTy hy hTy hyInit (fun hc hn => hTrk hc (by simp [updateRho, hEq, hn]))
      exact ⟨sr, by simp [updateRho, hEq, hRho], hMatch⟩
  · by_cases hEq : z = x
    · subst hEq
      simp only [updateRho, ↓reduceIte, Option.some.injEq] at hZ
      subst hZ
      intro hId
      exact hPNotRest (hId ▸ List.mem_map.mpr ⟨e, he, rfl⟩)
    · simp only [updateRho, hEq, ↓reduceIte] at hZ
      exact hRel.pendingDisjointRho e (List.mem_cons_of_mem _ he) z sr hZ
  · rcases hRel.linearOwned w wTy hwTy hwLin hwInit with ⟨v0, hv0⟩ | ⟨z, hZCls, hZTy, hZInit, hZRho⟩
    · rcases List.mem_cons.mp hv0 with hHd | hTl
      · cases (Sigma.mk.inj hHd).1
        rw [hCopy] at hwLin; cases hwLin
      · exact Or.inl ⟨v0, hTl⟩
    · by_cases hEq : z = x
      · subst hEq
        cases Option.some.inj (hXTy.symm.trans hZTy)
        rw [hCopy] at hwLin; cases hwLin
      · exact Or.inr ⟨z, hZCls, hZTy, hZInit, by simp [updateRho, hEq, hZRho]⟩

/-- **Capture-register writes (target-only).** A `RegView` parameter write of fresh,
pairwise distinct registers (the capture jump's split-block parameters, or the register
jump's target parameters) leaves `Memory` unchanged and appends the registers to
`pending`, one `StateRel.write_pending_register` per parameter. -/
theorem writeParams_pending_registers {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {q : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa q.frame base) :
    ∀ (caps : Pending language.operands.Ty language.operands.Val)
      {pend : Pending language.operands.Ty language.operands.Val}
      {q0 n : MemoryRegisters language profile},
      StateRel mem ssa.regView base rho pend q q0 →
      ssa.regView.metaView.StateWF q0 →
      (∀ e ∈ caps, ssa.regView.metaView.classAt q.frame ⟨base + e.2.1.id⟩ = some .virtual) →
      (∀ e ∈ caps, ∀ x sr, rho x = some sr →
        match sr.2 with | .value v => v.id ≠ e.2.1.id | .literal _ => True) →
      (∀ e ∈ caps, ∀ e' ∈ pend, e'.2.1.id ≠ e.2.1.id) →
      (caps.map fun e => e.2.1.id).Nodup →
      ssa.regView.metaView.WriteParams (caps.map fun e => ⟨e.1, BIR.register base e.2.1⟩)
        (caps.map fun e => e.2.2) q0 n false →
      StateRel mem ssa.regView base rho (pend ++ caps) q n
  | [], pend, q0, n, hRel, _, _, _, _, _, hWP => by
    cases hWP
    simpa using hRel
  | ⟨ty, c, v⟩ :: rest, pend, q0, n, hRel, hWF', hVirt, hFreshRho, hFreshPend, hNodup, hWP => by
    cases hWP with
    | cons hBeg hW hRest =>
      have hSingle : ssa.regView.metaView.ParamOutcome [⟨ty, BIR.register base c⟩] [v] q0 _ false :=
        .cons hBeg hW (.nil _)
      have hRel1 := StateRel.write_pending_register (dst := c) hCompat hRel hWF'
        (hRel.frameEq ▸ hVirt _ List.mem_cons_self) (hFreshRho _ List.mem_cons_self)
        (hFreshPend _ List.mem_cons_self) hSingle
      simp only [List.map_cons, List.nodup_cons] at hNodup
      have hRest' := writeParams_pending_registers hCompat rest hRel1 ((hWF'.start hBeg).writes hW)
        (fun e he => hVirt e (List.mem_cons_of_mem _ he))
        (fun e he => hFreshRho e (List.mem_cons_of_mem _ he))
        (fun e he e' he' => by
          rcases List.mem_append.mp he' with hOld | hNew
          · exact hFreshPend e (List.mem_cons_of_mem _ he) e' hOld
          · rw [List.mem_singleton.mp hNew]
            exact fun hEq => hNodup.1 (hEq ▸ List.mem_map.mpr ⟨e, he, rfl⟩))
        hNodup.2 hRest
      simpa using hRest'

/-! ## Edge step 1: the capture split

Decided shape (one form for jumps and branches): the source terminator enters the per-edge
split block `S` without arguments (after the branch decision, so an untaken edge moves
nothing); `S` loads the materialized source arguments into registers (`CFGSite.jumpArg`
loads); then the capture jump `S → C` reads only registers (load registers, `rho` images and
literals) in source order into the capture registers, the parameters of `C`. `C` holds the
materialized `transfer` (step 2) and the register jump to the target (step 3). `Memory`
stutters throughout, and `R` afterwards keeps the captures as `pending` against the
`Memory` reads of the source edge. -/

theorem readArgs_eq_readOperands {memory : Memory lang profile} :
    ∀ {tys : List language.operands.Ty} (args : Args (MemoryRead language.operands.Ty lang.literal) tys)
      (q : MemoryRegisters language profile),
      memory.readArgs args q = memory.readOperands args.memoryReads q
  | _, .nil, _ => rfl
  | _, .cons r rest, q => by
    simp only [Memory.readArgs, Memory.readOperands, Args.memoryReads, readArgs_eq_readOperands rest]

/-- A non-exhausting parameter write has as many values as parameters. -/
theorem WriteParams.length_eq {memory : Memory lang profile} {ceiling : Nat} :
    ∀ {params : List (Sigma (MemoryPlace language.operands.Ty))} {values : List language.operands.Val}
      {s n : MemoryRegisters language profile},
      memory.WriteParams params values s n false ceiling → params.length = values.length
  | [], _, _, _, h => by cases h; rfl
  | _ :: _, _, _, _, h => by
    cases h with
    | cons _ _ hRest => simp [WriteParams.length_eq hRest]

/-- The pending captures of registers `regs` holding `vals`. -/
def capsOf (regs : List (Sigma (SSAValue language.operands.Ty)))
    (vals : List language.operands.Val) : Pending language.operands.Ty language.operands.Val :=
  List.zipWith (fun r v => ⟨r.1, r.2, v⟩) regs vals

theorem capsOf_regs : ∀ (regs : List (Sigma (SSAValue language.operands.Ty)))
    (vals : List language.operands.Val), regs.length = vals.length →
    (capsOf regs vals).map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue language.operands.Ty))) = regs
  | [], [], _ => rfl
  | _ :: rs, _ :: vs, h => by
    simp only [capsOf, List.zipWith_cons_cons, List.map_cons, List.cons.injEq, true_and]
    exact capsOf_regs rs vs (by simpa using h)

theorem capsOf_vals : ∀ (regs : List (Sigma (SSAValue language.operands.Ty)))
    (vals : List language.operands.Val), regs.length = vals.length →
    (capsOf regs vals).map (fun e => e.2.2) = vals
  | [], [], _ => rfl
  | _ :: rs, _ :: vs, h => by
    simp only [capsOf, List.zipWith_cons_cons, List.map_cons, List.cons.injEq, true_and]
    exact capsOf_vals rs vs (by simpa using h)

theorem capsOf_params : ∀ (regs : List (Sigma (SSAValue language.operands.Ty)))
    (vals : List language.operands.Val) (base : Nat), regs.length = vals.length →
    (capsOf regs vals).map (fun e => (⟨e.1, BIR.register base e.2.1⟩ : Sigma (MemoryPlace _))) =
      regs.map fun r => ⟨r.1, BIR.register base r.2⟩
  | [], [], _, _ => rfl
  | _ :: rs, _ :: vs, base, h => by
    simp only [capsOf, List.zipWith_cons_cons, List.map_cons, List.cons.injEq, true_and]
    exact capsOf_params rs vs base (by simpa using h)

/-- An argument-free jump only moves the `RegView` program point. -/
theorem transfer_nil_eq {memory : Memory lang profile} {q n : MemoryRegisters language profile}
    {target : BlockId} (h : memory.Transfer ⟨target, []⟩ q n false) :
    n = { q with block := target, instruction := 0 } := by
  obtain ⟨vals, afterRead, blk, hRead, _, hTys, hParam⟩ := h
  simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hRead
  obtain ⟨rfl, rfl⟩ := hRead
  have hNil : blk.params = [] := by
    simpa using (congrArg List.length hTys).symm
  rw [hNil] at hParam
  cases hParam
  rfl

/-- **Edge step 1 (the capture split) simulates a `Memory` stutter.** From a checkpoint at the
source terminator, the `RegView` enters the split block `S`, runs its `jumpArg` loads, and
takes the capture jump to `C`, whose parameters are the capture registers `capRegs`. `Memory`
does not step, and `R` holds with `preOps` the `Memory` reads of the source edge arguments
and `pending` the captures (in source order). -/
theorem capture_split_simulates {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' qS' qL' qC' : MemoryRegisters language profile}
    {siteOf : Nat → CFGSite} {S C : BlockId}
    {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {blkC : MemoryBlock lang}
    (capRegs : List (Sigma (SSAValue language.operands.Ty)))
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hArgsRen : ArgsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hCapVirt : ∀ c ∈ capRegs, ssa.regView.metaView.classAt q.frame ⟨base + c.2.id⟩ = some .virtual)
    (hCapFresh : ∀ c ∈ capRegs, ∀ x sr, rho1 x = some sr →
      match sr.2 with | .value v => v.id ≠ c.2.id | .literal _ => True)
    (hCapNodup : (capRegs.map fun c => c.2.id).Nodup)
    (hEnter : ssa.regView.metaView.Transfer ⟨S, []⟩ q' qS' false)
    (hLoads : ExecSyntheticLoads ssa.regView base loads qS' qL')
    (hCap : ssa.regView.metaView.Transfer ⟨C, (decodeArgs base sArgs).memoryReads⟩ qL' qC' false)
    (hBlockC : ∀ s : MemoryRegisters language profile, s.frame = q.frame →
      ssa.regView.metaView.blockAt { s with block := C } = some blkC)
    (hParamsC : blkC.params = capRegs.map fun c => ⟨c.1, BIR.register base c.2⟩) :
    ∃ caps : Pending language.operands.Ty language.operands.Val,
      caps.map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue language.operands.Ty))) = capRegs ∧
      R mem ssa.regView base rho1 mArgs.memoryReads caps q qC' := by
  have hRel0 := R.to_checkpoint hR0
  -- enter `S`
  have hRS : R mem ssa.regView base rho0 [] [] q qS' := by
    rw [transfer_nil_eq hEnter]
    exact R.of_checkpoint (hRel0.with_pc q.block q.instruction S 0)
  have hWFS' : ssa.regView.metaView.StateWF qS' := by rw [transfer_nil_eq hEnter]; exact hWF'.congr
  -- the loads
  obtain ⟨pendNew, hRL, hPM, _, hFL⟩ :=
    synthetic_loads_prefix_simulates hForm (preOps := []) (pending := []) hCompat (fun _ h => nomatch h) hRS hWF hWFS'
      hLoadsWF hLoads
  simp only [List.nil_append] at hRL
  have hWFL' : ssa.regView.metaView.StateWF qL' := hLoads.stateWF hWFS'
  -- the capture reads
  obtain ⟨vals, afterRead', blk, hRead', hBlk, _, hParam⟩ := hCap
  rw [hBlockC qL' (by rw [hFL, transfer_nil_eq hEnter]; exact hRel0.frameEq)] at hBlk
  cases Option.some.inj hBlk
  rw [← readArgs_eq_readOperands] at hRead'
  obtain ⟨afterReads, hReadMem, hRelReads, hFReads, hFReads', _⟩ :=
    readArgs_mixed_simulates hForm hCompat hWF hWFL' (loadsWellFormed_isMatRead hLoadsWF) hRL hPM hArgsRen
      hArgsReady hRead'
  -- the capture writes
  rw [hParamsC] at hParam
  have hLen : capRegs.length = vals.length := by
    simpa using WriteParams.length_eq hParam
  have hWP : ssa.regView.metaView.WriteParams
      ((capsOf capRegs vals).map fun e => ⟨e.1, BIR.register base e.2.1⟩)
      ((capsOf capRegs vals).map fun e => e.2.2)
      { afterRead' with block := C, instruction := 0 } qC' false := by
    rw [capsOf_params capRegs vals base hLen, capsOf_vals capRegs vals hLen]; exact hParam
  have hRegs := capsOf_regs capRegs vals hLen
  have hMemC : ∀ e ∈ capsOf capRegs vals, (⟨e.1, e.2.1⟩ : Sigma (SSAValue language.operands.Ty)) ∈ capRegs :=
    fun e he => hRegs ▸ List.mem_map_of_mem he
  have hCompatR : FrameCompat mem ssa afterReads.frame base := hFReads ▸ hCompat
  have hRelW := writeParams_pending_registers hCompatR (capsOf capRegs vals)
    (hRelReads.with_pc afterReads.block afterReads.instruction C 0)
    (hWFL'.readArgs (decodeArgs_whole base sArgs) hRead').congr
    (fun e he => hFReads ▸ hCapVirt _ (hMemC e he))
    (fun e he => hCapFresh _ (hMemC e he))
    (fun _ _ _ h => nomatch h)
    (by rw [← hRegs, List.map_map] at hCapNodup; exact hCapNodup) hWP
  refine ⟨capsOf capRegs vals, hRegs, afterReads, vals, ?_, capsOf_vals capRegs vals hLen, ?_⟩
  · rw [← readArgs_eq_readOperands]; exact hReadMem
  · simpa using hRelW

theorem readArgs_length {memory : Memory lang profile} :
    ∀ {tys : List language.operands.Ty} (a : Args (MemoryRead language.operands.Ty lang.literal) tys)
      {q n : MemoryRegisters language profile} {vs : List language.operands.Val},
      memory.readArgs a q = some (vs, n) → tys.length = vs.length
  | _, .nil, _, _, _, h => by
    simp only [Memory.readArgs, Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨rfl, -⟩ := h; rfl
  | _, .cons r rest, q, _, _, h => by
    simp only [Memory.readArgs, bind, Option.bind] at h
    cases h1 : memory.readValue q r with
    | none => simp [h1] at h
    | some p =>
      obtain ⟨v, q1⟩ := p
      simp only [h1] at h
      cases h2 : memory.readArgs rest q1 with
      | none => simp [h2] at h
      | some p2 =>
        obtain ⟨vt, qe⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, -⟩ := h
        simp [readArgs_length rest h2]

theorem Args.memoryReads_types {Ty : Type} {Lit : Ty → Type} :
    ∀ {tys : List Ty} (a : Args (MemoryRead Ty Lit) tys), a.memoryReads.map Sigma.fst = tys
  | _, .nil => rfl
  | _, .cons _ rest => by simp [Args.memoryReads, Args.memoryReads_types rest]


/-- **Fresh register writes make progress.** Registers typed by the register view, fresh from
`rho` and from `pending`, and pairwise distinct can all be written (each begun if not live):
a fresh register that is still initialized is never linear (`load_register_reinit_copy`). -/
theorem writeParams_registers_progress {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {rho : Rho language.operands.Ty lang.literal}
    {q : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa q.frame base) :
    ∀ (regs : List (Sigma (SSAValue language.operands.Ty))) (vals : List language.operands.Val)
      {pend : Pending language.operands.Ty language.operands.Val}
      {q0 : MemoryRegisters language profile},
      StateRel mem ssa.regView base rho pend q q0 →
      ssa.regView.metaView.StateWF q0 →
      regs.length = vals.length →
      (∀ c ∈ regs, ssa.regView.metaView.rootType q.frame ⟨base + c.2.id⟩ = some c.1) →
      (∀ c ∈ regs, ∀ x sr, rho x = some sr →
        match sr.2 with | .value v => v.id ≠ c.2.id | .literal _ => True) →
      (∀ c ∈ regs, ∀ e ∈ pend, e.2.1.id ≠ c.2.id) →
      (regs.map fun c => c.2.id).Nodup →
      ∃ n, ssa.regView.metaView.WriteParams (regs.map fun c => ⟨c.1, BIR.register base c.2⟩) vals q0 n false
  | [], [], _, q0, _, _, _, _, _, _, _ => ⟨q0, .nil q0⟩
  | ⟨ty, c⟩ :: rs, v :: vs, pend, q0, hRel, hWF', hLen, hTy, hFreshRho, hFreshPend, hNodup => by
    let r : PlaceId := ⟨base + c.id⟩
    have hRTy : ssa.regView.metaView.rootType q0.frame r = some ty := hRel.frameEq ▸ hTy _ List.mem_cons_self
    have hRegVirt : ssa.regView.metaView.classAt q0.frame r = some .virtual :=
      hRel.frameEq ▸ (hCompat.regVirtual hForm c.id ty (hTy _ List.mem_cons_self)).1
    have hPerm : r ∈ q0.initialized → language.operands.isCopy ty = true ∧
        ((AList.lookup ssa.regView.metaView.mutableLocals q0.frame).getD []).contains r = true :=
      fun h => ⟨load_register_reinit_copy hRel (hFreshRho _ List.mem_cons_self)
          (hFreshPend _ List.mem_cons_self) hRTy h, by
        rw [hRel.frameEq]; exact (hCompat.regVirtual hForm c.id ty (hTy _ List.mem_cons_self)).2.2⟩
    have hBegin : ∃ started, (if q0.live.contains r then started = q0
          else ssa.regView.metaView.Begins q0 r started) ∧
        started.frame = q0.frame ∧ started.initialized = q0.initialized ∧
        started.addressIds = q0.addressIds ∧ started.movedFields = q0.movedFields ∧
        started.ownership = q0.ownership ∧ r ∈ started.live := by
      by_cases hc : q0.live.contains r = true
      · exact ⟨q0, by simp only [hc, ↓reduceIte], rfl, rfl, rfl, rfl, rfl,
          List.contains_iff_mem.mp hc⟩
      · refine ⟨{ q0 with live := r :: q0.live }, ?_, rfl, rfl, rfl, rfl, rfl, List.mem_cons_self⟩
        simp only [hc, Bool.false_eq_true, ↓reduceIte]
        exact ⟨fun h => hc (List.contains_iff_mem.mpr h), Or.inl ⟨hRegVirt, rfl⟩⟩
    obtain ⟨started, hBeg, hFS, hIS, hAS, hMS, hOS, hLS⟩ := hBegin
    have hW := mem_write_virtual_only (mem := ssa.regView.metaView) (q := started) (x := r) (val := v)
      (hFS ▸ hRegVirt) (hFS ▸ hRTy) hLS
      (by rw [hAS]; exact hWF'.current.noVirtAddr r hRegVirt)
      (fun path h => hWF'.current.noVirtMoved r path hRegVirt (hMS ▸ h))
      (by rw [hOS]; exact hWF'.ownBounded)
      (fun h => hFS ▸ hPerm (hIS ▸ h))
    have hSingle : ssa.regView.metaView.ParamOutcome [⟨ty, BIR.register base c⟩] [v] q0 _ false :=
      .cons hBeg hW (.nil _)
    have hRel1 := StateRel.write_pending_register (dst := c) hCompat hRel hWF' hRegVirt
      (hFreshRho _ List.mem_cons_self) (hFreshPend _ List.mem_cons_self) hSingle
    simp only [List.map_cons, List.nodup_cons] at hNodup
    obtain ⟨n, hRest⟩ := writeParams_registers_progress hForm hCompat rs vs hRel1 ((hWF'.start hBeg).writes hW)
      (by simpa using hLen)
      (fun c' hc' => hTy c' (List.mem_cons_of_mem _ hc'))
      (fun c' hc' => hFreshRho c' (List.mem_cons_of_mem _ hc'))
      (fun c' hc' e he => by
        rcases List.mem_append.mp he with hOld | hNew
        · exact hFreshPend c' (List.mem_cons_of_mem _ hc') e hOld
        · rw [List.mem_singleton.mp hNew]
          exact fun hEq => hNodup.1 (hEq ▸ List.mem_map.mpr ⟨c', hc', rfl⟩))
      hNodup.2
    exact ⟨n, .cons hBeg hW hRest⟩

/-- **Edge step 1 progress.** If `Memory` can read the source edge arguments, the `RegView`
enters the split block, runs its loads, and takes the capture jump (given the split and
capture blocks with their parameters and register types). -/
theorem capture_split_progress {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' qM : MemoryRegisters language profile}
    {siteOf : Nat → CFGSite} {S C : BlockId}
    {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {vals : List language.operands.Val}
    {blkS blkC : MemoryBlock lang}
    (capRegs : List (Sigma (SSAValue language.operands.Ty)))
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hArgsRen : ArgsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hCapTy : ∀ c ∈ capRegs, ssa.regView.metaView.rootType q.frame ⟨base + c.2.id⟩ = some c.1)
    (hCapFresh : ∀ c ∈ capRegs, ∀ x sr, rho1 x = some sr →
      match sr.2 with | .value v => v.id ≠ c.2.id | .literal _ => True)
    (hCapNodup : (capRegs.map fun c => c.2.id).Nodup)
    (hBlockS : ∀ s : MemoryRegisters language profile, s.frame = q.frame →
      ssa.regView.metaView.blockAt { s with block := S } = some blkS)
    (hParamsS : blkS.params = [])
    (hBlockC : ∀ s : MemoryRegisters language profile, s.frame = q.frame →
      ssa.regView.metaView.blockAt { s with block := C } = some blkC)
    (hParamsC : blkC.params = capRegs.map fun c => ⟨c.1, BIR.register base c.2⟩)
    (hTysC : tys = capRegs.map Sigma.fst)
    (hMemRead : mem.readArgs mArgs q = some (vals, qM)) :
    ∃ qS' qL' qC',
      ssa.regView.metaView.Transfer ⟨S, []⟩ q' qS' false ∧
      ExecSyntheticLoads ssa.regView base loads qS' qL' ∧
      ssa.regView.metaView.Transfer ⟨C, (decodeArgs base sArgs).memoryReads⟩ qL' qC' false := by
  have hRel0 := R.to_checkpoint hR0
  have hF' : q'.frame = q.frame := hRel0.frameEq
  -- enter `S`
  have hEnter : ssa.regView.metaView.Transfer ⟨S, []⟩ q' { q' with block := S, instruction := 0 } false := by
    refine ⟨[], q', blkS, rfl, hBlockS q' hF', by simp [hParamsS], ?_⟩
    show ssa.regView.metaView.WriteParams blkS.params [] _ _ false
    rw [hParamsS]; exact .nil _
  have hRS : R mem ssa.regView base rho0 [] [] q { q' with block := S, instruction := 0 } :=
    R.of_checkpoint (hRel0.with_pc q.block q.instruction S 0)
  have hWFS' : ssa.regView.metaView.StateWF { q' with block := S, instruction := 0 } := hWF'.congr
  -- the loads
  obtain ⟨vsL, qLm, hLoadReads⟩ :=
    readArgs_loads_readable hWF.memMicroInv (loadsWellFormed_isMatRead hLoadsWF) hArgsRen hArgsReady hMemRead
  obtain ⟨qL', hExec⟩ := synthetic_loads_prefix_progress hForm loads (preOps := []) (pending := [])
    hCompat (fun _ h => nomatch h) hRS hWF hWFS' hLoadsWF (by simpa using hLoadReads)
  obtain ⟨pendNew, hRL, hPM, _, hFL⟩ :=
    synthetic_loads_prefix_simulates hForm (preOps := []) (pending := []) hCompat (fun _ h => nomatch h) hRS hWF hWFS'
      hLoadsWF hExec
  simp only [List.nil_append] at hRL
  have hWFL' : ssa.regView.metaView.StateWF qL' := hExec.stateWF hWFS'
  -- the capture reads
  obtain ⟨afterRead', hRead'⟩ :=
    readArgs_mixed_progress hForm (values := vals) hCompat hWF hWFL' (loadsWellFormed_isMatRead hLoadsWF) hRL hPM hArgsRen
      hArgsReady hMemRead
  obtain ⟨afterReads, -, hRelReads, hFReads, hFReads', _⟩ :=
    readArgs_mixed_simulates hForm hCompat hWF hWFL' (loadsWellFormed_isMatRead hLoadsWF) hRL hPM hArgsRen
      hArgsReady hRead'
  have hFA' : afterRead'.frame = q.frame := hFReads'.trans (hFL.trans hF')
  -- the capture writes
  have hLen : capRegs.length = vals.length := by
    have h := readArgs_length _ hRead'
    rw [hTysC, List.length_map] at h; exact h
  obtain ⟨n, hWP⟩ := writeParams_registers_progress hForm (hFReads ▸ hCompat) capRegs vals
    (hRelReads.with_pc afterReads.block afterReads.instruction C 0)
    (hWFL'.readArgs (decodeArgs_whole base sArgs) hRead').congr hLen
    (fun c hc => hFReads ▸ hCapTy c hc) hCapFresh (fun _ _ _ h => nomatch h) hCapNodup
  refine ⟨_, qL', n, hEnter, hExec, vals, afterRead', blkC, ?_, hBlockC qL' (hFL.trans hF'), ?_, ?_⟩
  · rw [← readArgs_eq_readOperands]; exact hRead'
  · rw [Args.memoryReads_types, hParamsC, hTysC]; simp
  · show ssa.regView.metaView.WriteParams blkC.params vals _ n false
    rw [hParamsC]; exact hWP

/-! ## Edge step 3: the register jump `C → T`

After the `Memory` edge `Transfer` (step 2) every virtual target parameter `x` is aliased to
its capture register `c`. The register jump reads the capture registers (a `.move` for a
linear type, a `.copy` otherwise) and writes the target block's parameter registers `p`;
`Memory` stutters, and `x` is re-pointed from `c` to `p`.

The proof runs a *ghost* `Memory` schedule that is never executed: each capture read is
matched by a `Memory` read of `x` (`readValue_virtual_simulates`), the parameter writes go to
`pending` (`writeParams_pending_registers`), and each `x` is attached to its `p`
(`StateRel.repoint_copy` for a `Copy` type, `virtual_param_from_pending` for a linear one,
which re-writes `x` with the value its ghost move took out). The ghost end state differs
from the real `Memory` state only in the order of `initialized` and `virtualValues`, and
`StateRel.mem_congr` transports the relation back (by membership and `lookup`, not by a
permutation). Stale `rho` entries of roots that are not initialized virtual roots are first
dropped (`StateRel.restrict_live`), so the only freshness condition on `p` concerns
initialized virtual roots (the corrected side condition). -/

/-- `rho` restricted to the initialized virtual roots of a `Memory` state. -/
def rhoLive (mem : Memory lang profile) (fn : FnId) (init : List PlaceId)
    (rho : Rho language.operands.Ty lang.literal) : Rho language.operands.Ty lang.literal :=
  fun z => if mem.classAt fn z = some .virtual ∧ z ∈ init then rho z else none

theorem rhoLive_some {mem : Memory lang profile} {fn : FnId} {init : List PlaceId}
    {rho : Rho language.operands.Ty lang.literal} {z : PlaceId}
    {sr : Sigma (SSARead language.operands.Ty lang.literal)}
    (h : rhoLive mem fn init rho z = some sr) :
    mem.classAt fn z = some .virtual ∧ z ∈ init ∧ rho z = some sr := by
  unfold rhoLive at h
  by_cases hc : mem.classAt fn z = some .virtual ∧ z ∈ init
  · rw [ite_eq_left hc] at h; exact ⟨hc.1, hc.2, h⟩
  · rw [ite_eq_right hc] at h; cases h

theorem rhoLive_eq {mem : Memory lang profile} {fn : FnId} {init : List PlaceId}
    {rho : Rho language.operands.Ty lang.literal} {z : PlaceId}
    (hc : mem.classAt fn z = some .virtual) (hz : z ∈ init) :
    rhoLive mem fn init rho z = rho z := by
  unfold rhoLive; rw [ite_eq_left ⟨hc, hz⟩]

/-- **Stale entries can be dropped.** `StateRel` constrains `rho` only at initialized
virtual roots (`pendingDisjointRho` quantifies over every root, so restricting only helps).
This clears stale aliases, such as the previous iteration's alias at a loop re-entry,
before a register is written. -/
theorem StateRel.restrict_live {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pending q q') :
    StateRel mem rv base (rhoLive mem q.frame q.initialized rho) pending q q' := by
  refine { hRel with
    virtAgree := fun y yTy hy hTy hyInit hTrk => ?_
    pendingDisjointRho := fun e he z sr hZ => ?_
    linearOwned := fun w wTy hwTy hwLin hwInit => ?_
    linearRhoUnique := fun x z tx tz vx vz hxC hzC hxT hzT hxL hzL hxI hzI hxR hzR hS => ?_ }
  · obtain ⟨sr, hRho, hMatch⟩ := hRel.virtAgree y yTy hy hTy hyInit (fun hc hn => hTrk hc (by rw [rhoLive_eq hy hyInit]; exact hn))
    exact ⟨sr, by rw [rhoLive_eq hy hyInit]; exact hRho, hMatch⟩
  · exact hRel.pendingDisjointRho e he z sr (rhoLive_some hZ).2.2
  · rcases hRel.linearOwned w wTy hwTy hwLin hwInit with h | ⟨z, hZC, hZT, hZI, hZR⟩
    · exact Or.inl h
    · exact Or.inr ⟨z, hZC, hZT, hZI, by rw [rhoLive_eq hZC hZI]; exact hZR⟩
  · exact hRel.linearRhoUnique x z tx tz vx vz hxC hzC hxT hzT hxL hzL hxI hzI
      (rhoLive_some hxR).2.2 (rhoLive_some hzR).2.2 hS

/-- **`Memory`-side transport.** `StateRel` sees the `Memory` initialized list only by
membership and `virtualValues` only through `AList.lookup`, so it transports
to a state with a membership-equivalent initialized list and pointwise equal lookups. This
is deliberately not stated as a permutation: `lookup` takes the first entry for a key, so a
permutation of a list with duplicate keys can change the result. -/
theorem StateRel.mem_congr {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pending q q')
    (I : List PlaceId) (V : AList PlaceId language.operands.Val)
    (hInit : ∀ p, p ∈ I ↔ p ∈ q.initialized)
    (hVV : ∀ p, AList.lookup V p = AList.lookup q.virtualValues p) :
    StateRel mem rv base rho pending { q with initialized := I, virtualValues := V } q' := by
  refine { hRel with
    matInitAgree := fun p hp => (hRel.matInitAgree p hp).trans (hInit p).symm
    virtAgree := fun x ty hx hTy hxI hTrk => ?_
    linearOwned := fun w wTy hwTy hwLin hwInit => ?_
    linearRhoUnique := hRel.linearRhoUnique.mono (fun y _ hy => (hInit y).mp hy) }
  · obtain ⟨sr, hRho, hMatch⟩ := hRel.virtAgree x ty hx hTy ((hInit x).mp hxI) hTrk
    refine ⟨sr, hRho, ?_⟩
    cases sr with
    | literal lit =>
      obtain ⟨v, h1, h2⟩ := hMatch
      exact ⟨v, h1, by show AList.lookup V x = _; rw [hVV]; exact h2⟩
    | value r =>
      obtain ⟨h1, h2, h3, h4⟩ := hMatch
      exact ⟨h1, h2, h3, by show _ = AList.lookup V x; rw [hVV]; exact h4⟩
  · rcases hRel.linearOwned w wTy hwTy hwLin hwInit with h | ⟨z, hZC, hZT, hZI, hZR⟩
    · exact Or.inl h
    · exact Or.inr ⟨z, hZC, hZT, (hInit z).mpr hZI, hZR⟩

/-- `StateRel` does not constrain the `RegView` program point. -/
theorem StateRel.reg_at_point {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pending q q') (b : BlockId) (i : Nat) :
    StateRel mem rv base rho pending q { q' with block := b, instruction := i } :=
  { hRel with }

/-- One re-pointed root of a jump: root `x` of type `ty`, read from source `c` before the jump
and aliased to register `p` after it; `v` is its value. The source form `Src` is a register
(`SSAValue`) for the register jump `C → T`, and any `SSARead` (register or literal) for the
capture jump `S → C`, where a carried root may be held as a literal (gap 4). Every
definition that only re-points roots (`jumpXs`, `ghostRho`, `ghostState`, `attachState`,
`rhoJump`, ...) is generic in `Src`. -/
structure JumpSlotG (Ty : Type) (Src : Ty → Type) (Val : Type) where
  ty : Ty
  x : PlaceId
  c : Src ty
  p : SSAValue Ty ty
  v : Val

/-- A register-jump slot: its source is a register. -/
abbrev JumpSlot (Ty Val : Type) := JumpSlotG Ty (SSAValue Ty) Val

variable {Src : language.operands.Ty → Type}

/-- The register jump's reads: each capture register, moved if linear, copied otherwise. -/
def jumpReads (base : Nat) :
    List (JumpSlot language.operands.Ty language.operands.Val) →
      List (Sigma (MemoryRead language.operands.Ty lang.literal))
  | [] => []
  | j :: rest => ⟨j.ty, BIR.registerRead (lang := lang) base (.value j.c)⟩ :: jumpReads base rest

theorem jumpReads_whole (base : Nat) :
    ∀ js : List (JumpSlot language.operands.Ty language.operands.Val), ReadsWhole (lang := lang) (jumpReads (lang := lang) base js)
  | [] => fun _ h => nomatch h
  | j :: rest => by
    intro r hr
    rcases List.mem_cons.mp hr with rfl | hr
    · exact registerRead_whole (lang := lang) base (SSARead.value j.c)
    · exact jumpReads_whole base rest r hr

/-- The target block's parameters: the parameter registers. -/
def jumpParams (base : Nat) :
    List (JumpSlotG language.operands.Ty Src language.operands.Val) →
      List (Sigma (MemoryPlace language.operands.Ty))
  | [] => []
  | j :: rest => ⟨j.ty, BIR.register base j.p⟩ :: jumpParams base rest

def jumpVals : List (JumpSlotG language.operands.Ty Src language.operands.Val) → List language.operands.Val
  | [] => []
  | j :: rest => j.v :: jumpVals rest

def jumpPend : List (JumpSlotG language.operands.Ty Src language.operands.Val) →
    Pending language.operands.Ty language.operands.Val
  | [] => []
  | j :: rest => ⟨j.ty, j.p, j.v⟩ :: jumpPend rest

def jumpXs : List (JumpSlotG language.operands.Ty Src language.operands.Val) → List PlaceId
  | [] => []
  | j :: rest => j.x :: jumpXs rest

/-- `rho` after the ghost reads: a moved (linear) root loses its alias. -/
def ghostRho (rho : Rho language.operands.Ty lang.literal) :
    List (JumpSlotG language.operands.Ty Src language.operands.Val) → Rho language.operands.Ty lang.literal
  | [] => rho
  | j :: rest => ghostRho (if language.operands.isCopy j.ty then rho else updateRho rho j.x none) rest

/-- The ghost `Memory` state after the ghost reads: a moved (linear) root is erased. -/
def ghostState (s : MemoryRegisters language profile) :
    List (JumpSlotG language.operands.Ty Src language.operands.Val) → MemoryRegisters language profile
  | [] => s
  | j :: rest => ghostState (if language.operands.isCopy j.ty then s else eraseVirtual s j.x) rest

theorem _root_.Concrete.Interfaces.Memory.StateWF.ghostState {memory : Memory lang profile} :
    ∀ {s : MemoryRegisters language profile}
      (js : List (JumpSlotG language.operands.Ty Src language.operands.Val)),
      memory.StateWF s → memory.StateWF (ghostState s js)
  | _, [], h => h
  | _, j :: rest, h => by
    simp only [Concrete.Memory.SSARenamingSpike.ghostState]
    split
    · exact Concrete.Interfaces.Memory.StateWF.ghostState rest h
    · exact Concrete.Interfaces.Memory.StateWF.ghostState rest (h.eraseVirtual j.x)

/-- The `Memory` virtual write of `virtual_param_from_pending`. -/
def attachOne (s : MemoryRegisters language profile) (x : PlaceId) (v : language.operands.Val) :
    MemoryRegisters language profile :=
  { s with
    initialized := if s.initialized.contains x then s.initialized else x :: s.initialized
    virtualValues := (x, v) :: AList.erase s.virtualValues x }

/-- The ghost `Memory` state after re-attaching the moved roots. -/
def attachState (s : MemoryRegisters language profile) :
    List (JumpSlotG language.operands.Ty Src language.operands.Val) → MemoryRegisters language profile
  | [] => s
  | j :: rest => attachState (if language.operands.isCopy j.ty then s else attachOne s j.x j.v) rest

/-- `rho` after the jump: each root re-pointed to its parameter register. -/
def rhoJump (rho : Rho language.operands.Ty lang.literal) :
    List (JumpSlotG language.operands.Ty Src language.operands.Val) → Rho language.operands.Ty lang.literal
  | [] => rho
  | j :: rest => rhoJump (updateRho rho j.x (some ⟨j.ty, .value j.p⟩)) rest

theorem ghostState_shape : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (s : MemoryRegisters language profile),
    ghostState s js = { s with
      initialized := (ghostState s js).initialized
      virtualValues := (ghostState s js).virtualValues }
  | [], _ => rfl
  | j :: rest, s => by
    simp only [ghostState]
    split
    · exact ghostState_shape rest s
    · exact ghostState_shape rest _

theorem attachState_shape : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (s : MemoryRegisters language profile),
    attachState s js = { s with
      initialized := (attachState s js).initialized
      virtualValues := (attachState s js).virtualValues }
  | [], _ => rfl
  | j :: rest, s => by
    simp only [attachState]
    split
    · exact attachState_shape rest s
    · exact attachState_shape rest _

theorem ghostState_frame (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (s : MemoryRegisters language profile) :
    (ghostState s js).frame = s.frame ∧ (ghostState s js).live = s.live :=
  ⟨by rw [ghostState_shape js s], by rw [ghostState_shape js s]⟩

theorem attachState_frame (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (s : MemoryRegisters language profile) :
    (attachState s js).frame = s.frame ∧ (attachState s js).live = s.live :=
  ⟨by rw [attachState_shape js s], by rw [attachState_shape js s]⟩

theorem ghostState_init : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (s : MemoryRegisters language profile), s.initialized.Nodup → ∀ z,
    z ∈ (ghostState s js).initialized ↔
      z ∈ s.initialized ∧ ∀ j ∈ js, language.operands.isCopy j.ty = false → z ≠ j.x
  | [], _, _, _ => by simp [ghostState]
  | j :: rest, s, hN, z => by
    simp only [ghostState, List.forall_mem_cons]
    by_cases hc : language.operands.isCopy j.ty = true
    · rw [ite_eq_left hc, ghostState_init rest s hN z]
      simp [hc]
    · rw [ite_eq_right hc, ghostState_init rest _ (hN.erase _) z]
      have hc' : language.operands.isCopy j.ty = false := by simpa using hc
      have hE : z ∈ (eraseVirtual s j.x).initialized ↔ z ≠ j.x ∧ z ∈ s.initialized := by
        show z ∈ s.initialized.erase j.x ↔ _
        by_cases hz : z = j.x
        · subst hz
          exact ⟨fun h => absurd h (cf_nodup_not_mem_erase hN), fun h => absurd rfl h.1⟩
        · rw [cf_mem_erase_of_ne hz]; exact ⟨fun h => ⟨hz, h⟩, fun h => h.2⟩
      rw [hE]
      simp only [hc', forall_const]
      constructor
      · rintro ⟨⟨h1, h2⟩, h3⟩; exact ⟨h2, h1, h3⟩
      · rintro ⟨h2, h1, h3⟩; exact ⟨⟨h1, h2⟩, h3⟩

theorem ghostState_init_nodup : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (s : MemoryRegisters language profile), s.initialized.Nodup →
    (ghostState s js).initialized.Nodup
  | [], _, h => h
  | j :: rest, s, hN => by
    simp only [ghostState]
    split
    · exact ghostState_init_nodup rest s hN
    · exact ghostState_init_nodup rest _ (hN.erase _)

theorem ghostState_vv : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (s : MemoryRegisters language profile) (z : PlaceId),
    (∀ j ∈ js, language.operands.isCopy j.ty = false → z ≠ j.x) →
    AList.lookup (ghostState s js).virtualValues z = AList.lookup s.virtualValues z
  | [], _, _, _ => rfl
  | j :: rest, s, z, h => by
    simp only [List.forall_mem_cons] at h
    simp only [ghostState]
    split
    · exact ghostState_vv rest s z h.2
    · rename_i hc
      rw [ghostState_vv rest _ z h.2]
      exact alist_lookup_erase_ne (fun hEq => h.1 (by simpa using hc) hEq.symm)

theorem attachState_init : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (s : MemoryRegisters language profile) (z : PlaceId),
    z ∈ (attachState s js).initialized ↔
      z ∈ s.initialized ∨ ∃ j ∈ js, language.operands.isCopy j.ty = false ∧ z = j.x
  | [], _, _ => by simp [attachState]
  | j :: rest, s, z => by
    simp only [attachState]
    by_cases hc : language.operands.isCopy j.ty = true
    · rw [ite_eq_left hc, attachState_init rest s z]
      constructor
      · rintro (h | ⟨j', hj', h⟩)
        · exact Or.inl h
        · exact Or.inr ⟨j', List.mem_cons_of_mem _ hj', h⟩
      · rintro (h | ⟨j', hj', h⟩)
        · exact Or.inl h
        · rcases List.mem_cons.mp hj' with rfl | hj'
          · rw [hc] at h; cases h.1
          · exact Or.inr ⟨j', hj', h⟩
    · rw [ite_eq_right hc, attachState_init rest _ z]
      have hc' : language.operands.isCopy j.ty = false := by simpa using hc
      have hA : z ∈ (attachOne s j.x j.v).initialized ↔ z = j.x ∨ z ∈ s.initialized := by
        show z ∈ (if s.initialized.contains j.x then s.initialized else j.x :: s.initialized) ↔ _
        split
        · rename_i hcon
          constructor
          · exact Or.inr
          · rintro (rfl | h)
            · exact List.contains_iff_mem.mp hcon
            · exact h
        · simp
      rw [hA]
      constructor
      · rintro ((h | h) | ⟨j', hj', h⟩)
        · exact Or.inr ⟨j, List.mem_cons_self, hc', h⟩
        · exact Or.inl h
        · exact Or.inr ⟨j', List.mem_cons_of_mem _ hj', h⟩
      · rintro (h | ⟨j', hj', h⟩)
        · exact Or.inl (Or.inr h)
        · rcases List.mem_cons.mp hj' with rfl | hj'
          · exact Or.inl (Or.inl h.2)
          · exact Or.inr ⟨j', hj', h⟩

theorem attachState_vv_ne : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (s : MemoryRegisters language profile) (z : PlaceId),
    (∀ j ∈ js, language.operands.isCopy j.ty = false → z ≠ j.x) →
    AList.lookup (attachState s js).virtualValues z = AList.lookup s.virtualValues z
  | [], _, _, _ => rfl
  | j :: rest, s, z, h => by
    simp only [List.forall_mem_cons] at h
    simp only [attachState]
    split
    · exact attachState_vv_ne rest s z h.2
    · rename_i hc
      have hNe : j.x ≠ z := fun hEq => h.1 (by simpa using hc) hEq.symm
      rw [attachState_vv_ne rest _ z h.2]
      show AList.lookup ((j.x, j.v) :: AList.erase s.virtualValues j.x) z = _
      rw [alist_lookup_cons_ne hNe, alist_lookup_erase_ne hNe]

theorem mem_jumpXs : ∀ {js : List (JumpSlotG language.operands.Ty Src language.operands.Val)}
    {j : JumpSlotG language.operands.Ty Src language.operands.Val}, j ∈ js → j.x ∈ jumpXs js
  | [], _, h => nomatch h
  | j0 :: rest, j, h => by
    rcases List.mem_cons.mp h with rfl | h'
    · exact List.mem_cons_self
    · exact List.mem_cons_of_mem _ (mem_jumpXs h')

theorem mem_jumpXs_iff {js : List (JumpSlotG language.operands.Ty Src language.operands.Val)}
    {z : PlaceId} : z ∈ jumpXs js ↔ ∃ j ∈ js, j.x = z := by
  constructor
  · intro h
    induction js with
    | nil => simp [jumpXs] at h
    | cons j0 rest ih =>
      simp only [jumpXs, List.mem_cons] at h
      rcases h with h | h
      · exact ⟨j0, List.mem_cons_self, h.symm⟩
      · obtain ⟨j, hj, hx⟩ := ih h
        exact ⟨j, List.mem_cons_of_mem _ hj, hx⟩
  · rintro ⟨j, hj, rfl⟩
    exact mem_jumpXs hj

theorem jumpXs_inj : ∀ {js : List (JumpSlotG language.operands.Ty Src language.operands.Val)}
    {j j' : JumpSlotG language.operands.Ty Src language.operands.Val},
    (jumpXs js).Nodup → j ∈ js → j' ∈ js → j.x = j'.x → j' = j
  | [], _, _, _, h, _, _ => nomatch h
  | j0 :: rest, j, j', hNd, hj, hj', hEq => by
    simp only [jumpXs, List.nodup_cons] at hNd
    rcases List.mem_cons.mp hj with h1 | h1 <;> rcases List.mem_cons.mp hj' with h2 | h2
    · rw [h1, h2]
    · rw [h1] at hEq
      exact absurd (show j0.x ∈ jumpXs rest by rw [hEq]; exact mem_jumpXs h2) hNd.1
    · rw [h2] at hEq
      exact absurd (show j0.x ∈ jumpXs rest by rw [← hEq]; exact mem_jumpXs h1) hNd.1
    · exact jumpXs_inj hNd.2 h1 h2 hEq

theorem attachState_vv_at : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (s : MemoryRegisters language profile) (j : JumpSlotG language.operands.Ty Src language.operands.Val),
    (jumpXs js).Nodup → j ∈ js → language.operands.isCopy j.ty = false →
    AList.lookup (attachState s js).virtualValues j.x = some j.v
  | [], _, _, _, h, _ => nomatch h
  | j0 :: rest, s, j, hNd, hj, hc => by
    simp only [jumpXs, List.nodup_cons] at hNd
    simp only [attachState]
    rcases List.mem_cons.mp hj with rfl | hj'
    · rw [ite_eq_right (by simp [hc])]
      rw [attachState_vv_ne rest _ j.x (fun j' hj' _ hEq => hNd.1 (by rw [hEq]; exact mem_jumpXs hj'))]
      exact alist_lookup_cons_eq
    · exact attachState_vv_at rest _ j hNd.2 hj' hc

theorem ghostRho_some : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (rho : Rho language.operands.Ty lang.literal) (z : PlaceId)
    (sr : Sigma (SSARead language.operands.Ty lang.literal)),
    ghostRho rho js z = some sr → rho z = some sr
  | [], _, _, _, h => h
  | j :: rest, rho, z, sr, h => by
    simp only [ghostRho] at h
    split at h
    · exact ghostRho_some rest rho z sr h
    · have h1 := ghostRho_some rest _ z sr h
      unfold updateRho at h1
      split at h1
      · cases h1
      · exact h1

theorem ghostRho_eq : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (rho : Rho language.operands.Ty lang.literal) (z : PlaceId),
    (∀ j ∈ js, language.operands.isCopy j.ty = false → z ≠ j.x) → ghostRho rho js z = rho z
  | [], _, _, _ => rfl
  | j :: rest, rho, z, h => by
    simp only [List.forall_mem_cons] at h
    simp only [ghostRho]
    split
    · exact ghostRho_eq rest rho z h.2
    · rename_i hc
      rw [ghostRho_eq rest _ z h.2]
      simp [updateRho, h.1 (by simpa using hc)]

theorem rhoJump_ne : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (rho : Rho language.operands.Ty lang.literal) (z : PlaceId),
    z ∉ jumpXs js → rhoJump rho js z = rho z
  | [], _, _, _ => rfl
  | j :: rest, rho, z, h => by
    simp only [jumpXs, List.mem_cons, not_or] at h
    simp only [rhoJump]
    rw [rhoJump_ne rest _ z h.2]
    simp [updateRho, h.1]

theorem rhoJump_at : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (rho : Rho language.operands.Ty lang.literal) (j : JumpSlotG language.operands.Ty Src language.operands.Val),
    (jumpXs js).Nodup → j ∈ js → rhoJump rho js j.x = some ⟨j.ty, .value j.p⟩
  | [], _, _, _, h => nomatch h
  | j0 :: rest, rho, j, hNd, hj => by
    simp only [jumpXs, List.nodup_cons] at hNd
    simp only [rhoJump]
    rcases List.mem_cons.mp hj with rfl | hj'
    · rw [rhoJump_ne rest _ j.x hNd.1]
      simp [updateRho]
    · exact rhoJump_at rest _ j hNd.2 hj'

/-- A capture-jump slot: its source is any `SSARead`, a register or a literal (gap 4). -/
abbrev CaptureSlot (Ty : Type) (Literal : Ty → Type) (Val : Type) :=
  JumpSlotG Ty (SSARead Ty Literal) Val

/-- The capture jump's reads of the carried roots: each source read through
`BIR.registerRead`, so a register is moved if linear and copied otherwise, and a literal is
read as itself. -/
def captureReads (base : Nat)
    (js : List (CaptureSlot language.operands.Ty lang.literal language.operands.Val)) :
    List (Sigma (MemoryRead language.operands.Ty lang.literal)) :=
  js.map fun j => ⟨j.ty, BIR.registerRead (lang := lang) base j.c⟩

theorem captureReads_whole (base : Nat)
    (js : List (CaptureSlot language.operands.Ty lang.literal language.operands.Val)) :
    ReadsWhole (lang := lang) (captureReads (lang := lang) base js) := by
  intro r hr
  obtain ⟨j, -, rfl⟩ := List.mem_map.mp hr
  exact registerRead_whole (lang := lang) base _

/-- **The ghost capture reads.** Each `RegView` capture read is matched by a `Memory` read of
its root (a `.copy` for a `Copy` type, which leaves the state unchanged, and a `.move`
otherwise, which erases the root), and returns the root's value.

A literal source (gap 4) has a `Copy` type (`hLitCopy`: literals exist only for `Copy` types),
so its `Memory` side is a `.copy`, which does not change the state; the `RegView` reads the
literal itself. `virtAgree`'s literal clause makes the two values equal. -/
theorem ghost_jump_reads {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} (site : CFGSite) :
    ∀ (js : List (CaptureSlot language.operands.Ty lang.literal language.operands.Val))
      {rho : Rho language.operands.Ty lang.literal}
      {pend : Pending language.operands.Ty language.operands.Val}
      {g q' qr' : MemoryRegisters language profile} {vals : List language.operands.Val},
      FrameCompat mem ssa g.frame base →
      StateRel mem ssa.regView base rho pend g q' →
      mem.StateWF g → ssa.regView.metaView.StateWF q' →
      (∀ j ∈ js, rho j.x = some ⟨j.ty, j.c⟩) →
      (∀ j ∈ js, ∀ lit, j.c = .literal lit → language.operands.isCopy j.ty = true) →
      (∀ j ∈ js, mem.classAt g.frame j.x = some .virtual ∧ mem.rootType g.frame j.x = some j.ty ∧
        j.x ∈ g.live ∧ j.x ∈ g.initialized ∧ AList.lookup g.virtualValues j.x = some j.v) →
      (jumpXs js).Nodup →
      ssa.regView.metaView.readOperands (captureReads (lang := lang) base js) q' = some (vals, qr') →
      vals = jumpVals js ∧ StateRel mem ssa.regView base (ghostRho rho js) pend (ghostState g js) qr'
  | [], rho, pend, g, q', qr', vals, _, hRel, _, _, _, _, _, _, h => by
    simp only [captureReads, List.map_nil, Memory.readOperands, Option.some.injEq,
      Prod.mk.injEq] at h
    obtain ⟨rfl, rfl⟩ := h
    exact ⟨rfl, hRel⟩
  | j :: rest, rho, pend, g, q', qr', vals, hC, hRel, hWF, hWF', hRho, hLit, hX, hNd, h => by
    simp only [jumpXs, List.nodup_cons] at hNd
    simp only [captureReads, List.map_cons, Memory.readOperands, bind, Option.bind] at h
    cases hr : ssa.regView.metaView.readValue q' (BIR.registerRead (lang := lang) base j.c) with
    | none => simp [hr] at h
    | some pr =>
      obtain ⟨val, s1⟩ := pr
      simp only [hr] at h
      cases ht : ssa.regView.metaView.readOperands (captureReads (lang := lang) base rest) s1 with
      | none => simp only [captureReads] at ht; simp [ht] at h
      | some pr2 =>
        obtain ⟨vt, sEnd⟩ := pr2
        simp only [captureReads] at ht
        simp only [ht, pure, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl⟩ := h
        obtain ⟨hCls, hTy, hLive, hInit, hVal⟩ := hX j List.mem_cons_self
        have hInv : MemMicroInv mem g := hWF.memMicroInv
        have hWF1' : ssa.regView.metaView.StateWF s1 := hWF'.readValue (registerRead_whole base j.c) hr
        have hXRest : ∀ j' ∈ rest, j'.x ≠ j.x := fun j' hj' hEq =>
          hNd.1 (by rw [← hEq]; exact mem_jumpXs hj')
        have ht' : ssa.regView.metaView.readOperands (captureReads (lang := lang) base rest) s1 =
            some (vt, sEnd) := ht
        by_cases hc : language.operands.isCopy j.ty = true
        · have hRen : ReadRenames (language := language) (lang := lang) site rho
              (.copy ⟨⟨j.x, []⟩, .virtual⟩) [] j.c rho :=
            .virtualCopy j.x j.c (hRho j List.mem_cons_self)
          obtain ⟨afterRead, hMemRead, hRel1, -⟩ :=
            readValue_virtual_simulates hForm hC hRel hWF hWF' hRen ⟨hCls, hTy, hLive, hInit, hc⟩ hr
          obtain ⟨-, -, hLoad, hEq⟩ := (Memory.copyRead_iff ..).mp hMemRead
          subst hEq
          rw [virtual_loadValue_eq hCls hTy hLive hInit (hInv.noVirtMoved j.x · hCls), hVal] at hLoad
          cases Option.some.inj hLoad
          obtain ⟨hvt, hRel2⟩ := ghost_jump_reads hForm site rest hC hRel1 hWF hWF1'
            (fun j' hj' => hRho j' (List.mem_cons_of_mem _ hj'))
            (fun j' hj' => hLit j' (List.mem_cons_of_mem _ hj'))
            (fun j' hj' => hX j' (List.mem_cons_of_mem _ hj')) hNd.2 ht'
          refine ⟨by rw [hvt]; rfl, ?_⟩
          simp only [ghostRho, ghostState, ite_eq_left hc]
          exact hRel2
        · have hc' : language.operands.isCopy j.ty = false := by simpa using hc
          -- a linear source is a register: a literal source would be `Copy`
          obtain ⟨cv, hcv⟩ : ∃ cv, j.c = .value cv := by
            cases hcj : j.c with
            | literal lit => exact absurd (hLit j List.mem_cons_self lit hcj) hc
            | value cv => exact ⟨cv, rfl⟩
          have hRho0 := hRho j List.mem_cons_self
          rw [hcv] at hRho0 hr
          have hRen : ReadRenames (language := language) (lang := lang) site rho
              (.move ⟨⟨j.x, []⟩, .virtual⟩) [] (.value cv) (updateRho rho j.x none) :=
            .virtualMove j.x (.value cv) hRho0
          have hReady : VirtualReadReady mem g (ty := j.ty) (.move ⟨⟨j.x, []⟩, .virtual⟩) :=
            ⟨hCls, hTy, hLive, hInit, hc'⟩
          obtain ⟨afterRead, hMemRead, hRel1, -⟩ :=
            readValue_virtual_simulates hForm hC hRel hWF hWF' hRen hReady hr
          rw [virtual_move_read_eq hInv hReady hVal] at hMemRead
          obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hMemRead)
          obtain ⟨hvt, hRel2⟩ := ghost_jump_reads hForm site rest (g := eraseVirtual g j.x) hC hRel1
            (hWF.eraseVirtual j.x) hWF1'
            (fun j' hj' => by
              rw [show updateRho rho j.x none j'.x = rho j'.x by simp [updateRho, hXRest j' hj']]
              exact hRho j' (List.mem_cons_of_mem _ hj'))
            (fun j' hj' => hLit j' (List.mem_cons_of_mem _ hj'))
            (fun j' hj' => by
              obtain ⟨h1, h2, h3, h4, h5⟩ := hX j' (List.mem_cons_of_mem _ hj')
              exact ⟨h1, h2, h3, (cf_mem_erase_of_ne (hXRest j' hj')).mpr h4,
                by rw [show (eraseVirtual g j.x).virtualValues = AList.erase g.virtualValues j.x from rfl,
                  alist_lookup_erase_ne (Ne.symm (hXRest j' hj'))]; exact h5⟩)
            hNd.2 ht'
          refine ⟨by rw [hvt]; rfl, ?_⟩
          simp only [ghostRho, ghostState, ite_eq_right hc]
          exact hRel2

/-- A register-jump slot as a capture slot: its register source is the read `.value c`. -/
def JumpSlot.toCapture (j : JumpSlot language.operands.Ty language.operands.Val) :
    CaptureSlot language.operands.Ty lang.literal language.operands.Val :=
  ⟨j.ty, j.x, .value j.c, j.p, j.v⟩

theorem captureReads_toCapture (base : Nat) :
    ∀ (js : List (JumpSlot language.operands.Ty language.operands.Val)),
      captureReads (lang := lang) base (js.map JumpSlot.toCapture) = jumpReads (lang := lang) base js
  | [] => rfl
  | j :: rest => by
    simp only [captureReads, List.map_map] at *
    simp only [List.map_cons, jumpReads, ← captureReads_toCapture base rest, captureReads, List.map_map]
    rfl

theorem jumpXs_toCapture : ∀ (js : List (JumpSlot language.operands.Ty language.operands.Val)),
    jumpXs (js.map (JumpSlot.toCapture (lang := lang))) = jumpXs js
  | [] => rfl
  | j :: rest => by simp only [List.map_cons, jumpXs, jumpXs_toCapture rest]; rfl

theorem jumpVals_toCapture : ∀ (js : List (JumpSlot language.operands.Ty language.operands.Val)),
    jumpVals (js.map (JumpSlot.toCapture (lang := lang))) = jumpVals js
  | [] => rfl
  | j :: rest => by simp only [List.map_cons, jumpVals, jumpVals_toCapture rest]; rfl

theorem ghostRho_toCapture : ∀ (js : List (JumpSlot language.operands.Ty language.operands.Val))
    (rho : Rho language.operands.Ty lang.literal),
    ghostRho rho (js.map (JumpSlot.toCapture (lang := lang))) = ghostRho rho js
  | [], _ => rfl
  | j :: rest, rho => by
    simp only [List.map_cons, ghostRho]; exact ghostRho_toCapture rest _

theorem ghostState_toCapture : ∀ (js : List (JumpSlot language.operands.Ty language.operands.Val))
    (s : MemoryRegisters language profile),
    ghostState s (js.map (JumpSlot.toCapture (lang := lang))) = ghostState s js
  | [], _ => rfl
  | j :: rest, s => by
    simp only [List.map_cons, ghostState]; exact ghostState_toCapture rest _

/-- **The ghost reads of a register jump**: `ghost_jump_reads` for register sources. -/
theorem ghost_register_reads {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} (site : CFGSite)
    (js : List (JumpSlot language.operands.Ty language.operands.Val))
    {rho : Rho language.operands.Ty lang.literal}
    {pend : Pending language.operands.Ty language.operands.Val}
    {g q' qr' : MemoryRegisters language profile} {vals : List language.operands.Val}
    (hC : FrameCompat mem ssa g.frame base)
    (hRel : StateRel mem ssa.regView base rho pend g q') (hWF : mem.StateWF g) (hWF' : ssa.regView.metaView.StateWF q')
    (hRho : ∀ j ∈ js, rho j.x = some ⟨j.ty, .value j.c⟩)
    (hX : ∀ j ∈ js, mem.classAt g.frame j.x = some .virtual ∧ mem.rootType g.frame j.x = some j.ty ∧
      j.x ∈ g.live ∧ j.x ∈ g.initialized ∧ AList.lookup g.virtualValues j.x = some j.v)
    (hNd : (jumpXs js).Nodup)
    (h : ssa.regView.metaView.readOperands (jumpReads (lang := lang) base js) q' = some (vals, qr')) :
    vals = jumpVals js ∧ StateRel mem ssa.regView base (ghostRho rho js) pend (ghostState g js) qr' := by
  have := ghost_jump_reads hForm site (js.map (JumpSlot.toCapture (lang := lang))) hC hRel hWF hWF'
    (fun j hj => by obtain ⟨j0, hj0, rfl⟩ := List.mem_map.mp hj; exact hRho j0 hj0)
    (fun j hj lit hl => by obtain ⟨j0, hj0, rfl⟩ := List.mem_map.mp hj; cases hl)
    (fun j hj => by obtain ⟨j0, hj0, rfl⟩ := List.mem_map.mp hj; exact hX j0 hj0)
    (by rw [jumpXs_toCapture]; exact hNd) (by rw [captureReads_toCapture]; exact h)
  rwa [jumpVals_toCapture, ghostRho_toCapture, ghostState_toCapture] at this


/-- **Attaching the roots to their parameter registers.** With the parameter registers in
`pending` (in slot order), each root is re-pointed to its register: a `Copy` root keeps its
`Memory` value (`StateRel.repoint_copy`), and a moved linear root is re-written with the
value its ghost move took out (`virtual_param_from_pending`). -/
theorem attach_jump {mem : Memory lang profile} {rv : SpikeRegView lang profile} {base : Nat}
    {tail : Pending language.operands.Ty language.operands.Val} :
    ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
      {rho : Rho language.operands.Ty lang.literal}
      {s qn' : MemoryRegisters language profile},
      StateRel mem rv base rho (jumpPend js ++ tail) s qn' →
      mem.StateWF s →
      (∀ j ∈ js, mem.classAt s.frame j.x = some .virtual ∧ mem.rootType s.frame j.x = some j.ty ∧
        j.x ∈ s.live ∧
        (language.operands.isCopy j.ty = true → AList.lookup s.virtualValues j.x = some j.v) ∧
        (language.operands.isCopy j.ty = false → j.x ∉ s.initialized)) →
      (jumpXs js).Nodup →
      StateRel mem rv base (rhoJump rho js) tail (attachState s js) qn'
  | [], rho, s, qn', hRel, _, _, _ => hRel
  | j :: rest, rho, s, qn', hRel, hWF, hX, hNd => by
    simp only [jumpXs, List.nodup_cons] at hNd
    have hXRest : ∀ j' ∈ rest, j'.x ≠ j.x := fun j' hj' hEq =>
      hNd.1 (by rw [← hEq]; exact mem_jumpXs hj')
    obtain ⟨hCls, hTy, hLive, hCopyV, hLinI⟩ := hX j List.mem_cons_self
    simp only [rhoJump, attachState]
    by_cases hc : language.operands.isCopy j.ty = true
    · rw [ite_eq_left hc]
      have hRel1 := StateRel.repoint_copy (rest := jumpPend rest ++ tail) hRel hTy hc (hCopyV hc)
      exact attach_jump rest hRel1 hWF (fun j' hj' => hX j' (List.mem_cons_of_mem _ hj')) hNd.2
    · have hc' : language.operands.isCopy j.ty = false := by simpa using hc
      rw [ite_eq_right hc]
      obtain ⟨hWr1, hRel1⟩ := virtual_param_from_pending (rest := jumpPend rest ++ tail) hRel hWF hCls
        hTy hLive (fun h => absurd h (hLinI hc')) 0
      refine attach_jump rest (s := attachOne s j.x j.v) hRel1 (hWF.writes hWr1) (fun j' hj' => ?_)
        hNd.2
      obtain ⟨h1, h2, h3, h4, h5⟩ := hX j' (List.mem_cons_of_mem _ hj')
      have hNe : j.x ≠ j'.x := Ne.symm (hXRest j' hj')
      refine ⟨h1, h2, h3, fun hc2 => ?_, fun hc2 hIn => ?_⟩
      · show AList.lookup ((j.x, j.v) :: AList.erase s.virtualValues j.x) j'.x = _
        rw [alist_lookup_cons_ne hNe, alist_lookup_erase_ne hNe]; exact h4 hc2
      · have hIn' : j'.x ∈ (if s.initialized.contains j.x then s.initialized
            else j.x :: s.initialized) := hIn
        split at hIn'
        · exact h5 hc2 hIn'
        · rcases List.mem_cons.mp hIn' with hEq | hIn''
          · exact hNe hEq.symm
          · exact h5 hc2 hIn''

theorem jumpParams_eq (base : Nat) : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val)),
    (jumpPend js).map (fun e => (⟨e.1, BIR.register base e.2.1⟩ : Sigma (MemoryPlace _))) =
      jumpParams base js
  | [] => rfl
  | j :: rest => by simp [jumpPend, jumpParams, jumpParams_eq base rest]

theorem jumpVals_eq : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val)),
    (jumpPend js).map (fun e => e.2.2) = jumpVals js
  | [] => rfl
  | j :: rest => by simp [jumpPend, jumpVals, jumpVals_eq rest]

theorem mem_jumpPend : ∀ {js : List (JumpSlotG language.operands.Ty Src language.operands.Val)}
    {e : Sigma fun ty : language.operands.Ty => SSAValue language.operands.Ty ty × language.operands.Val},
    e ∈ jumpPend js → ∃ j ∈ js, e = ⟨j.ty, j.p, j.v⟩
  | [], _, h => nomatch h
  | j :: rest, e, h => by
    rcases List.mem_cons.mp h with rfl | h'
    · exact ⟨j, List.mem_cons_self, rfl⟩
    · obtain ⟨j', hj', rfl⟩ := mem_jumpPend h'
      exact ⟨j', List.mem_cons_of_mem _ hj', rfl⟩

theorem jumpPend_ids : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val)),
    (jumpPend js).map (fun e => e.2.1.id) = js.map (fun j => j.p.id)
  | [] => rfl
  | j :: rest => by simp [jumpPend, jumpPend_ids rest]

theorem jumpReads_types : ∀ (base : Nat) (js : List (JumpSlot language.operands.Ty language.operands.Val)),
    (jumpReads (lang := lang) base js).map Sigma.fst = (jumpParams base js).map Sigma.fst
  | _, [] => rfl
  | base, j :: rest => by simp [jumpReads, jumpParams, jumpReads_types base rest]

/-- The parameter registers are fresh for the restricted ghost `rho`: an initialized virtual
root aliased to a parameter register would be a re-pointed parameter root (the corrected
side condition), and those are aliased to their capture registers. -/
theorem jump_params_fresh {mem : Memory lang profile}
    {rho : Rho language.operands.Ty lang.literal} {n : MemoryRegisters language profile}
    (js : List (JumpSlot language.operands.Ty language.operands.Val))
    (hNodupN : n.initialized.Nodup)
    (hRho : ∀ j ∈ js, rho j.x = some ⟨j.ty, .value j.c⟩)
    (hPC : ∀ j ∈ js, ∀ j' ∈ js, j'.c.id ≠ j.p.id)
    (hPFresh : ∀ j ∈ js, ∀ z ∈ n.initialized, mem.classAt n.frame z = some .virtual →
      ∀ tz (r : SSAValue language.operands.Ty tz), rho z = some ⟨tz, .value r⟩ → r.id = j.p.id →
        z ∈ jumpXs js) :
    ∀ j ∈ js, ∀ z sr, rhoLive mem (ghostState n js).frame (ghostState n js).initialized
        (ghostRho rho js) z = some sr →
      match sr.2 with | .value v => v.id ≠ j.p.id | .literal _ => True := by
  intro j hj z sr hZ
  obtain ⟨hZC, hZI, hZR⟩ := rhoLive_some hZ
  obtain ⟨tz, srz⟩ := sr
  cases srz with
  | literal _ => trivial
  | value r =>
    intro hId
    have hZR0 := ghostRho_some js rho z _ hZR
    have hZn := ((ghostState_init js n hNodupN z).mp hZI).1
    have hZX := hPFresh j hj z hZn ((ghostState_frame js n).1 ▸ hZC) tz r hZR0 hId
    obtain ⟨jz, hjz, rfl⟩ := mem_jumpXs_iff.mp hZX
    have hE : (⟨tz, .value r⟩ : Sigma (SSARead language.operands.Ty lang.literal)) =
        ⟨jz.ty, .value jz.c⟩ := Option.some.inj (hZR0.symm.trans (hRho jz hjz))
    cases hE
    exact hPC j hj jz hjz hId


/-- **Transport back from the ghost end state.** Erasing the moved linear roots and
re-attaching them with their own values gives back the original `Memory` state, up to the
`initialized` order and the `virtualValues` table, which `StateRel` reads only pointwise. -/
theorem ghost_attach_back {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    {rho : Rho language.operands.Ty lang.literal}
    {pend : Pending language.operands.Ty language.operands.Val}
    {n qn' : MemoryRegisters language profile}
    (hRelA : StateRel mem rv base rho pend (attachState (ghostState n js) js) qn')
    (hWF : mem.StateWF n) (hXNodup : (jumpXs js).Nodup)
    (hXI : ∀ j ∈ js, j.x ∈ n.initialized)
    (hVals : ∀ j ∈ js, AList.lookup n.virtualValues j.x = some j.v) :
    StateRel mem rv base rho pend n qn' := by
  have hGInit := ghostState_init js n hWF.current.initNodup
  have hShape : attachState (ghostState n js) js = { n with
      initialized := (attachState (ghostState n js) js).initialized,
      virtualValues := (attachState (ghostState n js) js).virtualValues } :=
    (attachState_shape js _).trans (by rw [ghostState_shape js n])
  have hBack : ∀ t : MemoryRegisters language profile,
      t = { n with initialized := t.initialized, virtualValues := t.virtualValues } →
      { t with initialized := n.initialized, virtualValues := n.virtualValues } = n := by
    intro t ht; rw [ht]
  have hRelN := hRelA.mem_congr n.initialized n.virtualValues
    (fun p => by
      rw [attachState_init js _ p, hGInit p]
      constructor
      · intro hp
        by_cases h : ∃ j ∈ js, language.operands.isCopy j.ty = false ∧ p = j.x
        · exact Or.inr h
        · exact Or.inl ⟨hp, fun j hj hc hEq => h ⟨j, hj, hc, hEq⟩⟩
      · rintro (⟨hp, -⟩ | ⟨j, hj, -, rfl⟩)
        · exact hp
        · exact hXI j hj)
    (fun p => by
      by_cases h : ∃ j ∈ js, language.operands.isCopy j.ty = false ∧ p = j.x
      · obtain ⟨j, hj, hc, rfl⟩ := h
        rw [attachState_vv_at js _ j hXNodup hj hc, hVals j hj]
      · have h' : ∀ j ∈ js, language.operands.isCopy j.ty = false → p ≠ j.x :=
          fun j hj hc hEq => h ⟨j, hj, hc, hEq⟩
        rw [attachState_vv_ne js _ p h', ghostState_vv js n p h'])
  rw [hBack _ hShape] at hRelN
  exact hRelN

/-- **Edge step 3 (the register jump) simulates a `Memory` stutter.** At the register jump
of the split block (after the `Memory` edge `Transfer` of step 2, so `Memory` is already at
the target), each virtual parameter root `x` is aliased to its capture register `c`. If the
`RegView` jumps to the target block, whose parameters are the parameter registers `p`, then
`StateRel` holds with `Memory` unchanged and `rho'` re-pointing each `x` to `p` and agreeing
with `rho` at every other initialized virtual root.

Side conditions (the corrected step-3 condition): the parameter registers are typed virtual
registers, pairwise distinct, distinct from the capture registers, and every initialized
virtual root that `rho` maps to a parameter register is the parameter re-pointed to it.
Stale entries at other roots are dropped first, so they need no condition. -/
theorem register_jump_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {n n' n'' : MemoryRegisters language profile} {T : BlockId} {blkT : MemoryBlock lang}
    (site : CFGSite)
    (js : List (JumpSlot language.operands.Ty language.operands.Val))
    (hCompat : FrameCompat mem ssa n.frame base)
    (hRel : StateRel mem ssa.regView base rho [] n n')
    (hWF : mem.StateWF n) (hWF' : ssa.regView.metaView.StateWF n')
    (hRho : ∀ j ∈ js, rho j.x = some ⟨j.ty, .value j.c⟩)
    (hX : ∀ j ∈ js, mem.classAt n.frame j.x = some .virtual ∧ mem.rootType n.frame j.x = some j.ty ∧
      j.x ∈ n.live ∧ j.x ∈ n.initialized)
    (hXNodup : (jumpXs js).Nodup)
    (hVals : ∀ j ∈ js, AList.lookup n.virtualValues j.x = some j.v)
    (hPVirt : ∀ j ∈ js, ssa.regView.metaView.classAt n.frame ⟨base + j.p.id⟩ = some .virtual)
    (hPNodup : (js.map fun j => j.p.id).Nodup)
    (hPC : ∀ j ∈ js, ∀ j' ∈ js, j'.c.id ≠ j.p.id)
    (hPFresh : ∀ j ∈ js, ∀ z ∈ n.initialized, mem.classAt n.frame z = some .virtual →
      ∀ tz (r : SSAValue language.operands.Ty tz), rho z = some ⟨tz, .value r⟩ → r.id = j.p.id →
        z ∈ jumpXs js)
    (hJump : ssa.regView.metaView.Transfer ⟨T, jumpReads (lang := lang) base js⟩ n' n'' false)
    (hBlockT : ssa.regView.metaView.blockAt { n' with block := T } = some blkT)
    (hParamsT : blkT.params = jumpParams base js) :
    ∃ rho' : Rho language.operands.Ty lang.literal,
      StateRel mem ssa.regView base rho' [] n n'' ∧
      (∀ j ∈ js, rho' j.x = some ⟨j.ty, .value j.p⟩) ∧
      (∀ z, mem.classAt n.frame z = some .virtual → z ∈ n.initialized → z ∉ jumpXs js →
        rho' z = rho z) := by
  obtain ⟨vals, afterRead', blk, hRead', hBlk, -, hParam⟩ := hJump
  have hF' : afterRead'.frame = n'.frame := readOperands_frame hRead'
  -- the ghost reads
  obtain ⟨rfl, hRelG⟩ := ghost_register_reads hForm site js hCompat hRel hWF hWF' hRho
    (fun j hj => ⟨(hX j hj).1, (hX j hj).2.1, (hX j hj).2.2.1, (hX j hj).2.2.2, hVals j hj⟩)
    hXNodup hRead'
  let g := ghostState n js
  have hGF : g.frame = n.frame := (ghostState_frame js n).1
  have hGL : g.live = n.live := (ghostState_frame js n).2
  have hGInit := ghostState_init js n hWF.current.initNodup
  -- drop stale aliases, then write the parameter registers
  have hRelL := (hRelG.restrict_live).reg_at_point T 0
  rw [hBlockT] at hBlk
  cases Option.some.inj hBlk
  have hWP : ssa.regView.metaView.WriteParams
      ((jumpPend js).map fun e => ⟨e.1, BIR.register base e.2.1⟩)
      ((jumpPend js).map fun e => e.2.2)
      { afterRead' with block := T, instruction := 0 } n'' false := by
    rw [jumpParams_eq, jumpVals_eq, ← hParamsT]; exact hParam
  have hCompatG : FrameCompat mem ssa g.frame base := hGF ▸ hCompat
  have hRelW := writeParams_pending_registers hCompatG (jumpPend js) hRelL
    (hWF'.readOperands (jumpReads_whole base js) hRead').1.congr
    (fun e he => by
      obtain ⟨j, hj, rfl⟩ := mem_jumpPend he
      rw [hGF]; exact hPVirt j hj)
    (fun e he z sr hZ => by
      obtain ⟨j, hj, rfl⟩ := mem_jumpPend he
      exact jump_params_fresh js hWF.current.initNodup hRho hPC hPFresh j hj z sr hZ)
    (fun _ _ _ h => nomatch h)
    (by rw [jumpPend_ids]; exact hPNodup) hWP
  rw [List.nil_append, ← List.append_nil (jumpPend js)] at hRelW
  -- attach every root to its parameter register
  have hRelA := attach_jump js hRelW (hWF.ghostState js) (fun j hj => by
      obtain ⟨hCls, hTy, hLive, hInit⟩ := hX j hj
      refine ⟨hGF ▸ hCls, hGF ▸ hTy, hGL ▸ hLive, fun hc => ?_, fun hc hIn => ?_⟩
      · rw [ghostState_vv js n j.x (fun j' hj' hc' hEq => by
          rw [jumpXs_inj hXNodup hj hj' hEq] at hc'; rw [hc'] at hc; cases hc)]
        exact hVals j hj
      · exact ((hGInit j.x).mp hIn).2 j hj hc rfl)
    hXNodup
  -- transport the ghost end state back to `n`
  have hRelN := ghost_attach_back js hRelA hWF hXNodup
    (fun j hj => (hX j hj).2.2.2) hVals
  refine ⟨_, hRelN, fun j hj => rhoJump_at js _ j hXNodup hj, fun z hzC hzI hzX => ?_⟩
  have hNe : ∀ j ∈ js, language.operands.isCopy j.ty = false → z ≠ j.x :=
    fun j hj _ hEq => hzX (hEq ▸ mem_jumpXs hj)
  rw [rhoJump_ne js _ z hzX, rhoLive_eq (hGF ▸ hzC) ((hGInit z).mpr ⟨hzI, hNe⟩),
    ghostRho_eq js rho z hNe]

/-- **Ghost capture-read progress.** Each carried root's source holds the root's value: a
register by `virtAgree`'s register clause, a literal by its literal clause. So the capture
jump's reads succeed and return the slot values. -/
theorem ghost_jump_reads_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} (site : CFGSite) :
    ∀ (js : List (CaptureSlot language.operands.Ty lang.literal language.operands.Val))
      {rho : Rho language.operands.Ty lang.literal}
      {pend : Pending language.operands.Ty language.operands.Val}
      {g q' : MemoryRegisters language profile},
      FrameCompat mem ssa g.frame base →
      StateRel mem ssa.regView base rho pend g q' →
      mem.StateWF g → ssa.regView.metaView.StateWF q' →
      (∀ j ∈ js, rho j.x = some ⟨j.ty, j.c⟩) →
      (∀ j ∈ js, ∀ lit, j.c = .literal lit → language.operands.isCopy j.ty = true) →
      (∀ j ∈ js, mem.classAt g.frame j.x = some .virtual ∧ mem.rootType g.frame j.x = some j.ty ∧
        j.x ∈ g.live ∧ j.x ∈ g.initialized ∧ AList.lookup g.virtualValues j.x = some j.v) →
      (jumpXs js).Nodup →
      ∃ qr', ssa.regView.metaView.readOperands (captureReads (lang := lang) base js) q' = some (jumpVals js, qr')
  | [], _, _, _, q', _, _, _, _, _, _, _, _ => ⟨q', rfl⟩
  | j :: rest, rho, pend, g, q', hC, hRel, hWF, hWF', hRho, hLit, hX, hNd => by
    obtain ⟨hCls, hTy, hLive, hInit, hVal⟩ := hX j List.mem_cons_self
    obtain ⟨sr, hRhoX, hMatch⟩ := hRel.virtAgree j.x j.ty hCls hTy hInit
      (fun _ h => by rw [hRho j List.mem_cons_self] at h; cases h)
    rw [hRho j List.mem_cons_self] at hRhoX
    cases Option.some.inj hRhoX
    have hr : ∃ s1', ssa.regView.metaView.readValue q' (BIR.registerRead (lang := lang) base j.c) =
        some (j.v, s1') := by
      revert hMatch
      cases j.c with
      | literal lit =>
        intro hM
        have hL : language.literal j.ty lit.encoding = some j.v := (virtAgree_literal_eq hM).symm.trans hVal
        refine ⟨q', ?_⟩
        simp only [BIR.registerRead, Memory.readValue, bind, Option.bind, pure, hL]
      | value v =>
        rintro ⟨hCTy, hCLive, hCInit, hCVal⟩
        exact readValue_register_progress hForm hC hRel hWF' hCTy hCLive hCInit (hCVal.trans hVal)
    obtain ⟨s1', hr⟩ := hr
    have hRead1 : ssa.regView.metaView.readOperands (captureReads (lang := lang) base [j]) q' =
        some ([j.v], s1') := by
      simp [captureReads, Memory.readOperands, hr]
    obtain ⟨-, hRel1⟩ := ghost_jump_reads hForm site [j] hC hRel hWF hWF' (fun j' hj' => by
        rw [List.mem_singleton.mp hj']; exact hRho j List.mem_cons_self)
      (fun j' hj' => by rw [List.mem_singleton.mp hj']; exact hLit j List.mem_cons_self)
      (fun j' hj' => by rw [List.mem_singleton.mp hj']; exact hX j List.mem_cons_self)
      (by simp [jumpXs]) hRead1
    simp only [jumpXs, List.nodup_cons] at hNd
    have hXRest : ∀ j' ∈ rest, ∀ j0 ∈ [j], language.operands.isCopy j0.ty = false → j'.x ≠ j0.x :=
      fun j' hj' j0 hj0 _ hEq => by
        rw [List.mem_singleton.mp hj0] at hEq
        exact hNd.1 (by rw [← hEq]; exact mem_jumpXs hj')
    have hGF := ghostState_frame [j] g
    obtain ⟨qr', ht⟩ := ghost_jump_reads_progress hForm site rest (g := ghostState g [j])
      (hGF.1 ▸ hC) hRel1 (hWF.ghostState [j]) (hWF'.readOperands (captureReads_whole base [j]) hRead1).1
      (fun j' hj' => by
        rw [ghostRho_eq [j] rho j'.x (hXRest j' hj')]
        exact hRho j' (List.mem_cons_of_mem _ hj'))
      (fun j' hj' => hLit j' (List.mem_cons_of_mem _ hj'))
      (fun j' hj' => by
        obtain ⟨h1, h2, h3, h4, h5⟩ := hX j' (List.mem_cons_of_mem _ hj')
        refine ⟨hGF.1 ▸ h1, hGF.1 ▸ h2, hGF.2 ▸ h3,
          (ghostState_init [j] g hWF.current.initNodup j'.x).mpr ⟨h4, hXRest j' hj'⟩, ?_⟩
        rw [ghostState_vv [j] g j'.x (hXRest j' hj')]; exact h5)
      hNd.2
    refine ⟨qr', ?_⟩
    simp only [captureReads] at ht
    simp only [captureReads, List.map_cons, jumpVals, Memory.readOperands, bind, Option.bind, hr, ht,
      pure]

/-- `ghost_jump_reads_progress` for register sources. -/
theorem ghost_register_reads_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} (site : CFGSite)
    (js : List (JumpSlot language.operands.Ty language.operands.Val))
    {rho : Rho language.operands.Ty lang.literal}
    {pend : Pending language.operands.Ty language.operands.Val}
    {g q' : MemoryRegisters language profile}
    (hC : FrameCompat mem ssa g.frame base)
    (hRel : StateRel mem ssa.regView base rho pend g q') (hWF : mem.StateWF g) (hWF' : ssa.regView.metaView.StateWF q')
    (hRho : ∀ j ∈ js, rho j.x = some ⟨j.ty, .value j.c⟩)
    (hX : ∀ j ∈ js, mem.classAt g.frame j.x = some .virtual ∧ mem.rootType g.frame j.x = some j.ty ∧
      j.x ∈ g.live ∧ j.x ∈ g.initialized ∧ AList.lookup g.virtualValues j.x = some j.v)
    (hNd : (jumpXs js).Nodup) :
    ∃ qr', ssa.regView.metaView.readOperands (jumpReads (lang := lang) base js) q' = some (jumpVals js, qr') := by
  have := ghost_jump_reads_progress hForm site (js.map (JumpSlot.toCapture (lang := lang))) hC hRel hWF hWF'
    (fun j hj => by obtain ⟨j0, hj0, rfl⟩ := List.mem_map.mp hj; exact hRho j0 hj0)
    (fun j hj lit hl => by obtain ⟨j0, hj0, rfl⟩ := List.mem_map.mp hj; cases hl)
    (fun j hj => by obtain ⟨j0, hj0, rfl⟩ := List.mem_map.mp hj; exact hX j0 hj0)
    (by rw [jumpXs_toCapture]; exact hNd)
  rwa [captureReads_toCapture, jumpVals_toCapture] at this


/-- The parameter registers of the slots, as `Sigma` registers. -/
def jumpRegs : List (JumpSlotG language.operands.Ty Src language.operands.Val) →
    List (Sigma (SSAValue language.operands.Ty))
  | [] => []
  | j :: rest => ⟨j.ty, j.p⟩ :: jumpRegs rest

theorem jumpRegs_params (base : Nat) : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val)),
    (jumpRegs js).map (fun c => (⟨c.1, BIR.register base c.2⟩ : Sigma (MemoryPlace _))) =
      jumpParams base js
  | [] => rfl
  | j :: rest => by simp [jumpRegs, jumpParams, jumpRegs_params base rest]

theorem mem_jumpRegs : ∀ {js : List (JumpSlotG language.operands.Ty Src language.operands.Val)}
    {c : Sigma (SSAValue language.operands.Ty)}, c ∈ jumpRegs js → ∃ j ∈ js, c = ⟨j.ty, j.p⟩
  | [], _, h => nomatch h
  | j :: rest, c, h => by
    rcases List.mem_cons.mp h with rfl | h'
    · exact ⟨j, List.mem_cons_self, rfl⟩
    · obtain ⟨j', hj', rfl⟩ := mem_jumpRegs h'
      exact ⟨j', List.mem_cons_of_mem _ hj', rfl⟩

theorem jumpRegs_ids : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val)),
    (jumpRegs js).map (fun c => c.2.id) = js.map (fun j => j.p.id)
  | [] => rfl
  | j :: rest => by simp [jumpRegs, jumpRegs_ids rest]

theorem jumpRegs_length : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val)),
    (jumpRegs js).length = (jumpVals js).length
  | [] => rfl
  | j :: rest => by simp [jumpRegs, jumpVals, jumpRegs_length rest]

/-- **Edge step 3 progress.** Under the step-3 side conditions (with the parameter registers
typed by the register view), the `RegView` takes the register jump. -/
theorem register_jump_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {n n' : MemoryRegisters language profile} {T : BlockId} {blkT : MemoryBlock lang}
    (site : CFGSite)
    (js : List (JumpSlot language.operands.Ty language.operands.Val))
    (hCompat : FrameCompat mem ssa n.frame base)
    (hRel : StateRel mem ssa.regView base rho [] n n')
    (hWF : mem.StateWF n) (hWF' : ssa.regView.metaView.StateWF n')
    (hRho : ∀ j ∈ js, rho j.x = some ⟨j.ty, .value j.c⟩)
    (hX : ∀ j ∈ js, mem.classAt n.frame j.x = some .virtual ∧ mem.rootType n.frame j.x = some j.ty ∧
      j.x ∈ n.live ∧ j.x ∈ n.initialized)
    (hXNodup : (jumpXs js).Nodup)
    (hVals : ∀ j ∈ js, AList.lookup n.virtualValues j.x = some j.v)
    (hPTy : ∀ j ∈ js, ssa.regView.metaView.rootType n.frame ⟨base + j.p.id⟩ = some j.ty)
    (hPNodup : (js.map fun j => j.p.id).Nodup)
    (hPC : ∀ j ∈ js, ∀ j' ∈ js, j'.c.id ≠ j.p.id)
    (hPFresh : ∀ j ∈ js, ∀ z ∈ n.initialized, mem.classAt n.frame z = some .virtual →
      ∀ tz (r : SSAValue language.operands.Ty tz), rho z = some ⟨tz, .value r⟩ → r.id = j.p.id →
        z ∈ jumpXs js)
    (hBlockT : ssa.regView.metaView.blockAt { n' with block := T } = some blkT)
    (hParamsT : blkT.params = jumpParams base js) :
    ∃ n'', ssa.regView.metaView.Transfer ⟨T, jumpReads (lang := lang) base js⟩ n' n'' false := by
  have hXV := fun j hj => (⟨(hX j hj).1, (hX j hj).2.1, (hX j hj).2.2.1, (hX j hj).2.2.2,
    hVals j hj⟩ : _ ∧ _ ∧ _ ∧ _ ∧ _)
  obtain ⟨qr', hRead'⟩ := ghost_register_reads_progress hForm site js hCompat hRel hWF hWF' hRho hXV hXNodup
  obtain ⟨-, hRelG⟩ := ghost_register_reads hForm site js hCompat hRel hWF hWF' hRho hXV hXNodup hRead'
  have hGF := ghostState_frame js n
  have hRelL := (hRelG.restrict_live).reg_at_point T 0
  obtain ⟨n'', hWP⟩ := writeParams_registers_progress hForm (hGF.1 ▸ hCompat) (jumpRegs js) (jumpVals js)
    hRelL (hWF'.readOperands (jumpReads_whole base js) hRead').1.congr (jumpRegs_length js)
    (fun c hc => by obtain ⟨j, hj, rfl⟩ := mem_jumpRegs hc; rw [hGF.1]; exact hPTy j hj)
    (fun c hc z sr hZ => by
      obtain ⟨j, hj, rfl⟩ := mem_jumpRegs hc
      exact jump_params_fresh js hWF.current.initNodup hRho hPC hPFresh j hj z sr hZ)
    (fun _ _ _ h => nomatch h)
    (by rw [jumpRegs_ids]; exact hPNodup)
  refine ⟨n'', jumpVals js, qr', blkT, hRead', hBlockT, ?_, ?_⟩
  · rw [hParamsT, jumpReads_types]
  · show ssa.regView.metaView.WriteParams blkT.params (jumpVals js) _ n'' false
    rw [hParamsT, ← jumpRegs_params]; exact hWP

/-! ## The whole mixed edge: capture split, `transfer`, register jump

Composing the three edge steps: from a checkpoint `R` at the source terminator, a `Memory`
edge `Transfer` is matched by the `RegView` split-block run, and `R` holds again at the
target. First, the `Memory` facts the register jump needs about the virtual parameters
after the `Memory` parameter writes. -/

theorem replaceLocal_eq {table t : AList PlaceId language.operands.Val} {ty : language.operands.Ty}
    {place : Place language.operands.Ty ty} {v : language.operands.Val}
    (h : Memory.replaceLocal (language := language) table place v = some t) :
    ∃ stored, t = (place.root, stored) :: AList.erase table place.root ∧
      (place.path = [] → stored = v) := by
  unfold Memory.replaceLocal at h
  simp only [bind, Option.bind, pure] at h
  split at h
  · rename_i hp
    refine ⟨v, (Option.some.inj h).symm, fun _ => rfl⟩
  · rename_i hp
    split at h
    · cases h
    · dsimp only at h
      split at h
      · cases h
      · rename_i stored _
        exact ⟨stored, (Option.some.inj h).symm, fun h0 => absurd (by simp [h0]) hp⟩

/-- What a `Memory` write does to liveness, initialization and the virtual values. -/
theorem writeValue_facts {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {ty : language.operands.Ty} (pl : Place language.operands.Ty ty) (st : StorageClass)
    {val : language.operands.Val} {ceiling : Nat}
    (h : memory.writeValue s ⟨pl, st⟩ val ceiling = some n) :
    n.live = s.live ∧ (∀ y, y ∈ n.initialized ↔ y = pl.root ∨ y ∈ s.initialized) ∧
    (∀ y, y ≠ pl.root → AList.lookup n.virtualValues y = AList.lookup s.virtualValues y) ∧
    (st = .virtual → pl.path = [] → AList.lookup n.virtualValues pl.root = some val) := by
  refine ⟨(Memory.writeValue_layout h).1, ?_⟩
  unfold Memory.writeValue at h
  dsimp only at h
  by_cases hG : (!s.live.contains pl.root || !memory.mayInitialize s ⟨pl, st⟩ ceiling) = true
  · simp only [hG, ↓reduceIte] at h; cases h
  have hG' := Bool.eq_false_iff.mpr hG
  simp only [hG', Bool.false_eq_true, ↓reduceIte] at h
  cases hA : memory.authorizeWrite s ⟨pl, st⟩ ceiling with
  | none => rw [hA] at h; cases h
  | some owners =>
    rw [hA] at h
    simp only [bind, Option.bind] at h
    generalize hMdef : Memory.markWritten s ⟨pl, st⟩ owners = M at h
    have hMV : M.virtualValues = s.virtualValues := by rw [← hMdef]; rfl
    have hMI : ∀ y, y ∈ M.initialized ↔ y = pl.root ∨ y ∈ s.initialized := by
      intro y; rw [← hMdef]
      show y ∈ (if s.initialized.contains pl.root then s.initialized else pl.root :: s.initialized) ↔ _
      split
      · rename_i hc
        exact ⟨Or.inr, fun h => h.elim (fun e => e ▸ List.contains_iff_mem.mp hc) id⟩
      · simp
    cases st with
    | virtual =>
      dsimp only at h
      cases hR : Memory.replaceLocal (language := language) M.virtualValues pl val with
      | none => rw [hR] at h; cases h
      | some t =>
        rw [hR] at h
        simp only [pure, Option.some.injEq] at h
        subst h
        obtain ⟨stored, rfl, hSt⟩ := replaceLocal_eq hR
        refine ⟨hMI, fun y hy => ?_, fun _ hp => ?_⟩
        · show AList.lookup ((pl.root, stored) :: AList.erase M.virtualValues pl.root) y = _
          rw [alist_lookup_cons_ne (Ne.symm hy), alist_lookup_erase_ne (Ne.symm hy), hMV]
        · show AList.lookup ((pl.root, stored) :: AList.erase M.virtualValues pl.root) pl.root = _
          rw [alist_lookup_cons_eq, hSt hp]
    | materialized =>
      dsimp only at h
      split at h
      · cases hR : Memory.replaceLocal (language := language) M.zeroValues pl val with
        | none => rw [hR] at h; cases h
        | some t =>
          rw [hR] at h
          simp only [pure, Option.some.injEq] at h
          subst h
          exact ⟨hMI, fun y _ => by rw [← hMV], fun h => nomatch h⟩
      · cases hRg : memory.rangeAt M pl with
        | none => rw [hRg] at h; cases h
        | some range =>
          rw [hRg] at h
          simp only at h
          cases hRu : Memory.byteRuns (language := language) profile.memoryTarget ty val with
          | none => rw [hRu] at h; cases h
          | some runs =>
            rw [hRu] at h
            simp only at h
            cases hSt : Memory.storeRuns profile.memoryTarget ceiling range runs M.bytes with
            | none => rw [hSt] at h; cases h
            | some bytes =>
              rw [hSt] at h
              simp only [pure, Option.some.injEq] at h
              subst h
              exact ⟨hMI, fun y _ => by rw [← hMV], fun h => nomatch h⟩

/-- What a `Memory` begin does to liveness, initialization and the virtual values. -/
theorem begins_facts {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {r : PlaceId} {ceiling : Nat} (h : memory.Begins s r n ceiling) :
    n.initialized = s.initialized ∧ n.virtualValues = s.virtualValues ∧
    (∀ y, y ∈ s.live → y ∈ n.live) ∧ r ∈ n.live := by
  obtain ⟨-, hCase⟩ := h
  rcases hCase with ⟨_, rfl⟩ | ⟨_, layout, _, hSz⟩
  · exact ⟨rfl, rfl, fun y hy => List.mem_cons_of_mem _ hy, List.mem_cons_self⟩
  · rcases hSz with ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩
    · exact ⟨rfl, rfl, fun y hy => List.mem_cons_of_mem _ hy, List.mem_cons_self⟩
    · exact ⟨rfl, rfl, fun y hy => List.mem_cons_of_mem _ hy, List.mem_cons_self⟩

/-- One parameter write (begin if not live, then write). -/
theorem param_write_facts {memory : Memory lang profile} {s started stored : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : MemoryPlace language.operands.Ty ty}
    {val : language.operands.Val} {ceiling : Nat}
    (hBeg : if s.live.contains place.logical.root then started = s
      else memory.Begins s place.logical.root started ceiling)
    (hWr : memory.Writes started place val stored ceiling) :
    (∀ y, y ∈ s.live → y ∈ stored.live) ∧ place.logical.root ∈ stored.live ∧
    (∀ y, y ∈ stored.initialized ↔ y = place.logical.root ∨ y ∈ s.initialized) ∧
    (∀ y, y ≠ place.logical.root →
      AList.lookup stored.virtualValues y = AList.lookup s.virtualValues y) ∧
    (place.storage = .virtual → place.logical.path = [] →
      AList.lookup stored.virtualValues place.logical.root = some val) := by
  have hB : started.initialized = s.initialized ∧ started.virtualValues = s.virtualValues ∧
      (∀ y, y ∈ s.live → y ∈ started.live) ∧ place.logical.root ∈ started.live := by
    split at hBeg
    · rename_i hc; subst hBeg; exact ⟨rfl, rfl, fun _ h => h, List.contains_iff_mem.mp hc⟩
    · exact begins_facts hBeg
  obtain ⟨hBI, hBV, hBL, hBR⟩ := hB
  obtain ⟨pl, st⟩ := place
  obtain ⟨hL, hI, hV, hVR⟩ := writeValue_facts pl st hWr.2.2.1
  refine ⟨fun y hy => hL ▸ hBL y hy, hL ▸ hBR, fun y => ?_, fun y hy => ?_, hVR⟩
  · rw [hI y, hBI]
  · rw [hV y hy, hBV]

theorem writeParams_other_facts {memory : Memory lang profile} {ceiling : Nat} (x : PlaceId) :
    ∀ (params : List (Sigma (MemoryPlace language.operands.Ty))) (vals : List language.operands.Val)
      {s n : MemoryRegisters language profile},
      memory.WriteParams params vals s n false ceiling →
      (∀ p ∈ params, p.2.logical.root ≠ x) →
      (x ∈ s.live → x ∈ n.live) ∧ (x ∈ s.initialized → x ∈ n.initialized) ∧
      AList.lookup n.virtualValues x = AList.lookup s.virtualValues x
  | [], _, _, _, h, _ => by cases h; exact ⟨id, id, rfl⟩
  | ⟨_, _⟩ :: _, [], _, _, h, _ => by cases h
  | ⟨ty, place⟩ :: rest, v :: vs, s, n, h, hx => by
    obtain ⟨started, stored, hBeg, hWr, hRest⟩ := WriteParams.cons_inv h
    have hxr : place.logical.root ≠ x := hx _ List.mem_cons_self
    obtain ⟨hL, -, hI, hV, -⟩ := param_write_facts hBeg hWr
    obtain ⟨hL2, hI2, hV2⟩ := writeParams_other_facts x rest vs hRest
      (fun p hp => hx p (List.mem_cons_of_mem _ hp))
    exact ⟨fun h => hL2 (hL x h), fun h => hI2 ((hI x).mpr (Or.inr h)),
      by rw [hV2, hV x (Ne.symm hxr)]⟩

/-- **The virtual parameters after the `Memory` parameter writes** are live, initialized and
hold their slot values (a virtual root differs from every later slot's root, so no later write disturbs it). -/
theorem writeParams_virt_facts {memory : Memory lang profile} {ceiling : Nat} :
    ∀ (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
      {s n : MemoryRegisters language profile},
      memory.WriteParams (slots.map EdgeSlot.memParam) (slots.map EdgeSlot.value) s n false ceiling →
      EdgeSlot.VirtDistinct slots →
      ∀ ty x (c : SSAValue language.operands.Ty ty) v, EdgeSlot.virt ty x c v ∈ slots →
        x ∈ n.live ∧ x ∈ n.initialized ∧ AList.lookup n.virtualValues x = some v
  | [], _, _, _, _, _, _, _, _, h => nomatch h
  | sl :: rest, s, n, h, hNd, ty, x, c, v, hMem => by
    simp only [List.map_cons] at h
    obtain ⟨started, stored, hBeg, hWr, hRest⟩ := WriteParams.cons_inv h
    have hNdR : EdgeSlot.VirtDistinct rest := by
      cases sl with
      | mat => exact hNd
      | virt => exact hNd.2
    rcases List.mem_cons.mp hMem with hEq | hMem'
    · subst hEq
      obtain ⟨-, hR, hI, -, hVR⟩ := param_write_facts hBeg hWr
      have hOther : ∀ p ∈ rest.map EdgeSlot.memParam, p.2.logical.root ≠ x := by
        intro p hp hpx
        obtain ⟨s', hs', rfl⟩ := List.mem_map.mp hp
        apply hNd.1 s' hs'
        cases s' <;> exact hpx
      obtain ⟨hL2, hI2, hV2⟩ := writeParams_other_facts x _ _ hRest hOther
      exact ⟨hL2 hR, hI2 ((hI x).mpr (Or.inl rfl)), by rw [hV2]; exact hVR rfl rfl⟩
    · exact writeParams_virt_facts rest hRest hNdR ty x c v hMem'

theorem rhoAfter_ne {Ty Val : Type} {Literal : Ty → Type} :
    ∀ (rho : Rho Ty Literal) (slots : List (EdgeSlot Ty Val)) (z : PlaceId),
      (∀ ty x (c : SSAValue Ty ty) v, EdgeSlot.virt ty x c v ∈ slots → x ≠ z) →
      EdgeSlot.rhoAfter rho slots z = rho z
  | _, [], _, _ => rfl
  | rho, .mat .. :: rest, z, h => rhoAfter_ne rho rest z
      (fun ty x c v hm => h ty x c v (List.mem_cons_of_mem _ hm))
  | rho, .virt ty x c v :: rest, z, h => by
    simp only [EdgeSlot.rhoAfter]
    rw [rhoAfter_ne _ rest z (fun ty' x' c' v' hm => h ty' x' c' v' (List.mem_cons_of_mem _ hm))]
    simp [updateRho, Ne.symm (h ty x c v List.mem_cons_self)]

theorem rhoAfter_virt {Ty Val : Type} {Literal : Ty → Type} :
    ∀ (rho : Rho Ty Literal) (slots : List (EdgeSlot Ty Val)),
      EdgeSlot.VirtDistinct slots →
      ∀ ty x (c : SSAValue Ty ty) v, EdgeSlot.virt ty x c v ∈ slots →
        EdgeSlot.rhoAfter rho slots x = some ⟨ty, .value c⟩
  | _, [], _, _, _, _, _, h => nomatch h
  | rho, sl :: rest, hNd, ty, x, c, v, hMem => by
    rcases List.mem_cons.mp hMem with hEq | hMem'
    · subst hEq
      simp only [EdgeSlot.rhoAfter]
      rw [rhoAfter_ne _ rest x (fun ty' x' c' v' hm hx => hNd.1 _ hm hx)]
      simp [updateRho]
    · cases sl with
      | mat => exact rhoAfter_virt rho rest hNd ty x c v hMem'
      | virt => exact rhoAfter_virt _ rest hNd.2 ty x c v hMem'

theorem pending_ext : ∀ (a b : Pending language.operands.Ty language.operands.Val),
    a.map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue language.operands.Ty))) =
      b.map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue language.operands.Ty))) →
    a.map (fun e => e.2.2) = b.map (fun e => e.2.2) → a = b
  | [], [], _, _ => rfl
  | [], _ :: _, h, _ => nomatch h
  | _ :: _, [], h, _ => nomatch h
  | ⟨t1, c1, v1⟩ :: as, ⟨t2, c2, v2⟩ :: bs, h1, h2 => by
    simp only [List.map_cons, List.cons.injEq] at h1 h2
    obtain ⟨hh, ht⟩ := h1
    obtain ⟨hv, hvt⟩ := h2
    cases hh
    subst hv
    rw [pending_ext as bs ht hvt]

/-- **The mixed edge, from checkpoint to checkpoint.** If `Memory` takes the source edge
(reading the source arguments and writing the target parameters, materialized and virtual
alike, without exhaustion), the `RegView` runs the per-edge split: it enters the split block,
runs the `jumpArg` loads, takes the register-only capture jump, runs the materialized
`transfer`, and takes the register jump to the target. `R` holds again at the target
checkpoint, with each virtual target parameter aliased to its parameter register and every
other initialized virtual root aliased as after the `Memory` edge. -/
theorem mixed_edge_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' qMid n : MemoryRegisters language profile}
    {siteOf : Nat → CFGSite} (jumpSite : CFGSite) {S C T : BlockId}
    {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {vals : List language.operands.Val}
    {blkS blkC blkT : MemoryBlock lang} {blkM : MemoryBlock lang}
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (js : List (JumpSlot language.operands.Ty language.operands.Val))
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    -- the source arguments and their split-block loads
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hArgsRen : ArgsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    -- the capture registers (the split block's parameters, one per target parameter)
    (hCapTy : ∀ e ∈ EdgeSlot.allCaps slots,
      ssa.regView.metaView.rootType q.frame ⟨base + e.2.1.id⟩ = some e.1)
    (hCapFresh : ∀ e ∈ EdgeSlot.allCaps slots, ∀ x sr, rho1 x = some sr →
      match sr.2 with | .value v => v.id ≠ e.2.1.id | .literal _ => True)
    (hCapNodup : ((EdgeSlot.allCaps slots).map fun e => e.2.1.id).Nodup)
    (hBlockS : ∀ s : MemoryRegisters language profile, s.frame = q.frame →
      ssa.regView.metaView.blockAt { s with block := S } = some blkS)
    (hParamsS : blkS.params = [])
    (hBlockC : ∀ s : MemoryRegisters language profile, s.frame = q.frame →
      ssa.regView.metaView.blockAt { s with block := C } = some blkC)
    (hParamsC : blkC.params =
      (EdgeSlot.allCaps slots).map fun e => ⟨e.1, BIR.register base e.2.1⟩)
    (hTys : tys = (EdgeSlot.allCaps slots).map Sigma.fst)
    -- the `Memory` edge
    (hRead : mem.readOperands mArgs.memoryReads q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hBlockM : mem.blockAt { q with block := T } = some blkM)
    (hParamsM : blkM.params = slots.map EdgeSlot.memParam)
    (hOK : SlotsOK mem qMid slots)
    (hT : mem.Transfer ⟨T, mArgs.memoryReads⟩ q n false)
    -- the register jump to the target parameter registers
    (hJs : ∀ j ∈ js, EdgeSlot.virt j.ty j.x j.c j.v ∈ slots)
    (hXNodup : (jumpXs js).Nodup)
    (hPTy : ∀ j ∈ js, ssa.regView.metaView.rootType q.frame ⟨base + j.p.id⟩ = some j.ty)
    (hPNodup : (js.map fun j => j.p.id).Nodup)
    (hPC : ∀ j ∈ js, ∀ j' ∈ js, j'.c.id ≠ j.p.id)
    (hPFresh : ∀ j ∈ js, ∀ z ∈ n.initialized, mem.classAt q.frame z = some .virtual →
      ∀ tz (r : SSAValue language.operands.Ty tz),
        EdgeSlot.rhoAfter rho1 slots z = some ⟨tz, .value r⟩ → r.id = j.p.id → z ∈ jumpXs js)
    (hBlockT : ∀ s : MemoryRegisters language profile, s.frame = q.frame →
      ssa.regView.metaView.blockAt { s with block := T } = some blkT)
    (hParamsT : blkT.params = jumpParams base js) :
    ∃ qS' qL' qC' qa qt n'' vs,
      ssa.regView.metaView.Transfer ⟨S, []⟩ q' qS' false ∧
      ExecSyntheticLoads ssa.regView base loads qS' qL' ∧
      ssa.regView.metaView.Transfer ⟨C, (decodeArgs base sArgs).memoryReads⟩ qL' qC' false ∧
      ssa.regView.metaView.readOperands (EdgeSlot.capReads (lang := lang) base slots) qC' = some (vs, qa) ∧
      ssa.regView.metaView.ParamOutcome
        ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs qa qt false ∧
      ssa.regView.metaView.Transfer ⟨T, jumpReads (lang := lang) base js⟩ qt n'' false ∧
      ∃ rho' : Rho language.operands.Ty lang.literal,
        R mem ssa.regView base rho' [] [] n n'' ∧
        (∀ j ∈ js, rho' j.x = some ⟨j.ty, .value j.p⟩) ∧
        (∀ z, mem.classAt n.frame z = some .virtual → z ∈ n.initialized → z ∉ jumpXs js →
          rho' z = EdgeSlot.rhoAfter rho1 slots z) := by
  let capRegs : List (Sigma (SSAValue language.operands.Ty)) :=
    (EdgeSlot.allCaps slots).map fun e => ⟨e.1, e.2.1⟩
  have hMemCap : ∀ c ∈ capRegs, ∃ e ∈ EdgeSlot.allCaps slots, c = ⟨e.1, e.2.1⟩ :=
    fun c hc => by obtain ⟨e, he, rfl⟩ := List.mem_map.mp hc; exact ⟨e, he, rfl⟩
  have hParamsC' : blkC.params = capRegs.map fun c => ⟨c.1, BIR.register base c.2⟩ := by
    rw [hParamsC]; simp [capRegs]
  have hCapTy' : ∀ c ∈ capRegs, ssa.regView.metaView.rootType q.frame ⟨base + c.2.id⟩ = some c.1 := by
    intro c hc; obtain ⟨e, he, rfl⟩ := hMemCap c hc; exact hCapTy e he
  have hCapFresh' : ∀ c ∈ capRegs, ∀ x sr, rho1 x = some sr →
      match sr.2 with | .value v => v.id ≠ c.2.id | .literal _ => True := by
    intro c hc; obtain ⟨e, he, rfl⟩ := hMemCap c hc; exact hCapFresh e he
  have hCapNodup' : (capRegs.map fun c => c.2.id).Nodup := by
    simp only [capRegs, List.map_map]; exact hCapNodup
  have hTysC : tys = capRegs.map Sigma.fst := by rw [hTys]; simp [capRegs]
  have hMemRead : mem.readArgs mArgs q = some (vals, qMid) := by
    rw [readArgs_eq_readOperands]; exact hRead
  -- step 1: the capture split
  obtain ⟨qS', qL', qC', hEnter, hLoads, hCap⟩ :=
    capture_split_progress hForm capRegs hCompat hR0 hWF hWF' hLoadsWF hArgsRen hArgsReady hCapTy' hCapFresh'
      hCapNodup' hBlockS hParamsS hBlockC hParamsC' hTysC hMemRead
  obtain ⟨caps, hRegs, hR1⟩ :=
    capture_split_simulates hForm capRegs hCompat hR0 hWF hWF' hLoadsWF hArgsRen hArgsReady
      (fun c hc => (hCompat.regVirtual hForm c.2.id c.1 (hCapTy' c hc)).1) hCapFresh' hCapNodup'
      hEnter hLoads hCap hBlockC hParamsC'
  obtain ⟨qMid1, preVals, hRead1, hPV, hRel1⟩ := hR1
  rw [hRead] at hRead1
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hRead1)
  have hCaps : caps = EdgeSlot.allCaps slots := pending_ext _ _ hRegs (hPV.trans hVals.symm)
  subst hCaps
  have hWFC' : ssa.regView.metaView.StateWF qC' :=
    (hLoads.stateWF (hWF'.transfer (EdgeWhole.nil _) hEnter)).transfer
      (EdgeWhole.of_readsWhole (ArgsWhole.memoryReads (decodeArgs_whole base sArgs))) hCap
  -- step 2: the materialized `transfer` (the `Memory` edge)
  obtain ⟨vs, qa, qt, hReadT, hPOT, hRel2, hFN, -, -⟩ :=
    edge_transfer_progress hForm hHdr (rho := rho1) slots ⟨T, mArgs.memoryReads⟩ hCompat
      (ArgsWhole.memoryReads (ArgsRename.argsWhole hArgsRen)) hRead hVals hRel1
      hWF hWFC'
      hBlockM hParamsM hOK hT
  -- the virtual parameters after the `Memory` parameter writes
  have hNd := hOK.virtDistinct
  have hWPM : mem.WriteParams (slots.map EdgeSlot.memParam) (slots.map EdgeSlot.value)
      { qMid with block := T, instruction := 0 } n false := by
    obtain ⟨vals2, qMid2, blk2, hRead2, hBlock2, _, hPO⟩ := hT
    rw [hRead] at hRead2
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hRead2)
    rw [hBlockM] at hBlock2
    cases Option.some.inj hBlock2
    have h : mem.WriteParams blkM.params vals _ n false := hPO
    rw [hParamsM, ← hVals, EdgeSlot.allCaps_values] at h
    exact h
  have hVirt := writeParams_virt_facts slots hWPM hNd
  have hWFN : mem.StateWF n :=
    hWF.transfer (EdgeWhole.of_readsWhole (ArgsWhole.memoryReads (ArgsRename.argsWhole hArgsRen))) hT
  have hWFT' : ssa.regView.metaView.StateWF qt :=
    (hWFC'.readOperands (EdgeSlot.capReads_whole base slots) hReadT).1.paramOutcome hPOT
  -- step 3: the register jump
  have hCompatN : FrameCompat mem ssa n.frame base := hFN ▸ hCompat
  have hQT : qt.frame = q.frame := hRel2.frameEq.trans hFN
  have hRho2 : ∀ j ∈ js, EdgeSlot.rhoAfter rho1 slots j.x = some ⟨j.ty, .value j.c⟩ :=
    fun j hj => rhoAfter_virt rho1 slots hNd j.ty j.x j.c j.v (hJs j hj)
  have hX : ∀ j ∈ js, mem.classAt n.frame j.x = some .virtual ∧
      mem.rootType n.frame j.x = some j.ty ∧ j.x ∈ n.live ∧ j.x ∈ n.initialized := by
    intro j hj
    obtain ⟨hC, hTy⟩ := SlotsOK.virt_mem slots hOK j.ty j.x j.c j.v (hJs j hj)
    obtain ⟨hL, hI, -⟩ := hVirt j.ty j.x j.c j.v (hJs j hj)
    have hFQ : qMid.frame = q.frame := readOperands_frame hRead
    rw [hFQ] at hC hTy
    exact ⟨hFN ▸ hC, hFN ▸ hTy, hL, hI⟩
  have hXVals : ∀ j ∈ js, AList.lookup n.virtualValues j.x = some j.v :=
    fun j hj => (hVirt j.ty j.x j.c j.v (hJs j hj)).2.2
  obtain ⟨n'', hJump⟩ := register_jump_progress hForm jumpSite js hCompatN hRel2 hWFN hWFT' hRho2 hX hXNodup hXVals
    (fun j hj => hFN ▸ hPTy j hj) hPNodup hPC (fun j hj z hz hzC => hPFresh j hj z hz (hFN ▸ hzC))
    (hBlockT qt hQT) hParamsT
  obtain ⟨rho', hRelF, hAt, hOther⟩ := register_jump_simulates hForm jumpSite js hCompatN hRel2 hWFN hWFT' hRho2 hX
    hXNodup hXVals (fun j hj => (hCompatN.regVirtual hForm j.p.id j.ty (hFN ▸ hPTy j hj)).1) hPNodup hPC
    (fun j hj z hz hzC => hPFresh j hj z hz (hFN ▸ hzC)) hJump (hBlockT qt hQT) hParamsT
  exact ⟨qS', qL', qC', qa, qt, n'', vs, hEnter, hLoads, hCap, hReadT, hPOT, hJump,
    rho', R.of_checkpoint hRelF, hAt, hOther⟩

/-- **The mixed edge under exhaustion.** If the `Memory` edge exhausts (a valid transfer
with no joint placement for its fresh materialized parameters), the `RegView` runs the
split block up to its `transfer`, which exhausts too: both runs end in the exhaustion
outcome, and the capture split and loads before it never commit a source effect. -/
theorem mixed_edge_exhaustion {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' qMid nX : MemoryRegisters language profile}
    {siteOf : Nat → CFGSite} {S C T : BlockId}
    {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {vals : List language.operands.Val}
    {blkS blkC : MemoryBlock lang} {blkM : MemoryBlock lang}
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hArgsRen : ArgsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hCapTy : ∀ e ∈ EdgeSlot.allCaps slots,
      ssa.regView.metaView.rootType q.frame ⟨base + e.2.1.id⟩ = some e.1)
    (hCapFresh : ∀ e ∈ EdgeSlot.allCaps slots, ∀ x sr, rho1 x = some sr →
      match sr.2 with | .value v => v.id ≠ e.2.1.id | .literal _ => True)
    (hCapNodup : ((EdgeSlot.allCaps slots).map fun e => e.2.1.id).Nodup)
    (hBlockS : ∀ s : MemoryRegisters language profile, s.frame = q.frame →
      ssa.regView.metaView.blockAt { s with block := S } = some blkS)
    (hParamsS : blkS.params = [])
    (hBlockC : ∀ s : MemoryRegisters language profile, s.frame = q.frame →
      ssa.regView.metaView.blockAt { s with block := C } = some blkC)
    (hParamsC : blkC.params =
      (EdgeSlot.allCaps slots).map fun e => ⟨e.1, BIR.register base e.2.1⟩)
    (hTys : tys = (EdgeSlot.allCaps slots).map Sigma.fst)
    (hRead : mem.readOperands mArgs.memoryReads q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hBlockM : mem.blockAt { q with block := T } = some blkM)
    (hParamsM : blkM.params = slots.map EdgeSlot.memParam)
    (hOK : SlotsOK mem qMid slots)
    (hT : mem.Transfer ⟨T, mArgs.memoryReads⟩ q nX true) (rh' : ResidentHandles ssa.regView.metaView q') :
    ∃ qS' qL' qC' qa vs,
      ssa.regView.metaView.Transfer ⟨S, []⟩ q' qS' false ∧
      ExecSyntheticLoads ssa.regView base loads qS' qL' ∧
      ssa.regView.metaView.Transfer ⟨C, (decodeArgs base sArgs).memoryReads⟩ qL' qC' false ∧
      ssa.regView.metaView.readOperands (EdgeSlot.capReads (lang := lang) base slots) qC' = some (vs, qa) ∧
      ssa.regView.metaView.ParamOutcome
        ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs qa qa true := by
  let capRegs : List (Sigma (SSAValue language.operands.Ty)) :=
    (EdgeSlot.allCaps slots).map fun e => ⟨e.1, e.2.1⟩
  have hMemCap : ∀ c ∈ capRegs, ∃ e ∈ EdgeSlot.allCaps slots, c = ⟨e.1, e.2.1⟩ :=
    fun c hc => by obtain ⟨e, he, rfl⟩ := List.mem_map.mp hc; exact ⟨e, he, rfl⟩
  have hParamsC' : blkC.params = capRegs.map fun c => ⟨c.1, BIR.register base c.2⟩ := by
    rw [hParamsC]; simp [capRegs]
  have hCapTy' : ∀ c ∈ capRegs, ssa.regView.metaView.rootType q.frame ⟨base + c.2.id⟩ = some c.1 := by
    intro c hc; obtain ⟨e, he, rfl⟩ := hMemCap c hc; exact hCapTy e he
  have hCapFresh' : ∀ c ∈ capRegs, ∀ x sr, rho1 x = some sr →
      match sr.2 with | .value v => v.id ≠ c.2.id | .literal _ => True := by
    intro c hc; obtain ⟨e, he, rfl⟩ := hMemCap c hc; exact hCapFresh e he
  have hCapNodup' : (capRegs.map fun c => c.2.id).Nodup := by
    simp only [capRegs, List.map_map]; exact hCapNodup
  have hTysC : tys = capRegs.map Sigma.fst := by rw [hTys]; simp [capRegs]
  have hMemRead : mem.readArgs mArgs q = some (vals, qMid) := by
    rw [readArgs_eq_readOperands]; exact hRead
  obtain ⟨qS', qL', qC', hEnter, hLoads, hCap⟩ :=
    capture_split_progress hForm capRegs hCompat hR0 hWF hWF' hLoadsWF hArgsRen hArgsReady hCapTy' hCapFresh'
      hCapNodup' hBlockS hParamsS hBlockC hParamsC' hTysC hMemRead
  obtain ⟨caps, hRegs, hR1⟩ :=
    capture_split_simulates hForm capRegs hCompat hR0 hWF hWF' hLoadsWF hArgsRen hArgsReady
      (fun c hc => (hCompat.regVirtual hForm c.2.id c.1 (hCapTy' c hc)).1) hCapFresh' hCapNodup'
      hEnter hLoads hCap hBlockC hParamsC'
  obtain ⟨qMid1, preVals, hRead1, hPV, hRel1⟩ := hR1
  rw [hRead] at hRead1
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hRead1)
  have hCaps : caps = EdgeSlot.allCaps slots := pending_ext _ _ hRegs (hPV.trans hVals.symm)
  subst hCaps
  have hWFC' : ssa.regView.metaView.StateWF qC' :=
    (hLoads.stateWF (hWF'.transfer (EdgeWhole.nil _) hEnter)).transfer
      (EdgeWhole.of_readsWhole (ArgsWhole.memoryReads (decodeArgs_whole base sArgs))) hCap
  obtain ⟨vs, qa, hReadT, hPOT⟩ :=
    edge_transfer_exhaustion_progress hForm hHdr (rho := rho1) slots ⟨T, mArgs.memoryReads⟩ hCompat
      (ArgsWhole.memoryReads (ArgsRename.argsWhole hArgsRen)) hRead
      hVals hRel1 hWF hWFC' hBlockM hParamsM hOK hT
      ((hLoads.resident (rh'.transfer hEnter)).transfer hCap)
  exact ⟨qS', qL', qC', qa, vs, hEnter, hLoads, hCap, hReadT, hPOT⟩

end Edge

end Concrete.Memory.SSARenamingSpike

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingSpike.EdgeSlot.root.eq_1
