import Concrete.Memory.SSARenamingChoiceSim
import Concrete.Memory.SSARenamingReturn

/-!
# `endLifetime`, forward and backward (IR1 spike, unsealed; rd22 task 1)

`InstRenames` lowers `endLifetime x` in two ways:

- **`endVirtual`** (a `Memory`-virtual root): the register view drops the end, and `rho` forgets
  `x` (`updateRho rho x none`). The source's `Ends` erases `x` from the frame; the register view
  stays put. The key fact is `canEnd_virtual_dead_or_copy`, the converse of
  `canEnd_uninitialized_or_copy_virtual_true`: a virtual root that can end is dead or `Copy`. So
  an ended root owns no register (`linearOwned` survives the forgetting), and no field of
  `StateRel` mentions the ended root otherwise (`StateRel.end_virtual`).
  - forward, `end_virtual_simulates`: every source step at the end chooses nothing and lands in `R`
    with the unchanged register state;
  - backward, `end_virtual_target_step_safe`: source safety gives that step.
- **`endMaterialized`** (a materialized root): the register view runs `.located (.endLifetime x)`.
  The materialized agreement (`MatRel`, shared with the `EndLocals` relation `EndRel`) ends the
  root on both sides at the same released bytes (`MatRel.ends_mat`), and the registers are
  untouched because every register lies at or above `base` while a materialized root lies below
  it (`StateRel.end_mat`).
  - forward, `end_mat_simulates`: a source step at the end is matched by the register view's
    step at the same choice `⟨[], none⟩`;
  - backward, `end_mat_target_step_safe`: a register-view step at a choice `ch` is matched by the
    source's step at `ch`. An end never exhausts on either side, so no exhaustion bridge is needed.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- The materialized agreement inside `StateRel`. -/
theorem StateRel.toMatRel {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile} (hRel : StateRel mem rv base rho pending q q') :
    MatRel mem q q' :=
  { frameEq := hRel.frameEq, bytesEq := hRel.bytesEq, ownershipEq := hRel.ownershipEq
    nextAddressIdEq := hRel.nextAddressIdEq, effectsEq := hRel.effectsEq
    materializedEq := hRel.materializedEq, addressIdsEq := hRel.addressIdsEq
    zeroValuesEq := hRel.zeroValuesEq, movedFieldsEq := hRel.movedFieldsEq
    matLiveAgree := hRel.matLiveAgree, matInitAgree := hRel.matInitAgree }

/-- **A virtual root that can end is dead or `Copy`** (the converse of
`canEnd_uninitialized_or_copy_virtual_true`): `canEnd` refuses an initialized linear virtual root
(`canEnd_initialized_linear_virtual_false`, whose side conditions are `StateWF`). -/
theorem canEnd_virtual_dead_or_copy {memory : Memory lang profile}
    {q : MemoryRegisters language profile} (hWF : memory.StateWF q) {x : PlaceId}
    {ty : language.operands.Ty} (hX : memory.classAt q.frame x = some .virtual)
    (hTy : memory.rootType q.frame x = some ty) (hCan : memory.canEnd q x = true) :
    x ∉ q.initialized ∨ language.operands.isCopy ty = true := by
  by_cases hI : x ∈ q.initialized
  · cases hC : language.operands.isCopy ty with
    | true => exact .inr rfl
    | false =>
      rw [canEnd_initialized_linear_virtual_false hTy hC hI
        (fun path => hWF.current.noVirtMoved x path hX) (hWF.current.noVirtAddr x hX)
        hWF.ownBounded] at hCan
      cases hCan
  · exact .inl hI

/-- **`Memory`'s end of a virtual root keeps `StateRel`**, with `rho` forgetting the root. The
end erases the root from the frame; `StateWF` says no table but `live`, `initialized` and
`virtualValues` mentions a virtual root, and the root, which can end, owns no register
(`canEnd_virtual_dead_or_copy`). -/
theorem StateRel.end_virtual {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' a : MemoryRegisters language profile} {x : PlaceId}
    (hRel : StateRel mem rv base rho pending q q') (hWF : mem.StateWF q)
    (hX : mem.classAt q.frame x = some .virtual) (hEnd : mem.Ends q x a) :
    StateRel mem rv base (updateRho rho x none) pending a q' := by
  obtain ⟨⟨-, hCan⟩, B, hB, rfl⟩ := ends_iff.mp hEnd
  have hBq : B = q.bytes := by
    rcases hB with ⟨-, h⟩ | ⟨hm, -⟩
    · exact h
    · rw [hX] at hm; cases hm
  subst hBq
  have hNoAddr := hWF.current.noVirtAddr x hX
  have hNe : ∀ {p}, mem.classAt q.frame p = some .materialized → p ≠ x := fun hp e => by
    rw [e, hX] at hp; cases hp
  have hInitE : ∀ {y}, y ∈ (endedWith q x q.bytes).initialized → y ≠ x ∧ y ∈ q.initialized :=
    fun hy => (List.Nodup.mem_erase_iff hWF.current.initNodup).mp hy
  have hRho : ∀ {y}, y ≠ x → updateRho rho x none y = rho y := fun hy => by simp [updateRho, hy]
  have hVV : ∀ {y}, y ≠ x →
      AList.lookup (endedWith q x q.bytes).virtualValues y = AList.lookup q.virtualValues y :=
    fun hy => alist_lookup_erase_ne (Ne.symm hy)
  -- the ended root owns no register: it is dead or `Copy`
  have hNoOwn : ∀ ty, mem.rootType q.frame x = some ty → language.operands.isCopy ty = false →
      x ∉ q.initialized := fun ty hTy hC hI => by
    rcases canEnd_virtual_dead_or_copy hWF hX hTy hCan with h | h
    · exact h hI
    · rw [hC] at h; cases h
  exact {
    bytesEq := hRel.bytesEq
    nextAddressIdEq := hRel.nextAddressIdEq
    ownershipEq := by
      show q'.ownership = (endedState q x).ownership
      unfold endedState; dsimp only; rw [hNoAddr]; exact hRel.ownershipEq
    effectsEq := hRel.effectsEq
    exhaustedEq := hRel.exhaustedEq
    frameEq := hRel.frameEq
    zeroValuesEq := by
      show q'.zeroValues = AList.erase q.zeroValues x
      rw [alist_erase_of_absent (fun v hm => hWF.current.noVirtZero x v hm hX)]
      exact hRel.zeroValuesEq
    materializedEq := by
      show q'.materialized = AList.erase q.materialized x
      rw [alist_erase_of_absent (fun v hm => hNe (hWF.current.matKeysMat (x, v) hm) rfl)]
      exact hRel.materializedEq
    addressIdsEq := by
      show q'.addressIds = AList.erase q.addressIds x
      rw [alist_erase_of_absent (alist_absent_of_lookup hNoAddr)]
      exact hRel.addressIdsEq
    movedFieldsEq := by
      show q'.movedFields = q.movedFields.filter _
      rw [List.filter_eq_self.mpr]
      · exact hRel.movedFieldsEq
      · intro e he
        obtain ⟨o, path⟩ := e
        have : o ≠ x := fun eo => hWF.current.noVirtMoved x path hX (eo ▸ he)
        simpa using this
    matLiveAgree := fun p hp => by
      show p ∈ q'.live ↔ p ∈ q.live.erase x
      rw [List.mem_erase_of_ne (hNe hp)]; exact hRel.matLiveAgree p hp
    matInitAgree := fun p hp => by
      show p ∈ q'.initialized ↔ p ∈ q.initialized.erase x
      rw [List.mem_erase_of_ne (hNe hp)]; exact hRel.matInitAgree p hp
    regLiveValid := fun p hp => by
      rcases hRel.regLiveValid p hp with ⟨h1, h2⟩ | h
      · exact .inl ⟨h1, (List.mem_erase_of_ne (hNe h1)).mpr h2⟩
      · exact .inr h
    virtAgree := fun y ty hyC hyT hyI hCopy => by
      obtain ⟨hyx, hyI⟩ := hInitE hyI
      rw [hRho hyx] at hCopy ⊢
      obtain ⟨sr, hSr, hM⟩ := hRel.virtAgree y ty hyC hyT hyI hCopy
      refine ⟨sr, hSr, ?_⟩
      cases sr with
      | literal lit =>
        obtain ⟨v, h1, h2⟩ := hM
        exact ⟨v, h1, by rw [hVV hyx]; exact h2⟩
      | value v =>
        obtain ⟨h1, h2, h3, h4⟩ := hM
        exact ⟨h1, h2, h3, by rw [hVV hyx]; exact h4⟩
    pendingAgree := hRel.pendingAgree
    pendingNodup := hRel.pendingNodup
    pendingDisjointRho := fun e he y sr hy => by
      by_cases hyx : y = x
      · rw [hyx] at hy; simp [updateRho] at hy
      · rw [hRho hyx] at hy; exact hRel.pendingDisjointRho e he y sr hy
    linearOwned := fun v ty hTy hC hI => by
      rcases hRel.linearOwned v ty hTy hC hI with h | ⟨y, hyC, hyT, hyI, hyR⟩
      · exact .inl h
      · have hyx : y ≠ x := fun e => by subst e; exact hNoOwn ty hyT hC hyI
        exact .inr ⟨y, hyC, hyT, (List.Nodup.mem_erase_iff hWF.current.initNodup).mpr ⟨hyx, hyI⟩,
          by rw [hRho hyx]; exact hyR⟩
    linearRhoUnique := fun y z ty tz vy vz hyC hzC hyT hzT hyL hzL hyI hzI hyR hzR hId => by
      obtain ⟨hyx, hyI⟩ := hInitE hyI
      obtain ⟨hzx, hzI⟩ := hInitE hzI
      rw [hRho hyx] at hyR
      rw [hRho hzx] at hzR
      exact hRel.linearRhoUnique y z ty tz vy vz hyC hzC hyT hzT hyL hzL hyI hzI hyR hzR hId
    callersAddressedEq := hRel.callersAddressedEq }

/-- **Both sides' end of a materialized root keeps `StateRel`.** `MatRel.ends_mat` ends the root
on both sides at the same released bytes; the registers and the virtual roots are other roots
(a register lies at or above `base`, a materialized root below it; `classAt` is a function), so
their entries survive the erasure. -/
theorem StateRel.end_mat {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' a : MemoryRegisters language profile} {x : PlaceId}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho pending q q') (hWF : mem.StateWF q)
    (hWF' : ssa.regView.metaView.StateWF q')
    (hMat : mem.classAt q.frame x = some .materialized) (hEnd : mem.Ends q x a) :
    ∃ a', ssa.regView.metaView.Ends q' x a' ∧ StateRel mem ssa.regView base rho pending a a' := by
  obtain ⟨B, rfl, hEnd', hM⟩ := hRel.toMatRel.ends_mat hHdr hCompat hWF hWF' hMat hEnd
  refine ⟨_, hEnd', ?_⟩
  have hBelow := hCompat.matBelowBase x hMat
  have hReg : ∀ n : Nat, (⟨base + n⟩ : PlaceId) ≠ x := fun n e => by
    rw [← e] at hBelow; simp only at hBelow; omega
  have hVirt : ∀ {y}, mem.classAt q.frame y = some .virtual → y ≠ x := fun hy e => by
    rw [e, hMat] at hy; cases hy
  have hInitE : ∀ {y}, y ∈ (endedWith q x B).initialized → y ∈ q.initialized :=
    fun hy => List.mem_of_mem_erase hy
  have hLive' : ∀ {y}, y ≠ x → (y ∈ (endedWith q' x B).live ↔ y ∈ q'.live) :=
    fun hy => List.mem_erase_of_ne hy
  have hInit' : ∀ {y}, y ≠ x → (y ∈ (endedWith q' x B).initialized ↔ y ∈ q'.initialized) :=
    fun hy => List.mem_erase_of_ne hy
  have hVV' : ∀ {y}, y ≠ x →
      AList.lookup (endedWith q' x B).virtualValues y = AList.lookup q'.virtualValues y :=
    fun hy => alist_lookup_erase_ne (Ne.symm hy)
  have hVV : ∀ {y}, y ≠ x →
      AList.lookup (endedWith q x B).virtualValues y = AList.lookup q.virtualValues y :=
    fun hy => alist_lookup_erase_ne (Ne.symm hy)
  exact {
    bytesEq := hM.bytesEq
    nextAddressIdEq := hM.nextAddressIdEq
    ownershipEq := hM.ownershipEq
    effectsEq := hM.effectsEq
    exhaustedEq := hRel.exhaustedEq
    frameEq := hM.frameEq
    zeroValuesEq := hM.zeroValuesEq
    materializedEq := hM.materializedEq
    addressIdsEq := hM.addressIdsEq
    movedFieldsEq := hM.movedFieldsEq
    matLiveAgree := hM.matLiveAgree
    matInitAgree := hM.matInitAgree
    regLiveValid := fun p hp => by
      have hpx : p ≠ x := ((List.Nodup.mem_erase_iff hWF'.current.liveNodup).mp hp).1
      rcases hRel.regLiveValid p (List.mem_of_mem_erase hp) with ⟨h1, h2⟩ | h
      · exact .inl ⟨h1, (List.mem_erase_of_ne hpx).mpr h2⟩
      · exact .inr h
    virtAgree := fun y ty hyC hyT hyI hCopy => by
      obtain ⟨sr, hSr, hM'⟩ := hRel.virtAgree y ty hyC hyT (hInitE hyI) hCopy
      refine ⟨sr, hSr, ?_⟩
      cases sr with
      | literal lit =>
        obtain ⟨v, h1, h2⟩ := hM'
        exact ⟨v, h1, by rw [hVV (hVirt hyC)]; exact h2⟩
      | value v =>
        obtain ⟨h1, h2, h3, h4⟩ := hM'
        exact ⟨h1, (hLive' (hReg _)).mpr h2, (hInit' (hReg _)).mpr h3,
          by rw [hVV' (hReg _), hVV (hVirt hyC)]; exact h4⟩
    pendingAgree := fun e he => by
      obtain ⟨h1, h2, h3, h4⟩ := hRel.pendingAgree e he
      exact ⟨h1, (hLive' (hReg _)).mpr h2, (hInit' (hReg _)).mpr h3, by rw [hVV' (hReg _)]; exact h4⟩
    pendingNodup := hRel.pendingNodup
    pendingDisjointRho := hRel.pendingDisjointRho
    linearOwned := fun v ty hTy hC hI => by
      rcases hRel.linearOwned v ty hTy hC ((hInit' (hReg _)).mp hI) with h | ⟨y, hyC, hyT, hyI, hyR⟩
      · exact .inl h
      · exact .inr ⟨y, hyC, hyT, (List.mem_erase_of_ne (hVirt hyC)).mpr hyI, hyR⟩
    linearRhoUnique := hRel.linearRhoUnique.mono fun y _ hy => hInitE hy
    callersAddressedEq := hRel.callersAddressedEq }

/-- An end step: it chooses nothing, never exhausts, and ends the root. -/
theorem Memory.StepWith.end_inv {mem : Memory lang profile} {c : StepChoice language}
    {q n : MemoryRegisters language profile} {srcM : MemoryBlock lang}
    {o : LocatedOp (MemoryInst lang)} {x : PlaceId}
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .endLifetime x) (h : mem.StepWith c q n) :
    c = ⟨[], none⟩ ∧ q.resourceExhausted = false ∧
      ∃ ended, mem.Ends q x ended ∧ n = ended.advance := by
  obtain ⟨hQX, hI⟩ := Memory.StepWith.inst hBlk hAt h
  rcases hI with ⟨-, hI⟩ | ⟨-, p, hI⟩
  · rw [hInst] at hI
    simp only [Memory.InstructionStepChoice, Bool.false_eq_true, ↓reduceIte] at hI
    obtain ⟨hP, hA, ended, hE, rfl⟩ := hI
    obtain ⟨pl, an⟩ := c
    cases hP; cases hA
    exact ⟨rfl, hQX, ended, hE, rfl⟩
  · rw [hInst] at hI
    simp [Memory.InstructionStepChoice] at hI

/-- A register-view step at a located end: it chooses nothing, never exhausts, and ends the root. -/
theorem SpikeRegView.StepWith.end_inv {rv : SpikeRegView lang profile} {ch : StepChoice language}
    {q' qT : MemoryRegisters language profile} {body : List (MemoryViewOp lang)}
    {orig : Origin} {x : PlaceId}
    (hBody : rv.bodyAt q'.frame q'.block = some body)
    (hAtR : body[q'.instruction]? = some (.located orig (.endLifetime x)))
    (h : rv.StepWith ch q' qT) :
    ch = ⟨[], none⟩ ∧ q'.resourceExhausted = false ∧
      ∃ ended, rv.metaView.Ends q' x ended ∧ qT = ended.advance := by
  obtain ⟨hs, hI⟩ := SpikeRegView.StepWith.located_inv hBody hAtR h
  rcases hI with ⟨-, hI⟩ | ⟨-, p, hI⟩
  · simp only [Memory.InstructionStepChoice, Bool.false_eq_true, ↓reduceIte] at hI
    obtain ⟨hP, hA, ended, hE, rfl⟩ := hI
    obtain ⟨pl, an⟩ := ch
    cases hP; cases hA
    exact ⟨rfl, hs, ended, hE, rfl⟩
  · simp [Memory.InstructionStepChoice] at hI

/-- **The virtual end, forward.** Every source step at an `endLifetime` of a `Memory`-virtual root
(which the register view drops) chooses nothing and lands in `R` under `rho` forgetting the root,
against the unchanged register state. -/
theorem end_virtual_simulates {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q q' n : MemoryRegisters language profile} {x : PlaceId} {c : StepChoice language}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hR0 : R mem rv base rho [] [] q q') (hWF : mem.StateWF q)
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .endLifetime x) (hX : mem.classAt q.frame x = some .virtual)
    (hS : mem.StepWith c q n) :
    c = ⟨[], none⟩ ∧ R mem rv base (updateRho rho x none) [] [] n q' ∧ n.effects = q'.effects := by
  obtain ⟨rfl, -, ended, hE, rfl⟩ := Memory.StepWith.end_inv hBlk hAt hInst hS
  have hRel := (R.to_checkpoint hR0).end_virtual hWF hX hE
  exact ⟨rfl, R.of_checkpoint hRel.advance_mem, hRel.effectsEq.symm⟩

/-- **The virtual end, backward.** The register view drops the end; source safety gives the
source's step, which chooses nothing (`⟨[], none⟩`) and is related by `R` to the unchanged
register state (`end_virtual_simulates`). -/
theorem end_virtual_target_step_safe {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile} {x : PlaceId}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hR0 : R mem rv base rho [] [] q q') (hWF : mem.StateWF q)
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .endLifetime x) (hX : mem.classAt q.frame x = some .virtual)
    (hSafe : ∃ n₀, mem.Step q n₀) :
    ∃ q₁, mem.StepWith ⟨[], none⟩ q q₁ ∧ R mem rv base (updateRho rho x none) [] [] q₁ q' ∧
      q₁.effects = q'.effects := by
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  obtain ⟨rfl, hR, hEff⟩ := end_virtual_simulates hR0 hWF hBlk hAt hInst hX hW₀
  exact ⟨n₀, hW₀, hR, hEff⟩

/-- **The materialized end, forward.** A source step at an `endLifetime` of a materialized root is
matched by the register view's `.located (.endLifetime x)` at the same choice `⟨[], none⟩`, both
sides ending the root at the same released bytes (`StateRel.end_mat`). -/
theorem end_mat_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q q' n : MemoryRegisters language profile} {x : PlaceId} {c : StepChoice language}
    {orig : Origin} {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    {body : List (MemoryViewOp lang)} {blkR : MemoryBlock lang}
    (hCompat : FrameCompat mem ssa q.frame base) (hR0 : R mem ssa.regView base rho [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .endLifetime x)
    (hBody : ssa.regView.bodyAt q'.frame q'.block = some body) (hBlkR : ssa.regView.metaView.blockAt q' = some blkR)
    (hAtR : body[q'.instruction]? = some (.located orig (.endLifetime x)))
    (hMat : mem.classAt q.frame x = some .materialized)
    (hS : mem.StepWith c q n) :
    c = ⟨[], none⟩ ∧ ∃ qT, ssa.regView.StepWith c q' qT ∧ R mem ssa.regView base rho [] [] n qT ∧
      n.effects = qT.effects := by
  obtain ⟨rfl, hQX, ended, hE, rfl⟩ := Memory.StepWith.end_inv hBlk hAt hInst hS
  have hRel := R.to_checkpoint hR0
  obtain ⟨ended', hE', hRelE⟩ := hRel.end_mat hHdr hCompat hWF hWF' hMat hE
  refine ⟨rfl, ended'.advance, ?_, R.of_checkpoint hRelE.advance_both, hRelE.effectsEq.symm⟩
  have hQX' : q'.resourceExhausted = false := by rw [hRel.exhaustedEq]; exact hQX
  have hFlag : ended'.advance.resourceExhausted = false := by
    obtain ⟨-, B, -, rfl⟩ := ends_iff.mp hE'; exact hQX'
  refine SpikeRegView.StepWith.of_normal hQX' hFlag ⟨body, blkR, hBody, hBlkR, ?_⟩
  rw [hAtR]
  simp only [SpikeRegView.opStepChoice, Memory.InstructionStepChoice, Bool.false_eq_true, ↓reduceIte]
  exact ⟨by trivial, by trivial, ended', hE', rfl⟩

/-- **The materialized end, backward.** A register-view step at a choice `ch` at a located
`endLifetime` of a materialized root is matched by the source's step at `ch`: an end chooses
nothing on either side (`ch = ⟨[], none⟩`) and never exhausts, source safety gives the source's
end, and determinism of `Ends` on the register view (`Memory.Ends.det`) singles out the target's
successor. -/
theorem end_mat_target_step_safe {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q q' qT : MemoryRegisters language profile} {x : PlaceId} {ch : StepChoice language}
    {orig : Origin} {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    {body : List (MemoryViewOp lang)} {blkR : MemoryBlock lang}
    (hCompat : FrameCompat mem ssa q.frame base) (hR0 : R mem ssa.regView base rho [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .endLifetime x)
    (hBody : ssa.regView.bodyAt q'.frame q'.block = some body) (hBlkR : ssa.regView.metaView.blockAt q' = some blkR)
    (hAtR : body[q'.instruction]? = some (.located orig (.endLifetime x)))
    (hMat : mem.classAt q.frame x = some .materialized)
    (hSafe : ∃ n₀, mem.Step q n₀) (hT : ssa.regView.StepWith ch q' qT) :
    ∃ n, mem.StepWith ch q n ∧ R mem ssa.regView base rho [] [] n qT ∧ n.effects = qT.effects := by
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  obtain ⟨rfl, qT₁, hT₁, hR, hEff⟩ :=
    end_mat_simulates hHdr hCompat hR0 hWF hWF' hBlk hAt hInst hBody hBlkR hAtR hMat hW₀
  obtain ⟨rfl, -, e₁, hE₁, rfl⟩ := SpikeRegView.StepWith.end_inv hBody hAtR hT
  obtain ⟨-, -, e₂, hE₂, rfl⟩ := SpikeRegView.StepWith.end_inv hBody hAtR hT₁
  rw [Memory.Ends.det (Memory.StateWF.matSized hWF') hE₁ hE₂]
  exact ⟨n₀, hW₀, hR, hEff⟩


/-- **Forward progress at a materialized `endLifetime` from source safety** (rd45 progress
ruling): the register view steps from `q'`, by `end_mat_simulates` at the source's own choice. -/
theorem end_mat_target_progress_safe {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (hHdr : HeaderAgree mem ssa) {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile} {x : PlaceId}
    {orig : Origin} {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    {body : List (MemoryViewOp lang)} {blkR : MemoryBlock lang}
    (hCompat : FrameCompat mem ssa q.frame base) (hR0 : R mem ssa.regView base rho [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .endLifetime x)
    (hBody : ssa.regView.bodyAt q'.frame q'.block = some body) (hBlkR : ssa.regView.metaView.blockAt q' = some blkR)
    (hAtR : body[q'.instruction]? = some (.located orig (.endLifetime x)))
    (hMat : mem.classAt q.frame x = some .materialized)
    (hSafe : ∃ n₀, mem.Step q n₀) : ∃ qT, ssa.regView.Step q' qT := by
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  obtain ⟨-, qT, hT, -⟩ := end_mat_simulates hHdr hCompat hR0 hWF hWF' hBlk hAt hInst hBody hBlkR hAtR hMat hW₀
  exact ⟨qT, SpikeRegView.step_iff_stepWith.mpr ⟨_, hT⟩⟩

end Concrete.Memory.SSARenamingSpike
