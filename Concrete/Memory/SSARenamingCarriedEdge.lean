import Concrete.Memory.SSARenamingEdgeSpike

/-!
# Carried header parameters (IR1 spike, unsealed)

Standard phi placement for the alias form of linear moves. For a target block `T`, the
`RegView` header parameters are `Memory`'s parameters plus the *carried roots*: virtual roots
that the `DefinitelyBound` certificate marks as bound on arrival at `T`
(`MemoryGraph.incomingBindings`) and whose register may differ between predecessors. The
certificate's `implies T pred` requirement makes every carried root bound at the end of
every predecessor, so every incoming edge can supply it.

Every incoming edge supplies the carried roots through the same capture-and-jump path as the
virtual parameters:

1. the capture jump reads the source arguments **and** each carried root's current register
   into fresh capture registers (`capture_carried_split`). `Memory` stutters. For a carried
   root this is a ghost read, re-attached at the capture register;
2. the materialized `transfer` (the `Memory` edge) leaves carried roots untouched, because a
   carried root is not a parameter;
3. the register jump writes every header register, the parameters' and the carried roots'
   (`register_jump_simulates`, unchanged: it never required a root to be a `Memory`
   parameter).

`mixed_edge_carried_simulates` composes the three steps.

- **Static side condition.** `RootsNonInterfering rho X P` is the set-valued form of
  `DefNonInterfering`, which is its case `X = [dst]`, `P = [v]`. `pfresh_of_static` derives
  the dynamic `hPFresh` of the register jump from it on the edge source's `rho`.
- **Join consistency.** `edge_join`: if the post-argument `rho` agrees with `T`'s entry `rho`
  on every root it maps outside the re-pointed set, every incoming edge lands in `R` under
  that entry `rho`.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section Carried

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
variable {Src : language.operands.Ty → Type}

/-! ## List plumbing -/

theorem readOperands_append_of {memory : Memory lang profile} :
    ∀ {xs ys : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
      {s0 s1 s2 : MemoryRegisters language profile} {vs1 vs2 : List language.operands.Val},
      memory.readOperands xs s0 = some (vs1, s1) → memory.readOperands ys s1 = some (vs2, s2) →
      memory.readOperands (xs ++ ys) s0 = some (vs1 ++ vs2, s2)
  | [], ys, s0, s1, s2, vs1, vs2, h1, h2 => by
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at h1
    obtain ⟨rfl, rfl⟩ := h1
    simpa using h2
  | a :: rest, ys, s0, s1, s2, vs1, vs2, h1, h2 => by
    simp only [Memory.readOperands, bind, Option.bind] at h1
    cases hr : memory.readValue s0 a.2 with
    | none => simp [hr] at h1
    | some p =>
      obtain ⟨v, s'⟩ := p
      simp only [hr] at h1
      cases ht : memory.readOperands rest s' with
      | none => simp [ht] at h1
      | some p2 =>
        obtain ⟨vt, sEnd⟩ := p2
        simp only [ht, pure, Option.some.injEq, Prod.mk.injEq] at h1
        obtain ⟨rfl, rfl⟩ := h1
        have ih := readOperands_append_of ht h2
        simp only [List.cons_append, Memory.readOperands, bind, Option.bind, hr, ih, pure]

theorem WriteParams.append_of {memory : Memory lang profile} {ceiling : Nat} :
    ∀ {ps1 : List (Sigma (MemoryPlace language.operands.Ty))} {vs1 : List language.operands.Val}
      {ps2 : List (Sigma (MemoryPlace language.operands.Ty))} {vs2 : List language.operands.Val}
      {s m n : MemoryRegisters language profile},
      memory.WriteParams ps1 vs1 s m false ceiling → memory.WriteParams ps2 vs2 m n false ceiling →
      memory.WriteParams (ps1 ++ ps2) (vs1 ++ vs2) s n false ceiling
  | [], [], _, _, s, m, n, h1, h2 => by cases h1; simpa using h2
  | [], _ :: _, _, _, _, _, _, h1, _ => nomatch h1
  | _ :: _, [], _, _, _, _, _, h1, _ => by cases h1
  | ⟨_, _⟩ :: _, _ :: _, _, _, _, _, _, h1, h2 => by
    obtain ⟨started, stored, hBeg, hWr, hRest⟩ := WriteParams.cons_inv h1
    exact .cons hBeg hWr (WriteParams.append_of hRest h2)

theorem capsOf_append : ∀ (r1 r2 : List (Sigma (SSAValue language.operands.Ty)))
    (v1 v2 : List language.operands.Val), r1.length = v1.length →
    capsOf r1 v1 ++ capsOf r2 v2 = capsOf (r1 ++ r2) (v1 ++ v2)
  | [], _, [], _, _ => rfl
  | _ :: rs, r2, _ :: vs, v2, h => by
    simp only [capsOf, List.cons_append, List.zipWith_cons_cons, List.cons.injEq, true_and]
    exact capsOf_append rs r2 vs v2 (by simpa using h)

/-- The capture registers of jump slots, as registers. -/
def jumpTargets (js : List (JumpSlotG language.operands.Ty Src language.operands.Val)) :
    List (Sigma (SSAValue language.operands.Ty)) :=
  js.map fun j => ⟨j.ty, j.p⟩

theorem capsOf_jump : ∀ (js : List (JumpSlotG language.operands.Ty Src language.operands.Val)),
    capsOf (jumpTargets js) (jumpVals js) = jumpPend js
  | [] => rfl
  | j :: rest => by
    simp only [jumpTargets, List.map_cons, jumpVals, capsOf, List.zipWith_cons_cons, jumpPend]
    exact congrArg _ (capsOf_jump rest)

theorem jumpTargets_length (js : List (JumpSlotG language.operands.Ty Src language.operands.Val)) :
    (jumpTargets js).length = (jumpVals js).length := by
  induction js with
  | nil => rfl
  | cons j rest ih => simp [jumpTargets, jumpVals] at ih ⊢; exact ih

theorem jumpTargets_params (base : Nat) (js : List (JumpSlotG language.operands.Ty Src language.operands.Val)) :
    (jumpTargets js).map (fun c => (⟨c.1, BIR.register base c.2⟩ : Sigma (MemoryPlace _))) =
      jumpParams base js := by
  induction js with
  | nil => rfl
  | cons j rest ih => simp [jumpTargets, jumpParams] at ih ⊢; exact ih

/-- `StateRel` reads `pending` only through membership and the distinctness of its
registers, so any permutation of it relates the same states. -/
theorem StateRel.pending_perm {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pend pend' : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho pend q q') (hP : pend.Perm pend') :
    StateRel mem rv base rho pend' q q' :=
  { hRel with
    pendingAgree := fun e he => hRel.pendingAgree e (hP.mem_iff.mpr he)
    pendingNodup := (hP.map _).nodup_iff.mp hRel.pendingNodup
    pendingDisjointRho := fun e he => hRel.pendingDisjointRho e (hP.mem_iff.mpr he)
    linearOwned := fun w wTy h1 h2 h3 =>
      (hRel.linearOwned w wTy h1 h2 h3).imp (fun ⟨val, hv⟩ => ⟨val, hP.mem_iff.mp hv⟩) id }

/-- With no pending register, `StateRel` reads `rho` only at the initialized typed virtual roots
it tracks. A new `rho'` may drop a Copy root (prune it), so `rho' z = rho z` is needed only at
the roots `rho'` tracks. -/
theorem StateRel.rho_congr {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho rho' : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hRel : StateRel mem rv base rho [] q q')
    (hEq : ∀ z ty, mem.classAt q.frame z = some .virtual → mem.rootType q.frame z = some ty →
      z ∈ q.initialized → (language.operands.isCopy ty = true → rho' z ≠ none) → rho' z = rho z) :
    StateRel mem rv base rho' [] q q' :=
  have hLin : ∀ ty, language.operands.isCopy ty = false →
      language.operands.isCopy ty = true → False := fun _ h1 h2 => by rw [h1] at h2; cases h2
  { hRel with
    virtAgree := fun x ty hx hTy hxI hTrk => by
      have hE := hEq x ty hx hTy hxI hTrk
      rw [hE]; exact hRel.virtAgree x ty hx hTy hxI (hE ▸ hTrk)
    pendingDisjointRho := fun _ h => nomatch h
    linearOwned := fun w wTy h1 h2 h3 => by
      rcases hRel.linearOwned w wTy h1 h2 h3 with h | ⟨x, hx, hT, hI, hR⟩
      · exact Or.inl h
      · exact Or.inr ⟨x, hx, hT, hI, by
          rw [hEq x wTy hx hT hI (fun hc => (hLin wTy h2 hc).elim)]; exact hR⟩
    linearRhoUnique := fun x z tx tz vx vz hxC hzC hxT hzT hxL hzL hxI hzI hxR hzR hS =>
      hRel.linearRhoUnique x z tx tz vx vz hxC hzC hxT hzT hxL hzL hxI hzI
        (by rw [← hEq x tx hxC hxT hxI (fun hc => (hLin tx hxL hc).elim)]; exact hxR)
        (by rw [← hEq z tz hzC hzT hzI (fun hc => (hLin tz hzL hc).elim)]; exact hzR) hS }

/-- Erasing and then re-pointing the same roots is re-pointing them. -/
theorem rhoJump_ghostRho (js : List (JumpSlotG language.operands.Ty Src language.operands.Val))
    (hNd : (jumpXs js).Nodup) (rho : Rho language.operands.Ty lang.literal) :
    rhoJump (ghostRho rho js) js = rhoJump rho js := by
  funext z
  by_cases hz : z ∈ jumpXs js
  · obtain ⟨j, hj, rfl⟩ := mem_jumpXs_iff.mp hz
    rw [rhoJump_at js _ j hNd hj, rhoJump_at js _ j hNd hj]
  · rw [rhoJump_ne js _ z hz, rhoJump_ne js _ z hz]
    exact ghostRho_eq js rho z (fun j hj _ hEq => hz (hEq ▸ mem_jumpXs hj))

/-! ## Edge step 1 with carried roots: the capture jump also captures them -/

/-- **The capture split with carried roots.** From a checkpoint at the source terminator, the
`RegView` enters the split block `S`, runs its `jumpArg` loads, and takes one capture jump to
`C`. The jump reads the source arguments and then each carried root's current register `j.c`
(`captureReads`; a carried source is a register or a literal, gap 4), and writes `C`'s
parameters: the argument captures `capRegs`, then the carried captures `j.p`. `Memory` does not step. `R` holds with `preOps` the `Memory` reads of the
source arguments, `pending` the argument captures, and `rho` re-pointing each carried root to
its capture register (`rhoJump rho1 jsC`). For a carried root the capture read is a ghost
read: a `.copy` keeps the root, and a `.move` takes it out and puts it back at once. A literal
source is a `.copy`: it has a `Copy` type (`hCLit`). -/
theorem capture_carried_split {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' qM : MemoryRegisters language profile}
    {siteOf : Nat → CFGSite} (site : CFGSite) {S C : BlockId}
    {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {vals : List language.operands.Val}
    {blkS blkC : MemoryBlock lang}
    (capRegs : List (Sigma (SSAValue language.operands.Ty)))
    (jsC : List (CaptureSlot language.operands.Ty lang.literal language.operands.Val))
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hCompat : FrameCompat mem rv q.frame base)
    (hR0 : R mem rv base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem rv q.frame base rho0 loads [])
    (hArgsRen : ArgsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hCapTy : ∀ c ∈ capRegs ++ jumpTargets jsC,
      rv.metaView.rootType q.frame ⟨base + c.2.id⟩ = some c.1)
    (hCapFresh : ∀ c ∈ capRegs ++ jumpTargets jsC, ∀ x sr, rho1 x = some sr →
      match sr.2 with | .value v => v.id ≠ c.2.id | .literal _ => True)
    (hCapNodup : ((capRegs ++ jumpTargets jsC).map fun c => c.2.id).Nodup)
    (hBlockS : ∀ s : MemoryRegisters language profile, s.frame = q.frame →
      rv.metaView.blockAt { s with block := S } = some blkS)
    (hParamsS : blkS.params = [])
    (hBlockC : ∀ s : MemoryRegisters language profile, s.frame = q.frame →
      rv.metaView.blockAt { s with block := C } = some blkC)
    (hParamsC : blkC.params =
      (capRegs ++ jumpTargets jsC).map fun c => ⟨c.1, BIR.register base c.2⟩)
    (hTysC : tys = capRegs.map Sigma.fst)
    (hMemRead : mem.readArgs mArgs q = some (vals, qM))
    -- the carried roots, after the argument reads
    (hCRho : ∀ j ∈ jsC, rho1 j.x = some ⟨j.ty, j.c⟩)
    (hCLit : ∀ j ∈ jsC, ∀ lit, j.c = .literal lit → language.operands.isCopy j.ty = true)
    (hCX : ∀ j ∈ jsC, mem.classAt q.frame j.x = some .virtual ∧
      mem.rootType q.frame j.x = some j.ty ∧ j.x ∈ qM.live ∧ j.x ∈ qM.initialized ∧
      AList.lookup qM.virtualValues j.x = some j.v)
    (hCXNodup : (jumpXs jsC).Nodup) :
    ∃ qS' qL' qC',
      rv.metaView.Transfer ⟨S, []⟩ q' qS' false ∧
      ExecSyntheticLoads rv base loads qS' qL' ∧
      rv.metaView.Transfer ⟨C, (decodeArgs base sArgs).memoryReads ++ captureReads (lang := lang) base jsC⟩
        qL' qC' false ∧
      ∃ caps : Pending language.operands.Ty language.operands.Val,
        caps.map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue language.operands.Ty))) = capRegs ∧
        R mem rv base (rhoJump rho1 jsC) mArgs.memoryReads caps q qC' := by
  have hRel0 := R.to_checkpoint hR0
  have hF' : q'.frame = q.frame := hRel0.frameEq
  -- enter `S`
  have hEnter : rv.metaView.Transfer ⟨S, []⟩ q' { q' with block := S, instruction := 0 } false := by
    refine ⟨[], q', blkS, rfl, hBlockS q' hF', by simp [hParamsS], ?_⟩
    show rv.metaView.WriteParams blkS.params [] _ _ false
    rw [hParamsS]; exact .nil _
  have hRS : R mem rv base rho0 [] [] q { q' with block := S, instruction := 0 } :=
    R.of_checkpoint (hRel0.with_pc q.block q.instruction S 0)
  have hWFS' : rv.metaView.StateWF { q' with block := S, instruction := 0 } := hWF'.congr
  -- the loads
  obtain ⟨vsL, qLm, hLoadReads⟩ :=
    readArgs_loads_readable hWF.memMicroInv (loadsWellFormed_isMatRead hLoadsWF) hArgsRen hArgsReady hMemRead
  obtain ⟨qL', hExec⟩ := synthetic_loads_prefix_progress hVF hVF' loads (preOps := []) (pending := [])
    hCompat hRS hWF hWFS' hLoadsWF (by simpa using hLoadReads)
  obtain ⟨pendNew, hRL, hPM, _, hFL⟩ :=
    synthetic_loads_prefix_simulates (preOps := []) (pending := []) hVF hVF' hCompat hRS hWF hWFS'
      hLoadsWF hExec
  have hWFL' : rv.metaView.StateWF qL' := hExec.stateWF hVF' hWFS'
  simp only [List.nil_append] at hRL
  -- the argument reads
  obtain ⟨afterRead', hRead'⟩ :=
    readArgs_mixed_progress (values := vals) hVF hVF' hCompat hWF hWFL' (loadsWellFormed_isMatRead hLoadsWF) hRL hPM
      hArgsRen hArgsReady hMemRead
  obtain ⟨afterReads, hReadMem, hRelReads, hFReads, hFReads', _⟩ :=
    readArgs_mixed_simulates hVF hVF' hCompat hWF hWFL' (loadsWellFormed_isMatRead hLoadsWF) hRL hPM hArgsRen
      hArgsReady hRead'
  rw [hMemRead] at hReadMem
  obtain ⟨-, rfl⟩ := Prod.mk.inj (Option.some.inj hReadMem)
  have hWFM : mem.StateWF qM := hWF.readArgs hVF hMemRead
  have hWFA' : rv.metaView.StateWF afterRead' := hWFL'.readArgs hVF' hRead'
  have hFA' : afterRead'.frame = q.frame := hFReads'.trans (hFL.trans hF')
  have hCompatM : FrameCompat mem rv qM.frame base := hFReads ▸ hCompat
  have hCXM : ∀ j ∈ jsC, mem.classAt qM.frame j.x = some .virtual ∧
      mem.rootType qM.frame j.x = some j.ty ∧ j.x ∈ qM.live ∧ j.x ∈ qM.initialized ∧
      AList.lookup qM.virtualValues j.x = some j.v := fun j hj => by
    obtain ⟨h1, h2, h3⟩ := hCX j hj; exact ⟨hFReads ▸ h1, hFReads ▸ h2, h3⟩
  -- the carried ghost reads
  obtain ⟨qr', hReadC⟩ := ghost_jump_reads_progress site hVF hVF' jsC hCompatM hRelReads hWFM hWFA' hCRho hCLit hCXM hCXNodup
  obtain ⟨-, hRelG⟩ := ghost_jump_reads site hVF hVF' jsC hCompatM hRelReads hWFM hWFA' hCRho hCLit hCXM hCXNodup hReadC
  let g := ghostState qM jsC
  have hGF : g.frame = qM.frame := (ghostState_frame jsC qM).1
  have hGL : g.live = qM.live := (ghostState_frame jsC qM).2
  have hGInit := ghostState_init jsC qM hWFM.current.initNodup
  have hCompatG : FrameCompat mem rv g.frame base := hGF ▸ hCompatM
  have hFR' : qr'.frame = q.frame := (readOperands_frame hReadC).trans hFA'
  -- the capture writes: argument captures, then carried captures
  let regs := capRegs ++ jumpTargets jsC
  let valsAll := vals ++ jumpVals jsC
  have hLenA : capRegs.length = vals.length := by
    have h := readArgs_length _ hRead'
    rw [hTysC, List.length_map] at h; exact h
  have hLen : regs.length = valsAll.length := by
    simp only [regs, valsAll, List.length_append, hLenA, jumpTargets_length]
  have hFreshG : ∀ c ∈ regs, ∀ x sr, ghostRho rho1 jsC x = some sr →
      match sr.2 with | .value v => v.id ≠ c.2.id | .literal _ => True :=
    fun c hc x sr h => hCapFresh c hc x sr (ghostRho_some jsC rho1 x sr h)
  have hRelGC := hRelG.with_pc g.block g.instruction C 0
  have hWFG : mem.StateWF g := hWFM.ghostState jsC
  have hWFR' : rv.metaView.StateWF { qr' with block := C, instruction := 0 } :=
    (hWFA'.readOperands hVF' hReadC).1.congr
  obtain ⟨n, hWP⟩ := writeParams_registers_progress hCompatG regs valsAll hRelGC hWFR' hLen
    (fun c hc => hGF ▸ hFReads ▸ hCapTy c hc) hFreshG (fun _ _ _ h => nomatch h) hCapNodup
  have hRegs := capsOf_regs regs valsAll hLen
  have hMemC : ∀ e ∈ capsOf regs valsAll,
      (⟨e.1, e.2.1⟩ : Sigma (SSAValue language.operands.Ty)) ∈ regs :=
    fun e he => hRegs ▸ List.mem_map_of_mem he
  have hWP' : rv.metaView.WriteParams
      ((capsOf regs valsAll).map fun e => ⟨e.1, BIR.register base e.2.1⟩)
      ((capsOf regs valsAll).map fun e => e.2.2)
      { qr' with block := C, instruction := 0 } n false := by
    rw [capsOf_params regs valsAll base hLen, capsOf_vals regs valsAll hLen]; exact hWP
  have hRelW := writeParams_pending_registers hCompatG (capsOf regs valsAll) hRelGC hWFR'
    (fun e he => hGF ▸ hFReads ▸ (hCompat.regVirtual _ _ (hCapTy _ (hMemC e he))).1)
    (fun e he => hFreshG _ (hMemC e he))
    (fun _ _ _ h => nomatch h)
    (by
      have hIds : (capsOf regs valsAll).map (fun e => e.2.1.id) = regs.map fun c => c.2.id := by
        conv => rhs; rw [← hRegs]
        rw [List.map_map]; rfl
      rw [hIds]; exact hCapNodup) hWP'
  rw [List.nil_append, ← capsOf_append capRegs (jumpTargets jsC) vals (jumpVals jsC) hLenA,
    capsOf_jump] at hRelW
  have hRelP := hRelW.pending_perm (List.perm_append_comm)
  -- attach each carried root to its capture register
  have hRelA := attach_jump (tail := capsOf capRegs vals) jsC hRelP hWFG (fun j hj => by
      obtain ⟨hCls, hTy, hLive, hInit, hVal⟩ := hCXM j hj
      refine ⟨hGF ▸ hCls, hGF ▸ hTy, hGL ▸ hLive, fun hc => ?_, fun hc hIn => ?_⟩
      · rw [ghostState_vv jsC qM j.x (fun j' hj' hc' hEq => by
          rw [jumpXs_inj hCXNodup hj hj' hEq] at hc'; rw [hc'] at hc; cases hc)]
        exact hVal
      · exact ((hGInit j.x).mp hIn).2 j hj hc rfl)
    hCXNodup
  have hRelN := ghost_attach_back jsC hRelA hWFM hCXNodup
    (fun j hj => (hCXM j hj).2.2.2.1) (fun j hj => (hCXM j hj).2.2.2.2)
  rw [rhoJump_ghostRho jsC hCXNodup] at hRelN
  refine ⟨_, qL', n, hEnter, hExec, ⟨valsAll, qr', blkC, ?_, hBlockC qL' (hFL.trans hF'), ?_, ?_⟩,
    capsOf capRegs vals, capsOf_regs capRegs vals hLenA, qM, vals, ?_, capsOf_vals capRegs vals hLenA,
    hRelN⟩
  · refine readOperands_append_of ?_ hReadC
    rw [← readArgs_eq_readOperands]; exact hRead'
  · rw [List.map_append, Args.memoryReads_types, hParamsC, hTysC, List.map_append]
    simp only [captureReads, jumpTargets, List.map_map, List.map_append, Function.comp_def]
  · show rv.metaView.WriteParams blkC.params valsAll _ n false
    rw [hParamsC]; exact hWP
  · rw [← readArgs_eq_readOperands]; exact hMemRead

/-! ## The whole edge with carried roots -/

/-- One carried root of an edge: root `x` of type `ty` with value `v`, read at the edge source
from `cur`, captured into `cap` by the capture jump, and written to the target's header
register `param` by the register jump.

`cur` is the root's `rho` entry after the argument reads, an `SSARead` (gap 4): a register,
or a literal when the predecessor binds the root to a literal. A literal source is just a
header argument of the capture jump; there is no separate materialization step. A literal
root has a `Copy` type. If every predecessor binds the root to the same literal, the root
need not be carried: the target's entry `rho` maps it to that literal and every edge agrees
with it (`EdgeRenaming.agree`). -/
structure CarriedSlot (Ty : Type) (Literal : Ty → Type) (Val : Type) where
  ty : Ty
  x : PlaceId
  cur : SSARead Ty Literal ty
  cap : SSAValue Ty ty
  param : SSAValue Ty ty
  v : Val

namespace CarriedSlot
variable {Ty Val : Type} {Literal : Ty → Type}
/-- The capture jump's view of the slot (`cur → cap`). -/
def capture (k : CarriedSlot Ty Literal Val) : JumpSlotG Ty (SSARead Ty Literal) Val :=
  ⟨k.ty, k.x, k.cur, k.cap, k.v⟩
/-- The register jump's view of the slot (`cap → param`). -/
def header (k : CarriedSlot Ty Literal Val) : JumpSlot Ty Val := ⟨k.ty, k.x, k.cap, k.param, k.v⟩
end CarriedSlot

/-- The capture jump's reads of the carried roots. -/
theorem captureReads_carried (base : Nat)
    (ks : List (CarriedSlot language.operands.Ty lang.literal language.operands.Val)) :
    captureReads (lang := lang) base (ks.map CarriedSlot.capture) =
      ks.map fun k => ⟨k.ty, BIR.registerRead (lang := lang) base k.cur⟩ := by
  simp [captureReads, CarriedSlot.capture]

theorem jumpXs_capture (ks : List (CarriedSlot language.operands.Ty lang.literal language.operands.Val)) :
    jumpXs (ks.map CarriedSlot.capture) = ks.map CarriedSlot.x := by
  induction ks with
  | nil => rfl
  | cons k rest ih => simp only [List.map_cons, jumpXs, CarriedSlot.capture]; rw [ih]

theorem jumpXs_header (ks : List (CarriedSlot language.operands.Ty lang.literal language.operands.Val)) :
    jumpXs (ks.map CarriedSlot.header) = ks.map CarriedSlot.x := by
  induction ks with
  | nil => rfl
  | cons k rest ih => simp only [List.map_cons, jumpXs, CarriedSlot.header]; rw [ih]

theorem jumpXs_append (a b : List (JumpSlotG language.operands.Ty Src language.operands.Val)) :
    jumpXs (a ++ b) = jumpXs a ++ jumpXs b := by
  induction a with
  | nil => rfl
  | cons j rest ih => simp only [List.cons_append, jumpXs]; rw [ih]

/-- `rhoAfter` reads `rho` only at the root it is asked about. -/
theorem rhoAfter_congr {Ty Val : Type} {Literal : Ty → Type} :
    ∀ (rho rho' : Rho Ty Literal) (slots : List (EdgeSlot Ty Val)) (z : PlaceId),
      rho z = rho' z → EdgeSlot.rhoAfter rho slots z = EdgeSlot.rhoAfter rho' slots z
  | _, _, [], _, h => h
  | rho, rho', .mat .. :: rest, z, h => rhoAfter_congr rho rho' rest z h
  | rho, rho', .virt ty x c _ :: rest, z, h => by
    simp only [EdgeSlot.rhoAfter]
    refine rhoAfter_congr _ _ rest z ?_
    by_cases hz : z = x
    · subst hz; simp [updateRho]
    · simp [updateRho, hz, h]

/-- **The mixed edge with carried roots, from checkpoint to checkpoint.** If `Memory` takes the
source edge without exhaustion, the `RegView` runs the per-edge split. The capture jump
captures the arguments and every carried root, the materialized `transfer` runs, and the
register jump writes every header register of the target: the virtual parameters' (`js`) and
the carried roots' (`ks`). `R` holds again at the target. Every re-pointed root, parameter or
carried, is aliased to its header register, and every other initialized virtual root is
aliased as after the `Memory` edge. -/
theorem mixed_edge_carried_simulates {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' qMid n : MemoryRegisters language profile}
    {siteOf : Nat → CFGSite} (captureSite jumpSite : CFGSite) {S C T : BlockId}
    {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {vals : List language.operands.Val}
    {blkS blkC blkT : MemoryBlock lang} {blkM : MemoryBlock lang}
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (js : List (JumpSlot language.operands.Ty language.operands.Val))
    (ks : List (CarriedSlot language.operands.Ty lang.literal language.operands.Val))
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hCompat : FrameCompat mem rv q.frame base)
    (hR0 : R mem rv base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    -- the source arguments and their split-block loads
    (hLoadsWF : LoadsWellFormed mem rv q.frame base rho0 loads [])
    (hArgsRen : ArgsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    -- the capture registers: one per target parameter, then one per carried root
    (hCapTy : ∀ c ∈ (EdgeSlot.allCaps slots).map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue _))) ++
        jumpTargets (ks.map CarriedSlot.capture),
      rv.metaView.rootType q.frame ⟨base + c.2.id⟩ = some c.1)
    (hCapFresh : ∀ c ∈ (EdgeSlot.allCaps slots).map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue _))) ++
        jumpTargets (ks.map CarriedSlot.capture), ∀ x sr, rho1 x = some sr →
      match sr.2 with | .value v => v.id ≠ c.2.id | .literal _ => True)
    (hCapNodup : (((EdgeSlot.allCaps slots).map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue _))) ++
        jumpTargets (ks.map CarriedSlot.capture)).map fun c => c.2.id).Nodup)
    (hBlockS : ∀ s : MemoryRegisters language profile, s.frame = q.frame →
      rv.metaView.blockAt { s with block := S } = some blkS)
    (hParamsS : blkS.params = [])
    (hBlockC : ∀ s : MemoryRegisters language profile, s.frame = q.frame →
      rv.metaView.blockAt { s with block := C } = some blkC)
    (hParamsC : blkC.params =
      ((EdgeSlot.allCaps slots).map (fun e => (⟨e.1, e.2.1⟩ : Sigma (SSAValue _))) ++
        jumpTargets (ks.map CarriedSlot.capture)).map fun c => ⟨c.1, BIR.register base c.2⟩)
    (hTys : tys = (EdgeSlot.allCaps slots).map Sigma.fst)
    -- the `Memory` edge
    (hRead : mem.readOperands mArgs.memoryReads q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hBlockM : mem.blockAt { q with block := T } = some blkM)
    (hParamsM : blkM.params = slots.map EdgeSlot.memParam)
    (hOK : SlotsOK mem qMid slots)
    (hT : mem.Transfer ⟨T, mArgs.memoryReads⟩ q n false)
    -- the carried roots: bound after the argument reads, read from `cur`, not parameters
    (hKRho : ∀ k ∈ ks, rho1 k.x = some ⟨k.ty, k.cur⟩)
    (hKLit : ∀ k ∈ ks, ∀ lit, k.cur = .literal lit → language.operands.isCopy k.ty = true)
    (hKX : ∀ k ∈ ks, mem.classAt q.frame k.x = some .virtual ∧
      mem.rootType q.frame k.x = some k.ty ∧ k.x ∈ qMid.live ∧ k.x ∈ qMid.initialized ∧
      AList.lookup qMid.virtualValues k.x = some k.v)
    (hKNotParam : ∀ k ∈ ks, ∀ sl ∈ slots, sl.root ≠ k.x)
    -- the register jump to every header register of the target
    (hJs : ∀ j ∈ js, EdgeSlot.virt j.ty j.x j.c j.v ∈ slots)
    (hXNodup : (jumpXs (js ++ ks.map CarriedSlot.header)).Nodup)
    (hPTy : ∀ j ∈ js ++ ks.map CarriedSlot.header,
      rv.metaView.rootType q.frame ⟨base + j.p.id⟩ = some j.ty)
    (hPNodup : ((js ++ ks.map CarriedSlot.header).map fun j => j.p.id).Nodup)
    (hPC : ∀ j ∈ js ++ ks.map CarriedSlot.header, ∀ j' ∈ js ++ ks.map CarriedSlot.header,
      j'.c.id ≠ j.p.id)
    (hPFresh : ∀ j ∈ js ++ ks.map CarriedSlot.header, ∀ z ∈ n.initialized,
      mem.classAt q.frame z = some .virtual →
      ∀ tz (r : SSAValue language.operands.Ty tz),
        EdgeSlot.rhoAfter (rhoJump rho1 (ks.map CarriedSlot.capture)) slots z = some ⟨tz, .value r⟩ →
        r.id = j.p.id → z ∈ jumpXs (js ++ ks.map CarriedSlot.header))
    (hBlockT : ∀ s : MemoryRegisters language profile, s.frame = q.frame →
      rv.metaView.blockAt { s with block := T } = some blkT)
    (hParamsT : blkT.params = jumpParams base (js ++ ks.map CarriedSlot.header)) :
    ∃ qS' qL' qC' qa qt n'' vs,
      rv.metaView.Transfer ⟨S, []⟩ q' qS' false ∧
      ExecSyntheticLoads rv base loads qS' qL' ∧
      rv.metaView.Transfer ⟨C, (decodeArgs base sArgs).memoryReads ++
        ks.map fun k => ⟨k.ty, BIR.registerRead (lang := lang) base k.cur⟩⟩ qL' qC' false ∧
      rv.metaView.readOperands (EdgeSlot.capReads (lang := lang) base slots) qC' = some (vs, qa) ∧
      rv.metaView.ParamOutcome
        ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs qa qt false ∧
      rv.metaView.Transfer ⟨T, jumpReads (lang := lang) base (js ++ ks.map CarriedSlot.header)⟩
        qt n'' false ∧
      ∃ rho' : Rho language.operands.Ty lang.literal,
        R mem rv base rho' [] [] n n'' ∧
        (∀ j ∈ js ++ ks.map CarriedSlot.header, rho' j.x = some ⟨j.ty, .value j.p⟩) ∧
        (∀ z, mem.classAt n.frame z = some .virtual → z ∈ n.initialized →
          z ∉ jumpXs (js ++ ks.map CarriedSlot.header) →
          rho' z = EdgeSlot.rhoAfter rho1 slots z) := by
  let jsC := ks.map CarriedSlot.capture
  let jsAll := js ++ ks.map CarriedSlot.header
  let capRegs : List (Sigma (SSAValue language.operands.Ty)) :=
    (EdgeSlot.allCaps slots).map fun e => ⟨e.1, e.2.1⟩
  have hTysC : tys = capRegs.map Sigma.fst := by rw [hTys]; simp [capRegs]
  have hMemRead : mem.readArgs mArgs q = some (vals, qMid) := by
    rw [readArgs_eq_readOperands]; exact hRead
  have hKXNodup : (jumpXs jsC).Nodup := by
    have h := hXNodup
    rw [jumpXs_append, jumpXs_header] at h
    rw [jumpXs_capture]; exact (List.nodup_append.mp h).2.1
  -- step 1: the capture split, with the carried roots
  obtain ⟨qS', qL', qC', hEnter, hLoads, hCap, caps, hRegs, hR1⟩ :=
    capture_carried_split captureSite capRegs jsC hVF hVF' hCompat hR0 hWF hWF' hLoadsWF hArgsRen hArgsReady
      hCapTy hCapFresh hCapNodup hBlockS hParamsS hBlockC hParamsC hTysC hMemRead
      (fun j hj => by
        obtain ⟨k, hk, rfl⟩ := List.mem_map.mp hj; exact hKRho k hk)
      (fun j hj => by
        obtain ⟨k, hk, rfl⟩ := List.mem_map.mp hj; exact hKLit k hk)
      (fun j hj => by
        obtain ⟨k, hk, rfl⟩ := List.mem_map.mp hj; exact hKX k hk)
      hKXNodup
  rw [captureReads_carried] at hCap
  let rhoC := rhoJump rho1 jsC
  obtain ⟨qMid1, preVals, hRead1, hPV, hRel1⟩ := hR1
  rw [hRead] at hRead1
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hRead1)
  have hCaps : caps = EdgeSlot.allCaps slots := pending_ext _ _ hRegs (hPV.trans hVals.symm)
  subst hCaps
  have hWFC' : rv.metaView.StateWF qC' :=
    (hLoads.stateWF hVF' (hWF'.transfer hVF' hEnter)).transfer hVF' hCap
  -- step 2: the materialized `transfer` (the `Memory` edge)
  obtain ⟨vs, qa, qt, hReadT, hPOT, hRel2, hFN, -, -⟩ :=
    edge_transfer_progress (rho := rhoC) slots ⟨T, mArgs.memoryReads⟩ hVF hVF' hCompat hRead hVals hRel1
      hWF hWFC' hBlockM hParamsM hOK hT
  have hNd := SlotsOK.nodup slots hOK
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
  -- the carried roots after the `Memory` edge: untouched
  have hKN : ∀ k ∈ ks, k.x ∈ n.live ∧ k.x ∈ n.initialized ∧
      AList.lookup n.virtualValues k.x = some k.v := by
    intro k hk
    obtain ⟨-, -, hL, hI, hV⟩ := hKX k hk
    obtain ⟨hL2, hI2, hV2⟩ := writeParams_other_facts k.x _ _ hWPM (fun p hp hpx => by
      obtain ⟨sl, hsl, rfl⟩ := List.mem_map.mp hp
      apply hKNotParam k hk sl hsl
      cases sl <;> exact hpx)
    exact ⟨hL2 hL, hI2 hI, by rw [hV2]; exact hV⟩
  -- step 3: the register jump
  have hCompatN : FrameCompat mem rv n.frame base := hFN ▸ hCompat
  have hWFN : mem.StateWF n := hWF.transfer hVF hT
  have hWFT' : rv.metaView.StateWF qt := (hWFC'.readOperands hVF' hReadT).1.paramOutcome hPOT
  have hQT : qt.frame = q.frame := hRel2.frameEq.trans hFN
  have hRhoC : ∀ k ∈ ks, rhoC k.x = some ⟨k.ty, .value k.cap⟩ := fun k hk =>
    rhoJump_at jsC rho1 k.capture hKXNodup (List.mem_map_of_mem hk)
  have hKSlot : ∀ k ∈ ks, ∀ ty x (c : SSAValue language.operands.Ty ty) v,
      EdgeSlot.virt ty x c v ∈ slots → x ≠ k.x :=
    fun k hk ty x c v hm => hKNotParam k hk _ hm
  have hRho2 : ∀ j ∈ jsAll, EdgeSlot.rhoAfter rhoC slots j.x = some ⟨j.ty, .value j.c⟩ := by
    intro j hj
    rcases List.mem_append.mp hj with hj | hj
    · exact rhoAfter_virt rhoC slots hNd j.ty j.x j.c j.v (hJs j hj)
    · obtain ⟨k, hk, rfl⟩ := List.mem_map.mp hj
      show EdgeSlot.rhoAfter rhoC slots k.x = some ⟨k.ty, .value k.cap⟩
      rw [rhoAfter_ne rhoC slots k.x (hKSlot k hk)]
      exact hRhoC k hk
  have hX : ∀ j ∈ jsAll, mem.classAt n.frame j.x = some .virtual ∧
      mem.rootType n.frame j.x = some j.ty ∧ j.x ∈ n.live ∧ j.x ∈ n.initialized := by
    intro j hj
    rcases List.mem_append.mp hj with hj | hj
    · obtain ⟨hC, hTy⟩ := SlotsOK.virt_mem slots hOK j.ty j.x j.c j.v (hJs j hj)
      obtain ⟨hL, hI, -⟩ := hVirt j.ty j.x j.c j.v (hJs j hj)
      have hFQ : qMid.frame = q.frame := readOperands_frame hRead
      rw [hFQ] at hC hTy
      exact ⟨hFN ▸ hC, hFN ▸ hTy, hL, hI⟩
    · obtain ⟨k, hk, rfl⟩ := List.mem_map.mp hj
      obtain ⟨hC, hTy, -⟩ := hKX k hk
      obtain ⟨hL, hI, -⟩ := hKN k hk
      exact ⟨hFN ▸ hC, hFN ▸ hTy, hL, hI⟩
  have hXVals : ∀ j ∈ jsAll, AList.lookup n.virtualValues j.x = some j.v := by
    intro j hj
    rcases List.mem_append.mp hj with hj | hj
    · exact (hVirt j.ty j.x j.c j.v (hJs j hj)).2.2
    · obtain ⟨k, hk, rfl⟩ := List.mem_map.mp hj
      exact (hKN k hk).2.2
  obtain ⟨n'', hJump⟩ := register_jump_progress jumpSite jsAll hVF hVF' hCompatN hRel2 hWFN hWFT' hRho2 hX hXNodup hXVals
    (fun j hj => hFN ▸ hPTy j hj) hPNodup hPC (fun j hj z hz hzC => hPFresh j hj z hz (hFN ▸ hzC))
    (hBlockT qt hQT) hParamsT
  obtain ⟨rho', hRelF, hAt, hOther⟩ := register_jump_simulates jumpSite jsAll hVF hVF' hCompatN hRel2 hWFN hWFT' hRho2 hX
    hXNodup hXVals (fun j hj => (hCompatN.regVirtual j.p.id j.ty (hFN ▸ hPTy j hj)).1) hPNodup hPC
    (fun j hj z hz hzC => hPFresh j hj z hz (hFN ▸ hzC)) hJump (hBlockT qt hQT) hParamsT
  refine ⟨qS', qL', qC', qa, qt, n'', vs, hEnter, hLoads, hCap, hReadT, hPOT, hJump,
    rho', R.of_checkpoint hRelF, hAt, fun z hzC hzI hzX => ?_⟩
  rw [hOther z hzC hzI hzX]
  refine rhoAfter_congr _ _ slots z (rhoJump_ne jsC rho1 z ?_)
  rw [jumpXs_capture]
  intro hz
  apply hzX
  rw [jumpXs_append, jumpXs_header]
  exact List.mem_append_right _ hz

/-! ## The static side condition and join consistency -/

/-- Renaming the source arguments only drops entries of `rho` (a `.move` clears its root). -/
theorem ReadRenames.sub {site : CFGSite} {rho rho' : Rho language.operands.Ty lang.literal}
    {ty : language.operands.Ty} {m : MemoryRead language.operands.Ty lang.literal ty}
    {ls : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sr : SSARead language.operands.Ty lang.literal ty}
    (h : ReadRenames site rho m ls sr rho') : ∀ z e, rho' z = some e → rho z = some e := by
  cases h with
  | literal => exact fun _ _ h => h
  | virtualCopy => exact fun _ _ h => h
  | virtualMove x =>
    intro z e hz
    by_cases hzx : z = x
    · simp [updateRho, hzx] at hz
    · simpa [updateRho, hzx] using hz
  | materializedLoad => exact fun _ _ h => h

theorem ArgsRename.sub {siteOf : Nat → CFGSite} {opIdx : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    (h : ArgsRename siteOf opIdx rho0 mArgs loads sArgs rho1) :
    ∀ z e, rho1 z = some e → rho0 z = some e := by
  induction h with
  | nil => exact fun _ _ h => h
  | cons hHead _ ih => exact fun z e hz => hHead.sub z e (ih z e hz)

/-- **The static edge side condition (the set-valued `DefNonInterfering`).** On the edge
source's `rho`, no root outside the re-pointed set `X` is aliased to a header register in
`P`. With `X = jumpXs` of the register jump (the parameters and the carried roots) and `P`
their header registers (`entryRho T '' X`), this is a check on the renaming witness. -/
theorem pfresh_of_static {mem : Memory lang profile} {fn : FnId}
    {rho0 rho1 : Rho language.operands.Ty lang.literal} {n : MemoryRegisters language profile}
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (js : List (JumpSlot language.operands.Ty language.operands.Val))
    (ks : List (CarriedSlot language.operands.Ty lang.literal language.operands.Val))
    (hStatic : RootsNonInterfering rho0 (jumpXs (js ++ ks.map CarriedSlot.header))
      ((js ++ ks.map CarriedSlot.header).map fun j => j.p.id))
    (hSub : ∀ z e, rho1 z = some e → rho0 z = some e)
    (hSlotsJs : ∀ ty x (c : SSAValue language.operands.Ty ty) v,
      EdgeSlot.virt ty x c v ∈ slots → x ∈ jumpXs js) :
    ∀ j ∈ js ++ ks.map CarriedSlot.header, ∀ z ∈ n.initialized, mem.classAt fn z = some .virtual →
      ∀ tz (r : SSAValue language.operands.Ty tz),
        EdgeSlot.rhoAfter (rhoJump rho1 (ks.map CarriedSlot.capture)) slots z = some ⟨tz, .value r⟩ →
        r.id = j.p.id → z ∈ jumpXs (js ++ ks.map CarriedSlot.header) := by
  intro j hj z _ _ tz r hz hid
  refine Classical.byContradiction fun hzX => ?_
  have hzJs : z ∉ jumpXs js := fun h => hzX (by rw [jumpXs_append]; exact List.mem_append_left _ h)
  have hzK : z ∉ jumpXs (ks.map CarriedSlot.capture) := fun h => hzX (by
    rw [jumpXs_append, jumpXs_header]; rw [jumpXs_capture] at h; exact List.mem_append_right _ h)
  rw [rhoAfter_ne _ slots z (fun ty x c v hm hEq => hzJs (hEq ▸ hSlotsJs ty x c v hm)),
    rhoJump_ne _ rho1 z hzK] at hz
  have h0 := hStatic z _ hzX (hSub z _ hz)
  exact h0 (hid ▸ List.mem_map_of_mem hj)

/-- **Join consistency.** Let `entry` be the target's entry `rho`. Suppose it maps every
re-pointed root to its header register. Outside the re-pointed set, suppose it keeps every linear
root the post-argument `rho` maps, and maps nothing that `rho` does not map the same way (it may
prune Copy roots). Then the edge lands in `R` under `entry`. Every incoming edge
that satisfies this lands under the same `entry`, so the target has one entry `rho`. -/
theorem edge_join {mem : Memory lang profile} {rv : SpikeRegView lang profile} {base : Nat}
    {rho1 rho' entry : Rho language.operands.Ty lang.literal}
    {n n'' : MemoryRegisters language profile}
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (jsAll : List (JumpSlot language.operands.Ty language.operands.Val))
    (hR : R mem rv base rho' [] [] n n'')
    (hAt : ∀ j ∈ jsAll, rho' j.x = some ⟨j.ty, .value j.p⟩)
    (hOther : ∀ z, mem.classAt n.frame z = some .virtual → z ∈ n.initialized → z ∉ jumpXs jsAll →
      rho' z = EdgeSlot.rhoAfter rho1 slots z)
    (hSlots : ∀ ty x (c : SSAValue language.operands.Ty ty) v,
      EdgeSlot.virt ty x c v ∈ slots → x ∈ jumpXs jsAll)
    (hEntryAt : ∀ j ∈ jsAll, entry j.x = some ⟨j.ty, .value j.p⟩)
    (hKeep : ∀ z e, z ∉ jumpXs jsAll → rho1 z = some e → language.operands.isCopy e.1 = false →
      entry z = some e)
    (hAgree : ∀ z e, z ∉ jumpXs jsAll → entry z = some e → rho1 z = some e) :
    R mem rv base entry [] [] n n'' := by
  have hRel := R.to_checkpoint hR
  refine R.of_checkpoint (hRel.rho_congr fun z ty hzC hzT hzI hTrk => ?_)
  by_cases hz : z ∈ jumpXs jsAll
  · obtain ⟨j, hj, rfl⟩ := mem_jumpXs_iff.mp hz
    rw [hEntryAt j hj, hAt j hj]
  · have hR1 : rho' z = rho1 z := by
      rw [hOther z hzC hzI hz, rhoAfter_ne rho1 slots z
        (fun ty x c v hm hEq => hz (hEq ▸ hSlots ty x c v hm))]
    rw [hR1]
    cases he : entry z with
    | some e => rw [hAgree z e hz he]
    | none =>
      cases hc : language.operands.isCopy ty with
      | true => exact absurd he (hTrk hc)
      | false =>
        obtain ⟨sr, hsr, -⟩ := hRel.virtAgree z ty hzC hzT hzI (fun h => by rw [hc] at h; cases h)
        rw [hR1] at hsr
        rw [hKeep z _ hz hsr hc] at he
        cases he

end Carried

end Concrete.Memory.SSARenamingSpike
