import Concrete.Memory.SSARenamingEdgeClause

/-!
# Branch and trap terminators of `RenamingOf` (IR1 spike, unsealed)

`JumpRenames` gives every `Memory` terminator a clause. This file proves what the clauses give:

- `readValue_virtual_forward`: a literal or virtual-root read that `Memory` performs, the
  register view performs on the renamed read, with the same value and `StateRel` after.
- `branch_simulates`: a `Memory` branch step is matched by the `RegView` branch on the renamed
  test into the taken arm's split block, followed by that arm's split run (`Steps rv.Step`),
  with `R` under the arm target's entry `rho`.
- `trap_stuck`, `invalid_stuck`: at a trap or `invalid` terminator neither side steps.

Return needs the caller frames of the call design and is not simulated here (gap).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open Concrete.Contracts (Steps)
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section Term

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

theorem StateRel.of_R_nil {mem : Memory lang profile} {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {q q' : MemoryRegisters language profile}
    (h : R mem rv base rho [] [] q q') : StateRel mem rv base rho [] q q' := by
  obtain ⟨qm, pv, hrd, _, hRel⟩ := h
  simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hrd
  obtain ⟨-, rfl⟩ := hrd
  exact hRel

theorem R.of_stateRel {mem : Memory lang profile} {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {q q' : MemoryRegisters language profile}
    (h : StateRel mem rv base rho [] q q') : R mem rv base rho [] [] q q' :=
  ⟨q, [], rfl, rfl, h⟩

/-- **Forward read simulation.** A literal or virtual-root read that `Memory` performs, the
register view performs on the renamed read, with the same value; `StateRel` holds after it under
the read's `rho`. -/
theorem readValue_virtual_forward {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} {rho rho1 : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' afterRead : MemoryRegisters language profile}
    (hCompat : FrameCompat mem ssa q.frame base) (hRel : StateRel mem ssa.regView base rho pending q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    {ty : language.operands.Ty} {mRead : MemoryRead language.operands.Ty lang.literal ty}
    {sRead : SSARead language.operands.Ty lang.literal ty} {site : CFGSite}
    (hRen : ReadRenames site rho mRead [] sRead rho1) (hReady : VirtualReadReady mem q mRead)
    {val : language.operands.Val} (hRead : mem.readValue q mRead = some (val, afterRead)) :
    ∃ afterRead', ssa.regView.metaView.readValue q' (BIR.registerRead base sRead) = some (val, afterRead') ∧
      StateRel mem ssa.regView base rho1 pending afterRead afterRead' := by
  suffices hEx : ∃ val' afterRead',
      ssa.regView.metaView.readValue q' (BIR.registerRead base sRead) = some (val', afterRead') by
    obtain ⟨val', a', h'⟩ := hEx
    obtain ⟨a0, h0, hR, _⟩ := readValue_virtual_simulates hForm hCompat hRel hWF hWF' hRen hReady h'
    rw [hRead] at h0
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj h0)
    exact ⟨a', h', hR⟩
  -- a virtual root holding a value has a register-view read
  have hSrc : ∀ (x : PlaceId) (sr : SSARead language.operands.Ty lang.literal ty),
      rho x = some ⟨ty, sr⟩ → mem.classAt q.frame x = some .virtual → mem.rootType q.frame x = some ty →
      x ∈ q.initialized → (AList.lookup q.virtualValues x).isSome →
      ∃ v a, ssa.regView.metaView.readValue q' (BIR.registerRead base sr) = some (v, a) := by
    intro x sr hRho hCls hTy hInit hSome
    obtain ⟨sr', hRho', hM⟩ := hRel.virtAgree x ty hCls hTy hInit (fun _ h => by rw [hRho] at h; cases h)
    have hEq : sr = sr' := eq_of_heq (Sigma.mk.inj (Option.some.inj (hRho.symm.trans hRho'))).2
    subst hEq
    cases sr with
    | literal lit =>
      obtain ⟨v, hv, -⟩ := hM
      exact ⟨v, q', by rw [BIR.registerRead, Memory.readLiteral_eq, hv]; rfl⟩
    | value r =>
      obtain ⟨hT', hL', hI', hV'⟩ := hM
      rw [← hV'] at hSome
      obtain ⟨v, hv⟩ := Option.isSome_iff_exists.mp hSome
      obtain ⟨a, ha⟩ := readValue_register_progress hForm hCompat hRel hWF' hT' hL' hI' hv
      exact ⟨v, a, ha⟩
  cases hRen with
  | literal lit =>
    refine ⟨val, q', ?_⟩
    rw [Memory.readLiteral_eq] at hRead
    obtain ⟨d, hd, he⟩ := Option.map_eq_some_iff.mp hRead
    cases he
    show ssa.regView.metaView.readValue q' (.literal lit) = _
    rw [Memory.readLiteral_eq, hd]; rfl
  | virtualCopy x sr hRho =>
    obtain ⟨hCls, hTy, hLive, hInit, _⟩ := hReady
    obtain ⟨_, _, hLoad, _⟩ := (Memory.copyRead_iff mem q _ val afterRead).mp hRead
    rw [virtual_loadValue_eq hCls hTy hLive hInit (hWF.current.noVirtMoved x · hCls)] at hLoad
    exact hSrc x _ hRho hCls hTy hInit (by rw [hLoad]; rfl)
  | virtualMove x sr hRho =>
    obtain ⟨hCls, hTy, hLive, hInit, _⟩ := hReady
    have hS := ((Memory.moveRead_iff mem q (⟨⟨x, []⟩, .virtual⟩ : MemoryPlace _ ty)).mp
      (by rw [hRead]; rfl)).2
    rw [virtual_loadValue_eq hCls hTy hLive hInit (hWF.current.noVirtMoved x · hCls)] at hS
    exact hSrc x _ hRho hCls hTy hInit hS

/-- **Branch simulation.** At a `Memory` branch whose clause is met (the renamed test and the
taken arm's `EdgeRenaming` into the split block `S`), the `RegView` branches on the renamed test
into `S` and runs the arm's split run: all `SpikeRegView.Step`s, ending in `R` under the arm
target's entry `rho`. The carried roots of the arm are bound by the certificate after the test
and argument reads (`CertBound.carried_branch`). -/
theorem branch_simulates_at {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {src T S C Sy Sn : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rhoT rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    {test : MemoryRead language.operands.Ty lang.literal lang.bool}
    {sTest : SSARead language.operands.Ty lang.literal lang.bool}
    {yes no : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))} {flag : Bool}
    (hTestRen : ReadRenames (.branchCond fn src) rhoEnd test [] sTest rhoT)
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoT rho1 slots0 ps ks0
      blkS blkC blkT blkM)
    (hArm : (if flag then yes else no) = ⟨T, mArgs.memoryReads⟩)
    (hArmS : (if flag then (⟨Sy, []⟩ : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal)))
      else ⟨Sn, []⟩) = ⟨S, []⟩)
    {q q' afterRead qMid n : MemoryRegisters language profile} {v : language.operands.Val}
    {vals : List language.operands.Val}
    (hFrame : q.frame = fn)
    (hCompat : FrameCompat mem ssa fn base)
    (hCls : ∀ p ∈ mArgs.promotionPlaces, mem.classAt fn p.2.logical.root = some p.2.storage)
    (hR0 : R mem ssa.regView base rhoEnd [] [] q q') (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hTestReady : VirtualReadReady mem q test)
    (hTest : mem.readValue q test = some (v, afterRead))
    (hFlag : language.operands.test v = some flag)
    (hArgsReady : MixedArgsReady mem afterRead mArgs)
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (hShape : slots.map EdgeSlot.shape = slots0)
    (hRead : mem.readOperands mArgs.memoryReads afterRead = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hOK : SlotsOK mem qMid slots)
    (hT : mem.Transfer ⟨T, mArgs.memoryReads⟩ afterRead n false)
    {srcM : MemoryBlock lang} (hDB : mem.DefinitelyBound) (hCert : CertBound mem q)
    (hSrc : mem.blockAt q = some srcM) (hEnd : srcM.ending = .branch test yes no)
    (hPC : q.instruction = srcM.body.length) (hEx : q.resourceExhausted = false)
    {bodyB : List (MemoryViewOp lang)} {blkB : MemoryBlock lang}
    (hBodyB : ssa.regView.bodyAt q'.frame q'.block = some bodyB) (hBlkB : ssa.regView.metaView.blockAt q' = some blkB)
    (hEndB : blkB.ending = .branch (BIR.registerRead (lang := lang) base sTest) ⟨Sy, []⟩ ⟨Sn, []⟩)
    (hPCB : q'.instruction = bodyB.length) :
    ∃ n'', (Steps ssa.regView.Step q' n'' ∧ n''.frame = fn ∧ n''.block = T ∧ n''.instruction = 0) ∧
      R mem ssa.regView base entry [] [] n n'' := by
  have hRel := StateRel.of_R_nil hR0
  obtain ⟨afterRead', hRV, hRelT⟩ :=
    readValue_virtual_forward hForm (hFrame ▸ hCompat) hRel hWF hWF' hTestRen hTestReady hTest
  have hCtxM := (readValue_evStep (mem := mem) hTest).1
  have hCtxR := (readValue_evStep (mem := ssa.regView.metaView) hRV).1
  have hFA : afterRead.frame = fn := hCtxM.1.trans hFrame
  have hExA : afterRead.resourceExhausted = false := hCtxM.2.2.2.1.trans hEx
  obtain ⟨qS', n'', h1, hES, ⟨hSt, hPt⟩, hR⟩ := h.simulates_split hForm hHdr hFA hCompat hCls (R.of_stateRel hRelT)
    (hWF.readValue (ReadRenames.whole hTestRen) hTest) (hWF'.readValue (registerRead_whole base sTest) hRV) hArgsReady
    slots hShape hRead hVals hOK hT
    (fun x t hI hC => by
      have hRd : mem.readOperands (if flag then yes else no).arguments afterRead = some (vals, qMid) := by
        rw [hArm]; exact hRead
      exact CertBound.carried_branch (flag := flag) hDB hCert hSrc hEnd hPC hTest hRd
        (by rw [hArm]; rw [← hCtxM.1]; exact hI) (hCtxM.1 ▸ hC))
    hExA
  have hEx' : q'.resourceExhausted = false := hRel.exhaustedEq.trans hEx
  refine ⟨n'', ⟨.cons (ssa.regView.step_ctrl hBodyB hBlkB hPCB hEx' hES ?_) hSt, hPt⟩, hR⟩
  rw [hEndB]
  exact ⟨v, afterRead', flag, hRV, hFlag, by rw [hArmS]; exact h1⟩

/-- **A trap terminator steps on neither side**: `Memory`'s control step at a trap is `False`,
and so is the `RegView`'s at the lowered trap (the same trap). -/
theorem trap_stuck {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {q n q' n' : MemoryRegisters language profile} {kind : TrapKind} {origin : Origin} {ex ex' : Bool} :
    ¬ mem.ControlStep q n (.trap kind origin) ex ∧ ¬ rv.metaView.ControlStep q' n' (.trap kind origin) ex' :=
  ⟨id, id⟩

/-- `invalid` has no lowering (`JumpRenames` is `False`), and `Memory` does not step there. -/
theorem invalid_stuck {mem : Memory lang profile} {q n : MemoryRegisters language profile} {ex : Bool} :
    ¬ mem.ControlStep q n .invalid ex := id

end Term

end Concrete.Memory.SSARenamingSpike
