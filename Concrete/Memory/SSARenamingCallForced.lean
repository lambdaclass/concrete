import Concrete.Memory.SSARenamingEdgeChoice
import Concrete.Memory.SSARenamingLiftStep

/-!
# The call and return backward steps as `LiftStep`s (IR1 spike, unsealed)

`call_target_step_safe` restates `call_target_step_safe_runs` as a `LiftStep` without quantifying
over load runs: the call's synthetic load prefix is a forced run from the call site's register-view
state to the lowered call (`ExecSyntheticLoads.forcedRun`), of one step per materialized operand
(`OperandsRename.loadCount`), so by `ForcedRun.of_steps` every target run from the call site either
is still inside the prefix or has passed through the lowered call, where the target's choice is
matched by one source step. `return_prog_target_step_safe` is the return's `LiftStep`.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **Forward progress at a call from source safety** (rd45 progress ruling): at the end `q'L` of
the target's forced run from `q'` (the call's synthetic loads), the register view steps. A normal
source call is matched by the register view's run through the lowered call (`call_progress`),
which is a located op, so not forced: the run has passed `q'L`
(`ForcedRun.step_of_unforced`). An exhausting source call is matched by an exhausting run
(`call_exhaustion_progress`), which has left the unexhausted `q'L` (`ForcedRun.step_of_exhausted`). -/
theorem call_target_progress_safe {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {callee : FnId}
    {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks : List OperationCheck}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .call callee mDst mArgs checks⟩)
    (hPP : mem.PromotionPlacesWF language)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hRead : ∃ values a, mem.readOperands mArgs q = some (values, a))
    {k : Nat} {q'L : MemoryRegisters language profile} (hF : ssa.regView.ForcedRun ssa.Forced k q' q'L)
    (hLX : q'L.resourceExhausted = false) {n : MemoryRegisters language profile} (hS : mem.Step q n) :
    ∃ qT, ssa.regView.Step q'L qT := by
  obtain ⟨values, a, hReadM⟩ := hRead
  have hReady := hPR.call_ready hBlk hOp hReadM
  cases hN : n.resourceExhausted
  · obtain ⟨-, -, q'C, n', -, -, -, hSt, hStep, ⟨body, o, i, hB, hO⟩, -⟩ :=
      call_progress P hForm hPR hBlk hOp hPP hReady hWF hWF' hS hN
    refine hF.step_of_unforced hSt (fun hP => ?_) hStep
    unfold SpikeSSA.Forced at hP
    rw [SpikeRegView.forcedAt_located hB hO] at hP
    cases hP
  · obtain ⟨n', hSt, -, hX, -⟩ := call_exhaustion_progress P hForm hPR hBlk hOp hPP hReady hWF hWF' hS hN
    exact hF.step_of_exhausted hSt hX hLX

/-- **The call backward step from source safety (rd30), as a `LiftStep`.** At a call site related
by `ProgRel`, the register view's run from `q'` over the call's synthetic loads to the lowered call
`q'L` is a forced run of `plan.pre` steps (one load per materialized operand), and every target
step from `q'L` at a choice `ch` is matched by one source step at `ch` that lands: into the callee
(`ProgRel` under the pushed ghost frame, with no forced steps after) or exhausted (`ExhaustedRel`).
The pushed frame's position and the callee's graph are recovered by `Landed.call_stack`. -/
theorem call_target_step_safe {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {callee : FnId}
    {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks : List OperationCheck}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .call callee mDst mArgs checks⟩)
    (hPP : mem.PromotionPlacesWF language)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (wf : mem.LayoutsWF) (rh : ResidentHandles mem q)
    (rh' : ResidentHandles ssa.regView.metaView q')
    (hActs : mem.Acts q) {plan : LiftPlan} (hPlan : mem.liftPlan q = some plan) :
    LiftStep P stk q q' plan := by
  have wf' := ssa.regView_layoutsWF P.header.layoutsEq wf
  have hRel := R.to_checkpoint hPR.1.1
  have hBlkAt : mem.blockAt q = some mBlk := by rw [blockAt_eq_blockOf]; exact hBlk
  rw [Memory.liftPlan_inst hBlkAt hOp] at hPlan
  simp only [Memory.instPlan, Option.some.injEq] at hPlan
  subst hPlan
  have hQX : q.resourceExhausted = false := hActs.1
  -- the source reads the operands, whether it steps or traps
  have hRead : ∃ values a, mem.readOperands mArgs q = some (values, a) := by
    rcases hActs.2 with ⟨n₀, hS₀⟩ | hRes
    · obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
      obtain ⟨-, hI₀⟩ := Memory.StepWith.inst hBlkAt hOp hW₀
      rcases hI₀ with ⟨-, h⟩ | ⟨-, p, h⟩
      · obtain ⟨-, -, values, a, -, -, hReadM, -⟩ := h; exact ⟨values, a, hReadM⟩
      · obtain ⟨-, -, values, a, -, -, hReadM, -⟩ := h; exact ⟨values, a, hReadM⟩
    · have hT := instructionTrap_of_result hQX hBlkAt hOp hRes
      cases h : mem.readOperands mArgs q with
      | none => simp [Memory.instructionTrap, h, bind, Option.bind] at hT
      | some p => exact ⟨p.1, p.2, rfl⟩
  obtain ⟨loads, hLWF, ⟨sArgs, rho1, hOR⟩, ⟨body, blkB, hAt, hDrop⟩, ⟨q'L, hExec⟩, hHost, hRun⟩ :=
    call_target_step_safe_runs P hForm hPR hBlk hOp hPP hWF hWF' wf rh rh' hQX hRead
  have hLWF' : LoadsWellFormed mem ssa.regView q'.frame (ssa.baseOf q.frame) rho loads [] := by
    rw [hRel.frameEq]; exact hLWF
  have hF := ExecSyntheticLoads.forcedRun wf' hExec hLWF' hAt hDrop (hRel.exhaustedEq.trans hQX) hWF' rh'
  rw [hOR.loadCount] at hF
  rcases hActs.2 with hSafe | hObs
  rotate_left
  · exact LiftStep.observe hF (hHost q'L hExec) hObs
  refine .matched hF (hHost q'L hExec) (prog := fun _ hS => call_target_progress_safe P hForm hPR hBlk hOp hPP
    hWF hWF' hRead hF (hExec.exhausted.trans (hRel.exhaustedEq.trans hQX)) hS) fun ch qT hT => ?_
  obtain ⟨n, hM, hCase⟩ := hRun hSafe q'L ch qT hExec hT
  refine ⟨n, hM, ?_⟩
  rcases hCase with ⟨hN, s, g, -, -, -, hR⟩ | hEx
  · exact .rel hN (.refl _) hR
  · exact .exhausted hEx

/-- **A return to a caller is not a result on the target side**: the lowered block ends in a
return too, and a register-view return with a caller observes nothing
(`SpikeRegView.terminalObservation_quiet`). -/
theorem ProgRel.ret_caller_not_result {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {op : Option (Sigma (MemoryRead language.operands.Ty lang.literal))} (hEnd : srcM.ending = .ret op)
    {c : MemoryContinuation language.operands.Ty language.operands.Val}
    {cs : List (MemoryContinuation language.operands.Ty language.operands.Val)} (hC : q.callers = c :: cs)
    (hNX : q.resourceExhausted = false) : ssa.regView.hostedResult q' = none := by
  obtain ⟨⟨hR, hPt⟩, hCallers⟩ := hPR
  have hRel := R.to_checkpoint hR
  obtain ⟨bodyB, blkB, hBodyB, hPCB, hBlkB, hTerm⟩ := hPt.at_end hBlk hPC
  rw [hEnd] at hTerm
  have hBlkQ' : ssa.regView.metaView.blockAt q' = some blkB := hBlkB q' hRel.frameEq
  have hC' : q'.callers ≠ [] := by
    rw [hC] at hCallers
    generalize q'.callers = L' at hCallers
    cases hCallers; exact List.cons_ne_nil _ _
  have hEndB : ∃ v, blkB.ending = .ret v := by
    cases op with
    | none => simp only [TermRenames] at hTerm; exact ⟨_, hTerm⟩
    | some x =>
      simp only [TermRenames] at hTerm
      obtain ⟨sOp, rho2, -, hE⟩ := hTerm; exact ⟨_, hE⟩
  obtain ⟨v, hE⟩ := hEndB
  exact SpikeRegView.hostedResult_none_of_observation
    (SpikeRegView.terminalObservation_quiet (hRel.exhaustedEq.trans hNX) hBodyB hBlkQ'
      (.inr (.inr ⟨hPCB, .inr (.inr ⟨v, hE, hC'⟩)⟩)))

/-- **The return backward step, as a `LiftStep` (ruling (b)).** At a block's `.ret` related by
`ProgRel`, with a caller to return to, the ghost stack is the returning frame's record on some stack
(`ProgRel.ret_stack`), and every target step from `q'` (no forced steps before or after) is matched
by one source step at the same choice (`return_target_step_safe`), landing in `ProgRel` under the
popped stack or both exhausted. -/
theorem return_prog_target_step_safe {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {op : Option (Sigma (MemoryRead language.operands.Ty lang.literal))} (hEnd : srcM.ending = .ret op)
    {c : MemoryContinuation language.operands.Ty language.operands.Val}
    {cs : List (MemoryContinuation language.operands.Ty language.operands.Val)} (hC : q.callers = c :: cs)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (wf : mem.LayoutsWF) (rh : ResidentHandles mem q)
    (rh' : ResidentHandles ssa.regView.metaView q')
    (hSafe : ∃ n₀, mem.Step q n₀) {plan : LiftPlan} (hPlan : mem.liftPlan q = some plan) :
    LiftStep P stk q q' plan := by
  have hBlkAt : mem.blockAt q = some srcM := by rw [blockAt_eq_blockOf]; exact hBlk
  rw [Memory.liftPlan_term hBlkAt hPC, hEnd] at hPlan
  simp only [Memory.termPlan, Option.some.injEq] at hPlan
  subst hPlan
  have hRes : ssa.regView.hostedResult q' = memHostedResult mem q := by
    obtain ⟨n₀, hS₀⟩ := hSafe
    obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
    rw [hPR.ret_caller_not_result hBlk hPC hEnd hC (Memory.StepWith.ctrl hBlk hPC hW₀).1,
      memHostedResult_none_of_step hS₀]
  obtain ⟨s, stk', rfl⟩ := hPR.ret_stack hC
  refine .matched (.refl _) hRes (prog := fun _ _ => return_target_progress_safe P hForm hPR hBlk hPC hEnd
    hWF hWF' rh' hSafe) fun ch qT hT => ?_
  obtain ⟨n, hM, hCase⟩ :=
    return_target_step_safe P hForm hPR hBlk hPC hEnd hWF hWF' wf rh rh' hSafe ch hT
  refine ⟨n, hM, ?_⟩
  rcases hCase with ⟨hN, hR⟩ | hEx
  · exact .rel hN (.refl _) hR
  · exact .exhausted hEx

/-- **The top-level `.ret none` converse (B).** At the end of a block ending in `.ret none`, with
no callers, related by `ProgRel` and not exhausted: neither side steps (a return needs a caller) and
neither observes an outcome (the sealed `terminalObservation` observes a top-level return only with
a value). So the target is stuck exactly where the source is, and a matched `LiftStep` at such a
state is vacuous on both sides, not only on the target's. The exhausted case is
`terminalObservation_exhausted_agree`. -/
theorem ProgRel.ret_none_top {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    (hEnd : srcM.ending = .ret none) (hC : q.callers = []) (hNX : q.resourceExhausted = false) :
    (∀ n, ¬ mem.Step q n) ∧ mem.terminalObservation q = none ∧
      (∀ n, ¬ ssa.regView.Step q' n) ∧ ssa.regView.terminalObservation q' = none := by
  obtain ⟨⟨hR, hPt⟩, hCallers⟩ := hPR
  have hRel := R.to_checkpoint hR
  obtain ⟨bodyB, blkB, hBodyB, hPCB, hBlkB, hTerm⟩ := hPt.at_end hBlk hPC
  rw [hEnd] at hTerm
  simp only [TermRenames] at hTerm
  have hBlkQ' : ssa.regView.metaView.blockAt q' = some blkB := hBlkB q' hRel.frameEq
  have hBodyB' : ssa.regView.bodyAt q'.frame q'.block = some bodyB := hBodyB
  have hC' : q'.callers = [] := by
    rw [hC] at hCallers
    generalize q'.callers = L' at hCallers
    cases hCallers; rfl
  have hX' : q'.resourceExhausted = false := hRel.exhaustedEq.trans hNX
  have hBM : mem.blockAt q = some srcM := by rw [blockAt_eq_blockOf]; exact hBlk
  refine ⟨fun n hS => ?_, ?_, fun n hS => ?_, ?_⟩
  · obtain ⟨ch, hW⟩ := Memory.step_iff_stepWith.mp hS
    rcases (Memory.StepWith.ctrl hBlk hPC hW).2 with ⟨-, h⟩ | ⟨-, p, h⟩ <;>
    · rw [hEnd] at h
      obtain ⟨_, _, _, _, _, hc, -⟩ := h.2
      rw [hC] at hc; cases hc
  · simp [Memory.terminalObservation, hNX, hBM, hPC, hEnd, bind, Option.bind]
  · obtain ⟨ch, hW⟩ := SpikeRegView.step_iff_stepWith.mp hS
    rcases SpikeRegView.StepWith.ctrl hBodyB' hBlkQ' hPCB hW with ⟨-, h⟩ | ⟨-, p, h⟩ <;>
    · rw [hTerm] at h
      obtain ⟨_, _, _, _, _, hc, -⟩ := h.2
      rw [hC'] at hc; cases hc
  · simp [SpikeRegView.terminalObservation, hX', hBlkQ', hBodyB', hPCB, hTerm, bind, Option.bind]

end Concrete.Memory.SSARenamingSpike
