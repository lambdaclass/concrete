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
    (hSafe : ∃ n₀, mem.Step q n₀) {plan : LiftPlan} (hPlan : mem.liftPlan q = some plan) :
    LiftStep P stk q q' plan := by
  have wf' := ssa.regView_layoutsWF P.header.layoutsEq wf
  have hRel := R.to_checkpoint hPR.1.1
  have hBlkAt : mem.blockAt q = some mBlk := by rw [blockAt_eq_blockOf]; exact hBlk
  rw [Memory.liftPlan_inst hBlkAt hOp] at hPlan
  simp only [Memory.instPlan, Option.some.injEq] at hPlan
  subst hPlan
  have hQX : q.resourceExhausted = false := by
    obtain ⟨n₀, hS₀⟩ := hSafe
    obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
    exact (Memory.StepWith.inst hBlkAt hOp hW₀).1
  obtain ⟨loads, hLWF, ⟨sArgs, rho1, hOR⟩, ⟨body, blkB, hAt, hDrop⟩, ⟨q'L, hExec⟩, hRun⟩ :=
    call_target_step_safe_runs P hForm hPR hBlk hOp hPP hWF hWF' wf rh rh' hSafe
  have hLWF' : LoadsWellFormed mem ssa.regView q'.frame (ssa.baseOf q.frame) rho loads [] := by
    rw [hRel.frameEq]; exact hLWF
  have hF := ExecSyntheticLoads.forcedRun wf' hExec hLWF' hAt hDrop (hRel.exhaustedEq.trans hQX) hWF' rh'
  rw [hOR.loadCount] at hF
  refine .matched hF fun ch qT hT => ?_
  obtain ⟨n, hM, hCase⟩ := hRun q'L ch qT hExec hT
  refine ⟨n, hM, ?_⟩
  rcases hCase with ⟨hN, s, g, -, -, -, hR⟩ | hEx
  · exact .rel hN (.refl _) hR
  · exact .exhausted hEx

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
  obtain ⟨s, stk', rfl⟩ := hPR.ret_stack hC
  refine .matched (.refl _) fun ch qT hT => ?_
  obtain ⟨n, hM, hCase⟩ :=
    return_target_step_safe P hForm hPR hBlk hPC hEnd hWF hWF' wf rh rh' hSafe ch hT
  refine ⟨n, hM, ?_⟩
  rcases hCase with ⟨hN, hR⟩ | hEx
  · exact .rel hN (.refl _) hR
  · exact .exhausted hEx

end Concrete.Memory.SSARenamingSpike
