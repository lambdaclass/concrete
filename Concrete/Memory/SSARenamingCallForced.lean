import Concrete.Memory.SSARenamingEdgeChoice

/-!
# The call backward step over the target's own runs (IR1 spike, unsealed)

`call_target_step_safe` restates `call_target_step_safe_runs` without quantifying over load runs:
the call's synthetic load prefix is a forced run from the call site's register-view state to the
lowered call (`ExecSyntheticLoads.forcedRun`), so by `ForcedRun.of_steps` every target run from the
call site either is still inside the prefix or has passed through the lowered call, where the
target's choice is matched by one source step.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **The call backward step from source safety (rd30).** At a call site related by `ProgRel`, the
register view's run from `q'` to the lowered call `q'L` is a forced run (its loads in `q'`'s frame
and block), and every target step from `q'L` at a choice `ch` is matched by one source step at `ch`:
into the callee (`ProgRel` under the pushed ghost frame) or exhausted (`ExhaustedRel`). -/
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
    (hSafe : ∃ n₀, mem.Step q n₀) :
    ∃ (k : Nat) (q'L : MemoryRegisters language profile),
      ssa.regView.ForcedRun (fun s => s.frame = q'.frame ∧ s.block = q'.block) k q' q'L ∧
      ∀ ch qT, ssa.regView.StepWith ch q'L qT →
        ∃ n, mem.StepWith ch q n ∧
          ((qT.resourceExhausted = false ∧ ∃ (s : SavedFrame lang) (g : MemoryGraph lang),
              s.blk = q.block ∧ s.idx = q.instruction ∧ mem.graphAt callee = some g ∧
              ProgRel mem ssa P ((P.witnessOf callee).entryRho g.entry) [] [] (s :: stk) n qT) ∨
            ExhaustedRel n qT) := by
  have wf' := ssa.regView_layoutsWF P.header.layoutsEq wf
  have hRel := R.to_checkpoint hPR.1.1
  have hQX : q.resourceExhausted = false := by
    obtain ⟨n₀, hS₀⟩ := hSafe
    obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
    exact (Memory.StepWith.inst (by rw [blockAt_eq_blockOf]; exact hBlk) hOp hW₀).1
  obtain ⟨loads, hLWF, ⟨body, blkB, hAt, hDrop⟩, ⟨q'L, hExec⟩, hRun⟩ :=
    call_target_step_safe_runs P hForm hPR hBlk hOp hPP hWF hWF' wf rh rh' hSafe
  have hLWF' : LoadsWellFormed mem ssa.regView q'.frame (ssa.baseOf q.frame) rho loads [] := by
    rw [hRel.frameEq]; exact hLWF
  exact ⟨loads.length, q'L,
    ExecSyntheticLoads.forcedRun wf' hExec hLWF' hAt hDrop (hRel.exhaustedEq.trans hQX) hWF' rh',
    fun ch qT hT => hRun q'L ch qT hExec hT⟩

end Concrete.Memory.SSARenamingSpike
