import Concrete.Memory.SSARenamingOpProg
import Concrete.Memory.SSARenamingBindAssignProg
import Concrete.Memory.SSARenamingLifetimeProg
import Concrete.Memory.SSARenamingCallForced
import Concrete.Memory.SSARenamingHosted

/-!
# Every safe checkpoint lifts (IR1 spike, unsealed)

`ProgRel.liftStep` dispatches on the source instruction or block end at a checkpoint and applies
the one lift for it: bind/assign, op, call, begin, end, jump, branch or return. Its premises are the
program-level facts (formation and the source program's well-formedness), each side's checkpoint
invariant at the related states (the components of `SimState`), and source safety as a step. A
plan with no lift (`destructure`, `addWithOverflow`, a trap or an invalid end) is impossible because
`Memory.liftPlan` has none; a return with no caller and a PC past the block end cannot step.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **Every safe checkpoint lifts.** At a `ProgRel` checkpoint of a source state that steps, the
state's plan (`Memory.liftPlan`) is lifted by the lift of its instruction or block end. -/
theorem ProgRel.liftStep {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) (hPresOwn : PreservesOwnIdsBounded language)
    (hDB : mem.DefinitelyBound) (hVP : mem.VirtualParamsWF) (hPP : mem.PromotionPlacesWF language)
    (wf : mem.LayoutsWF) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q')
    (hWF : mem.StateWF q) (rh : ResidentHandles mem q) (hCert : CertBound mem q)
    (hWF' : ssa.regView.metaView.StateWF q') (rh' : ResidentHandles ssa.regView.metaView q')
    (hSafe : ∃ n₀, mem.Step q n₀) {plan : LiftPlan} (hPlan : mem.liftPlan q = some plan) :
    LiftStep P stk q q' plan := by
  cases hB : mem.blockAt q with
  | none => simp [Memory.liftPlan, hB] at hPlan
  | some blk =>
    have hBlk : blockOf mem q.frame q.block = some blk := by rw [← blockAt_eq_blockOf]; exact hB
    cases hOp : blk.body[q.instruction]? with
    | some o =>
      obtain ⟨orig, inst⟩ := o
      cases inst with
      | bind dst src =>
        exact bindAssign_prog_target_step_safe P hForm hPR hBlk (.inl rfl) hOp hPP hWF hWF' wf rh'
          hSafe hPlan
      | assign dst src =>
        exact bindAssign_prog_target_step_safe P hForm hPR hBlk (.inr rfl) hOp hPP hWF hWF' wf rh'
          hSafe hPlan
      | op dst fop args checks addrs =>
        exact op_prog_target_step_safe P hForm hPresOwn hPR hBlk hOp hPP hWF hWF' wf rh' hSafe hPlan
      | call callee dst args checks =>
        exact call_target_step_safe P hForm hPR hBlk hOp hPP hWF hWF' wf rh rh' hSafe hPlan
      | beginLifetime x =>
        exact begin_prog_target_step_safe P hForm hPR hBlk hOp hWF hWF' wf rh rh' hSafe hPlan
      | endLifetime x => exact end_prog_target_step_safe P hPR hBlk hOp hWF hWF' hSafe hPlan
      | _ => rw [Memory.liftPlan_inst hB hOp] at hPlan; simp [Memory.instPlan] at hPlan
    | none =>
      have hPC : q.instruction = blk.body.length := by
        rcases Nat.lt_or_ge blk.body.length q.instruction with hgt | hle
        · obtain ⟨n, hn⟩ := hSafe
          exact (step_none_of_past (fun b hb => by rw [hB] at hb; cases hb; exact hgt) hn).elim
        · exact Nat.le_antisymm hle (List.getElem?_eq_none_iff.mp hOp)
      cases hEnd : blk.ending with
      | jump e =>
        cases e
        exact edge_target_step_safe P hForm hPR hBlk hPC hEnd hDB hCert hVP hPP hWF hWF' wf rh rh'
          hSafe hPlan
      | branch test yes no =>
        exact branch_target_step_safe P hForm hPR hBlk hPC hEnd hDB hCert hVP hPP hWF hWF' wf rh rh'
          hSafe hPlan
      | ret v =>
        cases hC : q.callers with
        | nil => obtain ⟨n, hn⟩ := hSafe; exact (step_ret_no_caller hBlk hPC hEnd hC hn).elim
        | cons c cs =>
          exact return_prog_target_step_safe P hForm hPR hBlk hPC hEnd hC hWF hWF' wf rh rh' hSafe
            hPlan
      | _ => rw [Memory.liftPlan_term hB hPC, hEnd] at hPlan; simp [Memory.termPlan] at hPlan

end Concrete.Memory.SSARenamingSpike
