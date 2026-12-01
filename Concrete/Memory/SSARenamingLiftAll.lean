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

/-! ## A planless source state (rd41 ruling Q1) -/

/-- **The target does not step where a safe source has no plan.** At a reachable source state of a
safe program related by `ProgRel`, with no plan (`Memory.liftPlan p = none`), the target takes no
step. A source state that steps has a plan (`ProgRel.liftPlan_some`), so a safe one has a result
there (`Memory.step_of_safe_of_observation`): an exhausted pair (the target is exhausted too), or a
trap terminator, where the lowered block ends in the same trap and observes what `Memory` observes
(`terminalObservation_trap_agree`). Every instruction that observes (an `.op` or a `.call` trap) has
a plan, and the other observing block end, a top-level return, does too. A step observes nothing
(`SpikeRegView.terminalObservation_none_of_step`). An invalid end or an unreadable test has neither
a step nor a result, which safety excludes. -/
theorem ProgRel.noPlan_noStep {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hSafe : ProgramSafe (Memory.Execution (language := language)) mem)
    {rho : Rho language.operands.Ty lang.literal} {stk : List (SavedFrame lang)}
    {p q : MemoryRegisters language profile} (hPR : ProgRel mem ssa P rho [] [] stk p q)
    (hFin : (Memory.Execution (language := language)).finite mem p) (hNo : mem.liftPlan p = none)
    {q' : MemoryRegisters language profile} : ¬ ssa.regView.Step q q' := by
  intro hT
  have hObs' := SpikeRegView.terminalObservation_none_of_step hT
  cases hObs : mem.terminalObservation p with
  | none =>
    obtain ⟨plan, hPl⟩ := hPR.liftPlan_some P (Memory.step_of_safe_of_observation hSafe hFin hObs)
    rw [hNo] at hPl; cases hPl
  | some o =>
    have hRel := R.to_checkpoint hPR.1.1
    cases hX : p.resourceExhausted with
    | true =>
      rw [terminalObservation_exhausted_agree hRel.exhaustedEq hX, hObs] at hObs'; cases hObs'
    | false =>
      cases hB : mem.blockAt p with
      | none => simp [Memory.terminalObservation, hX, hB] at hObs
      | some blk =>
        cases hOp : blk.body[p.instruction]? with
        | some op =>
          rw [Memory.liftPlan_inst hB hOp] at hNo
          obtain ⟨orig, inst⟩ := op
          cases inst with
          | op => simp [Memory.instPlan] at hNo
          | call => simp [Memory.instPlan] at hNo
          | _ =>
            simp [Memory.terminalObservation, hX, hB, hOp, Memory.instructionTrap] at hObs
        | none =>
          by_cases hPC : p.instruction = blk.body.length
          · rw [Memory.liftPlan_term hB hPC] at hNo
            have hBlk : blockOf mem p.frame p.block = some blk := by
              rw [← blockAt_eq_blockOf]; exact hB
            cases hEnd : blk.ending with
            | trap kind origin =>
              rw [terminalObservation_trap_agree P hPR hBlk hPC hEnd, hObs] at hObs'; cases hObs'
            | jump e => rw [hEnd] at hNo; cases hNo
            | ret v => rw [hEnd] at hNo; cases hNo
            | branch t y n => simp [Memory.terminalObservation, hX, hB, hPC, hEnd] at hObs
            | invalid => simp [Memory.terminalObservation, hX, hB, hPC, hEnd] at hObs
          · simp [Memory.terminalObservation, hX, hB, hOp, hPC] at hObs

/-- **A checkpoint at a planless safe source state is not pending**: a prefix needs a plan, and a
suffix needs a target step from the checkpoint, which `ProgRel.noPlan_noStep` excludes. So its rank
is `0` (`simRank_zero_of_noPlan`). -/
theorem Left.none_of_noPlan {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hSafe : ProgramSafe (Memory.Execution (language := language)) mem)
    {rho : Rho language.operands.Ty lang.literal} {stk : List (SavedFrame lang)}
    {p q : MemoryRegisters language profile} (hPR : ProgRel mem ssa P rho [] [] stk p q)
    (hFin : (Memory.Execution (language := language)).finite mem p) (hNo : mem.liftPlan p = none)
    {m : Nat} : ¬ Left P p q m := by
  intro h
  cases h with
  | «prefix» _ hPlan _ _ _ => rw [hNo] at hPlan; cases hPlan
  | suffix run _ =>
    cases run with
    | step _ hS _ _ => exact hPR.noPlan_noStep P hSafe hFin hNo hS

theorem simRank_zero_of_noPlan {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hSafe : ProgramSafe (Memory.Execution (language := language)) mem)
    {rho : Rho language.operands.Ty lang.literal} {stk : List (SavedFrame lang)}
    {p q : MemoryRegisters language profile} (hPR : ProgRel mem ssa P rho [] [] stk p q)
    (hFin : (Memory.Execution (language := language)).finite mem p) (hNo : mem.liftPlan p = none) :
    simRank P p q = 0 := by
  unfold simRank
  split
  · rename_i h
    obtain ⟨_, h⟩ := h
    exact (Left.none_of_noPlan P hSafe hPR hFin hNo h).elim
  · rfl

end Concrete.Memory.SSARenamingSpike
