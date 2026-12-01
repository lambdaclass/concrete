import Concrete.Memory.SSARenamingOpProg
import Concrete.Memory.SSARenamingBindAssignProg
import Concrete.Memory.SSARenamingLifetimeProg
import Concrete.Memory.SSARenamingCallForced
import Concrete.Memory.SSARenamingSafety

/-!
# Every safe checkpoint lifts (IR1 spike, unsealed)

`ProgRel.liftStep` dispatches on the source instruction or block end at a checkpoint and applies
the one lift for it: bind/assign, op, call, begin, end, jump, branch or return. Its premises are the
program-level facts (formation and the source program's well-formedness), each side's checkpoint
invariant at the related states (the components of `SimState`), and that the source acts
(`Memory.Acts`, rd42 observing ruling). A plan with no lift (`destructure`, `addWithOverflow`, a
trap or an invalid end) is impossible because `Memory.liftPlan` has none; a PC past the block end
neither steps nor observes.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **The top-level return lift (rd42 observing ruling).** At a block's `.ret` with no caller,
related by `ProgRel` (so the ghost stack is empty, `ProgRel.stack_nil`), a source that acts cannot
step (`step_ret_no_caller`), so it has a hosted result; that is a top-level return of a value the
source reads (a `.ret none` observes nothing), and the register view observes the same result at
`q'` (`hostedResult_returned_agree`). The plan `⟨matched, 0, 0⟩` lifts by `LiftStep.observe` with
the empty run. -/
theorem return_top_lift {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {v : Option (Sigma (MemoryRead language.operands.Ty lang.literal))} (hEnd : srcM.ending = .ret v)
    (hC : q.callers = []) (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hActs : mem.Acts q) {plan : LiftPlan} (hPlan : mem.liftPlan q = some plan) :
    LiftStep P stk q q' plan := by
  have hBlkAt : mem.blockAt q = some srcM := by rw [blockAt_eq_blockOf]; exact hBlk
  rw [Memory.liftPlan_term hBlkAt hPC, hEnd] at hPlan
  simp only [Memory.termPlan, Option.some.injEq] at hPlan
  subst hPlan
  have hObs : memHostedResult mem q ≠ none :=
    hActs.2.resolve_left fun ⟨_, hn⟩ => step_ret_no_caller hBlk hPC hEnd hC hn
  obtain rfl := hPR.stack_nil hC
  obtain ⟨o, ho⟩ := Option.ne_none_iff_exists'.mp hObs
  cases v with
  | none =>
    exact (hObs (by simp [memHostedResult_eq, hostedOf, Memory.terminalObservation, hActs.1, hBlkAt,
      hPC, hEnd, bind, Option.bind])).elim
  | some x =>
    obtain ⟨ty, rd⟩ := x
    have hReady : VirtualReadReady mem q rd := by
      cases hRd : mem.readValue q rd with
      | none =>
        exact (hObs (by simp [memHostedResult_eq, hostedOf, Memory.terminalObservation, hActs.1, hBlkAt,
          hPC, hEnd, hC, hRd, bind, Option.bind])).elim
      | some p => exact hPR.ret_operand_ready hBlk hPC hEnd (v := p.1) (q1 := p.2) hRd
    exact LiftStep.observe (.refl _)
      ((hostedResult_returned_agree P hForm hPR hBlk hPC hEnd hReady hWF hWF' ho).trans ho.symm) hObs

/-- **The static hypotheses of the program-level simulation** (rd48 ruling Q3): the lowered
program is formed, the operations preserve bounded ownership ids, and the `Memory` program's
well-formedness facts that the lifts and the invariant steps use. Source safety is not among them:
it is a property of the behavior, which `ProgRel.liftStep` does not need (it asks only that the
current source state acts); `SimHyps` adds it for the descent. -/
structure SimStatic (mem : Memory lang profile) (ssa : SpikeSSA lang profile) : Prop where
  form : ssa.Formed
  own : PreservesOwnIdsBounded language
  db : mem.DefinitelyBound
  vp : mem.VirtualParamsWF
  pp : mem.PromotionPlacesWF language
  layouts : mem.LayoutsWF

/-- **Every checkpoint where the source acts lifts.** At a `ProgRel` checkpoint of a source state
that acts (`Memory.Acts`: unexhausted, and it steps or has a hosted result; `Memory.acts_of_safe`),
the state's plan (`Memory.liftPlan`) is lifted by the lift of its instruction or block end. An
observing source is lifted by `LiftStep.observe`: a trapping `.op` or `.call`, or a top-level return
(`return_top_lift`). -/
theorem ProgRel.liftStep {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (H : SimStatic mem ssa) (P : ProgramRenaming mem ssa) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q')
    (hWF : mem.StateWF q) (rh : ResidentHandles mem q) (hCert : CertBound mem q)
    (hWF' : ssa.regView.metaView.StateWF q') (rh' : ResidentHandles ssa.regView.metaView q')
    (hActs : mem.Acts q) {plan : LiftPlan} (hPlan : mem.liftPlan q = some plan) :
    LiftStep P stk q q' plan := by
  obtain ⟨hForm, hPresOwn, hDB, hVP, hPP, wf⟩ := H
  cases hB : mem.blockAt q with
  | none => simp [Memory.liftPlan, hB] at hPlan
  | some blk =>
    have hBlk : blockOf mem q.frame q.block = some blk := by rw [← blockAt_eq_blockOf]; exact hB
    cases hOp : blk.body[q.instruction]? with
    | some o =>
      obtain ⟨orig, inst⟩ := o
      -- an instruction with no trap observes nothing, so the source steps there
      have hStep : (∀ t, mem.instructionTrap t inst = none) → ∃ n₀, mem.Step q n₀ := fun hT =>
        Memory.Acts.step_of_observation hActs
          (by simp [Memory.terminalObservation, hActs.1, hB, hOp, hT, bind, Option.bind])
      cases inst with
      | bind dst src =>
        exact bindAssign_prog_target_step_safe P hForm hPR hBlk (.inl rfl) hOp hPP hWF hWF' wf rh'
          (hStep fun _ => rfl) hPlan
      | assign dst src =>
        exact bindAssign_prog_target_step_safe P hForm hPR hBlk (.inr rfl) hOp hPP hWF hWF' wf rh'
          (hStep fun _ => rfl) hPlan
      | op dst fop args checks addrs =>
        exact op_prog_target_step_safe P hForm hPresOwn hPR hBlk hOp hPP hWF hWF' wf rh' hActs hPlan
      | call callee dst args checks =>
        exact call_target_step_safe P hForm hPR hBlk hOp hPP hWF hWF' wf rh rh' hActs hPlan
      | beginLifetime x =>
        exact begin_prog_target_step_safe P hForm hPR hBlk hOp hWF hWF' wf rh rh' (hStep fun _ => rfl)
          hPlan
      | endLifetime x => exact end_prog_target_step_safe P hPR hBlk hOp hWF hWF' (hStep fun _ => rfl) hPlan
      | _ => rw [Memory.liftPlan_inst hB hOp] at hPlan; simp [Memory.instPlan] at hPlan
    | none =>
      have hPC : q.instruction = blk.body.length := by
        rcases Nat.lt_or_ge blk.body.length q.instruction with hgt | hle
        · have hPast : ∀ b, mem.blockAt q = some b → b.body.length < q.instruction := fun b hb => by
            rw [hB] at hb; cases hb; exact hgt
          obtain ⟨n, hn⟩ := Memory.Acts.step_of_observation hActs (terminalObservation_none_of_past hActs.1 hPast)
          exact (step_none_of_past hPast hn).elim
        · exact Nat.le_antisymm hle (List.getElem?_eq_none_iff.mp hOp)
      -- a jump, a branch or a return to a caller observes nothing, so the source steps there
      have hStep : mem.terminalObservation q = none → ∃ n₀, mem.Step q n₀ :=
        Memory.Acts.step_of_observation hActs
      have hObsEnd : ∀ e, blk.ending = e → (∀ v, e ≠ .ret v) → (∀ k o, e ≠ .trap k o) →
          mem.terminalObservation q = none := by
        intro e hE hR hT
        cases e with
        | ret v => exact absurd rfl (hR v)
        | trap k o => exact absurd rfl (hT k o)
        | _ => simp [Memory.terminalObservation, hActs.1, hB, hPC, hE, bind, Option.bind]
      cases hEnd : blk.ending with
      | jump e =>
        cases e
        exact edge_target_step_safe P hForm hPR hBlk hPC hEnd hDB hCert hVP hPP hWF hWF' wf rh rh'
          (hStep (hObsEnd _ hEnd (fun _ h => nomatch h) (fun _ _ h => nomatch h))) hPlan
      | branch test yes no =>
        exact branch_target_step_safe P hForm hPR hBlk hPC hEnd hDB hCert hVP hPP hWF hWF' wf rh rh'
          (hStep (hObsEnd _ hEnd (fun _ h => nomatch h) (fun _ _ h => nomatch h))) hPlan
      | ret v =>
        cases hC : q.callers with
        | nil => exact return_top_lift P hForm hPR hBlk hPC hEnd hC hWF hWF' hActs hPlan
        | cons c cs =>
          have hObs : mem.terminalObservation q = none := by
            cases v with
            | none => simp [Memory.terminalObservation, hActs.1, hB, hPC, hEnd, bind, Option.bind]
            | some x => simp [Memory.terminalObservation, hActs.1, hB, hPC, hEnd, hC, bind, Option.bind]
          exact return_prog_target_step_safe P hForm hPR hBlk hPC hEnd hC hWF hWF' wf rh rh' (hStep hObs)
            hPlan
      | _ => rw [Memory.liftPlan_term hB hPC, hEnd] at hPlan; simp [Memory.termPlan] at hPlan

/-! ## A planless source state (rd41 ruling Q1) -/

/-- **A safe planless source state has a result, and the target agrees with it.** At a reachable
source state of a safe program related by `ProgRel`, with no plan (`Memory.liftPlan p = none`): a
source state that steps has a plan (`ProgRel.liftPlan_some`), so a safe one has a hosted result
(`Memory.step_of_safe`). It is an exhausted pair (both report exhaustion,
`hostedResult_exhausted_agree`), or a trap terminator, where the lowered block ends in the same
trap (`hostedResult_trap_agree`). Every instruction that observes (an `.op` or a `.call` trap) has
a plan, and so does the other observing block end, a top-level return; an invalid end or an
unreadable test has neither a step nor a result, which safety excludes. -/
theorem ProgRel.noPlan_result_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hSafe : ProgramSafe (Memory.Execution (language := language)) mem)
    {rho : Rho language.operands.Ty lang.literal} {stk : List (SavedFrame lang)}
    {p q : MemoryRegisters language profile} (hPR : ProgRel mem ssa P rho [] [] stk p q)
    (hFin : (Memory.Execution (language := language)).finite mem p) (hNo : mem.liftPlan p = none) :
    ssa.regView.hostedResult q = memHostedResult mem p ∧ memHostedResult mem p ≠ none := by
  have hRes : memHostedResult mem p ≠ none := fun h => by
    obtain ⟨plan, hPl⟩ := hPR.liftPlan_some P (Memory.step_of_safe hSafe hFin h)
    rw [hNo] at hPl; cases hPl
  refine ⟨?_, hRes⟩
  have hRel := R.to_checkpoint hPR.1.1
  cases hX : p.resourceExhausted with
  | true => exact hostedResult_exhausted_agree ⟨hX, hRel.exhaustedEq.trans hX, hPR.effectsEq⟩
  | false =>
    have hObs : mem.terminalObservation p ≠ none := fun h => hRes (by simp [memHostedResult_eq, hostedOf, h])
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
        | _ => simp [Memory.terminalObservation, hX, hB, hOp, Memory.instructionTrap] at hObs
      | none =>
        by_cases hPC : p.instruction = blk.body.length
        · rw [Memory.liftPlan_term hB hPC] at hNo
          have hBlk : blockOf mem p.frame p.block = some blk := by
            rw [← blockAt_eq_blockOf]; exact hB
          cases hEnd : blk.ending with
          | trap kind origin => exact hostedResult_trap_agree P hPR hBlk hPC hEnd
          | jump e => rw [hEnd] at hNo; cases hNo
          | ret v => rw [hEnd] at hNo; cases hNo
          | branch t y n => simp [Memory.terminalObservation, hX, hB, hPC, hEnd] at hObs
          | invalid => simp [Memory.terminalObservation, hX, hB, hPC, hEnd] at hObs
        · simp [Memory.terminalObservation, hX, hB, hOp, hPC] at hObs

/-- **The target does not step where a safe source has no plan** (rd41 ruling Q1): it has the
source's hosted result there (`ProgRel.noPlan_result_agree`), and a step observes nothing
(`SpikeRegView.hostedResult_none_of_step`). -/
theorem ProgRel.noPlan_noStep {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hSafe : ProgramSafe (Memory.Execution (language := language)) mem)
    {rho : Rho language.operands.Ty lang.literal} {stk : List (SavedFrame lang)}
    {p q : MemoryRegisters language profile} (hPR : ProgRel mem ssa P rho [] [] stk p q)
    (hFin : (Memory.Execution (language := language)).finite mem p) (hNo : mem.liftPlan p = none)
    {q' : MemoryRegisters language profile} : ¬ ssa.regView.Step q q' := fun hT =>
  have h := hPR.noPlan_result_agree P hSafe hFin hNo
  h.2 (h.1.symm.trans (SpikeRegView.hostedResult_none_of_step hT))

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
  | inPrefix _ hPlan _ _ _ => rw [hNo] at hPlan; cases hPlan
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
