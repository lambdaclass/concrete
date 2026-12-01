import Concrete.Memory.SSARenamingInstCtx

/-!
# The `.op` backward step at the program relation (IR1 spike, unsealed; C1)

`op_prog_target_step_safe` lifts the `.op` backward steps (`op_target_step_safe` for a virtual
destination, `op_mat_target_step_safe` for a materialized one) from `R` with loose lowering premises
to `ProgRel`: every lowering fact comes from the point relation (`ProgRel.inst_lowered`,
`InstRenames.op_inv`), the loads' well-formedness from formation (`InstLoweredAt.loadsWellFormed`),
and the run of the loads is the target's own forced run (`ProgRel.loads_forced`), as for the
call (`call_target_step_safe`). The related states land in `ProgRel` at the next instruction: the
point relation advances (`ProgRel.of_next_inst`), and the saved frames stay related because
both sides apply the same operation store (`CallersRel.applyOperation`; the store is part of the
shared choice's answer).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **Inverting the `.op` clause**: an `.op`'s renaming is `InstRenames.op`. -/
theorem InstRenames.op_inv {mem : Memory lang profile} {fn : FnId} {blk : BlockId} {idx : Nat}
    {rho0 rho' : Rho language.operands.Ty lang.literal} {orig : Origin}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {mDst : MemoryPlace language.operands.Ty ty} {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types} {checks : List OperationCheck}
    {addrs : List (Sigma (MemoryPlace language.operands.Ty))}
    {ops : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {b : List Origin}
    (h : InstRenames mem fn blk idx rho0 ⟨orig, .op mDst fop mArgs checks addrs⟩ ops b rho') :
    ∃ (rho1 : Rho language.operands.Ty lang.literal)
      (loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)))
      (sArgs : Args (SSARead language.operands.Ty lang.literal) types)
      (sDst : SSADest language.operands.Ty ty) (mAddrs : List (Sigma (Place language.operands.Ty))),
      ArgsRename (.instOperand fn blk idx) 0 rho0 mArgs loads sArgs rho1 ∧
      DestRenames rho1 mDst sDst rho' ∧
      addrs = mAddrs.map (fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩) ∧
      ops = loads ++ [.located orig (.op sDst fop sArgs checks mAddrs)] ∧ b = [] := by
  cases h with
  | op hArgs hDst => exact ⟨_, _, _, _, _, hArgs, hDst, rfl, rfl, rfl⟩

/-- **The `.op` backward step at `ProgRel`, as a `LiftStep` (C1).** At an `.op` related by `ProgRel`
at a checkpoint of a source that acts (`Memory.Acts`: it steps or traps), the register view's run from `q'` to the lowered `.op` is a forced
run of `plan.pre` loads (one per materialized argument), and every target step from there at a
choice `ch` is matched by one source step at `ch`, landing in `ProgRel` at the next instruction
with no forced steps after; the hosted results agree at the lowered `.op`
(`op_trap_agree`, `terminalObservation_located_agree`), and a trapping source lifts by
`LiftStep.observe`. Virtual and materialized
destinations alike (`DestRenames`). No lowering fact is a premise: all come from `ProgRel`,
formation and source safety. -/
theorem op_prog_target_step_safe {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) (hPresOwn : PreservesOwnIdsBounded language)
    {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {mDst : MemoryPlace language.operands.Ty ty} {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types} {checks : List OperationCheck}
    {addrs : List (Sigma (MemoryPlace language.operands.Ty))}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .op mDst fop mArgs checks addrs⟩)
    (hPP : mem.PromotionPlacesWF language)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (wf : mem.LayoutsWF) (rh' : ResidentHandles ssa.regView.metaView q')
    (hActs : mem.Acts q) {plan : LiftPlan} (hPlan : mem.liftPlan q = some plan) :
    LiftStep P stk q q' plan := by
  have wf' := ssa.regView_layoutsWF P.header.layoutsEq wf
  have hR0 := hPR.1.1
  -- the lowering, from the point relation
  obtain ⟨hBlkAt, hCompat, ops1, b1, rho2, body, hIR, hLow, hBody, ⟨rest, hDrop⟩, hNext⟩ :=
    hPR.inst_lowered P hBlk hOp
  obtain ⟨rho1, loads, sArgs, sDst, mAddrs, hAR, hDR, rfl, rfl, rfl⟩ := InstRenames.op_inv hIR
  rw [Memory.liftPlan_inst hBlkAt hOp] at hPlan
  simp only [Memory.instPlan, Option.some.injEq] at hPlan
  subst hPlan
  have hLWF : LoadsWellFormed mem ssa.regView q.frame (ssa.baseOf q.frame) rho loads [] :=
    hLow.loadsWellFormed hForm hPP hBlk (List.mem_of_getElem? hOp) hAR.matLoads_op
  -- the source reads the arguments, whether it steps or traps, so the target's loads run, forced
  have hQX : q.resourceExhausted = false := hActs.1
  obtain ⟨values, afterReads, hReadM⟩ : ∃ values afterReads, mem.readArgs mArgs q = some (values, afterReads) := by
    rcases hActs.2 with ⟨n₀, hS₀⟩ | hRes
    · obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
      obtain ⟨-, hI₀⟩ := Memory.StepWith.inst hBlkAt hOp hW₀
      rcases hI₀ with ⟨-, h⟩ | ⟨-, p, h⟩
      · obtain ⟨values, afterReads, -, -, -, -, -, -, hReadM, -⟩ := h; exact ⟨_, _, hReadM⟩
      · obtain ⟨values, afterReads, -, -, -, -, -, -, hReadM, -⟩ := h; exact ⟨_, _, hReadM⟩
    · have hT := instructionTrap_of_result hQX hBlkAt hOp hRes
      cases h : mem.readArgs mArgs q with
      | none => simp [Memory.instructionTrap, h, bind, Option.bind] at hT
      | some p => exact ⟨p.1, p.2, rfl⟩
  have hArgsReady : MixedArgsReady mem q mArgs :=
    MixedArgsReady.of_readOperands hAR.readsWhole (by rw [← readArgs_eq_readOperands]; exact hReadM)
  obtain ⟨vsL, qL, hL⟩ := readArgs_loads_readable hWF.memMicroInv (loadsWellFormed_isMatRead hLWF) hAR
    hArgsReady hReadM
  have hDropL : body.drop q'.instruction =
      loads.map (decodeRegOp (ssa.baseOf q.frame)) ++ body.drop (q'.instruction + loads.length) := by
    rw [hDrop, ← List.drop_drop, hDrop, List.map_append, List.append_assoc, List.drop_left' (by simp)]
  obtain ⟨q'L, hExec, hRun, hBodyL, hFL, hBL, hIL, hLC⟩ :=
    hPR.loads_forced hForm hCompat hWF hWF' wf' rh' hQX hBody hDropL hLWF hL
  rw [hAR.loadCount] at hRun
  have hOpL : body[q'L.instruction]? = some (decodeRegOp (ssa.baseOf q.frame)
      (.located orig (.op sDst fop sArgs checks mAddrs))) := by
    rw [hIL, ← List.getElem?_drop, hDrop]; simp
  -- the hosted results agree at the lowered `.op`, whether the source steps or traps
  have hRes : ssa.regView.hostedResult q'L = memHostedResult mem q := by
    obtain ⟨blkL, hBlkL⟩ := ssa.regView_blockAt_of_bodyAt hBodyL
    have hXL : q'L.resourceExhausted = false :=
      hExec.exhausted.trans ((R.to_checkpoint hR0).exhaustedEq.trans hQX)
    have h := terminalObservation_located_agree P.projectEq hQX hXL hBlkAt hOp hBodyL hBlkL hOpL
      (op_trap_agree hForm hCompat hR0 hWF hWF' hLWF hAR (by rw [hReadM]; rfl) hExec mDst
        (decodeDest (ssa.baseOf q.frame) sDst) fop checks
        (mAddrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩) (mAddrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩))
    exact hostedResult_agree_of P.projectEq h.1 h.2
  rcases hActs.2 with ⟨n₀, hS₀⟩ | hObs
  rotate_left
  · exact LiftStep.observe hRun hRes hObs
  -- forward progress at the lowered `.op`, by destination
  have hProg : ∀ n, mem.Step q n → ∃ qT, ssa.regView.Step q'L qT := fun _ _ => by
    cases hDR with
    | virtual x v hNI =>
      exact op_target_progress_safe hForm P.header hPresOwn hCompat hR0 hWF hWF' hBlkAt hOp rfl hPP hLow hAR hNI
        ⟨n₀, hS₀⟩ hExec hBodyL hOpL
    | materialized p =>
      exact op_mat_target_progress_safe hForm P.header hPresOwn hCompat hR0 hWF hWF' hBlkAt hOp rfl hPP hLow hAR
        ⟨n₀, hS₀⟩ hExec hBodyL hOpL
  refine .matched hRun hRes (prog := hProg) fun ch qT hT => ?_
  -- the matched source step, by destination
  obtain ⟨q₁, hM, hN, hR1⟩ : ∃ q₁, mem.StepWith ch q q₁ ∧ q₁.resourceExhausted = false ∧
      R mem ssa.regView (ssa.baseOf q.frame) rho2 [] [] q₁ qT := by
    cases hDR with
    | virtual x v hNI =>
      obtain ⟨q₁, hM, hN, hR1, -⟩ := op_target_step_safe hForm P.header hPresOwn hCompat hR0 hWF hWF'
        hBlkAt hOp rfl hPP hLow hAR hNI ⟨n₀, hS₀⟩ hExec hBodyL hOpL ch hT
      exact ⟨q₁, hM, hN, hR1⟩
    | materialized p =>
      obtain ⟨q₁, hM, hN, hR1, -⟩ := op_mat_target_step_safe hForm P.header hPresOwn hCompat hR0 hWF hWF'
        hBlkAt hOp rfl hPP hLow hAR ⟨n₀, hS₀⟩ hExec hBodyL hOpL ch hT
      exact ⟨q₁, hM, hN, hR1⟩
  have hRel1 := R.to_checkpoint hR1
  -- both steps are normal `.op` steps at the same answer
  obtain ⟨-, hIM⟩ := Memory.StepWith.inst hBlkAt hOp hM
  obtain hIM : mem.InstructionStepChoice ch q q₁ false false (.op mDst fop mArgs checks _) false := by
    rcases hIM with ⟨-, h⟩ | ⟨hq, -⟩
    · exact h
    · rw [hq] at hN; cases hN
  obtain ⟨-, hCase⟩ := SpikeRegView.StepWith.located_inv hBodyL hOpL hT
  obtain hIT : ssa.regView.metaView.InstructionStepChoice ch q'L qT false true
      (decodeInst (ssa.baseOf q.frame) (.op sDst fop sArgs checks mAddrs)) false := by
    rcases hCase with ⟨-, h⟩ | ⟨hq, -⟩
    · exact h
    · have hX := hRel1.exhaustedEq; rw [hq, hN] at hX; cases hX
  obtain ⟨r, e, chg, hA, hFM, hBM, hIM', hCM⟩ := InstructionStepChoice.op_ctx hIM
  obtain ⟨r', e', chg', hA', hFT, hBT, hIT', hCT⟩ := InstructionStepChoice.op_ctx hIT
  have hChg : chg' = chg := by
    rw [hA] at hA'; cases hA'; rfl
  have hNT : qT.resourceExhausted = false := by
    have e := hRel1.exhaustedEq
    first | exact e.trans hN | exact e.symm.trans hN
  refine ⟨q₁, hM, .rel (stk' := stk) hNT (.refl _) (ProgRel.of_next_inst hNext hR1 hFM hBM hIM' (hFT.trans hFL) (hBT.trans hBL)
    (by rw [hIT', hIL, List.length_append, List.length_singleton, Nat.add_assoc]) ?_)⟩
  rw [hCM, hCT, applyOperation_callers_false q'L, hLC, ← applyOperation_callers_false q', hChg]
  exact CallersRel.applyOperation hPR.2 chg chg rfl

end Concrete.Memory.SSARenamingSpike
