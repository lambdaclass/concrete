import Concrete.Memory.SSARenamingOpObservation
import Concrete.Memory.SSARenamingCallForced

/-!
# The `.op` backward step at the program relation (IR1 spike, unsealed; C1)

`op_prog_target_step_safe` lifts the `.op` backward steps (`op_target_step_safe` for a virtual
destination, `op_mat_target_step_safe` for a materialized one) from `R` with loose lowering premises
to `ProgRel`: every lowering fact comes from the point relation (`PointRel.next_inst_lowered`,
`InstRenames.op_inv`), the loads' well-formedness from formation (`InstLoweredAt.loadsWellFormed`),
and the run of the loads is the target's own forced run (`ExecSyntheticLoads.forcedRun`), as for the
call (`call_target_step_safe`). The related states land in `ProgRel` at the next instruction: the
point relation advances (`PointRel.next_inst_lowered`), and the saved frames stay related because
both sides apply the same operation store (`CallersRel.applyOperation`; the store is part of the
shared choice's answer).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- A normal single-destination write keeps the running function, block, instruction and the
saved frames. -/
theorem DestOutcomeWith.ctx {memory : Memory lang profile} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {v : language.operands.Val} {pls : List Placement}
    {a b : MemoryRegisters language profile} {st : Bool}
    (h : memory.DestOutcomeWith dst v pls a b st false) :
    b.frame = a.frame ∧ b.block = a.block ∧ b.instruction = a.instruction ∧ b.callers = a.callers := by
  unfold Memory.DestOutcomeWith at h
  split at h
  · simp only [Memory.ParamOutcomeWith, Bool.false_eq_true, ↓reduceIte] at h
    have hW := h.writeParams
    obtain ⟨⟨hF, hB, hI, -, -⟩, -⟩ := writeParams_grows hW rfl
    exact ⟨hF, hB, hI, WriteParams.callers hW⟩
  · simp only [Bool.false_eq_true, ↓reduceIte] at h
    obtain ⟨-, -, -, hV, -⟩ := h
    obtain ⟨⟨hF, hB, hI, -, -⟩, -⟩ := writeValue_grows hV
    exact ⟨hF, hB, hI, writeValue_callers hV⟩

/-- **The context of a normal `.op` step** (either semantics: `Memory` and the register view's
`metaView` are both `Memory` programs): the frame and block stay, the instruction advances, and the
saved frames change only through `applyOperation` with the answer's operation store. -/
theorem InstructionStepChoice.op_ctx {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {sd : Bool}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {fop : lang.operation opcode types ty}
    {args : Args (MemoryRead language.operands.Ty lang.literal) types} {checks : List OperationCheck}
    {addrs : List (Sigma (MemoryPlace language.operands.Ty))}
    (h : memory.InstructionStepChoice c s n false sd (.op dst fop args checks addrs) false) :
    ∃ result effects changed, c.answer = some (result, effects, changed) ∧
      n.frame = s.frame ∧ n.block = s.block ∧ n.instruction = s.instruction + 1 ∧
      n.callers = (Memory.applyOperation s false changed).callers := by
  obtain ⟨values, afterReads, operands, result, effects, changed, stored, hAns, hRead, -, -, -, -,
    hDest, rfl⟩ := h
  rw [readArgs_eq_readOperands] at hRead
  have hRF := Memory.readOperands_frame hRead
  obtain ⟨hPF, hPB, hPI, hPC, -⟩ := prepareAddresses_ctx afterReads addrs
  obtain ⟨hDF, hDB, hDI, hDC⟩ := DestOutcomeWith.ctx hDest
  refine ⟨result, effects, changed, hAns, ?_, ?_, ?_, ?_⟩
  · exact hDF.trans (hPF.trans hRF.frame)
  · exact hDB.trans (hPB.trans hRF.block)
  · show stored.instruction + 1 = s.instruction + 1
    rw [hDI]; exact congrArg (· + 1) (hPI.trans hRF.instruction)
  · show stored.callers = _
    rw [hDC, applyOperation_callers_false, applyOperation_callers_false, hPC, hRF.callers]

/-- **The `.op` backward step at `ProgRel` (C1).** At an `.op` related by `ProgRel` at a checkpoint
of a safe source, the register view's run from `q'` to the lowered `.op` is a forced run (its
loads, in `q'`'s frame and block), and every target step from there at a choice `ch` is matched by
one source step at `ch`, landing in `ProgRel` at the next instruction. Virtual and materialized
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
    (hSafe : ∃ n₀, mem.Step q n₀) :
    ∃ (k : Nat) (q'L : MemoryRegisters language profile),
      ssa.regView.ForcedRun (fun s => s.frame = q'.frame ∧ s.block = q'.block) k q' q'L ∧
      ∀ ch qT, ssa.regView.StepWith ch q'L qT →
        ∃ n rho', mem.StepWith ch q n ∧ ProgRel mem ssa P rho' [] [] stk n qT := by
  have wf' := ssa.regView_layoutsWF P.header.layoutsEq wf
  have hR0 := hPR.1.1
  have hRel := R.to_checkpoint hR0
  have hBlkAt : mem.blockAt q = some mBlk := by rw [blockAt_eq_blockOf]; exact hBlk
  obtain ⟨gq, hgq, -, -⟩ := blockOf_mem hBlk
  have hCompat : FrameCompat mem ssa q.frame (ssa.baseOf q.frame) := P.compat q.frame (by rw [hgq]; rfl)
  -- the lowering, from the point relation
  obtain ⟨ops1, b1, rho2, body, hIR, hFresh, hBody, ⟨rest, hDrop⟩, ⟨sBody, sBnd, hLook, hSub⟩, hNext⟩ :=
    hPR.1.2.next_inst_lowered hBlk hOp
  obtain ⟨rho1, loads, sArgs, sDst, mAddrs, hAR, hDR, rfl, rfl, rfl⟩ := InstRenames.op_inv hIR
  have hLow : InstLoweredAt ssa q.frame rho (loads ++ [.located orig (.op sDst fop sArgs checks mAddrs)]) :=
    ⟨⟨_, _, _, hLook, hSub⟩, hFresh⟩
  have hLWF : LoadsWellFormed mem ssa.regView q.frame (ssa.baseOf q.frame) rho loads [] :=
    hLow.loadsWellFormed (tail := [_]) hForm hPP hBlk (List.mem_of_getElem? hOp) hAR.matLoads_op
  -- the source reads the arguments (safety), so the target's loads run
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  obtain ⟨hQX, hI₀⟩ := Memory.StepWith.inst hBlkAt hOp hW₀
  obtain ⟨values, afterReads, hReadM⟩ : ∃ values afterReads, mem.readArgs mArgs q = some (values, afterReads) := by
    rcases hI₀ with ⟨-, h⟩ | ⟨-, p, h⟩
    · obtain ⟨values, afterReads, -, -, -, -, -, -, hReadM, -⟩ := h; exact ⟨_, _, hReadM⟩
    · obtain ⟨values, afterReads, -, -, -, -, -, -, hReadM, -⟩ := h; exact ⟨_, _, hReadM⟩
  have hArgsReady : MixedArgsReady mem q mArgs :=
    MixedArgsReady.of_readOperands hAR.readsWhole (by rw [← readArgs_eq_readOperands]; exact hReadM)
  obtain ⟨vsL, qL, hL⟩ := readArgs_loads_readable hWF.memMicroInv (loadsWellFormed_isMatRead hLWF) hAR
    hArgsReady hReadM
  obtain ⟨q'L, hExec⟩ := synthetic_loads_prefix_progress hForm loads (preOps := []) (pending := []) hCompat
    (fun _ h => nomatch h) hR0 hWF hWF' hLWF (by simpa using hL)
  -- the target's run to the lowered `.op` is forced
  obtain ⟨blkB, hBlkB⟩ := hPR.1.2.rvBlock
  have hAt : ∀ s : MemoryRegisters language profile, s.frame = q'.frame → s.block = q'.block →
      ssa.regView.bodyAt s.frame s.block = some body ∧ ssa.regView.metaView.blockAt s = some blkB :=
    fun s hs hb => ⟨by rw [hs, hb]; exact hBody, hBlkB s hs hb⟩
  have hDropL : body.drop q'.instruction =
      loads.map (decodeRegOp (ssa.baseOf q.frame)) ++ body.drop (q'.instruction + loads.length) := by
    rw [hDrop, ← List.drop_drop, hDrop, List.map_append, List.append_assoc, List.drop_left' (by simp)]
  have hEx' : q'.resourceExhausted = false := hRel.exhaustedEq.trans hQX
  have hLWF' : LoadsWellFormed mem ssa.regView q'.frame (ssa.baseOf q.frame) rho loads [] := by
    rw [hRel.frameEq]; exact hLWF
  refine ⟨loads.length, q'L, ExecSyntheticLoads.forcedRun wf' hExec hLWF' hAt hDropL hEx' hWF' rh',
    fun ch qT hT => ?_⟩
  obtain ⟨-, hFL, hBL, hIL, -⟩ := hExec.steps hAt hDropL hEx'
  obtain ⟨hBodyL, -⟩ := hAt q'L hFL hBL
  have hOpL : body[q'L.instruction]? = some (decodeRegOp (ssa.baseOf q.frame)
      (.located orig (.op sDst fop sArgs checks mAddrs))) := by
    rw [hIL, ← List.getElem?_drop, hDrop]; simp
  have hLC : q'L.callers = q'.callers := ExecSyntheticLoads.callers hExec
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
  refine ⟨q₁, rho2, hM, ⟨by rw [hFM]; exact hR1, ?_⟩, ?_⟩
  · exact hNext _ _ hFM hBM hIM' (hFT.trans hFL) (hBT.trans hBL)
      (by rw [hIT', hIL, List.length_append, List.length_singleton, Nat.add_assoc])
  · rw [hCM, hCT, applyOperation_callers_false q'L, hLC, ← applyOperation_callers_false q', hChg]
    exact CallersRel.applyOperation hPR.2 chg chg rfl

end Concrete.Memory.SSARenamingSpike
