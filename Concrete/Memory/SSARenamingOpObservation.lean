import Concrete.Memory.SSARenamingOpMat
import Concrete.Memory.SSARenamingObservation

/-!
# Observation agreement at an `.op` (IR1 spike, unsealed)

`terminalObservation_op_agree` is the `.op` counterpart of `terminalObservation_call_agree`: at an
`.op` related by `ProgRel` at a checkpoint, after ANY run of the `.op`'s synthetic loads, the
register view at the lowered `.op` observes what `Memory` observes at the source `.op`, for every
destination (virtual or materialized). The traps agree by `op_trap_agree`.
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

/-- **Observations agree at an `.op`.** At an `.op` related by `ProgRel` at a checkpoint, after ANY
run of the `.op`'s synthetic loads, the register view (at the lowered `.op`, same origin) observes
what `Memory` observes at the source `.op`, whatever the destination: the traps agree
(`op_trap_agree`) and so do the diagnostics. The source reads its arguments (`hSrcRead`), as it
does whenever it traps and whenever it is safe. -/
theorem terminalObservation_op_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed)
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
    (hSrcRead : (mem.readArgs mArgs q).isSome) (hEx : q.resourceExhausted = false)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q') :
    ∃ loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)),
      ∀ q'L, ExecSyntheticLoads ssa.regView (ssa.baseOf q.frame) loads q' q'L →
        ssa.regView.terminalObservation q'L = mem.terminalObservation q ∧
          ssa.regView.trapOrigin q'L = memTrapOrigin mem q := by
  obtain ⟨⟨hR, hPt⟩, -⟩ := hPR
  obtain ⟨ops1, b1, rho2, body, hIR, hFresh, hBody, ⟨rest, hDrop⟩, ⟨sBody, sBnd, hLook, hSub⟩, -⟩ :=
    hPt.next_inst_lowered hBlk hOp
  obtain ⟨rho1, loads, sArgs, sDst, mAddrs, hAR, -, rfl, rfl, rfl⟩ := InstRenames.op_inv hIR
  refine ⟨loads, fun q'L hExec => ?_⟩
  have hLWF : LoadsWellFormed mem ssa.regView q.frame (ssa.baseOf q.frame) rho loads [] :=
    InstLoweredAt.loadsWellFormed (tail := [_]) ⟨⟨_, _, _, hLook, hSub⟩, hFresh⟩ hForm hPP hBlk
      (List.mem_of_getElem? hOp) hAR.matLoads_op
  obtain ⟨gq, hgq, -, -⟩ := blockOf_mem hBlk
  have hCompat : FrameCompat mem ssa q.frame (ssa.baseOf q.frame) := P.frameCompat hgq
  obtain ⟨blkB, hBlkB⟩ := hPt.rvBlock
  have hAt : ∀ s : MemoryRegisters language profile, s.frame = q'.frame → s.block = q'.block →
      ssa.regView.bodyAt s.frame s.block = some body ∧ ssa.regView.metaView.blockAt s = some blkB :=
    fun s hs hb => ⟨by rw [hs, hb]; exact hBody, hBlkB s hs hb⟩
  have hDropL : body.drop q'.instruction =
      loads.map (decodeRegOp (ssa.baseOf q.frame)) ++ body.drop (q'.instruction + loads.length) := by
    rw [hDrop, ← List.drop_drop, hDrop, List.map_append, List.append_assoc, List.drop_left' (by simp)]
  obtain ⟨-, hFL, hBL, hIL, hXL⟩ := hExec.steps hAt hDropL ((R.to_checkpoint hR).exhaustedEq.trans hEx)
  obtain ⟨hBodyL, hBlkL⟩ := hAt q'L hFL hBL
  have hOpL : body[q'L.instruction]? = some (decodeRegOp (ssa.baseOf q.frame)
      (.located orig (.op sDst fop sArgs checks mAddrs))) := by
    rw [hIL, ← List.getElem?_drop, hDrop]; simp
  have hTrapEq := op_trap_agree hForm hCompat hR hWF hWF' hLWF hAR hSrcRead hExec mDst
    (decodeDest (ssa.baseOf q.frame) sDst) fop checks
    (mAddrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩) (mAddrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)
  have hBM : mem.blockAt q = some mBlk := by rw [blockAt_eq_blockOf]; exact hBlk
  refine ⟨?_, ?_⟩
  · simp only [SpikeRegView.terminalObservation, Memory.terminalObservation, hEx, hXL, hBM, hBlkL,
      hBodyL, hOp, hOpL, decodeRegOp, decodeInst, P.projectEq, Bool.false_eq_true, ↓reduceIte, bind,
      Option.bind, pure]
    exact congrArg (fun t => Option.bind t _) hTrapEq
  · simp only [SpikeRegView.trapOrigin, memTrapOrigin, hBM, hBlkL, hBodyL, hOp, hOpL, decodeRegOp,
      bind, Option.bind]

end Concrete.Memory.SSARenamingSpike
