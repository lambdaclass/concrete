import Concrete.Memory.SSARenamingCallStep
import Concrete.Memory.SSARenamingChoiceSim

/-!
# The call backward step at the target's choice (IR1 spike, unsealed; rd22 task 3)

`call_target_step_safe` is the call's backward step, on the pattern of `return_target_step_safe`.
At a call site related by `ProgRel`, after the register view runs the call's synthetic loads, every
register-view step at a choice `ch` (which is at the lowered call: `call_lowered_at`) is matched by a source step at `ch`:

- a normal target call by a normal source call into the callee, related by `ProgRel` with the
  call site's record pushed (`call_simulates`); the source's entry write consumes the target's
  placements, because the allocation requests match (`WriteParamsWith.placements_eq` over the
  fresh callee frames, which hold no backing handles, and the equal handle tables after);
- an exhausted target call by an exhausted source call (`exhaustion_bridge`, the requests agreeing
  by `entry_request_agree`), in `ExhaustedRel`.

The source's step is not assumed: source safety gives some step, whose operand read makes the
operands ready (`OperandsReady.of_readOperands`). Each side's checkpoint is its own reachable
invariant (`StateWF`, `ResidentHandles`); the register view's after the loads comes from the loads
(`ExecSyntheticLoads.stateWF`, `ExecSyntheticLoads.resident`).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **A call's operands are ready where the source reads them**: a renamed call reads whole
places (`OperandsRename.readsWhole`), so the source's read makes them ready. -/
theorem ProgRel.call_ready {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {callee : FnId}
    {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks : List OperationCheck}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .call callee mDst mArgs checks⟩)
    {values : List language.operands.Val} {a : MemoryRegisters language profile}
    (hReadM : mem.readOperands mArgs q = some (values, a)) : OperandsReady mem q mArgs := by
  have hWhole : ReadsWhole (lang := lang) mArgs := by
    obtain ⟨_, _, _, _, hIR, -, -, -⟩ := hPR.1.2.next_inst hBlk hOp
    obtain ⟨_, _, _, _, hOR, -, -, -⟩ := InstRenames.call_inv hIR
    exact hOR.readsWhole
  exact OperandsReady.of_readOperands hWhole hReadM

/-- **The call backward step from source safety, per load run (rd22 task 3).** See the module doc.
It also gives the call's loads' facts, the lowered block they lie in, and a run of them; the
restatement over the target's own runs is `call_target_step_safe` (SSARenamingCallForced). Only
the source's operand read is needed for the loads, their run and the hosted agreement at the
lowered call (`call_trap_agree`, `terminalObservation_located_agree`), which hold whether the
source steps or traps there (rd42 observing ruling); the matched step needs the source step. -/
theorem call_target_step_safe_runs {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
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
    (hQX : q.resourceExhausted = false)
    (hRead : ∃ values a, mem.readOperands mArgs q = some (values, a)) :
    ∃ loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)),
      LoadsWellFormed mem ssa.regView q.frame (ssa.baseOf q.frame) rho loads [] ∧
      (∃ sArgs rho1, OperandsRename (.instOperand q.frame q.block q.instruction) 0 rho mArgs loads sArgs rho1) ∧
      (∃ (body : List (MemoryViewOp lang)) (blkB : MemoryBlock lang),
        (∀ s : MemoryRegisters language profile, s.frame = q'.frame → s.block = q'.block →
          ssa.regView.bodyAt s.frame s.block = some body ∧ ssa.regView.metaView.blockAt s = some blkB) ∧
        body.drop q'.instruction = loads.map (decodeRegOp (ssa.baseOf q.frame)) ++
          body.drop (q'.instruction + loads.length)) ∧
      (∃ q'L, ExecSyntheticLoads ssa.regView (ssa.baseOf q.frame) loads q' q'L) ∧
      (∀ q'L, ExecSyntheticLoads ssa.regView (ssa.baseOf q.frame) loads q' q'L →
        ssa.regView.hostedResult q'L = memHostedResult mem q) ∧
      ∀ (_ : ∃ n₀, mem.Step q n₀) q'L ch qT, ExecSyntheticLoads ssa.regView (ssa.baseOf q.frame) loads q' q'L → ssa.regView.StepWith ch q'L qT →
        ∃ n, mem.StepWith ch q n ∧
          ((qT.resourceExhausted = false ∧ ∃ (s : SavedFrame lang) (g : MemoryGraph lang),
              s.blk = q.block ∧ s.idx = q.instruction ∧ mem.graphAt callee = some g ∧
              ProgRel mem ssa P ((P.witnessOf callee).entryRho g.entry) [] [] (s :: stk) n qT) ∨
            ExhaustedRel n qT) := by
  have wf' := ssa.regView_layoutsWF P.header.layoutsEq wf
  have hRel := R.to_checkpoint hPR.1.1
  have hBlkAt : mem.blockAt q = some mBlk := by rw [blockAt_eq_blockOf]; exact hBlk
  obtain ⟨gq, hgq, -, -⟩ := blockOf_mem hBlk
  have hCompat : FrameCompat mem ssa q.frame (ssa.baseOf q.frame) := P.frameCompat hgq
  obtain ⟨values, a, hReadM⟩ := hRead
  -- the operands are ready: the source read them, and a renamed call reads whole places
  have hReady := hPR.call_ready hBlk hOp hReadM
  -- the renamed call
  obtain ⟨loads, sArgs, sDst, ⟨rho1, hOR, hLWF⟩, hLow, hLoc, hSim⟩ :=
    call_simulates P hForm hPR hBlk hOp hPP hReady hQX hWF hWF'
  refine ⟨loads, hLWF, ⟨sArgs, rho1, hOR⟩, hLow, call_loads_progress hForm hCompat hRel hWF hWF' hLWF hOR hReady hReadM,
    fun q'L hExec => ?_, fun hSafe q'L ch qT hExec hT => ?_⟩
  · -- the hosted results agree at the lowered call, whether the source steps or traps
    obtain ⟨-, -, -, -, hEL, body, blkB, hBodyL, hBlkL, hCallOp⟩ := hLoc q'L hExec
    have h := terminalObservation_located_agree P.projectEq hQX hEL hBlkAt hOp hBodyL hBlkL hCallOp
      (call_trap_agree hForm hCompat hRel hWF hWF' hLWF hOR hReady hExec callee mDst
        (decodeOptDest (ssa.baseOf q.frame) sDst) checks)
    exact hostedResult_agree_of P.projectEq h.1 h.2
  -- the source's call, from safety
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  obtain ⟨-, hI₀⟩ := Memory.StepWith.inst hBlkAt hOp hW₀
  obtain ⟨p₀, ex₀, hI⟩ : ∃ p₀ ex₀, mem.InstructionStepChoice c₀ q p₀ false false
      (.call callee mDst mArgs checks) ex₀ := by
    rcases hI₀ with ⟨-, h⟩ | ⟨-, p, h⟩
    · exact ⟨_, _, h⟩
    · exact ⟨_, _, h⟩
  obtain ⟨hAns₀, -, values₀, a₀, g, entry, hReadM₀, hg, hEntry, -, -⟩ := hI
  rw [hReadM] at hReadM₀
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hReadM₀)
  obtain ⟨-, -, -, -, hEL, body, blkB, hBodyL, hBlkL, hCallOp⟩ := hLoc q'L hExec
  let base := ssa.baseOf q.frame
  let dDst : Option (Sigma (MemoryPlace language.operands.Ty)) := decodeOptDest base sDst
  -- the target's call at `ch`, normal or exhausted
  obtain ⟨exT, pT, hOpC, hNT⟩ : ∃ exT pT,
      ssa.regView.opStepChoice ch q'L pT (decodeRegOp base (.located orig (.call callee sDst sArgs checks))) exT ∧
      ((exT = false ∧ pT = qT ∧ qT.resourceExhausted = false) ∨
        (exT = true ∧ qT = {q'L with resourceExhausted := true})) := by
    have hT' := hT
    unfold SpikeRegView.StepWith at hT'
    rw [hEL] at hT'
    cases hq : qT.resourceExhausted
    · simp only [hq, Bool.false_eq_true, ↓reduceIte] at hT'
      obtain ⟨b, k, hb, -, hM⟩ := hT'
      rw [hBodyL] at hb; cases hb
      rw [hCallOp] at hM
      exact ⟨false, qT, hM, .inl ⟨rfl, rfl, rfl⟩⟩
    · simp only [hq, ↓reduceIte] at hT'
      obtain ⟨rfl, p, b, k, hb, -, hM⟩ := hT'
      rw [hBodyL] at hb; cases hb
      rw [hCallOp] at hM
      exact ⟨true, p, hM, .inr ⟨rfl, rfl⟩⟩
  have hOpC' := hOpC
  obtain ⟨hAnsT, -, values', a', g', entry', hRead', hg', hEntry', -, hPOWT⟩ := hOpC'
  -- the source reads the same values (`call_reads_simulates hForm`)
  obtain ⟨a₂, hReadM₂, hRelA⟩ :=
    call_reads_simulates hForm hCompat hRel hWF hWF' hLWF hOR hReady hExec hRead'
  rw [hReadM] at hReadM₂
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hReadM₂)
  -- the callee and its entry on both sides
  obtain ⟨g0, g'', entryM, entryR, slots, hg0, hg'', hEq, hfM, hfR, hpM, hpR, -, -, hCls, -, -⟩ :=
    P.entries callee g hg
  replace hCls := entrySlots_typed hForm hg'' hfR hpR hCls
  cases (Option.some.inj (hg.symm.trans hg0))
  cases (Option.some.inj (hEntry.symm.trans hfM))
  cases (Option.some.inj (hg'.symm.trans hg''))
  have hEntry'' : g'.blocks.find? (·.id == g.entry) = some entry' := by rw [← hEq]; exact hEntry'
  cases (Option.some.inj (hEntry''.symm.trans hfR))
  have hCompatC : FrameCompat mem ssa callee (ssa.baseOf callee) := P.frameCompat hg
  -- the requests agree
  have hAgree : mem.writeRequest (calleeStart callee g.entry a mDst) entry.params =
      ssa.regView.metaView.writeRequest (calleeStart callee g'.entry a' dDst) entry'.params := by
    rw [hpM, hpR, hEq]
    exact entry_request_agree hForm hCompatC slots hCls hRelA.bytesEq
  have hReqS : mem.StepRequest c₀.answer q (mem.writeRequest (calleeStart callee g.entry a mDst) entry.params) :=
    ⟨mBlk, hBlkAt, by rw [hOp]; exact ⟨values, a, g, entry, hReadM, hg, hEntry, rfl⟩⟩
  have hReqT : ssa.regView.StepRequest ch.answer q'L
      (ssa.regView.metaView.writeRequest (calleeStart callee g'.entry a' dDst) entry'.params) :=
    ⟨body, blkB, hBodyL, hBlkL, by rw [hCallOp]; exact ⟨values, a', g', entry', hRead', hg', hEntry', rfl⟩⟩
  have hWFL' := hExec.stateWF hWF'
  obtain ⟨hFlag, hExh⟩ := exhaustion_bridge wf wf' hWF.core rh hWFL'.core (hExec.resident rh') hW₀ hT
    (hAns₀.trans hAnsT.symm) fun rS rT hS' hT' => by
      rw [Memory.StepRequest.det (Memory.StateWF.matSized hWF) hS' hReqS,
        SpikeRegView.StepRequest.det (Memory.StateWF.matSized hWFL') hT' hReqT]
      exact hAgree
  rcases hNT with ⟨rfl, hpq, hNTx⟩ | ⟨rfl, rfl⟩
  · -- a normal target call: `call_simulates` gives the source's call, at the target's placements
    obtain ⟨s, g₁, n₁, hsb, hsi, hg₁, hS₁, hPR₁⟩ :=
      hSim q'L qT hExec (SpikeRegView.opStep_iff.mpr ⟨ch, hpq ▸ hOpC⟩)
    subst hpq
    have hRel₁ := R.to_checkpoint hPR₁.1.1
    have hN₁x : n₁.resourceExhausted = false := by rw [← hRel₁.exhaustedEq]; exact hNTx
    obtain ⟨c₁, hW₁⟩ := Memory.step_iff_stepWith.mp hS₁
    obtain ⟨-, hI₁⟩ := Memory.StepWith.inst hBlkAt hOp hW₁
    rcases hI₁ with ⟨-, hI₁⟩ | ⟨hx, -⟩
    · obtain ⟨hAns₁, -, values₁, a₁, g₂, entry₂, hRead₁, hg₂, hEntry₂, -, hPOW₁⟩ := hI₁
      rw [hReadM] at hRead₁
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hRead₁)
      cases (Option.some.inj (hg.symm.trans hg₂))
      cases (Option.some.inj (hEntry.symm.trans hEntry₂))
      have hPl : c₁.placements = ch.placements :=
        Memory.WriteParamsWith.placements_eq hPOW₁ hPOWT rfl hRel₁.materializedEq.symm
      have hc : c₁ = ch := by
        obtain ⟨p₁, an₁⟩ := c₁
        obtain ⟨p₂, an₂⟩ := ch
        dsimp only at hAns₁ hAnsT hPl
        subst hAns₁ hAnsT hPl
        rfl
      exact ⟨n₁, hc ▸ hW₁, .inl ⟨hNTx, s, g₁, hsb, hsi, hg₁, hPR₁⟩⟩
    · rw [hx] at hN₁x; cases hN₁x
  · -- an exhausted target call: the source exhausts too, at the target's choice
    have hN₀ : n₀.resourceExhausted = true := hFlag
    refine ⟨n₀, hExh rfl, .inr ⟨hN₀, rfl, ?_⟩⟩
    obtain ⟨rfl, -⟩ := (show n₀ = {q with resourceExhausted := true} ∧ True by
      unfold Memory.StepWith at hW₀
      by_cases hs : q.resourceExhausted = true
      · simp [hs] at hW₀
      · simp only [hs, hN₀, Bool.false_eq_true, ↓reduceIte] at hW₀
        exact ⟨hW₀.1, trivial⟩)
    show q'L.effects = q.effects
    exact (readOperands_effects hRead').symm.trans (hRelA.effectsEq.trans (readOperands_effects hReadM))

end Concrete.Memory.SSARenamingSpike
