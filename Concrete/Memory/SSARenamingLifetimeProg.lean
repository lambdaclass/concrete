import Concrete.Memory.SSARenamingEnd
import Concrete.Memory.SSARenamingInstCtx

/-!
# The `beginLifetime`/`endLifetime` backward steps at the program relation (IR1 spike, unsealed; C1)

`InstRenames` lowers a lifetime instruction by the class of its root, which the constructor carries
(`mem.classAt fn x`): a virtual root's begin/end is dropped, a materialized root's is kept as
`.located`. The lifts below take the class from the constructor (`InstRenames.begin_inv`,
`InstRenames.end_inv`), never as a loose premise, and every other lowering fact from the point
relation (`ProgRel.inst_lowered`):

- a virtual root: the target runs nothing (no loads, no op), so the source stutters, one step at
  `⟨[], none⟩` (`begin_virtual_target_step_safe`, `end_virtual_target_step_safe`), landing in
  `ProgRel` at the next instruction against the unchanged register state;
- a materialized root: every target step at a choice `ch` at the located begin/end is matched by
  one source step at `ch` (`begin_mat_target_step_safe`, `end_mat_target_step_safe`), landing in
  `ProgRel` at the next instruction, or, for a begin, both exhausted (`ExhaustedRel`).

Both lifts are `LiftStep`s, the one result type of every program-level lift (`SSARenamingLiftStep`).
Their plan (`Memory.liftPlan`) is `⟨.ofStorage c, 0, 0⟩` for the root's class `c`: a lifetime
instruction lowers to no loads, so the target's forced prefix is empty (`ForcedRun 0`), and a matched
begin or end leaves no forced steps after it. A virtual root's step is a source `stutter` against
`q'` that decreases `remainingInstructions`; a materialized root's is `matched` at every target
choice, landing in `ProgRel` (`Landed.rel`) or, for a begin, both exhausted (`Landed.exhausted`).
The updated map and the stack in `Landed` are existential, as in every lift.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## Inverting the lifetime clauses -/

/-- **Inverting the `beginLifetime` clause**: the map is unchanged, and the root's class (carried
by the constructor) decides the lowering: nothing for a virtual root, the located begin for a
materialized one. -/
theorem InstRenames.begin_inv {mem : Memory lang profile} {fn : FnId} {blk : BlockId} {idx : Nat}
    {rho0 rho' : Rho language.operands.Ty lang.literal} {orig : Origin} {x : PlaceId}
    {ops : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {b : List Origin}
    (h : InstRenames mem fn blk idx rho0 ⟨orig, .beginLifetime x⟩ ops b rho') :
    rho' = rho0 ∧
      ((mem.classAt fn x = some .virtual ∧ ops = []) ∨
        (mem.classAt fn x = some .materialized ∧ ops = [.located orig (.beginLifetime x)])) := by
  cases h with
  | beginVirtual hX => exact ⟨rfl, .inl ⟨hX, rfl⟩⟩
  | beginMaterialized hX => exact ⟨rfl, .inr ⟨hX, rfl⟩⟩

/-- **Inverting the `endLifetime` clause**: a virtual root's end is dropped and forgotten by the
map; a materialized root's end is kept and the map is unchanged. -/
theorem InstRenames.end_inv {mem : Memory lang profile} {fn : FnId} {blk : BlockId} {idx : Nat}
    {rho0 rho' : Rho language.operands.Ty lang.literal} {orig : Origin} {x : PlaceId}
    {ops : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {b : List Origin}
    (h : InstRenames mem fn blk idx rho0 ⟨orig, .endLifetime x⟩ ops b rho') :
    (mem.classAt fn x = some .virtual ∧ ops = [] ∧ rho' = updateRho rho0 x none) ∨
      (mem.classAt fn x = some .materialized ∧ ops = [.located orig (.endLifetime x)] ∧ rho' = rho0) := by
  cases h with
  | endVirtual hX => exact .inl ⟨hX, rfl, rfl⟩
  | endMaterialized hX => exact .inr ⟨hX, rfl, rfl⟩

/-! ## The lifts -/

/-- **The `beginLifetime` backward step at `ProgRel`, as a `LiftStep` (C1).** At a `beginLifetime x`
related by `ProgRel` at a checkpoint of a safe source, the plan's forced prefix is empty, and
either the root is virtual and the source stutters (one step at `⟨[], none⟩`, `ProgRel` against
the unchanged `q'`), or it is materialized and every target
step from `q'` at a choice `ch` is matched by one source step at `ch`, landing in `ProgRel` at the
next instruction or both exhausted. The class comes from the renaming (`InstRenames.begin_inv`).
No lowering fact is a premise. -/
theorem begin_prog_target_step_safe {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed)
    {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {x : PlaceId}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .beginLifetime x⟩)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (wf : mem.LayoutsWF) (rh : ResidentHandles mem q) (rh' : ResidentHandles ssa.regView.metaView q')
    (hSafe : ∃ n₀, mem.Step q n₀) {plan : LiftPlan} (hPlan : mem.liftPlan q = some plan) :
    LiftStep P stk q q' plan := by
  obtain ⟨hBlkAt, hCompat, ops1, b1, rho1, body, hIR, -, hBody, ⟨rest, hDrop⟩, hNext⟩ :=
    hPR.inst_lowered P hBlk hOp
  rw [Memory.liftPlan_inst hBlkAt hOp] at hPlan
  obtain ⟨rfl, ⟨hX, rfl⟩ | ⟨hMat, rfl⟩⟩ := InstRenames.begin_inv hIR
  · -- a virtual root: the source stutters
    simp only [Memory.instPlan, hX, Option.map_some, Option.some.injEq] at hPlan
    subst hPlan
    obtain ⟨q₁, hM, hR1, -⟩ := begin_virtual_target_step_safe hPR.1.1 hBlkAt hOp rfl hX hSafe
    obtain ⟨-, ⟨-, hIM⟩ | ⟨hq, -⟩⟩ := Memory.StepWith.inst hBlkAt hOp hM
    · obtain ⟨hFM, hBM, hIM', hCM⟩ := InstructionStepChoice.begin_ctx hIM
      exact .stutter (.refl _) hM (remainingInstructions_lt_of_next hBlkAt hOp hFM hBM hIM')
        (ProgRel.of_next_inst hNext hR1 hFM hBM hIM' rfl rfl rfl (by rw [hCM]; exact hPR.2))
    · have hE := (R.to_checkpoint hR1).exhaustedEq
      have hE0 := (R.to_checkpoint hPR.1.1).exhaustedEq
      obtain ⟨hQX, -⟩ := Memory.StepWith.inst hBlkAt hOp hM
      have h := hE.symm.trans hE0
      rw [hq, hQX] at h; cases h
  · -- a materialized root: the target's located begin is matched
    simp only [Memory.instPlan, hMat, Option.map_some, Option.some.injEq] at hPlan
    subst hPlan
    have hAtR : body[q'.instruction]? = some (decodeRegOp (ssa.baseOf q.frame) (.located orig (.beginLifetime x))) := by
      have h0 := congrArg (fun l => l[0]?) hDrop
      simpa [List.getElem?_drop] using h0
    obtain ⟨blkR, hBlkR⟩ := ssa.regView_blockAt_of_bodyAt hBody
    have hRes : ssa.regView.hostedResult q' = memHostedResult mem q := by
      obtain ⟨n₀, hS₀⟩ := hSafe
      exact hostedResult_quiet_agree hS₀
        ((R.to_checkpoint hPR.1.1).exhaustedEq.trans (Memory.not_exhausted_of_step hS₀)) hBody hBlkR hAtR
        fun _ => rfl
    have hMat' : mem.classAt q.frame x = some .materialized := hMat
    refine .matched (.refl _) hRes (prog := fun _ _ => begin_mat_target_progress_safe hForm hCompat hPR.1.1
      hBlkAt hOp rfl hBody hAtR hMat' hSafe) fun ch qT hT => ?_
    obtain ⟨n, hM, hCase⟩ := begin_mat_target_step_safe hForm hCompat hPR.1.1 hWF hWF' P.header wf rh rh'
      hBlkAt hOp rfl hBody hBlkR hAtR hMat' hSafe ch hT
    refine ⟨n, hM, ?_⟩
    rcases hCase with ⟨hN, hR1, -⟩ | hEx
    · obtain ⟨-, ⟨-, hIM⟩ | ⟨hq, -⟩⟩ := Memory.StepWith.inst hBlkAt hOp hM
      · obtain ⟨-, hCaseT⟩ := SpikeRegView.StepWith.located_inv hBody hAtR hT
        obtain ⟨-, hIT⟩ | ⟨hq, -⟩ := hCaseT
        · obtain ⟨hFM, hBM, hIM', hCM⟩ := InstructionStepChoice.begin_ctx hIM
          obtain ⟨hFT, hBT, hIT', hCT⟩ := InstructionStepChoice.begin_ctx hIT
          exact .rel (stk' := stk) hN (.refl _) (ProgRel.of_next_inst hNext hR1 hFM hBM hIM' hFT hBT hIT'
            (by rw [hCM, hCT]; exact hPR.2))
        · rw [hq] at hN; cases hN
      · have hE := (R.to_checkpoint hR1).exhaustedEq
        rw [hq, hN] at hE; cases hE
    · exact .exhausted hEx

/-- **The `endLifetime` backward step at `ProgRel`, as a `LiftStep` (C1).** At an `endLifetime x`
related by `ProgRel` at a checkpoint of a safe source, the plan's forced prefix is empty, and
either the root is virtual and the source stutters (one step at `⟨[], none⟩`, `ProgRel` under `rho`
forgetting `x`, against the unchanged `q'`), or it is
materialized and every target step from `q'` at a choice `ch` is matched by one source step at
`ch`, landing in `ProgRel` at the next instruction. An end never exhausts. The class comes from the
renaming (`InstRenames.end_inv`). No lowering fact is a premise. -/
theorem end_prog_target_step_safe {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa)
    {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {x : PlaceId}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .endLifetime x⟩)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hSafe : ∃ n₀, mem.Step q n₀) {plan : LiftPlan} (hPlan : mem.liftPlan q = some plan) :
    LiftStep P stk q q' plan := by
  obtain ⟨hBlkAt, hCompat, ops1, b1, rho1, body, hIR, -, hBody, ⟨rest, hDrop⟩, hNext⟩ :=
    hPR.inst_lowered P hBlk hOp
  rw [Memory.liftPlan_inst hBlkAt hOp] at hPlan
  obtain ⟨hX, rfl, rfl⟩ | ⟨hMat, rfl, rfl⟩ := InstRenames.end_inv hIR
  · -- a virtual root: the source stutters
    simp only [Memory.instPlan, hX, Option.map_some, Option.some.injEq] at hPlan
    subst hPlan
    obtain ⟨q₁, hM, hR1, -⟩ := end_virtual_target_step_safe hPR.1.1 hWF hBlkAt hOp rfl hX hSafe
    obtain ⟨-, ⟨-, hIM⟩ | ⟨-, p, hIM⟩⟩ := Memory.StepWith.inst hBlkAt hOp hM
    · obtain ⟨hFM, hBM, hIM', hCM⟩ := InstructionStepChoice.end_ctx hIM
      exact .stutter (.refl _) hM (remainingInstructions_lt_of_next hBlkAt hOp hFM hBM hIM')
        (ProgRel.of_next_inst hNext hR1 hFM hBM hIM' rfl rfl rfl (by rw [hCM]; exact hPR.2))
    · exact (InstructionStepChoice.end_not_exhausting hIM).elim
  · -- a materialized root: the target's located end is matched
    simp only [Memory.instPlan, hMat, Option.map_some, Option.some.injEq] at hPlan
    subst hPlan
    have hAtR : body[q'.instruction]? = some (decodeRegOp (ssa.baseOf q.frame) (.located orig (.endLifetime x))) := by
      have h0 := congrArg (fun l => l[0]?) hDrop
      simpa [List.getElem?_drop] using h0
    obtain ⟨blkR, hBlkR⟩ := ssa.regView_blockAt_of_bodyAt hBody
    have hRes : ssa.regView.hostedResult q' = memHostedResult mem q := by
      obtain ⟨n₀, hS₀⟩ := hSafe
      exact hostedResult_quiet_agree hS₀
        ((R.to_checkpoint hPR.1.1).exhaustedEq.trans (Memory.not_exhausted_of_step hS₀)) hBody hBlkR hAtR
        fun _ => rfl
    refine .matched (.refl _) hRes (prog := fun _ _ => end_mat_target_progress_safe P.header hCompat hPR.1.1
      hWF hWF' hBlkAt hOp rfl hBody hBlkR hAtR hMat hSafe) fun ch qT hT => ?_
    obtain ⟨n, hM, hR1, -⟩ := end_mat_target_step_safe P.header hCompat hPR.1.1 hWF hWF'
      hBlkAt hOp rfl hBody hBlkR hAtR hMat hSafe hT
    refine ⟨n, hM, ?_⟩
    obtain ⟨-, ⟨-, hIM⟩ | ⟨-, p, hIM⟩⟩ := Memory.StepWith.inst hBlkAt hOp hM
    · obtain ⟨-, ⟨hNT, hIT⟩ | ⟨-, p', hIT⟩⟩ := SpikeRegView.StepWith.located_inv hBody hAtR hT
      · obtain ⟨hFM, hBM, hIM', hCM⟩ := InstructionStepChoice.end_ctx hIM
        obtain ⟨hFT, hBT, hIT', hCT⟩ := InstructionStepChoice.end_ctx hIT
        exact .rel (stk' := stk) hNT (.refl _) (ProgRel.of_next_inst hNext hR1 hFM hBM hIM' hFT hBT hIT'
          (by rw [hCM, hCT]; exact hPR.2))
      · exact (InstructionStepChoice.end_not_exhausting hIT).elim
    · exact (InstructionStepChoice.end_not_exhausting hIM).elim

end Concrete.Memory.SSARenamingSpike
