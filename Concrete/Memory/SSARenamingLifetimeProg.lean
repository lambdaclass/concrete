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

Both lifts have the one shape every program-level lift has (`ProgRel → ForcedRun k → ProgRel`,
as `bindAssign_virtual_prog_target_step_safe` and `op_prog_target_step_safe`): a forced target
prefix from `q'` to `q'L` (here always empty, `ForcedRun 0`: a lifetime instruction lowers to no
loads), then either a source stutter against `q'L`, which decreases `remainingInstructions`, or a
matched step at every target choice from `q'L`. The updated map is existential, as in the other lifts.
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

/-- **The `beginLifetime` backward step at `ProgRel` (C1).** At a `beginLifetime x` related by
`ProgRel` at a checkpoint of a safe source, the target's forced prefix is empty (`ForcedRun 0`), and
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
    (hSafe : ∃ n₀, mem.Step q n₀) :
    ∃ (k : Nat) (q'L : MemoryRegisters language profile),
      ssa.regView.ForcedRun (fun s => s.frame = q'.frame ∧ s.block = q'.block) k q' q'L ∧
      ((∃ n rho', mem.StepWith ⟨[], none⟩ q n ∧
          remainingInstructions mem n < remainingInstructions mem q ∧
          ProgRel mem ssa P rho' [] [] stk n q'L) ∨
        ∀ ch qT, ssa.regView.StepWith ch q'L qT →
          ∃ n rho', mem.StepWith ch q n ∧
            ((qT.resourceExhausted = false ∧ ProgRel mem ssa P rho' [] [] stk n qT) ∨
              ExhaustedRel n qT)) := by
  refine ⟨0, q', .refl _, ?_⟩
  obtain ⟨hBlkAt, hCompat, ops1, b1, rho1, body, hIR, -, hBody, ⟨rest, hDrop⟩, hNext⟩ :=
    hPR.inst_lowered P hBlk hOp
  obtain ⟨rfl, ⟨hX, rfl⟩ | ⟨hMat, rfl⟩⟩ := InstRenames.begin_inv hIR
  · -- a virtual root: the source stutters
    left
    obtain ⟨q₁, hM, hR1, -⟩ := begin_virtual_target_step_safe hPR.1.1 hBlkAt hOp rfl hX hSafe
    obtain ⟨-, ⟨-, hIM⟩ | ⟨hq, -⟩⟩ := Memory.StepWith.inst hBlkAt hOp hM
    · obtain ⟨hFM, hBM, hIM', hCM⟩ := InstructionStepChoice.begin_ctx hIM
      exact ⟨q₁, _, hM, remainingInstructions_lt_of_next hBlkAt hOp hFM hBM hIM', ProgRel.of_next_inst hNext hR1 hFM hBM hIM' rfl rfl rfl
        (by rw [hCM]; exact hPR.2)⟩
    · have hE := (R.to_checkpoint hR1).exhaustedEq
      have hE0 := (R.to_checkpoint hPR.1.1).exhaustedEq
      obtain ⟨hQX, -⟩ := Memory.StepWith.inst hBlkAt hOp hM
      have h := hE.symm.trans hE0
      rw [hq, hQX] at h; cases h
  · -- a materialized root: the target's located begin is matched
    right
    intro ch qT hT
    have hAtR : body[q'.instruction]? = some (decodeRegOp (ssa.baseOf q.frame) (.located orig (.beginLifetime x))) := by
      have h0 := congrArg (fun l => l[0]?) hDrop
      simpa [List.getElem?_drop] using h0
    obtain ⟨blkR, hBlkR⟩ := ssa.regView_blockAt_of_bodyAt hBody
    have hMat' : mem.classAt q.frame x = some .materialized := hMat
    obtain ⟨n, hM, hCase⟩ := begin_mat_target_step_safe hForm hCompat hPR.1.1 hWF hWF' P.header wf rh rh'
      hBlkAt hOp rfl hBody hBlkR hAtR hMat' hSafe ch hT
    refine ⟨n, rho1, hM, ?_⟩
    rcases hCase with ⟨hN, hR1, -⟩ | hEx
    · obtain ⟨-, ⟨-, hIM⟩ | ⟨hq, -⟩⟩ := Memory.StepWith.inst hBlkAt hOp hM
      · obtain ⟨-, hCaseT⟩ := SpikeRegView.StepWith.located_inv hBody hAtR hT
        obtain ⟨-, hIT⟩ | ⟨hq, -⟩ := hCaseT
        · obtain ⟨hFM, hBM, hIM', hCM⟩ := InstructionStepChoice.begin_ctx hIM
          obtain ⟨hFT, hBT, hIT', hCT⟩ := InstructionStepChoice.begin_ctx hIT
          exact .inl ⟨hN, ProgRel.of_next_inst hNext hR1 hFM hBM hIM' hFT hBT hIT'
            (by rw [hCM, hCT]; exact hPR.2)⟩
        · rw [hq] at hN; cases hN
      · have hE := (R.to_checkpoint hR1).exhaustedEq
        rw [hq, hN] at hE; cases hE
    · exact .inr hEx

/-- **The `endLifetime` backward step at `ProgRel` (C1).** At an `endLifetime x` related by
`ProgRel` at a checkpoint of a safe source, the target's forced prefix is empty (`ForcedRun 0`), and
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
    (hSafe : ∃ n₀, mem.Step q n₀) :
    ∃ (k : Nat) (q'L : MemoryRegisters language profile),
      ssa.regView.ForcedRun (fun s => s.frame = q'.frame ∧ s.block = q'.block) k q' q'L ∧
      ((∃ n rho', mem.StepWith ⟨[], none⟩ q n ∧
          remainingInstructions mem n < remainingInstructions mem q ∧
          ProgRel mem ssa P rho' [] [] stk n q'L) ∨
        ∀ ch qT, ssa.regView.StepWith ch q'L qT →
          ∃ n rho', mem.StepWith ch q n ∧ ProgRel mem ssa P rho' [] [] stk n qT) := by
  refine ⟨0, q', .refl _, ?_⟩
  obtain ⟨hBlkAt, hCompat, ops1, b1, rho1, body, hIR, -, hBody, ⟨rest, hDrop⟩, hNext⟩ :=
    hPR.inst_lowered P hBlk hOp
  obtain ⟨hX, rfl, rfl⟩ | ⟨hMat, rfl, rfl⟩ := InstRenames.end_inv hIR
  · -- a virtual root: the source stutters
    left
    obtain ⟨q₁, hM, hR1, -⟩ := end_virtual_target_step_safe hPR.1.1 hWF hBlkAt hOp rfl hX hSafe
    obtain ⟨-, ⟨-, hIM⟩ | ⟨-, p, hIM⟩⟩ := Memory.StepWith.inst hBlkAt hOp hM
    · obtain ⟨hFM, hBM, hIM', hCM⟩ := InstructionStepChoice.end_ctx hIM
      exact ⟨q₁, _, hM, remainingInstructions_lt_of_next hBlkAt hOp hFM hBM hIM', ProgRel.of_next_inst hNext hR1 hFM hBM hIM' rfl rfl rfl
        (by rw [hCM]; exact hPR.2)⟩
    · exact (InstructionStepChoice.end_not_exhausting hIM).elim
  · -- a materialized root: the target's located end is matched
    right
    intro ch qT hT
    have hAtR : body[q'.instruction]? = some (decodeRegOp (ssa.baseOf q.frame) (.located orig (.endLifetime x))) := by
      have h0 := congrArg (fun l => l[0]?) hDrop
      simpa [List.getElem?_drop] using h0
    obtain ⟨blkR, hBlkR⟩ := ssa.regView_blockAt_of_bodyAt hBody
    obtain ⟨n, hM, hR1, -⟩ := end_mat_target_step_safe P.header hCompat hPR.1.1 hWF hWF'
      hBlkAt hOp rfl hBody hBlkR hAtR hMat hSafe hT
    refine ⟨n, rho1, hM, ?_⟩
    obtain ⟨-, ⟨-, hIM⟩ | ⟨-, p, hIM⟩⟩ := Memory.StepWith.inst hBlkAt hOp hM
    · obtain ⟨-, ⟨-, hIT⟩ | ⟨-, p', hIT⟩⟩ := SpikeRegView.StepWith.located_inv hBody hAtR hT
      · obtain ⟨hFM, hBM, hIM', hCM⟩ := InstructionStepChoice.end_ctx hIM
        obtain ⟨hFT, hBT, hIT', hCT⟩ := InstructionStepChoice.end_ctx hIT
        exact ProgRel.of_next_inst hNext hR1 hFM hBM hIM' hFT hBT hIT'
          (by rw [hCM, hCT]; exact hPR.2)
      · exact (InstructionStepChoice.end_not_exhausting hIT).elim
    · exact (InstructionStepChoice.end_not_exhausting hIM).elim

end Concrete.Memory.SSARenamingSpike
