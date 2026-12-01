import Concrete.Memory.SSARenamingInstCtx
import Concrete.Memory.SSARenamingAssignMat

/-!
# The `.bind`/`.assign` backward steps at the program relation (IR1 spike, unsealed; C1)

The `.bind`/`.assign` backward steps lifted from `R` to `ProgRel`, on the `op_prog_target_step_safe`
template: every lowering fact comes from the point relation (`ProgRel.inst_lowered`), the loads'
well-formedness from formation, and the run of the read's synthetic loads is the target's own
forced run.

`bindAssign_prog_target_step_safe` is the one lift (a `LiftStep`), its class from the
destination's storage:
- into a virtual root the lowering emits only the read's loads (`InstRenames.bindVirtual`/
  `assignVirtual`), so after the target's forced run the source takes the instruction as a stutter
  (one step at `⟨[], none⟩`) and the target stays;
- into a materialized place the lowered `.assign` follows the loads, and every target step from
  there is matched by one source step at the same choice.

Both land in `ProgRel` at the next instruction (`ProgRel.of_next_inst`); the saved frames stay
related because neither side touches them (`InstructionStepChoice.bind_ctx`/`assign_ctx`,
`SSARenamingInstCtx`).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## Inverting the `.bind`/`.assign` clauses -/

/-- **A virtual `.bind`/`.assign` renames** by `bindVirtual`/`assignVirtual`: only the read's loads,
and `rho` maps the root to the renamed read. -/
theorem InstRenames.bindAssign_virtual_inv {mem : Memory lang profile} {fn : FnId} {blk : BlockId} {idx : Nat}
    {rho0 rho' : Rho language.operands.Ty lang.literal} {orig : Origin} {ty : language.operands.Ty}
    {x : PlaceId} {mSrc : MemoryRead language.operands.Ty lang.literal ty} {inst : MemoryInst lang}
    (hInst : inst = .bind ⟨⟨x, []⟩, .virtual⟩ mSrc ∨ inst = .assign ⟨⟨x, []⟩, .virtual⟩ mSrc)
    {ops : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {b : List Origin}
    (h : InstRenames mem fn blk idx rho0 ⟨orig, inst⟩ ops b rho') :
    ∃ (rho1 : Rho language.operands.Ty lang.literal) (sSrc : SSARead language.operands.Ty lang.literal ty),
      ReadRenames (.instOperand fn blk idx 0) rho0 mSrc ops sSrc rho1 ∧
      rho' = updateRho rho1 x (some ⟨ty, sSrc⟩) := by
  rcases hInst with rfl | rfl
  · cases h with
    | bindVirtual hR => exact ⟨_, _, hR, rfl⟩
  · cases h with
    | assignVirtual hR => exact ⟨_, _, hR, rfl⟩

/-- **A materialized `.bind`/`.assign` renames** by `bindMaterialized`/`assignMaterialized`: the
read's loads, then a located `.assign` of the renamed read. -/
theorem InstRenames.bindAssign_mat_inv {mem : Memory lang profile} {fn : FnId} {blk : BlockId} {idx : Nat}
    {rho0 rho' : Rho language.operands.Ty lang.literal} {orig : Origin} {ty : language.operands.Ty}
    {p : Place language.operands.Ty ty} {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {inst : MemoryInst lang}
    (hInst : inst = .bind ⟨p, .materialized⟩ mSrc ∨ inst = .assign ⟨p, .materialized⟩ mSrc)
    {ops : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {b : List Origin}
    (h : InstRenames mem fn blk idx rho0 ⟨orig, inst⟩ ops b rho') :
    ∃ (loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)))
      (sSrc : SSARead language.operands.Ty lang.literal ty),
      ReadRenames (.instOperand fn blk idx 0) rho0 mSrc loads sSrc rho' ∧
      ops = loads ++ [.located orig (.assign p sSrc)] := by
  rcases hInst with rfl | rfl
  · cases h with
    | bindMaterialized hR => exact ⟨_, _, hR, rfl⟩
  · cases h with
    | assignMaterialized hR => exact ⟨_, _, hR, rfl⟩

/-! ## The lifts -/

/-- **A virtual `.bind`/`.assign` backward step at `ProgRel` (C1).** At a `.bind`/`.assign` into a
virtual root related by `ProgRel` at a checkpoint of a safe source, the register view's run from
`q'` over the read's synthetic loads is forced (in `q'`'s frame and block), and from its end `q'L`
the source takes the instruction as a stutter: one step at `⟨[], none⟩` that decreases
`remainingInstructions`, landing in `ProgRel` with the target at `q'L`. No lowering fact is a
premise. -/
private theorem bindAssign_virtual_lift {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed)
    {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {ty : language.operands.Ty}
    {x : PlaceId} {mSrc : MemoryRead language.operands.Ty lang.literal ty} {inst : MemoryInst lang}
    (hInst : inst = .bind ⟨⟨x, []⟩, .virtual⟩ mSrc ∨ inst = .assign ⟨⟨x, []⟩, .virtual⟩ mSrc)
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, inst⟩)
    (hPP : mem.PromotionPlacesWF language)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (wf : mem.LayoutsWF) (rh' : ResidentHandles ssa.regView.metaView q')
    (hSafe : ∃ n₀, mem.Step q n₀) :
    LiftStep P stk q q' ⟨.stutter, mSrc.matCount, 0⟩ := by
  have wf' := ssa.regView_layoutsWF P.header.layoutsEq wf
  obtain ⟨hBlkAt, hCompat, ops1, b1, rho2, body, hIR, hLow, hBody, ⟨rest, hDrop⟩, hNext⟩ :=
    hPR.inst_lowered P hBlk hOp
  obtain ⟨rho1, sSrc, hReadRen, rfl⟩ := InstRenames.bindAssign_virtual_inv hInst hIR
  have hLow' : InstLoweredAt ssa q.frame rho (ops1 ++ []) := by rw [List.append_nil]; exact hLow
  have hLWF : LoadsWellFormed mem ssa.regView q.frame (ssa.baseOf q.frame) rho ops1 [] :=
    hLow'.loadsWellFormed hForm hPP hBlk (List.mem_of_getElem? hOp) (hReadRen.matLoads_bindAssign hInst)
  have hXCls : mem.classAt q.frame x = some .virtual := by
    have hCls := promotionPlaces_classAt hPP hBlk (List.mem_of_getElem? hOp)
    rcases hInst with rfl | rfl <;> exact hCls _ List.mem_cons_self
  -- the source reads (safety), so the target's loads run
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  obtain ⟨hQX, hI₀⟩ := Memory.StepWith.inst hBlkAt hOp hW₀
  obtain ⟨p₀, hI⟩ : ∃ p₀, mem.InstructionStepChoice c₀ q p₀ false false inst false := by
    rcases hI₀ with ⟨-, h⟩ | ⟨-, p, h⟩
    · exact ⟨_, h⟩
    · exact absurd (bindAssign_source_ready hInst hWF hReadRen.whole hXCls h).1 (by decide)
  obtain ⟨v₀, a₀, hRead₀⟩ : ∃ v a, mem.readValue q mSrc = some (v, a) := by
    rcases hInst with rfl | rfl
    · obtain ⟨-, v, a, -, h, -⟩ := hI; exact ⟨v, a, h⟩
    · obtain ⟨-, -, v, a, -, h, -⟩ := hI; exact ⟨v, a, h⟩
  have hDropL : body.drop q'.instruction =
      ops1.map (decodeRegOp (ssa.baseOf q.frame)) ++ body.drop (q'.instruction + ops1.length) := by
    rw [hDrop, ← List.drop_drop, hDrop, List.drop_left' (by simp)]
  obtain ⟨vsL, qL, hL⟩ := hReadRen.loads_readable hRead₀
  obtain ⟨q'L, hExec, hRun, -, hFL, hBL, hIL, hCL⟩ :=
    hPR.loads_forced hForm hCompat hWF hWF' wf' rh' hQX hBody hDropL hLWF hL
  rw [hReadRen.loadCount] at hRun
  -- the source's stutter
  obtain ⟨q₁, hM, hR1, -⟩ := bindAssign_target_step_safe hForm hCompat hPR.1.1 hWF hWF' hBlkAt hOp hInst hPP
    hLow' hReadRen ⟨n₀, hS₀⟩ hExec
  obtain ⟨-, hIM⟩ := Memory.StepWith.inst hBlkAt hOp hM
  obtain hIM : mem.InstructionStepChoice ⟨[], none⟩ q q₁ false false inst false := by
    rcases hIM with ⟨-, h⟩ | ⟨-, p, h⟩
    · exact h
    · exact absurd (bindAssign_source_ready hInst hWF hReadRen.whole hXCls h).1 (by decide)
  obtain ⟨hFM, hBM, hIM', hCM⟩ := InstructionStepChoice.bindAssign_ctx hInst hIM
  exact .stutter hRun hM (remainingInstructions_lt_of_next hBlkAt hOp hFM hBM hIM')
    (ProgRel.of_next_inst hNext hR1 hFM hBM hIM' hFL hBL hIL (by rw [hCM, hCL]; exact hPR.2))

/-- **A materialized `.bind`/`.assign` backward step at `ProgRel` (C1).** At a `.bind`/`.assign`
into a materialized place related by `ProgRel` at a checkpoint of a safe source, the register
view's run from `q'` over the read's synthetic loads is forced, and every target step from its end
at a choice `ch` (the lowered `.assign`) is matched by one source step at `ch`, landing in `ProgRel`
at the next instruction. No lowering fact is a premise. -/
private theorem bindAssign_mat_lift {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed)
    {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {ty : language.operands.Ty}
    {p : Place language.operands.Ty ty} {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {inst : MemoryInst lang}
    (hInst : inst = .bind ⟨p, .materialized⟩ mSrc ∨ inst = .assign ⟨p, .materialized⟩ mSrc)
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, inst⟩)
    (hPP : mem.PromotionPlacesWF language)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (wf : mem.LayoutsWF) (rh' : ResidentHandles ssa.regView.metaView q')
    (hSafe : ∃ n₀, mem.Step q n₀) :
    LiftStep P stk q q' ⟨.matched, mSrc.matCount, 0⟩ := by
  have wf' := ssa.regView_layoutsWF P.header.layoutsEq wf
  obtain ⟨hBlkAt, hCompat, ops1, b1, rho1, body, hIR, hLow, hBody, ⟨rest, hDrop⟩, hNext⟩ :=
    hPR.inst_lowered P hBlk hOp
  obtain ⟨loads, sSrc, hReadRen, rfl⟩ := InstRenames.bindAssign_mat_inv hInst hIR
  have hLWF : LoadsWellFormed mem ssa.regView q.frame (ssa.baseOf q.frame) rho loads [] :=
    hLow.loadsWellFormed hForm hPP hBlk (List.mem_of_getElem? hOp) (hReadRen.matLoads_bindAssign hInst)
  -- the source reads (safety), so the target's loads run
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  obtain ⟨hQX, hI₀⟩ := Memory.StepWith.inst hBlkAt hOp hW₀
  obtain ⟨v₀, a₀, hRead₀⟩ : ∃ v a, mem.readValue q mSrc = some (v, a) := by
    rcases hI₀ with ⟨-, h⟩ | ⟨-, _, h⟩
    · obtain ⟨-, -, -, v, a, -, hr, -⟩ := (bindAssign_mat_step_iff hInst).mp h; exact ⟨v, a, hr⟩
    · obtain ⟨-, -, -, v, a, -, hr, -⟩ := (bindAssign_mat_step_iff hInst).mp h; exact ⟨v, a, hr⟩
  have hDropL : body.drop q'.instruction =
      loads.map (decodeRegOp (ssa.baseOf q.frame)) ++ body.drop (q'.instruction + loads.length) := by
    rw [hDrop, ← List.drop_drop, hDrop, List.map_append, List.append_assoc, List.drop_left' (by simp)]
  obtain ⟨vsL, qL, hL⟩ := hReadRen.loads_readable hRead₀
  obtain ⟨q'L, hExec, hRun, hBodyL, hFL, hBL, hIL, hCL⟩ :=
    hPR.loads_forced hForm hCompat hWF hWF' wf' rh' hQX hBody hDropL hLWF hL
  rw [hReadRen.loadCount] at hRun
  have hOpL : body[q'L.instruction]? =
      some (decodeRegOp (ssa.baseOf q.frame) (.located orig (.assign p sSrc))) := by
    rw [hIL, ← List.getElem?_drop, hDrop]; simp
  have hRes : ssa.regView.hostedResult q'L = memHostedResult mem q := by
    obtain ⟨blkL, hBlkL⟩ := ssa.regView_blockAt_of_bodyAt hBodyL
    exact hostedResult_quiet_agree hS₀
      (hExec.exhausted.trans ((R.to_checkpoint hPR.1.1).exhaustedEq.trans hQX)) hBodyL hBlkL hOpL fun _ => rfl
  refine .matched hRun hRes (prog := fun _ _ => bindAssign_mat_target_progress_safe hForm P.header hCompat
    hPR.1.1 hWF hWF' hBlkAt hOp hInst hPP hLow hReadRen ⟨n₀, hS₀⟩ hExec hBodyL hOpL) fun ch qT hT => ?_
  obtain ⟨q₁, hM, hR1, -⟩ := bindAssign_mat_target_step_safe hForm P.header hCompat hPR.1.1 hWF hWF'
    hBlkAt hOp hInst hPP hLow hReadRen ⟨n₀, hS₀⟩ hExec hBodyL hOpL ch hT
  -- both steps are normal, in the frame and block, one instruction on
  obtain ⟨-, hIM⟩ := Memory.StepWith.inst hBlkAt hOp hM
  obtain ⟨hN1, hIM⟩ : q₁.resourceExhausted = false ∧ mem.InstructionStepChoice ch q q₁ false false inst false := by
    rcases hIM with h | ⟨-, _, h⟩
    · exact h
    · exact absurd ((bindAssign_mat_step_iff hInst).mp h).1 (by decide)
  obtain ⟨-, hCase⟩ := SpikeRegView.StepWith.located_inv (orig := orig)
    (inst := decodeInst (ssa.baseOf q.frame) (.assign p sSrc)) hBodyL hOpL hT
  obtain hIT : ssa.regView.metaView.InstructionStepChoice ch q'L qT false true
      (.assign ⟨p, .materialized⟩ (BIR.registerRead (ssa.baseOf q.frame) sSrc)) false := by
    rcases hCase with ⟨-, h⟩ | ⟨-, _, h⟩
    · exact h
    · simp [decodeInst, Memory.InstructionStepChoice] at h
  obtain ⟨hFM, hBM, hIM', hCM⟩ := InstructionStepChoice.bindAssign_ctx hInst hIM
  obtain ⟨hFT, hBT, hIT', hCT⟩ := InstructionStepChoice.assign_ctx hIT
  have hNT : qT.resourceExhausted = false := by
    have e := (R.to_checkpoint hR1).exhaustedEq
    first | exact e.trans hN1 | exact e.symm.trans hN1
  exact ⟨q₁, hM, .rel hNT (.refl _) (ProgRel.of_next_inst hNext hR1 hFM hBM hIM' (hFT.trans hFL) (hBT.trans hBL)
    (by rw [hIT', hIL, List.length_append, List.length_singleton, Nat.add_assoc])
    (by rw [hCM, hCT, hCL]; exact hPR.2))⟩

/-- **A `.bind`/`.assign` with a virtual tag renames a whole root** (`bindVirtual`/`assignVirtual`
are the only clauses for a virtual destination). -/
theorem InstRenames.bindAssign_virtual_whole {mem : Memory lang profile} {fn : FnId} {blk : BlockId} {idx : Nat}
    {rho0 rho' : Rho language.operands.Ty lang.literal} {orig : Origin} {ty : language.operands.Ty}
    {p : Place language.operands.Ty ty} {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {inst : MemoryInst lang}
    (hInst : inst = .bind ⟨p, .virtual⟩ mSrc ∨ inst = .assign ⟨p, .virtual⟩ mSrc)
    {ops : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {b : List Origin}
    (h : InstRenames mem fn blk idx rho0 ⟨orig, inst⟩ ops b rho') :
    ∃ x, p = ⟨x, []⟩ := by
  rcases hInst with rfl | rfl
  · cases h with
    | bindVirtual _ => exact ⟨_, rfl⟩
  · cases h with
    | assignVirtual _ => exact ⟨_, rfl⟩

/-- **The `.bind`/`.assign` backward step at `ProgRel`, as a `LiftStep` (C1).** The plan's class is
the destination's storage: into a virtual root the lowering emits only the read's loads, so after
the target's forced run of `pre` loads the source stutters (one step at `⟨[], none⟩` that decreases
`remainingInstructions`, `ProgRel` against the end of the run); into a materialized place the
lowered `.assign` follows the loads, and every target step from there is matched by one source step
at the same choice, landing in `ProgRel` at the next instruction. No lowering fact is a premise. -/
theorem bindAssign_prog_target_step_safe {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed)
    {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {inst : MemoryInst lang} (hInst : inst = .bind dst mSrc ∨ inst = .assign dst mSrc)
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, inst⟩)
    (hPP : mem.PromotionPlacesWF language)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (wf : mem.LayoutsWF) (rh' : ResidentHandles ssa.regView.metaView q')
    (hSafe : ∃ n₀, mem.Step q n₀) {plan : LiftPlan} (hPlan : mem.liftPlan q = some plan) :
    LiftStep P stk q q' plan := by
  have hBlkAt : mem.blockAt q = some mBlk := by rw [blockAt_eq_blockOf]; exact hBlk
  rw [Memory.liftPlan_inst hBlkAt hOp] at hPlan
  have hPlanEq : plan = ⟨.ofStorage dst.storage, mSrc.matCount, 0⟩ := by
    rcases hInst with rfl | rfl <;> simpa [Memory.instPlan] using hPlan.symm
  subst hPlanEq
  obtain ⟨p, st⟩ := dst
  cases st with
  | virtual =>
    obtain ⟨-, -, _, _, _, _, hIR, -⟩ := hPR.inst_lowered P hBlk hOp
    obtain ⟨x, rfl⟩ := InstRenames.bindAssign_virtual_whole hInst hIR
    exact bindAssign_virtual_lift P hForm hPR hBlk hInst hOp hPP hWF hWF' wf rh' hSafe
  | materialized => exact bindAssign_mat_lift P hForm hPR hBlk hInst hOp hPP hWF hWF' wf rh' hSafe

end Concrete.Memory.SSARenamingSpike
