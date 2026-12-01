import Concrete.Memory.SSARenamingChoiceSim
import Concrete.Memory.SSARenamingEdgeSpike

/-!
# Materialized `.bind`/`.assign`, forward and backward (IR1 spike, unsealed; rd22 task 2)

`InstRenames.bindMaterialized` and `.assignMaterialized` lower a `.bind` or `.assign` into a
materialized place `p` to the read's synthetic load prefix followed by
`.located orig (.assign p sSrc)`, which the register view decodes to
`.assign ⟨p, .materialized⟩ (BIR.registerRead base sSrc)`. A source `.bind` becomes a target
`.assign`: the register view runs located instructions with `startDefinitions`, and an `.assign`
ignores that flag, so the target's write is the plain `Writes` that the source's `.bind` performs
outside a definition (`DestOutcomeWith` with the flag off is `Writes` at no placement).

Both sides choose nothing (`⟨[], none⟩`). The proof composes the shared pieces:
- the load prefix, `synthetic_loads_prefix_simulates`;
- the renamed read, `readArgs_head_simulates` (target read gives the source read) and
  `readArgs_head_progress` (source read gives the target read);
- the materialized write, `writes_mat_simulates` / `writes_mat_progress`.

Theorems:
- `bindAssign_mat_simulates_at` (backward core): a target `.assign` step after the loads gives the
  source step at the same choice, related by `R`;
- `bindAssign_mat_progress_after_loads_at` (forward): a source step gives the target's `.assign`
  step after the loads, related by `R`;
- `bindAssign_mat_target_step_safe`: the backward step with the read's readiness taken from
  source safety (`OperandReady.of_readValue`).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- The source's materialized `.bind`/`.assign` step, outside a definition: it chooses nothing,
reads the source and writes the place. -/
theorem bindAssign_mat_step_iff {mem : Memory lang profile} {c : StepChoice language}
    {q n : MemoryRegisters language profile} {ty : language.operands.Ty}
    {p : Place language.operands.Ty ty} {src : MemoryRead language.operands.Ty lang.literal ty}
    {inst : MemoryInst lang}
    (hInst : inst = .bind ⟨p, .materialized⟩ src ∨ inst = .assign ⟨p, .materialized⟩ src)
    {ex : Bool} :
    mem.InstructionStepChoice c q n false false inst ex ↔
      ex = false ∧ c.placements = [] ∧ c.answer = none ∧
      ∃ value afterRead stored, mem.readValue q src = some (value, afterRead) ∧
        mem.Writes afterRead ⟨p, .materialized⟩ value stored ∧ n = stored.advance := by
  rcases hInst with rfl | rfl
  · cases ex
    · constructor
      · rintro ⟨hA, v, a, s, hr, ⟨hP, hw⟩, rfl⟩
        exact ⟨rfl, hP, hA, v, a, s, hr, hw, rfl⟩
      · rintro ⟨-, hP, hA, v, a, s, hr, hw, rfl⟩
        exact ⟨hA, v, a, s, hr, ⟨hP, hw⟩, rfl⟩
    · constructor
      · rintro ⟨-, v, a, s, -, hd, -⟩
        exact hd.elim
      · rintro ⟨h, -⟩
        cases h
  · cases ex
    · constructor
      · rintro ⟨hP, hA, v, a, s, hr, hw, rfl⟩
        exact ⟨rfl, hP, hA, v, a, s, hr, hw, rfl⟩
      · rintro ⟨-, hP, hA, v, a, s, hr, hw, rfl⟩
        exact ⟨hP, hA, v, a, s, hr, hw, rfl⟩
    · constructor
      · intro h; exact h.elim
      · rintro ⟨h, -⟩
        cases h

/-- **A materialized `.bind`/`.assign` step keeps the exhaustion flag**: the read and the
in-place write keep it. -/
theorem bindAssign_mat_flag {mem : Memory lang profile} {c : StepChoice language}
    {q n : MemoryRegisters language profile} {ty : language.operands.Ty}
    {p : Place language.operands.Ty ty} {src : MemoryRead language.operands.Ty lang.literal ty}
    {inst : MemoryInst lang}
    (hInst : inst = .bind ⟨p, .materialized⟩ src ∨ inst = .assign ⟨p, .materialized⟩ src) {ex : Bool}
    (h : mem.InstructionStepChoice c q n false false inst ex) :
    n.resourceExhausted = q.resourceExhausted := by
  obtain ⟨-, -, -, val, afterRead, stored, hRead, hWrites, rfl⟩ := (bindAssign_mat_step_iff hInst).mp h
  change stored.resourceExhausted = _
  rw [Memory.Writes.flag hWrites, (Memory.readValue_frame hRead).resourceExhausted]

/-- **A materialized `.bind`/`.assign`, backward core.** After the register view runs the read's
synthetic load prefix, its `.assign ⟨p, .materialized⟩ (registerRead sSrc)` at a choice `c` is
matched by the source's `.bind`/`.assign` at `c`: the renamed read gives the source read
(`readArgs_head_simulates`, which drains the prefix), and the register view's materialized write
gives the source's (`writes_mat_simulates`). The results are related by `R` at the next
checkpoint under `rho1`. -/
theorem bindAssign_mat_simulates_at {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded q'' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {ty : language.operands.Ty} {p : Place language.operands.Ty ty}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty} {inst : MemoryInst lang}
    (hInst : inst = .bind ⟨p, .materialized⟩ mSrc ∨ inst = .assign ⟨p, .materialized⟩ mSrc)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hReadRen : ReadRenames (.instOperand fn blk instIdx 0) rho0 mSrc loads sSrc rho1)
    (hReady : OperandReady mem q mSrc)
    (hPMat : mem.classAt q.frame p.root = some .materialized)
    (hLoadsExec : ExecSyntheticLoads ssa.regView base loads q' q'_loaded)
    (c : StepChoice language)
    (hStep : ssa.regView.metaView.InstructionStepChoice c q'_loaded q'' false true
      (.assign ⟨p, .materialized⟩ (BIR.registerRead base sSrc)) false) :
    ∃ q₁, mem.InstructionStepChoice c q q₁ false false inst false ∧
      R mem ssa.regView base rho1 [] [] q₁ q'' ∧ q₁.effects = q''.effects := by
  obtain ⟨hPl, hAns, val, afterRead', stored', hRead', hW', rfl⟩ := hStep
  obtain ⟨pendNew, hRLoaded, hPM, -, -⟩ :=
    synthetic_loads_prefix_simulates hForm (preOps := []) (pending := []) hCompat (fun _ h => nomatch h) hR0 hWF hWF'
      hLoadsWF hLoadsExec
  simp only [List.nil_append] at hRLoaded
  have hWFL' := hLoadsExec.stateWF hWF'
  obtain ⟨q1, hRead, hR1, hF1, -, -⟩ :=
    readArgs_head_simulates hForm (lTail := []) (pTail := []) hCompat hWF hWFL'
      (by simpa [extractLoadPreOps] using loadsWellFormed_isMatRead hLoadsWF)
      (by simpa [extractLoadPreOps] using hRLoaded) hPM hReadRen hReady hRead'
  have hRel1 := R.to_checkpoint (by simpa [extractLoadPreOps] using hR1)
  obtain ⟨n, hW, hRelN, -⟩ :=
    writes_mat_simulates hForm hHdr (hF1 ▸ hCompat) hRel1 p (hF1 ▸ hPMat) hW'
  exact ⟨n.advance, (bindAssign_mat_step_iff hInst).mpr ⟨rfl, hPl, hAns, val, q1, n, hRead, hW, rfl⟩,
    R.of_checkpoint hRelN.advance_both, hRelN.effectsEq.symm⟩

/-- **A materialized `.bind`/`.assign`, forward.** A source step at a choice `c` (which chooses
nothing) is matched, after the register view runs the read's synthetic load prefix, by the
register view's `.assign ⟨p, .materialized⟩ (registerRead sSrc)` at `c`: the source read gives the
renamed read (`readArgs_head_progress`), the source's materialized write gives the register view's
(`writes_mat_progress`), and `bindAssign_mat_simulates_at` relates the results. -/
theorem bindAssign_mat_progress_after_loads_at {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded q₁ : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {ty : language.operands.Ty} {p : Place language.operands.Ty ty}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty} {inst : MemoryInst lang}
    (hInst : inst = .bind ⟨p, .materialized⟩ mSrc ∨ inst = .assign ⟨p, .materialized⟩ mSrc)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hReadRen : ReadRenames (.instOperand fn blk instIdx 0) rho0 mSrc loads sSrc rho1)
    (hPMat : mem.classAt q.frame p.root = some .materialized)
    (hLoadsExec : ExecSyntheticLoads ssa.regView base loads q' q'_loaded)
    (c : StepChoice language)
    (hMemStep : mem.InstructionStepChoice c q q₁ false false inst false) :
    ∃ q'', ssa.regView.metaView.InstructionStepChoice c q'_loaded q'' false true
        (.assign ⟨p, .materialized⟩ (BIR.registerRead base sSrc)) false ∧
      R mem ssa.regView base rho1 [] [] q₁ q'' ∧ q₁.effects = q''.effects := by
  obtain ⟨-, hPl, hAns, val, afterRead, stored, hRead, hW, rfl⟩ :=
    (bindAssign_mat_step_iff hInst).mp hMemStep
  have hReady := OperandReady.of_readValue hReadRen.whole hRead
  obtain ⟨pendNew, hRLoaded, hPM, -, -⟩ :=
    synthetic_loads_prefix_simulates hForm (preOps := []) (pending := []) hCompat (fun _ h => nomatch h) hR0 hWF hWF'
      hLoadsWF hLoadsExec
  simp only [List.nil_append] at hRLoaded
  have hWFL' := hLoadsExec.stateWF hWF'
  have hMatLoads : ∀ op ∈ extractLoadPreOps loads ++ extractLoadPreOps [],
      IsMatRead mem q.frame op := by
    simpa [extractLoadPreOps] using loadsWellFormed_isMatRead hLoadsWF
  have hRL : R mem ssa.regView base rho0 (extractLoadPreOps loads ++ extractLoadPreOps []) (pendNew ++ [])
      q q'_loaded := by simpa [extractLoadPreOps] using hRLoaded
  obtain ⟨s1', hRead'⟩ :=
    readArgs_head_progress hForm (lTail := []) (pTail := []) hCompat hWF hWFL' hMatLoads hRL hPM
      hReadRen hReady hRead
  obtain ⟨q1, hRead1, hR1, hF1, -, -⟩ :=
    readArgs_head_simulates hForm (lTail := []) (pTail := []) hCompat hWF hWFL' hMatLoads hRL hPM
      hReadRen hReady hRead'
  rw [hRead] at hRead1
  obtain ⟨-, rfl⟩ := Prod.mk.inj (Option.some.inj hRead1)
  have hRel1 := R.to_checkpoint (by simpa [extractLoadPreOps] using hR1)
  obtain ⟨n', hW', hRelN, -⟩ := writes_mat_progress hForm hHdr (hF1 ▸ hCompat) hRel1 p (hF1 ▸ hPMat) hW
  exact ⟨n'.advance, ⟨hPl, hAns, val, s1', n', hRead', hW', rfl⟩,
    R.of_checkpoint hRelN.advance_both, hRelN.effectsEq.symm⟩

/-- **A materialized `.bind`/`.assign` from source safety.** At a checkpoint before a `.bind` or
`.assign` into a materialized place, after the register view runs the read's synthetic load
prefix, its `.assign` at a choice `c` is matched by the source's step at `c`, related by `R` at
the next checkpoint. Source safety gives some source step, whose read makes the operand ready
(`OperandReady.of_readValue`); `bindAssign_mat_simulates_at` does the rest. The target's step is any
register-view step at `c` from the loaded state: it is the lowered `.assign` (`located_inv`), which
never exhausts. -/
theorem bindAssign_mat_target_step_safe {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded qT : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {ty : language.operands.Ty} {p : Place language.operands.Ty ty}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .bind ⟨p, .materialized⟩ mSrc ∨
      o.instruction = .assign ⟨p, .materialized⟩ mSrc)
    (hPP : mem.PromotionPlacesWF language) {orig : Origin}
    (hLow : InstLoweredAt ssa q.frame rho0 (loads ++ [.located orig (.assign p sSrc)]))
    (hReadRen : ReadRenames (.instOperand fn blk instIdx 0) rho0 mSrc loads sSrc rho1)
    (hSafe : ∃ n₀, mem.Step q n₀)
    (hLoadsExec : ExecSyntheticLoads ssa.regView base loads q' q'_loaded)
    {body : List (MemoryViewOp lang)}
    (hBodyL : ssa.regView.bodyAt q'_loaded.frame q'_loaded.block = some body)
    (hOpL : body[q'_loaded.instruction]? = some (decodeRegOp base (.located orig (.assign p sSrc))))
    (c : StepChoice language) (hStepT : ssa.regView.StepWith c q'_loaded qT) :
    ∃ q₁, mem.StepWith c q q₁ ∧ R mem ssa.regView base rho1 [] [] q₁ qT ∧ q₁.effects = qT.effects := by
  obtain ⟨hQX, ⟨c₀, p₀, ex₀, hI⟩, hCls, hLoadsWF⟩ :=
    inst_target_step_open hForm hCompat hBlk hAt hPP hLow (hReadRen.matLoads_bindAssign hInst) hSafe
  obtain ⟨-, -, -, v₀, a₀, s₀, hRead₀, -, -⟩ := (bindAssign_mat_step_iff hInst).mp hI
  have hPMat : mem.classAt q.frame p.root = some .materialized := by
    rcases hInst with h | h <;> rw [h] at hCls <;> exact hCls _ List.mem_cons_self
  -- the target's `.assign` at `c` is normal: an `.assign` never exhausts
  obtain ⟨-, hCase⟩ := SpikeRegView.StepWith.located_inv (orig := orig)
    (inst := decodeInst base (.assign p sSrc)) hBodyL hOpL hStepT
  have hStep : ssa.regView.metaView.InstructionStepChoice c q'_loaded qT false true
      (decodeInst base (.assign p sSrc)) false := by
    rcases hCase with ⟨-, h⟩ | ⟨-, p, h⟩
    · exact h
    · simp [decodeInst, Memory.InstructionStepChoice] at h
  obtain ⟨q₁, hM, hRel, hEff⟩ := bindAssign_mat_simulates_at hForm hHdr hInst hCompat hR0 hWF hWF'
    hLoadsWF hReadRen (OperandReady.of_readValue hReadRen.whole hRead₀) hPMat hLoadsExec c hStep
  exact ⟨q₁, Memory.StepWith.of_normal hQX ((bindAssign_mat_flag hInst hM).trans hQX)
    ⟨srcM, hBlk, by rw [hAt]; exact hM⟩, hRel, hEff⟩

/-- **Forward progress at a materialized `.bind`/`.assign` from source safety** (rd45 progress
ruling): the register view steps from the state after the read's loads. Source safety gives a
normal source step at some choice (`bindAssign_mat_step_iff`), and the lowered `.assign` steps at
the same choice (`bindAssign_mat_progress_after_loads_at`), as normal as the source's. -/
theorem bindAssign_mat_target_progress_safe {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {ty : language.operands.Ty} {p : Place language.operands.Ty ty}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .bind ⟨p, .materialized⟩ mSrc ∨
      o.instruction = .assign ⟨p, .materialized⟩ mSrc)
    (hPP : mem.PromotionPlacesWF language) {orig : Origin}
    (hLow : InstLoweredAt ssa q.frame rho0 (loads ++ [.located orig (.assign p sSrc)]))
    (hReadRen : ReadRenames (.instOperand fn blk instIdx 0) rho0 mSrc loads sSrc rho1)
    (hSafe : ∃ n₀, mem.Step q n₀)
    (hLoadsExec : ExecSyntheticLoads ssa.regView base loads q' q'_loaded)
    {body : List (MemoryViewOp lang)}
    (hBodyL : ssa.regView.bodyAt q'_loaded.frame q'_loaded.block = some body)
    (hOpL : body[q'_loaded.instruction]? = some (decodeRegOp base (.located orig (.assign p sSrc))))
    :
    ∃ qT, ssa.regView.Step q'_loaded qT := by
  obtain ⟨hQX, ⟨c₀, p₀, ex₀, hI⟩, hCls, hLoadsWF⟩ :=
    inst_target_step_open hForm hCompat hBlk hAt hPP hLow (hReadRen.matLoads_bindAssign hInst) hSafe
  have hPMat : mem.classAt q.frame p.root = some .materialized := by
    rcases hInst with h | h <;> rw [h] at hCls <;> exact hCls _ List.mem_cons_self
  have hI' : mem.InstructionStepChoice c₀ q p₀ false false o.instruction false := by
    obtain ⟨rfl, -⟩ := (bindAssign_mat_step_iff hInst).mp hI; exact hI
  obtain ⟨q'', hOp, hR, -⟩ := bindAssign_mat_progress_after_loads_at hForm hHdr hInst hCompat hR0 hWF hWF'
    hLoadsWF hReadRen hPMat hLoadsExec c₀ hI'
  have hLX : q'_loaded.resourceExhausted = false :=
    hLoadsExec.exhausted.trans ((R.to_checkpoint hR0).exhaustedEq.trans hQX)
  obtain ⟨n, hW⟩ := SpikeSSA.stepWith_located hBodyL hOpL hLX hOp fun _ =>
    (R.to_checkpoint hR).exhaustedEq.trans ((bindAssign_mat_flag hInst hI').trans hQX)
  exact ⟨n, SpikeRegView.step_iff_stepWith.mpr ⟨c₀, hW⟩⟩

end Concrete.Memory.SSARenamingSpike
