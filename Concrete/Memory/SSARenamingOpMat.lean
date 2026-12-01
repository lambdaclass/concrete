import Concrete.Memory.SSARenamingAssignMat

/-!
# `.op` into a materialized place, forward and backward, and the `.op` trap (IR1 spike, unsealed; rd31 task 3)

`InstRenames.op` with `DestRenames.materialized` lowers an `.op` into a materialized place `p` to
the arguments' synthetic load prefix followed by `.located orig (.op (.place p) fop sArgs checks
addrs)`, which the register view decodes to `.op ⟨p, .materialized⟩ ...`. The register view runs
located instructions with `startDefinitions`, so its destination write is a parameter write of `p`;
`Memory` writes `p` outside a definition (`Writes`). The two agree because `p` is live: `Memory`'s
write needs it live (`op_source_dest_ready`), and `StateRel.matLiveAgree` carries that to the
register view, where a parameter write of a live root is a plain write at no placement
(`DestOutcomeWith.start_live`). Neither side allocates, so neither side exhausts.

Everything up to the destination write is shared with the virtual destination
(`op_apply_simulates`, `op_apply_progress`). Theorems:
- `op_mat_step_simulates_at` (backward core) and `op_mat_with_loads_simulates_at`;
- `op_mat_progress_after_loads_at` (forward);
- `op_mat_target_step_safe` (backward, from source safety, over the target's own `StepWith`);
- `op_trap_agree`: after any run of the loads, the register view's trap at the lowered `.op` is
  `Memory`'s at the source `.op`, for every destination.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **A materialized `.op`, backward core.** After the loads, the register view's `.op` into the
live materialized place `p` at a choice `c` is matched by the source's `.op` at `c`: the same reads,
operands and operation (`op_apply_simulates`), and the same write (`writes_mat_simulates`), with no
placement on either side. Related by `R` at the next checkpoint under `rho1` (`p` is not renamed). -/
theorem op_mat_step_simulates_at {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {p : Place language.operands.Ty ty} {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {pending : Pending language.operands.Ty language.operands.Val}
    {checks : List OperationCheck} {addrs : List (Sigma (Place language.operands.Ty))}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hMatLoads : ∀ op ∈ extractLoadPreOps loads, IsMatRead mem q.frame op)
    (hR : R mem ssa.regView base rho0 (extractLoadPreOps loads) pending q q')
    (hPendMatch : PendingMatchesLoads loads pending)
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hPMat : mem.classAt q.frame p.root = some .materialized) (hPLive : p.root ∈ q.live)
    (c : StepChoice language)
    (hStep : ssa.regView.metaView.InstructionStepChoice c q' q'' false true
      (.op ⟨p, .materialized⟩ fop (decodeArgs base sArgs) checks
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) :
    ∃ q₁,
      mem.InstructionStepChoice c q q₁ false false
        (.op ⟨p, .materialized⟩ fop mArgs checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
      R mem ssa.regView base rho1 [] [] q₁ q'' ∧ q₁.effects = q''.effects := by
  obtain ⟨values, afterReads', operands, result, effects, changed, stored', hAns,
    hRead', hNoTrap, hResolve', hOp', hAddrKeys', hDest, rfl⟩ := hStep
  obtain ⟨afterReads, hReadMem, hResolveMem, hOpM, hAddrKeysM, hRelA, hFA, -, hLiveA, -, -, -⟩ :=
    op_apply_simulates hForm hHdr hPresOwn hCompat hWF hWF' hMatLoads hR hPendMatch hArgsRen
      hArgsReady hMatAddrs hRead' hResolve' hOp' hAddrKeys'
  have hMatA : mem.classAt (Memory.applyOperation (Memory.prepareAddresses afterReads
      (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).frame p.root = some .materialized := by
    rw [hFA]; exact hPMat
  have hLiveA' := (hRelA.matLiveAgree _ hMatA).mpr ((hLiveA _).mpr hPLive)
  obtain ⟨hPl, hW'⟩ := (Memory.DestOutcomeWith.start_live hLiveA').mp hDest
  obtain ⟨n, hW, hRelN, -⟩ := writes_mat_simulates hForm hHdr (hFA ▸ hCompat) hRelA p hMatA hW'
  exact ⟨{n.advance with effects := n.effects ++ effects},
    ⟨values, afterReads, operands, result, effects, changed, n, hAns, hReadMem, hNoTrap, hResolveMem, hOpM,
      hAddrKeysM, ⟨hPl, hW⟩, rfl⟩,
    R.of_checkpoint (hRelN.advance_both.append_effects effects), by simp [hRelN.effectsEq]⟩

/-- `op_mat_step_simulates_at` from a checkpoint: the register view first runs the loads
(`synthetic_loads_prefix_simulates`). -/
theorem op_mat_with_loads_simulates_at {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded q'' : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {p : Place language.operands.Ty ty} {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck} {addrs : List (Sigma (Place language.operands.Ty))}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hPMat : mem.classAt q.frame p.root = some .materialized) (hPLive : p.root ∈ q.live)
    (hLoadsExec : ExecSyntheticLoads ssa.regView base loads q' q'_loaded)
    (c : StepChoice language)
    (hStep : ssa.regView.metaView.InstructionStepChoice c q'_loaded q'' false true
      (.op ⟨p, .materialized⟩ fop (decodeArgs base sArgs) checks
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) :
    ∃ q₁,
      mem.InstructionStepChoice c q q₁ false false
        (.op ⟨p, .materialized⟩ fop mArgs checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
      R mem ssa.regView base rho1 [] [] q₁ q'' ∧ q₁.effects = q''.effects := by
  obtain ⟨pendNew, hRLoaded, hPM, -, -⟩ :=
    synthetic_loads_prefix_simulates hForm (preOps := []) (pending := []) hCompat (fun _ h => nomatch h) hR0 hWF hWF'
      hLoadsWF hLoadsExec
  simp only [List.nil_append] at hRLoaded
  exact op_mat_step_simulates_at hForm hHdr hPresOwn hCompat hWF (hLoadsExec.stateWF hWF')
    (loadsWellFormed_isMatRead hLoadsWF) hRLoaded hPM hArgsRen hArgsReady hMatAddrs hPMat hPLive c hStep

/-- **A materialized `.op`, forward.** For EVERY run of the `.op`'s loads, a source `.op` step at
`Memory`'s choice `c` gives the register view's `.op` at `c` from the loaded state: the same reads,
operands and operation (`op_apply_progress`), and the same write of the live place `p`
(`writes_mat_progress`, `DestOutcomeWith.start_live`); the two are related by `R`
(`op_mat_with_loads_simulates_at`). -/
theorem op_mat_progress_after_loads_at {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded q₁ : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {p : Place language.operands.Ty ty} {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck} {addrs : List (Sigma (Place language.operands.Ty))}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hArgsReady : MixedArgsReady mem q mArgs)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hPMat : mem.classAt q.frame p.root = some .materialized)
    (hLoadsExec : ExecSyntheticLoads ssa.regView base loads q' q'_loaded)
    (c : StepChoice language)
    (hMemStep : mem.InstructionStepChoice c q q₁ false false
      (.op ⟨p, .materialized⟩ fop mArgs checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) :
    ∃ q'', ssa.regView.metaView.InstructionStepChoice c q'_loaded q'' false true
        (.op ⟨p, .materialized⟩ fop (decodeArgs base sArgs) checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
      ∃ q₁', mem.InstructionStepChoice c q q₁' false false
          (.op ⟨p, .materialized⟩ fop mArgs checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false ∧
        R mem ssa.regView base rho1 [] [] q₁' q'' ∧ q₁'.effects = q''.effects := by
  have hPLive := (op_source_dest_ready hArgsRen.readsWhole hMemStep).2.1
  obtain ⟨values, afterReads, operands, result, effects, changed, stored, hAns,
    hReadMem, hNoTrap, hResolveMem, hOp, hAddrKeys, hWrites, -⟩ := hMemStep
  obtain ⟨pendNew, hRLoaded, hPM, -, -⟩ :=
    synthetic_loads_prefix_simulates hForm (preOps := []) (pending := []) hCompat (fun _ h => nomatch h) hR0 hWF hWF'
      hLoadsWF hLoadsExec
  simp only [List.nil_append] at hRLoaded
  have hWFL' := hLoadsExec.stateWF hWF'
  have hML := loadsWellFormed_isMatRead hLoadsWF
  obtain ⟨afterReads', hRead', hResolve', hOp', hAddrKeys'⟩ :=
    op_apply_progress hForm hHdr hCompat hWF hWFL' hML hRLoaded hPM hArgsRen hArgsReady hMatAddrs
      hReadMem hResolveMem hOp hAddrKeys
  obtain ⟨afterReads2, hReadMem2, -, -, -, hRelA, hFA, -, hLiveA, -, -, -⟩ :=
    op_apply_simulates hForm hHdr hPresOwn hCompat hWF hWFL' hML hRLoaded hPM hArgsRen hArgsReady
      hMatAddrs hRead' hResolve' hOp' hAddrKeys'
  rw [hReadMem] at hReadMem2
  have hEq := (Prod.mk.inj (Option.some.inj hReadMem2)).2
  subst hEq
  have hMatA : mem.classAt (Memory.applyOperation (Memory.prepareAddresses afterReads (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).frame
      p.root = some .materialized := by
    rw [hFA]; exact hPMat
  obtain ⟨n', hW', -⟩ := writes_mat_progress hForm hHdr (hFA ▸ hCompat) hRelA p hMatA hWrites.2
  have hLiveA' := (hRelA.matLiveAgree _ hMatA).mpr ((hLiveA _).mpr hPLive)
  have hOpStep : ssa.regView.metaView.InstructionStepChoice c q'_loaded {n'.advance with effects := n'.effects ++ effects}
      false true (.op ⟨p, .materialized⟩ fop (decodeArgs base sArgs) checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false :=
    ⟨values, afterReads', operands, result, effects, changed, n', hAns, hRead', hNoTrap, hResolve', hOp',
      hAddrKeys', (Memory.DestOutcomeWith.start_live hLiveA').mpr ⟨hWrites.1, hW'⟩, rfl⟩
  exact ⟨_, hOpStep, op_mat_with_loads_simulates_at hForm hHdr hPresOwn hCompat hR0 hWF hWF' hLoadsWF hArgsRen
    hArgsReady hMatAddrs hPMat hPLive hLoadsExec c hOpStep⟩

/-- **The shared prologue of the materialized `.op` backward steps** (`op_target_open`'s
counterpart for a materialized destination). Source safety gives a source `.op` step at some
choice, normal (`op_source_not_exhausted`); it supplies the classes of the destination and the
address roots, the operands' readiness and the destination's liveness
(`op_source_dest_ready`), and the loads' well-formedness. -/
theorem op_mat_target_open {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {p : Place language.operands.Ty ty} {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck} {addrs : List (Sigma (Place language.operands.Ty))}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .op ⟨p, .materialized⟩ fop mArgs checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩))
    (hPP : mem.PromotionPlacesWF language) {orig : Origin}
    (hLow : InstLoweredAt ssa q.frame rho0 (loads ++ [.located orig (.op (.place p) fop sArgs checks addrs)]))
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hSafe : ∃ n₀, mem.Step q n₀) :
    q.resourceExhausted = false ∧
      (∃ c₀ p₀, mem.InstructionStepChoice c₀ q p₀ false false
        (.op ⟨p, .materialized⟩ fop mArgs checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) ∧
      mem.classAt q.frame p.root = some .materialized ∧
      (∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized) ∧
      MixedArgsReady mem q mArgs ∧ p.root ∈ q.live ∧
      LoadsWellFormed mem ssa.regView q.frame base rho0 loads [] := by
  obtain ⟨hQX, ⟨c₀, p₀, ex₀, hI⟩, hCls, hLoadsWF⟩ :=
    inst_target_step_open hForm hCompat hBlk hAt hPP hLow (hInst ▸ hArgsRen.matLoads_op) hSafe
  rw [hInst] at hCls hI
  have hPMat : mem.classAt q.frame p.root = some .materialized := hCls _ List.mem_cons_self
  have hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized := fun p hp =>
    hCls _ (List.mem_cons_of_mem _ (List.mem_append_right _ (List.mem_map_of_mem hp)))
  obtain ⟨hReady, hPLive, -⟩ := op_source_dest_ready hArgsRen.readsWhole hI
  have hI' : mem.InstructionStepChoice c₀ q p₀ false false
      (.op ⟨p, .materialized⟩ fop mArgs checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false := by
    cases ex₀ with
    | false => exact hI
    | true => exact (op_source_not_exhausted hI).elim
  exact ⟨hQX, ⟨c₀, p₀, hI'⟩, hPMat, hMatAddrs, hReady, hPLive, hLoadsWF⟩

/-- **A materialized `.op` from source safety.** At a checkpoint before an `.op` into a
materialized place `p`, every register-view step at a choice `c` from the state after the `.op`'s
loads (it is the lowered `.op`, `located_inv`) is matched by one source step at `c`, related by
`R`. Source safety gives some source step, which makes the operands ready and `p` live
(`op_source_dest_ready`). The target never exhausts: `p` is live on both sides, so its write
requests no layout. -/
theorem op_mat_target_step_safe {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded qT : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {p : Place language.operands.Ty ty} {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck} {addrs : List (Sigma (Place language.operands.Ty))}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .op ⟨p, .materialized⟩ fop mArgs checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩))
    (hPP : mem.PromotionPlacesWF language) {orig : Origin}
    (hLow : InstLoweredAt ssa q.frame rho0 (loads ++ [.located orig (.op (.place p) fop sArgs checks addrs)]))
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hSafe : ∃ n₀, mem.Step q n₀)
    (hLoadsExec : ExecSyntheticLoads ssa.regView base loads q' q'_loaded)
    {body : List (MemoryViewOp lang)}
    (hBodyL : ssa.regView.bodyAt q'_loaded.frame q'_loaded.block = some body)
    (hOpL : body[q'_loaded.instruction]? =
      some (decodeRegOp base (.located orig (.op (.place p) fop sArgs checks addrs))))
    (c : StepChoice language) (hStep : ssa.regView.StepWith c q'_loaded qT) :
    ∃ q₁, mem.StepWith c q q₁ ∧ q₁.resourceExhausted = false ∧ R mem ssa.regView base rho1 [] [] q₁ qT ∧
      q₁.effects = qT.effects := by
  obtain ⟨hQX, -, hPMat, hMatAddrs, hReady, hPLive, hLoadsWF⟩ :=
    op_mat_target_open hForm hCompat hBlk hAt hInst hPP hLow hArgsRen hSafe
  obtain ⟨-, hCase⟩ := SpikeRegView.StepWith.located_inv (orig := orig)
    (inst := decodeInst base (.op (.place p) fop sArgs checks addrs)) hBodyL hOpL hStep
  rcases hCase with ⟨-, hOpStep⟩ | ⟨-, pX, hX⟩
  rotate_left
  · -- an exhausted target `.op` is impossible: `p` is live after the reads, so nothing is requested
    obtain ⟨values, afterReads', operands, result, effects, changed, stored', -, hRead', -, hResolve', hOp',
      hAddrKeys', hDest, -⟩ := hX
    obtain ⟨pendNew, hRLoaded, hPM, -, -⟩ :=
      synthetic_loads_prefix_simulates hForm (preOps := []) (pending := []) hCompat (fun _ h => nomatch h) hR0 hWF
        hWF' hLoadsWF hLoadsExec
    simp only [List.nil_append] at hRLoaded
    obtain ⟨afterReads, -, -, -, -, hRelA, hFA, -, hLiveA, -, -, -⟩ :=
      op_apply_simulates hForm hHdr hPresOwn hCompat hWF (hLoadsExec.stateWF hWF')
        (loadsWellFormed_isMatRead hLoadsWF) hRLoaded hPM hArgsRen hReady hMatAddrs hRead' hResolve' hOp' hAddrKeys'
    have hMatA : mem.classAt (Memory.applyOperation (Memory.prepareAddresses afterReads (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).frame
        p.root = some .materialized := by
      rw [hFA]; exact hPMat
    have hLiveA' := (hRelA.matLiveAgree _ hMatA).mpr ((hLiveA _).mpr hPLive)
    refine ((Memory.DestOutcomeWith.exhausted_unfit hDest []) ?_).elim
    simp only [Memory.destRequest, Bool.or_true, ↓reduceIte, Memory.writeRequest, Memory.freshLayouts,
      List.map_cons, List.map_nil]
    unfold Memory.freshLayoutsFrom
    simp only [decodeDest, hLiveA', ite_true]
    exact Memory.Request.fits_nil.mpr rfl
  obtain ⟨q₁, hM, hRel, hEff⟩ := op_mat_with_loads_simulates_at hForm hHdr hPresOwn hCompat hR0 hWF hWF'
    hLoadsWF hArgsRen hReady hMatAddrs hPMat hPLive hLoadsExec c hOpStep
  have hN : q₁.resourceExhausted = false := (InstructionStepChoice.op_flag hM).trans hQX
  exact ⟨q₁, Memory.StepWith.of_normal hQX hN ⟨srcM, hBlk, by rw [hAt]; dsimp only; rw [hInst]; exact hM⟩, hN, hRel, hEff⟩


/-- **Forward progress at a materialized `.op` from source safety** (rd45 progress ruling): the
register view steps from the state after the `.op`'s loads. Source safety gives a source `.op`
step at some choice, normal (`op_source_not_exhausted`), which makes the operands ready
(`op_source_dest_ready`); the lowered `.op` steps at the same choice
(`op_mat_progress_after_loads_at`) and keeps the exhaustion flag. -/
theorem op_mat_target_progress_safe {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {p : Place language.operands.Ty ty} {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck} {addrs : List (Sigma (Place language.operands.Ty))}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .op ⟨p, .materialized⟩ fop mArgs checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩))
    (hPP : mem.PromotionPlacesWF language) {orig : Origin}
    (hLow : InstLoweredAt ssa q.frame rho0 (loads ++ [.located orig (.op (.place p) fop sArgs checks addrs)]))
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hSafe : ∃ n₀, mem.Step q n₀)
    (hLoadsExec : ExecSyntheticLoads ssa.regView base loads q' q'_loaded)
    {body : List (MemoryViewOp lang)}
    (hBodyL : ssa.regView.bodyAt q'_loaded.frame q'_loaded.block = some body)
    (hOpL : body[q'_loaded.instruction]? =
      some (decodeRegOp base (.located orig (.op (.place p) fop sArgs checks addrs))))
    :
    ∃ qT, ssa.regView.Step q'_loaded qT := by
  obtain ⟨hQX, ⟨c₀, p₀, hI'⟩, hPMat, hMatAddrs, hReady, -, hLoadsWF⟩ :=
    op_mat_target_open hForm hCompat hBlk hAt hInst hPP hLow hArgsRen hSafe
  obtain ⟨q'', hOp, -⟩ := op_mat_progress_after_loads_at hForm hHdr hPresOwn hCompat hR0 hWF hWF' hLoadsWF
    hArgsRen hReady hMatAddrs hPMat hLoadsExec c₀ hI'
  have hLX : q'_loaded.resourceExhausted = false :=
    hLoadsExec.exhausted.trans ((R.to_checkpoint hR0).exhaustedEq.trans hQX)
  obtain ⟨n, hW⟩ := SpikeSSA.stepWith_located hBodyL hOpL hLX hOp
    (fun _ => (InstructionStepChoice.op_flag hOp).trans hLX)
  exact ⟨n, SpikeRegView.step_iff_stepWith.mpr ⟨c₀, hW⟩⟩

/-- **Trap agreement at an `.op`.** After ANY run of the `.op`'s synthetic loads, the register
view's trap at the lowered `.op` is `Memory`'s at the source `.op`, whatever the destinations,
whenever the source reads its arguments (`hSrcRead`: a source trap reads them first, and a safe
source is never stuck on them). The read makes the arguments ready
(`MixedArgsReady.of_readOperands`), so both sides read the same values
(`readArgs_mixed_progress`), and `firstTrap` depends on the values only.

The destinations `dM`, `dT` and the address lists `addrsM`, `addrsT` are arbitrary because
`instructionTrap` ignores them for `.op`: it reads the arguments and consults the checks only.

`hSrcRead` is the narrowest premise: its only use is to make the source's arguments ready
(`MixedArgsReady.of_readOperands`), which the register view's read needs to agree; it is not
derivable from the relation alone (an unready source place reads to `none`). Both callers have it:
a source trap reads the arguments first (`readArgs_isSome_of_opTrap`), and a safe source steps
through the `.op`, which reads them (`op_source_ready`). -/
theorem op_trap_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'L : MemoryRegisters language profile} {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hSrcRead : (mem.readArgs mArgs q).isSome)
    (hExec : ExecSyntheticLoads ssa.regView base loads q' q'L)
    (dM dT : MemoryPlace language.operands.Ty ty) (fop : lang.operation opcode types ty)
    (checks : List OperationCheck) (addrsM addrsT : List (Sigma (MemoryPlace language.operands.Ty))) :
    ssa.regView.metaView.instructionTrap q'L (.op dT fop (decodeArgs base sArgs) checks addrsT) =
      mem.instructionTrap q (.op dM fop mArgs checks addrsM) := by
  obtain ⟨pendNew, hRL, hPM, -, -⟩ :=
    synthetic_loads_prefix_simulates hForm (preOps := []) (pending := []) hCompat (fun _ h => nomatch h) hR0 hWF hWF'
      hLoadsWF hExec
  simp only [List.nil_append] at hRL
  have hWFL' := hExec.stateWF hWF'
  have hML := loadsWellFormed_isMatRead hLoadsWF
  obtain ⟨⟨values, a⟩, hM⟩ := Option.isSome_iff_exists.mp hSrcRead
  have hArgsReady : MixedArgsReady mem q mArgs :=
    MixedArgsReady.of_readOperands hArgsRen.readsWhole (by rw [← readArgs_eq_readOperands]; exact hM)
  obtain ⟨a', h'⟩ := readArgs_mixed_progress hForm hCompat hWF hWFL' hML hRL hPM hArgsRen hArgsReady hM
  simp only [Memory.instructionTrap, bind, Option.bind, hM, h']

/-- **A source `.op` trap reads the arguments**: `instructionTrap` of an `.op` is `none` unless
`readArgs` succeeds, so a trap discharges `op_trap_agree`'s `hSrcRead`. -/
theorem readArgs_isSome_of_opTrap {mem : Memory lang profile} {q : MemoryRegisters language profile}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {d : MemoryPlace language.operands.Ty ty} {fop : lang.operation opcode types ty}
    {args : Args (MemoryRead language.operands.Ty lang.literal) types} {checks : List OperationCheck}
    {addrs : List (Sigma (MemoryPlace language.operands.Ty))}
    (h : (mem.instructionTrap q (.op d fop args checks addrs)).isSome) : (mem.readArgs args q).isSome := by
  cases hr : mem.readArgs args q with
  | none => simp [Memory.instructionTrap, bind, Option.bind, hr] at h
  | some _ => rfl

end Concrete.Memory.SSARenamingSpike
