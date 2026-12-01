import Concrete.Memory.SSARenamingOpMat
import Concrete.Memory.SSARenamingObservation
import Concrete.Memory.SSARenamingCallForced

/-!
# Shared pieces of the backward instruction steps at the program relation (IR1 spike, unsealed; C1)

- the context of a normal instruction step (`InstructionStepChoice.{op,bind,assign}_ctx`): frame
  and block kept, instruction advanced, saved frames untouched (or changed only through the
  operation store, for `.op`);
- `ProgRel.inst_lowered`: the point relation at one instruction, with the lowering facts;
- `ProgRel.of_next_inst`: `ProgRel` at the next instruction;
- `ProgRel.loads_forced`: the target's run of an instruction's synthetic loads is forced;
- `ReadRenames.loads_readable`: a renamed read's loads are readable wherever the source read is;
- `remainingInstructions_lt_of_next`: a source stutter decreases the instructions left in the block.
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

/-! ## The context of a normal step -/

/-- **The context of a normal `.bind` step** (either semantics): the frame and block stay, the
instruction advances, and the saved frames are untouched. -/
theorem InstructionStepChoice.bind_ctx {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {sd : Bool} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {src : MemoryRead language.operands.Ty lang.literal ty}
    (h : memory.InstructionStepChoice c s n false sd (.bind dst src) false) :
    n.frame = s.frame ∧ n.block = s.block ∧ n.instruction = s.instruction + 1 ∧ n.callers = s.callers := by
  obtain ⟨-, value, afterRead, stored, hRead, hDest, rfl⟩ := h
  have hRF := Memory.readValue_frame hRead
  obtain ⟨hDF, hDB, hDI, hDC⟩ := DestOutcomeWith.ctx hDest
  refine ⟨hDF.trans hRF.frame, hDB.trans hRF.block, ?_, hDC.trans hRF.callers⟩
  show stored.instruction + 1 = s.instruction + 1
  rw [hDI, hRF.instruction]

/-- **The context of a normal `.assign` step** (either semantics). -/
theorem InstructionStepChoice.assign_ctx {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {sd : Bool} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {src : MemoryRead language.operands.Ty lang.literal ty}
    (h : memory.InstructionStepChoice c s n false sd (.assign dst src) false) :
    n.frame = s.frame ∧ n.block = s.block ∧ n.instruction = s.instruction + 1 ∧ n.callers = s.callers := by
  obtain ⟨-, -, value, afterRead, stored, hRead, hW, rfl⟩ := h
  have hRF := Memory.readValue_frame hRead
  obtain ⟨⟨hWF, hWB, hWI, -, -⟩, -⟩ := writeValue_grows hW.2.2.1
  refine ⟨hWF.trans hRF.frame, hWB.trans hRF.block, ?_, (writeValue_callers hW.2.2.1).trans hRF.callers⟩
  show stored.instruction + 1 = s.instruction + 1
  rw [hWI, hRF.instruction]

/-- **The context of a normal `.bind`/`.assign` step**, whichever of the two. -/
theorem InstructionStepChoice.bindAssign_ctx {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {sd : Bool} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {src : MemoryRead language.operands.Ty lang.literal ty}
    {inst : MemoryInst lang} (hInst : inst = .bind dst src ∨ inst = .assign dst src)
    (h : memory.InstructionStepChoice c s n false sd inst false) :
    n.frame = s.frame ∧ n.block = s.block ∧ n.instruction = s.instruction + 1 ∧ n.callers = s.callers := by
  rcases hInst with rfl | rfl
  · exact InstructionStepChoice.bind_ctx h
  · exact InstructionStepChoice.assign_ctx h

/-- **The context of a normal `beginLifetime` step** (either semantics): the frame and block stay,
the instruction advances, and the saved frames are untouched. -/
theorem InstructionStepChoice.begin_ctx {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {sd : Bool} {x : PlaceId}
    (h : memory.InstructionStepChoice c s n false sd (.beginLifetime x) false) :
    n.frame = s.frame ∧ n.block = s.block ∧ n.instruction = s.instruction + 1 ∧ n.callers = s.callers := by
  obtain ⟨-, pl, started, -, hB, rfl⟩ := h
  obtain ⟨⟨hF, hBk, hI, -, -⟩, -⟩ := begins_grows hB.begins
  have hC := Begins.callers hB.begins
  exact ⟨hF, hBk, congrArg (· + 1) hI, hC⟩

/-- **The context of a normal `endLifetime` step** (either semantics). -/
theorem InstructionStepChoice.end_ctx {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {sd : Bool} {x : PlaceId}
    (h : memory.InstructionStepChoice c s n false sd (.endLifetime x) false) :
    n.frame = s.frame ∧ n.block = s.block ∧ n.instruction = s.instruction + 1 ∧ n.callers = s.callers := by
  obtain ⟨-, -, ended, hE, rfl⟩ := h
  obtain ⟨hF, hBk, hI, hC, -⟩ := hE.frame
  exact ⟨hF, hBk, congrArg (· + 1) hI, hC⟩

/-- An `endLifetime` step never exhausts (either semantics). -/
theorem InstructionStepChoice.end_not_exhausting {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {sd : Bool} {x : PlaceId}
    (h : memory.InstructionStepChoice c s n false sd (.endLifetime x) true) : False := h

/-! ## The source-only stutters are bounded (C3(c))

A source step that the target does not match (a zero stutter: a virtual `.bind`/`.assign`,
`beginLifetime` or `endLifetime`) is a normal straight-line step: it keeps the frame and block and
advances the instruction. The lifts return that it decreases the instructions left in the running
source block, `Concrete.Memory.remainingInstructions` (the sealed refinement's measure), so the
stutter bound is part of every stutter branch rather than a separate classification. -/

/-- **A step that keeps the frame and block and advances past an instruction of the block
decreases `remainingInstructions`.** -/
theorem remainingInstructions_lt_of_next {mem : Memory lang profile} {q n : MemoryRegisters language profile}
    {b : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hBlk : mem.blockAt q = some b) (hAt : b.body[q.instruction]? = some o)
    (hF : n.frame = q.frame) (hB : n.block = q.block) (hI : n.instruction = q.instruction + 1) :
    remainingInstructions mem n < remainingInstructions mem q := by
  have hBlkN : mem.blockAt n = some b := by
    rw [blockAt_eq_blockOf, hF, hB, ← blockAt_eq_blockOf]; exact hBlk
  have hLt : q.instruction < b.body.length := (List.getElem?_eq_some_iff.mp hAt).1
  unfold remainingInstructions
  rw [hBlkN, hBlk, hI]
  simp only [Option.map_some, Option.getD_some]
  omega

/-! ## The program relation at one instruction -/

/-- **The point relation at an instruction, packaged for the backward steps.** At an instruction
`o` of the source block related by `ProgRel` at a checkpoint: the source block is the running
block, the frame is compatible at its own base, `o` renames to `ops1` (lowered at the frame:
`InstLoweredAt`), the register view's body from `q'`'s PC starts with the decoded `ops1`, and the
point relation holds again under `rho1` once both sides are past the instruction. -/
theorem ProgRel.inst_lowered {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {o : LocatedOp (MemoryInst lang)}
    (hOp : mBlk.body[q.instruction]? = some o) :
    mem.blockAt q = some mBlk ∧ FrameCompat mem ssa q.frame (ssa.baseOf q.frame) ∧
    ∃ (ops1 : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))) (b1 : List Origin)
      (rho1 : Rho language.operands.Ty lang.literal) (body : List (MemoryViewOp lang)),
      InstRenames mem q.frame q.block q.instruction rho o ops1 b1 rho1 ∧
      InstLoweredAt ssa q.frame rho ops1 ∧
      ssa.regView.bodyAt q'.frame q'.block = some body ∧
      (∃ rest, body.drop q'.instruction = ops1.map (decodeRegOp (ssa.baseOf q.frame)) ++ rest) ∧
      ∀ g g' : MemoryFrame language.operands.Val, g.frame = q.frame → g.block = q.block →
        g.instruction = q.instruction + 1 → g'.frame = q'.frame → g'.block = q'.block →
        g'.instruction = q'.instruction + ops1.length →
        PointRel mem ssa P rho1 0 g g' := by
  obtain ⟨gq, hgq, -, -⟩ := blockOf_mem hBlk
  obtain ⟨ops1, b1, rho1, body, hIR, hFresh, hBody, hDrop, ⟨sBody, sBnd, hLook, hSub⟩, hNext⟩ :=
    hPR.1.2.next_inst_lowered hBlk hOp
  exact ⟨by rw [blockAt_eq_blockOf]; exact hBlk, P.frameCompat hgq, ops1, b1, rho1, body, hIR,
    ⟨⟨_, _, _, hLook, hSub⟩, hFresh⟩, hBody, hDrop, hNext⟩

/-- **`ProgRel` at the next instruction**: the frame-local `R` at the frame's own base, the point
relation past the instruction (`hNext`, from `ProgRel.inst_lowered`), and the saved frames. -/
theorem ProgRel.of_next_inst {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho1 : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' n n' : MemoryRegisters language profile} {len : Nat}
    (hNext : ∀ g g' : MemoryFrame language.operands.Val, g.frame = q.frame → g.block = q.block →
        g.instruction = q.instruction + 1 → g'.frame = q'.frame → g'.block = q'.block →
        g'.instruction = q'.instruction + len → PointRel mem ssa P rho1 0 g g')
    (hR : R mem ssa.regView (ssa.baseOf q.frame) rho1 [] [] n n')
    (hF : n.frame = q.frame) (hB : n.block = q.block) (hI : n.instruction = q.instruction + 1)
    (hF' : n'.frame = q'.frame) (hB' : n'.block = q'.block) (hI' : n'.instruction = q'.instruction + len)
    (hC : CallersRel mem ssa P stk n.callers n'.callers) :
    ProgRel mem ssa P rho1 [] [] stk n n' :=
  ⟨⟨by rw [hF]; exact hR, hNext _ _ hF hB hI hF' hB' hI'⟩, hC⟩

/-! ## The read's loads run -/

/-- **A renamed read's loads are readable** wherever the source read is: the loads of a literal
or virtual read are none, and a materialized read's one load re-reads the source's place. -/
theorem ReadRenames.loads_readable {mem : Memory lang profile} {site : CFGSite}
    {rho rho1 : Rho language.operands.Ty lang.literal} {ty : language.operands.Ty}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty}
    {q a : MemoryRegisters language profile} {v : language.operands.Val}
    (hRen : ReadRenames site rho mSrc loads sSrc rho1) (h : mem.readValue q mSrc = some (v, a)) :
    ∃ vs qL, mem.readOperands (extractLoadPreOps loads) q = some (vs, qL) := by
  cases hRen with
  | materializedLoad mode p w => exact ⟨[v], a, by simp [extractLoadPreOps, Memory.readOperands, h]⟩
  | literal => exact ⟨[], q, rfl⟩
  | virtualCopy => exact ⟨[], q, rfl⟩
  | virtualMove => exact ⟨[], q, rfl⟩

/-- **The target's run of an instruction's synthetic loads is forced**, from the source's reads.
At an instruction related by `ProgRel` at a checkpoint whose lowered ops start with `loads` (`hDropL`,
well formed: `hLWF`), if `Memory` can read the loads' hoisted reads (`hL`), the register view runs
the loads to some `q'L`, the run is forced (each load is the only step, `SpikeSSA.Forced`),
and `q'L` is at the op after the loads with the saved frames untouched. -/
theorem ProgRel.loads_forced {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (hForm : ssa.Formed) {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') (hCompat : FrameCompat mem ssa q.frame (ssa.baseOf q.frame))
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (wf' : ssa.regView.metaView.LayoutsWF) (rh' : ResidentHandles ssa.regView.metaView q')
    (hQX : q.resourceExhausted = false)
    {body : List (MemoryViewOp lang)} (hBody : ssa.regView.bodyAt q'.frame q'.block = some body)
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    (hDropL : body.drop q'.instruction =
      loads.map (decodeRegOp (ssa.baseOf q.frame)) ++ body.drop (q'.instruction + loads.length))
    (hLWF : LoadsWellFormed mem ssa.regView q.frame (ssa.baseOf q.frame) rho loads [])
    {vs : List language.operands.Val} {qL : MemoryRegisters language profile}
    (hL : mem.readOperands (extractLoadPreOps loads) q = some (vs, qL)) :
    ∃ q'L : MemoryRegisters language profile,
      ExecSyntheticLoads ssa.regView (ssa.baseOf q.frame) loads q' q'L ∧
      ssa.regView.ForcedRun ssa.Forced loads.length q' q'L ∧
      ssa.regView.bodyAt q'L.frame q'L.block = some body ∧
      q'L.frame = q'.frame ∧ q'L.block = q'.block ∧ q'L.instruction = q'.instruction + loads.length ∧
      q'L.callers = q'.callers := by
  have hR0 := hPR.1.1
  have hRel := R.to_checkpoint hR0
  obtain ⟨q'L, hExec⟩ := synthetic_loads_prefix_progress hForm loads (preOps := []) (pending := []) hCompat
    (fun _ h => nomatch h) hR0 hWF hWF' hLWF (by simpa using hL)
  obtain ⟨blkB, hBlkB⟩ := hPR.1.2.rvBlock
  have hAt : ∀ s : MemoryRegisters language profile, s.frame = q'.frame → s.block = q'.block →
      ssa.regView.bodyAt s.frame s.block = some body ∧ ssa.regView.metaView.blockAt s = some blkB :=
    fun s hs hb => ⟨by rw [hs, hb]; exact hBody, hBlkB s hs hb⟩
  have hEx' : q'.resourceExhausted = false := hRel.exhaustedEq.trans hQX
  have hLWF' : LoadsWellFormed mem ssa.regView q'.frame (ssa.baseOf q.frame) rho loads [] := by
    rw [hRel.frameEq]; exact hLWF
  obtain ⟨-, hFL, hBL, hIL, -⟩ := hExec.steps hAt hDropL hEx'
  exact ⟨q'L, hExec, ExecSyntheticLoads.forcedRun wf' hExec hLWF' hAt hDropL hEx' hWF' rh',
    (hAt q'L hFL hBL).1, hFL, hBL, hIL, ExecSyntheticLoads.callers hExec⟩

/-! ## Every safe related state has a plan -/

/-- **A safe related state has a plan** (`Memory.liftPlan`, the lift-shape ruling's `liftPlan_some`).
The source steps, so it is at an instruction or a stepping block end. An instruction related by
`ProgRel` is renamed (`ProgRel.inst_lowered`), so it is a bind, assign, op, call, or a begin or end
whose root has a class (the lifetime clauses carry it); a stepping block end is a jump, a branch
whose test the source reads to a flag, or a return. -/
theorem ProgRel.liftPlan_some {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') (hSafe : ∃ n, mem.Step q n) :
    ∃ plan, mem.liftPlan q = some plan := by
  obtain ⟨n, hS⟩ := hSafe
  obtain ⟨c, hW⟩ := Memory.step_iff_stepWith.mp hS
  obtain ⟨p, ex, blk, hBlk, hO⟩ : ∃ p ex blk, mem.blockAt q = some blk ∧
      match blk.body[q.instruction]? with
      | some op => mem.InstructionStepChoice c q p false false op.instruction ex
      | none => q.instruction = blk.body.length ∧ mem.ControlStepChoice c q p blk.ending ex := by
    unfold Memory.StepWith at hW
    split at hW
    · exact hW.elim
    split at hW
    · obtain ⟨-, p, b, hb, h⟩ := hW; exact ⟨p, true, b, hb, h⟩
    · obtain ⟨b, hb, h⟩ := hW; exact ⟨n, false, b, hb, h⟩
  cases hOp : blk.body[q.instruction]? with
  | some o =>
    rw [Memory.liftPlan_inst hBlk hOp]
    have hBlk' : blockOf mem q.frame q.block = some blk := by rw [← blockAt_eq_blockOf]; exact hBlk
    obtain ⟨-, -, _, _, _, _, hIR, -⟩ := hPR.inst_lowered P hBlk' hOp
    obtain ⟨orig, inst⟩ := o
    cases hIR <;> first
      | exact ⟨_, rfl⟩
      | (rename_i hX; exact ⟨_, by simp only [Memory.instPlan, hX, Option.map_some]; rfl⟩)
  | none =>
    rw [hOp] at hO
    obtain ⟨hPC, -, hC⟩ := hO
    rw [Memory.liftPlan_term hBlk hPC]
    revert hC
    cases blk.ending with
    | jump e => intro; exact ⟨_, rfl⟩
    | ret v => intro; exact ⟨_, rfl⟩
    | branch t y no =>
      rintro ⟨v, a, f, hr, ht, -⟩
      exact ⟨_, by simp only [Memory.termPlan, hr, ht, Option.map_some]; rfl⟩
    | trap => intro h; exact h.elim
    | invalid => intro h; exact h.elim

end Concrete.Memory.SSARenamingSpike
