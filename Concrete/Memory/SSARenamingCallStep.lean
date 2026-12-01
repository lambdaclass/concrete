import Concrete.Memory.SSARenamingCall
import Concrete.SealedEquations.Interfaces.Contracts

/-!
# The call step (IR1 spike, unsealed)

This file assembles a `Memory` call into the register view's run, at the level of `ProgRel`:

- the caller lists: operand reads and parameter writes keep `callers` (`readOperands_callers`,
  `WriteParams.callers`);
- the call's operands: `OperandsRename` (the list form, `Memory.readOperands` order) is converted
  to the `ArgsRename` form (`OperandsRename.toArgs`), so the read lemmas of `.op`
  (`readArgs_mixed_progress`, `readArgs_mixed_simulates`, `readArgs_loads_readable`,
  `synthetic_loads_prefix_progress`) apply unchanged (`call_reads_after_loads`,
  `call_reads_progress`);
- trap agreement (`call_trap_agree`): the register view's trap at the lowered call equals
  `Memory`'s, since both read the same values;
- the run to the lowered call (`call_site_run`), shared by:
  - `call_progress`: from `ProgRel` at a call site, the register view runs the synthetic loads and
    the lowered call, and `ProgRel` holds at the callee entry with the caller frame pushed on the
    ghost stack;
  - `call_exhaustion_progress`: when `Memory`'s call exhausts, the register view's lowered call
    exhausts too (the entry reservations coincide, `freshLayouts_entry`).

Not here yet: the reverse direction of the assembled step (a register-view call run gives a
`Memory` call step), which needs an `entry_params_simulates` (rd11 report).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open Concrete.Contracts (Steps)
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section CallStep

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## Reads and parameter writes keep the caller list -/

theorem readValue_callers {memory : Memory lang profile} {s s' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {rd : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val} (h : memory.readValue s rd = some (v, s')) : s'.callers = s.callers := by
  cases rd with
  | literal lit =>
    rw [Memory.readLiteral_eq] at h
    obtain ⟨_, _, h⟩ := Option.map_eq_some_iff.mp h
    cases (Prod.mk.inj h).2; rfl
  | copy p => obtain rfl := ((Memory.copyRead_iff memory s p v s').mp h).2.2.2; rfl
  | move p =>
    simp only [Memory.readValue, bind, Option.bind] at h
    cases hM : Own.move (memory.ownerView s p.logical.root ty .owned).1
        (memory.ownerView s p.logical.root ty .owned).2 with
    | none => simp [hM] at h
    | some o =>
      cases hL : memory.loadValue s p with
      | none => simp [hM, hL] at h
      | some val =>
        simp only [hM, hL] at h
        split at h <;> (simp only [pure, Option.some.injEq, Prod.mk.injEq] at h; obtain ⟨-, rfl⟩ := h; rfl)

theorem readOperands_callers {memory : Memory lang profile} :
    ∀ {args : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
      {s s' : MemoryRegisters language profile} {vs : List language.operands.Val},
      memory.readOperands args s = some (vs, s') → s'.callers = s.callers
  | [], s, s', vs, h => by
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨_, rfl⟩ := h; rfl
  | ⟨_, rd⟩ :: rest, s, s', vs, h => by
    simp only [Memory.readOperands, bind, Option.bind] at h
    cases h1 : memory.readValue s rd with
    | none => simp [h1] at h
    | some p1 =>
      obtain ⟨v, s1⟩ := p1
      simp only [h1] at h
      cases h2 : memory.readOperands rest s1 with
      | none => simp [h2] at h
      | some p2 =>
        obtain ⟨vt, sEnd⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨-, rfl⟩ := h
        exact (readOperands_callers h2).trans (readValue_callers h1)

theorem writeValue_callers {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : MemoryPlace language.operands.Ty ty}
    {val : language.operands.Val} {ceiling : Nat}
    (h : memory.writeValue s place val ceiling = some n) : n.callers = s.callers :=
  (Memory.writeValue_layout h).2.2.1

theorem Begins.callers {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {place : PlaceId} {ceiling : Nat} (h : memory.Begins s place n ceiling) : n.callers = s.callers := by
  obtain ⟨-, hCase⟩ := h
  rcases hCase with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> rfl

theorem WriteParams.callers {memory : Memory lang profile} {ceiling : Nat} :
    ∀ {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
      {s n : MemoryRegisters language profile} {ex : Bool},
      memory.WriteParams ps vs s n ex ceiling → n.callers = s.callers := by
  intro ps vs s n ex h
  induction h with
  | nil => rfl
  | @cons _ _ _ _ _ st started stored _ _ _ hBeg hW _ ih =>
    have h1 : started.callers = st.callers := by
      split at hBeg
      · subst hBeg; rfl
      · exact Begins.callers hBeg
    exact ih.trans ((writeValue_callers hW.2.2.1).trans h1)
  | exhausted => rfl


/-! ## Parameter writes keep the effects (the silent forced steps) -/

theorem Begins.effects {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {place : PlaceId} {ceiling : Nat} (h : memory.Begins s place n ceiling) : n.effects = s.effects := by
  obtain ⟨-, hCase⟩ := h
  rcases hCase with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> rfl

theorem WriteParams.effects {memory : Memory lang profile} {ceiling : Nat} :
    ∀ {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
      {s n : MemoryRegisters language profile} {ex : Bool},
      memory.WriteParams ps vs s n ex ceiling → n.effects = s.effects := by
  intro ps vs s n ex h
  induction h with
  | nil => rfl
  | @cons _ _ _ _ _ st started stored _ _ _ hBeg hW _ ih =>
    have h1 : started.effects = st.effects := by
      split at hBeg
      · subst hBeg; rfl
      · exact Begins.effects hBeg
    exact ih.trans ((Memory.writeValue_layout hW.2.2.1).2.2.2.trans h1)
  | exhausted => rfl

theorem ParamOutcome.effects {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s n : MemoryRegisters language profile} {ex : Bool} (h : memory.ParamOutcome ps vs s n ex) :
    n.effects = s.effects := by
  unfold Memory.ParamOutcome at h
  split at h
  · exact WriteParams.effects h.1
  · exact WriteParams.effects h

theorem Transfer.effects {memory : Memory lang profile}
    {e : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool} (h : memory.Transfer e s n ex) :
    n.effects = s.effects := by
  obtain ⟨vs, a, b, hr, -, -, hp⟩ := h
  exact (ParamOutcome.effects hp).trans (readOperands_effects (s1 := a) hr :)

/-! ## The call's operands: the list form as the `Args` form -/

/-- **`OperandsRename` is `ArgsRename` over the operands' types.** The list form (one entry per
operand, `Memory.readOperands` order) and the typed form (`Memory.readArgs` order) carry the same
reads, loads and renamed operands, so every read lemma of `.op` applies to a call. -/
theorem OperandsRename.toArgs {siteOf : Nat → CFGSite} {opIdx : Nat}
    {rho rho' : Rho language.operands.Ty lang.literal}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : List (Sigma (SSARead language.operands.Ty lang.literal))}
    (h : OperandsRename siteOf opIdx rho mArgs loads sArgs rho') :
    ∃ (tys : List language.operands.Ty) (mA : Args (MemoryRead language.operands.Ty lang.literal) tys)
      (sA : Args (SSARead language.operands.Ty lang.literal) tys),
      mA.memoryReads = mArgs ∧ sA.toReads = sArgs ∧ ArgsRename siteOf opIdx rho mA loads sA rho' := by
  induction h with
  | nil => exact ⟨[], .nil, .nil, rfl, rfl, .nil⟩
  | cons hHead _ ih =>
    obtain ⟨tys, mA, sA, h1, h2, h3⟩ := ih
    exact ⟨_ :: tys, .cons _ mA, .cons _ sA, by simp [Args.memoryReads, h1], by simp [Args.toReads, h2],
      .cons hHead h3⟩

/-- Decoding the typed renamed operands is decoding the list ones. -/
theorem decodeArgs_memoryReads (base : Nat) :
    ∀ {tys : List language.operands.Ty} (sA : Args (SSARead language.operands.Ty lang.literal) tys),
      (decodeArgs base sA).memoryReads = sA.toReads.map (BIR.operand base)
  | _, .nil => rfl
  | _, .cons r rest => by
    simp only [decodeArgs, Args.memoryReads, Args.toReads, List.map_cons, decodeArgs_memoryReads base rest,
      BIR.operand]

/-- Readiness of a call's operands along the left-to-right `Memory.readOperands` walk: the list
counterpart of `MixedArgsReady`. -/
def OperandsReady (mem : Memory lang profile) :
    MemoryRegisters language profile → List (Sigma (MemoryRead language.operands.Ty lang.literal)) → Prop
  | _, [] => True
  | q, ⟨_, r⟩ :: rest => OperandReady mem q r ∧
      ∀ v q1, mem.readValue q r = some (v, q1) → OperandsReady mem q1 rest

theorem OperandsReady.toMixed {mem : Memory lang profile} :
    ∀ {tys : List language.operands.Ty} (mA : Args (MemoryRead language.operands.Ty lang.literal) tys)
      {q : MemoryRegisters language profile}, OperandsReady mem q mA.memoryReads → MixedArgsReady mem q mA
  | _, .nil, _, _ => trivial
  | _, .cons _ rest, _, h => ⟨h.1, fun v q1 hr => OperandsReady.toMixed rest (h.2 v q1 hr)⟩

/-! ## The call's operand reads, with their synthetic loads -/

section Reads

variable {mem : Memory lang profile} {rv : SpikeRegView lang profile} {base : Nat}
  {siteOf : Nat → CFGSite} {rho0 rho1 : Rho language.operands.Ty lang.literal}
  {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
  {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
  {sArgs : List (Sigma (SSARead language.operands.Ty lang.literal))}
  {q q' : MemoryRegisters language profile}

/-- **The synthetic loads of a call run** whenever `Memory` reads the call's operands. -/
theorem call_loads_progress {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho0 [] q q') (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hRen : OperandsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hReady : OperandsReady mem q mArgs)
    {values : List language.operands.Val} {a : MemoryRegisters language profile}
    (hRead : mem.readOperands mArgs q = some (values, a)) :
    ∃ q'L, ExecSyntheticLoads ssa.regView base loads q' q'L := by
  obtain ⟨tys, mA, sA, rfl, rfl, hArgs⟩ := hRen.toArgs
  rw [← readArgs_eq_readOperands] at hRead
  obtain ⟨vsL, qL, hL⟩ := readArgs_loads_readable hWF.memMicroInv (loadsWellFormed_isMatRead hLoadsWF) hArgs
    (hReady.toMixed mA) hRead
  exact synthetic_loads_prefix_progress hForm loads (preOps := []) (pending := []) hCompat (fun _ h => nomatch h)
    (R.of_checkpoint hRel) hWF hWF' hLoadsWF
    (by simpa using hL)

/-- **Call operand reads, register view to `Memory`.** After ANY run of the call's synthetic loads,
if the register view reads the lowered operands, `Memory` reads the source operands to the same
values, and `StateRel` holds after them under the `rho` after the reads. -/
theorem call_reads_simulates {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho0 [] q q') (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hRen : OperandsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hReady : OperandsReady mem q mArgs)
    {q'L a' : MemoryRegisters language profile} (hExec : ExecSyntheticLoads ssa.regView base loads q' q'L)
    {values : List language.operands.Val}
    (hRead' : ssa.regView.metaView.readOperands (sArgs.map (BIR.operand base)) q'L = some (values, a')) :
    ∃ a, mem.readOperands mArgs q = some (values, a) ∧ StateRel mem ssa.regView base rho1 [] a a' := by
  obtain ⟨tys, mA, sA, rfl, rfl, hArgs⟩ := hRen.toArgs
  obtain ⟨pendNew, hRL, hPM, -, -⟩ := synthetic_loads_prefix_simulates hForm (preOps := []) (pending := [])
    hCompat (fun _ h => nomatch h) (R.of_checkpoint hRel) hWF hWF' hLoadsWF hExec
  simp only [List.nil_append] at hRL
  rw [← decodeArgs_memoryReads, ← readArgs_eq_readOperands] at hRead'
  obtain ⟨a, h1, h2, -⟩ := readArgs_mixed_simulates hForm hCompat hWF (hExec.stateWF hWF') (loadsWellFormed_isMatRead hLoadsWF)
    hRL hPM hArgs (hReady.toMixed mA) hRead'
  exact ⟨a, by rw [← readArgs_eq_readOperands]; exact h1, h2⟩

/-- **Call operand reads, `Memory` to register view.** After ANY run of the call's synthetic loads,
if `Memory` reads the source operands, the register view reads the lowered operands to the same
values, and `StateRel` relates the two results. -/
theorem call_reads_after_loads {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho0 [] q q') (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hRen : OperandsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hReady : OperandsReady mem q mArgs)
    {q'L : MemoryRegisters language profile} (hExec : ExecSyntheticLoads ssa.regView base loads q' q'L)
    {values : List language.operands.Val} {a : MemoryRegisters language profile}
    (hRead : mem.readOperands mArgs q = some (values, a)) :
    ∃ a', ssa.regView.metaView.readOperands (sArgs.map (BIR.operand base)) q'L = some (values, a') ∧
      StateRel mem ssa.regView base rho1 [] a a' := by
  have hProg : ∃ a', ssa.regView.metaView.readOperands (sArgs.map (BIR.operand base)) q'L = some (values, a') := by
    obtain ⟨tys, mA, sA, rfl, rfl, hArgs⟩ := hRen.toArgs
    obtain ⟨pendNew, hRL, hPM, -, -⟩ := synthetic_loads_prefix_simulates hForm (preOps := []) (pending := [])
      hCompat (fun _ h => nomatch h) (R.of_checkpoint hRel) hWF hWF' hLoadsWF hExec
    simp only [List.nil_append] at hRL
    rw [← readArgs_eq_readOperands] at hRead
    obtain ⟨a', h'⟩ := readArgs_mixed_progress hForm hCompat hWF (hExec.stateWF hWF') (loadsWellFormed_isMatRead hLoadsWF)
      hRL hPM hArgs (hReady.toMixed mA) hRead
    exact ⟨a', by rw [← decodeArgs_memoryReads, ← readArgs_eq_readOperands]; exact h'⟩
  obtain ⟨a', h'⟩ := hProg
  obtain ⟨a2, h2, hRel2⟩ := call_reads_simulates hForm hCompat hRel hWF hWF' hLoadsWF hRen hReady hExec h'
  rw [hRead] at h2
  cases (Prod.mk.inj (Option.some.inj h2)).2
  exact ⟨a', h', hRel2⟩

/-- **Trap agreement at a call.** After ANY run of the call's synthetic loads, the register view's
trap at the lowered call is `Memory`'s trap at the source call: both read the same values (or both
fail to read), and `firstTrap` depends on the values only. -/
theorem call_trap_agree {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hRel : StateRel mem ssa.regView base rho0 [] q q') (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hLoadsWF : LoadsWellFormed mem ssa.regView q.frame base rho0 loads [])
    (hRen : OperandsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hReady : OperandsReady mem q mArgs)
    {q'L : MemoryRegisters language profile} (hExec : ExecSyntheticLoads ssa.regView base loads q' q'L)
    (callee : FnId) (mDst dDst : Option (Sigma (MemoryPlace language.operands.Ty)))
    (checks : List OperationCheck) :
    ssa.regView.metaView.instructionTrap q'L (.call callee dDst (sArgs.map (BIR.operand base)) checks) =
      mem.instructionTrap q (.call callee mDst mArgs checks) := by
  cases hM : mem.readOperands mArgs q with
  | some p =>
    obtain ⟨values, a⟩ := p
    obtain ⟨a', h', -⟩ := call_reads_after_loads hForm hCompat hRel hWF hWF' hLoadsWF hRen hReady hExec hM
    simp only [Memory.instructionTrap, bind, Option.bind, hM, h']
  | none =>
    cases hR : ssa.regView.metaView.readOperands (sArgs.map (BIR.operand base)) q'L with
    | none => simp only [Memory.instructionTrap, bind, Option.bind, hM, hR]
    | some p =>
      obtain ⟨values, a'⟩ := p
      obtain ⟨a, h, -⟩ := call_reads_simulates hForm hCompat hRel hWF hWF' hLoadsWF hRen hReady hExec hR
      rw [hM] at h; cases h

end Reads

/-! ## Small facts used by the assembled step -/

/-- The renamed operands have the source operands' types, in order. -/
theorem OperandsRename.tys {siteOf : Nat → CFGSite} {opIdx : Nat}
    {rho rho' : Rho language.operands.Ty lang.literal}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : List (Sigma (SSARead language.operands.Ty lang.literal))}
    (h : OperandsRename siteOf opIdx rho mArgs loads sArgs rho') :
    sArgs.map Sigma.fst = mArgs.map Sigma.fst := by
  induction h with
  | nil => rfl
  | cons _ _ ih => simp only [List.map_cons, ih]

theorem operand_tys (base : Nat) (sArgs : List (Sigma (SSARead language.operands.Ty lang.literal))) :
    (sArgs.map (BIR.operand (lang := lang) base)).map Sigma.fst = sArgs.map Sigma.fst := by
  simp only [List.map_map]; rfl

/-- A synthetic load prefix keeps the caller list. -/
theorem ExecSyntheticLoads.callers {rv : SpikeRegView lang profile} {base : Nat}
    {L : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {q0 q2 : MemoryRegisters language profile}
    (h : ExecSyntheticLoads rv base L q0 q2) : q2.callers = q0.callers := by
  induction h with
  | nil => rfl
  | load hStep _ ih =>
    obtain ⟨_, _, _, hR, hP, rfl⟩ := hStep
    exact ih.trans ((WriteParams.callers (paramOutcome_false hP)).trans (readValue_callers hR))

/-- **The register view's metadata block at a related point**, in every state of the frame at the
lowered block (from the terminator clause the point relation carries). -/
theorem PointRel.rvBlock {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal} {k : Nat}
    {f f' : MemoryFrame language.operands.Val} (h : PointRel mem ssa P rho k f f') :
    ∃ blkB : MemoryBlock lang, ∀ s : MemoryRegisters language profile, s.frame = f'.frame →
      s.block = f'.block → ssa.regView.metaView.blockAt s = some blkB := by
  obtain ⟨hF, mBlk, sBody, opsPre, opsSuf, sBnd, bSuf, rhoEnd, hBlk, hMap, -, -, -, -, -,
    srcBlk, blkB, hMap', hBlkB, -⟩ := h
  cases (Option.some.inj (hMap.symm.trans hMap'))
  refine ⟨blkB, fun s hs hb => ?_⟩
  have := hBlkB s (hs.trans hF)
  rwa [regs_with_block hb] at this

/-- The program-level `Memory` step at an instruction is that instruction's step. -/
theorem Memory.step_inst {mem : Memory lang profile} {q n : MemoryRegisters language profile}
    {mBlk : MemoryBlock lang} {op : LocatedOp (MemoryInst lang)}
    (hBlk : blockOf mem q.frame q.block = some mBlk) (hOp : mBlk.body[q.instruction]? = some op)
    (hStep : mem.Step q n) (hNX : n.resourceExhausted = false) :
    q.resourceExhausted = false ∧ mem.InstructionStepWith q n false false op.instruction false := by
  unfold Memory.Step at hStep
  cases hQ : q.resourceExhausted
  · rw [hQ, hNX] at hStep
    simp only [Bool.false_eq_true, ↓reduceIte] at hStep
    obtain ⟨blk, hB, hM⟩ := hStep
    rw [blockAt_eq_blockOf, hBlk] at hB
    cases Option.some.inj hB
    rw [hOp] at hM
    exact ⟨rfl, hM⟩
  · rw [hQ] at hStep; simp at hStep

/-! ## The assembled call step -/

/-- **The register view's run to a lowered instruction.** At a point where the register view's
body continues with `loads ++ [op]`, any run of the synthetic loads stays in the block, is not
exhausted, and stops at `op`. -/
theorem call_lowered_at {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal} {k : Nat}
    {q q' : MemoryRegisters language profile}
    (hPt : PointRel mem ssa P rho k q.toMemoryFrame q'.toMemoryFrame) {base : Nat}
    {body : List (MemoryViewOp lang)} (hBody : ssa.regView.bodyAt q'.frame q'.block = some body)
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {op : RegOp (SpikeSSAInst lang) (SyntheticInst lang)} {rest : List (MemoryViewOp lang)}
    (hDrop : body.drop q'.instruction = (loads ++ [op]).map (decodeRegOp base) ++ rest)
    (hEx : q'.resourceExhausted = false) {q'L : MemoryRegisters language profile}
    (hExec : ExecSyntheticLoads ssa.regView base loads q' q'L) :
    Steps ssa.regView.Step q' q'L ∧ q'L.frame = q'.frame ∧ q'L.block = q'.block ∧
      q'L.instruction = q'.instruction + loads.length ∧ q'L.resourceExhausted = false ∧
      ∃ blkB : MemoryBlock lang, ssa.regView.bodyAt q'L.frame q'L.block = some body ∧
        ssa.regView.metaView.blockAt q'L = some blkB ∧ body[q'L.instruction]? = some (decodeRegOp base op) := by
  obtain ⟨blkB, hBlkB⟩ := hPt.rvBlock
  have hAt : ∀ s : MemoryRegisters language profile, s.frame = q'.frame → s.block = q'.block →
      ssa.regView.bodyAt s.frame s.block = some body ∧ ssa.regView.metaView.blockAt s = some blkB :=
    fun s hs hb => ⟨by rw [hs, hb]; exact hBody, hBlkB s hs hb⟩
  have hDropL : body.drop q'.instruction =
      loads.map (decodeRegOp base) ++ body.drop (q'.instruction + loads.length) := by
    rw [hDrop, ← List.drop_drop, hDrop, List.map_append, List.append_assoc, List.drop_left' (by simp)]
  obtain ⟨hStepsL, hFL, hBL, hIL, hEL⟩ := hExec.steps hAt hDropL hEx
  refine ⟨hStepsL, hFL, hBL, hIL, hEL, blkB, (hAt q'L hFL hBL).1, (hAt q'L hFL hBL).2, ?_⟩
  rw [hIL]
  have h2 := congrArg (fun l => l[loads.length]?) hDrop
  simp only [List.getElem?_drop, List.map_append, List.append_assoc] at h2
  rw [h2, List.getElem?_append_right (by simp)]
  simp

/-- **The lowered block around an instruction's loads**: every register-view state of the point's
frame and block has the lowered block's body and block, and the body from the point's PC on starts
with the decoded loads (the form `ExecSyntheticLoads.steps` and `ExecSyntheticLoads.forcedRun` take). -/
theorem loads_lowered_block {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal} {k : Nat}
    {q q' : MemoryRegisters language profile}
    (hPt : PointRel mem ssa P rho k q.toMemoryFrame q'.toMemoryFrame) {base : Nat}
    {body : List (MemoryViewOp lang)} (hBody : ssa.regView.bodyAt q'.frame q'.block = some body)
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {op : RegOp (SpikeSSAInst lang) (SyntheticInst lang)} {rest : List (MemoryViewOp lang)}
    (hDrop : body.drop q'.instruction = (loads ++ [op]).map (decodeRegOp base) ++ rest) :
    ∃ blkB : MemoryBlock lang,
      (∀ s : MemoryRegisters language profile, s.frame = q'.frame → s.block = q'.block →
        ssa.regView.bodyAt s.frame s.block = some body ∧ ssa.regView.metaView.blockAt s = some blkB) ∧
      body.drop q'.instruction = loads.map (decodeRegOp base) ++ body.drop (q'.instruction + loads.length) := by
  obtain ⟨blkB, hBlkB⟩ := hPt.rvBlock
  refine ⟨blkB, fun s hs hb => ⟨by rw [hs, hb]; exact hBody, hBlkB s hs hb⟩, ?_⟩
  rw [hDrop, ← List.drop_drop, hDrop, List.map_append, List.append_assoc, List.drop_left' (by simp)]

/-- **The register view's run to a lowered call.** At a call site related by `ActiveRel` (at a
checkpoint), when `Memory` reads the call's operands, the register view runs the call's synthetic
loads to the lowered call (`Steps rv.Step`), fetches it there, reads the lowered operands to
the same values (`StateRel` after them under the `rho` after the reads), and traps exactly when
`Memory` does. The call's renaming (operands to `rho1`, destination from `rho1` to `rho2`) and the
point relation after the call, under `rho2`, are returned, with the `StateWF` of the register
view's state after the operand reads (an intermediate state of the call step, which the callee
entry writes start from). Shared by `call_progress` and
`call_exhaustion_progress`. -/
theorem call_site_run {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hA : ActiveRel mem ssa P rho [] [] q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {callee : FnId}
    {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks : List OperationCheck}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .call callee mDst mArgs checks⟩)
    (hPP : mem.PromotionPlacesWF language)
    (hReady : OperandsReady mem q mArgs) (hEx : q.resourceExhausted = false)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    {values : List language.operands.Val} {a : MemoryRegisters language profile}
    (hReadM : mem.readOperands mArgs q = some (values, a)) :
    ∃ (rho1 rho2 : Rho language.operands.Ty lang.literal)
      (sArgs : List (Sigma (SSARead language.operands.Ty lang.literal)))
      (sDst : Option (Sigma (SSADest language.operands.Ty)))
      (body : List (MemoryViewOp lang)) (blkB : MemoryBlock lang) (q'L a' : MemoryRegisters language profile),
      OptDestRenames rho1 mDst sDst rho2 ∧
      Steps ssa.regView.Step q' q'L ∧ q'L.frame = q'.frame ∧ q'L.resourceExhausted = false ∧ q'L.callers = q'.callers ∧
      ssa.regView.bodyAt q'L.frame q'L.block = some body ∧ ssa.regView.metaView.blockAt q'L = some blkB ∧
      body[q'L.instruction]? = some (decodeRegOp (ssa.baseOf q.frame) (.located orig (.call callee sDst sArgs checks))) ∧
      ssa.regView.metaView.readOperands (sArgs.map (BIR.operand (ssa.baseOf q.frame))) q'L = some (values, a') ∧
      StateRel mem ssa.regView (ssa.baseOf q.frame) rho1 [] a a' ∧
      (sArgs.map (BIR.operand (lang := lang) (ssa.baseOf q.frame))).map Sigma.fst = mArgs.map Sigma.fst ∧
      (∀ dDst : Option (Sigma (MemoryPlace language.operands.Ty)),
        ssa.regView.metaView.instructionTrap q'L (.call callee dDst (sArgs.map (BIR.operand (ssa.baseOf q.frame))) checks) =
          mem.instructionTrap q (.call callee mDst mArgs checks)) ∧
      CallLowered ssa q.frame sDst ∧
      PointRel mem ssa P rho2 0 a.advance.toMemoryFrame a'.advance.toMemoryFrame ∧
      ssa.regView.metaView.StateWF a' ∧ ReadsWhole mArgs := by
  obtain ⟨hR, hPt⟩ := hA
  have hRel := R.to_checkpoint hR
  obtain ⟨ops1, b1, rho2, body, hIR, hFresh, hBody, ⟨rest, hDrop⟩, ⟨sBody, sBnd, hLook, hSub⟩, hNext⟩ :=
    hPt.next_inst_lowered hBlk hOp
  obtain ⟨rho1, loads, sArgs, sDst, hOR, hOD, rfl, rfl⟩ := InstRenames.call_inv hIR
  have hLWF1 := call_loadsWellFormed hForm hPP hBlk hOp hLook hSub hFresh hOR
  obtain ⟨gq, hgq, -, -⟩ := blockOf_mem hBlk
  have hCompat : FrameCompat mem ssa q.frame (ssa.baseOf q.frame) := P.frameCompat hgq
  obtain ⟨q'L, hExec⟩ := call_loads_progress hForm hCompat hRel hWF hWF' hLWF1 hOR hReady hReadM
  obtain ⟨hStepsL, hFL, hBL, hIL, hEL, blkB, hBodyL, hBlkL, hCallOp⟩ :=
    call_lowered_at hPt hBody hDrop (hRel.exhaustedEq.trans hEx) hExec
  obtain ⟨a', hRead', hRelA⟩ := call_reads_after_loads hForm hCompat hRel hWF hWF' hLWF1 hOR hReady hExec hReadM
  have hCtxA := (readOperands_evStep (mem := mem) hReadM).1
  have hCtxA' := (readOperands_evStep (mem := ssa.regView.metaView) hRead').1
  refine ⟨rho1, rho2, sArgs, sDst, body, blkB, q'L, a', hOD, hStepsL, hFL, hEL, hExec.callers,
    hBodyL, hBlkL, hCallOp, hRead', hRelA, by rw [operand_tys, hOR.tys],
    fun dDst => call_trap_agree hForm hCompat hRel hWF hWF' hLWF1 hOR hReady hExec callee mDst dDst checks,
    ⟨_, sBody, sBnd, orig, callee, sArgs, checks, hLook, hSub.subset (by simp)⟩, ?_,
    ((hExec.stateWF hWF').readOperands (operands_whole (ssa.baseOf q.frame) sArgs) hRead').1, hOR.readsWhole⟩
  exact hNext _ _ hCtxA.1 hCtxA.2.1 (by show a.instruction + 1 = _; rw [hCtxA.2.2.1])
    (by show a'.frame = _; rw [hCtxA'.1, hFL])
    (by show a'.block = _; rw [hCtxA'.2.1, hBL])
    (by show a'.instruction + 1 = _; rw [hCtxA'.2.2.1, hIL, List.length_append]; rfl)

/-- **Call progress at the program level.** At a call site related by `ProgRel` (at a checkpoint,
under the ghost stack `stk`), when `Memory` steps through the call into the callee, the register
view runs the call's synthetic loads to the lowered call `q'C` (`Steps rv.Step`, ending at a
located op) and steps through it, and `ProgRel` holds afterwards:
- the active frame is the callee's, related by `ActiveRel` at its entry under the entry `rho`;
- the ghost stack grows by the call site's record `s` (`s.blk`, `s.idx` the call site), and the
  pushed caller frames satisfy `CallerRel` under it.

The static load facts (`LoadsWellFormed`) and the operand readiness are runtime/static side
conditions of the clause, taken as hypotheses for every derivation of the call's renaming, as
for `.op` (rd10 gap 3). -/
theorem call_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' n : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {callee : FnId}
    {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks : List OperationCheck}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .call callee mDst mArgs checks⟩)
    (hPP : mem.PromotionPlacesWF language)
    (hReady : OperandsReady mem q mArgs)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hStep : mem.Step q n) (hNX : n.resourceExhausted = false) :
    ∃ (s : SavedFrame lang) (g : MemoryGraph lang) (q'C n' : MemoryRegisters language profile),
      s.blk = q.block ∧ s.idx = q.instruction ∧ mem.graphAt callee = some g ∧
      Steps ssa.regView.Step q' q'C ∧ ssa.regView.Step q'C n' ∧
      (∃ (body : List (MemoryViewOp lang)) (o : Origin) (i : MemoryInst lang),
        ssa.regView.bodyAt q'C.frame q'C.block = some body ∧ body[q'C.instruction]? = some (.located o i)) ∧
      ProgRel mem ssa P ((P.witnessOf callee).entryRho g.entry) [] [] (s :: stk) n n' := by
  obtain ⟨hA, hCallers⟩ := hPR
  have hRel := R.to_checkpoint hA.1
  obtain ⟨hEx, hTrap, values, a, g, entry, hReadM, hg, hEntry, hArity, hPO⟩ :=
    Memory.step_inst hBlk hOp hStep hNX
  obtain ⟨rho1, rho2, sArgs, sDst, body, blkB, q'L, a', hOD, hStepsL, hFL, hEL, hCL, hBodyL, hBlkL, hCallOp,
    hRead', hRelA, hTys, hTrapEq, hLow, hPtA, hWFA', hMW⟩ := call_site_run P hForm hA hBlk hOp hPP hReady hEx hWF hWF' hReadM
  let dDst : Option (Sigma (MemoryPlace language.operands.Ty)) := decodeOptDest (ssa.baseOf q.frame) sDst
  obtain ⟨g', entry', n', hg', hEq, hfR, hpTys, hPO', hAct⟩ :=
    call_entry_progress P hForm hRelA (hWF.readOperands hMW hReadM).1 hWFA' hg hEntry mDst dDst hPO
  have hCallStep : ssa.regView.opStep q'L n' (decodeRegOp (ssa.baseOf q.frame)
      (.located orig (.call callee sDst sArgs checks))) false :=
    ⟨by rw [hTrapEq]; exact hTrap, values, a', g', entry', hRead', hg', hfR, by rw [hTys, hArity, hpTys], hPO'⟩
  have hNX' : n'.resourceExhausted = false := by
    rw [(writeParams_grows (paramOutcome_false hPO') rfl).1.2.2.2.1]; rfl
  have hStepC : ssa.regView.Step q'L n' := ssa.regView.step_op hBodyL hBlkL hCallOp hEL hNX' hCallStep
  -- the pushed frame
  have hCtxA := (readOperands_evStep (mem := mem) hReadM).1
  have hAF : a.frame = q.frame := hCtxA.1
  let s : SavedFrame lang := ⟨q.block, q.instruction, rho1, mDst, sDst, rho2⟩
  have hSite : SiteRenames mem a.frame s :=
    ⟨mBlk, orig, callee, mArgs, checks, by rw [hAF]; exact hBlk, hOp, hOD⟩
  have hRelA0 : StateRel mem ssa.regView (ssa.baseOf a.frame) s.rho1 [] a a' := by rw [hAF]; exact hRelA
  have hPush := CallerRel.push P hRelA0 hCtxA.2.1 hCtxA.2.2.1 hSite (by rw [hAF]; exact hLow) hPtA
  rw [hAF] at hPush
  have hCN : n.callers = ⟨a.advance.toMemoryFrame, mDst⟩ :: q.callers := by
    rw [WriteParams.callers (paramOutcome_false hPO)]
    show _ :: a.callers = _
    rw [readOperands_callers hReadM]
  have hCN' : n'.callers = ⟨a'.advance.toMemoryFrame, dDst⟩ :: q'.callers := by
    rw [WriteParams.callers (paramOutcome_false hPO')]
    show _ :: a'.callers = _
    rw [readOperands_callers hRead', hCL]
  refine ⟨s, g, q'L, n', rfl, rfl, hg, hStepsL, hStepC, ⟨body, _, _, hBodyL, hCallOp⟩, hAct, ?_⟩
  rw [hCN, hCN']
  exact .cons hPush hCallers

/-- **Call simulation at the program level** (register view to `Memory`). At a call site related
by `ProgRel` (at a checkpoint), the witness's renaming of the call gives its synthetic loads and
lowered call. Whenever the register view runs those loads and steps through the lowered call into
the callee, `Memory` steps through the call (`Memory.Step`), and `ProgRel` holds afterwards with the
call site's record pushed on the ghost stack. The call's operand renaming and the lowered call's
location after any run of the loads (`call_lowered_at`) are returned too, for the backward step at
a choice (`call_target_step_safe`). Side conditions as for `call_progress`. -/
theorem call_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {callee : FnId}
    {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks : List OperationCheck}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .call callee mDst mArgs checks⟩)
    (hPP : mem.PromotionPlacesWF language)
    (hReady : OperandsReady mem q mArgs) (hEx : q.resourceExhausted = false)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q') :
    ∃ (loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)))
      (sArgs : List (Sigma (SSARead language.operands.Ty lang.literal)))
      (sDst : Option (Sigma (SSADest language.operands.Ty))),
      (∃ rho1, OperandsRename (.instOperand q.frame q.block q.instruction) 0 rho mArgs loads sArgs rho1 ∧
        LoadsWellFormed mem ssa.regView q.frame (ssa.baseOf q.frame) rho loads []) ∧
      (∃ (body : List (MemoryViewOp lang)) (blkB : MemoryBlock lang),
        (∀ s : MemoryRegisters language profile, s.frame = q'.frame → s.block = q'.block →
          ssa.regView.bodyAt s.frame s.block = some body ∧ ssa.regView.metaView.blockAt s = some blkB) ∧
        body.drop q'.instruction = loads.map (decodeRegOp (ssa.baseOf q.frame)) ++
          body.drop (q'.instruction + loads.length)) ∧
      (∀ q'L, ExecSyntheticLoads ssa.regView (ssa.baseOf q.frame) loads q' q'L →
        Steps ssa.regView.Step q' q'L ∧ q'L.frame = q'.frame ∧ q'L.block = q'.block ∧
        q'L.instruction = q'.instruction + loads.length ∧ q'L.resourceExhausted = false ∧
        ∃ (body : List (MemoryViewOp lang)) (blkB : MemoryBlock lang),
          ssa.regView.bodyAt q'L.frame q'L.block = some body ∧ ssa.regView.metaView.blockAt q'L = some blkB ∧
          body[q'L.instruction]? = some (decodeRegOp (ssa.baseOf q.frame)
            (.located orig (.call callee sDst sArgs checks)))) ∧
      ∀ q'L n', ExecSyntheticLoads ssa.regView (ssa.baseOf q.frame) loads q' q'L →
        ssa.regView.opStep q'L n' (decodeRegOp (ssa.baseOf q.frame) (.located orig (.call callee sDst sArgs checks))) false →
        ∃ (s : SavedFrame lang) (g : MemoryGraph lang) (n : MemoryRegisters language profile),
          s.blk = q.block ∧ s.idx = q.instruction ∧ mem.graphAt callee = some g ∧ mem.Step q n ∧
          ProgRel mem ssa P ((P.witnessOf callee).entryRho g.entry) [] [] (s :: stk) n n' := by
  obtain ⟨⟨hR, hPt⟩, hCallers⟩ := hPR
  have hRel := R.to_checkpoint hR
  obtain ⟨ops1, b1, rho2, body, hIR, hFresh, hBody, ⟨rest, hDrop⟩, ⟨sBody, sBnd, hLook, hSub⟩, hNext⟩ :=
    hPt.next_inst_lowered hBlk hOp
  obtain ⟨rho1, loads, sArgs, sDst, hOR, hOD, rfl, rfl⟩ := InstRenames.call_inv hIR
  have hLWF1 := call_loadsWellFormed hForm hPP hBlk hOp hLook hSub hFresh hOR
  have hLow : CallLowered ssa q.frame sDst := ⟨_, sBody, sBnd, orig, callee, sArgs, checks, hLook, hSub.subset (by simp)⟩
  have hLoc := fun q'L (hExec : ExecSyntheticLoads ssa.regView (ssa.baseOf q.frame) loads q' q'L) =>
    call_lowered_at hPt hBody hDrop (hRel.exhaustedEq.trans hEx) hExec
  obtain ⟨blkL, hAtL, hDropL⟩ := loads_lowered_block hPt hBody hDrop
  refine ⟨loads, sArgs, sDst, ⟨rho1, hOR, hLWF1⟩, ⟨_, blkL, hAtL, hDropL⟩, fun q'L hExec => ?_,
    fun q'L n' hExec hCall => ?_⟩
  · obtain ⟨h1, h2, h3, h4, h5, blkB, h6, h7, h8⟩ := hLoc q'L hExec
    exact ⟨h1, h2, h3, h4, h5, _, blkB, h6, h7, h8⟩
  obtain ⟨gq, hgq, -, -⟩ := blockOf_mem hBlk
  have hCompat : FrameCompat mem ssa q.frame (ssa.baseOf q.frame) := P.frameCompat hgq
  obtain ⟨hTrap', values, a', g', entry', hRead', hg', hfR, hArity', hPO'⟩ := hCall
  obtain ⟨a, hReadM, hRelA⟩ := call_reads_simulates hForm hCompat hRel hWF hWF' hLWF1 hOR hReady hExec hRead'
  have hTrapEq := call_trap_agree hForm hCompat hRel hWF hWF' hLWF1 hOR hReady hExec callee mDst
    (decodeOptDest (ssa.baseOf q.frame) sDst) checks
  obtain ⟨g, entry, n, hg, hEq, hEntry, hTysE, hPO, hAct⟩ :=
    call_entry_simulates P hForm hRelA (hWF.readOperands (OperandsRename.readsWhole hOR) hReadM).1
      ((hExec.stateWF hWF').readOperands (operands_whole (ssa.baseOf q.frame) sArgs) hRead').1 hg' hfR mDst
      (decodeOptDest (ssa.baseOf q.frame) sDst) hPO'
  have hNX : n.resourceExhausted = false := by
    rw [(writeParams_grows (paramOutcome_false hPO) rfl).1.2.2.2.1]; rfl
  have hStep : mem.Step q n := by
    unfold Memory.Step
    rw [hEx, hNX]
    simp only [Bool.false_eq_true, ↓reduceIte]
    refine ⟨mBlk, by rw [blockAt_eq_blockOf, hBlk], ?_⟩
    rw [hOp]
    refine ⟨by rw [← hTrapEq]; exact hTrap', values, a, g, entry, hReadM, hg, hEntry, ?_, hPO⟩
    rw [← hTysE, ← hArity', operand_tys, hOR.tys]
  -- the pushed frame
  have hCtxA := (readOperands_evStep (mem := mem) hReadM).1
  have hCtxA' := (readOperands_evStep (mem := ssa.regView.metaView) hRead').1
  obtain ⟨-, hFL, hBL, hIL, -⟩ := hLoc q'L hExec
  have hPtA : PointRel mem ssa P rho2 0 a.advance.toMemoryFrame a'.advance.toMemoryFrame :=
    hNext _ _ hCtxA.1 hCtxA.2.1 (by show a.instruction + 1 = _; rw [hCtxA.2.2.1])
      (by show a'.frame = _; rw [hCtxA'.1, hFL])
      (by show a'.block = _; rw [hCtxA'.2.1, hBL])
      (by show a'.instruction + 1 = _; rw [hCtxA'.2.2.1, hIL, List.length_append]; rfl)
  have hAF : a.frame = q.frame := hCtxA.1
  let s : SavedFrame lang := ⟨q.block, q.instruction, rho1, mDst, sDst, rho2⟩
  have hSite : SiteRenames mem a.frame s :=
    ⟨mBlk, orig, callee, mArgs, checks, by rw [hAF]; exact hBlk, hOp, hOD⟩
  have hRelA0 : StateRel mem ssa.regView (ssa.baseOf a.frame) s.rho1 [] a a' := by rw [hAF]; exact hRelA
  have hPush := CallerRel.push P hRelA0 hCtxA.2.1 hCtxA.2.2.1 hSite (by rw [hAF]; exact hLow) hPtA
  rw [hAF] at hPush
  have hCN : n.callers = ⟨a.advance.toMemoryFrame, mDst⟩ :: q.callers := by
    rw [WriteParams.callers (paramOutcome_false hPO)]
    show _ :: a.callers = _
    rw [readOperands_callers hReadM]
  have hCN' : n'.callers = ⟨a'.advance.toMemoryFrame, decodeOptDest (ssa.baseOf q.frame) sDst⟩ :: q'.callers := by
    rw [WriteParams.callers (paramOutcome_false hPO')]
    show _ :: a'.callers = _
    rw [readOperands_callers hRead', hExec.callers]
    rfl
  refine ⟨s, g, n, rfl, rfl, hg, hStep, hAct, ?_⟩
  rw [hCN, hCN']
  exact .cons hPush hCallers

/-! ## Call exhaustion -/

/-- **The entry reservations coincide.** A virtual parameter (on `Memory`) and its header register
(on the register view) are both virtual, so neither reserves; a materialized parameter is the same
root with the same class and layout on both sides. The live lists need agree only on materialized
roots: a header register's id is at least the base, a materialized root's below it. -/
theorem freshLayouts_entry {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {fn : FnId}
    {base : Nat} (hCompat : FrameCompat mem ssa fn base) :
    ∀ (slots : List (EntrySlot language.operands.Ty)) (liveA liveB : List PlaceId),
      (∀ s ∈ slots, match s with
        | .virt ty x p => mem.classAt fn x = some .virtual ∧ mem.rootType fn x = some ty ∧
            ssa.regView.metaView.rootType fn ⟨base + p.id⟩ = some ty
        | .mat _ pl => mem.classAt fn pl.root = some .materialized) →
      (∀ r, mem.classAt fn r = some .materialized → (r ∈ liveA ↔ r ∈ liveB)) →
      mem.freshLayoutsFrom fn liveA ((slots.map EntrySlot.memParam).map fun p => p.2.logical.root) =
        ssa.regView.metaView.freshLayoutsFrom fn liveB
          ((slots.map (EntrySlot.regParam base)).map fun p => p.2.logical.root)
  | [], _, _, _, _ => rfl
  | .mat ty pl :: rest, liveA, liveB, hCls, hAgree => by
    have hMat : mem.classAt fn pl.root = some .materialized := hCls _ List.mem_cons_self
    have hTl := fun s hs => hCls s (List.mem_cons_of_mem _ hs)
    simp only [List.map_cons, EntrySlot.memParam, EntrySlot.regParam, Memory.freshLayoutsFrom]
    by_cases hIn : pl.root ∈ liveA
    · have hIn' := (hAgree pl.root hMat).mp hIn
      simp only [hIn, hIn', ↓reduceIte]
      exact freshLayouts_entry hForm hCompat rest liveA liveB hTl hAgree
    · have hIn' : pl.root ∉ liveB := fun h => hIn ((hAgree pl.root hMat).mpr h)
      have hAgree' : ∀ r, mem.classAt fn r = some .materialized →
          (r ∈ pl.root :: liveA ↔ r ∈ pl.root :: liveB) := by
        intro r hr; simp only [List.mem_cons, hAgree r hr]
      simp only [hIn, hIn', ↓reduceIte, hMat, hCompat.matClass pl.root hMat, hCompat.matLayout pl.root hMat,
        freshLayouts_entry hForm hCompat rest _ _ hTl hAgree']
  | .virt ty x p :: rest, liveA, liveB, hCls, hAgree => by
    obtain ⟨hXCls, -, hRTy⟩ := hCls _ List.mem_cons_self
    have hTl := fun s hs => hCls s (List.mem_cons_of_mem _ hs)
    have hRV := (hCompat.regVirtual hForm p.id ty hRTy).1
    have hNeX : ∀ r, mem.classAt fn r = some .materialized → r ≠ x := by
      intro r hr hEq; rw [hEq, hXCls] at hr; cases hr
    have hNeR : ∀ r, mem.classAt fn r = some .materialized → r ≠ ⟨base + p.id⟩ := by
      intro r hr hEq
      have := hCompat.matBelowBase r hr
      rw [hEq] at this; dsimp only at this; omega
    have key : ∀ lA lB : List PlaceId, (∀ r, mem.classAt fn r = some .materialized → (r ∈ lA ↔ r ∈ lB)) →
        mem.freshLayoutsFrom fn lA ((rest.map EntrySlot.memParam).map fun p => p.2.logical.root) =
          ssa.regView.metaView.freshLayoutsFrom fn lB
            ((rest.map (EntrySlot.regParam base)).map fun p => p.2.logical.root) :=
      fun lA lB h => freshLayouts_entry hForm hCompat rest lA lB hTl h
    simp only [List.map_cons, EntrySlot.memParam, EntrySlot.regParam, BIR.register, Memory.freshLayoutsFrom]
    by_cases hA : x ∈ liveA <;> by_cases hB : (⟨base + p.id⟩ : PlaceId) ∈ liveB <;>
      simp only [hA, hB, ↓reduceIte, hXCls, hRV, reduceCtorEq, Option.some.injEq] <;> apply key <;>
      intro r hr <;> simp only [List.mem_cons, hNeX r hr, hNeR r hr, false_or, hAgree r hr]

/-- **Request agreement, call entry.** The register view's call requests its header registers'
entry parameters on the callee's fresh state, the source its entry parameters: the same fresh
layouts (`freshLayouts_entry`) on the same heap. -/
theorem entry_request_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {fn : FnId}
    {base : Nat} (hCompat : FrameCompat mem ssa fn base) (slots : List (EntrySlot language.operands.Ty))
    (hCls : ∀ s ∈ slots, match s with
        | .virt ty x p => mem.classAt fn x = some .virtual ∧ mem.rootType fn x = some ty ∧
            ssa.regView.metaView.rootType fn ⟨base + p.id⟩ = some ty
        | .mat _ pl => mem.classAt fn pl.root = some .materialized)
    {entry : BlockId} {a a' : MemoryRegisters language profile}
    {mDst dDst : Option (Sigma (MemoryPlace language.operands.Ty))} (hB : a'.bytes = a.bytes) :
    mem.writeRequest (calleeStart fn entry a mDst) (slots.map EntrySlot.memParam) =
      ssa.regView.metaView.writeRequest (calleeStart fn entry a' dDst) (slots.map (EntrySlot.regParam base)) := by
  unfold Memory.writeRequest
  rw [show (calleeStart fn entry a' dDst).bytes = (calleeStart fn entry a mDst).bytes from hB]
  congr 1
  exact freshLayouts_entry hForm hCompat slots [] [] hCls (fun _ _ => Iff.rfl)

/-- **Call exhaustion, `Memory` to register view.** At a call site related by `ProgRel`, when
`Memory`'s call exhausts (the callee's entry parameters are a valid transfer with no joint
placement), the register view runs the call's synthetic loads and its lowered call exhausts too:
both sides end in `ExhaustedRel` (exhausted, equal effects), whose observation is `resourceExhausted` on both. The
reservations coincide (`freshLayouts_entry`), the fresh callee checkpoints hold no handles and the
same bytes, and validity transfers through `entry_params_progress` at the common transfer
ceiling. -/
theorem call_exhaustion_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' n : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {callee : FnId}
    {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks : List OperationCheck}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .call callee mDst mArgs checks⟩)
    (hPP : mem.PromotionPlacesWF language)
    (hReady : OperandsReady mem q mArgs)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hStep : mem.Step q n) (hNX : n.resourceExhausted = true) :
    ∃ n', Steps ssa.regView.Step q' n' ∧ ExhaustedRel n n' := by
  obtain ⟨hA, -⟩ := hPR
  have hRel := R.to_checkpoint hA.1
  unfold Memory.Step at hStep
  cases hQ : q.resourceExhausted
  case true => rw [hQ] at hStep; simp at hStep
  rw [hQ, hNX] at hStep
  simp only [Bool.false_eq_true, ↓reduceIte] at hStep
  obtain ⟨rfl, pX, blk, hB, hM⟩ := hStep
  rw [blockAt_eq_blockOf, hBlk] at hB
  cases Option.some.inj hB
  rw [hOp] at hM
  obtain ⟨hTrap, values, a, g, entry, hReadM, hg, hEntry, hArity, hPO⟩ := hM
  obtain ⟨rho1, rho2, sArgs, sDst, body, blkB, q'L, a', -, hStepsL, -, hEL, -, hBodyL, hBlkL, hCallOp,
    hRead', hRelA, hTys, hTrapEq, -, -, hWFA', hMW⟩ := call_site_run P hForm hA hBlk hOp hPP hReady hQ hWF hWF' hReadM
  let dDst : Option (Sigma (MemoryPlace language.operands.Ty)) := decodeOptDest (ssa.baseOf q.frame) sDst
  obtain ⟨g0, g', entryM, entryR, slots, hg0, hg', hEq, hfM, hfR, hpM, hpR, hRoots, hRegs, hCls, -, -⟩ :=
    P.entries callee g hg
  replace hCls := entrySlots_typed hForm hg' hfR hpR hCls
  cases (Option.some.inj (hg.symm.trans hg0))
  cases (Option.some.inj (hEntry.symm.trans hfM))
  have hCompatC : FrameCompat mem ssa callee (ssa.baseOf callee) := P.frameCompat hg
  have hRel0 := hRelA.calleeStart (base' := ssa.baseOf callee) callee g.entry g.entry mDst dDst
  have hOK : EntryOK mem ssa.regView (ssa.baseOf callee) (SSARenamingSpike.calleeStart callee g.entry a mDst)
      (fun _ => none) slots :=
    EntryOK.of_static rfl slots _ [] (fun _ _ h => nomatch h) (fun _ _ h => nomatch h) hRoots hRegs hCls
  have hPO2 : mem.ParamOutcome (slots.map EntrySlot.memParam) values
      (SSARenamingSpike.calleeStart callee g.entry a mDst) pX true := by
    rw [← hpM]; exact hPO
  obtain ⟨-, ⟨hCk, next, hWV⟩, hNoFit⟩ := hPO2
  have hFresh : mem.freshLayouts (SSARenamingSpike.calleeStart callee g.entry a mDst)
        ((slots.map EntrySlot.memParam).map fun p => p.2.logical.root) =
      ssa.regView.metaView.freshLayouts (SSARenamingSpike.calleeStart callee g.entry a' dDst)
        ((slots.map (EntrySlot.regParam (ssa.baseOf callee))).map fun p => p.2.logical.root) :=
    congrArg Memory.Request.layouts (entry_request_agree hForm hCompatC slots hCls hRelA.bytesEq)
  have hCeil : mem.transferCeiling (SSARenamingSpike.calleeStart callee g.entry a mDst)
        ((slots.map EntrySlot.memParam).map fun p => p.2.logical.root) =
      ssa.regView.metaView.transferCeiling (SSARenamingSpike.calleeStart callee g.entry a' dDst)
        ((slots.map (EntrySlot.regParam (ssa.baseOf callee))).map fun p => p.2.logical.root) := by
    unfold Memory.transferCeiling; rw [hFresh]
  rw [hCeil] at hCk hWV
  obtain ⟨next', hWV', -⟩ := entry_params_progress hForm P.header slots hCompatC hRel0
    ((hWF.readOperands hMW hReadM).1.calleeStart _ _ _)
    (hWFA'.calleeStart _ _ _) hOK hWV
  have hBytes : (SSARenamingSpike.calleeStart callee g.entry a' dDst).bytes =
      (SSARenamingSpike.calleeStart callee g.entry a mDst).bytes := hRelA.bytesEq
  have hValid' : ssa.regView.metaView.ParamsValid (slots.map (EntrySlot.regParam (ssa.baseOf callee))) values
      (SSARenamingSpike.calleeStart callee g.entry a' dDst) := by
    unfold Memory.ParamsValid Memory.TransferCheckpoint
    refine ⟨⟨fun e he => (nomatch he), ?_⟩, next', hWV'⟩
    rw [hBytes]; exact hCk.2
  have hNoFit' : ¬ ssa.regView.metaView.ParamSpaceFits (slots.map (EntrySlot.regParam (ssa.baseOf callee)))
      (SSARenamingSpike.calleeStart callee g.entry a' dDst) := by
    intro h; apply hNoFit
    unfold Memory.ParamSpaceFits at h ⊢
    rw [hFresh, ← hBytes]; exact h
  have hPOX := hValid'.exhausted_of_no_space hNoFit'
  have hCallX : ssa.regView.opStep q'L (SSARenamingSpike.calleeStart callee g.entry a' dDst)
      (decodeRegOp (ssa.baseOf q.frame) (.located orig (.call callee sDst sArgs checks))) true := by
    refine ⟨by rw [hTrapEq]; exact hTrap, values, a', g', entryR, hRead', hg', by rw [hEq]; exact hfR,
      by rw [hTys, hArity, hpM, hpR, List.map_map, List.map_map]; exact List.map_congr_left fun sl _ => by cases sl <;> rfl, ?_⟩
    rw [hEq, hpR]; exact hPOX
  have hStepX : ssa.regView.Step q'L {q'L with resourceExhausted := true} := by
    unfold SpikeRegView.Step
    rw [hEL]
    simp only [Bool.false_eq_true, ↓reduceIte, true_and]
    exact ⟨_, body, blkB, hBodyL, hBlkL, by rw [hCallOp]; exact hCallX⟩
  exact ⟨_, steps_append hStepsL (.cons hStepX (.nil _)), rfl, rfl,
    show q'L.effects = q.effects from
      (readOperands_effects hRead').symm.trans (hRelA.effectsEq.trans (readOperands_effects hReadM))⟩

end CallStep

end Concrete.Memory.SSARenamingSpike
