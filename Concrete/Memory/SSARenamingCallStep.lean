import Concrete.Memory.SSARenamingCall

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
- the assembled step (`call_simulates`, `call_progress`): from `ProgRel` at a call site, the
  register view runs the synthetic loads and the lowered call, and `ProgRel` holds at the callee
  entry with the caller frame pushed on the ghost stack;
- call exhaustion (`call_exhaustion_progress`).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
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
    (h : memory.writeValue s place val ceiling = some n) : n.callers = s.callers := by
  unfold Memory.writeValue at h
  dsimp only at h
  by_cases hG : (!s.live.contains place.logical.root || !memory.mayInitialize s place ceiling) = true
  · simp only [hG, ↓reduceIte] at h; cases h
  have hG' := Bool.eq_false_iff.mpr hG
  simp only [hG', Bool.false_eq_true, ↓reduceIte] at h
  cases hA : memory.authorizeWrite s place ceiling with
  | none => rw [hA] at h; cases h
  | some owners =>
    rw [hA] at h
    simp only [bind, Option.bind] at h
    have hMW : (Memory.markWritten s place owners).callers = s.callers := rfl
    revert h
    generalize Memory.markWritten s place owners = m at hMW
    cases hSt : place.storage with
    | virtual =>
      intro h
      cases hR : Memory.replaceLocal (language := language) m.virtualValues place.logical val with
      | none => simp [hR] at h
      | some t => simp only [hR, pure, Option.some.injEq] at h; subst h; exact hMW
    | materialized =>
      intro h
      dsimp only at h
      split at h
      · cases hR : Memory.replaceLocal (language := language) m.zeroValues place.logical val with
        | none => simp [hR] at h
        | some t => simp only [hR, pure, Option.some.injEq] at h; subst h; exact hMW
      · cases hR : memory.rangeAt m place.logical with
        | none => simp [hR] at h
        | some r =>
          cases hB : Memory.byteRuns (language := language) profile.memoryTarget ty val with
          | none => simp [hR, hB] at h
          | some runs =>
            cases hS : Memory.storeRuns profile.memoryTarget ceiling r runs m.bytes with
            | none => simp [hR, hB, hS] at h
            | some bytes => simp only [hR, hB, hS, pure, Option.some.injEq] at h; subst h; exact hMW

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
theorem call_loads_progress (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho0 [] q q')
    (hWF : LoadsWellFormed mem rv q.frame base rho0 loads [])
    (hRen : OperandsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hReady : OperandsReady mem q mArgs)
    {values : List language.operands.Val} {a : MemoryRegisters language profile}
    (hRead : mem.readOperands mArgs q = some (values, a)) :
    ∃ q'L, ExecSyntheticLoads rv base loads q' q'L := by
  obtain ⟨tys, mA, sA, rfl, rfl, hArgs⟩ := hRen.toArgs
  rw [← readArgs_eq_readOperands] at hRead
  obtain ⟨vsL, qL, hL⟩ := readArgs_loads_readable hRel.memMicroInv (loadsWellFormed_isMatRead hWF) hArgs
    (hReady.toMixed mA) hRead
  exact synthetic_loads_prefix_progress loads (preOps := []) (pending := []) hCompat (R.of_checkpoint hRel) hWF
    (by simpa using hL)

/-- **Call operand reads, register view to `Memory`.** After ANY run of the call's synthetic loads,
if the register view reads the lowered operands, `Memory` reads the source operands to the same
values, and `StateRel` holds after them under the `rho` after the reads. -/
theorem call_reads_simulates (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho0 [] q q')
    (hWF : LoadsWellFormed mem rv q.frame base rho0 loads [])
    (hRen : OperandsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hReady : OperandsReady mem q mArgs)
    {q'L a' : MemoryRegisters language profile} (hExec : ExecSyntheticLoads rv base loads q' q'L)
    {values : List language.operands.Val}
    (hRead' : rv.metaView.readOperands (sArgs.map (BIR.operand base)) q'L = some (values, a')) :
    ∃ a, mem.readOperands mArgs q = some (values, a) ∧ StateRel mem rv base rho1 [] a a' := by
  obtain ⟨tys, mA, sA, rfl, rfl, hArgs⟩ := hRen.toArgs
  obtain ⟨pendNew, hRL, hPM, -, -⟩ := synthetic_loads_prefix_simulates (preOps := []) (pending := [])
    hCompat (R.of_checkpoint hRel) hWF hExec
  simp only [List.nil_append] at hRL
  rw [← decodeArgs_memoryReads, ← readArgs_eq_readOperands] at hRead'
  obtain ⟨a, h1, h2, -⟩ := readArgs_mixed_simulates hCompat hRel.memMicroInv (loadsWellFormed_isMatRead hWF)
    hRL hPM hArgs (hReady.toMixed mA) hRead'
  exact ⟨a, by rw [← readArgs_eq_readOperands]; exact h1, h2⟩

/-- **Call operand reads, `Memory` to register view.** After ANY run of the call's synthetic loads,
if `Memory` reads the source operands, the register view reads the lowered operands to the same
values, and `StateRel` relates the two results. -/
theorem call_reads_after_loads (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho0 [] q q')
    (hWF : LoadsWellFormed mem rv q.frame base rho0 loads [])
    (hRen : OperandsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hReady : OperandsReady mem q mArgs)
    {q'L : MemoryRegisters language profile} (hExec : ExecSyntheticLoads rv base loads q' q'L)
    {values : List language.operands.Val} {a : MemoryRegisters language profile}
    (hRead : mem.readOperands mArgs q = some (values, a)) :
    ∃ a', rv.metaView.readOperands (sArgs.map (BIR.operand base)) q'L = some (values, a') ∧
      StateRel mem rv base rho1 [] a a' := by
  have hProg : ∃ a', rv.metaView.readOperands (sArgs.map (BIR.operand base)) q'L = some (values, a') := by
    obtain ⟨tys, mA, sA, rfl, rfl, hArgs⟩ := hRen.toArgs
    obtain ⟨pendNew, hRL, hPM, -, -⟩ := synthetic_loads_prefix_simulates (preOps := []) (pending := [])
      hCompat (R.of_checkpoint hRel) hWF hExec
    simp only [List.nil_append] at hRL
    rw [← readArgs_eq_readOperands] at hRead
    obtain ⟨a', h'⟩ := readArgs_mixed_progress hCompat hRel.memMicroInv (loadsWellFormed_isMatRead hWF)
      hRL hPM hArgs (hReady.toMixed mA) hRead
    exact ⟨a', by rw [← decodeArgs_memoryReads, ← readArgs_eq_readOperands]; exact h'⟩
  obtain ⟨a', h'⟩ := hProg
  obtain ⟨a2, h2, hRel2⟩ := call_reads_simulates hCompat hRel hWF hRen hReady hExec h'
  rw [hRead] at h2
  cases (Prod.mk.inj (Option.some.inj h2)).2
  exact ⟨a', h', hRel2⟩

/-- **Trap agreement at a call.** After ANY run of the call's synthetic loads, the register view's
trap at the lowered call is `Memory`'s trap at the source call: both read the same values (or both
fail to read), and `firstTrap` depends on the values only. -/
theorem call_trap_agree (hCompat : FrameCompat mem rv q.frame base)
    (hRel : StateRel mem rv base rho0 [] q q')
    (hWF : LoadsWellFormed mem rv q.frame base rho0 loads [])
    (hRen : OperandsRename siteOf 0 rho0 mArgs loads sArgs rho1)
    (hReady : OperandsReady mem q mArgs)
    {q'L : MemoryRegisters language profile} (hExec : ExecSyntheticLoads rv base loads q' q'L)
    (callee : FnId) (mDst dDst : Option (Sigma (MemoryPlace language.operands.Ty)))
    (checks : List OperationCheck) :
    rv.metaView.instructionTrap q'L (.call callee dDst (sArgs.map (BIR.operand base)) checks) =
      mem.instructionTrap q (.call callee mDst mArgs checks) := by
  cases hM : mem.readOperands mArgs q with
  | some p =>
    obtain ⟨values, a⟩ := p
    obtain ⟨a', h', -⟩ := call_reads_after_loads hCompat hRel hWF hRen hReady hExec hM
    simp only [Memory.instructionTrap, bind, Option.bind, hM, h']
  | none =>
    cases hR : rv.metaView.readOperands (sArgs.map (BIR.operand base)) q'L with
    | none => simp only [Memory.instructionTrap, bind, Option.bind, hM, hR]
    | some p =>
      obtain ⟨values, a'⟩ := p
      obtain ⟨a, h, -⟩ := call_reads_simulates hCompat hRel hWF hRen hReady hExec hR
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
theorem PointRel.rvBlock {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {P : ProgramRenaming mem rv} {rho : Rho language.operands.Ty lang.literal} {k : Nat}
    {f f' : MemoryFrame language.operands.Val} (h : PointRel mem rv P rho k f f') :
    ∃ blkB : MemoryBlock lang, ∀ s : MemoryRegisters language profile, s.frame = f'.frame →
      s.block = f'.block → rv.metaView.blockAt s = some blkB := by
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

/-- **Call progress at the program level.** At a call site related by `ProgRel` (at a checkpoint,
under the ghost stack `stk`), when `Memory` steps through the call into the callee, the register
view runs the call's synthetic loads and the lowered call (`SpikeRegView.Steps`), and `ProgRel`
holds afterwards:
- the active frame is the callee's, related by `ActiveRel` at its entry under the entry `rho`;
- the ghost stack grows by the call site's record `s` (`s.blk`, `s.idx` the call site), and the
  pushed caller frames satisfy `CallerRel` under it.

The static load facts (`LoadsWellFormed`) and the operand readiness are runtime/static side
conditions of the clause, taken as hypotheses for every derivation of the call's renaming, as
for `.op` (rd10 gap 3). -/
theorem call_progress {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    (P : ProgramRenaming mem rv) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' n : MemoryRegisters language profile}
    (hPR : ProgRel mem rv P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {callee : FnId}
    {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks : List OperationCheck}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .call callee mDst mArgs checks⟩)
    (hWF : ∀ loads sArgs rho1, OperandsRename (.instOperand q.frame q.block q.instruction) 0 rho mArgs
      loads sArgs rho1 → LoadsWellFormed mem rv q.frame (P.baseOf q.frame) rho loads [])
    (hReady : OperandsReady mem q mArgs)
    (hStep : mem.Step q n) (hNX : n.resourceExhausted = false) :
    ∃ (s : SavedFrame lang) (g : MemoryGraph lang) (n' : MemoryRegisters language profile),
      s.blk = q.block ∧ s.idx = q.instruction ∧ mem.graphAt callee = some g ∧
      rv.Steps q' n' ∧ ProgRel mem rv P ((P.witnessOf callee).entryRho g.entry) [] [] (s :: stk) n n' := by
  obtain ⟨⟨hR, hPt⟩, hCallers⟩ := hPR
  have hRel := R.to_checkpoint hR
  obtain ⟨hEx, hTrap, values, a, g, entry, hReadM, hg, hEntry, hArity, hPO⟩ :=
    Memory.step_inst hBlk hOp hStep hNX
  obtain ⟨ops1, b1, rho2, body, hIR, hBody, ⟨rest, hDrop⟩, hNext⟩ := hPt.next_inst hBlk hOp
  obtain ⟨rho1, loads, sArgs, sDst, hOR, hOD, rfl, rfl⟩ := InstRenames.call_inv hIR
  have hWF1 := hWF loads sArgs rho1 hOR
  obtain ⟨gq, hgq, -, -⟩ := blockOf_mem hBlk
  have hCompat : FrameCompat mem rv q.frame (P.baseOf q.frame) := P.compat q.frame (by rw [hgq]; rfl)
  -- the synthetic loads
  obtain ⟨q'L, hExec⟩ := call_loads_progress hCompat hRel hWF1 hOR hReady hReadM
  obtain ⟨blkB, hBlkB⟩ := hPt.rvBlock
  have hF' : q'.frame = q.frame := hRel.frameEq
  have hAt : ∀ s : MemoryRegisters language profile, s.frame = q'.frame → s.block = q'.block →
      rv.bodyAt s.frame s.block = some body ∧ rv.metaView.blockAt s = some blkB :=
    fun s hs hb => ⟨by rw [hs, hb]; exact hBody, hBlkB s hs hb⟩
  have hDropL : body.drop q'.instruction =
      loads.map (decodeRegOp (P.baseOf q.frame)) ++ body.drop (q'.instruction + loads.length) := by
    rw [hDrop, ← List.drop_drop, hDrop, List.map_append, List.append_assoc, List.drop_left' (by simp)]
  have hEx' : q'.resourceExhausted = false := hRel.exhaustedEq.trans hEx
  obtain ⟨hStepsL, hFL, hBL, hIL, hEL⟩ := hExec.steps hAt hDropL hEx'
  -- the operand reads
  obtain ⟨a', hRead', hRelA⟩ := call_reads_after_loads hCompat hRel hWF1 hOR hReady hExec hReadM
  -- the callee side
  let dDst : Option (Sigma (MemoryPlace language.operands.Ty)) := decodeOptDest (P.baseOf q.frame) sDst
  obtain ⟨g', entry', n', hg', hEq, hfR, hpTys, hPO', hAct⟩ :=
    call_entry_progress P hRelA hg hEntry mDst dDst hPO
  -- the lowered call
  have hCallOp : body[q'L.instruction]? = some (decodeRegOp (P.baseOf q.frame)
      (.located orig (.call callee sDst sArgs checks))) := by
    have h1 := congrArg List.head? hDrop
    rw [List.head?_drop] at h1
    rw [hIL]
    have h2 := congrArg (fun l => l[loads.length]?) hDrop
    simp only [List.getElem?_drop, List.map_append, List.append_assoc] at h2
    rw [h2, List.getElem?_append_right (by simp)]
    simp
  have hCtxN' := (writeParams_grows (paramOutcome_false hPO') rfl).1
  have hCtxA' := (readOperands_evStep (mem := rv.metaView) hRead').1
  have hCallStep : rv.opStep q'L n' (decodeRegOp (P.baseOf q.frame)
      (.located orig (.call callee sDst sArgs checks))) false := by
    refine ⟨?_, values, a', g', entry', hRead', hg', hfR, ?_, hPO'⟩
    · rw [call_trap_agree hCompat hRel hWF1 hOR hReady hExec callee mDst _ checks]; exact hTrap
    · rw [operand_tys, hOR.tys, hArity, hpTys]
  have hNX' : n'.resourceExhausted = false := by
    rw [hCtxN'.2.2.2.1]; rfl
  have hStepC : rv.Step q'L n' :=
    rv.step_op ((hAt q'L hFL hBL).1) ((hAt q'L hFL hBL).2) hCallOp hEL hNX' hCallStep
  -- the pushed frame
  have hCtxA := (readOperands_evStep (mem := mem) hReadM).1
  have hAF : a.frame = q.frame := hCtxA.1
  let s : SavedFrame lang := ⟨q.block, q.instruction, rho1, mDst, sDst, rho2⟩
  have hSite : SiteRenames mem a.frame s :=
    ⟨mBlk, orig, callee, mArgs, checks, by rw [hAF]; exact hBlk, hOp, hOD⟩
  have hPtA : PointRel mem rv P s.rho2 0 a.advance.toMemoryFrame a'.advance.toMemoryFrame :=
    hNext _ _ hAF hCtxA.2.1 (by show a.instruction + 1 = _; rw [hCtxA.2.2.1])
      (by show a'.frame = _; rw [hCtxA'.1, hFL])
      (by show a'.block = _; rw [hCtxA'.2.1, hBL])
      (by show a'.instruction + 1 = _; rw [hCtxA'.2.2.1, hIL, List.length_append]; rfl)
  have hRelA0 : StateRel mem rv (P.baseOf a.frame) s.rho1 [] a a' := by rw [hAF]; exact hRelA
  have hPush := CallerRel.push P hRelA0 hCtxA.2.1 hCtxA.2.2.1 hSite hPtA
  rw [hAF] at hPush
  have hCN : n.callers = ⟨a.advance.toMemoryFrame, mDst⟩ :: q.callers := by
    rw [WriteParams.callers (paramOutcome_false hPO)]
    show _ :: a.callers = _
    rw [readOperands_callers hReadM]
  have hCN' : n'.callers = ⟨a'.advance.toMemoryFrame, dDst⟩ :: q'.callers := by
    rw [WriteParams.callers (paramOutcome_false hPO')]
    show _ :: a'.callers = _
    rw [readOperands_callers hRead', hExec.callers]
  refine ⟨s, g, n', rfl, rfl, hg, hStepsL.trans (.single hStepC), hAct, ?_⟩
  rw [hCN, hCN']
  exact .cons hPush hCallers

end CallStep

end Concrete.Memory.SSARenamingSpike
