import Concrete.Memory.SSARenamingReturn

/-!
# Terminal observations (IR1 spike, unsealed)

`Memory.terminalObservation` reads the terminal outcome of a state: exhaustion, a trapping
instruction at the PC, a trap terminator, or a top-level return whose live roots can all end. The
register view gets the same function over its own code (`SpikeRegView.terminalObservation`):
instructions come from `bodies`, terminators and every state operation from `metaView`, exactly as
`SpikeRegView.Step` fetches them. A synthetic op never traps, so it observes nothing.

Agreement, at related states (`ProgRel` at a checkpoint):
- `terminalObservation_exhausted_agree`: exhausted states observe `.resourceExhausted` on both
  sides;
- `terminalObservation_trap_agree`: at a `.trap` terminator both observe the same trap (the
  diagnostic reads the project, `ProgramRenaming.projectEq`);
- `terminalObservation_call_agree`: at a call, after ANY run of its synthetic loads, the register
  view observes what `Memory` observes at the source call;
- `terminalObservation_returned_agree`: at a top-level return, when `Memory` observes an outcome,
  the register view observes the same one (forward direction only).

`initial_progRel` (C5) relates every initial register-view state to itself as an initial `Memory`
state under `ProgRel` at the entry.

Trap origins (`memTrapOrigin`, `SpikeRegView.trapOrigin`), what the hosted result reads, agree at
every block end (`trapOrigin_end_agree`) and at the lowered call (`terminalObservation_call_agree`).

Not here: agreement at a trapping `.op` (its operand reads go through `readArgs`, which has no
trap-agreement lemma yet). The converse of the return agreement is discharged by source safety in
`SSARenamingHosted` (`terminalObservation_returned_converse`).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section Observation

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **The register view's terminal observation**: `Memory.terminalObservation` with instructions
fetched from `bodies` (as `SpikeRegView.StepOutcome` fetches them) and terminators, reads, ends and
diagnostics from `metaView`. A synthetic op at the PC observes nothing: it never traps
(`opTrap_synthetic`) and is never a terminator. -/
def SpikeRegView.terminalObservation (rv : SpikeRegView lang profile)
    (state : MemoryRegisters language profile) : Option Observation := do
  if state.resourceExhausted then return .resourceExhausted
  let body ← rv.bodyAt state.frame state.block
  let block ← rv.metaView.blockAt state
  if let some op := body[state.instruction]? then
    match op with
    | .located origin inst =>
      let kind ← rv.metaView.instructionTrap state inst
      let .trapped status kind _ ← language.hostedResult (.trapped kind origin.operation) | none
      return .trapped status kind origin.lexical
        (trapDiagnostic rv.metaView.project kind origin.operation origin.lexical)
    | .synthetic _ _ => none
  else if state.instruction != body.length then none else
  match block.ending with
  | .ret (some ⟨_, operand⟩) => do
    if !state.callers.isEmpty || state.frame != rv.metaView.entry then none else
    let (value, afterRead) ← rv.metaView.readValue state operand
    if !(afterRead.live.all (rv.metaView.canEnd afterRead)) then none else
    let .returned status ← language.hostedResult (.returned value) | none
    return .returned status ByteArray.empty
  | .trap kind origin => do
    let .trapped status kind _ ← language.hostedResult (.trapped kind origin.operation) | none
    return .trapped status kind origin.lexical
      (trapDiagnostic rv.metaView.project kind origin.operation origin.lexical)
  | _ => none

/-- **The trap origin `Memory`'s hosted result reads** (Contracts' `hostedResultFor`): the origin of
the instruction at the PC, or of the trap terminator at the block end. -/
def memTrapOrigin (mem : Memory lang profile) (state : MemoryRegisters language profile) :
    Option Origin := do
  let block ← mem.blockAt state
  match block.body[state.instruction]? with
  | some op => some op.origin
  | none => match block.ending with
    | .trap _ origin => some origin
    | _ => none

/-- **The trap origin of the register view**, read as `memTrapOrigin` but from the lowered body at
the register view's PC: a located op carries its source origin, so the lowered call (at a PC
shifted by its synthetic loads) reads the source call's origin. A synthetic op has none (it never
traps). -/
def SpikeRegView.trapOrigin (rv : SpikeRegView lang profile) (state : MemoryRegisters language profile) :
    Option Origin := do
  let body ← rv.bodyAt state.frame state.block
  let block ← rv.metaView.blockAt state
  match body[state.instruction]? with
  | some (.located origin _) => some origin
  | some (.synthetic _ _) => none
  | none => match block.ending with
    | .trap _ origin => some origin
    | _ => none

/-- **Exhausted states agree**: both observe `.resourceExhausted`. -/
theorem terminalObservation_exhausted_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {q q' : MemoryRegisters language profile} (hEq : q'.resourceExhausted = q.resourceExhausted)
    (hEx : q.resourceExhausted = true) :
    rv.terminalObservation q' = mem.terminalObservation q := by
  simp [SpikeRegView.terminalObservation, Memory.terminalObservation, hEx, hEq]

/-- **An exhausted pair observes the same outcome**, `.resourceExhausted`, with equal effects
(`ExhaustedRel.effectsEq`), so the two traces agree as well. -/
theorem ExhaustedRel.observation_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {q q' : MemoryRegisters language profile} (h : ExhaustedRel q q') :
    rv.terminalObservation q' = mem.terminalObservation q :=
  terminalObservation_exhausted_agree (h.exhausted'.trans h.exhausted.symm) h.exhausted

/-- **Trap terminators agree.** At the end of a source block ending in `.trap`, related by
`ProgRel` at a checkpoint, the register view (at the end of the lowered block, whose terminator is
the same trap) observes what `Memory` observes. -/
theorem terminalObservation_trap_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa)
    {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {kind : TrapKind} {origin : Origin} (hEnd : srcM.ending = .trap kind origin) :
    ssa.regView.terminalObservation q' = mem.terminalObservation q := by
  obtain ⟨⟨hR, hPt⟩, -⟩ := hPR
  have hRel := R.to_checkpoint hR
  obtain ⟨bodyB, blkB, hBodyB, hPCB, hBlkB, hTerm⟩ := hPt.at_end hBlk hPC
  rw [hEnd] at hTerm
  simp only [TermRenames] at hTerm
  have hBlkQ' : ssa.regView.metaView.blockAt q' = some blkB := hBlkB q' hRel.frameEq
  cases hX : q.resourceExhausted with
  | true => exact terminalObservation_exhausted_agree hRel.exhaustedEq hX
  | false =>
    have hX' : q'.resourceExhausted = false := hRel.exhaustedEq.trans hX
    have hBM : mem.blockAt q = some srcM := by rw [blockAt_eq_blockOf]; exact hBlk
    have hBodyB' : ssa.regView.bodyAt q'.frame q'.block = some bodyB := hBodyB
    simp only [SpikeRegView.terminalObservation, Memory.terminalObservation, hX, hX', hBM, hBlkQ',
      hBodyB', hPC, hPCB, hEnd, hTerm, P.projectEq, List.getElem?_eq_none_iff.mpr (Nat.le_refl _),
      bne_self_eq_false, Bool.false_eq_true, ↓reduceIte, bind, Option.bind, pure]
    rfl

/-- **Trap origins agree at every block end.** The lowered terminator is the source one up to its
operands (`TermRenames`): a trap keeps its origin, and every other terminator has none on both
sides. -/
theorem trapOrigin_end_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa)
    {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length) :
    ssa.regView.trapOrigin q' = memTrapOrigin mem q := by
  obtain ⟨⟨hR, hPt⟩, -⟩ := hPR
  have hRel := R.to_checkpoint hR
  obtain ⟨bodyB, blkB, hBodyB, hPCB, hBlkB, hTerm⟩ := hPt.at_end hBlk hPC
  have hBlkQ' : ssa.regView.metaView.blockAt q' = some blkB := hBlkB q' hRel.frameEq
  have hBM : mem.blockAt q = some srcM := by rw [blockAt_eq_blockOf]; exact hBlk
  have hBodyB' : ssa.regView.bodyAt q'.frame q'.block = some bodyB := hBodyB
  have hEndB : ∀ k o, (blkB.ending = .trap k o ↔ srcM.ending = .trap k o) := by
    intro k o
    revert hTerm
    cases srcM.ending with
    | jump e => obtain ⟨T, r⟩ := e; rintro ⟨S, hE, -⟩; rw [hE]; simp
    | branch t y n =>
      obtain ⟨Ty, rY⟩ := y; obtain ⟨Tn, rN⟩ := n
      rintro ⟨_, _, _, _, -, hE, -⟩; rw [hE]; simp
    | ret op =>
      cases op with
      | none => intro hE; rw [hE]
      | some x => obtain ⟨ty, op⟩ := x; rintro ⟨_, _, -, hE⟩; rw [hE]; simp
    | trap k' o' => intro hE; rw [hE]
    | invalid => intro h; exact h.elim
  simp only [SpikeRegView.trapOrigin, memTrapOrigin, hBM, hBlkQ', hBodyB', hPC, hPCB,
    List.getElem?_eq_none_iff.mpr (Nat.le_refl _), bind, Option.bind]
  cases hS : srcM.ending with
  | trap k o => rw [(hEndB k o).mpr hS]
  | _ =>
    cases hB : blkB.ending with
    | trap k o => rw [(hEndB k o).mp hB] at hS; cases hS
    | _ => rfl

/-- **Observations agree at a located instruction** whose traps agree. The register view at `s`
is at a located op carrying the source instruction's origin, both sides are unexhausted, and the
lowered instruction traps exactly when the source instruction does: then the terminal
observations and the trap origins agree. The `.op` and `.call` agreements (and the lifts that
observe through them) reduce to this one fact. -/
theorem terminalObservation_located_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {q s : MemoryRegisters language profile} (hProj : rv.metaView.project = mem.project)
    (hEx : q.resourceExhausted = false) (hExS : s.resourceExhausted = false)
    {mBlk : MemoryBlock lang} (hBM : mem.blockAt q = some mBlk) {orig : Origin} {inst : MemoryInst lang}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, inst⟩)
    {body : List (MemoryViewOp lang)} {blkL : MemoryBlock lang}
    (hBodyL : rv.bodyAt s.frame s.block = some body) (hBlkL : rv.metaView.blockAt s = some blkL)
    {instT : MemoryInst lang} (hOpL : body[s.instruction]? = some (.located orig instT))
    (hTrap : rv.metaView.instructionTrap s instT = mem.instructionTrap q inst) :
    rv.terminalObservation s = mem.terminalObservation q ∧ rv.trapOrigin s = memTrapOrigin mem q := by
  refine ⟨?_, ?_⟩
  · simp only [SpikeRegView.terminalObservation, Memory.terminalObservation, hEx, hExS, hBM, hBlkL,
      hBodyL, hOp, hOpL, hProj, Bool.false_eq_true, ↓reduceIte, bind, Option.bind, pure]
    exact congrArg (fun t => Option.bind t _) hTrap
  · simp only [SpikeRegView.trapOrigin, memTrapOrigin, hBM, hBlkL, hBodyL, hOp, hOpL, bind, Option.bind]

/-- **Calls agree.** At a call site related by `ProgRel` at a checkpoint, after ANY run of the
call's synthetic loads, the register view (at the lowered call, same origin) observes what `Memory`
observes at the source call: the two traps agree (`call_trap_agree`) and so do the diagnostics.
Before the loads have all run, the register view is at a synthetic op and observes nothing; the
agreement point is the lowered call. Side conditions as for `call_progress`. -/
theorem terminalObservation_call_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed)
    {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) {orig : Origin} {callee : FnId}
    {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks : List OperationCheck}
    (hOp : mBlk.body[q.instruction]? = some ⟨orig, .call callee mDst mArgs checks⟩)
    (hPP : mem.PromotionPlacesWF language)
    (hReady : OperandsReady mem q mArgs) (hEx : q.resourceExhausted = false)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q') :
    ∃ loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)),
      ∀ q'L, ExecSyntheticLoads ssa.regView (ssa.baseOf q.frame) loads q' q'L →
        ssa.regView.terminalObservation q'L = mem.terminalObservation q ∧
          ssa.regView.trapOrigin q'L = memTrapOrigin mem q := by
  obtain ⟨⟨hR, hPt⟩, -⟩ := hPR
  have hRel := R.to_checkpoint hR
  obtain ⟨ops1, b1, rho2, body, hIR, hFresh, hBody, ⟨rest, hDrop⟩, ⟨sBody, sBnd, hLook, hSub⟩, -⟩ :=
    hPt.next_inst_lowered hBlk hOp
  obtain ⟨rho1, loads, sArgs, sDst, hOR, -, rfl, rfl⟩ := InstRenames.call_inv hIR
  refine ⟨loads, fun q'L hExec => ?_⟩
  have hLWF1 := call_loadsWellFormed hForm hPP hBlk hOp hLook hSub hFresh hOR
  obtain ⟨gq, hgq, -, -⟩ := blockOf_mem hBlk
  have hCompat : FrameCompat mem ssa q.frame (ssa.baseOf q.frame) := P.frameCompat hgq
  obtain ⟨blkB, hBlkB⟩ := hPt.rvBlock
  have hAt : ∀ s : MemoryRegisters language profile, s.frame = q'.frame → s.block = q'.block →
      ssa.regView.bodyAt s.frame s.block = some body ∧ ssa.regView.metaView.blockAt s = some blkB :=
    fun s hs hb => ⟨by rw [hs, hb]; exact hBody, hBlkB s hs hb⟩
  have hDropL : body.drop q'.instruction =
      loads.map (decodeRegOp (ssa.baseOf q.frame)) ++ body.drop (q'.instruction + loads.length) := by
    rw [hDrop, ← List.drop_drop, hDrop, List.map_append, List.append_assoc, List.drop_left' (by simp)]
  obtain ⟨-, hFL, hBL, hIL, hXL⟩ := hExec.steps hAt hDropL (hRel.exhaustedEq.trans hEx)
  obtain ⟨hBodyL, hBlkL⟩ := hAt q'L hFL hBL
  have hOpL : body[q'L.instruction]? = some (decodeRegOp (ssa.baseOf q.frame)
      (.located orig (.call callee sDst sArgs checks))) := by
    rw [hIL, ← List.getElem?_drop, hDrop]; simp
  have hTrapEq := call_trap_agree hForm hCompat hRel hWF hWF' hLWF1 hOR hReady hExec callee mDst
    (decodeOptDest (ssa.baseOf q.frame) sDst) checks
  have hBM : mem.blockAt q = some mBlk := by rw [blockAt_eq_blockOf]; exact hBlk
  exact terminalObservation_located_agree P.projectEq hEx hXL hBM hOp hBodyL hBlkL hOpL hTrapEq

/-- **Top-level returns agree** (forward). At the end of the entry function's block ending in
`.ret (some op)`, with no callers, related by `ProgRel` at a checkpoint: when `Memory` observes an
outcome, the register view observes the same one. Both read the same value (`ret_read_progress`),
and every register-view live root can end when every `Memory` one can (`EndRel.all_canEnd`: the
registers left live are dead or `Copy`, because `canEnd` refuses an initialized linear virtual
root on the `Memory` side). Side conditions as for `return_progress`. -/
theorem terminalObservation_returned_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] [] q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {ty : language.operands.Ty} {op : MemoryRead language.operands.Ty lang.literal ty}
    (hEnd : srcM.ending = .ret (some ⟨ty, op⟩)) (hReady : VirtualReadReady mem q op)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    {o : Observation} (hObs : mem.terminalObservation q = some o) :
    ssa.regView.terminalObservation q' = some o := by
  obtain ⟨⟨hR, hPt⟩, hCallers⟩ := hPR
  have hRel := R.to_checkpoint hR
  obtain ⟨bodyB, blkB, hBodyB, hPCB, hBlkB, hTerm⟩ := hPt.at_end hBlk hPC
  rw [hEnd] at hTerm
  have hBlkQ' : ssa.regView.metaView.blockAt q' = some blkB := hBlkB q' hRel.frameEq
  obtain ⟨hC, hC'⟩ : q.callers = [] ∧ q'.callers = [] := by
    generalize q.callers = L at hCallers
    generalize q'.callers = L' at hCallers
    cases hCallers; exact ⟨rfl, rfl⟩
  cases hX : q.resourceExhausted with
  | true => rw [← hObs]; exact terminalObservation_exhausted_agree hRel.exhaustedEq hX
  | false =>
  have hX' : q'.resourceExhausted = false := hRel.exhaustedEq.trans hX
  have hBM : mem.blockAt q = some srcM := by rw [blockAt_eq_blockOf]; exact hBlk
  have hBodyB' : ssa.regView.bodyAt q'.frame q'.block = some bodyB := hBodyB
  obtain ⟨gq, hgq, -, -⟩ := blockOf_mem hBlk
  have hCompat : FrameCompat mem ssa q.frame (ssa.baseOf q.frame) := P.frameCompat hgq
  have hFE' : (q'.frame != ssa.regView.metaView.entry) = (q.frame != mem.entry) := by
    rw [hRel.frameEq, P.entryEq]
  simp only [Memory.terminalObservation, hX, hBM, hPC, hEnd, hC, List.getElem?_eq_none_iff.mpr (Nat.le_refl _),
    bne_self_eq_false, Bool.false_eq_true, ↓reduceIte, bind, Option.bind, pure, List.isEmpty_nil,
    Bool.not_true, Bool.false_or] at hObs
  simp only [SpikeRegView.terminalObservation, hX', hBlkQ', hBodyB', hPCB, hC', hFE',
    List.getElem?_eq_none_iff.mpr (Nat.le_refl _), bne_self_eq_false, Bool.false_eq_true, ↓reduceIte, bind,
    Option.bind, pure, List.isEmpty_nil, Bool.not_true, Bool.false_or]
  cases hFE : (q.frame != mem.entry) with
  | true => simp only [hFE, ↓reduceIte] at hObs; cases hObs
  | false =>
  simp only [hFE, Bool.false_eq_true, ↓reduceIte] at hObs ⊢
  cases hRd : mem.readValue q op with
  | none => simp only [hRd] at hObs; cases hObs
  | some p =>
  obtain ⟨value, aR⟩ := p
  have hRead : mem.readOperands (some (⟨ty, op⟩ : Sigma (MemoryRead language.operands.Ty lang.literal))).toList q =
      some ([value], aR) := by
    simp [Option.toList, Memory.readOperands, hRd, bind, Option.bind, pure]
  obtain ⟨opR, rho1, aR', hEndB, hTysR, hRead', hRelA, hOW, hOW'⟩ :=
    ret_read_progress hForm hTerm hCompat hRel hWF hWF' (fun _ _ e => by cases e; exact hReady) hRead
  cases opR with
  | none => cases hTysR
  | some x =>
  obtain ⟨tyR, rdR⟩ := x
  simp only [Option.toList, List.map_cons, List.map_nil, List.cons.injEq, and_true] at hTysR
  subst hTysR
  simp only [TermRenames] at hTerm
  obtain ⟨sOp, rho2, -, hEndB2⟩ := hTerm
  rw [hEndB2] at hEndB ⊢
  rw [hEndB]
  have hRd' : ssa.regView.metaView.readValue q' rdR = some (value, aR') := by
    cases h : ssa.regView.metaView.readValue q' rdR with
    | none => simp [Option.toList, Memory.readOperands, h, bind, Option.bind] at hRead'
    | some p =>
      obtain ⟨v, a⟩ := p
      simp [Option.toList, Memory.readOperands, h, bind, Option.bind, pure] at hRead'
      rw [hRead'.1, hRead'.2]
  simp only [hRd] at hObs
  simp only [hRd']
  cases hAll : aR.live.all (mem.canEnd aR) with
  | false => simp only [hAll, Bool.not_false, ↓reduceIte] at hObs; cases hObs
  | true =>
  have hCtxA := (readOperands_evStep (mem := mem) hRead).1
  have hFA : aR.frame = q.frame := hCtxA.1
  have hE : EndRel mem ssa.regView (ssa.baseOf q.frame) aR aR' :=
    EndRel.of_stateRel_canEnd hRelA (hWF.readOperands (by whole) hRead).1 hAll
  have hAll' := hE.all_canEnd P.header (hWF'.readOperands (by whole) hRead').1 (hFA ▸ hCompat) hAll
  simp only [hAll, hAll', Bool.not_true, Bool.false_eq_true, ↓reduceIte] at hObs ⊢
  exact hObs

/-! ## The initial state (C5) -/

/-- **An empty frame relates to itself** under the empty `rho`: no roots, no values, no callers,
an empty ownership state. -/
theorem StateRel.initial {mem : Memory lang profile} {rv : SpikeRegView lang profile} {base : Nat}
    {q : MemoryRegisters language profile}
    (hLive : q.live = []) (hInit : q.initialized = []) :
    StateRel mem rv base (fun _ => none) [] q q where
  frameEq := rfl
  bytesEq := rfl
  zeroValuesEq := rfl
  materializedEq := rfl
  addressIdsEq := rfl
  nextAddressIdEq := rfl
  ownershipEq := rfl
  movedFieldsEq := rfl
  effectsEq := rfl
  exhaustedEq := rfl
  callersAddressedEq := rfl
  matLiveAgree := fun _ _ => Iff.rfl
  matInitAgree := fun _ _ => Iff.rfl
  regLiveValid := fun _ h => by rw [hLive] at h; nomatch h
  virtAgree := fun _ _ _ _ h => by rw [hInit] at h; nomatch h
  pendingAgree := fun _ h => nomatch h
  pendingNodup := List.nodup_nil
  pendingDisjointRho := fun _ h => nomatch h
  linearOwned := fun _ _ _ _ h => by rw [hInit] at h; nomatch h
  linearRhoUnique := fun _ _ _ _ _ _ _ _ _ _ _ _ h => by rw [hInit] at h; nomatch h

/-- **The initial states are related (C5).** Every initial register-view state
(`SpikeRegView.Initial`) is an initial
`Memory` state (the entry functions agree, `entryEq`, and the entry block has no parameters on
either side, by the entry clause), and `ProgRel` relates it to itself at the entry, under the
witness's entry `rho`, with an empty ghost stack. This is `CheckpointSimulation.targetInitial`'s
shape. -/
theorem initial_progRel {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) {q : MemoryRegisters language profile} (h : ssa.regView.Initial q) :
    ∃ g : MemoryGraph lang, mem.graphAt mem.entry = some g ∧ mem.Initial q ∧
      ProgRel mem ssa P ((P.witnessOf mem.entry).entryRho g.entry) [] [] [] q q := by
  obtain ⟨hF, hC, ⟨gR, hgR, hgRe⟩, ⟨blkR, hBlkR, hParR⟩, hI, hVV, hMat, hLive, hInit, hZero, hBytes, hEff,
    hOwn, hAddr, hNA, hMoved, hX⟩ := h.1
  rw [P.entryEq] at hF
  obtain ⟨g, hg⟩ : ∃ g, mem.graphAt mem.entry = some g := by
    have hInv := P.inventory mem.entry
    rw [← hF, hgR] at hInv
    cases hm : mem.graphAt q.frame with
    | none => rw [hm] at hInv; cases hInv
    | some g => exact ⟨g, hF ▸ hm⟩
  obtain ⟨g0, g', entryM, entryR, slots, hg0, hg', hEq, hfM, hfR, hpM, hpR, -, -, -, hMap, hRho⟩ :=
    P.entries mem.entry g hg
  cases (Option.some.inj (hg.symm.trans hg0))
  rw [hF] at hgR
  cases (Option.some.inj (hgR.symm.trans hg'))
  have hB : q.block = g.entry := by rw [← hgRe, hEq]
  have hBlkM : blockOf mem mem.entry g.entry = some entryM := blockOf_of_find hg hfM
  have hBlkR' : blockOf ssa.regView.metaView mem.entry g.entry = some entryR := blockOf_of_find hg' (hEq ▸ hfR)
  rw [blockAt_eq_blockOf, hF, hB, hBlkR'] at hBlkR
  cases (Option.some.inj hBlkR)
  have hSlots : slots = [] := by
    rw [hpR] at hParR; exact List.map_eq_nil_iff.mp hParR
  subst hSlots
  have hRhoE : (P.witnessOf mem.entry).entryRho g.entry = fun _ => none := hRho
  refine ⟨g, hg, ⟨hF, hC, ⟨g, by rw [hF]; exact hg, hB.symm⟩,
    ⟨entryM, by rw [blockAt_eq_blockOf, hF, hB]; exact hBlkM, by rw [hpM]; rfl⟩,
    hI, hVV, hMat, hLive, hInit, hZero, hBytes, hEff, hOwn, hAddr, hNA, hMoved, hX⟩, ⟨?_, ?_⟩, ?_⟩
  · rw [hRhoE, hF]
    exact R.of_stateRel (StateRel.initial hLive hInit)
  · exact PointRel.entry P hF hB hF (by rw [hF] at *; exact hBlkM) hMap hB hI hI
  · rw [hC]; exact .nil

end Observation

end Concrete.Memory.SSARenamingSpike
